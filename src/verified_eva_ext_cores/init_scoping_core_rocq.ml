
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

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



module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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
 end

module N =
 struct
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

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val concat : 'a1 list list -> 'a1 list **)

let rec concat = function
| [] -> []
| x :: l0 -> app x (concat l0)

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

(** val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_min prec emax x y =
  if flt_leb prec emax x y then x else y

(** val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_max prec emax x y =
  if flt_leb prec emax x y then y else x

type fval =
| FNaN
| FItv of flt * flt * bool

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

(** val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top_finite prec emax =
  FItv ((flt_min_fin prec emax), (Float_shim.f_max_fin prec emax), false)

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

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

type v_flags = { v_init : bool; v_esc : bool }

(** val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec sorted_mem_b x = function
| [] -> false
| y :: ys ->
  if Zarith_shim.z_eqb x y
  then true
  else if Zarith_shim.z_ltb x y then false else sorted_mem_b x ys

(** val sorted_insert :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_insert x = function
| [] -> x :: []
| y :: ys ->
  if Zarith_shim.z_ltb x y
  then x :: (y :: ys)
  else if Zarith_shim.z_eqb x y then y :: ys else y :: (sorted_insert x ys)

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

(** val cv_bottom : cval **)

let cv_bottom =
  CVMap []

(** val cv_top : cval **)

let cv_top =
  CVTop (BSTop, Zarith_shim.z_zero)

(** val cv_singleton_zero : cval **)

let cv_singleton_zero =
  CVMap ((base_null, (ISet (Zarith_shim.z_zero :: []))) :: [])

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
             (match cv_map_merge_opt (cv_lat_iv_join sc) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

type cval_or_uninit = { cvou_flags : v_flags; cvou_val : cval }

(** val cvou_bottom : cval_or_uninit **)

let cvou_bottom =
  { cvou_flags = { v_init = true; v_esc = false }; cvou_val = cv_bottom }

(** val cvou_uninitialized : cval_or_uninit **)

let cvou_uninitialized =
  { cvou_flags = { v_init = false; v_esc = false }; cvou_val = cv_bottom }

(** val cvou_zero : cval_or_uninit **)

let cvou_zero =
  { cvou_flags = { v_init = true; v_esc = false }; cvou_val =
    cv_singleton_zero }

(** val cvou_top : cval_or_uninit **)

let cvou_top =
  { cvou_flags = { v_init = false; v_esc = true }; cvou_val = cv_top }

(** val flags_is_included : v_flags -> v_flags -> bool **)

let flags_is_included f1 f2 =
  (&&) (implb f2.v_init f1.v_init) (implb f1.v_esc f2.v_esc)

(** val flags_join : v_flags -> v_flags -> v_flags **)

let flags_join f1 f2 =
  { v_init = ((&&) f1.v_init f2.v_init); v_esc = ((||) f1.v_esc f2.v_esc) }

(** val cvou_is_included : cval_or_uninit -> cval_or_uninit -> bool **)

let cvou_is_included v1 v2 =
  (&&) (flags_is_included v1.cvou_flags v2.cvou_flags)
    (cv_is_included v1.cvou_val v2.cvou_val)

(** val cvou_join :
    Zarith_shim.z -> cval_or_uninit -> cval_or_uninit -> cval_or_uninit **)

let cvou_join sc v1 v2 =
  { cvou_flags = (flags_join v1.cvou_flags v2.cvou_flags); cvou_val =
    (cv_join sc v1.cvou_val v2.cvou_val) }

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

(** val am_map :
    (Zarith_shim.z -> 'a1 -> 'a2) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list **)

let am_map f m =
  am_filter_map (fun k v -> Some (f k v)) m

(** val init_sc : Zarith_shim.z **)

let init_sc =
  default_small_cardinal

type base_id0 = base_id

(** val base_null0 : base_id0 **)

let base_null0 =
  base_null

type base_set0 = base_set

(** val bs_empty : base_set0 **)

let bs_empty =
  BSFin []

(** val bs_singleton : base_id0 -> base_set0 **)

let bs_singleton b =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b then BSFin (b :: []) else BSFin []

(** val bs_mem_b : base_id0 -> base_set0 -> bool **)

let bs_mem_b b = function
| BSTop -> Zarith_shim.z_ltb Zarith_shim.z_zero b
| BSFin l -> sorted_mem_b b l

(** val bs_union0 : base_set0 -> base_set0 -> base_set0 **)

let bs_union0 s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (sorted_union l1 l2))

(** val bs_add : base_id0 -> base_set0 -> base_set0 **)

let bs_add b s =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b
  then (match s with
        | BSTop -> BSTop
        | BSFin l -> BSFin (sorted_insert b l))
  else s

(** val bs_remove_list : base_id0 list -> base_set0 -> base_set0 **)

let bs_remove_list rm = function
| BSTop -> BSTop
| BSFin l -> BSFin (fold_right sorted_remove l rm)

(** val bs_of_list : base_id0 list -> base_set0 **)

let bs_of_list l =
  fold_right bs_add bs_empty l

type abs_cell = cval_or_uninit

(** val cell_bottom : abs_cell **)

let cell_bottom =
  cvou_bottom

(** val cell_uninit : abs_cell **)

let cell_uninit =
  cvou_uninitialized

(** val cell_zero : abs_cell **)

let cell_zero =
  cvou_zero

(** val cell_top : abs_cell **)

let cell_top =
  cvou_top

(** val cell_byte : Zarith_shim.z -> abs_cell **)

let cell_byte n0 =
  { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap
    ((base_null0, (ISet
    ((Zarith_shim.z_fmod n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))) :: []))) :: [])) }

(** val cell_byte_range : Zarith_shim.z -> Zarith_shim.z -> abs_cell **)

let cell_byte_range lo hi =
  if Zarith_shim.z_ltb hi lo
  then cell_bottom
  else if Zarith_shim.z_eqb lo hi
       then { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap
              ((base_null0, (ISet (lo :: []))) :: [])) }
       else { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap
              ((base_null0, (ITop { min = (Some lo); max = (Some hi); rem =
              Zarith_shim.z_zero; modu = Zarith_shim.z_one })) :: [])) }

(** val cell_top_byte : abs_cell **)

let cell_top_byte =
  cell_byte_range Zarith_shim.z_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val cell_ptr : base_id0 -> Zarith_shim.z -> abs_cell **)

let cell_ptr b ofs =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b
  then { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap ((b,
         (ISet (ofs :: []))) :: [])) }
  else cell_zero

(** val cell_garbled : base_set0 -> abs_cell **)

let cell_garbled bs =
  { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVTop (bs,
    Zarith_shim.z_zero)) }

(** val cell_join : abs_cell -> abs_cell -> abs_cell **)

let cell_join c1 c2 =
  cvou_join init_sc c1 c2

(** val cval_mentions_base : base_id0 -> cval -> bool **)

let cval_mentions_base b cv =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b
  then (match cv with
        | CVTop (bs, _) ->
          (match bs with
           | BSTop -> true
           | BSFin l -> sorted_mem_b b l)
        | CVMap m ->
          (match map_lookup b m with
           | Some _ -> true
           | None -> false))
  else false

(** val cell_mentions_base : base_id0 -> abs_cell -> bool **)

let cell_mentions_base b c =
  cval_mentions_base b c.cvou_val

(** val cval_mentions_any : base_id0 list -> cval -> bool **)

let cval_mentions_any bs cv =
  existsb (fun b -> cval_mentions_base b cv) bs

(** val cell_mentions_any : base_id0 list -> abs_cell -> bool **)

let cell_mentions_any bs c =
  cval_mentions_any bs c.cvou_val

(** val cval_remove_base : base_id0 -> cval -> cval **)

let cval_remove_base b cv =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b
  then (match cv with
        | CVTop (bs, org) ->
          (match bs with
           | BSTop -> CVTop (BSTop, org)
           | BSFin l -> CVTop ((BSFin (sorted_remove b l)), org))
        | CVMap m -> CVMap (am_remove b m))
  else cv

(** val cval_remove_bases : base_id0 list -> cval -> cval **)

let cval_remove_bases rm cv =
  fold_right cval_remove_base cv rm

(** val cell_mark_escaping : base_id0 list -> abs_cell -> abs_cell **)

let cell_mark_escaping rm c =
  if cell_mentions_any rm c
  then let fl = c.cvou_flags in
       { cvou_flags = { v_init = fl.v_init; v_esc = true }; cvou_val =
       (cval_remove_bases rm c.cvou_val) }
  else c

type c_type =
| CTScalar of Zarith_shim.z * bool
| CTFloat of Zarith_shim.z
| CTPtr of c_type * bool
| CTVoidPtr
| CTFunPtr
| CTArray of c_type * Zarith_shim.z
| CTStruct of Zarith_shim.z * c_field_list
| CTUnion of Zarith_shim.z * c_member_list
| CTQual of bool * bool * c_type
and c_field_list =
| CFNil
| CFCons of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * bool * c_type
   * c_field_list
and c_member_list =
| CMNil
| CMCons of Zarith_shim.z * c_type * c_member_list

(** val c_type_size : Zarith_shim.z -> c_type -> Zarith_shim.z **)

let rec c_type_size ptr_sz = function
| CTScalar (sz, _) -> Zarith_shim.z_max Zarith_shim.z_zero sz
| CTFloat sz -> Zarith_shim.z_max Zarith_shim.z_zero sz
| CTArray (elem, len) ->
  Zarith_shim.z_max Zarith_shim.z_zero
    (Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero len)
      (c_type_size ptr_sz elem))
| CTStruct (total_sz, _) -> Zarith_shim.z_max Zarith_shim.z_zero total_sz
| CTUnion (total_sz, _) -> Zarith_shim.z_max Zarith_shim.z_zero total_sz
| CTQual (_, _, inner) -> c_type_size ptr_sz inner
| _ -> Zarith_shim.z_max Zarith_shim.z_zero ptr_sz

(** val c_type_is_volatile : c_type -> bool **)

let rec c_type_is_volatile = function
| CTQual (_, vol, inner) -> (||) vol (c_type_is_volatile inner)
| _ -> false

(** val c_type_has_volatile : c_type -> bool **)

let rec c_type_has_volatile = function
| CTArray (elem, _) -> c_type_has_volatile elem
| CTStruct (_, fields) -> c_fields_have_volatile fields
| CTUnion (_, members) -> c_members_have_volatile members
| CTQual (_, vol, inner) -> (||) vol (c_type_has_volatile inner)
| _ -> false

(** val c_fields_have_volatile : c_field_list -> bool **)

and c_fields_have_volatile = function
| CFNil -> false
| CFCons (_, _, _, _, ft, rest) ->
  (||) (c_type_has_volatile ft) (c_fields_have_volatile rest)

(** val c_members_have_volatile : c_member_list -> bool **)

and c_members_have_volatile = function
| CMNil -> false
| CMCons (_, mt, rest) ->
  (||) (c_type_has_volatile mt) (c_members_have_volatile rest)

(** val c_type_is_fully_arithmetic : c_type -> bool **)

let rec c_type_is_fully_arithmetic = function
| CTScalar (_, _) -> true
| CTFloat _ -> true
| CTArray (elem, _) -> c_type_is_fully_arithmetic elem
| CTStruct (_, fields) -> c_fields_fully_arith fields
| CTUnion (_, members) -> c_members_fully_arith members
| CTQual (_, _, inner) -> c_type_is_fully_arithmetic inner
| _ -> false

(** val c_fields_fully_arith : c_field_list -> bool **)

and c_fields_fully_arith = function
| CFNil -> true
| CFCons (_, _, _, _, ft, rest) ->
  (&&) (c_type_is_fully_arithmetic ft) (c_fields_fully_arith rest)

(** val c_members_fully_arith : c_member_list -> bool **)

and c_members_fully_arith = function
| CMNil -> true
| CMCons (_, mt, rest) ->
  (&&) (c_type_is_fully_arithmetic mt) (c_members_fully_arith rest)

(** val c_type_is_const : c_type -> bool **)

let rec c_type_is_const = function
| CTQual (cst, _, inner) -> (||) cst (c_type_is_const inner)
| _ -> false

(** val c_type_unqual : c_type -> c_type **)

let rec c_type_unqual t = match t with
| CTQual (_, _, inner) -> c_type_unqual inner
| _ -> t

type c_init =
| CIZero
| CIPadding
| CIInt of Zarith_shim.z * Zarith_shim.z
| CIBitfield of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIPtr of base_id0 * Zarith_shim.z * Zarith_shim.z
| CIString of Zarith_shim.z list * Zarith_shim.z
| CICompound of c_init_list
| CIUnion of Zarith_shim.z * Zarith_shim.z * c_init * bool
| CIOpaque of abs_cell * Zarith_shim.z
and c_init_list =
| CINil
| CICons of Zarith_shim.z * c_init * c_init_list

type glob_decl = { gd_base : base_id0; gd_size : Zarith_shim.z;
                   gd_type : c_type; gd_readonly : bool; gd_volatile : 
                   bool; gd_extern : bool; gd_fc_mutable : bool;
                   gd_init : c_init option; gd_has_explicit_init : bool }

type padding_mode =
| PadInit
| PadUninit
| PadMaybeInit

type special_float_mode =
| SFAll
| SFNoNan
| SFFinite

type init_cfg = { ic_le : bool; ic_ptr_size : Zarith_shim.z;
                  ic_context_depth : Zarith_shim.z;
                  ic_context_width : Zarith_shim.z; ic_valid_pointers : 
                  bool; ic_alloc_returns_null : bool;
                  ic_padding_mode : padding_mode;
                  ic_special_float : special_float_mode;
                  ic_initialized_locals : bool }

(** val default_init_cfg : init_cfg **)

let default_init_cfg =
  { ic_le = true; ic_ptr_size = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))); ic_context_depth =
    (Zarith_shim.z_2p Zarith_shim.z_one); ic_context_width = (Zarith_shim.z_2p
    Zarith_shim.z_one); ic_valid_pointers = false; ic_alloc_returns_null =
    true; ic_padding_mode = PadInit; ic_special_float = SFFinite;
    ic_initialized_locals = false }

type base_kind =
| BKGlobal
| BKFormal
| BKLibTarget
| BKLocal of Zarith_shim.z
| BKDynamic

type block_mem = { bm_size : Zarith_shim.z; bm_default : abs_cell;
                   bm_bytes : (Zarith_shim.z * abs_cell) list;
                   bm_readonly : bool; bm_volatile : bool;
                   bm_kind : base_kind; bm_live : bool }

type call_frame = { cf_id : Zarith_shim.z;
                    cf_formals : (base_id0 * Zarith_shim.z) list;
                    cf_blocks : (base_id0 * Zarith_shim.z) list list }

type init_state = { st_next_base : Zarith_shim.z;
                    st_blocks : (base_id0 * block_mem) list;
                    st_frames : call_frame list; st_clob : base_set0;
                    st_bottom : bool }

(** val empty_init_state : init_state **)

let empty_init_state =
  { st_next_base = Zarith_shim.z_one; st_blocks = []; st_frames = [];
    st_clob = bs_empty; st_bottom = false }

(** val block_raw_byte : block_mem -> Zarith_shim.z -> abs_cell **)

let block_raw_byte bm q =
  match am_find q bm.bm_bytes with
  | Some c -> c
  | None -> bm.bm_default

(** val block_read_byte : block_mem -> Zarith_shim.z -> abs_cell **)

let block_read_byte bm q =
  if bm.bm_volatile then cell_top_byte else block_raw_byte bm q

(** val block_write_byte_strong :
    Zarith_shim.z -> abs_cell -> block_mem -> block_mem **)

let block_write_byte_strong q c bm =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero q)
       (Zarith_shim.z_ltb q bm.bm_size)
  then { bm_size = bm.bm_size; bm_default = bm.bm_default; bm_bytes =
         (am_add q c bm.bm_bytes); bm_readonly = bm.bm_readonly; bm_volatile =
         bm.bm_volatile; bm_kind = bm.bm_kind; bm_live = bm.bm_live }
  else bm

(** val block_write_byte_weak :
    Zarith_shim.z -> abs_cell -> block_mem -> block_mem **)

let block_write_byte_weak q c bm =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero q)
       (Zarith_shim.z_ltb q bm.bm_size)
  then let old = block_raw_byte bm q in
       { bm_size = bm.bm_size; bm_default = bm.bm_default; bm_bytes =
       (am_add q (cell_join old c) bm.bm_bytes); bm_readonly = bm.bm_readonly;
       bm_volatile = bm.bm_volatile; bm_kind = bm.bm_kind; bm_live =
       bm.bm_live }
  else bm

(** val state_find_block : base_id0 -> init_state -> block_mem option **)

let state_find_block b st =
  am_find b st.st_blocks

(** val state_read_raw :
    init_state -> base_id0 -> Zarith_shim.z -> abs_cell **)

let state_read_raw st b q =
  match state_find_block b st with
  | Some bm -> block_raw_byte bm q
  | None -> cell_top

(** val state_read_byte :
    init_state -> base_id0 -> Zarith_shim.z -> abs_cell **)

let state_read_byte st b q =
  match state_find_block b st with
  | Some bm -> block_read_byte bm q
  | None -> cell_top

(** val frame_local_ids : call_frame -> base_id0 list **)

let frame_local_ids cf =
  app (map fst cf.cf_formals) (concat (map (map fst) cf.cf_blocks))

(** val all_active_locals : init_state -> base_id0 list **)

let all_active_locals st =
  concat (map frame_local_ids st.st_frames)

(** val byte_of_int_le : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let byte_of_int_le v i =
  Zarith_shim.z_fmod
    (Zarith_shim.z_shiftr v
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) i))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))

(** val byte_of_int_be :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let byte_of_int_be sz v i =
  Zarith_shim.z_fmod
    (Zarith_shim.z_shiftr v
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))
        (Zarith_shim.z_sub (Zarith_shim.z_sub sz Zarith_shim.z_one) i)))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))

(** val encode_int_bytes_aux :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
    Zarith_shim.z list **)

let rec encode_int_bytes_aux le sz v i n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n' ->
    let b = if le then byte_of_int_le v i else byte_of_int_be sz v i in
    b :: (encode_int_bytes_aux le sz v (Zarith_shim.z_add i Zarith_shim.z_one)
           n'))
    n0

(** val encode_int_bytes :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let encode_int_bytes le sz v =
  encode_int_bytes_aux le (Zarith_shim.z_max Zarith_shim.z_zero sz) v
    Zarith_shim.z_zero
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      (Zarith_shim.z_max Zarith_shim.z_zero sz))

(** val block_write_bytes_list :
    Zarith_shim.z -> Zarith_shim.z list -> block_mem -> block_mem **)

let rec block_write_bytes_list ofs bs bm =
  match bs with
  | [] -> bm
  | b :: rest ->
    block_write_bytes_list (Zarith_shim.z_add ofs Zarith_shim.z_one) rest
      (block_write_byte_strong ofs (cell_byte b) bm)

(** val block_fill_cells_nat :
    Zarith_shim.z -> abs_cell -> int -> block_mem -> block_mem **)

let rec block_fill_cells_nat ofs c n0 bm =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> bm)
    (fun n' ->
    block_fill_cells_nat (Zarith_shim.z_add ofs Zarith_shim.z_one) c n'
      (block_write_byte_strong ofs c bm))
    n0

(** val block_fill_cells :
    Zarith_shim.z -> Zarith_shim.z -> abs_cell -> block_mem -> block_mem **)

let block_fill_cells ofs sz c bm =
  block_fill_cells_nat ofs c
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      (Zarith_shim.z_max Zarith_shim.z_zero sz))
    bm

(** val byte_set_bit :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z **)

let byte_set_bit old_byte bi bit =
  let mask0 = Zarith_shim.z_shiftl Zarith_shim.z_one bi in
  if bit
  then Zarith_shim.z_fmod (Zarith_shim.z_lor old_byte mask0) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  else Zarith_shim.z_fmod
         (Zarith_shim.z_land old_byte
           (Zarith_shim.z_lxor (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
             mask0))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))

(** val cell_set_bit : abs_cell -> Zarith_shim.z -> bool -> abs_cell **)

let cell_set_bit c bi bit =
  let { cvou_flags = cvou_flags0; cvou_val = cvou_val0 } = c in
  let { v_init = v_init0; v_esc = v_esc0 } = cvou_flags0 in
  if v_init0
  then if v_esc0
       then cell_join c cell_top_byte
       else (match cvou_val0 with
             | CVTop (_, _) -> cell_join c cell_top_byte
             | CVMap m ->
               (match m with
                | [] -> cell_join c cell_top_byte
                | p :: l ->
                  let (b0, i) = p in
                  (match i with
                   | ISet s ->
                     (match s with
                      | [] -> cell_join c cell_top_byte
                      | n0 :: l0 ->
                        (match l0 with
                         | [] ->
                           (match l with
                            | [] ->
                              if Zarith_shim.z_eqb b0 base_null0
                              then cell_byte (byte_set_bit n0 bi bit)
                              else cell_join c cell_top_byte
                            | _ :: _ -> cell_join c cell_top_byte)
                         | _ :: _ -> cell_join c cell_top_byte))
                   | _ -> cell_join c cell_top_byte)))
  else cell_join c cell_top_byte

(** val write_bitfield_aux :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> int -> block_mem -> block_mem **)

let rec write_bitfield_aux le start_bit bit_width val0 k n0 bm =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> bm)
    (fun n' ->
    let gb = Zarith_shim.z_add start_bit k in
    let q =
      Zarith_shim.z_fdiv gb (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))
    in
    let bi =
      if le
      then Zarith_shim.z_fmod gb (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one)))
      else Zarith_shim.z_sub (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             Zarith_shim.z_one))
             (Zarith_shim.z_fmod gb (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one))))
    in
    let bit =
      (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
        val0
        (if le
         then k
         else Zarith_shim.z_sub
                (Zarith_shim.z_sub bit_width Zarith_shim.z_one) k)
    in
    let old = block_raw_byte bm q in
    let bm' = block_write_byte_strong q (cell_set_bit old bi bit) bm in
    write_bitfield_aux le start_bit bit_width val0
      (Zarith_shim.z_add k Zarith_shim.z_one) n' bm')
    n0

(** val write_bitfield :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> block_mem -> block_mem **)

let write_bitfield le base_byte_ofs bit_ofs bit_width val0 bm =
  if Zarith_shim.z_leb bit_width Zarith_shim.z_zero
  then bm
  else write_bitfield_aux le
         (Zarith_shim.z_add
           (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))) base_byte_ofs)
           bit_ofs)
         bit_width val0 Zarith_shim.z_zero
         ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
           bit_width)
         bm

(** val padding_default_cell : padding_mode -> abs_cell **)

let padding_default_cell = function
| PadInit -> cell_zero
| PadUninit -> cell_uninit
| PadMaybeInit -> cell_join cell_zero cell_uninit

(** val apply_volatile_overlay :
    Zarith_shim.z -> Zarith_shim.z -> c_type -> block_mem -> block_mem **)

let rec apply_volatile_overlay ptr_sz base_ofs t bm =
  match t with
  | CTArray (elem, len) ->
    if c_type_has_volatile elem
    then block_fill_cells base_ofs
           (Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero len)
             (c_type_size ptr_sz elem))
           cell_top_byte bm
    else bm
  | CTStruct (_, fields) -> apply_volatile_fields ptr_sz base_ofs fields bm
  | CTUnion (_, members) -> apply_volatile_members ptr_sz base_ofs members bm
  | CTQual (_, is_volatile, inner) ->
    if is_volatile
    then block_fill_cells base_ofs (c_type_size ptr_sz inner) cell_top_byte bm
    else apply_volatile_overlay ptr_sz base_ofs inner bm
  | _ -> bm

(** val apply_volatile_fields :
    Zarith_shim.z -> Zarith_shim.z -> c_field_list -> block_mem -> block_mem **)

and apply_volatile_fields ptr_sz base_ofs fs bm =
  match fs with
  | CFNil -> bm
  | CFCons (bofs, _, _, _, ft, rest) ->
    let bm1 =
      apply_volatile_overlay ptr_sz (Zarith_shim.z_add base_ofs bofs) ft bm
    in
    apply_volatile_fields ptr_sz base_ofs rest bm1

(** val apply_volatile_members :
    Zarith_shim.z -> Zarith_shim.z -> c_member_list -> block_mem -> block_mem **)

and apply_volatile_members ptr_sz base_ofs ms bm =
  match ms with
  | CMNil -> bm
  | CMCons (_, mt, rest) ->
    let bm1 = apply_volatile_overlay ptr_sz base_ofs mt bm in
    apply_volatile_members ptr_sz base_ofs rest bm1

(** val apply_c_init :
    init_cfg -> Zarith_shim.z -> c_init -> block_mem -> block_mem **)

let rec apply_c_init cfg base_ofs init bm =
  match init with
  | CIInt (sz, val0) ->
    block_write_bytes_list base_ofs (encode_int_bytes cfg.ic_le sz val0) bm
  | CIBitfield (bit_ofs, bit_width, val0) ->
    write_bitfield cfg.ic_le base_ofs bit_ofs bit_width val0 bm
  | CIPtr (target_base, ofs, ptr_sz) ->
    block_fill_cells base_ofs ptr_sz (cell_ptr target_base ofs) bm
  | CIString (bytes, total_len) ->
    let written =
      (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        (length bytes)
    in
    let bm1 = block_write_bytes_list base_ofs bytes bm in
    let rem0 =
      Zarith_shim.z_max Zarith_shim.z_zero
        (Zarith_shim.z_sub total_len written)
    in
    block_fill_cells (Zarith_shim.z_add base_ofs written) rem0 cell_zero bm1
  | CICompound elems -> apply_c_init_list cfg base_ofs elems bm
  | CIUnion (total_sz, active_sz, active_init, zero_tail) ->
    let bm1 = apply_c_init cfg base_ofs active_init bm in
    let tail_sz =
      Zarith_shim.z_max Zarith_shim.z_zero
        (Zarith_shim.z_sub total_sz active_sz)
    in
    let tail_cell =
      if zero_tail
      then cell_zero
      else padding_default_cell cfg.ic_padding_mode
    in
    block_fill_cells (Zarith_shim.z_add base_ofs active_sz) tail_sz tail_cell
      bm1
  | CIOpaque (cell, sz) -> block_fill_cells base_ofs sz cell bm
  | _ -> bm

(** val apply_c_init_list :
    init_cfg -> Zarith_shim.z -> c_init_list -> block_mem -> block_mem **)

and apply_c_init_list cfg base_ofs elems bm =
  match elems with
  | CINil -> bm
  | CICons (elem_ofs, elem_init, rest) ->
    let bm1 =
      apply_c_init cfg (Zarith_shim.z_add base_ofs elem_ofs) elem_init bm
    in
    apply_c_init_list cfg base_ofs rest bm1

(** val init_global_block : init_cfg -> glob_decl -> block_mem **)

let init_global_block cfg gd =
  let sz = Zarith_shim.z_max Zarith_shim.z_zero gd.gd_size in
  let vol = (||) gd.gd_volatile (c_type_is_volatile gd.gd_type) in
  let ro = (||) gd.gd_readonly (c_type_is_const gd.gd_type) in
  let def_cell =
    if vol
    then cell_top_byte
    else (match gd.gd_init with
          | Some _ -> padding_default_cell cfg.ic_padding_mode
          | None -> cell_zero)
  in
  let bm0 = { bm_size = sz; bm_default = def_cell; bm_bytes = [];
    bm_readonly = ro; bm_volatile = vol; bm_kind = BKGlobal; bm_live = true }
  in
  if vol
  then bm0
  else let bm1 =
         match gd.gd_init with
         | Some init -> apply_c_init cfg Zarith_shim.z_zero init bm0
         | None -> bm0
       in
       if c_type_has_volatile gd.gd_type
       then apply_volatile_overlay cfg.ic_ptr_size Zarith_shim.z_zero
              gd.gd_type bm1
       else bm1

(** val init_global : init_cfg -> glob_decl -> init_state -> init_state **)

let init_global cfg gd st =
  if st.st_bottom
  then st
  else if Zarith_shim.z_ltb Zarith_shim.z_zero gd.gd_base
       then let bm = init_global_block cfg gd in
            let next' =
              Zarith_shim.z_max st.st_next_base
                (Zarith_shim.z_add gd.gd_base Zarith_shim.z_one)
            in
            let blocks' = am_add gd.gd_base bm st.st_blocks in
            let clob' =
              match st.st_frames with
              | [] -> st.st_clob
              | _ :: _ -> bs_add gd.gd_base st.st_clob
            in
            { st_next_base = next'; st_blocks = blocks'; st_frames =
            st.st_frames; st_clob = clob'; st_bottom = false }
       else st

(** val init_globals :
    init_cfg -> glob_decl list -> init_state -> init_state **)

let rec init_globals cfg gds st =
  match gds with
  | [] -> st
  | gd :: rest -> init_globals cfg rest (init_global cfg gd st)

(** val init_program : init_cfg -> glob_decl list -> init_state **)

let init_program cfg gds =
  init_globals cfg gds empty_init_state

(** val lib_entry_fval32 : special_float_mode -> fval **)

let lib_entry_fval32 = function
| SFAll ->
  top0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
| SFNoNan ->
  FItv
    ((flt_neg_inf (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))),
    (flt_pos_inf (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))),
    false)
| SFFinite ->
  top_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))

(** val lib_entry_fval64 : special_float_mode -> fval **)

let lib_entry_fval64 = function
| SFAll ->
  top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
| SFNoNan ->
  FItv
    ((flt_neg_inf (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))),
    (flt_pos_inf (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))),
    false)
| SFFinite ->
  top_finite (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val lib_entry_float_cell :
    special_float_mode -> Zarith_shim.z -> abs_cell **)

let lib_entry_float_cell sf sz =
  if Zarith_shim.z_eqb sz (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))
  then { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap
         ((base_null0, (IFloat32 (lib_entry_fval32 sf))) :: [])) }
  else if Zarith_shim.z_eqb sz (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))
       then { cvou_flags = { v_init = true; v_esc = false }; cvou_val = (CVMap
              ((base_null0, (IFloat64 (lib_entry_fval64 sf))) :: [])) }
       else cell_top_byte

(** val is_fully_const : glob_decl -> bool **)

let is_fully_const gd =
  (&&)
    ((&&)
      ((&&) ((||) gd.gd_readonly (c_type_is_const gd.gd_type))
        (negb gd.gd_fc_mutable))
      (negb gd.gd_extern))
    (negb ((||) gd.gd_volatile (c_type_has_volatile gd.gd_type)))

(** val lib_entry_padding_cell : padding_mode -> abs_cell **)

let lib_entry_padding_cell = function
| PadInit -> cell_top_byte
| PadUninit -> cell_uninit
| PadMaybeInit -> cell_join cell_top_byte cell_uninit

(** val state_alloc_lib_target :
    block_mem -> init_state -> base_id0 * init_state **)

let state_alloc_lib_target bm st =
  let b = st.st_next_base in
  let blocks' = am_add b bm st.st_blocks in
  let clob' =
    match st.st_frames with
    | [] -> st.st_clob
    | _ :: _ -> bs_add b st.st_clob
  in
  (b, { st_next_base = (Zarith_shim.z_add b Zarith_shim.z_one); st_blocks =
  blocks'; st_frames = st.st_frames; st_clob = clob'; st_bottom =
  st.st_bottom })

(** val lib_entry_summary_cell : init_cfg -> c_type -> abs_cell **)

let lib_entry_summary_cell cfg t =
  match c_type_unqual t with
  | CTScalar (_, _) -> cell_top_byte
  | CTFloat sz -> lib_entry_float_cell cfg.ic_special_float sz
  | CTFunPtr -> cell_zero
  | _ ->
    if c_type_is_fully_arithmetic t then cell_top_byte else cell_garbled BSTop

(** val iter_idx_nat :
    (Zarith_shim.z -> block_mem -> init_state -> block_mem * init_state) ->
    Zarith_shim.z -> int -> block_mem -> init_state -> block_mem * init_state **)

let rec iter_idx_nat step idx n0 bm st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (bm, st))
    (fun n' ->
    let (bm', st') = step idx bm st in
    iter_idx_nat step (Zarith_shim.z_add idx Zarith_shim.z_one) n' bm' st')
    n0

(** val lib_entry_init_type_rec :
    (c_type -> Zarith_shim.z -> block_mem -> init_state ->
    block_mem * init_state) option -> init_cfg -> c_type -> Zarith_shim.z ->
    block_mem -> init_state -> block_mem * init_state **)

let rec lib_entry_init_type_rec rec_ptr cfg t bo bm0 st0 =
  let ptr_sz = Zarith_shim.z_max Zarith_shim.z_zero cfg.ic_ptr_size in
  let width = Zarith_shim.z_max Zarith_shim.z_one cfg.ic_context_width in
  (match t with
   | CTScalar (sz, _) -> ((block_fill_cells bo sz cell_top_byte bm0), st0)
   | CTFloat sz ->
     ((block_fill_cells bo sz (lib_entry_float_cell cfg.ic_special_float sz)
        bm0),
       st0)
   | CTPtr (target, target_const) ->
     (match rec_ptr with
      | Some step_tgt ->
        let elem_sz =
          Zarith_shim.z_max Zarith_shim.z_one (c_type_size ptr_sz target)
        in
        let tgt_sz = Zarith_shim.z_mul width elem_sz in
        let tgt_vol = c_type_is_volatile target in
        let tgt_def = lib_entry_padding_cell cfg.ic_padding_mode in
        let tgt_bm0 = { bm_size = tgt_sz; bm_default = tgt_def; bm_bytes = [];
          bm_readonly = target_const; bm_volatile = tgt_vol; bm_kind =
          BKLibTarget; bm_live = true }
        in
        let (tgt_bm1, st1) =
          iter_idx_nat (fun idx bma sta ->
            step_tgt target (Zarith_shim.z_mul idx elem_sz) bma sta)
            Zarith_shim.z_zero
            ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
              width)
            tgt_bm0 st0
        in
        let (b_tgt, st2) = state_alloc_lib_target tgt_bm1 st1 in
        let pcell =
          if cfg.ic_valid_pointers
          then cell_ptr b_tgt Zarith_shim.z_zero
          else cell_join cell_zero (cell_ptr b_tgt Zarith_shim.z_zero)
        in
        ((block_fill_cells bo ptr_sz pcell bm0), st2)
      | None -> ((block_fill_cells bo ptr_sz (cell_garbled BSTop) bm0), st0))
   | CTVoidPtr ->
     let tgt_bm = { bm_size = width; bm_default = (cell_garbled BSTop);
       bm_bytes = []; bm_readonly = false; bm_volatile = false; bm_kind =
       BKLibTarget; bm_live = true }
     in
     let (b_tgt, st1) = state_alloc_lib_target tgt_bm st0 in
     let pcell =
       if cfg.ic_valid_pointers
       then cell_garbled (bs_singleton b_tgt)
       else cell_join cell_zero (cell_garbled (bs_singleton b_tgt))
     in
     ((block_fill_cells bo ptr_sz pcell bm0), st1)
   | CTFunPtr -> ((block_fill_cells bo ptr_sz cell_zero bm0), st0)
   | CTArray (elem, len) ->
     if Zarith_shim.z_leb len Zarith_shim.z_zero
     then (bm0, st0)
     else let elem_sz = c_type_size ptr_sz elem in
          let precise = Zarith_shim.z_min len width in
          let (bm1, st1) =
            iter_idx_nat (fun idx bma sta ->
              lib_entry_init_type_rec rec_ptr cfg elem
                (Zarith_shim.z_add bo (Zarith_shim.z_mul idx elem_sz)) bma sta)
              Zarith_shim.z_zero
              ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                precise)
              bm0 st0
          in
          let tail_bytes =
            Zarith_shim.z_max Zarith_shim.z_zero
              (Zarith_shim.z_mul (Zarith_shim.z_sub len precise) elem_sz)
          in
          if Zarith_shim.z_ltb Zarith_shim.z_zero tail_bytes
          then ((block_fill_cells
                  (Zarith_shim.z_add bo (Zarith_shim.z_mul precise elem_sz))
                  tail_bytes (lib_entry_summary_cell cfg elem) bm1),
                 st1)
          else (bm1, st1)
   | CTStruct (_, fields) ->
     lib_entry_init_fields_rec rec_ptr cfg fields bo bm0 st0
   | CTUnion (total_sz, _) ->
     let ucell =
       if c_type_is_fully_arithmetic t
       then cell_top_byte
       else cell_garbled BSTop
     in
     ((block_fill_cells bo total_sz ucell bm0), st0)
   | CTQual (_, _, inner) ->
     lib_entry_init_type_rec rec_ptr cfg inner bo bm0 st0)

(** val lib_entry_init_fields_rec :
    (c_type -> Zarith_shim.z -> block_mem -> init_state ->
    block_mem * init_state) option -> init_cfg -> c_field_list ->
    Zarith_shim.z -> block_mem -> init_state -> block_mem * init_state **)

and lib_entry_init_fields_rec rec_ptr cfg fs bo bm0 st0 =
  match fs with
  | CFNil -> (bm0, st0)
  | CFCons (fofs, _, bw, is_bf, ft, rest) ->
    if (&&) is_bf (Zarith_shim.z_leb bw Zarith_shim.z_zero)
    then lib_entry_init_fields_rec rec_ptr cfg rest bo bm0 st0
    else let (bm1, st1) =
           lib_entry_init_type_rec rec_ptr cfg ft (Zarith_shim.z_add bo fofs)
             bm0 st0
         in
         lib_entry_init_fields_rec rec_ptr cfg rest bo bm1 st1

(** val lib_entry_init_type :
    int -> init_cfg -> c_type -> Zarith_shim.z -> block_mem -> init_state ->
    block_mem * init_state **)

let rec lib_entry_init_type fuel cfg t base_ofs bm st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> lib_entry_init_type_rec None cfg t base_ofs bm st)
    (fun fuel' ->
    lib_entry_init_type_rec (Some (lib_entry_init_type fuel' cfg)) cfg t
      base_ofs bm st)
    fuel

(** val lib_entry_depth_fuel : init_cfg -> int **)

let lib_entry_depth_fuel cfg =
  (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
    (Zarith_shim.z_max Zarith_shim.z_zero cfg.ic_context_depth)

(** val lib_entry_init_global :
    init_cfg -> glob_decl -> init_state -> init_state **)

let lib_entry_init_global cfg gd st =
  if st.st_bottom
  then st
  else if Zarith_shim.z_ltb Zarith_shim.z_zero gd.gd_base
       then if is_fully_const gd
            then init_global cfg gd st
            else let sz = Zarith_shim.z_max Zarith_shim.z_zero gd.gd_size in
                 let vol = (||) gd.gd_volatile (c_type_is_volatile gd.gd_type)
                 in
                 let ro =
                   (&&) ((||) gd.gd_readonly (c_type_is_const gd.gd_type))
                     (negb gd.gd_fc_mutable)
                 in
                 let def_cell =
                   if vol
                   then cell_top_byte
                   else lib_entry_padding_cell cfg.ic_padding_mode
                 in
                 let bm0 = { bm_size = sz; bm_default = def_cell; bm_bytes =
                   []; bm_readonly = ro; bm_volatile = vol; bm_kind =
                   BKGlobal; bm_live = true }
                 in
                 let (bm1, st1) =
                   if vol
                   then (bm0, st)
                   else lib_entry_init_type (lib_entry_depth_fuel cfg) cfg
                          gd.gd_type Zarith_shim.z_zero bm0 st
                 in
                 let next' =
                   Zarith_shim.z_max st1.st_next_base
                     (Zarith_shim.z_add gd.gd_base Zarith_shim.z_one)
                 in
                 let blocks' = am_add gd.gd_base bm1 st1.st_blocks in
                 let clob' =
                   match st1.st_frames with
                   | [] -> st1.st_clob
                   | _ :: _ -> bs_add gd.gd_base st1.st_clob
                 in
                 { st_next_base = next'; st_blocks = blocks'; st_frames =
                 st1.st_frames; st_clob = clob'; st_bottom = false }
       else st

(** val lib_entry_init_globals :
    init_cfg -> glob_decl list -> init_state -> init_state **)

let rec lib_entry_init_globals cfg gds st =
  match gds with
  | [] -> st
  | gd :: rest ->
    lib_entry_init_globals cfg rest (lib_entry_init_global cfg gd st)

type formal_decl = { fd_base : base_id0; fd_size : Zarith_shim.z;
                     fd_type : c_type }

(** val lib_entry_init_formal :
    init_cfg -> formal_decl -> init_state -> init_state **)

let lib_entry_init_formal cfg fd st =
  if st.st_bottom
  then st
  else if Zarith_shim.z_ltb Zarith_shim.z_zero fd.fd_base
       then let sz = Zarith_shim.z_max Zarith_shim.z_zero fd.fd_size in
            let vol = c_type_is_volatile fd.fd_type in
            let def_cell = lib_entry_padding_cell cfg.ic_padding_mode in
            let bm0 = { bm_size = sz; bm_default = def_cell; bm_bytes = [];
              bm_readonly = false; bm_volatile = vol; bm_kind = BKFormal;
              bm_live = true }
            in
            let (bm1, st1) =
              lib_entry_init_type (lib_entry_depth_fuel cfg) cfg fd.fd_type
                Zarith_shim.z_zero bm0 st
            in
            let next' =
              Zarith_shim.z_max st1.st_next_base
                (Zarith_shim.z_add fd.fd_base Zarith_shim.z_one)
            in
            let blocks' = am_add fd.fd_base bm1 st1.st_blocks in
            let clob' =
              match st1.st_frames with
              | [] -> st1.st_clob
              | _ :: _ -> bs_add fd.fd_base st1.st_clob
            in
            { st_next_base = next'; st_blocks = blocks'; st_frames =
            st1.st_frames; st_clob = clob'; st_bottom = false }
       else st

(** val lib_entry_init_formals :
    init_cfg -> formal_decl list -> init_state -> init_state **)

let rec lib_entry_init_formals cfg fds st =
  match fds with
  | [] -> st
  | fd :: rest ->
    lib_entry_init_formals cfg rest (lib_entry_init_formal cfg fd st)

(** val lib_entry_program :
    init_cfg -> glob_decl list -> formal_decl list -> init_state **)

let lib_entry_program cfg gds fds =
  lib_entry_init_formals cfg fds
    (lib_entry_init_globals cfg gds empty_init_state)

(** val cell_is_top_bs : abs_cell -> bool **)

let cell_is_top_bs c =
  match c.cvou_val with
  | CVTop (bs, _) -> (match bs with
                      | BSTop -> true
                      | BSFin _ -> false)
  | CVMap _ -> false

(** val remember_bases_with_locals :
    base_set0 -> abs_cell -> init_state -> base_set0 **)

let remember_bases_with_locals dst_bs v st =
  if (||) (cell_is_top_bs v) (cell_mentions_any (all_active_locals st) v)
  then bs_union0 st.st_clob dst_bs
  else st.st_clob

(** val write_byte_strong :
    base_id0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state **)

let write_byte_strong b_dst q c st =
  if st.st_bottom
  then st
  else (match state_find_block b_dst st with
        | Some bm ->
          if bm.bm_live
          then let bm' = block_write_byte_strong q c bm in
               let blocks' = am_add b_dst bm' st.st_blocks in
               let clob' =
                 remember_bases_with_locals (bs_singleton b_dst) c st
               in
               { st_next_base = st.st_next_base; st_blocks = blocks';
               st_frames = st.st_frames; st_clob = clob'; st_bottom = false }
          else st
        | None -> st)

(** val write_byte_weak :
    base_set0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state **)

let write_byte_weak dst_bs q c st =
  if st.st_bottom
  then st
  else let blocks' =
         am_map (fun b bm ->
           if (&&) bm.bm_live (bs_mem_b b dst_bs)
           then block_write_byte_weak q c bm
           else bm) st.st_blocks
       in
       let clob' = remember_bases_with_locals dst_bs c st in
       { st_next_base = st.st_next_base; st_blocks = blocks'; st_frames =
       st.st_frames; st_clob = clob'; st_bottom = false }

(** val write_range_strong :
    base_id0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> init_state ->
    init_state **)

let write_range_strong b_dst ofs sz c st =
  if st.st_bottom
  then st
  else (match state_find_block b_dst st with
        | Some bm ->
          if bm.bm_live
          then let bm' = block_fill_cells ofs sz c bm in
               let blocks' = am_add b_dst bm' st.st_blocks in
               let clob' =
                 remember_bases_with_locals (bs_singleton b_dst) c st
               in
               { st_next_base = st.st_next_base; st_blocks = blocks';
               st_frames = st.st_frames; st_clob = clob'; st_bottom = false }
          else st
        | None -> st)

(** val block_fill_cells_weak_nat :
    Zarith_shim.z -> abs_cell -> int -> block_mem -> block_mem **)

let rec block_fill_cells_weak_nat ofs c n0 bm =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> bm)
    (fun n' ->
    block_fill_cells_weak_nat (Zarith_shim.z_add ofs Zarith_shim.z_one) c n'
      (block_write_byte_weak ofs c bm))
    n0

(** val block_fill_cells_weak :
    Zarith_shim.z -> Zarith_shim.z -> abs_cell -> block_mem -> block_mem **)

let block_fill_cells_weak ofs sz c bm =
  block_fill_cells_weak_nat ofs c
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      (Zarith_shim.z_max Zarith_shim.z_zero sz))
    bm

(** val memset_bytes :
    base_set0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> bool ->
    init_state -> init_state **)

let memset_bytes dst_bs ofs sz fill_cell strong st =
  if st.st_bottom
  then st
  else let blocks' =
         if strong
         then (match dst_bs with
               | BSTop ->
                 am_map (fun b bm ->
                   if (&&) bm.bm_live (bs_mem_b b dst_bs)
                   then block_fill_cells_weak ofs sz fill_cell bm
                   else bm) st.st_blocks
               | BSFin bs ->
                 (match bs with
                  | [] ->
                    am_map (fun b bm ->
                      if (&&) bm.bm_live (bs_mem_b b dst_bs)
                      then block_fill_cells_weak ofs sz fill_cell bm
                      else bm) st.st_blocks
                  | b_dst :: l ->
                    (match l with
                     | [] ->
                       (match state_find_block b_dst st with
                        | Some bm ->
                          if bm.bm_live
                          then am_add b_dst
                                 (block_fill_cells ofs sz fill_cell bm)
                                 st.st_blocks
                          else st.st_blocks
                        | None -> st.st_blocks)
                     | _ :: _ ->
                       am_map (fun b bm ->
                         if (&&) bm.bm_live (bs_mem_b b dst_bs)
                         then block_fill_cells_weak ofs sz fill_cell bm
                         else bm) st.st_blocks)))
         else am_map (fun b bm ->
                if (&&) bm.bm_live (bs_mem_b b dst_bs)
                then block_fill_cells_weak ofs sz fill_cell bm
                else bm) st.st_blocks
       in
       let clob' = remember_bases_with_locals dst_bs fill_cell st in
       { st_next_base = st.st_next_base; st_blocks = blocks'; st_frames =
       st.st_frames; st_clob = clob'; st_bottom = false }

(** val block_copy_nat :
    block_mem -> Zarith_shim.z -> Zarith_shim.z -> int -> bool -> block_mem ->
    block_mem **)

let rec block_copy_nat src_bm src_ofs dst_ofs n0 strong dst_bm =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> dst_bm)
    (fun n' ->
    let c = block_read_byte src_bm src_ofs in
    let dst_bm' =
      if strong
      then block_write_byte_strong dst_ofs c dst_bm
      else block_write_byte_weak dst_ofs c dst_bm
    in
    block_copy_nat src_bm (Zarith_shim.z_add src_ofs Zarith_shim.z_one)
      (Zarith_shim.z_add dst_ofs Zarith_shim.z_one) n' strong dst_bm')
    n0

(** val copy_bytes :
    base_id0 -> Zarith_shim.z -> base_set0 -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> init_state -> init_state **)

let copy_bytes src_b src_ofs dst_bs dst_ofs sz strong st =
  if st.st_bottom
  then st
  else (match state_find_block src_b st with
        | Some src_bm ->
          if src_bm.bm_live
          then let n0 =
                 (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_max Zarith_shim.z_zero sz)
               in
               let blocks' =
                 if strong
                 then (match dst_bs with
                       | BSTop ->
                         am_map (fun b bm ->
                           if (&&) bm.bm_live (bs_mem_b b dst_bs)
                           then block_copy_nat src_bm src_ofs dst_ofs n0 false
                                  bm
                           else bm) st.st_blocks
                       | BSFin bs ->
                         (match bs with
                          | [] ->
                            am_map (fun b bm ->
                              if (&&) bm.bm_live (bs_mem_b b dst_bs)
                              then block_copy_nat src_bm src_ofs dst_ofs n0
                                     false bm
                              else bm) st.st_blocks
                          | b_dst :: l ->
                            (match l with
                             | [] ->
                               (match state_find_block b_dst st with
                                | Some dst_bm ->
                                  if dst_bm.bm_live
                                  then am_add b_dst
                                         (block_copy_nat src_bm src_ofs
                                           dst_ofs n0 true dst_bm)
                                         st.st_blocks
                                  else st.st_blocks
                                | None -> st.st_blocks)
                             | _ :: _ ->
                               am_map (fun b bm ->
                                 if (&&) bm.bm_live (bs_mem_b b dst_bs)
                                 then block_copy_nat src_bm src_ofs dst_ofs n0
                                        false bm
                                 else bm) st.st_blocks)))
                 else am_map (fun b bm ->
                        if (&&) bm.bm_live (bs_mem_b b dst_bs)
                        then block_copy_nat src_bm src_ofs dst_ofs n0 false bm
                        else bm) st.st_blocks
               in
               let clob' =
                 if bs_mem_b src_b st.st_clob
                 then bs_union0 st.st_clob dst_bs
                 else st.st_clob
               in
               { st_next_base = st.st_next_base; st_blocks = blocks';
               st_frames = st.st_frames; st_clob = clob'; st_bottom = false }
          else st
        | None -> st)

(** val in_list_b : base_id0 -> base_id0 list -> bool **)

let in_list_b b l =
  existsb (Zarith_shim.z_eqb b) l

(** val block_mark_escaping : base_id0 list -> block_mem -> block_mem **)

let block_mark_escaping rm bm =
  { bm_size = bm.bm_size; bm_default = (cell_mark_escaping rm bm.bm_default);
    bm_bytes = (am_map (fun _ c -> cell_mark_escaping rm c) bm.bm_bytes);
    bm_readonly = bm.bm_readonly; bm_volatile = bm.bm_volatile; bm_kind =
    bm.bm_kind; bm_live = bm.bm_live }

(** val block_kill : block_mem -> block_mem **)

let block_kill bm =
  { bm_size = bm.bm_size; bm_default = bm.bm_default; bm_bytes = bm.bm_bytes;
    bm_readonly = bm.bm_readonly; bm_volatile = bm.bm_volatile; bm_kind =
    bm.bm_kind; bm_live = false }

(** val top_addresses_of_locals :
    base_id0 list -> init_state -> init_state **)

let top_addresses_of_locals rm st =
  if st.st_bottom
  then st
  else let blocks' =
         am_map (fun b bm ->
           if in_list_b b rm
           then block_kill bm
           else if (&&) bm.bm_live (bs_mem_b b st.st_clob)
                then block_mark_escaping rm bm
                else bm)
           st.st_blocks
       in
       let clob' = bs_remove_list rm st.st_clob in
       { st_next_base = st.st_next_base; st_blocks = blocks'; st_frames =
       st.st_frames; st_clob = clob'; st_bottom = false }

(** val alloc_locals_list :
    init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
    (base_id0 * Zarith_shim.z) list * init_state **)

let rec alloc_locals_list cfg fid sizes st =
  match sizes with
  | [] -> ([], st)
  | sz :: rest ->
    let b = st.st_next_base in
    let def_c =
      if cfg.ic_initialized_locals then cell_top_byte else cell_uninit
    in
    let bm = { bm_size = (Zarith_shim.z_max Zarith_shim.z_zero sz);
      bm_default = def_c; bm_bytes = []; bm_readonly = false; bm_volatile =
      false; bm_kind = (BKLocal fid); bm_live = true }
    in
    let st1 = { st_next_base = (Zarith_shim.z_add b Zarith_shim.z_one);
      st_blocks = (am_add b bm st.st_blocks); st_frames = st.st_frames;
      st_clob = st.st_clob; st_bottom = st.st_bottom }
    in
    let (bs, st2) = alloc_locals_list cfg fid rest st1 in
    (((b, (Zarith_shim.z_max Zarith_shim.z_zero sz)) :: bs), st2)

(** val current_frame_id : init_state -> Zarith_shim.z **)

let current_frame_id st =
  match st.st_frames with
  | [] -> Zarith_shim.z_zero
  | cf :: _ -> cf.cf_id

(** val enter_block_scope :
    init_cfg -> Zarith_shim.z list -> init_state -> (base_id0 * Zarith_shim.z)
    list * init_state **)

let enter_block_scope cfg sizes st =
  if st.st_bottom
  then ([], st)
  else let fid = current_frame_id st in
       let (locs, st1) = alloc_locals_list cfg fid sizes st in
       let frames' =
         match st1.st_frames with
         | [] ->
           { cf_id = Zarith_shim.z_zero; cf_formals = []; cf_blocks =
             (locs :: []) } :: []
         | cf :: rest ->
           { cf_id = cf.cf_id; cf_formals = cf.cf_formals; cf_blocks =
             (locs :: cf.cf_blocks) } :: rest
       in
       (locs, { st_next_base = st1.st_next_base; st_blocks = st1.st_blocks;
       st_frames = frames'; st_clob = st1.st_clob; st_bottom = false })

(** val leave_block_scope : init_state -> init_state **)

let leave_block_scope st =
  if st.st_bottom
  then st
  else (match st.st_frames with
        | [] -> st
        | cf :: rest ->
          (match cf.cf_blocks with
           | [] -> st
           | blk :: blks ->
             let rm = map fst blk in
             let st1 = top_addresses_of_locals rm st in
             let frames' = { cf_id = cf.cf_id; cf_formals = cf.cf_formals;
               cf_blocks = blks } :: rest
             in
             { st_next_base = st1.st_next_base; st_blocks = st1.st_blocks;
             st_frames = frames'; st_clob = st1.st_clob; st_bottom =
             st1.st_bottom }))

(** val unwind_blocks : int -> init_state -> init_state **)

let rec unwind_blocks n0 st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> st)
    (fun n' -> unwind_blocks n' (leave_block_scope st))
    n0

(** val enter_call_frame :
    init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
    (base_id0 * Zarith_shim.z) list * init_state **)

let enter_call_frame cfg fid formal_sizes st =
  if st.st_bottom
  then ([], st)
  else let (formals, st1) = alloc_locals_list cfg fid formal_sizes st in
       let cf = { cf_id = fid; cf_formals = formals; cf_blocks = [] } in
       (formals, { st_next_base = st1.st_next_base; st_blocks = st1.st_blocks;
       st_frames = (cf :: st1.st_frames); st_clob = st1.st_clob; st_bottom =
       false })

(** val leave_call_frame : init_state -> init_state **)

let leave_call_frame st =
  if st.st_bottom
  then st
  else (match st.st_frames with
        | [] -> st
        | cf :: rest ->
          let rm = frame_local_ids cf in
          let st1 = top_addresses_of_locals rm st in
          { st_next_base = st1.st_next_base; st_blocks = st1.st_blocks;
          st_frames = rest; st_clob = st1.st_clob; st_bottom = st1.st_bottom })

(** val subst_base : (base_id0 * base_id0) list -> base_id0 -> base_id0 **)

let rec subst_base subst b =
  match subst with
  | [] -> b
  | p :: rest ->
    let (src, dst) = p in
    if Zarith_shim.z_eqb b src then dst else subst_base rest b

(** val invert_subst :
    (base_id0 * base_id0) list -> (base_id0 * base_id0) list **)

let invert_subst subst =
  map (fun p -> ((snd p), (fst p))) subst

(** val subst_base_set :
    (base_id0 * base_id0) list -> base_set0 -> base_set0 **)

let subst_base_set subst = function
| BSTop -> BSTop
| BSFin l -> bs_of_list (map (subst_base subst) l)

(** val cval_subst_bases : (base_id0 * base_id0) list -> cval -> cval **)

let cval_subst_bases subst = function
| CVTop (bs, org) -> CVTop ((subst_base_set subst bs), org)
| CVMap m ->
  fold_right (fun kv acc ->
    let b' =
      if Zarith_shim.z_eqb (fst kv) base_null0
      then base_null0
      else subst_base subst (fst kv)
    in
    cv_join init_sc acc (CVMap ((b', (snd kv)) :: []))) (CVMap []) m

(** val cell_subst_bases :
    (base_id0 * base_id0) list -> abs_cell -> abs_cell **)

let cell_subst_bases subst c =
  { cvou_flags = c.cvou_flags; cvou_val =
    (cval_subst_bases subst c.cvou_val) }

(** val block_subst_bases :
    (base_id0 * base_id0) list -> block_mem -> block_mem **)

let block_subst_bases subst bm =
  { bm_size = bm.bm_size; bm_default = (cell_subst_bases subst bm.bm_default);
    bm_bytes = (am_map (fun _ c -> cell_subst_bases subst c) bm.bm_bytes);
    bm_readonly = bm.bm_readonly; bm_volatile = bm.bm_volatile; bm_kind =
    bm.bm_kind; bm_live = bm.bm_live }

(** val finalize_recursive_call :
    (base_id0 * base_id0) list -> base_set0 -> init_state -> init_state **)

let finalize_recursive_call subst caller_clob st =
  if st.st_bottom
  then st
  else let inv = invert_subst subst in
       let reverted_post_clob = subst_base_set inv st.st_clob in
       let clob' = bs_union0 caller_clob reverted_post_clob in
       let blocks_renamed =
         fold_right (fun p acc ->
           let orig_b = fst p in
           let copy_b = snd p in
           (match am_find copy_b acc with
            | Some bm -> am_add orig_b bm (am_remove copy_b acc)
            | None -> acc))
           st.st_blocks subst
       in
       let blocks_final =
         am_map (fun b bm ->
           if (&&) bm.bm_live (bs_mem_b b clob')
           then block_subst_bases inv bm
           else bm) blocks_renamed
       in
       { st_next_base = st.st_next_base; st_blocks = blocks_final; st_frames =
       st.st_frames; st_clob = clob'; st_bottom = false }

(** val api_default_cfg : init_cfg **)

let api_default_cfg =
  default_init_cfg

(** val api_empty_state : init_state **)

let api_empty_state =
  empty_init_state

(** val api_encode_int_bytes :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let api_encode_int_bytes =
  encode_int_bytes

(** val api_cell_byte : Zarith_shim.z -> abs_cell **)

let api_cell_byte =
  cell_byte

(** val api_cell_zero : abs_cell **)

let api_cell_zero =
  cell_zero

(** val api_cell_uninit : abs_cell **)

let api_cell_uninit =
  cell_uninit

(** val api_cell_top_byte : abs_cell **)

let api_cell_top_byte =
  cell_top_byte

(** val api_cell_ptr : base_id0 -> Zarith_shim.z -> abs_cell **)

let api_cell_ptr =
  cell_ptr

(** val api_cell_garbled : base_set0 -> abs_cell **)

let api_cell_garbled =
  cell_garbled

(** val api_bs_singleton : base_id0 -> base_set0 **)

let api_bs_singleton =
  bs_singleton

(** val api_bs_of_list : base_id0 list -> base_set0 **)

let api_bs_of_list =
  bs_of_list

(** val api_init_global :
    init_cfg -> glob_decl -> init_state -> init_state **)

let api_init_global =
  init_global

(** val api_init_program : init_cfg -> glob_decl list -> init_state **)

let api_init_program =
  init_program

(** val api_lib_entry_global :
    init_cfg -> glob_decl -> init_state -> init_state **)

let api_lib_entry_global =
  lib_entry_init_global

(** val api_lib_entry_program :
    init_cfg -> glob_decl list -> formal_decl list -> init_state **)

let api_lib_entry_program =
  lib_entry_program

(** val api_lib_entry_float64 : special_float_mode -> fval **)

let api_lib_entry_float64 =
  lib_entry_fval64

(** val api_lib_entry_float32 : special_float_mode -> fval **)

let api_lib_entry_float32 =
  lib_entry_fval32

(** val api_float64_allows_nan : fval -> bool **)

let api_float64_allows_nan = function
| FNaN -> true
| FItv (_, _, has_nan) -> has_nan

(** val api_float64_allows_inf : fval -> bool **)

let api_float64_allows_inf = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (||)
    ((fun _ _ -> Float_shim.f_is_inf) (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))))))) lo)
    ((fun _ _ -> Float_shim.f_is_inf) (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))))))) hi)

(** val api_enter_block :
    init_cfg -> Zarith_shim.z list -> init_state -> (base_id0 * Zarith_shim.z)
    list * init_state **)

let api_enter_block =
  enter_block_scope

(** val api_leave_block : init_state -> init_state **)

let api_leave_block =
  leave_block_scope

(** val api_unwind_blocks : int -> init_state -> init_state **)

let api_unwind_blocks =
  unwind_blocks

(** val api_enter_call :
    init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
    (base_id0 * Zarith_shim.z) list * init_state **)

let api_enter_call =
  enter_call_frame

(** val api_leave_call : init_state -> init_state **)

let api_leave_call =
  leave_call_frame

(** val api_write_byte_strong :
    base_id0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state **)

let api_write_byte_strong =
  write_byte_strong

(** val api_write_byte_weak :
    base_set0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state **)

let api_write_byte_weak =
  write_byte_weak

(** val api_write_range_strong :
    base_id0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> init_state ->
    init_state **)

let api_write_range_strong =
  write_range_strong

(** val api_memset_bytes :
    base_set0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> bool ->
    init_state -> init_state **)

let api_memset_bytes =
  memset_bytes

(** val api_copy_bytes :
    base_id0 -> Zarith_shim.z -> base_set0 -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> init_state -> init_state **)

let api_copy_bytes =
  copy_bytes

(** val api_top_addresses_of_locals :
    base_id0 list -> init_state -> init_state **)

let api_top_addresses_of_locals =
  top_addresses_of_locals

(** val api_finalize_recursive_call :
    (base_id0 * base_id0) list -> base_set0 -> init_state -> init_state **)

let api_finalize_recursive_call =
  finalize_recursive_call

(** val api_read_byte :
    init_state -> base_id0 -> Zarith_shim.z -> abs_cell **)

let api_read_byte =
  state_read_byte

(** val api_read_raw : init_state -> base_id0 -> Zarith_shim.z -> abs_cell **)

let api_read_raw =
  state_read_raw

(** val api_is_bottom : init_state -> bool **)

let api_is_bottom st =
  st.st_bottom

(** val api_block_is_live : init_state -> base_id0 -> bool **)

let api_block_is_live st b =
  match state_find_block b st with
  | Some bm -> bm.bm_live
  | None -> false

(** val api_block_is_readonly : init_state -> base_id0 -> bool **)

let api_block_is_readonly st b =
  match state_find_block b st with
  | Some bm -> bm.bm_readonly
  | None -> false

(** val api_block_is_volatile : init_state -> base_id0 -> bool **)

let api_block_is_volatile st b =
  match state_find_block b st with
  | Some bm -> bm.bm_volatile
  | None -> false

(** val api_is_clobbered : init_state -> base_id0 -> bool **)

let api_is_clobbered st b =
  bs_mem_b b st.st_clob

(** val api_cell_is_init : abs_cell -> bool **)

let api_cell_is_init c =
  c.cvou_flags.v_init

(** val api_cell_is_escaping : abs_cell -> bool **)

let api_cell_is_escaping c =
  c.cvou_flags.v_esc

(** val api_cell_mentions_base : base_id0 -> abs_cell -> bool **)

let api_cell_mentions_base =
  cell_mentions_base

(** val api_cell_singleton_byte : abs_cell -> Zarith_shim.z option **)

let api_cell_singleton_byte c =
  match c.cvou_val with
  | CVTop (_, _) -> None
  | CVMap m ->
    (match m with
     | [] -> None
     | p :: l ->
       let (b0, i) = p in
       (match i with
        | ISet s ->
          (match s with
           | [] -> None
           | n0 :: l0 ->
             (match l0 with
              | [] ->
                (match l with
                 | [] ->
                   if Zarith_shim.z_eqb b0 base_null0 then Some n0 else None
                 | _ :: _ -> None)
              | _ :: _ -> None))
        | _ -> None))

(** val api_cell_is_top_byte : abs_cell -> bool **)

let api_cell_is_top_byte c =
  cvou_is_included cell_top_byte c

(** val init_scoping_exported_ops : Zarith_shim.z **)

let init_scoping_exported_ops =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
