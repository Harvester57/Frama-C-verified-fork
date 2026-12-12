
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



type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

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

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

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

module Z =
 struct
  (** val double : Zarith_shim.z -> Zarith_shim.z **)

  let double x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> (Zarith_shim.z_2p p))
      (fun p -> Zarith_shim.z_opp (Zarith_shim.z_2p p))
      x

  (** val succ_double : Zarith_shim.z -> Zarith_shim.z **)

  let succ_double x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_one)
      (fun p -> (Zarith_shim.z_2p1 p))
      (fun p -> Zarith_shim.z_opp (Zarith_shim.z_pred_double p))
      x

  (** val pred_double : Zarith_shim.z -> Zarith_shim.z **)

  let pred_double x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_opp Zarith_shim.z_one)
      (fun p -> (Zarith_shim.z_pred_double p))
      (fun p -> Zarith_shim.z_opp (Zarith_shim.z_2p1 p))
      x

  (** val pos_sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec pos_sub x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> double (pos_sub p q))
        (fun q -> succ_double (pos_sub p q))
        (fun _ -> (Zarith_shim.z_2p p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> pred_double (pos_sub p q))
        (fun q -> double (pos_sub p q))
        (fun _ -> (Zarith_shim.z_pred_double p))
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun q -> Zarith_shim.z_opp (Zarith_shim.z_2p q))
        (fun q -> Zarith_shim.z_opp (Zarith_shim.z_pred_double q))
        (fun _ -> Zarith_shim.z_zero)
        y)
      x

  (** val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let add x y =
    Zarith_shim.z_case
      (fun _ -> y)
      (fun x' ->
      Zarith_shim.z_case
        (fun _ -> x)
        (fun y' -> (Zarith_shim.z_add x' y'))
        (fun y' -> pos_sub x' y')
        y)
      (fun x' ->
      Zarith_shim.z_case
        (fun _ -> x)
        (fun y' -> pos_sub y' x')
        (fun y' -> Zarith_shim.z_opp (Zarith_shim.z_add x' y'))
        y)
      x

  (** val opp : Zarith_shim.z -> Zarith_shim.z **)

  let opp x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun x0 -> Zarith_shim.z_opp x0)
      (fun x0 -> x0)
      x

  (** val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let sub m n0 =
    add m (opp n0)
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
 end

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
  if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
       u b
  then pt_find_aux k u r
  else pt_find_aux k u l

(** val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option **)

let pt_find k t =
  pt_find_aux k (encode_key k) t

(** val pt_empty : 'a1 ptree **)

let pt_empty =
  Empty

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
  if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then intern (Branch (p, b, l, (pt_add_aux intern k u v r)))
       else intern (Branch (p, b, (pt_add_aux intern k u v l), r))
  else join_ne_hc intern u (intern (Leaf (k, v))) p t

(** val pt_add_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree **)

let pt_add_hc intern k v t =
  pt_add_aux intern k (encode_key k) v t

(** val pt_add : Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree **)

let pt_add k v t =
  pt_add_hc (fun x -> x) k v t

(** val pt_remove_aux :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
    'a1 ptree **)

let rec pt_remove_aux intern k u t = match t with
| Empty -> Empty
| Leaf (k', _) -> if Zarith_shim.z_eqb k k' then Empty else t
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then mk_branch_hc intern p b l (pt_remove_aux intern k u r)
       else mk_branch_hc intern p b (pt_remove_aux intern k u l) r
  else t

(** val pt_remove_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree **)

let pt_remove_hc intern k t =
  pt_remove_aux intern k (encode_key k) t

(** val pt_replace_aux :
    ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
    Zarith_shim.z -> 'a1 ptree -> 'a1 ptree **)

let rec pt_replace_aux intern f k u t = match t with
| Empty -> (match f None with
            | Some v -> intern (Leaf (k, v))
            | None -> Empty)
| Leaf (k', v') ->
  if Zarith_shim.z_eqb k k'
  then (match f (Some v') with
        | Some v -> intern (Leaf (k, v))
        | None -> Empty)
  else (match f None with
        | Some v ->
          join_ne_hc intern u (intern (Leaf (k, v))) (encode_key k') t
        | None -> t)
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then mk_branch_hc intern p b l (pt_replace_aux intern f k u r)
       else mk_branch_hc intern p b (pt_replace_aux intern f k u l) r
  else (match f None with
        | Some v -> join_ne_hc intern u (intern (Leaf (k, v))) p t
        | None -> t)

(** val pt_replace_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
    'a1 ptree -> 'a1 ptree **)

let pt_replace_hc intern f k t =
  pt_replace_aux intern f k (encode_key k) t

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
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
                 then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
                      then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then mk_branch_hc intern p2 b2 (on_right l2)
                                  (go2 r2)
                           else mk_branch_hc intern p2 b2 (go2 l2)
                                  (on_right r2)
                      else join_opt_hc intern p1 (on_left t1) p2 (on_right t2)))
  in go2

type 'v homo_empty_action =
| HEA_Neutral
| HEA_Absorbing
| HEA_Traversing of (Zarith_shim.z -> 'v -> 'v option)

(** val apply_hea_hc :
    ('a1 ptree -> 'a1 ptree) -> 'a1 homo_empty_action -> 'a1 ptree -> 'a1
    ptree **)

let apply_hea_hc intern ea t =
  match ea with
  | HEA_Neutral -> t
  | HEA_Absorbing -> Empty
  | HEA_Traversing f -> pt_filter_map_hc intern f t

(** val pt_merge_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> bool ->
    (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 homo_empty_action ->
    'a1 homo_empty_action -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree **)

let pt_merge_hc intern fast_eq idempotent decide_both ea_left ea_right t1 t2 =
  pt_generic_merge_hc intern (fun a b ->
    if (&&) idempotent (fast_eq a b) then Some a else None)
    (apply_hea_hc intern ea_left) (apply_hea_hc intern ea_right) decide_both
    t1 t2

(** val pt_inter_with_shape_hc :
    ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree **)

let pt_inter_with_shape_hc intern shape t =
  pt_generic_merge_hc intern (fun _ _ -> None) (fun _ -> Empty) (fun _ ->
    Empty) (fun _ _ b -> Some b) shape t

(** val pt_diff_with_shape_hc :
    ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree **)

let pt_diff_with_shape_hc intern shape t =
  pt_generic_merge_hc intern (fun _ _ -> None) (fun _ -> Empty) (fun x -> x)
    (fun _ _ _ -> None) shape t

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
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
                 then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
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
                      then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then combine_mode mode (decide_right l2) (go2 r2)
                           else combine_mode mode (go2 l2) (decide_right r2)
                      else combine_mode mode (decide_left t1)
                             (decide_right t2)))
  in go2

type pset = unit ptree

(** val ps_empty : pset **)

let ps_empty =
  pt_empty

(** val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let ps_add_hc intern k s =
  pt_add_hc intern k () s

(** val ps_add : Zarith_shim.z -> pset -> pset **)

let ps_add k s =
  pt_add k () s

(** val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset **)

let rec ps_of_list_hc intern = function
| [] -> ps_empty
| k :: rest -> ps_add_hc intern k (ps_of_list_hc intern rest)

(** val ps_of_list : Zarith_shim.z list -> pset **)

let ps_of_list l =
  ps_of_list_hc (fun x -> x) l

type 'a or_bottom =
| Bottom
| Value of 'a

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

let extract_shift le start stop size =
  if le
  then start
  else Zarith_shim.z_sub (Zarith_shim.z_sub size Zarith_shim.z_one) stop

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

(** val size_from_validity : base_validity -> Zarith_shim.z or_bottom **)

let size_from_validity = function
| VInvalid -> Bottom
| VEmpty -> Value Zarith_shim.z_zero
| VKnown (_, hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add hi Zarith_shim.z_one)
  then Value (Zarith_shim.z_add hi Zarith_shim.z_one)
  else Bottom
| VUnknown (_, _, max_hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  then Value (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  else Bottom
| VVariable (_, _, max_alloc) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  then Value (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  else Bottom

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

let trim_by_validity iv size val0 =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then TrInvalid
  else (match validity_bounds val0 with
        | Some p ->
          let (vmin, vmax) = p in
          let omax =
            Zarith_shim.z_add (Zarith_shim.z_sub vmax size) Zarith_shim.z_one
          in
          if Zarith_shim.z_ltb omax vmin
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
                         | Some b -> Zarith_shim.z_min b omax
                         | None -> omax
                       in
                       let lo = round_up_mod raw_lo rem0 modu0 in
                       let hi = round_down_mod raw_hi rem0 modu0 in
                       if Zarith_shim.z_ltb hi lo
                       then TrInvalid
                       else if Zarith_shim.z_eqb lo hi
                            then TrSet (lo :: [])
                            else if Zarith_shim.z_leb size modu0
                                 then TrInterval (lo, hi, modu0)
                                 else TrOverlap (lo,
                                        (Zarith_shim.z_sub
                                          (Zarith_shim.z_add hi size)
                                          Zarith_shim.z_one)))
        | None -> TrInvalid)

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

(** val vou_zero : v_or_uninit **)

let vou_zero =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VZero }

(** val vou_top : v_or_uninit **)

let vou_top =
  { vou_flags = { v_init = false; v_esc = true }; vou_val = VTop }

(** val vou_merge_neutral_element : v_or_uninit **)

let vou_merge_neutral_element =
  vou_zero

(** val vou_singleton : Zarith_shim.z -> v_or_uninit **)

let vou_singleton z0 =
  { vou_flags = { v_init = true; v_esc = false }; vou_val =
    (mk_v_int (Some z0) (Some z0) Zarith_shim.z_zero Zarith_shim.z_one) }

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

let vou_extract_bits le start stop size v =
  match v.vou_val with
  | VInt (lo, hi, rem0, modu0) ->
    if (||)
         ((||) (Zarith_shim.z_ltb start Zarith_shim.z_zero)
           (Zarith_shim.z_ltb stop start))
         (Zarith_shim.z_leb size stop)
    then { vou_flags = v.vou_flags; vou_val = VTop }
    else let w =
           Zarith_shim.z_add (Zarith_shim.z_sub stop start) Zarith_shim.z_one
         in
         let sh = extract_shift le start stop size in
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

(** val vou_cardinal_zero_or_one : v_or_uninit -> bool **)

let vou_cardinal_zero_or_one v =
  match v.vou_val with
  | VBot -> (||) v.vou_flags.v_init (negb v.vou_flags.v_esc)
  | VZero -> (&&) v.vou_flags.v_init (negb v.vou_flags.v_esc)
  | VInt (lo, hi, _, _) ->
    (match lo with
     | Some a ->
       (match hi with
        | Some b ->
          (&&) ((&&) v.vou_flags.v_init (negb v.vou_flags.v_esc))
            (Zarith_shim.z_eqb a b)
        | None -> false)
     | None -> false)
  | VTop -> false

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

(** val slice_shift : Zarith_shim.z -> slice -> slice **)

let slice_shift delta s =
  { sl_lo = (Zarith_shim.z_add s.sl_lo delta); sl_hi =
    (Zarith_shim.z_add s.sl_hi delta); sl_rem = s.sl_rem; sl_modu = s.sl_modu;
    sl_val = s.sl_val }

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

(** val om_create :
    Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> offsetmap **)

let om_create size v size_v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then []
  else (mk_norm_slice Zarith_shim.z_zero
         (Zarith_shim.z_sub size Zarith_shim.z_one) Zarith_shim.z_zero size_v
         v) :: []

(** val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap **)

let om_create_isotropic size v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then []
  else { sl_lo = Zarith_shim.z_zero; sl_hi =
         (Zarith_shim.z_sub size Zarith_shim.z_one); sl_rem =
         Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
         (if vou_is_isotropic v then v else vou_topify v) } :: []

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Z.sub (Z.sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val bopp :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float **)

let bopp _ _ x = match x with
| B754_zero sx -> B754_zero (negb sx)
| B754_infinity sx -> B754_infinity (negb sx)
| B754_nan -> x
| B754_finite (sx, mx, ex) -> B754_finite ((negb sx), mx, ex)

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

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
    Zarith_shim.z -> itv or_bottom0 **)

let make_or_bottom mn mx r m =
  match mn with
  | Some a ->
    (match mx with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom0
       else Value0 { min = mn; max = mx; rem = r; modu = m }
     | None -> Value0 { min = mn; max = mx; rem = r; modu = m })
  | None -> Value0 { min = mn; max = mx; rem = r; modu = m }

(** val make :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> itv or_bottom0 **)

let make mn mx r m =
  if Zarith_shim.z_leb m Zarith_shim.z_zero
  then Bottom0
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

type fprec =
| Single
| Double

type flt = binary_float

(** val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt **)

let flt_zero _ _ s =
  B754_zero s

(** val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_zero prec emax =
  flt_zero prec emax false

(** val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_zero prec emax =
  flt_zero prec emax true

(** val flt_inf : Zarith_shim.z -> Zarith_shim.z -> bool -> flt **)

let flt_inf _ _ s =
  B754_infinity s

(** val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_inf prec emax =
  flt_inf prec emax false

(** val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_inf prec emax =
  flt_inf prec emax true

(** val flt_neg : Zarith_shim.z -> Zarith_shim.z -> flt -> flt **)

let flt_neg =
  bopp

(** val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let flt_is_nan _ _ = function
| B754_nan -> true
| _ -> false

(** val flt_total_compare :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int **)

let flt_total_compare _ _ x y =
  match x with
  | B754_zero s1 ->
    (match y with
     | B754_zero s2 ->
       if s1 then if s2 then 0 else (-1) else if s2 then 1 else 0
     | B754_infinity s -> if s then 1 else (-1)
     | B754_nan -> 1
     | B754_finite (s, _, _) -> if s then 1 else (-1))
  | B754_infinity s ->
    if s
    then (match y with
          | B754_infinity s0 -> if s0 then 0 else (-1)
          | B754_nan -> 1
          | _ -> (-1))
    else (match y with
          | B754_infinity s0 -> if s0 then 1 else 0
          | _ -> 1)
  | B754_nan -> (match y with
                 | B754_nan -> 0
                 | _ -> (-1))
  | B754_finite (s, m1, e1) ->
    if s
    then (match y with
          | B754_zero _ -> (-1)
          | B754_infinity s0 -> if s0 then 1 else (-1)
          | B754_nan -> 1
          | B754_finite (s0, m2, e2) ->
            if s0
            then ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                    (fun _ -> Zarith_shim.z_compare m2 m1)
                    (fun _ -> (-1))
                    (fun _ -> 1)
                    (Zarith_shim.z_compare e2 e1))
            else (-1))
    else (match y with
          | B754_infinity s0 -> if s0 then 1 else (-1)
          | B754_finite (s0, m2, e2) ->
            if s0
            then 1
            else ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                    (fun _ -> Zarith_shim.z_compare m1 m2)
                    (fun _ -> (-1))
                    (fun _ -> 1)
                    (Zarith_shim.z_compare e1 e2))
          | _ -> 1)

(** val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_leb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    (flt_total_compare prec emax x y)

(** val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ltb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    (flt_total_compare prec emax x y)

(** val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_min prec emax x y =
  if flt_leb prec emax x y then x else y

(** val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_max prec emax x y =
  if flt_leb prec emax x y then y else x

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom1 =
| Bottom1
| Value1 of 'a

(** val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval **)

let singleton prec emax x =
  if flt_is_nan prec emax x then FNaN else FItv (x, x, false)

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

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

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

type ctype =
| CTInt of ikind
| CTFloat of fprec
| CTPtr of Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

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

(** val bi_is_static : base_info -> bool **)

let bi_is_static bi =
  match bi.bi_kind with
  | BKAllocated -> false
  | _ -> (match bi.bi_validity with
          | VInvalid -> false
          | _ -> true)

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type offsm_or_top =
| O of offsetmap
| Top

type shift_dir =
| SLeft
| SRight

type bw_unop =
| BwBNot
| BwNeg
| BwLNot

type bw_binop =
| BwShiftlt
| BwShiftrt
| BwBAnd
| BwBOr
| BwBXor
| BwPlusA
| BwMinusA
| BwEq
| BwNe
| BwLt
| BwLe
| BwGt
| BwGe

type scalar_type =
| STInt of Zarith_shim.z * bool
| STPtr of Zarith_shim.z
| STFloat of bool

type bit_info =
| BitZero
| BitOne
| BitZeroOne

(** val slice_eqb : slice -> slice -> bool **)

let slice_eqb s1 s2 =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_eqb s1.sl_lo s2.sl_lo)
          (Zarith_shim.z_eqb s1.sl_hi s2.sl_hi))
        (Zarith_shim.z_eqb s1.sl_rem s2.sl_rem))
      (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu))
    (vou_eqb s1.sl_val s2.sl_val)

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

(** val narrow : itv -> itv -> itv or_bottom0 **)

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
  else Bottom0

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map Zarith_shim.z_opp t.max); max =
    (option_map Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t =
  { min = (option_map (Zarith_shim.z_add i) t.min); max =
    (option_map (Zarith_shim.z_add i) t.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t.rem) t.modu); modu = t.modu }

(** val bottom_join : itv or_bottom0 -> itv or_bottom0 -> itv or_bottom0 **)

let bottom_join a b =
  match a with
  | Bottom0 -> b
  | Value0 u -> (match b with
                 | Bottom0 -> a
                 | Value0 v -> Value0 (join u v))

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
  | Bottom0 -> base
  | Value0 cong ->
    (match narrow base cong with
     | Bottom0 -> base
     | Value0 res -> res)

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
    (itv -> itv -> itv) -> itv or_bottom0 -> itv or_bottom0 -> itv or_bottom0 **)

let quad_app f a b =
  match a with
  | Bottom0 -> Bottom0
  | Value0 u -> (match b with
                 | Bottom0 -> Bottom0
                 | Value0 v -> Value0 (f u v))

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
   | Bottom0 -> top
   | Value0 res -> res)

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
    (slice -> slice -> slice or_bottom) -> offsetmap -> offsetmap -> offsetmap
    or_bottom **)

let rec sweep2_ob f = function
| [] -> (fun m2 -> match m2 with
                   | [] -> Value []
                   | _ :: _ -> Bottom)
| s1 :: tl1 ->
  let rec go2 s1_cur = function
  | [] -> Bottom
  | s2 :: tl2 ->
    if Zarith_shim.z_ltb s1_cur.sl_hi s2.sl_hi
    then let s2_head = slice_restrict s2 s2.sl_lo s1_cur.sl_hi in
         let s2_tail =
           slice_restrict s2
             (Zarith_shim.z_add s1_cur.sl_hi Zarith_shim.z_one) s2.sl_hi
         in
         (match f s1_cur s2_head with
          | Bottom -> Bottom
          | Value s' ->
            (match sweep2_ob f tl1 (s2_tail :: tl2) with
             | Bottom -> Bottom
             | Value tl' -> Value (cons_coalesce s' tl')))
    else if Zarith_shim.z_ltb s2.sl_hi s1_cur.sl_hi
         then let s1_head = slice_restrict s1_cur s1_cur.sl_lo s2.sl_hi in
              let s1_tail =
                slice_restrict s1_cur
                  (Zarith_shim.z_add s2.sl_hi Zarith_shim.z_one) s1_cur.sl_hi
              in
              (match f s1_head s2 with
               | Bottom -> Bottom
               | Value s' ->
                 (match go2 s1_tail tl2 with
                  | Bottom -> Bottom
                  | Value tl' -> Value (cons_coalesce s' tl')))
         else (match f s1_cur s2 with
               | Bottom -> Bottom
               | Value s' ->
                 (match sweep2_ob f tl1 tl2 with
                  | Bottom -> Bottom
                  | Value tl' -> Value (cons_coalesce s' tl')))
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
    bool -> slice -> slice -> slice or_bottom **)

let slice_narrow_reinterpret le s1 s2 =
  let v_iso = vou_narrow (vou_topify s1.sl_val) (vou_topify s2.sl_val) in
  if vou_is_bottom v_iso
  then Bottom
  else if (&&) (vou_is_isotropic s1.sl_val) (vou_is_isotropic s2.sl_val)
       then let v = vou_narrow s1.sl_val s2.sl_val in
            if vou_is_bottom v
            then Bottom
            else Value { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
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
                 then Bottom
                 else Value
                        (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem s1.sl_modu
                          v)
            else if (&&) (vou_is_isotropic s1.sl_val) (slice_full_windows s2)
                 then let v =
                        vou_narrow_reinterpret le s2.sl_modu s1.sl_val
                          s2.sl_val
                      in
                      if vou_is_bottom v
                      then Bottom
                      else Value
                             (mk_norm_slice s1.sl_lo s1.sl_hi s2.sl_rem
                               s2.sl_modu v)
                 else if (&&) (vou_is_isotropic s2.sl_val)
                           (slice_full_windows s1)
                      then let v =
                             vou_narrow_reinterpret le s1.sl_modu s1.sl_val
                               s2.sl_val
                           in
                           if vou_is_bottom v
                           then Bottom
                           else Value
                                  (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                                    s1.sl_modu v)
                      else if vou_is_isotropic s1.sl_val
                           then let v1_n =
                                  vou_narrow s1.sl_val (vou_topify s2.sl_val)
                                in
                                if vou_is_bottom v1_n
                                then Bottom
                                else (match v1_n.vou_val with
                                      | VBot ->
                                        Value { sl_lo = s1.sl_lo; sl_hi =
                                          s1.sl_hi; sl_rem =
                                          Zarith_shim.z_zero; sl_modu =
                                          Zarith_shim.z_one; sl_val = v1_n }
                                      | VZero ->
                                        Value { sl_lo = s1.sl_lo; sl_hi =
                                          s1.sl_hi; sl_rem =
                                          Zarith_shim.z_zero; sl_modu =
                                          Zarith_shim.z_one; sl_val = v1_n }
                                      | _ ->
                                        Value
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
                                     then Bottom
                                     else (match v2_n.vou_val with
                                           | VBot ->
                                             Value { sl_lo = s1.sl_lo; sl_hi =
                                               s1.sl_hi; sl_rem =
                                               Zarith_shim.z_zero; sl_modu =
                                               Zarith_shim.z_one; sl_val =
                                               v2_n }
                                           | VZero ->
                                             Value { sl_lo = s1.sl_lo; sl_hi =
                                               s1.sl_hi; sl_rem =
                                               Zarith_shim.z_zero; sl_modu =
                                               Zarith_shim.z_one; sl_val =
                                               v2_n }
                                           | _ ->
                                             Value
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
                                          then Bottom
                                          else Value
                                                 (mk_norm_slice s1.sl_lo
                                                   s1.sl_hi Zarith_shim.z_zero
                                                   len v)
                                     else Value
                                            (mk_norm_slice s1.sl_lo s1.sl_hi
                                              s1.sl_rem s1.sl_modu
                                              (vou_narrow_flags s1.sl_val
                                                s2.sl_val))

(** val om_narrow_reinterpret :
    bool -> offsetmap -> offsetmap -> offsetmap or_bottom **)

let om_narrow_reinterpret le m1 m2 =
  sweep2_ob (slice_narrow_reinterpret le) m1 m2

(** val om_map_on_values :
    (v_or_uninit -> v_or_uninit) -> offsetmap -> offsetmap **)

let rec om_map_on_values f = function
| [] -> []
| s :: tl ->
  cons_coalesce
    (mk_norm_slice s.sl_lo s.sl_hi s.sl_rem s.sl_modu (f s.sl_val))
    (om_map_on_values f tl)

(** val om_find_imprecise_everywhere : offsetmap -> v_or_uninit **)

let rec om_find_imprecise_everywhere = function
| [] -> vou_bottom
| s :: tl -> vou_join (vou_topify s.sl_val) (om_find_imprecise_everywhere tl)

(** val read_slice_windows :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> slice ->
    Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> v_or_uninit **)

let rec read_slice_windows fuel le conflate_bottom offset size s cur stop acc =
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
                   (Zarith_shim.z_sub chunk_hi offset) size
               in
               let placed = vou_shift_bits sh e in
               let acc' = vou_merge_distinct_bits conflate_bottom acc placed
               in
               if Zarith_shim.z_leb stop chunk_hi
               then acc'
               else read_slice_windows fuel' le conflate_bottom offset size s
                      (Zarith_shim.z_add chunk_hi Zarith_shim.z_one) stop acc')
               fuel)

(** val read_slices_stitch :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap ->
    v_or_uninit -> v_or_uninit **)

let rec read_slices_stitch fuel le conflate_bottom offset size m acc =
  match m with
  | [] -> acc
  | s :: tl ->
    let stop =
      Zarith_shim.z_sub (Zarith_shim.z_add offset size) Zarith_shim.z_one
    in
    if Zarith_shim.z_ltb s.sl_hi offset
    then read_slices_stitch fuel le conflate_bottom offset size tl acc
    else if Zarith_shim.z_ltb stop s.sl_lo
         then acc
         else let a = Zarith_shim.z_max offset s.sl_lo in
              let b = Zarith_shim.z_min stop s.sl_hi in
              let acc' =
                read_slice_windows fuel le conflate_bottom offset size s a b
                  acc
              in
              if Zarith_shim.z_leb stop s.sl_hi
              then acc'
              else read_slices_stitch fuel le conflate_bottom offset size tl
                     acc'

(** val find_single_fast :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit option **)

let rec find_single_fast le offset size = function
| [] -> None
| s :: tl ->
  let stop =
    Zarith_shim.z_sub (Zarith_shim.z_add offset size) Zarith_shim.z_one
  in
  if Zarith_shim.z_ltb s.sl_hi offset
  then find_single_fast le offset size tl
  else if (&&) (Zarith_shim.z_leb s.sl_lo offset)
            (Zarith_shim.z_leb stop s.sl_hi)
       then if vou_is_isotropic s.sl_val
            then Some s.sl_val
            else let m_s = s.sl_modu in
                 let w0 = round_down_mod offset (abs_rem s) m_s in
                 if Zarith_shim.z_ltb stop (Zarith_shim.z_add w0 m_s)
                 then if (&&) (Zarith_shim.z_eqb offset w0)
                           (Zarith_shim.z_eqb size m_s)
                      then Some s.sl_val
                      else Some
                             (vou_extract_bits le
                               (Zarith_shim.z_sub offset w0)
                               (Zarith_shim.z_sub stop w0) m_s s.sl_val)
                 else None
       else None

(** val om_find_single :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit **)

let om_find_single le conflate_bottom offset size m =
  if (||)
       ((||) (Zarith_shim.z_leb size Zarith_shim.z_zero)
         (Zarith_shim.z_ltb offset Zarith_shim.z_zero))
       (Zarith_shim.z_ltb (om_size m) (Zarith_shim.z_add offset size))
  then vou_bottom
  else (match find_single_fast le offset size m with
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
            le conflate_bottom offset size m vou_merge_neutral_element)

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

let rec om_add_weak_set size v l m =
  match l with
  | [] -> m
  | o :: tl ->
    om_add_weak_set size v tl
      (om_add false o
        (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one)
        Zarith_shim.z_zero size v m)

(** val om_add_weak_interval_loop :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit ->
    offsetmap -> offsetmap **)

let rec om_add_weak_interval_loop fuel cur modu0 size v m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> m)
    (fun fuel' ->
    om_add_weak_interval_loop fuel' (Zarith_shim.z_add cur modu0) modu0 size v
      (om_add false cur
        (Zarith_shim.z_sub (Zarith_shim.z_add cur size) Zarith_shim.z_one)
        Zarith_shim.z_zero size v m))
    fuel

(** val om_update :
    bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> v_or_uninit
    -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let om_update _ exact validity offsets size v plevel m =
  let eff_exact = (&&) exact (negb (is_weak_validity validity)) in
  (match trim_by_validity offsets size validity with
   | TrInvalid -> Bottom
   | TrSet l ->
     (match l with
      | [] -> Value (om_add_weak_set size v l m)
      | o :: l0 ->
        (match l0 with
         | [] ->
           Value
             (om_add eff_exact o
               (Zarith_shim.z_sub (Zarith_shim.z_add o size)
                 Zarith_shim.z_one)
               Zarith_shim.z_zero size v m)
         | _ :: _ -> Value (om_add_weak_set size v l m)))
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
     then Value
            (om_add_weak_interval_loop (Coq_Z.to_nat n_steps) lo modu0 size v
              m)
     else if Zarith_shim.z_eqb (Zarith_shim.z_fmod modu0 size)
               Zarith_shim.z_zero
          then Value
                 (om_add false lo
                   (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                     Zarith_shim.z_one)
                   Zarith_shim.z_zero size v m)
          else Value
                 (om_add false lo
                   (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                     Zarith_shim.z_one)
                   Zarith_shim.z_zero Zarith_shim.z_one (vou_topify v) m)
   | TrOverlap (lo, hi) ->
     Value
       (om_add false lo hi Zarith_shim.z_zero Zarith_shim.z_one (vou_topify v)
         m))

(** val om_copy_slice_aux :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap **)

let rec om_copy_slice_aux start stop = function
| [] -> []
| s :: tl ->
  if Zarith_shim.z_ltb s.sl_hi start
  then om_copy_slice_aux start stop tl
  else if Zarith_shim.z_ltb stop s.sl_lo
       then []
       else let a = Zarith_shim.z_max start s.sl_lo in
            let b = Zarith_shim.z_min stop s.sl_hi in
            let s' =
              slice_shift (Zarith_shim.z_opp start) (slice_restrict s a b)
            in
            if Zarith_shim.z_leb stop s.sl_hi
            then s' :: []
            else cons_coalesce s' (om_copy_slice_aux start stop tl)

(** val om_copy_slice :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let om_copy_slice start stop m =
  if Zarith_shim.z_ltb stop start
  then Value []
  else if (||) (Zarith_shim.z_ltb start Zarith_shim.z_zero)
            (Zarith_shim.z_leb (om_size m) stop)
       then Bottom
       else Value (om_copy_slice_aux start stop m)

(** val om_paste_exact_at :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap **)

let om_paste_exact_at o size src dst =
  if (||)
       ((||)
         ((||) (Zarith_shim.z_leb size Zarith_shim.z_zero)
           (Zarith_shim.z_ltb o Zarith_shim.z_zero))
         (Zarith_shim.z_ltb (om_size dst) (Zarith_shim.z_add o size)))
       (negb (Zarith_shim.z_eqb (om_size src) size))
  then dst
  else om_append_coalesce (om_take_before o dst)
         (om_append_coalesce (map (slice_shift o) src)
           (om_drop_through
             (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one)
             dst))

(** val om_paste_weak_at :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap **)

let om_paste_weak_at o size src dst =
  om_join dst (om_paste_exact_at o size src dst)

(** val om_paste_weak_set :
    Zarith_shim.z -> offsetmap -> offsetmap -> Zarith_shim.z list -> offsetmap
    -> offsetmap **)

let rec om_paste_weak_set size src dst l acc =
  match l with
  | [] -> acc
  | o :: tl ->
    om_paste_weak_set size src dst tl
      (om_join acc (om_paste_exact_at o size src dst))

(** val om_paste_interval_loop :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> offsetmap ->
    offsetmap -> offsetmap -> offsetmap **)

let rec om_paste_interval_loop fuel cur modu0 size src dst acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    om_paste_interval_loop fuel' (Zarith_shim.z_add cur modu0) modu0 size src
      dst (om_join acc (om_paste_exact_at cur size src dst)))
    fuel

(** val om_paste_slice :
    base_validity -> bool -> offsetmap -> Zarith_shim.z -> ival_in ->
    offsetmap -> offsetmap or_bottom **)

let om_paste_slice validity exact src size offsets dst =
  match validity with
  | VInvalid -> Bottom
  | _ ->
    if ival_in_is_bottom offsets
    then Bottom
    else if Zarith_shim.z_ltb size Zarith_shim.z_zero
         then Bottom
         else if Zarith_shim.z_eqb size Zarith_shim.z_zero
              then Value dst
              else let eff_exact =
                     (&&) exact (negb (is_weak_validity validity))
                   in
                   (match trim_by_validity offsets size validity with
                    | TrInvalid -> Bottom
                    | TrSet l ->
                      (match l with
                       | [] -> Value (om_paste_weak_set size src dst l dst)
                       | o :: l0 ->
                         (match l0 with
                          | [] ->
                            Value
                              (if eff_exact
                               then om_paste_exact_at o size src dst
                               else om_paste_weak_at o size src dst)
                          | _ :: _ ->
                            Value (om_paste_weak_set size src dst l dst)))
                    | TrInterval (lo, hi, modu0) ->
                      let n_steps =
                        Zarith_shim.z_add
                          (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu0)
                          Zarith_shim.z_one
                      in
                      if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
                           (Zarith_shim.z_leb n_steps (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
                      then Value
                             (om_paste_interval_loop (Coq_Z.to_nat n_steps) lo
                               modu0 size src dst dst)
                      else let v_imp = om_find_imprecise_everywhere src in
                           Value
                           (om_add false lo
                             (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                               Zarith_shim.z_one)
                             Zarith_shim.z_zero Zarith_shim.z_one v_imp dst)
                    | TrOverlap (lo, hi) ->
                      let v_imp = om_find_imprecise_everywhere src in
                      Value
                      (om_add false lo hi Zarith_shim.z_zero Zarith_shim.z_one
                        v_imp dst))

(** val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec sorted_mem_b x = function
| [] -> false
| y :: ys ->
  if Zarith_shim.z_eqb x y
  then true
  else if Zarith_shim.z_ltb x y then false else sorted_mem_b x ys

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

(** val bs_mem_b : base_id -> base_set -> bool **)

let bs_mem_b b = function
| BSTop -> Zarith_shim.z_ltb Zarith_shim.z_zero b
| BSFin l -> sorted_mem_b b l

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

(** val cv_inject_ival : ival -> cval **)

let cv_inject_ival iv =
  if ival_is_bottom_b iv then cv_bottom else CVMap ((base_null, iv) :: [])

(** val cv_inject_float32 : fval -> cval **)

let cv_inject_float32 fv =
  CVMap ((base_null, (IFloat32 fv)) :: [])

(** val cv_inject_float64 : fval -> cval **)

let cv_inject_float64 fv =
  CVMap ((base_null, (IFloat64 fv)) :: [])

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
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom1 **)

let narrow0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> Value1 FNaN
     | FItv (_, _, n2) -> if n2 then Value1 FNaN else Bottom1)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then Value1 FNaN else Bottom1
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax lo1 lo2 in
       let hi = flt_min prec emax hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value1 (FItv (lo, hi, hn))
       else if hn then Value1 FNaN else Bottom1)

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
        | Bottom1 -> ISet []
        | Value1 fv0 -> IFloat32 fv0)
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
        | Bottom1 -> ISet []
        | Value1 fv0 -> IFloat64 fv0)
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
        | Bottom0 -> ISet []
        | Value0 iv0 -> ITop iv0))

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

(** val is_map : (Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set **)

let is_map f s =
  is_of_list (map f s)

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
            then Some (gen_arith (Coq_Z.to_nat card) a m)
            else None
     | None -> None)
  | None -> None

(** val is_promote_or_set : Zarith_shim.z -> int_set -> ival **)

let is_promote_or_set sc s =
  if Zarith_shim.z_leb (Coq_Z.of_nat (length s)) sc
  then ISet s
  else ITop (is_to_itv s)

(** val iv_of_itv : Zarith_shim.z -> itv -> ival **)

let iv_of_itv sc t =
  match is_of_itv_opt sc t with
  | Some s -> ISet s
  | None -> ITop t

(** val iv_bottom : ival **)

let iv_bottom =
  ISet []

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

(** val b32_canon_nan : binary32 **)

let b32_canon_nan =
  B754_nan0 (false,
    (Coq_Pos.shiftl Zarith_shim.z_one (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val b64_canon_nan : binary64 **)

let b64_canon_nan =
  B754_nan0 (false,
    (Coq_Pos.shiftl Zarith_shim.z_one (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one)))))))

(** val flt32_to_bits : flt -> Zarith_shim.z **)

let flt32_to_bits f =
  bits_of_b32
    (bSN2B (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      b32_canon_nan f)

(** val flt32_of_bits : Zarith_shim.z -> flt **)

let flt32_of_bits b =
  b2BSN (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
    (b32_of_bits b)

(** val flt64_to_bits : flt -> Zarith_shim.z **)

let flt64_to_bits f =
  bits_of_b64
    (bSN2B (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      b64_canon_nan f)

(** val flt64_of_bits : Zarith_shim.z -> flt **)

let flt64_of_bits b =
  b2BSN (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (b64_of_bits b)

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
    then Some (FItv ((flt32_of_bits a), (flt32_of_bits b), false))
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
    then Some (FItv ((flt32_of_bits b), (flt32_of_bits a), false))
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
    then Some (FItv ((flt64_of_bits a), (flt64_of_bits b), false))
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
    then Some (FItv ((flt64_of_bits b), (flt64_of_bits a), false))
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
                   flt32_of_bits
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
                   flt64_of_bits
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
         Some ((flt32_to_bits hi_n), (flt32_to_bits lo))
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
         Some ((flt32_to_bits lo_p), (flt32_to_bits hi))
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
         Some ((flt64_to_bits hi_n), (flt64_to_bits lo))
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
         Some ((flt64_to_bits lo_p), (flt64_to_bits hi))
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

(** val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let neg0 prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv ((flt_neg prec emax hi), (flt_neg prec emax lo), hn)

(** val cv_map_all_int_only : (base_id * ival) list -> bool **)

let cv_map_all_int_only m =
  forallb (fun kv -> ival_is_int_only_b (snd kv)) m

(** val cv_map_values :
    (base_id -> ival -> ival) -> (base_id * ival) list -> (base_id * ival)
    list **)

let cv_map_values f m =
  map (fun kv -> ((fst kv), (f (fst kv) (snd kv)))) m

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

(** val cv_bitwise_not : cval -> cval **)

let cv_bitwise_not =
  cv_lift_unop_itv bitwise_signed_not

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
                     then let t = ival_to_itv_over iv in
                          mk_v_int t.min t.max t.rem t.modu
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
  CVMap ((base_null, (ITop { min = lo; max = hi; rem = rem0; modu =
    modu0 })) :: [])
| VTop -> cv_top

(** val cval_of_vou : v_or_uninit -> cval **)

let cval_of_vou v =
  cval_of_v_scalar v.vou_val

(** val ov_default : Zarith_shim.z -> offsetmap **)

let ov_default size =
  om_create_isotropic size vou_zero

(** val ov_inject : Zarith_shim.z -> v_or_uninit -> offsetmap **)

let ov_inject size v =
  om_create size v size

(** val ov_basic_copy :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let ov_basic_copy start size m =
  om_copy_slice start
    (Zarith_shim.z_sub (Zarith_shim.z_add start size) Zarith_shim.z_one) m

(** val ov_basic_paste :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap
    or_bottom **)

let ov_basic_paste start size_src src dst =
  om_paste_slice (VKnown (Zarith_shim.z_zero,
    (Zarith_shim.z_sub (om_size dst) Zarith_shim.z_one))) true src size_src
    (IRange ((Some start), (Some start), Zarith_shim.z_zero,
    Zarith_shim.z_one)) dst

(** val vou_reinterpret_unsigned :
    Zarith_shim.z -> v_or_uninit -> v_or_uninit **)

let vou_reinterpret_unsigned size v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then { vou_flags = v.vou_flags; vou_val = VTop }
  else (match v.vou_val with
        | VInt (lo, hi, rem0, modu0) ->
          let itv0 =
            cast size false { min = lo; max = hi; rem = rem0; modu = modu0 }
          in
          { vou_flags = v.vou_flags; vou_val =
          (mk_v_int itv0.min itv0.max itv0.rem itv0.modu) }
        | _ -> v)

(** val ov_basic_find :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit **)

let ov_basic_find le start size m =
  vou_reinterpret_unsigned size (om_find_single le false start size m)

(** val ov_basic_add :
    bool -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> offsetmap ->
    offsetmap or_bottom **)

let ov_basic_add le start size v m =
  let v_init_only = { vou_flags = { v_init = true; v_esc = false }; vou_val =
    v.vou_val }
  in
  om_update le true (VKnown (Zarith_shim.z_zero,
    (Zarith_shim.z_sub (om_size m) Zarith_shim.z_one))) (IRange ((Some start),
    (Some start), Zarith_shim.z_zero, Zarith_shim.z_one)) size v_init_only
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))) m

(** val ival_in_has_zero : ival_in -> bool **)

let ival_in_has_zero = function
| IBot -> false
| IRange (lo, hi, rem0, modu0) ->
  (&&)
    ((&&)
      (match lo with
       | Some a -> Zarith_shim.z_leb a Zarith_shim.z_zero
       | None -> true)
      (match hi with
       | Some b -> Zarith_shim.z_leb Zarith_shim.z_zero b
       | None -> true))
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod Zarith_shim.z_zero modu0) rem0)

(** val ival_in_has_nonzero : ival_in -> bool **)

let ival_in_has_nonzero = function
| IBot -> false
| IRange (lo, hi, _, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some b ->
        negb
          ((&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
            (Zarith_shim.z_eqb b Zarith_shim.z_zero))
      | None -> true)
   | None -> true)

(** val ov_read_bit : bool -> offsetmap -> Zarith_shim.z -> bit_info **)

let ov_read_bit le m bit =
  let v = ov_basic_find le bit Zarith_shim.z_one m in
  if (||) (negb v.vou_flags.v_init) v.vou_flags.v_esc
  then BitZeroOne
  else (match v.vou_val with
        | VZero -> BitZero
        | VInt (lo, hi, rem0, modu0) ->
          let iv = IRange (lo, hi, rem0, modu0) in
          if ival_in_has_zero iv
          then if ival_in_has_nonzero iv then BitZeroOne else BitZero
          else if ival_in_has_nonzero iv then BitOne else BitZeroOne
        | _ -> BitZeroOne)

(** val explode_emit_run :
    slice -> Zarith_shim.z -> Zarith_shim.z -> bit_info -> offsetmap **)

let explode_emit_run orig a b k =
  if Zarith_shim.z_ltb b a
  then []
  else (match k with
        | BitZero ->
          { sl_lo = a; sl_hi = b; sl_rem = Zarith_shim.z_zero; sl_modu =
            Zarith_shim.z_one; sl_val = vou_zero } :: []
        | BitOne ->
          let len =
            Zarith_shim.z_add (Zarith_shim.z_sub b a) Zarith_shim.z_one
          in
          (mk_norm_slice a b Zarith_shim.z_zero len
            (vou_singleton
              (Zarith_shim.z_sub
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) len)
                Zarith_shim.z_one))) :: []
        | BitZeroOne -> (slice_restrict orig a b) :: [])

(** val explode_slice_bits :
    bool -> slice -> offsetmap -> Zarith_shim.z -> Zarith_shim.z -> bit_info
    -> int -> offsetmap **)

let rec explode_slice_bits le orig full_m cur run_start run_kind fuel =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ ->
    explode_emit_run orig run_start orig.sl_hi run_kind)
    (fun fuel' ->
    if Zarith_shim.z_ltb orig.sl_hi cur
    then explode_emit_run orig run_start orig.sl_hi run_kind
    else let bk = ov_read_bit le full_m cur in
         let same =
           match run_kind with
           | BitZero -> (match bk with
                         | BitZero -> true
                         | _ -> false)
           | BitOne -> (match bk with
                        | BitOne -> true
                        | _ -> false)
           | BitZeroOne -> (match bk with
                            | BitZeroOne -> true
                            | _ -> false)
         in
         if same
         then explode_slice_bits le orig full_m
                (Zarith_shim.z_add cur Zarith_shim.z_one) run_start run_kind
                fuel'
         else om_append_coalesce
                (explode_emit_run orig run_start
                  (Zarith_shim.z_sub cur Zarith_shim.z_one) run_kind)
                (explode_slice_bits le orig full_m
                  (Zarith_shim.z_add cur Zarith_shim.z_one) cur bk fuel'))
    fuel

(** val explode_slice : bool -> offsetmap -> slice -> offsetmap **)

let explode_slice le full_m s =
  let lo = s.sl_lo in
  let hi = s.sl_hi in
  let bk0 = ov_read_bit le full_m lo in
  explode_slice_bits le s full_m (Zarith_shim.z_add lo Zarith_shim.z_one) lo
    bk0
    (Coq_Z.to_nat
      (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one))

(** val explode_list : bool -> offsetmap -> offsetmap -> offsetmap **)

let rec explode_list le full_m = function
| [] -> []
| s :: tl ->
  om_append_coalesce (explode_slice le full_m s) (explode_list le full_m tl)

(** val ov_explode : bool -> offsetmap -> offsetmap **)

let ov_explode le m =
  explode_list le m m

(** val ov_is_zero : slice -> bool **)

let ov_is_zero s =
  vou_eqb s.sl_val vou_zero

(** val ov_is_all_ones : Zarith_shim.z -> slice -> bool **)

let ov_is_all_ones size s =
  (&&)
    ((&&) (Zarith_shim.z_eqb s.sl_rem Zarith_shim.z_zero)
      (Zarith_shim.z_eqb s.sl_modu size))
    (vou_eqb s.sl_val
      (vou_singleton
        (Zarith_shim.z_sub
          (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size)
          Zarith_shim.z_one)))

(** val ov_same_concr : slice -> slice -> bool **)

let ov_same_concr s1 s2 =
  (&&)
    ((&&) ((&&) (slice_eqb s1 s2) s1.sl_val.vou_flags.v_init)
      (negb s1.sl_val.vou_flags.v_esc))
    (vou_cardinal_zero_or_one s1.sl_val)

(** val vou_to_itv : v_or_uninit -> itv **)

let vou_to_itv v =
  match v.vou_val with
  | VBot ->
    { min = (Some Zarith_shim.z_one); max = (Some Zarith_shim.z_zero); rem =
      Zarith_shim.z_zero; modu = Zarith_shim.z_one }
  | VZero -> inject_singleton Zarith_shim.z_zero
  | VInt (lo, hi, rem0, modu0) ->
    { min = lo; max = hi; rem = rem0; modu = modu0 }
  | VTop -> top

(** val itv_to_vou : itv -> v_or_uninit **)

let itv_to_vou t =
  { vou_flags = { v_init = true; v_esc = false }; vou_val =
    (mk_v_int t.min t.max t.rem t.modu) }

(** val vou_bw_binop :
    bw_binop -> v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_bw_binop op v1 v2 =
  if (||)
       ((||) ((||) (negb v1.vou_flags.v_init) v1.vou_flags.v_esc)
         (negb v2.vou_flags.v_init))
       v2.vou_flags.v_esc
  then vou_top
  else (match v1.vou_val with
        | VBot -> vou_bottom
        | VTop ->
          (match v2.vou_val with
           | VBot -> vou_bottom
           | _ ->
             { vou_flags = { v_init = true; v_esc = false }; vou_val = VTop })
        | _ ->
          (match v2.vou_val with
           | VBot -> vou_bottom
           | VTop ->
             { vou_flags = { v_init = true; v_esc = false }; vou_val = VTop }
           | _ ->
             let t1 = vou_to_itv v1 in
             let t2 = vou_to_itv v2 in
             let tres =
               match op with
               | BwBAnd -> bitwise_and t1 t2
               | BwBOr -> bitwise_or t1 t2
               | BwBXor -> bitwise_xor t1 t2
               | _ -> top
             in
             itv_to_vou tres))

(** val ov_lift_slice : bw_binop -> bool -> slice -> slice -> slice **)

let ov_lift_slice op le s1 s2 =
  let lo = s1.sl_lo in
  let hi = s1.sl_hi in
  let len = Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one in
  let v1 =
    om_find_single le false Zarith_shim.z_zero len
      ((slice_shift (Zarith_shim.z_opp lo) s1) :: [])
  in
  let v2 =
    om_find_single le false Zarith_shim.z_zero len
      ((slice_shift (Zarith_shim.z_opp lo) s2) :: [])
  in
  mk_norm_slice lo hi Zarith_shim.z_zero len (vou_bw_binop op v1 v2)

(** val ov_aux_or : bool -> slice -> slice -> slice **)

let ov_aux_or le s1 s2 =
  let len =
    Zarith_shim.z_add (Zarith_shim.z_sub s1.sl_hi s1.sl_lo) Zarith_shim.z_one
  in
  if (||) ((||) (ov_is_zero s1) (ov_is_all_ones len s2)) (ov_same_concr s1 s2)
  then s2
  else if (||) (ov_is_zero s2) (ov_is_all_ones len s1)
       then s1
       else ov_lift_slice BwBOr le s1 s2

(** val ov_aux_and : bool -> slice -> slice -> slice **)

let ov_aux_and le s1 s2 =
  let len =
    Zarith_shim.z_add (Zarith_shim.z_sub s1.sl_hi s1.sl_lo) Zarith_shim.z_one
  in
  if (||) ((||) (ov_is_zero s1) (ov_is_all_ones len s2)) (ov_same_concr s1 s2)
  then s1
  else if (||) (ov_is_zero s2) (ov_is_all_ones len s1)
       then s2
       else ov_lift_slice BwBAnd le s1 s2

(** val ov_aux_xor : bool -> slice -> slice -> slice **)

let ov_aux_xor le s1 s2 =
  if ov_is_zero s1
  then s2
  else if ov_is_zero s2
       then s1
       else if ov_same_concr s1 s2
            then { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                   Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
                   vou_zero }
            else ov_lift_slice BwBXor le s1 s2

(** val ov_map2 :
    (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap option **)

let ov_map2 f m1 m2 =
  if Zarith_shim.z_eqb (om_size m1) (om_size m2)
  then Some (sweep2_map f m1 m2)
  else None

(** val ov_bitwise_or : bool -> offsetmap -> offsetmap -> offsetmap option **)

let ov_bitwise_or le m1 m2 =
  ov_map2 (ov_aux_or le) (ov_explode le m1) (ov_explode le m2)

(** val ov_bitwise_and :
    bool -> offsetmap -> offsetmap -> offsetmap option **)

let ov_bitwise_and le m1 m2 =
  ov_map2 (ov_aux_and le) (ov_explode le m1) (ov_explode le m2)

(** val ov_bitwise_xor :
    bool -> offsetmap -> offsetmap -> offsetmap option **)

let ov_bitwise_xor le m1 m2 =
  ov_map2 (ov_aux_xor le) (ov_explode le m1) (ov_explode le m2)

(** val ov_vou_bnot : v_or_uninit -> v_or_uninit **)

let ov_vou_bnot v =
  match v.vou_val with
  | VZero ->
    { vou_flags = v.vou_flags; vou_val =
      (mk_v_int (Some (Zarith_shim.z_opp Zarith_shim.z_one)) (Some
        (Zarith_shim.z_opp Zarith_shim.z_one)) Zarith_shim.z_zero
        Zarith_shim.z_one) }
  | VInt (lo, hi, rem0, modu0) ->
    let itv0 =
      bitwise_signed_not { min = lo; max = hi; rem = rem0; modu = modu0 }
    in
    { vou_flags = v.vou_flags; vou_val =
    (mk_v_int itv0.min itv0.max itv0.rem itv0.modu) }
  | _ -> v

(** val ov_bnot : offsetmap -> offsetmap **)

let ov_bnot m =
  om_map_on_values ov_vou_bnot m

(** val ov_sign_bit : bool -> Zarith_shim.z -> offsetmap -> v_or_uninit **)

let ov_sign_bit le size m =
  let sb =
    if le
    then Zarith_shim.z_sub size Zarith_shim.z_one
    else Zarith_shim.z_zero
  in
  ov_basic_find le sb Zarith_shim.z_one m

(** val ov_signed_default :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap **)

let ov_signed_default le size size_offsm m =
  let sb = ov_sign_bit le size_offsm m in
  if (||) ((||) (negb sb.vou_flags.v_init) sb.vou_flags.v_esc)
       (vou_is_bottom sb)
  then om_create_isotropic size vou_top
  else om_create size { vou_flags = { v_init = true; v_esc = false };
         vou_val = sb.vou_val } Zarith_shim.z_one

(** val ov_shift :
    bool -> Zarith_shim.z -> bool -> offsetmap -> shift_dir -> Zarith_shim.z
    -> offsetmap **)

let ov_shift le size signed m dir n0 =
  if (||)
       ((||)
         ((||) (Zarith_shim.z_leb size Zarith_shim.z_zero)
           (negb (Zarith_shim.z_eqb (om_size m) size)))
         (Zarith_shim.z_ltb n0 Zarith_shim.z_zero))
       (Zarith_shim.z_leb size n0)
  then om_create_isotropic size vou_top
  else if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
       then m
       else let base =
              match dir with
              | SLeft -> ov_default size
              | SRight ->
                if signed
                then ov_signed_default le size size m
                else ov_default size
            in
            let size_copy = Zarith_shim.z_sub size n0 in
            let same_dir = match dir with
                           | SLeft -> le
                           | SRight -> negb le in
            let start_copy = if same_dir then Zarith_shim.z_zero else n0 in
            let start_paste = if same_dir then n0 else Zarith_shim.z_zero in
            (match ov_basic_copy start_copy size_copy m with
             | Bottom -> om_create_isotropic size vou_top
             | Value data ->
               (match ov_basic_paste start_paste size_copy data base with
                | Bottom -> om_create_isotropic size vou_top
                | Value res -> res))

(** val ov_cast :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap ->
    offsm_or_top **)

let ov_cast le old_size new_size signed m =
  if (||)
       ((||) (Zarith_shim.z_leb old_size Zarith_shim.z_zero)
         (Zarith_shim.z_leb new_size Zarith_shim.z_zero))
       (negb (Zarith_shim.z_eqb (om_size m) old_size))
  then Top
  else if Zarith_shim.z_eqb old_size new_size
       then O m
       else if Zarith_shim.z_ltb new_size old_size
            then let start =
                   if le
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_sub old_size new_size
                 in
                 (match ov_basic_copy start new_size m with
                  | Bottom -> Top
                  | Value res -> O res)
            else let base =
                   if signed
                   then ov_signed_default le new_size old_size m
                   else ov_default new_size
                 in
                 let start =
                   if le
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_sub new_size old_size
                 in
                 (match ov_basic_paste start old_size m base with
                  | Bottom -> Top
                  | Value res -> O res)

(** val ov_top : offsm_or_top **)

let ov_top =
  Top

(** val ov_is_included : offsm_or_top -> offsm_or_top -> bool **)

let ov_is_included o1 o2 =
  match o1 with
  | O m1 -> (match o2 with
             | O m2 -> om_is_included m1 m2
             | Top -> true)
  | Top -> (match o2 with
            | O _ -> false
            | Top -> true)

(** val ov_join : offsm_or_top -> offsm_or_top -> offsm_or_top **)

let ov_join o1 o2 =
  match o1 with
  | O m1 ->
    (match o2 with
     | O m2 ->
       if Zarith_shim.z_eqb (om_size m1) (om_size m2)
       then O (om_join m1 m2)
       else Top
     | Top -> Top)
  | Top -> Top

(** val ov_widen : offsm_or_top -> offsm_or_top -> offsm_or_top **)

let ov_widen o1 o2 =
  match o1 with
  | O m1 ->
    (match o2 with
     | O m2 ->
       if Zarith_shim.z_eqb (om_size m1) (om_size m2)
       then O (om_widen m1 m2)
       else Top
     | Top -> Top)
  | Top -> Top

(** val ov_narrow :
    bool -> offsm_or_top -> offsm_or_top -> offsm_or_top or_bottom **)

let ov_narrow le o1 o2 =
  match o1 with
  | O m1 ->
    (match o2 with
     | O m2 ->
       if Zarith_shim.z_eqb (om_size m1) (om_size m2)
       then (match om_narrow_reinterpret le m1 m2 with
             | Bottom -> Bottom
             | Value m' -> Value (O m'))
       else Value (O m1)
     | Top -> Value o1)
  | Top -> Value o2

(** val ov_forward_unop : bw_unop -> offsm_or_top -> offsm_or_top **)

let ov_forward_unop op = function
| O m -> (match op with
          | BwBNot -> O (ov_bnot m)
          | _ -> Top)
| Top -> Top

(** val ov_forward_binop :
    bool -> bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top **)

let ov_forward_binop le op o1 o2 =
  match o1 with
  | O m1 ->
    (match o2 with
     | O m2 ->
       (match op with
        | BwBAnd ->
          (match ov_bitwise_and le m1 m2 with
           | Some r -> O r
           | None -> Top)
        | BwBOr ->
          (match ov_bitwise_or le m1 m2 with
           | Some r -> O r
           | None -> Top)
        | BwBXor ->
          (match ov_bitwise_xor le m1 m2 with
           | Some r -> O r
           | None -> Top)
        | _ -> Top)
     | Top -> Top)
  | Top -> Top

(** val ov_forward_cast :
    bool -> scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top **)

let ov_forward_cast le src_t dst_t = function
| O m ->
  (match src_t with
   | STInt (old_w, _) ->
     (match dst_t with
      | STInt (new_w, _) ->
        let sg' = match src_t with
                  | STInt (_, s) -> s
                  | _ -> false in
        ov_cast le old_w new_w sg' m
      | STPtr new_w ->
        let sg' = match src_t with
                  | STInt (_, s) -> s
                  | _ -> false in
        ov_cast le old_w new_w sg' m
      | STFloat _ -> Top)
   | STPtr old_w ->
     (match dst_t with
      | STInt (new_w, _) ->
        let sg' = match src_t with
                  | STInt (_, s) -> s
                  | _ -> false in
        ov_cast le old_w new_w sg' m
      | STPtr new_w ->
        let sg' = match src_t with
                  | STInt (_, s) -> s
                  | _ -> false in
        ov_cast le old_w new_w sg' m
      | STFloat _ -> Top)
   | STFloat _ -> Top)
| Top -> Top

(** val ov_backward_unop :
    bw_unop -> offsm_or_top -> offsm_or_top -> offsm_or_top option **)

let ov_backward_unop _ _ _ =
  None

(** val ov_backward_binop :
    bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top -> offsm_or_top
    option * offsm_or_top option **)

let ov_backward_binop _ _ _ _ =
  (None, None)

(** val ov_backward_cast :
    scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top -> offsm_or_top
    option **)

let ov_backward_cast _ _ _ _ =
  None

(** val scalar_bits : scalar_type -> Zarith_shim.z **)

let scalar_bits = function
| STInt (w, _) -> w
| STPtr w -> w
| STFloat st_double ->
  if st_double
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
  else (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ov_to_offsm : scalar_type -> cval -> offsm_or_top -> offsm_or_top **)

let ov_to_offsm st cv = function
| O m -> O m
| Top ->
  let w = scalar_bits st in
  if Zarith_shim.z_leb w Zarith_shim.z_zero
  then Top
  else O (ov_inject w (vou_of_cval cv))

(** val scalar_to_ctype : scalar_type -> ctype **)

let scalar_to_ctype = function
| STInt (w, sg) -> CTInt { ik_size = w; ik_signed = sg }
| STPtr w -> CTPtr w
| STFloat st_double -> if st_double then CTFloat Double else CTFloat Single

(** val ov_strengthen_v :
    bool -> scalar_type -> cval -> offsm_or_top -> cval **)

let ov_strengthen_v le st cv o =
  let w = scalar_bits st in
  let ty = scalar_to_ctype st in
  let cv' =
    reinterpret (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))) ty cv
  in
  (match o with
   | O m ->
     let vo = ov_basic_find le Zarith_shim.z_zero w m in
     let cv_o =
       reinterpret (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one))))))) ty (cval_of_vou vo)
     in
     cv_narrow cv' cv_o
   | Top -> cv')

type prod_val = { pv_cval : cval; pv_offsm : offsm_or_top }

(** val ov_reduced_unop :
    bool -> scalar_type -> bw_unop -> prod_val -> prod_val **)

let ov_reduced_unop le st op p =
  match op with
  | BwBNot ->
    let o1 = ov_to_offsm st p.pv_cval p.pv_offsm in
    let o2 = ov_forward_unop BwBNot o1 in
    let cv2 =
      forward_unop (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 Zarith_shim.z_one))))))) UBNot (scalar_to_ctype st)
        p.pv_cval
    in
    { pv_cval = (ov_strengthen_v le st cv2 o2); pv_offsm = o2 }
  | _ -> p

(** val cval_project_int : cval -> Zarith_shim.z option **)

let cval_project_int = function
| CVTop (_, _) -> None
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | ISet s ->
        (match s with
         | [] -> None
         | sh :: l -> (match l with
                       | [] -> Some sh
                       | _ :: _ -> None))
      | ITop it ->
        (match it.min with
         | Some a ->
           (match it.max with
            | Some b -> if Zarith_shim.z_eqb a b then Some a else None
            | None -> None)
         | None -> None)
      | _ -> None)
   | None -> None)

(** val ov_reduced_binop :
    bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval ->
    prod_val **)

let ov_reduced_binop le st op p1 p2 cv_res =
  match op with
  | BwShiftlt ->
    let dir = match op with
              | BwShiftlt -> SLeft
              | _ -> SRight in
    let signed = match st with
                 | STInt (_, s) -> s
                 | _ -> false in
    let w = scalar_bits st in
    (match cval_project_int p2.pv_cval with
     | Some sh ->
       (match ov_to_offsm st p1.pv_cval p1.pv_offsm with
        | O m1 ->
          let ores = O (ov_shift le w signed m1 dir sh) in
          { pv_cval = (ov_strengthen_v le st cv_res ores); pv_offsm = ores }
        | Top -> { pv_cval = cv_res; pv_offsm = Top })
     | None -> { pv_cval = cv_res; pv_offsm = Top })
  | BwShiftrt ->
    let dir = match op with
              | BwShiftlt -> SLeft
              | _ -> SRight in
    let signed = match st with
                 | STInt (_, s) -> s
                 | _ -> false in
    let w = scalar_bits st in
    (match cval_project_int p2.pv_cval with
     | Some sh ->
       (match ov_to_offsm st p1.pv_cval p1.pv_offsm with
        | O m1 ->
          let ores = O (ov_shift le w signed m1 dir sh) in
          { pv_cval = (ov_strengthen_v le st cv_res ores); pv_offsm = ores }
        | Top -> { pv_cval = cv_res; pv_offsm = Top })
     | None -> { pv_cval = cv_res; pv_offsm = Top })
  | BwBAnd ->
    let o1 = ov_to_offsm st p1.pv_cval p1.pv_offsm in
    let o2 = ov_to_offsm st p2.pv_cval p2.pv_offsm in
    let ores = ov_forward_binop le op o1 o2 in
    { pv_cval = (ov_strengthen_v le st cv_res ores); pv_offsm = ores }
  | BwBOr ->
    let o1 = ov_to_offsm st p1.pv_cval p1.pv_offsm in
    let o2 = ov_to_offsm st p2.pv_cval p2.pv_offsm in
    let ores = ov_forward_binop le op o1 o2 in
    { pv_cval = (ov_strengthen_v le st cv_res ores); pv_offsm = ores }
  | BwBXor ->
    let o1 = ov_to_offsm st p1.pv_cval p1.pv_offsm in
    let o2 = ov_to_offsm st p2.pv_cval p2.pv_offsm in
    let ores = ov_forward_binop le op o1 o2 in
    { pv_cval = (ov_strengthen_v le st cv_res ores); pv_offsm = ores }
  | _ -> { pv_cval = cv_res; pv_offsm = Top }

(** val ov_reduced_cast :
    bool -> scalar_type -> scalar_type -> prod_val -> cval -> prod_val **)

let ov_reduced_cast le src_t dst_t p cv_res =
  let o1 = ov_to_offsm src_t p.pv_cval p.pv_offsm in
  let ores = ov_forward_cast le src_t dst_t o1 in
  { pv_cval = (ov_strengthen_v le dst_t cv_res ores); pv_offsm = ores }

(** val ov_float32_bits_to_offsm : Zarith_shim.z -> offsm_or_top **)

let ov_float32_bits_to_offsm bits =
  O
    (ov_inject (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
      (vou_singleton
        (z_cast (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) false
          bits)))

(** val ov_float64_bits_to_offsm : Zarith_shim.z -> offsm_or_top **)

let ov_float64_bits_to_offsm bits =
  O
    (ov_inject (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))
      (vou_singleton
        (z_cast (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) false bits)))

(** val ov_merge_split_rem_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let ov_merge_split_rem_upstream e1 b1 r2 _ =
  Zarith_shim.z_add
    (Zarith_shim.z_sub e1 (Zarith_shim.z_add b1 Zarith_shim.z_one)) r2

(** val ov_read_bit_upstream :
    bool -> offsetmap -> Zarith_shim.z -> bit_info **)

let ov_read_bit_upstream le m bit =
  let v = ov_basic_find le bit Zarith_shim.z_one m in
  (match v.vou_val with
   | VInt (lo, hi, rem0, modu0) ->
     let iv = IRange (lo, hi, rem0, modu0) in
     if ival_in_has_zero iv
     then if ival_in_has_nonzero iv then BitZeroOne else BitZero
     else if ival_in_has_nonzero iv then BitOne else BitZero
   | VTop -> BitZeroOne
   | _ -> BitZero)

(** val ov_signed_default_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap **)

let ov_signed_default_upstream le size size_offsm m =
  let sb = ov_sign_bit le size_offsm m in
  om_create size { vou_flags = { v_init = true; v_esc = false }; vou_val =
    sb.vou_val } Zarith_shim.z_one

(** val ov_bnot_float_upstream : bool -> offsetmap -> offsetmap option **)

let ov_bnot_float_upstream is_float_slice m =
  if is_float_slice then None else Some (ov_bnot m)

(** val ov_merge_mismatch_upstream :
    bool -> bw_binop -> offsetmap -> offsetmap -> offsetmap option **)

let ov_merge_mismatch_upstream le op m1 m2 =
  if Zarith_shim.z_eqb (om_size m1) (om_size m2)
  then (match op with
        | BwBAnd -> ov_bitwise_and le m1 m2
        | BwBOr -> ov_bitwise_or le m1 m2
        | BwBXor -> ov_bitwise_xor le m1 m2
        | _ -> None)
  else None

(** val ov_reduced_shift_upstream :
    bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval ->
    prod_val **)

let ov_reduced_shift_upstream le st op p1 p2 cv_res =
  match op with
  | BwShiftlt ->
    let dir = match op with
              | BwShiftlt -> SLeft
              | _ -> SRight in
    let signed = match st with
                 | STInt (_, s) -> s
                 | _ -> false in
    let w = scalar_bits st in
    (match cval_project_int p2.pv_cval with
     | Some sh ->
       (match ov_to_offsm st p1.pv_cval p1.pv_offsm with
        | O m1 ->
          { pv_cval = cv_res; pv_offsm = (O
            (ov_shift le w signed m1 dir sh)) }
        | Top -> { pv_cval = cv_res; pv_offsm = Top })
     | None -> { pv_cval = cv_res; pv_offsm = Top })
  | BwShiftrt ->
    let dir = match op with
              | BwShiftlt -> SLeft
              | _ -> SRight in
    let signed = match st with
                 | STInt (_, s) -> s
                 | _ -> false in
    let w = scalar_bits st in
    (match cval_project_int p2.pv_cval with
     | Some sh ->
       (match ov_to_offsm st p1.pv_cval p1.pv_offsm with
        | O m1 ->
          { pv_cval = cv_res; pv_offsm = (O
            (ov_shift le w signed m1 dir sh)) }
        | Top -> { pv_cval = cv_res; pv_offsm = Top })
     | None -> { pv_cval = cv_res; pv_offsm = Top })
  | _ -> ov_reduced_binop le st op p1 p2 cv_res

(** val ival_top : ival_in **)

let ival_top =
  IRange (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val ob_join :
    offsetmap or_bottom -> offsetmap or_bottom -> offsetmap or_bottom **)

let ob_join a b =
  match a with
  | Bottom -> b
  | Value x -> (match b with
                | Bottom -> a
                | Value y -> Value (om_join x y))

(** val ob_join_list : offsetmap or_bottom list -> offsetmap or_bottom **)

let ob_join_list l =
  fold_right ob_join Bottom l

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

(** val offsets_from :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let rec offsets_from fuel cur modu0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun f -> cur :: (offsets_from f (Zarith_shim.z_add cur modu0) modu0))
    fuel

(** val copy_imprecise : Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let copy_imprecise size om =
  Value (om_create_isotropic size (om_find_imprecise_everywhere om))

(** val copy_at_list :
    Zarith_shim.z -> offsetmap -> Zarith_shim.z list -> offsetmap or_bottom **)

let copy_at_list size om l =
  ob_join_list
    (map (fun o ->
      om_copy_slice o
        (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one) om)
      l)

(** val copy_one :
    base_validity -> ival_in -> Zarith_shim.z -> offsetmap -> offsetmap
    or_bottom **)

let copy_one validity iv size om =
  match trim_by_validity iv size validity with
  | TrInvalid -> Bottom
  | TrSet l -> copy_at_list size om l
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
    then copy_at_list size om (offsets_from (Coq_Z.to_nat n_steps) lo modu0)
    else copy_imprecise size om
  | TrOverlap (_, _) -> copy_imprecise size om

(** val top_offsetmap : Zarith_shim.z -> offsetmap **)

let top_offsetmap size =
  om_create_isotropic size vou_top

(** val upd_paste :
    model_env -> bool -> offsetmap -> Zarith_shim.z -> base_id0 -> ival_in ->
    offsetmap -> offsetmap or_bottom **)

let upd_paste env exact from n0 b iv om =
  om_paste_slice (env_validity env b) exact from n0 iv om

type bw_state =
| BWBottom
| BWTop
| BWMap of offsetmap ptree

(** val bw_default_offsetmap : base_info -> offsetmap or_bottom **)

let bw_default_offsetmap bi =
  match size_from_validity bi.bi_validity with
  | Bottom -> Bottom
  | Value size -> Value (om_create_isotropic size vou_top)

(** val bw_find_or_default :
    model_env -> base_id0 -> offsetmap ptree -> offsetmap or_bottom **)

let bw_find_or_default env b m =
  match pt_find b m with
  | Some om -> Value om
  | None -> bw_default_offsetmap (env b)

(** val vou_is_top : v_or_uninit -> bool **)

let vou_is_top v =
  match v.vou_val with
  | VTop -> (&&) (negb v.vou_flags.v_init) v.vou_flags.v_esc
  | _ -> false

(** val om_is_all_top : offsetmap -> bool **)

let om_is_all_top om =
  forallb (fun sl -> vou_is_top sl.sl_val) om

(** val pt_for_all : (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree -> bool **)

let rec pt_for_all p = function
| Empty -> true
| Leaf (k, v) -> p k v
| Branch (_, _, l, r) -> (&&) (pt_for_all p l) (pt_for_all p r)

(** val bw_bottom : bw_state **)

let bw_bottom =
  BWBottom

(** val bw_top : bw_state **)

let bw_top =
  BWTop

(** val bw_empty : bw_state **)

let bw_empty =
  BWMap pt_empty

(** val bw_combine_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> (offsetmap -> offsetmap -> bool) -> (offsetmap ->
    offsetmap -> offsetmap) -> offsetmap ptree -> offsetmap ptree -> offsetmap
    ptree **)

let bw_combine_hc intern fast_eq val_fast_eq f m1 m2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun _ -> Empty) (fun _ -> Empty) (fun _ o1 o2 ->
    if val_fast_eq o1 o2
    then Some o1
    else let o' = f o1 o2 in if om_is_all_top o' then None else Some o') m1 m2

(** val bw_join_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env ->
    bw_state -> bw_state -> bw_state **)

let bw_join_hc intern fast_eq val_fast_eq _ st1 st2 =
  match st1 with
  | BWBottom -> st2
  | BWTop -> (match st2 with
              | BWBottom -> st1
              | _ -> BWTop)
  | BWMap m1 ->
    (match st2 with
     | BWBottom -> st1
     | BWTop -> BWTop
     | BWMap m2 ->
       BWMap (bw_combine_hc intern fast_eq val_fast_eq om_join m1 m2))

(** val bw_widen_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env ->
    bw_state -> bw_state -> bw_state **)

let bw_widen_hc intern fast_eq val_fast_eq _ st1 st2 =
  match st1 with
  | BWBottom -> st2
  | BWTop -> (match st2 with
              | BWBottom -> st1
              | _ -> BWTop)
  | BWMap m1 ->
    (match st2 with
     | BWBottom -> st1
     | BWTop -> BWTop
     | BWMap m2 ->
       BWMap (bw_combine_hc intern fast_eq val_fast_eq om_widen m1 m2))

(** val bw_join : model_env -> bw_state -> bw_state -> bw_state **)

let bw_join env st1 st2 =
  bw_join_hc (fun t -> t) (fun _ _ -> false) (fun _ _ -> false) env st1 st2

(** val bw_widen : model_env -> bw_state -> bw_state -> bw_state **)

let bw_widen env st1 st2 =
  bw_widen_hc (fun t -> t) (fun _ _ -> false) (fun _ _ -> false) env st1 st2

(** val bw_is_included_hc :
    (offsetmap ptree -> offsetmap ptree -> bool) -> (offsetmap -> offsetmap ->
    bool) -> model_env -> bw_state -> bw_state -> bool **)

let bw_is_included_hc fast_eq val_fast_eq env st1 st2 =
  match st1 with
  | BWBottom -> true
  | BWTop -> (match st2 with
              | BWTop -> true
              | _ -> false)
  | BWMap m1 ->
    (match st2 with
     | BWBottom -> false
     | BWTop -> true
     | BWMap m2 ->
       pt_binary_predicate Pred_Universal (fun a b ->
         if fast_eq a b
         then FD_True
         else (match b with
               | Empty -> FD_True
               | _ -> FD_Unknown))
         (fun _ o1 o2 ->
         if val_fast_eq o1 o2 then true else om_is_included o1 o2) (fun _ ->
         true)
         (pt_for_all (fun b o2 ->
           match bw_default_offsetmap (env b) with
           | Bottom -> true
           | Value d -> om_is_included d o2))
         m1 m2)

(** val bw_is_included : model_env -> bw_state -> bw_state -> bool **)

let bw_is_included env st1 st2 =
  bw_is_included_hc (fun _ _ -> false) (fun _ _ -> false) env st1 st2

(** val bw_narrow_collapses_hc :
    (offsetmap ptree -> offsetmap ptree -> bool) -> (offsetmap -> offsetmap ->
    bool) -> model_env -> bool -> offsetmap ptree -> offsetmap ptree -> bool **)

let bw_narrow_collapses_hc fast_eq val_fast_eq env le m1 m2 =
  pt_binary_predicate Pred_Existential (fun a b ->
    if fast_eq a b then FD_False else FD_Unknown) (fun b o1 o2 ->
    if val_fast_eq o1 o2
    then false
    else (match om_narrow_reinterpret le o1 o2 with
          | Bottom -> bi_is_static (env b)
          | Value _ -> false))
    (fun _ -> false) (fun _ -> false) m1 m2

(** val bw_narrow_merge_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> (offsetmap -> offsetmap -> bool) -> bool -> offsetmap
    ptree -> offsetmap ptree -> offsetmap ptree **)

let bw_narrow_merge_hc intern fast_eq val_fast_eq le m1 m2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun _ o1 o2 ->
    if val_fast_eq o1 o2
    then Some o1
    else (match om_narrow_reinterpret le o1 o2 with
          | Bottom -> None
          | Value om -> Some om))
    m1 m2

(** val bw_narrow_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env -> bool ->
    bw_state -> bw_state -> bw_state **)

let bw_narrow_hc intern fast_eq val_fast_eq env le st1 st2 =
  match st1 with
  | BWBottom -> BWBottom
  | BWTop -> (match st2 with
              | BWBottom -> BWBottom
              | _ -> st2)
  | BWMap m1 ->
    (match st2 with
     | BWBottom -> BWBottom
     | BWTop -> st1
     | BWMap m2 ->
       if fast_eq m1 m2
       then BWMap m1
       else if bw_narrow_collapses_hc fast_eq val_fast_eq env le m1 m2
            then BWBottom
            else BWMap
                   (bw_narrow_merge_hc intern fast_eq val_fast_eq le m1 m2))

(** val bw_narrow : model_env -> bool -> bw_state -> bw_state -> bw_state **)

let bw_narrow env le st1 st2 =
  bw_narrow_hc (fun t -> t) (fun _ _ -> false) (fun _ _ -> false) env le st1
    st2

(** val bw_update_keys_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> offsetmap ptree ->
    (base_id0 * 'a1) list -> (base_id0 -> 'a1 -> offsetmap -> offsetmap
    or_bottom) -> offsetmap ptree **)

let rec bw_update_keys_hc intern env m keys upd =
  match keys with
  | [] -> m
  | p :: rest ->
    let (b, a) = p in
    let m' =
      pt_replace_hc intern (fun cur ->
        match cur with
        | Some om ->
          (match upd b a om with
           | Bottom -> Some om
           | Value om' -> if om_is_all_top om' then None else Some om')
        | None ->
          (match bw_default_offsetmap (env b) with
           | Bottom -> None
           | Value d ->
             (match upd b a d with
              | Bottom -> None
              | Value om' -> if om_is_all_top om' then None else Some om')))
        b m
    in
    bw_update_keys_hc intern env m' rest upd

(** val bw_write_nb :
    model_env -> offsetmap ptree -> (base_id0 * 'a1) list -> (base_id0 -> 'a1
    -> offsetmap -> offsetmap or_bottom) -> bool **)

let bw_write_nb env m keys upd =
  existsb (fun kv ->
    match bw_find_or_default env (fst kv) m with
    | Bottom -> false
    | Value om ->
      (match upd (fst kv) (snd kv) om with
       | Bottom -> false
       | Value _ -> true))
    keys

(** val bw_write_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> offsetmap ptree ->
    (base_id0 * 'a1) list -> (base_id0 -> 'a1 -> offsetmap -> offsetmap
    or_bottom) -> bw_state **)

let bw_write_hc intern env m keys upd =
  if bw_write_nb env m keys upd
  then BWMap (bw_update_keys_hc intern env m keys upd)
  else BWBottom

(** val bw_remove_list_hc :
    (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> offsetmap ptree
    -> offsetmap ptree **)

let rec bw_remove_list_hc intern bs m =
  match bs with
  | [] -> m
  | b :: rest -> bw_remove_list_hc intern rest (pt_remove_hc intern b m)

(** val bw_kill_bases_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> addr_bits -> bw_state
    -> bw_state **)

let bw_kill_bases_hc intern _ addr = function
| BWMap m ->
  if addr_top_all addr
  then BWTop
  else BWMap (bw_remove_list_hc intern (map fst (loc_keys addr)) m)
| x -> x

(** val bw_kill_bases : model_env -> addr_bits -> bw_state -> bw_state **)

let bw_kill_bases env addr st =
  bw_kill_bases_hc (fun t -> t) env addr st

(** val bw_paste_offsetmap_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
    bw_state -> offsetmap -> addr_bits -> Zarith_shim.z -> bw_state **)

let bw_paste_offsetmap_hc intern env _ exact st from dst size =
  match st with
  | BWMap m ->
    if Zarith_shim.z_leb size Zarith_shim.z_zero
    then st
    else if addr_top_all dst
         then BWTop
         else if addr_is_map dst
              then bw_write_hc intern env m (loc_keys dst)
                     (upd_paste env ((&&) exact (single_key (loc_keys dst)))
                       from size)
              else bw_kill_bases_hc intern env dst st
  | x -> x

(** val bw_paste_offsetmap :
    model_env -> bool -> bool -> bw_state -> offsetmap -> addr_bits ->
    Zarith_shim.z -> bw_state **)

let bw_paste_offsetmap env le exact st from dst size =
  bw_paste_offsetmap_hc (fun t -> t) env le exact st from dst size

(** val bw_kill_keys_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> Zarith_shim.z ->
    offsetmap ptree -> (base_id0 * ival_in) list -> offsetmap ptree **)

let rec bw_kill_keys_hc intern env sz m = function
| [] -> m
| p :: rest ->
  let (b, iv) = p in
  let m' =
    match pt_find b m with
    | Some om ->
      (match upd_paste env false (top_offsetmap sz) sz b iv om with
       | Bottom -> pt_remove_hc intern b m
       | Value om' ->
         if om_is_all_top om'
         then pt_remove_hc intern b m
         else pt_add_hc intern b om' m)
    | None -> m
  in
  bw_kill_keys_hc intern env sz m' rest

(** val bw_kill_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> location ->
    bw_state -> bw_state **)

let bw_kill_hc intern env _ loc st =
  match loc.loc_size with
  | SValue sz ->
    if Zarith_shim.z_leb sz Zarith_shim.z_zero
    then st
    else (match st with
          | BWMap m ->
            if addr_top_all loc.loc_addr
            then BWTop
            else if addr_is_map loc.loc_addr
                 then BWMap
                        (bw_kill_keys_hc intern env sz m
                          (loc_keys loc.loc_addr))
                 else bw_kill_bases_hc intern env loc.loc_addr st
          | x -> x)
  | STop -> bw_kill_bases_hc intern env loc.loc_addr st

(** val bw_kill : model_env -> bool -> location -> bw_state -> bw_state **)

let bw_kill env le loc st =
  bw_kill_hc (fun t -> t) env le loc st

(** val bw_store_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
    location -> offsm_or_top -> bw_state -> bw_state **)

let bw_store_hc intern env le exact dst v st =
  match dst.loc_size with
  | SValue sz ->
    if Zarith_shim.z_leb sz Zarith_shim.z_zero
    then st
    else (match v with
          | O src ->
            if Zarith_shim.z_eqb (om_size src) sz
            then bw_paste_offsetmap_hc intern env le exact st src dst.loc_addr
                   sz
            else bw_kill_hc intern env le dst st
          | Top -> bw_kill_hc intern env le dst st)
  | STop -> bw_kill_hc intern env le dst st

(** val bw_store :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let bw_store env le exact dst v st =
  bw_store_hc (fun t -> t) env le exact dst v st

(** val bw_assign_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
    location -> offsm_or_top -> bw_state -> bw_state **)

let bw_assign_hc =
  bw_store_hc

(** val bw_assign :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let bw_assign =
  bw_store

(** val bw_copy_keys :
    model_env -> offsetmap ptree -> (base_id0 * ival_in) list -> Zarith_shim.z
    -> offsetmap or_bottom **)

let bw_copy_keys env m keys size =
  ob_join_list
    (map (fun kv ->
      match bw_find_or_default env (fst kv) m with
      | Bottom -> Bottom
      | Value om -> copy_one (env_validity env (fst kv)) (snd kv) size om)
      keys)

(** val bw_find_loc :
    model_env -> bool -> bw_state -> location -> offsm_or_top **)

let bw_find_loc env _ st loc =
  match st with
  | BWMap m ->
    (match loc.loc_size with
     | SValue sz ->
       if Zarith_shim.z_leb sz Zarith_shim.z_zero
       then Top
       else if addr_top_all loc.loc_addr
            then Top
            else (match bw_copy_keys env m (loc_keys loc.loc_addr) sz with
                  | Bottom -> Top
                  | Value om -> O om)
     | STop -> Top)
  | _ -> Top

(** val bw_extract_lval :
    model_env -> bool -> bw_state -> location -> offsm_or_top **)

let bw_extract_lval =
  bw_find_loc

type bw_expr =
| BELval of location * Zarith_shim.z * bool
| BEConst of Zarith_shim.z * Zarith_shim.z
| BEUnop of bw_unop * bw_expr * Zarith_shim.z
| BEBinop of bw_binop * bw_expr * bw_expr * Zarith_shim.z
| BECast of bw_expr * scalar_type * scalar_type

(** val bw_extract_expr :
    model_env -> bool -> bw_state -> bw_expr -> offsm_or_top **)

let rec bw_extract_expr env le st = function
| BELval (loc, _, _) -> bw_extract_lval env le st loc
| BEConst (z0, w) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero w
  then O (ov_inject w (vou_singleton z0))
  else Top
| BEUnop (op, e1, _) -> ov_forward_unop op (bw_extract_expr env le st e1)
| BEBinop (op, e1, e2, _) ->
  ov_forward_binop le op (bw_extract_expr env le st e1)
    (bw_extract_expr env le st e2)
| BECast (e1, src_t, dst_t) ->
  ov_forward_cast le src_t dst_t (bw_extract_expr env le st e1)

(** val bw_filter_base_hc :
    (offsetmap ptree -> offsetmap ptree) -> (base_id0 -> bool) -> bw_state ->
    bw_state **)

let bw_filter_base_hc intern f st = match st with
| BWMap m -> BWMap (pt_filter_hc intern (fun b _ -> f b) m)
| _ -> st

(** val bw_filter_base : (base_id0 -> bool) -> bw_state -> bw_state **)

let bw_filter_base f st =
  bw_filter_base_hc (fun t -> t) f st

(** val bw_filter_shape_hc :
    (offsetmap ptree -> offsetmap ptree) -> pset -> bw_state -> bw_state **)

let bw_filter_shape_hc intern shape st = match st with
| BWMap m -> BWMap (pt_inter_with_shape_hc intern shape m)
| _ -> st

(** val bw_overwrite_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> pset -> bw_state -> bw_state -> bw_state **)

let bw_overwrite_hc intern fast_eq shape on_st = function
| BWBottom -> BWBottom
| BWTop -> (match on_st with
            | BWBottom -> BWBottom
            | _ -> BWTop)
| BWMap m_by ->
  (match on_st with
   | BWMap m_on ->
     let kept = pt_diff_with_shape_hc intern shape m_on in
     BWMap
     (pt_merge_hc intern fast_eq true (fun _ _ o2 -> Some o2) HEA_Neutral
       HEA_Neutral kept m_by)
   | x -> x)

(** val bw_remove_variables_hc :
    (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
    bw_state **)

let bw_remove_variables_hc intern bs st = match st with
| BWMap m -> BWMap (bw_remove_list_hc intern bs m)
| _ -> st

(** val bw_remove_variables : base_id0 list -> bw_state -> bw_state **)

let bw_remove_variables bs st =
  bw_remove_variables_hc (fun t -> t) bs st

(** val bw_enter_scope_hc :
    (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
    bw_state **)

let bw_enter_scope_hc =
  bw_remove_variables_hc

(** val bw_leave_scope_hc :
    (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
    bw_state **)

let bw_leave_scope_hc =
  bw_remove_variables_hc

(** val bw_finalize_call_hc :
    (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
    bw_state **)

let bw_finalize_call_hc =
  bw_remove_variables_hc

(** val bw_enter_scope : base_id0 list -> bw_state -> bw_state **)

let bw_enter_scope =
  bw_remove_variables

(** val bw_leave_scope : base_id0 list -> bw_state -> bw_state **)

let bw_leave_scope =
  bw_remove_variables

(** val bw_start_call_hc :
    (offsetmap ptree -> offsetmap ptree) ->
    ((base_id0 * location) * offsm_or_top) list -> model_env -> bool ->
    bw_state -> bw_state **)

let bw_start_call_hc intern formals env le st =
  fold_left (fun acc item ->
    let (y, v) = item in
    let (_, loc) = y in bw_store_hc intern env le true loc v acc) formals st

(** val bw_start_call :
    ((base_id0 * location) * offsm_or_top) list -> model_env -> bool ->
    bw_state -> bw_state **)

let bw_start_call formals env le st =
  bw_start_call_hc (fun t -> t) formals env le st

(** val bw_finalize_call : base_id0 list -> bw_state -> bw_state **)

let bw_finalize_call =
  bw_remove_variables

(** val bw_assume_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> location ->
    offsm_or_top -> bw_state -> bw_state **)

let bw_assume_hc intern env le loc expected st =
  match expected with
  | O om_exp ->
    (match loc.loc_size with
     | SValue sz ->
       if (||) (negb (Zarith_shim.z_eqb (om_size om_exp) sz))
            (Zarith_shim.z_leb sz Zarith_shim.z_zero)
       then st
       else (match loc.loc_addr with
             | ABTop (_, _) -> st
             | ABMap m0 ->
               (match m0 with
                | [] -> st
                | p :: l ->
                  let (b, i) = p in
                  (match i with
                   | IBot -> st
                   | IRange (lo0, hi0, r, m) ->
                     (match lo0 with
                      | Some lo ->
                        (match hi0 with
                         | Some hi ->
                           (match l with
                            | [] ->
                              if Zarith_shim.z_eqb lo hi
                              then bw_paste_offsetmap_hc intern env le true st
                                     om_exp (ABMap ((b, (IRange ((Some lo),
                                     (Some hi), r, m))) :: [])) sz
                              else st
                            | _ :: _ -> st)
                         | None -> st)
                      | None -> st))))
     | STop -> st)
  | Top -> st

(** val bw_assume :
    model_env -> bool -> location -> offsm_or_top -> bw_state -> bw_state **)

let bw_assume env le loc expected st =
  bw_assume_hc (fun t -> t) env le loc expected st

(** val bw_store_top_size_upstream :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state option **)

let bw_store_top_size_upstream env le exact dst v st =
  match dst.loc_size with
  | SValue _ -> Some (bw_store env le exact dst v st)
  | STop -> None

(** val bw_store_size0_garbled_upstream :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let bw_store_size0_garbled_upstream _ _ _ dst _ st =
  match dst.loc_size with
  | SValue sz ->
    (match dst.loc_addr with
     | ABTop (_, _) ->
       if Zarith_shim.z_leb sz Zarith_shim.z_zero then BWBottom else st
     | ABMap _ -> st)
  | STop -> st

(** val bw_cexp_is_single_slice : offsetmap -> bool **)

let bw_cexp_is_single_slice = function
| [] -> false
| _ :: l -> (match l with
             | [] -> true
             | _ :: _ -> false)

(** val bw_cexp_norm_val : bool -> offsm_or_top -> offsm_or_top **)

let bw_cexp_norm_val store_redundant = function
| O om ->
  if (&&) (negb store_redundant) (bw_cexp_is_single_slice om)
  then Top
  else O om
| Top -> Top

(** val bw_cexp_inject_int :
    Zarith_shim.z -> Zarith_shim.z -> offsm_or_top **)

let bw_cexp_inject_int size i =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then Top
  else O (ov_inject size (vou_singleton i))

(** val bw_cexp_forward_cast :
    bool -> scalar_type option -> scalar_type option -> bool -> offsm_or_top
    -> offsm_or_top **)

let bw_cexp_forward_cast le src_t dst_t dst_is_bool o = match o with
| O m ->
  (match src_t with
   | Some st_src ->
     (match st_src with
      | STInt (old_sz, signed) ->
        (match dst_t with
         | Some st_dst ->
           (match st_dst with
            | STInt (new_sz, dst_signed) ->
              if dst_is_bool
              then ov_cast le old_sz new_sz signed m
              else ov_forward_cast le (STInt (old_sz, signed)) (STInt (new_sz,
                     dst_signed)) o
            | _ -> ov_forward_cast le st_src st_dst o)
         | None -> Top)
      | _ ->
        (match dst_t with
         | Some st_dst -> ov_forward_cast le st_src st_dst o
         | None -> Top))
   | None -> Top)
| Top -> Top

(** val bw_cexp_to_offsm :
    scalar_type -> cval -> Zarith_shim.z option -> Zarith_shim.z option ->
    offsm_or_top -> offsm_or_top **)

let bw_cexp_to_offsm st cv f32_bits f64_bits o = match o with
| O _ -> o
| Top ->
  (match st with
   | STFloat st_double ->
     if st_double
     then (match f64_bits with
           | Some b64 -> ov_float64_bits_to_offsm b64
           | None -> ov_to_offsm st cv Top)
     else (match f32_bits with
           | Some b32 -> ov_float32_bits_to_offsm b32
           | None -> ov_to_offsm st cv Top)
   | _ -> ov_to_offsm st cv Top)

type bw_unop_plan =
| UnopUseCore of prod_val
| UnopNarrowNative of offsm_or_top * prod_val

(** val bw_cexp_reduced_unop_plan :
    bool -> scalar_type -> bw_unop -> cval -> bool -> Zarith_shim.z option ->
    Zarith_shim.z option -> offsm_or_top -> bw_unop_plan **)

let bw_cexp_reduced_unop_plan le st op cv is_pure_float f32_bits f64_bits o =
  let o1 = bw_cexp_to_offsm st cv f32_bits f64_bits o in
  let p' = ov_reduced_unop le st op { pv_cval = cv; pv_offsm = o1 } in
  if is_pure_float then UnopUseCore p' else UnopNarrowNative (o1, p')

(** val bw_cexp_reduced_binop_prep :
    scalar_type -> bw_binop -> cval -> cval -> Zarith_shim.z option ->
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
    offsm_or_top -> offsm_or_top -> offsm_or_top * offsm_or_top **)

let bw_cexp_reduced_binop_prep st bop lv rv l_f32 l_f64 r_f32 r_f64 lo ro =
  let lo' = bw_cexp_to_offsm st lv l_f32 l_f64 lo in
  let ro' =
    match bop with
    | BwShiftlt -> ro
    | BwShiftrt -> ro
    | _ -> bw_cexp_to_offsm st rv r_f32 r_f64 ro
  in
  (lo', ro')

type bw_binop_finish =
| BinopKeepNativeCval of offsm_or_top
| BinopNarrowCval of prod_val

(** val bw_cexp_reduced_binop_finish :
    bool -> scalar_type -> bw_binop -> cval -> cval -> cval -> offsm_or_top ->
    offsm_or_top -> bw_binop_finish **)

let bw_cexp_reduced_binop_finish le st bop lv rv cv_res lo ro =
  let p' =
    ov_reduced_binop le st bop { pv_cval = lv; pv_offsm = lo } { pv_cval = rv;
      pv_offsm = ro } cv_res
  in
  (match bop with
   | BwShiftlt -> BinopKeepNativeCval p'.pv_offsm
   | _ -> BinopNarrowCval p')

(** val bw_cexp_rewrap_integer :
    bool -> Zarith_shim.z -> bool -> cval -> offsm_or_top -> cval option **)

let bw_cexp_rewrap_integer le w signed cv o = match o with
| O m ->
  if Zarith_shim.z_eqb (om_size m) w
  then Some (ov_strengthen_v le (STInt (w, signed)) cv o)
  else None
| Top -> None

type bw_cast_finish =
| CastKeepNative
| CastStrengthenOnly of cval
| CastNarrowBoth of prod_val

(** val bw_cexp_reduced_cast_finish :
    bool -> scalar_type option -> scalar_type option -> bool -> cval -> cval
    -> offsm_or_top -> offsm_or_top -> bw_cast_finish **)

let bw_cexp_reduced_cast_finish le src_t dst_t dst_is_bool cv_in cv_res o_in o_res =
  match src_t with
  | Some st_src ->
    (match dst_t with
     | Some st_dst ->
       (match o_in with
        | O _ ->
          if dst_is_bool
          then (match o_res with
                | O _ ->
                  CastStrengthenOnly (ov_strengthen_v le st_dst cv_res o_res)
                | Top -> CastKeepNative)
          else CastNarrowBoth
                 (ov_reduced_cast le st_src st_dst { pv_cval = cv_in;
                   pv_offsm = o_in } cv_res)
        | Top -> CastKeepNative)
     | None -> CastKeepNative)
  | None -> CastKeepNative

(** val bw_cexp_store_loc_hc :
    (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
    location -> offsm_or_top -> bw_state -> bw_state **)

let bw_cexp_store_loc_hc intern env le store_redundant loc v st =
  bw_store_hc intern env le true loc (bw_cexp_norm_val store_redundant v) st

(** val bw_cexp_extract_locs_go :
    model_env -> bool -> bool -> bw_state -> location list -> offsm_or_top
    option -> offsm_or_top option **)

let rec bw_cexp_extract_locs_go env le sr st locs acc =
  match locs with
  | [] -> acc
  | loc :: rest ->
    let v = bw_cexp_norm_val sr (bw_extract_lval env le st loc) in
    let acc' = match acc with
               | Some a -> Some (ov_join a v)
               | None -> Some v in
    bw_cexp_extract_locs_go env le sr st rest acc'

(** val bw_cexp_is_empty_or_top : bw_state -> bool **)

let bw_cexp_is_empty_or_top = function
| BWBottom -> false
| BWTop -> true
| BWMap p -> (match p with
              | Empty -> true
              | _ -> false)

(** val bw_cexp_extract_lval_fold :
    model_env -> bool -> bool -> bool -> bool -> bw_state -> location list ->
    offsm_or_top option **)

let bw_cexp_extract_lval_fold env le sr volatile is_scalar st locs =
  if (||) ((||) ((&&) (negb sr) (bw_cexp_is_empty_or_top st)) volatile)
       (negb is_scalar)
  then Some Top
  else bw_cexp_extract_locs_go env le sr st locs None

(** val bw_cexp_overwrite_hc :
    (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap
    ptree -> bool) -> pset -> bw_state -> bw_state -> bw_state **)

let bw_cexp_overwrite_hc intern fast_eq bases st by_st =
  match st with
  | BWBottom -> BWBottom
  | BWTop -> (match by_st with
              | BWBottom -> BWBottom
              | _ -> BWTop)
  | BWMap p ->
    (match p with
     | Empty -> (match by_st with
                 | BWMap _ -> by_st
                 | x -> x)
     | Leaf (_, _) ->
       (match by_st with
        | BWMap _ -> bw_overwrite_hc intern fast_eq bases st by_st
        | x -> x)
     | Branch (_, _, _, _) ->
       (match by_st with
        | BWMap _ -> bw_overwrite_hc intern fast_eq bases st by_st
        | x -> x))

(** val bw_lex_cmp : int -> int -> int **)

let bw_lex_cmp c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val bw_cmp_bool : bool -> bool -> int **)

let bw_cmp_bool a b =
  if a then if b then 0 else 1 else if b then (-1) else 0

(** val bw_cmp_opt_z : Zarith_shim.z option -> Zarith_shim.z option -> int **)

let bw_cmp_opt_z a b =
  match a with
  | Some x -> (match b with
               | Some y -> Zarith_shim.z_compare x y
               | None -> 1)
  | None -> (match b with
             | Some _ -> (-1)
             | None -> 0)

(** val bw_cmp_v_scalar : v_scalar -> v_scalar -> int **)

let bw_cmp_v_scalar a b =
  match a with
  | VBot -> (match b with
             | VBot -> 0
             | _ -> (-1))
  | VZero -> (match b with
              | VBot -> 1
              | VZero -> 0
              | _ -> (-1))
  | VInt (mn1, mx1, r1, m1) ->
    (match b with
     | VInt (mn2, mx2, r2, m2) ->
       bw_lex_cmp (bw_cmp_opt_z mn1 mn2)
         (bw_lex_cmp (bw_cmp_opt_z mx1 mx2)
           (bw_lex_cmp (Zarith_shim.z_compare r1 r2)
             (Zarith_shim.z_compare m1 m2)))
     | _ -> 1)
  | VTop -> (match b with
             | VInt (_, _, _, _) -> (-1)
             | VTop -> 0
             | _ -> 1)

(** val bw_cmp_vou : v_or_uninit -> v_or_uninit -> int **)

let bw_cmp_vou a b =
  bw_lex_cmp (bw_cmp_bool a.vou_flags.v_init b.vou_flags.v_init)
    (bw_lex_cmp (bw_cmp_bool a.vou_flags.v_esc b.vou_flags.v_esc)
      (bw_cmp_v_scalar a.vou_val b.vou_val))

(** val bw_cmp_slice : slice -> slice -> int **)

let bw_cmp_slice a b =
  bw_lex_cmp (Zarith_shim.z_compare a.sl_lo b.sl_lo)
    (bw_lex_cmp (Zarith_shim.z_compare a.sl_hi b.sl_hi)
      (bw_lex_cmp (Zarith_shim.z_compare a.sl_rem b.sl_rem)
        (bw_lex_cmp (Zarith_shim.z_compare a.sl_modu b.sl_modu)
          (bw_cmp_vou a.sl_val b.sl_val))))

(** val bw_cmp_offsm : offsetmap -> offsetmap -> int **)

let rec bw_cmp_offsm a b =
  match a with
  | [] -> (match b with
           | [] -> 0
           | _ :: _ -> (-1))
  | s1 :: r1 ->
    (match b with
     | [] -> 1
     | s2 :: r2 -> bw_lex_cmp (bw_cmp_slice s1 s2) (bw_cmp_offsm r1 r2))

(** val bw_cmp_offsm_or_top : offsm_or_top -> offsm_or_top -> int **)

let bw_cmp_offsm_or_top a b =
  match a with
  | O x -> (match b with
            | O y -> bw_cmp_offsm x y
            | Top -> (-1))
  | Top -> (match b with
            | O _ -> 1
            | Top -> 0)

(** val bw_hash_mask : Zarith_shim.z **)

let bw_hash_mask =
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

(** val bw_hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let bw_hash_mix h x =
  Zarith_shim.z_land
    (Zarith_shim.z_lxor
      (Zarith_shim.z_mul h (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))
      (Zarith_shim.z_land x bw_hash_mask))
    bw_hash_mask

(** val bw_hash_opt_z :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z **)

let bw_hash_opt_z h = function
| Some z0 -> bw_hash_mix (bw_hash_mix h Zarith_shim.z_one) z0
| None -> bw_hash_mix h Zarith_shim.z_zero

(** val bw_hash_vou : v_or_uninit -> Zarith_shim.z **)

let bw_hash_vou v =
  let h0 =
    bw_hash_mix
      (if v.vou_flags.v_init
       then (Zarith_shim.z_2p1 Zarith_shim.z_one)
       else Zarith_shim.z_one)
      (if v.vou_flags.v_esc
       then (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
       else (Zarith_shim.z_2p Zarith_shim.z_one))
  in
  (match v.vou_val with
   | VBot -> bw_hash_mix h0 Zarith_shim.z_one
   | VZero -> bw_hash_mix h0 (Zarith_shim.z_2p Zarith_shim.z_one)
   | VInt (mn, mx, r, m) ->
     bw_hash_mix
       (bw_hash_mix
         (bw_hash_opt_z
           (bw_hash_opt_z
             (bw_hash_mix h0 (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)))
             mn)
           mx)
         r)
       m
   | VTop -> bw_hash_mix h0 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val bw_hash_slice : slice -> Zarith_shim.z **)

let bw_hash_slice s =
  bw_hash_mix
    (bw_hash_mix
      (bw_hash_mix
        (bw_hash_mix
          (bw_hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            Zarith_shim.z_one)) s.sl_lo)
          s.sl_hi)
        s.sl_rem)
      s.sl_modu)
    (bw_hash_vou s.sl_val)

(** val bw_hash_offsm : offsetmap -> Zarith_shim.z **)

let bw_hash_offsm o =
  fold_left (fun acc s -> bw_hash_mix acc (bw_hash_slice s)) o
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val bw_hash_offsm_or_top : offsm_or_top -> Zarith_shim.z **)

let bw_hash_offsm_or_top = function
| O m ->
  bw_hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (bw_hash_offsm m)
| Top ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))

(** val api_ov_default : Zarith_shim.z -> offsetmap **)

let api_ov_default =
  ov_default

(** val api_ov_inject : Zarith_shim.z -> v_or_uninit -> offsetmap **)

let api_ov_inject =
  ov_inject

(** val api_ov_basic_copy :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let api_ov_basic_copy =
  ov_basic_copy

(** val api_ov_basic_paste :
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap
    or_bottom **)

let api_ov_basic_paste =
  ov_basic_paste

(** val api_ov_basic_find :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit **)

let api_ov_basic_find =
  ov_basic_find

(** val api_ov_basic_add :
    bool -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> offsetmap ->
    offsetmap or_bottom **)

let api_ov_basic_add =
  ov_basic_add

(** val api_ov_read_bit : bool -> offsetmap -> Zarith_shim.z -> bit_info **)

let api_ov_read_bit =
  ov_read_bit

(** val api_ov_explode : bool -> offsetmap -> offsetmap **)

let api_ov_explode =
  ov_explode

(** val api_ov_bitwise_or :
    bool -> offsetmap -> offsetmap -> offsetmap option **)

let api_ov_bitwise_or =
  ov_bitwise_or

(** val api_ov_bitwise_and :
    bool -> offsetmap -> offsetmap -> offsetmap option **)

let api_ov_bitwise_and =
  ov_bitwise_and

(** val api_ov_bitwise_xor :
    bool -> offsetmap -> offsetmap -> offsetmap option **)

let api_ov_bitwise_xor =
  ov_bitwise_xor

(** val api_ov_bnot : offsetmap -> offsetmap **)

let api_ov_bnot =
  ov_bnot

(** val api_ov_shift :
    bool -> Zarith_shim.z -> bool -> offsetmap -> shift_dir -> Zarith_shim.z
    -> offsetmap **)

let api_ov_shift =
  ov_shift

(** val api_ov_cast :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap ->
    offsm_or_top **)

let api_ov_cast =
  ov_cast

(** val api_ov_top : offsm_or_top **)

let api_ov_top =
  ov_top

(** val api_ov_is_included : offsm_or_top -> offsm_or_top -> bool **)

let api_ov_is_included =
  ov_is_included

(** val api_ov_join : offsm_or_top -> offsm_or_top -> offsm_or_top **)

let api_ov_join =
  ov_join

(** val api_ov_widen : offsm_or_top -> offsm_or_top -> offsm_or_top **)

let api_ov_widen =
  ov_widen

(** val api_ov_narrow :
    bool -> offsm_or_top -> offsm_or_top -> offsm_or_top or_bottom **)

let api_ov_narrow =
  ov_narrow

(** val api_ov_forward_unop : bw_unop -> offsm_or_top -> offsm_or_top **)

let api_ov_forward_unop =
  ov_forward_unop

(** val api_ov_forward_binop :
    bool -> bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top **)

let api_ov_forward_binop =
  ov_forward_binop

(** val api_ov_forward_cast :
    bool -> scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top **)

let api_ov_forward_cast =
  ov_forward_cast

(** val api_ov_backward_unop :
    bw_unop -> offsm_or_top -> offsm_or_top -> offsm_or_top option **)

let api_ov_backward_unop =
  ov_backward_unop

(** val api_ov_backward_binop :
    bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top -> offsm_or_top
    option * offsm_or_top option **)

let api_ov_backward_binop =
  ov_backward_binop

(** val api_ov_backward_cast :
    scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top -> offsm_or_top
    option **)

let api_ov_backward_cast =
  ov_backward_cast

(** val api_ov_to_offsm :
    scalar_type -> cval -> offsm_or_top -> offsm_or_top **)

let api_ov_to_offsm =
  ov_to_offsm

(** val api_ov_strengthen_v :
    bool -> scalar_type -> cval -> offsm_or_top -> cval **)

let api_ov_strengthen_v =
  ov_strengthen_v

(** val api_ov_reduced_unop :
    bool -> scalar_type -> bw_unop -> prod_val -> prod_val **)

let api_ov_reduced_unop =
  ov_reduced_unop

(** val api_ov_reduced_binop :
    bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval ->
    prod_val **)

let api_ov_reduced_binop =
  ov_reduced_binop

(** val api_ov_reduced_cast :
    bool -> scalar_type -> scalar_type -> prod_val -> cval -> prod_val **)

let api_ov_reduced_cast =
  ov_reduced_cast

(** val api_ov_float32_bits_to_offsm : Zarith_shim.z -> offsm_or_top **)

let api_ov_float32_bits_to_offsm =
  ov_float32_bits_to_offsm

(** val api_ov_float64_bits_to_offsm : Zarith_shim.z -> offsm_or_top **)

let api_ov_float64_bits_to_offsm =
  ov_float64_bits_to_offsm

(** val api_ov_bool_cast_fixed :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap ->
    offsm_or_top **)

let api_ov_bool_cast_fixed =
  ov_cast

(** val api_bw_bottom : bw_state **)

let api_bw_bottom =
  bw_bottom

(** val api_bw_top : bw_state **)

let api_bw_top =
  bw_top

(** val api_bw_empty : bw_state **)

let api_bw_empty =
  bw_empty

(** val api_bw_join : model_env -> bw_state -> bw_state -> bw_state **)

let api_bw_join =
  bw_join

(** val api_bw_widen : model_env -> bw_state -> bw_state -> bw_state **)

let api_bw_widen =
  bw_widen

(** val api_bw_is_included : model_env -> bw_state -> bw_state -> bool **)

let api_bw_is_included =
  bw_is_included

(** val api_bw_narrow :
    model_env -> bool -> bw_state -> bw_state -> bw_state **)

let api_bw_narrow =
  bw_narrow

(** val api_bw_kill_bases : model_env -> addr_bits -> bw_state -> bw_state **)

let api_bw_kill_bases =
  bw_kill_bases

(** val api_bw_paste_offsetmap :
    model_env -> bool -> bool -> bw_state -> offsetmap -> addr_bits ->
    Zarith_shim.z -> bw_state **)

let api_bw_paste_offsetmap =
  bw_paste_offsetmap

(** val api_bw_kill :
    model_env -> bool -> location -> bw_state -> bw_state **)

let api_bw_kill =
  bw_kill

(** val api_bw_store :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let api_bw_store =
  bw_store

(** val api_bw_assign :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let api_bw_assign =
  bw_assign

(** val api_bw_find_loc :
    model_env -> bool -> bw_state -> location -> offsm_or_top **)

let api_bw_find_loc =
  bw_find_loc

(** val api_bw_extract_lval :
    model_env -> bool -> bw_state -> location -> offsm_or_top **)

let api_bw_extract_lval =
  bw_extract_lval

(** val api_bw_extract_expr :
    model_env -> bool -> bw_state -> bw_expr -> offsm_or_top **)

let api_bw_extract_expr =
  bw_extract_expr

(** val api_bw_assume :
    model_env -> bool -> location -> offsm_or_top -> bw_state -> bw_state **)

let api_bw_assume =
  bw_assume

(** val api_bw_filter_base : (base_id0 -> bool) -> bw_state -> bw_state **)

let api_bw_filter_base =
  bw_filter_base

(** val api_bw_remove_variables : base_id0 list -> bw_state -> bw_state **)

let api_bw_remove_variables =
  bw_remove_variables

(** val api_bw_enter_scope : base_id0 list -> bw_state -> bw_state **)

let api_bw_enter_scope =
  bw_enter_scope

(** val api_bw_leave_scope : base_id0 list -> bw_state -> bw_state **)

let api_bw_leave_scope =
  bw_leave_scope

(** val api_bw_start_call :
    ((base_id0 * location) * offsm_or_top) list -> model_env -> bool ->
    bw_state -> bw_state **)

let api_bw_start_call =
  bw_start_call

(** val api_bw_finalize_call : base_id0 list -> bw_state -> bw_state **)

let api_bw_finalize_call =
  bw_finalize_call

(** val api_ov_merge_split_rem_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let api_ov_merge_split_rem_upstream =
  ov_merge_split_rem_upstream

(** val api_ov_read_bit_upstream :
    bool -> offsetmap -> Zarith_shim.z -> bit_info **)

let api_ov_read_bit_upstream =
  ov_read_bit_upstream

(** val api_ov_signed_default_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap **)

let api_ov_signed_default_upstream =
  ov_signed_default_upstream

(** val api_ov_bnot_float_upstream : bool -> offsetmap -> offsetmap option **)

let api_ov_bnot_float_upstream =
  ov_bnot_float_upstream

(** val api_ov_merge_mismatch_upstream :
    bool -> bw_binop -> offsetmap -> offsetmap -> offsetmap option **)

let api_ov_merge_mismatch_upstream =
  ov_merge_mismatch_upstream

(** val api_ov_reduced_shift_upstream :
    bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval ->
    prod_val **)

let api_ov_reduced_shift_upstream =
  ov_reduced_shift_upstream

(** val api_bw_store_top_size_upstream :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state option **)

let api_bw_store_top_size_upstream =
  bw_store_top_size_upstream

(** val api_bw_store_size0_garbled_upstream :
    model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
    bw_state **)

let api_bw_store_size0_garbled_upstream =
  bw_store_size0_garbled_upstream

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
