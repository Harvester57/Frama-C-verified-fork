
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

(** val hd : 'a1 -> 'a1 list -> 'a1 **)

let hd default = function
| [] -> default
| x :: _ -> x

(** val tl : 'a1 list -> 'a1 list **)

let tl = function
| [] -> []
| _ :: l' -> l'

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

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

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

(** val pt_is_empty : 'a1 ptree -> bool **)

let pt_is_empty = function
| Empty -> true
| _ -> false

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

(** val pt_cardinal : 'a1 ptree -> int **)

let rec pt_cardinal = function
| Empty -> 0
| Leaf (_, _) -> Stdlib.succ 0
| Branch (_, _, l, r) -> (+) (pt_cardinal l) (pt_cardinal r)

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

(** val pt_of_list_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z * 'a1) list -> 'a1 ptree **)

let rec pt_of_list_hc intern = function
| [] -> Empty
| p :: rest ->
  let (k, v) = p in pt_add_hc intern k v (pt_of_list_hc intern rest)

(** val pt_of_list : (Zarith_shim.z * 'a1) list -> 'a1 ptree **)

let pt_of_list l =
  pt_of_list_hc (fun x -> x) l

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

(** val pt_inter_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree
    -> 'a1 ptree -> 'a1 ptree **)

let pt_inter_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun _ -> Empty) (fun _ -> Empty) (fun k v1 v2 ->
    if val_fast_eq v1 v2 then Some v1 else decide k v1 v2) t1 t2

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

(** val decide_fast_inclusion :
    ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree ->
    fast_decision **)

let decide_fast_inclusion fast_eq t1 t2 =
  if fast_eq t1 t2
  then FD_True
  else (match t1 with
        | Empty -> FD_True
        | _ -> FD_Unknown)

(** val pt_is_included :
    ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
    bool) -> 'a1 ptree -> 'a1 ptree -> bool **)

let pt_is_included fast_eq val_fast_eq val_le t1 t2 =
  pt_binary_predicate Pred_Universal (decide_fast_inclusion fast_eq)
    (fun _ v1 v2 -> if val_fast_eq v1 v2 then true else val_le v1 v2)
    pt_is_empty (fun _ -> true) t1 t2

(** val pt_equal :
    ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
    bool) -> 'a1 ptree -> 'a1 ptree -> bool **)

let pt_equal fast_eq val_fast_eq val_eq t1 t2 =
  pt_binary_predicate Pred_Universal (fun a b ->
    if fast_eq a b then FD_True else FD_Unknown) (fun _ v1 v2 ->
    if val_fast_eq v1 v2 then true else val_eq v1 v2) pt_is_empty pt_is_empty
    t1 t2

type pset = unit ptree

(** val ps_empty : pset **)

let ps_empty =
  pt_empty

(** val ps_is_empty : pset -> bool **)

let ps_is_empty =
  pt_is_empty

(** val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let ps_add_hc intern k s =
  pt_add_hc intern k () s

(** val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset **)

let rec ps_of_list_hc intern = function
| [] -> ps_empty
| k :: rest -> ps_add_hc intern k (ps_of_list_hc intern rest)

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val nearest_le_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_le_acc target best = function
| [] -> best
| h :: tl0 ->
  if Zarith_shim.z_leb h target
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_max b h)
         | None -> Some h
       in
       nearest_le_acc target best' tl0
  else nearest_le_acc target best tl0

(** val nearest_le :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_le target hs =
  nearest_le_acc target None hs

(** val nearest_ge_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_ge_acc target best = function
| [] -> best
| h :: tl0 ->
  if Zarith_shim.z_leb target h
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_min b h)
         | None -> Some h
       in
       nearest_ge_acc target best' tl0
  else nearest_ge_acc target best tl0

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
  { min = (option_map0 Zarith_shim.z_opp t.max); max =
    (option_map0 Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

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
            { min = (option_map0 (Zarith_shim.z_mul f) t.min); max =
            (option_map0 (Zarith_shim.z_mul f) t.max); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t.modu) in
            { min = (option_map0 (Zarith_shim.z_mul f) t.max); max =
            (option_map0 (Zarith_shim.z_mul f) t.min); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }

type base_id = Zarith_shim.z

(** val base_null : base_id **)

let base_null =
  Zarith_shim.z_zero

type loop_id = Zarith_shim.z

type base_id0 = base_id

(** val base_null0 : base_id0 **)

let base_null0 =
  base_null

type 'a amap = 'a ptree

(** val am_empty : 'a1 amap **)

let am_empty =
  pt_empty

(** val am_find : base_id0 -> 'a1 amap -> 'a1 option **)

let am_find =
  pt_find

(** val am_remove_hc :
    ('a1 ptree -> 'a1 ptree) -> base_id0 -> 'a1 amap -> 'a1 amap **)

let am_remove_hc =
  pt_remove_hc

(** val am_add_hc :
    ('a1 ptree -> 'a1 ptree) -> base_id0 -> 'a1 -> 'a1 amap -> 'a1 amap **)

let am_add_hc =
  pt_add_hc

(** val am_of_list : (base_id0 * 'a1) list -> 'a1 amap **)

let am_of_list =
  pt_of_list

(** val am_to_list : 'a1 amap -> (base_id0 * 'a1) list **)

let am_to_list =
  pt_to_list

type gbounds = { gb_lo : Zarith_shim.z option; gb_hi : Zarith_shim.z option }

(** val opt2 :
    ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 option -> 'a1 option **)

let opt2 f o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Some (f a b)
               | None -> None)
  | None -> None

(** val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_z_eqb o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val gb_zero : gbounds **)

let gb_zero =
  { gb_lo = (Some Zarith_shim.z_zero); gb_hi = (Some Zarith_shim.z_zero) }

(** val gb_singleton : Zarith_shim.z -> gbounds **)

let gb_singleton n0 =
  { gb_lo = (Some n0); gb_hi = (Some n0) }

(** val gb_inject_range : Zarith_shim.z -> Zarith_shim.z -> gbounds **)

let gb_inject_range n1 n2 =
  { gb_lo = (Some (Zarith_shim.z_min n1 n2)); gb_hi = (Some
    (Zarith_shim.z_max n1 n2)) }

(** val gb_enlarge : Zarith_shim.z -> gbounds -> gbounds **)

let gb_enlarge i b =
  { gb_lo = (option_map (Zarith_shim.z_min i) b.gb_lo); gb_hi =
    (option_map (Zarith_shim.z_max i) b.gb_hi) }

(** val gb_lift :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z) -> gbounds -> gbounds -> gbounds **)

let gb_lift fmin fmax b1 b2 =
  { gb_lo = (opt2 fmin b1.gb_lo b2.gb_lo); gb_hi =
    (opt2 fmax b1.gb_hi b2.gb_hi) }

(** val gb_equal : gbounds -> gbounds -> bool **)

let gb_equal b1 b2 =
  (&&) (opt_z_eqb b1.gb_lo b2.gb_lo) (opt_z_eqb b1.gb_hi b2.gb_hi)

(** val gb_is_included : gbounds -> gbounds -> bool **)

let gb_is_included b1 b2 =
  (&&)
    (match b1.gb_lo with
     | Some x ->
       (match b2.gb_lo with
        | Some y -> Zarith_shim.z_leb y x
        | None -> true)
     | None -> (match b2.gb_lo with
                | Some _ -> false
                | None -> true))
    (match b1.gb_hi with
     | Some x ->
       (match b2.gb_hi with
        | Some y -> Zarith_shim.z_leb x y
        | None -> true)
     | None -> (match b2.gb_hi with
                | Some _ -> false
                | None -> true))

(** val gb_delta : gbounds -> gbounds -> gbounds **)

let gb_delta i1 i2 =
  let dmin = opt2 Zarith_shim.z_sub i2.gb_lo i1.gb_lo in
  let dmax = opt2 Zarith_shim.z_sub i2.gb_hi i1.gb_hi in
  { gb_lo = (opt2 Zarith_shim.z_min dmin dmax); gb_hi =
  (opt2 Zarith_shim.z_max dmin dmax) }

(** val gb_join : gbounds -> gbounds -> gbounds **)

let gb_join =
  gb_lift Zarith_shim.z_min Zarith_shim.z_max

(** val gb_add : gbounds -> gbounds -> gbounds **)

let gb_add =
  gb_lift Zarith_shim.z_add Zarith_shim.z_add

(** val gb_narrow : gbounds -> gbounds -> gbounds option **)

let gb_narrow b1 b2 =
  let lo =
    match b1.gb_lo with
    | Some x ->
      (match b2.gb_lo with
       | Some y -> Some (Zarith_shim.z_max x y)
       | None -> Some x)
    | None -> b2.gb_lo
  in
  let hi =
    match b1.gb_hi with
    | Some x ->
      (match b2.gb_hi with
       | Some y -> Some (Zarith_shim.z_min x y)
       | None -> Some x)
    | None -> b2.gb_hi
  in
  (match lo with
   | Some l ->
     (match hi with
      | Some h ->
        if Zarith_shim.z_ltb h l
        then None
        else Some { gb_lo = lo; gb_hi = hi }
      | None -> Some { gb_lo = lo; gb_hi = hi })
   | None -> Some { gb_lo = lo; gb_hi = hi })

(** val gb_succ : gbounds -> gbounds **)

let gb_succ b =
  { gb_lo = (option_map Zarith_shim.z_succ b.gb_lo); gb_hi =
    (option_map Zarith_shim.z_succ b.gb_hi) }

(** val gb_neg : gbounds -> gbounds **)

let gb_neg b =
  { gb_lo = (option_map Zarith_shim.z_opp b.gb_hi); gb_hi =
    (option_map Zarith_shim.z_opp b.gb_lo) }

(** val gb_mul_ct : Zarith_shim.z -> gbounds -> gbounds **)

let gb_mul_ct k b =
  if Zarith_shim.z_leb k Zarith_shim.z_zero
  then { gb_lo = (option_map (Zarith_shim.z_mul k) b.gb_hi); gb_hi =
         (option_map (Zarith_shim.z_mul k) b.gb_lo) }
  else { gb_lo = (option_map (Zarith_shim.z_mul k) b.gb_lo); gb_hi =
         (option_map (Zarith_shim.z_mul k) b.gb_hi) }

(** val gb_mul_inf : Zarith_shim.z option -> Zarith_shim.z option **)

let gb_mul_inf = function
| Some i -> if Zarith_shim.z_eqb i Zarith_shim.z_zero then Some i else None
| None -> None

(** val gb_mul : gbounds -> gbounds -> gbounds **)

let gb_mul b1 b2 =
  let mulmin =
    match b1.gb_lo with
    | Some m -> gb_mul_ct m b2
    | None -> { gb_lo = (gb_mul_inf b2.gb_hi); gb_hi = (gb_mul_inf b2.gb_lo) }
  in
  let mulmax =
    match b1.gb_hi with
    | Some m -> gb_mul_ct m b2
    | None -> { gb_lo = (gb_mul_inf b2.gb_lo); gb_hi = (gb_mul_inf b2.gb_hi) }
  in
  gb_join mulmin mulmax

(** val gb_widen : Zarith_shim.z option -> gbounds -> gbounds -> gbounds **)

let gb_widen threshold b1 b2 =
  let widen_unstable_min = fun o1 o2 -> if opt_z_eqb o1 o2 then o1 else None
  in
  let widen_unstable_max = fun o1 o2 ->
    match threshold with
    | Some n0 ->
      (match o1 with
       | Some i1 ->
         (match o2 with
          | Some i2 ->
            if Zarith_shim.z_eqb i1 i2
            then o1
            else if (&&) (Zarith_shim.z_leb i1 n0) (Zarith_shim.z_leb i2 n0)
                 then Some n0
                 else None
          | None -> None)
       | None -> None)
    | None -> widen_unstable_min o1 o2
  in
  { gb_lo = (widen_unstable_min b1.gb_lo b2.gb_lo); gb_hi =
  (widen_unstable_max b1.gb_hi b2.gb_hi) }

(** val gb_to_itv : gbounds -> itv **)

let gb_to_itv b =
  inject_range b.gb_lo b.gb_hi

(** val gb_from_itv : itv -> gbounds **)

let gb_from_itv i =
  { gb_lo = i.min; gb_hi = i.max }

type gb_sign =
| GSContainsZero
| GSPositive of Zarith_shim.z * Zarith_shim.z option
| GSNegative of Zarith_shim.z option * Zarith_shim.z

(** val gb_classify_sign : gbounds -> gb_sign **)

let gb_classify_sign b =
  match b.gb_lo with
  | Some mn ->
    (match b.gb_hi with
     | Some mx ->
       if Zarith_shim.z_gtb mn Zarith_shim.z_zero
       then GSPositive (mn, (Some mx))
       else if Zarith_shim.z_ltb mx Zarith_shim.z_zero
            then GSNegative ((Some mn), mx)
            else GSContainsZero
     | None ->
       if Zarith_shim.z_gtb mn Zarith_shim.z_zero
       then GSPositive (mn, None)
       else GSContainsZero)
  | None ->
    (match b.gb_hi with
     | Some mx ->
       if Zarith_shim.z_ltb mx Zarith_shim.z_zero
       then GSNegative (None, mx)
       else GSContainsZero
     | None -> GSContainsZero)

(** val div_towards_minus_infty :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let div_towards_minus_infty x y =
  if Zarith_shim.z_gtb y Zarith_shim.z_zero
  then Zarith_shim.z_ediv x y
  else Zarith_shim.z_ediv (Zarith_shim.z_opp x) (Zarith_shim.z_opp y)

(** val div_towards_plus_infty :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let div_towards_plus_infty x y =
  if Zarith_shim.z_ltb y Zarith_shim.z_zero
  then Zarith_shim.z_ediv x y
  else Zarith_shim.z_ediv (Zarith_shim.z_opp x) (Zarith_shim.z_opp y)

(** val gb_backward_nb : gbounds -> gbounds -> gbounds **)

let gb_backward_nb b r =
  let nb_max =
    match gb_classify_sign b with
    | GSContainsZero -> None
    | GSPositive (minb, _) ->
      (match r.gb_hi with
       | Some maxr ->
         if Zarith_shim.z_gtb maxr Zarith_shim.z_zero
         then Some (div_towards_minus_infty maxr minb)
         else Some Zarith_shim.z_zero
       | None -> None)
    | GSNegative (_, maxb) ->
      (match r.gb_lo with
       | Some minr ->
         if Zarith_shim.z_ltb minr Zarith_shim.z_zero
         then Some (div_towards_minus_infty minr maxb)
         else Some Zarith_shim.z_zero
       | None -> None)
  in
  let nb_min =
    match gb_classify_sign r with
    | GSContainsZero -> Some Zarith_shim.z_zero
    | GSPositive (minr, _) ->
      (match b.gb_hi with
       | Some maxb ->
         if Zarith_shim.z_gtb maxb Zarith_shim.z_zero
         then Some (div_towards_plus_infty minr maxb)
         else None
       | None -> Some Zarith_shim.z_zero)
    | GSNegative (_, maxr) ->
      (match b.gb_lo with
       | Some minb ->
         if Zarith_shim.z_ltb minb Zarith_shim.z_zero
         then Some (div_towards_plus_infty maxr minb)
         else None
       | None -> Some Zarith_shim.z_zero)
  in
  { gb_lo = nb_min; gb_hi = nb_max }

type gval = { gv_base : base_id0; gv_itv : itv }

(** val gv_of_int : Zarith_shim.z -> gval **)

let gv_of_int z0 =
  { gv_base = base_null0; gv_itv = (inject_singleton z0) }

(** val gv_of_itv : itv -> gval **)

let gv_of_itv i =
  { gv_base = base_null0; gv_itv = i }

(** val gv_add : gval -> gval -> gval option **)

let gv_add v1 v2 =
  if Zarith_shim.z_eqb v1.gv_base base_null0
  then Some { gv_base = v2.gv_base; gv_itv = (add v1.gv_itv v2.gv_itv) }
  else if Zarith_shim.z_eqb v2.gv_base base_null0
       then Some { gv_base = v1.gv_base; gv_itv = (add v1.gv_itv v2.gv_itv) }
       else None

(** val gv_neg : gval -> gval option **)

let gv_neg v =
  if Zarith_shim.z_eqb v.gv_base base_null0
  then Some { gv_base = base_null0; gv_itv = (neg v.gv_itv) }
  else None

(** val gv_scale : Zarith_shim.z -> gval -> gval option **)

let gv_scale k v =
  if Zarith_shim.z_eqb v.gv_base base_null0
  then Some { gv_base = base_null0; gv_itv = (scale k v.gv_itv) }
  else None

(** val gv_shift : gval -> gbounds -> gval **)

let gv_shift v b =
  { gv_base = v.gv_base; gv_itv = (add v.gv_itv (gb_to_itv b)) }

(** val gv_project_int : gval -> Zarith_shim.z option **)

let gv_project_int v =
  if Zarith_shim.z_eqb v.gv_base base_null0
  then (match v.gv_itv.min with
        | Some a ->
          (match v.gv_itv.max with
           | Some b -> if Zarith_shim.z_eqb a b then Some a else None
           | None -> None)
        | None -> None)
  else None

type gauges_hc_hooks = { gh_mv_intern : (gval ptree -> gval ptree);
                         gh_mv_fast_eq : (gval ptree -> gval ptree -> bool);
                         gh_gv_fast_eq : (gval -> gval -> bool);
                         gh_mc_intern : (gbounds ptree -> gbounds ptree);
                         gh_mc_fast_eq : (gbounds ptree -> gbounds ptree ->
                                         bool);
                         gh_gb_fast_eq : (gbounds -> gbounds -> bool) }

(** val gauges_hc_hooks_default : gauges_hc_hooks **)

let gauges_hc_hooks_default =
  { gh_mv_intern = (fun x -> x); gh_mv_fast_eq = (fun _ _ -> false);
    gh_gv_fast_eq = (fun _ _ -> false); gh_mc_intern = (fun x -> x);
    gh_mc_fast_eq = (fun _ _ -> false); gh_gb_fast_eq = (fun _ _ -> false) }

type iter_info =
| PreciseIteration of Zarith_shim.z
| MultipleIterations of gbounds * gbounds amap

type gstate = { gs_mv : gval amap; gs_loops : (loop_id * iter_info) list }

(** val coeff_of : base_id0 -> iter_info -> gbounds **)

let coeff_of b = function
| PreciseIteration _ -> gb_zero
| MultipleIterations (_, coeffs) ->
  (match am_find b coeffs with
   | Some c -> c
   | None -> gb_zero)

(** val nb_of : iter_info -> gbounds **)

let nb_of = function
| PreciseIteration n0 -> gb_singleton n0
| MultipleIterations (nb, _) -> nb

(** val coeffs_of : base_id0 -> (loop_id * iter_info) list -> gbounds list **)

let coeffs_of b l =
  map (fun sl -> coeff_of b (snd sl)) l

type gauge = { g_ct : gval; g_coeffs : gbounds list }

(** val coeffs_map2 :
    (gbounds -> gbounds -> gbounds) -> gbounds list -> gbounds list -> gbounds
    list **)

let rec coeffs_map2 f l1 l2 =
  match l1 with
  | [] -> l2
  | b1 :: q1 ->
    (match l2 with
     | [] -> l1
     | b2 :: q2 -> (f b1 b2) :: (coeffs_map2 f q1 q2))

(** val gauge_ct : gval -> gauge **)

let gauge_ct v =
  { g_ct = v; g_coeffs = [] }

(** val gauge_neg : gauge -> gauge option **)

let gauge_neg g =
  match gv_neg g.g_ct with
  | Some v -> Some { g_ct = v; g_coeffs = (map gb_neg g.g_coeffs) }
  | None -> None

(** val gauge_mul_ct : Zarith_shim.z -> gauge -> gauge option **)

let gauge_mul_ct k g =
  match gv_scale k g.g_ct with
  | Some v -> Some { g_ct = v; g_coeffs = (map (gb_mul_ct k) g.g_coeffs) }
  | None -> None

(** val gauge_mul : gauge -> gauge -> gauge option **)

let gauge_mul g1 g2 =
  match g1.g_coeffs with
  | [] ->
    (match gv_project_int g1.g_ct with
     | Some k -> gauge_mul_ct k g2
     | None -> None)
  | _ :: _ ->
    (match g2.g_coeffs with
     | [] ->
       (match gv_project_int g2.g_ct with
        | Some k -> gauge_mul_ct k g1
        | None -> None)
     | _ :: _ -> None)

(** val gauge_add : gauge -> gauge -> gauge option **)

let gauge_add g1 g2 =
  match gv_add g1.g_ct g2.g_ct with
  | Some v ->
    Some { g_ct = v; g_coeffs = (coeffs_map2 gb_add g1.g_coeffs g2.g_coeffs) }
  | None -> None

(** val gauge_sub : gauge -> gauge -> gauge option **)

let gauge_sub g1 g2 =
  match gauge_neg g2 with
  | Some n0 -> gauge_add g1 n0
  | None -> None

(** val g_empty : gstate **)

let g_empty =
  { gs_mv = am_empty; gs_loops = [] }

(** val g_top : gstate -> gstate **)

let g_top s =
  { gs_mv = am_empty; gs_loops =
    (map (fun sl ->
      match snd sl with
      | PreciseIteration _ -> sl
      | MultipleIterations (nb, _) ->
        ((fst sl), (MultipleIterations (nb, am_empty))))
      s.gs_loops) }

(** val g_extract_gauge : gstate -> base_id0 -> gauge option **)

let g_extract_gauge s b =
  match am_find b s.gs_mv with
  | Some v -> Some { g_ct = v; g_coeffs = (coeffs_of b s.gs_loops) }
  | None -> None

(** val g_eval_shift :
    (loop_id * iter_info) list -> gbounds list -> gbounds **)

let rec g_eval_shift l cs =
  match l with
  | [] -> gb_zero
  | p :: q ->
    let (_, ii) = p in
    (match cs with
     | [] -> gb_zero
     | c :: qc -> gb_add (gb_mul c (nb_of ii)) (g_eval_shift q qc))

(** val g_eval_gauge : gstate -> gauge -> gval **)

let g_eval_gauge s g =
  gv_shift g.g_ct (g_eval_shift s.gs_loops g.g_coeffs)

(** val g_store_coeffs_hc :
    gauges_hc_hooks -> base_id0 -> (loop_id * iter_info) list -> gbounds list
    -> (loop_id * iter_info) list option **)

let rec g_store_coeffs_hc h b l cs =
  match l with
  | [] -> Some []
  | p :: q ->
    let (s, ii) = p in
    let c = hd gb_zero cs in
    (match g_store_coeffs_hc h b q (tl cs) with
     | Some q' ->
       (match ii with
        | PreciseIteration _ ->
          if gb_equal c gb_zero then Some ((s, ii) :: q') else None
        | MultipleIterations (nb, coeffs) ->
          Some ((s, (MultipleIterations (nb,
            (am_add_hc h.gh_mc_intern b c coeffs)))) :: q'))
     | None -> None)

(** val g_store_gauge_hc :
    gauges_hc_hooks -> base_id0 -> gauge -> gstate -> gstate option **)

let g_store_gauge_hc h b g s =
  match g_store_coeffs_hc h b s.gs_loops g.g_coeffs with
  | Some l ->
    Some { gs_mv = (am_add_hc h.gh_mv_intern b g.g_ct s.gs_mv); gs_loops = l }
  | None -> None

(** val g_store_gauge : base_id0 -> gauge -> gstate -> gstate option **)

let g_store_gauge b g s =
  g_store_gauge_hc gauges_hc_hooks_default b g s

(** val g_kill_base_hc : gauges_hc_hooks -> base_id0 -> gstate -> gstate **)

let g_kill_base_hc h b s =
  { gs_mv = (am_remove_hc h.gh_mv_intern b s.gs_mv); gs_loops =
    (map (fun sl ->
      match snd sl with
      | PreciseIteration _ -> sl
      | MultipleIterations (nb, coeffs) ->
        ((fst sl), (MultipleIterations (nb,
          (am_remove_hc h.gh_mc_intern b coeffs)))))
      s.gs_loops) }

(** val g_kill_base : base_id0 -> gstate -> gstate **)

let g_kill_base b s =
  g_kill_base_hc gauges_hc_hooks_default b s

(** val g_kill_pset_hc : gauges_hc_hooks -> pset -> gstate -> gstate **)

let g_kill_pset_hc h ks s =
  { gs_mv = (pt_diff_with_shape_hc h.gh_mv_intern ks s.gs_mv); gs_loops =
    (map (fun sl ->
      match snd sl with
      | PreciseIteration _ -> sl
      | MultipleIterations (nb, coeffs) ->
        ((fst sl), (MultipleIterations (nb,
          (pt_diff_with_shape_hc h.gh_mc_intern ks coeffs)))))
      s.gs_loops) }

(** val pt_forall : ('a1 -> bool) -> 'a1 ptree -> bool **)

let rec pt_forall p = function
| Empty -> true
| Leaf (_, v) -> p v
| Branch (_, _, l, r) -> (&&) (pt_forall p l) (pt_forall p r)

(** val gv_eqb : gval -> gval -> bool **)

let gv_eqb v1 v2 =
  (&&) (Zarith_shim.z_eqb v1.gv_base v2.gv_base) (itv_eqb v1.gv_itv v2.gv_itv)

(** val gv_join_same : gval -> gval -> gval option **)

let gv_join_same v1 v2 =
  if Zarith_shim.z_eqb v1.gv_base v2.gv_base
  then Some { gv_base = v1.gv_base; gv_itv = (join v1.gv_itv v2.gv_itv) }
  else None

(** val gv_join_same_idem : gval -> gval -> gval option **)

let gv_join_same_idem v1 v2 =
  if gv_eqb v1 v2 then Some v1 else gv_join_same v1 v2

(** val mv_join_same_hc :
    gauges_hc_hooks -> gval amap -> gval amap -> gval amap **)

let mv_join_same_hc h m1 m2 =
  pt_inter_hc h.gh_mv_intern h.gh_mv_fast_eq h.gh_gv_fast_eq (fun _ ->
    gv_join_same_idem) m1 m2

(** val gv_widen : Zarith_shim.z list -> gval -> gval -> gval option **)

let gv_widen hints v1 v2 =
  if Zarith_shim.z_eqb v1.gv_base v2.gv_base
  then Some { gv_base = v1.gv_base; gv_itv =
         (widen hints v1.gv_itv v2.gv_itv) }
  else None

(** val gv_widen_idem : Zarith_shim.z list -> gval -> gval -> gval option **)

let gv_widen_idem hints v1 v2 =
  if gv_eqb v1 v2 then Some v1 else gv_widen hints v1 v2

(** val mv_widen_hc :
    gauges_hc_hooks -> Zarith_shim.z list -> gval amap -> gval amap -> gval
    amap **)

let mv_widen_hc h hints m1 m2 =
  pt_inter_hc h.gh_mv_intern h.gh_mv_fast_eq h.gh_gv_fast_eq (fun _ v1 v2 ->
    gv_widen_idem hints v1 v2) m1 m2

(** val gv_is_included : gval -> gval -> bool **)

let gv_is_included v1 v2 =
  (&&) (Zarith_shim.z_eqb v1.gv_base v2.gv_base)
    (is_included v1.gv_itv v2.gv_itv)

(** val gv_is_included_refl_b : gval -> gval -> bool **)

let gv_is_included_refl_b v1 v2 =
  if gv_eqb v1 v2 then true else gv_is_included v1 v2

(** val mv_is_included_hc :
    gauges_hc_hooks -> gval amap -> gval amap -> bool **)

let mv_is_included_hc h m1 m2 =
  pt_is_included h.gh_mv_fast_eq h.gh_gv_fast_eq (fun v2 v1 ->
    gv_is_included_refl_b v1 v2) m2 m1

(** val mv_equal_hc : gauges_hc_hooks -> gval amap -> gval amap -> bool **)

let mv_equal_hc h m1 m2 =
  pt_equal h.gh_mv_fast_eq h.gh_gv_fast_eq gv_eqb m1 m2

(** val mc_merge_hc :
    gauges_hc_hooks -> (gbounds -> gbounds -> gbounds) -> gbounds amap ->
    gbounds amap -> gbounds amap **)

let mc_merge_hc h f m1 m2 =
  pt_merge_hc h.gh_mc_intern h.gh_mc_fast_eq true (fun _ c1 c2 -> Some
    (if h.gh_gb_fast_eq c1 c2
     then c1
     else if gb_equal c1 c2 then c1 else f c1 c2))
    (HEA_Traversing (fun _ c1 -> Some (f c1 gb_zero))) (HEA_Traversing
    (fun _ c2 -> Some (f gb_zero c2))) m1 m2

(** val mc_join_hc :
    gauges_hc_hooks -> gbounds amap -> gbounds amap -> gbounds amap **)

let mc_join_hc h =
  mc_merge_hc h gb_join

(** val mc_widen_hc :
    gauges_hc_hooks -> gbounds amap -> gbounds amap -> gbounds amap **)

let mc_widen_hc h =
  mc_merge_hc h (gb_widen None)

(** val mc_is_included_hc :
    gauges_hc_hooks -> gbounds amap -> gbounds amap -> bool **)

let mc_is_included_hc h m1 m2 =
  pt_binary_predicate Pred_Universal (fun a b ->
    if h.gh_mc_fast_eq a b then FD_True else FD_Unknown) (fun _ c1 c2 ->
    if h.gh_gb_fast_eq c1 c2 then true else gb_is_included c1 c2)
    (pt_forall (fun c1 -> gb_equal gb_zero c1))
    (pt_forall (fun c2 -> gb_is_included gb_zero c2)) m1 m2

(** val mc_equal_hc :
    gauges_hc_hooks -> gbounds amap -> gbounds amap -> bool **)

let mc_equal_hc h m1 m2 =
  pt_equal h.gh_mc_fast_eq h.gh_gb_fast_eq gb_equal m1 m2

(** val mc_restrict_hc :
    gauges_hc_hooks -> 'a1 amap -> gbounds amap -> gbounds amap **)

let mc_restrict_hc h mv mc =
  pt_inter_with_shape_hc h.gh_mc_intern mv mc

(** val delta_mv_hc :
    gauges_hc_hooks -> gval amap -> gval amap -> gbounds amap **)

let delta_mv_hc h m1 m2 =
  pt_generic_merge_hc h.gh_mc_intern (fun _ _ -> None) (fun _ -> Empty)
    (fun _ -> Empty) (fun _ v1 v2 ->
    if Zarith_shim.z_eqb v1.gv_base v2.gv_base
    then Some (gb_delta (gb_from_itv v1.gv_itv) (gb_from_itv v2.gv_itv))
    else None) m1 m2

(** val gv_minus_bounds : gval -> gbounds -> gval **)

let gv_minus_bounds v c =
  { gv_base = v.gv_base; gv_itv =
    (gb_to_itv (gb_delta c (gb_from_itv v.gv_itv))) }

(** val mv_minus_mc_hc :
    gauges_hc_hooks -> gval amap -> gbounds amap -> gval amap **)

let mv_minus_mc_hc h mv mc =
  pt_generic_merge_hc h.gh_mv_intern (fun _ _ -> None) (fun t -> t) (fun _ ->
    Empty) (fun _ v c -> Some (gv_minus_bounds v c)) mv mc

(** val mv_forget_hc :
    gauges_hc_hooks -> gbounds -> gval amap -> gbounds amap -> gval amap **)

let mv_forget_hc h nb mv mc =
  pt_generic_merge_hc h.gh_mv_intern (fun _ _ -> None) (fun t -> t) (fun _ ->
    Empty) (fun _ v c -> Some (gv_shift v (gb_mul nb c))) mv mc

type gloops = (loop_id * iter_info) list

(** val g_enter_loop : loop_id -> gstate -> gstate **)

let g_enter_loop l s =
  { gs_mv = s.gs_mv; gs_loops = ((l, (PreciseIteration
    Zarith_shim.z_zero)) :: s.gs_loops) }

(** val g_inc_hc : gauges_hc_hooks -> gstate -> gstate option **)

let g_inc_hc h s =
  match s.gs_loops with
  | [] -> None
  | p :: q ->
    let (id, i) = p in
    (match i with
     | PreciseIteration n0 ->
       Some { gs_mv = s.gs_mv; gs_loops = ((id, (PreciseIteration
         (Zarith_shim.z_add n0 Zarith_shim.z_one))) :: q) }
     | MultipleIterations (nb, coeffs) ->
       Some { gs_mv = (mv_minus_mc_hc h s.gs_mv coeffs); gs_loops = ((id,
         (MultipleIterations ((gb_succ nb), coeffs))) :: q) })

(** val g_inc : gstate -> gstate option **)

let g_inc s =
  g_inc_hc gauges_hc_hooks_default s

(** val g_leave_loop_hc :
    gauges_hc_hooks -> loop_id -> gstate -> gstate option **)

let g_leave_loop_hc h l s =
  match s.gs_loops with
  | [] -> None
  | p :: q ->
    let (id, ii) = p in
    if Zarith_shim.z_eqb l id
    then (match ii with
          | PreciseIteration _ -> Some { gs_mv = s.gs_mv; gs_loops = q }
          | MultipleIterations (nb, coeffs) ->
            Some { gs_mv = (mv_forget_hc h nb s.gs_mv coeffs); gs_loops = q })
    else None

(** val g_leave_loop : loop_id -> gstate -> gstate option **)

let g_leave_loop l s =
  g_leave_loop_hc gauges_hc_hooks_default l s

(** val g_kill_bases_hc :
    gauges_hc_hooks -> base_id0 list -> gstate -> gstate **)

let g_kill_bases_hc h bs s =
  fold_left (fun acc b -> g_kill_base_hc h b acc) bs s

(** val g_kill_bases : base_id0 list -> gstate -> gstate **)

let g_kill_bases bs s =
  g_kill_bases_hc gauges_hc_hooks_default bs s

(** val remove_coeffs_nat_hc :
    gauges_hc_hooks -> gbounds amap -> int -> gval amap -> gval amap **)

let rec remove_coeffs_nat_hc h coeffs n0 ct =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> ct)
    (fun n' ->
    remove_coeffs_nat_hc h coeffs n' (mv_minus_mc_hc h ct coeffs))
    n0

(** val remove_coeffs_hc :
    gauges_hc_hooks -> gbounds amap -> Zarith_shim.z -> gval amap -> gval amap **)

let remove_coeffs_hc h coeffs l ct =
  remove_coeffs_nat_hc h coeffs (Z.to_nat l) ct

(** val restrict_ii_hc :
    gauges_hc_hooks -> gval amap -> iter_info -> iter_info **)

let restrict_ii_hc h mv = function
| PreciseIteration n0 -> PreciseIteration n0
| MultipleIterations (nb, coeffs) ->
  MultipleIterations (nb, (mc_restrict_hc h mv coeffs))

(** val restrict_hc : gauges_hc_hooks -> gval amap -> gloops -> gloops **)

let restrict_hc h mv l =
  map (fun sl -> ((fst sl), (restrict_ii_hc h mv (snd sl)))) l

(** val join_consecutive_lambda_hc :
    gauges_hc_hooks -> Zarith_shim.z -> gval amap -> gval amap -> (gbounds
    amap * gval amap) * gval amap **)

let join_consecutive_lambda_hc h l ct1 ct2 =
  let coeffs = delta_mv_hc h ct1 ct2 in
  ((coeffs, (remove_coeffs_hc h coeffs l ct1)),
  (remove_coeffs_hc h coeffs (Zarith_shim.z_add l Zarith_shim.z_one) ct2))

(** val join_same_lambda_hc :
    gauges_hc_hooks -> gval amap -> gval amap -> gval amap **)

let join_same_lambda_hc =
  mv_join_same_hc

(** val join_head_hc :
    gauges_hc_hooks -> bool -> iter_info -> iter_info -> gval amap -> gval
    amap -> bool -> ((gval amap * gval amap) * iter_info) * bool **)

let join_head_hc h upstream i1 i2 ct1 ct2 joined_iter =
  match i1 with
  | PreciseIteration n1 ->
    (match i2 with
     | PreciseIteration n2 ->
       let nb = gb_inject_range n1 n2 in
       if Zarith_shim.z_eqb (Zarith_shim.z_sub n1 n2) Zarith_shim.z_zero
       then (((ct1, ct2), (PreciseIteration n1)), false)
       else if Zarith_shim.z_eqb (Zarith_shim.z_sub n1 n2) Zarith_shim.z_one
            then let r = join_consecutive_lambda_hc h n2 ct2 ct1 in
                 if upstream
                 then ((((snd (fst r)), (snd r)), (MultipleIterations (nb,
                        (fst (fst r))))), true)
                 else ((((snd r), (snd (fst r))), (MultipleIterations (nb,
                        (fst (fst r))))), true)
            else if Zarith_shim.z_eqb (Zarith_shim.z_sub n1 n2)
                      (Zarith_shim.z_opp Zarith_shim.z_one)
                 then let r = join_consecutive_lambda_hc h n1 ct1 ct2 in
                      ((((snd (fst r)), (snd r)), (MultipleIterations (nb,
                      (fst (fst r))))), true)
                 else (((am_empty, am_empty), (MultipleIterations (nb,
                        am_empty))), true)
     | MultipleIterations (nb2, c2) ->
       ((((remove_coeffs_hc h c2 n1 ct1), ct2), (MultipleIterations
         ((gb_enlarge n1 nb2), c2))), true))
  | MultipleIterations (nb1, c1) ->
    (match i2 with
     | PreciseIteration n2 ->
       (((ct1, (remove_coeffs_hc h c1 n2 ct2)), (MultipleIterations
         ((gb_enlarge n2 nb1), c1))), true)
     | MultipleIterations (nb2, c2) ->
       (((ct1, ct2), (MultipleIterations ((gb_join nb1 nb2),
         (mc_join_hc h c1 c2)))), joined_iter))

(** val join_iterations_gen_hc :
    gauges_hc_hooks -> bool -> gval amap -> gloops -> gval amap -> gloops ->
    (((gval amap * gval amap) * gloops) * bool) option **)

let rec join_iterations_gen_hc h upstream ct1 l1 ct2 l2 =
  match l1 with
  | [] ->
    (match l2 with
     | [] -> Some (((ct1, ct2), []), false)
     | _ :: _ -> None)
  | p :: q1 ->
    let (id1, i1) = p in
    (match l2 with
     | [] -> None
     | p0 :: q2 ->
       let (id2, i2) = p0 in
       if Zarith_shim.z_eqb id1 id2
       then (match join_iterations_gen_hc h upstream ct1 q1 ct2 q2 with
             | Some r ->
               let hd0 =
                 join_head_hc h upstream i1 i2 (fst (fst (fst r)))
                   (snd (fst (fst r))) (snd r)
               in
               Some ((((fst (fst (fst hd0))), (snd (fst (fst hd0)))), ((id1,
               (snd (fst hd0))) :: (snd (fst r)))), (snd hd0))
             | None -> None)
       else None)

(** val g_join_gen_hc :
    gauges_hc_hooks -> bool -> gstate -> gstate -> gstate option **)

let g_join_gen_hc h upstream s1 s2 =
  match join_iterations_gen_hc h upstream s1.gs_mv s1.gs_loops s2.gs_mv
          s2.gs_loops with
  | Some r ->
    let ct = join_same_lambda_hc h (fst (fst (fst r))) (snd (fst (fst r))) in
    Some { gs_mv = ct; gs_loops = (restrict_hc h ct (snd (fst r))) }
  | None -> None

(** val g_join_gen : bool -> gstate -> gstate -> gstate option **)

let g_join_gen upstream s1 s2 =
  g_join_gen_hc gauges_hc_hooks_default upstream s1 s2

(** val g_join_upstream : gstate -> gstate -> gstate option **)

let g_join_upstream =
  g_join_gen true

(** val g_join : gstate -> gstate -> gstate option **)

let g_join =
  g_join_gen false

(** val g_join_hc : gauges_hc_hooks -> gstate -> gstate -> gstate option **)

let g_join_hc h =
  g_join_gen_hc h false

(** val ii_is_included_hc :
    gauges_hc_hooks -> iter_info -> iter_info -> bool **)

let ii_is_included_hc h i1 i2 =
  match i1 with
  | PreciseIteration n1 ->
    (match i2 with
     | PreciseIteration n2 -> Zarith_shim.z_eqb n1 n2
     | MultipleIterations (_, _) -> false)
  | MultipleIterations (nb1, c1) ->
    (match i2 with
     | PreciseIteration _ -> false
     | MultipleIterations (nb2, c2) ->
       (&&) (gb_is_included nb1 nb2) (mc_is_included_hc h c1 c2))

(** val loops_is_included_hc : gauges_hc_hooks -> gloops -> gloops -> bool **)

let rec loops_is_included_hc h l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: q1 ->
    let (_, i1) = p in
    (match l2 with
     | [] -> false
     | p0 :: q2 ->
       let (_, i2) = p0 in
       (&&) (ii_is_included_hc h i1 i2) (loops_is_included_hc h q1 q2))

(** val g_is_included_hc : gauges_hc_hooks -> gstate -> gstate -> bool **)

let g_is_included_hc h s1 s2 =
  (&&) (mv_is_included_hc h s1.gs_mv s2.gs_mv)
    (loops_is_included_hc h s1.gs_loops s2.gs_loops)

(** val g_is_included : gstate -> gstate -> bool **)

let g_is_included s1 s2 =
  g_is_included_hc gauges_hc_hooks_default s1 s2

(** val iter_info_eqb_hc :
    gauges_hc_hooks -> iter_info -> iter_info -> bool **)

let iter_info_eqb_hc h i1 i2 =
  match i1 with
  | PreciseIteration n1 ->
    (match i2 with
     | PreciseIteration n2 -> Zarith_shim.z_eqb n1 n2
     | MultipleIterations (_, _) -> false)
  | MultipleIterations (nb1, c1) ->
    (match i2 with
     | PreciseIteration _ -> false
     | MultipleIterations (nb2, c2) ->
       (&&) (gb_equal nb1 nb2) (mc_equal_hc h c1 c2))

(** val nb_widen : bool -> gbounds -> gbounds -> gbounds **)

let nb_widen widen_nb nb1 nbj =
  if widen_nb
  then let w = gb_widen None nb1 nbj in
       (match w.gb_lo with
        | Some _ -> w
        | None -> { gb_lo = (Some Zarith_shim.z_zero); gb_hi = w.gb_hi })
  else gb_join nb1 nbj

(** val widen_ii_hc :
    gauges_hc_hooks -> bool -> iter_info -> iter_info -> iter_info **)

let widen_ii_hc h widen_nb i1 ij =
  match i1 with
  | PreciseIteration _ -> ij
  | MultipleIterations (nb1, c1) ->
    (match ij with
     | PreciseIteration _ -> ij
     | MultipleIterations (nbj, cj) ->
       MultipleIterations ((nb_widen widen_nb nb1 nbj), (mc_widen_hc h c1 cj)))

(** val widen_l_hc :
    gauges_hc_hooks -> loop_id -> bool -> gloops -> gloops -> gloops **)

let rec widen_l_hc h stmt in_state l1 lj =
  match l1 with
  | [] -> lj
  | p :: q1 ->
    let (s1, i1) = p in
    (match lj with
     | [] -> lj
     | p0 :: qj ->
       let (_, ij) = p0 in
       let i =
         widen_ii_hc h ((||) (Zarith_shim.z_eqb stmt s1) (negb in_state)) i1
           ij
       in
       if iter_info_eqb_hc h i ij
       then (s1, i) :: (widen_l_hc h stmt in_state q1 qj)
       else (s1, i) :: qj)

(** val g_widen_gen_hc :
    gauges_hc_hooks -> bool -> Zarith_shim.z list -> loop_id -> gstate ->
    gstate -> gstate option **)

let g_widen_gen_hc h upstream hints stmt s1 s2 =
  match join_iterations_gen_hc h upstream s1.gs_mv s1.gs_loops s2.gs_mv
          s2.gs_loops with
  | Some r ->
    let ct1 = fst (fst (fst r)) in
    let ct2 = snd (fst (fst r)) in
    let lj = snd (fst r) in
    let joined_iter = snd r in
    let ctj = join_same_lambda_hc h ct1 ct2 in
    let in_state = existsb (fun sl -> Zarith_shim.z_eqb stmt (fst sl)) lj in
    let ct = if joined_iter then ctj else mv_widen_hc h hints ct1 ctj in
    let l =
      if mv_equal_hc h ctj ct2
      then widen_l_hc h stmt in_state s1.gs_loops lj
      else lj
    in
    Some { gs_mv = ct; gs_loops = (restrict_hc h ct l) }
  | None -> None

(** val g_widen_gen :
    bool -> Zarith_shim.z list -> loop_id -> gstate -> gstate -> gstate option **)

let g_widen_gen upstream hints stmt s1 s2 =
  g_widen_gen_hc gauges_hc_hooks_default upstream hints stmt s1 s2

(** val g_widen_upstream : loop_id -> gstate -> gstate -> gstate option **)

let g_widen_upstream stmt s1 s2 =
  g_widen_gen true [] stmt s1 s2

(** val g_widen : loop_id -> gstate -> gstate -> gstate option **)

let g_widen stmt s1 s2 =
  g_widen_gen false [] stmt s1 s2

(** val g_widen_hc :
    gauges_hc_hooks -> loop_id -> gstate -> gstate -> gstate option **)

let g_widen_hc h stmt s1 s2 =
  g_widen_gen_hc h false [] stmt s1 s2

(** val g_narrow : gstate -> gstate -> gstate **)

let g_narrow s1 _ =
  s1

type gtyp =
| GTInt of Zarith_shim.z * bool
| GTPtr
| GTOther

type gconfig = { cfg_signed_overflow : bool; cfg_unsigned_overflow : 
                 bool; cfg_ptr_bits : Zarith_shim.z }

(** val gconfig_default : gconfig **)

let gconfig_default =
  { cfg_signed_overflow = true; cfg_unsigned_overflow = false; cfg_ptr_bits =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))) }

(** val cfg_overflow_alarm : gconfig -> bool -> bool **)

let cfg_overflow_alarm cfg = function
| true -> cfg.cfg_signed_overflow
| false -> cfg.cfg_unsigned_overflow

(** val gtyp_range : gconfig -> gtyp -> (Zarith_shim.z * bool) option **)

let gtyp_range cfg = function
| GTInt (bits, sg) -> Some (bits, sg)
| GTPtr -> Some (cfg.cfg_ptr_bits, false)
| GTOther -> None

type gbinop =
| GPlusA
| GMinusA
| GMult
| GPlusPI of Zarith_shim.z
| GMinusPI of Zarith_shim.z

type gexp =
| GELeaf of gtyp * gval option
| GEVar of gtyp * gval option * base_id0
| GECast of gtyp * gval option * gexp
| GENeg of gtyp * gval option * gexp
| GEBin of gtyp * gval option * gbinop * gexp * gexp

(** val gexp_typ : gexp -> gtyp **)

let gexp_typ = function
| GELeaf (ty, _) -> ty
| GEVar (ty, _, _) -> ty
| GECast (ty, _, _) -> ty
| GENeg (ty, _, _) -> ty
| GEBin (ty, _, _, _, _) -> ty

(** val gexp_oracle : gexp -> gval option **)

let gexp_oracle = function
| GELeaf (_, o) -> o
| GEVar (_, o, _) -> o
| GECast (_, o, _) -> o
| GENeg (_, o, _) -> o
| GEBin (_, o, _, _, _) -> o

(** val gt_range_lo : Zarith_shim.z -> bool -> Zarith_shim.z **)

let gt_range_lo bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val gt_range_hi : Zarith_shim.z -> bool -> Zarith_shim.z **)

let gt_range_hi bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val gt_range_itv : Zarith_shim.z -> bool -> itv **)

let gt_range_itv bits signed =
  inject_range (Some (gt_range_lo bits signed)) (Some
    (gt_range_hi bits signed))

(** val gt_bind : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option **)

let gt_bind o f =
  match o with
  | Some a -> f a
  | None -> None

(** val gt_fallback : gval option -> gauge option -> gauge option **)

let gt_fallback o = function
| Some g -> Some g
| None -> option_map gauge_ct o

(** val g_coeffs_truncated :
    base_id0 -> (loop_id * iter_info) list -> gbounds list **)

let rec g_coeffs_truncated b = function
| [] -> []
| p :: q ->
  let (_, i) = p in
  (match i with
   | PreciseIteration _ -> gb_zero :: (g_coeffs_truncated b q)
   | MultipleIterations (_, coeffs) ->
     (match am_find b coeffs with
      | Some c -> c :: (g_coeffs_truncated b q)
      | None -> []))

(** val g_gauge_from_state_upstream : gstate -> base_id0 -> gauge option **)

let g_gauge_from_state_upstream s b =
  match am_find b s.gs_mv with
  | Some v -> Some { g_ct = v; g_coeffs = (g_coeffs_truncated b s.gs_loops) }
  | None -> None

(** val gt_is_ptr_typ : gtyp -> bool **)

let gt_is_ptr_typ = function
| GTPtr -> true
| _ -> false

(** val gt_keeps_ptr : gconfig -> gtyp -> bool **)

let gt_keeps_ptr cfg = function
| GTInt (bits, _) -> Zarith_shim.z_leb cfg.cfg_ptr_bits bits
| GTPtr -> true
| GTOther -> false

(** val gt_fits_skip : bool -> gconfig -> bool -> gtyp -> bool -> bool **)

let gt_fits_skip strict cfg is_cast ty sg =
  (&&) ((&&) (negb is_cast) (cfg_overflow_alarm cfg sg))
    (negb ((&&) strict (gt_is_ptr_typ ty)))

(** val gt_fits_check :
    bool -> gconfig -> gstate -> bool -> gtyp -> Zarith_shim.z -> bool ->
    gauge -> gauge option **)

let gt_fits_check strict cfg s is_cast ty bits sg g =
  let v = g_eval_gauge s g in
  if Zarith_shim.z_eqb v.gv_base base_null0
  then if is_included v.gv_itv (gt_range_itv bits sg) then Some g else None
  else if (&&) ((&&) strict is_cast) (negb (gt_keeps_ptr cfg ty))
       then None
       else Some g

(** val g_fits_gen :
    bool -> gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option **)

let g_fits_gen strict cfg s is_cast ty g =
  match gtyp_range cfg ty with
  | Some p ->
    let (bits, sg) = p in
    if gt_fits_skip strict cfg is_cast ty sg
    then Some g
    else gt_fits_check strict cfg s is_cast ty bits sg g
  | None -> None

(** val g_binop_gauge : gbinop -> gauge -> gauge -> gauge option **)

let g_binop_gauge op g1 g2 =
  match op with
  | GPlusA -> gauge_add g1 g2
  | GMinusA -> gauge_sub g1 g2
  | GMult -> gauge_mul g1 g2
  | GPlusPI size -> gt_bind (gauge_mul_ct size g2) (gauge_add g1)
  | GMinusPI size ->
    gt_bind (gauge_mul_ct size g2) (fun m ->
      gt_bind (gauge_neg m) (gauge_add g1))

(** val g_translate_gen :
    bool -> gconfig -> gstate -> gexp -> gauge option **)

let rec g_translate_gen strict cfg s e =
  gt_fallback (gexp_oracle e)
    (match e with
     | GELeaf (_, _) -> None
     | GEVar (_, _, b) ->
       if strict then g_extract_gauge s b else g_gauge_from_state_upstream s b
     | GECast (ty, _, e1) ->
       gt_bind (g_translate_gen strict cfg s e1)
         (g_fits_gen strict cfg s true ty)
     | GENeg (_, _, e1) ->
       gt_bind (g_translate_gen strict cfg s e1) (fun g1 ->
         gt_bind (gauge_neg g1) (g_fits_gen strict cfg s false (gexp_typ e1)))
     | GEBin (ty, _, op, e1, e2) ->
       gt_bind (g_translate_gen strict cfg s e1) (fun g1 ->
         gt_bind (g_translate_gen strict cfg s e2) (fun g2 ->
           gt_bind (g_binop_gauge op g1 g2) (g_fits_gen strict cfg s false ty))))

(** val g_fits_in_type :
    gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option **)

let g_fits_in_type =
  g_fits_gen true

(** val g_fits_in_type_upstream :
    gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option **)

let g_fits_in_type_upstream =
  g_fits_gen false

(** val g_translate_exp : gconfig -> gstate -> gexp -> gauge option **)

let g_translate_exp =
  g_translate_gen true

(** val g_translate_exp_upstream :
    gconfig -> gstate -> gexp -> gauge option **)

let g_translate_exp_upstream =
  g_translate_gen false

type gdest =
| GDVar of base_id0
| GDBases of base_id0 list
| GDTop

(** val g_kill_list_hc :
    gauges_hc_hooks -> base_id0 list -> gstate -> gstate **)

let g_kill_list_hc h bs s =
  fold_left (fun acc b -> g_kill_base_hc h b acc) bs s

(** val g_kill_list : base_id0 list -> gstate -> gstate **)

let g_kill_list bs s =
  g_kill_list_hc gauges_hc_hooks_default bs s

(** val g_assign_gen_hc :
    gauges_hc_hooks -> bool -> gconfig -> gstate -> gdest -> gexp -> gstate **)

let g_assign_gen_hc h strict cfg s d e =
  match d with
  | GDVar b ->
    (match g_translate_gen strict cfg s e with
     | Some g ->
       (match g_store_gauge_hc h b g s with
        | Some s' -> s'
        | None -> g_kill_base_hc h b s)
     | None -> g_kill_base_hc h b s)
  | GDBases bs -> g_kill_list_hc h bs s
  | GDTop -> g_top s

(** val g_assign_gen :
    bool -> gconfig -> gstate -> gdest -> gexp -> gstate **)

let g_assign_gen strict cfg s d e =
  g_assign_gen_hc gauges_hc_hooks_default strict cfg s d e

(** val g_assign : gconfig -> gstate -> gdest -> gexp -> gstate **)

let g_assign =
  g_assign_gen true

(** val g_assign_hc :
    gauges_hc_hooks -> gconfig -> gstate -> gdest -> gexp -> gstate **)

let g_assign_hc h =
  g_assign_gen_hc h true

(** val g_assign_upstream : gconfig -> gstate -> gdest -> gexp -> gstate **)

let g_assign_upstream =
  g_assign_gen false

(** val g_eval_var : gstate -> base_id0 -> gval option **)

let g_eval_var s b =
  option_map (g_eval_gauge s) (g_extract_gauge s b)

type gbackward =
| GBNone
| GBBottom
| GBReduced of gstate

(** val gt_nz_coeff : base_id0 -> iter_info -> (gbounds * gbounds) option **)

let gt_nz_coeff b = function
| PreciseIteration _ -> None
| MultipleIterations (nb, coeffs) ->
  (match am_find b coeffs with
   | Some c -> if gb_equal c gb_zero then None else Some (c, nb)
   | None -> None)

(** val g_gather :
    base_id0 -> (loop_id * iter_info) list -> ((loop_id * gbounds) * gbounds)
    list **)

let rec g_gather b = function
| [] -> []
| p :: q ->
  let (sid, ii) = p in
  (match gt_nz_coeff b ii with
   | Some p0 -> let (c, nb) = p0 in ((sid, c), nb) :: (g_gather b q)
   | None -> g_gather b q)

(** val g_replace_nb :
    loop_id -> gbounds -> (loop_id * iter_info) list -> (loop_id * iter_info)
    list **)

let rec g_replace_nb sid nb = function
| [] -> []
| p :: q ->
  let (sid', ii) = p in
  (match ii with
   | PreciseIteration _ -> (sid', ii) :: (g_replace_nb sid nb q)
   | MultipleIterations (_, coeffs) ->
     if Zarith_shim.z_eqb sid sid'
     then (sid, (MultipleIterations (nb, coeffs))) :: q
     else (sid', ii) :: (g_replace_nb sid nb q))

(** val gt_single : 'a1 list -> 'a1 option **)

let gt_single = function
| [] -> None
| x :: l0 -> (match l0 with
              | [] -> Some x
              | _ :: _ -> None)

(** val g_backward_loop : gstate -> base_id0 -> gval -> gbackward **)

let g_backward_loop s b v =
  match am_find b s.gs_mv with
  | Some ctb ->
    if Zarith_shim.z_eqb v.gv_base ctb.gv_base
    then let d = sub v.gv_itv ctb.gv_itv in
         (match gt_single (g_gather b s.gs_loops) with
          | Some p ->
            let (p0, nb) = p in
            let (sid, c) = p0 in
            (match gb_narrow (gb_backward_nb c (gb_from_itv d)) nb with
             | Some n0 ->
               if gb_equal nb n0
               then GBNone
               else GBReduced { gs_mv = s.gs_mv; gs_loops =
                      (g_replace_nb sid n0 s.gs_loops) }
             | None -> GBBottom)
          | None -> GBNone)
    else GBNone
  | None -> GBNone

(** val g_assume : gstate -> base_id0 -> gval -> gstate option **)

let g_assume s b v =
  match g_backward_loop s b v with
  | GBNone -> Some s
  | GBBottom -> None
  | GBReduced s' -> Some s'

(** val g_bind_arg_hc :
    gauges_hc_hooks -> base_id0 -> gval option -> gstate -> gstate **)

let g_bind_arg_hc h b ov s =
  match ov with
  | Some v ->
    (match g_store_gauge_hc h b (gauge_ct v) s with
     | Some s' -> s'
     | None -> s)
  | None -> s

(** val g_bind_arg : base_id0 -> gval option -> gstate -> gstate **)

let g_bind_arg b ov s =
  g_bind_arg_hc gauges_hc_hooks_default b ov s

(** val g_bind_args_hc :
    gauges_hc_hooks -> (base_id0 * gval option) list -> gstate -> gstate **)

let g_bind_args_hc h args s =
  fold_left (fun acc a -> g_bind_arg_hc h (fst a) (snd a) acc) args s

(** val g_start_call_hc :
    gauges_hc_hooks -> (base_id0 * gval option) list -> gstate **)

let g_start_call_hc h args =
  g_bind_args_hc h args g_empty

(** val g_start_call : (base_id0 * gval option) list -> gstate **)

let g_start_call args =
  g_start_call_hc gauges_hc_hooks_default args

(** val canon_gstate : gstate -> gstate **)

let canon_gstate s =
  s

type gstate_ext =
| GSTop
| GSVal of gstate

(** val gauges_ext_top : gstate_ext **)

let gauges_ext_top =
  GSTop

(** val gauges_ext_empty : gstate_ext **)

let gauges_ext_empty =
  GSVal g_empty

(** val gauges_wrap : gstate -> gstate_ext **)

let gauges_wrap gs =
  GSVal (canon_gstate gs)

(** val gauges_wrap_opt : gstate option -> gstate_ext **)

let gauges_wrap_opt = function
| Some gs -> GSVal (canon_gstate gs)
| None -> GSTop

(** val gauges_is_included_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext -> bool **)

let gauges_is_included_checked_hc h s1 s2 =
  match s1 with
  | GSTop -> (match s2 with
              | GSTop -> true
              | GSVal _ -> false)
  | GSVal g1 ->
    (match s2 with
     | GSTop -> true
     | GSVal g2 -> g_is_included_hc h g1 g2)

(** val gauges_is_included_checked : gstate_ext -> gstate_ext -> bool **)

let gauges_is_included_checked s1 s2 =
  gauges_is_included_checked_hc gauges_hc_hooks_default s1 s2

(** val gauges_join_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext -> gstate_ext **)

let gauges_join_checked_hc h s1 s2 =
  match s1 with
  | GSTop -> GSTop
  | GSVal g1 ->
    (match s2 with
     | GSTop -> GSTop
     | GSVal g2 -> gauges_wrap_opt (g_join_hc h g1 g2))

(** val gauges_join_checked : gstate_ext -> gstate_ext -> gstate_ext **)

let gauges_join_checked s1 s2 =
  gauges_join_checked_hc gauges_hc_hooks_default s1 s2

(** val gauges_widen_checked_hc :
    gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext -> gstate_ext **)

let gauges_widen_checked_hc h stmt s1 s2 =
  match s1 with
  | GSTop -> GSTop
  | GSVal g1 ->
    (match s2 with
     | GSTop -> GSTop
     | GSVal g2 -> gauges_wrap_opt (g_widen_hc h stmt g1 g2))

(** val gauges_widen_checked :
    loop_id -> gstate_ext -> gstate_ext -> gstate_ext **)

let gauges_widen_checked stmt s1 s2 =
  gauges_widen_checked_hc gauges_hc_hooks_default stmt s1 s2

(** val gauges_narrow_checked : gstate_ext -> gstate_ext -> gstate_ext **)

let gauges_narrow_checked s1 s2 =
  match s1 with
  | GSTop -> s2
  | GSVal g1 ->
    (match s2 with
     | GSTop -> s1
     | GSVal g2 -> gauges_wrap (g_narrow g1 g2))

(** val gauges_enter_loop_checked :
    loop_id -> gstate_ext -> gstate_ext * bool **)

let gauges_enter_loop_checked lid = function
| GSTop -> (GSTop, false)
| GSVal gs ->
  if existsb (fun p -> Zarith_shim.z_eqb (fst p) lid) gs.gs_loops
  then (GSTop, true)
  else ((gauges_wrap (g_enter_loop lid gs)), false)

(** val gauges_inc_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext **)

let gauges_inc_checked_hc h = function
| GSTop -> GSTop
| GSVal gs -> gauges_wrap_opt (g_inc_hc h gs)

(** val gauges_inc_checked : gstate_ext -> gstate_ext **)

let gauges_inc_checked s =
  gauges_inc_checked_hc gauges_hc_hooks_default s

(** val gauges_leave_loop_checked_hc :
    gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext **)

let gauges_leave_loop_checked_hc h lid = function
| GSTop -> GSTop
| GSVal gs -> gauges_wrap_opt (g_leave_loop_hc h lid gs)

(** val gauges_leave_loop_checked : loop_id -> gstate_ext -> gstate_ext **)

let gauges_leave_loop_checked lid s =
  gauges_leave_loop_checked_hc gauges_hc_hooks_default lid s

(** val gauges_kill_bases_checked_hc :
    gauges_hc_hooks -> base_id0 list -> gstate_ext -> gstate_ext **)

let gauges_kill_bases_checked_hc h bs = function
| GSTop -> GSTop
| GSVal gs ->
  let non_null = filter (fun b -> negb (Zarith_shim.z_eqb b base_null0)) bs in
  (match non_null with
   | [] -> GSVal gs
   | _ :: _ -> gauges_wrap (g_kill_list_hc h non_null gs))

(** val gauges_kill_bases_checked :
    base_id0 list -> gstate_ext -> gstate_ext **)

let gauges_kill_bases_checked bs s =
  gauges_kill_bases_checked_hc gauges_hc_hooks_default bs s

(** val gauges_kill_pset_checked_hc :
    gauges_hc_hooks -> pset -> gstate_ext -> gstate_ext **)

let gauges_kill_pset_checked_hc h ks = function
| GSTop -> GSTop
| GSVal gs ->
  if ps_is_empty ks then GSVal gs else gauges_wrap (g_kill_pset_hc h ks gs)

(** val gauges_top_preserve_loops : gstate_ext -> gstate_ext **)

let gauges_top_preserve_loops = function
| GSTop -> GSTop
| GSVal gs -> gauges_wrap (g_top gs)

(** val gauges_eval_var_checked : gstate_ext -> base_id0 -> gval option **)

let gauges_eval_var_checked s b =
  match s with
  | GSTop -> None
  | GSVal gs -> g_eval_var gs b

(** val gauges_assume_checked :
    gstate_ext -> base_id0 -> gval -> gstate_ext option **)

let gauges_assume_checked s b v =
  match s with
  | GSTop -> Some GSTop
  | GSVal gs ->
    (match g_assume gs b v with
     | Some gs' -> Some (gauges_wrap gs')
     | None -> None)

(** val gauges_start_call_checked_hc :
    gauges_hc_hooks -> (base_id0 * gval option) list -> gstate_ext **)

let gauges_start_call_checked_hc h args =
  gauges_wrap (g_start_call_hc h args)

(** val gauges_start_call_checked :
    (base_id0 * gval option) list -> gstate_ext **)

let gauges_start_call_checked args =
  gauges_start_call_checked_hc gauges_hc_hooks_default args

(** val gauges_gv_make_checked : bool -> base_id0 -> itv -> gval option **)

let gauges_gv_make_checked is_weak b i =
  if is_weak then None else Some { gv_base = b; gv_itv = i }

type gauge_cbinop =
| GCPlusA
| GCMinusA
| GCMult
| GCPlusPI of Zarith_shim.z option
| GCMinusPI of Zarith_shim.z option

type gauge_cexp =
| GCLeaf of gtyp * gval option
| GCVar of gtyp * gval option * base_id0
| GCCast of gtyp * gval option * gauge_cexp
| GCNeg of gval option * gauge_cexp
| GCBin of gtyp * gval option * gauge_cbinop * gauge_cexp * gauge_cexp

(** val lower_gauge_cexp : gauge_cexp -> gexp **)

let rec lower_gauge_cexp = function
| GCLeaf (ty, o) -> GELeaf (ty, o)
| GCVar (ty, o, b) -> GEVar (ty, o, b)
| GCCast (ty, o, e1) -> GECast (ty, o, (lower_gauge_cexp e1))
| GCNeg (o, e1) ->
  let e1' = lower_gauge_cexp e1 in GENeg ((gexp_typ e1'), o, e1')
| GCBin (ty, o, op, e1, e2) ->
  (match op with
   | GCPlusA ->
     GEBin (ty, o, GPlusA, (lower_gauge_cexp e1), (lower_gauge_cexp e2))
   | GCMinusA ->
     GEBin (ty, o, GMinusA, (lower_gauge_cexp e1), (lower_gauge_cexp e2))
   | GCMult ->
     GEBin (ty, o, GMult, (lower_gauge_cexp e1), (lower_gauge_cexp e2))
   | GCPlusPI o0 ->
     (match o0 with
      | Some sz ->
        GEBin (ty, o, (GPlusPI sz), (lower_gauge_cexp e1),
          (lower_gauge_cexp e2))
      | None -> GELeaf (ty, o))
   | GCMinusPI o0 ->
     (match o0 with
      | Some sz ->
        GEBin (ty, o, (GMinusPI sz), (lower_gauge_cexp e1),
          (lower_gauge_cexp e2))
      | None -> GELeaf (ty, o)))

(** val gauges_translate_cexp :
    gconfig -> gstate -> gauge_cexp -> gauge option **)

let gauges_translate_cexp cfg s ce =
  g_translate_exp cfg s (lower_gauge_cexp ce)

(** val gauges_assign_cexp_hc :
    gauges_hc_hooks -> gconfig -> gstate_ext -> gdest -> gauge_cexp ->
    gstate_ext **)

let gauges_assign_cexp_hc h cfg s d ce =
  match s with
  | GSTop -> GSTop
  | GSVal gs -> gauges_wrap (g_assign_hc h cfg gs d (lower_gauge_cexp ce))

(** val gauges_assign_cexp :
    gconfig -> gstate_ext -> gdest -> gauge_cexp -> gstate_ext **)

let gauges_assign_cexp cfg s d ce =
  gauges_assign_cexp_hc gauges_hc_hooks_default cfg s d ce

(** val api_gb_make :
    Zarith_shim.z option -> Zarith_shim.z option -> gbounds **)

let api_gb_make lo hi =
  { gb_lo = lo; gb_hi = hi }

(** val api_gb_lo : gbounds -> Zarith_shim.z option **)

let api_gb_lo b =
  b.gb_lo

(** val api_gb_hi : gbounds -> Zarith_shim.z option **)

let api_gb_hi b =
  b.gb_hi

(** val api_gb_zero : gbounds **)

let api_gb_zero =
  gb_zero

(** val api_gb_singleton : Zarith_shim.z -> gbounds **)

let api_gb_singleton =
  gb_singleton

(** val api_gb_inject_range : Zarith_shim.z -> Zarith_shim.z -> gbounds **)

let api_gb_inject_range =
  gb_inject_range

(** val api_gb_enlarge : Zarith_shim.z -> gbounds -> gbounds **)

let api_gb_enlarge =
  gb_enlarge

(** val api_gb_equal : gbounds -> gbounds -> bool **)

let api_gb_equal =
  gb_equal

(** val api_gb_is_included : gbounds -> gbounds -> bool **)

let api_gb_is_included =
  gb_is_included

(** val api_gb_delta : gbounds -> gbounds -> gbounds **)

let api_gb_delta =
  gb_delta

(** val api_gb_join : gbounds -> gbounds -> gbounds **)

let api_gb_join =
  gb_join

(** val api_gb_add : gbounds -> gbounds -> gbounds **)

let api_gb_add =
  gb_add

(** val api_gb_narrow : gbounds -> gbounds -> gbounds option **)

let api_gb_narrow =
  gb_narrow

(** val api_gb_succ : gbounds -> gbounds **)

let api_gb_succ =
  gb_succ

(** val api_gb_neg : gbounds -> gbounds **)

let api_gb_neg =
  gb_neg

(** val api_gb_mul_ct : Zarith_shim.z -> gbounds -> gbounds **)

let api_gb_mul_ct =
  gb_mul_ct

(** val api_gb_mul : gbounds -> gbounds -> gbounds **)

let api_gb_mul =
  gb_mul

(** val api_gb_widen :
    Zarith_shim.z option -> gbounds -> gbounds -> gbounds **)

let api_gb_widen =
  gb_widen

(** val api_gb_to_itv : gbounds -> itv **)

let api_gb_to_itv =
  gb_to_itv

(** val api_gb_from_itv : itv -> gbounds **)

let api_gb_from_itv =
  gb_from_itv

(** val api_gb_classify_sign : gbounds -> gb_sign **)

let api_gb_classify_sign =
  gb_classify_sign

(** val api_div_towards_minus_infty :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_div_towards_minus_infty =
  div_towards_minus_infty

(** val api_div_towards_plus_infty :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_div_towards_plus_infty =
  div_towards_plus_infty

(** val api_gb_backward_nb : gbounds -> gbounds -> gbounds **)

let api_gb_backward_nb =
  gb_backward_nb

(** val api_gv_make : base_id0 -> itv -> gval **)

let api_gv_make base i =
  { gv_base = base; gv_itv = i }

(** val api_gv_base : gval -> base_id0 **)

let api_gv_base v =
  v.gv_base

(** val api_gv_itv : gval -> itv **)

let api_gv_itv v =
  v.gv_itv

(** val api_gv_of_int : Zarith_shim.z -> gval **)

let api_gv_of_int =
  gv_of_int

(** val api_gv_of_itv : itv -> gval **)

let api_gv_of_itv =
  gv_of_itv

(** val api_gv_add : gval -> gval -> gval option **)

let api_gv_add =
  gv_add

(** val api_gv_neg : gval -> gval option **)

let api_gv_neg =
  gv_neg

(** val api_gv_scale : Zarith_shim.z -> gval -> gval option **)

let api_gv_scale =
  gv_scale

(** val api_gv_shift : gval -> gbounds -> gval **)

let api_gv_shift =
  gv_shift

(** val api_gv_project_int : gval -> Zarith_shim.z option **)

let api_gv_project_int =
  gv_project_int

(** val api_gauge_make : gval -> gbounds list -> gauge **)

let api_gauge_make ct coeffs =
  { g_ct = ct; g_coeffs = coeffs }

(** val api_gauge_ct_part : gauge -> gval **)

let api_gauge_ct_part g =
  g.g_ct

(** val api_gauge_coeffs : gauge -> gbounds list **)

let api_gauge_coeffs g =
  g.g_coeffs

(** val api_gauge_ct : gval -> gauge **)

let api_gauge_ct =
  gauge_ct

(** val api_gauge_neg : gauge -> gauge option **)

let api_gauge_neg =
  gauge_neg

(** val api_gauge_mul_ct : Zarith_shim.z -> gauge -> gauge option **)

let api_gauge_mul_ct =
  gauge_mul_ct

(** val api_gauge_mul : gauge -> gauge -> gauge option **)

let api_gauge_mul =
  gauge_mul

(** val api_gauge_add : gauge -> gauge -> gauge option **)

let api_gauge_add =
  gauge_add

(** val api_gauge_sub : gauge -> gauge -> gauge option **)

let api_gauge_sub =
  gauge_sub

(** val api_iter_precise : Zarith_shim.z -> iter_info **)

let api_iter_precise n0 =
  PreciseIteration n0

(** val api_iter_multiple :
    gbounds -> (base_id0 * gbounds) list -> iter_info **)

let api_iter_multiple nb coeffs =
  MultipleIterations (nb, (am_of_list coeffs))

(** val api_state_make :
    (base_id0 * gval) list -> (loop_id * iter_info) list -> gstate **)

let api_state_make mv loops =
  { gs_mv = (am_of_list mv); gs_loops = loops }

(** val api_state_values : gstate -> (base_id0 * gval) list **)

let api_state_values s =
  am_to_list s.gs_mv

(** val api_state_loops : gstate -> (loop_id * iter_info) list **)

let api_state_loops s =
  s.gs_loops

(** val api_empty : gstate **)

let api_empty =
  g_empty

(** val api_top : gstate -> gstate **)

let api_top =
  g_top

(** val api_find_value : gstate -> base_id0 -> gval option **)

let api_find_value s b =
  am_find b s.gs_mv

(** val api_coeffs_of : gstate -> base_id0 -> gbounds list **)

let api_coeffs_of s b =
  coeffs_of b s.gs_loops

(** val api_extract_gauge : gstate -> base_id0 -> gauge option **)

let api_extract_gauge =
  g_extract_gauge

(** val api_eval_gauge : gstate -> gauge -> gval **)

let api_eval_gauge =
  g_eval_gauge

(** val api_store_gauge : base_id0 -> gauge -> gstate -> gstate option **)

let api_store_gauge =
  g_store_gauge

(** val api_kill_base : base_id0 -> gstate -> gstate **)

let api_kill_base =
  g_kill_base

(** val api_config_make : bool -> bool -> Zarith_shim.z -> gconfig **)

let api_config_make signed_overflow unsigned_overflow ptr_bits =
  { cfg_signed_overflow = signed_overflow; cfg_unsigned_overflow =
    unsigned_overflow; cfg_ptr_bits = ptr_bits }

(** val api_config_default : gconfig **)

let api_config_default =
  gconfig_default

(** val api_typ_int : Zarith_shim.z -> bool -> gtyp **)

let api_typ_int bits signed =
  GTInt (bits, signed)

(** val api_typ_ptr : gtyp **)

let api_typ_ptr =
  GTPtr

(** val api_typ_other : gtyp **)

let api_typ_other =
  GTOther

(** val api_exp_leaf : gtyp -> gval option -> gexp **)

let api_exp_leaf ty o =
  GELeaf (ty, o)

(** val api_exp_var : gtyp -> gval option -> base_id0 -> gexp **)

let api_exp_var ty o b =
  GEVar (ty, o, b)

(** val api_exp_cast : gtyp -> gval option -> gexp -> gexp **)

let api_exp_cast ty o e =
  GECast (ty, o, e)

(** val api_exp_neg : gtyp -> gval option -> gexp -> gexp **)

let api_exp_neg ty o e =
  GENeg (ty, o, e)

(** val api_exp_bin :
    gtyp -> gval option -> gbinop -> gexp -> gexp -> gexp **)

let api_exp_bin ty o op e1 e2 =
  GEBin (ty, o, op, e1, e2)

(** val api_fits_in_type :
    gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option **)

let api_fits_in_type =
  g_fits_in_type

(** val api_fits_in_type_upstream :
    gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option **)

let api_fits_in_type_upstream =
  g_fits_in_type_upstream

(** val api_gauge_from_state_upstream : gstate -> base_id0 -> gauge option **)

let api_gauge_from_state_upstream =
  g_gauge_from_state_upstream

(** val api_translate_exp : gconfig -> gstate -> gexp -> gauge option **)

let api_translate_exp =
  g_translate_exp

(** val api_translate_exp_upstream :
    gconfig -> gstate -> gexp -> gauge option **)

let api_translate_exp_upstream =
  g_translate_exp_upstream

(** val api_dest_var : base_id0 -> gdest **)

let api_dest_var b =
  GDVar b

(** val api_dest_bases : base_id0 list -> gdest **)

let api_dest_bases bs =
  GDBases bs

(** val api_dest_top : gdest **)

let api_dest_top =
  GDTop

(** val api_assign : gconfig -> gstate -> gdest -> gexp -> gstate **)

let api_assign =
  g_assign

(** val api_assign_upstream : gconfig -> gstate -> gdest -> gexp -> gstate **)

let api_assign_upstream =
  g_assign_upstream

(** val api_kill_list : base_id0 list -> gstate -> gstate **)

let api_kill_list =
  g_kill_list

(** val api_eval_var : gstate -> base_id0 -> gval option **)

let api_eval_var =
  g_eval_var

(** val api_backward_loop : gstate -> base_id0 -> gval -> gbackward **)

let api_backward_loop =
  g_backward_loop

(** val api_assume : gstate -> base_id0 -> gval -> gstate option **)

let api_assume =
  g_assume

(** val api_bind_arg : base_id0 -> gval option -> gstate -> gstate **)

let api_bind_arg =
  g_bind_arg

(** val api_start_call : (base_id0 * gval option) list -> gstate **)

let api_start_call =
  g_start_call

(** val api_enter_loop : loop_id -> gstate -> gstate **)

let api_enter_loop =
  g_enter_loop

(** val api_inc : gstate -> gstate option **)

let api_inc =
  g_inc

(** val api_leave_loop : loop_id -> gstate -> gstate option **)

let api_leave_loop =
  g_leave_loop

(** val api_join : gstate -> gstate -> gstate option **)

let api_join =
  g_join

(** val api_join_upstream : gstate -> gstate -> gstate option **)

let api_join_upstream =
  g_join_upstream

(** val api_is_included : gstate -> gstate -> bool **)

let api_is_included =
  g_is_included

(** val api_widen : loop_id -> gstate -> gstate -> gstate option **)

let api_widen =
  g_widen

(** val api_widen_upstream : loop_id -> gstate -> gstate -> gstate option **)

let api_widen_upstream =
  g_widen_upstream

(** val api_narrow : gstate -> gstate -> gstate **)

let api_narrow =
  g_narrow

(** val api_kill_bases : base_id0 list -> gstate -> gstate **)

let api_kill_bases =
  g_kill_bases

(** val api_gauges_ext_top : gstate_ext **)

let api_gauges_ext_top =
  gauges_ext_top

(** val api_gauges_ext_empty : gstate_ext **)

let api_gauges_ext_empty =
  gauges_ext_empty

(** val api_gauges_canon_state : gstate -> gstate **)

let api_gauges_canon_state =
  canon_gstate

(** val api_gauges_is_included_checked : gstate_ext -> gstate_ext -> bool **)

let api_gauges_is_included_checked =
  gauges_is_included_checked

(** val api_gauges_join_checked : gstate_ext -> gstate_ext -> gstate_ext **)

let api_gauges_join_checked =
  gauges_join_checked

(** val api_gauges_widen_checked :
    loop_id -> gstate_ext -> gstate_ext -> gstate_ext **)

let api_gauges_widen_checked =
  gauges_widen_checked

(** val api_gauges_narrow_checked : gstate_ext -> gstate_ext -> gstate_ext **)

let api_gauges_narrow_checked =
  gauges_narrow_checked

(** val api_gauges_enter_loop_checked :
    loop_id -> gstate_ext -> gstate_ext * bool **)

let api_gauges_enter_loop_checked =
  gauges_enter_loop_checked

(** val api_gauges_leave_loop_checked :
    loop_id -> gstate_ext -> gstate_ext **)

let api_gauges_leave_loop_checked =
  gauges_leave_loop_checked

(** val api_gauges_inc_checked : gstate_ext -> gstate_ext **)

let api_gauges_inc_checked =
  gauges_inc_checked

(** val api_gauges_kill_bases_checked :
    base_id0 list -> gstate_ext -> gstate_ext **)

let api_gauges_kill_bases_checked =
  gauges_kill_bases_checked

(** val api_gauges_top_preserve_loops : gstate_ext -> gstate_ext **)

let api_gauges_top_preserve_loops =
  gauges_top_preserve_loops

(** val api_gauges_eval_var_checked :
    gstate_ext -> base_id0 -> gval option **)

let api_gauges_eval_var_checked =
  gauges_eval_var_checked

(** val api_gauges_assume_checked :
    gstate_ext -> base_id0 -> gval -> gstate_ext option **)

let api_gauges_assume_checked =
  gauges_assume_checked

(** val api_gauges_start_call_checked :
    (base_id0 * gval option) list -> gstate_ext **)

let api_gauges_start_call_checked =
  gauges_start_call_checked

(** val api_gauges_gv_make_checked :
    bool -> base_id0 -> itv -> gval option **)

let api_gauges_gv_make_checked =
  gauges_gv_make_checked

(** val api_gauges_translate_cexp :
    gconfig -> gstate -> gauge_cexp -> gauge option **)

let api_gauges_translate_cexp =
  gauges_translate_cexp

(** val api_gauges_assign_cexp :
    gconfig -> gstate_ext -> gdest -> gauge_cexp -> gstate_ext **)

let api_gauges_assign_cexp =
  gauges_assign_cexp

(** val api_mk_gauges_hc_hooks :
    (gval ptree -> gval ptree) -> (gval ptree -> gval ptree -> bool) -> (gval
    -> gval -> bool) -> (gbounds ptree -> gbounds ptree) -> (gbounds ptree ->
    gbounds ptree -> bool) -> (gbounds -> gbounds -> bool) -> gauges_hc_hooks **)

let api_mk_gauges_hc_hooks mv_intern mv_fast_eq gv_fast_eq mc_intern mc_fast_eq gb_fast_eq =
  { gh_mv_intern = mv_intern; gh_mv_fast_eq = mv_fast_eq; gh_gv_fast_eq =
    gv_fast_eq; gh_mc_intern = mc_intern; gh_mc_fast_eq = mc_fast_eq;
    gh_gb_fast_eq = gb_fast_eq }

(** val api_gv_eqb : gval -> gval -> bool **)

let api_gv_eqb =
  gv_eqb

(** val api_mc_cardinal : gbounds amap -> int **)

let api_mc_cardinal =
  pt_cardinal

(** val api_mc_to_list : gbounds amap -> (base_id0 * gbounds) list **)

let api_mc_to_list =
  am_to_list

(** val api_ps_empty : pset **)

let api_ps_empty =
  ps_empty

(** val api_ps_of_list_hc : (pset -> pset) -> base_id0 list -> pset **)

let api_ps_of_list_hc =
  ps_of_list_hc

(** val api_gauges_is_included_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext -> bool **)

let api_gauges_is_included_checked_hc =
  gauges_is_included_checked_hc

(** val api_gauges_join_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext -> gstate_ext **)

let api_gauges_join_checked_hc =
  gauges_join_checked_hc

(** val api_gauges_widen_checked_hc :
    gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext -> gstate_ext **)

let api_gauges_widen_checked_hc =
  gauges_widen_checked_hc

(** val api_gauges_inc_checked_hc :
    gauges_hc_hooks -> gstate_ext -> gstate_ext **)

let api_gauges_inc_checked_hc =
  gauges_inc_checked_hc

(** val api_gauges_leave_loop_checked_hc :
    gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext **)

let api_gauges_leave_loop_checked_hc =
  gauges_leave_loop_checked_hc

(** val api_gauges_kill_bases_checked_hc :
    gauges_hc_hooks -> base_id0 list -> gstate_ext -> gstate_ext **)

let api_gauges_kill_bases_checked_hc =
  gauges_kill_bases_checked_hc

(** val api_gauges_kill_pset_checked_hc :
    gauges_hc_hooks -> pset -> gstate_ext -> gstate_ext **)

let api_gauges_kill_pset_checked_hc =
  gauges_kill_pset_checked_hc

(** val api_gauges_start_call_checked_hc :
    gauges_hc_hooks -> (base_id0 * gval option) list -> gstate_ext **)

let api_gauges_start_call_checked_hc =
  gauges_start_call_checked_hc

(** val api_gauges_assign_cexp_hc :
    gauges_hc_hooks -> gconfig -> gstate_ext -> gdest -> gauge_cexp ->
    gstate_ext **)

let api_gauges_assign_cexp_hc =
  gauges_assign_cexp_hc
