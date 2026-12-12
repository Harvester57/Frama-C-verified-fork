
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

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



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

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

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

(** val pt_mem : Zarith_shim.z -> 'a1 ptree -> bool **)

let pt_mem k t =
  match pt_find k t with
  | Some _ -> true
  | None -> false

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

(** val pt_mapi_hc :
    ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
    'a2 ptree **)

let rec pt_mapi_hc intern f = function
| Empty -> Empty
| Leaf (k, v) -> intern (Leaf (k, (f k v)))
| Branch (p, b, l, r) ->
  intern (Branch (p, b, (pt_mapi_hc intern f l), (pt_mapi_hc intern f r)))

(** val pt_map_hc :
    ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree **)

let pt_map_hc intern f t =
  pt_mapi_hc intern (fun _ -> f) t

(** val pt_fold :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2 **)

let rec pt_fold f t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> f k v acc
  | Branch (_, _, l, r) -> pt_fold f r (pt_fold f l acc)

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

(** val pt_join_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1
    ptree -> 'a1 ptree **)

let pt_join_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun k v1 v2 -> Some
    (if val_fast_eq v1 v2 then v1 else decide k v1 v2)) t1 t2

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

(** val pt_widen_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1
    ptree -> 'a1 ptree **)

let pt_widen_hc intern fast_eq val_fast_eq widen_val t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun k v1 v2 -> Some
    (if val_fast_eq v1 v2 then v1 else widen_val k v1 v2)) t1 t2

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

(** val combine_mode : pred_mode -> bool -> bool -> bool **)

let combine_mode mode0 b1 b2 =
  match mode0 with
  | Pred_Universal -> (&&) b1 b2
  | Pred_Existential -> (||) b1 b2

(** val pt_binary_predicate :
    pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z
    -> 'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) ->
    'a1 ptree -> 'a2 ptree -> bool **)

let rec pt_binary_predicate mode0 decide_fast decide_both decide_left decide_right t1 =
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
            else combine_mode mode0 (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            let u1 = encode_key k1 in
            if match_prefix u1 p2 b2
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u1 b2
                 then combine_mode mode0 (decide_right l2) (go2 r2)
                 else combine_mode mode0 (go2 l2) (decide_right r2)
            else combine_mode mode0 (decide_left t1) (decide_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u2 b1
                 then combine_mode mode0 (decide_left l1)
                        (pt_binary_predicate mode0 decide_fast decide_both
                          decide_left decide_right r1 t2)
                 else combine_mode mode0
                        (pt_binary_predicate mode0 decide_fast decide_both
                          decide_left decide_right l1 t2)
                        (decide_left r1)
            else combine_mode mode0 (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
            then combine_mode mode0
                   (pt_binary_predicate mode0 decide_fast decide_both
                     decide_left decide_right l1 l2)
                   (pt_binary_predicate mode0 decide_fast decide_both
                     decide_left decide_right r1 r2)
            else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                 then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                           p2 b1
                      then combine_mode mode0 (decide_left l1)
                             (pt_binary_predicate mode0 decide_fast
                               decide_both decide_left decide_right r1 t2)
                      else combine_mode mode0
                             (pt_binary_predicate mode0 decide_fast
                               decide_both decide_left decide_right l1 t2)
                             (decide_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then combine_mode mode0 (decide_right l2) (go2 r2)
                           else combine_mode mode0 (go2 l2) (decide_right r2)
                      else combine_mode mode0 (decide_left t1)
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

(** val decide_fast_intersection :
    ('a1 ptree -> 'a2 ptree -> bool) -> 'a1 ptree -> 'a2 ptree ->
    fast_decision **)

let decide_fast_intersection fast_eq t1 t2 =
  match t1 with
  | Empty -> FD_False
  | _ ->
    (match t2 with
     | Empty -> FD_False
     | _ -> if fast_eq t1 t2 then FD_True else FD_Unknown)

type pset = unit ptree

(** val ps_empty : pset **)

let ps_empty =
  pt_empty

(** val ps_is_empty : pset -> bool **)

let ps_is_empty =
  pt_is_empty

(** val ps_mem : Zarith_shim.z -> pset -> bool **)

let ps_mem =
  pt_mem

(** val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let ps_add_hc intern k s =
  pt_add_hc intern k () s

(** val ps_remove_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let ps_remove_hc =
  pt_remove_hc

(** val ps_union_hc :
    (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset **)

let ps_union_hc intern fast_eq s1 s2 =
  pt_join_hc intern fast_eq (fun _ _ -> true) (fun _ _ _ -> ()) s1 s2

(** val ps_fold : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1 **)

let ps_fold f s acc =
  pt_fold (fun k _ a -> f k a) s acc

(** val ps_elements : pset -> Zarith_shim.z list **)

let ps_elements s =
  map fst (pt_to_list s)

(** val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset **)

let rec ps_of_list_hc intern = function
| [] -> ps_empty
| k :: rest -> ps_add_hc intern k (ps_of_list_hc intern rest)

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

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

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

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



type fval =
| FNaN
| FItv of flt * flt * bool

type truth =
| True
| False
| Unknown

(** val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval **)

let singleton prec emax x =
  if (fun _ _ -> Float_shim.f_is_nan) prec emax x
  then FNaN
  else FItv (x, x, false)

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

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

(** val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let neg0 prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

type var_id = Zarith_shim.z

type zone_id = Zarith_shim.z

(** val prec64 : Zarith_shim.z **)

let prec64 =
  prec_of Double

(** val emax64 : Zarith_shim.z **)

let emax64 =
  emax_of Double

type flt64 = flt

type fval64 = fval

type var_kind =
| VKInt
| VKFloat

(** val var_kind_eqb : var_kind -> var_kind -> bool **)

let var_kind_eqb k1 k2 =
  match k1 with
  | VKInt -> (match k2 with
              | VKInt -> true
              | VKFloat -> false)
  | VKFloat -> (match k2 with
                | VKInt -> false
                | VKFloat -> true)

type operation =
| OpAdd
| OpSub

type oct_rel_op =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

(** val invert_rel_op : oct_rel_op -> oct_rel_op **)

let invert_rel_op = function
| RLt -> RGe
| RLe -> RGt
| RGt -> RLe
| RGe -> RLt
| REq -> RNe
| RNe -> REq

type oct_truth =
| OTrue
| OFalse
| OUnknown

type 'a oct_result =
| OBot
| OVal of 'a

type var_pair = { vp_fst : var_id; vp_snd : var_id }

(** val make_pair : var_id -> var_id -> (var_pair * bool) option **)

let make_pair x y =
  if Zarith_shim.z_ltb x y
  then Some ({ vp_fst = x; vp_snd = y }, false)
  else if Zarith_shim.z_ltb y x
       then Some ({ vp_fst = y; vp_snd = x }, true)
       else None

type oct_val =
| OVInt of itv
| OVFloat of fval64

(** val ov_kind : oct_val -> var_kind **)

let ov_kind = function
| OVInt _ -> VKInt
| OVFloat _ -> VKFloat

(** val itv_is_top : itv -> bool **)

let itv_is_top t =
  match t.min with
  | Some _ -> false
  | None ->
    (match t.max with
     | Some _ -> false
     | None ->
       (&&) (Zarith_shim.z_eqb t.rem Zarith_shim.z_zero)
         (Zarith_shim.z_eqb t.modu Zarith_shim.z_one))

(** val fval_is_top : fval64 -> bool **)

let fval_is_top = function
| FNaN -> false
| FItv (lo, hi, hn) ->
  (&&) ((&&) hn (flt_eqb prec64 emax64 lo (flt_neg_inf prec64 emax64)))
    (flt_eqb prec64 emax64 hi (flt_pos_inf prec64 emax64))

(** val ov_top : var_kind -> oct_val **)

let ov_top = function
| VKInt -> OVInt top
| VKFloat -> OVFloat (top0 prec64 emax64)

(** val ov_is_top : oct_val -> bool **)

let ov_is_top = function
| OVInt t -> itv_is_top t
| OVFloat fv -> fval_is_top fv

type diamond = { d_add : oct_val; d_sub : oct_val }

(** val diamond_kind : diamond -> var_kind **)

let diamond_kind d =
  ov_kind d.d_add

(** val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_Z_eqb a b =
  match a with
  | Some x -> (match b with
               | Some y -> Zarith_shim.z_eqb x y
               | None -> false)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val itv_eqb0 : itv -> itv -> bool **)

let itv_eqb0 t1 t2 =
  (&&)
    ((&&) ((&&) (opt_Z_eqb t1.min t2.min) (opt_Z_eqb t1.max t2.max))
      (Zarith_shim.z_eqb t1.rem t2.rem))
    (Zarith_shim.z_eqb t1.modu t2.modu)

(** val fval_eqb : fval64 -> fval64 -> bool **)

let fval_eqb f1 f2 =
  match f1 with
  | FNaN -> (match f2 with
             | FNaN -> true
             | FItv (_, _, _) -> false)
  | FItv (lo1, hi1, n1) ->
    (match f2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&)
         ((&&) (flt_eqb prec64 emax64 lo1 lo2)
           (flt_eqb prec64 emax64 hi1 hi2))
         (eqb n1 n2))

(** val ov_eqb : oct_val -> oct_val -> bool **)

let ov_eqb v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> itv_eqb0 t1 t2
     | OVFloat _ -> false)
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> false
     | OVFloat f2 -> fval_eqb f1 f2)

(** val diamond_eqb : diamond -> diamond -> bool **)

let diamond_eqb d1 d2 =
  (&&) (ov_eqb d1.d_add d2.d_add) (ov_eqb d1.d_sub d2.d_sub)

type bit_ranges = (Zarith_shim.z * Zarith_shim.z) list option

(** val bit_list_eqb :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec bit_list_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: t1 ->
    let (a1, b1) = p in
    (match l2 with
     | [] -> false
     | p0 :: t2 ->
       let (a2, b2) = p0 in
       (&&) ((&&) (Zarith_shim.z_eqb a1 a2) (Zarith_shim.z_eqb b1 b2))
         (bit_list_eqb t1 t2))

(** val bit_ranges_eqb : bit_ranges -> bit_ranges -> bool **)

let bit_ranges_eqb br1 br2 =
  match br1 with
  | Some l1 -> (match br2 with
                | Some l2 -> bit_list_eqb l1 l2
                | None -> false)
  | None -> (match br2 with
             | Some _ -> false
             | None -> true)

type omz_map = bit_ranges ptree

type oct_mzone =
| OMZTop
| OMZMap of omz_map

type oct_vdep = { vd_var : var_id; vd_data : oct_mzone;
                  vd_indirect : oct_mzone }

(** val omz_eqb_fast :
    (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
    oct_mzone -> oct_mzone -> bool **)

let omz_eqb_fast fast_eq_omz val_eq_br z1 z2 =
  match z1 with
  | OMZTop -> (match z2 with
               | OMZTop -> true
               | OMZMap _ -> false)
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> false
     | OMZMap m2 -> pt_equal fast_eq_omz val_eq_br bit_ranges_eqb m1 m2)

(** val vdep_eqb_fast :
    (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
    oct_vdep -> oct_vdep -> bool **)

let vdep_eqb_fast fast_eq_omz val_eq_br d1 d2 =
  (&&)
    ((&&) (Zarith_shim.z_eqb d1.vd_var d2.vd_var)
      (omz_eqb_fast fast_eq_omz val_eq_br d1.vd_data d2.vd_data))
    (omz_eqb_fast fast_eq_omz val_eq_br d1.vd_indirect d2.vd_indirect)

type oct_row = diamond ptree

type oct_map = oct_row ptree

type itv_map = oct_val ptree

type rel_map = pset ptree

type dep_map = pset ptree

type vdep_map = oct_vdep ptree

type rev_map = pset ptree

type oct_entry = { oe_pair : var_pair; oe_diamond : diamond }

type itv_entry = { ie_var : var_id; ie_val : oct_val }

type oct_state = { os_octs : oct_map; os_itvs : itv_map; os_rels : rel_map;
                   os_deps : dep_map }

type oct_hc_hooks = { hc_intern_row : (oct_row -> oct_row);
                      hc_fast_eq_row : (oct_row -> oct_row -> bool);
                      hc_val_eq_diam : (diamond -> diamond -> bool);
                      hc_intern_oct : (oct_map -> oct_map);
                      hc_fast_eq_oct : (oct_map -> oct_map -> bool);
                      hc_intern_itv : (itv_map -> itv_map);
                      hc_fast_eq_itv : (itv_map -> itv_map -> bool);
                      hc_val_eq_ov : (oct_val -> oct_val -> bool);
                      hc_intern_pset : (pset -> pset);
                      hc_fast_eq_pset : (pset -> pset -> bool);
                      hc_intern_pmap : (pset ptree -> pset ptree);
                      hc_fast_eq_pmap : (pset ptree -> pset ptree -> bool);
                      hc_intern_omz : (omz_map -> omz_map);
                      hc_fast_eq_omz : (omz_map -> omz_map -> bool);
                      hc_val_eq_br : (bit_ranges -> bit_ranges -> bool);
                      hc_intern_vdep : (vdep_map -> vdep_map);
                      hc_fast_eq_vdep : (vdep_map -> vdep_map -> bool);
                      hc_val_eq_vdep : (oct_vdep -> oct_vdep -> bool) }

(** val oct_hc_default : oct_hc_hooks **)

let oct_hc_default =
  { hc_intern_row = (fun x -> x); hc_fast_eq_row = (fun _ _ -> false);
    hc_val_eq_diam = (fun _ _ -> false); hc_intern_oct = (fun x -> x);
    hc_fast_eq_oct = (fun _ _ -> false); hc_intern_itv = (fun x -> x);
    hc_fast_eq_itv = (fun _ _ -> false); hc_val_eq_ov = (fun _ _ -> false);
    hc_intern_pset = (fun x -> x); hc_fast_eq_pset = (fun _ _ -> false);
    hc_intern_pmap = (fun x -> x); hc_fast_eq_pmap = (fun _ _ -> false);
    hc_intern_omz = (fun x -> x); hc_fast_eq_omz = (fun _ _ -> false);
    hc_val_eq_br = (fun _ _ -> false); hc_intern_vdep = (fun x -> x);
    hc_fast_eq_vdep = (fun _ _ -> false); hc_val_eq_vdep = (fun _ _ ->
    false) }

(** val oct_find : var_pair -> oct_state -> diamond option **)

let oct_find p st =
  match pt_find p.vp_fst st.os_octs with
  | Some row -> pt_find p.vp_snd row
  | None -> None

(** val itv_find : var_id -> oct_state -> oct_val option **)

let itv_find v st =
  pt_find v st.os_itvs

(** val rel_find_set : var_id -> oct_state -> pset **)

let rel_find_set v st =
  match pt_find v st.os_rels with
  | Some s -> s
  | None -> ps_empty

(** val rel_find : var_id -> oct_state -> var_id list **)

let rel_find v st =
  ps_elements (rel_find_set v st)

(** val dep_find_set : var_id -> oct_state -> pset **)

let dep_find_set v st =
  match pt_find v st.os_deps with
  | Some s -> s
  | None -> ps_empty

(** val dep_find : var_id -> oct_state -> zone_id list **)

let dep_find v st =
  ps_elements (dep_find_set v st)

(** val oct_entries : oct_state -> oct_entry list **)

let oct_entries st =
  flat_map (fun xr ->
    map (fun yd -> { oe_pair = { vp_fst = (fst xr); vp_snd = (fst yd) };
      oe_diamond = (snd yd) }) (pt_to_list (snd xr)))
    (pt_to_list st.os_octs)

(** val itv_entries : oct_state -> itv_entry list **)

let itv_entries st =
  map (fun kv -> { ie_var = (fst kv); ie_val = (snd kv) })
    (pt_to_list st.os_itvs)

(** val ov_is_included : oct_val -> oct_val -> bool **)

let ov_is_included v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> is_included t1 t2
     | OVFloat _ -> false)
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> false
     | OVFloat f2 -> is_included0 prec64 emax64 f1 f2)

(** val ov_join : oct_val -> oct_val -> oct_val **)

let ov_join v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (join t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (join0 prec64 emax64 f1 f2))

(** val fval_narrow_real : fval64 -> fval64 -> fval64 oct_result **)

let fval_narrow_real v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> OVal FNaN
     | FItv (_, _, n2) -> if n2 then OVal FNaN else OBot)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then OVal FNaN else OBot
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec64 emax64 lo1 lo2 in
       let hi = flt_min prec64 emax64 hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec64 emax64 lo hi
       then OVal (FItv (lo, hi, hn))
       else if (&&) (flt_eqb prec64 emax64 lo (flt_pos_zero prec64 emax64))
                 (flt_eqb prec64 emax64 hi (flt_neg_zero prec64 emax64))
            then OVal (FItv ((flt_neg_zero prec64 emax64),
                   (flt_pos_zero prec64 emax64), hn))
            else if hn then OVal FNaN else OBot)

(** val ov_narrow : oct_val -> oct_val -> oct_val oct_result **)

let ov_narrow v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 ->
       (match narrow t1 t2 with
        | Bottom -> OBot
        | Value t -> OVal (OVInt t))
     | OVFloat _ -> OBot)
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> OBot
     | OVFloat f2 ->
       (match fval_narrow_real f1 f2 with
        | OBot -> OBot
        | OVal f -> OVal (OVFloat f)))

(** val ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val **)

let ov_widen hints v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (widen hints t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (widen0 prec64 emax64 [] f1 f2))

(** val ov_neg : oct_val -> oct_val **)

let ov_neg = function
| OVInt t -> OVInt (neg t)
| OVFloat f -> OVFloat (neg0 prec64 emax64 f)

(** val fval_add_real : fval64 -> fval64 -> fval64 **)

let fval_add_real v1 v2 =
  match v1 with
  | FNaN -> top0 prec64 emax64
  | FItv (b1, e1, b) ->
    if b
    then top0 prec64 emax64
    else (match v2 with
          | FNaN -> top0 prec64 emax64
          | FItv (b2, e2, b0) ->
            if b0
            then top0 prec64 emax64
            else if (&&)
                      ((&&)
                        ((&&)
                          ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64
                            b1)
                          ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64
                            e1))
                        ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64 b2))
                      ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64 e2)
                 then let lo =
                        Float_shim.f_add prec64 emax64 Float_shim.DN b1 b2
                      in
                      let hi =
                        Float_shim.f_add prec64 emax64 Float_shim.UP e1 e2
                      in
                      FItv (lo, hi, false)
                 else top0 prec64 emax64)

(** val fval_sub_real : fval64 -> fval64 -> fval64 **)

let fval_sub_real v1 v2 =
  fval_add_real v1 (neg0 prec64 emax64 v2)

(** val ov_add : oct_val -> oct_val -> oct_val **)

let ov_add v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (add t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (fval_add_real f1 f2))

(** val ov_sub : oct_val -> oct_val -> oct_val **)

let ov_sub v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (sub t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (fval_sub_real f1 f2))

(** val ov_apply : operation -> oct_val -> oct_val -> oct_val **)

let ov_apply op v1 v2 =
  match op with
  | OpAdd -> ov_add v1 v2
  | OpSub -> ov_sub v1 v2

(** val ov_singleton_int : Zarith_shim.z -> oct_val **)

let ov_singleton_int z0 =
  OVInt (inject_singleton z0)

(** val ov_range_int :
    Zarith_shim.z option -> Zarith_shim.z option -> oct_val **)

let ov_range_int mn mx =
  OVInt (inject_range mn mx)

(** val ov_singleton_float : flt64 -> oct_val **)

let ov_singleton_float f =
  OVFloat (singleton prec64 emax64 f)

(** val diamond_top : var_kind -> diamond **)

let diamond_top k =
  { d_add = (ov_top k); d_sub = (ov_top k) }

(** val diamond_is_top : diamond -> bool **)

let diamond_is_top d =
  (&&) (ov_is_top d.d_add) (ov_is_top d.d_sub)

(** val diamond_make : operation -> oct_val -> diamond **)

let diamond_make op v =
  match op with
  | OpAdd -> { d_add = v; d_sub = (ov_top (ov_kind v)) }
  | OpSub -> { d_add = (ov_top (ov_kind v)); d_sub = v }

(** val diamond_swap : bool -> diamond -> diamond **)

let diamond_swap sw d =
  if sw then { d_add = d.d_add; d_sub = (ov_neg d.d_sub) } else d

(** val diamond_neg : diamond -> diamond **)

let diamond_neg d =
  { d_add = (ov_neg d.d_add); d_sub = (ov_neg d.d_sub) }

(** val diamond_is_included : diamond -> diamond -> bool **)

let diamond_is_included d1 d2 =
  (&&) (ov_is_included d1.d_add d2.d_add) (ov_is_included d1.d_sub d2.d_sub)

(** val diamond_join : diamond -> diamond -> diamond **)

let diamond_join d1 d2 =
  { d_add = (ov_join d1.d_add d2.d_add); d_sub = (ov_join d1.d_sub d2.d_sub) }

(** val diamond_narrow : diamond -> diamond -> diamond oct_result **)

let diamond_narrow d1 d2 =
  match ov_narrow d1.d_add d2.d_add with
  | OBot -> OBot
  | OVal a ->
    (match ov_narrow d1.d_sub d2.d_sub with
     | OBot -> OBot
     | OVal s -> OVal { d_add = a; d_sub = s })

(** val diamond_widen :
    Zarith_shim.z list -> diamond -> diamond -> diamond **)

let diamond_widen hints d1 d2 =
  { d_add = (ov_widen hints d1.d_add d2.d_add); d_sub =
    (ov_widen hints d1.d_sub d2.d_sub) }

(** val diamond_from_intervals : oct_val -> oct_val -> diamond **)

let diamond_from_intervals v1 v2 =
  { d_add = (ov_add v1 v2); d_sub = (ov_sub v1 v2) }

(** val diamond_transitive : diamond -> diamond -> diamond oct_result **)

let diamond_transitive d_xy d_yz =
  let xz_add_1 = ov_sub d_xy.d_add d_yz.d_sub in
  let xz_add_2 = ov_add d_xy.d_sub d_yz.d_add in
  let xz_sub_1 = ov_sub d_xy.d_add d_yz.d_add in
  let xz_sub_2 = ov_add d_xy.d_sub d_yz.d_sub in
  (match ov_narrow xz_add_1 xz_add_2 with
   | OBot -> OBot
   | OVal a ->
     (match ov_narrow xz_sub_1 xz_sub_2 with
      | OBot -> OBot
      | OVal s -> OVal { d_add = a; d_sub = s }))

(** val pt_narrow_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 oct_result) -> 'a1
    ptree -> 'a1 ptree -> 'a1 ptree oct_result **)

let rec pt_narrow_hc intern fast_eq val_fast_eq narrow_val t1 =
  let rec go2 t2 =
    if fast_eq t1 t2
    then OVal t1
    else (match t1 with
          | Empty -> OVal t2
          | Leaf (k1, v1) ->
            (match t2 with
             | Empty -> OVal t1
             | Leaf (k2, v2) ->
               if Zarith_shim.z_eqb k1 k2
               then if val_fast_eq v1 v2
                    then OVal (intern (Leaf (k1, v1)))
                    else (match narrow_val k1 v1 v2 with
                          | OBot -> OBot
                          | OVal v -> OVal (intern (Leaf (k1, v))))
               else OVal
                      (join_ne_hc intern (encode_key k1) t1 (encode_key k2)
                        t2)
             | Branch (p2, b2, l2, r2) ->
               let u1 = encode_key k1 in
               if match_prefix u1 p2 b2
               then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                         u1 b2
                    then (match go2 r2 with
                          | OBot -> OBot
                          | OVal r' -> OVal (mk_branch_hc intern p2 b2 l2 r'))
                    else (match go2 l2 with
                          | OBot -> OBot
                          | OVal l' -> OVal (mk_branch_hc intern p2 b2 l' r2))
               else OVal (join_ne_hc intern u1 t1 p2 t2))
          | Branch (p1, b1, l1, r1) ->
            (match t2 with
             | Empty -> OVal t1
             | Leaf (k2, _) ->
               let u2 = encode_key k2 in
               if match_prefix u2 p1 b1
               then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                         u2 b1
                    then (match pt_narrow_hc intern fast_eq val_fast_eq
                                  narrow_val r1 t2 with
                          | OBot -> OBot
                          | OVal r' -> OVal (mk_branch_hc intern p1 b1 l1 r'))
                    else (match pt_narrow_hc intern fast_eq val_fast_eq
                                  narrow_val l1 t2 with
                          | OBot -> OBot
                          | OVal l' -> OVal (mk_branch_hc intern p1 b1 l' r1))
               else OVal (join_ne_hc intern p1 t1 u2 t2)
             | Branch (p2, b2, l2, r2) ->
               if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
               then (match pt_narrow_hc intern fast_eq val_fast_eq narrow_val
                             l1 l2 with
                     | OBot -> OBot
                     | OVal l' ->
                       (match pt_narrow_hc intern fast_eq val_fast_eq
                                narrow_val r1 r2 with
                        | OBot -> OBot
                        | OVal r' -> OVal (mk_branch_hc intern p1 b1 l' r')))
               else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                    then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                              p2 b1
                         then (match pt_narrow_hc intern fast_eq val_fast_eq
                                       narrow_val r1 t2 with
                               | OBot -> OBot
                               | OVal r' ->
                                 OVal (mk_branch_hc intern p1 b1 l1 r'))
                         else (match pt_narrow_hc intern fast_eq val_fast_eq
                                       narrow_val l1 t2 with
                               | OBot -> OBot
                               | OVal l' ->
                                 OVal (mk_branch_hc intern p1 b1 l' r1))
                    else if (&&) (Zarith_shim.z_ltb b1 b2)
                              (match_prefix p1 p2 b2)
                         then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                   p1 b2
                              then (match go2 r2 with
                                    | OBot -> OBot
                                    | OVal r' ->
                                      OVal (mk_branch_hc intern p2 b2 l2 r'))
                              else (match go2 l2 with
                                    | OBot -> OBot
                                    | OVal l' ->
                                      OVal (mk_branch_hc intern p2 b2 l' r2))
                         else OVal (join_ne_hc intern p1 t1 p2 t2)))
  in go2

(** val rel_add_edge_hc :
    oct_hc_hooks -> var_id -> var_id -> rel_map -> rel_map **)

let rel_add_edge_hc h x y rels =
  pt_replace_hc h.hc_intern_pmap (fun opt ->
    let s = match opt with
            | Some s0 -> s0
            | None -> ps_empty in
    Some (ps_add_hc h.hc_intern_pset y s)) x rels

(** val rel_remove_edge_hc :
    oct_hc_hooks -> var_id -> var_id -> rel_map -> rel_map **)

let rel_remove_edge_hc h x y rels =
  pt_replace_hc h.hc_intern_pmap (fun opt ->
    match opt with
    | Some s0 ->
      let s' = ps_remove_hc h.hc_intern_pset y s0 in
      if ps_is_empty s' then None else Some s'
    | None -> None) x rels

(** val oct_insert_hc :
    oct_hc_hooks -> var_pair -> diamond -> oct_map -> oct_map **)

let oct_insert_hc h p d m =
  pt_replace_hc h.hc_intern_oct (fun opt ->
    let row = match opt with
              | Some r0 -> r0
              | None -> pt_empty in
    Some (pt_add_hc h.hc_intern_row p.vp_snd d row)) p.vp_fst m

(** val oct_remove_entry_hc :
    oct_hc_hooks -> var_id -> var_id -> oct_map -> oct_map **)

let oct_remove_entry_hc h x y m =
  pt_replace_hc h.hc_intern_oct (fun opt ->
    match opt with
    | Some r0 ->
      let r' = pt_remove_hc h.hc_intern_row y r0 in
      if pt_is_empty r' then None else Some r'
    | None -> None) x m

(** val rels_from_octs_hc : oct_hc_hooks -> oct_map -> rel_map **)

let rels_from_octs_hc h octs =
  pt_fold (fun x row acc ->
    pt_fold (fun y _ acc' ->
      rel_add_edge_hc h y x (rel_add_edge_hc h x y acc')) row acc)
    octs pt_empty

(** val oct_top : oct_state **)

let oct_top =
  { os_octs = pt_empty; os_itvs = pt_empty; os_rels = pt_empty; os_deps =
    pt_empty }

(** val oct_is_top : oct_state -> bool **)

let oct_is_top st =
  (&&) (pt_is_empty st.os_octs) (pt_is_empty st.os_itvs)

(** val oct_set_interval_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state **)

let oct_set_interval_hc h v ov st =
  let itvs' =
    if ov_is_top ov
    then pt_remove_hc h.hc_intern_itv v st.os_itvs
    else pt_add_hc h.hc_intern_itv v ov st.os_itvs
  in
  { os_octs = st.os_octs; os_itvs = itvs'; os_rels = st.os_rels; os_deps =
  st.os_deps }

(** val oct_set_interval : var_id -> oct_val -> oct_state -> oct_state **)

let oct_set_interval v ov st =
  oct_set_interval_hc oct_hc_default v ov st

(** val oct_narrow_interval_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state oct_result **)

let oct_narrow_interval_hc h v ov st =
  match itv_find v st with
  | Some ov0 ->
    if h.hc_val_eq_ov ov0 ov
    then OVal st
    else (match ov_narrow ov0 ov with
          | OBot -> OBot
          | OVal ov' -> OVal (oct_set_interval_hc h v ov' st))
  | None -> OVal (oct_set_interval_hc h v ov st)

(** val oct_narrow_interval :
    var_id -> oct_val -> oct_state -> oct_state oct_result **)

let oct_narrow_interval v ov st =
  oct_narrow_interval_hc oct_hc_default v ov st

(** val oct_set_deps_hc :
    oct_hc_hooks -> var_id -> zone_id list -> oct_state -> oct_state **)

let oct_set_deps_hc h v zs st =
  let s = ps_of_list_hc h.hc_intern_pset zs in
  let deps' =
    if ps_is_empty s
    then pt_remove_hc h.hc_intern_pmap v st.os_deps
    else pt_add_hc h.hc_intern_pmap v s st.os_deps
  in
  { os_octs = st.os_octs; os_itvs = st.os_itvs; os_rels = st.os_rels;
  os_deps = deps' }

(** val oct_set_deps : var_id -> zone_id list -> oct_state -> oct_state **)

let oct_set_deps v zs st =
  oct_set_deps_hc oct_hc_default v zs st

(** val oct_add_diamond_nosat_hc :
    oct_hc_hooks -> var_pair -> diamond -> oct_state -> oct_state oct_result **)

let oct_add_diamond_nosat_hc h p d st =
  if diamond_is_top d
  then OVal st
  else (match oct_find p st with
        | Some d0 ->
          if h.hc_val_eq_diam d0 d
          then OVal st
          else (match diamond_narrow d0 d with
                | OBot -> OBot
                | OVal d' ->
                  let octs' = oct_insert_hc h p d' st.os_octs in
                  let rels1 = rel_add_edge_hc h p.vp_fst p.vp_snd st.os_rels
                  in
                  let rels2 = rel_add_edge_hc h p.vp_snd p.vp_fst rels1 in
                  OVal { os_octs = octs'; os_itvs = st.os_itvs; os_rels =
                  rels2; os_deps = st.os_deps })
        | None ->
          let octs' = oct_insert_hc h p d st.os_octs in
          let rels1 = rel_add_edge_hc h p.vp_fst p.vp_snd st.os_rels in
          let rels2 = rel_add_edge_hc h p.vp_snd p.vp_fst rels1 in
          OVal { os_octs = octs'; os_itvs = st.os_itvs; os_rels = rels2;
          os_deps = st.os_deps })

(** val oct_related_diamonds_aux :
    var_id -> var_id list -> oct_state -> (var_id * diamond) list **)

let rec oct_related_diamonds_aux x adj st =
  match adj with
  | [] -> []
  | z0 :: zs ->
    (match make_pair x z0 with
     | Some p0 ->
       let (p, sw) = p0 in
       (match oct_find p st with
        | Some d ->
          (z0, (diamond_swap sw d)) :: (oct_related_diamonds_aux x zs st)
        | None -> oct_related_diamonds_aux x zs st)
     | None -> oct_related_diamonds_aux x zs st)

(** val oct_related_diamonds :
    var_id -> oct_state -> (var_id * diamond) list **)

let oct_related_diamonds x st =
  oct_related_diamonds_aux x (rel_find x st) st

(** val oct_saturate_list_hc :
    oct_hc_hooks -> var_id -> diamond -> (var_id * diamond) list -> oct_state
    -> oct_state oct_result **)

let rec oct_saturate_list_hc h src d_src_mid adj st =
  match adj with
  | [] -> OVal st
  | p :: rest ->
    let (z0, d_mid_z) = p in
    (match make_pair src z0 with
     | Some p0 ->
       let (p1, sw) = p0 in
       if var_kind_eqb (diamond_kind d_src_mid) (diamond_kind d_mid_z)
       then (match diamond_transitive d_src_mid d_mid_z with
             | OBot -> OBot
             | OVal d_src_z ->
               (match oct_add_diamond_nosat_hc h p1 (diamond_swap sw d_src_z)
                        st with
                | OBot -> OBot
                | OVal st' -> oct_saturate_list_hc h src d_src_mid rest st'))
       else oct_saturate_list_hc h src d_src_mid rest st
     | None -> oct_saturate_list_hc h src d_src_mid rest st)

(** val oct_add_diamond_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> diamond -> oct_state ->
    oct_state oct_result **)

let oct_add_diamond_hc h saturate x y d st =
  match make_pair x y with
  | Some p0 ->
    let (p, sw) = p0 in
    (match oct_add_diamond_nosat_hc h p (diamond_swap sw d) st with
     | OBot -> OBot
     | OVal st1 ->
       if saturate
       then let adj_y = oct_related_diamonds y st1 in
            (match oct_saturate_list_hc h x d adj_y st1 with
             | OBot -> OBot
             | OVal st2 ->
               let adj_x = oct_related_diamonds x st2 in
               oct_saturate_list_hc h y (diamond_swap true d) adj_x st2)
       else OVal st1)
  | None -> OVal st

(** val oct_add_diamond :
    bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result **)

let oct_add_diamond saturate x y d st =
  oct_add_diamond_hc oct_hc_default saturate x y d st

(** val oct_add_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_val ->
    oct_state -> oct_state oct_result **)

let oct_add_hc h saturate x y op v st =
  oct_add_diamond_hc h saturate x y (diamond_make op v) st

(** val oct_add :
    bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
    oct_result **)

let oct_add saturate x y op v st =
  oct_add_hc oct_hc_default saturate x y op v st

(** val diamond_le_refl : diamond -> diamond -> bool **)

let diamond_le_refl d2 d1 =
  (||) (diamond_is_included d1 d2) (diamond_eqb d1 d2)

(** val ov_le_refl : oct_val -> oct_val -> bool **)

let ov_le_refl v2 v1 =
  (||) (ov_is_included v1 v2) (ov_eqb v1 v2)

(** val oct_row_included_hc : oct_hc_hooks -> oct_row -> oct_row -> bool **)

let oct_row_included_hc h row2 row1 =
  pt_is_included h.hc_fast_eq_row h.hc_val_eq_diam diamond_le_refl row2 row1

(** val oct_is_included_hc :
    oct_hc_hooks -> oct_state -> oct_state -> bool **)

let oct_is_included_hc h st1 st2 =
  (&&)
    (pt_is_included h.hc_fast_eq_oct h.hc_fast_eq_row (oct_row_included_hc h)
      st2.os_octs st1.os_octs)
    (pt_is_included h.hc_fast_eq_itv h.hc_val_eq_ov ov_le_refl st2.os_itvs
      st1.os_itvs)

(** val oct_is_included : oct_state -> oct_state -> bool **)

let oct_is_included st1 st2 =
  oct_is_included_hc oct_hc_default st1 st2

(** val infer_row_with_other_hc :
    oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
    var_id -> oct_row -> oct_row **)

let infer_row_with_other_hc h comb from_left other x row =
  match itv_find x other with
  | Some vx ->
    pt_filter_map_hc h.hc_intern_row (fun y d ->
      match itv_find y other with
      | Some vy ->
        if var_kind_eqb (ov_kind vx) (ov_kind vy)
        then let d_inf = diamond_from_intervals vx vy in
             if var_kind_eqb (diamond_kind d) (diamond_kind d_inf)
             then let d' = if from_left then comb d d_inf else comb d_inf d in
                  if diamond_is_top d' then None else Some d'
             else None
        else None
      | None -> None) row
  | None -> pt_empty

(** val infer_octs_with_other_hc :
    oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
    oct_map -> oct_map **)

let infer_octs_with_other_hc h comb from_left other m =
  pt_filter_map_hc h.hc_intern_oct (fun x row ->
    let r = infer_row_with_other_hc h comb from_left other x row in
    if pt_is_empty r then None else Some r) m

(** val oct_diamond_comb_opt :
    oct_hc_hooks -> (diamond -> diamond -> diamond) -> diamond -> diamond ->
    diamond option **)

let oct_diamond_comb_opt h comb d1 d2 =
  if h.hc_val_eq_diam d1 d2
  then Some d1
  else if diamond_eqb d1 d2
       then Some d1
       else if var_kind_eqb (diamond_kind d1) (diamond_kind d2)
            then let d = comb d1 d2 in
                 if diamond_is_top d then None else Some d
            else None

(** val merge_row_join_like_hc :
    oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
    oct_state -> var_id -> oct_row -> oct_row -> oct_row option **)

let merge_row_join_like_hc h comb infer_itvs st1 st2 x row1 row2 =
  if h.hc_fast_eq_row row1 row2
  then Some row1
  else if pt_equal h.hc_fast_eq_row h.hc_val_eq_diam diamond_eqb row1 row2
       then Some row1
       else let r =
              pt_generic_merge_hc h.hc_intern_row (fun a b ->
                if h.hc_fast_eq_row a b then Some a else None) (fun a ->
                if infer_itvs
                then infer_row_with_other_hc h comb true st2 x a
                else Empty) (fun b ->
                if infer_itvs
                then infer_row_with_other_hc h comb false st1 x b
                else Empty) (fun _ d1 d2 -> oct_diamond_comb_opt h comb d1 d2)
                row1 row2
            in
            if pt_is_empty r then None else Some r

(** val merge_octs_join_like_hc :
    oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
    oct_state -> oct_map **)

let merge_octs_join_like_hc h comb infer_itvs st1 st2 =
  pt_generic_merge_hc h.hc_intern_oct (fun a b ->
    if h.hc_fast_eq_oct a b then Some a else None) (fun a ->
    if infer_itvs then infer_octs_with_other_hc h comb true st2 a else Empty)
    (fun b ->
    if infer_itvs then infer_octs_with_other_hc h comb false st1 b else Empty)
    (fun x row1 row2 ->
    merge_row_join_like_hc h comb infer_itvs st1 st2 x row1 row2) st1.os_octs
    st2.os_octs

(** val oct_ov_comb_opt :
    oct_hc_hooks -> (oct_val -> oct_val -> oct_val) -> oct_val -> oct_val ->
    oct_val option **)

let oct_ov_comb_opt h comb v1 v2 =
  if h.hc_val_eq_ov v1 v2
  then Some v1
  else if ov_eqb v1 v2
       then Some v1
       else if var_kind_eqb (ov_kind v1) (ov_kind v2)
            then let ov = comb v1 v2 in if ov_is_top ov then None else Some ov
            else None

(** val merge_itvs_join_like_hc :
    oct_hc_hooks -> (oct_val -> oct_val -> oct_val) -> itv_map -> itv_map ->
    itv_map **)

let merge_itvs_join_like_hc h comb m1 m2 =
  pt_inter_hc h.hc_intern_itv h.hc_fast_eq_itv h.hc_val_eq_ov (fun _ v1 v2 ->
    oct_ov_comb_opt h comb v1 v2) m1 m2

(** val dep_union_hc : oct_hc_hooks -> dep_map -> dep_map -> dep_map **)

let dep_union_hc h d1 d2 =
  pt_widen_hc h.hc_intern_pmap h.hc_fast_eq_pmap (fun _ _ -> false)
    (fun _ s1 s2 ->
    if h.hc_fast_eq_pset s1 s2
    then s1
    else ps_union_hc h.hc_intern_pset h.hc_fast_eq_pset s1 s2) d1 d2

(** val oct_join_hc :
    oct_hc_hooks -> bool -> oct_state -> oct_state -> oct_state **)

let oct_join_hc h infer_itvs st1 st2 =
  let octs = merge_octs_join_like_hc h diamond_join infer_itvs st1 st2 in
  let itvs = merge_itvs_join_like_hc h ov_join st1.os_itvs st2.os_itvs in
  let rels =
    if h.hc_fast_eq_oct octs st1.os_octs
    then st1.os_rels
    else if h.hc_fast_eq_oct octs st2.os_octs
         then st2.os_rels
         else rels_from_octs_hc h octs
  in
  let deps = dep_union_hc h st1.os_deps st2.os_deps in
  { os_octs = octs; os_itvs = itvs; os_rels = rels; os_deps = deps }

(** val oct_join : bool -> oct_state -> oct_state -> oct_state **)

let oct_join infer_itvs st1 st2 =
  oct_join_hc oct_hc_default infer_itvs st1 st2

(** val oct_widen_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_state -> oct_state ->
    oct_state **)

let oct_widen_hc h infer_itvs hints st1 st2 =
  let octs =
    merge_octs_join_like_hc h (diamond_widen hints) infer_itvs st1 st2
  in
  let itvs =
    merge_itvs_join_like_hc h (ov_widen hints) st1.os_itvs st2.os_itvs
  in
  let rels =
    if h.hc_fast_eq_oct octs st1.os_octs
    then st1.os_rels
    else if h.hc_fast_eq_oct octs st2.os_octs
         then st2.os_rels
         else rels_from_octs_hc h octs
  in
  let deps = dep_union_hc h st1.os_deps st2.os_deps in
  { os_octs = octs; os_itvs = itvs; os_rels = rels; os_deps = deps }

(** val oct_widen :
    bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state **)

let oct_widen infer_itvs hints st1 st2 =
  oct_widen_hc oct_hc_default infer_itvs hints st1 st2

(** val merge_octs_narrow_hc :
    oct_hc_hooks -> oct_map -> oct_map -> oct_map oct_result **)

let merge_octs_narrow_hc h m1 m2 =
  pt_narrow_hc h.hc_intern_oct h.hc_fast_eq_oct (fun _ _ -> false)
    (fun _ r1 r2 ->
    pt_narrow_hc h.hc_intern_row h.hc_fast_eq_row h.hc_val_eq_diam (fun _ ->
      diamond_narrow) r1 r2)
    m1 m2

(** val merge_itvs_narrow_hc :
    oct_hc_hooks -> itv_map -> itv_map -> itv_map oct_result **)

let merge_itvs_narrow_hc h m1 m2 =
  pt_narrow_hc h.hc_intern_itv h.hc_fast_eq_itv h.hc_val_eq_ov (fun _ ->
    ov_narrow) m1 m2

(** val oct_narrow_hc :
    oct_hc_hooks -> oct_state -> oct_state -> oct_state oct_result **)

let oct_narrow_hc h st1 st2 =
  match merge_octs_narrow_hc h st1.os_octs st2.os_octs with
  | OBot -> OBot
  | OVal octs ->
    (match merge_itvs_narrow_hc h st1.os_itvs st2.os_itvs with
     | OBot -> OBot
     | OVal itvs ->
       let rels =
         if h.hc_fast_eq_oct octs st1.os_octs
         then st1.os_rels
         else if h.hc_fast_eq_oct octs st2.os_octs
              then st2.os_rels
              else rels_from_octs_hc h octs
       in
       OVal { os_octs = octs; os_itvs = itvs; os_rels = rels; os_deps =
       (dep_union_hc h st1.os_deps st2.os_deps) })

(** val oct_narrow : oct_state -> oct_state -> oct_state oct_result **)

let oct_narrow st1 st2 =
  oct_narrow_hc oct_hc_default st1 st2

(** val oct_forget_var_hc :
    oct_hc_hooks -> var_id -> oct_state -> oct_state **)

let oct_forget_var_hc h x st =
  let adj = rel_find_set x st in
  let octs0 = pt_remove_hc h.hc_intern_oct x st.os_octs in
  let octs' =
    ps_fold (fun y acc ->
      if Zarith_shim.z_ltb y x then oct_remove_entry_hc h y x acc else acc)
      adj octs0
  in
  let rels0 = pt_remove_hc h.hc_intern_pmap x st.os_rels in
  let rels' = ps_fold (fun y acc -> rel_remove_edge_hc h y x acc) adj rels0 in
  let itvs' = pt_remove_hc h.hc_intern_itv x st.os_itvs in
  let deps' = pt_remove_hc h.hc_intern_pmap x st.os_deps in
  { os_octs = octs'; os_itvs = itvs'; os_rels = rels'; os_deps = deps' }

(** val oct_forget_var : var_id -> oct_state -> oct_state **)

let oct_forget_var x st =
  oct_forget_var_hc oct_hc_default x st

(** val oct_kill_zone_hc :
    oct_hc_hooks -> zone_id -> oct_state -> oct_state **)

let oct_kill_zone_hc h z0 st =
  if pt_is_empty st.os_deps
  then st
  else let to_kill =
         pt_fold (fun v zs acc -> if ps_mem z0 zs then v :: acc else acc)
           st.os_deps []
       in
       fold_left (fun acc v -> oct_forget_var_hc h v acc) to_kill st

(** val oct_kill_zone : zone_id -> oct_state -> oct_state **)

let oct_kill_zone z0 st =
  oct_kill_zone_hc oct_hc_default z0 st

(** val oct_kill_zones_hc :
    oct_hc_hooks -> zone_id list -> oct_state -> oct_state **)

let oct_kill_zones_hc h zs st =
  if pt_is_empty st.os_deps
  then st
  else fold_left (fun s z0 -> oct_kill_zone_hc h z0 s) zs st

(** val oct_kill_zones : zone_id list -> oct_state -> oct_state **)

let oct_kill_zones zs st =
  oct_kill_zones_hc oct_hc_default zs st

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

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val forward_eq :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_eq prec emax b1 e1 b2 e2 =
  if (||) (flt_ieee_ltb prec emax e2 b1) (flt_ieee_ltb prec emax e1 b2)
  then False
  else if (&&) (flt_ieee_eqb prec emax b1 e1) (flt_ieee_eqb prec emax b2 e2)
       then True
       else Unknown

(** val forward_le :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_le prec emax b1 e1 b2 e2 =
  if flt_ieee_leb prec emax e1 b2
  then True
  else if flt_ieee_ltb prec emax e2 b1 then False else Unknown

(** val forward_lt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_lt prec emax b1 e1 b2 e2 =
  if flt_ieee_ltb prec emax e1 b2
  then True
  else if flt_ieee_leb prec emax e2 b1 then False else Unknown

(** val forward_comp :
    Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> truth **)

let forward_comp prec emax op v1 v2 =
  match v1 with
  | FNaN -> (match op with
             | Ne -> True
             | _ -> False)
  | FItv (b1, e1, n1) ->
    (match v2 with
     | FNaN -> (match op with
                | Ne -> True
                | _ -> False)
     | FItv (b2, e2, n2) ->
       let r =
         match op with
         | Lt -> forward_lt prec emax b1 e1 b2 e2
         | Le -> forward_le prec emax b1 e1 b2 e2
         | Gt -> forward_lt prec emax b2 e2 b1 e1
         | Ge -> forward_le prec emax b2 e2 b1 e1
         | Eq -> forward_eq prec emax b1 e1 b2 e2
         | Ne -> inv_truth (forward_eq prec emax b1 e1 b2 e2)
       in
       if (||) n1 n2
       then (match op with
             | Ne -> (match r with
                      | True -> True
                      | _ -> Unknown)
             | _ -> (match r with
                     | True -> Unknown
                     | x -> x))
       else r)

(** val comparison_range : oct_rel_op -> Zarith_shim.z -> itv **)

let comparison_range op c =
  match op with
  | RLt -> inject_range None (Some (Zarith_shim.z_sub c Zarith_shim.z_one))
  | RLe -> inject_range None (Some c)
  | RGt -> inject_range (Some (Zarith_shim.z_add c Zarith_shim.z_one)) None
  | RGe -> inject_range (Some c) None
  | REq -> inject_singleton c
  | RNe -> top

(** val fval_rel_of_oct_rel : oct_rel_op -> relation **)

let fval_rel_of_oct_rel = function
| RLt -> Lt
| RLe -> Le
| RGt -> Gt
| RGe -> Ge
| REq -> Eq
| RNe -> Ne

(** val oct_truth_of_fval_truth : truth -> oct_truth **)

let oct_truth_of_fval_truth = function
| True -> OTrue
| False -> OFalse
| Unknown -> OUnknown

(** val eval_rel_op_Z_bool :
    oct_rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_rel_op_Z_bool op x y =
  match op with
  | RLt -> Zarith_shim.z_ltb x y
  | RLe -> Zarith_shim.z_leb x y
  | RGt -> Zarith_shim.z_gtb x y
  | RGe -> Zarith_shim.z_geb x y
  | REq -> Zarith_shim.z_eqb x y
  | RNe -> negb (Zarith_shim.z_eqb x y)

(** val ov_narrow_or_left : oct_val -> oct_val -> oct_val **)

let ov_narrow_or_left v1 v2 =
  match ov_narrow v1 v2 with
  | OBot -> v1
  | OVal v -> v

(** val oct_eval_add :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let oct_eval_add x y k st =
  let v_oct =
    match make_pair x y with
    | Some p0 ->
      let (p, _) = p0 in
      (match oct_find p st with
       | Some d ->
         if var_kind_eqb (diamond_kind d) k then d.d_add else ov_top k
       | None -> ov_top k)
    | None -> ov_top k
  in
  (match itv_find x st with
   | Some vx ->
     (match itv_find y st with
      | Some vy ->
        if (&&) (var_kind_eqb (ov_kind vx) k) (var_kind_eqb (ov_kind vy) k)
        then ov_narrow_or_left v_oct (ov_add vx vy)
        else v_oct
      | None -> v_oct)
   | None -> v_oct)

(** val oct_eval_sub :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let oct_eval_sub x y k st =
  match make_pair x y with
  | Some p0 ->
    let (p, sw) = p0 in
    let v_oct =
      match oct_find p st with
      | Some d ->
        if var_kind_eqb (diamond_kind d) k
        then (diamond_swap sw d).d_sub
        else ov_top k
      | None -> ov_top k
    in
    (match itv_find x st with
     | Some vx ->
       (match itv_find y st with
        | Some vy ->
          if (&&) (var_kind_eqb (ov_kind vx) k) (var_kind_eqb (ov_kind vy) k)
          then ov_narrow_or_left v_oct (ov_sub vx vy)
          else v_oct
        | None -> v_oct)
     | None -> v_oct)
  | None ->
    (match k with
     | VKInt -> ov_singleton_int Zarith_shim.z_zero
     | VKFloat -> ov_top VKFloat)

(** val oct_eval_cmp :
    oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth **)

let oct_eval_cmp op x y k st =
  match k with
  | VKInt ->
    let v = oct_eval_sub x y VKInt st in
    (match op with
     | RNe ->
       let r = OVInt (comparison_range REq Zarith_shim.z_zero) in
       if ov_is_included v r
       then OFalse
       else (match ov_narrow v r with
             | OBot -> OTrue
             | OVal _ -> OUnknown)
     | _ ->
       let r = OVInt (comparison_range op Zarith_shim.z_zero) in
       if ov_is_included v r
       then OTrue
       else (match ov_narrow v r with
             | OBot -> OFalse
             | OVal _ -> OUnknown))
  | VKFloat ->
    (match itv_find x st with
     | Some o ->
       (match o with
        | OVInt _ -> OUnknown
        | OVFloat fx ->
          (match itv_find y st with
           | Some o0 ->
             (match o0 with
              | OVInt _ -> OUnknown
              | OVFloat fy ->
                oct_truth_of_fval_truth
                  (forward_comp prec64 emax64 (fval_rel_of_oct_rel op) fx fy))
           | None -> OUnknown))
     | None -> OUnknown)

(** val oct_infer_var_aux :
    var_kind -> oct_val -> (var_id * diamond) list -> oct_state -> oct_val **)

let rec oct_infer_var_aux k acc rels st =
  match rels with
  | [] -> acc
  | p :: rest ->
    let (y, d) = p in
    let acc' =
      if var_kind_eqb (diamond_kind d) k
      then (match itv_find y st with
            | Some vy ->
              if var_kind_eqb (ov_kind vy) k
              then let acc1 = ov_narrow_or_left acc (ov_sub d.d_add vy) in
                   ov_narrow_or_left acc1 (ov_add d.d_sub vy)
              else acc
            | None -> acc)
      else acc
    in
    oct_infer_var_aux k acc' rest st

(** val oct_infer_var_interval :
    var_id -> var_kind -> oct_state -> oct_val **)

let oct_infer_var_interval x k st =
  let init =
    match itv_find x st with
    | Some vx -> if var_kind_eqb (ov_kind vx) k then vx else ov_top k
    | None -> ov_top k
  in
  oct_infer_var_aux k init (oct_related_diamonds x st) st

(** val oct_assume_double_hc :
    oct_hc_hooks -> var_id -> oct_rel_op -> Zarith_shim.z -> oct_state ->
    oct_state oct_result **)

let oct_assume_double_hc hc x cmp c st =
  match cmp with
  | RLt ->
    oct_narrow_interval_hc hc x
      (ov_range_int None (Some
        (Zarith_shim.z_fdiv (Zarith_shim.z_sub c Zarith_shim.z_one)
          (Zarith_shim.z_2p Zarith_shim.z_one))))
      st
  | RLe ->
    oct_narrow_interval_hc hc x
      (ov_range_int None (Some
        (Zarith_shim.z_fdiv c (Zarith_shim.z_2p Zarith_shim.z_one))))
      st
  | RGt ->
    oct_narrow_interval_hc hc x
      (ov_range_int (Some
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_add c (Zarith_shim.z_2p Zarith_shim.z_one))
          (Zarith_shim.z_2p Zarith_shim.z_one)))
        None)
      st
  | RGe ->
    oct_narrow_interval_hc hc x
      (ov_range_int (Some
        (Zarith_shim.z_fdiv (Zarith_shim.z_add c Zarith_shim.z_one)
          (Zarith_shim.z_2p Zarith_shim.z_one)))
        None)
      st
  | REq ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
         c
    then OBot
    else oct_narrow_interval_hc hc x
           (ov_singleton_int
             (Zarith_shim.z_fdiv c (Zarith_shim.z_2p Zarith_shim.z_one)))
           st
  | RNe ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
         c
    then (match itv_find x st with
          | Some o ->
            (match o with
             | OVInt tx ->
               (match diff_if_one tx
                        (inject_singleton
                          (Zarith_shim.z_fdiv c (Zarith_shim.z_2p
                            Zarith_shim.z_one))) with
                | Bottom -> OBot
                | Value tx' -> OVal (oct_set_interval_hc hc x (OVInt tx') st))
             | OVFloat _ -> OVal st)
          | None -> OVal st)
    else OVal st

(** val oct_assume_rel_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_rel_op ->
    Zarith_shim.z -> oct_state -> oct_state oct_result **)

let oct_assume_rel_hc hc saturate x y op_arith cmp c st =
  if Zarith_shim.z_eqb x y
  then (match op_arith with
        | OpAdd -> oct_assume_double_hc hc x cmp c st
        | OpSub ->
          if eval_rel_op_Z_bool cmp Zarith_shim.z_zero c
          then OVal st
          else OBot)
  else (match cmp with
        | RNe ->
          let cur =
            match op_arith with
            | OpAdd -> oct_eval_add x y VKInt st
            | OpSub -> oct_eval_sub x y VKInt st
          in
          (match cur with
           | OVInt t ->
             (match diff_if_one t (inject_singleton c) with
              | Bottom -> OBot
              | Value t' -> oct_add_hc hc saturate x y op_arith (OVInt t') st)
           | OVFloat _ -> OVal st)
        | _ ->
          oct_add_hc hc saturate x y op_arith (OVInt (comparison_range cmp c))
            st)

(** val oct_assume_rel :
    bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
    oct_state -> oct_state oct_result **)

let oct_assume_rel saturate x y op_arith cmp c st =
  oct_assume_rel_hc oct_hc_default saturate x y op_arith cmp c st

(** val oct_assume_cmp_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> oct_rel_op -> oct_state ->
    oct_state oct_result **)

let oct_assume_cmp_hc hc saturate x y cmp st =
  oct_assume_rel_hc hc saturate x y OpSub cmp Zarith_shim.z_zero st

(** val oct_assume_cmp :
    bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state
    oct_result **)

let oct_assume_cmp saturate x y cmp st =
  oct_assume_cmp_hc oct_hc_default saturate x y cmp st

(** val oct_reduce_from_intervals_aux_hc :
    oct_hc_hooks -> var_kind -> oct_val -> (var_id * diamond) list ->
    oct_state -> oct_state oct_result **)

let rec oct_reduce_from_intervals_aux_hc hc k vx rels st =
  match rels with
  | [] -> OVal st
  | p :: rest ->
    let (y, d) = p in
    if var_kind_eqb (diamond_kind d) k
    then (match oct_narrow_interval_hc hc y (ov_sub d.d_add vx) st with
          | OBot -> OBot
          | OVal st1 ->
            (match oct_narrow_interval_hc hc y (ov_sub vx d.d_sub) st1 with
             | OBot -> OBot
             | OVal st2 -> oct_reduce_from_intervals_aux_hc hc k vx rest st2))
    else oct_reduce_from_intervals_aux_hc hc k vx rest st

(** val oct_reduce_from_intervals_hc :
    oct_hc_hooks -> var_id -> var_kind -> oct_state -> oct_state oct_result **)

let oct_reduce_from_intervals_hc hc x k st =
  match itv_find x st with
  | Some vx ->
    if var_kind_eqb (ov_kind vx) k
    then oct_reduce_from_intervals_aux_hc hc k vx (oct_related_diamonds x st)
           st
    else OVal st
  | None -> OVal st

(** val oct_reduce_from_intervals :
    var_id -> var_kind -> oct_state -> oct_state oct_result **)

let oct_reduce_from_intervals x k st =
  oct_reduce_from_intervals_hc oct_hc_default x k st

(** val oct_assign_unknown_hc :
    oct_hc_hooks -> var_id -> oct_state -> oct_state **)

let oct_assign_unknown_hc =
  oct_forget_var_hc

(** val oct_assign_unknown : var_id -> oct_state -> oct_state **)

let oct_assign_unknown x st =
  oct_assign_unknown_hc oct_hc_default x st

(** val oct_assign_const_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state **)

let oct_assign_const_hc hc x c st =
  oct_set_interval_hc hc x c (oct_forget_var_hc hc x st)

(** val oct_assign_const : var_id -> oct_val -> oct_state -> oct_state **)

let oct_assign_const x c st =
  oct_assign_const_hc oct_hc_default x c st

(** val diamond_self_shift : bool -> bool -> oct_val -> diamond -> diamond **)

let diamond_self_shift is_fst neg_x delta d =
  if var_kind_eqb (diamond_kind d) (ov_kind delta)
  then if is_fst
       then if neg_x
            then { d_add = (ov_sub (ov_neg d.d_sub) delta); d_sub =
                   (ov_sub (ov_neg d.d_add) delta) }
            else { d_add = (ov_sub d.d_add delta); d_sub =
                   (ov_sub d.d_sub delta) }
       else if neg_x
            then { d_add = (ov_sub d.d_sub delta); d_sub =
                   (ov_add d.d_add delta) }
            else { d_add = (ov_sub d.d_add delta); d_sub =
                   (ov_add d.d_sub delta) }
  else diamond_top (diamond_kind d)

(** val oct_self_shift_col_hc :
    oct_hc_hooks -> var_id -> bool -> oct_val -> var_id -> oct_map -> oct_map **)

let oct_self_shift_col_hc hc x neg_x delta a octs =
  if Zarith_shim.z_ltb a x
  then (match pt_find a octs with
        | Some r ->
          (match pt_find x r with
           | Some d ->
             let r' =
               pt_add_hc hc.hc_intern_row x
                 (diamond_self_shift false neg_x delta d) r
             in
             pt_add_hc hc.hc_intern_oct a r' octs
           | None -> octs)
        | None -> octs)
  else octs

(** val oct_self_shift_octs_hc :
    oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_map **)

let oct_self_shift_octs_hc hc x neg_x delta st =
  let octs1 =
    match pt_find x st.os_octs with
    | Some r ->
      let r' =
        pt_map_hc hc.hc_intern_row (diamond_self_shift true neg_x delta) r
      in
      pt_add_hc hc.hc_intern_oct x r' st.os_octs
    | None -> st.os_octs
  in
  ps_fold (oct_self_shift_col_hc hc x neg_x delta) (rel_find_set x st) octs1

(** val oct_assign_self_shift_hc :
    oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_state **)

let oct_assign_self_shift_hc hc x neg_x delta st =
  let octs' = oct_self_shift_octs_hc hc x neg_x delta st in
  let st_octs = { os_octs = octs'; os_itvs = st.os_itvs; os_rels = st.os_rels;
    os_deps = st.os_deps }
  in
  (match itv_find x st with
   | Some vx ->
     if var_kind_eqb (ov_kind vx) (ov_kind delta)
     then let vx' =
            if neg_x then ov_sub (ov_neg vx) delta else ov_sub vx delta
          in
          oct_set_interval_hc hc x vx' st_octs
     else { os_octs = octs'; os_itvs =
            (pt_remove_hc hc.hc_intern_itv x st.os_itvs); os_rels =
            st.os_rels; os_deps = st.os_deps }
   | None -> st_octs)

(** val oct_assign_self_shift :
    var_id -> bool -> oct_val -> oct_state -> oct_state **)

let oct_assign_self_shift x neg_x delta st =
  oct_assign_self_shift_hc oct_hc_default x neg_x delta st

(** val oct_assign_copy_offset_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> bool -> oct_val -> oct_state
    -> oct_state oct_result **)

let oct_assign_copy_offset_hc hc saturate x y neg_y c st =
  if Zarith_shim.z_eqb x y
  then OVal (oct_assign_self_shift_hc hc x neg_y (ov_neg c) st)
  else let st1 = oct_forget_var_hc hc x st in
       let st2 =
         match itv_find y st with
         | Some vy ->
           if var_kind_eqb (ov_kind vy) (ov_kind c)
           then let vx = if neg_y then ov_add (ov_neg vy) c else ov_add vy c
                in
                oct_set_interval_hc hc x vx st1
           else st1
         | None -> st1
       in
       let rel_op = if neg_y then OpAdd else OpSub in
       oct_add_hc hc saturate x y rel_op c st2

(** val oct_assign_copy_offset :
    bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
    oct_result **)

let oct_assign_copy_offset saturate x y neg_y c st =
  oct_assign_copy_offset_hc oct_hc_default saturate x y neg_y c st

(** val int_min_bound : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_min_bound bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val int_max_bound : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_max_bound bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val itv_fits_bounds : Zarith_shim.z -> bool -> itv -> bool **)

let itv_fits_bounds bits signed t =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_one bits)
    (match t.min with
     | Some lo ->
       (match t.max with
        | Some hi ->
          (&&) (Zarith_shim.z_leb (int_min_bound bits signed) lo)
            (Zarith_shim.z_leb hi (int_max_bound bits signed))
        | None -> false)
     | None -> false)

(** val oct_assign_int_checked_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool
    -> Zarith_shim.z -> oct_state -> oct_state oct_result **)

let oct_assign_int_checked_hc hc saturate bits signed x y neg_y c st =
  let res_itv =
    match itv_find y st with
    | Some o ->
      (match o with
       | OVInt ty ->
         if neg_y
         then add_singleton_int c (neg ty)
         else add_singleton_int c ty
       | OVFloat _ -> top)
    | None -> top
  in
  if itv_fits_bounds bits signed res_itv
  then oct_assign_copy_offset_hc hc saturate x y neg_y (ov_singleton_int c) st
  else let wrapped =
         if Zarith_shim.z_leb Zarith_shim.z_one bits
         then OVInt (cast bits signed res_itv)
         else ov_top VKInt
       in
       OVal (oct_assign_const_hc hc x wrapped st)

(** val oct_assign_int_checked :
    bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
    -> oct_state -> oct_state oct_result **)

let oct_assign_int_checked saturate bits signed x y neg_y c st =
  oct_assign_int_checked_hc oct_hc_default saturate bits signed x y neg_y c st

(** val ov_scale_int : Zarith_shim.z -> oct_val -> oct_val **)

let ov_scale_int k = function
| OVInt t -> OVInt (scale k t)
| OVFloat _ -> ov_top VKFloat

(** val omz_bottom : oct_mzone **)

let omz_bottom =
  OMZMap pt_empty

(** val omz_top : oct_mzone **)

let omz_top =
  OMZTop

(** val bit_list_insert :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_insert lo hi rs =
  if Zarith_shim.z_ltb hi lo
  then rs
  else (match rs with
        | [] -> (lo, hi) :: []
        | p :: tl ->
          let (a, b) = p in
          if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
          then (lo, hi) :: ((a, b) :: tl)
          else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
               then (a, b) :: (bit_list_insert lo hi tl)
               else bit_list_insert (Zarith_shim.z_min lo a)
                      (Zarith_shim.z_max hi b) tl)

(** val bit_list_join :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_join rs1 rs2 =
  match rs1 with
  | [] -> rs2
  | p :: tl ->
    let (lo, hi) = p in bit_list_join tl (bit_list_insert lo hi rs2)

(** val bit_ranges_join : bit_ranges -> bit_ranges -> bit_ranges **)

let bit_ranges_join br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> Some (bit_list_join rs1 rs2)
     | None -> None)
  | None -> None

(** val bit_list_intersects_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec bit_list_intersects_one lo hi = function
| [] -> false
| p :: tl ->
  let (a, b) = p in
  if (&&) (Zarith_shim.z_leb lo b) (Zarith_shim.z_leb a hi)
  then true
  else bit_list_intersects_one lo hi tl

(** val bit_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec bit_list_intersects rs1 rs2 =
  match rs1 with
  | [] -> false
  | p :: tl ->
    let (lo, hi) = p in
    if bit_list_intersects_one lo hi rs2
    then true
    else bit_list_intersects tl rs2

(** val bit_ranges_is_empty : bit_ranges -> bool **)

let bit_ranges_is_empty = function
| Some l -> (match l with
             | [] -> true
             | _ :: _ -> false)
| None -> false

(** val bit_ranges_intersects : bit_ranges -> bit_ranges -> bool **)

let bit_ranges_intersects br1 br2 =
  if (||) (bit_ranges_is_empty br1) (bit_ranges_is_empty br2)
  then false
  else (match br1 with
        | Some rs1 ->
          (match br2 with
           | Some rs2 -> bit_list_intersects rs1 rs2
           | None -> true)
        | None -> true)

(** val bit_list_inter_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_inter_one lo hi = function
| [] -> []
| p :: tl ->
  let (a, b) = p in
  let x = Zarith_shim.z_max lo a in
  let y = Zarith_shim.z_min hi b in
  if Zarith_shim.z_leb x y
  then (x, y) :: (bit_list_inter_one lo hi tl)
  else bit_list_inter_one lo hi tl

(** val bit_list_inter :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_inter rs1 rs2 =
  match rs1 with
  | [] -> []
  | p :: tl ->
    let (lo, hi) = p in
    bit_list_join (bit_list_inter_one lo hi rs2) (bit_list_inter tl rs2)

(** val bit_ranges_narrow : bit_ranges -> bit_ranges -> bit_ranges **)

let bit_ranges_narrow br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> Some (bit_list_inter rs1 rs2)
     | None -> br1)
  | None -> br2

(** val bit_range_covered :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec bit_range_covered lo hi = function
| [] -> false
| p :: tl ->
  let (a, b) = p in
  if (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b)
  then true
  else if (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb lo b)
       then bit_range_covered (Zarith_shim.z_add b Zarith_shim.z_one) hi tl
       else bit_range_covered lo hi tl

(** val bit_list_subset :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec bit_list_subset rs1 rs2 =
  match rs1 with
  | [] -> true
  | p :: tl ->
    let (lo, hi) = p in
    if Zarith_shim.z_ltb hi lo
    then bit_list_subset tl rs2
    else (&&) (bit_range_covered lo hi rs2) (bit_list_subset tl rs2)

(** val bit_ranges_subset : bit_ranges -> bit_ranges -> bool **)

let bit_ranges_subset br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> bit_list_subset rs1 rs2
     | None -> true)
  | None -> (match br2 with
             | Some _ -> false
             | None -> true)

(** val bit_ranges_normalize : bit_ranges -> bit_ranges option **)

let bit_ranges_normalize = function
| Some rs ->
  let rs' = bit_list_join rs [] in
  (match rs' with
   | [] -> None
   | _ :: _ -> Some (Some rs'))
| None -> Some None

(** val omz_map_of_list_hc :
    oct_hc_hooks -> (zone_id * bit_ranges) list -> omz_map **)

let rec omz_map_of_list_hc hc = function
| [] -> pt_empty
| p :: tl ->
  let (b, br) = p in
  let acc = omz_map_of_list_hc hc tl in
  (match bit_ranges_normalize br with
   | Some br' ->
     (match pt_find b acc with
      | Some br0 -> pt_add_hc hc.hc_intern_omz b (bit_ranges_join br' br0) acc
      | None -> pt_add_hc hc.hc_intern_omz b br' acc)
   | None -> acc)

(** val omz_of_list_hc :
    oct_hc_hooks -> (zone_id * bit_ranges) list -> oct_mzone **)

let omz_of_list_hc hc l =
  OMZMap (omz_map_of_list_hc hc l)

(** val omz_of_list : (zone_id * bit_ranges) list -> oct_mzone **)

let omz_of_list l =
  omz_of_list_hc oct_hc_default l

(** val omz_map_join_hc : oct_hc_hooks -> omz_map -> omz_map -> omz_map **)

let omz_map_join_hc hc m1 m2 =
  pt_widen_hc hc.hc_intern_omz hc.hc_fast_eq_omz hc.hc_val_eq_br (fun _ ->
    bit_ranges_join) m1 m2

(** val omz_join_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone **)

let omz_join_hc hc z1 z2 =
  match z1 with
  | OMZTop -> OMZTop
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> OMZTop
     | OMZMap m2 -> OMZMap (omz_map_join_hc hc m1 m2))

(** val omz_join : oct_mzone -> oct_mzone -> oct_mzone **)

let omz_join z1 z2 =
  omz_join_hc oct_hc_default z1 z2

(** val omz_map_narrow_hc : oct_hc_hooks -> omz_map -> omz_map -> omz_map **)

let omz_map_narrow_hc hc m1 m2 =
  pt_inter_hc hc.hc_intern_omz hc.hc_fast_eq_omz hc.hc_val_eq_br
    (fun _ br1 br2 ->
    if bit_ranges_eqb br1 br2
    then Some br1
    else let br = bit_ranges_narrow br1 br2 in
         if bit_ranges_is_empty br then None else Some br)
    m1 m2

(** val omz_narrow_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone **)

let omz_narrow_hc hc z1 z2 =
  match z1 with
  | OMZTop -> z2
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> z1
     | OMZMap m2 -> OMZMap (omz_map_narrow_hc hc m1 m2))

(** val omz_narrow : oct_mzone -> oct_mzone -> oct_mzone **)

let omz_narrow z1 z2 =
  omz_narrow_hc oct_hc_default z1 z2

(** val omz_map_is_empty : omz_map -> bool **)

let omz_map_is_empty =
  pt_is_empty

(** val omz_map_intersects_fast :
    (omz_map -> omz_map -> bool) -> omz_map -> omz_map -> bool **)

let omz_map_intersects_fast fast_eq m1 m2 =
  pt_binary_predicate Pred_Existential (decide_fast_intersection fast_eq)
    (fun _ -> bit_ranges_intersects) (fun _ -> false) (fun _ -> false) m1 m2

(** val omz_intersects_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> bool **)

let omz_intersects_hc hc z1 z2 =
  match z1 with
  | OMZTop ->
    (match z2 with
     | OMZTop -> true
     | OMZMap m -> negb (omz_map_is_empty m))
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> negb (omz_map_is_empty m1)
     | OMZMap m2 -> omz_map_intersects_fast hc.hc_fast_eq_omz m1 m2)

(** val omz_intersects : oct_mzone -> oct_mzone -> bool **)

let omz_intersects z1 z2 =
  omz_intersects_hc oct_hc_default z1 z2

(** val omz_is_included_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> bool **)

let omz_is_included_hc hc z1 z2 =
  match z1 with
  | OMZTop -> (match z2 with
               | OMZTop -> true
               | OMZMap _ -> false)
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> true
     | OMZMap m2 ->
       pt_is_included hc.hc_fast_eq_omz hc.hc_val_eq_br bit_ranges_subset m1
         m2)

(** val omz_is_included : oct_mzone -> oct_mzone -> bool **)

let omz_is_included z1 z2 =
  omz_is_included_hc oct_hc_default z1 z2

(** val vdep_intersects_mzone_hc :
    oct_hc_hooks -> oct_vdep -> oct_mzone -> bool **)

let vdep_intersects_mzone_hc hc d z0 =
  (||) (omz_intersects_hc hc d.vd_data z0)
    (omz_intersects_hc hc d.vd_indirect z0)

(** val vdeps_list_find : var_id -> oct_vdep list -> oct_vdep option **)

let rec vdeps_list_find v = function
| [] -> None
| d :: tl ->
  if Zarith_shim.z_eqb v d.vd_var then Some d else vdeps_list_find v tl

(** val vdeps_union_hc : oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map **)

let vdeps_union_hc hc ds1 ds2 =
  pt_widen_hc hc.hc_intern_vdep hc.hc_fast_eq_vdep hc.hc_val_eq_vdep
    (fun _ d1 d2 -> { vd_var = d1.vd_var; vd_data =
    (omz_join_hc hc d1.vd_data d2.vd_data); vd_indirect =
    (omz_join_hc hc d1.vd_indirect d2.vd_indirect) }) ds1 ds2

(** val vdeps_inter_hc : oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map **)

let vdeps_inter_hc hc ds1 ds2 =
  pt_inter_hc hc.hc_intern_vdep hc.hc_fast_eq_vdep hc.hc_val_eq_vdep
    (fun _ d1 d2 -> Some { vd_var = d1.vd_var; vd_data =
    (omz_join_hc hc d1.vd_data d2.vd_data); vd_indirect =
    (omz_join_hc hc d1.vd_indirect d2.vd_indirect) }) ds1 ds2

(** val vdeps_is_included_hc :
    oct_hc_hooks -> vdep_map -> vdep_map -> bool **)

let vdeps_is_included_hc hc ds1 ds2 =
  pt_is_included hc.hc_fast_eq_vdep hc.hc_val_eq_vdep (fun d2 d1 ->
    (&&) (omz_is_included_hc hc d1.vd_data d2.vd_data)
      (omz_is_included_hc hc d1.vd_indirect d2.vd_indirect))
    ds2 ds1

(** val rev_add_omz_hc :
    oct_hc_hooks -> var_id -> oct_mzone -> rev_map -> pset -> rev_map * pset **)

let rev_add_omz_hc hc v z0 rev top_deps =
  match z0 with
  | OMZTop -> (rev, (ps_add_hc hc.hc_intern_pset v top_deps))
  | OMZMap m ->
    let rev' =
      pt_fold (fun b _ acc ->
        pt_replace_hc hc.hc_intern_pmap (fun opt ->
          let s0 = match opt with
                   | Some s -> s
                   | None -> ps_empty in
          Some (ps_add_hc hc.hc_intern_pset v s0)) b acc)
        m rev
    in
    (rev', top_deps)

(** val rev_add_vdep_hc :
    oct_hc_hooks -> oct_vdep -> rev_map -> pset -> rev_map * pset **)

let rev_add_vdep_hc hc d rev top_deps =
  let (rev1, top1) = rev_add_omz_hc hc d.vd_var d.vd_data rev top_deps in
  rev_add_omz_hc hc d.vd_var d.vd_indirect rev1 top1

(** val rev_remove_omz_hc :
    oct_hc_hooks -> var_id -> oct_mzone -> rev_map -> pset -> rev_map * pset **)

let rev_remove_omz_hc hc v z0 rev top_deps =
  match z0 with
  | OMZTop -> (rev, (ps_remove_hc hc.hc_intern_pset v top_deps))
  | OMZMap m ->
    let rev' =
      pt_fold (fun b _ acc ->
        pt_replace_hc hc.hc_intern_pmap (fun opt ->
          match opt with
          | Some s ->
            let s' = ps_remove_hc hc.hc_intern_pset v s in
            if ps_is_empty s' then None else Some s'
          | None -> None) b acc)
        m rev
    in
    (rev', top_deps)

(** val rev_remove_vdep_hc :
    oct_hc_hooks -> oct_vdep -> rev_map -> pset -> rev_map * pset **)

let rev_remove_vdep_hc hc d rev top_deps =
  let (rev1, top1) = rev_remove_omz_hc hc d.vd_var d.vd_data rev top_deps in
  rev_remove_omz_hc hc d.vd_var d.vd_indirect rev1 top1

(** val rev_merge_restrict_hc :
    oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map -> rev_map -> pset ->
    rev_map -> pset -> rev_map * pset **)

let rev_merge_restrict_hc hc vdeps1 vdeps2 vdeps' rev1 top1 rev2 top2 =
  if hc.hc_fast_eq_vdep vdeps' vdeps1
  then (rev1, top1)
  else if hc.hc_fast_eq_vdep vdeps' vdeps2
       then (rev2, top2)
       else if pt_is_empty vdeps'
            then (pt_empty, ps_empty)
            else let rev_u =
                   pt_widen_hc hc.hc_intern_pmap hc.hc_fast_eq_pmap
                     hc.hc_fast_eq_pset (fun _ s1 s2 ->
                     ps_union_hc hc.hc_intern_pset hc.hc_fast_eq_pset s1 s2)
                     rev1 rev2
                 in
                 let top_u =
                   ps_union_hc hc.hc_intern_pset hc.hc_fast_eq_pset top1 top2
                 in
                 (rev_u, top_u)

type oct_ext_state = { oes_core : oct_state; oes_modified : oct_mzone;
                       oes_vdeps : vdep_map; oes_rev : rev_map;
                       oes_top_deps : pset }

(** val oct_ext_top : oct_ext_state **)

let oct_ext_top =
  { oes_core = oct_top; oes_modified = omz_top; oes_vdeps = pt_empty;
    oes_rev = pt_empty; oes_top_deps = ps_empty }

(** val oct_ext_empty : oct_ext_state **)

let oct_ext_empty =
  { oes_core = oct_top; oes_modified = omz_bottom; oes_vdeps = pt_empty;
    oes_rev = pt_empty; oes_top_deps = ps_empty }

(** val rev_candidates_for_shape :
    oct_hc_hooks -> 'a1 ptree -> oct_ext_state -> pset **)

let rev_candidates_for_shape hc shape s =
  let hit = pt_inter_with_shape_hc hc.hc_intern_pmap shape s.oes_rev in
  pt_fold (fun _ vs acc ->
    ps_union_hc hc.hc_intern_pset hc.hc_fast_eq_pset vs acc) hit
    s.oes_top_deps

(** val oct_ext_is_included_hc :
    oct_hc_hooks -> oct_ext_state -> oct_ext_state -> bool **)

let oct_ext_is_included_hc hc s1 s2 =
  (&&)
    ((&&) (oct_is_included_hc hc s1.oes_core s2.oes_core)
      (omz_is_included_hc hc s1.oes_modified s2.oes_modified))
    (vdeps_is_included_hc hc s1.oes_vdeps s2.oes_vdeps)

(** val oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool **)

let oct_ext_is_included s1 s2 =
  oct_ext_is_included_hc oct_hc_default s1 s2

(** val oct_ext_join_hc :
    oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let oct_ext_join_hc hc infer_itvs s1 s2 =
  let core = oct_join_hc hc infer_itvs s1.oes_core s2.oes_core in
  let modified = omz_join_hc hc s1.oes_modified s2.oes_modified in
  let vdeps = vdeps_inter_hc hc s1.oes_vdeps s2.oes_vdeps in
  let (rev, top_deps) =
    rev_merge_restrict_hc hc s1.oes_vdeps s2.oes_vdeps vdeps s1.oes_rev
      s1.oes_top_deps s2.oes_rev s2.oes_top_deps
  in
  { oes_core = core; oes_modified = modified; oes_vdeps = vdeps; oes_rev =
  rev; oes_top_deps = top_deps }

(** val oct_ext_join :
    bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let oct_ext_join infer_itvs s1 s2 =
  oct_ext_join_hc oct_hc_default infer_itvs s1 s2

(** val oct_ext_widen_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_ext_state ->
    oct_ext_state -> oct_ext_state **)

let oct_ext_widen_hc hc infer_itvs hints s1 s2 =
  let core = oct_widen_hc hc infer_itvs hints s1.oes_core s2.oes_core in
  let modified = omz_join_hc hc s1.oes_modified s2.oes_modified in
  let vdeps = vdeps_inter_hc hc s1.oes_vdeps s2.oes_vdeps in
  let (rev, top_deps) =
    rev_merge_restrict_hc hc s1.oes_vdeps s2.oes_vdeps vdeps s1.oes_rev
      s1.oes_top_deps s2.oes_rev s2.oes_top_deps
  in
  { oes_core = core; oes_modified = modified; oes_vdeps = vdeps; oes_rev =
  rev; oes_top_deps = top_deps }

(** val oct_ext_widen :
    bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let oct_ext_widen infer_itvs hints s1 s2 =
  oct_ext_widen_hc oct_hc_default infer_itvs hints s1 s2

(** val oct_ext_narrow_hc :
    oct_hc_hooks -> oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let oct_ext_narrow_hc hc s1 s2 =
  match oct_narrow_hc hc s1.oes_core s2.oes_core with
  | OBot -> OBot
  | OVal core ->
    let modified = omz_narrow_hc hc s1.oes_modified s2.oes_modified in
    let vdeps = vdeps_union_hc hc s1.oes_vdeps s2.oes_vdeps in
    let (rev, top_deps) =
      rev_merge_restrict_hc hc s1.oes_vdeps s2.oes_vdeps vdeps s1.oes_rev
        s1.oes_top_deps s2.oes_rev s2.oes_top_deps
    in
    OVal { oes_core = core; oes_modified = modified; oes_vdeps = vdeps;
    oes_rev = rev; oes_top_deps = top_deps }

(** val oct_ext_narrow :
    oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let oct_ext_narrow s1 s2 =
  oct_ext_narrow_hc oct_hc_default s1 s2

(** val oct_ext_remove_var_hc :
    oct_hc_hooks -> var_id -> oct_ext_state -> oct_ext_state **)

let oct_ext_remove_var_hc hc v s =
  let core' = oct_forget_var_hc hc v s.oes_core in
  (match pt_find v s.oes_vdeps with
   | Some d ->
     let vdeps' = pt_remove_hc hc.hc_intern_vdep v s.oes_vdeps in
     let (rev', top') = rev_remove_vdep_hc hc d s.oes_rev s.oes_top_deps in
     { oes_core = core'; oes_modified = s.oes_modified; oes_vdeps = vdeps';
     oes_rev = rev'; oes_top_deps = top' }
   | None ->
     { oes_core = core'; oes_modified = s.oes_modified; oes_vdeps =
       s.oes_vdeps; oes_rev = s.oes_rev; oes_top_deps = s.oes_top_deps })

(** val oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state **)

let oct_ext_remove_var v s =
  oct_ext_remove_var_hc oct_hc_default v s

(** val oct_ext_register_var_hc :
    oct_hc_hooks -> oct_vdep -> oct_ext_state -> oct_ext_state **)

let oct_ext_register_var_hc hc d s =
  match pt_find d.vd_var s.oes_vdeps with
  | Some cur ->
    if (||) (hc.hc_val_eq_vdep cur d)
         (vdep_eqb_fast hc.hc_fast_eq_omz hc.hc_val_eq_br cur d)
    then s
    else let d' = { vd_var = d.vd_var; vd_data =
           (omz_join_hc hc cur.vd_data d.vd_data); vd_indirect =
           (omz_join_hc hc cur.vd_indirect d.vd_indirect) }
         in
         let vdeps' = pt_add_hc hc.hc_intern_vdep d.vd_var d' s.oes_vdeps in
         let (rev', top') = rev_add_vdep_hc hc d s.oes_rev s.oes_top_deps in
         { oes_core = s.oes_core; oes_modified = s.oes_modified; oes_vdeps =
         vdeps'; oes_rev = rev'; oes_top_deps = top' }
  | None ->
    let vdeps' = pt_add_hc hc.hc_intern_vdep d.vd_var d s.oes_vdeps in
    let (rev', top') = rev_add_vdep_hc hc d s.oes_rev s.oes_top_deps in
    { oes_core = s.oes_core; oes_modified = s.oes_modified; oes_vdeps =
    vdeps'; oes_rev = rev'; oes_top_deps = top' }

(** val oct_ext_register_var : oct_vdep -> oct_ext_state -> oct_ext_state **)

let oct_ext_register_var d s =
  oct_ext_register_var_hc oct_hc_default d s

(** val oct_ext_set_interval_hc :
    oct_hc_hooks -> bool -> oct_vdep -> oct_val -> oct_ext_state ->
    oct_ext_state **)

let oct_ext_set_interval_hc hc infer_itvs d ov s =
  if (||) (negb infer_itvs) (ov_is_top ov)
  then s
  else let s1 = oct_ext_register_var_hc hc d s in
       (match pt_find d.vd_var s1.oes_core.os_itvs with
        | Some cur ->
          if hc.hc_val_eq_ov cur ov
          then s1
          else { oes_core = (oct_set_interval_hc hc d.vd_var ov s1.oes_core);
                 oes_modified = s1.oes_modified; oes_vdeps = s1.oes_vdeps;
                 oes_rev = s1.oes_rev; oes_top_deps = s1.oes_top_deps }
        | None ->
          { oes_core = (oct_set_interval_hc hc d.vd_var ov s1.oes_core);
            oes_modified = s1.oes_modified; oes_vdeps = s1.oes_vdeps;
            oes_rev = s1.oes_rev; oes_top_deps = s1.oes_top_deps })

(** val oct_ext_set_interval :
    bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state **)

let oct_ext_set_interval infer_itvs d ov s =
  oct_ext_set_interval_hc oct_hc_default infer_itvs d ov s

(** val oct_is_redundant :
    bool -> oct_state -> var_id -> var_id -> operation -> oct_val -> bool **)

let oct_is_redundant infer_itvs st x y op v =
  if negb infer_itvs
  then false
  else (match itv_find x st with
        | Some ix ->
          (match itv_find y st with
           | Some iy -> ov_is_included (ov_apply op ix iy) v
           | None -> false)
        | None -> false)

(** val oct_ext_add_rel_hc :
    oct_hc_hooks -> bool -> bool -> oct_vdep option -> oct_vdep option ->
    var_id -> var_id -> operation -> oct_val -> oct_ext_state -> oct_ext_state
    oct_result **)

let oct_ext_add_rel_hc hc saturate infer_itvs dx dy x y op v s =
  if (||) (Zarith_shim.z_eqb x y)
       ((||) (ov_is_top v) (oct_is_redundant infer_itvs s.oes_core x y op v))
  then OVal s
  else let s1 =
         match dx with
         | Some d -> oct_ext_register_var_hc hc d s
         | None -> s
       in
       let s2 =
         match dy with
         | Some d -> oct_ext_register_var_hc hc d s1
         | None -> s1
       in
       (match oct_add_hc hc saturate x y op v s2.oes_core with
        | OBot -> OBot
        | OVal core ->
          OVal { oes_core = core; oes_modified = s2.oes_modified; oes_vdeps =
            s2.oes_vdeps; oes_rev = s2.oes_rev; oes_top_deps =
            s2.oes_top_deps })

(** val oct_ext_add_rel :
    bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
    operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result **)

let oct_ext_add_rel saturate infer_itvs dx dy x y op v s =
  oct_ext_add_rel_hc oct_hc_default saturate infer_itvs dx dy x y op v s

(** val oct_ext_kill_mzone_hc :
    oct_hc_hooks -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let oct_ext_kill_mzone_hc hc z0 s =
  match z0 with
  | OMZTop -> oct_ext_top
  | OMZMap zm ->
    let modified =
      if omz_is_included_hc hc z0 s.oes_modified
      then s.oes_modified
      else omz_join_hc hc s.oes_modified z0
    in
    if pt_is_empty zm
    then { oes_core = s.oes_core; oes_modified = modified; oes_vdeps =
           s.oes_vdeps; oes_rev = s.oes_rev; oes_top_deps = s.oes_top_deps }
    else let cand = rev_candidates_for_shape hc zm s in
         let s1 =
           ps_fold (fun v acc ->
             match pt_find v acc.oes_vdeps with
             | Some d ->
               if vdep_intersects_mzone_hc hc d z0
               then oct_ext_remove_var_hc hc v acc
               else acc
             | None -> acc) cand s
         in
         { oes_core = s1.oes_core; oes_modified = modified; oes_vdeps =
         s1.oes_vdeps; oes_rev = s1.oes_rev; oes_top_deps = s1.oes_top_deps }

(** val oct_ext_kill_mzone : oct_mzone -> oct_ext_state -> oct_ext_state **)

let oct_ext_kill_mzone z0 s =
  oct_ext_kill_mzone_hc oct_hc_default z0 s

(** val oct_ext_kill_varinfos_hc :
    oct_hc_hooks -> zone_id list -> oct_mzone -> oct_ext_state ->
    oct_ext_state **)

let oct_ext_kill_varinfos_hc hc base_ids z0 s =
  match base_ids with
  | [] -> s
  | _ :: _ ->
    let core = oct_kill_zones_hc hc base_ids s.oes_core in
    let s0 = { oes_core = core; oes_modified = s.oes_modified; oes_vdeps =
      s.oes_vdeps; oes_rev = s.oes_rev; oes_top_deps = s.oes_top_deps }
    in
    (match z0 with
     | OMZTop -> oct_ext_top
     | OMZMap zm ->
       let cand = rev_candidates_for_shape hc zm s0 in
       ps_fold (fun v acc ->
         match pt_find v acc.oes_vdeps with
         | Some d ->
           if vdep_intersects_mzone_hc hc d z0
           then oct_ext_remove_var_hc hc v acc
           else acc
         | None -> acc) cand s0)

(** val oct_ext_kill_varinfos :
    zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let oct_ext_kill_varinfos base_ids z0 s =
  oct_ext_kill_varinfos_hc oct_hc_default base_ids z0 s

(** val oct_ext_relate_bases_hc :
    oct_hc_hooks -> pset -> oct_ext_state -> pset option **)

let oct_ext_relate_bases_hc hc base_set s =
  let cand = rev_candidates_for_shape hc base_set s in
  let add_omz_bases = fun z0 acc ->
    match acc with
    | Some ps ->
      (match z0 with
       | OMZTop -> None
       | OMZMap zm ->
         Some (pt_fold (fun b _ a -> ps_add_hc hc.hc_intern_pset b a) zm ps))
    | None -> None
  in
  ps_fold (fun v acc ->
    match acc with
    | Some _ ->
      ps_fold (fun rv a ->
        match a with
        | Some _ ->
          (match pt_find rv s.oes_vdeps with
           | Some rd ->
             add_omz_bases rd.vd_indirect (add_omz_bases rd.vd_data a)
           | None -> a)
        | None -> None) (rel_find_set v s.oes_core) acc
    | None -> None) cand (Some ps_empty)

(** val omz_bases_subset : oct_mzone -> pset -> bool **)

let omz_bases_subset z0 base_set =
  match z0 with
  | OMZTop -> false
  | OMZMap zm ->
    pt_fold (fun b _ ok -> if ok then ps_mem b base_set else false) zm true

(** val oct_ext_filter_bases_hc :
    oct_hc_hooks -> pset -> oct_ext_state -> oct_ext_state **)

let oct_ext_filter_bases_hc hc base_set s =
  pt_fold (fun v d acc ->
    if (&&) (omz_bases_subset d.vd_data base_set)
         (omz_bases_subset d.vd_indirect base_set)
    then acc
    else oct_ext_remove_var_hc hc v acc) s.oes_vdeps s

(** val oct_ext_reuse_hc :
    oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state ->
    oct_ext_state * bool **)

let oct_ext_reuse_hc hc saturate current_input previous_output =
  let cur =
    oct_ext_kill_mzone_hc hc previous_output.oes_modified current_input
  in
  let core1 =
    pt_fold (fun v ov c -> oct_set_interval_hc hc v ov c)
      previous_output.oes_core.os_itvs cur.oes_core
  in
  let (core2, conflict) =
    pt_fold (fun x row acc ->
      pt_fold (fun y d pat ->
        let (c, cf) = pat in
        (match oct_add_diamond_hc hc saturate x y d c with
         | OBot -> (c, true)
         | OVal c' -> (c', cf)))
        row acc)
      previous_output.oes_core.os_octs (core1, false)
  in
  let vdeps = vdeps_union_hc hc previous_output.oes_vdeps cur.oes_vdeps in
  let (rev, top_deps) =
    rev_merge_restrict_hc hc previous_output.oes_vdeps cur.oes_vdeps vdeps
      previous_output.oes_rev previous_output.oes_top_deps cur.oes_rev
      cur.oes_top_deps
  in
  ({ oes_core = core2; oes_modified = cur.oes_modified; oes_vdeps = vdeps;
  oes_rev = rev; oes_top_deps = top_deps }, conflict)

type oct_ctyp =
| OTInt of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTPtr of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTFloat
| OTOther

(** val oct_ctyp_is_int : oct_ctyp -> bool **)

let oct_ctyp_is_int = function
| OTInt (_, _, _, _) -> true
| _ -> false

(** val oct_ctyp_is_ptr : oct_ctyp -> bool **)

let oct_ctyp_is_ptr = function
| OTPtr (_, _, _, _) -> true
| _ -> false

(** val oct_ctyp_is_int_or_ptr : oct_ctyp -> bool **)

let oct_ctyp_is_int_or_ptr t =
  (||) (oct_ctyp_is_int t) (oct_ctyp_is_ptr t)

(** val oct_ctyp_kind : oct_ctyp -> var_kind **)

let oct_ctyp_kind = function
| OTFloat -> VKFloat
| _ -> VKInt

(** val oct_may_overflow : bool -> oct_ctyp -> oct_val -> bool **)

let oct_may_overflow is_cast ty ov =
  match ty with
  | OTInt (lo, hi, ovf, dc) ->
    let alarm = if is_cast then dc else ovf in
    negb ((||) alarm (ov_is_included ov (ov_range_int (Some lo) (Some hi))))
  | OTPtr (lo, hi, ovf, dc) ->
    let alarm = if is_cast then dc else ovf in
    negb ((||) alarm (ov_is_included ov (ov_range_int (Some lo) (Some hi))))
  | OTFloat -> false
  | OTOther -> true

type oct_unop =
| OUNeg

type oct_binop =
| OBPlusA
| OBMinusA
| OBPlusPI of Zarith_shim.z option
| OBMinusPI of Zarith_shim.z option
| OBMinusPP of Zarith_shim.z option
| OBCmp of oct_rel_op

type oct_cexp =
| OConst of oct_val option * oct_ctyp
| OLval of var_id * oct_val * oct_val option * oct_ctyp
| OUnop of oct_unop * oct_cexp * oct_val option * oct_ctyp
| OBinop of oct_binop * oct_cexp * oct_cexp * oct_val option * oct_ctyp
| OCast of oct_ctyp * oct_cexp * oct_val option

(** val oct_cexp_val : oct_cexp -> oct_val option **)

let oct_cexp_val = function
| OConst (v, _) -> v
| OLval (_, _, v, _) -> v
| OUnop (_, _, v, _) -> v
| OBinop (_, _, _, v, _) -> v
| OCast (_, _, v) -> v

(** val oct_cexp_typ : oct_cexp -> oct_ctyp **)

let oct_cexp_typ = function
| OConst (_, ty) -> ty
| OLval (_, _, _, ty) -> ty
| OUnop (_, _, _, ty) -> ty
| OBinop (_, _, _, _, ty) -> ty
| OCast (ty, _, _) -> ty

type oct_lin = { ol_var : var_id; ol_sign : bool; ol_coeff : oct_val }

(** val neg_lin : oct_lin -> oct_lin **)

let neg_lin l =
  { ol_var = l.ol_var; ol_sign = (negb l.ol_sign); ol_coeff =
    (ov_neg l.ol_coeff) }

type oct_rewritten = { ro_sign : bool; ro_x : var_id; ro_y : var_id;
                       ro_op : operation; ro_val : oct_val }

type oct_constraint = { oc_x : var_id; oc_y : var_id; oc_op : operation;
                        oc_val : oct_val }

(** val oct_binop_arith_op :
    oct_binop -> (operation * Zarith_shim.z option option) option **)

let oct_binop_arith_op = function
| OBPlusA -> Some (OpAdd, None)
| OBMinusA -> Some (OpSub, None)
| OBPlusPI sz -> Some (OpAdd, (Some sz))
| OBMinusPI sz -> Some (OpSub, (Some sz))
| _ -> None

(** val oct_binop_guard :
    oct_ctyp -> operation -> oct_cexp -> oct_cexp -> bool **)

let oct_binop_guard ty op e1 e2 =
  if oct_ctyp_is_ptr ty
  then true
  else (match oct_cexp_val e1 with
        | Some ov1 ->
          (match oct_cexp_val e2 with
           | Some ov2 ->
             negb (oct_may_overflow false ty (ov_apply op ov1 ov2))
           | None -> false)
        | None -> false)

(** val oct_rewrite_exp : oct_cexp -> oct_lin list **)

let rec oct_rewrite_exp = function
| OConst (_, _) -> []
| OLval (v, off, _, _) ->
  { ol_var = v; ol_sign = true; ol_coeff = (ov_neg off) } :: []
| OUnop (_, e1, _, ty) ->
  (match oct_cexp_val e1 with
   | Some ov ->
     if oct_may_overflow false ty (ov_neg ov)
     then []
     else map neg_lin (oct_rewrite_exp e1)
   | None -> [])
| OBinop (bop, e1, e2, _, ty) ->
  (match oct_binop_arith_op bop with
   | Some p ->
     let (op, ptr_sz) = p in
     if negb (oct_binop_guard ty op e1 e2)
     then []
     else let is_ptr =
            (||) (oct_ctyp_is_ptr ty)
              (match ptr_sz with
               | Some _ -> true
               | None -> false)
          in
          let left_lin =
            match oct_cexp_val e2 with
            | Some ov2 ->
              let ov2_opt =
                if is_ptr
                then (match ptr_sz with
                      | Some o ->
                        (match o with
                         | Some sz ->
                           if Zarith_shim.z_ltb Zarith_shim.z_zero sz
                           then Some (ov_scale_int sz ov2)
                           else None
                         | None -> None)
                      | None -> None)
                else Some ov2
              in
              (match ov2_opt with
               | Some ov2' ->
                 let inv = match op with
                           | OpAdd -> ov_sub
                           | OpSub -> ov_add in
                 map (fun l -> { ol_var = l.ol_var; ol_sign = l.ol_sign;
                   ol_coeff = (inv l.ol_coeff ov2') }) (oct_rewrite_exp e1)
               | None -> [])
            | None -> []
          in
          let right_lin =
            if is_ptr
            then []
            else (match oct_cexp_val e1 with
                  | Some ov1 ->
                    map (fun l ->
                      let l' = match op with
                               | OpAdd -> l
                               | OpSub -> neg_lin l
                      in
                      { ol_var = l'.ol_var; ol_sign = l'.ol_sign; ol_coeff =
                      (ov_sub l'.ol_coeff ov1) }) (oct_rewrite_exp e2)
                  | None -> [])
          in
          app left_lin right_lin
   | None -> [])
| OCast (dst_ty, e1, _) ->
  let src_ty = oct_cexp_typ e1 in
  if (&&) (oct_ctyp_is_int dst_ty) (oct_ctyp_is_int src_ty)
  then (match oct_cexp_val e1 with
        | Some ov ->
          if oct_may_overflow true dst_ty ov then [] else oct_rewrite_exp e1
        | None -> [])
  else if (&&) (oct_ctyp_is_ptr dst_ty) (oct_ctyp_is_ptr src_ty)
       then oct_rewrite_exp e1
       else []

(** val oct_rewrite_binop :
    operation -> oct_cexp -> oct_cexp -> oct_rewritten list **)

let oct_rewrite_binop op e1 e2 =
  let vars1 = oct_rewrite_exp e1 in
  let vars2 =
    match op with
    | OpAdd -> oct_rewrite_exp e2
    | OpSub -> map neg_lin (oct_rewrite_exp e2)
  in
  fold_left (fun acc v1 ->
    fold_left (fun acc2 v2 ->
      match make_pair v1.ol_var v2.ol_var with
      | Some p0 ->
        let (p, sw) = p0 in
        let ro_op0 = if eqb v1.ol_sign v2.ol_sign then OpAdd else OpSub in
        let ro_sign0 =
          match ro_op0 with
          | OpAdd -> v1.ol_sign
          | OpSub -> if sw then v2.ol_sign else v1.ol_sign
        in
        let sum = ov_add v1.ol_coeff v2.ol_coeff in
        let ro_val0 = if ro_sign0 then sum else ov_neg sum in
        { ro_sign = ro_sign0; ro_x = p.vp_fst; ro_y = p.vp_snd; ro_op =
        ro_op0; ro_val = ro_val0 } :: acc2
      | None -> acc2) vars2 acc)
    vars1 []

(** val oct_comparison_range : oct_rel_op -> oct_val **)

let oct_comparison_range = function
| RLt -> ov_range_int None (Some (Zarith_shim.z_opp Zarith_shim.z_one))
| RLe -> ov_range_int None (Some Zarith_shim.z_zero)
| RGt -> ov_range_int (Some Zarith_shim.z_one) None
| RGe -> ov_range_int (Some Zarith_shim.z_zero) None
| REq -> ov_singleton_int Zarith_shim.z_zero
| RNe -> ov_top VKInt

(** val oct_constraints_from_binop :
    oct_cexp -> operation -> oct_cexp -> oct_val -> oct_constraint list **)

let oct_constraints_from_binop e1 op e2 ov =
  map (fun r ->
    let ov' = if r.ro_sign then ov else ov_neg ov in
    { oc_x = r.ro_x; oc_y = r.ro_y; oc_op = r.ro_op; oc_val =
    (ov_add ov' r.ro_val) }) (oct_rewrite_binop op e1 e2)

(** val ov_contains_zero_int : oct_val -> bool **)

let ov_contains_zero_int = function
| OVInt t ->
  let lo_ok =
    match t.min with
    | Some mn -> Zarith_shim.z_leb mn Zarith_shim.z_zero
    | None -> true
  in
  let hi_ok =
    match t.max with
    | Some mx -> Zarith_shim.z_leb Zarith_shim.z_zero mx
    | None -> true
  in
  (&&) ((&&) lo_ok hi_ok) (Zarith_shim.z_eqb t.rem Zarith_shim.z_zero)
| OVFloat _ -> true

(** val oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list **)

let oct_make_octagons ce ov =
  match ce with
  | OBinop (bop, e1, e2, _, ty) ->
    (match bop with
     | OBPlusPI sz_opt ->
       (match sz_opt with
        | Some sz ->
          (match oct_binop_arith_op bop with
           | Some p ->
             let (op, _) = p in
             if (&&) (Zarith_shim.z_eqb sz Zarith_shim.z_one)
                  (oct_binop_guard ty op e1 e2)
             then oct_constraints_from_binop e1 op e2 ov
             else []
           | None -> [])
        | None -> [])
     | OBMinusPI sz_opt ->
       (match sz_opt with
        | Some sz ->
          (match oct_binop_arith_op bop with
           | Some p ->
             let (op, _) = p in
             if (&&) (Zarith_shim.z_eqb sz Zarith_shim.z_one)
                  (oct_binop_guard ty op e1 e2)
             then oct_constraints_from_binop e1 op e2 ov
             else []
           | None -> [])
        | None -> [])
     | OBMinusPP sz_opt ->
       (match sz_opt with
        | Some sz ->
          if Zarith_shim.z_ltb Zarith_shim.z_zero sz
          then oct_constraints_from_binop e1 OpSub e2 (ov_scale_int sz ov)
          else []
        | None -> [])
     | OBCmp rop ->
       if negb (oct_ctyp_is_int_or_ptr (oct_cexp_typ e1))
       then []
       else let z0 = ov_singleton_int Zarith_shim.z_zero in
            let is_z = ov_is_included ov z0 in
            let has_z = ov_contains_zero_int ov in
            if (&&) has_z (negb is_z)
            then []
            else let rop' = if is_z then invert_rel_op rop else rop in
                 (match rop' with
                  | RNe -> []
                  | _ ->
                    oct_constraints_from_binop e1 OpSub e2
                      (oct_comparison_range rop'))
     | _ ->
       (match oct_binop_arith_op bop with
        | Some p ->
          let (op, _) = p in
          if oct_binop_guard ty op e1 e2
          then oct_constraints_from_binop e1 op e2 ov
          else []
        | None -> []))
  | _ -> []

(** val oct_eval_rewritten : oct_state -> oct_rewritten -> oct_val option **)

let oct_eval_rewritten st r =
  match make_pair r.ro_x r.ro_y with
  | Some p0 ->
    let (p, sw) = p0 in
    (match oct_find p st with
     | Some d ->
       let d' = diamond_swap sw d in
       let dv = match r.ro_op with
                | OpAdd -> d'.d_add
                | OpSub -> d'.d_sub in
       if ov_is_top dv then None else Some (ov_sub dv r.ro_val)
     | None -> None)
  | None -> None

(** val oct_eval_rewritten_list :
    oct_state -> var_kind -> oct_rewritten list -> oct_val oct_result **)

let oct_eval_rewritten_list st k rs =
  fold_left (fun acc r ->
    match acc with
    | OBot -> OBot
    | OVal cur ->
      (match oct_eval_rewritten st r with
       | Some ov ->
         let ov' = if r.ro_sign then ov else ov_neg ov in ov_narrow cur ov'
       | None -> OVal cur))
    rs (OVal (ov_top k))

(** val ov_is_zero_int : oct_val -> bool **)

let ov_is_zero_int v =
  let z0 = ov_singleton_int Zarith_shim.z_zero in
  (&&) (ov_is_included v z0) (ov_is_included z0 v)

(** val oct_eval_cexp : oct_state -> oct_cexp -> oct_val oct_result option **)

let oct_eval_cexp st = function
| OBinop (bop, e1, e2, _, ty) ->
  (match bop with
   | OBPlusA ->
     let op = match bop with
              | OBPlusA -> OpAdd
              | _ -> OpSub in
     let k = oct_ctyp_kind (oct_cexp_typ e1) in
     let rs = oct_rewrite_binop op e1 e2 in
     (match oct_eval_rewritten_list st k rs with
      | OBot -> Some OBot
      | OVal ov ->
        if ov_is_top ov
        then None
        else let ov2 =
               match oct_cexp_val e1 with
               | Some v1 ->
                 (match oct_cexp_val e2 with
                  | Some v2 -> ov_apply op v1 v2
                  | None -> ov_top k)
               | None -> ov_top k
             in
             (match ov_narrow ov ov2 with
              | OBot -> Some OBot
              | OVal narrowed ->
                if oct_may_overflow false ty narrowed
                then None
                else Some (OVal narrowed)))
   | OBMinusA ->
     let op = match bop with
              | OBPlusA -> OpAdd
              | _ -> OpSub in
     let k = oct_ctyp_kind (oct_cexp_typ e1) in
     let rs = oct_rewrite_binop op e1 e2 in
     (match oct_eval_rewritten_list st k rs with
      | OBot -> Some OBot
      | OVal ov ->
        if ov_is_top ov
        then None
        else let ov2 =
               match oct_cexp_val e1 with
               | Some v1 ->
                 (match oct_cexp_val e2 with
                  | Some v2 -> ov_apply op v1 v2
                  | None -> ov_top k)
               | None -> ov_top k
             in
             (match ov_narrow ov ov2 with
              | OBot -> Some OBot
              | OVal narrowed ->
                if oct_may_overflow false ty narrowed
                then None
                else Some (OVal narrowed)))
   | OBCmp rop ->
     if negb (oct_ctyp_is_int_or_ptr (oct_cexp_typ e1))
     then None
     else let k = oct_ctyp_kind (oct_cexp_typ e1) in
          let direct =
            match e1 with
            | OConst (_, _) -> None
            | OLval (v1, off1, _, _) ->
              (match e2 with
               | OConst (_, _) -> None
               | OLval (v2, off2, _, _) ->
                 if (&&) (ov_is_zero_int off1) (ov_is_zero_int off2)
                 then (match oct_eval_cmp rop v1 v2 k st with
                       | OTrue ->
                         Some (OVal (ov_singleton_int Zarith_shim.z_one))
                       | OFalse ->
                         Some (OVal (ov_singleton_int Zarith_shim.z_zero))
                       | OUnknown -> None)
                 else None
               | _ -> None)
            | _ -> None
          in
          (match direct with
           | Some res -> Some res
           | None ->
             let rs = oct_rewrite_binop OpSub e1 e2 in
             (match oct_eval_rewritten_list st k rs with
              | OBot -> Some OBot
              | OVal diff ->
                if ov_is_top diff
                then None
                else (match rop with
                      | RNe ->
                        let z0 = ov_singleton_int Zarith_shim.z_zero in
                        if ov_is_included diff z0
                        then Some (OVal (ov_singleton_int Zarith_shim.z_zero))
                        else (match ov_narrow diff z0 with
                              | OBot ->
                                Some (OVal
                                  (ov_singleton_int Zarith_shim.z_one))
                              | OVal _ -> None)
                      | _ ->
                        let rng = oct_comparison_range rop in
                        if ov_is_included diff rng
                        then Some (OVal (ov_singleton_int Zarith_shim.z_one))
                        else (match ov_narrow diff rng with
                              | OBot ->
                                Some (OVal
                                  (ov_singleton_int Zarith_shim.z_zero))
                              | OVal _ -> None))))
   | _ -> None)
| _ -> None

(** val oct_assign_cexp_hc :
    oct_hc_hooks -> bool -> bool -> var_id -> oct_mzone -> oct_mzone ->
    oct_val option -> oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state
    -> oct_ext_state oct_result **)

let oct_assign_cexp_hc hc saturate infer_itvs lhs_var lhs_data lhs_indirect lhs_val lhs_cexp rhs_cexp rhs_var_deps s =
  let modified =
    if omz_is_included_hc hc lhs_data s.oes_modified
    then s.oes_modified
    else omz_join_hc hc s.oes_modified lhs_data
  in
  let s0 = { oes_core = s.oes_core; oes_modified = modified; oes_vdeps =
    s.oes_vdeps; oes_rev = s.oes_rev; oes_top_deps = s.oes_top_deps }
  in
  let s1 =
    match lhs_data with
    | OMZTop ->
      pt_fold (fun v d acc ->
        if (&&) (negb (Zarith_shim.z_eqb v lhs_var))
             (vdep_intersects_mzone_hc hc d lhs_data)
        then oct_ext_remove_var_hc hc v acc
        else acc) s0.oes_vdeps s0
    | OMZMap zm ->
      if pt_is_empty zm
      then s0
      else let cand = rev_candidates_for_shape hc zm s0 in
           ps_fold (fun v acc ->
             if Zarith_shim.z_eqb v lhs_var
             then acc
             else (match pt_find v acc.oes_vdeps with
                   | Some d ->
                     if vdep_intersects_mzone_hc hc d lhs_data
                     then oct_ext_remove_var_hc hc v acc
                     else acc
                   | None -> acc))
             cand s0
  in
  if omz_intersects_hc hc lhs_data lhs_indirect
  then OVal (oct_ext_remove_var_hc hc lhs_var s1)
  else let vars = oct_rewrite_exp rhs_cexp in
       let self_opt = find (fun l -> Zarith_shim.z_eqb l.ol_var lhs_var) vars
       in
       let lhs_dep = { vd_var = lhs_var; vd_data = lhs_data; vd_indirect =
         lhs_indirect }
       in
       let reset_lhs = fun s_in ->
         match lhs_val with
         | Some ov ->
           if (&&) infer_itvs (negb (ov_is_top ov))
           then let core0 =
                  if pt_is_empty (rel_find_set lhs_var s_in.oes_core)
                  then s_in.oes_core
                  else oct_forget_var_hc hc lhs_var s_in.oes_core
                in
                let s_in' = { oes_core = core0; oes_modified =
                  s_in.oes_modified; oes_vdeps = s_in.oes_vdeps; oes_rev =
                  s_in.oes_rev; oes_top_deps = s_in.oes_top_deps }
                in
                oct_ext_set_interval_hc hc infer_itvs lhs_dep ov s_in'
           else oct_ext_remove_var_hc hc lhs_var s_in
         | None -> oct_ext_remove_var_hc hc lhs_var s_in
       in
       let s3 =
         match self_opt with
         | Some l ->
           if negb (ov_is_top l.ol_coeff)
           then let core =
                  oct_assign_self_shift_hc hc lhs_var (negb l.ol_sign)
                    l.ol_coeff s1.oes_core
                in
                let s2 = { oes_core = core; oes_modified = s1.oes_modified;
                  oes_vdeps = s1.oes_vdeps; oes_rev = s1.oes_rev;
                  oes_top_deps = s1.oes_top_deps }
                in
                (match lhs_val with
                 | Some ov ->
                   oct_ext_set_interval_hc hc infer_itvs lhs_dep ov s2
                 | None -> s2)
           else reset_lhs s1
         | None -> reset_lhs s1
       in
       let octs = oct_rewrite_binop OpSub lhs_cexp rhs_cexp in
       let lookup_dep = fun v ->
         if Zarith_shim.z_eqb v lhs_var
         then Some lhs_dep
         else vdeps_list_find v rhs_var_deps
       in
       let is_other_safe = fun v ->
         match lookup_dep v with
         | Some d -> negb (vdep_intersects_mzone_hc hc d lhs_data)
         | None -> false
       in
       let is_safe = fun r ->
         (||) ((&&) (Zarith_shim.z_eqb r.ro_x lhs_var) (is_other_safe r.ro_y))
           ((&&) (Zarith_shim.z_eqb r.ro_y lhs_var) (is_other_safe r.ro_x))
       in
       fold_left (fun acc r ->
         match acc with
         | OBot -> OBot
         | OVal st ->
           if is_safe r
           then oct_ext_add_rel_hc hc saturate infer_itvs (lookup_dep r.ro_x)
                  (lookup_dep r.ro_y) r.ro_x r.ro_y r.ro_op r.ro_val st
           else OVal st)
         octs (OVal s3)

(** val oct_assign_cexp :
    bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
    oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
    oct_result **)

let oct_assign_cexp saturate infer_itvs lhs_var lhs_data lhs_indirect lhs_val lhs_cexp rhs_cexp rhs_var_deps s =
  oct_assign_cexp_hc oct_hc_default saturate infer_itvs lhs_var lhs_data
    lhs_indirect lhs_val lhs_cexp rhs_cexp rhs_var_deps s

(** val oct_revert_recursion_mzone_hc :
    oct_hc_hooks -> (oct_mzone * oct_mzone) list -> oct_mzone -> oct_mzone **)

let oct_revert_recursion_mzone_hc hc subst z0 = match z0 with
| OMZTop -> OMZTop
| OMZMap _ ->
  fold_left (fun acc p ->
    if omz_intersects_hc hc z0 (fst p)
    then omz_join_hc hc acc (snd p)
    else acc) subst z0

(** val oct_finalize_recursive_hc :
    oct_hc_hooks -> bool -> (oct_mzone * oct_mzone) list -> oct_ext_state ->
    oct_ext_state -> oct_ext_state **)

let oct_finalize_recursive_hc hc intraprocedural subst pre post =
  let post_mod = oct_revert_recursion_mzone_hc hc subst post.oes_modified in
  if intraprocedural
  then oct_ext_kill_mzone_hc hc post_mod pre
  else { oes_core = post.oes_core; oes_modified =
         (omz_join_hc hc post_mod pre.oes_modified); oes_vdeps =
         post.oes_vdeps; oes_rev = post.oes_rev; oes_top_deps =
         post.oes_top_deps }

(** val oct_finalize_recursive :
    bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let oct_finalize_recursive intraprocedural subst pre post =
  oct_finalize_recursive_hc oct_hc_default intraprocedural subst pre post

(** val api_make_pair : var_id -> var_id -> (var_pair * bool) option **)

let api_make_pair =
  make_pair

(** val api_ov_top : var_kind -> oct_val **)

let api_ov_top =
  ov_top

(** val api_ov_is_top : oct_val -> bool **)

let api_ov_is_top =
  ov_is_top

(** val api_ov_kind : oct_val -> var_kind **)

let api_ov_kind =
  ov_kind

(** val api_ov_singleton_int : Zarith_shim.z -> oct_val **)

let api_ov_singleton_int =
  ov_singleton_int

(** val api_ov_range_int :
    Zarith_shim.z option -> Zarith_shim.z option -> oct_val **)

let api_ov_range_int =
  ov_range_int

(** val api_ov_singleton_float : flt64 -> oct_val **)

let api_ov_singleton_float =
  ov_singleton_float

(** val api_ov_is_included : oct_val -> oct_val -> bool **)

let api_ov_is_included =
  ov_is_included

(** val api_ov_join : oct_val -> oct_val -> oct_val **)

let api_ov_join =
  ov_join

(** val api_ov_narrow : oct_val -> oct_val -> oct_val oct_result **)

let api_ov_narrow =
  ov_narrow

(** val api_ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val **)

let api_ov_widen =
  ov_widen

(** val api_ov_neg : oct_val -> oct_val **)

let api_ov_neg =
  ov_neg

(** val api_ov_add : oct_val -> oct_val -> oct_val **)

let api_ov_add =
  ov_add

(** val api_ov_sub : oct_val -> oct_val -> oct_val **)

let api_ov_sub =
  ov_sub

(** val api_ov_apply : operation -> oct_val -> oct_val -> oct_val **)

let api_ov_apply =
  ov_apply

(** val api_diamond_top : var_kind -> diamond **)

let api_diamond_top =
  diamond_top

(** val api_diamond_is_top : diamond -> bool **)

let api_diamond_is_top =
  diamond_is_top

(** val api_diamond_make : operation -> oct_val -> diamond **)

let api_diamond_make =
  diamond_make

(** val api_diamond_swap : bool -> diamond -> diamond **)

let api_diamond_swap =
  diamond_swap

(** val api_diamond_neg : diamond -> diamond **)

let api_diamond_neg =
  diamond_neg

(** val api_diamond_is_included : diamond -> diamond -> bool **)

let api_diamond_is_included =
  diamond_is_included

(** val api_diamond_join : diamond -> diamond -> diamond **)

let api_diamond_join =
  diamond_join

(** val api_diamond_narrow : diamond -> diamond -> diamond oct_result **)

let api_diamond_narrow =
  diamond_narrow

(** val api_diamond_widen :
    Zarith_shim.z list -> diamond -> diamond -> diamond **)

let api_diamond_widen =
  diamond_widen

(** val api_diamond_from_intervals : oct_val -> oct_val -> diamond **)

let api_diamond_from_intervals =
  diamond_from_intervals

(** val api_diamond_transitive : diamond -> diamond -> diamond oct_result **)

let api_diamond_transitive =
  diamond_transitive

(** val api_oct_top : oct_state **)

let api_oct_top =
  oct_top

(** val api_oct_is_top : oct_state -> bool **)

let api_oct_is_top =
  oct_is_top

(** val api_oct_find : var_pair -> oct_state -> diamond option **)

let api_oct_find =
  oct_find

(** val api_itv_find : var_id -> oct_state -> oct_val option **)

let api_itv_find =
  itv_find

(** val api_rel_find : var_id -> oct_state -> var_id list **)

let api_rel_find =
  rel_find

(** val api_dep_find : var_id -> oct_state -> zone_id list **)

let api_dep_find =
  dep_find

(** val api_oct_related_diamonds :
    var_id -> oct_state -> (var_id * diamond) list **)

let api_oct_related_diamonds =
  oct_related_diamonds

(** val api_oct_set_interval : var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_set_interval =
  oct_set_interval

(** val api_oct_narrow_interval :
    var_id -> oct_val -> oct_state -> oct_state oct_result **)

let api_oct_narrow_interval =
  oct_narrow_interval

(** val api_oct_set_deps :
    var_id -> zone_id list -> oct_state -> oct_state **)

let api_oct_set_deps =
  oct_set_deps

(** val api_oct_add_diamond :
    bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result **)

let api_oct_add_diamond =
  oct_add_diamond

(** val api_oct_add :
    bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
    oct_result **)

let api_oct_add =
  oct_add

(** val api_oct_is_included : oct_state -> oct_state -> bool **)

let api_oct_is_included =
  oct_is_included

(** val api_oct_join : bool -> oct_state -> oct_state -> oct_state **)

let api_oct_join =
  oct_join

(** val api_oct_narrow : oct_state -> oct_state -> oct_state oct_result **)

let api_oct_narrow =
  oct_narrow

(** val api_oct_widen :
    bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state **)

let api_oct_widen =
  oct_widen

(** val api_oct_forget_var : var_id -> oct_state -> oct_state **)

let api_oct_forget_var =
  oct_forget_var

(** val api_oct_kill_zone : zone_id -> oct_state -> oct_state **)

let api_oct_kill_zone =
  oct_kill_zone

(** val api_oct_kill_zones : zone_id list -> oct_state -> oct_state **)

let api_oct_kill_zones =
  oct_kill_zones

(** val api_oct_eval_add :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_eval_add =
  oct_eval_add

(** val api_oct_eval_sub :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_eval_sub =
  oct_eval_sub

(** val api_oct_eval_cmp :
    oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth **)

let api_oct_eval_cmp =
  oct_eval_cmp

(** val api_oct_infer_var_interval :
    var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_infer_var_interval =
  oct_infer_var_interval

(** val api_oct_assume_rel :
    bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
    oct_state -> oct_state oct_result **)

let api_oct_assume_rel =
  oct_assume_rel

(** val api_oct_assume_cmp :
    bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state
    oct_result **)

let api_oct_assume_cmp =
  oct_assume_cmp

(** val api_oct_reduce_from_intervals :
    var_id -> var_kind -> oct_state -> oct_state oct_result **)

let api_oct_reduce_from_intervals =
  oct_reduce_from_intervals

(** val api_oct_assign_const : var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_const =
  oct_assign_const

(** val api_oct_assign_copy_offset :
    bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
    oct_result **)

let api_oct_assign_copy_offset =
  oct_assign_copy_offset

(** val api_oct_assign_self_shift :
    var_id -> bool -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_self_shift =
  oct_assign_self_shift

(** val api_oct_assign_unknown : var_id -> oct_state -> oct_state **)

let api_oct_assign_unknown =
  oct_assign_unknown

(** val api_oct_assign_int_checked :
    bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
    -> oct_state -> oct_state oct_result **)

let api_oct_assign_int_checked =
  oct_assign_int_checked

(** val api_ov_scale_int : Zarith_shim.z -> oct_val -> oct_val **)

let api_ov_scale_int =
  ov_scale_int

(** val api_omz_bottom : oct_mzone **)

let api_omz_bottom =
  omz_bottom

(** val api_omz_top : oct_mzone **)

let api_omz_top =
  omz_top

(** val api_omz_join : oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_join =
  omz_join

(** val api_omz_narrow : oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_narrow =
  omz_narrow

(** val api_omz_intersects : oct_mzone -> oct_mzone -> bool **)

let api_omz_intersects =
  omz_intersects

(** val api_omz_is_included : oct_mzone -> oct_mzone -> bool **)

let api_omz_is_included =
  omz_is_included

(** val api_oct_ext_top : oct_ext_state **)

let api_oct_ext_top =
  oct_ext_top

(** val api_oct_ext_empty : oct_ext_state **)

let api_oct_ext_empty =
  oct_ext_empty

(** val api_oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool **)

let api_oct_ext_is_included =
  oct_ext_is_included

(** val api_oct_ext_join :
    bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_join =
  oct_ext_join

(** val api_oct_ext_widen :
    bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let api_oct_ext_widen =
  oct_ext_widen

(** val api_oct_ext_narrow :
    oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let api_oct_ext_narrow =
  oct_ext_narrow

(** val api_oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_remove_var =
  oct_ext_remove_var

(** val api_oct_ext_register_var :
    oct_vdep -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_register_var =
  oct_ext_register_var

(** val api_oct_ext_set_interval :
    bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_set_interval =
  oct_ext_set_interval

(** val api_oct_ext_add_rel :
    bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
    operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result **)

let api_oct_ext_add_rel =
  oct_ext_add_rel

(** val api_oct_ext_kill_mzone :
    oct_mzone -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_kill_mzone =
  oct_ext_kill_mzone

(** val api_oct_ext_kill_varinfos :
    zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_kill_varinfos =
  oct_ext_kill_varinfos

(** val api_oct_rewrite_exp : oct_cexp -> oct_lin list **)

let api_oct_rewrite_exp =
  oct_rewrite_exp

(** val api_oct_rewrite_binop :
    operation -> oct_cexp -> oct_cexp -> oct_rewritten list **)

let api_oct_rewrite_binop =
  oct_rewrite_binop

(** val api_oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list **)

let api_oct_make_octagons =
  oct_make_octagons

(** val api_oct_eval_cexp :
    oct_state -> oct_cexp -> oct_val oct_result option **)

let api_oct_eval_cexp =
  oct_eval_cexp

(** val api_oct_assign_cexp :
    bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
    oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
    oct_result **)

let api_oct_assign_cexp =
  oct_assign_cexp

(** val api_oct_finalize_recursive :
    bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let api_oct_finalize_recursive =
  oct_finalize_recursive

(** val api_oct_hc_default : oct_hc_hooks **)

let api_oct_hc_default =
  oct_hc_default

(** val api_mk_oct_hc_hooks :
    (oct_row -> oct_row) -> (oct_row -> oct_row -> bool) -> (diamond ->
    diamond -> bool) -> (oct_map -> oct_map) -> (oct_map -> oct_map -> bool)
    -> (itv_map -> itv_map) -> (itv_map -> itv_map -> bool) -> (oct_val ->
    oct_val -> bool) -> (pset -> pset) -> (pset -> pset -> bool) -> (pset
    ptree -> pset ptree) -> (pset ptree -> pset ptree -> bool) -> (omz_map ->
    omz_map) -> (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges ->
    bool) -> (vdep_map -> vdep_map) -> (vdep_map -> vdep_map -> bool) ->
    (oct_vdep -> oct_vdep -> bool) -> oct_hc_hooks **)

let api_mk_oct_hc_hooks intern_row fast_eq_row val_eq_diam intern_oct fast_eq_oct intern_itv fast_eq_itv val_eq_ov intern_pset fast_eq_pset intern_pmap fast_eq_pmap intern_omz fast_eq_omz val_eq_br intern_vdep fast_eq_vdep val_eq_vdep =
  { hc_intern_row = intern_row; hc_fast_eq_row = fast_eq_row; hc_val_eq_diam =
    val_eq_diam; hc_intern_oct = intern_oct; hc_fast_eq_oct = fast_eq_oct;
    hc_intern_itv = intern_itv; hc_fast_eq_itv = fast_eq_itv; hc_val_eq_ov =
    val_eq_ov; hc_intern_pset = intern_pset; hc_fast_eq_pset = fast_eq_pset;
    hc_intern_pmap = intern_pmap; hc_fast_eq_pmap = fast_eq_pmap;
    hc_intern_omz = intern_omz; hc_fast_eq_omz = fast_eq_omz; hc_val_eq_br =
    val_eq_br; hc_intern_vdep = intern_vdep; hc_fast_eq_vdep = fast_eq_vdep;
    hc_val_eq_vdep = val_eq_vdep }

(** val api_ov_eqb : oct_val -> oct_val -> bool **)

let api_ov_eqb =
  ov_eqb

(** val api_diamond_eqb : diamond -> diamond -> bool **)

let api_diamond_eqb =
  diamond_eqb

(** val api_bit_ranges_eqb : bit_ranges -> bit_ranges -> bool **)

let api_bit_ranges_eqb =
  bit_ranges_eqb

(** val api_omz_eqb_fast :
    (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
    oct_mzone -> oct_mzone -> bool **)

let api_omz_eqb_fast =
  omz_eqb_fast

(** val api_vdep_eqb_fast :
    (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
    oct_vdep -> oct_vdep -> bool **)

let api_vdep_eqb_fast =
  vdep_eqb_fast

(** val api_oct_entries : oct_state -> oct_entry list **)

let api_oct_entries =
  oct_entries

(** val api_itv_entries : oct_state -> itv_entry list **)

let api_itv_entries =
  itv_entries

(** val api_ps_empty : pset **)

let api_ps_empty =
  ps_empty

(** val api_ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let api_ps_add_hc =
  ps_add_hc

(** val api_ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset **)

let api_ps_of_list_hc =
  ps_of_list_hc

(** val api_ps_elements : pset -> Zarith_shim.z list **)

let api_ps_elements =
  ps_elements

(** val api_omz_of_list_hc :
    oct_hc_hooks -> (zone_id * bit_ranges) list -> oct_mzone **)

let api_omz_of_list_hc =
  omz_of_list_hc

(** val api_omz_of_list : (zone_id * bit_ranges) list -> oct_mzone **)

let api_omz_of_list =
  omz_of_list

(** val api_omz_join_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_join_hc =
  omz_join_hc

(** val api_omz_narrow_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_narrow_hc =
  omz_narrow_hc

(** val api_omz_intersects_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> bool **)

let api_omz_intersects_hc =
  omz_intersects_hc

(** val api_omz_is_included_hc :
    oct_hc_hooks -> oct_mzone -> oct_mzone -> bool **)

let api_omz_is_included_hc =
  omz_is_included_hc

(** val api_oct_set_interval_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_set_interval_hc =
  oct_set_interval_hc

(** val api_oct_narrow_interval_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state oct_result **)

let api_oct_narrow_interval_hc =
  oct_narrow_interval_hc

(** val api_oct_set_deps_hc :
    oct_hc_hooks -> var_id -> zone_id list -> oct_state -> oct_state **)

let api_oct_set_deps_hc =
  oct_set_deps_hc

(** val api_oct_add_diamond_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> diamond -> oct_state ->
    oct_state oct_result **)

let api_oct_add_diamond_hc =
  oct_add_diamond_hc

(** val api_oct_add_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_val ->
    oct_state -> oct_state oct_result **)

let api_oct_add_hc =
  oct_add_hc

(** val api_oct_is_included_hc :
    oct_hc_hooks -> oct_state -> oct_state -> bool **)

let api_oct_is_included_hc =
  oct_is_included_hc

(** val api_oct_join_hc :
    oct_hc_hooks -> bool -> oct_state -> oct_state -> oct_state **)

let api_oct_join_hc =
  oct_join_hc

(** val api_oct_narrow_hc :
    oct_hc_hooks -> oct_state -> oct_state -> oct_state oct_result **)

let api_oct_narrow_hc =
  oct_narrow_hc

(** val api_oct_widen_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_state -> oct_state ->
    oct_state **)

let api_oct_widen_hc =
  oct_widen_hc

(** val api_oct_forget_var_hc :
    oct_hc_hooks -> var_id -> oct_state -> oct_state **)

let api_oct_forget_var_hc =
  oct_forget_var_hc

(** val api_oct_kill_zone_hc :
    oct_hc_hooks -> zone_id -> oct_state -> oct_state **)

let api_oct_kill_zone_hc =
  oct_kill_zone_hc

(** val api_oct_kill_zones_hc :
    oct_hc_hooks -> zone_id list -> oct_state -> oct_state **)

let api_oct_kill_zones_hc =
  oct_kill_zones_hc

(** val api_oct_assume_rel_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_rel_op ->
    Zarith_shim.z -> oct_state -> oct_state oct_result **)

let api_oct_assume_rel_hc =
  oct_assume_rel_hc

(** val api_oct_assume_cmp_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> oct_rel_op -> oct_state ->
    oct_state oct_result **)

let api_oct_assume_cmp_hc =
  oct_assume_cmp_hc

(** val api_oct_reduce_from_intervals_hc :
    oct_hc_hooks -> var_id -> var_kind -> oct_state -> oct_state oct_result **)

let api_oct_reduce_from_intervals_hc =
  oct_reduce_from_intervals_hc

(** val api_oct_assign_const_hc :
    oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_const_hc =
  oct_assign_const_hc

(** val api_oct_assign_copy_offset_hc :
    oct_hc_hooks -> bool -> var_id -> var_id -> bool -> oct_val -> oct_state
    -> oct_state oct_result **)

let api_oct_assign_copy_offset_hc =
  oct_assign_copy_offset_hc

(** val api_oct_assign_self_shift_hc :
    oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_self_shift_hc =
  oct_assign_self_shift_hc

(** val api_oct_assign_unknown_hc :
    oct_hc_hooks -> var_id -> oct_state -> oct_state **)

let api_oct_assign_unknown_hc =
  oct_assign_unknown_hc

(** val api_oct_assign_int_checked_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool
    -> Zarith_shim.z -> oct_state -> oct_state oct_result **)

let api_oct_assign_int_checked_hc =
  oct_assign_int_checked_hc

(** val api_oct_ext_is_included_hc :
    oct_hc_hooks -> oct_ext_state -> oct_ext_state -> bool **)

let api_oct_ext_is_included_hc =
  oct_ext_is_included_hc

(** val api_oct_ext_join_hc :
    oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_join_hc =
  oct_ext_join_hc

(** val api_oct_ext_widen_hc :
    oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_ext_state ->
    oct_ext_state -> oct_ext_state **)

let api_oct_ext_widen_hc =
  oct_ext_widen_hc

(** val api_oct_ext_narrow_hc :
    oct_hc_hooks -> oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let api_oct_ext_narrow_hc =
  oct_ext_narrow_hc

(** val api_oct_ext_remove_var_hc :
    oct_hc_hooks -> var_id -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_remove_var_hc =
  oct_ext_remove_var_hc

(** val api_oct_ext_register_var_hc :
    oct_hc_hooks -> oct_vdep -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_register_var_hc =
  oct_ext_register_var_hc

(** val api_oct_ext_set_interval_hc :
    oct_hc_hooks -> bool -> oct_vdep -> oct_val -> oct_ext_state ->
    oct_ext_state **)

let api_oct_ext_set_interval_hc =
  oct_ext_set_interval_hc

(** val api_oct_ext_add_rel_hc :
    oct_hc_hooks -> bool -> bool -> oct_vdep option -> oct_vdep option ->
    var_id -> var_id -> operation -> oct_val -> oct_ext_state -> oct_ext_state
    oct_result **)

let api_oct_ext_add_rel_hc =
  oct_ext_add_rel_hc

(** val api_oct_ext_kill_mzone_hc :
    oct_hc_hooks -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_kill_mzone_hc =
  oct_ext_kill_mzone_hc

(** val api_oct_ext_kill_varinfos_hc :
    oct_hc_hooks -> zone_id list -> oct_mzone -> oct_ext_state ->
    oct_ext_state **)

let api_oct_ext_kill_varinfos_hc =
  oct_ext_kill_varinfos_hc

(** val api_oct_assign_cexp_hc :
    oct_hc_hooks -> bool -> bool -> var_id -> oct_mzone -> oct_mzone ->
    oct_val option -> oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state
    -> oct_ext_state oct_result **)

let api_oct_assign_cexp_hc =
  oct_assign_cexp_hc

(** val api_oct_finalize_recursive_hc :
    oct_hc_hooks -> bool -> (oct_mzone * oct_mzone) list -> oct_ext_state ->
    oct_ext_state -> oct_ext_state **)

let api_oct_finalize_recursive_hc =
  oct_finalize_recursive_hc

(** val api_oct_ext_relate_bases_hc :
    oct_hc_hooks -> pset -> oct_ext_state -> pset option **)

let api_oct_ext_relate_bases_hc =
  oct_ext_relate_bases_hc

(** val api_oct_ext_filter_bases_hc :
    oct_hc_hooks -> pset -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_filter_bases_hc =
  oct_ext_filter_bases_hc

(** val api_oct_ext_reuse_hc :
    oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state ->
    oct_ext_state * bool **)

let api_oct_ext_reuse_hc =
  oct_ext_reuse_hc

(** val api_vdeps_list_find : var_id -> oct_vdep list -> oct_vdep option **)

let api_vdeps_list_find =
  vdeps_list_find
