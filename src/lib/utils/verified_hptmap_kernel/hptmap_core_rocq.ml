
module Pos =
 struct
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

(** val pt_is_empty : 'a1 ptree -> bool **)

let pt_is_empty = function
| Empty -> true
| _ -> false

(** val pt_singleton_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree **)

let pt_singleton_hc intern k v =
  intern (Leaf (k, v))

(** val pt_is_singleton : 'a1 ptree -> (Zarith_shim.z * 'a1) option **)

let pt_is_singleton = function
| Leaf (k, v) -> Some (k, v)
| _ -> None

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

(** val pt_may_hold : 'a1 ptree -> 'a1 ptree -> Zarith_shim.z -> bool **)

let pt_may_hold tr c q =
  match tr with
  | Branch (p, b, _, _) ->
    (&&)
      (match c with
       | Branch (_, bc, _, _) -> Zarith_shim.z_ltb bc b
       | _ -> true)
      (match_prefix q p b)
  | _ -> false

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

(** val pt_mapi_hc :
    ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
    'a2 ptree **)

let rec pt_mapi_hc intern f = function
| Empty -> Empty
| Leaf (k, v) -> intern (Leaf (k, (f k v)))
| Branch (p, b, l, r) ->
  intern (Branch (p, b, (pt_mapi_hc intern f l), (pt_mapi_hc intern f r)))

(** val pt_mapi : (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree **)

let pt_mapi f t =
  pt_mapi_hc (fun x -> x) f t

(** val pt_map_hc :
    ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree **)

let pt_map_hc intern f t =
  pt_mapi_hc intern (fun _ -> f) t

(** val pt_map : ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree **)

let pt_map f t =
  pt_map_hc (fun x -> x) f t

(** val pt_fold :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2 **)

let rec pt_fold f t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> f k v acc
  | Branch (_, _, l, r) -> pt_fold f r (pt_fold f l acc)

(** val pt_cardinal : 'a1 ptree -> int **)

let rec pt_cardinal = function
| Empty -> 0
| Leaf (_, _) -> Stdlib.succ 0
| Branch (_, _, l, r) -> (+) (pt_cardinal l) (pt_cardinal r)

(** val pt_min_binding : 'a1 ptree -> (Zarith_shim.z * 'a1) option **)

let rec pt_min_binding = function
| Empty -> None
| Leaf (k, v) -> Some (k, v)
| Branch (_, _, l, _) -> pt_min_binding l

(** val pt_to_list_acc :
    'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list **)

let rec pt_to_list_acc t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> (k, v) :: acc
  | Branch (_, _, l, r) -> pt_to_list_acc l (pt_to_list_acc r acc)

(** val pt_of_list_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z * 'a1) list -> 'a1 ptree **)

let rec pt_of_list_hc intern = function
| [] -> Empty
| p :: rest ->
  let (k, v) = p in pt_add_hc intern k v (pt_of_list_hc intern rest)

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

(** val pt_join_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1
    ptree -> 'a1 ptree **)

let pt_join_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun k v1 v2 -> Some
    (if val_fast_eq v1 v2 then v1 else decide k v1 v2)) t1 t2

(** val pt_generic_join_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> bool ->
    (Zarith_shim.z -> 'a1 option -> 'a1 option -> 'a1 option) -> 'a1 ptree ->
    'a1 ptree -> 'a1 ptree **)

let pt_generic_join_hc intern fast_eq idempotent decide t1 t2 =
  pt_merge_hc intern fast_eq idempotent (fun k v1 v2 ->
    decide k (Some v1) (Some v2)) (HEA_Traversing (fun k v1 ->
    decide k (Some v1) None)) (HEA_Traversing (fun k v2 ->
    decide k None (Some v2))) t1 t2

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

(** val pt_partition_with_shape_hc :
    ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree * 'a2
    ptree **)

let pt_partition_with_shape_hc intern shape t =
  ((pt_inter_with_shape_hc intern shape t),
    (pt_diff_with_shape_hc intern shape t))

(** val pt_add_with_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
    Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree **)

let pt_add_with_hc intern combine k v t =
  pt_replace_hc intern (fun cur ->
    match cur with
    | Some v0 -> Some (combine k v0 v)
    | None -> Some v) k t

(** val pt_replace_key_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
    Zarith_shim.z ptree -> 'a1 ptree -> 'a1 ptree **)

let pt_replace_key_hc intern decide shape t =
  pt_fold (fun k v acc ->
    let k' = match pt_find k shape with
             | Some nk -> nk
             | None -> k in
    pt_add_with_hc intern decide k' v acc) t Empty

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

(** val pt_compare :
    ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> int) -> 'a1 ptree ->
    'a1 ptree -> int **)

let rec pt_compare fast_eq val_cmp t1 t2 =
  if fast_eq t1 t2
  then 0
  else (match t1 with
        | Empty -> (match t2 with
                    | Empty -> 0
                    | _ -> (-1))
        | Leaf (k1, v1) ->
          (match t2 with
           | Empty -> 1
           | Leaf (k2, v2) ->
             ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                (fun _ -> val_cmp v1 v2)
                (fun _ -> (-1))
                (fun _ -> 1)
                (Zarith_shim.z_compare k1 k2))
           | Branch (_, _, _, _) -> (-1))
        | Branch (p1, b1, l1, r1) ->
          (match t2 with
           | Branch (p2, b2, l2, r2) ->
             ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                (fun _ ->
                (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                  (fun _ ->
                  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                    (fun _ -> pt_compare fast_eq val_cmp r1 r2)
                    (fun _ -> (-1))
                    (fun _ -> 1)
                    (pt_compare fast_eq val_cmp l1 l2))
                  (fun _ -> (-1))
                  (fun _ -> 1)
                  (Zarith_shim.z_compare b1 b2))
                (fun _ -> (-1))
                (fun _ -> 1)
                (Zarith_shim.z_compare p1 p2))
           | _ -> 1))

type pt_prefix =
| Prefix_Empty
| Prefix_Leaf of Zarith_shim.z
| Prefix_Branch of Zarith_shim.z * Zarith_shim.z

(** val pt_comp_prefixes : 'a1 ptree -> 'a1 ptree -> pt_prefix **)

let pt_comp_prefixes t1 t2 =
  match t1 with
  | Empty -> Prefix_Empty
  | Leaf (k1, _) ->
    (match t2 with
     | Empty -> Prefix_Empty
     | Leaf (k2, _) ->
       if Zarith_shim.z_eqb k1 k2 then Prefix_Leaf k1 else Prefix_Empty
     | Branch (p2, b2, _, _) ->
       if match_prefix (encode_key k1) p2 b2
       then Prefix_Leaf k1
       else Prefix_Empty)
  | Branch (p1, b1, _, _) ->
    (match t2 with
     | Empty -> Prefix_Empty
     | Leaf (k2, _) ->
       if match_prefix (encode_key k2) p1 b1
       then Prefix_Leaf k2
       else Prefix_Empty
     | Branch (p2, b2, _, _) ->
       if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
       then Prefix_Branch (p1, b1)
       else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
            then Prefix_Branch (p2, b2)
            else if (&&) (Zarith_shim.z_ltb b1 b2) (match_prefix p1 p2 b2)
                 then Prefix_Branch (p1, b1)
                 else Prefix_Empty)

(** val pt_prefix_match : Zarith_shim.z -> pt_prefix -> bool **)

let pt_prefix_match k = function
| Prefix_Empty -> false
| Prefix_Leaf k0 -> Zarith_shim.z_eqb k k0
| Prefix_Branch (p, b) -> match_prefix (encode_key k) p b

(** val pt_find_prefix_leaf :
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree option **)

let rec pt_find_prefix_leaf k0 u0 t = match t with
| Empty -> None
| Leaf (k, _) -> if Zarith_shim.z_eqb k k0 then Some t else None
| Branch (p1, b1, l, r) ->
  if match_prefix u0 p1 b1
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u0 b1
       then pt_find_prefix_leaf k0 u0 r
       else pt_find_prefix_leaf k0 u0 l
  else None

(** val pt_find_prefix_branch :
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree option **)

let rec pt_find_prefix_branch p b t = match t with
| Branch (p1, b1, l, r) ->
  if (&&) (Zarith_shim.z_eqb b1 b) (Zarith_shim.z_eqb p1 p)
  then Some t
  else if Zarith_shim.z_gtb b b1
       then None
       else if match_prefix p p1 b1
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      p b1
                 then pt_find_prefix_branch p b r
                 else pt_find_prefix_branch p b l
            else None
| _ -> None

(** val pt_find_prefix : pt_prefix -> 'a1 ptree -> 'a1 ptree option **)

let pt_find_prefix pref t =
  match pref with
  | Prefix_Empty -> None
  | Prefix_Leaf k0 -> pt_find_prefix_leaf k0 (encode_key k0) t
  | Prefix_Branch (p, b) -> pt_find_prefix_branch p b t

(** val pt_prefix_branch_to_list_acc :
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> (Zarith_shim.z * 'a1) list
    -> (Zarith_shim.z * 'a1) list **)

let rec pt_prefix_branch_to_list_acc p b t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) ->
    if match_prefix (encode_key k) p b then (k, v) :: acc else acc
  | Branch (p1, b1, l, r) ->
    if Zarith_shim.z_leb b1 b
    then if match_prefix p1 p b then pt_to_list_acc t acc else acc
    else if match_prefix p p1 b1
         then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                   p b1
              then pt_prefix_branch_to_list_acc p b r acc
              else pt_prefix_branch_to_list_acc p b l acc
         else acc

(** val pt_prefix_to_list :
    pt_prefix -> 'a1 ptree -> (Zarith_shim.z * 'a1) list **)

let pt_prefix_to_list pref t =
  match pref with
  | Prefix_Empty -> []
  | Prefix_Leaf k0 ->
    (match pt_find k0 t with
     | Some v -> (k0, v) :: []
     | None -> [])
  | Prefix_Branch (p, b) -> pt_prefix_branch_to_list_acc p b t []
