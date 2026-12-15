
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
  (** val odd : Zarith_shim.z -> bool **)

  let odd z0 =
    Zarith_shim.z_case
      (fun _ -> false)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      z0

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_case
      (fun _ -> odd a)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun a0 -> Coq_Pos.testbit a0 p)
        (fun a0 -> negb (Coq_N.testbit (Coq_Pos.pred_N a0) p))
        a)
      (fun _ -> false)
      n0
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
  if Z.testbit u b then pt_find_aux k u r else pt_find_aux k u l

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

(** val pt_singleton_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree **)

let pt_singleton_hc intern k v =
  intern (Leaf (k, v))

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
  if Z.testbit p1 b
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
  then if Z.testbit u b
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
  then if Z.testbit u b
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

(** val pt_map_hc :
    ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree **)

let pt_map_hc intern f t =
  pt_mapi_hc intern (fun _ -> f) t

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
            then if Z.testbit u1 b2
                 then mk_branch_hc intern p2 b2 (on_right l2) (go2 r2)
                 else mk_branch_hc intern p2 b2 (go2 l2) (on_right r2)
            else join_opt_hc intern u1 (on_left t1) p2 (on_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> on_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if Z.testbit u2 b1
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
                 then if Z.testbit p2 b1
                      then mk_branch_hc intern p1 b1 (on_left l1)
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both r1 t2)
                      else mk_branch_hc intern p1 b1
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both l1 t2)
                             (on_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if Z.testbit p1 b2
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
            then if Z.testbit u1 b2
                 then combine_mode mode (decide_right l2) (go2 r2)
                 else combine_mode mode (go2 l2) (decide_right r2)
            else combine_mode mode (decide_left t1) (decide_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if Z.testbit u2 b1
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
                 then if Z.testbit p2 b1
                      then combine_mode mode (decide_left l1)
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right r1 t2)
                      else combine_mode mode
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right l1 t2)
                             (decide_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if Z.testbit p1 b2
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

(** val ps_union_hc :
    (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset **)

let ps_union_hc intern fast_eq s1 s2 =
  pt_join_hc intern fast_eq (fun _ _ -> true) (fun _ _ _ -> ()) s1 s2

(** val ps_inter_hc :
    (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset **)

let ps_inter_hc intern fast_eq s1 s2 =
  pt_inter_hc intern fast_eq (fun _ _ -> true) (fun _ _ _ -> Some ()) s1 s2

(** val ps_subset : (pset -> pset -> bool) -> pset -> pset -> bool **)

let ps_subset fast_eq s1 s2 =
  pt_is_included fast_eq (fun _ _ -> true) (fun _ _ -> true) s1 s2

(** val ps_filter_hc :
    (pset -> pset) -> (Zarith_shim.z -> bool) -> pset -> pset **)

let ps_filter_hc intern pred s =
  pt_filter_hc intern (fun k _ -> pred k) s

(** val ps_elements : pset -> Zarith_shim.z list **)

let ps_elements s =
  map fst (pt_to_list s)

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

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val insert_itv :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec insert_itv lo hi = function
| [] -> (lo, hi) :: []
| p :: tl ->
  let (a, b) = p in
  if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
  then (lo, hi) :: ((a, b) :: tl)
  else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
       then (a, b) :: (insert_itv lo hi tl)
       else insert_itv (Zarith_shim.z_min lo a) (Zarith_shim.z_max hi b) tl

(** val itv_of_list :
    (Zarith_shim.z * Zarith_shim.z) list -> int_intervals **)

let itv_of_list l = match l with
| [] -> IItvBot
| _ :: _ -> IItvList l

(** val itv_contained_in_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let itv_contained_in_list lo hi l =
  existsb (fun pat ->
    let (a, b) = pat in (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b))
    l

(** val itv_list_included :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_included l1 l2 =
  forallb (fun pat -> let (lo, hi) = pat in itv_contained_in_list lo hi l2) l1

(** val itv_is_included : int_intervals -> int_intervals -> bool **)

let itv_is_included s1 s2 =
  match s1 with
  | IItvBot -> true
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_included l1 l2)

(** val itv_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_intersects l1 l2 =
  existsb (fun pat ->
    let (a1, b1) = pat in
    existsb (fun pat0 ->
      let (a2, b2) = pat0 in
      (&&) (Zarith_shim.z_leb a1 b2) (Zarith_shim.z_leb a2 b1)) l2)
    l1

(** val itv_intersects : int_intervals -> int_intervals -> bool **)

let itv_intersects s1 s2 =
  match s1 with
  | IItvBot -> false
  | IItvTop -> (match s2 with
                | IItvBot -> false
                | _ -> true)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_intersects l1 l2)

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

(** val itv_join : int_intervals -> int_intervals -> int_intervals **)

let itv_join s1 s2 =
  match s1 with
  | IItvBot -> s2
  | IItvTop -> (match s2 with
                | IItvBot -> s1
                | _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvTop
     | IItvList l2 -> IItvList (itv_list_union l1 l2))

(** val intersect_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec intersect_one lo hi = function
| [] -> []
| p :: tl ->
  let (a, b) = p in
  let l' = Zarith_shim.z_max lo a in
  let r' = Zarith_shim.z_min hi b in
  if Zarith_shim.z_leb l' r'
  then insert_itv l' r' (intersect_one lo hi tl)
  else intersect_one lo hi tl

(** val itv_list_inter :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_inter l1 l2 =
  match l1 with
  | [] -> []
  | p :: tl ->
    let (lo, hi) = p in
    itv_list_union (intersect_one lo hi l2) (itv_list_inter tl l2)

(** val itv_narrow : int_intervals -> int_intervals -> int_intervals **)

let itv_narrow s1 s2 =
  match s1 with
  | IItvBot -> IItvBot
  | IItvTop -> (match s2 with
                | IItvBot -> IItvBot
                | _ -> s2)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> IItvBot
     | IItvTop -> s1
     | IItvList l2 -> itv_of_list (itv_list_inter l1 l2))

(** val diff_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec diff_one a b = function
| [] -> []
| p :: tl ->
  let (lo, hi) = p in
  if (||) (Zarith_shim.z_ltb hi a) (Zarith_shim.z_ltb b lo)
  then (lo, hi) :: (diff_one a b tl)
  else let rest = diff_one a b tl in
       let with_right =
         if Zarith_shim.z_ltb b hi
         then ((Zarith_shim.z_add b Zarith_shim.z_one), hi) :: rest
         else rest
       in
       if Zarith_shim.z_ltb lo a
       then (lo, (Zarith_shim.z_sub a Zarith_shim.z_one)) :: with_right
       else with_right

(** val itv_list_diff :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_diff l1 = function
| [] -> l1
| p :: tl -> let (a, b) = p in itv_list_diff (diff_one a b l1) tl

(** val itv_diff : int_intervals -> int_intervals -> int_intervals **)

let itv_diff s1 s2 =
  match s1 with
  | IItvBot -> IItvBot
  | IItvTop ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvBot
     | IItvList _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvBot
     | IItvList l2 -> itv_of_list (itv_list_diff l1 l2))

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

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

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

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

(** val am_filter :
    (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let am_filter f m =
  am_filter_map (fun k v -> if f k v then Some v else None) m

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

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val ls_inter :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_inter l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> None) (fun _ _ -> None)
      (tag l1) (tag l2))

(** val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_add b l =
  map fst (am_add b () (tag l))

(** val ls_remove :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_remove b l =
  map fst (am_remove b (tag l))

(** val ls_filter :
    (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_filter f l =
  map fst (am_filter (fun k _ -> f k) (tag l))

(** val bs_union : base_set0 -> base_set0 -> base_set0 **)

let bs_union s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val bs_inter : base_set0 -> base_set0 -> base_set0 **)

let bs_inter s1 s2 =
  match s1 with
  | BSTop -> s2
  | BSFin l1 ->
    (match s2 with
     | BSTop -> s1
     | BSFin l2 -> BSFin (ls_inter l1 l2))

(** val bs_included : base_set0 -> base_set0 -> bool **)

let bs_included s1 s2 =
  match s1 with
  | BSTop -> (match s2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val bs_intersects : base_set0 -> base_set0 -> bool **)

let bs_intersects s1 s2 =
  match s1 with
  | BSTop -> true
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> existsb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val itv_nonbot : int_intervals -> int_intervals option **)

let itv_nonbot s =
  if itv_is_bottom s then None else Some s

(** val base_bits : model_env -> base_id0 -> int_intervals option **)

let base_bits env b =
  match (env b).bi_kind with
  | BKNull -> Some IItvTop
  | _ ->
    (match size_from_validity (env b).bi_validity with
     | Bottom -> Some IItvTop
     | Value sz ->
       if Zarith_shim.z_ltb Zarith_shim.z_zero sz
       then Some (IItvList ((Zarith_shim.z_zero,
              (Zarith_shim.z_sub sz Zarith_shim.z_one)) :: []))
       else None)

(** val zob :
    model_env -> base_id0 list -> (base_id0 * int_intervals) list **)

let rec zob env = function
| [] -> []
| b :: r ->
  if Zarith_shim.z_leb Zarith_shim.z_zero b
  then (match base_bits env b with
        | Some s -> am_add b s (zob env r)
        | None -> zob env r)
  else zob env r

(** val z_of_bases : model_env -> base_id0 list -> zone **)

let z_of_bases env l =
  ZMap (zob env l)

(** val itv_list_eqb :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec itv_list_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: r1 ->
    let (a1, b1) = p in
    (match l2 with
     | [] -> false
     | p0 :: r2 ->
       let (a2, b2) = p0 in
       (&&) ((&&) (Zarith_shim.z_eqb a1 a2) (Zarith_shim.z_eqb b1 b2))
         (itv_list_eqb r1 r2))

(** val itv_eqb : int_intervals -> int_intervals -> bool **)

let itv_eqb s1 s2 =
  match s1 with
  | IItvBot -> (match s2 with
                | IItvBot -> true
                | _ -> false)
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvList l2 -> itv_list_eqb l1 l2
     | _ -> false)

(** val ls_of_list : Zarith_shim.z list -> Zarith_shim.z list **)

let ls_of_list l =
  fold_left (fun acc b -> ls_add b acc) l []

(** val bs_of_ptree : 'a1 ptree -> base_set0 **)

let bs_of_ptree m =
  BSFin (ls_of_list (map fst (pt_to_list m)))

type tzone =
| TZTop of base_set0 * origin0
| TZMap of int_intervals ptree

(** val itv_memb : Zarith_shim.z -> int_intervals -> bool **)

let itv_memb p = function
| IItvBot -> false
| IItvTop -> true
| IItvList l ->
  existsb (fun r ->
    (&&) (Zarith_shim.z_leb (fst r) p) (Zarith_shim.z_leb p (snd r))) l

(** val tzone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool **)

let tzone_memb z0 b p =
  match z0 with
  | TZTop (bs, _) ->
    (match bs with
     | BSTop -> Zarith_shim.z_leb Zarith_shim.z_zero b
     | BSFin l -> existsb (Zarith_shim.z_eqb b) l)
  | TZMap m -> (match pt_find b m with
                | Some s -> itv_memb p s
                | None -> false)

(** val zone_to_tzone_hc :
    (int_intervals ptree -> int_intervals ptree) -> zone -> tzone **)

let zone_to_tzone_hc intern = function
| ZTop (bs, o) -> TZTop (bs, o)
| ZMap m ->
  TZMap
    (fold_left (fun acc kv ->
      if itv_is_bottom (snd kv)
      then acc
      else pt_add_hc intern (fst kv) (snd kv) acc) m pt_empty)

(** val tz_bottom : tzone **)

let tz_bottom =
  TZMap pt_empty

(** val tz_top : tzone **)

let tz_top =
  TZTop (BSTop, Zarith_shim.z_zero)

(** val tz_is_bottom : tzone -> bool **)

let tz_is_bottom = function
| TZTop (_, _) -> false
| TZMap m -> (match m with
              | Empty -> true
              | _ -> false)

(** val tz_inject_hc :
    (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals
    -> tzone **)

let tz_inject_hc intern b s =
  if itv_is_bottom s then tz_bottom else TZMap (pt_singleton_hc intern b s)

(** val tz_inject : base_id0 -> int_intervals -> tzone **)

let tz_inject b s =
  tz_inject_hc (fun x -> x) b s

(** val tz_add_hc :
    (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals
    -> tzone -> tzone **)

let tz_add_hc intern b s z0 =
  if itv_is_bottom s
  then (match z0 with
        | TZTop (bs, o) ->
          (match bs with
           | BSTop -> z0
           | BSFin l -> TZTop ((BSFin (ls_remove b l)), o))
        | TZMap m -> TZMap (pt_remove_hc intern b m))
  else (match z0 with
        | TZTop (bs, o) ->
          (match bs with
           | BSTop -> z0
           | BSFin l -> TZTop ((BSFin (ls_add b l)), o))
        | TZMap m -> TZMap (pt_add_hc intern b s m))

(** val tz_find : base_id0 -> tzone -> int_intervals **)

let tz_find b = function
| TZTop (bs, _) ->
  (match bs with
   | BSTop ->
     if Zarith_shim.z_leb Zarith_shim.z_zero b then IItvTop else IItvBot
   | BSFin l -> if existsb (Zarith_shim.z_eqb b) l then IItvTop else IItvBot)
| TZMap m -> (match pt_find b m with
              | Some s -> s
              | None -> IItvBot)

(** val itv_join_op : int_intervals -> int_intervals -> int_intervals **)

let itv_join_op s1 s2 =
  if itv_eqb s1 s2 then s1 else itv_join s1 s2

(** val itv_narrow_op :
    int_intervals -> int_intervals -> int_intervals option **)

let itv_narrow_op s1 s2 =
  if itv_eqb s1 s2 then Some s1 else itv_nonbot (itv_narrow s1 s2)

(** val itv_diff_op :
    int_intervals -> int_intervals -> int_intervals option **)

let itv_diff_op s1 s2 =
  if itv_eqb s1 s2 then None else itv_nonbot (itv_diff s1 s2)

(** val itv_intersects_op : int_intervals -> int_intervals -> bool **)

let itv_intersects_op s1 s2 =
  if itv_eqb s1 s2 then true else itv_intersects s1 s2

(** val tz_join_hc :
    (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
    int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool)
    -> tzone -> tzone -> tzone **)

let tz_join_hc intern feq veq z1 z2 =
  match z1 with
  | TZTop (bs, o) ->
    (match z2 with
     | TZTop (bs2, _) -> TZTop ((bs_union bs bs2), o)
     | TZMap m -> TZTop ((bs_union bs (bs_of_ptree m)), o))
  | TZMap m1 ->
    (match z2 with
     | TZTop (bs, o) -> TZTop ((bs_union bs (bs_of_ptree m1)), o)
     | TZMap m2 ->
       TZMap (pt_join_hc intern feq veq (fun _ -> itv_join_op) m1 m2))

(** val tz_join : tzone -> tzone -> tzone **)

let tz_join z1 z2 =
  tz_join_hc (fun x -> x) (fun _ _ -> false) (fun _ _ -> false) z1 z2

(** val tz_narrow_hc :
    (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
    int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool)
    -> tzone -> tzone -> tzone **)

let tz_narrow_hc intern feq veq z1 z2 =
  match z1 with
  | TZTop (bs, o1) ->
    (match z2 with
     | TZTop (bs2, _) -> TZTop ((bs_inter bs bs2), o1)
     | TZMap m ->
       (match bs with
        | BSTop -> TZMap m
        | BSFin l ->
          TZMap
            (pt_filter_hc intern (fun b _ -> existsb (Zarith_shim.z_eqb b) l)
              m)))
  | TZMap m1 ->
    (match z2 with
     | TZTop (bs, _) ->
       (match bs with
        | BSTop -> TZMap m1
        | BSFin l ->
          TZMap
            (pt_filter_hc intern (fun b _ -> existsb (Zarith_shim.z_eqb b) l)
              m1))
     | TZMap m2 ->
       TZMap (pt_inter_hc intern feq veq (fun _ -> itv_narrow_op) m1 m2))

(** val tz_diff_hc :
    (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
    int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool)
    -> tzone -> tzone -> tzone **)

let tz_diff_hc intern feq veq z1 z2 =
  match z1 with
  | TZTop (_, _) -> z1
  | TZMap m1 ->
    (match z2 with
     | TZTop (bs, _) ->
       (match bs with
        | BSTop -> tz_bottom
        | BSFin l ->
          TZMap
            (pt_filter_hc intern (fun b _ ->
              negb (existsb (Zarith_shim.z_eqb b) l)) m1))
     | TZMap m2 ->
       TZMap
         (pt_generic_merge_hc intern (fun a b ->
           if feq a b then Some Empty else None) (fun t -> t) (fun _ -> Empty)
           (fun _ s1 s2 -> if veq s1 s2 then None else itv_diff_op s1 s2) m1
           m2))

(** val tz_is_included_hc :
    (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
    int_intervals -> bool) -> tzone -> tzone -> bool **)

let tz_is_included_hc feq veq z1 z2 =
  match z1 with
  | TZTop (bs1, _) ->
    (match z2 with
     | TZTop (bs2, _) -> bs_included bs1 bs2
     | TZMap _ -> false)
  | TZMap m1 ->
    (match z2 with
     | TZTop (bs2, _) ->
       (match bs2 with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l)
            (pt_to_list m1))
     | TZMap m2 ->
       pt_is_included feq veq (fun s1 s2 ->
         (||) (itv_eqb s1 s2) (itv_is_included s1 s2)) m1 m2)

(** val tz_intersects_hc :
    (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
    int_intervals -> bool) -> tzone -> tzone -> bool **)

let tz_intersects_hc feq veq z1 z2 =
  match z1 with
  | TZTop (bs, _) ->
    (match z2 with
     | TZTop (bs2, _) -> bs_intersects bs bs2
     | TZMap m ->
       (match bs with
        | BSTop -> negb (pt_is_empty m)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l)
            (pt_to_list m)))
  | TZMap m1 ->
    (match z2 with
     | TZTop (bs, _) ->
       (match bs with
        | BSTop -> negb (pt_is_empty m1)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l)
            (pt_to_list m1))
     | TZMap m2 ->
       pt_binary_predicate Pred_Existential (fun a b ->
         if feq a b
         then if pt_is_empty a then FD_False else FD_True
         else FD_Unknown) (fun _ s1 s2 ->
         if veq s1 s2 then true else itv_intersects_op s1 s2) (fun _ -> false)
         (fun _ -> false) m1 m2)

(** val tz_intersects : tzone -> tzone -> bool **)

let tz_intersects z1 z2 =
  tz_intersects_hc (fun _ _ -> false) (fun _ _ -> false) z1 z2

(** val tz_filter_base_hc :
    (int_intervals ptree -> int_intervals ptree) -> (base_id0 -> bool) ->
    tzone -> tzone **)

let tz_filter_base_hc intern fb z0 = match z0 with
| TZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> TZTop ((BSFin (ls_filter fb l)), o))
| TZMap m -> TZMap (pt_filter_hc intern (fun b _ -> fb b) m)

(** val tz_filter_base : (base_id0 -> bool) -> tzone -> tzone **)

let tz_filter_base fb z0 =
  tz_filter_base_hc (fun x -> x) fb z0

(** val tz_filter_pset_hc :
    (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone **)

let tz_filter_pset_hc intern ps z0 = match z0 with
| TZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> TZTop ((BSFin (ls_filter (fun b -> ps_mem b ps) l)), o))
| TZMap m -> TZMap (pt_inter_with_shape_hc intern ps m)

(** val tz_remove_pset_hc :
    (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone **)

let tz_remove_pset_hc intern ps z0 = match z0 with
| TZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> TZTop ((BSFin (ls_filter (fun b -> negb (ps_mem b ps)) l)), o))
| TZMap m -> TZMap (pt_diff_with_shape_hc intern ps m)

(** val tz_of_bases_hc :
    (int_intervals ptree -> int_intervals ptree) -> model_env -> base_id0 list
    -> tzone **)

let tz_of_bases_hc intern env bases =
  zone_to_tzone_hc intern (z_of_bases env bases)

type stmt_id = Zarith_shim.z

type taint_ns = Zarith_shim.z

(** val ns_private : taint_ns **)

let ns_private =
  Zarith_shim.z_one

type stmt_set = pset

(** val ss_empty : stmt_set **)

let ss_empty =
  ps_empty

(** val ss_is_empty : stmt_set -> bool **)

let ss_is_empty =
  ps_is_empty

(** val ss_elements : stmt_set -> stmt_id list **)

let ss_elements =
  ps_elements

(** val ss_add_hc :
    (stmt_set -> stmt_set) -> stmt_id -> stmt_set -> stmt_set **)

let ss_add_hc =
  ps_add_hc

(** val ss_union_hc :
    (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
    stmt_set -> stmt_set **)

let ss_union_hc =
  ps_union_hc

(** val ss_inter_hc :
    (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
    stmt_set -> stmt_set **)

let ss_inter_hc =
  ps_inter_hc

(** val ss_filter_hc :
    (stmt_set -> stmt_set) -> (stmt_id -> bool) -> stmt_set -> stmt_set **)

let ss_filter_hc =
  ps_filter_hc

(** val ss_included_hc :
    (stmt_set -> stmt_set -> bool) -> stmt_set -> stmt_set -> bool **)

let ss_included_hc =
  ps_subset

type single_taint_state = { ts_data : tzone; ts_control : tzone;
                            ts_assumes : stmt_set; ts_tainted_call : 
                            bool }

(** val ts_is_in_tainted_scope : single_taint_state -> bool **)

let ts_is_in_tainted_scope st =
  (||) st.ts_tainted_call (negb (ss_is_empty st.ts_assumes))

type multi_taint_state =
| MTTop
| MTMap of single_taint_state ptree

type taint_hc_hooks = { thc_intern_tz : (int_intervals ptree -> int_intervals
                                        ptree);
                        thc_fast_eq_tz : (int_intervals ptree -> int_intervals
                                         ptree -> bool);
                        thc_val_eq_itv : (int_intervals -> int_intervals ->
                                         bool);
                        thc_intern_ss : (stmt_set -> stmt_set);
                        thc_fast_eq_ss : (stmt_set -> stmt_set -> bool);
                        thc_intern_mt : (single_taint_state ptree ->
                                        single_taint_state ptree);
                        thc_fast_eq_mt : (single_taint_state ptree ->
                                         single_taint_state ptree -> bool);
                        thc_val_eq_ts : (single_taint_state ->
                                        single_taint_state -> bool) }

(** val ts_empty : single_taint_state **)

let ts_empty =
  { ts_data = tz_bottom; ts_control = tz_bottom; ts_assumes = ss_empty;
    ts_tainted_call = false }

(** val mt_find_or_empty :
    taint_ns -> single_taint_state ptree -> single_taint_state **)

let mt_find_or_empty ns m =
  match pt_find ns m with
  | Some st -> st
  | None -> ts_empty

(** val ts_top : single_taint_state **)

let ts_top =
  { ts_data = tz_top; ts_control = tz_top; ts_assumes = ss_empty;
    ts_tainted_call = true }

(** val ts_join_hc :
    taint_hc_hooks -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_join_hc h t1 t2 =
  if h.thc_val_eq_ts t1 t2
  then t1
  else { ts_data =
         (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
           t1.ts_data t2.ts_data);
         ts_control =
         (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
           t1.ts_control t2.ts_control);
         ts_assumes =
         (ss_union_hc h.thc_intern_ss h.thc_fast_eq_ss t1.ts_assumes
           t2.ts_assumes);
         ts_tainted_call = ((||) t1.ts_tainted_call t2.ts_tainted_call) }

(** val ts_narrow_hc :
    taint_hc_hooks -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_narrow_hc h t1 t2 =
  if h.thc_val_eq_ts t1 t2
  then t1
  else { ts_data =
         (tz_narrow_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
           t1.ts_data t2.ts_data);
         ts_control =
         (tz_narrow_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
           t1.ts_control t2.ts_control);
         ts_assumes =
         (ss_inter_hc h.thc_intern_ss h.thc_fast_eq_ss t1.ts_assumes
           t2.ts_assumes);
         ts_tainted_call = ((&&) t1.ts_tainted_call t2.ts_tainted_call) }

(** val ts_is_included_hc :
    taint_hc_hooks -> single_taint_state -> single_taint_state -> bool **)

let ts_is_included_hc h t1 t2 =
  if h.thc_val_eq_ts t1 t2
  then true
  else (&&)
         ((&&)
           (tz_is_included_hc h.thc_fast_eq_tz h.thc_val_eq_itv t1.ts_data
             t2.ts_data)
           (tz_is_included_hc h.thc_fast_eq_tz h.thc_val_eq_itv t1.ts_control
             t2.ts_control))
         ((||) t2.ts_tainted_call
           ((&&) (negb t1.ts_tainted_call)
             (ss_included_hc h.thc_fast_eq_ss t1.ts_assumes t2.ts_assumes)))

(** val ts_intersects_hc :
    taint_hc_hooks -> single_taint_state -> tzone -> bool **)

let ts_intersects_hc h t z0 =
  (||) (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv t.ts_data z0)
    (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv t.ts_control z0)

(** val ts_intersects : single_taint_state -> tzone -> bool **)

let ts_intersects t z0 =
  (||) (tz_intersects t.ts_data z0) (tz_intersects t.ts_control z0)

(** val ts_is_empty : single_taint_state -> bool **)

let ts_is_empty t =
  (&&)
    ((&&) ((&&) (tz_is_bottom t.ts_data) (tz_is_bottom t.ts_control))
      (ss_is_empty t.ts_assumes))
    (negb t.ts_tainted_call)

(** val ts_update_zone_hc :
    taint_hc_hooks -> bool -> bool -> tzone -> tzone -> tzone **)

let ts_update_zone_hc h tainted is_singleton locs lv_zone =
  if tainted
  then tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv locs
         lv_zone
  else if is_singleton
       then tz_diff_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv locs
              lv_zone
       else locs

(** val ts_write_hc :
    taint_hc_hooks -> bool -> bool -> bool -> tzone -> single_taint_state ->
    single_taint_state **)

let ts_write_hc h data_tainted ctrl_tainted is_singleton lv_zone st =
  { ts_data =
    (ts_update_zone_hc h data_tainted is_singleton st.ts_data lv_zone);
    ts_control =
    (ts_update_zone_hc h ctrl_tainted is_singleton st.ts_control lv_zone);
    ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val base_in_list : base_id0 list -> base_id0 -> bool **)

let base_in_list bases b =
  existsb (Zarith_shim.z_eqb b) bases

(** val ts_remove_bases_hc :
    taint_hc_hooks -> base_id0 list -> single_taint_state ->
    single_taint_state **)

let ts_remove_bases_hc h bases st =
  let ps = ps_of_list bases in
  { ts_data = (tz_remove_pset_hc h.thc_intern_tz ps st.ts_data); ts_control =
  (tz_remove_pset_hc h.thc_intern_tz ps st.ts_control); ts_assumes =
  st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_remove_bases :
    base_id0 list -> single_taint_state -> single_taint_state **)

let ts_remove_bases bases st =
  let keep = fun b -> negb (base_in_list bases b) in
  { ts_data = (tz_filter_base keep st.ts_data); ts_control =
  (tz_filter_base keep st.ts_control); ts_assumes = st.ts_assumes;
  ts_tainted_call = st.ts_tainted_call }

(** val ts_filter_memexec_hc :
    taint_hc_hooks -> base_id0 list -> single_taint_state ->
    single_taint_state **)

let ts_filter_memexec_hc h bases st =
  let ps = ps_of_list bases in
  { ts_data = (tz_filter_pset_hc h.thc_intern_tz ps st.ts_data); ts_control =
  (tz_filter_pset_hc h.thc_intern_tz ps st.ts_control); ts_assumes =
  st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_filter_memexec :
    base_id0 list -> single_taint_state -> single_taint_state **)

let ts_filter_memexec bases st =
  let keep = fun b -> base_in_list bases b in
  { ts_data = (tz_filter_base keep st.ts_data); ts_control =
  (tz_filter_base keep st.ts_control); ts_assumes = st.ts_assumes;
  ts_tainted_call = st.ts_tainted_call }

(** val ts_reuse_memexec_hc :
    taint_hc_hooks -> base_id0 list -> single_taint_state ->
    single_taint_state -> single_taint_state **)

let ts_reuse_memexec_hc h bases cur_in prev_out =
  let kept = ts_remove_bases_hc h bases cur_in in
  { ts_data =
  (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv kept.ts_data
    prev_out.ts_data);
  ts_control =
  (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
    kept.ts_control prev_out.ts_control);
  ts_assumes = cur_in.ts_assumes; ts_tainted_call = cur_in.ts_tainted_call }

(** val ts_reuse_memexec :
    base_id0 list -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_reuse_memexec bases cur_in prev_out =
  let kept = ts_remove_bases bases cur_in in
  { ts_data = (tz_join kept.ts_data prev_out.ts_data); ts_control =
  (tz_join kept.ts_control prev_out.ts_control); ts_assumes =
  cur_in.ts_assumes; ts_tainted_call = cur_in.ts_tainted_call }

(** val mt_empty : multi_taint_state **)

let mt_empty =
  MTMap pt_empty

(** val mt_top : multi_taint_state **)

let mt_top =
  MTTop

(** val mt_join_map_hc :
    taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
    single_taint_state ptree **)

let mt_join_map_hc h m1 m2 =
  if h.thc_fast_eq_mt m1 m2
  then m1
  else pt_generic_merge_hc h.thc_intern_mt (fun _ _ -> None) (fun t -> t)
         (fun t -> t) (fun _ s1 s2 -> Some (ts_join_hc h s1 s2)) m1 m2

(** val mt_join_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_join_hc h st1 st2 =
  match st1 with
  | MTTop -> MTTop
  | MTMap m1 ->
    (match st2 with
     | MTTop -> MTTop
     | MTMap m2 -> MTMap (mt_join_map_hc h m1 m2))

(** val mt_widen_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_widen_hc =
  mt_join_hc

(** val mt_narrow_map_hc :
    taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
    single_taint_state ptree **)

let mt_narrow_map_hc h m1 m2 =
  if h.thc_fast_eq_mt m1 m2
  then m1
  else pt_generic_merge_hc h.thc_intern_mt (fun _ _ -> None) (fun _ -> Empty)
         (fun _ -> Empty) (fun _ s1 s2 -> Some (ts_narrow_hc h s1 s2)) m1 m2

(** val mt_narrow_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_narrow_hc h st1 st2 =
  match st1 with
  | MTTop -> st2
  | MTMap m1 ->
    (match st2 with
     | MTTop -> st1
     | MTMap m2 -> MTMap (mt_narrow_map_hc h m1 m2))

(** val mt_is_included_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool **)

let mt_is_included_hc h st1 st2 =
  match st1 with
  | MTTop -> (match st2 with
              | MTTop -> true
              | MTMap _ -> false)
  | MTMap m1 ->
    (match st2 with
     | MTTop -> true
     | MTMap m2 ->
       if h.thc_fast_eq_mt m1 m2
       then true
       else pt_binary_predicate Pred_Universal (fun _ _ -> FD_Unknown)
              (fun _ s1 s2 -> ts_is_included_hc h s1 s2) (fun t ->
              forallb (fun kv -> ts_is_included_hc h (snd kv) ts_empty)
                (pt_to_list t))
              (fun _ -> true) m1 m2)

(** val mt_relate : base_id0 list -> multi_taint_state -> base_set0 **)

let mt_relate _ _ =
  BSFin []

(** val mt_remove_bases_hc :
    taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_remove_bases_hc h bases = function
| MTTop -> MTTop
| MTMap m -> MTMap (pt_map_hc h.thc_intern_mt (ts_remove_bases_hc h bases) m)

(** val mt_filter_hc :
    taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_filter_hc h bases = function
| MTTop -> MTTop
| MTMap m ->
  MTMap (pt_map_hc h.thc_intern_mt (ts_filter_memexec_hc h bases) m)

(** val mt_reuse_hc :
    taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state
    -> multi_taint_state **)

let mt_reuse_hc h bases cur_in prev_out =
  match cur_in with
  | MTTop -> MTTop
  | MTMap m_in ->
    (match prev_out with
     | MTTop -> MTTop
     | MTMap m_out ->
       MTMap
         (pt_generic_merge_hc h.thc_intern_mt (fun _ _ -> None) (fun t ->
           pt_map_hc h.thc_intern_mt (ts_remove_bases_hc h bases) t) (fun t ->
           pt_map_hc h.thc_intern_mt (fun s_out -> { ts_data = s_out.ts_data;
             ts_control = s_out.ts_control; ts_assumes = ss_empty;
             ts_tainted_call = false }) t)
           (fun _ s_in s_out -> Some (ts_reuse_memexec_hc h bases s_in s_out))
           m_in m_out))

type deps = { deps_data : tzone; deps_indirect : tzone }

type eval_taint = { et_data : bool; et_ctrl : bool }

type lval_info = { lv_data : tzone; lv_indirect : tzone;
                   lv_is_singleton : bool }

(** val ts_finalize_call :
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_finalize_call pre post =
  { ts_data = post.ts_data; ts_control = post.ts_control; ts_assumes =
    pre.ts_assumes; ts_tainted_call = pre.ts_tainted_call }

(** val mt_merge_opt_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) ->
    (Zarith_shim.z -> 'a1 -> 'a1 option) -> (Zarith_shim.z -> 'a1 -> 'a1
    option) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree **)

let mt_merge_opt_hc intern fb fl fr m1 m2 =
  pt_generic_merge_hc intern (fun _ _ -> None) (pt_filter_map_hc intern fl)
    (pt_filter_map_hc intern fr) fb m1 m2

type acsl_taint_kind =
| ATBoth
| ATDirect
| ATIndirect

(** val memexec_extend_bases :
    base_id0 list -> base_id0 list -> base_id0 list **)

let memexec_extend_bases c_bases logic_written =
  app c_bases (filter (fun b -> negb (base_in_list c_bases b)) logic_written)

(** val ss_scope_closes_at_list :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list -> bool **)

let ss_scope_closes_at_list postdom cur assumes =
  existsb (fun s -> postdom cur s) assumes

(** val partitions_must_merge :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool **)

let partitions_must_merge postdom cur partitions =
  existsb (ss_scope_closes_at_list postdom cur) partitions

(** val ts_eval_deps_hc :
    taint_hc_hooks -> single_taint_state -> deps -> eval_taint **)

let ts_eval_deps_hc h st d =
  { et_data =
    (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_data
      d.deps_data);
    et_ctrl =
    ((||)
      (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_control
        d.deps_data)
      (ts_intersects_hc h st d.deps_indirect)) }

(** val ts_filter_assumes_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id ->
    single_taint_state -> single_taint_state **)

let ts_filter_assumes_hc h postdom cur_stmt st =
  { ts_data = st.ts_data; ts_control = st.ts_control; ts_assumes =
    (ss_filter_hc h.thc_intern_ss (fun s -> negb (postdom cur_stmt s))
      st.ts_assumes);
    ts_tainted_call = st.ts_tainted_call }

(** val ts_assume_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    single_taint_state -> single_taint_state **)

let ts_assume_hc h postdom cur_stmt exp_zone st =
  let st1 = ts_filter_assumes_hc h postdom cur_stmt st in
  let tainted = ts_intersects_hc h st1 exp_zone in
  if (&&) tainted (negb st1.ts_tainted_call)
  then { ts_data = st1.ts_data; ts_control = st1.ts_control; ts_assumes =
         (ss_add_hc h.thc_intern_ss cur_stmt st1.ts_assumes);
         ts_tainted_call = st1.ts_tainted_call }
  else st1

(** val ts_assign_aux_hc :
    taint_hc_hooks -> lval_info -> deps -> single_taint_state ->
    single_taint_state **)

let ts_assign_aux_hc h lv exp_deps st =
  let et = ts_eval_deps_hc h st exp_deps in
  let data_tainted = et.et_data in
  let ctrl_tainted =
    (||)
      ((||) (ts_is_in_tainted_scope st)
        (ts_intersects_hc h st lv.lv_indirect))
      et.et_ctrl
  in
  ts_write_hc h data_tainted ctrl_tainted lv.lv_is_singleton lv.lv_data st

(** val ts_assign_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
    deps -> single_taint_state -> single_taint_state **)

let ts_assign_hc h postdom cur_stmt lv exp_deps st =
  ts_assign_aux_hc h lv exp_deps (ts_filter_assumes_hc h postdom cur_stmt st)

(** val ts_start_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (tzone * deps) list -> single_taint_state -> single_taint_state **)

let ts_start_call_hc h postdom call_stmt callee_zone args st =
  let st1 = ts_filter_assumes_hc h postdom call_stmt st in
  let tc =
    (||) (ts_is_in_tainted_scope st1) (ts_intersects_hc h st1 callee_zone)
  in
  let st2 = { ts_data = st1.ts_data; ts_control = st1.ts_control; ts_assumes =
    ss_empty; ts_tainted_call = tc }
  in
  fold_left (fun s arg ->
    ts_assign_aux_hc h { lv_data = (fst arg); lv_indirect = tz_bottom;
      lv_is_singleton = true } (snd arg) s)
    args st2

(** val z_rename_bases_hc :
    taint_hc_hooks -> (base_id0 * base_id0) list -> tzone -> tzone **)

let z_rename_bases_hc h subst z0 =
  let ps = ps_of_list (app (map fst subst) (map snd subst)) in
  let base_kept = tz_remove_pset_hc h.thc_intern_tz ps z0 in
  fold_left (fun acc p ->
    let (src, dst) = p in
    if Zarith_shim.z_leb Zarith_shim.z_zero dst
    then tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv acc
           (tz_inject_hc h.thc_intern_tz dst (tz_find src z0))
    else acc) subst base_kept

(** val ts_rename_bases_hc :
    taint_hc_hooks -> (base_id0 * base_id0) list -> single_taint_state ->
    single_taint_state **)

let ts_rename_bases_hc h subst st =
  { ts_data = (z_rename_bases_hc h subst st.ts_data); ts_control =
    (z_rename_bases_hc h subst st.ts_control); ts_assumes = st.ts_assumes;
    ts_tainted_call = st.ts_tainted_call }

(** val ts_bind_evaled_args_hc :
    taint_hc_hooks -> bool -> (tzone * eval_taint) list -> single_taint_state
    -> single_taint_state **)

let ts_bind_evaled_args_hc h tc evaled st =
  fold_left (fun s item ->
    let (fz, et) = item in
    ts_write_hc h et.et_data ((||) tc et.et_ctrl) true fz s) evaled st

(** val ts_start_recursive_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (base_id0 * base_id0) list -> (tzone * deps) list -> single_taint_state ->
    single_taint_state **)

let ts_start_recursive_call_hc h postdom call_stmt callee_zone subst args st =
  let st1 = ts_filter_assumes_hc h postdom call_stmt st in
  let tc =
    (||) (ts_is_in_tainted_scope st1) (ts_intersects_hc h st1 callee_zone)
  in
  let evaled =
    map (fun arg -> ((fst arg), (ts_eval_deps_hc h st1 (snd arg)))) args
  in
  let st2 = { ts_data = (z_rename_bases_hc h subst st1.ts_data); ts_control =
    (z_rename_bases_hc h subst st1.ts_control); ts_assumes = ss_empty;
    ts_tainted_call = tc }
  in
  ts_bind_evaled_args_hc h tc evaled st2

(** val ts_finalize_recursive_call_hc :
    taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_finalize_recursive_call_hc h subst withdrawal pre post =
  let post1 = ts_rename_bases_hc h subst post in
  let post2 =
    ts_reuse_memexec_hc h withdrawal post1
      (ts_filter_memexec_hc h withdrawal pre)
  in
  ts_finalize_call pre post2

(** val ts_acsl_taint_hc :
    taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
    single_taint_state **)

let ts_acsl_taint_hc h kind over_z st =
  match kind with
  | ATBoth ->
    { ts_data =
      (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_data
        over_z);
      ts_control =
      (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
        st.ts_control over_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }
  | ATDirect ->
    { ts_data =
      (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_data
        over_z);
      ts_control = st.ts_control; ts_assumes = st.ts_assumes;
      ts_tainted_call = st.ts_tainted_call }
  | ATIndirect ->
    { ts_data = st.ts_data; ts_control =
      (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
        st.ts_control over_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_acsl_untaint_hc :
    taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
    single_taint_state **)

let ts_acsl_untaint_hc h kind under_z st =
  match kind with
  | ATBoth ->
    { ts_data =
      (tz_diff_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_data
        under_z);
      ts_control =
      (tz_diff_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
        st.ts_control under_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }
  | ATDirect ->
    { ts_data =
      (tz_diff_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv st.ts_data
        under_z);
      ts_control = st.ts_control; ts_assumes = st.ts_assumes;
      ts_tainted_call = st.ts_tainted_call }
  | ATIndirect ->
    { ts_data = st.ts_data; ts_control =
      (tz_diff_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
        st.ts_control under_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_logic_assign_hc :
    taint_hc_hooks -> tzone list -> tzone -> tzone -> single_taint_state ->
    single_taint_state -> single_taint_state **)

let ts_logic_assign_hc h from_zones lhs_indirect dst_zone pre_st cur_st =
  let data_tainted =
    existsb (fun z0 ->
      tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv pre_st.ts_data z0)
      from_zones
  in
  let ctrl_tainted =
    (||)
      ((||) (ts_is_in_tainted_scope cur_st)
        (ts_intersects_hc h pre_st lhs_indirect))
      (existsb (fun z0 ->
        tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv pre_st.ts_control
          z0)
        from_zones)
  in
  { ts_data =
  (if data_tainted
   then tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
          cur_st.ts_data dst_zone
   else cur_st.ts_data);
  ts_control =
  (if ctrl_tainted
   then tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
          cur_st.ts_control dst_zone
   else cur_st.ts_control);
  ts_assumes = cur_st.ts_assumes; ts_tainted_call = cur_st.ts_tainted_call }

(** val mt_assign_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
    deps -> multi_taint_state -> multi_taint_state **)

let mt_assign_hc h postdom cur_stmt lv exp_deps = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (pt_map_hc h.thc_intern_mt (ts_assign_hc h postdom cur_stmt lv exp_deps)
      m)

(** val mt_assume_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    multi_taint_state -> multi_taint_state **)

let mt_assume_hc h postdom cur_stmt exp_zone = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (pt_map_hc h.thc_intern_mt (ts_assume_hc h postdom cur_stmt exp_zone) m)

(** val mt_start_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (tzone * deps) list -> multi_taint_state -> multi_taint_state **)

let mt_start_call_hc h postdom call_stmt callee_zone args = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (pt_map_hc h.thc_intern_mt
      (ts_start_call_hc h postdom call_stmt callee_zone args) m)

(** val mt_finalize_call_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_finalize_call_hc h pre post =
  match pre with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match post with
     | MTTop -> MTTop
     | MTMap m_post ->
       MTMap
         (mt_merge_opt_hc h.thc_intern_mt (fun _ s1 s2 ->
           let s = ts_finalize_call s1 s2 in
           if ts_is_empty s then None else Some s) (fun _ s1 ->
           let s = ts_finalize_call s1 ts_empty in
           if ts_is_empty s then None else Some s) (fun _ s2 ->
           let s = ts_finalize_call ts_empty s2 in
           if ts_is_empty s then None else Some s) m_pre m_post))

(** val mt_start_recursive_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
    multi_taint_state **)

let mt_start_recursive_call_hc h postdom call_stmt callee_zone subst args = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (pt_map_hc h.thc_intern_mt
      (ts_start_recursive_call_hc h postdom call_stmt callee_zone subst args)
      m)

(** val mt_finalize_recursive_call_hc :
    taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_finalize_recursive_call_hc h subst withdrawal pre post =
  match pre with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match post with
     | MTTop -> MTTop
     | MTMap m_post ->
       MTMap
         (mt_merge_opt_hc h.thc_intern_mt (fun _ s1 s2 ->
           let s = ts_finalize_recursive_call_hc h subst withdrawal s1 s2 in
           if ts_is_empty s then None else Some s) (fun _ s1 ->
           let s =
             ts_finalize_recursive_call_hc h subst withdrawal s1 ts_empty
           in
           if ts_is_empty s then None else Some s) (fun _ s2 ->
           let s =
             ts_finalize_recursive_call_hc h subst withdrawal ts_empty s2
           in
           if ts_is_empty s then None else Some s) m_pre m_post))

(** val mt_enter_scope_hc :
    taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
    multi_taint_state **)

let mt_enter_scope_hc h secure_flow private_zones st =
  if negb secure_flow
  then st
  else (match private_zones with
        | [] -> st
        | _ :: _ ->
          (match st with
           | MTTop -> MTTop
           | MTMap m ->
             let priv_z =
               fold_left
                 (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz
                   h.thc_val_eq_itv)
                 private_zones tz_bottom
             in
             let cur = mt_find_or_empty ns_private m in
             let cur' = { ts_data =
               (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv
                 cur.ts_data priv_z);
               ts_control = cur.ts_control; ts_assumes = cur.ts_assumes;
               ts_tainted_call = cur.ts_tainted_call }
             in
             MTMap (pt_add_hc h.thc_intern_mt ns_private cur' m)))

(** val mt_leave_scope_hc :
    taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
    multi_taint_state **)

let mt_leave_scope_hc h is_recursive vars st =
  if is_recursive then st else mt_remove_bases_hc h vars st

(** val mt_acsl_taint_hc :
    taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
    multi_taint_state -> multi_taint_state **)

let mt_acsl_taint_hc h namespaces kind over_z = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (fold_left (fun acc ns ->
      if Zarith_shim.z_leb Zarith_shim.z_zero ns
      then pt_add_hc h.thc_intern_mt ns
             (ts_acsl_taint_hc h kind over_z (mt_find_or_empty ns acc)) acc
      else acc) namespaces m)

(** val mt_acsl_untaint_hc :
    taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
    multi_taint_state -> multi_taint_state **)

let mt_acsl_untaint_hc h namespaces kind under_z = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (pt_mapi_hc h.thc_intern_mt (fun ns ts ->
      if existsb (Zarith_shim.z_eqb ns) namespaces
      then ts_acsl_untaint_hc h kind under_z ts
      else ts) m)

(** val mt_logic_assign_hc :
    taint_hc_hooks -> tzone list -> tzone -> tzone -> multi_taint_state ->
    multi_taint_state -> multi_taint_state **)

let mt_logic_assign_hc h from_zones lhs_indirect dst_zone pre_st cur_st =
  match pre_st with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match cur_st with
     | MTTop -> MTTop
     | MTMap m_cur ->
       MTMap
         (mt_merge_opt_hc h.thc_intern_mt (fun _ s_cur s_pre -> Some
           (ts_logic_assign_hc h from_zones lhs_indirect dst_zone s_pre s_cur))
           (fun _ s_cur -> Some
           (ts_logic_assign_hc h from_zones lhs_indirect dst_zone ts_empty
             s_cur))
           (fun _ s_pre ->
           let s =
             ts_logic_assign_hc h from_zones lhs_indirect dst_zone s_pre
               ts_empty
           in
           if ts_is_empty s then None else Some s) m_cur m_pre))

(** val mt_auto_taint_buf_hc :
    taint_hc_hooks -> model_env -> taint_ns -> base_id0 list ->
    multi_taint_state -> multi_taint_state **)

let mt_auto_taint_buf_hc h env ns buf_bases st =
  let z0 =
    if existsb (fun b -> Zarith_shim.z_ltb b Zarith_shim.z_zero) buf_bases
    then tz_top
    else tz_of_bases_hc h.thc_intern_tz env buf_bases
  in
  mt_acsl_taint_hc h (ns :: []) ATDirect z0 st

(** val mt_all_assumes : multi_taint_state -> stmt_id list list **)

let mt_all_assumes = function
| MTTop -> []
| MTMap m -> map (fun kv -> ss_elements (snd kv).ts_assumes) (pt_to_list m)

(** val mt_bindings :
    multi_taint_state -> (taint_ns * single_taint_state) list option **)

let mt_bindings = function
| MTTop -> None
| MTMap m -> Some (pt_to_list m)

(** val mt_find_ns : taint_ns -> multi_taint_state -> single_taint_state **)

let mt_find_ns ns = function
| MTTop -> ts_top
| MTMap m -> mt_find_or_empty ns m

(** val mt_assign_interference_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    lval_info -> deps -> multi_taint_state -> bool * bool **)

let mt_assign_interference_hc h postdom cur_stmt pub_z lv exp_deps st =
  if tz_is_bottom pub_z
  then (false, false)
  else let priv =
         ts_filter_assumes_hc h postdom cur_stmt (mt_find_ns ns_private st)
       in
       let et = ts_eval_deps_hc h priv exp_deps in
       let data_tainted = et.et_data in
       let ctrl_tainted =
         (||)
           ((||) (ts_is_in_tainted_scope priv)
             (ts_intersects_hc h priv lv.lv_indirect))
           et.et_ctrl
       in
       (data_tainted, ctrl_tainted)

(** val mt_assume_interference_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    multi_taint_state -> bool **)

let mt_assume_interference_hc h postdom cur_stmt exp_zone st =
  let priv =
    ts_filter_assumes_hc h postdom cur_stmt (mt_find_ns ns_private st)
  in
  ts_intersects_hc h priv exp_zone

type logic_dep_item =
| LDAddress
| LDDirect of tzone
| LDIndirect of tzone

(** val collect_logic_deps_hc :
    taint_hc_hooks -> logic_dep_item list -> tzone list -> tzone -> tzone
    list * tzone **)

let rec collect_logic_deps_hc h items from_acc ind_acc =
  match items with
  | [] -> (from_acc, ind_acc)
  | l :: rest ->
    (match l with
     | LDAddress -> collect_logic_deps_hc h rest from_acc ind_acc
     | LDDirect z0 -> collect_logic_deps_hc h rest (z0 :: from_acc) ind_acc
     | LDIndirect z0 ->
       collect_logic_deps_hc h rest from_acc
         (tz_join_hc h.thc_intern_tz h.thc_fast_eq_tz h.thc_val_eq_itv ind_acc
           z0))

(** val mt_logic_assign_deps_hc :
    taint_hc_hooks -> logic_dep_item list -> tzone option -> tzone ->
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_logic_assign_deps_hc h items lhs_indirect_opt dst_zone pre_st cur_st =
  let lhs_init = match lhs_indirect_opt with
                 | Some z0 -> z0
                 | None -> tz_bottom
  in
  let (from_zones, lhs_indirect) = collect_logic_deps_hc h items [] lhs_init
  in
  mt_logic_assign_hc h from_zones lhs_indirect dst_zone pre_st cur_st

type auto_target =
| AutoNone
| AutoTop
| AutoBases of base_id0 list

(** val join_auto_target : auto_target -> auto_target -> auto_target **)

let join_auto_target t1 t2 =
  match t1 with
  | AutoNone -> t2
  | AutoTop -> (match t2 with
                | AutoNone -> t1
                | _ -> AutoTop)
  | AutoBases b1 ->
    (match t2 with
     | AutoNone -> t1
     | AutoTop -> AutoTop
     | AutoBases b2 -> AutoBases (app b1 b2))

(** val mt_apply_auto_taint_hc :
    taint_hc_hooks -> model_env -> taint_ns -> auto_target ->
    multi_taint_state -> multi_taint_state **)

let mt_apply_auto_taint_hc h env ns tgt st =
  match tgt with
  | AutoNone -> st
  | AutoTop -> mt_acsl_taint_hc h (ns :: []) ATDirect tz_top st
  | AutoBases bs -> mt_auto_taint_buf_hc h env ns bs st

type taint_truth =
| TTrue
| TFalse
| TUnknown

(** val inv_taint_truth : taint_truth -> taint_truth **)

let inv_taint_truth = function
| TTrue -> TFalse
| TFalse -> TTrue
| TUnknown -> TUnknown

type taint_pred =
| TPTrue
| TPFalse
| TPUnknown
| TPNot of taint_pred
| TPAnd of taint_pred * taint_pred
| TPOr of taint_pred * taint_pred
| TPLeaf of bool * taint_ns list * acsl_taint_kind * tzone * tzone

(** val eval_taint_leaf_hc :
    taint_hc_hooks -> multi_taint_state -> bool -> taint_ns list ->
    acsl_taint_kind -> tzone -> taint_truth **)

let eval_taint_leaf_hc h st positive0 namespaces kind over_z =
  let raw =
    match st with
    | MTTop -> TUnknown
    | MTMap m ->
      let hits =
        existsb (fun ns ->
          let ts = mt_find_or_empty ns m in
          (match kind with
           | ATBoth ->
             (||)
               (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv over_z
                 ts.ts_data)
               (tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv over_z
                 ts.ts_control)
           | ATDirect ->
             tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv over_z
               ts.ts_data
           | ATIndirect ->
             tz_intersects_hc h.thc_fast_eq_tz h.thc_val_eq_itv over_z
               ts.ts_control))
          namespaces
      in
      if hits then TUnknown else TFalse
  in
  if positive0 then raw else inv_taint_truth raw

(** val eval_taint_pred_hc :
    taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth **)

let rec eval_taint_pred_hc h st = function
| TPTrue -> TTrue
| TPFalse -> TFalse
| TPUnknown -> TUnknown
| TPNot p1 -> inv_taint_truth (eval_taint_pred_hc h st p1)
| TPAnd (p1, p2) ->
  (match eval_taint_pred_hc h st p1 with
   | TTrue -> eval_taint_pred_hc h st p2
   | TFalse -> TFalse
   | TUnknown ->
     (match eval_taint_pred_hc h st p2 with
      | TTrue -> TUnknown
      | x -> x))
| TPOr (p1, p2) ->
  (match eval_taint_pred_hc h st p1 with
   | TTrue -> TTrue
   | TFalse -> eval_taint_pred_hc h st p2
   | TUnknown ->
     (match eval_taint_pred_hc h st p2 with
      | TTrue -> TTrue
      | _ -> TUnknown))
| TPLeaf (pos, ns, kind, over_z, _) ->
  eval_taint_leaf_hc h st pos ns kind over_z

(** val reduce_taint_pred_hc :
    taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
    multi_taint_state **)

let rec reduce_taint_pred_hc h pos p st =
  if pos
  then (match p with
        | TPNot p1 -> reduce_taint_pred_hc h (negb pos) p1 st
        | TPAnd (p1, p2) ->
          reduce_taint_pred_hc h pos p2 (reduce_taint_pred_hc h pos p1 st)
        | TPOr (p1, p2) ->
          mt_join_hc h (reduce_taint_pred_hc h pos p1 st)
            (reduce_taint_pred_hc h pos p2 st)
        | TPLeaf (leaf_pos, ns, kind, over_z, under_z) ->
          let eff_pos = eqb pos leaf_pos in
          if eff_pos
          then mt_acsl_taint_hc h ns kind over_z st
          else mt_acsl_untaint_hc h ns kind under_z st
        | _ -> st)
  else (match p with
        | TPNot p1 -> reduce_taint_pred_hc h (negb pos) p1 st
        | TPAnd (p1, p2) ->
          mt_join_hc h (reduce_taint_pred_hc h pos p1 st)
            (reduce_taint_pred_hc h pos p2 st)
        | TPOr (p1, p2) ->
          reduce_taint_pred_hc h pos p2 (reduce_taint_pred_hc h pos p1 st)
        | TPLeaf (leaf_pos, ns, kind, over_z, under_z) ->
          let eff_pos = eqb pos leaf_pos in
          if eff_pos
          then mt_acsl_taint_hc h ns kind over_z st
          else mt_acsl_untaint_hc h ns kind under_z st
        | _ -> st)

(** val api_z_bottom : tzone **)

let api_z_bottom =
  tz_bottom

(** val api_z_top : tzone **)

let api_z_top =
  tz_top

(** val api_z_inject : base_id0 -> int_intervals -> tzone **)

let api_z_inject =
  tz_inject

(** val api_zone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool **)

let api_zone_memb =
  tzone_memb

(** val api_ss_empty : stmt_set **)

let api_ss_empty =
  ss_empty

(** val api_ts_empty : single_taint_state **)

let api_ts_empty =
  ts_empty

(** val api_ts_intersects : single_taint_state -> tzone -> bool **)

let api_ts_intersects =
  ts_intersects

(** val api_ts_filter_memexec :
    base_id0 list -> single_taint_state -> single_taint_state **)

let api_ts_filter_memexec =
  ts_filter_memexec

(** val api_ts_reuse_memexec :
    base_id0 list -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let api_ts_reuse_memexec =
  ts_reuse_memexec

(** val api_mt_empty : multi_taint_state **)

let api_mt_empty =
  mt_empty

(** val api_mt_top : multi_taint_state **)

let api_mt_top =
  mt_top

(** val api_mt_relate : base_id0 list -> multi_taint_state -> base_set0 **)

let api_mt_relate =
  mt_relate

(** val api_memexec_extend_bases :
    base_id0 list -> base_id0 list -> base_id0 list **)

let api_memexec_extend_bases =
  memexec_extend_bases

(** val api_partitions_must_merge :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool **)

let api_partitions_must_merge =
  partitions_must_merge

(** val api_tz_add_hc :
    taint_hc_hooks -> base_id0 -> int_intervals -> tzone -> tzone **)

let api_tz_add_hc h b s z0 =
  tz_add_hc h.thc_intern_tz b s z0

(** val api_tz_to_list : tzone -> (base_id0 * int_intervals) list option **)

let api_tz_to_list = function
| TZTop (_, _) -> None
| TZMap m -> Some (pt_to_list m)

(** val api_ss_elements : stmt_set -> stmt_id list **)

let api_ss_elements =
  ss_elements

(** val api_mt_all_assumes : multi_taint_state -> stmt_id list list **)

let api_mt_all_assumes =
  mt_all_assumes

(** val api_mt_bindings :
    multi_taint_state -> (taint_ns * single_taint_state) list option **)

let api_mt_bindings =
  mt_bindings

(** val api_mt_join_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_join_hc =
  mt_join_hc

(** val api_mt_widen_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_widen_hc =
  mt_widen_hc

(** val api_mt_narrow_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_narrow_hc =
  mt_narrow_hc

(** val api_mt_is_included_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool **)

let api_mt_is_included_hc =
  mt_is_included_hc

(** val api_mt_filter_hc :
    taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state **)

let api_mt_filter_hc =
  mt_filter_hc

(** val api_mt_reuse_hc :
    taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state
    -> multi_taint_state **)

let api_mt_reuse_hc =
  mt_reuse_hc

(** val api_mt_start_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (tzone * deps) list -> multi_taint_state -> multi_taint_state **)

let api_mt_start_call_hc =
  mt_start_call_hc

(** val api_mt_finalize_call_hc :
    taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_finalize_call_hc =
  mt_finalize_call_hc

(** val api_mt_start_recursive_call_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
    multi_taint_state **)

let api_mt_start_recursive_call_hc =
  mt_start_recursive_call_hc

(** val api_mt_finalize_recursive_call_hc :
    taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let api_mt_finalize_recursive_call_hc =
  mt_finalize_recursive_call_hc

(** val api_mt_enter_scope_hc :
    taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
    multi_taint_state **)

let api_mt_enter_scope_hc =
  mt_enter_scope_hc

(** val api_mt_leave_scope_hc :
    taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
    multi_taint_state **)

let api_mt_leave_scope_hc =
  mt_leave_scope_hc

(** val api_mt_acsl_taint_hc :
    taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
    multi_taint_state -> multi_taint_state **)

let api_mt_acsl_taint_hc =
  mt_acsl_taint_hc

(** val api_mt_assign_interference_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    lval_info -> deps -> multi_taint_state -> bool * bool **)

let api_mt_assign_interference_hc =
  mt_assign_interference_hc

(** val api_mt_assume_interference_hc :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
    multi_taint_state -> bool **)

let api_mt_assume_interference_hc =
  mt_assume_interference_hc

(** val api_join_auto_target : auto_target -> auto_target -> auto_target **)

let api_join_auto_target =
  join_auto_target

(** val api_mt_apply_auto_taint_hc :
    taint_hc_hooks -> model_env -> taint_ns -> auto_target ->
    multi_taint_state -> multi_taint_state **)

let api_mt_apply_auto_taint_hc =
  mt_apply_auto_taint_hc

(** val api_eval_taint_pred_hc :
    taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth **)

let api_eval_taint_pred_hc =
  eval_taint_pred_hc

(** val api_reduce_taint_pred_hc :
    taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
    multi_taint_state **)

let api_reduce_taint_pred_hc =
  reduce_taint_pred_hc

(** val api_mt_assign_hc_opt :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) ->
    ((stmt_id * lval_info) * deps) option -> multi_taint_state ->
    multi_taint_state **)

let api_mt_assign_hc_opt h postdom o st =
  match o with
  | Some p ->
    let (p0, exp_deps) = p in
    let (cur_stmt, lv) = p0 in mt_assign_hc h postdom cur_stmt lv exp_deps st
  | None -> st

(** val api_mt_assume_hc_opt :
    taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> (stmt_id * tzone) option
    -> multi_taint_state -> multi_taint_state **)

let api_mt_assume_hc_opt h postdom o st =
  match o with
  | Some p ->
    let (cur_stmt, exp_zone) = p in
    mt_assume_hc h postdom cur_stmt exp_zone st
  | None -> st

(** val api_mt_logic_assign_deps_hc_opt :
    taint_hc_hooks -> (((logic_dep_item list * tzone
    option) * tzone) * multi_taint_state) option -> multi_taint_state ->
    multi_taint_state **)

let api_mt_logic_assign_deps_hc_opt h o st =
  match o with
  | Some p ->
    let (p0, pre_st) = p in
    let (p1, dst_zone) = p0 in
    let (items, lhs_indirect_opt) = p1 in
    mt_logic_assign_deps_hc h items lhs_indirect_opt dst_zone pre_st st
  | None -> st
