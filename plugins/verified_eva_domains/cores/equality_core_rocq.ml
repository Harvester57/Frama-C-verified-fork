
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

  (** val ltb : int -> int -> bool **)

  let ltb n0 m =
    leb (Stdlib.succ n0) m

  (** val max : int -> int -> int **)

  let rec max n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> n0)
        (fun m' -> Stdlib.succ (max n' m'))
        m)
      n0
 end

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

(** val pt_fold :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2 **)

let rec pt_fold f t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> f k v acc
  | Branch (_, _, l, r) -> pt_fold f r (pt_fold f l acc)

(** val pt_min_binding : 'a1 ptree -> (Zarith_shim.z * 'a1) option **)

let rec pt_min_binding = function
| Empty -> None
| Leaf (k, v) -> Some (k, v)
| Branch (_, _, l, _) -> pt_min_binding l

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

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

(** val bs_memb : base_id0 -> base_set0 -> bool **)

let bs_memb b = function
| BSTop -> Zarith_shim.z_leb Zarith_shim.z_zero b
| BSFin l -> existsb (Zarith_shim.z_eqb b) l

(** val am_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec am_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k' k
  then Some v
  else if Zarith_shim.z_ltb k k' then None else am_find k r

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

(** val am_forall2 :
    (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
    (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list -> bool **)

let am_forall2 pb pl pr m1 m2 =
  forallb snd
    (am_merge (fun k a b -> Some (pb k a b)) (fun k a -> Some (pl k a))
      (fun k b -> Some (pr k b)) m1 m2)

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

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_top : zone **)

let z_top =
  ZTop (BSTop, Zarith_shim.z_zero)

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_find : base_id0 -> zone -> int_intervals **)

let z_find b = function
| ZTop (bs, _) -> if bs_memb b bs then IItvTop else IItvBot
| ZMap m -> (match am_find b m with
             | Some s -> s
             | None -> IItvBot)

(** val z_get_bases : zone -> base_set0 **)

let z_get_bases = function
| ZTop (bs, _) -> bs
| ZMap m -> BSFin (map fst m)

(** val z_is_included : zone -> zone -> bool **)

let z_is_included z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match z2 with
     | ZTop (s2, _) -> bs_included s1 s2
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 ->
       am_forall2 (fun _ -> itv_is_included) (fun _ _ -> false) (fun _ _ ->
         true) m1 m2)

(** val z_join_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_join_map m1 m2 =
  am_merge (fun _ a b -> Some (itv_join a b)) (fun _ a -> Some a) (fun _ b ->
    Some b) m1 m2

(** val z_join : zone -> zone -> zone **)

let z_join z1 z2 =
  match z1 with
  | ZTop (s1, o) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap _ -> z1)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap m -> ZTop ((BSFin (ls_union l (map fst m))), o)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, o) ->
       (match bs with
        | BSTop -> z2
        | BSFin l -> ZTop ((BSFin (ls_union (map fst m1) l)), o))
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val z_narrow_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_narrow_map m1 m2 =
  am_merge (fun _ a b -> itv_nonbot (itv_narrow a b)) (fun _ _ -> None)
    (fun _ _ -> None) m1 m2

(** val z_narrow : zone -> zone -> zone **)

let z_narrow z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_inter s1 s2), o1)
        | ZMap _ -> z2)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_inter s1 s2), o1)
        | ZMap m ->
          ZMap (am_filter (fun k _ -> existsb (Zarith_shim.z_eqb k) l) m)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> z1
        | BSFin l ->
          ZMap (am_filter (fun k _ -> existsb (Zarith_shim.z_eqb k) l) m1))
     | ZMap m2 -> ZMap (z_narrow_map m1 m2))

(** val z_diff_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_diff_map m1 m2 =
  am_merge (fun _ a b -> itv_nonbot (itv_diff a b)) (fun _ a -> Some a)
    (fun _ _ -> None) m1 m2

(** val z_diff : zone -> zone -> zone **)

let z_diff z1 z2 =
  match z1 with
  | ZTop (_, _) -> z1
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> ZMap []
        | BSFin l ->
          ZMap
            (am_filter (fun k _ -> negb (existsb (Zarith_shim.z_eqb k) l)) m1))
     | ZMap m2 -> ZMap (z_diff_map m1 m2))

(** val zmap_intersects :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool **)

let zmap_intersects m1 m2 =
  existsb (fun kv ->
    match am_find (fst kv) m2 with
    | Some s2 -> itv_intersects (snd kv) s2
    | None -> false) m1

(** val z_intersects : zone -> zone -> bool **)

let z_intersects z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m -> (match m with
                     | [] -> false
                     | _ :: _ -> true))
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> (match m1 with
                    | [] -> false
                    | _ :: _ -> true)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 -> zmap_intersects m1 m2)

type scalar_ty =
| TyInt of Zarith_shim.z * bool
| TyFloat of bool
| TyPtr

type unop =
| UNeg
| UBitNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BBitAnd
| BBitOr
| BBitXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BLe
| BGt
| BGe

type sym_expr =
| EConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EConstFloat of Zarith_shim.z * bool
| ELVar of Zarith_shim.z * scalar_ty * bool
| ELMem of sym_expr * scalar_ty * bool
| EAddrOf of sym_expr
| EUnOp of unop * sym_expr * scalar_ty
| EBinOp of binop * sym_expr * sym_expr * scalar_ty
| ECast of scalar_ty * sym_expr

type kill_type =
| KModified
| KDeleted

type call_init_mode =
| CallISCaller
| CallISFormals
| CallISEmpty

type 'a trivial =
| Trivial
| NonTrivial of 'a

(** val is_lval : sym_expr -> bool **)

let is_lval = function
| ELVar (_, _, _) -> true
| ELMem (_, _, _) -> true
| _ -> false

(** val expr_ty : sym_expr -> scalar_ty **)

let expr_ty = function
| EConstInt (_, bits, s) -> TyInt (bits, s)
| EConstFloat (_, d) -> TyFloat d
| ELVar (_, ty, _) -> ty
| ELMem (_, ty, _) -> ty
| EAddrOf _ -> TyPtr
| EUnOp (_, _, ty) -> ty
| EBinOp (_, _, _, ty) -> ty
| ECast (ty, _) -> ty

(** val expr_height : sym_expr -> int **)

let rec expr_height = function
| ELMem (ptr, _, _) -> Stdlib.succ (expr_height ptr)
| EAddrOf lv -> Stdlib.succ (expr_height lv)
| EUnOp (_, e1, _) -> Stdlib.succ (expr_height e1)
| EBinOp (_, e1, e2, _) ->
  Stdlib.succ (Nat.max (expr_height e1) (expr_height e2))
| ECast (_, e1) -> Stdlib.succ (expr_height e1)
| _ -> 0

(** val expr_is_volatile : sym_expr -> bool **)

let rec expr_is_volatile = function
| ELVar (_, _, vol) -> vol
| ELMem (ptr, _, vol) -> (||) vol (expr_is_volatile ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_is_volatile ptr
   | _ -> false)
| EUnOp (_, e1, _) -> expr_is_volatile e1
| EBinOp (_, e1, e2, _) -> (||) (expr_is_volatile e1) (expr_is_volatile e2)
| ECast (_, e1) -> expr_is_volatile e1
| _ -> false

(** val bool_cmp : bool -> bool -> int **)

let bool_cmp a b =
  if a then if b then 0 else 1 else if b then (-1) else 0

(** val lex_cmp : int -> int -> int **)

let lex_cmp c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let scalar_ty_cmp t1 t2 =
  match t1 with
  | TyInt (b1, s1) ->
    (match t2 with
     | TyInt (b2, s2) ->
       lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2)
     | _ -> (-1))
  | TyFloat d1 ->
    (match t2 with
     | TyInt (_, _) -> 1
     | TyFloat d2 -> bool_cmp d1 d2
     | TyPtr -> (-1))
  | TyPtr -> (match t2 with
              | TyPtr -> 0
              | _ -> 1)

(** val scalar_ty_eqb : scalar_ty -> scalar_ty -> bool **)

let scalar_ty_eqb t1 t2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (scalar_ty_cmp t1 t2)

(** val unop_tag : unop -> Zarith_shim.z **)

let unop_tag = function
| UNeg -> Zarith_shim.z_zero
| UBitNot -> Zarith_shim.z_one
| ULNot -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val unop_cmp : unop -> unop -> int **)

let unop_cmp u1 u2 =
  Zarith_shim.z_compare (unop_tag u1) (unop_tag u2)

(** val binop_tag : binop -> Zarith_shim.z **)

let binop_tag = function
| BAdd -> Zarith_shim.z_zero
| BSub -> Zarith_shim.z_one
| BMul -> (Zarith_shim.z_2p Zarith_shim.z_one)
| BDiv -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| BMod -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitAnd -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitOr -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BBitXor -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BShl ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BShr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BEq ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BNe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BLe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val binop_cmp : binop -> binop -> int **)

let binop_cmp b1 b2 =
  Zarith_shim.z_compare (binop_tag b1) (binop_tag b2)

(** val expr_ctor_tag : sym_expr -> Zarith_shim.z **)

let expr_ctor_tag = function
| EConstInt (_, _, _) -> Zarith_shim.z_zero
| EConstFloat (_, _) -> Zarith_shim.z_one
| ELVar (_, _, _) -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ELMem (_, _, _) -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| EAddrOf _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| EUnOp (_, _, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| EBinOp (_, _, _, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| ECast (_, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val sym_expr_cmp : sym_expr -> sym_expr -> int **)

let rec sym_expr_cmp e1 e2 =
  match e1 with
  | EConstInt (v1, b1, s1) ->
    (match e2 with
     | EConstInt (v2, b2, s2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2)
         (lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EConstFloat (v1, d1) ->
    (match e2 with
     | EConstFloat (v2, d2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2) (bool_cmp d1 d2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELVar (id1, t1, v1) ->
    (match e2 with
     | ELVar (id2, t2, v2) ->
       lex_cmp (Zarith_shim.z_compare id1 id2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELMem (p1, t1, v1) ->
    (match e2 with
     | ELMem (p2, t2, v2) ->
       lex_cmp (sym_expr_cmp p1 p2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EAddrOf l1 ->
    (match e2 with
     | EAddrOf l2 -> sym_expr_cmp l1 l2
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EUnOp (o1, a1, t1) ->
    (match e2 with
     | EUnOp (o2, a2, t2) ->
       lex_cmp (unop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2) (scalar_ty_cmp t1 t2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EBinOp (o1, a1, b1, t1) ->
    (match e2 with
     | EBinOp (o2, a2, b2, t2) ->
       lex_cmp (binop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2)
           (lex_cmp (sym_expr_cmp b1 b2) (scalar_ty_cmp t1 t2)))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ECast (t1, a1) ->
    (match e2 with
     | ECast (t2, a2) -> lex_cmp (scalar_ty_cmp t1 t2) (sym_expr_cmp a1 a2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))

(** val sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let sym_expr_eqb e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (sym_expr_cmp e1 e2)

type cval =
| CVInt of Zarith_shim.z * Zarith_shim.z * bool
| CVFloat of Zarith_shim.z * bool
| CVPtr of Zarith_shim.z * Zarith_shim.z

(** val ieee_neg_zero : bool -> Zarith_shim.z **)

let ieee_neg_zero = function
| true ->
  Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))
| false ->
  Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))

(** val ieee_is_nan : Zarith_shim.z -> bool -> bool **)

let ieee_is_nan bits64 = function
| true ->
  let exp =
    Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits64 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))
  in
  let frac =
    Zarith_shim.z_land bits64
      (Zarith_shim.z_sub
        (Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
        Zarith_shim.z_one)
  in
  (&&)
    (Zarith_shim.z_eqb exp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))
    (negb (Zarith_shim.z_eqb frac Zarith_shim.z_zero))
| false ->
  let exp =
    Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits64 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  in
  let frac =
    Zarith_shim.z_land bits64
      (Zarith_shim.z_sub
        (Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          Zarith_shim.z_one)))))
        Zarith_shim.z_one)
  in
  (&&)
    (Zarith_shim.z_eqb exp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
    (negb (Zarith_shim.z_eqb frac Zarith_shim.z_zero))

(** val ieee_is_zero : Zarith_shim.z -> bool -> bool **)

let ieee_is_zero bits64 is_double =
  (||) (Zarith_shim.z_eqb bits64 Zarith_shim.z_zero)
    (Zarith_shim.z_eqb bits64 (ieee_neg_zero is_double))

(** val cval_c99_eq : cval -> cval -> bool option **)

let cval_c99_eq v1 v2 =
  match v1 with
  | CVInt (a, b1, s1) ->
    (match v2 with
     | CVInt (b, b2, s2) ->
       if (&&) (Zarith_shim.z_eqb b1 b2) (eqb s1 s2)
       then Some (Zarith_shim.z_eqb a b)
       else None
     | _ -> None)
  | CVFloat (a, d1) ->
    (match v2 with
     | CVFloat (b, d2) ->
       if eqb d1 d2
       then if (||) (ieee_is_nan a d1) (ieee_is_nan b d2)
            then Some false
            else if (&&) (ieee_is_zero a d1) (ieee_is_zero b d2)
                 then Some true
                 else Some (Zarith_shim.z_eqb a b)
       else None
     | _ -> None)
  | CVPtr (b1, o1) ->
    (match v2 with
     | CVPtr (b2, o2) ->
       if Zarith_shim.z_eqb b1 b2
       then Some (Zarith_shim.z_eqb o1 o2)
       else None
     | _ -> None)

(** val hash_mask : Zarith_shim.z **)

let hash_mask =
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

(** val hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let hash_mix h x =
  Zarith_shim.z_land
    (Zarith_shim.z_lxor
      (Zarith_shim.z_mul h (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))
      (Zarith_shim.z_land x hash_mask))
    hash_mask

(** val hash_z64 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let hash_z64 h v =
  let h1 = hash_mix h v in
  let h2 =
    hash_mix h1
      (Zarith_shim.z_shiftr v (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
  in
  hash_mix h2
    (Zarith_shim.z_shiftr v (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))

(** val hash_bool : bool -> Zarith_shim.z **)

let hash_bool = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val hash_scalar_ty : scalar_ty -> Zarith_shim.z **)

let hash_scalar_ty = function
| TyInt (bits, s) -> hash_mix (hash_mix Zarith_shim.z_one bits) (hash_bool s)
| TyFloat d -> hash_mix (Zarith_shim.z_2p Zarith_shim.z_one) (hash_bool d)
| TyPtr -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val sym_expr_hash : sym_expr -> Zarith_shim.z **)

let rec sym_expr_hash = function
| EConstInt (v, bits, s) ->
  hash_mix
    (hash_mix
      (hash_z64 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        Zarith_shim.z_one))) v)
      bits)
    (hash_bool s)
| EConstFloat (bits64, d) ->
  hash_mix
    (hash_z64 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))) bits64)
    (hash_bool d)
| ELVar (vid, ty, vol) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))) vid)
      (hash_scalar_ty ty))
    (hash_bool vol)
| ELMem (ptr, ty, vol) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one))) (sym_expr_hash ptr))
      (hash_scalar_ty ty))
    (hash_bool vol)
| EAddrOf lv ->
  hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))) (sym_expr_hash lv)
| EUnOp (op, a, ty) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))) (unop_tag op))
      (sym_expr_hash a))
    (hash_scalar_ty ty)
| EBinOp (op, a, b, ty) ->
  hash_mix
    (hash_mix
      (hash_mix
        (hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))) (binop_tag op))
        (sym_expr_hash a))
      (sym_expr_hash b))
    (hash_scalar_ty ty)
| ECast (ty, a) ->
  hash_mix
    (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))) (hash_scalar_ty ty))
    (sym_expr_hash a)

(** val zpair_list_eqb :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec zpair_list_eqb l1 l2 =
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
         (zpair_list_eqb r1 r2))

(** val itvs_eqb : int_intervals -> int_intervals -> bool **)

let itvs_eqb i1 i2 =
  match i1 with
  | IItvBot -> (match i2 with
                | IItvBot -> true
                | _ -> false)
  | IItvTop -> (match i2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match i2 with
     | IItvList l2 -> zpair_list_eqb l1 l2
     | _ -> false)

(** val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec zlist_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | a1 :: r1 ->
    (match l2 with
     | [] -> false
     | a2 :: r2 -> (&&) (Zarith_shim.z_eqb a1 a2) (zlist_eqb r1 r2))

(** val bs_eqb : base_set0 -> base_set0 -> bool **)

let bs_eqb b1 b2 =
  match b1 with
  | BSTop -> (match b2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 -> (match b2 with
                 | BSTop -> false
                 | BSFin l2 -> zlist_eqb l1 l2)

(** val zmap_eqb :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool **)

let rec zmap_eqb m1 m2 =
  match m1 with
  | [] -> (match m2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: r1 ->
    let (k1, i1) = p in
    (match m2 with
     | [] -> false
     | p0 :: r2 ->
       let (k2, i2) = p0 in
       (&&) ((&&) (Zarith_shim.z_eqb k1 k2) (itvs_eqb i1 i2)) (zmap_eqb r1 r2))

(** val zone_eqb : zone -> zone -> bool **)

let zone_eqb z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match z2 with
     | ZTop (s2, o2) -> (&&) (bs_eqb s1 s2) (Zarith_shim.z_eqb o1 o2)
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> false
     | ZMap m2 -> zmap_eqb m1 m2)

(** val alist_find : sym_expr -> (sym_expr * 'a1) list -> 'a1 option **)

let rec alist_find e = function
| [] -> None
| p :: rest ->
  let (k, v) = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> Some v)
     (fun _ -> None)
     (fun _ -> alist_find e rest)
     (sym_expr_cmp e k))

(** val alist_add :
    sym_expr -> 'a1 -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list **)

let rec alist_add e v l = match l with
| [] -> (e, v) :: []
| p :: rest ->
  let (k, w) = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> (e, v) :: rest)
     (fun _ -> (e, v) :: l)
     (fun _ -> (k, w) :: (alist_add e v rest))
     (sym_expr_cmp e k))

(** val alist_remove :
    sym_expr -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list **)

let rec alist_remove e l = match l with
| [] -> []
| p :: rest ->
  let (k, w) = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> rest)
     (fun _ -> l)
     (fun _ -> (k, w) :: (alist_remove e rest))
     (sym_expr_cmp e k))

type dep_bucket = (sym_expr * zone) list

type dep_map = dep_bucket ptree

(** val dep_empty : dep_map **)

let dep_empty =
  pt_empty

(** val dep_find : sym_expr -> dep_map -> zone option **)

let dep_find e dm =
  match pt_find (sym_expr_hash e) dm with
  | Some b -> alist_find e b
  | None -> None

(** val dep_add_hc :
    (dep_map -> dep_map) -> sym_expr -> zone -> dep_map -> dep_map **)

let dep_add_hc intern e z0 dm =
  pt_replace_hc intern (fun ob -> Some
    (match ob with
     | Some b -> alist_add e z0 b
     | None -> (e, z0) :: []))
    (sym_expr_hash e) dm

(** val dep_add : sym_expr -> zone -> dep_map -> dep_map **)

let dep_add e z0 dm =
  dep_add_hc (fun x -> x) e z0 dm

(** val dep_remove_hc :
    (dep_map -> dep_map) -> sym_expr -> dep_map -> dep_map **)

let dep_remove_hc intern e dm =
  pt_replace_hc intern (fun ob ->
    match ob with
    | Some b ->
      (match alist_remove e b with
       | [] -> None
       | p :: l -> Some (p :: l))
    | None -> None) (sym_expr_hash e) dm

(** val dep_remove : sym_expr -> dep_map -> dep_map **)

let dep_remove e dm =
  dep_remove_hc (fun x -> x) e dm

(** val dep_bucket_eqb : dep_bucket -> dep_bucket -> bool **)

let rec dep_bucket_eqb b1 b2 =
  match b1 with
  | [] -> (match b2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: r1 ->
    let (e1, z1) = p in
    (match b2 with
     | [] -> false
     | p0 :: r2 ->
       let (e2, z2) = p0 in
       (&&) ((&&) (sym_expr_eqb e1 e2) (zone_eqb z1 z2))
         (dep_bucket_eqb r1 r2))

(** val dep_merge_sorted : dep_bucket -> dep_bucket -> dep_bucket **)

let rec dep_merge_sorted l1 l2 =
  match l1 with
  | [] -> l2
  | p :: r1 ->
    let (e1, z1) = p in
    let rec aux m2 = match m2 with
    | [] -> l1
    | p0 :: r2 ->
      let (e2, z2) = p0 in
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> (e1, z1) :: (dep_merge_sorted r1 r2))
         (fun _ -> (e1, z1) :: (dep_merge_sorted r1 m2))
         (fun _ -> (e2, z2) :: (aux r2))
         (sym_expr_cmp e1 e2))
    in aux l2

(** val dep_bindings : dep_map -> (sym_expr * zone) list **)

let dep_bindings dm =
  pt_fold (fun _ -> dep_merge_sorted) dm []

(** val expr_deps : dep_map -> sym_expr -> zone **)

let rec expr_deps dm e = match e with
| ELVar (_, _, _) -> (match dep_find e dm with
                      | Some z0 -> z0
                      | None -> z_top)
| ELMem (ptr, _, _) ->
  let z_cell = match dep_find e dm with
               | Some z0 -> z0
               | None -> z_top in
  z_join z_cell (expr_deps dm ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_deps dm ptr
   | _ -> z_bottom)
| EUnOp (_, e1, _) -> expr_deps dm e1
| EBinOp (_, e1, e2, _) -> z_join (expr_deps dm e1) (expr_deps dm e2)
| ECast (_, e1) -> expr_deps dm e1
| _ -> z_bottom

type eq_class = sym_expr list

type eq_bucket = (sym_expr * eq_class) list

type eq_set = eq_bucket ptree

(** val eqs_find : sym_expr -> eq_set -> eq_class option **)

let eqs_find e s =
  match pt_find (sym_expr_hash e) s with
  | Some b -> alist_find e b
  | None -> None

type rev_map = sym_expr list ptree

type eq_rev_index = { eri_by_base : rev_map; eri_top : sym_expr list }

type eq_hc_hooks = { hc_intern_eqs : (eq_set -> eq_set);
                     hc_fast_eq_eqs : (eq_set -> eq_set -> bool);
                     hc_val_eq_eqs : (eq_bucket -> eq_bucket -> bool);
                     hc_intern_dep : (dep_map -> dep_map);
                     hc_fast_eq_dep : (dep_map -> dep_map -> bool);
                     hc_val_eq_dep : (dep_bucket -> dep_bucket -> bool);
                     hc_intern_rev : (rev_map -> rev_map);
                     hc_fast_eq_rev : (rev_map -> rev_map -> bool);
                     hc_val_eq_rev : (sym_expr list -> sym_expr list -> bool);
                     hc_intern_zone : (zone -> zone);
                     hc_fast_eq_zone : (zone -> zone -> bool) }

(** val eq_hc_default : eq_hc_hooks **)

let eq_hc_default =
  { hc_intern_eqs = (fun t -> t); hc_fast_eq_eqs = (fun _ _ -> false);
    hc_val_eq_eqs = (fun _ _ -> false); hc_intern_dep = (fun t -> t);
    hc_fast_eq_dep = (fun _ _ -> false); hc_val_eq_dep = (fun _ _ -> false);
    hc_intern_rev = (fun t -> t); hc_fast_eq_rev = (fun _ _ -> false);
    hc_val_eq_rev = (fun _ _ -> false); hc_intern_zone = (fun z0 -> z0);
    hc_fast_eq_zone = (fun _ _ -> false) }

type eq_domain_state = { eds_eqs : eq_set; eds_deps : dep_map;
                         eds_modified : zone; eds_rev : eq_rev_index }

(** val to_trivial_class : sym_expr list -> eq_class trivial **)

let to_trivial_class l = match l with
| [] -> Trivial
| _ :: l0 -> (match l0 with
              | [] -> Trivial
              | _ :: _ -> NonTrivial l)

(** val eq_pair : sym_expr -> sym_expr -> eq_class trivial **)

let eq_pair e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> Trivial)
    (fun _ -> NonTrivial (e1 :: (e2 :: [])))
    (fun _ -> NonTrivial (e2 :: (e1 :: [])))
    (sym_expr_cmp e1 e2)

(** val eq_mem : sym_expr -> eq_class -> bool **)

let rec eq_mem e = function
| [] -> false
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> true)
     (fun _ -> false)
     (fun _ -> eq_mem e rest)
     (sym_expr_cmp e x))

(** val eq_add : sym_expr -> eq_class -> eq_class **)

let rec eq_add e c = match c with
| [] -> e :: []
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> c)
     (fun _ -> e :: c)
     (fun _ -> x :: (eq_add e rest))
     (sym_expr_cmp e x))

(** val eq_remove_raw : sym_expr -> eq_class -> sym_expr list **)

let rec eq_remove_raw e c = match c with
| [] -> []
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> rest)
     (fun _ -> c)
     (fun _ -> x :: (eq_remove_raw e rest))
     (sym_expr_cmp e x))

(** val eq_remove : sym_expr -> eq_class -> eq_class trivial **)

let eq_remove e c =
  to_trivial_class (eq_remove_raw e c)

(** val eq_union : eq_class -> eq_class -> eq_class **)

let rec eq_union c1 c2 =
  match c1 with
  | [] -> c2
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> c1
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> x :: (eq_union r1 r2))
         (fun _ -> x :: (eq_union r1 l2))
         (fun _ -> y :: (aux r2))
         (sym_expr_cmp x y))
    in aux c2

(** val eq_inter_raw : eq_class -> eq_class -> sym_expr list **)

let rec eq_inter_raw c1 c2 =
  match c1 with
  | [] -> []
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> []
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> x :: (eq_inter_raw r1 r2))
         (fun _ -> eq_inter_raw r1 l2)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_inter : eq_class -> eq_class -> eq_class trivial **)

let eq_inter c1 c2 =
  to_trivial_class (eq_inter_raw c1 c2)

(** val eq_intersects : eq_class -> eq_class -> bool **)

let rec eq_intersects c1 c2 =
  match c1 with
  | [] -> false
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> false
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> true)
         (fun _ -> eq_intersects r1 l2)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_subset : eq_class -> eq_class -> bool **)

let rec eq_subset c1 c2 =
  match c1 with
  | [] -> true
  | x :: r1 ->
    let rec aux = function
    | [] -> false
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> eq_subset r1 r2)
         (fun _ -> false)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_equal : eq_class -> eq_class -> bool **)

let rec eq_equal c1 c2 =
  match c1 with
  | [] -> (match c2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: r1 ->
    (match c2 with
     | [] -> false
     | y :: r2 -> (&&) (sym_expr_eqb x y) (eq_equal r1 r2))

(** val eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial **)

let eq_filter p c =
  to_trivial_class (filter p c)

(** val eq_choose : eq_class -> sym_expr option **)

let eq_choose = function
| [] -> None
| x :: _ -> Some x

(** val eq_cardinal : eq_class -> int **)

let eq_cardinal =
  length

(** val eqs_put_hc :
    (eq_set -> eq_set) -> sym_expr -> eq_class -> eq_set -> eq_set **)

let eqs_put_hc intern e c s =
  pt_replace_hc intern (fun ob -> Some
    (match ob with
     | Some b -> alist_add e c b
     | None -> (e, c) :: []))
    (sym_expr_hash e) s

(** val eqs_del_hc : (eq_set -> eq_set) -> sym_expr -> eq_set -> eq_set **)

let eqs_del_hc intern e s =
  pt_replace_hc intern (fun ob ->
    match ob with
    | Some b ->
      (match alist_remove e b with
       | [] -> None
       | p :: l -> Some (p :: l))
    | None -> None) (sym_expr_hash e) s

(** val eqs_put_class_hc :
    (eq_set -> eq_set) -> sym_expr list -> eq_class -> eq_set -> eq_set **)

let eqs_put_class_hc intern keys c s =
  fold_left (fun acc x -> eqs_put_hc intern x c acc) keys s

(** val eqs_del_list_hc :
    (eq_set -> eq_set) -> sym_expr list -> eq_set -> eq_set **)

let eqs_del_list_hc intern keys s =
  fold_left (fun acc x -> eqs_del_hc intern x acc) keys s

(** val eq_bucket_eqb : eq_bucket -> eq_bucket -> bool **)

let rec eq_bucket_eqb b1 b2 =
  match b1 with
  | [] -> (match b2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: r1 ->
    let (e1, c1) = p in
    (match b2 with
     | [] -> false
     | p0 :: r2 ->
       let (e2, c2) = p0 in
       (&&) ((&&) (sym_expr_eqb e1 e2) (eq_equal c1 c2)) (eq_bucket_eqb r1 r2))

(** val eq_bucket_subset : eq_bucket -> eq_bucket -> bool **)

let rec eq_bucket_subset b1 b2 =
  match b1 with
  | [] -> true
  | p :: r1 ->
    let (e1, c1) = p in
    let rec aux = function
    | [] -> false
    | p0 :: r2 ->
      let (e2, c2) = p0 in
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> (&&) (eq_subset c1 c2) (eq_bucket_subset r1 r2))
         (fun _ -> false)
         (fun _ -> aux r2)
         (sym_expr_cmp e1 e2))
    in aux b2

(** val eq_bucket_subset_idem : eq_bucket -> eq_bucket -> bool **)

let eq_bucket_subset_idem b1 b2 =
  (||) (eq_bucket_eqb b1 b2) (eq_bucket_subset b1 b2)

(** val eq_bucket_inter_raw : eq_bucket -> eq_bucket -> eq_bucket **)

let rec eq_bucket_inter_raw b1 b2 =
  match b1 with
  | [] -> []
  | p :: r1 ->
    let (e1, c1) = p in
    let rec aux m2 = match m2 with
    | [] -> []
    | p0 :: r2 ->
      let (e2, c2) = p0 in
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ ->
         match eq_inter c1 c2 with
         | Trivial -> eq_bucket_inter_raw r1 r2
         | NonTrivial c -> (e1, c) :: (eq_bucket_inter_raw r1 r2))
         (fun _ -> eq_bucket_inter_raw r1 m2)
         (fun _ -> aux r2)
         (sym_expr_cmp e1 e2))
    in aux b2

(** val eq_bucket_inter : eq_bucket -> eq_bucket -> eq_bucket option **)

let eq_bucket_inter b1 b2 =
  match eq_bucket_inter_raw b1 b2 with
  | [] -> None
  | p :: l -> Some (p :: l)

(** val eq_bucket_inter_idem : eq_bucket -> eq_bucket -> eq_bucket option **)

let eq_bucket_inter_idem b1 b2 =
  if eq_bucket_eqb b1 b2 then Some b1 else eq_bucket_inter b1 b2

(** val eq_bucket_filter_raw :
    (sym_expr -> bool) -> eq_bucket -> eq_bucket **)

let rec eq_bucket_filter_raw p = function
| [] -> []
| p0 :: r ->
  let (e, c) = p0 in
  if p e
  then (match eq_filter p c with
        | Trivial -> eq_bucket_filter_raw p r
        | NonTrivial c' -> (e, c') :: (eq_bucket_filter_raw p r))
  else eq_bucket_filter_raw p r

(** val eq_bucket_filter :
    (sym_expr -> bool) -> eq_bucket -> eq_bucket option **)

let eq_bucket_filter p b =
  match eq_bucket_filter_raw p b with
  | [] -> None
  | p0 :: l -> Some (p0 :: l)

(** val classes_insert : eq_class -> eq_class list -> eq_class list **)

let rec classes_insert c acc = match acc with
| [] -> c :: []
| c' :: rest ->
  if eq_equal c c'
  then acc
  else (match c with
        | [] -> c :: (c' :: rest)
        | h :: _ ->
          (match c' with
           | [] -> c :: (c' :: rest)
           | h' :: _ ->
             ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                (fun _ -> c :: (c' :: rest))
                (fun _ -> c :: (c' :: rest))
                (fun _ -> c' :: (classes_insert c rest))
                (sym_expr_cmp h h'))))

(** val eqs_classes : eq_set -> eq_class list **)

let eqs_classes s =
  pt_fold (fun _ b acc ->
    fold_left (fun a ec -> classes_insert (snd ec) a) b acc) s []

(** val eqs_empty : eq_set **)

let eqs_empty =
  pt_empty

(** val eqs_is_empty : eq_set -> bool **)

let eqs_is_empty =
  pt_is_empty

(** val eqs_contains : sym_expr -> eq_set -> bool **)

let eqs_contains e s =
  match eqs_find e s with
  | Some _ -> true
  | None -> false

(** val eqs_mem : eq_class -> eq_set -> bool **)

let eqs_mem target s =
  match target with
  | [] -> true
  | h :: _ ->
    (match eqs_find h s with
     | Some c -> eq_subset target c
     | None -> false)

(** val eqs_collect_merged :
    sym_expr list -> eq_set -> eq_class -> eq_class **)

let rec eqs_collect_merged keys s acc =
  match keys with
  | [] -> acc
  | x :: rest ->
    (match eqs_find x s with
     | Some cx -> eqs_collect_merged rest s (eq_union acc cx)
     | None -> eqs_collect_merged rest s acc)

(** val eqs_add_class_hc : eq_hc_hooks -> eq_class -> eq_set -> eq_set **)

let eqs_add_class_hc h c s =
  let merged = eqs_collect_merged c s c in
  eqs_put_class_hc h.hc_intern_eqs merged merged s

(** val eqs_unite_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> eq_set -> eq_set **)

let eqs_unite_hc h e1 e2 s =
  match eq_pair e1 e2 with
  | Trivial -> s
  | NonTrivial c ->
    (match eqs_find e1 s with
     | Some c1 -> if eq_mem e2 c1 then s else eqs_add_class_hc h c s
     | None -> eqs_add_class_hc h c s)

(** val eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set **)

let eqs_unite e1 e2 s =
  eqs_unite_hc eq_hc_default e1 e2 s

(** val eqs_diff_for_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set **)

let eqs_diff_for_union_hc h s1 s2 =
  pt_generic_merge_hc h.hc_intern_eqs (fun a b ->
    if h.hc_fast_eq_eqs a b then Some Empty else None) (fun t -> t) (fun _ ->
    Empty) (fun _ b1 b2 ->
    if (||) (h.hc_val_eq_eqs b1 b2) (eq_bucket_eqb b1 b2)
    then None
    else Some b1) s1 s2

(** val eqs_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set **)

let eqs_union_hc h s1 s2 =
  if h.hc_fast_eq_eqs s1 s2
  then s2
  else if eqs_is_empty s1
       then s2
       else if eqs_is_empty s2
            then s1
            else let diff_s1 = eqs_diff_for_union_hc h s1 s2 in
                 pt_fold (fun _ b acc ->
                   fold_left (fun a ec ->
                     let (e, c) = ec in
                     (match c with
                      | [] -> a
                      | h0 :: _ ->
                        if sym_expr_eqb e h0
                        then eqs_add_class_hc h c a
                        else a))
                     b acc)
                   diff_s1 s2

(** val eqs_union : eq_set -> eq_set -> eq_set **)

let eqs_union s1 s2 =
  eqs_union_hc eq_hc_default s1 s2

(** val eqs_inter_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set **)

let eqs_inter_hc h s1 s2 =
  pt_inter_hc h.hc_intern_eqs h.hc_fast_eq_eqs h.hc_val_eq_eqs (fun _ ->
    eq_bucket_inter_idem) s1 s2

(** val eqs_inter : eq_set -> eq_set -> eq_set **)

let eqs_inter s1 s2 =
  eqs_inter_hc eq_hc_default s1 s2

(** val eqs_subset_fast :
    (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set
    -> eq_set -> bool **)

let eqs_subset_fast fast_eq val_fast_eq s1 s2 =
  pt_is_included fast_eq val_fast_eq eq_bucket_subset_idem s1 s2

(** val eqs_subset : eq_set -> eq_set -> bool **)

let eqs_subset s1 s2 =
  eqs_subset_fast (fun _ _ -> false) (fun _ _ -> false) s1 s2

(** val eqs_equal_fast :
    (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set
    -> eq_set -> bool **)

let eqs_equal_fast fast_eq val_fast_eq s1 s2 =
  pt_equal fast_eq val_fast_eq eq_bucket_eqb s1 s2

(** val eqs_equal : eq_set -> eq_set -> bool **)

let eqs_equal s1 s2 =
  eqs_equal_fast (fun _ _ -> false) (fun _ _ -> false) s1 s2

(** val eqs_remove_found_tracked_hc :
    eq_hc_hooks -> sym_expr -> eq_class -> eq_set -> eq_set * sym_expr list **)

let eqs_remove_found_tracked_hc h e c s =
  match eq_remove e c with
  | Trivial -> ((eqs_del_list_hc h.hc_intern_eqs c s), c)
  | NonTrivial c' ->
    ((eqs_put_class_hc h.hc_intern_eqs c' c' (eqs_del_hc h.hc_intern_eqs e s)),
      (e :: []))

(** val eqs_remove_expr_tracked_hc :
    eq_hc_hooks -> sym_expr -> eq_set -> eq_set * sym_expr list **)

let eqs_remove_expr_tracked_hc h e s =
  match eqs_find e s with
  | Some c -> eqs_remove_found_tracked_hc h e c s
  | None -> (s, [])

(** val eqs_remove_expr_hc : eq_hc_hooks -> sym_expr -> eq_set -> eq_set **)

let eqs_remove_expr_hc h e s =
  fst (eqs_remove_expr_tracked_hc h e s)

(** val eqs_remove_expr : sym_expr -> eq_set -> eq_set **)

let eqs_remove_expr e s =
  eqs_remove_expr_hc eq_hc_default e s

(** val eqs_filter_exprs_hc :
    eq_hc_hooks -> (sym_expr -> bool) -> eq_set -> eq_set **)

let eqs_filter_exprs_hc h p s =
  pt_filter_map_hc h.hc_intern_eqs (fun _ b -> eq_bucket_filter p b) s

(** val eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set **)

let eqs_filter_exprs p s =
  eqs_filter_exprs_hc eq_hc_default p s

(** val eqs_kill_zone_hc :
    eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_set **)

let eqs_kill_zone_hc h dm z0 s =
  eqs_filter_exprs_hc h (fun e -> negb (z_intersects (expr_deps dm e) z0)) s

(** val eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set **)

let eqs_kill_zone dm z0 s =
  eqs_kill_zone_hc eq_hc_default dm z0 s

(** val eqs_cardinal : eq_set -> int **)

let eqs_cardinal s =
  length (eqs_classes s)

(** val eqs_choose_set : eq_set -> eq_class option **)

let eqs_choose_set s =
  match pt_min_binding s with
  | Some p ->
    let (_, e) = p in
    (match e with
     | [] -> None
     | p0 :: _ -> let (_, c) = p0 in Some c)
  | None -> None

(** val rev_empty : eq_rev_index **)

let rev_empty =
  { eri_by_base = pt_empty; eri_top = [] }

(** val rev_add_base_hc :
    eq_hc_hooks -> sym_expr -> base_id0 -> rev_map -> rev_map **)

let rev_add_base_hc h e b m =
  pt_replace_hc h.hc_intern_rev (fun ol -> Some
    (match ol with
     | Some l -> eq_add e l
     | None -> e :: []))
    b m

(** val rev_add_expr_hc :
    eq_hc_hooks -> dep_map -> sym_expr -> eq_rev_index -> eq_rev_index **)

let rev_add_expr_hc h dm e rev =
  match z_get_bases (expr_deps dm e) with
  | BSTop ->
    { eri_by_base = rev.eri_by_base; eri_top = (eq_add e rev.eri_top) }
  | BSFin bs ->
    { eri_by_base =
      (fold_left (fun acc b -> rev_add_base_hc h e b acc) bs rev.eri_by_base);
      eri_top = rev.eri_top }

(** val rev_remove_base_hc :
    eq_hc_hooks -> sym_expr -> base_id0 -> rev_map -> rev_map **)

let rev_remove_base_hc h e b m =
  pt_replace_hc h.hc_intern_rev (fun ol ->
    match ol with
    | Some l ->
      (match eq_remove_raw e l with
       | [] -> None
       | s :: l0 -> Some (s :: l0))
    | None -> None) b m

(** val rev_remove_expr_hc :
    eq_hc_hooks -> dep_map -> sym_expr -> eq_rev_index -> eq_rev_index **)

let rev_remove_expr_hc h dm e rev =
  let top' =
    match rev.eri_top with
    | [] -> []
    | s :: l -> eq_remove_raw e (s :: l)
  in
  let by_base' =
    match z_get_bases (expr_deps dm e) with
    | BSTop -> rev.eri_by_base
    | BSFin bs ->
      fold_left (fun acc b -> rev_remove_base_hc h e b acc) bs rev.eri_by_base
  in
  { eri_by_base = by_base'; eri_top = top' }

(** val rev_build_hc : eq_hc_hooks -> eq_set -> dep_map -> eq_rev_index **)

let rev_build_hc h eqs dm =
  pt_fold (fun _ b acc ->
    fold_left (fun a ec -> rev_add_expr_hc h dm (fst ec) a) b acc) eqs
    rev_empty

(** val rev_build : eq_set -> dep_map -> eq_rev_index **)

let rev_build eqs dm =
  rev_build_hc eq_hc_default eqs dm

(** val kill_cands_hc :
    eq_hc_hooks -> dep_map -> zone -> sym_expr list -> (eq_set * eq_rev_index)
    -> eq_set * eq_rev_index **)

let rec kill_cands_hc h dm z0 cands st =
  match cands with
  | [] -> st
  | e :: rest ->
    let (eqs, rev) = st in
    if eqs_is_empty eqs
    then (eqs_empty, rev_empty)
    else (match eqs_find e eqs with
          | Some c ->
            if z_intersects (expr_deps dm e) z0
            then let (eqs1, dropped) = eqs_remove_found_tracked_hc h e c eqs
                 in
                 if eqs_is_empty eqs1
                 then (eqs_empty, rev_empty)
                 else let rev1 =
                        fold_left (fun r x -> rev_remove_expr_hc h dm x r)
                          dropped rev
                      in
                      kill_cands_hc h dm z0 rest (eqs1, rev1)
            else kill_cands_hc h dm z0 rest st
          | None -> kill_cands_hc h dm z0 rest st)

(** val kill_bases_hc :
    eq_hc_hooks -> dep_map -> zone -> rev_map -> base_id0 list ->
    (eq_set * eq_rev_index) -> eq_set * eq_rev_index **)

let rec kill_bases_hc h dm z0 by_base0 bs st =
  match bs with
  | [] -> st
  | b :: rest ->
    let (eqs, _) = st in
    if eqs_is_empty eqs
    then (eqs_empty, rev_empty)
    else (match pt_find b by_base0 with
          | Some cands ->
            kill_bases_hc h dm z0 by_base0 rest
              (kill_cands_hc h dm z0 cands st)
          | None -> kill_bases_hc h dm z0 by_base0 rest st)

(** val kill_zmap_hc :
    eq_hc_hooks -> dep_map -> zone -> rev_map -> (base_id0 * int_intervals)
    list -> (eq_set * eq_rev_index) -> eq_set * eq_rev_index **)

let rec kill_zmap_hc h dm z0 by_base0 m st =
  match m with
  | [] -> st
  | p :: rest ->
    let (b, _) = p in
    let (eqs, _) = st in
    if eqs_is_empty eqs
    then (eqs_empty, rev_empty)
    else (match pt_find b by_base0 with
          | Some cands ->
            kill_zmap_hc h dm z0 by_base0 rest
              (kill_cands_hc h dm z0 cands st)
          | None -> kill_zmap_hc h dm z0 by_base0 rest st)

(** val eqs_kill_zone_indexed_hc :
    eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_rev_index ->
    eq_set * eq_rev_index **)

let eqs_kill_zone_indexed_hc h dm z0 s rev =
  if eqs_is_empty s
  then (eqs_empty, rev_empty)
  else (match z0 with
        | ZTop (bs0, _) ->
          (match bs0 with
           | BSTop ->
             let eqs' = eqs_kill_zone_hc h dm z0 s in
             let rev' =
               if eqs_is_empty eqs' then rev_empty else rev_build_hc h eqs' dm
             in
             (eqs', rev')
           | BSFin bs ->
             let st0 =
               match rev.eri_top with
               | [] -> (s, rev)
               | s0 :: l -> kill_cands_hc h dm z0 (s0 :: l) (s, rev)
             in
             kill_bases_hc h dm z0 rev.eri_by_base bs st0)
        | ZMap m ->
          (match m with
           | [] -> (s, rev)
           | _ :: _ ->
             let st0 =
               match rev.eri_top with
               | [] -> (s, rev)
               | s0 :: l -> kill_cands_hc h dm z0 (s0 :: l) (s, rev)
             in
             kill_zmap_hc h dm z0 rev.eri_by_base m st0))

(** val eqs_kill_zone_indexed :
    dep_map -> zone -> eq_set -> eq_rev_index -> eq_set * eq_rev_index **)

let eqs_kill_zone_indexed dm z0 s rev =
  eqs_kill_zone_indexed_hc eq_hc_default dm z0 s rev

(** val dep_bucket_join_raw : dep_bucket -> dep_bucket -> dep_bucket **)

let rec dep_bucket_join_raw b1 b2 =
  match b1 with
  | [] -> []
  | p :: r1 ->
    let (e1, z1) = p in
    let rec aux m2 = match m2 with
    | [] -> []
    | p0 :: r2 ->
      let (e2, z2) = p0 in
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ ->
         let z0 = if zone_eqb z1 z2 then z1 else z_join z1 z2 in
         (e1, z0) :: (dep_bucket_join_raw r1 r2))
         (fun _ -> dep_bucket_join_raw r1 m2)
         (fun _ -> aux r2)
         (sym_expr_cmp e1 e2))
    in aux b2

(** val dep_bucket_join : dep_bucket -> dep_bucket -> dep_bucket option **)

let dep_bucket_join b1 b2 =
  match dep_bucket_join_raw b1 b2 with
  | [] -> None
  | p :: l -> Some (p :: l)

(** val dep_bucket_join_idem :
    dep_bucket -> dep_bucket -> dep_bucket option **)

let dep_bucket_join_idem b1 b2 =
  if dep_bucket_eqb b1 b2 then Some b1 else dep_bucket_join b1 b2

(** val dep_join_hc : eq_hc_hooks -> dep_map -> dep_map -> dep_map **)

let dep_join_hc h dm1 dm2 =
  pt_inter_hc h.hc_intern_dep h.hc_fast_eq_dep h.hc_val_eq_dep (fun _ ->
    dep_bucket_join_idem) dm1 dm2

(** val dep_join : dep_map -> dep_map -> dep_map **)

let dep_join dm1 dm2 =
  dep_join_hc eq_hc_default dm1 dm2

(** val rev_bucket_union_idem :
    sym_expr list -> sym_expr list -> sym_expr list **)

let rev_bucket_union_idem l1 l2 =
  if eq_equal l1 l2 then l1 else eq_union l1 l2

(** val rev_filter_live : eq_set -> sym_expr list -> sym_expr list option **)

let rev_filter_live eqs l =
  match filter (fun e -> eqs_contains e eqs) l with
  | [] -> None
  | s :: l0 -> Some (s :: l0)

(** val rev_join_hc :
    eq_hc_hooks -> eq_set -> eq_rev_index -> eq_rev_index -> eq_rev_index **)

let rev_join_hc h eqs' r1 r2 =
  if eqs_is_empty eqs'
  then rev_empty
  else let top' =
         match r1.eri_top with
         | [] ->
           (match r2.eri_top with
            | [] -> []
            | s :: l ->
              eq_union (filter (fun e -> eqs_contains e eqs') [])
                (filter (fun e -> eqs_contains e eqs') (s :: l)))
         | s :: l ->
           eq_union (filter (fun e -> eqs_contains e eqs') (s :: l))
             (filter (fun e -> eqs_contains e eqs') r2.eri_top)
       in
       let by_base' =
         pt_generic_merge_hc h.hc_intern_rev (fun a b ->
           if h.hc_fast_eq_rev a b then Some a else None)
           (pt_filter_map_hc h.hc_intern_rev (fun _ l ->
             rev_filter_live eqs' l))
           (pt_filter_map_hc h.hc_intern_rev (fun _ l ->
             rev_filter_live eqs' l))
           (fun _ l1 l2 ->
           if (||) (h.hc_val_eq_rev l1 l2) (eq_equal l1 l2)
           then Some l1
           else rev_filter_live eqs' (eq_union l1 l2)) r1.eri_by_base
           r2.eri_by_base
       in
       { eri_by_base = by_base'; eri_top = top' }

(** val rev_union_hc :
    eq_hc_hooks -> eq_rev_index -> eq_rev_index -> eq_rev_index **)

let rev_union_hc h r1 r2 =
  { eri_by_base =
    (pt_join_hc h.hc_intern_rev h.hc_fast_eq_rev h.hc_val_eq_rev (fun _ ->
      rev_bucket_union_idem) r1.eri_by_base r2.eri_by_base);
    eri_top = (eq_union r1.eri_top r2.eri_top) }

(** val rev_add_from_eqs_hc :
    eq_hc_hooks -> dep_map -> eq_set -> eq_rev_index -> eq_rev_index **)

let rev_add_from_eqs_hc h dm diff_eqs rev =
  pt_fold (fun _ b acc ->
    fold_left (fun a ec -> rev_add_expr_hc h dm (fst ec) a) b acc) diff_eqs
    rev

(** val state_make : eq_set -> dep_map -> zone -> eq_domain_state **)

let state_make eqs deps modified =
  { eds_eqs = eqs; eds_deps = deps; eds_modified = modified; eds_rev =
    (rev_build_hc eq_hc_default eqs deps) }

(** val eqd_empty : eq_domain_state **)

let eqd_empty =
  { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = z_bottom;
    eds_rev = rev_empty }

(** val eqd_top : eq_domain_state **)

let eqd_top =
  { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = z_top; eds_rev =
    rev_empty }

(** val eqd_kill_zone_hc :
    eq_hc_hooks -> kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_kill_zone_hc h kt z0 s =
  let mod' =
    match kt with
    | KModified ->
      if h.hc_fast_eq_zone s.eds_modified z0
      then s.eds_modified
      else h.hc_intern_zone (z_join s.eds_modified z0)
    | KDeleted -> s.eds_modified
  in
  let (eqs', rev') =
    eqs_kill_zone_indexed_hc h s.eds_deps z0 s.eds_eqs s.eds_rev
  in
  { eds_eqs = eqs'; eds_deps = s.eds_deps; eds_modified = mod'; eds_rev =
  rev' }

(** val eqd_kill_zone :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_kill_zone kt z0 s =
  eqd_kill_zone_hc eq_hc_default kt z0 s

(** val eqd_is_included_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> bool **)

let eqd_is_included_hc h s1 s2 =
  (&&)
    (eqs_subset_fast h.hc_fast_eq_eqs h.hc_val_eq_eqs s2.eds_eqs s1.eds_eqs)
    ((||) (h.hc_fast_eq_zone s1.eds_modified s2.eds_modified)
      (z_is_included s1.eds_modified s2.eds_modified))

(** val eqd_is_included : eq_domain_state -> eq_domain_state -> bool **)

let eqd_is_included s1 s2 =
  eqd_is_included_hc eq_hc_default s1 s2

(** val eqd_prune_empty_deps : eq_domain_state -> eq_domain_state **)

let eqd_prune_empty_deps s =
  if eqs_is_empty s.eds_eqs
  then { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified =
         s.eds_modified; eds_rev = rev_empty }
  else s

(** val eqd_join_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_join_hc h s1 s2 =
  let eqs' = eqs_inter_hc h s1.eds_eqs s2.eds_eqs in
  let mod' =
    if h.hc_fast_eq_zone s1.eds_modified s2.eds_modified
    then s1.eds_modified
    else h.hc_intern_zone (z_join s1.eds_modified s2.eds_modified)
  in
  if eqs_is_empty eqs'
  then { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = mod';
         eds_rev = rev_empty }
  else let dm' = dep_join_hc h s1.eds_deps s2.eds_deps in
       let rev' =
         if (&&) (h.hc_fast_eq_eqs s1.eds_eqs s2.eds_eqs)
              (h.hc_fast_eq_dep s1.eds_deps s2.eds_deps)
         then s1.eds_rev
         else rev_join_hc h eqs' s1.eds_rev s2.eds_rev
       in
       { eds_eqs = eqs'; eds_deps = dm'; eds_modified = mod'; eds_rev = rev' }

(** val eqd_join : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_join s1 s2 =
  eqd_join_hc eq_hc_default s1 s2

(** val eqd_widen_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_widen_hc =
  eqd_join_hc

(** val eqd_widen : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_widen =
  eqd_join

(** val eqd_narrow_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_narrow_hc h s1 s2 =
  let eqs' = eqs_union_hc h s1.eds_eqs s2.eds_eqs in
  let mod' =
    if h.hc_fast_eq_zone s1.eds_modified s2.eds_modified
    then s1.eds_modified
    else h.hc_intern_zone (z_narrow s1.eds_modified s2.eds_modified)
  in
  let rev' =
    if (||) (h.hc_fast_eq_eqs s1.eds_eqs s2.eds_eqs) (eqs_is_empty s2.eds_eqs)
    then s1.eds_rev
    else rev_add_from_eqs_hc h s1.eds_deps
           (eqs_diff_for_union_hc h s2.eds_eqs s1.eds_eqs) s1.eds_rev
  in
  { eds_eqs = eqs'; eds_deps = s1.eds_deps; eds_modified = mod'; eds_rev =
  rev' }

(** val eqd_narrow : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_narrow s1 s2 =
  eqd_narrow_hc eq_hc_default s1 s2

(** val eqd_concat_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_concat_hc h pre post =
  let pre_k = eqd_kill_zone_hc h KDeleted post.eds_modified pre in
  let mod' =
    if h.hc_fast_eq_zone pre.eds_modified post.eds_modified
    then pre.eds_modified
    else h.hc_intern_zone (z_join pre.eds_modified post.eds_modified)
  in
  if eqs_is_empty pre_k.eds_eqs
  then if eqs_is_empty post.eds_eqs
       then { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = mod';
              eds_rev = rev_empty }
       else { eds_eqs = post.eds_eqs; eds_deps = post.eds_deps; eds_modified =
              mod'; eds_rev = post.eds_rev }
  else let eqs' = eqs_union_hc h pre_k.eds_eqs post.eds_eqs in
       let dm' = post.eds_deps in
       let rev' =
         if h.hc_fast_eq_eqs pre_k.eds_eqs post.eds_eqs
         then post.eds_rev
         else if h.hc_fast_eq_dep pre.eds_deps post.eds_deps
              then rev_union_hc h pre_k.eds_rev post.eds_rev
              else rev_add_from_eqs_hc h dm'
                     (eqs_diff_for_union_hc h pre_k.eds_eqs post.eds_eqs)
                     post.eds_rev
       in
       { eds_eqs = eqs'; eds_deps = dm'; eds_modified = mod'; eds_rev = rev' }

(** val eqd_concat : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_concat pre post =
  eqd_concat_hc eq_hc_default pre post

(** val eqd_add_dep_hc :
    eq_hc_hooks -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_add_dep_hc h lv z0 s =
  let z' = h.hc_intern_zone z0 in
  (match dep_find lv s.eds_deps with
   | Some z_old ->
     if (||) (h.hc_fast_eq_zone z_old z') (zone_eqb z_old z')
     then s
     else let dm' = dep_add_hc h.hc_intern_dep lv z' s.eds_deps in
          let rev' =
            if z_is_included z' z_old
            then s.eds_rev
            else if eqs_is_empty s.eds_eqs
                 then rev_empty
                 else (match z_get_bases z_old with
                       | BSTop -> s.eds_rev
                       | BSFin bs ->
                         (match bs with
                          | [] -> rev_build_hc h s.eds_eqs dm'
                          | b0 :: _ ->
                            (match pt_find b0 s.eds_rev.eri_by_base with
                             | Some cands ->
                               fold_left (fun r e ->
                                 rev_add_expr_hc h dm' e r) cands s.eds_rev
                             | None -> s.eds_rev)))
          in
          { eds_eqs = s.eds_eqs; eds_deps = dm'; eds_modified =
          s.eds_modified; eds_rev = rev' }
   | None ->
     let dm' = dep_add_hc h.hc_intern_dep lv z' s.eds_deps in
     { eds_eqs = s.eds_eqs; eds_deps = dm'; eds_modified = s.eds_modified;
     eds_rev = s.eds_rev })

(** val eqd_add_dep :
    sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_add_dep lv z0 s =
  eqd_add_dep_hc eq_hc_default lv z0 s

(** val eqd_unite_state_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> eq_domain_state -> eq_domain_state **)

let eqd_unite_state_hc h e1 e2 s =
  match eq_pair e1 e2 with
  | Trivial -> s
  | NonTrivial c ->
    (match eqs_find e1 s.eds_eqs with
     | Some c1 ->
       if eq_mem e2 c1
       then s
       else let eqs' = eqs_add_class_hc h c s.eds_eqs in
            let rev' =
              match eqs_find e2 s.eds_eqs with
              | Some _ -> s.eds_rev
              | None -> rev_add_expr_hc h s.eds_deps e2 s.eds_rev
            in
            { eds_eqs = eqs'; eds_deps = s.eds_deps; eds_modified =
            s.eds_modified; eds_rev = rev' }
     | None ->
       let eqs' = eqs_add_class_hc h c s.eds_eqs in
       let rev1 =
         match eqs_find e2 s.eds_eqs with
         | Some _ -> s.eds_rev
         | None -> rev_add_expr_hc h s.eds_deps e2 s.eds_rev
       in
       let rev' = rev_add_expr_hc h s.eds_deps e1 rev1 in
       { eds_eqs = eqs'; eds_deps = s.eds_deps; eds_modified = s.eds_modified;
       eds_rev = rev' })

(** val lval_indirect_deps : dep_map -> sym_expr -> zone **)

let lval_indirect_deps dm = function
| ELMem (ptr, _, _) -> expr_deps dm ptr
| _ -> z_bottom

(** val eqd_assign_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> zone -> eq_domain_state ->
    eq_domain_state **)

let eqd_assign_hc h lv e write_zone s =
  let s_killed = eqd_kill_zone_hc h KModified write_zone s in
  let dm = s.eds_deps in
  let can_unite =
    (&&)
      ((&&)
        ((&&)
          ((&&) ((&&) (is_lval lv) (negb (expr_is_volatile lv)))
            (negb (expr_is_volatile e)))
          (scalar_ty_eqb (expr_ty lv) (expr_ty e)))
        (negb (z_intersects (expr_deps dm e) write_zone)))
      (negb (z_intersects (lval_indirect_deps dm lv) write_zone))
  in
  if can_unite then eqd_unite_state_hc h lv e s_killed else s_killed

(** val eqd_assign :
    sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_assign lv e write_zone s =
  eqd_assign_hc eq_hc_default lv e write_zone s

(** val is_float_ty : scalar_ty -> bool **)

let is_float_ty = function
| TyFloat _ -> true
| _ -> false

(** val eqd_assume_eq_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> bool -> eq_domain_state ->
    eq_domain_state **)

let eqd_assume_eq_hc h e1 e2 no_signed_zero_conflict s =
  let ty1 = expr_ty e1 in
  let ty2 = expr_ty e2 in
  let float_ok = if is_float_ty ty1 then no_signed_zero_conflict else true in
  if (&&)
       ((&&) ((&&) (negb (expr_is_volatile e1)) (negb (expr_is_volatile e2)))
         (scalar_ty_eqb ty1 ty2))
       float_ok
  then eqd_unite_state_hc h e1 e2 s
  else s

(** val eqd_assume_eq :
    sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state **)

let eqd_assume_eq e1 e2 no_signed_zero_conflict s =
  eqd_assume_eq_hc eq_hc_default e1 e2 no_signed_zero_conflict s

(** val eqd_find_equivalents :
    sym_expr -> eq_domain_state -> sym_expr list **)

let eqd_find_equivalents e s =
  match eqs_find e s.eds_eqs with
  | Some c -> filter (fun x -> negb (sym_expr_eqb x e)) c
  | None -> []

(** val min_height_expr : sym_expr -> sym_expr list -> sym_expr **)

let rec min_height_expr best = function
| [] -> best
| x :: rest ->
  if Nat.ltb (expr_height x) (expr_height best)
  then min_height_expr x rest
  else min_height_expr best rest

(** val eqd_substitute : sym_expr -> eq_domain_state -> sym_expr **)

let eqd_substitute e s =
  match eqs_find e s.eds_eqs with
  | Some c -> min_height_expr e c
  | None -> e

(** val eqs_choose : eq_domain_state -> eq_class option **)

let eqs_choose s =
  eqs_choose_set s.eds_eqs

(** val eqd_enter_scope_hc :
    eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_enter_scope_hc h z0 s =
  eqd_kill_zone_hc h KDeleted z0 s

(** val eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state **)

let eqd_enter_scope z0 s =
  eqd_enter_scope_hc eq_hc_default z0 s

(** val eqd_leave_scope_hc :
    eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_leave_scope_hc h z0 s =
  eqd_kill_zone_hc h KDeleted z0 s

(** val eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state **)

let eqd_leave_scope z0 s =
  eqd_leave_scope_hc eq_hc_default z0 s

(** val eqd_bind_formals_hc :
    eq_hc_hooks -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state ->
    eq_domain_state **)

let rec eqd_bind_formals_hc h formals s =
  match formals with
  | [] -> s
  | p :: rest ->
    let (p0, wz) = p in
    let (formal, actual) = p0 in
    eqd_bind_formals_hc h rest (eqd_assign_hc h formal actual wz s)

(** val eqd_start_call_hc :
    eq_hc_hooks -> call_init_mode -> ((sym_expr * sym_expr) * zone) list ->
    eq_domain_state -> eq_domain_state **)

let eqd_start_call_hc h mode formals s =
  match mode with
  | CallISCaller ->
    let s0 = { eds_eqs = s.eds_eqs; eds_deps = s.eds_deps; eds_modified =
      z_bottom; eds_rev = s.eds_rev }
    in
    eqd_bind_formals_hc h formals s0
  | CallISFormals ->
    let s0 = { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified =
      z_bottom; eds_rev = rev_empty }
    in
    eqd_bind_formals_hc h formals s0
  | CallISEmpty ->
    { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified = z_bottom;
      eds_rev = rev_empty }

(** val eqd_start_call :
    call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state
    -> eq_domain_state **)

let eqd_start_call mode formals s =
  eqd_start_call_hc eq_hc_default mode formals s

(** val eqd_finalize_call_hc :
    eq_hc_hooks -> call_init_mode -> eq_domain_state -> eq_domain_state ->
    eq_domain_state **)

let eqd_finalize_call_hc h mode pre post =
  match mode with
  | CallISCaller ->
    let mod' =
      if h.hc_fast_eq_zone pre.eds_modified post.eds_modified
      then pre.eds_modified
      else h.hc_intern_zone (z_join pre.eds_modified post.eds_modified)
    in
    { eds_eqs = post.eds_eqs; eds_deps = post.eds_deps; eds_modified = mod';
    eds_rev = post.eds_rev }
  | _ -> eqd_concat_hc h pre post

(** val eqd_finalize_call :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_call mode pre post =
  eqd_finalize_call_hc eq_hc_default mode pre post

(** val z_add_all_bits : base_id0 list -> zone -> zone **)

let z_add_all_bits bases z0 =
  fold_left (fun acc b ->
    if Zarith_shim.z_leb Zarith_shim.z_zero b
    then z_join acc (z_inject b IItvTop)
    else acc) bases z0

(** val z_revert_subst : (base_id0 * base_id0) list -> zone -> zone **)

let z_revert_subst subst z0 =
  fold_left (fun acc p ->
    let (c, o) = p in
    if Zarith_shim.z_leb Zarith_shim.z_zero o
    then z_join acc (z_inject o (z_find c z0))
    else acc) subst z0

(** val eqd_start_recursive_call_hc :
    eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0
    list -> eq_domain_state -> eq_domain_state **)

let eqd_start_recursive_call_hc h mode subst withdrawal s =
  let rec_zone =
    z_add_all_bits (app (map fst subst) (app (map snd subst) withdrawal))
      z_bottom
  in
  (match mode with
   | CallISCaller ->
     let s_killed = eqd_leave_scope_hc h rec_zone s in
     { eds_eqs = s_killed.eds_eqs; eds_deps = s_killed.eds_deps;
     eds_modified = z_bottom; eds_rev = s_killed.eds_rev }
   | _ ->
     { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified = z_bottom;
       eds_rev = rev_empty })

(** val eqd_start_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state **)

let eqd_start_recursive_call mode subst withdrawal s =
  eqd_start_recursive_call_hc eq_hc_default mode subst withdrawal s

(** val eqd_finalize_recursive_call_hc :
    eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0
    list -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_recursive_call_hc h mode subst withdrawal pre post =
  let post_rec_zone =
    z_add_all_bits (app (map fst subst) (app (map snd subst) withdrawal))
      z_bottom
  in
  let post_killed = eqd_kill_zone_hc h KDeleted post_rec_zone post in
  let mod_reverted =
    h.hc_intern_zone
      (z_add_all_bits (map fst subst)
        (z_revert_subst subst post.eds_modified))
  in
  let post_reverted = { eds_eqs = post_killed.eds_eqs; eds_deps =
    post_killed.eds_deps; eds_modified = mod_reverted; eds_rev =
    post_killed.eds_rev }
  in
  eqd_finalize_call_hc h mode pre post_reverted

(** val eqd_finalize_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_recursive_call mode subst withdrawal pre post =
  eqd_finalize_recursive_call_hc eq_hc_default mode subst withdrawal pre post

(** val eqd_relate : eq_domain_state -> base_set0 **)

let eqd_relate s =
  if eqs_is_empty s.eds_eqs then BSFin [] else BSTop

(** val is_addr_of : sym_expr -> bool **)

let is_addr_of = function
| EAddrOf _ -> true
| _ -> false

(** val eqd_kill_zone_upstream :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_kill_zone_upstream kt z0 s =
  let pred = fun e ->
    match kt with
    | KModified ->
      if is_addr_of e
      then true
      else negb (z_intersects (expr_deps s.eds_deps e) z0)
    | KDeleted -> negb (z_intersects (expr_deps s.eds_deps e) z0)
  in
  let eqs' = eqs_filter_exprs pred s.eds_eqs in
  let mod' =
    match kt with
    | KModified -> z_join s.eds_modified z0
    | KDeleted -> z_diff s.eds_modified z0
  in
  state_make eqs' s.eds_deps mod'

(** val eqd_leave_scope_upstream :
    zone -> eq_domain_state -> eq_domain_state **)

let eqd_leave_scope_upstream z0 s =
  eqd_kill_zone_upstream KDeleted z0 s

(** val eqd_finalize_call_upstream :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_call_upstream mode pre post =
  match mode with
  | CallISCaller ->
    { eds_eqs = post.eds_eqs; eds_deps = post.eds_deps; eds_modified =
      (z_join pre.eds_modified post.eds_modified); eds_rev = post.eds_rev }
  | _ -> eqd_concat pre post

(** val eqs_add_class_upstream : eq_class -> eq_set -> eq_set **)

let eqs_add_class_upstream c s =
  let merged = eqs_collect_merged c s c in
  eqs_put_class_hc (fun x -> x) c merged s

(** val eqs_union_upstream : eq_set -> eq_set -> eq_set **)

let eqs_union_upstream s1 s2 =
  fold_left (fun acc c -> eqs_add_class_upstream c acc) (eqs_classes s1) s2

(** val eqs_choose_upstream : eq_domain_state -> eq_class option **)

let eqs_choose_upstream s =
  match dep_bindings s.eds_deps with
  | [] -> eqs_choose_set s.eds_eqs
  | p :: _ ->
    let (e, _) = p in
    (match eqs_find e s.eds_eqs with
     | Some c -> Some c
     | None -> Some [])

(** val eqd_finalize_recursive_call_upstream :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_recursive_call_upstream mode _ _ pre post =
  eqd_finalize_call mode pre post

(** val eq_aty : scalar_ty **)

let eq_aty =
  TyInt (Zarith_shim.z_zero, false)

(** val eq_sentinel : base_id0 -> zone **)

let eq_sentinel b =
  z_inject b
    (itv_of_list (((Zarith_shim.z_opp Zarith_shim.z_one), (Zarith_shim.z_opp
      Zarith_shim.z_one)) :: []))

(** val eq_zone_of_vars : (base_id0 * zone) list -> zone **)

let eq_zone_of_vars vars =
  fold_left (fun acc p -> z_join acc (z_join (snd p) (eq_sentinel (fst p))))
    vars z_bottom

type eq_coffset =
| ECOffNo
| ECOffField of Zarith_shim.z * eq_coffset
| ECOffIndex of eq_cexp * Zarith_shim.z * eq_coffset
and eq_clval =
| ECLVar of base_id0 * eq_coffset * scalar_ty * bool * zone
| ECLMem of eq_cexp * eq_coffset * scalar_ty * bool * zone
and eq_cexp =
| ECConstInt of Zarith_shim.z * Zarith_shim.z * bool
| ECConstF32 of Zarith_shim.z
| ECConstF64 of Zarith_shim.z
| ECLval of eq_clval
| ECAddrOf of eq_clval
| ECStartOf of eq_clval
| ECUnop of unop * eq_cexp * scalar_ty
| ECBinop of binop * eq_cexp * eq_cexp * scalar_ty
| ECPtrArith of bool * eq_cexp * eq_cexp * Zarith_shim.z
| ECCast of scalar_ty * eq_cexp

(** val eq_as_ptr : sym_expr -> sym_expr **)

let eq_as_ptr a =
  match expr_ty a with
  | TyPtr -> a
  | _ -> ECast (TyPtr, a)

(** val eq_scaled : sym_expr -> Zarith_shim.z -> sym_expr **)

let eq_scaled i bits =
  EBinOp (BMul, i, (EConstInt (bits, Zarith_shim.z_zero, false)), eq_aty)

(** val eq_scalar_ty_valid : scalar_ty -> bool **)

let eq_scalar_ty_valid = function
| TyInt (bits, _) -> Zarith_shim.z_ltb Zarith_shim.z_zero bits
| _ -> true

(** val eq_encode_cexp :
    eq_cexp -> (sym_expr * (sym_expr * zone) list) option **)

let rec eq_encode_cexp = function
| ECConstInt (v, bits, signed) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero bits
  then Some ((EConstInt (v, bits, signed)), [])
  else None
| ECConstF32 bits64 -> Some ((EConstFloat (bits64, false)), [])
| ECConstF64 bits64 -> Some ((EConstFloat (bits64, true)), [])
| ECLval lv -> eq_encode_clval lv
| ECAddrOf lv ->
  (match eq_encode_addr lv with
   | Some p -> let (ka, ds) = p in Some ((eq_as_ptr ka), ds)
   | None -> None)
| ECStartOf lv ->
  (match eq_encode_addr lv with
   | Some p -> let (ka, ds) = p in Some ((eq_as_ptr ka), ds)
   | None -> None)
| ECUnop (op, e1, ty) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp e1 with
        | Some p -> let (k1, d1) = p in Some ((EUnOp (op, k1, ty)), d1)
        | None -> None)
  else None
| ECBinop (op, e1, e2, ty) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp e1 with
        | Some p ->
          let (k1, d1) = p in
          (match eq_encode_cexp e2 with
           | Some p0 ->
             let (k2, d2) = p0 in
             Some ((EBinOp (op, k1, k2, ty)), (app d1 d2))
           | None -> None)
        | None -> None)
  else None
| ECPtrArith (is_sub, p, i, elem_bits) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero elem_bits
  then (match eq_encode_cexp p with
        | Some p0 ->
          let (kp, dp) = p0 in
          (match eq_encode_cexp i with
           | Some p1 ->
             let (ki, di) = p1 in
             let op = if is_sub then BSub else BAdd in
             Some
             ((eq_as_ptr (EBinOp (op, kp, (eq_scaled ki elem_bits), eq_aty))),
             (app dp di))
           | None -> None)
        | None -> None)
  else None
| ECCast (dst_ty, e1) ->
  if eq_scalar_ty_valid dst_ty
  then (match eq_encode_cexp e1 with
        | Some p -> let (k1, d1) = p in Some ((ECast (dst_ty, k1)), d1)
        | None -> None)
  else None

(** val eq_encode_clval :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_clval = function
| ECLVar (vid, off, ty, vol, rz) ->
  (match off with
   | ECOffNo ->
     if eq_scalar_ty_valid ty
     then let k = ELVar (vid, ty, vol) in Some (k, ((k, rz) :: []))
     else None
   | _ ->
     if eq_scalar_ty_valid ty
     then let marker = ELVar (vid, eq_aty, false) in
          let base = ECast (TyPtr, marker) in
          (match eq_encode_offset base off with
           | Some p ->
             let (ka, doff) = p in
             let k = ELMem (ka, ty, vol) in
             Some (k, ((k, rz) :: ((marker, (eq_sentinel vid)) :: doff)))
           | None -> None)
     else None)
| ECLMem (ptr, off, ty, vol, rz) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp ptr with
        | Some p ->
          let (kp, dp) = p in
          (match eq_encode_offset kp off with
           | Some p0 ->
             let (ka, doff) = p0 in
             let k = ELMem (ka, ty, vol) in
             Some (k, ((k, rz) :: (app dp doff)))
           | None -> None)
        | None -> None)
  else None

(** val eq_encode_addr :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_addr = function
| ECLVar (vid, off, _, _, _) ->
  let marker = ELVar (vid, eq_aty, false) in
  let base = ECast (TyPtr, marker) in
  (match eq_encode_offset base off with
   | Some p ->
     let (ka, doff) = p in Some (ka, ((marker, (eq_sentinel vid)) :: doff))
   | None -> None)
| ECLMem (ptr, off, _, _, _) ->
  (match eq_encode_cexp ptr with
   | Some p ->
     let (kp, dp) = p in
     (match eq_encode_offset kp off with
      | Some p0 -> let (ka, doff) = p0 in Some (ka, (app dp doff))
      | None -> None)
   | None -> None)

(** val eq_encode_offset :
    sym_expr -> eq_coffset -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_offset addr = function
| ECOffNo -> Some (addr, [])
| ECOffField (bits, rest) ->
  let addr' = EBinOp (BAdd, addr, (EConstInt (bits, Zarith_shim.z_zero,
    false)), eq_aty)
  in
  eq_encode_offset addr' rest
| ECOffIndex (idx, elt_bits, rest) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero elt_bits
  then (match eq_encode_cexp idx with
        | Some p ->
          let (ki, di) = p in
          let addr' = EBinOp (BAdd, addr, (eq_scaled ki elt_bits), eq_aty) in
          (match eq_encode_offset addr' rest with
           | Some p0 -> let (ka, drest) = p0 in Some (ka, (app di drest))
           | None -> None)
        | None -> None)
  else None

(** val eq_register_deps_hc :
    eq_hc_hooks -> (sym_expr * zone) list -> eq_domain_state ->
    eq_domain_state **)

let eq_register_deps_hc h ds s =
  fold_left (fun st p -> eqd_add_dep_hc h (fst p) (snd p) st) ds s

(** val eq_register_deps :
    (sym_expr * zone) list -> eq_domain_state -> eq_domain_state **)

let eq_register_deps ds s =
  eq_register_deps_hc eq_hc_default ds s

(** val api_ty_int : Zarith_shim.z -> bool -> scalar_ty **)

let api_ty_int bits signed =
  TyInt (bits, signed)

(** val api_ty_float : bool -> scalar_ty **)

let api_ty_float is_double =
  TyFloat is_double

(** val api_ty_ptr : scalar_ty **)

let api_ty_ptr =
  TyPtr

(** val api_econst_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> sym_expr **)

let api_econst_int v bits signed =
  EConstInt (v, bits, signed)

(** val api_econst_float : Zarith_shim.z -> bool -> sym_expr **)

let api_econst_float bits64 is_double =
  EConstFloat (bits64, is_double)

(** val api_elvar : Zarith_shim.z -> scalar_ty -> bool -> sym_expr **)

let api_elvar vid ty vol =
  ELVar (vid, ty, vol)

(** val api_elmem : sym_expr -> scalar_ty -> bool -> sym_expr **)

let api_elmem ptr ty vol =
  ELMem (ptr, ty, vol)

(** val api_eaddrof : sym_expr -> sym_expr **)

let api_eaddrof lv =
  EAddrOf lv

(** val api_eunop : unop -> sym_expr -> scalar_ty -> sym_expr **)

let api_eunop op e ty =
  EUnOp (op, e, ty)

(** val api_ebinop :
    binop -> sym_expr -> sym_expr -> scalar_ty -> sym_expr **)

let api_ebinop op e1 e2 ty =
  EBinOp (op, e1, e2, ty)

(** val api_ecast : scalar_ty -> sym_expr -> sym_expr **)

let api_ecast ty e =
  ECast (ty, e)

(** val api_is_lval : sym_expr -> bool **)

let api_is_lval =
  is_lval

(** val api_expr_ty : sym_expr -> scalar_ty **)

let api_expr_ty =
  expr_ty

(** val api_expr_height : sym_expr -> int **)

let api_expr_height =
  expr_height

(** val api_expr_is_volatile : sym_expr -> bool **)

let api_expr_is_volatile =
  expr_is_volatile

(** val api_scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let api_scalar_ty_cmp =
  scalar_ty_cmp

(** val api_scalar_ty_eqb : scalar_ty -> scalar_ty -> bool **)

let api_scalar_ty_eqb =
  scalar_ty_eqb

(** val api_sym_expr_cmp : sym_expr -> sym_expr -> int **)

let api_sym_expr_cmp =
  sym_expr_cmp

(** val api_sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let api_sym_expr_eqb =
  sym_expr_eqb

(** val api_sym_expr_hash : sym_expr -> Zarith_shim.z **)

let api_sym_expr_hash =
  sym_expr_hash

(** val api_zone_eqb : zone -> zone -> bool **)

let api_zone_eqb =
  zone_eqb

(** val api_ieee_neg_zero : bool -> Zarith_shim.z **)

let api_ieee_neg_zero =
  ieee_neg_zero

(** val api_ieee_is_nan : Zarith_shim.z -> bool -> bool **)

let api_ieee_is_nan =
  ieee_is_nan

(** val api_ieee_is_zero : Zarith_shim.z -> bool -> bool **)

let api_ieee_is_zero =
  ieee_is_zero

(** val api_cval_c99_eq : cval -> cval -> bool option **)

let api_cval_c99_eq =
  cval_c99_eq

(** val api_eq_hc_default : eq_hc_hooks **)

let api_eq_hc_default =
  eq_hc_default

(** val api_mk_eq_hc_hooks :
    (eq_set -> eq_set) -> (eq_set -> eq_set -> bool) -> (eq_bucket ->
    eq_bucket -> bool) -> (dep_map -> dep_map) -> (dep_map -> dep_map -> bool)
    -> (dep_bucket -> dep_bucket -> bool) -> (rev_map -> rev_map) -> (rev_map
    -> rev_map -> bool) -> (sym_expr list -> sym_expr list -> bool) -> (zone
    -> zone) -> (zone -> zone -> bool) -> eq_hc_hooks **)

let api_mk_eq_hc_hooks intern_eqs fast_eq_eqs val_eq_eqs intern_dep fast_eq_dep val_eq_dep intern_rev fast_eq_rev val_eq_rev intern_zone fast_eq_zone =
  { hc_intern_eqs = intern_eqs; hc_fast_eq_eqs = fast_eq_eqs; hc_val_eq_eqs =
    val_eq_eqs; hc_intern_dep = intern_dep; hc_fast_eq_dep = fast_eq_dep;
    hc_val_eq_dep = val_eq_dep; hc_intern_rev = intern_rev; hc_fast_eq_rev =
    fast_eq_rev; hc_val_eq_rev = val_eq_rev; hc_intern_zone = intern_zone;
    hc_fast_eq_zone = fast_eq_zone }

(** val api_dep_empty : dep_map **)

let api_dep_empty =
  dep_empty

(** val api_dep_bindings : dep_map -> (sym_expr * zone) list **)

let api_dep_bindings =
  dep_bindings

(** val api_dep_find : sym_expr -> dep_map -> zone option **)

let api_dep_find =
  dep_find

(** val api_dep_add : sym_expr -> zone -> dep_map -> dep_map **)

let api_dep_add =
  dep_add

(** val api_dep_add_hc :
    (dep_map -> dep_map) -> sym_expr -> zone -> dep_map -> dep_map **)

let api_dep_add_hc =
  dep_add_hc

(** val api_dep_remove : sym_expr -> dep_map -> dep_map **)

let api_dep_remove =
  dep_remove

(** val api_dep_remove_hc :
    (dep_map -> dep_map) -> sym_expr -> dep_map -> dep_map **)

let api_dep_remove_hc =
  dep_remove_hc

(** val api_dep_join : dep_map -> dep_map -> dep_map **)

let api_dep_join =
  dep_join

(** val api_dep_join_hc : eq_hc_hooks -> dep_map -> dep_map -> dep_map **)

let api_dep_join_hc =
  dep_join_hc

(** val api_expr_deps : dep_map -> sym_expr -> zone **)

let api_expr_deps =
  expr_deps

(** val api_eq_pair : sym_expr -> sym_expr -> eq_class trivial **)

let api_eq_pair =
  eq_pair

(** val api_eq_mem : sym_expr -> eq_class -> bool **)

let api_eq_mem =
  eq_mem

(** val api_eq_add : sym_expr -> eq_class -> eq_class **)

let api_eq_add =
  eq_add

(** val api_eq_remove : sym_expr -> eq_class -> eq_class trivial **)

let api_eq_remove =
  eq_remove

(** val api_eq_union : eq_class -> eq_class -> eq_class **)

let api_eq_union =
  eq_union

(** val api_eq_inter : eq_class -> eq_class -> eq_class trivial **)

let api_eq_inter =
  eq_inter

(** val api_eq_intersects : eq_class -> eq_class -> bool **)

let api_eq_intersects =
  eq_intersects

(** val api_eq_subset : eq_class -> eq_class -> bool **)

let api_eq_subset =
  eq_subset

(** val api_eq_equal : eq_class -> eq_class -> bool **)

let api_eq_equal =
  eq_equal

(** val api_eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial **)

let api_eq_filter =
  eq_filter

(** val api_eq_choose : eq_class -> sym_expr option **)

let api_eq_choose =
  eq_choose

(** val api_eq_cardinal : eq_class -> int **)

let api_eq_cardinal =
  eq_cardinal

(** val api_eqs_empty : eq_set **)

let api_eqs_empty =
  eqs_empty

(** val api_eqs_is_empty : eq_set -> bool **)

let api_eqs_is_empty =
  eqs_is_empty

(** val api_eqs_find : sym_expr -> eq_set -> eq_class option **)

let api_eqs_find =
  eqs_find

(** val api_eqs_contains : sym_expr -> eq_set -> bool **)

let api_eqs_contains =
  eqs_contains

(** val api_eqs_mem : eq_class -> eq_set -> bool **)

let api_eqs_mem =
  eqs_mem

(** val api_eqs_classes : eq_set -> eq_class list **)

let api_eqs_classes =
  eqs_classes

(** val api_eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set **)

let api_eqs_unite =
  eqs_unite

(** val api_eqs_unite_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> eq_set -> eq_set **)

let api_eqs_unite_hc =
  eqs_unite_hc

(** val api_eqs_union : eq_set -> eq_set -> eq_set **)

let api_eqs_union =
  eqs_union

(** val api_eqs_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set **)

let api_eqs_union_hc =
  eqs_union_hc

(** val api_eqs_inter : eq_set -> eq_set -> eq_set **)

let api_eqs_inter =
  eqs_inter

(** val api_eqs_inter_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set **)

let api_eqs_inter_hc =
  eqs_inter_hc

(** val api_eqs_subset : eq_set -> eq_set -> bool **)

let api_eqs_subset =
  eqs_subset

(** val api_eqs_subset_fast :
    (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set
    -> eq_set -> bool **)

let api_eqs_subset_fast =
  eqs_subset_fast

(** val api_eqs_equal : eq_set -> eq_set -> bool **)

let api_eqs_equal =
  eqs_equal

(** val api_eqs_equal_fast :
    (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set
    -> eq_set -> bool **)

let api_eqs_equal_fast =
  eqs_equal_fast

(** val api_eqs_remove_expr : sym_expr -> eq_set -> eq_set **)

let api_eqs_remove_expr =
  eqs_remove_expr

(** val api_eqs_remove_expr_hc :
    eq_hc_hooks -> sym_expr -> eq_set -> eq_set **)

let api_eqs_remove_expr_hc =
  eqs_remove_expr_hc

(** val api_eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set **)

let api_eqs_filter_exprs =
  eqs_filter_exprs

(** val api_eqs_filter_exprs_hc :
    eq_hc_hooks -> (sym_expr -> bool) -> eq_set -> eq_set **)

let api_eqs_filter_exprs_hc =
  eqs_filter_exprs_hc

(** val api_eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set **)

let api_eqs_kill_zone =
  eqs_kill_zone

(** val api_eqs_kill_zone_hc :
    eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_set **)

let api_eqs_kill_zone_hc =
  eqs_kill_zone_hc

(** val api_rev_empty : eq_rev_index **)

let api_rev_empty =
  rev_empty

(** val api_rev_build : eq_set -> dep_map -> eq_rev_index **)

let api_rev_build =
  rev_build

(** val api_rev_build_hc :
    eq_hc_hooks -> eq_set -> dep_map -> eq_rev_index **)

let api_rev_build_hc =
  rev_build_hc

(** val api_eqs_kill_zone_indexed :
    dep_map -> zone -> eq_set -> eq_rev_index -> eq_set * eq_rev_index **)

let api_eqs_kill_zone_indexed =
  eqs_kill_zone_indexed

(** val api_eqs_kill_zone_indexed_hc :
    eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_rev_index ->
    eq_set * eq_rev_index **)

let api_eqs_kill_zone_indexed_hc =
  eqs_kill_zone_indexed_hc

(** val api_eqs_cardinal : eq_set -> int **)

let api_eqs_cardinal =
  eqs_cardinal

(** val api_eqs_choose : eq_domain_state -> eq_class option **)

let api_eqs_choose =
  eqs_choose

(** val api_state_make : eq_set -> dep_map -> zone -> eq_domain_state **)

let api_state_make =
  state_make

(** val api_state_eqs : eq_domain_state -> eq_set **)

let api_state_eqs s =
  s.eds_eqs

(** val api_state_deps : eq_domain_state -> dep_map **)

let api_state_deps s =
  s.eds_deps

(** val api_state_modified : eq_domain_state -> zone **)

let api_state_modified s =
  s.eds_modified

(** val api_state_rev : eq_domain_state -> eq_rev_index **)

let api_state_rev s =
  s.eds_rev

(** val api_eqd_empty : eq_domain_state **)

let api_eqd_empty =
  eqd_empty

(** val api_eqd_top : eq_domain_state **)

let api_eqd_top =
  eqd_top

(** val api_eqd_prune_empty_deps : eq_domain_state -> eq_domain_state **)

let api_eqd_prune_empty_deps =
  eqd_prune_empty_deps

(** val api_eqd_add_dep :
    sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_add_dep =
  eqd_add_dep

(** val api_eqd_add_dep_hc :
    eq_hc_hooks -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_add_dep_hc =
  eqd_add_dep_hc

(** val api_eqd_is_included : eq_domain_state -> eq_domain_state -> bool **)

let api_eqd_is_included =
  eqd_is_included

(** val api_eqd_is_included_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> bool **)

let api_eqd_is_included_hc =
  eqd_is_included_hc

(** val api_eqd_join :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_join =
  eqd_join

(** val api_eqd_join_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_join_hc =
  eqd_join_hc

(** val api_eqd_widen :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_widen =
  eqd_widen

(** val api_eqd_widen_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_widen_hc =
  eqd_widen_hc

(** val api_eqd_narrow :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_narrow =
  eqd_narrow

(** val api_eqd_narrow_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_narrow_hc =
  eqd_narrow_hc

(** val api_eqd_concat :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_concat =
  eqd_concat

(** val api_eqd_concat_hc :
    eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_concat_hc =
  eqd_concat_hc

(** val api_eqd_kill_zone :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_kill_zone =
  eqd_kill_zone

(** val api_eqd_kill_zone_hc :
    eq_hc_hooks -> kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_kill_zone_hc =
  eqd_kill_zone_hc

(** val api_eqd_assign :
    sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_assign =
  eqd_assign

(** val api_eqd_assign_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> zone -> eq_domain_state ->
    eq_domain_state **)

let api_eqd_assign_hc =
  eqd_assign_hc

(** val api_eqd_assume_eq :
    sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state **)

let api_eqd_assume_eq =
  eqd_assume_eq

(** val api_eqd_assume_eq_hc :
    eq_hc_hooks -> sym_expr -> sym_expr -> bool -> eq_domain_state ->
    eq_domain_state **)

let api_eqd_assume_eq_hc =
  eqd_assume_eq_hc

(** val api_eqd_find_equivalents :
    sym_expr -> eq_domain_state -> sym_expr list **)

let api_eqd_find_equivalents =
  eqd_find_equivalents

(** val api_eqd_substitute : sym_expr -> eq_domain_state -> sym_expr **)

let api_eqd_substitute =
  eqd_substitute

(** val api_eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_enter_scope =
  eqd_enter_scope

(** val api_eqd_enter_scope_hc :
    eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_enter_scope_hc =
  eqd_enter_scope_hc

(** val api_eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_leave_scope =
  eqd_leave_scope

(** val api_eqd_leave_scope_hc :
    eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_leave_scope_hc =
  eqd_leave_scope_hc

(** val api_eqd_start_call :
    call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state
    -> eq_domain_state **)

let api_eqd_start_call =
  eqd_start_call

(** val api_eqd_start_call_hc :
    eq_hc_hooks -> call_init_mode -> ((sym_expr * sym_expr) * zone) list ->
    eq_domain_state -> eq_domain_state **)

let api_eqd_start_call_hc =
  eqd_start_call_hc

(** val api_eqd_finalize_call :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_call =
  eqd_finalize_call

(** val api_eqd_finalize_call_hc :
    eq_hc_hooks -> call_init_mode -> eq_domain_state -> eq_domain_state ->
    eq_domain_state **)

let api_eqd_finalize_call_hc =
  eqd_finalize_call_hc

(** val api_eqd_start_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state **)

let api_eqd_start_recursive_call =
  eqd_start_recursive_call

(** val api_eqd_start_recursive_call_hc :
    eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0
    list -> eq_domain_state -> eq_domain_state **)

let api_eqd_start_recursive_call_hc =
  eqd_start_recursive_call_hc

(** val api_eqd_finalize_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_recursive_call =
  eqd_finalize_recursive_call

(** val api_eqd_finalize_recursive_call_hc :
    eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0
    list -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_recursive_call_hc =
  eqd_finalize_recursive_call_hc

(** val api_eqd_relate : eq_domain_state -> base_set0 **)

let api_eqd_relate =
  eqd_relate

(** val api_eq_sentinel : base_id0 -> zone **)

let api_eq_sentinel =
  eq_sentinel

(** val api_eq_zone_of_vars : (base_id0 * zone) list -> zone **)

let api_eq_zone_of_vars =
  eq_zone_of_vars

(** val api_eq_encode_cexp :
    eq_cexp -> (sym_expr * (sym_expr * zone) list) option **)

let api_eq_encode_cexp =
  eq_encode_cexp

(** val api_eq_encode_clval :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

let api_eq_encode_clval =
  eq_encode_clval

(** val api_eq_register_deps :
    (sym_expr * zone) list -> eq_domain_state -> eq_domain_state **)

let api_eq_register_deps =
  eq_register_deps

(** val api_eq_register_deps_hc :
    eq_hc_hooks -> (sym_expr * zone) list -> eq_domain_state ->
    eq_domain_state **)

let api_eq_register_deps_hc =
  eq_register_deps_hc

(** val api_eqd_kill_zone_upstream :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_kill_zone_upstream =
  eqd_kill_zone_upstream

(** val api_eqd_leave_scope_upstream :
    zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_leave_scope_upstream =
  eqd_leave_scope_upstream

(** val api_eqd_finalize_call_upstream :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_call_upstream =
  eqd_finalize_call_upstream

(** val api_eqd_finalize_recursive_call_upstream :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_recursive_call_upstream =
  eqd_finalize_recursive_call_upstream

(** val api_eqs_union_upstream : eq_set -> eq_set -> eq_set **)

let api_eqs_union_upstream =
  eqs_union_upstream

(** val api_eqs_choose_upstream : eq_domain_state -> eq_class option **)

let api_eqs_choose_upstream =
  eqs_choose_upstream
