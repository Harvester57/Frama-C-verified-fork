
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



module Pos =
 struct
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

module Z =
 struct
  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat z0 =
    Zarith_shim.z_case
      (fun _ -> 0)
      (fun p -> Pos.to_nat p)
      (fun _ -> 0)
      z0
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

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

(** val ival_in_project_singleton : ival_in -> Zarith_shim.z option **)

let ival_in_project_singleton = function
| IBot -> None
| IRange (lo, hi, _, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some b -> if Zarith_shim.z_eqb a b then Some a else None
      | None -> None)
   | None -> None)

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

(** val itv_enum_limit : Zarith_shim.z **)

let itv_enum_limit =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val enum_strided :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec enum_strided cur step sz n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (cur,
    (Zarith_shim.z_sub (Zarith_shim.z_add cur sz) Zarith_shim.z_one)) :: [])
    (fun n' -> (cur,
    (Zarith_shim.z_sub (Zarith_shim.z_add cur sz) Zarith_shim.z_one)) :: 
    (enum_strided (Zarith_shim.z_add cur step) step sz n'))
    n

(** val itv_from_ival_size : ival_in -> Zarith_shim.z -> int_intervals **)

let itv_from_ival_size iv size =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then IItvBot
  else (match iv with
        | IBot -> IItvBot
        | IRange (lo0, hi0, _, modu) ->
          (match lo0 with
           | Some lo ->
             (match hi0 with
              | Some hi ->
                if Zarith_shim.z_leb modu size
                then IItvList ((lo,
                       (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                         Zarith_shim.z_one)) :: [])
                else let count =
                       Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu
                     in
                     if Zarith_shim.z_leb count itv_enum_limit
                     then IItvList
                            (enum_strided lo modu size (Z.to_nat count))
                     else IItvList ((lo,
                            (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                              Zarith_shim.z_one)) :: [])
              | None -> IItvTop)
           | None -> IItvTop))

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

(** val am_map :
    (Zarith_shim.z -> 'a1 -> 'a2) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list **)

let am_map f m =
  am_filter_map (fun k v -> Some (f k v)) m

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

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type 'v lat_ops = { lo_join : ('v -> 'v -> 'v);
                    lo_is_included : ('v -> 'v -> bool);
                    lo_eqb : ('v -> 'v -> bool); lo_top : 'v; lo_bottom : 
                    'v; lo_default : 'v; lo_default_is_bottom : bool }

type 'v bit_offsetmap = ((Zarith_shim.z * Zarith_shim.z) * 'v) list

type 'v lmap_bitwise =
| LMBBottom
| LMBTop
| LMBMap of (base_id0 * 'v bit_offsetmap) list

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

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_top : zone **)

let z_top =
  ZTop (BSTop, Zarith_shim.z_zero)

(** val z_is_bottom : zone -> bool **)

let z_is_bottom = function
| ZTop (_, _) -> false
| ZMap m -> (match m with
             | [] -> true
             | _ :: _ -> false)

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_add : base_id0 -> int_intervals -> zone -> zone **)

let z_add b s z0 =
  if itv_is_bottom s
  then (match z0 with
        | ZTop (bs, o) ->
          (match bs with
           | BSTop -> z0
           | BSFin l -> ZTop ((BSFin (ls_remove b l)), o))
        | ZMap m -> ZMap (am_remove b m))
  else (match z0 with
        | ZTop (bs, o) ->
          (match bs with
           | BSTop -> z0
           | BSFin l -> ZTop ((BSFin (ls_add b l)), o))
        | ZMap m -> ZMap (am_add b s m))

(** val z_find : base_id0 -> zone -> int_intervals **)

let z_find b = function
| ZTop (bs, _) -> if bs_memb b bs then IItvTop else IItvBot
| ZMap m -> (match am_find b m with
             | Some s -> s
             | None -> IItvBot)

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

(** val z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let z_filter_base f z0 = match z0 with
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> ZTop ((BSFin (ls_filter f l)), o))
| ZMap m -> ZMap (am_filter (fun k _ -> f k) m)

(** val bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap **)

let bo_create size v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then []
  else ((Zarith_shim.z_zero, (Zarith_shim.z_sub size Zarith_shim.z_one)),
         v) :: []

(** val bo_map : ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let rec bo_map g = function
| [] -> []
| p :: r -> let (p0, v) = p in (p0, (g v)) :: (bo_map g r)

(** val bo_newval : 'a1 lat_ops -> bool -> 'a1 -> 'a1 -> 'a1 **)

let bo_newval ops exact v w =
  if exact then v else ops.lo_join w v

(** val seg_add :
    'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap **)

let seg_add ops exact lo hi v a b w =
  if Zarith_shim.z_leb (Zarith_shim.z_max a lo) (Zarith_shim.z_min b hi)
  then app
         (if Zarith_shim.z_ltb a lo
          then ((a, (Zarith_shim.z_sub lo Zarith_shim.z_one)), w) :: []
          else [])
         ((((Zarith_shim.z_max a lo), (Zarith_shim.z_min b hi)),
         (bo_newval ops exact v w)) :: (if Zarith_shim.z_ltb hi b
                                        then (((Zarith_shim.z_add hi
                                                 Zarith_shim.z_one),
                                               b), w) :: []
                                        else []))
  else ((a, b), w) :: []

(** val bo_add :
    'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
    bit_offsetmap -> 'a1 bit_offsetmap **)

let rec bo_add ops exact lo hi v = function
| [] -> []
| p :: r ->
  let (p0, w) = p in
  let (a, b) = p0 in
  app (seg_add ops exact lo hi v a b w) (bo_add ops exact lo hi v r)

(** val opt_join : 'a1 lat_ops -> 'a1 option -> 'a1 option -> 'a1 option **)

let opt_join ops o1 o2 =
  match o1 with
  | Some x ->
    (match o2 with
     | Some y -> Some (ops.lo_join x y)
     | None -> Some x)
  | None -> o2

(** val bo_find_itv :
    'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
    option **)

let rec bo_find_itv ops lo hi = function
| [] -> None
| p :: r ->
  let (p0, w) = p in
  let (a, b) = p0 in
  if Zarith_shim.z_leb (Zarith_shim.z_max a lo) (Zarith_shim.z_min b hi)
  then opt_join ops (Some w) (bo_find_itv ops lo hi r)
  else bo_find_itv ops lo hi r

(** val bo_join_all : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 option **)

let rec bo_join_all ops = function
| [] -> None
| p :: r -> let (_, w) = p in opt_join ops (Some w) (bo_join_all ops r)

(** val bo_find_list :
    'a1 lat_ops -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 bit_offsetmap
    -> 'a1 option **)

let rec bo_find_list ops l bo =
  match l with
  | [] -> None
  | p :: r ->
    let (lo, hi) = p in
    opt_join ops (bo_find_itv ops lo hi bo) (bo_find_list ops r bo)

(** val bo_find_iset :
    'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option **)

let bo_find_iset ops s bo =
  match s with
  | IItvBot -> None
  | IItvTop -> bo_join_all ops bo
  | IItvList l -> bo_find_list ops l bo

(** val itvl_memb :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> bool **)

let rec itvl_memb l p =
  match l with
  | [] -> false
  | p0 :: r ->
    let (lo, hi) = p0 in
    (||) ((&&) (Zarith_shim.z_leb lo p) (Zarith_shim.z_leb p hi))
      (itvl_memb r p)

(** val itvs_memb : int_intervals -> Zarith_shim.z -> bool **)

let itvs_memb s p =
  match s with
  | IItvBot -> false
  | IItvTop -> true
  | IItvList l -> itvl_memb l p

(** val bo_add_list :
    'a1 lat_ops -> bool -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 -> 'a1
    bit_offsetmap -> 'a1 bit_offsetmap **)

let rec bo_add_list ops exact l v bo =
  match l with
  | [] -> bo
  | p :: r ->
    let (lo, hi) = p in
    bo_add_list ops exact r v (bo_add ops exact lo hi v bo)

(** val bo_add_iset :
    'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
    bit_offsetmap **)

let bo_add_iset ops exact s v bo =
  match s with
  | IItvBot -> bo
  | IItvTop -> bo_map (fun w -> ops.lo_join w v) bo
  | IItvList l -> bo_add_list ops exact l v bo

(** val bo_join_aux :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let rec bo_join_aux ops acc = function
| [] -> acc
| p :: r ->
  let (p0, w) = p in
  let (a, b) = p0 in bo_join_aux ops (bo_add ops false a b w acc) r

(** val bo_join :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let bo_join =
  bo_join_aux

(** val seg_overlap :
    ((Zarith_shim.z * Zarith_shim.z) * 'a1) ->
    ((Zarith_shim.z * Zarith_shim.z) * 'a1) -> bool **)

let seg_overlap s1 s2 =
  Zarith_shim.z_leb (Zarith_shim.z_max (fst (fst s1)) (fst (fst s2)))
    (Zarith_shim.z_min (snd (fst s1)) (snd (fst s2)))

(** val bo_is_included :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool **)

let bo_is_included ops bo1 bo2 =
  forallb (fun s1 ->
    forallb (fun s2 ->
      if seg_overlap s1 s2 then ops.lo_is_included (snd s1) (snd s2) else true)
      bo2)
    bo1

(** val bo_is_default : 'a1 lat_ops -> 'a1 bit_offsetmap -> bool **)

let bo_is_default ops bo =
  forallb (fun s -> ops.lo_eqb (snd s) ops.lo_default) bo

(** val lmb_default_bo :
    'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap option **)

let lmb_default_bo ops env b =
  match size_from_validity (env b).bi_validity with
  | Bottom -> None
  | Value sz -> Some (bo_create sz ops.lo_default)

(** val lmb_find_bo :
    'a1 lat_ops -> model_env -> base_id0 -> (base_id0 * 'a1 bit_offsetmap)
    list -> 'a1 bit_offsetmap option **)

let lmb_find_bo ops env b mm =
  match am_find b mm with
  | Some bo -> Some bo
  | None -> lmb_default_bo ops env b

(** val bo_canon :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option **)

let bo_canon ops bo =
  if bo_is_default ops bo then None else Some bo

(** val lmb_bottom : 'a1 lmap_bitwise **)

let lmb_bottom =
  LMBBottom

(** val lmb_top : 'a1 lmap_bitwise **)

let lmb_top =
  LMBTop

(** val lmb_empty : 'a1 lmap_bitwise **)

let lmb_empty =
  LMBMap []

(** val zm_memb :
    (base_id0 * int_intervals) list -> base_id0 -> Zarith_shim.z -> bool **)

let zm_memb zm b p =
  match am_find b zm with
  | Some s -> itvs_memb s p
  | None -> false

(** val zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool **)

let zone_memb z0 b p =
  match z0 with
  | ZTop (bs, _) -> bs_memb b bs
  | ZMap zm -> zm_memb zm b p

(** val zone_zm : zone -> (base_id0 * int_intervals) list option **)

let zone_zm = function
| ZTop (bs, _) ->
  (match bs with
   | BSTop -> None
   | BSFin l -> Some (map (fun b -> (b, IItvTop)) l))
| ZMap zm -> Some zm

(** val lmb_add_zm :
    'a1 lat_ops -> model_env -> bool -> (base_id0 * int_intervals) list -> 'a1
    -> (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap)
    list **)

let lmb_add_zm ops env exact zm v mm =
  am_merge (fun _ bo s -> bo_canon ops (bo_add_iset ops exact s v bo))
    (fun _ bo -> Some bo) (fun b s ->
    match lmb_default_bo ops env b with
    | Some d -> bo_canon ops (bo_add_iset ops exact s v d)
    | None -> None) mm zm

(** val lmb_add_binding :
    'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> zone -> 'a1 -> 'a1
    lmap_bitwise **)

let lmb_add_binding ops env exact m z0 v =
  match m with
  | LMBMap mm ->
    (match zone_zm z0 with
     | Some zm -> LMBMap (lmb_add_zm ops env exact zm v mm)
     | None -> LMBTop)
  | x -> x

(** val lmb_find_zm :
    'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
    (base_id0 * int_intervals) list -> 'a1 option **)

let rec lmb_find_zm ops env mm = function
| [] -> None
| p :: r ->
  let (b, s) = p in
  opt_join ops
    (match lmb_find_bo ops env b mm with
     | Some bo -> bo_find_iset ops s bo
     | None -> None)
    (lmb_find_zm ops env mm r)

(** val lmb_find :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> zone -> 'a1 option **)

let lmb_find ops env m z0 =
  match m with
  | LMBBottom -> None
  | LMBTop -> Some ops.lo_top
  | LMBMap mm ->
    (match z0 with
     | ZTop (_, _) -> Some ops.lo_top
     | ZMap zm -> lmb_find_zm ops env mm zm)

(** val lmb_join_one :
    'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> 'a1
    bit_offsetmap **)

let lmb_join_one ops env b bo =
  if ops.lo_default_is_bottom
  then bo
  else (match lmb_default_bo ops env b with
        | Some d -> bo_join ops bo d
        | None -> bo)

(** val lmb_join_map :
    'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
    (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap) list **)

let lmb_join_map ops env mm1 mm2 =
  am_merge (fun _ x y -> Some (bo_join ops x y)) (fun b x -> Some
    (lmb_join_one ops env b x)) (fun b y -> Some (lmb_join_one ops env b y))
    mm1 mm2

(** val lmb_join :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> 'a1
    lmap_bitwise **)

let lmb_join ops env m1 m2 =
  match m1 with
  | LMBBottom -> (match m2 with
                  | LMBTop -> LMBTop
                  | _ -> m2)
  | LMBTop -> LMBTop
  | LMBMap mm1 ->
    (match m2 with
     | LMBBottom -> m1
     | LMBTop -> LMBTop
     | LMBMap mm2 -> LMBMap (lmb_join_map ops env mm1 mm2))

(** val lmb_incl_left :
    'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool **)

let lmb_incl_left ops env b bo =
  match lmb_default_bo ops env b with
  | Some d -> bo_is_included ops bo d
  | None -> true

(** val lmb_incl_right :
    'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool **)

let lmb_incl_right ops env b bo =
  match lmb_default_bo ops env b with
  | Some d -> bo_is_included ops d bo
  | None -> true

(** val lmb_is_included_map :
    'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
    (base_id0 * 'a1 bit_offsetmap) list -> bool **)

let lmb_is_included_map ops env mm1 mm2 =
  am_forall2 (fun _ x y -> bo_is_included ops x y) (lmb_incl_left ops env)
    (lmb_incl_right ops env) mm1 mm2

(** val am_is_nil : (Zarith_shim.z * 'a1) list -> bool **)

let am_is_nil = function
| [] -> true
| _ :: _ -> false

(** val lmb_is_included :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> bool **)

let lmb_is_included ops env m1 m2 =
  match m1 with
  | LMBBottom -> true
  | LMBTop -> (match m2 with
               | LMBTop -> true
               | _ -> false)
  | LMBMap mm1 ->
    (match m2 with
     | LMBBottom -> false
     | LMBTop -> true
     | LMBMap mm2 ->
       (||) ((&&) ops.lo_default_is_bottom (am_is_nil mm1))
         (lmb_is_included_map ops env mm1 mm2))

(** val lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_remove_base b m = match m with
| LMBMap mm -> LMBMap (am_remove b mm)
| _ -> m

(** val lmb_filter_base :
    (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_filter_base fb m = match m with
| LMBMap mm -> LMBMap (am_filter (fun k _ -> fb k) mm)
| _ -> m

(** val loc_itvs : size_or_top -> ival_in -> int_intervals **)

let loc_itvs sz iv =
  match sz with
  | SValue n -> itv_from_ival_size iv n
  | STop -> IItvTop

(** val loc_zone : location -> zone **)

let loc_zone loc =
  match loc.loc_addr with
  | ABTop (bs, org) -> ZTop (bs, org)
  | ABMap am ->
    ZMap
      (am_filter_map (fun _ iv ->
        let s = loc_itvs loc.loc_size iv in
        if itv_is_bottom s then None else Some s) am)

(** val loc_is_single : location -> bool **)

let loc_is_single loc =
  match loc.loc_addr with
  | ABTop (_, _) -> false
  | ABMap m ->
    (match m with
     | [] -> false
     | p :: l ->
       let (_, iv) = p in
       (match l with
        | [] ->
          (match loc.loc_size with
           | SValue _ ->
             (match ival_in_project_singleton iv with
              | Some _ -> true
              | None -> false)
           | STop -> false)
        | _ :: _ -> false))

(** val lmb_loc_exact : model_env -> location -> bool **)

let lmb_loc_exact env loc =
  match loc.loc_addr with
  | ABTop (_, _) -> false
  | ABMap m ->
    (match m with
     | [] -> false
     | p :: l ->
       let (b, _) = p in
       (match l with
        | [] ->
          (&&) (loc_is_single loc)
            (negb (is_weak_validity (env b).bi_validity))
        | _ :: _ -> false))

(** val lmb_add_binding_loc :
    'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
    'a1 lmap_bitwise **)

let lmb_add_binding_loc ops env exact m loc v =
  lmb_add_binding ops env ((&&) exact (lmb_loc_exact env loc)) m
    (loc_zone loc) v

type taint_kind =
| Untainted
| Indirect
| Direct

(** val taint_rank : taint_kind -> Zarith_shim.z **)

let taint_rank = function
| Untainted -> Zarith_shim.z_zero
| Indirect -> Zarith_shim.z_one
| Direct -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val taint_leb : taint_kind -> taint_kind -> bool **)

let taint_leb t1 t2 =
  Zarith_shim.z_leb (taint_rank t1) (taint_rank t2)

(** val taint_eqb : taint_kind -> taint_kind -> bool **)

let taint_eqb t1 t2 =
  match t1 with
  | Untainted -> (match t2 with
                  | Untainted -> true
                  | _ -> false)
  | Indirect -> (match t2 with
                 | Indirect -> true
                 | _ -> false)
  | Direct -> (match t2 with
               | Direct -> true
               | _ -> false)

(** val taint_join : taint_kind -> taint_kind -> taint_kind **)

let taint_join t1 t2 =
  match t1 with
  | Untainted -> t2
  | Indirect -> (match t2 with
                 | Untainted -> Indirect
                 | x -> x)
  | Direct -> Direct

(** val taint_meet : taint_kind -> taint_kind -> taint_kind **)

let taint_meet t1 t2 =
  match t1 with
  | Untainted -> Untainted
  | Indirect -> (match t2 with
                 | Untainted -> Untainted
                 | _ -> Indirect)
  | Direct -> t2

(** val taint_lat_ops : taint_kind lat_ops **)

let taint_lat_ops =
  { lo_join = taint_join; lo_is_included = taint_leb; lo_eqb = taint_eqb;
    lo_top = Direct; lo_bottom = Untainted; lo_default = Untainted;
    lo_default_is_bottom = true }

type taint_lmb = taint_kind lmap_bitwise

(** val tlmb_empty : taint_lmb **)

let tlmb_empty =
  lmb_empty

(** val tlmb_top : taint_lmb **)

let tlmb_top =
  lmb_top

(** val tlmb_bottom : taint_lmb **)

let tlmb_bottom =
  lmb_bottom

(** val tlmb_find : model_env -> taint_lmb -> zone -> taint_kind **)

let tlmb_find env m z0 =
  match lmb_find taint_lat_ops env m z0 with
  | Some t -> t
  | None -> Untainted

(** val tlmb_add_binding :
    model_env -> bool -> taint_lmb -> zone -> taint_kind -> taint_lmb **)

let tlmb_add_binding env exact m z0 t =
  lmb_add_binding taint_lat_ops env exact m z0 t

(** val tlmb_add_binding_loc :
    model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb **)

let tlmb_add_binding_loc env exact m loc t =
  lmb_add_binding_loc taint_lat_ops env exact m loc t

(** val tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb **)

let tlmb_join env m1 m2 =
  lmb_join taint_lat_ops env m1 m2

(** val tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool **)

let tlmb_is_included env m1 m2 =
  lmb_is_included taint_lat_ops env m1 m2

(** val tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb **)

let tlmb_remove_base =
  lmb_remove_base

(** val tlmb_filter_base : (base_id0 -> bool) -> taint_lmb -> taint_lmb **)

let tlmb_filter_base =
  lmb_filter_base

type stmt_id = Zarith_shim.z

type taint_ns = Zarith_shim.z

(** val ns_private : taint_ns **)

let ns_private =
  Zarith_shim.z_one

type stmt_set = stmt_id list

(** val ss_empty : stmt_set **)

let ss_empty =
  []

(** val ss_is_empty : stmt_set -> bool **)

let ss_is_empty = function
| [] -> true
| _ :: _ -> false

(** val ss_mem : stmt_id -> stmt_set -> bool **)

let ss_mem id s =
  existsb (Zarith_shim.z_eqb id) s

(** val ss_add : stmt_id -> stmt_set -> stmt_set **)

let ss_add =
  ls_add

(** val ss_union : stmt_set -> stmt_set -> stmt_set **)

let ss_union =
  ls_union

(** val ss_inter : stmt_set -> stmt_set -> stmt_set **)

let ss_inter =
  ls_inter

(** val ss_filter : (stmt_id -> bool) -> stmt_set -> stmt_set **)

let ss_filter =
  ls_filter

(** val ss_included : stmt_set -> stmt_set -> bool **)

let ss_included s1 s2 =
  forallb (fun x -> ss_mem x s2) s1

type single_taint_state = { ts_data : zone; ts_control : zone;
                            ts_assumes : stmt_set; ts_tainted_call : 
                            bool }

(** val ts_is_in_tainted_scope : single_taint_state -> bool **)

let ts_is_in_tainted_scope st =
  (||) st.ts_tainted_call (negb (ss_is_empty st.ts_assumes))

(** val ts_bit_taint :
    single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind **)

let ts_bit_taint st b p =
  if zone_memb st.ts_data b p
  then Direct
  else if zone_memb st.ts_control b p then Indirect else Untainted

type multi_taint_state =
| MTTop
| MTMap of (taint_ns * single_taint_state) list

type 'a or_top =
| OTTop
| OTValue of 'a

type taint_names_by_kind = { direct_taint_names : taint_ns list;
                             indirect_taint_names : taint_ns list }

(** val ts_empty : single_taint_state **)

let ts_empty =
  { ts_data = z_bottom; ts_control = z_bottom; ts_assumes = ss_empty;
    ts_tainted_call = false }

(** val mt_find_or_empty :
    taint_ns -> (taint_ns * single_taint_state) list -> single_taint_state **)

let mt_find_or_empty ns m =
  match am_find ns m with
  | Some st -> st
  | None -> ts_empty

(** val ts_to_lmb : model_env -> single_taint_state -> taint_lmb **)

let ts_to_lmb env st =
  tlmb_add_binding env false
    (tlmb_add_binding env false tlmb_empty st.ts_control Indirect) st.ts_data
    Direct

(** val ts_top : single_taint_state **)

let ts_top =
  { ts_data = z_top; ts_control = z_top; ts_assumes = ss_empty;
    ts_tainted_call = true }

(** val ts_join :
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_join t1 t2 =
  { ts_data = (z_join t1.ts_data t2.ts_data); ts_control =
    (z_join t1.ts_control t2.ts_control); ts_assumes =
    (ss_union t1.ts_assumes t2.ts_assumes); ts_tainted_call =
    ((||) t1.ts_tainted_call t2.ts_tainted_call) }

(** val ts_widen :
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_widen =
  ts_join

(** val ts_narrow :
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_narrow t1 t2 =
  { ts_data = (z_narrow t1.ts_data t2.ts_data); ts_control =
    (z_narrow t1.ts_control t2.ts_control); ts_assumes =
    (ss_inter t1.ts_assumes t2.ts_assumes); ts_tainted_call =
    ((&&) t1.ts_tainted_call t2.ts_tainted_call) }

(** val ts_is_included : single_taint_state -> single_taint_state -> bool **)

let ts_is_included t1 t2 =
  (&&)
    ((&&) (z_is_included t1.ts_data t2.ts_data)
      (z_is_included t1.ts_control t2.ts_control))
    ((||) t2.ts_tainted_call
      ((&&) (negb t1.ts_tainted_call)
        (ss_included t1.ts_assumes t2.ts_assumes)))

(** val ts_intersects : single_taint_state -> zone -> bool **)

let ts_intersects t z0 =
  (||) (z_intersects t.ts_data z0) (z_intersects t.ts_control z0)

(** val ts_is_empty : single_taint_state -> bool **)

let ts_is_empty t =
  (&&)
    ((&&) ((&&) (z_is_bottom t.ts_data) (z_is_bottom t.ts_control))
      (ss_is_empty t.ts_assumes))
    (negb t.ts_tainted_call)

(** val ts_update_zone : bool -> bool -> zone -> zone -> zone **)

let ts_update_zone tainted is_singleton locs lv_zone =
  if tainted
  then z_join locs lv_zone
  else if is_singleton then z_diff locs lv_zone else locs

(** val ts_write :
    bool -> bool -> bool -> zone -> single_taint_state -> single_taint_state **)

let ts_write data_tainted ctrl_tainted is_singleton lv_zone st =
  { ts_data = (ts_update_zone data_tainted is_singleton st.ts_data lv_zone);
    ts_control =
    (ts_update_zone ctrl_tainted is_singleton st.ts_control lv_zone);
    ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val base_in_list : base_id0 list -> base_id0 -> bool **)

let base_in_list bases b =
  existsb (Zarith_shim.z_eqb b) bases

(** val ts_remove_bases :
    base_id0 list -> single_taint_state -> single_taint_state **)

let ts_remove_bases bases st =
  let keep = fun b -> negb (base_in_list bases b) in
  { ts_data = (z_filter_base keep st.ts_data); ts_control =
  (z_filter_base keep st.ts_control); ts_assumes = st.ts_assumes;
  ts_tainted_call = st.ts_tainted_call }

(** val ts_filter_memexec :
    base_id0 list -> single_taint_state -> single_taint_state **)

let ts_filter_memexec bases st =
  let keep = fun b -> base_in_list bases b in
  { ts_data = (z_filter_base keep st.ts_data); ts_control =
  (z_filter_base keep st.ts_control); ts_assumes = st.ts_assumes;
  ts_tainted_call = st.ts_tainted_call }

(** val ts_reuse_memexec :
    base_id0 list -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_reuse_memexec bases cur_in prev_out =
  let kept = ts_remove_bases bases cur_in in
  { ts_data = (z_join kept.ts_data prev_out.ts_data); ts_control =
  (z_join kept.ts_control prev_out.ts_control); ts_assumes =
  cur_in.ts_assumes; ts_tainted_call = cur_in.ts_tainted_call }

(** val mt_empty : multi_taint_state **)

let mt_empty =
  MTMap []

(** val mt_top : multi_taint_state **)

let mt_top =
  MTTop

(** val mt_join_map :
    (taint_ns * single_taint_state) list -> (taint_ns * single_taint_state)
    list -> (taint_ns * single_taint_state) list **)

let mt_join_map m1 m2 =
  am_merge (fun _ s1 s2 -> Some (ts_join s1 s2)) (fun _ s1 -> Some s1)
    (fun _ s2 -> Some s2) m1 m2

(** val mt_join :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_join st1 st2 =
  match st1 with
  | MTTop -> MTTop
  | MTMap m1 ->
    (match st2 with
     | MTTop -> MTTop
     | MTMap m2 -> MTMap (mt_join_map m1 m2))

(** val mt_widen :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_widen =
  mt_join

(** val mt_narrow_map :
    (taint_ns * single_taint_state) list -> (taint_ns * single_taint_state)
    list -> (taint_ns * single_taint_state) list **)

let mt_narrow_map m1 m2 =
  am_merge (fun _ s1 s2 -> Some (ts_narrow s1 s2)) (fun _ _ -> None)
    (fun _ _ -> None) m1 m2

(** val mt_narrow :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_narrow st1 st2 =
  match st1 with
  | MTTop -> st2
  | MTMap m1 ->
    (match st2 with
     | MTTop -> st1
     | MTMap m2 -> MTMap (mt_narrow_map m1 m2))

(** val mt_is_included : multi_taint_state -> multi_taint_state -> bool **)

let mt_is_included st1 st2 =
  match st1 with
  | MTTop -> (match st2 with
              | MTTop -> true
              | MTMap _ -> false)
  | MTMap m1 ->
    (match st2 with
     | MTTop -> true
     | MTMap m2 ->
       am_forall2 (fun _ -> ts_is_included) (fun _ s1 ->
         ts_is_included s1 ts_empty) (fun _ _ -> true) m1 m2)

(** val mt_fold_single :
    taint_ns list -> (taint_ns * single_taint_state) list ->
    single_taint_state **)

let mt_fold_single names m =
  match names with
  | [] -> fold_left (fun acc kv -> ts_join acc (snd kv)) m ts_empty
  | _ :: _ ->
    fold_left (fun acc ns -> ts_join acc (mt_find_or_empty ns m)) names
      ts_empty

(** val mt_is_tainted :
    taint_ns list -> multi_taint_state -> zone -> taint_kind **)

let mt_is_tainted names st z0 =
  let ts = match st with
           | MTTop -> ts_top
           | MTMap m -> mt_fold_single names m
  in
  if z_intersects z0 ts.ts_data
  then Direct
  else if z_intersects z0 ts.ts_control then Indirect else Untainted

(** val mt_names_by_kind_aux :
    zone -> (taint_ns * single_taint_state) list -> taint_ns list * taint_ns
    list **)

let rec mt_names_by_kind_aux z0 = function
| [] -> ([], [])
| p :: r ->
  let (ns, ts) = p in
  let (ds, cs) = mt_names_by_kind_aux z0 r in
  let ds' = if z_intersects z0 ts.ts_data then ns :: ds else ds in
  let cs' = if z_intersects z0 ts.ts_control then ns :: cs else cs in
  (ds', cs')

(** val mt_taint_names_by_kind :
    multi_taint_state -> zone -> taint_names_by_kind or_top **)

let mt_taint_names_by_kind st z0 =
  match st with
  | MTTop -> OTTop
  | MTMap m ->
    let (ds, cs) = mt_names_by_kind_aux z0 m in
    OTValue { direct_taint_names = ds; indirect_taint_names = cs }

(** val mt_relate : base_id0 list -> multi_taint_state -> base_set0 **)

let mt_relate _ _ =
  BSFin []

(** val mt_remove_bases :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_remove_bases bases = function
| MTTop -> MTTop
| MTMap m -> MTMap (am_map (fun _ ts -> ts_remove_bases bases ts) m)

(** val mt_filter :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_filter bases = function
| MTTop -> MTTop
| MTMap m -> MTMap (am_map (fun _ ts -> ts_filter_memexec bases ts) m)

(** val mt_reuse :
    base_id0 list -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_reuse bases cur_in prev_out =
  match cur_in with
  | MTTop -> MTTop
  | MTMap m_in ->
    (match prev_out with
     | MTTop -> MTTop
     | MTMap m_out ->
       MTMap
         (am_merge (fun _ s_in s_out -> Some
           (ts_reuse_memexec bases s_in s_out)) (fun _ s_in -> Some
           (ts_remove_bases bases s_in)) (fun _ s_out -> Some { ts_data =
           s_out.ts_data; ts_control = s_out.ts_control; ts_assumes =
           ss_empty; ts_tainted_call = false }) m_in m_out))

type deps = { deps_data : zone; deps_indirect : zone }

type eval_taint = { et_data : bool; et_ctrl : bool }

(** val ts_eval_deps : single_taint_state -> deps -> eval_taint **)

let ts_eval_deps st d =
  { et_data = (z_intersects st.ts_data d.deps_data); et_ctrl =
    ((||) (z_intersects st.ts_control d.deps_data)
      (ts_intersects st d.deps_indirect)) }

(** val et_kind : eval_taint -> taint_kind **)

let et_kind et =
  if et.et_data then Direct else if et.et_ctrl then Indirect else Untainted

(** val ts_filter_assumes :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
    single_taint_state **)

let ts_filter_assumes postdom cur_stmt st =
  { ts_data = st.ts_data; ts_control = st.ts_control; ts_assumes =
    (ss_filter (fun s -> negb (postdom cur_stmt s)) st.ts_assumes);
    ts_tainted_call = st.ts_tainted_call }

(** val ts_assume :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> single_taint_state ->
    single_taint_state **)

let ts_assume postdom cur_stmt exp_zone st =
  let st1 = ts_filter_assumes postdom cur_stmt st in
  let tainted = ts_intersects st1 exp_zone in
  if (&&) tainted (negb st1.ts_tainted_call)
  then { ts_data = st1.ts_data; ts_control = st1.ts_control; ts_assumes =
         (ss_add cur_stmt st1.ts_assumes); ts_tainted_call =
         st1.ts_tainted_call }
  else st1

type lval_info = { lv_data : zone; lv_indirect : zone; lv_is_singleton : bool }

(** val ts_assign_aux :
    lval_info -> deps -> single_taint_state -> single_taint_state **)

let ts_assign_aux lv exp_deps st =
  let et = ts_eval_deps st exp_deps in
  let data_tainted = et.et_data in
  let ctrl_tainted =
    (||) ((||) (ts_is_in_tainted_scope st) (ts_intersects st lv.lv_indirect))
      et.et_ctrl
  in
  ts_write data_tainted ctrl_tainted lv.lv_is_singleton lv.lv_data st

(** val ts_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    single_taint_state -> single_taint_state **)

let ts_assign postdom cur_stmt lv exp_deps st =
  let st1 = ts_filter_assumes postdom cur_stmt st in
  ts_assign_aux lv exp_deps st1

(** val ts_assign_loc :
    model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> zone
    -> deps -> single_taint_state -> single_taint_state **)

let ts_assign_loc env postdom cur_stmt loc lv_ind exp_deps st =
  let lv = { lv_data = (loc_zone loc); lv_indirect = lv_ind; lv_is_singleton =
    (lmb_loc_exact env loc) }
  in
  ts_assign postdom cur_stmt lv exp_deps st

(** val ts_start_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
    single_taint_state -> single_taint_state **)

let ts_start_call postdom call_stmt callee_zone args st =
  let st1 = ts_filter_assumes postdom call_stmt st in
  let tc = (||) (ts_is_in_tainted_scope st1) (ts_intersects st1 callee_zone)
  in
  let st2 = { ts_data = st1.ts_data; ts_control = st1.ts_control; ts_assumes =
    ss_empty; ts_tainted_call = tc }
  in
  fold_left (fun s arg ->
    ts_assign_aux { lv_data = (fst arg); lv_indirect = z_bottom;
      lv_is_singleton = true } (snd arg) s)
    args st2

(** val ts_finalize_call :
    single_taint_state -> single_taint_state -> single_taint_state **)

let ts_finalize_call pre post =
  { ts_data = post.ts_data; ts_control = post.ts_control; ts_assumes =
    pre.ts_assumes; ts_tainted_call = pre.ts_tainted_call }

(** val z_rename_bases : (base_id0 * base_id0) list -> zone -> zone **)

let z_rename_bases subst z0 =
  let srcs = map fst subst in
  let dsts = map snd subst in
  let base_kept =
    z_filter_base (fun b ->
      (&&) (negb (base_in_list srcs b)) (negb (base_in_list dsts b))) z0
  in
  fold_left (fun acc p ->
    let (src, dst) = p in
    if Zarith_shim.z_leb Zarith_shim.z_zero dst
    then z_join acc (z_inject dst (z_find src z0))
    else acc) subst base_kept

(** val ts_rename_bases :
    (base_id0 * base_id0) list -> single_taint_state -> single_taint_state **)

let ts_rename_bases subst st =
  { ts_data = (z_rename_bases subst st.ts_data); ts_control =
    (z_rename_bases subst st.ts_control); ts_assumes = st.ts_assumes;
    ts_tainted_call = st.ts_tainted_call }

(** val ts_bind_evaled_args :
    bool -> (zone * eval_taint) list -> single_taint_state ->
    single_taint_state **)

let ts_bind_evaled_args tc evaled st =
  fold_left (fun s item ->
    let (fz, et) = item in ts_write et.et_data ((||) tc et.et_ctrl) true fz s)
    evaled st

(** val ts_start_recursive_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
    list -> (zone * deps) list -> single_taint_state -> single_taint_state **)

let ts_start_recursive_call postdom call_stmt callee_zone subst args st =
  let st1 = ts_filter_assumes postdom call_stmt st in
  let tc = (||) (ts_is_in_tainted_scope st1) (ts_intersects st1 callee_zone)
  in
  let evaled = map (fun arg -> ((fst arg), (ts_eval_deps st1 (snd arg)))) args
  in
  let st2 = { ts_data = (z_rename_bases subst st1.ts_data); ts_control =
    (z_rename_bases subst st1.ts_control); ts_assumes = ss_empty;
    ts_tainted_call = tc }
  in
  ts_bind_evaled_args tc evaled st2

(** val ts_finalize_recursive_call :
    (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
    single_taint_state -> single_taint_state **)

let ts_finalize_recursive_call subst withdrawal pre post =
  let post1 = ts_rename_bases subst post in
  let post2 =
    ts_reuse_memexec withdrawal post1 (ts_filter_memexec withdrawal pre)
  in
  ts_finalize_call pre post2

(** val mt_start_recursive_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
    list -> (zone * deps) list -> multi_taint_state -> multi_taint_state **)

let mt_start_recursive_call postdom call_stmt callee_zone subst args = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (am_map (fun _ ts ->
      ts_start_recursive_call postdom call_stmt callee_zone subst args ts) m)

(** val mt_finalize_recursive_call :
    (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
    multi_taint_state -> multi_taint_state **)

let mt_finalize_recursive_call subst withdrawal pre post =
  match pre with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match post with
     | MTTop -> MTTop
     | MTMap m_post ->
       MTMap
         (am_merge (fun _ s1 s2 ->
           let s = ts_finalize_recursive_call subst withdrawal s1 s2 in
           if ts_is_empty s then None else Some s) (fun _ s1 ->
           let s = ts_finalize_recursive_call subst withdrawal s1 ts_empty in
           if ts_is_empty s then None else Some s) (fun _ s2 ->
           let s = ts_finalize_recursive_call subst withdrawal ts_empty s2 in
           if ts_is_empty s then None else Some s) m_pre m_post))

(** val mt_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    multi_taint_state -> multi_taint_state **)

let mt_assign postdom cur_stmt lv exp_deps = function
| MTTop -> MTTop
| MTMap m ->
  MTMap (am_map (fun _ ts -> ts_assign postdom cur_stmt lv exp_deps ts) m)

(** val mt_assume :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> multi_taint_state ->
    multi_taint_state **)

let mt_assume postdom cur_stmt exp_zone = function
| MTTop -> MTTop
| MTMap m ->
  MTMap (am_map (fun _ ts -> ts_assume postdom cur_stmt exp_zone ts) m)

(** val mt_start_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
    multi_taint_state -> multi_taint_state **)

let mt_start_call postdom call_stmt callee_zone args = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (am_map (fun _ ts -> ts_start_call postdom call_stmt callee_zone args ts)
      m)

(** val mt_finalize_call :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let mt_finalize_call pre post =
  match pre with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match post with
     | MTTop -> MTTop
     | MTMap m_post ->
       MTMap
         (am_merge (fun _ s1 s2 ->
           let s = ts_finalize_call s1 s2 in
           if ts_is_empty s then None else Some s) (fun _ s1 ->
           let s = ts_finalize_call s1 ts_empty in
           if ts_is_empty s then None else Some s) (fun _ s2 ->
           let s = ts_finalize_call ts_empty s2 in
           if ts_is_empty s then None else Some s) m_pre m_post))

(** val mt_enter_scope :
    bool -> zone list -> multi_taint_state -> multi_taint_state **)

let mt_enter_scope secure_flow private_zones st =
  if negb secure_flow
  then st
  else (match private_zones with
        | [] -> st
        | _ :: _ ->
          (match st with
           | MTTop -> MTTop
           | MTMap m ->
             let priv_z = fold_left z_join private_zones z_bottom in
             let cur = mt_find_or_empty ns_private m in
             let cur' = { ts_data = (z_join cur.ts_data priv_z); ts_control =
               cur.ts_control; ts_assumes = cur.ts_assumes; ts_tainted_call =
               cur.ts_tainted_call }
             in
             MTMap (am_add ns_private cur' m)))

(** val mt_leave_scope :
    bool -> base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_leave_scope is_recursive vars st =
  if is_recursive then st else mt_remove_bases vars st

type acsl_taint_kind =
| ATBoth
| ATDirect
| ATIndirect

(** val ts_acsl_taint :
    acsl_taint_kind -> zone -> single_taint_state -> single_taint_state **)

let ts_acsl_taint kind over_z st =
  match kind with
  | ATBoth ->
    { ts_data = (z_join st.ts_data over_z); ts_control =
      (z_join st.ts_control over_z); ts_assumes = st.ts_assumes;
      ts_tainted_call = st.ts_tainted_call }
  | ATDirect ->
    { ts_data = (z_join st.ts_data over_z); ts_control = st.ts_control;
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }
  | ATIndirect ->
    { ts_data = st.ts_data; ts_control = (z_join st.ts_control over_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_acsl_untaint :
    acsl_taint_kind -> zone -> single_taint_state -> single_taint_state **)

let ts_acsl_untaint kind under_z st =
  match kind with
  | ATBoth ->
    { ts_data = (z_diff st.ts_data under_z); ts_control =
      (z_diff st.ts_control under_z); ts_assumes = st.ts_assumes;
      ts_tainted_call = st.ts_tainted_call }
  | ATDirect ->
    { ts_data = (z_diff st.ts_data under_z); ts_control = st.ts_control;
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }
  | ATIndirect ->
    { ts_data = st.ts_data; ts_control = (z_diff st.ts_control under_z);
      ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val mt_acsl_taint :
    taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
    multi_taint_state **)

let mt_acsl_taint namespaces kind over_z = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (fold_left (fun acc ns ->
      if Zarith_shim.z_leb Zarith_shim.z_zero ns
      then am_add ns (ts_acsl_taint kind over_z (mt_find_or_empty ns acc)) acc
      else acc) namespaces m)

(** val mt_acsl_untaint :
    taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
    multi_taint_state **)

let mt_acsl_untaint namespaces kind under_z = function
| MTTop -> MTTop
| MTMap m ->
  MTMap
    (am_map (fun ns ts ->
      if existsb (Zarith_shim.z_eqb ns) namespaces
      then ts_acsl_untaint kind under_z ts
      else ts) m)

(** val ts_logic_assign :
    zone list -> zone -> zone -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_logic_assign from_zones lhs_indirect dst_zone pre_st cur_st =
  let data_tainted =
    existsb (fun z0 -> z_intersects pre_st.ts_data z0) from_zones
  in
  let ctrl_tainted =
    (||)
      ((||) (ts_is_in_tainted_scope cur_st)
        (ts_intersects pre_st lhs_indirect))
      (existsb (fun z0 -> z_intersects pre_st.ts_control z0) from_zones)
  in
  { ts_data =
  (if data_tainted then z_join cur_st.ts_data dst_zone else cur_st.ts_data);
  ts_control =
  (if ctrl_tainted
   then z_join cur_st.ts_control dst_zone
   else cur_st.ts_control);
  ts_assumes = cur_st.ts_assumes; ts_tainted_call = cur_st.ts_tainted_call }

(** val mt_logic_assign :
    zone list -> zone -> zone -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let mt_logic_assign from_zones lhs_indirect dst_zone pre_st cur_st =
  match pre_st with
  | MTTop -> MTTop
  | MTMap m_pre ->
    (match cur_st with
     | MTTop -> MTTop
     | MTMap m_cur ->
       MTMap
         (am_merge (fun _ s_cur s_pre -> Some
           (ts_logic_assign from_zones lhs_indirect dst_zone s_pre s_cur))
           (fun _ s_cur -> Some
           (ts_logic_assign from_zones lhs_indirect dst_zone ts_empty s_cur))
           (fun _ s_pre ->
           let s =
             ts_logic_assign from_zones lhs_indirect dst_zone s_pre ts_empty
           in
           if ts_is_empty s then None else Some s) m_cur m_pre))

(** val ts_auto_taint_buf :
    model_env -> base_id0 -> single_taint_state -> single_taint_state **)

let ts_auto_taint_buf env buf_base st =
  let buf_zone = z_of_bases env (buf_base :: []) in
  { ts_data = (z_join st.ts_data buf_zone); ts_control = st.ts_control;
  ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val mt_auto_taint_buf :
    model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
    multi_taint_state **)

let mt_auto_taint_buf env ns buf_bases st =
  let z0 =
    if existsb (fun b -> Zarith_shim.z_ltb b Zarith_shim.z_zero) buf_bases
    then z_top
    else z_of_bases env buf_bases
  in
  mt_acsl_taint (ns :: []) ATDirect z0 st

(** val mt_leave_scope_upstream :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let mt_leave_scope_upstream =
  mt_remove_bases

(** val ts_filter_upstream :
    base_id0 list -> single_taint_state -> single_taint_state **)

let ts_filter_upstream bases st =
  let keep = fun b -> base_in_list bases b in
  { ts_data = (z_filter_base keep st.ts_data); ts_control =
  (z_filter_base keep st.ts_control); ts_assumes = ss_empty; ts_tainted_call =
  st.ts_tainted_call }

(** val ts_is_included_upstream :
    single_taint_state -> single_taint_state -> bool **)

let ts_is_included_upstream t1 t2 =
  (&&) (z_is_included t1.ts_data t2.ts_data)
    (z_is_included t1.ts_control t2.ts_control)

(** val ts_start_call_upstream :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> (zone * deps) list ->
    single_taint_state -> single_taint_state **)

let ts_start_call_upstream postdom call_stmt args st =
  ts_start_call postdom call_stmt z_bottom args st

(** val ts_logic_assign_upstream :
    zone list -> zone -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let ts_logic_assign_upstream from_zones dst_zone pre_st cur_st =
  if existsb (ts_intersects pre_st) from_zones
  then { ts_data = (z_join cur_st.ts_data dst_zone); ts_control =
         cur_st.ts_control; ts_assumes = cur_st.ts_assumes; ts_tainted_call =
         cur_st.ts_tainted_call }
  else cur_st

(** val ts_auto_taint_buf_upstream :
    base_id0 -> single_taint_state -> single_taint_state **)

let ts_auto_taint_buf_upstream buf_base st =
  let byte0 =
    z_inject buf_base (IItvList ((Zarith_shim.z_zero, (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))) :: []))
  in
  { ts_data = (z_join st.ts_data byte0); ts_control = st.ts_control;
  ts_assumes = st.ts_assumes; ts_tainted_call = st.ts_tainted_call }

(** val ts_slevel_postdom_fixed :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps
    -> single_taint_state -> single_taint_state -> single_taint_state **)

let ts_slevel_postdom_fixed postdom post_stmt lv_f lv_t exp_deps st_f st_t =
  let st_merged = ts_join st_f st_t in
  let lv_merged = { lv_data = (z_join lv_f.lv_data lv_t.lv_data);
    lv_indirect = (z_join lv_f.lv_indirect lv_t.lv_indirect);
    lv_is_singleton = false }
  in
  ts_assign postdom post_stmt lv_merged exp_deps st_merged

(** val memexec_extend_bases :
    base_id0 list -> base_id0 list -> base_id0 list **)

let memexec_extend_bases c_bases logic_written =
  app c_bases (filter (fun b -> negb (base_in_list c_bases b)) logic_written)

(** val ss_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool **)

let ss_scope_closes_at postdom cur assumes =
  existsb (fun s -> postdom cur s) assumes

(** val ts_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool **)

let ts_scope_closes_at postdom cur st =
  ss_scope_closes_at postdom cur st.ts_assumes

(** val mt_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool **)

let mt_scope_closes_at postdom cur = function
| MTTop -> false
| MTMap m -> existsb (fun kv -> ts_scope_closes_at postdom cur (snd kv)) m

(** val partitions_must_merge :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set list -> bool **)

let partitions_must_merge postdom cur partitions =
  existsb (ss_scope_closes_at postdom cur) partitions

(** val ts_merge_partitions :
    single_taint_state list -> single_taint_state **)

let ts_merge_partitions partitions =
  fold_right ts_join ts_empty partitions

(** val ts_partition_merge_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    single_taint_state list -> single_taint_state **)

let ts_partition_merge_assign postdom cur lv exp_deps partitions =
  ts_assign postdom cur lv exp_deps (ts_merge_partitions partitions)

(** val api_taint_leb : taint_kind -> taint_kind -> bool **)

let api_taint_leb =
  taint_leb

(** val api_taint_eqb : taint_kind -> taint_kind -> bool **)

let api_taint_eqb =
  taint_eqb

(** val api_taint_join : taint_kind -> taint_kind -> taint_kind **)

let api_taint_join =
  taint_join

(** val api_taint_meet : taint_kind -> taint_kind -> taint_kind **)

let api_taint_meet =
  taint_meet

(** val api_taint_lat_ops : taint_kind lat_ops **)

let api_taint_lat_ops =
  taint_lat_ops

(** val api_tlmb_empty : taint_lmb **)

let api_tlmb_empty =
  tlmb_empty

(** val api_tlmb_top : taint_lmb **)

let api_tlmb_top =
  tlmb_top

(** val api_tlmb_bottom : taint_lmb **)

let api_tlmb_bottom =
  tlmb_bottom

(** val api_tlmb_find : model_env -> taint_lmb -> zone -> taint_kind **)

let api_tlmb_find =
  tlmb_find

(** val api_tlmb_add_binding :
    model_env -> bool -> taint_lmb -> zone -> taint_kind -> taint_lmb **)

let api_tlmb_add_binding =
  tlmb_add_binding

(** val api_tlmb_add_binding_loc :
    model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb **)

let api_tlmb_add_binding_loc =
  tlmb_add_binding_loc

(** val api_tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb **)

let api_tlmb_join =
  tlmb_join

(** val api_tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool **)

let api_tlmb_is_included =
  tlmb_is_included

(** val api_tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb **)

let api_tlmb_remove_base =
  tlmb_remove_base

(** val api_tlmb_filter_base :
    (base_id0 -> bool) -> taint_lmb -> taint_lmb **)

let api_tlmb_filter_base =
  tlmb_filter_base

(** val api_ts_to_lmb : model_env -> single_taint_state -> taint_lmb **)

let api_ts_to_lmb =
  ts_to_lmb

(** val api_z_bottom : zone **)

let api_z_bottom =
  z_bottom

(** val api_z_top : zone **)

let api_z_top =
  z_top

(** val api_z_inject : base_id0 -> int_intervals -> zone **)

let api_z_inject =
  z_inject

(** val api_z_add : base_id0 -> int_intervals -> zone -> zone **)

let api_z_add =
  z_add

(** val api_z_join : zone -> zone -> zone **)

let api_z_join =
  z_join

(** val api_z_diff : zone -> zone -> zone **)

let api_z_diff =
  z_diff

(** val api_z_narrow : zone -> zone -> zone **)

let api_z_narrow =
  z_narrow

(** val api_z_is_included : zone -> zone -> bool **)

let api_z_is_included =
  z_is_included

(** val api_z_intersects : zone -> zone -> bool **)

let api_z_intersects =
  z_intersects

(** val api_z_of_bases : model_env -> base_id0 list -> zone **)

let api_z_of_bases =
  z_of_bases

(** val api_zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool **)

let api_zone_memb =
  zone_memb

(** val api_ss_empty : stmt_set **)

let api_ss_empty =
  ss_empty

(** val api_ss_add : stmt_id -> stmt_set -> stmt_set **)

let api_ss_add =
  ss_add

(** val api_ss_union : stmt_set -> stmt_set -> stmt_set **)

let api_ss_union =
  ss_union

(** val api_ss_inter : stmt_set -> stmt_set -> stmt_set **)

let api_ss_inter =
  ss_inter

(** val api_ss_included : stmt_set -> stmt_set -> bool **)

let api_ss_included =
  ss_included

(** val api_ss_mem : stmt_id -> stmt_set -> bool **)

let api_ss_mem =
  ss_mem

(** val api_ts_empty : single_taint_state **)

let api_ts_empty =
  ts_empty

(** val api_ts_top : single_taint_state **)

let api_ts_top =
  ts_top

(** val api_ts_join :
    single_taint_state -> single_taint_state -> single_taint_state **)

let api_ts_join =
  ts_join

(** val api_ts_widen :
    single_taint_state -> single_taint_state -> single_taint_state **)

let api_ts_widen =
  ts_widen

(** val api_ts_narrow :
    single_taint_state -> single_taint_state -> single_taint_state **)

let api_ts_narrow =
  ts_narrow

(** val api_ts_is_included :
    single_taint_state -> single_taint_state -> bool **)

let api_ts_is_included =
  ts_is_included

(** val api_ts_intersects : single_taint_state -> zone -> bool **)

let api_ts_intersects =
  ts_intersects

(** val api_ts_is_in_tainted_scope : single_taint_state -> bool **)

let api_ts_is_in_tainted_scope =
  ts_is_in_tainted_scope

(** val api_ts_bit_taint :
    single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind **)

let api_ts_bit_taint =
  ts_bit_taint

(** val api_ts_write :
    bool -> bool -> bool -> zone -> single_taint_state -> single_taint_state **)

let api_ts_write =
  ts_write

(** val api_ts_remove_bases :
    base_id0 list -> single_taint_state -> single_taint_state **)

let api_ts_remove_bases =
  ts_remove_bases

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

(** val api_mt_join :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let api_mt_join =
  mt_join

(** val api_mt_widen :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let api_mt_widen =
  mt_widen

(** val api_mt_narrow :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let api_mt_narrow =
  mt_narrow

(** val api_mt_is_included :
    multi_taint_state -> multi_taint_state -> bool **)

let api_mt_is_included =
  mt_is_included

(** val api_mt_is_tainted :
    taint_ns list -> multi_taint_state -> zone -> taint_kind **)

let api_mt_is_tainted =
  mt_is_tainted

(** val api_mt_taint_names_by_kind :
    multi_taint_state -> zone -> taint_names_by_kind or_top **)

let api_mt_taint_names_by_kind =
  mt_taint_names_by_kind

(** val api_mt_remove_bases :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let api_mt_remove_bases =
  mt_remove_bases

(** val api_mt_relate : base_id0 list -> multi_taint_state -> base_set0 **)

let api_mt_relate =
  mt_relate

(** val api_mt_filter :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let api_mt_filter =
  mt_filter

(** val api_mt_reuse :
    base_id0 list -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_reuse =
  mt_reuse

(** val api_ts_eval_deps : single_taint_state -> deps -> eval_taint **)

let api_ts_eval_deps =
  ts_eval_deps

(** val api_et_kind : eval_taint -> taint_kind **)

let api_et_kind =
  et_kind

(** val api_ts_filter_assumes :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
    single_taint_state **)

let api_ts_filter_assumes =
  ts_filter_assumes

(** val api_ts_assume :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> single_taint_state ->
    single_taint_state **)

let api_ts_assume =
  ts_assume

(** val api_ts_assign_aux :
    lval_info -> deps -> single_taint_state -> single_taint_state **)

let api_ts_assign_aux =
  ts_assign_aux

(** val api_ts_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    single_taint_state -> single_taint_state **)

let api_ts_assign =
  ts_assign

(** val api_ts_assign_loc :
    model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> zone
    -> deps -> single_taint_state -> single_taint_state **)

let api_ts_assign_loc =
  ts_assign_loc

(** val api_ts_start_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
    single_taint_state -> single_taint_state **)

let api_ts_start_call =
  ts_start_call

(** val api_ts_finalize_call :
    single_taint_state -> single_taint_state -> single_taint_state **)

let api_ts_finalize_call =
  ts_finalize_call

(** val api_ts_rename_bases :
    (base_id0 * base_id0) list -> single_taint_state -> single_taint_state **)

let api_ts_rename_bases =
  ts_rename_bases

(** val api_ts_start_recursive_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
    list -> (zone * deps) list -> single_taint_state -> single_taint_state **)

let api_ts_start_recursive_call =
  ts_start_recursive_call

(** val api_ts_finalize_recursive_call :
    (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
    single_taint_state -> single_taint_state **)

let api_ts_finalize_recursive_call =
  ts_finalize_recursive_call

(** val api_mt_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    multi_taint_state -> multi_taint_state **)

let api_mt_assign =
  mt_assign

(** val api_mt_assume :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> multi_taint_state ->
    multi_taint_state **)

let api_mt_assume =
  mt_assume

(** val api_mt_start_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
    multi_taint_state -> multi_taint_state **)

let api_mt_start_call =
  mt_start_call

(** val api_mt_finalize_call :
    multi_taint_state -> multi_taint_state -> multi_taint_state **)

let api_mt_finalize_call =
  mt_finalize_call

(** val api_mt_start_recursive_call :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
    list -> (zone * deps) list -> multi_taint_state -> multi_taint_state **)

let api_mt_start_recursive_call =
  mt_start_recursive_call

(** val api_mt_finalize_recursive_call :
    (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
    multi_taint_state -> multi_taint_state **)

let api_mt_finalize_recursive_call =
  mt_finalize_recursive_call

(** val api_mt_enter_scope :
    bool -> zone list -> multi_taint_state -> multi_taint_state **)

let api_mt_enter_scope =
  mt_enter_scope

(** val api_mt_leave_scope :
    bool -> base_id0 list -> multi_taint_state -> multi_taint_state **)

let api_mt_leave_scope =
  mt_leave_scope

(** val api_ts_acsl_taint :
    acsl_taint_kind -> zone -> single_taint_state -> single_taint_state **)

let api_ts_acsl_taint =
  ts_acsl_taint

(** val api_ts_acsl_untaint :
    acsl_taint_kind -> zone -> single_taint_state -> single_taint_state **)

let api_ts_acsl_untaint =
  ts_acsl_untaint

(** val api_mt_acsl_taint :
    taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
    multi_taint_state **)

let api_mt_acsl_taint =
  mt_acsl_taint

(** val api_mt_acsl_untaint :
    taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
    multi_taint_state **)

let api_mt_acsl_untaint =
  mt_acsl_untaint

(** val api_ts_logic_assign :
    zone list -> zone -> zone -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let api_ts_logic_assign =
  ts_logic_assign

(** val api_mt_logic_assign :
    zone list -> zone -> zone -> multi_taint_state -> multi_taint_state ->
    multi_taint_state **)

let api_mt_logic_assign =
  mt_logic_assign

(** val api_ts_auto_taint_buf :
    model_env -> base_id0 -> single_taint_state -> single_taint_state **)

let api_ts_auto_taint_buf =
  ts_auto_taint_buf

(** val api_mt_auto_taint_buf :
    model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
    multi_taint_state **)

let api_mt_auto_taint_buf =
  mt_auto_taint_buf

(** val api_mt_leave_scope_upstream :
    base_id0 list -> multi_taint_state -> multi_taint_state **)

let api_mt_leave_scope_upstream =
  mt_leave_scope_upstream

(** val api_ts_filter_upstream :
    base_id0 list -> single_taint_state -> single_taint_state **)

let api_ts_filter_upstream =
  ts_filter_upstream

(** val api_ts_is_included_upstream :
    single_taint_state -> single_taint_state -> bool **)

let api_ts_is_included_upstream =
  ts_is_included_upstream

(** val api_ts_start_call_upstream :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> (zone * deps) list ->
    single_taint_state -> single_taint_state **)

let api_ts_start_call_upstream =
  ts_start_call_upstream

(** val api_ts_logic_assign_upstream :
    zone list -> zone -> single_taint_state -> single_taint_state ->
    single_taint_state **)

let api_ts_logic_assign_upstream =
  ts_logic_assign_upstream

(** val api_ts_auto_taint_buf_upstream :
    base_id0 -> single_taint_state -> single_taint_state **)

let api_ts_auto_taint_buf_upstream =
  ts_auto_taint_buf_upstream

(** val api_memexec_extend_bases :
    base_id0 list -> base_id0 list -> base_id0 list **)

let api_memexec_extend_bases =
  memexec_extend_bases

(** val api_ss_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool **)

let api_ss_scope_closes_at =
  ss_scope_closes_at

(** val api_ts_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool **)

let api_ts_scope_closes_at =
  ts_scope_closes_at

(** val api_mt_scope_closes_at :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool **)

let api_mt_scope_closes_at =
  mt_scope_closes_at

(** val api_partitions_must_merge :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set list -> bool **)

let api_partitions_must_merge =
  partitions_must_merge

(** val api_ts_merge_partitions :
    single_taint_state list -> single_taint_state **)

let api_ts_merge_partitions =
  ts_merge_partitions

(** val api_ts_partition_merge_assign :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
    single_taint_state list -> single_taint_state **)

let api_ts_partition_merge_assign =
  ts_partition_merge_assign

(** val api_ts_slevel_postdom_fixed :
    (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps
    -> single_taint_state -> single_taint_state -> single_taint_state **)

let api_ts_slevel_postdom_fixed =
  ts_slevel_postdom_fixed

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
