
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



module Nat =
 struct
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
 end

module Pos =
 struct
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

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_top : int_intervals **)

let itv_top =
  IItvTop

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

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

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

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_top : zone **)

let z_top =
  ZTop (BSTop, Zarith_shim.z_zero)

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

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

(** val z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let z_filter_base f z0 = match z0 with
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> ZTop ((BSFin (ls_filter f l)), o))
| ZMap m -> ZMap (am_filter (fun k _ -> f k) m)

type thread_id = Zarith_shim.z

type mutex_id = Zarith_shim.z

type pos_id = Zarith_shim.z

type var_id = Zarith_shim.z

(** val main_thread_id : thread_id **)

let main_thread_id =
  Zarith_shim.z_one

type zset = Zarith_shim.z list

(** val zset_empty : zset **)

let zset_empty =
  []

(** val zset_singleton : Zarith_shim.z -> zset **)

let zset_singleton x =
  x :: []

(** val zset_memb : Zarith_shim.z -> zset -> bool **)

let zset_memb x s =
  existsb (Zarith_shim.z_eqb x) s

(** val zset_add : Zarith_shim.z -> zset -> zset **)

let zset_add =
  ls_add

(** val zset_remove : Zarith_shim.z -> zset -> zset **)

let zset_remove =
  ls_remove

(** val zset_union : zset -> zset -> zset **)

let zset_union =
  ls_union

(** val zset_inter : zset -> zset -> zset **)

let zset_inter =
  ls_inter

(** val zset_is_empty : zset -> bool **)

let zset_is_empty = function
| [] -> true
| _ :: _ -> false

(** val zset_disjoint : zset -> zset -> bool **)

let zset_disjoint s1 s2 =
  zset_is_empty (zset_inter s1 s2)

(** val zset_subset : zset -> zset -> bool **)

let zset_subset s1 s2 =
  forallb (fun x -> zset_memb x s2) s1

(** val zset_eqb : zset -> zset -> bool **)

let zset_eqb s1 s2 =
  (&&) (zset_subset s1 s2) (zset_subset s2 s1)

type trilean =
| TTrue
| TFalse
| TUnknown

(** val tri_eqb : trilean -> trilean -> bool **)

let tri_eqb a b =
  match a with
  | TTrue -> (match b with
              | TTrue -> true
              | _ -> false)
  | TFalse -> (match b with
               | TFalse -> true
               | _ -> false)
  | TUnknown -> (match b with
                 | TUnknown -> true
                 | _ -> false)

(** val tri_leb : trilean -> trilean -> bool **)

let tri_leb a b = match b with
| TUnknown -> true
| _ -> tri_eqb a b

(** val tri_join : trilean -> trilean -> trilean **)

let tri_join a b =
  if tri_eqb a b then a else TUnknown

(** val tri_maybe_true : trilean -> bool **)

let tri_maybe_true = function
| TFalse -> false
| _ -> true

(** val tri_maybe_false : trilean -> bool **)

let tri_maybe_false = function
| TTrue -> false
| _ -> true

type thread_mult =
| MUnique
| MReplicated

(** val mult_leb : thread_mult -> thread_mult -> bool **)

let mult_leb m1 m2 =
  match m1 with
  | MUnique -> true
  | MReplicated -> (match m2 with
                    | MUnique -> false
                    | MReplicated -> true)

(** val mult_join : thread_mult -> thread_mult -> thread_mult **)

let mult_join m1 m2 =
  match m1 with
  | MUnique -> m2
  | MReplicated -> MReplicated

(** val mult_is_replicated : thread_mult -> bool **)

let mult_is_replicated = function
| MUnique -> false
| MReplicated -> true

type thread_status = { ts_running : trilean; ts_canceled : trilean;
                       ts_mult : thread_mult }

(** val ts_default : thread_status **)

let ts_default =
  { ts_running = TFalse; ts_canceled = TFalse; ts_mult = MUnique }

(** val ts_top : thread_status **)

let ts_top =
  { ts_running = TUnknown; ts_canceled = TUnknown; ts_mult = MReplicated }

(** val ts_leb : thread_status -> thread_status -> bool **)

let ts_leb s1 s2 =
  (&&)
    ((&&) (tri_leb s1.ts_running s2.ts_running)
      (tri_leb s1.ts_canceled s2.ts_canceled))
    (mult_leb s1.ts_mult s2.ts_mult)

(** val ts_join : thread_status -> thread_status -> thread_status **)

let ts_join s1 s2 =
  { ts_running = (tri_join s1.ts_running s2.ts_running); ts_canceled =
    (tri_join s1.ts_canceled s2.ts_canceled); ts_mult =
    (mult_join s1.ts_mult s2.ts_mult) }

type mutex_status =
| MLocked
| MUnlocked

(** val ms_eqb : mutex_status -> mutex_status -> bool **)

let ms_eqb a b =
  match a with
  | MLocked -> (match b with
                | MLocked -> true
                | MUnlocked -> false)
  | MUnlocked -> (match b with
                  | MLocked -> false
                  | MUnlocked -> true)

(** val ms_leb : mutex_status -> mutex_status -> bool **)

let ms_leb a b =
  match a with
  | MLocked -> true
  | MUnlocked -> (match b with
                  | MLocked -> false
                  | MUnlocked -> true)

(** val ms_join : mutex_status -> mutex_status -> mutex_status **)

let ms_join a b =
  match a with
  | MLocked -> b
  | MUnlocked -> MUnlocked

type aval =
| ATop
| ASet of zset

(** val aval_bot : aval **)

let aval_bot =
  ASet []

(** val aval_singleton : Zarith_shim.z -> aval **)

let aval_singleton v =
  ASet (v :: [])

(** val aval_is_included : aval -> aval -> bool **)

let aval_is_included a1 a2 =
  match a1 with
  | ATop -> (match a2 with
             | ATop -> true
             | ASet _ -> false)
  | ASet l1 -> (match a2 with
                | ATop -> true
                | ASet l2 -> zset_subset l1 l2)

(** val aval_join : aval -> aval -> aval **)

let aval_join a1 a2 =
  match a1 with
  | ATop -> ATop
  | ASet l1 ->
    (match a2 with
     | ATop -> ATop
     | ASet l2 -> ASet (zset_union l1 l2))

(** val aval_narrow : aval -> aval -> aval **)

let aval_narrow a1 a2 =
  match a1 with
  | ATop -> a2
  | ASet l1 -> (match a2 with
                | ATop -> a1
                | ASet l2 -> ASet (zset_inter l1 l2))

(** val aval_widen : int -> aval -> aval -> aval **)

let aval_widen cap a1 a2 =
  match aval_join a1 a2 with
  | ATop -> ATop
  | ASet l -> if Nat.leb (length l) cap then ASet l else ATop

type abs_mem =
| MTop
| MMap of (base_id0 * aval) list

(** val am_get : base_id0 -> abs_mem -> aval **)

let am_get b = function
| MTop -> ATop
| MMap m -> (match am_find b m with
             | Some v -> v
             | None -> ATop)

(** val am_set : base_id0 -> aval -> abs_mem -> abs_mem **)

let am_set b v = function
| MTop ->
  if Zarith_shim.z_leb Zarith_shim.z_zero b then MMap ((b, v) :: []) else MTop
| MMap m ->
  if Zarith_shim.z_leb Zarith_shim.z_zero b
  then MMap (am_add b v m)
  else MMap m

(** val am_join : abs_mem -> abs_mem -> abs_mem **)

let am_join am1 am2 =
  match am1 with
  | MTop -> MTop
  | MMap m1 ->
    (match am2 with
     | MTop -> MTop
     | MMap m2 ->
       MMap
         (am_merge (fun _ v1 v2 ->
           match aval_join v1 v2 with
           | ATop -> None
           | ASet l -> Some (ASet l)) (fun _ _ -> None) (fun _ _ -> None) m1
           m2))

(** val am_widen : int -> abs_mem -> abs_mem -> abs_mem **)

let am_widen cap am1 am2 =
  match am1 with
  | MTop -> MTop
  | MMap m1 ->
    (match am2 with
     | MTop -> MTop
     | MMap m2 ->
       MMap
         (am_merge (fun _ v1 v2 ->
           match aval_widen cap v1 v2 with
           | ATop -> None
           | ASet l -> Some (ASet l)) (fun _ _ -> None) (fun _ _ -> None) m1
           m2))

(** val am_is_included : abs_mem -> abs_mem -> bool **)

let am_is_included am1 am2 =
  match am1 with
  | MTop ->
    (match am2 with
     | MTop -> true
     | MMap m2 -> forallb (fun kv -> aval_is_included ATop (snd kv)) m2)
  | MMap m1 ->
    (match am2 with
     | MTop -> true
     | MMap m2 ->
       forallb (fun kv ->
         aval_is_included (am_get (fst kv) (MMap m1)) (snd kv)) m2)

(** val am_overwrite_bases : zset -> abs_mem -> abs_mem -> abs_mem **)

let am_overwrite_bases bs on_mem by_mem =
  match on_mem with
  | MTop ->
    (match by_mem with
     | MTop -> MTop
     | MMap mb -> MMap (am_filter (fun k _ -> zset_memb k bs) mb))
  | MMap mo ->
    (match by_mem with
     | MTop -> MMap (am_filter (fun k _ -> negb (zset_memb k bs)) mo)
     | MMap mb ->
       MMap
         (am_merge (fun k vo vb ->
           if zset_memb k bs then Some vb else Some vo) (fun k vo ->
           if zset_memb k bs then None else Some vo) (fun k vb ->
           if zset_memb k bs then Some vb else None) mo mb))

(** val am_project_bases : zset -> abs_mem -> abs_mem **)

let am_project_bases bs = function
| MTop -> MTop
| MMap m -> MMap (am_filter (fun k _ -> zset_memb k bs) m)

type access_fp = { acc_read : zone; acc_write : zone }

(** val access_bottom : access_fp **)

let access_bottom =
  { acc_read = z_bottom; acc_write = z_bottom }

(** val access_join : access_fp -> access_fp -> access_fp **)

let access_join a1 a2 =
  { acc_read = (z_join a1.acc_read a2.acc_read); acc_write =
    (z_join a1.acc_write a2.acc_write) }

(** val access_write_bases : zset -> access_fp -> zset **)

let access_write_bases shared a =
  match z_get_bases a.acc_write with
  | BSTop -> shared
  | BSFin wb -> zset_inter shared wb

(** val access_touches_shared : zset -> access_fp -> bool **)

let access_touches_shared shared a =
  match z_get_bases (z_join a.acc_read a.acc_write) with
  | BSTop -> negb (zset_is_empty shared)
  | BSFin ab -> negb (zset_disjoint shared ab)

type thread_reg = (thread_id * thread_status) list

(** val tr_top : thread_reg **)

let tr_top =
  []

(** val tr_empty : thread_reg **)

let tr_empty =
  []

(** val tr_find : thread_id -> thread_reg -> thread_status option **)

let tr_find =
  am_find

(** val tr_status : thread_id -> thread_reg -> thread_status **)

let tr_status t tr =
  match tr_find t tr with
  | Some st -> st
  | None -> ts_top

(** val tr_is_included : thread_reg -> thread_reg -> bool **)

let tr_is_included tr1 tr2 =
  forallb (fun kv ->
    match tr_find (fst kv) tr1 with
    | Some st1 -> ts_leb st1 (snd kv)
    | None -> ts_leb ts_top (snd kv)) tr2

(** val tr_join : thread_reg -> thread_reg -> thread_reg **)

let tr_join tr1 tr2 =
  am_merge (fun _ s1 s2 -> Some (ts_join s1 s2)) (fun _ _ -> None) (fun _ _ ->
    None) tr1 tr2

(** val tr_narrow : thread_reg -> thread_reg -> thread_reg **)

let tr_narrow tr1 tr2 =
  am_merge (fun _ s1 s2 -> Some (ts_join s1 s2)) (fun _ s1 -> Some s1)
    (fun _ s2 -> Some s2) tr1 tr2

(** val tr_register_one : thread_id -> thread_reg -> thread_reg **)

let tr_register_one t tr =
  match tr_find t tr with
  | Some st ->
    am_add t { ts_running = st.ts_running; ts_canceled = st.ts_canceled;
      ts_mult = MReplicated } tr
  | None -> am_add t ts_default tr

(** val tr_register_list : thread_id list -> thread_reg -> thread_reg **)

let rec tr_register_list ts tr =
  match ts with
  | [] -> tr
  | t :: r -> tr_register_list r (tr_register_one t tr)

(** val ts_on_start : thread_status -> thread_status **)

let ts_on_start st =
  { ts_running = TTrue; ts_canceled = st.ts_canceled; ts_mult =
    (if tri_maybe_true st.ts_running then MReplicated else st.ts_mult) }

(** val ts_on_suspend : thread_status -> thread_status **)

let ts_on_suspend st =
  { ts_running = TFalse; ts_canceled = st.ts_canceled; ts_mult = st.ts_mult }

(** val ts_on_cancel : thread_status -> thread_status **)

let ts_on_cancel st =
  { ts_running = st.ts_running; ts_canceled = TTrue; ts_mult = st.ts_mult }

(** val tr_weak_update_list :
    (thread_status -> thread_status) -> thread_id list -> thread_reg ->
    thread_reg **)

let rec tr_weak_update_list f keys tr =
  match keys with
  | [] -> tr
  | t :: r ->
    let tr' =
      match tr_find t tr with
      | Some st -> am_add t (ts_join st (f st)) tr
      | None -> tr
    in
    tr_weak_update_list f r tr'

(** val tr_update :
    (thread_status -> thread_status) -> zset option -> thread_reg ->
    thread_reg **)

let tr_update f keys tr =
  match keys with
  | Some ks ->
    (match ks with
     | [] -> tr_top
     | t :: l ->
       (match l with
        | [] -> let st = tr_status t tr in am_add t (f st) tr
        | _ :: _ -> tr_weak_update_list f ks tr))
  | None -> tr_top

(** val tr_start : zset option -> thread_reg -> thread_reg **)

let tr_start keys tr =
  tr_update ts_on_start keys tr

(** val tr_suspend : zset option -> thread_reg -> thread_reg **)

let tr_suspend keys tr =
  tr_update ts_on_suspend keys tr

(** val tr_cancel : zset option -> thread_reg -> thread_reg **)

let tr_cancel keys tr =
  tr_update ts_on_cancel keys tr

type mutex_reg = (mutex_id * mutex_status) list

(** val mr_top : mutex_reg **)

let mr_top =
  []

(** val mr_empty : mutex_reg **)

let mr_empty =
  []

(** val mr_find : mutex_id -> mutex_reg -> mutex_status option **)

let mr_find =
  am_find

(** val mr_status : mutex_id -> mutex_reg -> mutex_status **)

let mr_status m mr =
  match mr_find m mr with
  | Some st -> st
  | None -> MUnlocked

(** val mr_is_included : mutex_reg -> mutex_reg -> bool **)

let mr_is_included mr1 mr2 =
  forallb (fun kv ->
    match mr_find (fst kv) mr1 with
    | Some st1 -> ms_leb st1 (snd kv)
    | None -> ms_leb MUnlocked (snd kv)) mr2

(** val mr_join : mutex_reg -> mutex_reg -> mutex_reg **)

let mr_join mr1 mr2 =
  am_merge (fun _ s1 s2 -> Some (ms_join s1 s2)) (fun _ _ -> None) (fun _ _ ->
    None) mr1 mr2

(** val mr_narrow : mutex_reg -> mutex_reg -> mutex_reg **)

let mr_narrow mr1 mr2 =
  am_merge (fun _ s1 s2 -> Some (ms_join s1 s2)) (fun _ s1 -> Some s1)
    (fun _ s2 -> Some s2) mr1 mr2

(** val mr_locked_mutexes : mutex_reg -> zset **)

let mr_locked_mutexes mr =
  map fst (am_filter (fun _ st -> ms_eqb st MLocked) mr)

(** val mr_weak_update_list :
    (mutex_status -> mutex_status) -> mutex_id list -> mutex_reg -> mutex_reg **)

let rec mr_weak_update_list f keys mr =
  match keys with
  | [] -> mr
  | m :: r ->
    let mr' =
      match mr_find m mr with
      | Some st -> am_add m (ms_join st (f st)) mr
      | None -> mr
    in
    mr_weak_update_list f r mr'

(** val mr_update :
    (mutex_status -> mutex_status) -> zset option -> mutex_reg -> mutex_reg **)

let mr_update f keys mr =
  match keys with
  | Some ks ->
    (match ks with
     | [] -> mr_top
     | m :: l ->
       (match l with
        | [] -> am_add m (f (mr_status m mr)) mr
        | _ :: _ -> mr_weak_update_list f ks mr))
  | None -> mr_top

(** val mr_register_one : mutex_id -> mutex_reg -> mutex_reg **)

let mr_register_one m mr =
  match mr_find m mr with
  | Some _ -> mr
  | None -> am_add m MUnlocked mr

(** val mr_lock : zset option -> mutex_reg -> mutex_reg **)

let mr_lock keys mr =
  mr_update (fun _ -> MLocked) keys mr

(** val mr_unlock : zset option -> mutex_reg -> mutex_reg **)

let mr_unlock keys mr =
  mr_update (fun _ -> MUnlocked) keys mr

(** val locksets_protect : zset -> zset -> bool **)

let locksets_protect locks1 locks2 =
  negb (zset_disjoint locks1 locks2)

type res_map = (var_id * aval) list

(** val rm_read : var_id -> res_map -> aval **)

let rm_read v rm =
  match am_find v rm with
  | Some av -> av
  | None -> ATop

(** val rm_join : res_map -> res_map -> res_map **)

let rm_join rm1 rm2 =
  am_merge (fun _ a1 a2 -> Some (aval_join a1 a2)) (fun _ _ -> None)
    (fun _ _ -> None) rm1 rm2

(** val rm_widen : int -> res_map -> res_map -> res_map **)

let rm_widen cap rm1 rm2 =
  am_merge (fun _ a1 a2 -> Some (aval_widen cap a1 a2)) (fun _ _ -> None)
    (fun _ _ -> None) rm1 rm2

(** val rm_is_included : res_map -> res_map -> bool **)

let rm_is_included rm1 rm2 =
  forallb (fun kv -> aval_is_included (rm_read (fst kv) rm1) (snd kv)) rm2

type mt_domain_state = { mt_threads : thread_reg; mt_mutexes : mutex_reg;
                         mt_return : aval; mt_results : res_map }

(** val mt_top : mt_domain_state **)

let mt_top =
  { mt_threads = tr_top; mt_mutexes = mr_top; mt_return = ATop; mt_results =
    [] }

(** val mt_default : mt_domain_state **)

let mt_default =
  { mt_threads = tr_empty; mt_mutexes = mr_empty; mt_return = aval_bot;
    mt_results = [] }

(** val mt_empty : thread_id list -> mt_domain_state **)

let mt_empty isrs =
  let tr =
    tr_start (Some (main_thread_id :: []))
      (tr_register_list (main_thread_id :: isrs) tr_empty)
  in
  let tr0 = fold_left (fun acc t -> tr_start (Some (t :: [])) acc) isrs tr in
  { mt_threads = tr0; mt_mutexes = mr_empty; mt_return = aval_bot;
  mt_results = [] }

(** val mt_is_included : mt_domain_state -> mt_domain_state -> bool **)

let mt_is_included s1 s2 =
  (&&)
    ((&&)
      ((&&) (tr_is_included s1.mt_threads s2.mt_threads)
        (mr_is_included s1.mt_mutexes s2.mt_mutexes))
      (aval_is_included s1.mt_return s2.mt_return))
    (rm_is_included s1.mt_results s2.mt_results)

(** val mt_join : mt_domain_state -> mt_domain_state -> mt_domain_state **)

let mt_join s1 s2 =
  { mt_threads = (tr_join s1.mt_threads s2.mt_threads); mt_mutexes =
    (mr_join s1.mt_mutexes s2.mt_mutexes); mt_return =
    (aval_join s1.mt_return s2.mt_return); mt_results =
    (rm_join s1.mt_results s2.mt_results) }

(** val mt_widen :
    int -> mt_domain_state -> mt_domain_state -> mt_domain_state **)

let mt_widen cap s1 s2 =
  { mt_threads = (tr_join s1.mt_threads s2.mt_threads); mt_mutexes =
    (mr_join s1.mt_mutexes s2.mt_mutexes); mt_return =
    (aval_widen cap s1.mt_return s2.mt_return); mt_results =
    (rm_widen cap s1.mt_results s2.mt_results) }

(** val mt_narrow : mt_domain_state -> mt_domain_state -> mt_domain_state **)

let mt_narrow s1 s2 =
  { mt_threads = (tr_narrow s1.mt_threads s2.mt_threads); mt_mutexes =
    (mr_narrow s1.mt_mutexes s2.mt_mutexes); mt_return =
    (aval_narrow s1.mt_return s2.mt_return); mt_results =
    (am_merge (fun _ a1 a2 -> Some (aval_narrow a1 a2)) (fun _ a1 -> Some a1)
      (fun _ a2 -> Some a2) s1.mt_results s2.mt_results) }

(** val mt_locked_mutexes : mt_domain_state -> zset **)

let mt_locked_mutexes s =
  mr_locked_mutexes s.mt_mutexes

(** val mt_filter_memexec : zset -> mt_domain_state -> mt_domain_state **)

let mt_filter_memexec _ s =
  s

(** val mt_reuse_memexec :
    zset -> mt_domain_state -> mt_domain_state -> mt_domain_state **)

let mt_reuse_memexec _ _ prev_out =
  prev_out

type interference = { if_mem : abs_mem; if_locks : zset; if_access : access_fp }

(** val interf_is_included : interference -> interference -> bool **)

let interf_is_included l r =
  (&&)
    ((&&) (am_is_included l.if_mem r.if_mem)
      (z_is_included l.if_access.acc_write r.if_access.acc_write))
    (zset_subset r.if_locks l.if_locks)

(** val interf_join : interference -> interference -> interference **)

let interf_join l r =
  { if_mem = (am_join l.if_mem r.if_mem); if_locks =
    (zset_inter l.if_locks r.if_locks); if_access =
    (access_join l.if_access r.if_access) }

(** val interf_widen : int -> interference -> interference -> interference **)

let interf_widen cap l r =
  { if_mem = (am_widen cap l.if_mem r.if_mem); if_locks =
    (zset_inter l.if_locks r.if_locks); if_access =
    (access_join l.if_access r.if_access) }

type pos_entry = { pe_interf : interference; pe_counter : int }

type by_pos_map = (pos_id * pos_entry) list

(** val by_pos_add_and_widen :
    int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map **)

let by_pos_add_and_widen delay period cap pos i m =
  match am_find pos m with
  | Some prev ->
    if interf_is_included i prev.pe_interf
    then m
    else let joined = interf_join prev.pe_interf i in
         ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ ->
            am_add pos { pe_interf = (interf_widen cap prev.pe_interf joined);
              pe_counter = period } m)
            (fun c ->
            am_add pos { pe_interf = joined; pe_counter = c } m)
            prev.pe_counter)
  | None -> am_add pos { pe_interf = i; pe_counter = delay } m

type interf_table = { it_entries : (thread_id * interference) list;
                      it_shared : zset }

(** val can_thread_interfere :
    thread_id -> thread_id -> thread_reg -> bool **)

let can_thread_interfere cur_th other_th tr =
  let st = tr_status other_th tr in
  (&&) (tri_maybe_true st.ts_running)
    ((||) (negb (Zarith_shim.z_eqb other_th cur_th))
      (mult_is_replicated st.ts_mult))

(** val applicable_fold :
    thread_id -> thread_reg -> zset -> (thread_id * interference) list ->
    interference option -> interference option **)

let rec applicable_fold cur_th tr locks entries acc =
  match entries with
  | [] -> acc
  | p :: r ->
    let (th, i) = p in
    let acc' =
      if (&&) (can_thread_interfere cur_th th tr)
           (zset_disjoint locks i.if_locks)
      then (match acc with
            | Some prev -> Some (interf_join prev i)
            | None -> Some i)
      else acc
    in
    applicable_fold cur_th tr locks r acc'

(** val applicable_interferences :
    thread_id -> mt_domain_state -> interf_table -> interference option **)

let applicable_interferences cur_th st tbl =
  applicable_fold cur_th st.mt_threads (mt_locked_mutexes st) tbl.it_entries
    None

(** val inject_interferences :
    thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let inject_interferences cur_th st tbl mem =
  match applicable_interferences cur_th st tbl with
  | Some app ->
    let wb = access_write_bases tbl.it_shared app.if_access in
    let ov = am_overwrite_bases wb mem app.if_mem in am_join mem ov
  | None -> mem

(** val inject_after_change :
    thread_id -> mt_domain_state -> interf_table -> access_fp -> abs_mem ->
    abs_mem **)

let inject_after_change cur_th st tbl acc mem =
  if access_touches_shared tbl.it_shared acc
  then inject_interferences cur_th st tbl mem
  else mem

(** val inject_after_unlock :
    thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let inject_after_unlock =
  inject_interferences

type thread_base_access = { tba_thread : thread_id; tba_reads : zset;
                            tba_writes : zset }

(** val tba_all : thread_base_access -> zset **)

let tba_all a =
  zset_union a.tba_reads a.tba_writes

(** val pair_shared_bases :
    thread_reg -> thread_base_access -> thread_base_access -> zset **)

let pair_shared_bases tr a1 a2 =
  let can_race =
    (||) (negb (Zarith_shim.z_eqb a1.tba_thread a2.tba_thread))
      (mult_is_replicated (tr_status a1.tba_thread tr).ts_mult)
  in
  if can_race
  then zset_union (zset_inter a1.tba_writes (tba_all a2))
         (zset_inter a2.tba_writes (tba_all a1))
  else zset_empty

(** val compute_shared_bases_aux :
    thread_reg -> thread_base_access list -> thread_base_access list -> zset **)

let rec compute_shared_bases_aux tr xs all =
  match xs with
  | [] -> zset_empty
  | a1 :: r ->
    let row =
      fold_left (fun acc a2 -> zset_union acc (pair_shared_bases tr a1 a2))
        all zset_empty
    in
    zset_union row (compute_shared_bases_aux tr r all)

(** val compute_shared_bases :
    thread_reg -> thread_base_access list -> zset **)

let compute_shared_bases tr accesses =
  compute_shared_bases_aux tr accesses accesses

(** val mt_write_summary_widen : int -> abs_mem -> abs_mem -> abs_mem **)

let mt_write_summary_widen cap old_written new_written =
  am_widen cap old_written (am_join old_written new_written)

(** val fixpoint_inject_iter :
    int -> thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let rec fixpoint_inject_iter fuel cur_th st tbl mem =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> mem)
    (fun fuel' ->
    let next = inject_interferences cur_th st tbl mem in
    if am_is_included next mem
    then mem
    else fixpoint_inject_iter fuel' cur_th st tbl next)
    fuel

(** val api_zset_empty : zset **)

let api_zset_empty =
  zset_empty

(** val api_zset_singleton : Zarith_shim.z -> zset **)

let api_zset_singleton =
  zset_singleton

(** val api_zset_add : Zarith_shim.z -> zset -> zset **)

let api_zset_add =
  zset_add

(** val api_zset_remove : Zarith_shim.z -> zset -> zset **)

let api_zset_remove =
  zset_remove

(** val api_zset_union : zset -> zset -> zset **)

let api_zset_union =
  zset_union

(** val api_zset_inter : zset -> zset -> zset **)

let api_zset_inter =
  zset_inter

(** val api_zset_memb : Zarith_shim.z -> zset -> bool **)

let api_zset_memb =
  zset_memb

(** val api_zset_disjoint : zset -> zset -> bool **)

let api_zset_disjoint =
  zset_disjoint

(** val api_zset_subset : zset -> zset -> bool **)

let api_zset_subset =
  zset_subset

(** val api_zset_eqb : zset -> zset -> bool **)

let api_zset_eqb =
  zset_eqb

(** val api_tri_true : trilean **)

let api_tri_true =
  TTrue

(** val api_tri_false : trilean **)

let api_tri_false =
  TFalse

(** val api_tri_unknown : trilean **)

let api_tri_unknown =
  TUnknown

(** val api_tri_eqb : trilean -> trilean -> bool **)

let api_tri_eqb =
  tri_eqb

(** val api_tri_leb : trilean -> trilean -> bool **)

let api_tri_leb =
  tri_leb

(** val api_tri_join : trilean -> trilean -> trilean **)

let api_tri_join =
  tri_join

(** val api_tri_maybe_true : trilean -> bool **)

let api_tri_maybe_true =
  tri_maybe_true

(** val api_tri_maybe_false : trilean -> bool **)

let api_tri_maybe_false =
  tri_maybe_false

(** val api_mult_unique : thread_mult **)

let api_mult_unique =
  MUnique

(** val api_mult_replicated : thread_mult **)

let api_mult_replicated =
  MReplicated

(** val api_mult_join : thread_mult -> thread_mult -> thread_mult **)

let api_mult_join =
  mult_join

(** val api_mult_is_replicated : thread_mult -> bool **)

let api_mult_is_replicated =
  mult_is_replicated

(** val api_ts_default : thread_status **)

let api_ts_default =
  ts_default

(** val api_ts_top : thread_status **)

let api_ts_top =
  ts_top

(** val api_ts_make : trilean -> trilean -> thread_mult -> thread_status **)

let api_ts_make r c m =
  { ts_running = r; ts_canceled = c; ts_mult = m }

(** val api_ts_join : thread_status -> thread_status -> thread_status **)

let api_ts_join =
  ts_join

(** val api_ts_leb : thread_status -> thread_status -> bool **)

let api_ts_leb =
  ts_leb

(** val api_ms_locked : mutex_status **)

let api_ms_locked =
  MLocked

(** val api_ms_unlocked : mutex_status **)

let api_ms_unlocked =
  MUnlocked

(** val api_ms_join : mutex_status -> mutex_status -> mutex_status **)

let api_ms_join =
  ms_join

(** val api_ms_leb : mutex_status -> mutex_status -> bool **)

let api_ms_leb =
  ms_leb

(** val api_aval_top : aval **)

let api_aval_top =
  ATop

(** val api_aval_bot : aval **)

let api_aval_bot =
  aval_bot

(** val api_aval_singleton : Zarith_shim.z -> aval **)

let api_aval_singleton =
  aval_singleton

(** val api_aval_join : aval -> aval -> aval **)

let api_aval_join =
  aval_join

(** val api_aval_widen : int -> aval -> aval -> aval **)

let api_aval_widen =
  aval_widen

(** val api_aval_is_included : aval -> aval -> bool **)

let api_aval_is_included =
  aval_is_included

(** val api_mem_top : abs_mem **)

let api_mem_top =
  MTop

(** val api_mem_empty : abs_mem **)

let api_mem_empty =
  MMap []

(** val api_mem_get : base_id0 -> abs_mem -> aval **)

let api_mem_get =
  am_get

(** val api_mem_set : base_id0 -> aval -> abs_mem -> abs_mem **)

let api_mem_set =
  am_set

(** val api_mem_join : abs_mem -> abs_mem -> abs_mem **)

let api_mem_join =
  am_join

(** val api_mem_widen : int -> abs_mem -> abs_mem -> abs_mem **)

let api_mem_widen =
  am_widen

(** val api_mem_is_included : abs_mem -> abs_mem -> bool **)

let api_mem_is_included =
  am_is_included

(** val api_mem_overwrite : zset -> abs_mem -> abs_mem -> abs_mem **)

let api_mem_overwrite =
  am_overwrite_bases

(** val api_mem_project : zset -> abs_mem -> abs_mem **)

let api_mem_project =
  am_project_bases

(** val api_zone_bottom : zone **)

let api_zone_bottom =
  z_bottom

(** val api_zone_top : zone **)

let api_zone_top =
  z_top

(** val api_zone_base : base_id0 -> zone **)

let api_zone_base b =
  z_inject b itv_top

(** val api_zone_join : zone -> zone -> zone **)

let api_zone_join =
  z_join

(** val api_zone_is_included : zone -> zone -> bool **)

let api_zone_is_included =
  z_is_included

(** val api_access_bottom : access_fp **)

let api_access_bottom =
  access_bottom

(** val api_access_make : zone -> zone -> access_fp **)

let api_access_make r w =
  { acc_read = r; acc_write = w }

(** val api_access_join : access_fp -> access_fp -> access_fp **)

let api_access_join =
  access_join

(** val api_access_write_bases : zset -> access_fp -> zset **)

let api_access_write_bases =
  access_write_bases

(** val api_tr_top : thread_reg **)

let api_tr_top =
  tr_top

(** val api_tr_register : thread_id -> thread_reg -> thread_reg **)

let api_tr_register =
  tr_register_one

(** val api_tr_start : zset option -> thread_reg -> thread_reg **)

let api_tr_start =
  tr_start

(** val api_tr_suspend : zset option -> thread_reg -> thread_reg **)

let api_tr_suspend =
  tr_suspend

(** val api_tr_cancel : zset option -> thread_reg -> thread_reg **)

let api_tr_cancel =
  tr_cancel

(** val api_tr_join : thread_reg -> thread_reg -> thread_reg **)

let api_tr_join =
  tr_join

(** val api_tr_is_included : thread_reg -> thread_reg -> bool **)

let api_tr_is_included =
  tr_is_included

(** val api_tr_status : thread_id -> thread_reg -> thread_status **)

let api_tr_status =
  tr_status

(** val api_mr_top : mutex_reg **)

let api_mr_top =
  mr_top

(** val api_mr_register : mutex_id -> mutex_reg -> mutex_reg **)

let api_mr_register =
  mr_register_one

(** val api_mr_lock : zset option -> mutex_reg -> mutex_reg **)

let api_mr_lock =
  mr_lock

(** val api_mr_unlock : zset option -> mutex_reg -> mutex_reg **)

let api_mr_unlock =
  mr_unlock

(** val api_mr_join : mutex_reg -> mutex_reg -> mutex_reg **)

let api_mr_join =
  mr_join

(** val api_mr_is_included : mutex_reg -> mutex_reg -> bool **)

let api_mr_is_included =
  mr_is_included

(** val api_mr_locked : mutex_reg -> zset **)

let api_mr_locked =
  mr_locked_mutexes

(** val api_mt_top : mt_domain_state **)

let api_mt_top =
  mt_top

(** val api_mt_default : mt_domain_state **)

let api_mt_default =
  mt_default

(** val api_mt_empty : thread_id list -> mt_domain_state **)

let api_mt_empty =
  mt_empty

(** val api_mt_make :
    thread_reg -> mutex_reg -> aval -> res_map -> mt_domain_state **)

let api_mt_make tr mr ret res =
  { mt_threads = tr; mt_mutexes = mr; mt_return = ret; mt_results = res }

(** val api_mt_join :
    mt_domain_state -> mt_domain_state -> mt_domain_state **)

let api_mt_join =
  mt_join

(** val api_mt_widen :
    int -> mt_domain_state -> mt_domain_state -> mt_domain_state **)

let api_mt_widen =
  mt_widen

(** val api_mt_narrow :
    mt_domain_state -> mt_domain_state -> mt_domain_state **)

let api_mt_narrow =
  mt_narrow

(** val api_mt_is_included : mt_domain_state -> mt_domain_state -> bool **)

let api_mt_is_included =
  mt_is_included

(** val api_mt_locked : mt_domain_state -> zset **)

let api_mt_locked =
  mt_locked_mutexes

(** val api_mt_filter_memexec : zset -> mt_domain_state -> mt_domain_state **)

let api_mt_filter_memexec =
  mt_filter_memexec

(** val api_mt_reuse_memexec :
    zset -> mt_domain_state -> mt_domain_state -> mt_domain_state **)

let api_mt_reuse_memexec =
  mt_reuse_memexec

(** val api_locksets_protect : zset -> zset -> bool **)

let api_locksets_protect =
  locksets_protect

(** val api_cfg_locks_pre : zset -> zset -> zset **)

let api_cfg_locks_pre locks_before _ =
  locks_before

(** val api_interf_make : abs_mem -> zset -> access_fp -> interference **)

let api_interf_make m lks acc =
  { if_mem = m; if_locks = lks; if_access = acc }

(** val api_interf_is_included : interference -> interference -> bool **)

let api_interf_is_included =
  interf_is_included

(** val api_interf_join : interference -> interference -> interference **)

let api_interf_join =
  interf_join

(** val api_interf_widen :
    int -> interference -> interference -> interference **)

let api_interf_widen =
  interf_widen

(** val api_by_pos_add_and_widen :
    int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map **)

let api_by_pos_add_and_widen =
  by_pos_add_and_widen

(** val api_itbl_make :
    (thread_id * interference) list -> zset -> interf_table **)

let api_itbl_make entries sh =
  { it_entries = entries; it_shared = sh }

(** val api_can_thread_interfere :
    thread_id -> thread_id -> thread_reg -> bool **)

let api_can_thread_interfere =
  can_thread_interfere

(** val api_applicable :
    thread_id -> mt_domain_state -> interf_table -> interference option **)

let api_applicable =
  applicable_interferences

(** val api_inject :
    thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let api_inject =
  inject_interferences

(** val api_inject_after_change :
    thread_id -> mt_domain_state -> interf_table -> access_fp -> abs_mem ->
    abs_mem **)

let api_inject_after_change =
  inject_after_change

(** val api_inject_after_unlock :
    thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let api_inject_after_unlock =
  inject_after_unlock

(** val api_tba_make : thread_id -> zset -> zset -> thread_base_access **)

let api_tba_make th rs ws =
  { tba_thread = th; tba_reads = rs; tba_writes = ws }

(** val api_compute_shared_bases :
    thread_reg -> thread_base_access list -> zset **)

let api_compute_shared_bases =
  compute_shared_bases

(** val api_write_summary_widen : int -> abs_mem -> abs_mem -> abs_mem **)

let api_write_summary_widen =
  mt_write_summary_widen

(** val api_fixpoint_inject_iter :
    int -> thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let api_fixpoint_inject_iter =
  fixpoint_inject_iter

(** val mr_strong_fold_upstream :
    (mutex_status -> mutex_status) -> mutex_id list -> mutex_reg -> mutex_reg **)

let rec mr_strong_fold_upstream f ks mr =
  match ks with
  | [] -> mr
  | m :: r -> mr_strong_fold_upstream f r (am_add m (f (mr_status m mr)) mr)

(** val api_mr_lock_upstream : zset option -> mutex_reg -> mutex_reg **)

let api_mr_lock_upstream keys mr =
  match keys with
  | Some ks -> mr_strong_fold_upstream (fun _ -> MLocked) ks mr
  | None -> mr

(** val tr_strong_fold_upstream :
    (thread_status -> thread_status) -> thread_id list -> thread_reg ->
    thread_reg **)

let rec tr_strong_fold_upstream f ks tr =
  match ks with
  | [] -> tr
  | t :: r -> tr_strong_fold_upstream f r (am_add t (f (tr_status t tr)) tr)

(** val api_tr_suspend_upstream : zset option -> thread_reg -> thread_reg **)

let api_tr_suspend_upstream keys tr =
  match keys with
  | Some ks -> tr_strong_fold_upstream ts_on_suspend ks tr
  | None -> tr

(** val api_mr_unlock_upstream : zset option -> mutex_reg -> mutex_reg **)

let api_mr_unlock_upstream keys mr =
  match keys with
  | Some ks -> mr_strong_fold_upstream (fun _ -> MUnlocked) ks mr
  | None -> mr

(** val api_can_thread_interfere_upstream :
    thread_id -> thread_id -> thread_reg -> bool **)

let api_can_thread_interfere_upstream cur_th other_th tr =
  (&&) (tri_maybe_true (tr_status other_th tr).ts_running)
    (negb (Zarith_shim.z_eqb other_th cur_th))

(** val api_interf_is_included_upstream :
    interference -> interference -> bool **)

let api_interf_is_included_upstream l r =
  am_is_included l.if_mem r.if_mem

(** val api_by_pos_add_upstream :
    int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map **)

let api_by_pos_add_upstream delay period cap pos i m =
  match am_find pos m with
  | Some prev ->
    if api_interf_is_included_upstream i prev.pe_interf
    then m
    else let joined = interf_join prev.pe_interf i in
         ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ ->
            am_add pos { pe_interf = (interf_widen cap prev.pe_interf joined);
              pe_counter = period } m)
            (fun c ->
            am_add pos { pe_interf = joined; pe_counter = c } m)
            prev.pe_counter)
  | None -> am_add pos { pe_interf = i; pe_counter = delay } m

(** val pair_shared_upstream :
    bool -> thread_base_access -> thread_base_access -> zset **)

let pair_shared_upstream write_races_flag a1 a2 =
  if negb (Zarith_shim.z_eqb a1.tba_thread a2.tba_thread)
  then let rw =
         zset_union (zset_inter a1.tba_writes a2.tba_reads)
           (zset_inter a2.tba_writes a1.tba_reads)
       in
       if write_races_flag
       then zset_union rw (zset_inter a1.tba_writes a2.tba_writes)
       else rw
  else zset_empty

(** val api_compute_shared_bases_upstream :
    bool -> thread_base_access -> thread_base_access -> zset **)

let api_compute_shared_bases_upstream =
  pair_shared_upstream

(** val api_inject_after_change_upstream :
    (base_id0 -> bool) -> thread_id -> mt_domain_state -> interf_table ->
    access_fp -> abs_mem -> abs_mem **)

let api_inject_after_change_upstream is_global cur_th st tbl acc mem =
  let acc_g = { acc_read = (z_filter_base is_global acc.acc_read); acc_write =
    (z_filter_base is_global acc.acc_write) }
  in
  if access_touches_shared tbl.it_shared acc_g
  then inject_interferences cur_th st tbl mem
  else mem

(** val api_inject_after_unlock_upstream :
    thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem **)

let api_inject_after_unlock_upstream _ _ _ mem =
  mem

(** val api_cfg_locks_upstream : zset -> zset -> zset **)

let api_cfg_locks_upstream _ locks_after =
  locks_after

(** val api_tr_start_upstream : zset option -> thread_reg -> thread_reg **)

let api_tr_start_upstream keys tr =
  match keys with
  | Some z0 ->
    (match z0 with
     | [] -> tr
     | t :: l ->
       (match l with
        | [] -> am_add t (ts_on_start (tr_status t tr)) tr
        | _ :: _ -> tr))
  | None -> tr

(** val api_mr_narrow_upstream : mutex_reg -> mutex_reg -> mutex_reg **)

let api_mr_narrow_upstream =
  mr_narrow

(** val api_mt_widen_upstream :
    int -> mt_domain_state -> mt_domain_state -> mt_domain_state **)

let api_mt_widen_upstream cap s1 s2 =
  { mt_threads = (tr_join s1.mt_threads s2.mt_threads); mt_mutexes =
    (mr_join s1.mt_mutexes s2.mt_mutexes); mt_return =
    (aval_widen cap s1.mt_return s2.mt_return); mt_results =
    (rm_join s1.mt_results s2.mt_results) }
