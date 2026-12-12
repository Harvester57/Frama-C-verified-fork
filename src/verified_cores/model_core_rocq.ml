
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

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
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n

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

(** val ival_in_is_bottom : ival_in -> bool **)

let ival_in_is_bottom = function
| IBot -> true
| IRange (_, _, _, _) -> false

(** val ival_in_singleton : Zarith_shim.z -> ival_in **)

let ival_in_singleton z0 =
  IRange ((Some z0), (Some z0), Zarith_shim.z_zero, Zarith_shim.z_one)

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

(** val round_up_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_mod x rem modu =
  Zarith_shim.z_add x (Zarith_shim.z_fmod (Zarith_shim.z_sub rem x) modu)

(** val round_down_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_mod x rem modu =
  Zarith_shim.z_sub x (Zarith_shim.z_fmod (Zarith_shim.z_sub x rem) modu)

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

(** val itv_inject_bounds :
    Zarith_shim.z -> Zarith_shim.z -> int_intervals **)

let itv_inject_bounds lo hi =
  if Zarith_shim.z_leb lo hi then IItvList ((lo, hi) :: []) else IItvBot

(** val inject_list_aux :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec inject_list_aux l acc =
  match l with
  | [] -> acc
  | p :: tl ->
    let (lo, hi) = p in
    if Zarith_shim.z_leb lo hi
    then inject_list_aux tl (insert_itv lo hi acc)
    else inject_list_aux tl acc

(** val itv_of_list :
    (Zarith_shim.z * Zarith_shim.z) list -> int_intervals **)

let itv_of_list l = match l with
| [] -> IItvBot
| _ :: _ -> IItvList l

(** val itv_inject_list :
    (Zarith_shim.z * Zarith_shim.z) list -> int_intervals **)

let itv_inject_list l =
  itv_of_list (inject_list_aux l [])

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

(** val itv_from_ival_size_under :
    ival_in -> Zarith_shim.z -> int_intervals **)

let itv_from_ival_size_under iv size =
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
                     else IItvBot
              | None -> IItvBot)
           | None -> IItvBot))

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
                | IRange (lo_opt, hi_opt, rem, modu) ->
                  if Zarith_shim.z_leb modu Zarith_shim.z_zero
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
                       let lo = round_up_mod raw_lo rem modu in
                       let hi = round_down_mod raw_hi rem modu in
                       if Zarith_shim.z_ltb hi lo
                       then TrInvalid
                       else if Zarith_shim.z_eqb lo hi
                            then TrSet (lo :: [])
                            else if Zarith_shim.z_leb size modu
                                 then TrInterval (lo, hi, modu)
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

let mk_v_int lo hi rem modu =
  match lo with
  | Some a ->
    (match hi with
     | Some b ->
       if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
            (Zarith_shim.z_eqb b Zarith_shim.z_zero)
       then VZero
       else VInt ((Some a), (Some b), rem, modu)
     | None -> VInt (lo, hi, rem, modu))
  | None ->
    (match hi with
     | Some _ -> VInt (lo, hi, rem, modu)
     | None ->
       if Zarith_shim.z_eqb modu Zarith_shim.z_one
       then VTop
       else VInt (None, None, rem, modu))

(** val vou_bottom : v_or_uninit **)

let vou_bottom =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VBot }

(** val vou_uninitialized : v_or_uninit **)

let vou_uninitialized =
  { vou_flags = { v_init = false; v_esc = false }; vou_val = VBot }

(** val vou_zero : v_or_uninit **)

let vou_zero =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VZero }

(** val vou_top : v_or_uninit **)

let vou_top =
  { vou_flags = { v_init = false; v_esc = true }; vou_val = VTop }

(** val vou_merge_neutral_element : v_or_uninit **)

let vou_merge_neutral_element =
  vou_zero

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
  | VInt (lo, hi, rem, modu) ->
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
                      (mk_v_int (Some a) (Some b) rem modu) }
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
             | VInt (lo, hi, rem, modu) ->
               let p =
                 Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) sh
               in
               { vou_flags = v.vou_flags; vou_val =
               (mk_v_int (opt_mul p lo) (opt_mul p hi)
                 (Zarith_shim.z_mul rem p) (Zarith_shim.z_mul modu p)) }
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
     | VInt (lo, hi, rem, _) ->
       (&&)
         ((&&) (bound_le_b lo Zarith_shim.z_zero)
           (bound_ge_b hi Zarith_shim.z_zero))
         (Zarith_shim.z_eqb rem Zarith_shim.z_zero)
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

(** val vou_remove_indeterminateness : v_or_uninit -> v_or_uninit **)

let vou_remove_indeterminateness v =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = v.vou_val }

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

let mk_norm_slice lo hi rem modu v =
  if vou_is_isotropic v
  then { sl_lo = lo; sl_hi = hi; sl_rem = Zarith_shim.z_zero; sl_modu =
         Zarith_shim.z_one; sl_val = v }
  else if Zarith_shim.z_leb modu Zarith_shim.z_zero
       then { sl_lo = lo; sl_hi = hi; sl_rem = Zarith_shim.z_zero; sl_modu =
              Zarith_shim.z_one; sl_val = (vou_topify v) }
       else { sl_lo = lo; sl_hi = hi; sl_rem = (Zarith_shim.z_fmod rem modu);
              sl_modu = modu; sl_val = v }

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

(** val om_empty : offsetmap **)

let om_empty =
  []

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

(** val env_validity : model_env -> base_id0 -> base_validity **)

let env_validity env b =
  (env b).bi_validity

(** val bi_is_weak : base_info -> bool **)

let bi_is_weak bi =
  match bi.bi_kind with
  | BKAllocated -> is_weak_validity bi.bi_validity
  | _ -> false

(** val bi_is_null : base_info -> bool **)

let bi_is_null bi =
  match bi.bi_kind with
  | BKNull -> true
  | _ -> false

(** val bi_is_static : base_info -> bool **)

let bi_is_static bi =
  match bi.bi_kind with
  | BKAllocated -> false
  | _ -> (match bi.bi_validity with
          | VInvalid -> false
          | _ -> true)

(** val default_value : base_kind -> v_or_uninit **)

let default_value = function
| BKNull -> vou_bottom
| BKAllocated -> vou_bottom
| BKAbsolute -> vou_bottom
| _ -> vou_uninitialized

(** val default_offsetmap : base_info -> offsetmap or_bottom **)

let default_offsetmap bi =
  match size_from_validity bi.bi_validity with
  | Bottom -> Bottom
  | Value size -> Value (om_create_isotropic size (default_value bi.bi_kind))

type model =
| MBottom
| MTop
| MMap of (base_id0 * offsetmap) list

(** val find_or_default :
    model_env -> base_id0 -> (base_id0 * offsetmap) list -> offsetmap
    or_bottom **)

let find_or_default env b m =
  match am_find b m with
  | Some om -> Value om
  | None -> default_offsetmap (env b)

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type addr_bytes = addr_bits

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type access_kind =
| AKRead
| AKWrite
| AKObjectPointer
| AKAnyPointer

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

(** val z_is_top : zone -> bool **)

let z_is_top = function
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> Zarith_shim.z_eqb o Zarith_shim.z_zero
   | BSFin _ -> false)
| ZMap _ -> false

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

(** val z_mem_base : base_id0 -> zone -> bool **)

let z_mem_base b = function
| ZTop (bs, _) -> bs_memb b bs
| ZMap m -> (match am_find b m with
             | Some _ -> true
             | None -> false)

(** val z_get_bases : zone -> base_set0 **)

let z_get_bases = function
| ZTop (bs, _) -> bs
| ZMap m -> BSFin (map fst m)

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

(** val valid_itvs : model_env -> base_id0 -> int_intervals **)

let valid_itvs env b =
  match validity_bounds (env b).bi_validity with
  | Some p -> let (lo, hi) = p in itv_inject_bounds lo hi
  | None -> IItvBot

(** val z_valid_intersects : model_env -> zone -> zone -> bool **)

let z_valid_intersects env z1 z2 =
  match z1 with
  | ZTop (_, _) -> z_intersects z1 z2
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> z_intersects z1 z2
     | ZMap m2 ->
       existsb (fun kv ->
         match am_find (fst kv) m2 with
         | Some s2 ->
           itv_intersects (itv_narrow (snd kv) (valid_itvs env (fst kv))) s2
         | None -> false) m1)

(** val z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let z_filter_base f z0 = match z0 with
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> ZTop ((BSFin (ls_filter f l)), o))
| ZMap m -> ZMap (am_filter (fun k _ -> f k) m)

(** val z_link : zone -> zone -> zone **)

let z_link z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match z2 with
     | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o1)
     | ZMap _ -> z1)
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> z2
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val ii_top : ival_in **)

let ii_top =
  IRange (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val ii_nonbot : ival_in -> ival_in option **)

let ii_nonbot iv = match iv with
| IBot -> None
| IRange (_, _, _, _) -> Some iv

(** val lo_meet :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let lo_meet l1 l2 =
  match l1 with
  | Some a ->
    (match l2 with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> Some a)
  | None -> l2

(** val hi_meet :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let hi_meet h1 h2 =
  match h1 with
  | Some a ->
    (match h2 with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> Some a)
  | None -> h2

(** val lo_join0 :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let lo_join0 l1 l2 =
  match l1 with
  | Some a ->
    (match l2 with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val hi_join :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let hi_join h1 h2 =
  match h1 with
  | Some a ->
    (match h2 with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val mk_range :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> ival_in **)

let mk_range lo hi r m =
  let lo' = match lo with
            | Some a -> Some (round_up_mod a r m)
            | None -> None
  in
  let hi' = match hi with
            | Some b -> Some (round_down_mod b r m)
            | None -> None
  in
  (match lo' with
   | Some a ->
     (match hi' with
      | Some b ->
        if Zarith_shim.z_leb a b then IRange (lo', hi', r, m) else IBot
      | None -> IRange (lo', hi', r, m))
   | None -> IRange (lo', hi', r, m))

(** val ii_narrow : ival_in -> ival_in -> ival_in **)

let ii_narrow a b =
  match a with
  | IBot -> IBot
  | IRange (l1, h1, r1, m1) ->
    (match b with
     | IBot -> IBot
     | IRange (l2, h2, r2, m2) ->
       if Zarith_shim.z_eqb m2 Zarith_shim.z_one
       then mk_range (lo_meet l1 l2) (hi_meet h1 h2) r1 m1
       else if Zarith_shim.z_eqb m1 Zarith_shim.z_one
            then mk_range (lo_meet l1 l2) (hi_meet h1 h2) r2 m2
            else mk_range (lo_meet l1 l2) (hi_meet h1 h2) r1 m1)

(** val ii_hull : ival_in -> ival_in -> ival_in **)

let ii_hull a b =
  match a with
  | IBot -> b
  | IRange (l1, h1, r1, m1) ->
    (match b with
     | IBot -> a
     | IRange (l2, h2, r2, m2) ->
       if (&&) (Zarith_shim.z_eqb m1 m2) (Zarith_shim.z_eqb r1 r2)
       then IRange ((lo_join0 l1 l2), (hi_join h1 h2), r1, m1)
       else IRange ((lo_join0 l1 l2), (hi_join h1 h2), Zarith_shim.z_zero,
              Zarith_shim.z_one))

(** val ii_card01 : ival_in -> bool **)

let ii_card01 = function
| IBot -> true
| IRange (lo, hi, _, _) ->
  (match lo with
   | Some a -> (match hi with
                | Some b -> Zarith_shim.z_eqb a b
                | None -> false)
   | None -> false)

(** val ii_scale8 : ival_in -> ival_in **)

let ii_scale8 = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  IRange
    ((option_map
       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
       lo),
    (option_map
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))
      hi),
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) r),
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) m))

(** val ii_div8 : ival_in -> ival_in **)

let ii_div8 = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  if Zarith_shim.z_eqb
       (Zarith_shim.z_fmod m (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
       Zarith_shim.z_zero
  then mk_range
         (option_map (fun a ->
           Zarith_shim.z_fdiv a (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           lo)
         (option_map (fun b ->
           Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           hi)
         (Zarith_shim.z_fdiv r (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
         (Zarith_shim.z_fdiv m (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
  else mk_range
         (option_map (fun a ->
           Zarith_shim.z_fdiv a (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           lo)
         (option_map (fun b ->
           Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           hi)
         Zarith_shim.z_zero Zarith_shim.z_one

(** val ii_div8_under : ival_in -> ival_in **)

let ii_div8_under = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  if (&&)
       (Zarith_shim.z_eqb
         (Zarith_shim.z_fmod m (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
         Zarith_shim.z_zero)
       (Zarith_shim.z_eqb
         (Zarith_shim.z_fmod r (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
         Zarith_shim.z_zero)
  then mk_range
         (option_map (fun a ->
           Zarith_shim.z_fdiv
             (Zarith_shim.z_add a (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
               Zarith_shim.z_one)))
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             Zarith_shim.z_one))))
           lo)
         (option_map (fun b ->
           Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           hi)
         (Zarith_shim.z_fdiv r (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
         (Zarith_shim.z_fdiv m (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))
  else if (&&)
            (Zarith_shim.z_eqb
              (Zarith_shim.z_fmod (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one))) m)
              Zarith_shim.z_zero)
            (Zarith_shim.z_eqb r Zarith_shim.z_zero)
       then mk_range
              (option_map (fun a ->
                Zarith_shim.z_fdiv
                  (Zarith_shim.z_add a (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                    Zarith_shim.z_one)))
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  Zarith_shim.z_one))))
                lo)
              (option_map (fun b ->
                Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one))))
                hi)
              Zarith_shim.z_zero Zarith_shim.z_one
       else IBot

(** val ii_mult8 : ival_in **)

let ii_mult8 =
  IRange (None, None, Zarith_shim.z_zero, (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val afm :
    (Zarith_shim.z -> 'a1 -> ival_in) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * ival_in) list **)

let afm g m =
  am_filter_map (fun k v -> ii_nonbot (g k v)) m

(** val zfm :
    (Zarith_shim.z -> 'a1 -> int_intervals) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * int_intervals) list **)

let zfm g m =
  am_filter_map (fun k v -> itv_nonbot (g k v)) m

(** val ab_bottom : addr_bits **)

let ab_bottom =
  ABMap []

(** val ab_top : addr_bits **)

let ab_top =
  ABTop (BSTop, Zarith_shim.z_zero)

(** val ab_inject : base_id0 -> ival_in -> addr_bits **)

let ab_inject b iv = match iv with
| IBot -> ABMap []
| IRange (_, _, _, _) -> ABMap ((b, iv) :: [])

(** val ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits **)

let ab_add b iv a =
  match iv with
  | IBot -> a
  | IRange (_, _, _, _) ->
    (match a with
     | ABTop (bs, o) ->
       (match bs with
        | BSTop -> a
        | BSFin l -> ABTop ((BSFin (ls_add b l)), o))
     | ABMap m ->
       ABMap
         (am_add b
           (match am_find b m with
            | Some old -> ii_hull old iv
            | None -> iv)
           m))

(** val ab_filter_base : (base_id0 -> bool) -> addr_bits -> addr_bits **)

let ab_filter_base f a = match a with
| ABTop (bs, o) ->
  (match bs with
   | BSTop -> a
   | BSFin l -> ABTop ((BSFin (ls_filter f l)), o))
| ABMap m -> ABMap (am_filter (fun k _ -> f k) m)

(** val ab_cardinal_zero_or_one : model_env -> addr_bits -> bool **)

let ab_cardinal_zero_or_one env = function
| ABTop (_, _) -> false
| ABMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] -> (&&) (negb (bi_is_weak (env b))) (ii_card01 iv)
      | _ :: _ -> false))

(** val ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits **)

let ab_map_ival f a = match a with
| ABTop (_, _) -> a
| ABMap m -> ABMap (afm (fun _ -> f) m)

(** val ab_of_bytes : addr_bytes -> addr_bits **)

let ab_of_bytes a =
  ab_map_ival ii_scale8 a

(** val ab_to_bytes : addr_bits -> addr_bytes **)

let ab_to_bytes a =
  ab_map_ival ii_div8 a

(** val ab_to_bytes_under : addr_bits -> addr_bytes **)

let ab_to_bytes_under a =
  ab_map_ival ii_div8_under a

(** val ab_intersects : addr_bits -> addr_bits -> bool **)

let ab_intersects a1 a2 =
  match a1 with
  | ABTop (s1, _) ->
    (match s1 with
     | BSTop ->
       (match a2 with
        | ABTop (s2, _) -> bs_intersects s1 s2
        | ABMap m -> (match m with
                      | [] -> false
                      | _ :: _ -> true))
     | BSFin l ->
       (match a2 with
        | ABTop (s2, _) -> bs_intersects s1 s2
        | ABMap m ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m))
  | ABMap m1 ->
    (match a2 with
     | ABTop (bs, _) ->
       (match bs with
        | BSTop -> (match m1 with
                    | [] -> false
                    | _ :: _ -> true)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ABMap m2 ->
       existsb (fun kv ->
         match am_find (fst kv) m2 with
         | Some _ -> true
         | None -> false) m1)

(** val is_write : access_kind -> bool **)

let is_write = function
| AKWrite -> true
| _ -> false

(** val is_anyptr : access_kind -> bool **)

let is_anyptr = function
| AKAnyPointer -> true
| _ -> false

(** val is_empty_access : access_kind -> Zarith_shim.z -> bool **)

let is_empty_access ak n =
  match ak with
  | AKRead -> Zarith_shim.z_eqb n Zarith_shim.z_zero
  | AKWrite -> Zarith_shim.z_eqb n Zarith_shim.z_zero
  | _ -> true

(** val last_valid_offset :
    access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let last_valid_offset ak n mx =
  match ak with
  | AKRead ->
    if Zarith_shim.z_eqb n Zarith_shim.z_zero
    then Zarith_shim.z_add mx Zarith_shim.z_one
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n Zarith_shim.z_one)
  | AKWrite ->
    if Zarith_shim.z_eqb n Zarith_shim.z_zero
    then Zarith_shim.z_add mx Zarith_shim.z_one
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n Zarith_shim.z_one)
  | _ -> Zarith_shim.z_add mx Zarith_shim.z_one

(** val last_valid_offset_under :
    access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let last_valid_offset_under ak n mx =
  match ak with
  | AKRead ->
    if Zarith_shim.z_eqb n Zarith_shim.z_zero
    then mx
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n Zarith_shim.z_one)
  | AKWrite ->
    if Zarith_shim.z_eqb n Zarith_shim.z_zero
    then mx
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n Zarith_shim.z_one)
  | _ -> Zarith_shim.z_add mx Zarith_shim.z_one

(** val offset_for_validity :
    bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in **)

let offset_for_validity bitfield ak n = function
| VInvalid ->
  if is_anyptr ak then ival_in_singleton Zarith_shim.z_zero else IBot
| VEmpty ->
  if is_empty_access ak n then ival_in_singleton Zarith_shim.z_zero else IBot
| VKnown (lo, hi) ->
  if bitfield
  then mk_range (Some lo) (Some (last_valid_offset ak n hi))
         Zarith_shim.z_zero Zarith_shim.z_one
  else mk_range (Some lo) (Some (last_valid_offset ak n hi))
         Zarith_shim.z_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))
| VUnknown (lo, _, hi) ->
  if bitfield
  then mk_range (Some lo) (Some (last_valid_offset ak n hi))
         Zarith_shim.z_zero Zarith_shim.z_one
  else mk_range (Some lo) (Some (last_valid_offset ak n hi))
         Zarith_shim.z_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))
| VVariable (_, _, mx) ->
  mk_range (Some Zarith_shim.z_zero) (Some (last_valid_offset ak n mx))
    Zarith_shim.z_zero Zarith_shim.z_one

(** val valid_offset :
    model_env -> bool -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in **)

let valid_offset env bitfield ak n b =
  let bi = env b in
  if (&&) (is_write ak) bi.bi_read_only
  then IBot
  else if (&&) (is_anyptr ak) (bi_is_null bi)
       then let h =
              ii_hull (ival_in_singleton Zarith_shim.z_zero)
                (offset_for_validity true ak n bi.bi_validity)
            in
            if bitfield then h else ii_narrow h ii_mult8
       else offset_for_validity bitfield ak n bi.bi_validity

(** val proj_size : size_or_top -> Zarith_shim.z **)

let proj_size = function
| SValue n -> n
| STop -> Zarith_shim.z_zero

(** val loc_bottom : location **)

let loc_bottom =
  { loc_addr = ab_bottom; loc_size = STop }

(** val loc_top : location **)

let loc_top =
  { loc_addr = ab_top; loc_size = STop }

(** val loc_make : addr_bits -> size_or_top -> location **)

let loc_make a s =
  { loc_addr = a; loc_size = s }

(** val loc_addr_bytes : location -> addr_bytes **)

let loc_addr_bytes l =
  ab_to_bytes l.loc_addr

(** val ii_is_zero : ival_in -> bool **)

let ii_is_zero = function
| IBot -> false
| IRange (lo, hi, _, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some c ->
        (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
          (Zarith_shim.z_eqb c Zarith_shim.z_zero)
      | None -> false)
   | None -> false)

(** val bounds_ok :
    access_kind -> Zarith_shim.z -> ival_in -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let bounds_ok ak n iv mn mx =
  match iv with
  | IBot -> false
  | IRange (lo, hi, _, _) ->
    (match lo with
     | Some a ->
       (match hi with
        | Some c ->
          (&&) (Zarith_shim.z_leb mn a)
            (Zarith_shim.z_leb c (last_valid_offset_under ak n mx))
        | None -> false)
     | None -> false)

(** val offset_is_in_validity :
    access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool **)

let offset_is_in_validity ak n val0 iv =
  match val0 with
  | VInvalid -> (&&) (is_anyptr ak) (ii_is_zero iv)
  | VEmpty -> (&&) (is_empty_access ak n) (ii_is_zero iv)
  | VKnown (lo, hi) -> bounds_ok ak n iv lo hi
  | VUnknown (lo, kh, _) ->
    (&&) (Zarith_shim.z_leb lo kh) (bounds_ok ak n iv lo kh)
  | VVariable (_, mn, _) -> bounds_ok ak n iv Zarith_shim.z_zero mn

(** val is_valid_offset :
    model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool **)

let is_valid_offset env ak n b iv =
  (||) (ival_in_is_bottom iv)
    ((&&) (negb ((&&) (is_write ak) (env b).bi_read_only))
      ((||) (offset_is_in_validity ak n (env b).bi_validity iv)
        ((&&) ((&&) (is_anyptr ak) (bi_is_null (env b))) (ii_is_zero iv))))

(** val loc_is_valid : model_env -> access_kind -> location -> bool **)

let loc_is_valid env ak l =
  match l.loc_size with
  | SValue n ->
    (match l.loc_addr with
     | ABTop (_, _) -> false
     | ABMap m ->
       forallb (fun kv -> is_valid_offset env ak n (fst kv) (snd kv)) m)
  | STop -> false

(** val vp_ival :
    model_env -> access_kind -> bool -> Zarith_shim.z -> base_id0 -> ival_in
    -> ival_in **)

let vp_ival env ak bitfield n b iv =
  ii_narrow iv (valid_offset env bitfield ak n b)

(** val loc_valid_part :
    model_env -> access_kind -> bool -> location -> location **)

let loc_valid_part env ak bitfield l =
  let n = proj_size l.loc_size in
  let a =
    match l.loc_addr with
    | ABTop (bs, _) ->
      (match bs with
       | BSTop -> l.loc_addr
       | BSFin s ->
         ABMap (afm (fun b _ -> vp_ival env ak bitfield n b ii_top) (tag s)))
    | ABMap m -> ABMap (afm (fun b iv -> vp_ival env ak bitfield n b iv) m)
  in
  { loc_addr = a; loc_size = l.loc_size }

(** val loc_cardinal_zero_or_one : model_env -> location -> bool **)

let loc_cardinal_zero_or_one env l =
  match l.loc_size with
  | SValue _ -> ab_cardinal_zero_or_one env l.loc_addr
  | STop -> false

(** val loc_valid_cardinal_zero_or_one :
    model_env -> bool -> location -> bool **)

let loc_valid_cardinal_zero_or_one env for_writing l =
  match l.loc_addr with
  | ABTop (_, _) -> false
  | ABMap m ->
    (match m with
     | [] -> true
     | _ :: _ ->
       (match l.loc_size with
        | SValue n ->
          let ak = if for_writing then AKWrite else AKRead in
          (&&)
            (forallb (fun kv ->
              (&&) (negb (bi_is_weak (env (fst kv))))
                ((||)
                  (ival_in_is_bottom
                    (vp_ival env ak true n (fst kv) (snd kv)))
                  (ii_card01 (vp_ival env ak true n (fst kv) (snd kv)))))
              m)
            (Nat.leb
              (length
                (filter (fun kv ->
                  negb
                    (ival_in_is_bottom
                      (vp_ival env ak true n (fst kv) (snd kv))))
                  m))
              (Stdlib.succ 0))
        | STop -> false))

(** val loc_filter_base : (base_id0 -> bool) -> location -> location **)

let loc_filter_base f l =
  { loc_addr = (ab_filter_base f l.loc_addr); loc_size = l.loc_size }

(** val gap_ok :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool **)

let gap_ok lo hi size =
  match lo with
  | Some a ->
    (match hi with
     | Some d ->
       Zarith_shim.z_leb (Zarith_shim.z_sub a d)
         (Zarith_shim.z_sub size Zarith_shim.z_one)
     | None -> true)
  | None -> true

(** val same_single :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z option -> bool **)

let same_single l1 h1 l2 h2 =
  match l1 with
  | Some a ->
    (match h1 with
     | Some b ->
       (match l2 with
        | Some c ->
          (match h2 with
           | Some d ->
             (&&) ((&&) (Zarith_shim.z_eqb a b) (Zarith_shim.z_eqb c d))
               (Zarith_shim.z_eqb a c)
           | None -> false)
        | None -> false)
     | None -> false)
  | None -> false

(** val diff_may_be_small :
    ival_in -> ival_in -> Zarith_shim.z -> bool -> bool **)

let diff_may_be_small iv1 iv2 size strict =
  match iv1 with
  | IBot -> false
  | IRange (l1, h1, _, _) ->
    (match iv2 with
     | IBot -> false
     | IRange (l2, h2, _, _) ->
       (&&)
         ((&&)
           ((&&) (Zarith_shim.z_leb Zarith_shim.z_one size)
             (gap_ok l1 h2 size))
           (gap_ok l2 h1 size))
         ((||) (negb strict) (negb (same_single l1 h1 l2 h2))))

(** val loc_overlaps : bool -> location -> location -> bool **)

let loc_overlaps partial l1 l2 =
  match l1.loc_size with
  | SValue n1 ->
    (match l2.loc_size with
     | SValue n2 ->
       let size = Zarith_shim.z_max n1 n2 in
       let strict = (&&) partial (Zarith_shim.z_eqb n1 n2) in
       (match l1.loc_addr with
        | ABTop (bs, org) -> ab_intersects (ABTop (bs, org)) l2.loc_addr
        | ABMap m1 ->
          (match l2.loc_addr with
           | ABTop (bs, org) -> ab_intersects (ABMap m1) (ABTop (bs, org))
           | ABMap m2 ->
             existsb (fun kv ->
               match am_find (fst kv) m2 with
               | Some iv2 -> diff_may_be_small (snd kv) iv2 size strict
               | None -> false) m1))
     | STop -> true)
  | STop -> true

(** val bits_of : size_or_top -> ival_in -> int_intervals **)

let bits_of sz iv =
  match sz with
  | SValue n -> itv_from_ival_size iv n
  | STop -> if ival_in_is_bottom iv then IItvBot else IItvTop

(** val loc_enumerate_bits : location -> zone **)

let loc_enumerate_bits l =
  match l.loc_addr with
  | ABTop (bs, _) ->
    (match bs with
     | BSTop -> z_top
     | BSFin s -> ZMap (zfm (fun _ _ -> bits_of l.loc_size ii_top) (tag s)))
  | ABMap m -> ZMap (zfm (fun _ iv -> bits_of l.loc_size iv) m)

(** val loc_enumerate_bits_under : model_env -> location -> zone **)

let loc_enumerate_bits_under env l =
  match l.loc_size with
  | SValue n ->
    (match l.loc_addr with
     | ABTop (_, _) -> z_bottom
     | ABMap m ->
       ZMap
         (zfm (fun b iv ->
           if bi_is_weak (env b)
           then IItvBot
           else itv_from_ival_size_under iv n) m))
  | STop -> z_bottom

(** val loc_enumerate_valid_bits :
    model_env -> access_kind -> location -> zone **)

let loc_enumerate_valid_bits env ak l =
  let n = proj_size l.loc_size in
  (match l.loc_addr with
   | ABTop (bs, _) ->
     (match bs with
      | BSTop -> z_top
      | BSFin s ->
        ZMap
          (zfm (fun b _ ->
            bits_of l.loc_size (vp_ival env ak true n b ii_top)) (tag s)))
   | ABMap m ->
     ZMap
       (zfm (fun b iv -> bits_of l.loc_size (vp_ival env ak true n b iv)) m))

(** val loc_enumerate_valid_bits_under :
    model_env -> access_kind -> location -> zone **)

let loc_enumerate_valid_bits_under env ak l =
  match l.loc_size with
  | SValue n ->
    (match l.loc_addr with
     | ABTop (_, _) -> z_bottom
     | ABMap m ->
       ZMap
         (zfm (fun b iv ->
           if bi_is_weak (env b)
           then IItvBot
           else itv_from_ival_size_under (vp_ival env ak true n b iv) n) m))
  | STop -> z_bottom

type ival_in_ext =
| IExtBot
| IExtSet of Zarith_shim.z list
| IExtItv of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

(** val ival_in_to_ext : ival_in -> ival_in_ext **)

let ival_in_to_ext = function
| IBot -> IExtBot
| IRange (lo, hi, rem, modu) -> IExtItv (lo, hi, rem, modu)

(** val itv_from_ival_size_ext :
    Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals **)

let itv_from_ival_size_ext plevel iv size =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then IItvBot
  else (match iv with
        | IExtBot -> IItvBot
        | IExtSet l ->
          itv_inject_list
            (map (fun o -> (o,
              (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one)))
              l)
        | IExtItv (lo0, hi0, _, modu) ->
          (match lo0 with
           | Some lo ->
             (match hi0 with
              | Some hi ->
                if Zarith_shim.z_leb modu Zarith_shim.z_zero
                then IItvTop
                else if Zarith_shim.z_ltb hi lo
                     then IItvBot
                     else if Zarith_shim.z_leb modu size
                          then IItvList ((lo,
                                 (Zarith_shim.z_sub
                                   (Zarith_shim.z_add hi size)
                                   Zarith_shim.z_one)) :: [])
                          else let count =
                                 Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo)
                                   modu
                               in
                               if Zarith_shim.z_leb
                                    (Zarith_shim.z_add count
                                      Zarith_shim.z_one)
                                    plevel
                               then IItvList
                                      (enum_strided lo modu size
                                        (Z.to_nat count))
                               else IItvList ((lo,
                                      (Zarith_shim.z_sub
                                        (Zarith_shim.z_add hi size)
                                        Zarith_shim.z_one)) :: [])
              | None -> IItvTop)
           | None -> IItvTop))

(** val itv_from_ival_size_under_ext :
    Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals **)

let itv_from_ival_size_under_ext plevel iv size =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then IItvBot
  else (match iv with
        | IExtBot -> IItvBot
        | IExtSet l ->
          itv_inject_list
            (map (fun o -> (o,
              (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one)))
              l)
        | IExtItv (lo0, hi0, _, modu) ->
          (match lo0 with
           | Some lo ->
             (match hi0 with
              | Some hi ->
                if (||) (Zarith_shim.z_leb modu Zarith_shim.z_zero)
                     (Zarith_shim.z_ltb hi lo)
                then IItvBot
                else if Zarith_shim.z_leb modu size
                     then IItvList ((lo,
                            (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                              Zarith_shim.z_one)) :: [])
                     else let count =
                            Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu
                          in
                          if Zarith_shim.z_leb
                               (Zarith_shim.z_add count Zarith_shim.z_one)
                               plevel
                          then IItvList
                                 (enum_strided lo modu size (Z.to_nat count))
                          else IItvBot
              | None -> IItvBot)
           | None -> IItvBot))

(** val trim_by_validity_ext :
    ival_in_ext -> Zarith_shim.z -> base_validity -> tr_offset **)

let trim_by_validity_ext iv size val0 =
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
                | IExtBot -> TrInvalid
                | IExtSet l ->
                  let l' =
                    filter (fun o ->
                      (&&) (Zarith_shim.z_leb vmin o)
                        (Zarith_shim.z_leb o omax))
                      l
                  in
                  (match l' with
                   | [] -> TrInvalid
                   | _ :: _ -> TrSet l')
                | IExtItv (lo_opt, hi_opt, rem, modu) ->
                  trim_by_validity (IRange (lo_opt, hi_opt, rem, modu)) size
                    val0)
        | None -> TrInvalid)

(** val ii_ext_is_bottom : ival_in_ext -> bool **)

let ii_ext_is_bottom = function
| IExtBot -> true
| IExtSet l -> (match l with
                | [] -> true
                | _ :: _ -> false)
| IExtItv (_, _, _, _) -> false

(** val ii_ext_nonbot : ival_in_ext -> ival_in_ext option **)

let ii_ext_nonbot iv =
  if ii_ext_is_bottom iv then None else Some iv

(** val ii_ext_top : ival_in_ext **)

let ii_ext_top =
  IExtItv (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val ii_memb_ival_in : ival_in -> Zarith_shim.z -> bool **)

let ii_memb_ival_in iv z0 =
  match iv with
  | IBot -> false
  | IRange (lo, hi, r, m) ->
    (&&)
      ((&&)
        ((&&) (match lo with
               | Some a -> Zarith_shim.z_leb a z0
               | None -> true)
          (match hi with
           | Some b -> Zarith_shim.z_leb z0 b
           | None -> true))
        (Zarith_shim.z_ltb Zarith_shim.z_zero m))
      (Zarith_shim.z_eqb (Zarith_shim.z_fmod z0 m) r)

(** val ii_ext_is_zero : ival_in_ext -> bool **)

let ii_ext_is_zero = function
| IExtBot -> false
| IExtSet l ->
  (match l with
   | [] -> false
   | _ :: _ -> forallb (Zarith_shim.z_eqb Zarith_shim.z_zero) l)
| IExtItv (lo, hi, _, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some c ->
        (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
          (Zarith_shim.z_eqb c Zarith_shim.z_zero)
      | None -> false)
   | None -> false)

(** val ii_ext_card01 : ival_in_ext -> bool **)

let ii_ext_card01 = function
| IExtBot -> true
| IExtSet l ->
  (match l with
   | [] -> true
   | x :: r -> forallb (Zarith_shim.z_eqb x) r)
| IExtItv (lo, hi, _, _) ->
  (match lo with
   | Some a -> (match hi with
                | Some b -> Zarith_shim.z_eqb a b
                | None -> false)
   | None -> false)

(** val ii_ext_narrow_ival : ival_in_ext -> ival_in -> ival_in_ext **)

let ii_ext_narrow_ival a b =
  match a with
  | IExtBot -> IExtBot
  | IExtSet l ->
    (match filter (ii_memb_ival_in b) l with
     | [] -> IExtBot
     | z0 :: l0 -> IExtSet (z0 :: l0))
  | IExtItv (lo, hi, r, m) ->
    ival_in_to_ext (ii_narrow (IRange (lo, hi, r, m)) b)

(** val ii_ext_bounds_ok :
    access_kind -> Zarith_shim.z -> ival_in_ext -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let ii_ext_bounds_ok ak n iv mn mx =
  match iv with
  | IExtBot -> false
  | IExtSet l ->
    (match l with
     | [] -> false
     | _ :: _ ->
       forallb (fun o ->
         (&&) (Zarith_shim.z_leb mn o)
           (Zarith_shim.z_leb o (last_valid_offset_under ak n mx)))
         l)
  | IExtItv (lo, hi, r, m) -> bounds_ok ak n (IRange (lo, hi, r, m)) mn mx

(** val offset_is_in_validity_ext :
    access_kind -> Zarith_shim.z -> base_validity -> ival_in_ext -> bool **)

let offset_is_in_validity_ext ak n val0 iv =
  match val0 with
  | VInvalid -> (&&) (is_anyptr ak) (ii_ext_is_zero iv)
  | VEmpty -> (&&) (is_empty_access ak n) (ii_ext_is_zero iv)
  | VKnown (lo, hi) -> ii_ext_bounds_ok ak n iv lo hi
  | VUnknown (lo, kh, _) ->
    (&&) (Zarith_shim.z_leb lo kh) (ii_ext_bounds_ok ak n iv lo kh)
  | VVariable (_, mn, _) -> ii_ext_bounds_ok ak n iv Zarith_shim.z_zero mn

(** val is_valid_offset_ext :
    model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in_ext ->
    bool **)

let is_valid_offset_ext env ak n b iv =
  (||) (ii_ext_is_bottom iv)
    ((&&) (negb ((&&) (is_write ak) (env b).bi_read_only))
      ((||) (offset_is_in_validity_ext ak n (env b).bi_validity iv)
        ((&&) ((&&) (is_anyptr ak) (bi_is_null (env b))) (ii_ext_is_zero iv))))

(** val pair_may_overlap :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let pair_may_overlap size strict o1 o2 =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_one size)
        (Zarith_shim.z_leb (Zarith_shim.z_sub o1 o2)
          (Zarith_shim.z_sub size Zarith_shim.z_one)))
      (Zarith_shim.z_leb (Zarith_shim.z_sub o2 o1)
        (Zarith_shim.z_sub size Zarith_shim.z_one)))
    ((||) (negb strict) (negb (Zarith_shim.z_eqb o1 o2)))

(** val diff_may_be_small_ext :
    ival_in_ext -> ival_in_ext -> Zarith_shim.z -> bool -> bool **)

let diff_may_be_small_ext iv1 iv2 size strict =
  match iv1 with
  | IExtBot -> false
  | IExtSet l1 ->
    (match iv2 with
     | IExtBot -> false
     | IExtSet l2 ->
       existsb (fun o1 ->
         existsb (fun o2 -> pair_may_overlap size strict o1 o2) l2) l1
     | IExtItv (l2, h2, r2, m2) ->
       existsb (fun o1 ->
         diff_may_be_small (ival_in_singleton o1) (IRange (l2, h2, r2, m2))
           size strict)
         l1)
  | IExtItv (l1, h1, r1, m1) ->
    (match iv2 with
     | IExtBot -> false
     | IExtSet l2 ->
       existsb (fun o2 ->
         diff_may_be_small (IRange (l1, h1, r1, m1)) (ival_in_singleton o2)
           size strict)
         l2
     | IExtItv (l2, h2, r2, m2) ->
       diff_may_be_small (IRange (l1, h1, r1, m1)) (IRange (l2, h2, r2, m2))
         size strict)

type addr_bits_ext =
| ABExtTop of base_set0 * origin0
| ABExtMap of (base_id0 * ival_in_ext) list

type location_ext = { loc_ext_addr : addr_bits_ext; loc_ext_size : size_or_top }

(** val addr_to_ext : addr_bits -> addr_bits_ext **)

let addr_to_ext = function
| ABTop (bs, org) -> ABExtTop (bs, org)
| ABMap m -> ABExtMap (am_map (fun _ -> ival_in_to_ext) m)

(** val loc_to_ext : location -> location_ext **)

let loc_to_ext l =
  { loc_ext_addr = (addr_to_ext l.loc_addr); loc_ext_size = l.loc_size }

(** val afm_ext :
    (Zarith_shim.z -> 'a1 -> ival_in_ext) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * ival_in_ext) list **)

let afm_ext g m =
  am_filter_map (fun k v -> ii_ext_nonbot (g k v)) m

(** val ab_filter_base_ext :
    (base_id0 -> bool) -> addr_bits_ext -> addr_bits_ext **)

let ab_filter_base_ext f a = match a with
| ABExtTop (bs, o) ->
  (match bs with
   | BSTop -> a
   | BSFin l -> ABExtTop ((BSFin (ls_filter f l)), o))
| ABExtMap m -> ABExtMap (am_filter (fun k _ -> f k) m)

(** val ab_cardinal_zero_or_one_ext : model_env -> addr_bits_ext -> bool **)

let ab_cardinal_zero_or_one_ext env = function
| ABExtTop (_, _) -> false
| ABExtMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] -> (&&) (negb (bi_is_weak (env b))) (ii_ext_card01 iv)
      | _ :: _ -> false))

(** val ab_intersects_ext : addr_bits_ext -> addr_bits_ext -> bool **)

let ab_intersects_ext a1 a2 =
  match a1 with
  | ABExtTop (bs, _) ->
    (match a2 with
     | ABExtTop (bs2, _) -> bs_intersects bs bs2
     | ABExtMap m -> existsb (fun kv -> bs_memb (fst kv) bs) m)
  | ABExtMap m1 ->
    (match a2 with
     | ABExtTop (bs, _) -> existsb (fun kv -> bs_memb (fst kv) bs) m1
     | ABExtMap m2 ->
       existsb (fun kv ->
         match am_find (fst kv) m2 with
         | Some _ -> true
         | None -> false) m1)

(** val loc_is_valid_ext :
    model_env -> access_kind -> location_ext -> bool **)

let loc_is_valid_ext env ak l =
  match l.loc_ext_size with
  | SValue n ->
    (match l.loc_ext_addr with
     | ABExtTop (_, _) -> false
     | ABExtMap m ->
       forallb (fun kv -> is_valid_offset_ext env ak n (fst kv) (snd kv)) m)
  | STop -> false

(** val vp_ival_ext :
    model_env -> access_kind -> bool -> Zarith_shim.z -> base_id0 ->
    ival_in_ext -> ival_in_ext **)

let vp_ival_ext env ak bitfield n b iv =
  ii_ext_narrow_ival iv (valid_offset env bitfield ak n b)

(** val loc_valid_part_ext :
    model_env -> access_kind -> bool -> location_ext -> location_ext **)

let loc_valid_part_ext env ak bitfield l =
  let n = proj_size l.loc_ext_size in
  let a =
    match l.loc_ext_addr with
    | ABExtTop (bs, _) ->
      (match bs with
       | BSTop -> l.loc_ext_addr
       | BSFin s ->
         ABExtMap
           (afm_ext (fun b _ -> vp_ival_ext env ak bitfield n b ii_ext_top)
             (tag s)))
    | ABExtMap m ->
      ABExtMap (afm_ext (fun b iv -> vp_ival_ext env ak bitfield n b iv) m)
  in
  { loc_ext_addr = a; loc_ext_size = l.loc_ext_size }

(** val loc_cardinal_zero_or_one_ext : model_env -> location_ext -> bool **)

let loc_cardinal_zero_or_one_ext env l =
  match l.loc_ext_size with
  | SValue _ -> ab_cardinal_zero_or_one_ext env l.loc_ext_addr
  | STop -> false

(** val loc_valid_cardinal_zero_or_one_ext :
    model_env -> bool -> location_ext -> bool **)

let loc_valid_cardinal_zero_or_one_ext env for_writing l =
  match l.loc_ext_addr with
  | ABExtTop (_, _) -> false
  | ABExtMap m ->
    (match m with
     | [] -> true
     | _ :: _ ->
       (match l.loc_ext_size with
        | SValue n ->
          let ak = if for_writing then AKWrite else AKRead in
          (&&)
            (forallb (fun kv ->
              (&&) (negb (bi_is_weak (env (fst kv))))
                ((||)
                  (ii_ext_is_bottom
                    (vp_ival_ext env ak true n (fst kv) (snd kv)))
                  (ii_ext_card01
                    (vp_ival_ext env ak true n (fst kv) (snd kv)))))
              m)
            (Nat.leb
              (length
                (filter (fun kv ->
                  negb
                    (ii_ext_is_bottom
                      (vp_ival_ext env ak true n (fst kv) (snd kv))))
                  m))
              (Stdlib.succ 0))
        | STop -> false))

(** val loc_filter_base_ext :
    (base_id0 -> bool) -> location_ext -> location_ext **)

let loc_filter_base_ext f l =
  { loc_ext_addr = (ab_filter_base_ext f l.loc_ext_addr); loc_ext_size =
    l.loc_ext_size }

(** val loc_overlaps_ext : bool -> location_ext -> location_ext -> bool **)

let loc_overlaps_ext partial l1 l2 =
  match l1.loc_ext_size with
  | SValue n1 ->
    (match l2.loc_ext_size with
     | SValue n2 ->
       let size = Zarith_shim.z_max n1 n2 in
       let strict = (&&) partial (Zarith_shim.z_eqb n1 n2) in
       (match l1.loc_ext_addr with
        | ABExtTop (bs, org) ->
          ab_intersects_ext (ABExtTop (bs, org)) l2.loc_ext_addr
        | ABExtMap m1 ->
          (match l2.loc_ext_addr with
           | ABExtTop (bs, org) ->
             ab_intersects_ext (ABExtMap m1) (ABExtTop (bs, org))
           | ABExtMap m2 ->
             existsb (fun kv ->
               match am_find (fst kv) m2 with
               | Some iv2 -> diff_may_be_small_ext (snd kv) iv2 size strict
               | None -> false) m1))
     | STop -> true)
  | STop -> true

(** val bits_of_ext :
    Zarith_shim.z -> size_or_top -> ival_in_ext -> int_intervals **)

let bits_of_ext plevel sz iv =
  match sz with
  | SValue n -> itv_from_ival_size_ext plevel iv n
  | STop -> if ii_ext_is_bottom iv then IItvBot else IItvTop

(** val loc_enumerate_bits_ext : Zarith_shim.z -> location_ext -> zone **)

let loc_enumerate_bits_ext plevel l =
  match l.loc_ext_addr with
  | ABExtTop (bs, _) ->
    (match bs with
     | BSTop -> z_top
     | BSFin s ->
       ZMap
         (zfm (fun _ _ -> bits_of_ext plevel l.loc_ext_size ii_ext_top)
           (tag s)))
  | ABExtMap m ->
    ZMap (zfm (fun _ iv -> bits_of_ext plevel l.loc_ext_size iv) m)

(** val loc_enumerate_bits_under_ext :
    Zarith_shim.z -> model_env -> location_ext -> zone **)

let loc_enumerate_bits_under_ext plevel env l =
  match l.loc_ext_size with
  | SValue n ->
    (match l.loc_ext_addr with
     | ABExtTop (_, _) -> z_bottom
     | ABExtMap m ->
       ZMap
         (zfm (fun b iv ->
           if bi_is_weak (env b)
           then IItvBot
           else itv_from_ival_size_under_ext plevel iv n) m))
  | STop -> z_bottom

(** val loc_enumerate_valid_bits_ext :
    Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone **)

let loc_enumerate_valid_bits_ext plevel env ak l =
  let n = proj_size l.loc_ext_size in
  (match l.loc_ext_addr with
   | ABExtTop (bs, _) ->
     (match bs with
      | BSTop -> z_top
      | BSFin s ->
        ZMap
          (zfm (fun b _ ->
            bits_of_ext plevel l.loc_ext_size
              (vp_ival_ext env ak true n b ii_ext_top))
            (tag s)))
   | ABExtMap m ->
     ZMap
       (zfm (fun b iv ->
         bits_of_ext plevel l.loc_ext_size (vp_ival_ext env ak true n b iv))
         m))

(** val loc_enumerate_valid_bits_under_ext :
    Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone **)

let loc_enumerate_valid_bits_under_ext plevel env ak l =
  match l.loc_ext_size with
  | SValue n ->
    (match l.loc_ext_addr with
     | ABExtTop (_, _) -> z_bottom
     | ABExtMap m ->
       ZMap
         (zfm (fun b iv ->
           if bi_is_weak (env b)
           then IItvBot
           else itv_from_ival_size_under_ext plevel
                  (vp_ival_ext env ak true n b iv) n)
           m))
  | STop -> z_bottom

(** val bo_get : Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1 option **)

let rec bo_get p = function
| [] -> None
| p0 :: r ->
  let (p1, v) = p0 in
  let (lo, hi) = p1 in
  if (&&) (Zarith_shim.z_leb lo p) (Zarith_shim.z_leb p hi)
  then Some v
  else bo_get p r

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

(** val lmb_get :
    'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
    base_id0 -> Zarith_shim.z -> 'a1 option **)

let lmb_get ops env mm b p =
  match lmb_find_bo ops env b mm with
  | Some bo -> bo_get p bo
  | None -> None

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

(** val lmb_is_bottom : 'a1 lmap_bitwise -> bool **)

let lmb_is_bottom = function
| LMBBottom -> true
| _ -> false

(** val lmb_is_empty : 'a1 lmap_bitwise -> bool **)

let lmb_is_empty = function
| LMBMap m0 -> (match m0 with
                | [] -> true
                | _ :: _ -> false)
| _ -> false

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

(** val lmb_add_base :
    base_id0 -> 'a1 bit_offsetmap -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_add_base b bo m = match m with
| LMBMap mm -> LMBMap (am_add b bo mm)
| _ -> m

(** val lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_remove_base b m = match m with
| LMBMap mm -> LMBMap (am_remove b mm)
| _ -> m

(** val lmb_filter_base :
    (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_filter_base fb m = match m with
| LMBMap mm -> LMBMap (am_filter (fun k _ -> fb k) mm)
| _ -> m

(** val lmb_map : ('a1 -> 'a1) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let lmb_map g m = match m with
| LMBMap mm -> LMBMap (am_map (fun _ bo -> bo_map g bo) mm)
| _ -> m

(** val ival_meets : ival_in -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let ival_meets iv a c =
  match iv with
  | IBot -> false
  | IRange (lo, hi, rem, modu) ->
    let a' = match lo with
             | Some x -> Zarith_shim.z_max a x
             | None -> a in
    let c' = match hi with
             | Some y -> Zarith_shim.z_min c y
             | None -> c in
    Zarith_shim.z_leb
      (Zarith_shim.z_add a'
        (Zarith_shim.z_fmod (Zarith_shim.z_sub rem a') modu))
      c'

(** val loc_memb : location -> base_id0 -> Zarith_shim.z -> bool **)

let loc_memb loc b p =
  match loc.loc_addr with
  | ABTop (bs, _) ->
    (&&) (bs_memb b bs)
      (match loc.loc_size with
       | SValue n -> Zarith_shim.z_ltb Zarith_shim.z_zero n
       | STop -> true)
  | ABMap am ->
    (match am_find b am with
     | Some iv ->
       (match loc.loc_size with
        | SValue n ->
          ival_meets iv
            (Zarith_shim.z_add (Zarith_shim.z_sub p n) Zarith_shim.z_one) p
        | STop -> negb (ival_in_is_bottom iv))
     | None -> false)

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

(** val bool_lat_ops : bool -> bool lat_ops **)

let bool_lat_ops default_is_bottom =
  { lo_join = (||); lo_is_included = implb; lo_eqb = eqb; lo_top = true;
    lo_bottom = false; lo_default = (negb default_is_bottom);
    lo_default_is_bottom = default_is_bottom }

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

(** val om_find_imprecise_everywhere : offsetmap -> v_or_uninit **)

let rec om_find_imprecise_everywhere = function
| [] -> vou_bottom
| s :: tl -> vou_join (vou_topify s.sl_val) (om_find_imprecise_everywhere tl)

(** val om_find_imprecise_aux : int_intervals -> offsetmap -> v_or_uninit **)

let rec om_find_imprecise_aux iv = function
| [] -> vou_bottom
| s :: tl ->
  if itv_intersects iv (itv_inject_bounds s.sl_lo s.sl_hi)
  then vou_join (vou_topify s.sl_val) (om_find_imprecise_aux iv tl)
  else om_find_imprecise_aux iv tl

(** val om_find_imprecise : int_intervals -> offsetmap -> v_or_uninit **)

let om_find_imprecise iv m =
  match iv with
  | IItvBot -> vou_bottom
  | IItvTop -> om_find_imprecise_everywhere m
  | IItvList _ -> om_find_imprecise_aux iv m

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

(** val om_find_set :
    bool -> bool -> Zarith_shim.z -> offsetmap -> Zarith_shim.z list ->
    v_or_uninit **)

let rec om_find_set le cb size m = function
| [] -> vou_bottom
| o :: tl ->
  vou_join (om_find_single le cb o size m) (om_find_set le cb size m tl)

(** val om_find_interval_loop :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    offsetmap -> v_or_uninit -> v_or_uninit **)

let rec om_find_interval_loop fuel le cb cur modu size m acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    let acc' = vou_join acc (om_find_single le cb cur size m) in
    om_find_interval_loop fuel' le cb (Zarith_shim.z_add cur modu) modu size m
      acc')
    fuel

(** val om_find :
    bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> offsetmap ->
    v_or_uninit **)

let om_find le conflate_bottom validity offsets size m =
  match trim_by_validity offsets size validity with
  | TrInvalid -> vou_bottom
  | TrSet l -> om_find_set le conflate_bottom size m l
  | TrInterval (lo, hi, modu) ->
    let n_steps =
      Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
        Zarith_shim.z_one
    in
    if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
         (Zarith_shim.z_leb n_steps (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))))))
    then om_find_interval_loop (Z.to_nat n_steps) le conflate_bottom lo modu
           size m vou_bottom
    else om_find_imprecise
           (itv_inject_bounds lo
             (Zarith_shim.z_sub (Zarith_shim.z_add hi size) Zarith_shim.z_one))
           m
  | TrOverlap (lo, hi) -> om_find_imprecise (itv_inject_bounds lo hi) m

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

let slice_weak_update lo rem modu v s =
  if (&&) (vou_is_isotropic s.sl_val) (vou_is_isotropic v)
  then { sl_lo = s.sl_lo; sl_hi = s.sl_hi; sl_rem = Zarith_shim.z_zero;
         sl_modu = Zarith_shim.z_one; sl_val = (vou_join s.sl_val v) }
  else if (&&)
            ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero modu)
              (Zarith_shim.z_eqb s.sl_modu modu))
            (Zarith_shim.z_eqb (abs_rem s)
              (Zarith_shim.z_fmod (Zarith_shim.z_add lo rem) modu))
       then mk_norm_slice s.sl_lo s.sl_hi s.sl_rem s.sl_modu
              (vou_join s.sl_val v)
       else { sl_lo = s.sl_lo; sl_hi = s.sl_hi; sl_rem = Zarith_shim.z_zero;
              sl_modu = Zarith_shim.z_one; sl_val =
              (vou_join (vou_topify s.sl_val) (vou_topify v)) }

(** val om_add_weak_aux :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    v_or_uninit -> offsetmap -> offsetmap **)

let rec om_add_weak_aux lo hi rem modu v = function
| [] -> []
| s :: tl ->
  let tl' = om_add_weak_aux lo hi rem modu v tl in
  if (||) (Zarith_shim.z_ltb s.sl_hi lo) (Zarith_shim.z_ltb hi s.sl_lo)
  then cons_coalesce s tl'
  else let a = Zarith_shim.z_max s.sl_lo lo in
       let b = Zarith_shim.z_min s.sl_hi hi in
       let mid = slice_weak_update lo rem modu v (slice_restrict s a b) in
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

let om_add exact lo hi rem modu v m =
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
                   if Zarith_shim.z_leb modu Zarith_shim.z_zero
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_fmod
                          (Zarith_shim.z_sub (Zarith_shim.z_add lo rem) lo_c)
                          modu
                 in
                 let s_new = mk_norm_slice lo_c hi_c rem_c modu v in
                 om_append_coalesce (om_take_before lo_c m)
                   (cons_coalesce s_new (om_drop_through hi_c m))
            else om_add_weak_aux lo hi rem modu v m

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

let rec om_add_weak_interval_loop fuel cur modu size v m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> m)
    (fun fuel' ->
    om_add_weak_interval_loop fuel' (Zarith_shim.z_add cur modu) modu size v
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
   | TrInterval (lo, hi, modu) ->
     let n_steps =
       Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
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
            (om_add_weak_interval_loop (Z.to_nat n_steps) lo modu size v m)
     else if Zarith_shim.z_eqb (Zarith_shim.z_fmod modu size)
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

(** val om_update_imprecise_everywhere :
    base_validity -> v_or_uninit -> offsetmap -> offsetmap or_bottom **)

let om_update_imprecise_everywhere validity v m =
  match validity with
  | VInvalid -> Bottom
  | VEmpty -> Value m
  | _ ->
    (match validity_bounds validity with
     | Some p ->
       let (vmin, vmax) = p in
       Value
       (om_add false vmin vmax Zarith_shim.z_zero Zarith_shim.z_one
         (vou_topify v) m)
     | None -> Bottom)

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

let rec om_paste_interval_loop fuel cur modu size src dst acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    om_paste_interval_loop fuel' (Zarith_shim.z_add cur modu) modu size src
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
                    | TrInterval (lo, hi, modu) ->
                      let n_steps =
                        Zarith_shim.z_add
                          (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
                          Zarith_shim.z_one
                      in
                      if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
                           (Zarith_shim.z_leb n_steps (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
                      then Value
                             (om_paste_interval_loop (Z.to_nat n_steps) lo
                               modu size src dst dst)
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

(** val model_plevel : Zarith_shim.z **)

let model_plevel =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val vou_make_initialized : v_or_uninit -> v_or_uninit **)

let vou_make_initialized v =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = v.vou_val }

(** val ival_top : ival_in **)

let ival_top =
  IRange (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val m_bottom : model **)

let m_bottom =
  MBottom

(** val m_top : model **)

let m_top =
  MTop

(** val m_empty : model **)

let m_empty =
  MMap []

(** val m_is_reachable : model -> bool **)

let m_is_reachable = function
| MBottom -> false
| _ -> true

(** val m_is_top : model -> bool **)

let m_is_top = function
| MTop -> true
| _ -> false

(** val m_is_empty : model -> bool **)

let m_is_empty = function
| MMap m -> (match m with
             | [] -> true
             | _ :: _ -> false)
| _ -> false

(** val vou_join_list : v_or_uninit list -> v_or_uninit **)

let vou_join_list l =
  fold_right vou_join vou_bottom l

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

type base_lookup =
| BLBottom
| BLTop
| BLValue of offsetmap
| BLUnbound

(** val m_find_base : base_id0 -> model -> base_lookup **)

let m_find_base b = function
| MBottom -> BLBottom
| MTop -> BLTop
| MMap m -> (match am_find b m with
             | Some om -> BLValue om
             | None -> BLUnbound)

(** val m_find_base_or_default :
    model_env -> base_id0 -> model -> base_lookup **)

let m_find_base_or_default env b = function
| MBottom -> BLBottom
| MTop -> BLTop
| MMap m ->
  (match find_or_default env b m with
   | Bottom -> BLBottom
   | Value om -> BLValue om)

(** val mm_combine :
    model_env -> (offsetmap -> offsetmap -> offsetmap) ->
    (base_id0 * offsetmap) list -> (base_id0 * offsetmap) list ->
    (base_id0 * offsetmap) list **)

let mm_combine env f m1 m2 =
  am_merge (fun _ o1 o2 -> Some (f o1 o2)) (fun b o1 ->
    match default_offsetmap (env b) with
    | Bottom -> Some o1
    | Value d -> Some (f o1 d)) (fun b o2 ->
    match default_offsetmap (env b) with
    | Bottom -> Some o2
    | Value d -> Some (f d o2)) m1 m2

(** val m_join : model_env -> model -> model -> model **)

let m_join env st1 st2 =
  match st1 with
  | MBottom -> st2
  | MTop -> (match st2 with
             | MBottom -> st1
             | _ -> MTop)
  | MMap m1 ->
    (match st2 with
     | MBottom -> st1
     | MTop -> MTop
     | MMap m2 -> MMap (mm_combine env om_join m1 m2))

(** val m_widen : model_env -> model -> model -> model **)

let m_widen env st1 st2 =
  match st1 with
  | MBottom -> st2
  | MTop -> (match st2 with
             | MBottom -> st1
             | _ -> MTop)
  | MMap m1 ->
    (match st2 with
     | MBottom -> st1
     | MTop -> MTop
     | MMap m2 -> MMap (mm_combine env om_widen m1 m2))

(** val incl_left : model_env -> base_id0 -> offsetmap -> bool **)

let incl_left env b o1 =
  match default_offsetmap (env b) with
  | Bottom -> false
  | Value d -> om_is_included o1 d

(** val incl_right : model_env -> base_id0 -> offsetmap -> bool **)

let incl_right env b o2 =
  match default_offsetmap (env b) with
  | Bottom -> false
  | Value d -> om_is_included d o2

(** val m_is_included : model_env -> model -> model -> bool **)

let m_is_included env st1 st2 =
  match st1 with
  | MBottom -> true
  | MTop -> (match st2 with
             | MTop -> true
             | _ -> false)
  | MMap m1 ->
    (match st2 with
     | MBottom -> false
     | MTop -> true
     | MMap m2 ->
       am_forall2 (fun _ -> om_is_included) (incl_left env) (incl_right env)
         m1 m2)

(** val narrow_pass :
    model_env -> bool -> (base_id0 * offsetmap) list -> (base_id0 * offsetmap)
    list -> (base_id0 * offsetmap or_bottom) list **)

let narrow_pass env le m1 m2 =
  am_merge (fun _ o1 o2 -> Some (om_narrow_reinterpret le o1 o2)) (fun b o1 ->
    Some
    (match default_offsetmap (env b) with
     | Bottom -> Value o1
     | Value d -> om_narrow_reinterpret le o1 d))
    (fun b o2 -> Some
    (match default_offsetmap (env b) with
     | Bottom -> Value o2
     | Value d -> om_narrow_reinterpret le d o2))
    m1 m2

(** val narrow_collapses :
    model_env -> (base_id0 * offsetmap or_bottom) list -> bool **)

let narrow_collapses env r =
  existsb (fun kv ->
    match snd kv with
    | Bottom -> bi_is_static (env (fst kv))
    | Value _ -> false) r

(** val narrow_values :
    (base_id0 * offsetmap or_bottom) list -> (base_id0 * offsetmap) list **)

let narrow_values r =
  am_filter_map (fun _ x -> match x with
                            | Bottom -> None
                            | Value om -> Some om)
    r

(** val m_narrow : model_env -> bool -> model -> model -> model **)

let m_narrow env le st1 st2 =
  match st1 with
  | MBottom -> MBottom
  | MTop -> (match st2 with
             | MBottom -> MBottom
             | _ -> st2)
  | MMap m1 ->
    (match st2 with
     | MBottom -> MBottom
     | MTop -> st1
     | MMap m2 ->
       let r = narrow_pass env le m1 m2 in
       if narrow_collapses env r then MBottom else MMap (narrow_values r))

(** val m_merge : model -> model -> model **)

let m_merge into t =
  match into with
  | MBottom -> MBottom
  | MTop -> (match t with
             | MBottom -> MBottom
             | _ -> MTop)
  | MMap m1 ->
    (match t with
     | MMap m2 ->
       MMap
         (am_merge (fun _ _ o2 -> Some o2) (fun _ o1 -> Some o1) (fun _ o2 ->
           Some o2) m1 m2)
     | x -> x)

(** val m_add_base : base_id0 -> offsetmap -> model -> model **)

let m_add_base b om st = match st with
| MMap m -> MMap (am_add b om m)
| _ -> st

(** val m_add_base_value :
    base_id0 -> Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> model ->
    model **)

let m_add_base_value b size v size_v st =
  m_add_base b (om_create size v size_v) st

(** val m_remove_base : base_id0 -> model -> model **)

let m_remove_base b st = match st with
| MMap m -> MMap (am_remove b m)
| _ -> st

(** val m_filter_base : (base_id0 -> bool) -> model -> model **)

let m_filter_base f st = match st with
| MMap m -> MMap (am_filter (fun b _ -> f b) m)
| _ -> st

(** val m_remove_variables : base_id0 list -> model -> model **)

let m_remove_variables bs st =
  m_filter_base (fun b -> negb (existsb (Zarith_shim.z_eqb b) bs)) st

(** val m_replace_base :
    model_env -> base_id0 -> base_id0 -> model -> model **)

let m_replace_base env b_from b_to st = match st with
| MMap m ->
  if Zarith_shim.z_eqb b_from b_to
  then st
  else if (||) (Zarith_shim.z_ltb b_from Zarith_shim.z_zero)
            (Zarith_shim.z_ltb b_to Zarith_shim.z_zero)
       then MTop
       else (match find_or_default env b_from m with
             | Bottom -> MTop
             | Value of0 ->
               (match find_or_default env b_to m with
                | Bottom -> MTop
                | Value ot ->
                  if Zarith_shim.z_eqb (om_size of0) (om_size ot)
                  then MMap
                         (am_add b_to (om_join ot of0) (am_remove b_from m))
                  else MTop))
| _ -> st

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

(** val mm_update_keys :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) ->
    (base_id0 * offsetmap) list **)

let mm_update_keys env m keys upd =
  am_merge (fun b om a -> Some
    (match upd b a om with
     | Bottom -> om
     | Value om' -> om'))
    (fun _ om -> Some om) (fun b a ->
    match default_offsetmap (env b) with
    | Bottom -> None
    | Value d -> (match upd b a d with
                  | Bottom -> None
                  | Value om' -> Some om'))
    m keys

(** val write_nb :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) -> bool **)

let write_nb env m keys upd =
  existsb (fun kv ->
    match find_or_default env (fst kv) m with
    | Bottom -> false
    | Value om ->
      (match upd (fst kv) (snd kv) om with
       | Bottom -> false
       | Value _ -> true))
    keys

(** val mm_write :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) -> model **)

let mm_write env m keys upd =
  if write_nb env m keys upd
  then MMap (mm_update_keys env m keys upd)
  else MBottom

(** val find_imprecise_base :
    model_env -> (base_id0 * offsetmap) list -> base_id0 -> v_or_uninit **)

let find_imprecise_base env m b =
  match find_or_default env b m with
  | Bottom -> vou_bottom
  | Value om -> om_find_imprecise_everywhere om

(** val find_value_base :
    model_env -> bool -> bool -> Zarith_shim.z -> (base_id0 * offsetmap) list
    -> base_id0 -> ival_in -> v_or_uninit **)

let find_value_base env le cb n m b iv =
  match find_or_default env b m with
  | Bottom -> vou_bottom
  | Value om -> om_find le cb (env_validity env b) iv n om

(** val m_find_indeterminate :
    model_env -> bool -> bool -> model -> location -> v_or_uninit **)

let m_find_indeterminate env le cb st loc =
  match st with
  | MBottom -> vou_bottom
  | MTop -> vou_top
  | MMap m ->
    if addr_top_all loc.loc_addr
    then vou_top
    else let keys = loc_keys loc.loc_addr in
         (match loc.loc_size with
          | SValue n ->
            if addr_is_map loc.loc_addr
            then vou_join_list
                   (map (fun kv ->
                     find_value_base env le cb n m (fst kv) (snd kv)) keys)
            else vou_join_list
                   (map (fun kv -> find_imprecise_base env m (fst kv)) keys)
          | STop ->
            vou_join_list
              (map (fun kv -> find_imprecise_base env m (fst kv)) keys))

(** val m_find :
    model_env -> bool -> bool -> model -> location -> v_or_uninit **)

let m_find env le cb st loc =
  vou_remove_indeterminateness (m_find_indeterminate env le cb st loc)

(** val upd_value :
    model_env -> bool -> bool -> v_or_uninit -> Zarith_shim.z -> base_id0 ->
    ival_in -> offsetmap -> offsetmap or_bottom **)

let upd_value env le exact v n b iv om =
  om_update le exact (env_validity env b) iv n v model_plevel om

(** val upd_imprecise :
    model_env -> v_or_uninit -> base_id0 -> ival_in -> offsetmap -> offsetmap
    or_bottom **)

let upd_imprecise env v b _ om =
  om_update_imprecise_everywhere (env_validity env b) v om

(** val m_add_indeterminate_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let m_add_indeterminate_binding env le exact st loc v =
  if vou_is_bottom v
  then MBottom
  else (match st with
        | MMap m ->
          if addr_top_all loc.loc_addr
          then MTop
          else let keys = loc_keys loc.loc_addr in
               (match loc.loc_size with
                | SValue n ->
                  if Zarith_shim.z_leb n Zarith_shim.z_zero
                  then st
                  else mm_write env m keys
                         (upd_value env le ((&&) exact (single_key keys)) v n)
                | STop -> mm_write env m keys (upd_imprecise env v))
        | x -> x)

(** val m_add_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let m_add_binding env le exact st loc v =
  m_add_indeterminate_binding env le exact st loc (vou_make_initialized v)

(** val reduce_applies : model_env -> location -> bool **)

let reduce_applies env loc =
  match loc.loc_addr with
  | ABTop (_, _) -> false
  | ABMap m ->
    (match m with
     | [] -> false
     | p :: l ->
       let (b, iv) = p in
       (match l with
        | [] ->
          (match loc.loc_size with
           | SValue _ ->
             (match ival_in_project_singleton iv with
              | Some _ -> negb (bi_is_weak (env b))
              | None -> false)
           | STop -> false)
        | _ :: _ -> false))

(** val m_reduce_indeterminate_binding :
    model_env -> bool -> model -> location -> v_or_uninit -> model **)

let m_reduce_indeterminate_binding env le st loc v =
  if reduce_applies env loc
  then m_add_indeterminate_binding env le true st loc v
  else st

(** val m_reduce_previous_binding :
    model_env -> bool -> model -> location -> v_or_uninit -> model **)

let m_reduce_previous_binding env le st loc v =
  m_reduce_indeterminate_binding env le st loc (vou_make_initialized v)

(** val offsets_from :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let rec offsets_from fuel cur modu =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun f -> cur :: (offsets_from f (Zarith_shim.z_add cur modu) modu))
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
  | TrInterval (lo, hi, modu) ->
    let n_steps =
      Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
        Zarith_shim.z_one
    in
    if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
         (Zarith_shim.z_leb n_steps (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))))))
    then copy_at_list size om (offsets_from (Z.to_nat n_steps) lo modu)
    else copy_imprecise size om
  | TrOverlap (_, _) -> copy_imprecise size om

(** val copy_keys :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * ival_in) list ->
    Zarith_shim.z -> offsetmap or_bottom **)

let copy_keys env m keys size =
  ob_join_list
    (map (fun kv ->
      match find_or_default env (fst kv) m with
      | Bottom -> Bottom
      | Value om -> copy_one (env_validity env (fst kv)) (snd kv) size om)
      keys)

(** val top_offsetmap : Zarith_shim.z -> offsetmap **)

let top_offsetmap size =
  om_create_isotropic size vou_top

(** val m_copy_offsetmap :
    model_env -> bool -> model -> addr_bits -> Zarith_shim.z -> offsetmap
    or_bottom **)

let m_copy_offsetmap env _ st src size =
  match st with
  | MBottom -> Bottom
  | MTop ->
    if Zarith_shim.z_leb size Zarith_shim.z_zero
    then Value om_empty
    else Value (top_offsetmap size)
  | MMap m ->
    if Zarith_shim.z_leb size Zarith_shim.z_zero
    then Value om_empty
    else if addr_top_all src
         then Value (top_offsetmap size)
         else copy_keys env m (loc_keys src) size

(** val upd_paste :
    model_env -> bool -> offsetmap -> Zarith_shim.z -> base_id0 -> ival_in ->
    offsetmap -> offsetmap or_bottom **)

let upd_paste env exact from n b iv om =
  om_paste_slice (env_validity env b) exact from n iv om

(** val m_paste_offsetmap :
    model_env -> bool -> bool -> model -> offsetmap -> addr_bits ->
    Zarith_shim.z -> model **)

let m_paste_offsetmap env le exact st from dst size =
  match st with
  | MMap m ->
    if Zarith_shim.z_leb size Zarith_shim.z_zero
    then st
    else if addr_top_all dst
         then MTop
         else if addr_is_map dst
              then mm_write env m (loc_keys dst)
                     (upd_paste env ((&&) exact (single_key (loc_keys dst)))
                       from size)
              else m_add_indeterminate_binding env le false st { loc_addr =
                     dst; loc_size = (SValue size) }
                     (om_find_imprecise_everywhere from)
  | x -> x

type 'v default_contents =
| DCBottom
| DCTop of 'v
| DCConstant of 'v
| DCOther

type 'm lmap_state =
| LMBottom
| LMTop
| LMMap of 'm

type 'oM lm_lookup =
| LMLBottom
| LMLTop
| LMLValue of 'oM

type 'oM lm_update_action =
| LMKeep
| LMSet of 'oM
| LMRemove

type 'oM lm_narrow_decision =
| LMNBottom
| LMNNone
| LMNSome of 'oM

(** val lm_is_top : 'a1 lmap_state -> bool **)

let lm_is_top = function
| LMTop -> true
| _ -> false

(** val lm_is_bottom : 'a1 lmap_state -> bool **)

let lm_is_bottom = function
| LMBottom -> true
| _ -> false

(** val lm_is_reachable : 'a1 lmap_state -> bool **)

let lm_is_reachable = function
| LMBottom -> false
| _ -> true

(** val lm_is_empty_map : ('a1 -> bool) -> 'a1 lmap_state -> bool **)

let lm_is_empty_map m_is_empty0 = function
| LMMap m -> m_is_empty0 m
| _ -> false

(** val lm_join_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1
    lmap_state -> 'a1 lmap_state **)

let lm_join_top_bot m_equal m_join0 s1 s2 =
  match s1 with
  | LMBottom -> s2
  | LMTop -> (match s2 with
              | LMBottom -> s1
              | _ -> LMTop)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> if m_equal m1 m2 then LMMap m1 else LMMap (m_join0 m1 m2))

(** val lm_is_included_top_bot :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let lm_is_included_top_bot m_is_included0 s1 s2 =
  match s1 with
  | LMBottom -> true
  | LMTop -> (match s2 with
              | LMTop -> true
              | _ -> false)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> false
     | LMTop -> true
     | LMMap m2 -> m_is_included0 m1 m2)

(** val lm_narrow_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1 option) -> 'a1 lmap_state ->
    'a1 lmap_state -> 'a1 lmap_state **)

let lm_narrow_top_bot m_equal m_narrow0 s1 s2 =
  match s1 with
  | LMBottom -> LMBottom
  | LMTop -> (match s2 with
              | LMBottom -> LMBottom
              | _ -> s2)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> LMBottom
     | LMTop -> s1
     | LMMap m2 ->
       if m_equal m1 m2
       then LMMap m1
       else (match m_narrow0 m1 m2 with
             | Some m -> LMMap m
             | None -> LMBottom))

(** val lm_widen_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_widen_top_bot m_widen0 s1 s2 =
  match s1 with
  | LMBottom -> (match s2 with
                 | LMTop -> LMTop
                 | _ -> s2)
  | LMTop -> LMTop
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> LMMap (m_widen0 m1 m2))

(** val lm_merge_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_merge_top_bot m_merge0 into t =
  match into with
  | LMBottom -> LMBottom
  | LMTop -> (match t with
              | LMBottom -> LMBottom
              | _ -> LMTop)
  | LMMap m1 -> (match t with
                 | LMMap m2 -> LMMap (m_merge0 m1 m2)
                 | x -> x)

(** val lm_find_base_or_default :
    ('a1 -> 'a2 option) -> 'a2 or_bottom -> 'a1 lmap_state -> 'a2 lm_lookup **)

let lm_find_base_or_default m_find_opt default_om = function
| LMBottom -> LMLBottom
| LMTop -> LMLTop
| LMMap m ->
  (match m_find_opt m with
   | Some om -> LMLValue om
   | None ->
     (match default_om with
      | Bottom -> LMLBottom
      | Value d -> LMLValue d))

(** val lm_decide_combine_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) ->
    ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option **)

let lm_decide_combine_base dc om_op om_is_same_value om_equal default_om o1 o2 =
  match dc with
  | DCBottom ->
    (match o1 with
     | Some x -> (match o2 with
                  | Some y -> Some (om_op x y)
                  | None -> Some x)
     | None -> o2)
  | DCTop topv ->
    (match o1 with
     | Some x ->
       (match o2 with
        | Some y ->
          let r = om_op x y in
          if om_is_same_value r topv then None else Some r
        | None -> None)
     | None -> None)
  | DCConstant cv ->
    let canon = fun r -> if om_is_same_value r cv then None else Some r in
    (match o1 with
     | Some x ->
       (match o2 with
        | Some y -> canon (om_op x y)
        | None -> canon (om_op x default_om))
     | None ->
       (match o2 with
        | Some y -> canon (om_op default_om y)
        | None -> None))
  | DCOther ->
    let canon = fun r -> if om_equal r default_om then None else Some r in
    (match o1 with
     | Some x ->
       (match o2 with
        | Some y -> canon (om_op x y)
        | None -> canon (om_op x default_om))
     | None ->
       (match o2 with
        | Some y -> canon (om_op default_om y)
        | None -> None))

(** val lm_decide_join_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) ->
    ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option **)

let lm_decide_join_base =
  lm_decide_combine_base

(** val lm_decide_widen_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) ->
    ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option **)

let lm_decide_widen_base =
  lm_decide_combine_base

(** val lm_decide_is_included_base :
    'a1 default_contents -> ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2
    option -> bool **)

let lm_decide_is_included_base dc om_is_included0 default_om o1 o2 =
  match o1 with
  | Some x ->
    (match o2 with
     | Some y -> om_is_included0 x y
     | None ->
       (match dc with
        | DCTop _ -> true
        | _ -> om_is_included0 x default_om))
  | None ->
    (match o2 with
     | Some y ->
       (match dc with
        | DCBottom -> true
        | _ -> om_is_included0 default_om y)
     | None -> true)

(** val lm_decide_narrow_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2 option) -> ('a2 -> 'a2 -> bool)
    -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 lm_narrow_decision **)

let lm_decide_narrow_base dc om_narrow om_equal default_om o1 o2 =
  let narrow_canon = fun x y ->
    match om_narrow x y with
    | Some r -> if om_equal r default_om then LMNNone else LMNSome r
    | None -> LMNBottom
  in
  (match dc with
   | DCBottom ->
     (match o1 with
      | Some x -> (match o2 with
                   | Some y -> narrow_canon x y
                   | None -> LMNNone)
      | None -> LMNNone)
   | DCTop _ ->
     (match o1 with
      | Some x ->
        (match o2 with
         | Some y ->
           (match om_narrow x y with
            | Some r -> LMNSome r
            | None -> LMNBottom)
         | None -> LMNSome x)
      | None -> (match o2 with
                 | Some y -> LMNSome y
                 | None -> LMNNone))
   | _ ->
     (match o1 with
      | Some x ->
        (match o2 with
         | Some y -> narrow_canon x y
         | None -> narrow_canon x default_om)
      | None ->
        (match o2 with
         | Some y -> narrow_canon default_om y
         | None -> LMNNone)))

(** val lm_add_base_step :
    'a1 default_contents -> ('a2 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) ->
    'a2 -> 'a2 -> 'a2 lm_update_action **)

let lm_add_base_step dc om_is_same_value om_equal default_om om =
  match dc with
  | DCBottom -> LMSet om
  | DCTop topv -> if om_is_same_value om topv then LMRemove else LMSet om
  | DCConstant cv -> if om_is_same_value om cv then LMRemove else LMSet om
  | DCOther -> if om_equal om default_om then LMRemove else LMSet om

(** val lm_remove_base_step :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_remove_base_step m_remove = function
| LMMap m -> LMMap (m_remove m)
| x -> x

(** val lm_filter_base_step :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_filter_base_step m_filter = function
| LMMap m -> LMMap (m_filter m)
| x -> x

(** val lm_or_bottom_join :
    ('a1 -> 'a1 -> 'a1) -> 'a1 or_bottom -> 'a1 or_bottom -> 'a1 or_bottom **)

let lm_or_bottom_join join x y =
  match x with
  | Bottom -> y
  | Value a -> (match y with
                | Bottom -> x
                | Value b -> Value (join a b))

(** val lm_find_step :
    ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a1 or_bottom) -> 'a2 or_bottom -> 'a1
    or_bottom -> 'a1 or_bottom **)

let lm_find_step v_join find_om base_om acc =
  match base_om with
  | Bottom -> acc
  | Value om -> lm_or_bottom_join v_join (find_om om) acc

(** val lm_copy_offsetmap_step :
    ('a1 -> 'a1 -> 'a1) -> ('a1 -> 'a1 or_bottom) -> 'a1 or_bottom -> 'a1
    or_bottom -> 'a1 or_bottom **)

let lm_copy_offsetmap_step om_join0 copy_slice base_om acc =
  match base_om with
  | Bottom -> acc
  | Value om -> lm_or_bottom_join om_join0 acc (copy_slice om)

(** val lm_add_binding_step :
    bool -> bool -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1 or_bottom) ->
    'a1 or_bottom -> bool -> bool * 'a1 lm_update_action **)

let lm_add_binding_step exact loc_card01 om_equal update_om base_om had_nb =
  let exact_eff = (&&) exact loc_card01 in
  (match base_om with
   | Bottom -> (had_nb, LMKeep)
   | Value om ->
     (match update_om exact_eff om with
      | Bottom -> (had_nb, LMKeep)
      | Value om' -> (true, (if om_equal om om' then LMKeep else LMSet om'))))

(** val lm_paste_offsetmap_step :
    bool -> bool -> Zarith_shim.z -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 ->
    'a1 or_bottom) -> 'a1 or_bottom -> bool -> bool * 'a1 lm_update_action **)

let lm_paste_offsetmap_step exact loc_card01 size om_equal paste_slice base_om had_nb =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then (true, LMKeep)
  else let exact_eff = (&&) exact loc_card01 in
       (match base_om with
        | Bottom -> (had_nb, LMKeep)
        | Value om_dst ->
          (match paste_slice exact_eff om_dst with
           | Bottom -> (had_nb, LMKeep)
           | Value om_new ->
             (true, (if om_equal om_dst om_new then LMKeep else LMSet om_new))))

(** val lm_finalize_binding : bool -> 'a1 -> 'a1 lmap_state **)

let lm_finalize_binding had_nb m =
  if had_nb then LMMap m else LMBottom

(** val bo_is_single_interval : 'a1 bit_offsetmap -> bool **)

let bo_is_single_interval = function
| [] -> false
| _ :: l -> (match l with
             | [] -> true
             | _ :: _ -> false)

(** val bo_single_interval_value : 'a1 bit_offsetmap -> 'a1 option **)

let bo_single_interval_value = function
| [] -> None
| p :: l -> let (_, v) = p in (match l with
                               | [] -> Some v
                               | _ :: _ -> None)

(** val bo_is_same_value : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 -> bool **)

let bo_is_same_value ops bo v =
  forallb (fun s -> ops.lo_eqb (snd s) v) bo

(** val tr_offset_is_single : tr_offset -> bool **)

let tr_offset_is_single = function
| TrSet l ->
  (match l with
   | [] -> false
   | _ :: l0 -> (match l0 with
                 | [] -> true
                 | _ :: _ -> false))
| TrInterval (lo, hi, _) -> Zarith_shim.z_eqb lo hi
| _ -> false

(** val bo_add_binding_ival :
    'a1 lat_ops -> Zarith_shim.z -> bool -> base_validity -> ival_in_ext ->
    size_or_top -> 'a1 -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap or_bottom **)

let bo_add_binding_ival ops plevel exact val0 offsets size v bo =
  match size with
  | SValue n ->
    if Zarith_shim.z_ltb n Zarith_shim.z_zero
    then Bottom
    else if Zarith_shim.z_eqb n Zarith_shim.z_zero
         then (match val0 with
               | VInvalid -> Bottom
               | _ -> Value bo)
         else let tr = trim_by_validity_ext offsets n val0 in
              let ex = (&&) exact (tr_offset_is_single tr) in
              (match tr with
               | TrInvalid -> Bottom
               | TrSet l ->
                 let itvs = itv_from_ival_size_ext plevel (IExtSet l) n in
                 Value (bo_add_iset ops ex itvs v bo)
               | TrInterval (lo, hi, modu) ->
                 let itvs =
                   itv_from_ival_size_ext plevel (IExtItv ((Some lo), (Some
                     hi), (Zarith_shim.z_fmod lo modu), modu)) n
                 in
                 Value (bo_add_iset ops ex itvs v bo)
               | TrOverlap (lo, hi) -> Value (bo_add ops false lo hi v bo))
  | STop ->
    (match validity_bounds val0 with
     | Some p ->
       let (vmin, vmax) = p in Value (bo_add ops false vmin vmax v bo)
     | None -> (match val0 with
                | VInvalid -> Bottom
                | _ -> Value bo))

(** val lmb_top_bot_is_bottom : 'a1 lmap_state -> bool **)

let lmb_top_bot_is_bottom =
  lm_is_bottom

(** val lmb_top_bot_is_empty : ('a1 -> bool) -> 'a1 lmap_state -> bool **)

let lmb_top_bot_is_empty =
  lm_is_empty_map

(** val lmb_top_bot_join :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_join m_join0 s1 s2 =
  match s1 with
  | LMBottom -> (match s2 with
                 | LMTop -> LMTop
                 | _ -> s2)
  | LMTop -> LMTop
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> LMMap (m_join0 m1 m2))

(** val lmb_top_bot_is_included :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let lmb_top_bot_is_included m_is_included0 s1 s2 =
  match s1 with
  | LMBottom -> true
  | LMTop -> (match s2 with
              | LMTop -> true
              | _ -> false)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> false
     | LMTop -> true
     | LMMap m2 -> m_is_included0 m1 m2)

(** val lmb_top_bot_add_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_add_base m_add_base0 = function
| LMMap m -> LMMap (m_add_base0 m)
| x -> x

(** val lmb_top_bot_remove_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_remove_base =
  lm_remove_base_step

(** val lmb_top_bot_filter_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_filter_base =
  lm_filter_base_step

(** val lmb_top_bot_map : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_map m_map = function
| LMMap m -> LMMap (m_map m)
| x -> x

(** val lmb_join_base_step :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
    bit_offsetmap option -> 'a1 bit_offsetmap option **)

let lmb_join_base_step ops default_bo o1 o2 =
  if ops.lo_default_is_bottom
  then (match o1 with
        | Some b1 ->
          (match o2 with
           | Some b2 -> bo_canon ops (bo_join ops b1 b2)
           | None -> bo_canon ops b1)
        | None -> (match o2 with
                   | Some b2 -> bo_canon ops b2
                   | None -> None))
  else (match o1 with
        | Some b1 ->
          (match o2 with
           | Some b2 -> bo_canon ops (bo_join ops b1 b2)
           | None -> bo_canon ops (bo_join ops b1 default_bo))
        | None ->
          (match o2 with
           | Some b2 -> bo_canon ops (bo_join ops default_bo b2)
           | None -> None))

(** val lmb_is_included_base_step :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
    bit_offsetmap option -> bool **)

let lmb_is_included_base_step ops default_bo o1 o2 =
  match o1 with
  | Some b1 ->
    (match o2 with
     | Some b2 -> bo_is_included ops b1 b2
     | None -> bo_is_included ops b1 default_bo)
  | None ->
    (match o2 with
     | Some b2 ->
       if ops.lo_default_is_bottom
       then true
       else bo_is_included ops default_bo b2
     | None -> true)

(** val lmb_add_binding_base_step :
    'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap option ->
    'a1 bit_offsetmap option **)

let lmb_add_binding_base_step ops exact s v = function
| Some bo -> bo_canon ops (bo_add_iset ops exact s v bo)
| None -> None

(** val lmb_find_base_step :
    'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap option -> 'a1 option ->
    'a1 option **)

let lmb_find_base_step ops s base_bo acc =
  match base_bo with
  | Some bo -> opt_join ops acc (bo_find_iset ops s bo)
  | None -> acc

(** val api_bs_union : base_set0 -> base_set0 -> base_set0 **)

let api_bs_union =
  bs_union

(** val api_bs_inter : base_set0 -> base_set0 -> base_set0 **)

let api_bs_inter =
  bs_inter

(** val api_bs_included : base_set0 -> base_set0 -> bool **)

let api_bs_included =
  bs_included

(** val api_bs_intersects : base_set0 -> base_set0 -> bool **)

let api_bs_intersects =
  bs_intersects

(** val api_z_bottom : zone **)

let api_z_bottom =
  z_bottom

(** val api_z_top : zone **)

let api_z_top =
  z_top

(** val api_z_is_bottom : zone -> bool **)

let api_z_is_bottom =
  z_is_bottom

(** val api_z_is_top : zone -> bool **)

let api_z_is_top =
  z_is_top

(** val api_z_inject : base_id0 -> int_intervals -> zone **)

let api_z_inject =
  z_inject

(** val api_z_add : base_id0 -> int_intervals -> zone -> zone **)

let api_z_add =
  z_add

(** val api_z_find : base_id0 -> zone -> int_intervals **)

let api_z_find =
  z_find

(** val api_z_mem_base : base_id0 -> zone -> bool **)

let api_z_mem_base =
  z_mem_base

(** val api_z_get_bases : zone -> base_set0 **)

let api_z_get_bases =
  z_get_bases

(** val api_z_of_bases : model_env -> base_id0 list -> zone **)

let api_z_of_bases =
  z_of_bases

(** val api_z_is_included : zone -> zone -> bool **)

let api_z_is_included =
  z_is_included

(** val api_z_join : zone -> zone -> zone **)

let api_z_join =
  z_join

(** val api_z_narrow : zone -> zone -> zone **)

let api_z_narrow =
  z_narrow

(** val api_z_diff : zone -> zone -> zone **)

let api_z_diff =
  z_diff

(** val api_z_intersects : zone -> zone -> bool **)

let api_z_intersects =
  z_intersects

(** val api_valid_itvs : model_env -> base_id0 -> int_intervals **)

let api_valid_itvs =
  valid_itvs

(** val api_z_valid_intersects : model_env -> zone -> zone -> bool **)

let api_z_valid_intersects =
  z_valid_intersects

(** val api_z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let api_z_filter_base =
  z_filter_base

(** val api_z_link : zone -> zone -> zone **)

let api_z_link =
  z_link

(** val api_ab_bottom : addr_bits **)

let api_ab_bottom =
  ab_bottom

(** val api_ab_top : addr_bits **)

let api_ab_top =
  ab_top

(** val api_ab_inject : base_id0 -> ival_in -> addr_bits **)

let api_ab_inject =
  ab_inject

(** val api_ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits **)

let api_ab_add =
  ab_add

(** val api_ab_filter_base : (base_id0 -> bool) -> addr_bits -> addr_bits **)

let api_ab_filter_base =
  ab_filter_base

(** val api_ab_cardinal_zero_or_one : model_env -> addr_bits -> bool **)

let api_ab_cardinal_zero_or_one =
  ab_cardinal_zero_or_one

(** val api_ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits **)

let api_ab_map_ival =
  ab_map_ival

(** val api_ab_of_bytes : addr_bytes -> addr_bits **)

let api_ab_of_bytes =
  ab_of_bytes

(** val api_ab_to_bytes : addr_bits -> addr_bytes **)

let api_ab_to_bytes =
  ab_to_bytes

(** val api_ab_to_bytes_under : addr_bits -> addr_bytes **)

let api_ab_to_bytes_under =
  ab_to_bytes_under

(** val api_ab_intersects : addr_bits -> addr_bits -> bool **)

let api_ab_intersects =
  ab_intersects

(** val api_offset_for_validity :
    bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in **)

let api_offset_for_validity =
  offset_for_validity

(** val api_valid_offset :
    model_env -> bool -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in **)

let api_valid_offset =
  valid_offset

(** val api_offset_is_in_validity :
    access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool **)

let api_offset_is_in_validity =
  offset_is_in_validity

(** val api_is_valid_offset :
    model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool **)

let api_is_valid_offset =
  is_valid_offset

(** val api_loc_bottom : location **)

let api_loc_bottom =
  loc_bottom

(** val api_loc_top : location **)

let api_loc_top =
  loc_top

(** val api_loc_make : addr_bits -> size_or_top -> location **)

let api_loc_make =
  loc_make

(** val api_loc_addr_bytes : location -> addr_bytes **)

let api_loc_addr_bytes =
  loc_addr_bytes

(** val api_loc_is_valid : model_env -> access_kind -> location -> bool **)

let api_loc_is_valid =
  loc_is_valid

(** val api_loc_valid_part :
    model_env -> access_kind -> bool -> location -> location **)

let api_loc_valid_part =
  loc_valid_part

(** val api_loc_cardinal_zero_or_one : model_env -> location -> bool **)

let api_loc_cardinal_zero_or_one =
  loc_cardinal_zero_or_one

(** val api_loc_valid_cardinal_zero_or_one :
    model_env -> bool -> location -> bool **)

let api_loc_valid_cardinal_zero_or_one =
  loc_valid_cardinal_zero_or_one

(** val api_loc_filter_base : (base_id0 -> bool) -> location -> location **)

let api_loc_filter_base =
  loc_filter_base

(** val api_loc_overlaps : bool -> location -> location -> bool **)

let api_loc_overlaps =
  loc_overlaps

(** val api_loc_enumerate_bits : location -> zone **)

let api_loc_enumerate_bits =
  loc_enumerate_bits

(** val api_loc_enumerate_bits_under : model_env -> location -> zone **)

let api_loc_enumerate_bits_under =
  loc_enumerate_bits_under

(** val api_loc_enumerate_valid_bits :
    model_env -> access_kind -> location -> zone **)

let api_loc_enumerate_valid_bits =
  loc_enumerate_valid_bits

(** val api_loc_enumerate_valid_bits_under :
    model_env -> access_kind -> location -> zone **)

let api_loc_enumerate_valid_bits_under =
  loc_enumerate_valid_bits_under

(** val api_bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap **)

let api_bo_create =
  bo_create

(** val api_bo_get : Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1 option **)

let api_bo_get =
  bo_get

(** val api_bo_map :
    ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let api_bo_map =
  bo_map

(** val api_bo_add :
    'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
    bit_offsetmap -> 'a1 bit_offsetmap **)

let api_bo_add =
  bo_add

(** val api_bo_find_itv :
    'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
    option **)

let api_bo_find_itv =
  bo_find_itv

(** val api_bo_join_all : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 option **)

let api_bo_join_all =
  bo_join_all

(** val api_bo_find_iset :
    'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option **)

let api_bo_find_iset =
  bo_find_iset

(** val api_bo_add_iset :
    'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
    bit_offsetmap **)

let api_bo_add_iset =
  bo_add_iset

(** val api_bo_join :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let api_bo_join =
  bo_join

(** val api_bo_is_included :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool **)

let api_bo_is_included =
  bo_is_included

(** val api_bo_is_default : 'a1 lat_ops -> 'a1 bit_offsetmap -> bool **)

let api_bo_is_default =
  bo_is_default

(** val api_bo_canon :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option **)

let api_bo_canon =
  bo_canon

(** val api_lmb_bottom : 'a1 lmap_bitwise **)

let api_lmb_bottom =
  lmb_bottom

(** val api_lmb_top : 'a1 lmap_bitwise **)

let api_lmb_top =
  lmb_top

(** val api_lmb_empty : 'a1 lmap_bitwise **)

let api_lmb_empty =
  lmb_empty

(** val api_lmb_is_bottom : 'a1 lmap_bitwise -> bool **)

let api_lmb_is_bottom =
  lmb_is_bottom

(** val api_lmb_is_empty : 'a1 lmap_bitwise -> bool **)

let api_lmb_is_empty =
  lmb_is_empty

(** val api_lmb_default_bo :
    'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap option **)

let api_lmb_default_bo =
  lmb_default_bo

(** val api_lmb_find_bo :
    'a1 lat_ops -> model_env -> base_id0 -> (base_id0 * 'a1 bit_offsetmap)
    list -> 'a1 bit_offsetmap option **)

let api_lmb_find_bo =
  lmb_find_bo

(** val api_lmb_get :
    'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
    base_id0 -> Zarith_shim.z -> 'a1 option **)

let api_lmb_get =
  lmb_get

(** val api_zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool **)

let api_zone_memb =
  zone_memb

(** val api_lmb_add_binding :
    'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> zone -> 'a1 -> 'a1
    lmap_bitwise **)

let api_lmb_add_binding =
  lmb_add_binding

(** val api_lmb_find :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> zone -> 'a1 option **)

let api_lmb_find =
  lmb_find

(** val api_lmb_join :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> 'a1
    lmap_bitwise **)

let api_lmb_join =
  lmb_join

(** val api_lmb_is_included :
    'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> bool **)

let api_lmb_is_included =
  lmb_is_included

(** val api_lmb_add_base :
    base_id0 -> 'a1 bit_offsetmap -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let api_lmb_add_base =
  lmb_add_base

(** val api_lmb_remove_base :
    base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let api_lmb_remove_base =
  lmb_remove_base

(** val api_lmb_filter_base :
    (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let api_lmb_filter_base =
  lmb_filter_base

(** val api_lmb_map : ('a1 -> 'a1) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise **)

let api_lmb_map =
  lmb_map

(** val api_loc_memb : location -> base_id0 -> Zarith_shim.z -> bool **)

let api_loc_memb =
  loc_memb

(** val api_loc_zone : location -> zone **)

let api_loc_zone =
  loc_zone

(** val api_loc_is_single : location -> bool **)

let api_loc_is_single =
  loc_is_single

(** val api_lmb_loc_exact : model_env -> location -> bool **)

let api_lmb_loc_exact =
  lmb_loc_exact

(** val api_lmb_add_binding_loc :
    'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
    'a1 lmap_bitwise **)

let api_lmb_add_binding_loc =
  lmb_add_binding_loc

(** val api_bool_lat_ops : bool -> bool lat_ops **)

let api_bool_lat_ops =
  bool_lat_ops

(** val api_model_plevel : Zarith_shim.z **)

let api_model_plevel =
  model_plevel

(** val api_vou_make_initialized : v_or_uninit -> v_or_uninit **)

let api_vou_make_initialized =
  vou_make_initialized

(** val api_m_bottom : model **)

let api_m_bottom =
  m_bottom

(** val api_m_top : model **)

let api_m_top =
  m_top

(** val api_m_empty : model **)

let api_m_empty =
  m_empty

(** val api_m_is_reachable : model -> bool **)

let api_m_is_reachable =
  m_is_reachable

(** val api_m_is_top : model -> bool **)

let api_m_is_top =
  m_is_top

(** val api_m_is_empty : model -> bool **)

let api_m_is_empty =
  m_is_empty

(** val api_m_find_base : base_id0 -> model -> base_lookup **)

let api_m_find_base =
  m_find_base

(** val api_m_find_base_or_default :
    model_env -> base_id0 -> model -> base_lookup **)

let api_m_find_base_or_default =
  m_find_base_or_default

(** val api_m_join : model_env -> model -> model -> model **)

let api_m_join =
  m_join

(** val api_m_widen : model_env -> model -> model -> model **)

let api_m_widen =
  m_widen

(** val api_m_is_included : model_env -> model -> model -> bool **)

let api_m_is_included =
  m_is_included

(** val api_m_narrow : model_env -> bool -> model -> model -> model **)

let api_m_narrow =
  m_narrow

(** val api_m_merge : model -> model -> model **)

let api_m_merge =
  m_merge

(** val api_m_add_base : base_id0 -> offsetmap -> model -> model **)

let api_m_add_base =
  m_add_base

(** val api_m_add_base_value :
    base_id0 -> Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> model ->
    model **)

let api_m_add_base_value =
  m_add_base_value

(** val api_m_remove_base : base_id0 -> model -> model **)

let api_m_remove_base =
  m_remove_base

(** val api_m_filter_base : (base_id0 -> bool) -> model -> model **)

let api_m_filter_base =
  m_filter_base

(** val api_m_remove_variables : base_id0 list -> model -> model **)

let api_m_remove_variables =
  m_remove_variables

(** val api_m_replace_base :
    model_env -> base_id0 -> base_id0 -> model -> model **)

let api_m_replace_base =
  m_replace_base

(** val api_m_find_indeterminate :
    model_env -> bool -> bool -> model -> location -> v_or_uninit **)

let api_m_find_indeterminate =
  m_find_indeterminate

(** val api_m_find :
    model_env -> bool -> bool -> model -> location -> v_or_uninit **)

let api_m_find =
  m_find

(** val api_m_add_indeterminate_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let api_m_add_indeterminate_binding =
  m_add_indeterminate_binding

(** val api_m_add_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let api_m_add_binding =
  m_add_binding

(** val api_m_reduce_indeterminate_binding :
    model_env -> bool -> model -> location -> v_or_uninit -> model **)

let api_m_reduce_indeterminate_binding =
  m_reduce_indeterminate_binding

(** val api_m_reduce_previous_binding :
    model_env -> bool -> model -> location -> v_or_uninit -> model **)

let api_m_reduce_previous_binding =
  m_reduce_previous_binding

(** val api_m_copy_offsetmap :
    model_env -> bool -> model -> addr_bits -> Zarith_shim.z -> offsetmap
    or_bottom **)

let api_m_copy_offsetmap =
  m_copy_offsetmap

(** val api_m_paste_offsetmap :
    model_env -> bool -> bool -> model -> offsetmap -> addr_bits ->
    Zarith_shim.z -> model **)

let api_m_paste_offsetmap =
  m_paste_offsetmap

(** val api_addr_to_ext : addr_bits -> addr_bits_ext **)

let api_addr_to_ext =
  addr_to_ext

(** val api_loc_to_ext : location -> location_ext **)

let api_loc_to_ext =
  loc_to_ext

(** val api_loc_is_valid_ext :
    model_env -> access_kind -> location_ext -> bool **)

let api_loc_is_valid_ext =
  loc_is_valid_ext

(** val api_loc_valid_part_ext :
    model_env -> access_kind -> bool -> location_ext -> location_ext **)

let api_loc_valid_part_ext =
  loc_valid_part_ext

(** val api_loc_cardinal_zero_or_one_ext :
    model_env -> location_ext -> bool **)

let api_loc_cardinal_zero_or_one_ext =
  loc_cardinal_zero_or_one_ext

(** val api_loc_valid_cardinal_zero_or_one_ext :
    model_env -> bool -> location_ext -> bool **)

let api_loc_valid_cardinal_zero_or_one_ext =
  loc_valid_cardinal_zero_or_one_ext

(** val api_loc_filter_base_ext :
    (base_id0 -> bool) -> location_ext -> location_ext **)

let api_loc_filter_base_ext =
  loc_filter_base_ext

(** val api_loc_overlaps_ext :
    bool -> location_ext -> location_ext -> bool **)

let api_loc_overlaps_ext =
  loc_overlaps_ext

(** val api_loc_enumerate_bits_ext : Zarith_shim.z -> location_ext -> zone **)

let api_loc_enumerate_bits_ext =
  loc_enumerate_bits_ext

(** val api_loc_enumerate_bits_under_ext :
    Zarith_shim.z -> model_env -> location_ext -> zone **)

let api_loc_enumerate_bits_under_ext =
  loc_enumerate_bits_under_ext

(** val api_loc_enumerate_valid_bits_ext :
    Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone **)

let api_loc_enumerate_valid_bits_ext =
  loc_enumerate_valid_bits_ext

(** val api_loc_enumerate_valid_bits_under_ext :
    Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone **)

let api_loc_enumerate_valid_bits_under_ext =
  loc_enumerate_valid_bits_under_ext

(** val api_lm_is_top : 'a1 lmap_state -> bool **)

let api_lm_is_top =
  lm_is_top

(** val api_lm_is_bottom : 'a1 lmap_state -> bool **)

let api_lm_is_bottom =
  lm_is_bottom

(** val api_lm_is_reachable : 'a1 lmap_state -> bool **)

let api_lm_is_reachable =
  lm_is_reachable

(** val api_lm_is_empty_map : ('a1 -> bool) -> 'a1 lmap_state -> bool **)

let api_lm_is_empty_map =
  lm_is_empty_map

(** val api_lm_join_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1
    lmap_state -> 'a1 lmap_state **)

let api_lm_join_top_bot =
  lm_join_top_bot

(** val api_lm_is_included_top_bot :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let api_lm_is_included_top_bot =
  lm_is_included_top_bot

(** val api_lm_narrow_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1 option) -> 'a1 lmap_state ->
    'a1 lmap_state -> 'a1 lmap_state **)

let api_lm_narrow_top_bot =
  lm_narrow_top_bot

(** val api_lm_widen_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lm_widen_top_bot =
  lm_widen_top_bot

(** val api_lm_merge_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lm_merge_top_bot =
  lm_merge_top_bot

(** val api_lm_find_base_or_default :
    ('a1 -> 'a2 option) -> 'a2 or_bottom -> 'a1 lmap_state -> 'a2 lm_lookup **)

let api_lm_find_base_or_default =
  lm_find_base_or_default

(** val api_lm_decide_join_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) ->
    ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option **)

let api_lm_decide_join_base =
  lm_decide_join_base

(** val api_lm_decide_is_included_base :
    'a1 default_contents -> ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2
    option -> bool **)

let api_lm_decide_is_included_base =
  lm_decide_is_included_base

(** val api_lm_decide_narrow_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2 option) -> ('a2 -> 'a2 -> bool)
    -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 lm_narrow_decision **)

let api_lm_decide_narrow_base =
  lm_decide_narrow_base

(** val api_lm_decide_widen_base :
    'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) ->
    ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option **)

let api_lm_decide_widen_base =
  lm_decide_widen_base

(** val api_lm_add_base_step :
    'a1 default_contents -> ('a2 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) ->
    'a2 -> 'a2 -> 'a2 lm_update_action **)

let api_lm_add_base_step =
  lm_add_base_step

(** val api_lm_remove_base_step :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lm_remove_base_step =
  lm_remove_base_step

(** val api_lm_filter_base_step :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lm_filter_base_step =
  lm_filter_base_step

(** val api_lm_find_step :
    ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a1 or_bottom) -> 'a2 or_bottom -> 'a1
    or_bottom -> 'a1 or_bottom **)

let api_lm_find_step =
  lm_find_step

(** val api_lm_copy_offsetmap_step :
    ('a1 -> 'a1 -> 'a1) -> ('a1 -> 'a1 or_bottom) -> 'a1 or_bottom -> 'a1
    or_bottom -> 'a1 or_bottom **)

let api_lm_copy_offsetmap_step =
  lm_copy_offsetmap_step

(** val api_lm_add_binding_step :
    bool -> bool -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1 or_bottom) ->
    'a1 or_bottom -> bool -> bool * 'a1 lm_update_action **)

let api_lm_add_binding_step =
  lm_add_binding_step

(** val api_lm_paste_offsetmap_step :
    bool -> bool -> Zarith_shim.z -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 ->
    'a1 or_bottom) -> 'a1 or_bottom -> bool -> bool * 'a1 lm_update_action **)

let api_lm_paste_offsetmap_step =
  lm_paste_offsetmap_step

(** val api_lm_finalize_binding : bool -> 'a1 -> 'a1 lmap_state **)

let api_lm_finalize_binding =
  lm_finalize_binding

(** val api_bo_add_binding_ival :
    'a1 lat_ops -> Zarith_shim.z -> bool -> base_validity -> ival_in_ext ->
    size_or_top -> 'a1 -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap or_bottom **)

let api_bo_add_binding_ival =
  bo_add_binding_ival

(** val api_bo_is_single_interval : 'a1 bit_offsetmap -> bool **)

let api_bo_is_single_interval =
  bo_is_single_interval

(** val api_bo_single_interval_value : 'a1 bit_offsetmap -> 'a1 option **)

let api_bo_single_interval_value =
  bo_single_interval_value

(** val api_bo_is_same_value :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 -> bool **)

let api_bo_is_same_value =
  bo_is_same_value

(** val api_lmb_join_base_step :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
    bit_offsetmap option -> 'a1 bit_offsetmap option **)

let api_lmb_join_base_step =
  lmb_join_base_step

(** val api_lmb_is_included_base_step :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
    bit_offsetmap option -> bool **)

let api_lmb_is_included_base_step =
  lmb_is_included_base_step

(** val api_lmb_add_binding_base_step :
    'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap option ->
    'a1 bit_offsetmap option **)

let api_lmb_add_binding_base_step =
  lmb_add_binding_base_step

(** val api_lmb_find_base_step :
    'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap option -> 'a1 option ->
    'a1 option **)

let api_lmb_find_base_step =
  lmb_find_base_step

(** val api_lmb_top_bot_is_bottom : 'a1 lmap_state -> bool **)

let api_lmb_top_bot_is_bottom =
  lmb_top_bot_is_bottom

(** val api_lmb_top_bot_is_empty : ('a1 -> bool) -> 'a1 lmap_state -> bool **)

let api_lmb_top_bot_is_empty =
  lmb_top_bot_is_empty

(** val api_lmb_top_bot_join :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lmb_top_bot_join =
  lmb_top_bot_join

(** val api_lmb_top_bot_is_included :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let api_lmb_top_bot_is_included =
  lmb_top_bot_is_included

(** val api_lmb_top_bot_add_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lmb_top_bot_add_base =
  lmb_top_bot_add_base

(** val api_lmb_top_bot_remove_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lmb_top_bot_remove_base =
  lmb_top_bot_remove_base

(** val api_lmb_top_bot_filter_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lmb_top_bot_filter_base =
  lmb_top_bot_filter_base

(** val api_lmb_top_bot_map :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let api_lmb_top_bot_map =
  lmb_top_bot_map

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
