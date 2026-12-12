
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
 end

module N =
 struct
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

(** val itv_bottom : int_intervals **)

let itv_bottom =
  IItvBot

(** val itv_top : int_intervals **)

let itv_top =
  IItvTop

(** val itv_is_top : int_intervals -> bool **)

let itv_is_top = function
| IItvTop -> true
| _ -> false

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val itv_list_mem :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> bool **)

let rec itv_list_mem p = function
| [] -> false
| p0 :: tl ->
  let (lo, hi) = p0 in
  if (&&) (Zarith_shim.z_leb lo p) (Zarith_shim.z_leb p hi)
  then true
  else if Zarith_shim.z_ltb p lo then false else itv_list_mem p tl

(** val itv_mem : Zarith_shim.z -> int_intervals -> bool **)

let itv_mem p = function
| IItvBot -> false
| IItvTop -> true
| IItvList l -> itv_list_mem p l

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

(** val itv_project_singleton :
    int_intervals -> (Zarith_shim.z * Zarith_shim.z) option **)

let itv_project_singleton = function
| IItvList l ->
  (match l with
   | [] -> None
   | p :: l0 -> (match l0 with
                 | [] -> Some p
                 | _ :: _ -> None))
| _ -> None

(** val itv_enum_limit : Zarith_shim.z **)

let itv_enum_limit =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val enum_strided :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec enum_strided cur step sz n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (cur,
    (Zarith_shim.z_sub (Zarith_shim.z_add cur sz) Zarith_shim.z_one)) :: [])
    (fun n' -> (cur,
    (Zarith_shim.z_sub (Zarith_shim.z_add cur sz) Zarith_shim.z_one)) :: 
    (enum_strided (Zarith_shim.z_add cur step) step sz n'))
    n0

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

(** val vou_singleton : Zarith_shim.z -> v_or_uninit **)

let vou_singleton z0 =
  { vou_flags = { v_init = true; v_esc = false }; vou_val =
    (mk_v_int (Some z0) (Some z0) Zarith_shim.z_zero Zarith_shim.z_one) }

(** val vou_of_ival : ival_in -> v_or_uninit **)

let vou_of_ival = function
| IBot -> vou_bottom
| IRange (lo, hi, rem, modu) ->
  { vou_flags = { v_init = true; v_esc = false }; vou_val =
    (mk_v_int lo hi rem modu) }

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

(** val vou_anisotropic_cast : Zarith_shim.z -> v_or_uninit -> v_or_uninit **)

let vou_anisotropic_cast size v =
  if vou_is_isotropic v
  then v
  else if Zarith_shim.z_leb size Zarith_shim.z_zero then vou_topify v else v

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

(** val vou_reduce_by_initializedness : bool -> v_or_uninit -> v_or_uninit **)

let vou_reduce_by_initializedness init v =
  if init
  then { vou_flags = { v_init = true; v_esc = v.vou_flags.v_esc }; vou_val =
         v.vou_val }
  else if v.vou_flags.v_init then vou_bottom else vou_uninitialized

(** val vou_reduce_by_danglingness : bool -> v_or_uninit -> v_or_uninit **)

let vou_reduce_by_danglingness esc v =
  if esc
  then if v.vou_flags.v_esc
       then { vou_flags = { v_init = true; v_esc = true }; vou_val = VBot }
       else vou_bottom
  else { vou_flags = { v_init = v.vou_flags.v_init; v_esc = false }; vou_val =
         v.vou_val }

(** val vou_remove_indeterminateness : v_or_uninit -> v_or_uninit **)

let vou_remove_indeterminateness v =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = v.vou_val }

(** val vou_flags_make : bool -> bool -> v_flags **)

let vou_flags_make initialized escaping =
  { v_init = initialized; v_esc = escaping }

(** val vou_flags_bottom : v_flags **)

let vou_flags_bottom =
  { v_init = true; v_esc = false }

(** val vou_flags_uninitialized : v_flags **)

let vou_flags_uninitialized =
  { v_init = false; v_esc = false }

(** val vou_flags_top : v_flags **)

let vou_flags_top =
  { v_init = false; v_esc = true }

(** val vou_flags_is_initialized : v_flags -> bool **)

let vou_flags_is_initialized f =
  f.v_init

(** val vou_flags_is_noesc : v_flags -> bool **)

let vou_flags_is_noesc f =
  negb f.v_esc

(** val vou_flags_is_indeterminate : v_flags -> bool **)

let vou_flags_is_indeterminate f =
  (||) (negb f.v_init) f.v_esc

(** val vou_flags_is_bottom : v_flags -> bool -> bool **)

let vou_flags_is_bottom f v_is_bot =
  (&&) ((&&) v_is_bot f.v_init) (negb f.v_esc)

(** val vou_flags_cardinal_zero_or_one : v_flags -> bool -> bool -> bool **)

let vou_flags_cardinal_zero_or_one f v_is_bot v_card01 =
  if (&&) f.v_init (negb f.v_esc)
  then v_card01
  else if (&&) (negb f.v_init) f.v_esc then false else v_is_bot

(** val vou_flags_is_included : v_flags -> v_flags -> bool **)

let vou_flags_is_included f1 f2 =
  (&&) (implb f2.v_init f1.v_init) (implb f1.v_esc f2.v_esc)

(** val vou_flags_join : v_flags -> v_flags -> v_flags **)

let vou_flags_join f1 f2 =
  { v_init = ((&&) f1.v_init f2.v_init); v_esc = ((||) f1.v_esc f2.v_esc) }

(** val vou_flags_narrow : v_flags -> v_flags -> v_flags **)

let vou_flags_narrow f1 f2 =
  { v_init = ((||) f1.v_init f2.v_init); v_esc = ((&&) f1.v_esc f2.v_esc) }

(** val vou_flags_link : v_flags -> v_flags -> v_flags **)

let vou_flags_link f1 f2 =
  { v_init = ((&&) f1.v_init f2.v_init); v_esc = ((||) f1.v_esc f2.v_esc) }

(** val vou_flags_meet : v_flags -> v_flags -> v_flags **)

let vou_flags_meet f1 f2 =
  { v_init = ((||) f1.v_init f2.v_init); v_esc = ((&&) f1.v_esc f2.v_esc) }

(** val vou_flags_widen : v_flags -> v_flags -> v_flags **)

let vou_flags_widen f1 f2 =
  { v_init = ((&&) f1.v_init f2.v_init); v_esc = ((||) f1.v_esc f2.v_esc) }

(** val vou_flags_reduce_by_initializedness : bool -> v_flags -> v_flags **)

let vou_flags_reduce_by_initializedness pos f =
  if pos
  then { v_init = true; v_esc = f.v_esc }
  else { v_init = f.v_init; v_esc = false }

(** val vou_flags_reduce_by_danglingness : bool -> v_flags -> v_flags **)

let vou_flags_reduce_by_danglingness pos f =
  if pos
  then { v_init = true; v_esc = f.v_esc }
  else { v_init = f.v_init; v_esc = false }

(** val vou_flags_remove_indeterminateness : v_flags -> v_flags **)

let vou_flags_remove_indeterminateness _ =
  { v_init = true; v_esc = false }

(** val vou_flags_extract_bits : v_flags -> v_flags **)

let vou_flags_extract_bits f =
  f

(** val vou_flags_shift_bits : v_flags -> v_flags **)

let vou_flags_shift_bits f =
  f

(** val vou_flags_merge_distinct_bits : v_flags -> v_flags -> v_flags **)

let vou_flags_merge_distinct_bits f1 f2 =
  { v_init = ((&&) f1.v_init f2.v_init); v_esc = ((||) f1.v_esc f2.v_esc) }

(** val vou_flags_anisotropic_cast : v_flags -> v_flags **)

let vou_flags_anisotropic_cast f =
  f

(** val vou_flags_unspecify_escaping_locals :
    bool -> bool -> v_flags -> v_flags * bool **)

let vou_flags_unspecify_escaping_locals exact removed f =
  if removed then ({ v_init = f.v_init; v_esc = true }, exact) else (f, false)

type ival_in_ext =
| IExtBot
| IExtSet of Zarith_shim.z list
| IExtItv of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

(** val ival_in_to_ext : ival_in -> ival_in_ext **)

let ival_in_to_ext = function
| IBot -> IExtBot
| IRange (lo, hi, rem, modu) -> IExtItv (lo, hi, rem, modu)

(** val itv_inject_itv : (Zarith_shim.z * Zarith_shim.z) -> int_intervals **)

let itv_inject_itv p =
  itv_inject_bounds (fst p) (snd p)

(** val itv_link : int_intervals -> int_intervals -> int_intervals **)

let itv_link =
  itv_join

(** val itv_meet : int_intervals -> int_intervals -> int_intervals **)

let itv_meet =
  itv_narrow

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

type tr_offset_plan =
| TrPlanInvalid
| TrPlanExactSet of Zarith_shim.z list
| TrPlanExactInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| TrPlanImpreciseInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * bool
| TrPlanOverlap of Zarith_shim.z * Zarith_shim.z

(** val om_trim_by_validity_ext :
    Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> base_validity ->
    tr_offset_plan **)

let om_trim_by_validity_ext plevel iv size val0 =
  match trim_by_validity_ext iv size val0 with
  | TrInvalid -> TrPlanInvalid
  | TrSet l -> TrPlanExactSet l
  | TrInterval (lo, hi, modu) ->
    let number =
      Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
        Zarith_shim.z_one
    in
    if (||) (Zarith_shim.z_leb number plevel) (Zarith_shim.z_eqb modu size)
    then TrPlanExactInterval (lo, hi, modu)
    else TrPlanImpreciseInterval (lo,
           (Zarith_shim.z_sub (Zarith_shim.z_add hi size) Zarith_shim.z_one),
           size, modu,
           (negb
             (Zarith_shim.z_eqb (Zarith_shim.z_fmod modu size)
               Zarith_shim.z_zero)))
  | TrOverlap (lo, hi) -> TrPlanOverlap (lo, hi)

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

(** val om_bounds : offsetmap -> (Zarith_shim.z * Zarith_shim.z) option **)

let om_bounds m = match m with
| [] -> None
| s :: _ -> Some (s.sl_lo, (om_last_hi m))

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

(** val om_is_single_interval : offsetmap -> bool **)

let om_is_single_interval = function
| [] -> false
| _ :: l -> (match l with
             | [] -> true
             | _ :: _ -> false)

(** val om_single_interval_value : offsetmap -> v_or_uninit option **)

let om_single_interval_value = function
| [] -> None
| s :: l -> (match l with
             | [] -> Some s.sl_val
             | _ :: _ -> None)

(** val om_is_same_value : offsetmap -> v_or_uninit -> bool **)

let om_is_same_value m v =
  forallb (fun s -> vou_eqb s.sl_val v) m

(** val om_cardinal_zero_or_one : offsetmap -> bool **)

let om_cardinal_zero_or_one m =
  forallb (fun s -> vou_cardinal_zero_or_one s.sl_val) m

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

(** val slice_narrow : slice -> slice -> slice or_bottom **)

let slice_narrow s1 s2 =
  if (&&) (vou_is_isotropic s1.sl_val) (vou_is_isotropic s2.sl_val)
  then let v = vou_narrow s1.sl_val s2.sl_val in
       if vou_is_bottom v
       then Bottom
       else Value { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
              Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val = v }
  else if (&&) (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu)
            (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2))
       then let v = vou_narrow s1.sl_val s2.sl_val in
            if vou_is_bottom v
            then Bottom
            else Value
                   (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem s1.sl_modu v)
       else if vou_is_isotropic s1.sl_val
            then let v = vou_narrow s1.sl_val s2.sl_val in
                 if vou_is_bottom v
                 then Bottom
                 else Value
                        (mk_norm_slice s1.sl_lo s1.sl_hi s2.sl_rem s2.sl_modu
                          v)
            else if vou_is_isotropic s2.sl_val
                 then let v = vou_narrow s1.sl_val s2.sl_val in
                      if vou_is_bottom v
                      then Bottom
                      else Value
                             (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                               s1.sl_modu v)
                 else let v_iso =
                        vou_narrow (vou_topify s1.sl_val)
                          (vou_topify s2.sl_val)
                      in
                      if vou_is_bottom v_iso
                      then Bottom
                      else Value
                             (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                               s1.sl_modu
                               (vou_narrow_flags s1.sl_val s2.sl_val))

(** val om_narrow : offsetmap -> offsetmap -> offsetmap or_bottom **)

let om_narrow m1 m2 =
  sweep2_ob slice_narrow m1 m2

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

(** val om_update_under :
    bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> v_or_uninit
    -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom **)

let om_update_under _ exact validity offsets size v plevel m =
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
     else Value m
   | TrOverlap (_, _) -> Value m)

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

type 'v v_ops = { vop_equal : ('v -> 'v -> bool);
                  vop_is_isotropic : ('v -> bool);
                  vop_cardinal_zero_or_one : ('v -> bool);
                  vop_is_included : ('v -> 'v -> bool);
                  vop_join : ('v -> 'v -> 'v); vop_topify : ('v -> 'v);
                  vop_anisotropic_cast : (Zarith_shim.z -> 'v -> 'v);
                  vop_extract_bits : (Zarith_shim.z -> Zarith_shim.z ->
                                     Zarith_shim.z -> 'v -> 'v);
                  vop_shift_bits : (Zarith_shim.z -> Zarith_shim.z -> 'v ->
                                   'v);
                  vop_merge_distinct_bits : (bool -> 'v -> 'v -> 'v);
                  vop_merge_neutral : 'v }

(** val om_extract_bits_bounds :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let om_extract_bits_bounds le start stop modu =
  if le
  then (start, stop)
  else ((Zarith_shim.z_sub (Zarith_shim.z_sub modu Zarith_shim.z_one) stop),
         (Zarith_shim.z_sub (Zarith_shim.z_sub modu Zarith_shim.z_one) start))

(** val om_merge_bits_offset :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let om_merge_bits_offset le offset length total_length =
  if le
  then offset
  else Zarith_shim.z_sub (Zarith_shim.z_sub total_length offset) length

(** val om_realign :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let om_realign offset new_offset rem modu =
  if Zarith_shim.z_leb modu Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_fmod
         (Zarith_shim.z_add (Zarith_shim.z_sub offset new_offset) rem) modu

(** val om_is_above :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let om_is_above min1 max1 min2 max2 =
  if (&&) (Zarith_shim.z_leb min1 Zarith_shim.z_zero)
       (Zarith_shim.z_leb Zarith_shim.z_zero max1)
  then true
  else if (&&) (Zarith_shim.z_leb min2 Zarith_shim.z_zero)
            (Zarith_shim.z_leb Zarith_shim.z_zero max2)
       then false
       else let sig1 =
              Zarith_shim.z_lxor (Zarith_shim.z_sub min1 Zarith_shim.z_one)
                max1
            in
            let sig2 =
              Zarith_shim.z_lxor (Zarith_shim.z_sub min2 Zarith_shim.z_one)
                max2
            in
            Zarith_shim.z_ltb sig2 sig1

(** val om_normalize_rem_modu :
    ('a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
    Zarith_shim.z * Zarith_shim.z **)

let om_normalize_rem_modu v_iso rem modu v =
  if v_iso v then (Zarith_shim.z_zero, Zarith_shim.z_one) else (rem, modu)

(** val om_copy_node_params :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z **)

let om_copy_node_params node_off node_max node_rem node_modu start size =
  let cmin = Zarith_shim.z_sub (Zarith_shim.z_max node_off start) start in
  let cmax =
    Zarith_shim.z_sub
      (Zarith_shim.z_min
        (Zarith_shim.z_sub (Zarith_shim.z_add start size) Zarith_shim.z_one)
        (Zarith_shim.z_add node_off node_max))
      start
  in
  let crem =
    if Zarith_shim.z_ltb node_off start
    then om_realign node_off start node_rem node_modu
    else node_rem
  in
  ((cmin, cmax), crem)

(** val om_subspan_params :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z **)

let om_subspan_params offset abs_max node_off node_max =
  let new_offset = Zarith_shim.z_max offset node_off in
  let write_max =
    Zarith_shim.z_min abs_max (Zarith_shim.z_add node_off node_max)
  in
  let new_node_size =
    Zarith_shim.z_add (Zarith_shim.z_sub write_max new_offset)
      Zarith_shim.z_one
  in
  ((new_offset, write_max), new_node_size)

(** val om_are_mergeable_nodes :
    ('a1 -> 'a1 -> bool) -> ('a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    'a1 -> bool **)

let om_are_mergeable_nodes v_equal v_card01 left_offset lrem lmodu lv right_offset rrem rmodu rv =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero lmodu) (v_equal lv rv))
        (Zarith_shim.z_eqb lmodu rmodu))
      (Zarith_shim.z_eqb (om_realign right_offset left_offset rrem rmodu)
        lrem))
    ((||) (Zarith_shim.z_eqb rrem Zarith_shim.z_zero) (v_card01 lv))

(** val om_is_included_node_step :
    ('a1 -> bool) -> ('a1 -> 'a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let om_is_included_node_step v_iso v_incl amin1 amax1 r1 m1 v1 amin2 amax2 r2 m2 v2 mabs_min mabs_max =
  if (||) (v_iso v1) (v_iso v2)
  then v_incl v1 v2
  else if (||) (Zarith_shim.z_leb m1 Zarith_shim.z_zero)
            (Zarith_shim.z_leb m2 Zarith_shim.z_zero)
       then false
       else let max_test =
              if Zarith_shim.z_ltb amax1 amax2
              then Zarith_shim.z_eqb
                     (Zarith_shim.z_fmod
                       (Zarith_shim.z_add mabs_max Zarith_shim.z_one) m1)
                     r1
              else true
            in
            let ok_min =
              (||) (Zarith_shim.z_eqb amin1 amin2)
                (Zarith_shim.z_eqb (Zarith_shim.z_fmod mabs_min m1) r1)
            in
            let ok_max = (||) (Zarith_shim.z_eqb amax1 amax2) max_test in
            if (&&)
                 ((&&)
                   ((&&) (Zarith_shim.z_eqb r1 r2) (Zarith_shim.z_eqb m1 m2))
                   ok_min)
                 ok_max
            then v_incl v1 v2
            else false

(** val om_extract_and_stitch_step :
    'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
    'a1 -> Zarith_shim.z * 'a1 **)

let om_extract_and_stitch_step ops le conflate_bottom offset size abs_rem0 modu v stop min_pt acc =
  let interval_offset = Zarith_shim.z_sub min_pt offset in
  let start_in_v = Zarith_shim.z_fmod (Zarith_shim.z_sub min_pt abs_rem0) modu
  in
  let modu_end =
    if Zarith_shim.z_eqb abs_rem0 Zarith_shim.z_zero
    then Zarith_shim.z_sub modu Zarith_shim.z_one
    else Zarith_shim.z_sub abs_rem0 Zarith_shim.z_one
  in
  let read_end = Zarith_shim.z_min (round_up_mod min_pt modu_end modu) stop in
  let stop_in_v =
    Zarith_shim.z_fmod (Zarith_shim.z_sub read_end abs_rem0) modu
  in
  let len =
    Zarith_shim.z_add (Zarith_shim.z_sub stop_in_v start_in_v)
      Zarith_shim.z_one
  in
  let (ext_start, ext_stop) =
    om_extract_bits_bounds le start_in_v stop_in_v modu
  in
  let read_bits = ops.vop_extract_bits ext_start ext_stop modu v in
  let shift_off = om_merge_bits_offset le interval_offset len size in
  let shifted = ops.vop_shift_bits shift_off len read_bits in
  let res = ops.vop_merge_distinct_bits conflate_bottom shifted acc in
  (read_end, res)

(** val om_extract_and_stitch_loop :
    int -> 'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
    'a1 -> 'a1 **)

let rec om_extract_and_stitch_loop fuel ops le conflate_bottom offset size abs_rem0 modu v stop min_pt acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    if Zarith_shim.z_ltb stop min_pt
    then acc
    else let (read_end, acc') =
           om_extract_and_stitch_step ops le conflate_bottom offset size
             abs_rem0 modu v stop min_pt acc
         in
         om_extract_and_stitch_loop fuel' ops le conflate_bottom offset size
           abs_rem0 modu v stop (Zarith_shim.z_add read_end Zarith_shim.z_one)
           acc')
    fuel

(** val om_extract_and_stitch :
    'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z ->
    'a1 -> 'a1 **)

let om_extract_and_stitch ops le conflate_bottom offset size curr_off rel_rem modu v node_max acc =
  let abs_max = Zarith_shim.z_add curr_off node_max in
  let max_bit =
    Zarith_shim.z_sub (Zarith_shim.z_add offset size) Zarith_shim.z_one
  in
  let start = Zarith_shim.z_max offset curr_off in
  let stop = Zarith_shim.z_min max_bit abs_max in
  if Zarith_shim.z_ltb stop start
  then acc
  else if ops.vop_is_isotropic v
       then let len =
              Zarith_shim.z_add (Zarith_shim.z_sub stop start)
                Zarith_shim.z_one
            in
            let interval_offset = Zarith_shim.z_sub start offset in
            let shift_off = om_merge_bits_offset le interval_offset len size
            in
            let shifted = ops.vop_shift_bits shift_off len v in
            ops.vop_merge_distinct_bits conflate_bottom shifted acc
       else if Zarith_shim.z_leb modu Zarith_shim.z_zero
            then ops.vop_topify acc
            else let abs_rem0 =
                   Zarith_shim.z_fmod (Zarith_shim.z_add curr_off rel_rem)
                     modu
                 in
                 let steps =
                   Z.to_nat
                     (Zarith_shim.z_add
                       (Zarith_shim.z_fdiv (Zarith_shim.z_sub stop start)
                         modu)
                       (Zarith_shim.z_2p Zarith_shim.z_one))
                 in
                 om_extract_and_stitch_loop steps ops le conflate_bottom
                   offset size abs_rem0 modu v stop start acc

(** val om_find_slice_fold_aux :
    'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    ((((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1)
    list -> 'a1 -> 'a1 **)

let rec om_find_slice_fold_aux ops le conflate_bottom offset size spans acc =
  match spans with
  | [] -> acc
  | p :: tl ->
    let (p0, v) = p in
    let (p1, modu) = p0 in
    let (p2, rel_rem) = p1 in
    let (curr_off, node_max) = p2 in
    let acc' =
      om_extract_and_stitch ops le conflate_bottom offset size curr_off
        rel_rem modu v node_max acc
    in
    om_find_slice_fold_aux ops le conflate_bottom offset size tl acc'

(** val om_find_slice_fold :
    'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    ((((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1)
    list -> 'a1 **)

let om_find_slice_fold ops le conflate_bottom offset size spans =
  om_find_slice_fold_aux ops le conflate_bottom offset size spans
    ops.vop_merge_neutral

type merge_mode =
| MergeGeneric
| MergeJoin
| MergeNarrowReinterpret

(** val om_merge_node_generic :
    'a1 v_ops -> bool -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> Zarith_shim.z
    -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z
    -> Zarith_shim.z -> 'a1 -> (Zarith_shim.z * Zarith_shim.z) * 'a1 **)

let om_merge_node_generic ops le merge_v abs_min abs_max rem1 modu1 v1 rem2 modu2 v2 =
  if (&&) (Zarith_shim.z_eqb rem1 rem2) (Zarith_shim.z_eqb modu1 modu2)
  then ((rem1, modu1), (ops.vop_anisotropic_cast modu1 (merge_v modu1 v1 v2)))
  else let size =
         Zarith_shim.z_add (Zarith_shim.z_sub abs_max abs_min)
           Zarith_shim.z_one
       in
       let v1_fit =
         (&&) (Zarith_shim.z_eqb modu1 size)
           (Zarith_shim.z_eqb rem1 Zarith_shim.z_zero)
       in
       let v2_fit =
         (&&) (Zarith_shim.z_eqb modu2 size)
           (Zarith_shim.z_eqb rem2 Zarith_shim.z_zero)
       in
       if (&&) ((||) (ops.vop_is_isotropic v1) v1_fit)
            ((||) (ops.vop_is_isotropic v2) v2_fit)
       then ((Zarith_shim.z_zero, size), (merge_v size v1 v2))
       else let v1' =
              om_extract_and_stitch ops le false abs_min size abs_min rem1
                modu1 v1 (Zarith_shim.z_sub abs_max abs_min)
                ops.vop_merge_neutral
            in
            let v2' =
              om_extract_and_stitch ops le false abs_min size abs_min rem2
                modu2 v2 (Zarith_shim.z_sub abs_max abs_min)
                ops.vop_merge_neutral
            in
            ((Zarith_shim.z_zero, size), (merge_v size v1' v2'))

(** val om_merge_node_decision :
    'a1 v_ops -> bool -> merge_mode -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
    (Zarith_shim.z * Zarith_shim.z) * 'a1 **)

let om_merge_node_decision ops le mode merge_v abs_min abs_max rem1 modu1 v1 rem2 modu2 v2 =
  match mode with
  | MergeGeneric ->
    om_merge_node_generic ops le merge_v abs_min abs_max rem1 modu1 v1 rem2
      modu2 v2
  | MergeJoin ->
    if ops.vop_is_isotropic v2
    then ((rem1, modu1),
           (ops.vop_anisotropic_cast modu1 (merge_v modu1 v1 v2)))
    else if ops.vop_is_isotropic v1
         then ((rem2, modu2),
                (ops.vop_anisotropic_cast modu2 (merge_v modu2 v1 v2)))
         else om_merge_node_generic ops le merge_v abs_min abs_max rem1 modu1
                v1 rem2 modu2 v2
  | MergeNarrowReinterpret ->
    let size =
      Zarith_shim.z_add (Zarith_shim.z_sub abs_max abs_min) Zarith_shim.z_one
    in
    let v1' =
      om_extract_and_stitch ops le false abs_min size abs_min rem1 modu1 v1
        (Zarith_shim.z_sub abs_max abs_min) ops.vop_merge_neutral
    in
    let v2' =
      om_extract_and_stitch ops le false abs_min size abs_min rem2 modu2 v2
        (Zarith_shim.z_sub abs_max abs_min) ops.vop_merge_neutral
    in
    ((Zarith_shim.z_zero, size), (merge_v size v1' v2'))

(** val om_widen_node_step :
    'a1 v_ops -> bool -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> Zarith_shim.z
    -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z
    -> Zarith_shim.z -> 'a1 -> (Zarith_shim.z * Zarith_shim.z) * 'a1 **)

let om_widen_node_step ops le v_widen abs_min abs_max rem1 modu1 v1 rem2 modu2 v2 =
  let widen_v = fun sz a b ->
    let b' = if ops.vop_is_included a b then b else ops.vop_join a b in
    v_widen sz a b'
  in
  om_merge_node_decision ops le MergeJoin widen_v abs_min abs_max rem1 modu1
    v1 rem2 modu2 v2

(** val om_weak_update_node_step :
    'a1 v_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> 'a1 ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1 **)

let om_weak_update_node_step ops once offset abs_max rem size v node_off node_max r_node m_node v_node =
  let (p, _) = om_subspan_params offset abs_max node_off node_max in
  let (new_offset, write_max) = p in
  let rem' = om_realign offset new_offset rem size in
  let r_node' = om_realign node_off new_offset r_node m_node in
  let joined_value = ops.vop_join v_node v in
  let same_block =
    (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero size)
      ((||)
        (Zarith_shim.z_leb
          (Zarith_shim.z_add (Zarith_shim.z_sub abs_max offset)
            Zarith_shim.z_one)
          size)
        ((&&)
          (Zarith_shim.z_eqb (Zarith_shim.z_fmod rem size) Zarith_shim.z_zero)
          (Zarith_shim.z_eqb
            (Zarith_shim.z_fdiv (Zarith_shim.z_sub new_offset offset) size)
            (Zarith_shim.z_fdiv (Zarith_shim.z_sub write_max offset) size))))
  in
  if (&&)
       ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero size)
         (Zarith_shim.z_eqb rem' r_node'))
       (Zarith_shim.z_eqb m_node size)
  then let p0 = (rem', size) in
       let (new_r, new_m) = p0 in
       ((((new_offset, write_max), new_r), new_m), joined_value)
  else if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero size)
            (ops.vop_is_isotropic v_node)
       then let p0 = (rem', size) in
            let new_v = ops.vop_anisotropic_cast size joined_value in
            let (new_r, new_m) = p0 in
            ((((new_offset, write_max), new_r), new_m), new_v)
       else if (&&) (ops.vop_is_isotropic v) ((||) once same_block)
            then let p0 = (r_node', m_node) in
                 let new_v = ops.vop_anisotropic_cast m_node joined_value in
                 let (new_r, new_m) = p0 in
                 ((((new_offset, write_max), new_r), new_m), new_v)
            else let p0 = (Zarith_shim.z_zero, Zarith_shim.z_one) in
                 let new_v = ops.vop_topify joined_value in
                 let (new_r, new_m) = p0 in
                 ((((new_offset, write_max), new_r), new_m), new_v)

(** val om_tr_offset_approximates :
    Zarith_shim.z -> tr_offset -> Zarith_shim.z -> bool **)

let om_tr_offset_approximates plevel tr size =
  match tr with
  | TrInterval (mn, mx, period) ->
    if Zarith_shim.z_leb period Zarith_shim.z_zero
    then true
    else let number =
           Zarith_shim.z_add
             (Zarith_shim.z_fdiv (Zarith_shim.z_sub mx mn) period)
             Zarith_shim.z_one
         in
         negb
           ((||) (Zarith_shim.z_leb number plevel)
             (Zarith_shim.z_eqb period size))
  | TrOverlap (_, _) -> true
  | _ -> false

(** val om_update_under_approx : base_validity -> tr_offset_plan -> bool **)

let om_update_under_approx val0 plan =
  (||) (is_weak_validity val0)
    (match plan with
     | TrPlanImpreciseInterval (_, _, _, _, _) -> true
     | TrPlanOverlap (_, _) -> true
     | _ -> false)

type copy_slice_plan =
| CopyBottom
| CopyEmpty
| CopyOffsets of tr_offset

(** val om_copy_slice_plan :
    base_validity -> ival_in_ext -> Zarith_shim.z -> copy_slice_plan **)

let om_copy_slice_plan validity offsets size =
  match validity with
  | VInvalid -> CopyBottom
  | _ ->
    (match offsets with
     | IExtBot -> CopyBottom
     | IExtSet l ->
       (match l with
        | [] -> CopyBottom
        | _ :: _ ->
          if Zarith_shim.z_eqb size Zarith_shim.z_zero
          then CopyEmpty
          else (match trim_by_validity_ext offsets size validity with
                | TrInvalid -> CopyBottom
                | x -> CopyOffsets x))
     | IExtItv (_, _, _, _) ->
       if Zarith_shim.z_eqb size Zarith_shim.z_zero
       then CopyEmpty
       else (match trim_by_validity_ext offsets size validity with
             | TrInvalid -> CopyBottom
             | x -> CopyOffsets x))

type paste_slice_plan =
| PasteBottom
| PasteNoop
| PasteFastSingleUpdate
| PasteExactOffsets of bool * Zarith_shim.z list
| PasteExactStride of bool * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| PasteApproxFind of bool

(** val ival_ext_size_ok : ival_in_ext -> Zarith_shim.z -> bool **)

let ival_ext_size_ok offsets size =
  match offsets with
  | IExtBot -> false
  | IExtSet l ->
    (match l with
     | [] -> false
     | _ :: l0 -> (match l0 with
                   | [] -> true
                   | _ :: _ -> false))
  | IExtItv (lo, hi, _, modu) ->
    (match lo with
     | Some a ->
       (match hi with
        | Some b -> (||) (Zarith_shim.z_eqb a b) (Zarith_shim.z_eqb size modu)
        | None -> Zarith_shim.z_eqb size modu)
     | None -> Zarith_shim.z_eqb size modu)

(** val om_paste_slice_plan :
    Zarith_shim.z -> base_validity -> bool -> bool -> Zarith_shim.z ->
    ival_in_ext -> paste_slice_plan **)

let om_paste_slice_plan plevel validity exact src_single_aligned size offsets =
  match validity with
  | VInvalid -> PasteBottom
  | _ ->
    (match offsets with
     | IExtBot -> PasteBottom
     | IExtSet l ->
       (match l with
        | [] -> PasteBottom
        | _ :: _ ->
          if Zarith_shim.z_ltb size Zarith_shim.z_zero
          then PasteBottom
          else if Zarith_shim.z_eqb size Zarith_shim.z_zero
               then PasteNoop
               else let exact_eff =
                      (&&) exact (negb (is_weak_validity validity))
                    in
                    (match trim_by_validity_ext offsets size validity with
                     | TrInvalid -> PasteBottom
                     | TrSet l0 ->
                       if (&&) src_single_aligned
                            (ival_ext_size_ok offsets size)
                       then PasteFastSingleUpdate
                       else PasteExactOffsets (exact_eff, l0)
                     | TrInterval (lo, hi, modu) ->
                       if (&&) src_single_aligned
                            (ival_ext_size_ok offsets size)
                       then PasteFastSingleUpdate
                       else let number =
                              Zarith_shim.z_add
                                (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo)
                                  modu)
                                Zarith_shim.z_one
                            in
                            if Zarith_shim.z_leb number plevel
                            then PasteExactStride (exact_eff, lo, hi, modu)
                            else PasteApproxFind
                                   (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                                     Zarith_shim.z_one))))))))
                     | TrOverlap (_, _) ->
                       if (&&) src_single_aligned
                            (ival_ext_size_ok offsets size)
                       then PasteFastSingleUpdate
                       else (match offsets with
                             | IExtItv (lo_opt, hi_opt, rem, modu) ->
                               (match validity_bounds validity with
                                | Some p ->
                                  let (vmin, vmax) = p in
                                  if Zarith_shim.z_leb modu Zarith_shim.z_zero
                                  then PasteBottom
                                  else let raw_lo =
                                         match lo_opt with
                                         | Some a -> Zarith_shim.z_max a vmin
                                         | None -> vmin
                                       in
                                       let raw_hi =
                                         match hi_opt with
                                         | Some b ->
                                           Zarith_shim.z_min b
                                             (Zarith_shim.z_add
                                               (Zarith_shim.z_sub vmax size)
                                               Zarith_shim.z_one)
                                         | None ->
                                           Zarith_shim.z_add
                                             (Zarith_shim.z_sub vmax size)
                                             Zarith_shim.z_one
                                       in
                                       let lo_o = round_up_mod raw_lo rem modu
                                       in
                                       let hi_o =
                                         round_down_mod raw_hi rem modu
                                       in
                                       if Zarith_shim.z_ltb hi_o lo_o
                                       then PasteBottom
                                       else if Zarith_shim.z_leb
                                                 (Zarith_shim.z_add
                                                   (Zarith_shim.z_fdiv
                                                     (Zarith_shim.z_sub hi_o
                                                       lo_o)
                                                     modu)
                                                   Zarith_shim.z_one)
                                                 plevel
                                            then PasteExactStride (exact_eff,
                                                   lo_o, hi_o, modu)
                                            else PasteApproxFind
                                                   (Zarith_shim.z_leb size
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     Zarith_shim.z_one))))))))
                                | None ->
                                  PasteApproxFind
                                    (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      Zarith_shim.z_one)))))))))
                             | _ ->
                               PasteApproxFind
                                 (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   Zarith_shim.z_one)))))))))))
     | IExtItv (_, _, _, _) ->
       if Zarith_shim.z_ltb size Zarith_shim.z_zero
       then PasteBottom
       else if Zarith_shim.z_eqb size Zarith_shim.z_zero
            then PasteNoop
            else let exact_eff = (&&) exact (negb (is_weak_validity validity))
                 in
                 (match trim_by_validity_ext offsets size validity with
                  | TrInvalid -> PasteBottom
                  | TrSet l ->
                    if (&&) src_single_aligned (ival_ext_size_ok offsets size)
                    then PasteFastSingleUpdate
                    else PasteExactOffsets (exact_eff, l)
                  | TrInterval (lo, hi, modu) ->
                    if (&&) src_single_aligned (ival_ext_size_ok offsets size)
                    then PasteFastSingleUpdate
                    else let number =
                           Zarith_shim.z_add
                             (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo)
                               modu)
                             Zarith_shim.z_one
                         in
                         if Zarith_shim.z_leb number plevel
                         then PasteExactStride (exact_eff, lo, hi, modu)
                         else PasteApproxFind
                                (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  Zarith_shim.z_one))))))))
                  | TrOverlap (_, _) ->
                    if (&&) src_single_aligned (ival_ext_size_ok offsets size)
                    then PasteFastSingleUpdate
                    else (match offsets with
                          | IExtItv (lo_opt, hi_opt, rem, modu) ->
                            (match validity_bounds validity with
                             | Some p ->
                               let (vmin, vmax) = p in
                               if Zarith_shim.z_leb modu Zarith_shim.z_zero
                               then PasteBottom
                               else let raw_lo =
                                      match lo_opt with
                                      | Some a -> Zarith_shim.z_max a vmin
                                      | None -> vmin
                                    in
                                    let raw_hi =
                                      match hi_opt with
                                      | Some b ->
                                        Zarith_shim.z_min b
                                          (Zarith_shim.z_add
                                            (Zarith_shim.z_sub vmax size)
                                            Zarith_shim.z_one)
                                      | None ->
                                        Zarith_shim.z_add
                                          (Zarith_shim.z_sub vmax size)
                                          Zarith_shim.z_one
                                    in
                                    let lo_o = round_up_mod raw_lo rem modu in
                                    let hi_o = round_down_mod raw_hi rem modu
                                    in
                                    if Zarith_shim.z_ltb hi_o lo_o
                                    then PasteBottom
                                    else if Zarith_shim.z_leb
                                              (Zarith_shim.z_add
                                                (Zarith_shim.z_fdiv
                                                  (Zarith_shim.z_sub hi_o
                                                    lo_o)
                                                  modu)
                                                Zarith_shim.z_one)
                                              plevel
                                         then PasteExactStride (exact_eff,
                                                lo_o, hi_o, modu)
                                         else PasteApproxFind
                                                (Zarith_shim.z_leb size
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  (Zarith_shim.z_2p
                                                  Zarith_shim.z_one))))))))
                             | None ->
                               PasteApproxFind
                                 (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   Zarith_shim.z_one)))))))))
                          | _ ->
                            PasteApproxFind
                              (Zarith_shim.z_leb size (Zarith_shim.z_2p
                                (Zarith_shim.z_2p (Zarith_shim.z_2p
                                (Zarith_shim.z_2p (Zarith_shim.z_2p
                                (Zarith_shim.z_2p (Zarith_shim.z_2p
                                Zarith_shim.z_one)))))))))))
