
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

(** val round_up_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_mod x rem modu =
  Zarith_shim.z_add x (Zarith_shim.z_fmod (Zarith_shim.z_sub rem x) modu)

(** val round_down_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_mod x rem modu =
  Zarith_shim.z_sub x (Zarith_shim.z_fmod (Zarith_shim.z_sub x rem) modu)

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_top : int_intervals -> bool **)

let itv_is_top = function
| IItvTop -> true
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

let om_trim_by_validity_ext plevel iv size val0 = match val0 with
| VInvalid -> TrPlanInvalid
| VEmpty -> TrPlanExactSet []
| _ ->
  if Zarith_shim.z_eqb size Zarith_shim.z_zero
  then TrPlanExactSet []
  else (match trim_by_validity_ext iv size val0 with
        | TrInvalid -> TrPlanInvalid
        | TrSet l -> TrPlanExactSet l
        | TrInterval (lo, hi, modu) ->
          let number =
            Zarith_shim.z_add
              (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu)
              Zarith_shim.z_one
          in
          if (||) (Zarith_shim.z_leb number plevel)
               (Zarith_shim.z_eqb modu size)
          then TrPlanExactInterval (lo, hi, modu)
          else TrPlanImpreciseInterval (lo,
                 (Zarith_shim.z_sub (Zarith_shim.z_add hi size)
                   Zarith_shim.z_one),
                 size, modu,
                 (negb
                   (Zarith_shim.z_eqb (Zarith_shim.z_fmod modu size)
                     Zarith_shim.z_zero)))
        | TrOverlap (lo, hi) -> TrPlanOverlap (lo, hi))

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

let om_extract_and_stitch_step ops le conflate_bottom offset size abs_rem modu v stop min_pt acc =
  let interval_offset = Zarith_shim.z_sub min_pt offset in
  let start_in_v = Zarith_shim.z_fmod (Zarith_shim.z_sub min_pt abs_rem) modu
  in
  let modu_end =
    if Zarith_shim.z_eqb abs_rem Zarith_shim.z_zero
    then Zarith_shim.z_sub modu Zarith_shim.z_one
    else Zarith_shim.z_sub abs_rem Zarith_shim.z_one
  in
  let read_end = Zarith_shim.z_min (round_up_mod min_pt modu_end modu) stop in
  let stop_in_v = Zarith_shim.z_fmod (Zarith_shim.z_sub read_end abs_rem) modu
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

let rec om_extract_and_stitch_loop fuel ops le conflate_bottom offset size abs_rem modu v stop min_pt acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    if Zarith_shim.z_ltb stop min_pt
    then acc
    else let (read_end, acc') =
           om_extract_and_stitch_step ops le conflate_bottom offset size
             abs_rem modu v stop min_pt acc
         in
         om_extract_and_stitch_loop fuel' ops le conflate_bottom offset size
           abs_rem modu v stop (Zarith_shim.z_add read_end Zarith_shim.z_one)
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
            else let abs_rem =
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
                   offset size abs_rem modu v stop start acc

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
