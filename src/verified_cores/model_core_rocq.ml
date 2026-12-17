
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

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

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

(** val vou_bottom : v_or_uninit **)

let vou_bottom =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VBot }

(** val vou_uninitialized : v_or_uninit **)

let vou_uninitialized =
  { vou_flags = { v_init = false; v_esc = false }; vou_val = VBot }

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

type slice = { sl_lo : Zarith_shim.z; sl_hi : Zarith_shim.z;
               sl_rem : Zarith_shim.z; sl_modu : Zarith_shim.z;
               sl_val : v_or_uninit }

type offsetmap = slice list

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

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_filter :
    (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_filter f l =
  map fst (am_filter (fun k _ -> f k) (tag l))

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

(** val ii_mult8 : ival_in **)

let ii_mult8 =
  IRange (None, None, Zarith_shim.z_zero, (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val zfm :
    (Zarith_shim.z -> 'a1 -> int_intervals) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * int_intervals) list **)

let zfm g m =
  am_filter_map (fun k v -> itv_nonbot (g k v)) m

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

(** val bo_add_iset_valid :
    'a1 lat_ops -> bool -> base_validity -> int_intervals -> 'a1 -> 'a1
    bit_offsetmap -> 'a1 bit_offsetmap or_bottom **)

let bo_add_iset_valid ops exact val0 s v bo =
  match val0 with
  | VInvalid -> Bottom
  | VEmpty -> Value bo
  | VKnown (vlo, vhi) ->
    let restricted =
      if Zarith_shim.z_leb vlo vhi
      then itv_narrow s (IItvList ((vlo, vhi) :: []))
      else IItvBot
    in
    Value (bo_add_iset ops exact restricted v bo)
  | VUnknown (vlo, _, vhi) ->
    let restricted =
      if Zarith_shim.z_leb vlo vhi
      then itv_narrow s (IItvList ((vlo, vhi) :: []))
      else IItvBot
    in
    Value (bo_add_iset ops exact restricted v bo)
  | VVariable (weak, _, vhi) ->
    let exact' = (&&) exact (negb weak) in
    let restricted =
      if Zarith_shim.z_leb Zarith_shim.z_zero vhi
      then itv_narrow s (IItvList ((Zarith_shim.z_zero, vhi) :: []))
      else IItvBot
    in
    Value (bo_add_iset ops exact' restricted v bo)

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

(** val bo_canon :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option **)

let bo_canon ops bo =
  if bo_is_default ops bo then None else Some bo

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

let lm_is_empty_map m_is_empty = function
| LMMap m -> m_is_empty m
| _ -> false

(** val lm_join_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1
    lmap_state -> 'a1 lmap_state **)

let lm_join_top_bot m_equal m_join s1 s2 =
  match s1 with
  | LMBottom -> s2
  | LMTop -> (match s2 with
              | LMBottom -> s1
              | _ -> LMTop)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> if m_equal m1 m2 then LMMap m1 else LMMap (m_join m1 m2))

(** val lm_is_included_top_bot :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let lm_is_included_top_bot m_is_included s1 s2 =
  match s1 with
  | LMBottom -> true
  | LMTop -> (match s2 with
              | LMTop -> true
              | _ -> false)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> false
     | LMTop -> true
     | LMMap m2 -> m_is_included m1 m2)

(** val lm_narrow_top_bot :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1 option) -> 'a1 lmap_state ->
    'a1 lmap_state -> 'a1 lmap_state **)

let lm_narrow_top_bot m_equal m_narrow s1 s2 =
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
       else (match m_narrow m1 m2 with
             | Some m -> LMMap m
             | None -> LMBottom))

(** val lm_widen_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_widen_top_bot m_widen s1 s2 =
  match s1 with
  | LMBottom -> (match s2 with
                 | LMTop -> LMTop
                 | _ -> s2)
  | LMTop -> LMTop
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> LMMap (m_widen m1 m2))

(** val lm_merge_top_bot :
    ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state **)

let lm_merge_top_bot m_merge into t =
  match into with
  | LMBottom -> LMBottom
  | LMTop -> (match t with
              | LMBottom -> LMBottom
              | _ -> LMTop)
  | LMMap m1 -> (match t with
                 | LMMap m2 -> LMMap (m_merge m1 m2)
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

let lm_decide_is_included_base dc om_is_included default_om o1 o2 =
  match o1 with
  | Some x ->
    (match o2 with
     | Some y -> om_is_included x y
     | None ->
       (match dc with
        | DCTop _ -> true
        | _ -> om_is_included x default_om))
  | None ->
    (match o2 with
     | Some y ->
       (match dc with
        | DCBottom -> true
        | _ -> om_is_included default_om y)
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

let lm_copy_offsetmap_step om_join copy_slice base_om acc =
  match base_om with
  | Bottom -> acc
  | Value om -> lm_or_bottom_join om_join acc (copy_slice om)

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

let lmb_top_bot_join m_join s1 s2 =
  match s1 with
  | LMBottom -> (match s2 with
                 | LMTop -> LMTop
                 | _ -> s2)
  | LMTop -> LMTop
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> s1
     | LMTop -> LMTop
     | LMMap m2 -> LMMap (m_join m1 m2))

(** val lmb_top_bot_is_included :
    ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool **)

let lmb_top_bot_is_included m_is_included s1 s2 =
  match s1 with
  | LMBottom -> true
  | LMTop -> (match s2 with
              | LMTop -> true
              | _ -> false)
  | LMMap m1 ->
    (match s2 with
     | LMBottom -> false
     | LMTop -> true
     | LMMap m2 -> m_is_included m1 m2)

(** val lmb_top_bot_add_base :
    ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state **)

let lmb_top_bot_add_base m_add_base = function
| LMMap m -> LMMap (m_add_base m)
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

(** val api_offset_for_validity :
    bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in **)

let api_offset_for_validity =
  offset_for_validity

(** val api_bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap **)

let api_bo_create =
  bo_create

(** val api_bo_map :
    ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let api_bo_map =
  bo_map

(** val api_bo_find_itv :
    'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
    option **)

let api_bo_find_itv =
  bo_find_itv

(** val api_bo_find_iset :
    'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option **)

let api_bo_find_iset =
  bo_find_iset

(** val api_bo_add_iset :
    'a1 lat_ops -> bool -> base_validity -> int_intervals -> 'a1 -> 'a1
    bit_offsetmap -> 'a1 bit_offsetmap or_bottom **)

let api_bo_add_iset =
  bo_add_iset_valid

(** val api_bo_join :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap **)

let api_bo_join =
  bo_join

(** val api_bo_is_included :
    'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool **)

let api_bo_is_included =
  bo_is_included

(** val api_lmb_loc_exact : model_env -> location -> bool **)

let api_lmb_loc_exact =
  lmb_loc_exact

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
