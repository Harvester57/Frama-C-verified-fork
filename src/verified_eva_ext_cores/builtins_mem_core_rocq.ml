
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

(** val base_null : base_id **)

let base_null =
  Zarith_shim.z_zero

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

(** val base_null0 : base_id0 **)

let base_null0 =
  base_null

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

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_add b l =
  map fst (am_add b () (tag l))

(** val bs_union : base_set0 -> base_set0 -> base_set0 **)

let bs_union s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val itv_nonbot : int_intervals -> int_intervals option **)

let itv_nonbot s =
  if itv_is_bottom s then None else Some s

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_top : zone **)

let z_top =
  ZTop (BSTop, Zarith_shim.z_zero)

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

(** val lo_join :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let lo_join l1 l2 =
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
       then IRange ((lo_join l1 l2), (hi_join h1 h2), r1, m1)
       else IRange ((lo_join l1 l2), (hi_join h1 h2), Zarith_shim.z_zero,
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

(** val loc_make : addr_bits -> size_or_top -> location **)

let loc_make a s =
  { loc_addr = a; loc_size = s }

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

(** val bits_of : size_or_top -> ival_in -> int_intervals **)

let bits_of sz iv =
  match sz with
  | SValue n -> itv_from_ival_size iv n
  | STop -> if ival_in_is_bottom iv then IItvBot else IItvTop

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

(** val m_is_reachable : model -> bool **)

let m_is_reachable = function
| MBottom -> false
| _ -> true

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

(** val m_add_base : base_id0 -> offsetmap -> model -> model **)

let m_add_base b om st = match st with
| MMap m -> MMap (am_add b om m)
| _ -> st

(** val m_filter_base : (base_id0 -> bool) -> model -> model **)

let m_filter_base f st = match st with
| MMap m -> MMap (am_filter (fun b _ -> f b) m)
| _ -> st

(** val m_remove_variables : base_id0 list -> model -> model **)

let m_remove_variables bs st =
  m_filter_base (fun b -> negb (existsb (Zarith_shim.z_eqb b) bs)) st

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

(** val ii_zero : ival_in **)

let ii_zero =
  ival_in_singleton Zarith_shim.z_zero

(** val ii_one : ival_in **)

let ii_one =
  ival_in_singleton Zarith_shim.z_one

(** val ii_zero_or_one : ival_in **)

let ii_zero_or_one =
  IRange ((Some Zarith_shim.z_zero), (Some Zarith_shim.z_one),
    Zarith_shim.z_zero, Zarith_shim.z_one)

(** val ii_nonneg : ival_in **)

let ii_nonneg =
  IRange ((Some Zarith_shim.z_zero), None, Zarith_shim.z_zero,
    Zarith_shim.z_one)

(** val ii_min : ival_in -> Zarith_shim.z option **)

let ii_min = function
| IBot -> None
| IRange (lo, _, _, _) -> lo

(** val ii_max : ival_in -> Zarith_shim.z option **)

let ii_max = function
| IBot -> None
| IRange (_, hi, _, _) -> hi

(** val ii_mk_range :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> ival_in **)

let ii_mk_range lo hi rem modu =
  if Zarith_shim.z_leb modu Zarith_shim.z_zero
  then IBot
  else let r = Zarith_shim.z_fmod rem modu in
       let lo' =
         match lo with
         | Some a -> Some (round_up_mod a r modu)
         | None -> None
       in
       let hi' =
         match hi with
         | Some b -> Some (round_down_mod b r modu)
         | None -> None
       in
       (match lo' with
        | Some a ->
          (match hi' with
           | Some b ->
             if Zarith_shim.z_ltb b a
             then IBot
             else IRange (lo', hi', r, modu)
           | None -> IRange (lo', hi', r, modu))
        | None -> IRange (lo', hi', r, modu))

(** val ii_contains_zero : ival_in -> bool **)

let ii_contains_zero = function
| IBot -> false
| IRange (lo, hi, rem, _) ->
  (&&)
    ((&&)
      (match lo with
       | Some a -> Zarith_shim.z_leb a Zarith_shim.z_zero
       | None -> true)
      (match hi with
       | Some b -> Zarith_shim.z_leb Zarith_shim.z_zero b
       | None -> true))
    (Zarith_shim.z_eqb rem Zarith_shim.z_zero)

(** val ii_eqb : ival_in -> ival_in -> bool **)

let ii_eqb a b =
  match a with
  | IBot -> (match b with
             | IBot -> true
             | IRange (_, _, _, _) -> false)
  | IRange (lo1, hi1, r1, m1) ->
    (match b with
     | IBot -> false
     | IRange (lo2, hi2, r2, m2) ->
       (&&)
         ((&&) ((&&) (opt_Z_eqb lo1 lo2) (opt_Z_eqb hi1 hi2))
           (Zarith_shim.z_eqb r1 r2))
         (Zarith_shim.z_eqb m1 m2))

(** val ii_add_singleton : Zarith_shim.z -> ival_in -> ival_in **)

let ii_add_singleton k = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  ii_mk_range (option_map (Zarith_shim.z_add k) lo)
    (option_map (Zarith_shim.z_add k) hi) (Zarith_shim.z_add r k) m

(** val opt_add0 :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_add0 o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_add a b)
     | None -> None)
  | None -> None

(** val opt_sub :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_sub o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_sub a b)
     | None -> None)
  | None -> None

(** val ii_add : ival_in -> ival_in -> ival_in **)

let ii_add a b =
  match a with
  | IBot -> IBot
  | IRange (lo1, hi1, r1, m1) ->
    (match b with
     | IBot -> IBot
     | IRange (lo2, hi2, r2, m2) ->
       let m = if Zarith_shim.z_eqb m1 m2 then m1 else Zarith_shim.z_one in
       let r =
         if Zarith_shim.z_eqb m1 m2
         then Zarith_shim.z_fmod (Zarith_shim.z_add r1 r2) m1
         else Zarith_shim.z_zero
       in
       ii_mk_range (opt_add0 lo1 lo2) (opt_add0 hi1 hi2) r m)

(** val ii_sub : ival_in -> ival_in -> ival_in **)

let ii_sub a b =
  match a with
  | IBot -> IBot
  | IRange (lo1, hi1, r1, m1) ->
    (match b with
     | IBot -> IBot
     | IRange (lo2, hi2, r2, m2) ->
       let m = if Zarith_shim.z_eqb m1 m2 then m1 else Zarith_shim.z_one in
       let r =
         if Zarith_shim.z_eqb m1 m2
         then Zarith_shim.z_fmod (Zarith_shim.z_sub r1 r2) m1
         else Zarith_shim.z_zero
       in
       ii_mk_range (opt_sub lo1 hi2) (opt_sub hi1 lo2) r m)

(** val ii_scale : Zarith_shim.z -> ival_in -> ival_in **)

let ii_scale k = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then ii_zero
  else if Zarith_shim.z_ltb Zarith_shim.z_zero k
       then IRange ((option_map (Zarith_shim.z_mul k) lo),
              (option_map (Zarith_shim.z_mul k) hi), (Zarith_shim.z_mul k r),
              (Zarith_shim.z_mul k m))
       else let k' = Zarith_shim.z_opp k in
            ii_mk_range (option_map (Zarith_shim.z_mul k) hi)
              (option_map (Zarith_shim.z_mul k) lo) (Zarith_shim.z_mul k r)
              (Zarith_shim.z_mul k' m)

(** val ii_scale_div_pos : Zarith_shim.z -> ival_in -> ival_in **)

let ii_scale_div_pos k iv =
  if Zarith_shim.z_leb k Zarith_shim.z_zero
  then IBot
  else (match iv with
        | IBot -> IBot
        | IRange (lo, hi, _, _) ->
          ii_mk_range (option_map (fun a -> Zarith_shim.z_fdiv a k) lo)
            (option_map (fun b -> Zarith_shim.z_fdiv b k) hi)
            Zarith_shim.z_zero Zarith_shim.z_one)

(** val ii_mul_nonneg : ival_in -> ival_in -> ival_in **)

let ii_mul_nonneg a b =
  match a with
  | IBot -> IBot
  | IRange (lo1, hi1, _, _) ->
    (match b with
     | IBot -> IBot
     | IRange (lo2, hi2, _, _) ->
       let lo =
         match lo1 with
         | Some x ->
           (match lo2 with
            | Some y ->
              Some
                (Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero x)
                  (Zarith_shim.z_max Zarith_shim.z_zero y))
            | None -> Some Zarith_shim.z_zero)
         | None -> Some Zarith_shim.z_zero
       in
       let hi =
         match hi1 with
         | Some x ->
           (match hi2 with
            | Some y ->
              Some
                (Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero x)
                  (Zarith_shim.z_max Zarith_shim.z_zero y))
            | None ->
              if Zarith_shim.z_eqb x Zarith_shim.z_zero
              then Some Zarith_shim.z_zero
              else None)
         | None ->
           (match hi2 with
            | Some y ->
              if Zarith_shim.z_eqb y Zarith_shim.z_zero
              then Some Zarith_shim.z_zero
              else None
            | None -> None)
       in
       ii_mk_range lo hi Zarith_shim.z_zero Zarith_shim.z_one)

(** val ii_backward_le : ival_in -> Zarith_shim.z -> ival_in **)

let ii_backward_le iv bound =
  match iv with
  | IBot -> IBot
  | IRange (lo, hi, r, m) ->
    let hi' =
      match hi with
      | Some b -> Some (Zarith_shim.z_min b bound)
      | None -> Some bound
    in
    ii_mk_range lo hi' r m

(** val ii_backward_ge : ival_in -> Zarith_shim.z -> ival_in **)

let ii_backward_ge iv bound =
  match iv with
  | IBot -> IBot
  | IRange (lo, hi, r, m) ->
    let lo' =
      match lo with
      | Some a -> Some (Zarith_shim.z_max a bound)
      | None -> Some bound
    in
    ii_mk_range lo' hi r m

(** val ii_backward_gt : ival_in -> Zarith_shim.z -> ival_in **)

let ii_backward_gt iv bound =
  ii_backward_ge iv (Zarith_shim.z_add bound Zarith_shim.z_one)

(** val ii_intersects : ival_in -> ival_in -> bool **)

let ii_intersects a b =
  negb (ival_in_is_bottom (ii_narrow a b))

(** val opt_le_lo : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_le_lo o1 o2 =
  match o1 with
  | Some a1 ->
    (match o2 with
     | Some a2 -> Zarith_shim.z_leb a2 a1
     | None -> true)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val opt_le_hi : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_le_hi o1 o2 =
  match o1 with
  | Some b1 ->
    (match o2 with
     | Some b2 -> Zarith_shim.z_leb b1 b2
     | None -> true)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val ii_is_included : ival_in -> ival_in -> bool **)

let ii_is_included a b =
  match a with
  | IBot -> true
  | IRange (lo1, hi1, r1, m1) ->
    (match b with
     | IBot -> false
     | IRange (lo2, hi2, r2, m2) ->
       (&&)
         ((&&) ((&&) (opt_le_lo lo1 lo2) (opt_le_hi hi1 hi2))
           (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero))
         (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2))

(** val c_wrap_int :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let c_wrap_int size signed x =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else let m = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size in
       if signed
       then let half =
              Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                (Zarith_shim.z_sub size Zarith_shim.z_one)
            in
            Zarith_shim.z_sub
              (Zarith_shim.z_fmod (Zarith_shim.z_add x half) m) half
       else Zarith_shim.z_fmod x m

(** val ii_cast_int : Zarith_shim.z -> bool -> ival_in -> ival_in **)

let ii_cast_int size signed iv =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then IBot
  else (match iv with
        | IBot -> IBot
        | IRange (lo, hi, _, _) ->
          let mn =
            if signed
            then Zarith_shim.z_opp
                   (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                     (Zarith_shim.z_sub size Zarith_shim.z_one))
            else Zarith_shim.z_zero
          in
          let mx =
            if signed
            then Zarith_shim.z_sub
                   (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                     (Zarith_shim.z_sub size Zarith_shim.z_one))
                   Zarith_shim.z_one
            else Zarith_shim.z_sub
                   (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                     size)
                   Zarith_shim.z_one
          in
          (match lo with
           | Some a ->
             (match hi with
              | Some b ->
                if Zarith_shim.z_eqb a b
                then ival_in_singleton (c_wrap_int size signed a)
                else if (&&) (Zarith_shim.z_leb mn a) (Zarith_shim.z_leb b mx)
                     then iv
                     else ii_mk_range (Some mn) (Some mx) Zarith_shim.z_zero
                            Zarith_shim.z_one
              | None ->
                ii_mk_range (Some mn) (Some mx) Zarith_shim.z_zero
                  Zarith_shim.z_one)
           | None ->
             ii_mk_range (Some mn) (Some mx) Zarith_shim.z_zero
               Zarith_shim.z_one))

(** val ab_is_imprecise : addr_bits -> bool **)

let ab_is_imprecise = function
| ABTop (_, _) -> true
| ABMap _ -> false

(** val ab_inject_ival : ival_in -> addr_bits **)

let ab_inject_ival iv =
  ab_inject base_null0 iv

(** val ab_project_ival : addr_bits -> ival_in option **)

let ab_project_ival = function
| ABTop (_, _) -> None
| ABMap m ->
  (match m with
   | [] -> Some IBot
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] -> if Zarith_shim.z_eqb b base_null0 then Some iv else None
      | _ :: _ -> None))

(** val ab_singleton_zero : addr_bits **)

let ab_singleton_zero =
  ab_inject_ival ii_zero

(** val ab_singleton_one : addr_bits **)

let ab_singleton_one =
  ab_inject_ival ii_one

(** val ab_zero_or_one : addr_bits **)

let ab_zero_or_one =
  ab_inject_ival ii_zero_or_one

(** val ab_top_int : addr_bits **)

let ab_top_int =
  ab_inject_ival ii_top

(** val ab_shift : ival_in -> addr_bits -> addr_bits **)

let ab_shift delta a =
  match delta with
  | IBot -> ab_bottom
  | IRange (_, _, _, _) -> ab_map_ival (fun iv -> ii_add iv delta) a

(** val ab_add_null_zero : addr_bits -> addr_bits **)

let ab_add_null_zero a =
  ab_add base_null0 ii_zero a

type mem_builtin_res = { mbr_ret : addr_bytes option; mbr_state : model;
                         mbr_sure_zone : zone; mbr_over_zone : zone }

type str_search_kind = { sk_search : ival_in; sk_stop_at_0 : bool;
                         sk_char_bits : Zarith_shim.z; sk_signed : bool;
                         sk_limit : ival_in option }

type str_search_res = { sr_null : bool; sr_offset : ival_in;
                        sr_length : ival_in; sr_alarm : bool }

type str_builtin_res = { sbr_val : addr_bytes; sbr_alarm : bool }

type alloc_region =
| AR_Malloc
| AR_VLA
| AR_Alloca

(** val alloc_region_eqb : alloc_region -> alloc_region -> bool **)

let alloc_region_eqb r1 r2 =
  match r1 with
  | AR_Malloc -> (match r2 with
                  | AR_Malloc -> true
                  | _ -> false)
  | AR_VLA -> (match r2 with
               | AR_VLA -> true
               | _ -> false)
  | AR_Alloca -> (match r2 with
                  | AR_Alloca -> true
                  | _ -> false)

(** val is_auto_region : alloc_region -> bool **)

let is_auto_region = function
| AR_Malloc -> false
| _ -> true

type alloc_mode =
| AM_Fresh
| AM_FreshWeak
| AM_ByStack
| AM_Imprecise

type alloc_meta = { am_region : alloc_region; am_weak : bool;
                    am_min_alloc : Zarith_shim.z;
                    am_max_alloc : Zarith_shim.z; am_stack_id : Zarith_shim.z }

(** val alloc_meta_to_base_info : alloc_meta -> base_info **)

let alloc_meta_to_base_info m =
  { bi_kind = BKAllocated; bi_validity = (VVariable (m.am_weak,
    m.am_min_alloc, m.am_max_alloc)); bi_read_only = false }

type heap_env = { he_base : model_env; he_dyn : (base_id0 * alloc_meta) list;
                  he_next_base : base_id0;
                  he_weakest_malloc : base_id0 option;
                  he_weakest_vla : base_id0 option;
                  he_weakest_alloca : base_id0 option;
                  he_max_byte_size : Zarith_shim.z; he_mlevel : Zarith_shim.z;
                  he_alloc_returns_null : bool;
                  he_alignof : (base_id0 -> Zarith_shim.z) }

(** val heap_model_env : heap_env -> model_env **)

let heap_model_env he b =
  match am_find b he.he_dyn with
  | Some m -> alloc_meta_to_base_info m
  | None -> he.he_base b

type alloc_state = { as_heap : heap_env; as_model : model }

type alloc_outcome = { ao_ret : addr_bytes option; ao_state : alloc_state }

type alloc_builtin_res = { abr_outcomes : alloc_outcome list; abr_alarm : bool }

type freeable_truth =
| FT_True
| FT_False
| FT_Unknown

(** val reduce_to_valid_loc :
    model_env -> addr_bits -> ival_in -> access_kind -> addr_bits **)

let reduce_to_valid_loc env dst size ak =
  let min_size =
    match ii_min size with
    | Some m -> Zarith_shim.z_max Zarith_shim.z_zero m
    | None -> Zarith_shim.z_zero
  in
  let dst_loc = loc_make dst (SValue min_size) in
  (loc_valid_part env ak false dst_loc).loc_addr

(** val min_max_size :
    Zarith_shim.z -> ival_in -> Zarith_shim.z * Zarith_shim.z **)

let min_max_size max_bit_size = function
| IBot -> (Zarith_shim.z_zero, Zarith_shim.z_zero)
| IRange (lo, hi, _, _) ->
  let mn =
    match lo with
    | Some a -> Zarith_shim.z_max Zarith_shim.z_zero a
    | None -> Zarith_shim.z_zero
  in
  let mx =
    match hi with
    | Some b -> Zarith_shim.z_max mn b
    | None -> Zarith_shim.z_max mn max_bit_size
  in
  (mn, mx)

(** val char_location :
    addr_bits -> Zarith_shim.z -> Zarith_shim.z -> location **)

let char_location loc min_size max_size =
  let shift =
    ii_mk_range (Some min_size) (Some
      (Zarith_shim.z_sub max_size (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))
      Zarith_shim.z_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))
  in
  loc_make (ab_shift shift loc) (SValue (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val compute_memcpy :
    model_env -> bool -> Zarith_shim.z -> addr_bits -> addr_bits -> ival_in ->
    model -> (model * zone) * zone **)

let compute_memcpy env le max_bit_size src dst size_bits st =
  let (size_min, size_max) = min_max_size max_bit_size size_bits in
  let (p, over1) =
    if Zarith_shim.z_ltb Zarith_shim.z_zero size_min
    then (match m_copy_offsetmap env le st src size_min with
          | Bottom -> ((m_bottom, z_bottom), z_bottom)
          | Value om ->
            let st' = m_paste_offsetmap env le true st om dst size_min in
            if m_is_reachable st'
            then let dst_loc = loc_make dst (SValue size_min) in
                 let dst_zone = loc_enumerate_valid_bits env AKWrite dst_loc
                 in
                 let exact = ab_cardinal_zero_or_one env dst in
                 let sure = if exact then dst_zone else z_bottom in
                 ((st', sure), dst_zone)
            else ((st', z_bottom), z_bottom))
    else ((st, z_bottom), z_bottom)
  in
  let (st1, sure1) = p in
  if (||) (negb (m_is_reachable st1)) (Zarith_shim.z_leb size_max size_min)
  then ((st1, sure1), over1)
  else let src_tail = char_location src size_min size_max in
       let dst_tail = char_location dst size_min size_max in
       let over2 =
         z_join over1 (loc_enumerate_valid_bits env AKWrite dst_tail)
       in
       let v = m_find_indeterminate env le false st src_tail in
       let st_tail = m_add_indeterminate_binding env le false st1 dst_tail v
       in
       let st2 = if m_is_reachable st_tail then st_tail else st1 in
       ((st2, sure1), over2)

(** val builtin_memcpy :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let builtin_memcpy env le max_bit_size st dst_cval src_cval size_cval =
  let size_bytes =
    match ab_project_ival size_cval with
    | Some iv -> iv
    | None -> ii_top
  in
  let size_bits =
    ii_scale (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) size_bytes
  in
  let src_raw = ab_of_bytes src_cval in
  let dst_raw = ab_of_bytes dst_cval in
  let src = reduce_to_valid_loc env src_raw size_bits AKRead in
  let dst = reduce_to_valid_loc env dst_raw size_bits AKWrite in
  let (p, over) = compute_memcpy env le max_bit_size src dst size_bits st in
  let (st', sure) = p in
  let ret = if m_is_reachable st' then Some dst_cval else None in
  { mbr_ret = ret; mbr_state = st'; mbr_sure_zone = sure; mbr_over_zone =
  over }

(** val builtin_memmove :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let builtin_memmove =
  builtin_memcpy

(** val memset_byte_val : addr_bytes -> v_or_uninit **)

let memset_byte_val c_val =
  match ab_project_ival c_val with
  | Some iv ->
    vou_of_ival
      (ii_cast_int (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) false iv)
  | None -> vou_make_initialized vou_top

(** val compute_memset :
    model_env -> bool -> Zarith_shim.z -> addr_bits -> v_or_uninit -> ival_in
    -> model -> (model * zone) * zone **)

let compute_memset env le max_bit_size dst byte_v size_bits st =
  let (size_min, size_max) = min_max_size max_bit_size size_bits in
  let exact = ab_cardinal_zero_or_one env dst in
  let byte_init = vou_make_initialized byte_v in
  let (st1, min_zone) =
    if Zarith_shim.z_ltb Zarith_shim.z_zero size_min
    then let from =
           om_create size_min byte_init (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one)))
         in
         let st' = m_paste_offsetmap env le exact st from dst size_min in
         let loc = loc_make dst (SValue size_min) in
         let z0 = loc_enumerate_valid_bits env AKWrite loc in (st', z0)
    else (st, z_bottom)
  in
  let (st2, extra_zone) =
    if (&&) (m_is_reachable st1) (Zarith_shim.z_ltb size_min size_max)
    then let tail_loc = char_location dst size_min size_max in
         let st_tail = m_add_binding env le false st1 tail_loc byte_init in
         let st' = if m_is_reachable st_tail then st_tail else st1 in
         let z0 = loc_enumerate_valid_bits env AKWrite tail_loc in (st', z0)
    else (st1, z_bottom)
  in
  let over_zone = z_join min_zone extra_zone in
  if exact
  then ((st2, (if m_is_reachable st2 then min_zone else z_bottom)), over_zone)
  else if m_is_reachable st2
       then (match dst with
             | ABTop (_, _) -> ((st2, z_bottom), over_zone)
             | ABMap m ->
               (match m with
                | [] -> ((st2, z_bottom), over_zone)
                | p :: l ->
                  let (b, i) = p in
                  (match i with
                   | IBot -> ((st2, z_bottom), over_zone)
                   | IRange (lo, hi, _, modu) ->
                     (match lo with
                      | Some minb ->
                        (match hi with
                         | Some maxb ->
                           (match l with
                            | [] ->
                              if (&&) (negb (bi_is_weak (env b)))
                                   (Zarith_shim.z_eqb
                                     (Zarith_shim.z_fmod modu
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p Zarith_shim.z_one))))
                                     Zarith_shim.z_zero)
                              then let sure =
                                     Zarith_shim.z_sub
                                       (Zarith_shim.z_add minb size_min) maxb
                                   in
                                   if Zarith_shim.z_ltb Zarith_shim.z_zero
                                        sure
                                   then let dst_sure =
                                          ab_inject b (ival_in_singleton maxb)
                                        in
                                        let from_sure =
                                          om_create sure byte_init
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            Zarith_shim.z_one)))
                                        in
                                        let st3 =
                                          m_paste_offsetmap env le true st2
                                            from_sure dst_sure sure
                                        in
                                        let sure_loc =
                                          loc_make dst_sure (SValue sure)
                                        in
                                        let sure_zone =
                                          loc_enumerate_valid_bits env AKWrite
                                            sure_loc
                                        in
                                        if m_is_reachable st3
                                        then ((st3, sure_zone), over_zone)
                                        else ((st2, z_bottom), over_zone)
                                   else ((st2, z_bottom), over_zone)
                              else ((st2, z_bottom), over_zone)
                            | _ :: _ -> ((st2, z_bottom), over_zone))
                         | None -> ((st2, z_bottom), over_zone))
                      | None -> ((st2, z_bottom), over_zone)))))
       else ((st2, z_bottom), over_zone)

(** val builtin_memset :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let builtin_memset env le max_bit_size st dst_cval c_cval size_cval =
  let size_bytes =
    match ab_project_ival size_cval with
    | Some iv -> iv
    | None -> ii_top
  in
  let size_bits =
    ii_scale (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) size_bytes
  in
  let dst_raw = ab_of_bytes dst_cval in
  let dst = reduce_to_valid_loc env dst_raw size_bits AKWrite in
  let byte_v = memset_byte_val c_cval in
  let (p, over) = compute_memset env le max_bit_size dst byte_v size_bits st
  in
  let (st', sure) = p in
  let ret = if m_is_reachable st' then Some dst_cval else None in
  { mbr_ret = ret; mbr_state = st'; mbr_sure_zone = sure; mbr_over_zone =
  over }

(** val check_align_steps :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rec check_align_steps fuel al cur modu =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun f ->
    (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod al cur) Zarith_shim.z_zero)
      (check_align_steps f al (Zarith_shim.z_add cur modu) modu))
    fuel

(** val builtin_is_base_aligned :
    (base_id0 -> Zarith_shim.z) -> addr_bytes -> addr_bytes -> addr_bytes **)

let builtin_is_base_aligned alignof ptr align_val =
  match ab_project_ival align_val with
  | Some i ->
    (match i with
     | IBot -> ab_zero_or_one
     | IRange (lo0, hi0, _, modu) ->
       (match lo0 with
        | Some lo ->
          (match hi0 with
           | Some hi ->
             (match ptr with
              | ABTop (_, _) -> ab_zero_or_one
              | ABMap m ->
                if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                     (Zarith_shim.z_ltb Zarith_shim.z_zero modu)
                then let n_steps =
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
                     then if forallb (fun kv ->
                               check_align_steps (Z.to_nat n_steps)
                                 (alignof (fst kv)) lo modu)
                               m
                          then ab_singleton_one
                          else ab_zero_or_one
                     else ab_zero_or_one
                else ab_zero_or_one)
           | None -> ab_zero_or_one)
        | None -> ab_zero_or_one))
  | None -> ab_zero_or_one

(** val builtin_offset : addr_bytes -> addr_bytes **)

let builtin_offset = function
| ABTop (_, _) -> ab_top_int
| ABMap m ->
  ab_inject_ival (fold_left (fun acc kv -> ii_hull acc (snd kv)) m IBot)

(** val split_aux : int -> Zarith_shim.z -> addr_bytes list **)

let rec split_aux fuel cur =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun f ->
    (ab_inject_ival (ival_in_singleton cur)) :: (split_aux f
                                                  (Zarith_shim.z_add cur
                                                    Zarith_shim.z_one)))
    fuel

(** val builtin_interval_split :
    addr_bytes -> addr_bytes -> Zarith_shim.z -> addr_bytes list option **)

let builtin_interval_split lo_v hi_v max_split =
  match ab_project_ival lo_v with
  | Some iv_lo ->
    (match ab_project_ival hi_v with
     | Some iv_hi ->
       (match ival_in_project_singleton iv_lo with
        | Some lo ->
          (match ival_in_project_singleton iv_hi with
           | Some hi ->
             if Zarith_shim.z_ltb hi lo
             then Some []
             else let cnt =
                    Zarith_shim.z_add (Zarith_shim.z_sub hi lo)
                      Zarith_shim.z_one
                  in
                  if Zarith_shim.z_leb cnt max_split
                  then Some (split_aux (Z.to_nat cnt) lo)
                  else None
           | None -> None)
        | None -> None)
     | None -> None)
  | None -> None

(** val builtin_ungarble : addr_bytes -> addr_bytes **)

let builtin_ungarble x =
  if ab_is_imprecise x then ab_top_int else x

(** val sr_empty : str_search_res **)

let sr_empty =
  { sr_null = false; sr_offset = IBot; sr_length = IBot; sr_alarm = false }

(** val sr_join : str_search_res -> str_search_res -> str_search_res **)

let sr_join a b =
  { sr_null = ((||) a.sr_null b.sr_null); sr_offset =
    (ii_hull a.sr_offset b.sr_offset); sr_length =
    (ii_hull a.sr_length b.sr_length); sr_alarm =
    ((||) a.sr_alarm b.sr_alarm) }

type str_search_acc = { sa_read : str_search_res; sa_from : ival_in;
                        sa_stop : bool }

(** val pos_min_int : ival_in -> Zarith_shim.z **)

let pos_min_int iv =
  match ii_min iv with
  | Some i -> Zarith_shim.z_max Zarith_shim.z_zero i
  | None -> Zarith_shim.z_zero

(** val v_scalar_to_ival : v_scalar -> ival_in **)

let v_scalar_to_ival = function
| VBot -> IBot
| VZero -> ii_zero
| VInt (lo, hi, r, m) -> IRange (lo, hi, r, m)
| VTop -> ii_top

(** val str_break : ival_in -> ival_in -> str_search_res -> str_search_acc **)

let str_break offset from read =
  match ii_max offset with
  | Some max_off ->
    let from' = ii_backward_gt from max_off in
    { sa_read = read; sa_from = from'; sa_stop = (ival_in_is_bottom from') }
  | None -> { sa_read = read; sa_from = IBot; sa_stop = true }

(** val read_exact_char : ival_in -> ival_in -> ival_in * ival_in **)

let read_exact_char offset from =
  match offset with
  | IBot -> (IBot, IBot)
  | IRange (lo_off, _, rem, modu) ->
    let offset' =
      if Zarith_shim.z_leb modu Zarith_shim.z_zero
      then IBot
      else (match ii_max from with
            | Some max_from ->
              let target = Zarith_shim.z_max max_from (pos_min_int offset) in
              let first_ge =
                round_up_mod target (Zarith_shim.z_fmod rem modu) modu
              in
              ii_backward_le offset first_ge
            | None -> offset)
    in
    let len0 = ii_sub offset' from in
    (match ival_in_project_singleton offset' with
     | Some _ -> (offset', len0)
     | None ->
       (match lo_off with
        | Some a ->
          (match ii_min from with
           | Some min_from ->
             let start_len = Zarith_shim.z_sub a min_from in
             let max_len =
               Zarith_shim.z_max start_len
                 (Zarith_shim.z_sub modu Zarith_shim.z_one)
             in
             (offset', (ii_backward_le len0 max_len))
           | None -> (offset', len0))
        | None -> (offset', len0)))

(** val check_limit :
    str_search_kind -> ival_in -> ival_in -> str_search_res -> str_search_res **)

let check_limit kind offset from r =
  match kind.sk_limit with
  | Some lim ->
    let off1 = ii_add_singleton kind.sk_char_bits offset in
    let len1 = ii_sub off1 from in
    let lim_reached =
      match ii_max len1 with
      | Some mx -> ii_backward_le lim mx
      | None -> lim
    in
    if ival_in_is_bottom lim_reached
    then r
    else { sr_null = true; sr_offset = r.sr_offset; sr_length =
           (ii_hull r.sr_length lim_reached); sr_alarm = r.sr_alarm }
  | None -> r

(** val read_one_char :
    str_search_kind -> ival_in -> ival_in -> v_or_uninit -> str_search_acc **)

let read_one_char kind offset from cval =
  let alarm = (||) (negb cval.vou_flags.v_init) cval.vou_flags.v_esc in
  let raw_iv = v_scalar_to_ival cval.vou_val in
  if ival_in_is_bottom raw_iv
  then str_break offset from { sr_null = false; sr_offset = IBot; sr_length =
         IBot; sr_alarm = alarm }
  else let iv = ii_cast_int kind.sk_char_bits kind.sk_signed raw_iv in
       let null = (&&) kind.sk_stop_at_0 (ii_contains_zero iv) in
       let (read, found) =
         if negb (ii_intersects iv kind.sk_search)
         then ({ sr_null = null; sr_offset = IBot; sr_length = IBot;
                sr_alarm = alarm }, false)
         else let exact =
                (&&) (ii_eqb iv kind.sk_search)
                  (match ival_in_project_singleton iv with
                   | Some _ -> true
                   | None -> false)
              in
              let (off', len') =
                if exact
                then read_exact_char offset from
                else (offset, (ii_sub offset from))
              in
              ({ sr_null = null; sr_offset = off'; sr_length = len';
              sr_alarm = alarm }, exact)
       in
       if (||) found ((&&) kind.sk_stop_at_0 (ii_is_zero iv))
       then str_break offset from read
       else { sa_read = (check_limit kind offset from read); sa_from = from;
              sa_stop = false }

(** val read_char :
    str_search_kind -> ival_in -> v_or_uninit -> str_search_acc ->
    str_search_acc **)

let read_char kind offset cval acc =
  let na = read_one_char kind offset acc.sa_from cval in
  { sa_read = (sr_join acc.sa_read na.sa_read); sa_from = na.sa_from;
  sa_stop = na.sa_stop }

(** val search_phases :
    int -> bool -> str_search_kind -> offsetmap -> base_validity ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> str_search_acc ->
    str_search_acc -> str_search_acc **)

let rec search_phases fuel le kind om val0 cur_min max_b modu init_acc res_acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> res_acc)
    (fun f ->
    if Zarith_shim.z_ltb max_b cur_min
    then res_acc
    else let off =
           ii_mk_range (Some cur_min) (Some max_b)
             (Zarith_shim.z_fmod cur_min modu) modu
         in
         let cval = om_find le false val0 off kind.sk_char_bits om in
         let t = read_char kind off cval init_acc in
         let res' = { sa_read = (sr_join res_acc.sa_read t.sa_read); sa_from =
           (ii_narrow res_acc.sa_from t.sa_from); sa_stop =
           ((||) res_acc.sa_stop t.sa_stop) }
         in
         search_phases f le kind om val0
           (Zarith_shim.z_add cur_min kind.sk_char_bits) max_b modu init_acc
           res')
    fuel

(** val search_range_once :
    bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> str_search_acc -> str_search_acc **)

let search_range_once le kind om val0 r_lo r_hi v_size acc =
  let w = kind.sk_char_bits in
  let modu = Zarith_shim.z_lcm v_size w in
  let n_phases = Zarith_shim.z_fdiv modu w in
  if (&&)
       ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero modu)
         (Zarith_shim.z_ltb Zarith_shim.z_zero n_phases))
       (Zarith_shim.z_leb n_phases (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))
  then search_phases (Z.to_nat n_phases) le kind om val0 r_lo r_hi modu acc
         acc
  else let off =
         ii_mk_range (Some r_lo) (Some r_hi) (Zarith_shim.z_fmod r_lo w) w
       in
       let cval = om_find le false val0 off w om in
       read_char kind off cval acc

(** val search_offsetmap_range :
    bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> str_search_acc -> str_search_acc **)

let search_offsetmap_range le kind om val0 r_lo r_hi v_size acc =
  let w = kind.sk_char_bits in
  let modu = Zarith_shim.z_lcm v_size w in
  (match ii_max acc.sa_from with
   | Some max_from ->
     let sure_max =
       Zarith_shim.z_sub
         (Zarith_shim.z_add (Zarith_shim.z_max r_lo max_from) modu)
         Zarith_shim.z_one
     in
     if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero modu)
          (Zarith_shim.z_ltb sure_max r_hi)
     then let acc1 =
            search_range_once le kind om val0 r_lo sure_max v_size acc
          in
          if acc1.sa_stop
          then acc1
          else let next_lo =
                 round_up_mod (Zarith_shim.z_add sure_max Zarith_shim.z_one)
                   (Zarith_shim.z_fmod r_lo w) w
               in
               if Zarith_shim.z_ltb r_hi next_lo
               then acc1
               else search_range_once le kind om val0 next_lo r_hi v_size acc1
     else search_range_once le kind om val0 r_lo r_hi v_size acc
   | None -> search_range_once le kind om val0 r_lo r_hi v_size acc)

(** val fold_offsm_slices :
    bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> offsetmap -> str_search_acc ->
    str_search_acc **)

let rec fold_offsm_slices le kind full_om val0 start max_b rem slices acc =
  match slices with
  | [] -> acc
  | s :: tl ->
    if acc.sa_stop
    then acc
    else let w = kind.sk_char_bits in
         let s_lo = Zarith_shim.z_max start s.sl_lo in
         let s_hi = Zarith_shim.z_min max_b s.sl_hi in
         if Zarith_shim.z_ltb s_hi s_lo
         then fold_offsm_slices le kind full_om val0 start max_b rem tl acc
         else let min_o = round_up_mod s_lo rem w in
              if Zarith_shim.z_ltb s_hi min_o
              then fold_offsm_slices le kind full_om val0 start max_b rem tl
                     acc
              else let acc' =
                     if (&&)
                          (Zarith_shim.z_eqb
                            (Zarith_shim.z_fmod
                              (Zarith_shim.z_add s.sl_hi Zarith_shim.z_one) w)
                            rem)
                          ((||) (vou_is_isotropic s.sl_val)
                            ((&&) (Zarith_shim.z_eqb s.sl_modu w)
                              (Zarith_shim.z_eqb (abs_rem s) rem)))
                     then let off = ii_mk_range (Some min_o) (Some s_hi) rem w
                          in
                          read_char kind off s.sl_val acc
                     else search_offsetmap_range le kind full_om val0 min_o
                            s_hi s.sl_modu acc
                   in
                   fold_offsm_slices le kind full_om val0 start max_b rem tl
                     acc'

(** val search_offsm :
    bool -> str_search_kind -> base_validity -> ival_in -> Zarith_shim.z ->
    offsetmap -> str_search_res **)

let search_offsm le kind val0 offset rem om =
  let w = kind.sk_char_bits in
  let start = pos_min_int offset in
  let base_max =
    match validity_bounds val0 with
    | Some p -> let (_, mx) = p in mx
    | None -> Zarith_shim.z_opp Zarith_shim.z_one
  in
  let limit_max =
    match kind.sk_limit with
    | Some lim -> ii_max lim
    | None -> None
  in
  let max_b =
    match ii_max offset with
    | Some ms ->
      (match limit_max with
       | Some ml ->
         Zarith_shim.z_min base_max
           (Zarith_shim.z_sub (Zarith_shim.z_add ms ml) Zarith_shim.z_one)
       | None -> base_max)
    | None -> base_max
  in
  let acc0 = { sa_read = sr_empty; sa_from = offset; sa_stop = false } in
  let acc1 = fold_offsm_slices le kind om val0 start max_b rem om acc0 in
  if (&&) (negb acc1.sa_stop)
       (Zarith_shim.z_ltb base_max (Zarith_shim.z_add max_b w))
  then { sr_null = acc1.sa_read.sr_null; sr_offset = acc1.sa_read.sr_offset;
         sr_length = acc1.sa_read.sr_length; sr_alarm = true }
  else acc1.sa_read

(** val search_all_rems :
    int -> bool -> str_search_kind -> base_validity -> ival_in -> offsetmap ->
    Zarith_shim.z -> str_search_res -> str_search_res **)

let rec search_all_rems fuel le kind val0 offset om cur_rem acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun f ->
    let r = search_offsm le kind val0 offset cur_rem om in
    search_all_rems f le kind val0 offset om
      (Zarith_shim.z_add cur_rem Zarith_shim.z_one) (sr_join acc r))
    fuel

(** val search_base :
    model_env -> bool -> str_search_kind -> ival_in -> base_id0 -> model ->
    str_search_res **)

let search_base env le kind offset b st =
  match m_find_base_or_default env b st with
  | BLTop ->
    { sr_null = true; sr_offset = ii_top; sr_length = ii_nonneg; sr_alarm =
      true }
  | BLValue om ->
    let val0 = env_validity env b in
    let w = kind.sk_char_bits in
    (match offset with
     | IBot -> sr_empty
     | IRange (_, _, r_off, m_off) ->
       if Zarith_shim.z_eqb (Zarith_shim.z_fmod m_off w) Zarith_shim.z_zero
       then search_offsm le kind val0 offset (Zarith_shim.z_fmod r_off w) om
       else if Zarith_shim.z_leb w (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))
            then search_all_rems (Z.to_nat w) le kind val0 offset om
                   Zarith_shim.z_zero sr_empty
            else { sr_null = true; sr_offset = ii_top; sr_length = ii_nonneg;
                   sr_alarm = true })
  | _ ->
    { sr_null = false; sr_offset = IBot; sr_length = IBot; sr_alarm = true }

(** val search_by_base :
    model_env -> bool -> str_search_kind -> (base_id0 * ival_in) list -> model
    -> (base_id0 * str_search_res) list **)

let search_by_base env le kind m st =
  am_map (fun b off -> search_base env le kind off b st) m

(** val return_length :
    str_search_kind -> bool -> (base_id0 * str_search_res) list -> addr_bytes **)

let return_length kind zero bm =
  let pos0 = if zero then ii_zero else IBot in
  let pos1 = fold_left (fun acc kv -> ii_hull acc (snd kv).sr_length) bm pos0
  in
  let pos2 =
    match kind.sk_limit with
    | Some lim ->
      (match ii_max lim with
       | Some mx -> ii_backward_le pos1 mx
       | None -> pos1)
    | None -> pos1
  in
  let pos3 = ii_scale_div_pos kind.sk_char_bits pos2 in
  ab_inject_ival (ii_backward_ge pos3 Zarith_shim.z_zero)

(** val return_pointer :
    bool -> (base_id0 * str_search_res) list -> addr_bytes **)

let return_pointer zero bm =
  let loc_bits =
    fold_left (fun acc kv -> ab_add (fst kv) (snd kv).sr_offset acc) bm
      ab_bottom
  in
  let cval = ab_to_bytes loc_bits in
  if (||) zero (existsb (fun kv -> (snd kv).sr_null) bm)
  then ab_add_null_zero cval
  else cval

(** val return_top : bool -> addr_bytes -> addr_bytes **)

let return_top length str =
  if length
  then ab_top_int
  else (match str with
        | ABTop (bs, org) ->
          (match bs with
           | BSTop -> ABTop (BSTop, org)
           | BSFin l -> ab_add_null_zero (ABTop ((BSFin l), org)))
        | ABMap m -> ab_add_null_zero (ABMap (am_map (fun _ _ -> ii_top) m)))

(** val reduce_by_validity :
    model_env -> Zarith_shim.z -> addr_bytes -> addr_bits * bool **)

let reduce_by_validity env size cval =
  let addr_bits0 = ab_of_bytes cval in
  let loc = loc_make addr_bits0 (SValue size) in
  if loc_is_valid env AKRead loc
  then (addr_bits0, true)
  else ((loc_valid_part env AKRead true loc).loc_addr, false)

(** val searched_char :
    Zarith_shim.z -> bool -> addr_bytes -> ival_in option **)

let searched_char w signed cval =
  match ab_project_ival cval with
  | Some iv -> Some (ii_cast_int w signed iv)
  | None -> None

(** val search_char :
    model_env -> bool -> bool -> str_search_kind -> model -> addr_bytes ->
    addr_bits -> bool -> str_builtin_res **)

let search_char env le length kind st orig_str str_bits valid =
  match str_bits with
  | ABTop (_, _) ->
    { sbr_val = (return_top length orig_str); sbr_alarm = true }
  | ABMap m ->
    let lim_is_zero =
      match kind.sk_limit with
      | Some lim -> ii_is_zero lim
      | None -> false
    in
    let bm = if lim_is_zero then [] else search_by_base env le kind m st in
    let zero =
      match kind.sk_limit with
      | Some lim -> ii_contains_zero lim
      | None -> false
    in
    let res_val =
      if length then return_length kind zero bm else return_pointer zero bm
    in
    let alarm = (||) (existsb (fun kv -> (snd kv).sr_alarm) bm) (negb valid)
    in
    { sbr_val = res_val; sbr_alarm = alarm }

(** val do_search :
    model_env -> bool -> ival_in -> bool -> Zarith_shim.z -> bool -> bool ->
    model -> addr_bytes -> addr_bytes option -> addr_bytes option ->
    str_builtin_res **)

let do_search env le init_search stop_at_0 w signed length st str opt_chr opt_lim =
  if Zarith_shim.z_leb w Zarith_shim.z_zero
  then { sbr_val = (return_top length str); sbr_alarm = true }
  else let (str_bits, valid) = reduce_by_validity env w str in
       let opt_s =
         match opt_chr with
         | Some chr_v -> searched_char w signed chr_v
         | None -> Some init_search
       in
       let opt_l =
         match opt_lim with
         | Some lim_v ->
           (match ab_project_ival lim_v with
            | Some iv ->
              Some (Some (ii_backward_ge (ii_scale w iv) Zarith_shim.z_zero))
            | None -> None)
         | None -> Some None
       in
       (match opt_s with
        | Some s_iv ->
          (match opt_l with
           | Some l_opt ->
             let stop0 = if ii_is_zero s_iv then false else stop_at_0 in
             let kind = { sk_search = s_iv; sk_stop_at_0 = stop0;
               sk_char_bits = w; sk_signed = signed; sk_limit = l_opt }
             in
             search_char env le length kind st str str_bits valid
           | None -> { sbr_val = (return_top length str); sbr_alarm = true })
        | None -> { sbr_val = (return_top length str); sbr_alarm = true })

(** val builtin_strlen :
    model_env -> bool -> bool -> model -> addr_bytes -> str_builtin_res **)

let builtin_strlen env le char_signed st str =
  do_search env le ii_zero false (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed true st str None None

(** val builtin_strnlen :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let builtin_strnlen env le char_signed st str lim =
  do_search env le ii_zero false (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed true st str None (Some
    lim)

(** val builtin_memchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let builtin_memchr env le char_signed st str chr lim =
  do_search env le IBot false (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed false st str (Some chr)
    (Some lim)

(** val builtin_memchr_off :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let builtin_memchr_off env le char_signed st str chr lim =
  do_search env le IBot false (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed true st str (Some chr)
    (Some lim)

(** val builtin_rawmemchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let builtin_rawmemchr env le char_signed st str chr =
  do_search env le IBot false (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed false st str (Some chr)
    None

(** val builtin_strchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let builtin_strchr env le char_signed st str chr =
  do_search env le IBot true (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) char_signed false st str (Some chr)
    None

(** val builtin_wcslen :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    str_builtin_res **)

let builtin_wcslen env le wchar_bits wchar_signed st str =
  do_search env le ii_zero false wchar_bits wchar_signed true st str None None

(** val builtin_wcschr :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let builtin_wcschr env le wchar_bits wchar_signed st str chr =
  do_search env le IBot true wchar_bits wchar_signed false st str (Some chr)
    None

(** val builtin_wmemchr :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> addr_bytes -> str_builtin_res **)

let builtin_wmemchr env le wchar_bits wchar_signed st str chr lim =
  do_search env le IBot false wchar_bits wchar_signed false st str (Some chr)
    (Some lim)

(** val builtin_wmemchr_off :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> addr_bytes -> str_builtin_res **)

let builtin_wmemchr_off env le wchar_bits wchar_signed st str chr lim =
  do_search env le IBot false wchar_bits wchar_signed true st str (Some chr)
    (Some lim)

(** val ii_is_zero0 : ival_in -> bool **)

let ii_is_zero0 = function
| IBot -> false
| IRange (lo, hi, r, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some b ->
        (&&)
          ((&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
            (Zarith_shim.z_eqb b Zarith_shim.z_zero))
          (Zarith_shim.z_eqb r Zarith_shim.z_zero)
      | None -> false)
   | None -> false)

(** val extract_size :
    Zarith_shim.z -> addr_bytes -> Zarith_shim.z * Zarith_shim.z **)

let extract_size max_byte_size sizev_bytes =
  let mx = Zarith_shim.z_max Zarith_shim.z_zero max_byte_size in
  (match ab_project_ival sizev_bytes with
   | Some i ->
     (match i with
      | IBot -> (Zarith_shim.z_zero, Zarith_shim.z_zero)
      | IRange (lo, hi, _, _) ->
        let smin =
          match lo with
          | Some a ->
            Zarith_shim.z_min mx (Zarith_shim.z_max Zarith_shim.z_zero a)
          | None -> Zarith_shim.z_zero
        in
        let smax =
          match hi with
          | Some b -> Zarith_shim.z_min mx (Zarith_shim.z_max smin b)
          | None -> mx
        in
        (smin, smax))
   | None -> (Zarith_shim.z_zero, mx))

(** val zero_to_max_bytes : Zarith_shim.z -> ival_in **)

let zero_to_max_bytes max_byte_size =
  ii_mk_range (Some Zarith_shim.z_zero) (Some
    (Zarith_shim.z_max Zarith_shim.z_zero max_byte_size)) Zarith_shim.z_zero
    Zarith_shim.z_one

(** val ab_mul_nonneg : addr_bytes -> addr_bytes -> addr_bytes **)

let ab_mul_nonneg a b =
  match ab_project_ival a with
  | Some iv1 ->
    (match ab_project_ival b with
     | Some iv2 -> ab_inject_ival (ii_mul_nonneg iv1 iv2)
     | None -> ab_top_int)
  | None -> ab_top_int

(** val alloc_size_ok : Zarith_shim.z -> addr_bytes -> freeable_truth **)

let alloc_size_ok max_byte_size intended_size =
  let ok = zero_to_max_bytes max_byte_size in
  (match ab_project_ival intended_size with
   | Some iv ->
     if ii_is_included iv ok
     then FT_True
     else if ii_intersects iv ok then FT_Unknown else FT_False
   | None -> FT_Unknown)

(** val ab_narrow_ok_size : Zarith_shim.z -> addr_bytes -> addr_bytes **)

let ab_narrow_ok_size max_byte_size intended_size =
  let ok = zero_to_max_bytes max_byte_size in
  (match ab_project_ival intended_size with
   | Some iv -> ab_inject_ival (ii_narrow iv ok)
   | None -> ab_inject_ival ok)

(** val om_extend_top : Zarith_shim.z -> offsetmap -> offsetmap **)

let om_extend_top new_size om =
  let cur_sz = om_size om in
  if Zarith_shim.z_leb new_size cur_sz
  then om
  else om_append_coalesce om ({ sl_lo = cur_sz; sl_hi =
         (Zarith_shim.z_sub new_size Zarith_shim.z_one); sl_rem =
         Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
         vou_top } :: [])

(** val offsm_with_v :
    v_or_uninit -> base_validity -> Zarith_shim.z -> offsetmap **)

let offsm_with_v v val0 max_alloc =
  match size_from_validity val0 with
  | Bottom -> om_empty
  | Value size ->
    if Zarith_shim.z_leb size Zarith_shim.z_zero
    then om_empty
    else let base_om = om_create_isotropic size vou_bottom in
         if Zarith_shim.z_ltb max_alloc Zarith_shim.z_zero
         then base_om
         else let hi =
                Zarith_shim.z_min max_alloc
                  (Zarith_shim.z_sub size Zarith_shim.z_one)
              in
              om_add true Zarith_shim.z_zero hi Zarith_shim.z_zero
                Zarith_shim.z_one v base_om

(** val make_escaping_vou : v_or_uninit -> v_or_uninit **)

let make_escaping_vou v =
  if vou_is_bottom v
  then v
  else { vou_flags = { v_init = v.vou_flags.v_init; v_esc = true }; vou_val =
         v.vou_val }

(** val make_escaping_offsm : offsetmap -> offsetmap **)

let make_escaping_offsm om =
  om_map_on_values make_escaping_vou om

(** val make_escaping_model : model -> model **)

let make_escaping_model = function
| MMap m -> MMap (am_map (fun _ -> make_escaping_offsm) m)
| x -> x

(** val vou_mark_uninit : v_or_uninit -> v_or_uninit **)

let vou_mark_uninit v =
  { vou_flags = { v_init = false; v_esc = v.vou_flags.v_esc }; vou_val =
    v.vou_val }

(** val om_mark_uninit : offsetmap -> offsetmap **)

let om_mark_uninit om =
  om_map_on_values vou_mark_uninit om

(** val add_v :
    v_or_uninit -> alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state **)

let add_v v st b max_valid_bits =
  let he = st.as_heap in
  let env = heap_model_env he in
  let val0 = (env b).bi_validity in
  (match size_from_validity val0 with
   | Bottom -> st
   | Value sz ->
     let eff_max =
       Zarith_shim.z_max max_valid_bits
         (Zarith_shim.z_sub sz Zarith_shim.z_one)
     in
     let offsm = offsm_with_v v val0 eff_max in
     (match st.as_model with
      | MMap mm ->
        let new_offsm =
          match am_find b mm with
          | Some cur -> om_join offsm cur
          | None -> offsm
        in
        { as_heap = he; as_model = (m_add_base b new_offsm (MMap mm)) }
      | _ -> st))

(** val add_uninitialized :
    alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state **)

let add_uninitialized st b max_valid_bits =
  add_v vou_uninitialized st b max_valid_bits

(** val add_zeroes :
    alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state **)

let add_zeroes st b max_valid_bits =
  add_v vou_zero st b max_valid_bits

(** val is_dyn_base : heap_env -> base_id0 -> bool **)

let is_dyn_base he b =
  match am_find b he.he_dyn with
  | Some _ -> true
  | None -> false

(** val is_malloc_base : heap_env -> base_id0 -> bool **)

let is_malloc_base he b =
  match am_find b he.he_dyn with
  | Some m -> negb (is_auto_region m.am_region)
  | None -> false

(** val is_weak_base : heap_env -> base_id0 -> bool **)

let is_weak_base he b =
  match am_find b he.he_dyn with
  | Some m -> m.am_weak
  | None -> bi_is_weak (he.he_base b)

(** val get_weakest_base : heap_env -> alloc_region -> base_id0 option **)

let get_weakest_base he = function
| AR_Malloc -> he.he_weakest_malloc
| AR_VLA -> he.he_weakest_vla
| AR_Alloca -> he.he_weakest_alloca

(** val set_weakest_base :
    heap_env -> alloc_region -> base_id0 option -> heap_env **)

let set_weakest_base he reg ob =
  match reg with
  | AR_Malloc ->
    { he_base = he.he_base; he_dyn = he.he_dyn; he_next_base =
      he.he_next_base; he_weakest_malloc = ob; he_weakest_vla =
      he.he_weakest_vla; he_weakest_alloca = he.he_weakest_alloca;
      he_max_byte_size = he.he_max_byte_size; he_mlevel = he.he_mlevel;
      he_alloc_returns_null = he.he_alloc_returns_null; he_alignof =
      he.he_alignof }
  | AR_VLA ->
    { he_base = he.he_base; he_dyn = he.he_dyn; he_next_base =
      he.he_next_base; he_weakest_malloc = he.he_weakest_malloc;
      he_weakest_vla = ob; he_weakest_alloca = he.he_weakest_alloca;
      he_max_byte_size = he.he_max_byte_size; he_mlevel = he.he_mlevel;
      he_alloc_returns_null = he.he_alloc_returns_null; he_alignof =
      he.he_alignof }
  | AR_Alloca ->
    { he_base = he.he_base; he_dyn = he.he_dyn; he_next_base =
      he.he_next_base; he_weakest_malloc = he.he_weakest_malloc;
      he_weakest_vla = he.he_weakest_vla; he_weakest_alloca = ob;
      he_max_byte_size = he.he_max_byte_size; he_mlevel = he.he_mlevel;
      he_alloc_returns_null = he.he_alloc_returns_null; he_alignof =
      he.he_alignof }

(** val he_with_dyn :
    heap_env -> (base_id0 * alloc_meta) list -> base_id0 -> heap_env **)

let he_with_dyn he dyn' next' =
  { he_base = he.he_base; he_dyn = dyn'; he_next_base = next';
    he_weakest_malloc = he.he_weakest_malloc; he_weakest_vla =
    he.he_weakest_vla; he_weakest_alloca = he.he_weakest_alloca;
    he_max_byte_size = he.he_max_byte_size; he_mlevel = he.he_mlevel;
    he_alloc_returns_null = he.he_alloc_returns_null; he_alignof =
    he.he_alignof }

(** val alloc_fresh :
    bool -> alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    (base_id0 * Zarith_shim.z) * alloc_state **)

let alloc_fresh weak reg stack_id sizev st =
  let he = st.as_heap in
  let (smin, smax) = extract_size he.he_max_byte_size sizev in
  let min_alloc =
    Zarith_shim.z_sub
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) smin)
      Zarith_shim.z_one
  in
  let max_alloc =
    Zarith_shim.z_sub
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) smax)
      Zarith_shim.z_one
  in
  let b = he.he_next_base in
  let meta = { am_region = reg; am_weak = weak; am_min_alloc = min_alloc;
    am_max_alloc = max_alloc; am_stack_id = stack_id }
  in
  let he' =
    he_with_dyn he (am_add b meta he.he_dyn)
      (Zarith_shim.z_add b Zarith_shim.z_one)
  in
  ((b, max_alloc), { as_heap = he'; as_model = st.as_model })

(** val update_variable_validity :
    bool -> base_id0 -> addr_bytes -> alloc_state ->
    (base_id0 * Zarith_shim.z) * alloc_state **)

let update_variable_validity make_weak b sizev st =
  let he = st.as_heap in
  let (smin, smax) = extract_size he.he_max_byte_size sizev in
  let req_min =
    Zarith_shim.z_sub
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) smin)
      Zarith_shim.z_one
  in
  let req_max =
    Zarith_shim.z_sub
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) smax)
      Zarith_shim.z_one
  in
  (match am_find b he.he_dyn with
   | Some m ->
     let new_weak = (||) m.am_weak make_weak in
     let new_min = Zarith_shim.z_min m.am_min_alloc req_min in
     let new_max = Zarith_shim.z_max m.am_max_alloc req_max in
     let m' = { am_region = m.am_region; am_weak = new_weak; am_min_alloc =
       new_min; am_max_alloc = new_max; am_stack_id = m.am_stack_id }
     in
     let he' = he_with_dyn he (am_add b m' he.he_dyn) he.he_next_base in
     let mod' =
       match st.as_model with
       | MMap mm ->
         (match am_find b mm with
          | Some om ->
            MMap
              (am_add b
                (om_extend_top (Zarith_shim.z_add new_max Zarith_shim.z_one)
                  om)
                mm)
          | None -> MMap mm)
       | x -> x
     in
     ((b, req_max), { as_heap = he'; as_model = mod' })
   | None -> ((b, req_max), st))

(** val alloc_weakest_base :
    alloc_region -> alloc_state -> (base_id0 * Zarith_shim.z) * alloc_state **)

let alloc_weakest_base reg st =
  let he = st.as_heap in
  (match get_weakest_base he reg with
   | Some b -> update_variable_validity true b ab_top_int st
   | None ->
     let b = he.he_next_base in
     let max_alloc =
       Zarith_shim.z_sub
         (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))
           (Zarith_shim.z_max Zarith_shim.z_zero he.he_max_byte_size))
         Zarith_shim.z_one
     in
     let meta = { am_region = reg; am_weak = true; am_min_alloc =
       (Zarith_shim.z_opp Zarith_shim.z_one); am_max_alloc = max_alloc;
       am_stack_id = (Zarith_shim.z_opp Zarith_shim.z_one) }
     in
     let he1 =
       he_with_dyn he (am_add b meta he.he_dyn)
         (Zarith_shim.z_add b Zarith_shim.z_one)
     in
     let he' = set_weakest_base he1 reg (Some b) in
     ((b, max_alloc), { as_heap = he'; as_model = st.as_model }))

(** val alloc_by_stack_loop :
    Zarith_shim.z -> base_id0 list -> alloc_region -> Zarith_shim.z ->
    addr_bytes -> alloc_state -> (base_id0 * Zarith_shim.z) * alloc_state **)

let rec alloc_by_stack_loop nb vars reg stack_id sizev st =
  match vars with
  | [] -> alloc_fresh false reg stack_id sizev st
  | b :: q ->
    (match m_find_base b st.as_model with
     | BLBottom -> alloc_fresh false reg stack_id sizev st
     | BLUnbound -> update_variable_validity false b sizev st
     | _ ->
       if Zarith_shim.z_leb st.as_heap.he_mlevel nb
       then update_variable_validity true b sizev st
       else alloc_by_stack_loop (Zarith_shim.z_add nb Zarith_shim.z_one) q reg
              stack_id sizev st)

(** val alloc_by_stack :
    alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    (base_id0 * Zarith_shim.z) * alloc_state **)

let alloc_by_stack reg stack_id sizev st =
  let vars =
    map fst
      (am_filter (fun _ m ->
        (&&) (alloc_region_eqb m.am_region reg)
          (Zarith_shim.z_eqb m.am_stack_id stack_id))
        st.as_heap.he_dyn)
  in
  alloc_by_stack_loop Zarith_shim.z_zero vars reg stack_id sizev st

(** val choose_base_allocation :
    alloc_mode -> alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state
    -> (base_id0 * Zarith_shim.z) * alloc_state **)

let choose_base_allocation mode reg stack_id sizev st =
  match mode with
  | AM_Fresh -> alloc_fresh false reg stack_id sizev st
  | AM_FreshWeak -> alloc_fresh true reg stack_id sizev st
  | AM_ByStack -> alloc_by_stack reg stack_id sizev st
  | AM_Imprecise -> alloc_weakest_base reg st

(** val freeable : heap_env -> addr_bytes -> freeable_truth **)

let freeable he = function
| ABTop (bs, _) ->
  (match bs with
   | BSTop ->
     if existsb (fun kv ->
          (&&) (negb (is_auto_region (snd kv).am_region))
            (bs_memb (fst kv) bs))
          he.he_dyn
     then FT_Unknown
     else FT_False
   | BSFin bs0 ->
     (match bs0 with
      | [] -> FT_True
      | _ :: _ ->
        if existsb (fun kv ->
             (&&) (negb (is_auto_region (snd kv).am_region))
               (bs_memb (fst kv) bs))
             he.he_dyn
        then FT_Unknown
        else FT_False))
| ABMap m ->
  let (all_ok, one_ok) =
    fold_left (fun acc kv ->
      let (all_ok, one_ok) = acc in
      let (b, iv) = kv in
      if is_malloc_base he b
      then (((&&) all_ok (ii_is_zero0 iv)),
             ((||) one_ok (ii_contains_zero iv)))
      else (false, one_ok)) m (true, false)
  in
  if all_ok then FT_True else if one_ok then FT_Unknown else FT_False

type resolved_free = { rf_bases : base_id0 list; rf_card : Zarith_shim.z;
                       rf_has_null : bool }

(** val resolve_step :
    heap_env -> resolved_free -> (base_id0 * ival_in) -> resolved_free **)

let resolve_step he acc = function
| (b, iv) ->
  if ii_contains_zero iv
  then if is_dyn_base he b
       then let bc =
              if is_weak_base he b
              then (Zarith_shim.z_2p Zarith_shim.z_one)
              else Zarith_shim.z_one
            in
            { rf_bases = (b :: acc.rf_bases); rf_card =
            (Zarith_shim.z_add acc.rf_card bc); rf_has_null =
            acc.rf_has_null }
       else if Zarith_shim.z_eqb b base_null0
            then { rf_bases = acc.rf_bases; rf_card =
                   (Zarith_shim.z_add acc.rf_card Zarith_shim.z_one);
                   rf_has_null = true }
            else acc
  else acc

(** val resolve_bases_to_free : heap_env -> addr_bytes -> resolved_free **)

let resolve_bases_to_free he = function
| ABTop (bs, _) ->
  let bs_dyn = map fst (am_filter (fun b _ -> bs_memb b bs) he.he_dyn) in
  let has_null = bs_memb base_null0 bs in
  let card =
    match bs_dyn with
    | [] ->
      if has_null
      then (Zarith_shim.z_2p Zarith_shim.z_one)
      else Zarith_shim.z_zero
    | _ :: _ -> (Zarith_shim.z_2p Zarith_shim.z_one)
  in
  { rf_bases = bs_dyn; rf_card = card; rf_has_null = has_null }
| ABMap m ->
  fold_left (resolve_step he) m { rf_bases = []; rf_card = Zarith_shim.z_zero;
    rf_has_null = false }

(** val free_bases : bool -> base_id0 list -> alloc_state -> alloc_state **)

let free_bases exact bases st =
  match bases with
  | [] -> st
  | _ :: _ ->
    let he = st.as_heap in
    let strong =
      (&&) exact (forallb (fun b -> negb (is_weak_base he b)) bases)
    in
    let m1 =
      if strong then m_remove_variables bases st.as_model else st.as_model
    in
    { as_heap = he; as_model = (make_escaping_model m1) }

(** val wrap_fallible_alloc :
    bool option -> addr_bytes -> alloc_state -> alloc_state -> alloc_outcome
    list **)

let wrap_fallible_alloc returns_null ret orig_st new_st =
  let may_fail =
    match returns_null with
    | Some b -> b
    | None -> orig_st.as_heap.he_alloc_returns_null
  in
  let success = { ao_ret = (Some ret); ao_state = new_st } in
  if may_fail
  then let failure = { ao_ret = (Some ab_singleton_zero); ao_state = orig_st }
       in
       success :: (failure :: [])
  else success :: []

(** val builtin_malloc_aux :
    alloc_mode -> alloc_region -> bool option -> Zarith_shim.z -> addr_bytes
    -> alloc_state -> alloc_builtin_res **)

let builtin_malloc_aux mode reg returns_null stack_id sizev st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let (p, st1) = choose_base_allocation mode reg stack_id sizev st in
    let (b, max_v) = p in
    let st2 = add_uninitialized st1 b max_v in
    let ret = ab_inject b ii_zero in
    { abr_outcomes = (wrap_fallible_alloc returns_null ret st st2);
    abr_alarm = false }

(** val builtin_malloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let builtin_malloc mode stack_id sizev st =
  builtin_malloc_aux mode AR_Malloc None stack_id sizev st

(** val builtin_vla_alloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let builtin_vla_alloc mode stack_id sizev st =
  builtin_malloc_aux mode AR_VLA (Some false) stack_id sizev st

(** val builtin_alloca :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let builtin_alloca mode stack_id sizev st =
  builtin_malloc_aux mode AR_Alloca (Some false) stack_id sizev st

(** val builtin_calloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let builtin_calloc mode stack_id nmemb sizev st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let max_sz = st.as_heap.he_max_byte_size in
    let total_size = ab_mul_nonneg nmemb sizev in
    let size_ok = alloc_size_ok max_sz total_size in
    (match size_ok with
     | FT_True ->
       let (p, st1) =
         choose_base_allocation mode AR_Malloc stack_id total_size st
       in
       let (b, max_v) = p in
       let st2 = add_zeroes st1 b max_v in
       let ret = ab_inject b ii_zero in
       { abr_outcomes = (wrap_fallible_alloc None ret st st2); abr_alarm =
       false }
     | FT_False ->
       { abr_outcomes = ({ ao_ret = (Some ab_singleton_zero); ao_state =
         st } :: []); abr_alarm = true }
     | FT_Unknown ->
       let valid_size = ab_narrow_ok_size max_sz total_size in
       let (p, st1) =
         choose_base_allocation mode AR_Malloc stack_id valid_size st
       in
       let (b, max_v) = p in
       let st2 = add_zeroes st1 b max_v in
       let ret = ab_inject b ii_zero in
       { abr_outcomes = (wrap_fallible_alloc (Some true) ret st st2);
       abr_alarm = true })

(** val builtin_free : addr_bytes -> alloc_state -> alloc_builtin_res **)

let builtin_free arg st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let he = st.as_heap in
    let rf = resolve_bases_to_free he arg in
    if Zarith_shim.z_leb rf.rf_card Zarith_shim.z_zero
    then { abr_outcomes = []; abr_alarm = true }
    else let strong = Zarith_shim.z_leb rf.rf_card Zarith_shim.z_one in
         let st' = free_bases strong rf.rf_bases st in
         let is_pure_null =
           match arg with
           | ABTop (_, _) -> false
           | ABMap m ->
             (match m with
              | [] -> false
              | p :: l ->
                let (b, iv) = p in
                (match l with
                 | [] ->
                   (&&) (Zarith_shim.z_eqb b base_null0) (ii_is_zero0 iv)
                 | _ :: _ -> false))
         in
         let alarm =
           match freeable he arg with
           | FT_True -> false
           | _ -> negb is_pure_null
         in
         { abr_outcomes = ({ ao_ret = None; ao_state = st' } :: []);
         abr_alarm = alarm }

(** val builtin_vla_free : addr_bytes -> alloc_state -> alloc_builtin_res **)

let builtin_vla_free arg st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let he = st.as_heap in
    let rf = resolve_bases_to_free he arg in
    if Zarith_shim.z_leb rf.rf_card Zarith_shim.z_zero
    then { abr_outcomes = []; abr_alarm = true }
    else let strong =
           (&&) (Zarith_shim.z_leb rf.rf_card Zarith_shim.z_one)
             (forallb (fun b -> negb (is_weak_base he b)) rf.rf_bases)
         in
         let st' = free_bases strong rf.rf_bases st in
         { abr_outcomes = ({ ao_ret = None; ao_state = st' } :: []);
         abr_alarm = false }

(** val auto_bases_at_stack :
    Zarith_shim.z -> heap_env -> base_id0 list * base_id0 list **)

let auto_bases_at_stack stack_id he =
  let all_auto =
    am_filter (fun _ m ->
      (&&) (is_auto_region m.am_region)
        (Zarith_shim.z_eqb m.am_stack_id stack_id))
      he.he_dyn
  in
  let strong_bs = map fst (am_filter (fun _ m -> negb m.am_weak) all_auto) in
  let weak_bs = map fst (am_filter (fun _ m -> m.am_weak) all_auto) in
  (strong_bs, weak_bs)

(** val builtin_free_automatic_bases :
    Zarith_shim.z -> alloc_state -> alloc_state **)

let builtin_free_automatic_bases stack_id st =
  match st.as_model with
  | MBottom -> st
  | _ ->
    let (strong_bs, weak_bs) = auto_bases_at_stack stack_id st.as_heap in
    let st1 = free_bases true strong_bs st in free_bases false weak_bs st1

(** val base_size_bits : model_env -> base_id0 -> Zarith_shim.z **)

let base_size_bits env b =
  match size_from_validity (env b).bi_validity with
  | Bottom -> Zarith_shim.z_zero
  | Value s -> s

(** val realloc_copy_one :
    bool -> Zarith_shim.z -> alloc_state -> alloc_state -> base_id0 ->
    base_id0 -> alloc_state **)

let realloc_copy_one le size_max src_st dst_st new_base b =
  let src_env = heap_model_env src_st.as_heap in
  let dst_env = heap_model_env dst_st.as_heap in
  let src_sz = base_size_bits src_env b in
  let dst_sz = base_size_bits dst_env new_base in
  let size_to_copy =
    Zarith_shim.z_min src_sz
      (Zarith_shim.z_min dst_sz
        (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))) size_max))
  in
  if Zarith_shim.z_leb size_to_copy Zarith_shim.z_zero
  then dst_st
  else let src_addr = ab_inject b ii_zero in
       (match m_copy_offsetmap src_env le src_st.as_model src_addr
                size_to_copy with
        | Bottom -> dst_st
        | Value from_om ->
          let from_uninit = om_mark_uninit from_om in
          let dst_addr = ab_inject new_base ii_zero in
          let m' =
            m_paste_offsetmap dst_env le false dst_st.as_model from_uninit
              dst_addr size_to_copy
          in
          { as_heap = dst_st.as_heap; as_model = m' })

(** val realloc_copy_exact_single :
    bool -> Zarith_shim.z -> Zarith_shim.z -> alloc_state -> alloc_state ->
    base_id0 -> base_id0 -> alloc_state **)

let realloc_copy_exact_single le smin smax src_st dst_st new_base b_old =
  let src_env = heap_model_env src_st.as_heap in
  let dst_env = heap_model_env dst_st.as_heap in
  let src_sz = base_size_bits src_env b_old in
  let dst_sz = base_size_bits dst_env new_base in
  let size_to_copy =
    Zarith_shim.z_min src_sz
      (Zarith_shim.z_min dst_sz
        (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))) smax))
  in
  let sure_old =
    match am_find b_old src_st.as_heap.he_dyn with
    | Some m -> Zarith_shim.z_add m.am_min_alloc Zarith_shim.z_one
    | None -> Zarith_shim.z_zero
  in
  let sure_copy =
    Zarith_shim.z_min sure_old
      (Zarith_shim.z_min
        (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))) smin)
        size_to_copy)
  in
  let dst1 =
    if Zarith_shim.z_leb sure_copy Zarith_shim.z_zero
    then dst_st
    else let src_addr = ab_inject b_old ii_zero in
         (match m_copy_offsetmap src_env le src_st.as_model src_addr sure_copy with
          | Bottom -> dst_st
          | Value from_om ->
            let dst_addr = ab_inject new_base ii_zero in
            { as_heap = dst_st.as_heap; as_model =
            (m_paste_offsetmap dst_env le true dst_st.as_model from_om
              dst_addr sure_copy) })
  in
  let off = Zarith_shim.z_max Zarith_shim.z_zero sure_copy in
  let rest_len = Zarith_shim.z_sub size_to_copy off in
  if Zarith_shim.z_leb rest_len Zarith_shim.z_zero
  then dst1
  else let src_addr = ab_inject b_old (ival_in_singleton off) in
       (match m_copy_offsetmap src_env le src_st.as_model src_addr rest_len with
        | Bottom -> dst1
        | Value from_om ->
          let from_uninit = om_mark_uninit from_om in
          let dst_addr = ab_inject new_base (ival_in_singleton off) in
          { as_heap = dst1.as_heap; as_model =
          (m_paste_offsetmap dst_env le false dst1.as_model from_uninit
            dst_addr rest_len) })

(** val realloc_alloc_copy :
    bool -> alloc_mode -> Zarith_shim.z -> base_id0 list -> bool -> addr_bytes
    -> alloc_state -> base_id0 * alloc_state **)

let realloc_alloc_copy le mode stack_id bases null_in_arg sizev st =
  let (smin, smax) = extract_size st.as_heap.he_max_byte_size sizev in
  let (p, st1) = choose_base_allocation mode AR_Malloc stack_id sizev st in
  let (new_base, max_v) = p in
  let st2 = add_uninitialized st1 new_base max_v in
  let st3 =
    match mode with
    | AM_Fresh ->
      (match bases with
       | [] ->
         fold_left (fun acc b -> realloc_copy_one le smax st acc new_base b)
           bases st2
       | b_old :: l ->
         (match l with
          | [] ->
            if null_in_arg
            then fold_left (fun acc b ->
                   realloc_copy_one le smax st acc new_base b) bases st2
            else realloc_copy_exact_single le smin smax st st2 new_base b_old
          | _ :: _ ->
            fold_left (fun acc b ->
              realloc_copy_one le smax st acc new_base b) bases st2))
    | _ ->
      fold_left (fun acc b -> realloc_copy_one le smax st acc new_base b)
        bases st2
  in
  (new_base, st3)

(** val builtin_realloc :
    bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
    alloc_state -> alloc_builtin_res **)

let builtin_realloc le mode stack_id ptr sizev st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let he = st.as_heap in
    let rf = resolve_bases_to_free he ptr in
    if Zarith_shim.z_leb rf.rf_card Zarith_shim.z_zero
    then { abr_outcomes = []; abr_alarm = true }
    else let (new_base, st_copied) =
           realloc_alloc_copy le mode stack_id rf.rf_bases rf.rf_has_null
             sizev st
         in
         let he' = st_copied.as_heap in
         let strong =
           (&&) (Zarith_shim.z_leb rf.rf_card Zarith_shim.z_one)
             (forallb (fun b ->
               (&&) (negb (is_weak_base he' b))
                 (negb (Zarith_shim.z_eqb b new_base)))
               rf.rf_bases)
         in
         let st_final = free_bases strong rf.rf_bases st_copied in
         let ret = ab_inject new_base ii_zero in
         let outcomes = wrap_fallible_alloc None ret st st_final in
         let is_pure_null =
           match ptr with
           | ABTop (_, _) -> false
           | ABMap m ->
             (match m with
              | [] -> false
              | p :: l ->
                let (b, iv) = p in
                (match l with
                 | [] ->
                   (&&) (Zarith_shim.z_eqb b base_null0) (ii_is_zero0 iv)
                 | _ :: _ -> false))
         in
         let alarm =
           match freeable he ptr with
           | FT_True -> false
           | _ -> negb is_pure_null
         in
         { abr_outcomes = outcomes; abr_alarm = alarm }

(** val builtin_reallocarray :
    bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
    addr_bytes -> alloc_state -> alloc_builtin_res **)

let builtin_reallocarray le mode stack_id ptr nmemb sizev st =
  match st.as_model with
  | MBottom -> { abr_outcomes = []; abr_alarm = false }
  | _ ->
    let max_sz = st.as_heap.he_max_byte_size in
    let total_size = ab_mul_nonneg nmemb sizev in
    let size_ok = alloc_size_ok max_sz total_size in
    (match size_ok with
     | FT_True ->
       let valid_size = ab_narrow_ok_size max_sz total_size in
       builtin_realloc le mode stack_id ptr valid_size st
     | FT_False ->
       { abr_outcomes = ({ ao_ret = (Some ab_singleton_zero); ao_state =
         st } :: []); abr_alarm = true }
     | FT_Unknown ->
       let valid_size = ab_narrow_ok_size max_sz total_size in
       let res = builtin_realloc le mode stack_id ptr valid_size st in
       let failure = { ao_ret = (Some ab_singleton_zero); ao_state = st } in
       { abr_outcomes = (failure :: res.abr_outcomes); abr_alarm = true })

(** val vou_may_contain_ptr : v_or_uninit -> bool **)

let vou_may_contain_ptr v =
  match v.vou_val with
  | VBot -> false
  | VZero -> false
  | _ -> true

(** val om_may_contain_ptr : offsetmap -> bool **)

let om_may_contain_ptr om =
  existsb (fun s -> vou_may_contain_ptr s.sl_val) om

(** val check_if_base_is_leaked : base_id0 -> model -> bool **)

let check_if_base_is_leaked b = function
| MBottom -> false
| MTop -> true
| MMap mm ->
  (match am_find b mm with
   | Some _ ->
     forallb (fun kv ->
       (||) (Zarith_shim.z_eqb (fst kv) b)
         (negb (om_may_contain_ptr (snd kv))))
       mm
   | None -> false)

(** val builtin_check_leak : alloc_state -> base_id0 list * alloc_state **)

let builtin_check_leak st =
  let he = st.as_heap in
  let leaked =
    map fst
      (am_filter (fun b m ->
        (&&) (negb (is_auto_region m.am_region))
          (check_if_base_is_leaked b st.as_model))
        he.he_dyn)
  in
  (leaked, st)

(** val api_reduce_to_valid_loc :
    model_env -> addr_bits -> ival_in -> access_kind -> addr_bits **)

let api_reduce_to_valid_loc =
  reduce_to_valid_loc

(** val api_char_location :
    addr_bits -> Zarith_shim.z -> Zarith_shim.z -> location **)

let api_char_location =
  char_location

(** val api_compute_memcpy :
    model_env -> bool -> Zarith_shim.z -> addr_bits -> addr_bits -> ival_in ->
    model -> (model * zone) * zone **)

let api_compute_memcpy =
  compute_memcpy

(** val api_builtin_memcpy :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let api_builtin_memcpy =
  builtin_memcpy

(** val api_builtin_memmove :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let api_builtin_memmove =
  builtin_memmove

(** val api_memset_byte_val : addr_bytes -> v_or_uninit **)

let api_memset_byte_val =
  memset_byte_val

(** val api_compute_memset :
    model_env -> bool -> Zarith_shim.z -> addr_bits -> v_or_uninit -> ival_in
    -> model -> (model * zone) * zone **)

let api_compute_memset =
  compute_memset

(** val api_builtin_memset :
    model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> mem_builtin_res **)

let api_builtin_memset =
  builtin_memset

(** val api_builtin_is_base_aligned :
    (base_id0 -> Zarith_shim.z) -> addr_bytes -> addr_bytes -> addr_bytes **)

let api_builtin_is_base_aligned =
  builtin_is_base_aligned

(** val api_builtin_offset : addr_bytes -> addr_bytes **)

let api_builtin_offset =
  builtin_offset

(** val api_builtin_interval_split :
    addr_bytes -> addr_bytes -> Zarith_shim.z -> addr_bytes list option **)

let api_builtin_interval_split =
  builtin_interval_split

(** val api_builtin_ungarble : addr_bytes -> addr_bytes **)

let api_builtin_ungarble =
  builtin_ungarble

(** val api_read_exact_char : ival_in -> ival_in -> ival_in * ival_in **)

let api_read_exact_char =
  read_exact_char

(** val api_check_limit :
    str_search_kind -> ival_in -> ival_in -> str_search_res -> str_search_res **)

let api_check_limit =
  check_limit

(** val api_return_length :
    str_search_kind -> bool -> (base_id0 * str_search_res) list -> addr_bytes **)

let api_return_length =
  return_length

(** val api_return_pointer :
    bool -> (base_id0 * str_search_res) list -> addr_bytes **)

let api_return_pointer =
  return_pointer

(** val api_return_top : bool -> addr_bytes -> addr_bytes **)

let api_return_top =
  return_top

(** val api_reduce_by_validity :
    model_env -> Zarith_shim.z -> addr_bytes -> addr_bits * bool **)

let api_reduce_by_validity =
  reduce_by_validity

(** val api_do_search :
    model_env -> bool -> ival_in -> bool -> Zarith_shim.z -> bool -> bool ->
    model -> addr_bytes -> addr_bytes option -> addr_bytes option ->
    str_builtin_res **)

let api_do_search =
  do_search

(** val api_builtin_strlen :
    model_env -> bool -> bool -> model -> addr_bytes -> str_builtin_res **)

let api_builtin_strlen =
  builtin_strlen

(** val api_builtin_strnlen :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let api_builtin_strnlen =
  builtin_strnlen

(** val api_builtin_memchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let api_builtin_memchr =
  builtin_memchr

(** val api_builtin_memchr_off :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let api_builtin_memchr_off =
  builtin_memchr_off

(** val api_builtin_rawmemchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let api_builtin_rawmemchr =
  builtin_rawmemchr

(** val api_builtin_strchr :
    model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
    str_builtin_res **)

let api_builtin_strchr =
  builtin_strchr

(** val api_builtin_wcslen :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    str_builtin_res **)

let api_builtin_wcslen =
  builtin_wcslen

(** val api_builtin_wcschr :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> str_builtin_res **)

let api_builtin_wcschr =
  builtin_wcschr

(** val api_builtin_wmemchr :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> addr_bytes -> str_builtin_res **)

let api_builtin_wmemchr =
  builtin_wmemchr

(** val api_builtin_wmemchr_off :
    model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
    addr_bytes -> addr_bytes -> str_builtin_res **)

let api_builtin_wmemchr_off =
  builtin_wmemchr_off

(** val api_heap_model_env : heap_env -> model_env **)

let api_heap_model_env =
  heap_model_env

(** val api_extract_size :
    Zarith_shim.z -> addr_bytes -> Zarith_shim.z * Zarith_shim.z **)

let api_extract_size =
  extract_size

(** val api_zero_to_max_bytes : Zarith_shim.z -> ival_in **)

let api_zero_to_max_bytes =
  zero_to_max_bytes

(** val api_alloc_size_ok : Zarith_shim.z -> addr_bytes -> freeable_truth **)

let api_alloc_size_ok =
  alloc_size_ok

(** val api_make_escaping_model : model -> model **)

let api_make_escaping_model =
  make_escaping_model

(** val api_freeable : heap_env -> addr_bytes -> freeable_truth **)

let api_freeable =
  freeable

(** val api_resolve_bases_to_free :
    heap_env -> addr_bytes -> resolved_free **)

let api_resolve_bases_to_free =
  resolve_bases_to_free

(** val api_free_bases :
    bool -> base_id0 list -> alloc_state -> alloc_state **)

let api_free_bases =
  free_bases

(** val api_builtin_malloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let api_builtin_malloc =
  builtin_malloc

(** val api_builtin_vla_alloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let api_builtin_vla_alloc =
  builtin_vla_alloc

(** val api_builtin_alloca :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let api_builtin_alloca =
  builtin_alloca

(** val api_builtin_calloc :
    alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes -> alloc_state ->
    alloc_builtin_res **)

let api_builtin_calloc =
  builtin_calloc

(** val api_builtin_free : addr_bytes -> alloc_state -> alloc_builtin_res **)

let api_builtin_free =
  builtin_free

(** val api_builtin_vla_free :
    addr_bytes -> alloc_state -> alloc_builtin_res **)

let api_builtin_vla_free =
  builtin_vla_free

(** val api_builtin_free_automatic_bases :
    Zarith_shim.z -> alloc_state -> alloc_state **)

let api_builtin_free_automatic_bases =
  builtin_free_automatic_bases

(** val api_builtin_realloc :
    bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
    alloc_state -> alloc_builtin_res **)

let api_builtin_realloc =
  builtin_realloc

(** val api_builtin_reallocarray :
    bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
    addr_bytes -> alloc_state -> alloc_builtin_res **)

let api_builtin_reallocarray =
  builtin_reallocarray

(** val api_check_if_base_is_leaked : base_id0 -> model -> bool **)

let api_check_if_base_is_leaked =
  check_if_base_is_leaked

(** val api_builtin_check_leak :
    alloc_state -> base_id0 list * alloc_state **)

let api_builtin_check_leak =
  builtin_check_leak

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
