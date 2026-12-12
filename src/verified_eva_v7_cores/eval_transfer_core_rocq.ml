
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

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



(** val bool_dec : bool -> bool -> bool **)

let bool_dec b1 b2 =
  if b1 then if b2 then true else false else if b2 then false else true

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

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let rec eq_dec p x0 =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        (fun _ -> false)
        x0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        x0)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun _ -> false)
        (fun _ -> true)
        x0)
      p
 end

module Z =
 struct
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

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let eq_dec x y =
    Zarith_shim.z_case
      (fun _ ->
      Zarith_shim.z_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> false)
        y)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun p0 -> Coq_Pos.eq_dec p p0)
        (fun _ -> false)
        y)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun _ -> false)
        (fun p0 -> Coq_Pos.eq_dec p p0)
        y)
      x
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

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list **)

let rec combine l l' =
  match l with
  | [] -> []
  | x :: tl ->
    (match l' with
     | [] -> []
     | y :: tl' -> (x, y) :: (combine tl tl'))

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

type truth =
| True
| False
| Unknown

(** val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let z_cast size signed v =
  let factor = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size in
  if signed
  then let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       Zarith_shim.z_sub
         (Zarith_shim.z_fmod (Zarith_shim.z_add v mask0) factor) mask0
  else Zarith_shim.z_fmod v factor

(** val option_map0 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map0 f = function
| Some x -> Some (f x)
| None -> None

(** val opt_map2 :
    ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option **)

let opt_map2 f o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Some (f a b)
               | None -> None)
  | None -> None

(** val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let min_le_elt mn elt =
  match mn with
  | Some m -> Zarith_shim.z_leb m elt
  | None -> true

(** val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let max_ge_elt mx elt =
  match mx with
  | Some m -> Zarith_shim.z_geb m elt
  | None -> true

(** val min_is_lower :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let min_is_lower mn1 mn2 =
  match mn1 with
  | Some m1 ->
    (match mn2 with
     | Some m2 -> Zarith_shim.z_leb m1 m2
     | None -> false)
  | None -> true

(** val max_is_greater :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let max_is_greater mx1 mx2 =
  match mx1 with
  | Some m1 ->
    (match mx2 with
     | Some m2 -> Zarith_shim.z_geb m1 m2
     | None -> false)
  | None -> true

(** val min_min :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let min_min x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val max_max :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let max_max x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val round_up_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_add
      (Zarith_shim.z_mul
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_sub (Zarith_shim.z_sub z0 r) Zarith_shim.z_one) m)
        m)
      r)
    m

(** val round_down_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_mul (Zarith_shim.z_fdiv (Zarith_shim.z_sub z0 r) m) m) r

(** val top : itv **)

let top =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val make_or_bottom :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> itv or_bottom **)

let make_or_bottom mn mx r m =
  match mn with
  | Some a ->
    (match mx with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else Value { min = mn; max = mx; rem = r; modu = m }
     | None -> Value { min = mn; max = mx; rem = r; modu = m })
  | None -> Value { min = mn; max = mx; rem = r; modu = m }

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t.modu) t.rem)
      (min_le_elt t.min x))
    (max_ge_elt t.max x)

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then (a, (Zarith_shim.z_one, Zarith_shim.z_zero))
  else let q = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let (g, p) = euclid_ext_aux r b in
       let (u, v) = p in
       (g, (v, (Zarith_shim.z_sub u (Zarith_shim.z_mul q v))))

(** val euclid_ext :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let euclid_ext a b =
  euclid_ext_aux b a

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val compute_first_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_first_common mn1 mn2 r m =
  match mn1 with
  | Some a1 ->
    (match mn2 with
     | Some a2 -> Some (round_up_to_r (Zarith_shim.z_max a1 a2) r m)
     | None -> Some (round_up_to_r a1 r m))
  | None ->
    (match mn2 with
     | Some a -> Some (round_up_to_r a r m)
     | None -> None)

(** val compute_last_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_last_common mx1 mx2 r m =
  match mx1 with
  | Some b1 ->
    (match mx2 with
     | Some b2 -> Some (round_down_to_r (Zarith_shim.z_min b1 b2) r m)
     | None -> Some (round_down_to_r b1 r m))
  | None ->
    (match mx2 with
     | Some b -> Some (round_down_to_r b r m)
     | None -> None)

(** val narrow : itv -> itv -> itv or_bottom **)

let narrow t1 t2 =
  let (g, p) = euclid_ext t1.modu t2.modu in
  let (u, _) = p in
  let diff = Zarith_shim.z_sub t2.rem t1.rem in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod diff g) Zarith_shim.z_zero
  then let k1 = Zarith_shim.z_mul u (Zarith_shim.z_fdiv diff g) in
       let x0 = Zarith_shim.z_add t1.rem (Zarith_shim.z_mul k1 t1.modu) in
       let m = Zarith_shim.z_lcm t1.modu t2.modu in
       let r = Zarith_shim.z_fmod x0 m in
       let mn = compute_first_common t1.min t2.min r m in
       let mx = compute_last_common t1.max t2.max r m in
       make_or_bottom mn mx r m
  else Bottom

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map0 Zarith_shim.z_opp t.max); max =
    (option_map0 Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

(** val sub : itv -> itv -> itv **)

let sub t1 t2 =
  add t1 (neg t2)

type ext_value =
| Ninf
| Pinf
| Val of Zarith_shim.z

(** val inject_min : Zarith_shim.z option -> ext_value **)

let inject_min = function
| Some v -> Val v
| None -> Ninf

(** val inject_max : Zarith_shim.z option -> ext_value **)

let inject_max = function
| Some v -> Val v
| None -> Pinf

(** val ext_mul : ext_value -> ext_value -> ext_value **)

let ext_mul x y =
  match x with
  | Ninf ->
    (match y with
     | Ninf -> Pinf
     | Pinf -> Ninf
     | Val v ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Ninf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Pinf
            else Val Zarith_shim.z_zero)
  | Pinf ->
    (match y with
     | Val v ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Pinf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Ninf
            else Val Zarith_shim.z_zero
     | x0 -> x0)
  | Val v ->
    (match y with
     | Ninf ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Ninf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Pinf
            else Val Zarith_shim.z_zero
     | Pinf ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Pinf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Ninf
            else Val Zarith_shim.z_zero
     | Val v2 -> Val (Zarith_shim.z_mul v v2))

(** val ext_min : ext_value -> ext_value -> ext_value **)

let ext_min x y =
  match x with
  | Ninf -> Ninf
  | Pinf -> (match y with
             | Ninf -> Ninf
             | _ -> y)
  | Val a ->
    (match y with
     | Ninf -> Ninf
     | Pinf -> x
     | Val b -> Val (Zarith_shim.z_min a b))

(** val ext_max : ext_value -> ext_value -> ext_value **)

let ext_max x y =
  match x with
  | Ninf -> (match y with
             | Pinf -> Pinf
             | _ -> y)
  | Pinf -> Pinf
  | Val a ->
    (match y with
     | Ninf -> x
     | Pinf -> Pinf
     | Val b -> Val (Zarith_shim.z_max a b))

(** val ext_proj : ext_value -> Zarith_shim.z option **)

let ext_proj = function
| Val v -> Some v
| _ -> None

(** val mul : itv -> itv -> itv **)

let mul t1 t2 =
  let min1 = inject_min t1.min in
  let max1 = inject_max t1.max in
  let min2 = inject_min t2.min in
  let max2 = inject_max t2.max in
  let a = ext_mul min1 min2 in
  let b = ext_mul min1 max2 in
  let c = ext_mul max1 min2 in
  let d = ext_mul max1 max2 in
  let mn = ext_min (ext_min a b) (ext_min c d) in
  let mx = ext_max (ext_max a b) (ext_max c d) in
  let m =
    Zarith_shim.z_gcd
      (Zarith_shim.z_gcd (Zarith_shim.z_mul t1.modu t2.modu)
        (Zarith_shim.z_mul t1.rem t2.modu))
      (Zarith_shim.z_mul t2.rem t1.modu)
  in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_mul t1.rem t2.rem) m in
  { min = (ext_proj mn); max = (ext_proj mx); rem = r; modu = m }

(** val cast : Zarith_shim.z -> bool -> itv -> itv **)

let cast size signed t =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then top
  else let factor =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size
       in
       let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       let best_effort =
         let m = Zarith_shim.z_gcd factor t.modu in
         let r = Zarith_shim.z_fmod t.rem m in
         let lo =
           if signed then Zarith_shim.z_opp mask0 else Zarith_shim.z_zero
         in
         let hi =
           if signed
           then Zarith_shim.z_sub mask0 Zarith_shim.z_one
           else Zarith_shim.z_sub factor Zarith_shim.z_one
         in
         { min = (Some (round_up_to_r lo r m)); max = (Some
         (round_down_to_r hi r m)); rem = r; modu = m }
       in
       (match t.min with
        | Some mn ->
          (match t.max with
           | Some mx ->
             let hb_mn =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mn mask0) factor
               else Zarith_shim.z_fdiv mn factor
             in
             let hb_mx =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mx mask0) factor
               else Zarith_shim.z_fdiv mx factor
             in
             if Zarith_shim.z_eqb hb_mn hb_mx
             then if Zarith_shim.z_eqb hb_mn Zarith_shim.z_zero
                  then t
                  else let mn' = z_cast size signed mn in
                       let mx' = z_cast size signed mx in
                       let r' = Zarith_shim.z_fmod mn' t.modu in
                       { min = (Some mn'); max = (Some mx'); rem = r'; modu =
                       t.modu }
             else best_effort
           | None -> best_effort)
        | None -> best_effort)

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val forward_le : itv -> itv -> truth **)

let forward_le t1 t2 =
  match t1.max with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_leb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max with
                | Some mx2 ->
                  if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max with
           | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max with
        | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_lt : itv -> itv -> truth **)

let forward_lt t1 t2 =
  match t1.max with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_ltb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max with
                | Some mx2 ->
                  if Zarith_shim.z_geb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max with
           | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max with
        | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_eq : itv -> itv -> truth **)

let forward_eq t1 t2 =
  match t1.min with
  | Some a1 ->
    (match t1.max with
     | Some b1 ->
       (match t2.min with
        | Some a2 ->
          (match t2.max with
           | Some b2 ->
             if (&&)
                  ((&&) (Zarith_shim.z_eqb a1 b1) (Zarith_shim.z_eqb a2 b2))
                  (Zarith_shim.z_eqb a1 a2)
             then True
             else (match narrow t1 t2 with
                   | Bottom -> False
                   | Value _ -> Unknown)
           | None ->
             (match narrow t1 t2 with
              | Bottom -> False
              | Value _ -> Unknown))
        | None ->
          (match narrow t1 t2 with
           | Bottom -> False
           | Value _ -> Unknown))
     | None -> (match narrow t1 t2 with
                | Bottom -> False
                | Value _ -> Unknown))
  | None -> (match narrow t1 t2 with
             | Bottom -> False
             | Value _ -> Unknown)

(** val forward_comp : relation -> itv -> itv -> truth **)

let forward_comp op t1 t2 =
  match op with
  | Lt -> forward_lt t1 t2
  | Le -> forward_le t1 t2
  | Gt -> forward_lt t2 t1
  | Ge -> forward_le t2 t1
  | Eq -> forward_eq t1 t2
  | Ne -> inv_truth (forward_eq t1 t2)

(** val diff_if_one : itv -> itv -> itv or_bottom **)

let diff_if_one l r =
  match r.min with
  | Some a ->
    (match r.max with
     | Some b ->
       if Zarith_shim.z_eqb a b
       then (match l.min with
             | Some mn ->
               if Zarith_shim.z_eqb mn a
               then make_or_bottom (Some (Zarith_shim.z_add mn l.modu)) l.max
                      l.rem l.modu
               else (match l.max with
                     | Some mx ->
                       if Zarith_shim.z_eqb mx a
                       then make_or_bottom l.min (Some
                              (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                       else Value l
                     | None -> Value l)
             | None ->
               (match l.max with
                | Some mx ->
                  if Zarith_shim.z_eqb mx a
                  then make_or_bottom l.min (Some
                         (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                  else Value l
                | None -> Value l))
       else Value l
     | None -> Value l)
  | None -> Value l

(** val backward_comp_left : relation -> itv -> itv -> itv or_bottom **)

let backward_comp_left op l r =
  match op with
  | Lt -> narrow l (inject_range None (option_map0 Zarith_shim.z_pred r.max))
  | Le -> narrow l (inject_range None r.max)
  | Gt -> narrow l (inject_range (option_map0 Zarith_shim.z_succ r.min) None)
  | Ge -> narrow l (inject_range r.min None)
  | Eq -> narrow l r
  | Ne -> diff_if_one l r

type alarm_kind =
| AKDivisionByZero
| AKSignedOverflow
| AKShift
| AKIndexOutOfBound
| AKMemoryAccess
| AKInitialization
| AKDangling
| AKFloatToInt
| AKIsNanOrInfinite
| AKPointerComparison

(** val alarm_kind_index : alarm_kind -> Zarith_shim.z **)

let alarm_kind_index = function
| AKDivisionByZero -> Zarith_shim.z_zero
| AKSignedOverflow -> Zarith_shim.z_one
| AKShift -> (Zarith_shim.z_2p Zarith_shim.z_one)
| AKIndexOutOfBound -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| AKMemoryAccess -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| AKInitialization -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| AKDangling -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| AKFloatToInt -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| AKIsNanOrInfinite ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| AKPointerComparison ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

(** val ik_min : ikind -> Zarith_shim.z **)

let ik_min k =
  if k.ik_signed
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub k.ik_size Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val ik_max : ikind -> Zarith_shim.z **)

let ik_max k =
  if k.ik_signed
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub k.ik_size Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k.ik_size)
         Zarith_shim.z_one

(** val wrap : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let wrap k z0 =
  z_cast k.ik_size k.ik_signed z0

(** val range_itv : ikind -> itv **)

let range_itv k =
  inject_range (Some (ik_min k)) (Some (ik_max k))

(** val k_int : ikind **)

let k_int =
  { ik_size = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))); ik_signed =
    true }

type unop =
| UNeg
| UBNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BCmp of relation

type expr =
| EConst of Zarith_shim.z * ikind
| EVar of Zarith_shim.z * Zarith_shim.z * ikind
| EMem of expr * Zarith_shim.z * ikind
| EUnop of unop * expr * ikind
| EBinop of binop * expr * expr * ikind
| ECast of ikind * expr

(** val ekind : expr -> ikind **)

let ekind = function
| EConst (_, k) -> k
| EVar (_, _, k) -> k
| EMem (_, _, k) -> k
| EUnop (_, _, k) -> k
| EBinop (_, _, _, k) -> k
| ECast (k, _) -> k

(** val relation_eq_dec : relation -> relation -> bool **)

let relation_eq_dec r1 r2 =
  match r1 with
  | Lt -> (match r2 with
           | Lt -> true
           | _ -> false)
  | Le -> (match r2 with
           | Le -> true
           | _ -> false)
  | Gt -> (match r2 with
           | Gt -> true
           | _ -> false)
  | Ge -> (match r2 with
           | Ge -> true
           | _ -> false)
  | Eq -> (match r2 with
           | Eq -> true
           | _ -> false)
  | Ne -> (match r2 with
           | Ne -> true
           | _ -> false)

(** val ikind_eq_dec : ikind -> ikind -> bool **)

let ikind_eq_dec k1 k2 =
  let { ik_size = ik_size0; ik_signed = ik_signed0 } = k1 in
  let { ik_size = ik_size1; ik_signed = ik_signed1 } = k2 in
  if Z.eq_dec ik_size0 ik_size1 then bool_dec ik_signed0 ik_signed1 else false

(** val unop_eq_dec : unop -> unop -> bool **)

let unop_eq_dec o1 o2 =
  match o1 with
  | UNeg -> (match o2 with
             | UNeg -> true
             | _ -> false)
  | UBNot -> (match o2 with
              | UBNot -> true
              | _ -> false)
  | ULNot -> (match o2 with
              | ULNot -> true
              | _ -> false)

(** val binop_eq_dec : binop -> binop -> bool **)

let binop_eq_dec o1 o2 =
  match o1 with
  | BAdd -> (match o2 with
             | BAdd -> true
             | _ -> false)
  | BSub -> (match o2 with
             | BSub -> true
             | _ -> false)
  | BMul -> (match o2 with
             | BMul -> true
             | _ -> false)
  | BDiv -> (match o2 with
             | BDiv -> true
             | _ -> false)
  | BMod -> (match o2 with
             | BMod -> true
             | _ -> false)
  | BCmp r -> (match o2 with
               | BCmp r0 -> relation_eq_dec r r0
               | _ -> false)

(** val expr_eq_dec : expr -> expr -> bool **)

let rec expr_eq_dec e x =
  match e with
  | EConst (z0, k) ->
    (match x with
     | EConst (z1, k0) -> if Z.eq_dec z0 z1 then ikind_eq_dec k k0 else false
     | _ -> false)
  | EVar (x0, off, k) ->
    (match x with
     | EVar (x1, off0, k0) ->
       if Z.eq_dec x0 x1
       then if Z.eq_dec off off0 then ikind_eq_dec k k0 else false
       else false
     | _ -> false)
  | EMem (p, off, k) ->
    (match x with
     | EMem (p0, off0, k0) ->
       if expr_eq_dec p p0
       then if Z.eq_dec off off0 then ikind_eq_dec k k0 else false
       else false
     | _ -> false)
  | EUnop (op, e0, k) ->
    (match x with
     | EUnop (op0, e1, k0) ->
       if unop_eq_dec op op0
       then if expr_eq_dec e0 e1 then ikind_eq_dec k k0 else false
       else false
     | _ -> false)
  | EBinop (op, e1, e2, k) ->
    (match x with
     | EBinop (op0, e3, e4, k0) ->
       if binop_eq_dec op op0
       then if expr_eq_dec e1 e3
            then if expr_eq_dec e2 e4 then ikind_eq_dec k k0 else false
            else false
       else false
     | _ -> false)
  | ECast (k, e0) ->
    (match x with
     | ECast (k0, e1) ->
       if ikind_eq_dec k k0 then expr_eq_dec e0 e1 else false
     | _ -> false)

type vinfo = { vi_cells : Zarith_shim.z; vi_volatile : bool }

type venv = (Zarith_shim.z * vinfo) list

(** val vlookup : venv -> Zarith_shim.z -> vinfo option **)

let rec vlookup e x =
  match e with
  | [] -> None
  | p :: r ->
    let (y, vi) = p in if Zarith_shim.z_eqb x y then Some vi else vlookup r x

(** val validb : venv -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let validb e b off =
  match vlookup e b with
  | Some vi ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero off)
      (Zarith_shim.z_ltb off vi.vi_cells)
  | None -> false

(** val is_volb : venv -> Zarith_shim.z -> bool **)

let is_volb e b =
  match vlookup e b with
  | Some vi -> vi.vi_volatile
  | None -> false

type alarm =
| AEva of alarm_kind
| AOverlap

(** val a_div0 : alarm **)

let a_div0 =
  AEva AKDivisionByZero

(** val a_ovf : alarm **)

let a_ovf =
  AEva AKSignedOverflow

(** val a_mem : alarm **)

let a_mem =
  AEva AKMemoryAccess

(** val a_init : alarm **)

let a_init =
  AEva AKInitialization

type acell = { ac_val : itv option; ac_uninit : bool }

type amem = Zarith_shim.z -> Zarith_shim.z -> acell

(** val astore : amem -> Zarith_shim.z -> Zarith_shim.z -> acell -> amem **)

let astore s b off c b' o' =
  if (&&) (Zarith_shim.z_eqb b' b) (Zarith_shim.z_eqb o' off)
  then c
  else s b' o'

(** val join_opt : itv option -> itv option -> itv option **)

let join_opt a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (join x y)
               | None -> Some x)
  | None -> b

(** val join_cell : acell -> acell -> acell **)

let join_cell c1 c2 =
  { ac_val = (join_opt c1.ac_val c2.ac_val); ac_uninit =
    ((||) c1.ac_uninit c2.ac_uninit) }

(** val join_amem : amem -> amem -> amem **)

let join_amem s1 s2 b o =
  join_cell (s1 b o) (s2 b o)

type reductness =
| Unreduced
| Reduced
| Created
| Dull

type reduction_kind =
| Neither
| Forward
| Backward

(** val reductness_eqb : reductness -> reductness -> bool **)

let reductness_eqb a b =
  match a with
  | Unreduced -> (match b with
                  | Unreduced -> true
                  | _ -> false)
  | Reduced -> (match b with
                | Reduced -> true
                | _ -> false)
  | Created -> (match b with
                | Created -> true
                | _ -> false)
  | Dull -> (match b with
             | Dull -> true
             | _ -> false)

(** val reduction_eqb : reduction_kind -> reduction_kind -> bool **)

let reduction_eqb a b =
  match a with
  | Neither -> (match b with
                | Neither -> true
                | _ -> false)
  | Forward -> (match b with
                | Forward -> true
                | _ -> false)
  | Backward -> (match b with
                 | Backward -> true
                 | _ -> false)

type vrecord = { vr_value : itv; vr_reductness : reductness;
                 vr_volatile : bool; vr_alarms : alarm list;
                 vr_reduction : reduction_kind; vr_loc : Zarith_shim.z list }

type valuation = (expr * vrecord) list

(** val vfind : valuation -> expr -> vrecord option **)

let rec vfind v e =
  match v with
  | [] -> None
  | p :: v' ->
    let (e', r) = p in if expr_eq_dec e e' then Some r else vfind v' e

(** val vadd : valuation -> expr -> vrecord -> valuation **)

let vadd v e r =
  (e, r) :: v

(** val reduce_record : vrecord -> reduction_kind -> itv -> vrecord **)

let reduce_record r kind v =
  { vr_value = v; vr_reductness =
    (match r.vr_reductness with
     | Unreduced -> (match kind with
                     | Neither -> Unreduced
                     | _ -> Reduced)
     | x -> x);
    vr_volatile = r.vr_volatile; vr_alarms = r.vr_alarms; vr_reduction = kind;
    vr_loc = r.vr_loc }

(** val vreduce : valuation -> expr -> reduction_kind -> itv -> valuation **)

let vreduce v e kind v0 =
  match vfind v e with
  | Some r -> if r.vr_volatile then v else vadd v e (reduce_record r kind v0)
  | None -> v

(** val singleton : Zarith_shim.z -> itv **)

let singleton =
  inject_singleton

(** val zero_one : itv **)

let zero_one =
  inject_range (Some Zarith_shim.z_zero) (Some Zarith_shim.z_one)

(** val handle_overflow : ikind -> itv -> itv or_bottom * alarm list **)

let handle_overflow k v =
  if k.ik_signed
  then if is_included v (range_itv k)
       then ((Value v), [])
       else ((narrow v (range_itv k)), (a_ovf :: []))
  else ((Value (cast k.ik_size false v)), [])

(** val lnot_itv : itv -> itv **)

let lnot_itv v =
  if negb (mem Zarith_shim.z_zero v)
  then singleton Zarith_shim.z_zero
  else if is_included v (singleton Zarith_shim.z_zero)
       then singleton Zarith_shim.z_one
       else zero_one

(** val cmp_itv : relation -> itv -> itv -> itv **)

let cmp_itv r v1 v2 =
  match forward_comp r v1 v2 with
  | True -> singleton Zarith_shim.z_one
  | False -> singleton Zarith_shim.z_zero
  | Unknown -> zero_one

(** val unop_abs : unop -> ikind -> itv -> itv or_bottom * alarm list **)

let unop_abs op k v =
  match op with
  | UNeg -> handle_overflow k (neg v)
  | UBNot -> ((Value (range_itv k)), [])
  | ULNot -> ((Value (lnot_itv v)), [])

(** val div_alarms : ikind -> itv -> itv -> alarm list **)

let div_alarms k v1 v2 =
  app (if mem Zarith_shim.z_zero v2 then a_div0 :: [] else [])
    (if (&&) k.ik_signed
          (negb
            ((&&) (is_included v1 (range_itv k))
              ((||) (negb (mem (ik_min k) v1))
                (negb (mem (Zarith_shim.z_opp Zarith_shim.z_one) v2)))))
     then a_ovf :: []
     else [])

(** val binop_abs :
    binop -> ikind -> itv -> itv -> itv or_bottom * alarm list **)

let binop_abs op k v1 v2 =
  match op with
  | BAdd -> handle_overflow k (add v1 v2)
  | BSub -> handle_overflow k (sub v1 v2)
  | BMul -> handle_overflow k (mul v1 v2)
  | BCmp r -> ((Value (cmp_itv r v1 v2)), [])
  | _ -> ((Value (range_itv k)), (div_alarms k v1 v2))

(** val cast_abs : ikind -> itv -> itv **)

let cast_abs k v =
  cast k.ik_size k.ik_signed v

(** val zrange : Zarith_shim.z -> int -> Zarith_shim.z list **)

let rec zrange lo n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n' -> lo :: (zrange (Zarith_shim.z_add lo Zarith_shim.z_one) n'))
    n

(** val enum_itv : itv -> Zarith_shim.z list option **)

let enum_itv t =
  match t.min with
  | Some lo ->
    (match t.max with
     | Some hi ->
       if (&&)
            (Zarith_shim.z_leb (Zarith_shim.z_sub hi lo) (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))))))))
            (Zarith_shim.z_leb lo hi)
       then Some
              (filter (fun z0 -> mem z0 t)
                (zrange lo
                  ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                    (Zarith_shim.z_add (Zarith_shim.z_sub hi lo)
                      Zarith_shim.z_one))))
       else None
     | None -> None)
  | None -> None

(** val candidates :
    venv -> itv -> Zarith_shim.z -> Zarith_shim.z list * bool **)

let candidates e pv off =
  match enum_itv pv with
  | Some l ->
    ((filter (fun b -> validb e b off) l),
      (existsb (fun b -> negb (validb e b off)) l))
  | None ->
    ((filter (fun b -> (&&) (mem b pv) (validb e b off)) (map fst e)), true)

(** val hull : Zarith_shim.z list -> itv **)

let hull = function
| [] -> top
| b :: r -> fold_left (fun acc x -> join acc (singleton x)) r (singleton b)

(** val read_bases :
    venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> ikind -> (itv
    option * bool) * bool **)

let rec read_bases e s bs off k =
  match bs with
  | [] -> ((None, false), false)
  | b :: r ->
    let (p, vo) = read_bases e s r off k in
    let (v, u) = p in
    if is_volb e b
    then (((join_opt (Some (range_itv k)) v), u), true)
    else (((join_opt (s b off).ac_val v), ((||) (s b off).ac_uninit u)), vo)

type fres = { fr_val : itv or_bottom; fr_alarms : alarm list; fr_vol : bool }

(** val finish :
    valuation -> expr -> itv or_bottom -> alarm list -> alarm list -> bool ->
    valuation * fres **)

let finish v e ov al_pre al vol =
  match ov with
  | Bottom ->
    (v, { fr_val = Bottom; fr_alarms = (app al_pre al); fr_vol = vol })
  | Value v0 ->
    ((vadd v e { vr_value = v0; vr_reductness = Created; vr_volatile = vol;
       vr_alarms = (app al_pre al); vr_reduction =
       (match al with
        | [] -> Neither
        | _ :: _ -> Forward);
       vr_loc = [] }),
      { fr_val = (Value v0); fr_alarms = (app al_pre al); fr_vol = vol })

(** val lval_result :
    valuation -> expr -> itv option -> bool -> bool -> alarm list ->
    Zarith_shim.z list -> valuation * fres **)

let lval_result v e ov u vo al_pre bases =
  let al = app al_pre (if u then a_init :: [] else []) in
  (match ov with
   | Some v0 ->
     ((vadd v e { vr_value = v0; vr_reductness =
        (if u then Reduced else Unreduced); vr_volatile = vo; vr_alarms = al;
        vr_reduction = (if u then Forward else Neither); vr_loc = bases }),
       { fr_val = (Value v0); fr_alarms = al; fr_vol = vo })
   | None -> (v, { fr_val = Bottom; fr_alarms = al; fr_vol = vo }))

(** val fwd : venv -> amem -> valuation -> expr -> valuation * fres **)

let rec fwd e s v e0 =
  match vfind v e0 with
  | Some r ->
    (v, { fr_val = (Value r.vr_value); fr_alarms = r.vr_alarms; fr_vol =
      r.vr_volatile })
  | None ->
    (match e0 with
     | EConst (z0, _) ->
       ((vadd v e0 { vr_value = (singleton z0); vr_reductness = Dull;
          vr_volatile = false; vr_alarms = []; vr_reduction = Neither;
          vr_loc = [] }),
         { fr_val = (Value (singleton z0)); fr_alarms = []; fr_vol = false })
     | EVar (x, off, k) ->
       if validb e x off
       then let (p, vo) = read_bases e s (x :: []) off k in
            let (ov, u) = p in lval_result v e0 ov u vo [] (x :: [])
       else (v, { fr_val = Bottom; fr_alarms = (a_mem :: []); fr_vol =
              false })
     | EMem (p, off, k) ->
       let (v1, rp) = fwd e s v p in
       (match rp.fr_val with
        | Bottom -> (v1, rp)
        | Value pv ->
          let (bases, inv) = candidates e pv off in
          let am = if inv then a_mem :: [] else [] in
          (match bases with
           | [] ->
             (v1, { fr_val = Bottom; fr_alarms = (app rp.fr_alarms am);
               fr_vol = rp.fr_vol })
           | _ :: _ ->
             let v2 =
               if inv
               then (match narrow pv (hull bases) with
                     | Bottom -> v1
                     | Value t -> vreduce v1 p Forward t)
               else v1
             in
             let (p0, vo) = read_bases e s bases off k in
             let (ov, u) = p0 in
             lval_result v2 e0 ov u ((||) rp.fr_vol vo) (app rp.fr_alarms am)
               bases))
     | EUnop (op, e1, k) ->
       let (v1, r1) = fwd e s v e1 in
       (match r1.fr_val with
        | Bottom -> (v1, r1)
        | Value v2 ->
          let (ov, al) = unop_abs op k v2 in
          finish v1 e0 ov r1.fr_alarms al r1.fr_vol)
     | EBinop (op, e1, e2, k) ->
       let (v1, r1) = fwd e s v e1 in
       (match r1.fr_val with
        | Bottom -> (v1, r1)
        | Value v2 ->
          let (v3, r2) = fwd e s v1 e2 in
          (match r2.fr_val with
           | Bottom ->
             (v3, { fr_val = Bottom; fr_alarms =
               (app r1.fr_alarms r2.fr_alarms); fr_vol =
               ((||) r1.fr_vol r2.fr_vol) })
           | Value v4 ->
             let (ov, al) = binop_abs op k v2 v4 in
             let vol = (||) r1.fr_vol r2.fr_vol in
             let al_pre = app r1.fr_alarms r2.fr_alarms in
             (match op with
              | BDiv ->
                if mem Zarith_shim.z_zero v4
                then (match diff_if_one v4 (singleton Zarith_shim.z_zero) with
                      | Bottom ->
                        (v3, { fr_val = Bottom; fr_alarms = (app al_pre al);
                          fr_vol = vol })
                      | Value t2 ->
                        finish (vreduce v3 e2 Forward t2) e0 ov al_pre al vol)
                else finish v3 e0 ov al_pre al vol
              | BMod ->
                if mem Zarith_shim.z_zero v4
                then (match diff_if_one v4 (singleton Zarith_shim.z_zero) with
                      | Bottom ->
                        (v3, { fr_val = Bottom; fr_alarms = (app al_pre al);
                          fr_vol = vol })
                      | Value t2 ->
                        finish (vreduce v3 e2 Forward t2) e0 ov al_pre al vol)
                else finish v3 e0 ov al_pre al vol
              | _ -> finish v3 e0 ov al_pre al vol)))
     | ECast (k, e1) ->
       let (v1, r1) = fwd e s v e1 in
       (match r1.fr_val with
        | Bottom -> (v1, r1)
        | Value v2 ->
          finish v1 e0 (Value (cast_abs k v2)) r1.fr_alarms [] r1.fr_vol))

(** val backward_reduction :
    itv -> reduction_kind -> itv option -> (itv * reduction_kind) option
    or_bottom **)

let backward_reduction old red nv =
  let fwdr = reduction_eqb red Forward in
  (match nv with
   | Some v ->
     (match narrow old v with
      | Bottom -> Bottom
      | Value w ->
        Value
          (if is_included old w
           then if fwdr then Some (old, Neither) else None
           else Some (w, Backward)))
   | None -> Value (if fwdr then Some (old, Neither) else None))

(** val swap_rel : relation -> relation **)

let swap_rel = function
| Lt -> Gt
| Le -> Ge
| Gt -> Lt
| Ge -> Le
| x -> x

(** val neg_rel : relation -> relation **)

let neg_rel = function
| Lt -> Ge
| Le -> Gt
| Gt -> Le
| Ge -> Lt
| Eq -> Ne
| Ne -> Eq

(** val both :
    itv or_bottom -> itv or_bottom -> (itv option * itv option) or_bottom **)

let both a b =
  match a with
  | Bottom -> Bottom
  | Value t1 ->
    (match b with
     | Bottom -> Bottom
     | Value t2 -> Value ((Some t1), (Some t2)))

(** val cmp_back :
    relation -> itv -> itv -> (itv option * itv option) or_bottom **)

let cmp_back r a1 a2 =
  both (backward_comp_left r a1 a2) (backward_comp_left (swap_rel r) a2 a1)

(** val binop_back :
    binop -> ikind -> itv -> itv -> itv -> (itv option * itv option) or_bottom **)

let binop_back op k a1 a2 w =
  match op with
  | BAdd ->
    Value
      (if k.ik_signed
       then ((Some (sub w a2)), (Some (sub w a1)))
       else (None, None))
  | BSub ->
    Value
      (if k.ik_signed
       then ((Some (add w a2)), (Some (sub a1 w)))
       else (None, None))
  | BCmp r ->
    if is_included w (singleton Zarith_shim.z_one)
    then cmp_back r a1 a2
    else if is_included w (singleton Zarith_shim.z_zero)
         then cmp_back (neg_rel r) a1 a2
         else Value (None, None)
  | _ -> Value (None, None)

(** val unop_back :
    unop -> ikind -> itv option -> itv -> itv option or_bottom **)

let unop_back op k a1 w =
  match op with
  | UNeg -> Value (if k.ik_signed then Some (neg w) else None)
  | UBNot -> Value None
  | ULNot ->
    if is_included w (singleton Zarith_shim.z_zero)
    then (match a1 with
          | Some a ->
            (match diff_if_one a (singleton Zarith_shim.z_zero) with
             | Bottom -> Bottom
             | Value t -> Value (Some t))
          | None -> Value None)
    else if is_included w (singleton Zarith_shim.z_one)
         then Value (Some (singleton Zarith_shim.z_zero))
         else Value None

(** val cell_compat :
    amem -> Zarith_shim.z -> Zarith_shim.z -> itv -> bool **)

let cell_compat s b off w =
  match (s b off).ac_val with
  | Some t -> (match narrow t w with
               | Bottom -> false
               | Value _ -> true)
  | None -> false

(** val bwd :
    venv -> amem -> valuation -> expr -> itv option -> valuation or_bottom **)

let rec bwd e s v e0 nv =
  match vfind v e0 with
  | Some r ->
    (match backward_reduction r.vr_value r.vr_reduction nv with
     | Bottom -> Bottom
     | Value o ->
       (match o with
        | Some p ->
          let (w, kind) = p in
          let v1 =
            if r.vr_volatile then v else vadd v e0 (reduce_record r kind w)
          in
          (match e0 with
           | EMem (p0, off, _) ->
             (match filter (fun b ->
                      (||) (is_volb e b) (cell_compat s b off w)) r.vr_loc with
              | [] -> Bottom
              | z0 :: l -> bwd e s v1 p0 (Some (hull (z0 :: l))))
           | EUnop (op, e1, k) ->
             (match unop_back op k
                      (option_map (fun v0 -> v0.vr_value) (vfind v1 e1)) w with
              | Bottom -> Bottom
              | Value n1 -> bwd e s v1 e1 n1)
           | EBinop (op, e1, e2, k) ->
             (match vfind v1 e1 with
              | Some r1 ->
                (match vfind v1 e2 with
                 | Some r2 ->
                   (match binop_back op k r1.vr_value r2.vr_value w with
                    | Bottom -> Bottom
                    | Value p0 ->
                      let (n1, n2) = p0 in
                      (match bwd e s v1 e1 n1 with
                       | Bottom -> Bottom
                       | Value v2 -> bwd e s v2 e2 n2))
                 | None ->
                   (match bwd e s v1 e1 None with
                    | Bottom -> Bottom
                    | Value v2 -> bwd e s v2 e2 None))
              | None ->
                (match bwd e s v1 e1 None with
                 | Bottom -> Bottom
                 | Value v2 -> bwd e s v2 e2 None))
           | ECast (k, e1) ->
             (match vfind v1 e1 with
              | Some r1 ->
                bwd e s v1 e1
                  (if is_included r1.vr_value (range_itv k)
                   then Some w
                   else None)
              | None -> bwd e s v1 e1 None)
           | _ -> Value v1)
        | None ->
          (match e0 with
           | EMem (p, _, _) -> bwd e s v p None
           | EUnop (_, p, _) -> bwd e s v p None
           | EBinop (_, e1, e2, _) ->
             (match bwd e s v e1 None with
              | Bottom -> Bottom
              | Value v' -> bwd e s v' e2 None)
           | ECast (_, p) -> bwd e s v p None
           | _ -> Value v)))
  | None -> Value v

(** val write_back : venv -> expr -> vrecord -> amem -> amem **)

let write_back e e0 r s =
  match e0 with
  | EVar (_, off, _) ->
    if (&&) (reductness_eqb r.vr_reductness Reduced) (negb r.vr_volatile)
    then (match r.vr_loc with
          | [] -> s
          | b :: l ->
            (match l with
             | [] ->
               if is_volb e b
               then s
               else astore s b off { ac_val = (Some r.vr_value); ac_uninit =
                      false }
             | _ :: _ -> s))
    else s
  | EMem (_, off, _) ->
    if (&&) (reductness_eqb r.vr_reductness Reduced) (negb r.vr_volatile)
    then (match r.vr_loc with
          | [] -> s
          | b :: l ->
            (match l with
             | [] ->
               if is_volb e b
               then s
               else astore s b off { ac_val = (Some r.vr_value); ac_uninit =
                      false }
             | _ :: _ -> s))
    else s
  | _ -> s

(** val update : venv -> valuation -> amem -> amem **)

let rec update e v s =
  match v with
  | [] -> s
  | p :: v' -> let (e0, r) = p in write_back e e0 r (update e v' s)

(** val cond_expr : expr -> bool -> expr **)

let cond_expr e positive0 =
  EBinop ((BCmp (if positive0 then Eq else Ne)), e, (EConst
    (Zarith_shim.z_zero, (ekind e))), k_int)

(** val reduce :
    venv -> amem -> expr -> bool -> amem or_bottom * alarm list **)

let reduce e s e0 positive0 =
  let c = cond_expr e0 positive0 in
  let (v, r) = fwd e s [] c in
  (match r.fr_val with
   | Bottom -> (Bottom, r.fr_alarms)
   | Value _ ->
     (match bwd e s v c (Some (singleton Zarith_shim.z_zero)) with
      | Bottom -> (Bottom, r.fr_alarms)
      | Value v' -> ((Value (update e v' s)), r.fr_alarms)))

type lhost =
| HVar of Zarith_shim.z
| HMem of expr

type lval = { lv_host : lhost; lv_off : Zarith_shim.z; lv_kind : ikind;
              lv_bf : Zarith_shim.z option }

(** val lvaluate :
    venv -> amem -> valuation -> lval -> (valuation * Zarith_shim.z list
    option) * alarm list **)

let lvaluate e s v lv =
  match lv.lv_host with
  | HVar x ->
    if validb e x lv.lv_off
    then ((v, (Some (x :: []))), [])
    else ((v, None), (a_mem :: []))
  | HMem p ->
    let (v1, r) = fwd e s v p in
    (match r.fr_val with
     | Bottom -> ((v1, None), r.fr_alarms)
     | Value pv ->
       let (bases, inv) = candidates e pv lv.lv_off in
       let al = app r.fr_alarms (if inv then a_mem :: [] else []) in
       (match bases with
        | [] -> ((v1, None), al)
        | _ :: _ -> ((v1, (Some bases)), al)))

(** val weak_store :
    amem -> Zarith_shim.z list -> Zarith_shim.z -> acell -> amem **)

let weak_store s bases off c b o =
  if (&&) (Zarith_shim.z_eqb o off) (existsb (Zarith_shim.z_eqb b) bases)
  then join_cell (s b o) c
  else s b o

(** val write_cell :
    amem -> Zarith_shim.z list -> Zarith_shim.z -> acell -> amem **)

let write_cell s bases off c =
  match bases with
  | [] -> weak_store s bases off c
  | b :: l ->
    (match l with
     | [] -> astore s b off c
     | _ :: _ -> weak_store s bases off c)

(** val bf_abs : lval -> itv -> itv **)

let bf_abs lv v =
  match lv.lv_bf with
  | Some w ->
    if Zarith_shim.z_leb Zarith_shim.z_one w
    then cast w lv.lv_kind.ik_signed v
    else top
  | None -> v

(** val copy_source : bool -> lval -> expr -> lval option **)

let copy_source copy lv e =
  if copy
  then (match lv.lv_bf with
        | Some _ -> None
        | None ->
          (match e with
           | EVar (x, off, k) ->
             if ikind_eq_dec k lv.lv_kind
             then Some { lv_host = (HVar x); lv_off = off; lv_kind = k;
                    lv_bf = None }
             else None
           | EMem (p, off, k) ->
             if ikind_eq_dec k lv.lv_kind
             then Some { lv_host = (HMem p); lv_off = off; lv_kind = k;
                    lv_bf = None }
             else None
           | _ -> None))
  else None

(** val read_raw :
    venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> ikind -> acell **)

let read_raw e s bases off k =
  let (p, _) = read_bases e s bases off k in
  let (v, u) = p in { ac_val = v; ac_uninit = u }

(** val assign :
    venv -> amem -> lval -> expr -> bool -> amem or_bottom * alarm list **)

let assign e s lv e0 copy =
  let (p, al0) = lvaluate e s [] lv in
  let (v0, ob) = p in
  (match ob with
   | Some bases ->
     (match copy_source copy lv e0 with
      | Some rlv ->
        let (p0, al1) = lvaluate e s v0 rlv in
        let (_, orb) = p0 in
        (match orb with
         | Some rbases ->
           ((Value
             (write_cell s bases lv.lv_off
               (read_raw e s rbases rlv.lv_off rlv.lv_kind))),
             (app al0 al1))
         | None -> (Bottom, (app al0 al1)))
      | None ->
        let (v1, r) = fwd e s v0 e0 in
        (match r.fr_val with
         | Bottom -> (Bottom, (app al0 r.fr_alarms))
         | Value v ->
           ((Value
             (write_cell (update e v1 s) bases lv.lv_off { ac_val = (Some
               (bf_abs lv v)); ac_uninit = false })),
             (app al0 r.fr_alarms))))
   | None -> (Bottom, al0))

(** val src_cell :
    venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> acell **)

let rec src_cell e s sbases o =
  match sbases with
  | [] -> { ac_val = None; ac_uninit = false }
  | b :: r ->
    join_cell
      (if is_volb e b
       then { ac_val = (Some top); ac_uninit = true }
       else s b o)
      (src_cell e s r o)

(** val in_window :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let in_window doff n o =
  (&&) (Zarith_shim.z_leb doff o)
    (Zarith_shim.z_ltb o (Zarith_shim.z_add doff n))

(** val copy_cells :
    venv -> amem -> Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z
    -> Zarith_shim.z -> Zarith_shim.z -> amem **)

let copy_cells e s dbases sbases doff soff n b o =
  if (&&) (in_window doff n o) (existsb (Zarith_shim.z_eqb b) dbases)
  then let c =
         src_cell e s sbases
           (Zarith_shim.z_add soff (Zarith_shim.z_sub o doff))
       in
       (match dbases with
        | [] -> join_cell (s b o) c
        | _ :: l -> (match l with
                     | [] -> c
                     | _ :: _ -> join_cell (s b o) c))
  else s b o

(** val overlap_alarm :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z
    -> Zarith_shim.z -> alarm list **)

let overlap_alarm dbases sbases doff soff n =
  if (&&)
       ((&&) (existsb (fun b -> existsb (Zarith_shim.z_eqb b) dbases) sbases)
         (negb (Zarith_shim.z_eqb doff soff)))
       (Zarith_shim.z_ltb (Zarith_shim.z_abs (Zarith_shim.z_sub doff soff)) n)
  then AOverlap :: []
  else []

(** val copy_struct :
    venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> amem or_bottom * alarm list **)

let copy_struct e s dst src doff soff n =
  let ldst = { lv_host = dst; lv_off = doff; lv_kind = k_int; lv_bf = None }
  in
  let lsrc = { lv_host = src; lv_off = soff; lv_kind = k_int; lv_bf = None }
  in
  let (p, al0) = lvaluate e s [] ldst in
  let (v0, odb) = p in
  let (p0, al1) = lvaluate e s v0 lsrc in
  let (_, osb) = p0 in
  (match odb with
   | Some dbases ->
     (match osb with
      | Some sbases ->
        ((Value (copy_cells e s dbases sbases doff soff n)),
          (app al0 (app al1 (overlap_alarm dbases sbases doff soff n))))
      | None -> (Bottom, (app al0 al1)))
   | None -> (Bottom, (app al0 al1)))

(** val case_conv : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let case_conv =
  wrap

(** val case_guard : expr -> Zarith_shim.z -> relation -> expr **)

let case_guard e c r =
  EBinop ((BCmp r), e, (EConst ((case_conv (ekind e) c), (ekind e))), k_int)

(** val switch_cases :
    venv -> amem -> expr -> Zarith_shim.z list -> amem or_bottom list **)

let switch_cases e s e0 cases =
  map (fun c -> fst (reduce e s (case_guard e0 c Eq) true)) cases

(** val switch_default :
    venv -> amem -> expr -> Zarith_shim.z list -> amem or_bottom **)

let switch_default e s e0 cases =
  fold_left (fun acc c ->
    match acc with
    | Bottom -> Bottom
    | Value s' -> fst (reduce e s' (case_guard e0 c Ne) true)) cases (Value s)

type callee = { cl_formals : Zarith_shim.z list; cl_ret : Zarith_shim.z;
                cl_written : Zarith_shim.z list;
                cl_body : (amem -> amem or_bottom) }

(** val eval_args :
    venv -> amem -> expr list -> itv list or_bottom * alarm list **)

let rec eval_args e s = function
| [] -> ((Value []), [])
| a :: r ->
  let (_, ra) = fwd e s [] a in
  let (ov, al) = eval_args e s r in
  (match ra.fr_val with
   | Bottom -> (Bottom, (app ra.fr_alarms al))
   | Value v ->
     (match ov with
      | Bottom -> (Bottom, (app ra.fr_alarms al))
      | Value vs -> ((Value (v :: vs)), (app ra.fr_alarms al))))

(** val bind_formals : amem -> Zarith_shim.z list -> itv list -> amem **)

let rec bind_formals s formals vals =
  match formals with
  | [] -> s
  | f :: fs ->
    (match vals with
     | [] -> s
     | v :: vs ->
       bind_formals
         (astore s f Zarith_shim.z_zero { ac_val = (Some v); ac_uninit =
           false })
         fs vs)

(** val reduce_one_arg :
    venv -> Zarith_shim.z list -> Zarith_shim.z list -> amem ->
    (Zarith_shim.z * expr) -> amem **)

let reduce_one_arg e written formals s = function
| (f, a) ->
  (match a with
   | EVar (x, off, _) ->
     (Zarith_shim.z_case
        (fun _ ->
        if (||)
             ((||)
               ((||)
                 ((||) (existsb (Zarith_shim.z_eqb f) written)
                   (existsb (Zarith_shim.z_eqb x) written))
                 (existsb (Zarith_shim.z_eqb x) formals))
               (is_volb e x))
             (negb (validb e x Zarith_shim.z_zero))
        then s
        else let { ac_val = ac_val0; ac_uninit = ac_uninit0 } =
               s f Zarith_shim.z_zero
             in
             (match ac_val0 with
              | Some t ->
                if ac_uninit0
                then s
                else let { ac_val = ac_val1; ac_uninit = ux } =
                       s x Zarith_shim.z_zero
                     in
                     (match ac_val1 with
                      | Some tx ->
                        (match narrow tx t with
                         | Bottom -> s
                         | Value t' ->
                           astore s x Zarith_shim.z_zero { ac_val = (Some t');
                             ac_uninit = ux })
                      | None -> s)
              | None -> s))
        (fun _ -> s)
        (fun _ -> s)
        off)
   | _ -> s)

(** val reduce_args : venv -> callee -> expr list -> amem -> amem **)

let reduce_args e f args s =
  fold_left (reduce_one_arg e f.cl_written f.cl_formals)
    (combine f.cl_formals args) s

(** val call :
    venv -> amem -> callee -> expr list -> lval option -> amem
    or_bottom * alarm list **)

let call e s f args ret =
  let (ovs, al) = eval_args e s args in
  (match ovs with
   | Bottom -> (Bottom, al)
   | Value vs ->
     (match f.cl_body (bind_formals s f.cl_formals vs) with
      | Bottom -> (Bottom, al)
      | Value s2 ->
        let s3 = reduce_args e f args s2 in
        (match ret with
         | Some lv ->
           let (p, al2) = lvaluate e s3 [] lv in
           let (_, ob) = p in
           (match ob with
            | Some bases ->
              ((Value
                (write_cell s3 bases lv.lv_off
                  (s3 f.cl_ret Zarith_shim.z_zero))),
                (app al al2))
            | None -> (Bottom, (app al al2)))
         | None -> ((Value s3), al))))

(** val et_top_cell : acell **)

let et_top_cell =
  { ac_val = (Some top); ac_uninit = true }

(** val et_state : ((Zarith_shim.z * Zarith_shim.z) * acell) list -> amem **)

let et_state cells =
  fold_left (fun s c -> let (y, ac) = c in let (b, o) = y in astore s b o ac)
    cells (fun _ _ -> et_top_cell)

(** val et_cell_range : Zarith_shim.z -> Zarith_shim.z -> acell **)

let et_cell_range lo hi =
  { ac_val = (Some (inject_range (Some lo) (Some hi))); ac_uninit = false }

(** val et_cell_const : Zarith_shim.z -> acell **)

let et_cell_const z0 =
  { ac_val = (Some (singleton z0)); ac_uninit = false }

(** val et_env : ((Zarith_shim.z * Zarith_shim.z) * bool) list -> venv **)

let et_env vars =
  map (fun v ->
    let (y, vol) = v in
    let (x, n) = y in (x, { vi_cells = n; vi_volatile = vol })) vars

type cell_obs = { co_lo : Zarith_shim.z option; co_hi : Zarith_shim.z option;
                  co_has_value : bool; co_uninit : bool }

(** val et_obs_cell : acell -> cell_obs **)

let et_obs_cell c =
  match c.ac_val with
  | Some t ->
    { co_lo = t.min; co_hi = t.max; co_has_value = true; co_uninit =
      c.ac_uninit }
  | None ->
    { co_lo = None; co_hi = None; co_has_value = false; co_uninit =
      c.ac_uninit }

(** val et_cell : amem -> Zarith_shim.z -> Zarith_shim.z -> cell_obs **)

let et_cell s b off =
  et_obs_cell (s b off)

(** val et_mem_member :
    amem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let et_mem_member s b off z0 =
  match (s b off).ac_val with
  | Some t -> mem z0 t
  | None -> false

type state_obs =
| SOBottom
| SOState of amem

(** val obs_state : amem or_bottom -> state_obs **)

let obs_state = function
| Bottom -> SOBottom
| Value st -> SOState st

(** val et_is_bottom : state_obs -> bool **)

let et_is_bottom = function
| SOBottom -> true
| SOState _ -> false

(** val et_alarm_code : alarm -> Zarith_shim.z **)

let et_alarm_code = function
| AEva k -> alarm_kind_index k
| AOverlap ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

type eval_obs = { eo_bottom : bool; eo_lo : Zarith_shim.z option;
                  eo_hi : Zarith_shim.z option;
                  eo_alarms : Zarith_shim.z list; eo_volatile : bool }

(** val et_eval : venv -> amem -> expr -> eval_obs **)

let et_eval e s e0 =
  let (_, r) = fwd e s [] e0 in
  (match r.fr_val with
   | Bottom ->
     { eo_bottom = true; eo_lo = None; eo_hi = None; eo_alarms =
       (map et_alarm_code r.fr_alarms); eo_volatile = r.fr_vol }
   | Value v ->
     { eo_bottom = false; eo_lo = v.min; eo_hi = v.max; eo_alarms =
       (map et_alarm_code r.fr_alarms); eo_volatile = r.fr_vol })

(** val et_eval_member : venv -> amem -> expr -> Zarith_shim.z -> bool **)

let et_eval_member e s e0 z0 =
  match (snd (fwd e s [] e0)).fr_val with
  | Bottom -> false
  | Value v -> mem z0 v

(** val et_valuation : venv -> amem -> expr -> valuation **)

let et_valuation e s e0 =
  fst (fwd e s [] e0)

(** val reductness_code : reductness -> Zarith_shim.z **)

let reductness_code = function
| Unreduced -> Zarith_shim.z_zero
| Reduced -> Zarith_shim.z_one
| Created -> (Zarith_shim.z_2p Zarith_shim.z_one)
| Dull -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val et_record :
    valuation -> expr -> (((Zarith_shim.z * bool) * Zarith_shim.z
    option) * Zarith_shim.z option) option **)

let et_record v e =
  match vfind v e with
  | Some r ->
    Some ((((reductness_code r.vr_reductness), r.vr_volatile),
      r.vr_value.min), r.vr_value.max)
  | None -> None

(** val et_reduce_valuation :
    venv -> amem -> expr -> bool -> valuation option **)

let et_reduce_valuation e s e0 positive0 =
  let c = cond_expr e0 positive0 in
  let (v, r) = fwd e s [] c in
  (match r.fr_val with
   | Bottom -> None
   | Value _ ->
     (match bwd e s v c (Some (singleton Zarith_shim.z_zero)) with
      | Bottom -> None
      | Value v' -> Some v'))

(** val et_assume : venv -> amem -> expr -> bool -> state_obs **)

let et_assume e s e0 positive0 =
  obs_state (fst (reduce e s e0 positive0))

(** val et_assume_alarms :
    venv -> amem -> expr -> bool -> Zarith_shim.z list **)

let et_assume_alarms e s e0 positive0 =
  map et_alarm_code (snd (reduce e s e0 positive0))

(** val et_assign : venv -> amem -> lval -> expr -> bool -> state_obs **)

let et_assign e s lv e0 copy =
  obs_state (fst (assign e s lv e0 copy))

(** val et_assign_alarms :
    venv -> amem -> lval -> expr -> bool -> Zarith_shim.z list **)

let et_assign_alarms e s lv e0 copy =
  map et_alarm_code (snd (assign e s lv e0 copy))

(** val et_copy_struct :
    venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> state_obs **)

let et_copy_struct e s dst src doff soff n =
  obs_state (fst (copy_struct e s dst src doff soff n))

(** val et_copy_struct_alarms :
    venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list **)

let et_copy_struct_alarms e s dst src doff soff n =
  map et_alarm_code (snd (copy_struct e s dst src doff soff n))

(** val et_switch_cases :
    venv -> amem -> expr -> Zarith_shim.z list -> state_obs list **)

let et_switch_cases e s e0 cases =
  map obs_state (switch_cases e s e0 cases)

(** val et_switch_default :
    venv -> amem -> expr -> Zarith_shim.z list -> state_obs **)

let et_switch_default e s e0 cases =
  obs_state (switch_default e s e0 cases)

(** val et_case_conv : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let et_case_conv =
  case_conv

(** val et_havoc_callee :
    Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z)
    list -> acell -> callee **)

let et_havoc_callee formals ret written ret_cell =
  { cl_formals = formals; cl_ret = ret; cl_written =
    (ret :: (map fst written)); cl_body = (fun s -> Value
    (astore
      (fold_left (fun s' bo -> let (b, o) = bo in astore s' b o et_top_cell)
        written s)
      ret Zarith_shim.z_zero ret_cell)) }

(** val et_call :
    venv -> amem -> callee -> expr list -> lval option -> state_obs **)

let et_call e s f args ret =
  obs_state (fst (call e s f args ret))

type stmt =
| SSkip
| SAssign of lval * expr * bool
| SCopy of lhost * lhost * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| SAssume of expr * bool
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt

(** val wfb : itv -> bool **)

let wfb t =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero t.modu)
            (Zarith_shim.z_leb Zarith_shim.z_zero t.rem))
          (Zarith_shim.z_ltb t.rem t.modu))
        (match t.min with
         | Some a -> Zarith_shim.z_eqb (Zarith_shim.z_fmod a t.modu) t.rem
         | None -> true))
      (match t.max with
       | Some b -> Zarith_shim.z_eqb (Zarith_shim.z_fmod b t.modu) t.rem
       | None -> true))
    (match t.min with
     | Some a ->
       (match t.max with
        | Some b -> Zarith_shim.z_leb a b
        | None -> true)
     | None -> true)

(** val sanitize : amem -> amem **)

let sanitize s b o =
  let c = s b o in
  (match c.ac_val with
   | Some t ->
     if wfb t then c else { ac_val = (Some top); ac_uninit = c.ac_uninit }
   | None -> c)

(** val join_obot : amem or_bottom -> amem or_bottom -> amem or_bottom **)

let join_obot a b =
  match a with
  | Bottom -> b
  | Value s1 ->
    (match b with
     | Bottom -> a
     | Value s2 -> Value (join_amem (sanitize s1) (sanitize s2)))

(** val exec : venv -> amem -> stmt -> amem or_bottom **)

let rec exec e s = function
| SSkip -> Value s
| SAssign (lv, e0, copy) -> fst (assign e s lv e0 copy)
| SCopy (dst, src, doff, soff, n) -> fst (copy_struct e s dst src doff soff n)
| SAssume (e0, positive0) -> fst (reduce e s e0 positive0)
| SSeq (s1, s2) ->
  (match exec e s s1 with
   | Bottom -> Bottom
   | Value s3 -> exec e s3 s2)
| SIf (e0, s1, s2) ->
  let b1 =
    match fst (reduce e s e0 true) with
    | Bottom -> Bottom
    | Value s3 -> exec e s3 s1
  in
  let b2 =
    match fst (reduce e s e0 false) with
    | Bottom -> Bottom
    | Value s3 -> exec e s3 s2
  in
  join_obot b1 b2

(** val et_exec : venv -> amem -> stmt -> state_obs **)

let et_exec e s s0 =
  obs_state (exec e s s0)

(** val et_exported_ops : Zarith_shim.z **)

let et_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
