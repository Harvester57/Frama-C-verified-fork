
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Pos =
 struct
  type mask =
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
  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_succ_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q), r'))
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q), r'))
      (fun _ ->
      Zarith_shim.z_n_case
        (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
        (fun p ->
        Zarith_shim.z_pos_case
          (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
          (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
          (fun _ -> (Zarith_shim.z_one, Zarith_shim.z_zero))
          p)
        b)
      a

  (** val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let coq_land n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> Zarith_shim.z_zero)
        (fun q -> Zarith_shim.z_land p q)
        m)
      n0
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
 end

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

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

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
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

(** val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let bound_eqb x y =
  match x with
  | Some a -> (match y with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match y with
             | Some _ -> false
             | None -> true)

(** val itv_eqb : itv -> itv -> bool **)

let itv_eqb t1 t2 =
  (&&)
    ((&&) ((&&) (bound_eqb t1.min t2.min) (bound_eqb t1.max t2.max))
      (Zarith_shim.z_eqb t1.rem t2.rem))
    (Zarith_shim.z_eqb t1.modu t2.modu)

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

(** val nearest_le_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_le_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb h target
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_max b h)
         | None -> Some h
       in
       nearest_le_acc target best' tl
  else nearest_le_acc target best tl

(** val nearest_le :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_le target hs =
  nearest_le_acc target None hs

(** val nearest_ge_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_ge_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb target h
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_min b h)
         | None -> Some h
       in
       nearest_ge_acc target best' tl
  else nearest_ge_acc target best tl

(** val nearest_ge :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_ge target hs =
  nearest_ge_acc target None hs

(** val widen : Zarith_shim.z list -> itv -> itv -> itv **)

let widen hints t1 t2 =
  if itv_eqb t1 t2
  then t2
  else let m =
         Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
           (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
       in
       let r = Zarith_shim.z_fmod t1.rem m in
       let mn_base = min_min t1.min t2.min in
       let mx_base = max_max t1.max t2.max in
       let mn =
         if bound_eqb t1.min mn_base
         then mn_base
         else (match mn_base with
               | Some b ->
                 (match nearest_le b hints with
                  | Some v -> Some (round_up_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       let mx =
         if bound_eqb t1.max mx_base
         then mx_base
         else (match mx_base with
               | Some b ->
                 (match nearest_ge b hints with
                  | Some v -> Some (round_down_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       { min = mn; max = mx; rem = r; modu = m }

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map Zarith_shim.z_opp t.max); max =
    (option_map Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val abs : itv -> itv **)

let abs t =
  match t.min with
  | Some mn ->
    if Zarith_shim.z_geb mn Zarith_shim.z_zero
    then t
    else (match t.max with
          | Some mx ->
            if Zarith_shim.z_leb mx Zarith_shim.z_zero
            then neg t
            else let m =
                   Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
                 in
                 let r = Zarith_shim.z_fmod t.rem m in
                 { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max =
                 (Some
                 (round_down_to_r
                   (Zarith_shim.z_max (Zarith_shim.z_opp mn) mx) r m));
                 rem = r; modu = m }
          | None ->
            let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
            in
            let r = Zarith_shim.z_fmod t.rem m in
            { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
            rem = r; modu = m })
  | None ->
    (match t.max with
     | Some mx ->
       if Zarith_shim.z_leb mx Zarith_shim.z_zero
       then neg t
       else let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
            in
            let r = Zarith_shim.z_fmod t.rem m in
            { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
            rem = r; modu = m }
     | None ->
       let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem) in
       let r = Zarith_shim.z_fmod t.rem m in
       { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
       rem = r; modu = m })

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t =
  { min = (option_map (Zarith_shim.z_add i) t.min); max =
    (option_map (Zarith_shim.z_add i) t.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t.rem) t.modu); modu = t.modu }

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

(** val scale : Zarith_shim.z -> itv -> itv **)

let scale f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then inject_singleton Zarith_shim.z_zero
  else if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then let m = Zarith_shim.z_mul f t.modu in
            { min = (option_map (Zarith_shim.z_mul f) t.min); max =
            (option_map (Zarith_shim.z_mul f) t.max); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t.modu) in
            { min = (option_map (Zarith_shim.z_mul f) t.max); max =
            (option_map (Zarith_shim.z_mul f) t.min); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }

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

(** val div_range :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z
    -> Zarith_shim.z -> itv **)

let div_range op x ymin ymax =
  match x.min with
  | Some xmin ->
    (match x.max with
     | Some xmax ->
       let c1 = op xmin ymin in
       let c2 = op xmax ymin in
       let c3 = op xmin ymax in
       let c4 = op xmax ymax in
       let mn =
         Zarith_shim.z_min (Zarith_shim.z_min c1 c2) (Zarith_shim.z_min c3 c4)
       in
       let mx =
         Zarith_shim.z_max (Zarith_shim.z_max c1 c2) (Zarith_shim.z_max c3 c4)
       in
       inject_range (Some mn) (Some mx)
     | None -> top)
  | None -> top

(** val bottom_join : itv or_bottom -> itv or_bottom -> itv or_bottom **)

let bottom_join a b =
  match a with
  | Bottom -> b
  | Value u -> (match b with
                | Bottom -> a
                | Value v -> Value (join u v))

(** val div_generic :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> itv -> itv
    or_bottom **)

let div_generic op x y =
  match y.min with
  | Some ymin ->
    (match y.max with
     | Some ymax ->
       let result_pos =
         if Zarith_shim.z_gtb ymax Zarith_shim.z_zero
         then let lpos =
                if Zarith_shim.z_gtb ymin Zarith_shim.z_zero
                then ymin
                else round_up_to_r Zarith_shim.z_one y.rem y.modu
              in
              Value (div_range op x lpos ymax)
         else Bottom
       in
       let result_neg =
         if Zarith_shim.z_ltb ymin Zarith_shim.z_zero
         then let gneg =
                if Zarith_shim.z_ltb ymax Zarith_shim.z_zero
                then ymax
                else round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one)
                       y.rem y.modu
              in
              Value (div_range op x ymin gneg)
         else Bottom
       in
       bottom_join result_neg result_pos
     | None -> Value top)
  | None -> Value top

(** val div : itv -> itv -> itv or_bottom **)

let div x y =
  div_generic Zarith_shim.z_quot x y

(** val ediv : itv -> itv -> itv or_bottom **)

let ediv x y =
  div_generic Zarith_shim.z_ediv x y

(** val c_rem : itv -> itv -> itv or_bottom **)

let c_rem t1 t2 =
  match t2.min with
  | Some min2 ->
    (match t2.max with
     | Some max2 ->
       if (&&) (Zarith_shim.z_eqb min2 Zarith_shim.z_zero)
            (Zarith_shim.z_eqb max2 Zarith_shim.z_zero)
       then Bottom
       else let is_neg =
              min_le_elt t1.min (Zarith_shim.z_opp Zarith_shim.z_one)
            in
            let is_pos = max_ge_elt t1.max Zarith_shim.z_one in
            let max_x =
              match t1.min with
              | Some mn ->
                (match t1.max with
                 | Some mx ->
                   Some
                     (Zarith_shim.z_max (Zarith_shim.z_abs mn)
                       (Zarith_shim.z_abs mx))
                 | None -> None)
              | None -> None
            in
            let pos_rem =
              Zarith_shim.z_max (Zarith_shim.z_abs min2)
                (Zarith_shim.z_abs max2)
            in
            let b0 = Zarith_shim.z_pred pos_rem in
            let bound =
              match max_x with
              | Some mx -> Zarith_shim.z_min b0 mx
              | None -> b0
            in
            let mn =
              if is_neg
              then Some (Zarith_shim.z_opp bound)
              else Some Zarith_shim.z_zero
            in
            let mx = if is_pos then Some bound else Some Zarith_shim.z_zero in
            Value (inject_range mn mx)
     | None -> Value top)
  | None -> Value top

(** val complement_under :
    Zarith_shim.z -> Zarith_shim.z -> itv -> itv or_bottom **)

let complement_under lo hi t =
  let mk_rng = fun a b ->
    if Zarith_shim.z_leb a b
    then Value (inject_range (Some a) (Some b))
    else Bottom
  in
  (match t.min with
   | Some b ->
     (match t.max with
      | Some e ->
        let delta_min = Zarith_shim.z_sub b lo in
        let delta_max = Zarith_shim.z_sub hi e in
        if Zarith_shim.z_leb delta_min delta_max
        then mk_rng
               (Zarith_shim.z_max lo (Zarith_shim.z_add e Zarith_shim.z_one))
               hi
        else mk_rng lo
               (Zarith_shim.z_min hi (Zarith_shim.z_sub b Zarith_shim.z_one))
      | None ->
        mk_rng lo
          (Zarith_shim.z_min hi (Zarith_shim.z_sub b Zarith_shim.z_one)))
   | None ->
     (match t.max with
      | Some e ->
        mk_rng (Zarith_shim.z_max lo (Zarith_shim.z_add e Zarith_shim.z_one))
          hi
      | None -> Bottom))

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

(** val infty_lt0 : Zarith_shim.z option -> bool **)

let infty_lt0 = function
| Some a -> Zarith_shim.z_ltb a Zarith_shim.z_zero
| None -> true

(** val infty_div :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let infty_div a b =
  match a with
  | Some va ->
    (match b with
     | Some vb -> Some (Zarith_shim.z_ediv va vb)
     | None -> Some Zarith_shim.z_zero)
  | None -> None

(** val infty_neg : Zarith_shim.z option -> Zarith_shim.z option **)

let infty_neg o =
  option_map Zarith_shim.z_opp o

(** val backward_mult_pos_left :
    Zarith_shim.z -> Zarith_shim.z option -> itv -> itv **)

let backward_mult_pos_left min_right max_right result =
  let min_res = result.min in
  let max_res = result.max in
  let min_left =
    infty_div min_res
      (if infty_lt0 min_res then Some min_right else max_right)
  in
  let max_left =
    infty_div max_res
      (if infty_lt0 max_res then max_right else Some min_right)
  in
  inject_range min_left max_left

(** val backward_mult_neg_left :
    Zarith_shim.z option -> Zarith_shim.z -> itv -> itv **)

let backward_mult_neg_left min_right max_right result =
  backward_mult_pos_left (Zarith_shim.z_opp max_right) (infty_neg min_right)
    (neg result)

(** val backward_mult_int_left : itv -> itv -> itv option or_bottom **)

let backward_mult_int_left right result =
  match right.min with
  | Some a ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb b Zarith_shim.z_zero)
            then if mem Zarith_shim.z_zero result then Value None else Bottom
            else if Zarith_shim.z_gtb a Zarith_shim.z_zero
                 then Value (Some (backward_mult_pos_left a (Some b) result))
                 else if Zarith_shim.z_geb a Zarith_shim.z_zero
                      then if mem Zarith_shim.z_zero result
                           then Value None
                           else Value (Some
                                  (backward_mult_pos_left Zarith_shim.z_one
                                    (Some b) result))
                      else if Zarith_shim.z_ltb b Zarith_shim.z_zero
                           then Value (Some
                                  (backward_mult_neg_left (Some a) b result))
                           else if Zarith_shim.z_eqb b Zarith_shim.z_zero
                                then if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (backward_mult_neg_left (Some a)
                                              (Zarith_shim.z_opp
                                              Zarith_shim.z_one) result))
                                else if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (join
                                              (backward_mult_pos_left
                                                Zarith_shim.z_one (Some b)
                                                result)
                                              (backward_mult_neg_left (Some a)
                                                (Zarith_shim.z_opp
                                                Zarith_shim.z_one) result)))
     | None ->
       if Zarith_shim.z_gtb a Zarith_shim.z_zero
       then Value (Some (backward_mult_pos_left a None result))
       else if Zarith_shim.z_geb a Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_pos_left Zarith_shim.z_one None result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one None
                            result)
                          (backward_mult_neg_left (Some a) (Zarith_shim.z_opp
                            Zarith_shim.z_one) result))))
  | None ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_ltb b Zarith_shim.z_zero
       then Value (Some (backward_mult_neg_left None b result))
       else if Zarith_shim.z_eqb b Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_neg_left None (Zarith_shim.z_opp
                          Zarith_shim.z_one) result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one (Some b)
                            result)
                          (backward_mult_neg_left None (Zarith_shim.z_opp
                            Zarith_shim.z_one) result)))
     | None -> Value None)

(** val wf_bool : itv -> bool **)

let wf_bool t =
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

(** val cardinal : itv -> Zarith_shim.z option **)

let cardinal t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx ->
       Some
         (Zarith_shim.z_add
           (Zarith_shim.z_ediv (Zarith_shim.z_sub mx mn) t.modu)
           Zarith_shim.z_one)
     | None -> None)
  | None -> None

(** val cardinal_zero_or_one : itv -> bool **)

let cardinal_zero_or_one t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx -> Zarith_shim.z_eqb mn mx
     | None -> false)
  | None -> false

(** val intersects : itv -> itv -> bool **)

let intersects t1 t2 =
  match narrow t1 t2 with
  | Bottom -> false
  | Value _ -> true

(** val no_gap_bound :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool **)

let no_gap_bound mx mn m =
  match mx with
  | Some b ->
    (match mn with
     | Some a -> Zarith_shim.z_leb a (Zarith_shim.z_add b m)
     | None -> true)
  | None -> true

(** val link : itv -> itv -> itv **)

let link t1 t2 =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_eqb t1.rem t2.rem)
           (Zarith_shim.z_eqb t1.modu t2.modu))
         (no_gap_bound t1.max t2.min t1.modu))
       (no_gap_bound t2.max t1.min t1.modu)
  then { min = (min_min t1.min t2.min); max = (max_max t1.max t2.max); rem =
         t1.rem; modu = t1.modu }
  else t1

(** val add_under : itv -> itv -> itv or_bottom **)

let add_under t1 t2 =
  if Zarith_shim.z_eqb t1.modu t2.modu
  then let m = t1.modu in
       let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
       let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
       let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
       Value { min = mn; max = mx; rem = r; modu = m }
  else Bottom

(** val all_positives : itv -> bool **)

let all_positives t =
  match t.min with
  | Some m -> Zarith_shim.z_geb m Zarith_shim.z_zero
  | None -> false

(** val all_negatives : itv -> bool **)

let all_negatives t =
  match t.max with
  | Some m -> Zarith_shim.z_leb m Zarith_shim.z_zero
  | None -> false

(** val div_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let div_op pos a f =
  if pos then Zarith_shim.z_ediv a f else Zarith_shim.z_quot a f

(** val scale_div_exact_cond : bool -> Zarith_shim.z -> itv -> bool **)

let scale_div_exact_cond pos f t =
  (&&)
    ((||) ((||) ((||) (all_negatives t) pos) (all_positives t))
      (Zarith_shim.z_eqb (Zarith_shim.z_erem t.rem f) Zarith_shim.z_zero))
    (Zarith_shim.z_eqb (Zarith_shim.z_erem t.modu f) Zarith_shim.z_zero)

(** val scale_div : bool -> Zarith_shim.z -> itv -> itv **)

let scale_div pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then top
  else let div_f = fun a -> div_op pos a f in
       let (r', m') =
         if scale_div_exact_cond pos f t
         then let m' = Zarith_shim.z_abs (div_f t.modu) in
              let r0 =
                if all_negatives t
                then Zarith_shim.z_sub t.rem t.modu
                else t.rem
              in
              ((Zarith_shim.z_fmod (div_f r0) m'), m')
         else (Zarith_shim.z_zero, Zarith_shim.z_one)
       in
       let dmn = option_map div_f t.min in
       let dmx = option_map div_f t.max in
       if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then { min = dmn; max = dmx; rem = r'; modu = m' }
       else { min = dmx; max = dmn; rem = r'; modu = m' }

(** val scale_div_under : bool -> Zarith_shim.z -> itv -> itv or_bottom **)

let scale_div_under pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then Bottom
  else if scale_div_exact_cond pos f t
       then let div_f = fun a -> div_op pos a f in
            let m' = Zarith_shim.z_abs (div_f t.modu) in
            let r0 =
              if all_negatives t
              then Zarith_shim.z_sub t.rem t.modu
              else t.rem
            in
            let r' = Zarith_shim.z_fmod (div_f r0) m' in
            let dmn = option_map div_f t.min in
            let dmx = option_map div_f t.max in
            if Zarith_shim.z_gtb f Zarith_shim.z_zero
            then Value { min = dmn; max = dmx; rem = r'; modu = m' }
            else Value { min = dmx; max = dmn; rem = r'; modu = m' }
       else Bottom

(** val rem_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let rem_op pos a f =
  if pos then Zarith_shim.z_erem a f else Zarith_shim.z_rem a f

(** val scale_rem : bool -> Zarith_shim.z -> itv -> itv **)

let scale_rem pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then top
  else let f' = Zarith_shim.z_abs f in
       let rem_f = fun a -> rem_op pos a f' in
       let m' = Zarith_shim.z_gcd f' t.modu in
       let r' = Zarith_shim.z_fmod t.rem m' in
       let (mn_rem, mx_rem) =
         match t.min with
         | Some mn ->
           (match t.max with
            | Some mx ->
              let div_f = fun a -> div_op pos a f' in
              if Zarith_shim.z_eqb (div_f mn) (div_f mx)
              then ((rem_f mn), (rem_f mx))
              else if pos
                   then ((round_up_to_r Zarith_shim.z_zero r' m'),
                          (round_down_to_r
                            (Zarith_shim.z_sub f' Zarith_shim.z_one) r' m'))
                   else let mn0 =
                          if all_positives t
                          then Zarith_shim.z_zero
                          else Zarith_shim.z_opp
                                 (Zarith_shim.z_sub f' Zarith_shim.z_one)
                        in
                        let mx0 =
                          if all_negatives t
                          then Zarith_shim.z_zero
                          else Zarith_shim.z_sub f' Zarith_shim.z_one
                        in
                        ((round_up_to_r mn0 r' m'),
                        (round_down_to_r mx0 r' m'))
            | None ->
              if pos
              then ((round_up_to_r Zarith_shim.z_zero r' m'),
                     (round_down_to_r (Zarith_shim.z_sub f' Zarith_shim.z_one)
                       r' m'))
              else let mn0 =
                     if all_positives t
                     then Zarith_shim.z_zero
                     else Zarith_shim.z_opp
                            (Zarith_shim.z_sub f' Zarith_shim.z_one)
                   in
                   let mx0 =
                     if all_negatives t
                     then Zarith_shim.z_zero
                     else Zarith_shim.z_sub f' Zarith_shim.z_one
                   in
                   ((round_up_to_r mn0 r' m'), (round_down_to_r mx0 r' m')))
         | None ->
           if pos
           then ((round_up_to_r Zarith_shim.z_zero r' m'),
                  (round_down_to_r (Zarith_shim.z_sub f' Zarith_shim.z_one) r'
                    m'))
           else let mn0 =
                  if all_positives t
                  then Zarith_shim.z_zero
                  else Zarith_shim.z_opp
                         (Zarith_shim.z_sub f' Zarith_shim.z_one)
                in
                let mx0 =
                  if all_negatives t
                  then Zarith_shim.z_zero
                  else Zarith_shim.z_sub f' Zarith_shim.z_one
                in
                ((round_up_to_r mn0 r' m'), (round_down_to_r mx0 r' m'))
       in
       { min = (Some mn_rem); max = (Some mx_rem); rem = r'; modu = m' }

(** val subdivide : itv -> (itv * itv) option **)

let subdivide t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx ->
       if Zarith_shim.z_ltb mn mx
       then let mean =
              Zarith_shim.z_ediv (Zarith_shim.z_add mn mx) (Zarith_shim.z_2p
                Zarith_shim.z_one)
            in
            let succmean = Zarith_shim.z_add mean Zarith_shim.z_one in
            let r = t.rem in
            let m = t.modu in
            let t1 = { min = (Some mn); max = (Some
              (round_down_to_r mean r m)); rem = r; modu = m }
            in
            let t2 = { min = (Some (round_up_to_r succmean r m)); max = (Some
              mx); rem = r; modu = m }
            in
            Some (t1, t2)
       else None
     | None -> None)
  | None -> None

(** val reduce_sign : itv -> bool -> itv or_bottom **)

let reduce_sign t b =
  let r = t.rem in
  let m = t.modu in
  if b
  then let mx' =
         match t.max with
         | Some u ->
           if Zarith_shim.z_ltb u Zarith_shim.z_zero
           then Some u
           else Some
                  (round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one) r m)
         | None ->
           Some (round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one) r m)
       in
       make_or_bottom t.min mx' r m
  else let mn' =
         match t.min with
         | Some l ->
           if Zarith_shim.z_leb Zarith_shim.z_zero l
           then Some l
           else Some (round_up_to_r Zarith_shim.z_zero r m)
         | None -> Some (round_up_to_r Zarith_shim.z_zero r m)
       in
       make_or_bottom mn' t.max r m

(** val z_testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_testbit x i =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then false
  else Zarith_shim.z_eqb
         (Zarith_shim.z_land (Zarith_shim.z_shiftr x i) Zarith_shim.z_one)
         Zarith_shim.z_one

(** val reduce_bit : Zarith_shim.z -> itv -> bool -> itv or_bottom **)

let reduce_bit i t b =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then if b then Bottom else Value t
  else let r = t.rem in
       let m = t.modu in
       let power = Zarith_shim.z_shiftl Zarith_shim.z_one i in
       let mask0 =
         Zarith_shim.z_pred
           (Zarith_shim.z_shiftl Zarith_shim.z_one
             (Zarith_shim.z_add i Zarith_shim.z_one))
       in
       let mn' =
         match t.min with
         | Some l ->
           if negb (eqb (z_testbit l i) b)
           then let lo =
                  if b
                  then Zarith_shim.z_lor
                         (Zarith_shim.z_land l (Zarith_shim.z_lnot mask0))
                         power
                  else Zarith_shim.z_succ (Zarith_shim.z_lor l mask0)
                in
                Some (round_up_to_r lo r m)
           else Some l
         | None -> None
       in
       let mx' =
         match t.max with
         | Some u ->
           if negb (eqb (z_testbit u i) b)
           then let hi =
                  if b
                  then Zarith_shim.z_pred
                         (Zarith_shim.z_land u (Zarith_shim.z_lnot mask0))
                  else Zarith_shim.z_land (Zarith_shim.z_lor u mask0)
                         (Zarith_shim.z_lnot power)
                in
                Some (round_down_to_r hi r m)
           else Some u
         | None -> None
       in
       make_or_bottom mn' mx' r m
