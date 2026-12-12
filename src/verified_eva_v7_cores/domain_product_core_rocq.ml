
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
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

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

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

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

type base_id = Zarith_shim.z

type base_id0 = base_id

(** val zmem : base_id0 list -> base_id0 -> bool **)

let zmem l b =
  existsb (Zarith_shim.z_eqb b) l

type status =
| STrue
| SFalse
| SUnknown

(** val status_inter : status -> status -> status option **)

let status_inter s1 s2 =
  match s1 with
  | STrue ->
    (match s2 with
     | STrue -> Some STrue
     | SFalse -> None
     | SUnknown -> Some s1)
  | SFalse ->
    (match s2 with
     | STrue -> None
     | SFalse -> Some SFalse
     | SUnknown -> Some s1)
  | SUnknown -> Some s2

type reductness =
| Unreduced
| Reduced
| Created

(** val bsl_join :
    base_id0 list option -> base_id0 list option -> base_id0 list option **)

let bsl_join a b =
  match a with
  | Some l1 -> (match b with
                | Some l2 -> Some (app l1 l2)
                | None -> None)
  | None -> None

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

(** val vp_join :
    ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a2 -> 'a2) -> ('a1 * 'a2) -> ('a1 * 'a2)
    -> 'a1 * 'a2 **)

let vp_join j1 j2 x y =
  ((j1 (fst x) (fst y)), (j2 (snd x) (snd y)))

(** val vp_narrow :
    ('a1 -> 'a1 -> 'a1 option) -> ('a2 -> 'a2 -> 'a2 option) -> ('a1 * 'a2) ->
    ('a1 * 'a2) -> ('a1 * 'a2) option **)

let vp_narrow n1 n2 x y =
  match n1 (fst x) (fst y) with
  | Some l ->
    (match n2 (snd x) (snd y) with
     | Some r -> Some (l, r)
     | None -> None)
  | None -> None

type 'a truth =
| TUnreachable
| TFalse
| TUnknown of 'a
| TTrueReduced of 'a
| TTrue

(** val narrow_any_truth :
    ('a1 -> 'a2 -> 'a3) -> ('a1 * 'a1 truth) -> ('a2 * 'a2 truth) -> 'a3 truth **)

let narrow_any_truth combine x y =
  let v1 = fst x in
  let t1 = snd x in
  let v2 = fst y in
  let t2 = snd y in
  (match t1 with
   | TUnreachable -> TUnreachable
   | TFalse ->
     (match t2 with
      | TFalse -> TFalse
      | TUnknown _ -> TFalse
      | _ -> TUnreachable)
   | TUnknown a ->
     (match t2 with
      | TUnreachable -> TUnreachable
      | TFalse -> TFalse
      | TUnknown b -> TUnknown (combine a b)
      | TTrueReduced b -> TTrueReduced (combine a b)
      | TTrue -> TTrueReduced (combine a v2))
   | TTrueReduced a ->
     (match t2 with
      | TUnknown b -> TTrueReduced (combine a b)
      | TTrueReduced b -> TTrueReduced (combine a b)
      | TTrue -> TTrueReduced (combine a v2)
      | _ -> TUnreachable)
   | TTrue ->
     (match t2 with
      | TUnknown b -> TTrueReduced (combine v1 b)
      | TTrueReduced b -> TTrueReduced (combine v1 b)
      | TTrue -> TTrue
      | _ -> TUnreachable))

(** val narrow_truth :
    ('a1 * 'a1 truth) -> ('a2 * 'a2 truth) -> ('a1 * 'a2) truth **)

let narrow_truth x y =
  narrow_any_truth (fun l r -> (l, r)) x y

type itv0 = itv

(** val ival_narrow : itv0 -> itv0 -> itv0 option **)

let ival_narrow a b =
  match narrow a b with
  | Bottom -> None
  | Value t -> Some t

(** val ival_incl : itv0 -> itv0 -> bool **)

let ival_incl a b =
  (||) (itv_eqb a b) (itv_eqb b top)

(** val ival_wfb : itv0 -> bool **)

let ival_wfb t =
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

(** val ival_join : itv0 -> itv0 -> itv0 **)

let ival_join a b =
  if (&&) (ival_wfb a) (ival_wfb b) then join a b else top

(** val ival_const : Zarith_shim.z -> itv0 **)

let ival_const =
  inject_singleton

(** val ival_range : Zarith_shim.z option -> Zarith_shim.z option -> itv0 **)

let ival_range =
  inject_range

type sign = { s_neg : bool; s_zero : bool; s_pos : bool }

(** val sign_join : sign -> sign -> sign **)

let sign_join a b =
  { s_neg = ((||) a.s_neg b.s_neg); s_zero = ((||) a.s_zero b.s_zero); s_pos =
    ((||) a.s_pos b.s_pos) }

(** val sign_narrow : sign -> sign -> sign option **)

let sign_narrow a b =
  let r = { s_neg = ((&&) a.s_neg b.s_neg); s_zero = ((&&) a.s_zero b.s_zero);
    s_pos = ((&&) a.s_pos b.s_pos) }
  in
  if (||) ((||) r.s_neg r.s_zero) r.s_pos then Some r else None

(** val sign_of_z : Zarith_shim.z -> sign **)

let sign_of_z x =
  { s_neg = (Zarith_shim.z_ltb x Zarith_shim.z_zero); s_zero =
    (Zarith_shim.z_eqb x Zarith_shim.z_zero); s_pos =
    (Zarith_shim.z_ltb Zarith_shim.z_zero x) }

(** val itv_of_sign : sign -> itv0 **)

let itv_of_sign s =
  if s.s_neg
  then if s.s_zero
       then if s.s_pos then top else ival_range None (Some Zarith_shim.z_zero)
       else if s.s_pos
            then top
            else ival_range None (Some (Zarith_shim.z_opp Zarith_shim.z_one))
  else if s.s_zero
       then if s.s_pos
            then ival_range (Some Zarith_shim.z_zero) None
            else ival_range (Some Zarith_shim.z_zero) (Some
                   Zarith_shim.z_zero)
       else if s.s_pos then ival_range (Some Zarith_shim.z_one) None else top

(** val sign_of_itv : itv0 -> sign **)

let sign_of_itv t =
  { s_neg =
    (match t.min with
     | Some a -> Zarith_shim.z_ltb a Zarith_shim.z_zero
     | None -> true);
    s_zero =
    (match t.min with
     | Some a ->
       if Zarith_shim.z_ltb Zarith_shim.z_zero a
       then false
       else (match t.max with
             | Some b -> Zarith_shim.z_leb Zarith_shim.z_zero b
             | None -> true)
     | None ->
       (match t.max with
        | Some b -> Zarith_shim.z_leb Zarith_shim.z_zero b
        | None -> true));
    s_pos =
    (match t.max with
     | Some b -> Zarith_shim.z_ltb Zarith_shim.z_zero b
     | None -> true) }

(** val reduce_cs : (itv0 * sign) -> itv0 * sign **)

let reduce_cs p =
  let t = fst p in
  let s = snd p in
  let t' = match ival_narrow t (itv_of_sign s) with
           | Some r -> r
           | None -> t in
  let s' = match sign_narrow s (sign_of_itv t) with
           | Some r -> r
           | None -> s in
  (t', s')

(** val dp_incl :
    ('a1 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> ('a1 * 'a2) -> ('a1 * 'a2)
    -> bool **)

let dp_incl i1 i2 x y =
  (&&) (i1 (fst x) (fst y)) (i2 (snd x) (snd y))

(** val dp_pair : ('a1 -> 'a1) -> ('a2 -> 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2 **)

let dp_pair f1 f2 x =
  ((f1 (fst x)), (f2 (snd x)))

(** val dp_merge :
    ('a1 -> 'a1 -> 'a1 option) -> ('a1 -> 'a1 -> bool) -> 'a1 -> ('a1
    option * status) -> ('a1 option * status) ->
    ('a1 * (reductness * reductness)) option * status **)

let dp_merge narrow0 eqb top0 e1 e2 =
  match status_inter (snd e1) (snd e2) with
  | Some st ->
    (match fst e1 with
     | Some v1 ->
       (match fst e2 with
        | Some v2 ->
          (match narrow0 v1 v2 with
           | Some v ->
             let left =
               if eqb v v1
               then Unreduced
               else if eqb v1 top0 then Created else Reduced
             in
             let right =
               if eqb v v2
               then Unreduced
               else if eqb v2 top0 then Created else Reduced
             in
             ((Some (v, (left, right))), st)
           | None -> (None, st))
        | None -> (None, st))
     | None -> (None, st))
  | None -> (None, STrue)

(** val dp_extract :
    ('a1 -> 'a1 -> 'a1 option) -> ('a1 -> 'a1 -> bool) -> 'a1 -> ('a2 ->
    base_id0 -> 'a1 option * status) -> ('a3 -> base_id0 -> 'a1
    option * status) -> ('a2 * 'a3) -> base_id0 ->
    ('a1 * (reductness * reductness)) option * status **)

let dp_extract narrow0 eqb top0 ex1 ex2 s b =
  dp_merge narrow0 eqb top0 (ex1 (fst s) b) (ex2 (snd s) b)

(** val dp_assign :
    (base_id0 -> base_id0 list -> 'a1 -> 'a2 -> 'a2 option) -> (base_id0 ->
    base_id0 list -> 'a1 -> 'a3 -> 'a3 option) -> base_id0 -> base_id0 list ->
    'a1 -> ('a2 * 'a3) -> ('a2 * 'a3) option **)

let dp_assign a1 a2 b srcs v s =
  match a1 b srcs v (fst s) with
  | Some l ->
    (match a2 b srcs v (snd s) with
     | Some r -> Some (l, r)
     | None -> None)
  | None -> None

(** val dp_relate :
    (base_id0 list -> 'a1 -> base_id0 list option) -> (base_id0 list -> 'a2 ->
    base_id0 list option) -> base_id0 list -> ('a1 * 'a2) -> base_id0 list
    option **)

let dp_relate r1 r2 bs s =
  bsl_join (r1 bs (fst s)) (r2 bs (snd s))

(** val dp_reuse :
    (base_id0 list -> 'a1 -> 'a1 -> 'a1) -> (base_id0 list -> 'a2 -> 'a2 ->
    'a2) -> base_id0 list -> ('a1 * 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2 **)

let dp_reuse u1 u2 bs cur out =
  ((u1 bs (fst cur) (fst out)), (u2 bs (snd cur) (snd out)))

(** val dp_eval_pred : status -> status -> status **)

let dp_eval_pred s1 s2 =
  match status_inter s1 s2 with
  | Some s -> s
  | None -> STrue

type 'a tb =
| TBTop
| TBBot
| TBVal of 'a

(** val store_get_prod : 'a1 -> 'a2 -> 'a1 tb -> 'a2 tb -> ('a1 * 'a2) tb **)

let store_get_prod top1 top2 l r =
  match l with
  | TBTop ->
    (match r with
     | TBTop -> TBTop
     | TBBot -> TBBot
     | TBVal b -> TBVal (top1, b))
  | TBBot -> TBBot
  | TBVal a ->
    (match r with
     | TBTop -> TBVal (a, top2)
     | TBBot -> TBBot
     | TBVal b -> TBVal (a, b))

(** val store_find :
    (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 option **)

let rec store_find tbl k =
  match tbl with
  | [] -> None
  | p :: rest ->
    let (k', s) = p in
    if Zarith_shim.z_eqb k k' then Some s else store_find rest k

(** val store_get :
    bool -> (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 tb **)

let store_get computed tbl k =
  if computed
  then (match store_find tbl k with
        | Some s -> TBVal s
        | None -> TBBot)
  else TBTop

(** val store_set :
    (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 ->
    (Zarith_shim.z * 'a1) list **)

let store_set tbl k s =
  (k, s) :: tbl

(** val drop_base :
    base_id0 -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list **)

let drop_base b s =
  filter (fun p -> negb (Zarith_shim.z_eqb (fst p) b)) s

(** val drop_bases :
    base_id0 list -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list **)

let drop_bases vs s =
  filter (fun p -> negb (zmem vs (fst p))) s

(** val keep_bases :
    base_id0 list -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list **)

let keep_bases vs s =
  filter (fun p -> zmem vs (fst p)) s

(** val lookup : (base_id0 * 'a1) list -> base_id0 -> 'a1 option **)

let rec lookup s b =
  match s with
  | [] -> None
  | p :: rest ->
    let (x, t) = p in if Zarith_shim.z_eqb x b then Some t else lookup rest b

type cv_state = (base_id0 * itv0) list

(** val cv_join : cv_state -> cv_state -> cv_state **)

let cv_join a b =
  fold_right (fun p acc ->
    match lookup b (fst p) with
    | Some u -> ((fst p), (ival_join (snd p) u)) :: acc
    | None -> acc) [] a

(** val cv_narrow : cv_state -> cv_state -> cv_state option **)

let cv_narrow a b =
  Some (app a b)

(** val cv_incl : cv_state -> cv_state -> bool **)

let cv_incl a b =
  forallb (fun q ->
    existsb (fun p ->
      (&&) (Zarith_shim.z_eqb (fst p) (fst q)) (ival_incl (snd p) (snd q))) a)
    b

(** val itv_nz_status : itv0 -> status **)

let itv_nz_status t =
  match t.min with
  | Some a ->
    (match t.max with
     | Some b ->
       if Zarith_shim.z_ltb Zarith_shim.z_zero a
       then STrue
       else if Zarith_shim.z_ltb b Zarith_shim.z_zero
            then STrue
            else if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
                      (Zarith_shim.z_eqb b Zarith_shim.z_zero)
                 then SFalse
                 else SUnknown
     | None ->
       if Zarith_shim.z_ltb Zarith_shim.z_zero a then STrue else SUnknown)
  | None ->
    (match t.max with
     | Some b ->
       if Zarith_shim.z_ltb b Zarith_shim.z_zero then STrue else SUnknown
     | None -> SUnknown)

(** val cv_extract : cv_state -> base_id0 -> itv0 option * status **)

let cv_extract s b =
  match lookup s b with
  | Some t -> ((Some t), (itv_nz_status t))
  | None -> (None, SUnknown)

(** val cv_assign :
    base_id0 -> base_id0 list -> itv0 -> cv_state -> cv_state option **)

let cv_assign b _ a s =
  Some ((b, a) :: (drop_base b s))

(** val cv_havoc : base_id0 -> cv_state -> cv_state **)

let cv_havoc b s =
  (b, top) :: (drop_base b s)

(** val cv_enter : base_id0 list -> cv_state -> cv_state **)

let cv_enter vs s =
  app (map (fun v -> (v, top)) vs) (drop_bases vs s)

(** val cv_relate : base_id0 list -> cv_state -> base_id0 list option **)

let cv_relate _ _ =
  Some []

(** val cv_reuse : base_id0 list -> cv_state -> cv_state -> cv_state **)

let cv_reuse bs cur out =
  app (keep_bases bs out) (drop_bases bs cur)

type eq_state = (base_id0 * base_id0) list

(** val eq_mentions : base_id0 list -> (base_id0 * base_id0) -> bool **)

let eq_mentions vs p =
  (||) (zmem vs (fst p)) (zmem vs (snd p))

(** val eq_kill : base_id0 list -> eq_state -> eq_state **)

let eq_kill vs s =
  filter (fun p -> negb (eq_mentions vs p)) s

(** val eq_inside : base_id0 list -> eq_state -> eq_state **)

let eq_inside vs s =
  filter (fun p -> (&&) (zmem vs (fst p)) (zmem vs (snd p))) s

(** val pair_eqb : (base_id0 * base_id0) -> (base_id0 * base_id0) -> bool **)

let pair_eqb p q =
  (&&) (Zarith_shim.z_eqb (fst p) (fst q)) (Zarith_shim.z_eqb (snd p) (snd q))

(** val eq_join : eq_state -> eq_state -> eq_state **)

let eq_join a b =
  filter (fun p -> existsb (pair_eqb p) b) a

(** val eq_narrow : eq_state -> eq_state -> eq_state option **)

let eq_narrow a b =
  Some (app a b)

(** val eq_incl : eq_state -> eq_state -> bool **)

let eq_incl a b =
  forallb (fun q -> existsb (pair_eqb q) a) b

(** val eq_extract : eq_state -> base_id0 -> itv0 option * status **)

let eq_extract _ _ =
  ((Some top), SUnknown)

(** val eq_assign :
    base_id0 -> base_id0 list -> itv0 -> eq_state -> eq_state option **)

let eq_assign b _ _ s =
  Some (eq_kill (b :: []) s)

(** val eq_havoc : base_id0 -> eq_state -> eq_state **)

let eq_havoc b s =
  eq_kill (b :: []) s

(** val eq_relate : base_id0 list -> eq_state -> base_id0 list option **)

let eq_relate bs s =
  Some
    (flat_map (fun p -> (fst p) :: ((snd p) :: []))
      (filter (eq_mentions bs) s))

(** val eq_reuse : base_id0 list -> eq_state -> eq_state -> eq_state **)

let eq_reuse bs cur out =
  app (eq_inside bs out)
    (filter (fun p -> (&&) (negb (zmem bs (fst p))) (negb (zmem bs (snd p))))
      cur)

(** val eq_copy : base_id0 -> base_id0 -> eq_state -> eq_state **)

let eq_copy x y s =
  if Zarith_shim.z_eqb x y then s else (x, y) :: (eq_kill (x :: []) s)

type taint_state = { t_all : bool; t_set : base_id0 list }

(** val taint_mem : taint_state -> base_id0 -> bool **)

let taint_mem s b =
  (||) s.t_all (zmem s.t_set b)

(** val taint_add : base_id0 list -> taint_state -> taint_state **)

let taint_add vs s =
  { t_all = s.t_all; t_set = (app vs s.t_set) }

(** val taint_remove : base_id0 -> taint_state -> taint_state **)

let taint_remove b s =
  { t_all = s.t_all; t_set =
    (filter (fun x -> negb (Zarith_shim.z_eqb x b)) s.t_set) }

(** val taint_join : taint_state -> taint_state -> taint_state **)

let taint_join a b =
  { t_all = ((||) a.t_all b.t_all); t_set = (app a.t_set b.t_set) }

(** val taint_assign :
    base_id0 -> base_id0 list -> itv0 -> taint_state -> taint_state option **)

let taint_assign b srcs _ s =
  Some
    (if existsb (taint_mem s) srcs
     then taint_add (b :: []) s
     else taint_remove b s)

(** val taint_havoc_fixed : base_id0 -> taint_state -> taint_state **)

let taint_havoc_fixed b s =
  taint_add (b :: []) s

(** val taint_havoc_upstream : base_id0 -> taint_state -> taint_state **)

let taint_havoc_upstream _ s =
  s

(** val taint_finalize : taint_state -> taint_state -> taint_state option **)

let taint_finalize _ post =
  Some post

type perm = { p_read : bool; p_write : bool }

type mode = { m_current : perm; m_calls : perm }

(** val perm_all : perm **)

let perm_all =
  { p_read = true; p_write = true }

(** val perm_no : perm **)

let perm_no =
  { p_read = false; p_write = false }

(** val mode_default : mode **)

let mode_default =
  { m_current = perm_all; m_calls = perm_no }

(** val mode_all : mode **)

let mode_all =
  { m_current = perm_all; m_calls = perm_all }

(** val mode_none : mode **)

let mode_none =
  { m_current = perm_no; m_calls = perm_no }

(** val perm_merge : (bool -> bool -> bool) -> perm -> perm -> perm **)

let perm_merge f p1 p2 =
  { p_read = (f p1.p_read p2.p_read); p_write = (f p1.p_write p2.p_write) }

(** val mode_merge : (bool -> bool -> bool) -> mode -> mode -> mode **)

let mode_merge f m1 m2 =
  { m_current = (perm_merge f m1.m_current m2.m_current); m_calls =
    (perm_merge f m1.m_calls m2.m_calls) }

(** val mode_join : mode -> mode -> mode **)

let mode_join =
  mode_merge (&&)

(** val mode_narrow : mode -> mode -> mode **)

let mode_narrow =
  mode_merge (||)

type mchar =
| Mr
| MR
| Mw
| MW
| Mother

(** val mchar_eqb : mchar -> mchar -> bool **)

let mchar_eqb a b =
  match a with
  | Mr -> (match b with
           | Mr -> true
           | _ -> false)
  | MR -> (match b with
           | MR -> true
           | _ -> false)
  | Mw -> (match b with
           | Mw -> true
           | _ -> false)
  | MW -> (match b with
           | MW -> true
           | _ -> false)
  | Mother -> (match b with
               | Mother -> true
               | _ -> false)

(** val mode_of_chars : mchar list -> mode option **)

let mode_of_chars cs =
  if existsb (mchar_eqb Mother) cs
  then None
  else Some { m_current = { p_read = (existsb (mchar_eqb Mr) cs); p_write =
         (existsb (mchar_eqb Mw) cs) }; m_calls = { p_read =
         (existsb (mchar_eqb MR) cs); p_write =
         (existsb (mchar_eqb MW) cs) } }

(** val mode_to_chars : mode -> mchar list **)

let mode_to_chars m =
  app (if m.m_current.p_read then Mr :: [] else [])
    (app (if m.m_current.p_write then Mw :: [] else [])
      (app (if m.m_calls.p_read then MR :: [] else [])
        (if m.m_calls.p_write then MW :: [] else [])))

type fsuffix =
| FSBare
| FSMinus
| FSPlus of mchar list

(** val fmode_parse : fsuffix -> mode option **)

let fmode_parse = function
| FSBare -> Some mode_default
| FSMinus -> Some mode_none
| FSPlus cs ->
  (match cs with
   | [] -> Some mode_all
   | _ :: _ -> mode_of_chars cs)

(** val fmode_print_upstream : mode -> fsuffix **)

let fmode_print_upstream m =
  FSPlus (mode_to_chars m)

(** val fmode_print_fixed : mode -> fsuffix **)

let fmode_print_fixed m =
  match mode_to_chars m with
  | [] -> FSMinus
  | m0 :: l -> FSPlus (m0 :: l)

(** val is_write : mode -> bool **)

let is_write m =
  m.m_current.p_write

(** val is_read : mode -> bool **)

let is_read m =
  m.m_current.p_read

(** val rd_extract :
    'a2 -> ('a1 -> base_id0 -> 'a2 option * status) -> ('a1 * mode) option ->
    base_id0 -> 'a2 option * status **)

let rd_extract top0 ex x b =
  match x with
  | Some p ->
    let (s, m) = p in if is_read m then ex s b else ((Some top0), SUnknown)
  | None -> ((Some top0), SUnknown)

(** val rd_assign :
    (base_id0 -> base_id0 list -> 'a2 -> 'a1 -> 'a1 option) -> (base_id0 ->
    'a1 -> 'a1) -> base_id0 -> base_id0 list -> 'a2 -> ('a1 * mode) option ->
    ('a1 * mode) option option **)

let rd_assign assign havoc b srcs v = function
| Some p ->
  let (s, m) = p in
  if is_write m
  then (match assign b srcs v s with
        | Some s' -> Some (Some (s', m))
        | None -> None)
  else Some (Some ((havoc b s), m))
| None -> Some None

(** val mode_lookup :
    (Zarith_shim.z * mode) list -> Zarith_shim.z -> mode option **)

let rec mode_lookup fm kf =
  match fm with
  | [] -> None
  | p :: rest ->
    let (k, m) = p in
    if Zarith_shim.z_eqb k kf then Some m else mode_lookup rest kf

(** val rd_start_with :
    ('a1 -> 'a1 option) -> ('a1 -> 'a1) -> mode option -> mode -> 'a1 ->
    ('a1 * mode) option option **)

let rd_start_with start analysis prev nm s =
  if is_write nm
  then (match prev with
        | Some pm ->
          if is_write pm
          then (match start s with
                | Some s' -> Some (Some (s', nm))
                | None -> None)
          else Some (Some ((analysis s), nm))
        | None -> Some (Some ((analysis s), nm)))
  else Some (Some (s, nm))

(** val rd_start_call :
    (Zarith_shim.z * mode) list -> Zarith_shim.z -> ('a1 -> 'a1 option) ->
    ('a1 -> 'a1) -> 'a1 -> ('a1 * mode) option -> ('a1 * mode) option option **)

let rd_start_call fm kf start analysis starting = function
| Some p ->
  let (s, pm) = p in
  (match mode_lookup fm kf with
   | Some nm -> rd_start_with start analysis (Some pm) nm s
   | None ->
     rd_start_with start analysis (Some pm) { m_current = pm.m_calls;
       m_calls = pm.m_calls } s)
| None ->
  (match mode_lookup fm kf with
   | Some nm -> rd_start_with start analysis None nm starting
   | None -> Some None)

(** val rd_finalize :
    ('a1 -> 'a1 -> 'a1 option) -> ('a1 * mode) option -> ('a1 * mode) option
    -> ('a1 * mode) option option **)

let rd_finalize fin pre post =
  match pre with
  | Some p0 ->
    let (p, pm) = p0 in
    (match post with
     | Some p1 ->
       let (q, qm) = p1 in
       if is_write qm
       then (match fin p q with
             | Some r -> Some (Some (r, pm))
             | None -> None)
       else Some (Some (q, pm))
     | None -> Some None)
  | None -> Some None

type reg = { r_name : Zarith_shim.z; r_enabled : bool;
             r_modes : (Zarith_shim.z * mode) list option; r_absent_top : 
             bool }

type cfg_entry = Zarith_shim.z * (Zarith_shim.z * mode) list option

(** val cfg_one_upstream : Zarith_shim.z -> reg -> cfg_entry list **)

let cfg_one_upstream main r =
  match r.r_modes with
  | Some ms ->
    (r.r_name, (Some
      (if r.r_enabled then (main, mode_all) :: ms else ms))) :: []
  | None -> if r.r_enabled then (r.r_name, None) :: [] else []

(** val cfg_configure_upstream :
    Zarith_shim.z -> reg list -> cfg_entry list **)

let cfg_configure_upstream main regs =
  flat_map (cfg_one_upstream main) regs

(** val cfg_configure_fixed :
    Zarith_shim.z -> reg list -> cfg_entry list option **)

let cfg_configure_fixed main regs =
  if existsb (fun r ->
       match r.r_modes with
       | Some _ -> negb r.r_absent_top
       | None -> false) regs
  then None
  else Some (cfg_configure_upstream main regs)

(** val api_status_inter : status -> status -> status option **)

let api_status_inter =
  status_inter

(** val api_merge_ival :
    (itv0 option * status) -> (itv0 option * status) ->
    (itv0 * (reductness * reductness)) option * status **)

let api_merge_ival e1 e2 =
  dp_merge ival_narrow itv_eqb top e1 e2

(** val api_eval_pred : status -> status -> status **)

let api_eval_pred =
  dp_eval_pred

(** val api_vp_narrow_cs :
    (itv0 * sign) -> (itv0 * sign) -> (itv0 * sign) option **)

let api_vp_narrow_cs x y =
  vp_narrow ival_narrow sign_narrow x y

(** val api_vp_join_cs : (itv0 * sign) -> (itv0 * sign) -> itv0 * sign **)

let api_vp_join_cs x y =
  vp_join ival_join sign_join x y

(** val api_narrow_truth_cs :
    (itv0 * itv0 truth) -> (sign * sign truth) -> (itv0 * sign) truth **)

let api_narrow_truth_cs =
  narrow_truth

(** val api_reduce_cs : (itv0 * sign) -> itv0 * sign **)

let api_reduce_cs =
  reduce_cs

(** val api_ival_const : Zarith_shim.z -> itv0 **)

let api_ival_const =
  ival_const

(** val api_ival_range :
    Zarith_shim.z option -> Zarith_shim.z option -> itv0 **)

let api_ival_range =
  ival_range

(** val api_ival_join : itv0 -> itv0 -> itv0 **)

let api_ival_join =
  ival_join

(** val api_ival_narrow : itv0 -> itv0 -> itv0 option **)

let api_ival_narrow =
  ival_narrow

(** val api_ival_mem : Zarith_shim.z -> itv0 -> bool **)

let api_ival_mem =
  mem

(** val api_sign_of_z : Zarith_shim.z -> sign **)

let api_sign_of_z =
  sign_of_z

(** val api_ce_join :
    (cv_state * eq_state) -> (cv_state * eq_state) -> cv_state * eq_state **)

let api_ce_join x y =
  vp_join cv_join eq_join x y

(** val api_ce_narrow :
    (cv_state * eq_state) -> (cv_state * eq_state) -> (cv_state * eq_state)
    option **)

let api_ce_narrow x y =
  vp_narrow cv_narrow eq_narrow x y

(** val api_ce_incl :
    (cv_state * eq_state) -> (cv_state * eq_state) -> bool **)

let api_ce_incl x y =
  dp_incl cv_incl eq_incl x y

(** val api_ce_extract :
    (cv_state * eq_state) -> base_id0 -> (itv0 * (reductness * reductness))
    option * status **)

let api_ce_extract s b =
  dp_extract ival_narrow itv_eqb top cv_extract eq_extract s b

(** val api_ce_assign :
    base_id0 -> base_id0 list -> itv0 -> (cv_state * eq_state) ->
    (cv_state * eq_state) option **)

let api_ce_assign b srcs v s =
  dp_assign cv_assign eq_assign b srcs v s

(** val api_ce_havoc :
    base_id0 -> (cv_state * eq_state) -> cv_state * eq_state **)

let api_ce_havoc b s =
  dp_pair (cv_havoc b) (eq_havoc b) s

(** val api_ce_relate :
    base_id0 list -> (cv_state * eq_state) -> base_id0 list option **)

let api_ce_relate bs s =
  dp_relate cv_relate eq_relate bs s

(** val api_ce_reuse :
    base_id0 list -> (cv_state * eq_state) -> (cv_state * eq_state) ->
    cv_state * eq_state **)

let api_ce_reuse bs cur out =
  dp_reuse cv_reuse eq_reuse bs cur out

(** val api_eq_copy : base_id0 -> base_id0 -> eq_state -> eq_state **)

let api_eq_copy =
  eq_copy

(** val api_ct_assign :
    base_id0 -> base_id0 list -> itv0 -> (cv_state * taint_state) ->
    (cv_state * taint_state) option **)

let api_ct_assign b srcs v s =
  dp_assign cv_assign taint_assign b srcs v s

(** val api_ct_join :
    (cv_state * taint_state) -> (cv_state * taint_state) ->
    cv_state * taint_state **)

let api_ct_join x y =
  vp_join cv_join taint_join x y

(** val api_taint_mem : taint_state -> base_id0 -> bool **)

let api_taint_mem =
  taint_mem

(** val api_taint_havoc_fixed : base_id0 -> taint_state -> taint_state **)

let api_taint_havoc_fixed =
  taint_havoc_fixed

(** val api_taint_havoc_upstream : base_id0 -> taint_state -> taint_state **)

let api_taint_havoc_upstream =
  taint_havoc_upstream

(** val api_store_get_prod_ce :
    cv_state tb -> eq_state tb -> (cv_state * eq_state) tb **)

let api_store_get_prod_ce l r =
  store_get_prod [] [] l r

(** val api_store_get_cv :
    bool -> (Zarith_shim.z * cv_state) list -> Zarith_shim.z -> cv_state tb **)

let api_store_get_cv =
  store_get

(** val api_store_set_cv :
    (Zarith_shim.z * cv_state) list -> Zarith_shim.z -> cv_state ->
    (Zarith_shim.z * cv_state) list **)

let api_store_set_cv =
  store_set

(** val api_mode_join : mode -> mode -> mode **)

let api_mode_join =
  mode_join

(** val api_mode_narrow : mode -> mode -> mode **)

let api_mode_narrow =
  mode_narrow

(** val api_mode_of_chars : mchar list -> mode option **)

let api_mode_of_chars =
  mode_of_chars

(** val api_mode_to_chars : mode -> mchar list **)

let api_mode_to_chars =
  mode_to_chars

(** val api_fmode_parse : fsuffix -> mode option **)

let api_fmode_parse =
  fmode_parse

(** val api_fmode_print_upstream : mode -> fsuffix **)

let api_fmode_print_upstream =
  fmode_print_upstream

(** val api_fmode_print_fixed : mode -> fsuffix **)

let api_fmode_print_fixed =
  fmode_print_fixed

(** val api_rt_assign_fixed :
    base_id0 -> base_id0 list -> itv0 -> (taint_state * mode) option ->
    (taint_state * mode) option option **)

let api_rt_assign_fixed b srcs v x =
  rd_assign taint_assign taint_havoc_fixed b srcs v x

(** val api_rt_assign_upstream :
    base_id0 -> base_id0 list -> itv0 -> (taint_state * mode) option ->
    (taint_state * mode) option option **)

let api_rt_assign_upstream b srcs v x =
  rd_assign taint_assign taint_havoc_upstream b srcs v x

(** val api_rt_finalize :
    (taint_state * mode) option -> (taint_state * mode) option ->
    (taint_state * mode) option option **)

let api_rt_finalize pre post =
  rd_finalize taint_finalize pre post

(** val start_formals_f :
    (base_id0 -> base_id0 list -> 'a2 -> 'a1 -> 'a1 option) ->
    ((base_id0 * base_id0 list) * 'a2) list -> 'a1 -> 'a1 option **)

let rec start_formals_f assign fs s =
  match fs with
  | [] -> Some s
  | p :: rest ->
    let (p0, a) = p in
    let (f, srcs) = p0 in
    (match assign f srcs a s with
     | Some s' -> start_formals_f assign rest s'
     | None -> None)

(** val api_rc_start_call :
    (Zarith_shim.z * mode) list -> Zarith_shim.z -> ((base_id0 * base_id0
    list) * itv0) list -> base_id0 list -> (cv_state * mode) option ->
    (cv_state * mode) option option **)

let api_rc_start_call fm kf afs formals x =
  rd_start_call fm kf (start_formals_f cv_assign afs) (cv_enter formals) [] x

(** val api_rc_extract :
    (cv_state * mode) option -> base_id0 -> itv0 option * status **)

let api_rc_extract x b =
  rd_extract top cv_extract x b

(** val api_re_start_call :
    (Zarith_shim.z * mode) list -> Zarith_shim.z -> ((base_id0 * base_id0
    list) * itv0) list -> base_id0 list -> (eq_state * mode) option ->
    (eq_state * mode) option option **)

let api_re_start_call fm kf afs formals x =
  rd_start_call fm kf (start_formals_f eq_assign afs) (eq_kill formals) [] x

(** val api_re_extract :
    (eq_state * mode) option -> base_id0 -> itv0 option * status **)

let api_re_extract x b =
  rd_extract top eq_extract x b

(** val api_mode_lookup :
    (Zarith_shim.z * mode) list -> Zarith_shim.z -> mode option **)

let api_mode_lookup =
  mode_lookup

(** val api_cfg_upstream : Zarith_shim.z -> reg list -> cfg_entry list **)

let api_cfg_upstream =
  cfg_configure_upstream

(** val api_cfg_fixed : Zarith_shim.z -> reg list -> cfg_entry list option **)

let api_cfg_fixed =
  cfg_configure_fixed

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
