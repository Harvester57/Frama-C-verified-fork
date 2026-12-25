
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

  let rec leb n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n0

  (** val max : int -> int -> int **)

  let rec max n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> n0)
        (fun m' -> Stdlib.succ (max n' m'))
        m)
      n0
 end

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
        (fun q0 -> compare_cont r p q0)
        (fun q0 -> compare_cont 1 p q0)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont (-1) p q0)
        (fun q0 -> compare_cont r p q0)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n0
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
        (fun q0 -> double_mask (sub_mask p q0))
        (fun q0 -> succ_double_mask (sub_mask p q0))
        (fun _ -> IsPos (Zarith_shim.z_2p p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun q0 -> double_mask (sub_mask p q0))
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
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun q0 -> double_mask (sub_mask p q0))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> double_mask (sub_mask_carry p q0))
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun _ -> double_pred_mask p)
        y)
      (fun _ -> IsNeg)
      x

  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont r p q0)
        (fun q0 -> compare_cont 1 p q0)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont (-1) p q0)
        (fun q0 -> compare_cont r p q0)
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
  (** val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let coq_land n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> Zarith_shim.z_zero)
        (fun q0 -> Zarith_shim.z_land p q0)
        m)
      n0
 end

module Z =
 struct
  (** val of_nat : int -> Zarith_shim.z **)

  let of_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_zero)
      (fun n1 -> (Pos.of_succ_nat n1))
      n0

  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
          Zarith_shim.z_one
      in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0)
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

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val qopp : q -> q **)

let qopp x =
  { qnum = (Zarith_shim.z_opp x.qnum); qden = x.qden }

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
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
  { min = None; max0 = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max0 = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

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
       else Value { min = mn; max0 = mx; rem = r; modu = m }
     | None -> Value { min = mn; max0 = mx; rem = r; modu = m })
  | None -> Value { min = mn; max0 = mx; rem = r; modu = m }

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t.modu) t.rem)
      (min_le_elt t.min x))
    (max_ge_elt t.max0 x)

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max0 t1.max0))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then (a, (Zarith_shim.z_one, Zarith_shim.z_zero))
  else let q0 = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let (g, p) = euclid_ext_aux r b in
       let (u, v) = p in
       (g, (v, (Zarith_shim.z_sub u (Zarith_shim.z_mul q0 v))))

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
  let mx = max_max t1.max0 t2.max0 in
  { min = mn; max0 = mx; rem = r; modu = m }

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
       let mx = compute_last_common t1.max0 t2.max0 r m in
       make_or_bottom mn mx r m
  else Bottom

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

type flt = binary_float

(** val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt **)

let flt_zero _ _ s =
  B754_zero s

(** val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_zero prec emax =
  flt_zero prec emax false

(** val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let flt_is_nan _ _ = function
| B754_nan -> true
| _ -> false

(** val flt_total_compare :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int **)

let flt_total_compare _ _ x y =
  match x with
  | B754_zero s1 ->
    (match y with
     | B754_zero s2 ->
       if s1 then if s2 then 0 else (-1) else if s2 then 1 else 0
     | B754_infinity s -> if s then 1 else (-1)
     | B754_nan -> 1
     | B754_finite (s, _, _) -> if s then 1 else (-1))
  | B754_infinity s ->
    if s
    then (match y with
          | B754_infinity s0 -> if s0 then 0 else (-1)
          | B754_nan -> 1
          | _ -> (-1))
    else (match y with
          | B754_infinity s0 -> if s0 then 1 else 0
          | _ -> 1)
  | B754_nan -> (match y with
                 | B754_nan -> 0
                 | _ -> (-1))
  | B754_finite (s, m1, e1) ->
    if s
    then (match y with
          | B754_zero _ -> (-1)
          | B754_infinity s0 -> if s0 then 1 else (-1)
          | B754_nan -> 1
          | B754_finite (s0, m2, e2) ->
            if s0
            then ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                    (fun _ -> Zarith_shim.z_compare m2 m1)
                    (fun _ -> (-1))
                    (fun _ -> 1)
                    (Zarith_shim.z_compare e2 e1))
            else (-1))
    else (match y with
          | B754_infinity s0 -> if s0 then 1 else (-1)
          | B754_finite (s0, m2, e2) ->
            if s0
            then 1
            else ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                    (fun _ -> Zarith_shim.z_compare m1 m2)
                    (fun _ -> (-1))
                    (fun _ -> 1)
                    (Zarith_shim.z_compare e1 e2))
          | _ -> 1)

(** val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_leb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    (flt_total_compare prec emax x y)

(** val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_min prec emax x y =
  if flt_leb prec emax x y then x else y

(** val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_max prec emax x y =
  if flt_leb prec emax x y then y else x

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

(** val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval **)

let singleton prec emax x =
  if flt_is_nan prec emax x then FNaN else FItv (x, x, false)

(** val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_pos_zero prec emax = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (&&) (flt_leb prec emax lo (flt_pos_zero prec emax))
    (flt_leb prec emax (flt_pos_zero prec emax) hi)

type int_set = Zarith_shim.z list

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

(** val base_null : base_id **)

let base_null =
  Zarith_shim.z_zero

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

(** val map_lookup : base_id -> (base_id * ival) list -> ival option **)

let rec map_lookup b = function
| [] -> None
| p :: rest ->
  let (k, v) = p in
  if Zarith_shim.z_eqb k b
  then Some v
  else if Zarith_shim.z_ltb b k then None else map_lookup b rest

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BBAnd
| BBOr
| BBXor
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BPlusPI of Zarith_shim.z
| BMinusPI of Zarith_shim.z
| BMinusPP of Zarith_shim.z

(** val is_insert : Zarith_shim.z -> int_set -> int_set **)

let rec is_insert z0 = function
| [] -> z0 :: []
| x :: xs ->
  if Zarith_shim.z_ltb z0 x
  then z0 :: (x :: xs)
  else if Zarith_shim.z_eqb z0 x then x :: xs else x :: (is_insert z0 xs)

(** val is_mem : Zarith_shim.z -> int_set -> bool **)

let rec is_mem z0 = function
| [] -> false
| x :: xs ->
  if Zarith_shim.z_ltb z0 x
  then false
  else if Zarith_shim.z_eqb z0 x then true else is_mem z0 xs

(** val is_union : int_set -> int_set -> int_set **)

let rec is_union = function
| [] -> (fun s2 -> s2)
| x :: xs ->
  let rec go = function
  | [] -> x :: xs
  | y :: ys ->
    if Zarith_shim.z_ltb x y
    then x :: (is_union xs (y :: ys))
    else if Zarith_shim.z_eqb x y then x :: (is_union xs ys) else y :: (go ys)
  in go

(** val is_included0 :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool **)

let is_included0 prec emax v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> true
             | FItv (_, _, n2) -> n2)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&) ((&&) (flt_leb prec emax lo2 lo1) (flt_leb prec emax hi1 hi2))
         ((||) (negb n1) n2))

(** val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let join0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo, hi, _) -> FItv (lo, hi, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
         ((||) n1 n2)))

(** val narrow0 :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0 **)

let narrow0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> Value0 FNaN
     | FItv (_, _, n2) -> if n2 then Value0 FNaN else Bottom0)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then Value0 FNaN else Bottom0
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax lo1 lo2 in
       let hi = flt_min prec emax hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value0 (FItv (lo, hi, hn))
       else if hn then Value0 FNaN else Bottom0)

(** val iv_bottom : ival **)

let iv_bottom =
  ISet []

(** val iv_top : ival **)

let iv_top =
  ITop top

(** val iv_is_bottom : ival -> bool **)

let iv_is_bottom = function
| ISet s -> (match s with
             | [] -> true
             | _ :: _ -> false)
| _ -> false

(** val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec sorted_mem_b x = function
| [] -> false
| y :: ys ->
  if Zarith_shim.z_eqb x y
  then true
  else if Zarith_shim.z_ltb x y then false else sorted_mem_b x ys

(** val sorted_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_union l1 l2 =
  match l1 with
  | [] -> l2
  | x :: xs ->
    let rec aux = function
    | [] -> x :: xs
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then x :: (sorted_union xs (y :: ys))
      else if Zarith_shim.z_eqb x y
           then x :: (sorted_union xs ys)
           else y :: (aux ys)
    in aux l2

(** val sorted_inter :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_inter l1 l2 =
  match l1 with
  | [] -> []
  | x :: xs ->
    let rec aux = function
    | [] -> []
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then sorted_inter xs (y :: ys)
      else if Zarith_shim.z_eqb x y then x :: (sorted_inter xs ys) else aux ys
    in aux l2

(** val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec sorted_subset_b l1 l2 =
  match l1 with
  | [] -> true
  | x :: xs ->
    let rec aux = function
    | [] -> false
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then false
      else if Zarith_shim.z_eqb x y then sorted_subset_b xs ys else aux ys
    in aux l2

(** val bs_union : base_set -> base_set -> base_set **)

let bs_union bs1 bs2 =
  match bs1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (sorted_union l1 l2))

(** val cv_map_filter :
    (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list **)

let cv_map_filter p m =
  filter (fun kv -> p (fst kv)) m

(** val cv_map_bases_list : (base_id * ival) list -> base_id list **)

let rec cv_map_bases_list = function
| [] -> []
| p :: rest ->
  let (k, _) = p in
  if Zarith_shim.z_ltb Zarith_shim.z_zero k
  then k :: (cv_map_bases_list rest)
  else cv_map_bases_list rest

(** val cv_map_bases : (base_id * ival) list -> base_set **)

let cv_map_bases m =
  BSFin (cv_map_bases_list m)

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val iv_is_included : ival -> ival -> bool **)

let iv_is_included v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> false
           | _ :: _ -> sorted_subset_b s1 s2)
        | ITop iv2 -> forallb (fun z0 -> mem z0 iv2) s1
        | _ -> false))
  | IFloat32 fv1 ->
    (match v2 with
     | IFloat32 fv2 ->
       is_included0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) fv1 fv2
     | _ -> false)
  | IFloat64 fv1 ->
    (match v2 with
     | IFloat64 fv2 ->
       is_included0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2
     | _ -> false)
  | ITop iv1 -> (match v2 with
                 | ITop iv2 -> is_included iv1 iv2
                 | _ -> false)

(** val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option **)

let cv_lat_iv_join sc v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ ->
             let u = sorted_union s1 s2 in
             if Zarith_shim.z_leb (Z.of_nat (length u)) sc
             then Some (ISet u)
             else Some (ITop (join (int_set_to_itv s1) (int_set_to_itv s2))))
        | ITop iv2 -> Some (ITop (join (int_set_to_itv s1) iv2))
        | _ -> None))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 fv2 ->
       Some (IFloat32
         (join0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) fv1 fv2))
     | _ -> None)
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 fv2 ->
       Some (IFloat64
         (join0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2))
     | _ -> None)
  | ITop iv1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (join iv1 (int_set_to_itv s2))))
     | ITop iv2 -> Some (ITop (join iv1 iv2))
     | _ -> None)

(** val iv_narrow : ival -> ival -> ival **)

let iv_narrow v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> ISet []
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> ISet []
           | _ :: _ -> ISet (sorted_inter s s2))
        | IFloat32 fv ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
          then IFloat32
                 (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                   (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one)))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))))))
          else ISet []
        | IFloat64 fv ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))))))))) fv)
          then IFloat64
                 (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                   Zarith_shim.z_one))))))))))
                   (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one))))) (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one))))))))))))
          else ISet []
        | ITop iv2 -> ISet (filter (fun z0 -> mem z0 iv2) s)))
  | IFloat32 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> ISet []
        | _ :: _ ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
          then IFloat32
                 (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                   (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one)))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))))))
          else ISet [])
     | IFloat32 fv2 ->
       (match narrow0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) fv fv2 with
        | Bottom0 -> ISet []
        | Value0 fv0 -> IFloat32 fv0)
     | IFloat64 _ -> ISet []
     | ITop iv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
       then IFloat32
              (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))
                (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
       else ISet [])
  | IFloat64 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> ISet []
        | _ :: _ ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))))))))) fv)
          then IFloat64
                 (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                   Zarith_shim.z_one))))))))))
                   (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one))))) (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one))))))))))))
          else ISet [])
     | IFloat32 _ -> ISet []
     | IFloat64 fv2 ->
       (match narrow0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv fv2 with
        | Bottom0 -> ISet []
        | Value0 fv0 -> IFloat64 fv0)
     | ITop iv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              fv)
       then IFloat64
              (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))))))
                (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                  Zarith_shim.z_one))))))))))))
       else ISet [])
  | ITop iv ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> ISet []
        | _ :: _ -> ISet (filter (fun z0 -> mem z0 iv) s2))
     | IFloat32 fv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
       then IFloat32
              (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))
                (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
       else ISet []
     | IFloat64 fv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              fv)
       then IFloat64
              (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))))))
                (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                  Zarith_shim.z_one))))))))))))
       else ISet []
     | ITop iv2 ->
       (match narrow iv iv2 with
        | Bottom -> ISet []
        | Value iv0 -> ITop iv0))

(** val cv_map_merge_opt :
    (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
    list -> (base_id * ival) list option **)

let rec cv_map_merge_opt f m1 m2 =
  match m1 with
  | [] -> Some m2
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> Some ((k1, v1) :: rest1)
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then (match cv_map_merge_opt f rest1 ((k2, v2) :: rest2) with
            | Some r -> Some ((k1, v1) :: r)
            | None -> None)
      else if Zarith_shim.z_eqb k1 k2
           then (match f v1 v2 with
                 | Some v ->
                   (match cv_map_merge_opt f rest1 rest2 with
                    | Some r -> Some ((k1, v) :: r)
                    | None -> None)
                 | None -> None)
           else (match aux rest2 with
                 | Some r -> Some ((k2, v2) :: r)
                 | None -> None)
    in aux m2

(** val cv_join : Zarith_shim.z -> cval -> cval -> cval **)

let cv_join sc v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_union bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> v1
        | _ :: _ -> CVTop ((bs_union bs1 (cv_map_bases m2)), o1)))
  | CVMap m1 ->
    (match m1 with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, o2) -> CVTop ((bs_union (cv_map_bases m1) bs2), o2)
        | CVMap m2 ->
          (match m2 with
           | [] -> v1
           | _ :: _ ->
             (match cv_map_merge_opt (cv_lat_iv_join sc) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

type abs_range = { ar_base : base_id; ar_start : Zarith_shim.z;
                   ar_size : Zarith_shim.z }

(** val cval_add_base_ival :
    Zarith_shim.z -> base_id -> ival -> cval -> cval **)

let cval_add_base_ival sc b iv loc =
  if iv_is_bottom iv then loc else cv_join sc loc (CVMap ((b, iv) :: []))

(** val cval_find_base : base_id -> cval -> ival **)

let cval_find_base b = function
| CVTop (_, _) -> iv_top
| CVMap m -> (match map_lookup b m with
              | Some iv -> iv
              | None -> iv_bottom)

(** val ival_shift_const : Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let ival_shift_const _ delta = function
| ISet s -> ISet (map (fun z0 -> Zarith_shim.z_add z0 delta) s)
| ITop itv0 ->
  let mn' =
    match itv0.min with
    | Some a -> Some (Zarith_shim.z_add a delta)
    | None -> None
  in
  let mx' =
    match itv0.max0 with
    | Some b -> Some (Zarith_shim.z_add b delta)
    | None -> None
  in
  let m = itv0.modu in
  let r' = Zarith_shim.z_fmod (Zarith_shim.z_add itv0.rem delta) m in
  ITop { min = mn'; max0 = mx'; rem = r'; modu = m }
| _ -> iv_top

(** val iv_equal : ival -> ival -> bool **)

let iv_equal v1 v2 =
  (&&) (iv_is_included v1 v2) (iv_is_included v2 v1)

(** val cval_remove_base : base_id -> cval -> cval **)

let cval_remove_base b loc = match loc with
| CVTop (_, _) -> loc
| CVMap m -> CVMap (cv_map_filter (fun k -> negb (Zarith_shim.z_eqb k b)) m)

(** val fixed_convert_abs_targets :
    abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list **)

let fixed_convert_abs_targets abs addr =
  let interior =
    flat_map (fun r ->
      let ofs = Zarith_shim.z_sub addr r.ar_start in
      if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero ofs)
           (Zarith_shim.z_ltb ofs r.ar_size)
      then (r.ar_base, ofs) :: []
      else []) abs
  in
  (match interior with
   | [] ->
     flat_map (fun r ->
       let ofs = Zarith_shim.z_sub addr r.ar_start in
       if Zarith_shim.z_eqb ofs r.ar_size then (r.ar_base, ofs) :: [] else [])
       abs
   | _ :: _ -> interior)

(** val bits_convert_set_targets :
    Zarith_shim.z -> abs_range list -> Zarith_shim.z list -> cval -> cval **)

let bits_convert_set_targets sc abs zs loc =
  let acc =
    fold_left (fun st z0 ->
      fold_left (fun st' p ->
        cval_add_base_ival sc (fst p) (ISet ((snd p) :: [])) st')
        (fixed_convert_abs_targets abs z0) st)
      zs loc
  in
  let all_covered =
    forallb (fun z0 ->
      match fixed_convert_abs_targets abs z0 with
      | [] -> false
      | _ :: _ -> true) zs
  in
  if all_covered then cval_remove_base base_null acc else acc

(** val bits_convert_itv_one :
    Zarith_shim.z -> abs_range list -> ival -> cval -> abs_range -> cval **)

let bits_convert_itv_one sc abs iv_null acc r =
  let shifted = ival_shift_const sc (Zarith_shim.z_opp r.ar_start) iv_null in
  let adj_takes_end =
    (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero r.ar_size)
      (existsb (fun p -> negb (Zarith_shim.z_eqb (fst p) r.ar_base))
        (fixed_convert_abs_targets abs
          (Zarith_shim.z_add r.ar_start r.ar_size)))
  in
  let hi =
    if adj_takes_end
    then Zarith_shim.z_sub r.ar_size Zarith_shim.z_one
    else r.ar_size
  in
  let valid_rng = ITop { min = (Some Zarith_shim.z_zero); max0 = (Some hi);
    rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }
  in
  let valid_ofs = iv_narrow valid_rng shifted in
  if iv_is_bottom valid_ofs
  then acc
  else let acc1 = cval_add_base_ival sc r.ar_base valid_ofs acc in
       if iv_equal shifted valid_ofs
       then cval_remove_base base_null acc1
       else acc1

(** val bits_convert_absolute_addresses :
    Zarith_shim.z -> abs_range list -> cval -> cval **)

let bits_convert_absolute_addresses sc abs loc =
  match abs with
  | [] -> loc
  | _ :: _ ->
    let iv_null = cval_find_base base_null loc in
    if iv_is_bottom iv_null
    then loc
    else (match iv_null with
          | ISet zs -> bits_convert_set_targets sc abs zs loc
          | _ -> fold_left (bits_convert_itv_one sc abs iv_null) abs loc)

type ctype_shape =
| TScalar of Zarith_shim.z
| TArrayShape of ctype_shape * Zarith_shim.z
| TStructShape of ctype_fields
| TUnionShape of ctype_fields
and ctype_fields =
| CTFNil
| CTFCons of ctype_shape * ctype_fields

(** val ctype_shape_bits : ctype_shape -> Zarith_shim.z **)

let rec ctype_shape_bits = function
| TScalar b -> Zarith_shim.z_max Zarith_shim.z_zero b
| TArrayShape (elem, n0) ->
  Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero n0)
    (ctype_shape_bits elem)
| TStructShape fs -> ctype_fields_sum fs
| TUnionShape fs -> ctype_fields_max fs

(** val ctype_fields_sum : ctype_fields -> Zarith_shim.z **)

and ctype_fields_sum = function
| CTFNil -> Zarith_shim.z_zero
| CTFCons (f, rest) ->
  Zarith_shim.z_add (ctype_shape_bits f) (ctype_fields_sum rest)

(** val ctype_fields_max : ctype_fields -> Zarith_shim.z **)

and ctype_fields_max = function
| CTFNil -> Zarith_shim.z_zero
| CTFCons (f, rest) ->
  Zarith_shim.z_max (ctype_shape_bits f) (ctype_fields_max rest)

(** val final_empty_struct_exact : ctype_shape -> bool **)

let rec final_empty_struct_exact = function
| TScalar _ -> false
| TArrayShape (elem, _) -> final_empty_struct_exact elem
| TStructShape fs -> final_empty_struct_last fs
| TUnionShape fs -> Zarith_shim.z_eqb (ctype_fields_max fs) Zarith_shim.z_zero

(** val final_empty_struct_last : ctype_fields -> bool **)

and final_empty_struct_last = function
| CTFNil -> true
| CTFCons (f, rest) ->
  (match rest with
   | CTFNil ->
     (||) (Zarith_shim.z_eqb (ctype_shape_bits f) Zarith_shim.z_zero)
       (final_empty_struct_exact f)
   | CTFCons (_, _) -> final_empty_struct_last rest)

(** val fixed_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z **)

let fixed_base_alignof_abs start_bits =
  if (||) (Zarith_shim.z_leb start_bits Zarith_shim.z_zero)
       (negb
         (Zarith_shim.z_eqb
           (Zarith_shim.z_fmod start_bits (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           Zarith_shim.z_zero))
  then Zarith_shim.z_one
  else let byte_start =
         Zarith_shim.z_fdiv start_bits (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))
       in
       if Zarith_shim.z_leb byte_start Zarith_shim.z_zero
       then Zarith_shim.z_one
       else byte_start

type thread_id = Zarith_shim.z

type mutex_state = { ms_owner : thread_id option; ms_valid : bool }

(** val fixed_pthread_mutex_trylock :
    bool -> mutex_state -> Zarith_shim.z list **)

let fixed_pthread_mutex_trylock concurrent m =
  if negb m.ms_valid
  then (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))) :: []
  else (match m.ms_owner with
        | Some _ ->
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))) :: []
        | None ->
          if concurrent
          then Zarith_shim.z_zero :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))) :: [])
          else Zarith_shim.z_zero :: [])

(** val fixed_pthread_join_ret : cval -> cval **)

let fixed_pthread_join_ret ret_val =
  ret_val

type inout_state = { io_over_out : int_set; io_over_in : int_set;
                     io_under_out : int_set; io_op_in : int_set }

(** val zset_diff : int_set -> int_set -> int_set **)

let zset_diff s1 s2 =
  filter (fun x -> negb (is_mem x s2)) s1

type sexp =
| SEConst of Zarith_shim.z
| SELval of Zarith_shim.z
| SEAddr of Zarith_shim.z
| SEBin of binop * sexp * sexp

(** val sexp_height : sexp -> int **)

let rec sexp_height = function
| SEBin (_, e1, e2) -> Stdlib.succ (Nat.max (sexp_height e1) (sexp_height e2))
| _ -> 0

(** val hce_height_limit : int **)

let hce_height_limit =
  Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ 0)))))))

type hce_kill_kind =
| HCEModified
| HCEDeleted

(** val sexp_replace :
    hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option **)

let rec sexp_replace kind late heir = function
| SEConst z0 -> Some (SEConst z0)
| SELval lv ->
  if Zarith_shim.z_eqb lv late then Some heir else Some (SELval lv)
| SEAddr lv ->
  (match kind with
   | HCEModified -> Some (SEAddr lv)
   | HCEDeleted ->
     if Zarith_shim.z_eqb lv late then None else Some (SEAddr lv))
| SEBin (op, e1, e2) ->
  (match sexp_replace kind late heir e1 with
   | Some r1 ->
     (match sexp_replace kind late heir e2 with
      | Some r2 ->
        let res = SEBin (op, r1, r2) in
        if Nat.leb (sexp_height res) hce_height_limit then Some res else None
      | None -> None)
   | None -> None)

(** val fixed_inout_assign :
    bool -> bool -> Zarith_shim.z -> inout_state -> inout_state **)

let fixed_inout_assign exact is_vol loc st =
  let over_out' = is_insert loc st.io_over_out in
  let under_out' =
    if (&&) exact (negb is_vol)
    then is_insert loc st.io_under_out
    else st.io_under_out
  in
  { io_over_out = over_out'; io_over_in = st.io_over_in; io_under_out =
  under_out'; io_op_in = st.io_op_in }

(** val fixed_inout_overwrite :
    int_set -> int_set -> inout_state -> inout_state **)

let fixed_inout_overwrite out_locs in_locs st =
  { io_over_out = (is_union st.io_over_out out_locs); io_over_in =
    (is_union st.io_over_in in_locs); io_under_out = st.io_under_out;
    io_op_in = (is_union st.io_op_in (zset_diff in_locs st.io_under_out)) }

type domain_mode =
| DMDisabled
| DMEnabled
| DMRestricted of Zarith_shim.z

type pretty_res =
| PROk of Zarith_shim.z
| PRAssertFailure

(** val fixed_domain_mode_pretty : domain_mode -> pretty_res **)

let fixed_domain_mode_pretty = function
| DMDisabled -> PROk Zarith_shim.z_zero
| DMEnabled -> PROk Zarith_shim.z_one
| DMRestricted fn_id ->
  PROk
    (Zarith_shim.z_add (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_max Zarith_shim.z_zero fn_id))

(** val zpair_eqb :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) -> bool **)

let zpair_eqb a b =
  (&&) (Zarith_shim.z_eqb (fst a) (fst b)) (Zarith_shim.z_eqb (snd a) (snd b))

(** val zpair_mem :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec zpair_mem x = function
| [] -> false
| y :: tl -> if zpair_eqb x y then true else zpair_mem x tl

(** val z_max_list : Zarith_shim.z list -> Zarith_shim.z **)

let rec z_max_list = function
| [] -> Zarith_shim.z_zero
| x :: tl -> Zarith_shim.z_max x (z_max_list tl)

(** val glue_fix_49 :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let glue_fix_49 in_bounds_state oob_tail_state =
  match in_bounds_state with
  | Some s ->
    (match oob_tail_state with
     | Some t -> Some (Zarith_shim.z_lor s t)
     | None -> Some s)
  | None -> None

(** val glue_fix_55 :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let glue_fix_55 src_bases fresh_init =
  match src_bases with
  | [] -> fresh_init
  | _ :: _ -> app src_bases fresh_init

(** val glue_fix_68 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let glue_fix_68 has_incoming part_size idx_size =
  if has_incoming
  then (Zarith_shim.z_zero, Zarith_shim.z_zero)
  else (part_size, idx_size)

(** val glue_fix_69 : bool -> bool -> bool -> bool **)

let glue_fix_69 _ =
  (||)

type vertex_rationing_mode =
| VRMReturnSplit
| VRMStmtRation
| VRMNoRation

(** val glue_fix_69_v2 :
    bool -> bool -> bool -> bool -> bool * vertex_rationing_mode **)

let glue_fix_69_v2 is_return_point has_stmt is_skip_annot is_wto_head =
  if has_stmt
  then if glue_fix_69 is_skip_annot (negb is_skip_annot) is_wto_head
       then (true, VRMStmtRation)
       else (false, VRMNoRation)
  else if is_return_point
       then (true, VRMReturnSplit)
       else (false, VRMNoRation)

(** val glue_fix_70 :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
    bool * (Zarith_shim.z * Zarith_shim.z) list **)

let glue_fix_70 visited key =
  if zpair_mem key visited then (false, visited) else (true, (key :: visited))

(** val glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list **)

let rec glue_fix_71 = function
| [] -> []
| o :: tl ->
  (match o with
   | Some h -> h :: (glue_fix_71 tl)
   | None -> glue_fix_71 tl)

(** val glue_fix_72 :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let glue_fix_72 out_l out_r =
  forallb (fun e -> zpair_mem e out_r) out_l

(** val glue_fix_73 : bool -> bool -> bool -> bool **)

let glue_fix_73 l_is_top r_is_top body_incl =
  if r_is_top then true else if l_is_top then false else body_incl

(** val glue_fix_74_incl : bool -> bool -> bool **)

let glue_fix_74_incl =
  (&&)

(** val glue_fix_74_join :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let glue_fix_74_join open_edges unroll_edges entry_bridge =
  app entry_bridge (app open_edges unroll_edges)

(** val glue_fix_75 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list **)

let glue_fix_75 orig1 orig2 next_id =
  if Zarith_shim.z_eqb orig1 orig2
  then (orig1, [])
  else let fresh =
         Zarith_shim.z_max next_id
           (Zarith_shim.z_add (Zarith_shim.z_max orig1 orig2)
             Zarith_shim.z_one)
       in
       (fresh, ((fresh, orig1) :: ((fresh, orig2) :: [])))

(** val alloc_temps_from :
    Zarith_shim.z -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
    list **)

let rec alloc_temps_from base = function
| [] -> []
| f :: tl ->
  (f,
    base) :: (alloc_temps_from (Zarith_shim.z_add base Zarith_shim.z_one) tl)

(** val glue_fix_77 :
    Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z)
    list **)

let glue_fix_77 caller_formals fresh_base =
  let start =
    Zarith_shim.z_max fresh_base
      (Zarith_shim.z_add (z_max_list caller_formals) Zarith_shim.z_one)
  in
  alloc_temps_from start caller_formals

(** val glue_fix_78 :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let glue_fix_78 start_node copied_start existing_map =
  (start_node, copied_start) :: existing_map

(** val glue_fix_79 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z **)

let glue_fix_79 is_top op_kind depth =
  if is_top
  then (true, depth)
  else if Zarith_shim.z_eqb op_kind Zarith_shim.z_one
       then (false, (Zarith_shim.z_add depth Zarith_shim.z_one))
       else if Zarith_shim.z_eqb op_kind (Zarith_shim.z_2p1 Zarith_shim.z_one)
            then if Zarith_shim.z_ltb Zarith_shim.z_zero depth
                 then (false, (Zarith_shim.z_sub depth Zarith_shim.z_one))
                 else (true, Zarith_shim.z_zero)
            else (false, depth)

(** val glue_fix_83 : bool -> bool -> bool **)

let glue_fix_83 positive0 is_exists =
  negb ((&&) (negb positive0) is_exists)

(** val glue_fix_87 : bool -> bool -> bool -> bool **)

let glue_fix_87 target_is_bool same_signed same_width =
  (&&) ((&&) (negb target_is_bool) same_signed) same_width

(** val glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z **)

let glue_fix_87_norm_bool v =
  if Zarith_shim.z_eqb v Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_one

type logic_scalar_kind =
| LSKInt of Zarith_shim.z * bool * bool
| LSKFloat of Zarith_shim.z
| LSKPtr
| LSKLInt
| LSKLReal
| LSKOther

(** val glue_fix_87_v2 :
    bool -> logic_scalar_kind -> logic_scalar_kind -> bool **)

let glue_fix_87_v2 allow_ptr src dst =
  match src with
  | LSKInt (b1, s1, is_b1) ->
    (match dst with
     | LSKInt (b2, s2, is_b2) ->
       if (&&) is_b2 (negb is_b1)
       then false
       else if s1
            then if s2 then Zarith_shim.z_leb b1 b2 else false
            else if s2
                 then Zarith_shim.z_ltb b1 b2
                 else Zarith_shim.z_leb b1 b2
     | LSKLInt -> true
     | _ -> false)
  | LSKFloat r1 ->
    (match dst with
     | LSKFloat r2 -> Zarith_shim.z_leb r1 r2
     | LSKLReal -> true
     | _ -> false)
  | LSKPtr -> (match dst with
               | LSKPtr -> allow_ptr
               | _ -> false)
  | LSKLInt -> (match dst with
                | LSKLInt -> true
                | _ -> false)
  | LSKLReal -> (match dst with
                 | LSKLReal -> true
                 | _ -> false)
  | LSKOther -> false

type bool_cast_input =
| BCISet of Zarith_shim.z list
| BCIAbstract of bool * bool

(** val glue_fix_87_norm_bool_v2 : bool_cast_input -> Zarith_shim.z list **)

let glue_fix_87_norm_bool_v2 = function
| BCISet zs -> map glue_fix_87_norm_bool zs
| BCIAbstract (has_zero, has_nonzero) ->
  app
    (if has_zero then (glue_fix_87_norm_bool Zarith_shim.z_zero) :: [] else [])
    (if has_nonzero
     then (glue_fix_87_norm_bool Zarith_shim.z_one) :: []
     else [])

(** val glue_fix_88 : bool -> bool -> bool **)

let glue_fix_88 is_block_length fallback_is_ctype =
  if is_block_length then false else fallback_is_ctype

(** val glue_fix_90 : bool -> bool -> bool **)

let glue_fix_90 src_is_int dst_is_real =
  negb ((&&) src_is_int dst_is_real)

(** val glue_fix_94 : bool -> bool -> bool * bool **)

let glue_fix_94 has_filter_pred base_under_nonempty =
  if has_filter_pred
  then (true, true)
  else ((negb base_under_nonempty), (negb base_under_nonempty))

(** val glue_fix_95 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let glue_fix_95 is_weak target_count old_bits new_bits =
  if (||) is_weak (Zarith_shim.z_ltb Zarith_shim.z_one target_count)
  then Zarith_shim.z_lor old_bits new_bits
  else new_bits

(** val glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let glue_fix_96 unlock_error imprecise_target _ =
  if (||) unlock_error imprecise_target
  then (Zarith_shim.z_2p1 Zarith_shim.z_one)
  else (Zarith_shim.z_2p Zarith_shim.z_one)

(** val glue_fix_100 : bool -> bool -> bool -> bool -> bool **)

let glue_fix_100 is_null is_function is_read_only _ =
  negb ((||) ((||) is_null is_function) is_read_only)

(** val glue_fix_101 : Zarith_shim.z list -> bool -> Zarith_shim.z list **)

let glue_fix_101 active_domains = function
| true -> active_domains
| false -> []

(** val glue_fix_103 :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let glue_fix_103 =
  app

(** val glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z **)

let glue_fix_124 is_use_spec assumes_verified clause_holds =
  if negb clause_holds
  then Zarith_shim.z_zero
  else if (&&) is_use_spec (negb assumes_verified)
       then Zarith_shim.z_one
       else (Zarith_shim.z_2p Zarith_shim.z_one)

type postcond_kf_kind =
| PKLeaf
| PKBody
| PKBuiltin
| PKUseSpec

(** val glue_fix_124_v2 :
    postcond_kf_kind -> bool -> bool -> Zarith_shim.z **)

let glue_fix_124_v2 k assumes_verified clause_holds =
  match k with
  | PKBody ->
    if clause_holds
    then (Zarith_shim.z_2p Zarith_shim.z_one)
    else Zarith_shim.z_zero
  | PKUseSpec -> glue_fix_124 true assumes_verified clause_holds
  | _ -> Zarith_shim.z_zero

(** val ascii_lower : Zarith_shim.z -> Zarith_shim.z **)

let ascii_lower c =
  if (&&)
       (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))) c)
       (Zarith_shim.z_leb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))
  then Zarith_shim.z_add c (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))
  else c

(** val numerors_classify_str_bytes : Zarith_shim.z list -> Zarith_shim.z **)

let numerors_classify_str_bytes bs =
  match map ascii_lower bs with
  | [] -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
  | z0 :: l ->
    (Zarith_shim.z_case
       (fun _ -> Zarith_shim.z_zero)
       (fun p ->
       Zarith_shim.z_pos_case
         (fun p0 ->
         Zarith_shim.z_pos_case
           (fun p1 ->
           Zarith_shim.z_pos_case
             (fun _ -> Zarith_shim.z_zero)
             (fun p2 ->
             Zarith_shim.z_pos_case
               (fun p3 ->
               Zarith_shim.z_pos_case
                 (fun _ -> Zarith_shim.z_zero)
                 (fun p4 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ ->
                   match l with
                   | [] -> Zarith_shim.z_zero
                   | z1 :: l0 ->
                     (Zarith_shim.z_case
                        (fun _ -> Zarith_shim.z_zero)
                        (fun p5 ->
                        Zarith_shim.z_pos_case
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun _ -> Zarith_shim.z_zero)
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun _ -> Zarith_shim.z_zero)
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ ->
                                      match l0 with
                                      | [] -> Zarith_shim.z_zero
                                      | z2 :: l1 ->
                                        (Zarith_shim.z_case
                                           (fun _ ->
                                           Zarith_shim.z_zero)
                                           (fun p12 ->
                                           Zarith_shim.z_pos_case
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         match l1 with
                                                         | [] ->
                                                           Zarith_shim.z_zero
                                                         | z3 :: _ ->
                                                           (Zarith_shim.z_case
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              (fun p19 ->
                                                              Zarith_shim.z_pos_case
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                (fun p20 ->
                                                                Zarith_shim.z_pos_case
                                                                  (fun p21 ->
                                                                  Zarith_shim.z_pos_case
                                                                    (fun p22 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p23 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p24 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p25 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_one)
                                                                    p25)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p24)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p23)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p22)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p21)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  p20)
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                p19)
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              z3))
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ -> Zarith_shim.z_zero)
                                             p12)
                                           (fun _ -> Zarith_shim.z_zero)
                                           z2))
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ ->
                                      match l0 with
                                      | [] -> Zarith_shim.z_zero
                                      | z2 :: l1 ->
                                        (Zarith_shim.z_case
                                           (fun _ ->
                                           Zarith_shim.z_zero)
                                           (fun p12 ->
                                           Zarith_shim.z_pos_case
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         match l1 with
                                                         | [] ->
                                                           Zarith_shim.z_zero
                                                         | z3 :: _ ->
                                                           (Zarith_shim.z_case
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              (fun p19 ->
                                                              Zarith_shim.z_pos_case
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                (fun p20 ->
                                                                Zarith_shim.z_pos_case
                                                                  (fun p21 ->
                                                                  Zarith_shim.z_pos_case
                                                                    (fun p22 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p23 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p24 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p25 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one))
                                                                    p25)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p24)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p23)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p22)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p21)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  p20)
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                p19)
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              z3))
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun _ -> Zarith_shim.z_zero)
                                             p12)
                                           (fun _ -> Zarith_shim.z_zero)
                                           z2))
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun _ -> Zarith_shim.z_zero)
                          p5)
                        (fun _ -> Zarith_shim.z_zero)
                        z1))
                   p4)
                 (fun _ -> Zarith_shim.z_zero)
                 p3)
               (fun _ -> Zarith_shim.z_zero)
               (fun _ -> Zarith_shim.z_zero)
               p2)
             (fun _ -> Zarith_shim.z_zero)
             p1)
           (fun p1 ->
           Zarith_shim.z_pos_case
             (fun p2 ->
             Zarith_shim.z_pos_case
               (fun p3 ->
               Zarith_shim.z_pos_case
                 (fun _ -> Zarith_shim.z_zero)
                 (fun p4 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ ->
                   match l with
                   | [] -> Zarith_shim.z_zero
                   | z1 :: l0 ->
                     (Zarith_shim.z_case
                        (fun _ -> Zarith_shim.z_zero)
                        (fun p5 ->
                        Zarith_shim.z_pos_case
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun _ -> Zarith_shim.z_zero)
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun _ -> Zarith_shim.z_zero)
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ ->
                                      match l0 with
                                      | [] -> Zarith_shim.z_zero
                                      | z2 :: l1 ->
                                        (Zarith_shim.z_case
                                           (fun _ ->
                                           Zarith_shim.z_zero)
                                           (fun p12 ->
                                           Zarith_shim.z_pos_case
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         match l1 with
                                                         | [] ->
                                                           Zarith_shim.z_zero
                                                         | z3 :: _ ->
                                                           (Zarith_shim.z_case
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              (fun p19 ->
                                                              Zarith_shim.z_pos_case
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                (fun p20 ->
                                                                Zarith_shim.z_pos_case
                                                                  (fun p21 ->
                                                                  Zarith_shim.z_pos_case
                                                                    (fun p22 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p23 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p24 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p25 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_one)
                                                                    p25)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p24)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p23)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p22)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p21)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  p20)
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                p19)
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              z3))
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ -> Zarith_shim.z_zero)
                                             p12)
                                           (fun _ -> Zarith_shim.z_zero)
                                           z2))
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ ->
                                      match l0 with
                                      | [] -> Zarith_shim.z_zero
                                      | z2 :: l1 ->
                                        (Zarith_shim.z_case
                                           (fun _ ->
                                           Zarith_shim.z_zero)
                                           (fun p12 ->
                                           Zarith_shim.z_pos_case
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         match l1 with
                                                         | [] ->
                                                           Zarith_shim.z_zero
                                                         | z3 :: _ ->
                                                           (Zarith_shim.z_case
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              (fun p19 ->
                                                              Zarith_shim.z_pos_case
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                (fun p20 ->
                                                                Zarith_shim.z_pos_case
                                                                  (fun p21 ->
                                                                  Zarith_shim.z_pos_case
                                                                    (fun p22 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p23 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun p24 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun p25 ->
                                                                    Zarith_shim.z_pos_case
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one))
                                                                    p25)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p24)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p23)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p22)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    (fun _ ->
                                                                    Zarith_shim.z_zero)
                                                                    p21)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  (fun _ ->
                                                                  Zarith_shim.z_zero)
                                                                  p20)
                                                                (fun _ ->
                                                                Zarith_shim.z_zero)
                                                                p19)
                                                              (fun _ ->
                                                              Zarith_shim.z_zero)
                                                              z3))
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun _ -> Zarith_shim.z_zero)
                                             p12)
                                           (fun _ -> Zarith_shim.z_zero)
                                           z2))
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun _ -> Zarith_shim.z_zero)
                          p5)
                        (fun _ -> Zarith_shim.z_zero)
                        z1))
                   p4)
                 (fun _ -> Zarith_shim.z_zero)
                 p3)
               (fun _ -> Zarith_shim.z_zero)
               (fun _ -> Zarith_shim.z_zero)
               p2)
             (fun p2 ->
             Zarith_shim.z_pos_case
               (fun p3 ->
               Zarith_shim.z_pos_case
                 (fun _ -> Zarith_shim.z_zero)
                 (fun p4 ->
                 Zarith_shim.z_pos_case
                   (fun p5 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> Zarith_shim.z_zero)
                     (fun _ -> Zarith_shim.z_zero)
                     (fun _ ->
                     match l with
                     | [] -> Zarith_shim.z_zero
                     | z1 :: l0 ->
                       (Zarith_shim.z_case
                          (fun _ -> Zarith_shim.z_zero)
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun _ -> Zarith_shim.z_zero)
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun p12 ->
                                      Zarith_shim.z_pos_case
                                        (fun _ -> Zarith_shim.z_zero)
                                        (fun _ -> Zarith_shim.z_zero)
                                        (fun _ ->
                                        match l0 with
                                        | [] -> Zarith_shim.z_zero
                                        | z2 :: _ ->
                                          (Zarith_shim.z_case
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun p19 ->
                                                         Zarith_shim.z_pos_case
                                                           (fun _ ->
                                                           Zarith_shim.z_zero)
                                                           (fun _ ->
                                                           Zarith_shim.z_zero)
                                                           (fun _ ->
                                                           Zarith_shim.z_one)
                                                           p19)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ -> Zarith_shim.z_zero)
                                             z2))
                                        p12)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun _ -> Zarith_shim.z_zero)
                          z1))
                     p5)
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ -> Zarith_shim.z_zero)
                   p4)
                 (fun _ -> Zarith_shim.z_zero)
                 p3)
               (fun _ -> Zarith_shim.z_zero)
               (fun _ -> Zarith_shim.z_zero)
               p2)
             (fun _ -> Zarith_shim.z_zero)
             p1)
           (fun _ -> Zarith_shim.z_zero)
           p0)
         (fun p0 ->
         Zarith_shim.z_pos_case
           (fun p1 ->
           Zarith_shim.z_pos_case
             (fun p2 ->
             Zarith_shim.z_pos_case
               (fun p3 ->
               Zarith_shim.z_pos_case
                 (fun _ -> Zarith_shim.z_zero)
                 (fun p4 ->
                 Zarith_shim.z_pos_case
                   (fun p5 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> Zarith_shim.z_zero)
                     (fun _ -> Zarith_shim.z_zero)
                     (fun _ ->
                     match l with
                     | [] -> Zarith_shim.z_zero
                     | z1 :: l0 ->
                       (Zarith_shim.z_case
                          (fun _ -> Zarith_shim.z_zero)
                          (fun p6 ->
                          Zarith_shim.z_pos_case
                            (fun p7 ->
                            Zarith_shim.z_pos_case
                              (fun _ -> Zarith_shim.z_zero)
                              (fun p8 ->
                              Zarith_shim.z_pos_case
                                (fun _ -> Zarith_shim.z_zero)
                                (fun p9 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> Zarith_shim.z_zero)
                                  (fun p10 ->
                                  Zarith_shim.z_pos_case
                                    (fun _ -> Zarith_shim.z_zero)
                                    (fun p11 ->
                                    Zarith_shim.z_pos_case
                                      (fun p12 ->
                                      Zarith_shim.z_pos_case
                                        (fun _ -> Zarith_shim.z_zero)
                                        (fun _ -> Zarith_shim.z_zero)
                                        (fun _ ->
                                        match l0 with
                                        | [] -> Zarith_shim.z_zero
                                        | z2 :: _ ->
                                          (Zarith_shim.z_case
                                             (fun _ ->
                                             Zarith_shim.z_zero)
                                             (fun p13 ->
                                             Zarith_shim.z_pos_case
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               (fun p14 ->
                                               Zarith_shim.z_pos_case
                                                 (fun p15 ->
                                                 Zarith_shim.z_pos_case
                                                   (fun p16 ->
                                                   Zarith_shim.z_pos_case
                                                     (fun p17 ->
                                                     Zarith_shim.z_pos_case
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       (fun p18 ->
                                                       Zarith_shim.z_pos_case
                                                         (fun p19 ->
                                                         Zarith_shim.z_pos_case
                                                           (fun _ ->
                                                           Zarith_shim.z_zero)
                                                           (fun _ ->
                                                           Zarith_shim.z_zero)
                                                           (fun _ ->
                                                           (Zarith_shim.z_2p
                                                           Zarith_shim.z_one))
                                                           p19)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         (fun _ ->
                                                         Zarith_shim.z_zero)
                                                         p18)
                                                       (fun _ ->
                                                       Zarith_shim.z_zero)
                                                       p17)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     (fun _ ->
                                                     Zarith_shim.z_zero)
                                                     p16)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   (fun _ ->
                                                   Zarith_shim.z_zero)
                                                   p15)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 (fun _ ->
                                                 Zarith_shim.z_zero)
                                                 p14)
                                               (fun _ ->
                                               Zarith_shim.z_zero)
                                               p13)
                                             (fun _ -> Zarith_shim.z_zero)
                                             z2))
                                        p12)
                                      (fun _ -> Zarith_shim.z_zero)
                                      (fun _ -> Zarith_shim.z_zero)
                                      p11)
                                    (fun _ -> Zarith_shim.z_zero)
                                    p10)
                                  (fun _ -> Zarith_shim.z_zero)
                                  p9)
                                (fun _ -> Zarith_shim.z_zero)
                                p8)
                              (fun _ -> Zarith_shim.z_zero)
                              p7)
                            (fun _ -> Zarith_shim.z_zero)
                            (fun _ -> Zarith_shim.z_zero)
                            p6)
                          (fun _ -> Zarith_shim.z_zero)
                          z1))
                     p5)
                   (fun _ -> Zarith_shim.z_zero)
                   (fun _ -> Zarith_shim.z_zero)
                   p4)
                 (fun _ -> Zarith_shim.z_zero)
                 p3)
               (fun _ -> Zarith_shim.z_zero)
               (fun _ -> Zarith_shim.z_zero)
               p2)
             (fun _ -> Zarith_shim.z_zero)
             (fun _ -> Zarith_shim.z_zero)
             p1)
           (fun _ -> Zarith_shim.z_zero)
           (fun _ -> Zarith_shim.z_zero)
           p0)
         (fun _ -> Zarith_shim.z_zero)
         p)
       (fun _ -> Zarith_shim.z_zero)
       z0)

type num_literal =
| NLFinite of bool * Zarith_shim.z * bool * Zarith_shim.z
| NLInf of bool
| NLNaN
| NLInvalid

(** val z_pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let z_pos_pow base e =
  (fun x -> Zarith_shim.z_max Zarith_shim.z_one x) (Zarith_shim.z_pow base e)

(** val scale_q_by_base_exp : Zarith_shim.z -> bool -> Zarith_shim.z -> q **)

let scale_q_by_base_exp mant is_hex exp =
  let base =
    if is_hex
    then (Zarith_shim.z_2p Zarith_shim.z_one)
    else (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           Zarith_shim.z_one)))
  in
  if Zarith_shim.z_leb Zarith_shim.z_zero exp
  then { qnum = (Zarith_shim.z_mul mant (Zarith_shim.z_pow base exp)); qden =
         Zarith_shim.z_one }
  else { qnum = mant; qden = (z_pos_pow base (Zarith_shim.z_opp exp)) }

(** val num_literal_to_q : num_literal -> q option **)

let num_literal_to_q = function
| NLFinite (neg, mant, is_hex, exp) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else let mag = scale_q_by_base_exp mant is_hex exp in
       Some (if neg then qopp mag else mag)
| _ -> None

(** val numerors_rational_of_string_guard : num_literal -> (q * q) option **)

let numerors_rational_of_string_guard lit =
  match num_literal_to_q lit with
  | Some q0 -> Some (q0, q0)
  | None -> None

type rat_str_lit =
| RSLDec of bool * Zarith_shim.z * Zarith_shim.z
| RSLHex of bool * Zarith_shim.z * Zarith_shim.z
| RSLDecHugeExp of bool * Zarith_shim.z
| RSLDecTinyExp of bool * Zarith_shim.z
| RSLInvalid

(** val fixed_rational_of_string : rat_str_lit -> q option **)

let fixed_rational_of_string = function
| RSLDec (neg, mant, exp) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else let mag = scale_q_by_base_exp mant false exp in
       Some (if neg then qopp mag else mag)
| RSLHex (neg, mant, exp2) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else let mag = scale_q_by_base_exp mant true exp2 in
       Some (if neg then qopp mag else mag)
| RSLDecHugeExp (_, mant) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else if Zarith_shim.z_eqb mant Zarith_shim.z_zero
       then Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       else None
| RSLDecTinyExp (_, mant) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| RSLInvalid -> None

type numerors_const_input =
| NCNonReal
| NCRealFloat of num_literal
| NCRealStr of Zarith_shim.z list * num_literal

type numerors_const_res =
| NCRTop
| NCRExactNoErr of q
| NCRExactWithRound of q

(** val numerors_eval_constant :
    numerors_const_input -> numerors_const_res **)

let numerors_eval_constant = function
| NCNonReal -> NCRTop
| NCRealFloat lit ->
  (match numerors_rational_of_string_guard lit with
   | Some p -> let (q0, _) = p in NCRExactNoErr q0
   | None -> NCRTop)
| NCRealStr (bs, lit) ->
  if negb
       (Zarith_shim.z_eqb (numerors_classify_str_bytes bs) Zarith_shim.z_zero)
  then NCRTop
  else (match numerors_rational_of_string_guard lit with
        | Some p -> let (q0, _) = p in NCRExactWithRound q0
        | None -> NCRTop)

(** val api_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z **)

let api_base_alignof_abs =
  fixed_base_alignof_abs

(** val api_bits_convert_absolute :
    Zarith_shim.z -> abs_range list -> cval -> cval **)

let api_bits_convert_absolute =
  bits_convert_absolute_addresses

(** val api_final_empty_struct : ctype_shape -> bool **)

let api_final_empty_struct =
  final_empty_struct_exact

(** val api_pthread_mutex_trylock :
    bool -> mutex_state -> Zarith_shim.z list **)

let api_pthread_mutex_trylock =
  fixed_pthread_mutex_trylock

(** val api_pthread_join_ret : cval -> cval **)

let api_pthread_join_ret =
  fixed_pthread_join_ret

(** val api_inout_assign :
    bool -> bool -> Zarith_shim.z -> inout_state -> inout_state **)

let api_inout_assign =
  fixed_inout_assign

(** val api_inout_overwrite :
    int_set -> int_set -> inout_state -> inout_state **)

let api_inout_overwrite =
  fixed_inout_overwrite

(** val api_domain_mode_pretty : domain_mode -> pretty_res **)

let api_domain_mode_pretty =
  fixed_domain_mode_pretty

(** val api_sexp_replace :
    hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option **)

let api_sexp_replace =
  sexp_replace

(** val api_glue_fix_49 :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let api_glue_fix_49 =
  glue_fix_49

(** val api_glue_fix_55 :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_glue_fix_55 =
  glue_fix_55

(** val api_glue_fix_68 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_glue_fix_68 =
  glue_fix_68

(** val api_glue_fix_69 : bool -> bool -> bool -> bool **)

let api_glue_fix_69 =
  glue_fix_69

(** val api_glue_fix_69_v2 :
    bool -> bool -> bool -> bool -> bool * vertex_rationing_mode **)

let api_glue_fix_69_v2 =
  glue_fix_69_v2

(** val api_glue_fix_70 :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
    bool * (Zarith_shim.z * Zarith_shim.z) list **)

let api_glue_fix_70 =
  glue_fix_70

(** val api_glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list **)

let api_glue_fix_71 =
  glue_fix_71

(** val api_glue_fix_72 :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let api_glue_fix_72 =
  glue_fix_72

(** val api_glue_fix_73 : bool -> bool -> bool -> bool **)

let api_glue_fix_73 =
  glue_fix_73

(** val api_glue_fix_74 : bool -> bool -> bool **)

let api_glue_fix_74 =
  glue_fix_74_incl

(** val api_glue_fix_74_join :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let api_glue_fix_74_join =
  glue_fix_74_join

(** val api_glue_fix_75 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list **)

let api_glue_fix_75 =
  glue_fix_75

(** val api_glue_fix_77 :
    Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z)
    list **)

let api_glue_fix_77 =
  glue_fix_77

(** val api_glue_fix_78 :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let api_glue_fix_78 =
  glue_fix_78

(** val api_glue_fix_79 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z **)

let api_glue_fix_79 =
  glue_fix_79

(** val api_glue_fix_83 : bool -> bool -> bool **)

let api_glue_fix_83 =
  glue_fix_83

(** val api_glue_fix_87 : bool -> bool -> bool -> bool **)

let api_glue_fix_87 =
  glue_fix_87

(** val api_glue_fix_87_v2 :
    bool -> logic_scalar_kind -> logic_scalar_kind -> bool **)

let api_glue_fix_87_v2 =
  glue_fix_87_v2

(** val api_glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z **)

let api_glue_fix_87_norm_bool =
  glue_fix_87_norm_bool

(** val api_glue_fix_87_norm_bool_v2 :
    bool_cast_input -> Zarith_shim.z list **)

let api_glue_fix_87_norm_bool_v2 =
  glue_fix_87_norm_bool_v2

(** val api_glue_fix_88 : bool -> bool -> bool **)

let api_glue_fix_88 =
  glue_fix_88

(** val api_glue_fix_90 : bool -> bool -> bool **)

let api_glue_fix_90 =
  glue_fix_90

(** val api_glue_fix_94 : bool -> bool -> bool * bool **)

let api_glue_fix_94 =
  glue_fix_94

(** val api_glue_fix_95 :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_glue_fix_95 =
  glue_fix_95

(** val api_glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_glue_fix_96 =
  glue_fix_96

(** val api_glue_fix_100 : bool -> bool -> bool -> bool -> bool **)

let api_glue_fix_100 =
  glue_fix_100

(** val api_glue_fix_101 :
    Zarith_shim.z list -> bool -> Zarith_shim.z list **)

let api_glue_fix_101 =
  glue_fix_101

(** val api_glue_fix_103 :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_glue_fix_103 =
  glue_fix_103

(** val api_glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z **)

let api_glue_fix_124 =
  glue_fix_124

(** val api_glue_fix_124_v2 :
    postcond_kf_kind -> bool -> bool -> Zarith_shim.z **)

let api_glue_fix_124_v2 =
  glue_fix_124_v2

(** val api_numerors_eval_constant :
    numerors_const_input -> numerors_const_res **)

let api_numerors_eval_constant =
  numerors_eval_constant

(** val api_rational_of_string : rat_str_lit -> q option **)

let api_rational_of_string =
  fixed_rational_of_string
