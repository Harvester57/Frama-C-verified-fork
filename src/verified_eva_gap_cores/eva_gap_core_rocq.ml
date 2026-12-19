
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

  (** val ltb : int -> int -> bool **)

  let ltb n0 m =
    leb (Stdlib.succ n0) m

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

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n0
 end

module Coq_Pos =
 struct
  (** val pred_N : Zarith_shim.z -> Zarith_shim.z **)

  let pred_N x =
    Zarith_shim.z_pos_case
      (fun p -> (Zarith_shim.z_2p p))
      (fun p -> (Zarith_shim.z_pred_double p))
      (fun _ -> Zarith_shim.z_zero)
      x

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

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let rec testbit p n0 =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_n_case
        (fun _ -> true)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun p0 ->
      Zarith_shim.z_n_case
        (fun _ -> false)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun _ -> Zarith_shim.z_n_case
                  (fun _ -> true)
                  (fun _ -> false)
                  n0)
      p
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

module Coq_N =
 struct
  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_n_case
      (fun _ -> false)
      (fun p -> Coq_Pos.testbit p n0)
      a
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

  (** val odd : Zarith_shim.z -> bool **)

  let odd z0 =
    Zarith_shim.z_case
      (fun _ -> false)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      z0

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_case
      (fun _ -> odd a)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun a0 -> Coq_Pos.testbit a0 p)
        (fun a0 -> negb (Coq_N.testbit (Coq_Pos.pred_N a0) p))
        a)
      (fun _ -> false)
      n0
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n0

(** val nth : int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n0 l default =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> default
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default
              | _ :: l' -> nth m l' default)
    n0

(** val firstn : int -> 'a1 list -> 'a1 list **)

let rec firstn n0 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n1 -> match l with
               | [] -> []
               | a :: l0 -> a :: (firstn n1 l0))
    n0

(** val skipn : int -> 'a1 list -> 'a1 list **)

let rec skipn n0 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> l)
    (fun n1 -> match l with
               | [] -> []
               | _ :: l0 -> skipn n1 l0)
    n0

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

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

(** val qeq_bool : q -> q -> bool **)

let qeq_bool x y =
  Zarith_shim.z_eqb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

(** val qle_bool : q -> q -> bool **)

let qle_bool x y =
  Zarith_shim.z_leb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

(** val qplus : q -> q -> q **)

let qplus x y =
  { qnum =
    (Zarith_shim.z_add (Zarith_shim.z_mul x.qnum y.qden)
      (Zarith_shim.z_mul y.qnum x.qden));
    qden = (Zarith_shim.z_mul x.qden y.qden) }

(** val qmult : q -> q -> q **)

let qmult x y =
  { qnum = (Zarith_shim.z_mul x.qnum y.qnum); qden =
    (Zarith_shim.z_mul x.qden y.qden) }

(** val qopp : q -> q **)

let qopp x =
  { qnum = (Zarith_shim.z_opp x.qnum); qden = x.qden }

(** val qinv : q -> q **)

let qinv x =
  Zarith_shim.z_case
    (fun _ -> { qnum = Zarith_shim.z_zero; qden =
    Zarith_shim.z_one })
    (fun p -> { qnum = x.qden; qden = p })
    (fun p -> { qnum = (Zarith_shim.z_opp x.qden); qden = p })
    x.qnum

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

type unop =
| UNeg
| UBNot
| ULNot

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

(** val is_subset_aux : int_set -> int_set -> bool **)

let rec is_subset_aux s1 s2 =
  match s1 with
  | [] -> true
  | x :: xs ->
    let rec go = function
    | [] -> false
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then false
      else if Zarith_shim.z_eqb x y then is_subset_aux xs ys else go ys
    in go s2

(** val is_subset : int_set -> int_set -> bool **)

let is_subset =
  is_subset_aux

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

(** val is_inter : int_set -> int_set -> int_set **)

let rec is_inter = function
| [] -> (fun _ -> [])
| x :: xs ->
  let rec go = function
  | [] -> []
  | y :: ys ->
    if Zarith_shim.z_ltb x y
    then is_inter xs (y :: ys)
    else if Zarith_shim.z_eqb x y then x :: (is_inter xs ys) else go ys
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

(** val bs_mem_b : base_id -> base_set -> bool **)

let bs_mem_b b = function
| BSTop -> Zarith_shim.z_ltb Zarith_shim.z_zero b
| BSFin l -> sorted_mem_b b l

(** val bs_subset_b : base_set -> base_set -> bool **)

let bs_subset_b bs1 bs2 =
  match bs1 with
  | BSTop -> (match bs2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> true
     | BSFin l2 -> sorted_subset_b l1 l2)

(** val bs_union : base_set -> base_set -> base_set **)

let bs_union bs1 bs2 =
  match bs1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (sorted_union l1 l2))

(** val bs_inter : base_set -> base_set -> base_set **)

let bs_inter bs1 bs2 =
  match bs1 with
  | BSTop -> bs2
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> bs1
     | BSFin l2 -> BSFin (sorted_inter l1 l2))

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

(** val ival_is_bottom_b : ival -> bool **)

let ival_is_bottom_b = function
| ISet s -> (match s with
             | [] -> true
             | _ :: _ -> false)
| _ -> false

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val cv_bottom : cval **)

let cv_bottom =
  CVMap []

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

(** val cv_map_is_included :
    (base_id * ival) list -> (base_id * ival) list -> bool **)

let rec cv_map_is_included m1 m2 =
  match m1 with
  | [] -> true
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> false
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then false
      else if Zarith_shim.z_eqb k1 k2
           then (&&) (iv_is_included v1 v2) (cv_map_is_included rest1 rest2)
           else aux rest2
    in aux m2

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

(** val cv_map_narrow :
    (base_id * ival) list -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_narrow m1 m2 =
  match m1 with
  | [] -> []
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> []
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then cv_map_narrow rest1 ((k2, v2) :: rest2)
      else if Zarith_shim.z_eqb k1 k2
           then let v = iv_narrow v1 v2 in
                if ival_is_bottom_b v
                then cv_map_narrow rest1 rest2
                else (k1, v) :: (cv_map_narrow rest1 rest2)
           else aux rest2
    in aux m2

(** val cv_is_included : cval -> cval -> bool **)

let cv_is_included v1 v2 =
  match v1 with
  | CVTop (bs1, _) ->
    (match v2 with
     | CVTop (bs2, _) -> bs_subset_b bs1 bs2
     | CVMap _ -> false)
  | CVMap m1 ->
    (match m1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, _) -> bs_subset_b (cv_map_bases m1) bs2
        | CVMap m2 -> cv_map_is_included m1 m2))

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

(** val cv_narrow : cval -> cval -> cval **)

let cv_narrow v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_inter bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> cv_bottom
        | _ :: _ ->
          CVMap
            (cv_map_filter (fun b ->
              (||) (Zarith_shim.z_eqb b base_null) (bs_mem_b b bs1)) m2)))
  | CVMap m1 ->
    (match m1 with
     | [] -> cv_bottom
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, _) ->
          CVMap
            (cv_map_filter (fun b ->
              (||) (Zarith_shim.z_eqb b base_null) (bs_mem_b b bs2)) m1)
        | CVMap m2 ->
          (match m2 with
           | [] -> cv_bottom
           | _ :: _ -> CVMap (cv_map_narrow m1 m2))))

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

type pmem_cell = { pc_v : cval; pc_init : bool; pc_esc : bool }

(** val pmem_cell_bot : pmem_cell **)

let pmem_cell_bot =
  { pc_v = (CVMap []); pc_init = true; pc_esc = false }

(** val pmem_cell_top : origin -> pmem_cell **)

let pmem_cell_top org =
  { pc_v = (CVTop (BSTop, org)); pc_init = false; pc_esc = true }

(** val pmem_cell_join :
    Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell **)

let pmem_cell_join sc c1 c2 =
  { pc_v = (cv_join sc c1.pc_v c2.pc_v); pc_init =
    ((&&) c1.pc_init c2.pc_init); pc_esc = ((||) c1.pc_esc c2.pc_esc) }

(** val pmem_cell_narrow : pmem_cell -> pmem_cell -> pmem_cell **)

let pmem_cell_narrow c1 c2 =
  { pc_v = (cv_narrow c1.pc_v c2.pc_v); pc_init =
    ((||) c1.pc_init c2.pc_init); pc_esc = ((&&) c1.pc_esc c2.pc_esc) }

(** val pmem_cell_is_included : pmem_cell -> pmem_cell -> bool **)

let pmem_cell_is_included c1 c2 =
  (&&)
    ((&&) (cv_is_included c1.pc_v c2.pc_v)
      ((||) (negb c2.pc_init) c1.pc_init))
    ((||) (negb c1.pc_esc) c2.pc_esc)

type pmem_binding = { pb_lo : Zarith_shim.z; pb_hi : Zarith_shim.z;
                      pb_cell : pmem_cell }

type pmem_base_map = pmem_binding list

type pmem_state =
| PMBot
| PMTop
| PMMap of (base_id * pmem_base_map) list

(** val pmem_binding_covers : Zarith_shim.z -> pmem_binding -> bool **)

let pmem_binding_covers ofs b =
  (&&) (Zarith_shim.z_leb b.pb_lo ofs) (Zarith_shim.z_leb ofs b.pb_hi)

(** val pmem_base_read_cell :
    Zarith_shim.z -> Zarith_shim.z -> pmem_base_map -> pmem_cell **)

let rec pmem_base_read_cell sc ofs = function
| [] -> pmem_cell_bot
| bd :: rest ->
  let rest_c = pmem_base_read_cell sc ofs rest in
  if pmem_binding_covers ofs bd
  then pmem_cell_join sc bd.pb_cell rest_c
  else rest_c

(** val pmem_read :
    Zarith_shim.z -> base_id -> Zarith_shim.z -> pmem_state -> pmem_cell **)

let pmem_read sc b ofs = function
| PMBot -> pmem_cell_bot
| PMTop -> pmem_cell_top Zarith_shim.z_zero
| PMMap m ->
  (match am_find b m with
   | Some bm -> pmem_base_read_cell sc ofs bm
   | None -> pmem_cell_bot)

(** val pmem_base_write :
    Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_base_map ->
    pmem_base_map **)

let pmem_base_write lo hi c bm =
  { pb_lo = lo; pb_hi = hi; pb_cell =
    c } :: (filter (fun bd ->
             (||) (Zarith_shim.z_ltb bd.pb_hi lo)
               (Zarith_shim.z_ltb hi bd.pb_lo))
             bm)

(** val pmem_write :
    base_id -> Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_state ->
    pmem_state **)

let pmem_write b lo hi c = function
| PMMap m ->
  let cur = match am_find b m with
            | Some bm -> bm
            | None -> [] in
  PMMap (am_add b (pmem_base_write lo hi c cur) m)
| x -> x

type garbled_mix = { gm_bases : base_set; gm_origin : origin }

(** val gm_join : garbled_mix -> garbled_mix -> garbled_mix **)

let gm_join g1 g2 =
  let bs =
    match g1.gm_bases with
    | BSTop -> BSTop
    | BSFin l1 ->
      (match g2.gm_bases with
       | BSTop -> BSTop
       | BSFin l2 -> BSFin (is_union l1 l2))
  in
  let org = Zarith_shim.z_min g1.gm_origin g2.gm_origin in
  { gm_bases = bs; gm_origin = org }

(** val gm_narrow : garbled_mix -> garbled_mix -> garbled_mix **)

let gm_narrow g1 g2 =
  let bs =
    match g1.gm_bases with
    | BSTop -> g2.gm_bases
    | BSFin l1 ->
      (match g2.gm_bases with
       | BSTop -> BSFin l1
       | BSFin l2 -> BSFin (is_inter l1 l2))
  in
  let org = Zarith_shim.z_max g1.gm_origin g2.gm_origin in
  { gm_bases = bs; gm_origin = org }

(** val gm_is_included : garbled_mix -> garbled_mix -> bool **)

let gm_is_included g1 g2 =
  match g1.gm_bases with
  | BSTop -> (match g2.gm_bases with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match g2.gm_bases with
     | BSTop -> true
     | BSFin l2 -> is_subset l1 l2)

(** val ival_is_aligned : Zarith_shim.z -> ival -> bool **)

let ival_is_aligned align iv =
  if Zarith_shim.z_leb align Zarith_shim.z_zero
  then false
  else if Zarith_shim.z_eqb align Zarith_shim.z_one
       then true
       else (match iv with
             | ISet s ->
               forallb (fun z0 ->
                 Zarith_shim.z_eqb (Zarith_shim.z_fmod z0 align)
                   Zarith_shim.z_zero)
                 s
             | ITop itv0 ->
               (&&)
                 (Zarith_shim.z_eqb (Zarith_shim.z_fmod itv0.rem align)
                   Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb (Zarith_shim.z_fmod itv0.modu align)
                   Zarith_shim.z_zero)
             | _ -> false)

(** val ptr_is_aligned : Zarith_shim.z -> cval -> bool **)

let ptr_is_aligned align = function
| CVTop (_, _) -> Zarith_shim.z_eqb align Zarith_shim.z_one
| CVMap m -> forallb (fun kv -> ival_is_aligned align (snd kv)) m

(** val ival_assume_aligned :
    Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let ival_assume_aligned _ align iv =
  if Zarith_shim.z_leb align Zarith_shim.z_one
  then iv
  else (match iv with
        | ISet s ->
          ISet
            (filter (fun z0 ->
              Zarith_shim.z_eqb (Zarith_shim.z_fmod z0 align)
                Zarith_shim.z_zero)
              s)
        | ITop _ ->
          let align_iv = ITop { min = None; max0 = None; rem =
            Zarith_shim.z_zero; modu = align }
          in
          iv_narrow iv align_iv
        | _ -> iv)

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

(** val bits_remove_one : Zarith_shim.z -> cval -> abs_range -> cval **)

let bits_remove_one sc acc r =
  let iv_r = cval_find_base r.ar_base acc in
  if iv_is_bottom iv_r
  then acc
  else let shifted = ival_shift_const sc r.ar_start iv_r in
       cval_add_base_ival sc base_null shifted acc

(** val bits_remove_absolute_addresses :
    Zarith_shim.z -> abs_range list -> cval -> cval **)

let bits_remove_absolute_addresses sc abs loc =
  fold_left (bits_remove_one sc) abs loc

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

type base_validity_ext =
| VEmpty
| VInvalid
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z
| VVariable of Zarith_shim.z * Zarith_shim.z

type access_kind =
| ARead of Zarith_shim.z
| AWrite of Zarith_shim.z
| AObjectPtr
| AAnyPtr

(** val is_empty_access : access_kind -> bool **)

let is_empty_access = function
| ARead sz -> Zarith_shim.z_eqb sz Zarith_shim.z_zero
| AWrite sz -> Zarith_shim.z_eqb sz Zarith_shim.z_zero
| _ -> true

(** val last_valid_offset_ext :
    bool -> Zarith_shim.z -> access_kind -> Zarith_shim.z **)

let last_valid_offset_ext ends_empty max_b = function
| ARead sz ->
  if Zarith_shim.z_eqb sz Zarith_shim.z_zero
  then if ends_empty then Zarith_shim.z_add max_b Zarith_shim.z_one else max_b
  else Zarith_shim.z_sub max_b (Zarith_shim.z_sub sz Zarith_shim.z_one)
| AWrite sz ->
  if Zarith_shim.z_eqb sz Zarith_shim.z_zero
  then if ends_empty then Zarith_shim.z_add max_b Zarith_shim.z_one else max_b
  else Zarith_shim.z_sub max_b (Zarith_shim.z_sub sz Zarith_shim.z_one)
| _ -> Zarith_shim.z_add max_b Zarith_shim.z_one

(** val valid_offset_bool :
    bool -> base_validity_ext -> access_kind -> Zarith_shim.z -> bool **)

let valid_offset_bool ends_empty val0 a ofs =
  match val0 with
  | VEmpty ->
    (&&) (is_empty_access a) (Zarith_shim.z_eqb ofs Zarith_shim.z_zero)
  | VInvalid ->
    (match a with
     | AAnyPtr -> Zarith_shim.z_eqb ofs Zarith_shim.z_zero
     | _ -> false)
  | VKnown (mn, mx) ->
    (&&) (Zarith_shim.z_leb mn ofs)
      (Zarith_shim.z_leb ofs (last_valid_offset_ext ends_empty mx a))
  | VUnknown (mn, mx) ->
    (&&) (Zarith_shim.z_leb mn ofs)
      (Zarith_shim.z_leb ofs (last_valid_offset_ext ends_empty mx a))
  | VVariable (_, max_a) ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero ofs)
      (Zarith_shim.z_leb ofs (last_valid_offset_ext ends_empty max_a a))

(** val int_set_periodic_aux :
    Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z list **)

let rec int_set_periodic_aux cur period n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n' ->
    cur :: (int_set_periodic_aux (Zarith_shim.z_add cur period) period n'))
    n0

(** val int_set_inject_periodic :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    int_set **)

let int_set_inject_periodic sc from period count =
  if (||)
       ((||) (Zarith_shim.z_leb count Zarith_shim.z_zero)
         (Zarith_shim.z_ltb sc count))
       (Zarith_shim.z_leb period Zarith_shim.z_zero)
  then []
  else int_set_periodic_aux from period (Z.to_nat count)

(** val fuse_runs_aux :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec fuse_runs_aux lo hi = function
| [] -> (lo, hi) :: []
| x :: xs ->
  if Zarith_shim.z_eqb x (Zarith_shim.z_add hi Zarith_shim.z_one)
  then fuse_runs_aux lo x xs
  else (lo, hi) :: (fuse_runs_aux x x xs)

(** val int_set_fuse_intervals :
    int_set -> (Zarith_shim.z * Zarith_shim.z) list **)

let int_set_fuse_intervals = function
| [] -> []
| x :: xs -> fuse_runs_aux x x xs

type bit_val =
| BOff
| BOn
| BBoth

type bit_op =
| BwOr
| BwAnd
| BwXor

(** val bit_op_forward : bit_op -> bit_val -> bit_val -> bit_val **)

let bit_op_forward op b1 b2 =
  match op with
  | BwOr ->
    (match b1 with
     | BOff -> b2
     | BOn -> BOn
     | BBoth -> (match b2 with
                 | BOff -> BBoth
                 | x -> x))
  | BwAnd ->
    (match b1 with
     | BOff -> BOff
     | BOn -> b2
     | BBoth -> (match b2 with
                 | BOff -> BOff
                 | _ -> BBoth))
  | BwXor ->
    (match b1 with
     | BOff -> b2
     | BOn -> (match b2 with
               | BOff -> BOn
               | BOn -> BOff
               | BBoth -> BBoth)
     | BBoth -> BBoth)

(** val bit_op_backward : bit_op -> bit_val -> bool -> bit_val **)

let bit_op_backward op other res =
  match op with
  | BwOr -> if res then (match other with
                         | BOff -> BOn
                         | _ -> BBoth) else BOff
  | BwAnd -> if res then BOn else (match other with
                                   | BOn -> BOff
                                   | _ -> BBoth)
  | BwXor ->
    if res
    then (match other with
          | BOff -> BOn
          | BOn -> BOff
          | BBoth -> BBoth)
    else other

type bit_mask = { bm_low : bit_val list; bm_sign : bit_val }

(** val bm_low_of_z_aux :
    Zarith_shim.z -> Zarith_shim.z -> int -> bit_val list **)

let rec bm_low_of_z_aux z0 idx n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n' ->
    (if Z.testbit z0 idx then BOn else BOff) :: (bm_low_of_z_aux z0
                                                  (Zarith_shim.z_add idx
                                                    Zarith_shim.z_one)
                                                  n'))
    n0

(** val bm_zip_low :
    bit_op -> bit_val -> bit_val -> bit_val list -> bit_val list -> bit_val
    list **)

let rec bm_zip_low op s1 s2 l1 l2 =
  match l1 with
  | [] -> map (bit_op_forward op s1) l2
  | b1 :: r1 ->
    (match l2 with
     | [] -> map (fun b -> bit_op_forward op b s2) (b1 :: r1)
     | b2 :: r2 -> (bit_op_forward op b1 b2) :: (bm_zip_low op s1 s2 r1 r2))

(** val bm_forward : bit_op -> bit_mask -> bit_mask -> bit_mask **)

let bm_forward op m1 m2 =
  { bm_low = (bm_zip_low op m1.bm_sign m2.bm_sign m1.bm_low m2.bm_low);
    bm_sign = (bit_op_forward op m1.bm_sign m2.bm_sign) }

(** val bm_const_prefix_aux :
    bit_val list -> Zarith_shim.z * Zarith_shim.z **)

let rec bm_const_prefix_aux = function
| [] -> (Zarith_shim.z_zero, Zarith_shim.z_one)
| b :: rest ->
  (match b with
   | BOff ->
     let (r, m) = bm_const_prefix_aux rest in
     ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r),
     (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) m))
   | BOn ->
     let (r, m) = bm_const_prefix_aux rest in
     ((Zarith_shim.z_add
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
        Zarith_shim.z_one),
     (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) m))
   | BBoth -> (Zarith_shim.z_zero, Zarith_shim.z_one))

(** val bm_to_rem_modu : bit_mask -> Zarith_shim.z * Zarith_shim.z **)

let bm_to_rem_modu bm =
  bm_const_prefix_aux bm.bm_low

(** val bm_min_unsigned : bit_val list -> Zarith_shim.z **)

let rec bm_min_unsigned = function
| [] -> Zarith_shim.z_zero
| b :: rest ->
  (match b with
   | BOn ->
     Zarith_shim.z_add
       (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
         (bm_min_unsigned rest))
       Zarith_shim.z_one
   | _ ->
     Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
       (bm_min_unsigned rest))

(** val bm_max_unsigned : bit_val list -> Zarith_shim.z **)

let rec bm_max_unsigned = function
| [] -> Zarith_shim.z_zero
| b :: rest ->
  (match b with
   | BOff ->
     Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
       (bm_max_unsigned rest)
   | _ ->
     Zarith_shim.z_add
       (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
         (bm_max_unsigned rest))
       Zarith_shim.z_one)

(** val buggy_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z **)

let buggy_base_alignof_abs start_bits =
  if Zarith_shim.z_leb start_bits Zarith_shim.z_zero
  then Zarith_shim.z_one
  else start_bits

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

(** val buggy_final_empty_struct_last : ctype_fields -> bool **)

let rec buggy_final_empty_struct_last = function
| CTFNil -> true
| CTFCons (f, rest) ->
  (match rest with
   | CTFNil -> Zarith_shim.z_eqb (ctype_shape_bits f) Zarith_shim.z_zero
   | CTFCons (_, _) -> buggy_final_empty_struct_last rest)

(** val buggy_final_empty_struct : ctype_shape -> bool **)

let rec buggy_final_empty_struct = function
| TScalar _ -> false
| TArrayShape (elem, _) -> buggy_final_empty_struct elem
| TStructShape fs -> buggy_final_empty_struct_last fs
| TUnionShape fs -> buggy_final_empty_struct_last fs

(** val buggy_convert_abs_targets :
    abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list **)

let buggy_convert_abs_targets abs addr =
  flat_map (fun r ->
    let ofs = Zarith_shim.z_sub addr r.ar_start in
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero ofs)
         (Zarith_shim.z_leb ofs r.ar_size)
    then (r.ar_base, ofs) :: []
    else []) abs

(** val buggy_int_set_complement_under :
    Zarith_shim.z -> Zarith_shim.z -> int_set ->
    (Zarith_shim.z * Zarith_shim.z) option **)

let buggy_int_set_complement_under mn mx = function
| [] -> if Zarith_shim.z_leb mn mx then Some (mn, mx) else None
| x :: _ ->
  if Zarith_shim.z_ltb mn x
  then Some (mn, (Zarith_shim.z_sub x Zarith_shim.z_one))
  else if Zarith_shim.z_ltb x mx
       then Some ((Zarith_shim.z_add x Zarith_shim.z_one), mx)
       else None

(** val fixed_int_set_complement_under :
    Zarith_shim.z -> Zarith_shim.z -> int_set ->
    (Zarith_shim.z * Zarith_shim.z) option **)

let fixed_int_set_complement_under mn mx s =
  if Zarith_shim.z_ltb mx mn
  then None
  else let clamped =
         filter (fun x ->
           (&&) (Zarith_shim.z_leb mn x) (Zarith_shim.z_leb x mx)) s
       in
       (match clamped with
        | [] -> Some (mn, mx)
        | x :: _ ->
          if Zarith_shim.z_ltb mn x
          then Some (mn, (Zarith_shim.z_sub x Zarith_shim.z_one))
          else None)

(** val buggy_int_set_scale : Zarith_shim.z -> int_set -> int_set **)

let buggy_int_set_scale f s =
  if Zarith_shim.z_leb Zarith_shim.z_zero f
  then map (fun x -> Zarith_shim.z_mul f x) s
  else rev (map (fun x -> Zarith_shim.z_mul f x) s)

(** val fixed_int_set_scale : Zarith_shim.z -> int_set -> int_set **)

let fixed_int_set_scale f s = match s with
| [] -> []
| _ :: _ ->
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then Zarith_shim.z_zero :: []
  else if Zarith_shim.z_ltb Zarith_shim.z_zero f
       then map (fun x -> Zarith_shim.z_mul f x) s
       else rev (map (fun x -> Zarith_shim.z_mul f x) s)

(** val bit_join : bit_val -> bit_val -> bit_val **)

let bit_join b1 b2 =
  match b1 with
  | BOff -> (match b2 with
             | BOff -> BOff
             | _ -> BBoth)
  | BOn -> (match b2 with
            | BOff -> BBoth
            | x -> x)
  | BBoth -> BBoth

(** val bit_narrow : bit_val -> bit_val -> bit_val option **)

let bit_narrow b1 b2 =
  match b1 with
  | BOff -> (match b2 with
             | BOff -> Some BOff
             | BOn -> None
             | BBoth -> Some b1)
  | BOn -> (match b2 with
            | BOff -> None
            | BOn -> Some BOn
            | BBoth -> Some b1)
  | BBoth -> Some b2

(** val bit_is_included : bit_val -> bit_val -> bool **)

let bit_is_included b1 b2 =
  match b1 with
  | BOff -> (match b2 with
             | BOn -> false
             | _ -> true)
  | BOn -> (match b2 with
            | BOff -> false
            | _ -> true)
  | BBoth -> (match b2 with
              | BBoth -> true
              | _ -> false)

(** val bit_not : bit_val -> bit_val **)

let bit_not = function
| BOff -> BOn
| BOn -> BOff
| BBoth -> BBoth

type offsm_val =
| OVTop
| OVBits of Zarith_shim.z * bit_val list

(** val list_bit_join : bit_val list -> bit_val list -> bit_val list **)

let rec list_bit_join l1 l2 =
  match l1 with
  | [] -> []
  | b1 :: r1 ->
    (match l2 with
     | [] -> []
     | b2 :: r2 -> (bit_join b1 b2) :: (list_bit_join r1 r2))

(** val list_bit_narrow :
    bit_val list -> bit_val list -> bit_val list option **)

let rec list_bit_narrow l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> Some []
           | _ :: _ -> None)
  | b1 :: r1 ->
    (match l2 with
     | [] -> None
     | b2 :: r2 ->
       (match bit_narrow b1 b2 with
        | Some b ->
          (match list_bit_narrow r1 r2 with
           | Some r -> Some (b :: r)
           | None -> None)
        | None -> None))

(** val list_bit_is_included : bit_val list -> bit_val list -> bool **)

let rec list_bit_is_included l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | b1 :: r1 ->
    (match l2 with
     | [] -> false
     | b2 :: r2 -> (&&) (bit_is_included b1 b2) (list_bit_is_included r1 r2))

(** val ov_join : offsm_val -> offsm_val -> offsm_val **)

let ov_join o1 o2 =
  match o1 with
  | OVTop -> OVTop
  | OVBits (s1, b1) ->
    (match o2 with
     | OVTop -> OVTop
     | OVBits (s2, b2) ->
       if Zarith_shim.z_eqb s1 s2
       then OVBits (s1, (list_bit_join b1 b2))
       else OVTop)

(** val ov_narrow : offsm_val -> offsm_val -> offsm_val option **)

let ov_narrow o1 o2 =
  match o1 with
  | OVTop -> Some o2
  | OVBits (s1, b1) ->
    (match o2 with
     | OVTop -> Some o1
     | OVBits (s2, b2) ->
       if Zarith_shim.z_eqb s1 s2
       then (match list_bit_narrow b1 b2 with
             | Some bs -> Some (OVBits (s1, bs))
             | None -> None)
       else Some o1)

(** val ov_is_included : offsm_val -> offsm_val -> bool **)

let ov_is_included o1 o2 =
  match o1 with
  | OVTop -> (match o2 with
              | OVTop -> true
              | OVBits (_, _) -> false)
  | OVBits (s1, b1) ->
    (match o2 with
     | OVTop -> true
     | OVBits (s2, b2) ->
       (&&) (Zarith_shim.z_eqb s1 s2) (list_bit_is_included b1 b2))

(** val ov_inject_int : Zarith_shim.z -> Zarith_shim.z -> offsm_val **)

let ov_inject_int sz z0 =
  if Zarith_shim.z_leb sz Zarith_shim.z_zero
  then OVTop
  else OVBits (sz, (bm_low_of_z_aux z0 Zarith_shim.z_zero (Z.to_nat sz)))

(** val ov_forward_unop : unop -> offsm_val -> offsm_val **)

let ov_forward_unop op o =
  match op with
  | UBNot ->
    (match o with
     | OVTop -> OVTop
     | OVBits (sz, bs) -> OVBits (sz, (map bit_not bs)))
  | _ -> OVTop

(** val list_bit_binop :
    bit_op -> bit_val list -> bit_val list -> bit_val list **)

let rec list_bit_binop op l1 l2 =
  match l1 with
  | [] -> []
  | b1 :: r1 ->
    (match l2 with
     | [] -> []
     | b2 :: r2 -> (bit_op_forward op b1 b2) :: (list_bit_binop op r1 r2))

(** val ov_forward_binop : binop -> offsm_val -> offsm_val -> offsm_val **)

let ov_forward_binop op o1 o2 =
  match op with
  | BBAnd ->
    (match o1 with
     | OVTop -> OVTop
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> OVTop
        | OVBits (s2, b2) ->
          if Zarith_shim.z_eqb s1 s2
          then OVBits (s1, (list_bit_binop BwAnd b1 b2))
          else OVTop))
  | BBOr ->
    (match o1 with
     | OVTop -> OVTop
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> OVTop
        | OVBits (s2, b2) ->
          if Zarith_shim.z_eqb s1 s2
          then OVBits (s1, (list_bit_binop BwOr b1 b2))
          else OVTop))
  | BBXor ->
    (match o1 with
     | OVTop -> OVTop
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> OVTop
        | OVBits (s2, b2) ->
          if Zarith_shim.z_eqb s1 s2
          then OVBits (s1, (list_bit_binop BwXor b1 b2))
          else OVTop))
  | _ -> OVTop

(** val ov_shift : bool -> bool -> Zarith_shim.z -> offsm_val -> offsm_val **)

let ov_shift dir_left signed n0 = function
| OVTop -> OVTop
| OVBits (sz, bs) ->
  if (||) (Zarith_shim.z_ltb n0 Zarith_shim.z_zero) (Zarith_shim.z_leb sz n0)
  then OVTop
  else let nn = Z.to_nat n0 in
       let keep = Z.to_nat (Zarith_shim.z_sub sz n0) in
       if dir_left
       then OVBits (sz, (app (repeat BOff nn) (firstn keep bs)))
       else let fill =
              if signed
              then nth (Z.to_nat (Zarith_shim.z_sub sz Zarith_shim.z_one)) bs
                     BBoth
              else BOff
            in
            OVBits (sz, (app (skipn nn bs) (repeat fill nn)))

(** val ov_forward_cast :
    Zarith_shim.z -> Zarith_shim.z -> bool -> offsm_val -> offsm_val **)

let ov_forward_cast old_size new_size signed = function
| OVTop -> OVTop
| OVBits (sz, bs) ->
  if (||) (negb (Zarith_shim.z_eqb sz old_size))
       (Zarith_shim.z_leb new_size Zarith_shim.z_zero)
  then OVTop
  else if Zarith_shim.z_eqb new_size old_size
       then OVBits (sz, bs)
       else if Zarith_shim.z_ltb new_size old_size
            then OVBits (new_size, (firstn (Z.to_nat new_size) bs))
            else let ext = Z.to_nat (Zarith_shim.z_sub new_size old_size) in
                 let fill =
                   if signed
                   then nth
                          (Z.to_nat
                            (Zarith_shim.z_sub old_size Zarith_shim.z_one))
                          bs BBoth
                   else BOff
                 in
                 OVBits (new_size, (app bs (repeat fill ext)))

(** val list_bit_backward :
    bit_op -> bit_val list -> bit_val list -> bit_val list -> (bit_val
    list * bit_val list) option **)

let rec list_bit_backward op l1 l2 lres =
  match l1 with
  | [] ->
    (match l2 with
     | [] -> (match lres with
              | [] -> Some ([], [])
              | _ :: _ -> None)
     | _ :: _ -> None)
  | b1 :: r1 ->
    (match l2 with
     | [] -> None
     | b2 :: r2 ->
       (match lres with
        | [] -> None
        | br :: rr ->
          let b1' =
            match br with
            | BOff -> bit_narrow b1 (bit_op_backward op b2 false)
            | BOn -> bit_narrow b1 (bit_op_backward op b2 true)
            | BBoth -> Some b1
          in
          let b2' =
            match br with
            | BOff -> bit_narrow b2 (bit_op_backward op b1 false)
            | BOn -> bit_narrow b2 (bit_op_backward op b1 true)
            | BBoth -> Some b2
          in
          (match b1' with
           | Some x1 ->
             (match b2' with
              | Some x2 ->
                (match list_bit_backward op r1 r2 rr with
                 | Some p ->
                   let (tl1, tl2) = p in Some ((x1 :: tl1), (x2 :: tl2))
                 | None -> None)
              | None -> None)
           | None -> None)))

(** val ov_backward_binop :
    binop -> offsm_val -> offsm_val -> offsm_val -> (offsm_val * offsm_val)
    option **)

let ov_backward_binop op o1 o2 res =
  match op with
  | BBAnd ->
    (match o1 with
     | OVTop -> Some (o1, o2)
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> Some (o1, o2)
        | OVBits (s2, b2) ->
          (match res with
           | OVTop -> Some (o1, o2)
           | OVBits (sr, br) ->
             if (&&) (Zarith_shim.z_eqb s1 s2) (Zarith_shim.z_eqb s1 sr)
             then (match list_bit_backward BwAnd b1 b2 br with
                   | Some p ->
                     let (b1', b2') = p in
                     Some ((OVBits (s1, b1')), (OVBits (s2, b2')))
                   | None -> None)
             else Some (o1, o2))))
  | BBOr ->
    (match o1 with
     | OVTop -> Some (o1, o2)
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> Some (o1, o2)
        | OVBits (s2, b2) ->
          (match res with
           | OVTop -> Some (o1, o2)
           | OVBits (sr, br) ->
             if (&&) (Zarith_shim.z_eqb s1 s2) (Zarith_shim.z_eqb s1 sr)
             then (match list_bit_backward BwOr b1 b2 br with
                   | Some p ->
                     let (b1', b2') = p in
                     Some ((OVBits (s1, b1')), (OVBits (s2, b2')))
                   | None -> None)
             else Some (o1, o2))))
  | BBXor ->
    (match o1 with
     | OVTop -> Some (o1, o2)
     | OVBits (s1, b1) ->
       (match o2 with
        | OVTop -> Some (o1, o2)
        | OVBits (s2, b2) ->
          (match res with
           | OVTop -> Some (o1, o2)
           | OVBits (sr, br) ->
             if (&&) (Zarith_shim.z_eqb s1 s2) (Zarith_shim.z_eqb s1 sr)
             then (match list_bit_backward BwXor b1 b2 br with
                   | Some p ->
                     let (b1', b2') = p in
                     Some ((OVBits (s1, b1')), (OVBits (s2, b2')))
                   | None -> None)
             else Some (o1, o2))))
  | _ -> Some (o1, o2)

type cval_offsm_prod = { cop_cv : cval; cop_ov : offsm_val }

(** val ov_of_int_set : Zarith_shim.z -> Zarith_shim.z list -> offsm_val **)

let rec ov_of_int_set sz = function
| [] -> OVTop
| z0 :: rest ->
  (match rest with
   | [] -> ov_inject_int sz z0
   | _ :: _ -> ov_join (ov_inject_int sz z0) (ov_of_int_set sz rest))

(** val ov_of_cval : Zarith_shim.z -> cval -> offsm_val **)

let ov_of_cval sz = function
| CVTop (_, _) -> OVTop
| CVMap m ->
  (match map_lookup base_null m with
   | Some i -> (match i with
                | ISet s -> ov_of_int_set sz s
                | _ -> OVTop)
   | None -> OVTop)

(** val cval_of_ov_u : offsm_val -> cval **)

let cval_of_ov_u = function
| OVTop -> CVMap ((base_null, iv_top) :: [])
| OVBits (_, bs) ->
  let lo = bm_min_unsigned bs in
  let hi = bm_max_unsigned bs in
  let iv = ITop { min = (Some lo); max0 = (Some hi); rem = Zarith_shim.z_zero;
    modu = Zarith_shim.z_one }
  in
  CVMap ((base_null, iv) :: [])

(** val co_strengthen_offsm :
    Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option **)

let co_strengthen_offsm sz p =
  match ov_narrow p.cop_ov (ov_of_cval sz p.cop_cv) with
  | Some ov' -> Some { cop_cv = p.cop_cv; cop_ov = ov' }
  | None -> None

(** val co_strengthen_cval : cval_offsm_prod -> cval_offsm_prod **)

let co_strengthen_cval p =
  { cop_cv = (cv_narrow p.cop_cv (cval_of_ov_u p.cop_ov)); cop_ov = p.cop_ov }

(** val co_mutual_reduce :
    Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option **)

let co_mutual_reduce sz p =
  match co_strengthen_offsm sz p with
  | Some p1 -> Some (co_strengthen_cval p1)
  | None -> None

type thread_id = Zarith_shim.z

type mutex_id = Zarith_shim.z

type abs_mqueue = { amq_cap : Zarith_shim.z option; amq_payload : pmem_cell;
                    amq_min_len : Zarith_shim.z;
                    amq_max_len : Zarith_shim.z option }

(** val amq_send : Zarith_shim.z -> pmem_cell -> abs_mqueue -> abs_mqueue **)

let amq_send sc v aq =
  let payload' = pmem_cell_join sc aq.amq_payload v in
  let mn' =
    match aq.amq_cap with
    | Some cap ->
      Zarith_shim.z_min cap
        (Zarith_shim.z_add aq.amq_min_len Zarith_shim.z_one)
    | None -> Zarith_shim.z_add aq.amq_min_len Zarith_shim.z_one
  in
  let mx' =
    match aq.amq_max_len with
    | Some mx ->
      (match aq.amq_cap with
       | Some cap ->
         Some (Zarith_shim.z_min cap (Zarith_shim.z_add mx Zarith_shim.z_one))
       | None -> Some (Zarith_shim.z_add mx Zarith_shim.z_one))
    | None -> aq.amq_cap
  in
  { amq_cap = aq.amq_cap; amq_payload = payload'; amq_min_len = mn';
  amq_max_len = mx' }

(** val amq_recv : abs_mqueue -> pmem_cell * abs_mqueue **)

let amq_recv aq =
  let mn' =
    Zarith_shim.z_max Zarith_shim.z_zero
      (Zarith_shim.z_sub aq.amq_min_len Zarith_shim.z_one)
  in
  let mx' =
    match aq.amq_max_len with
    | Some mx ->
      Some
        (Zarith_shim.z_max Zarith_shim.z_zero
          (Zarith_shim.z_sub mx Zarith_shim.z_one))
    | None -> None
  in
  (aq.amq_payload, { amq_cap = aq.amq_cap; amq_payload = aq.amq_payload;
  amq_min_len = mn'; amq_max_len = mx' })

type irq_state = { irq_lock_level : Zarith_shim.z; irq_mutex_held : bool;
                   irq_cur_prio : Zarith_shim.z }

(** val irq_lock : irq_state -> irq_state **)

let irq_lock st =
  if Zarith_shim.z_eqb st.irq_lock_level Zarith_shim.z_zero
  then { irq_lock_level = Zarith_shim.z_one; irq_mutex_held = true;
         irq_cur_prio = st.irq_cur_prio }
  else { irq_lock_level =
         (Zarith_shim.z_add st.irq_lock_level Zarith_shim.z_one);
         irq_mutex_held = st.irq_mutex_held; irq_cur_prio = st.irq_cur_prio }

(** val irq_unlock : irq_state -> irq_state **)

let irq_unlock st =
  if Zarith_shim.z_leb st.irq_lock_level Zarith_shim.z_zero
  then st
  else if Zarith_shim.z_eqb st.irq_lock_level Zarith_shim.z_one
       then { irq_lock_level = Zarith_shim.z_zero; irq_mutex_held = false;
              irq_cur_prio = st.irq_cur_prio }
       else { irq_lock_level =
              (Zarith_shim.z_sub st.irq_lock_level Zarith_shim.z_one);
              irq_mutex_held = st.irq_mutex_held; irq_cur_prio =
              st.irq_cur_prio }

(** val irq_can_preempt : irq_state -> Zarith_shim.z -> bool **)

let irq_can_preempt st handler_prio =
  (&&) (negb st.irq_mutex_held)
    (Zarith_shim.z_ltb st.irq_cur_prio handler_prio)

type mutex_state = { ms_owner : thread_id option; ms_valid : bool }

(** val pthread_mutex_lock_op :
    thread_id -> mutex_state -> Zarith_shim.z * mutex_state **)

let pthread_mutex_lock_op tid m =
  if negb m.ms_valid
  then ((Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))), m)
  else (match m.ms_owner with
        | Some _ ->
          ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))), m)
        | None ->
          (Zarith_shim.z_zero, { ms_owner = (Some tid); ms_valid = true }))

(** val pthread_mutex_unlock_op :
    thread_id -> mutex_state -> Zarith_shim.z * mutex_state **)

let pthread_mutex_unlock_op tid m =
  if negb m.ms_valid
  then ((Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))), m)
  else (match m.ms_owner with
        | Some owner ->
          if Zarith_shim.z_eqb owner tid
          then (Zarith_shim.z_zero, { ms_owner = None; ms_valid = true })
          else (Zarith_shim.z_one, m)
        | None -> (Zarith_shim.z_one, m))

type interf_chunk = { ic_thread : thread_id; ic_locks : mutex_id list;
                      ic_base : base_id; ic_lo : Zarith_shim.z;
                      ic_hi : Zarith_shim.z; ic_cell : pmem_cell }

(** val locks_disjoint : mutex_id list -> mutex_id list -> bool **)

let locks_disjoint l1 l2 =
  forallb (fun m -> negb (existsb (Zarith_shim.z_eqb m) l2)) l1

(** val chunk_overlaps : base_id -> Zarith_shim.z -> interf_chunk -> bool **)

let chunk_overlaps b ofs ic =
  (&&)
    ((&&) (Zarith_shim.z_eqb ic.ic_base b) (Zarith_shim.z_leb ic.ic_lo ofs))
    (Zarith_shim.z_leb ofs ic.ic_hi)

(** val chunk_may_interfere :
    thread_id -> mutex_id list -> base_id -> Zarith_shim.z -> interf_chunk ->
    bool **)

let chunk_may_interfere reader reader_locks b ofs ic =
  (&&)
    ((&&) (negb (Zarith_shim.z_eqb ic.ic_thread reader))
      (locks_disjoint reader_locks ic.ic_locks))
    (chunk_overlaps b ofs ic)

(** val apply_interferences_multi :
    Zarith_shim.z -> thread_id -> mutex_id list -> base_id -> Zarith_shim.z ->
    interf_chunk list -> pmem_cell -> pmem_cell **)

let rec apply_interferences_multi sc reader reader_locks b ofs chunks local_cell =
  match chunks with
  | [] -> local_cell
  | ic :: rest ->
    let acc =
      apply_interferences_multi sc reader reader_locks b ofs rest local_cell
    in
    if chunk_may_interfere reader reader_locks b ofs ic
    then pmem_cell_join sc ic.ic_cell acc
    else acc

type mt_fp_state = { fp_shared_bases : int_set; fp_threads : int_set;
                     fp_msg_queues : int_set }

(** val mt_fp_leb : mt_fp_state -> mt_fp_state -> bool **)

let mt_fp_leb s1 s2 =
  (&&)
    ((&&) (is_subset s1.fp_shared_bases s2.fp_shared_bases)
      (is_subset s1.fp_threads s2.fp_threads))
    (is_subset s1.fp_msg_queues s2.fp_msg_queues)

(** val mt_fp_join : mt_fp_state -> mt_fp_state -> mt_fp_state **)

let mt_fp_join s1 s2 =
  { fp_shared_bases = (is_union s1.fp_shared_bases s2.fp_shared_bases);
    fp_threads = (is_union s1.fp_threads s2.fp_threads); fp_msg_queues =
    (is_union s1.fp_msg_queues s2.fp_msg_queues) }

(** val buggy_pthread_mutex_trylock : mutex_state -> Zarith_shim.z list **)

let buggy_pthread_mutex_trylock m =
  if negb m.ms_valid
  then (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))) :: []
  else Zarith_shim.z_zero :: []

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

(** val buggy_pthread_join_ret : cval -> cval -> cval **)

let buggy_pthread_join_ret _ non_det_int =
  non_det_int

(** val fixed_pthread_join_ret : cval -> cval **)

let fixed_pthread_join_ret ret_val =
  ret_val

type spec_assigns =
| SANothing
| SAAny
| SALocs of int_set

(** val apply_spec_cell :
    Zarith_shim.z -> base_id -> spec_assigns -> pmem_cell -> pmem_cell ->
    pmem_cell **)

let apply_spec_cell _ b assigns post_val cur =
  match assigns with
  | SANothing -> cur
  | SAAny -> pmem_cell_top Zarith_shim.z_zero
  | SALocs bs -> if is_mem b bs then post_val else cur

type call_status =
| CSComplete
| CSPartial
| CSNoResults

(** val merge_call_status : call_status -> call_status -> call_status **)

let merge_call_status s1 s2 =
  match s1 with
  | CSComplete -> (match s2 with
                   | CSComplete -> CSComplete
                   | _ -> CSPartial)
  | CSPartial -> CSPartial
  | CSNoResults -> (match s2 with
                    | CSComplete -> CSPartial
                    | x -> x)

type rec_action =
| RecUnroll of Zarith_shim.z
| RecUseSpec

(** val recursion_decide : Zarith_shim.z -> Zarith_shim.z -> rec_action **)

let recursion_decide depth max_unroll =
  if Zarith_shim.z_ltb depth max_unroll
  then RecUnroll (Zarith_shim.z_add depth Zarith_shim.z_one)
  else RecUseSpec

(** val signal_async_merge :
    Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell **)

let signal_async_merge =
  pmem_cell_join

type inout_state = { io_over_out : int_set; io_over_in : int_set;
                     io_under_out : int_set; io_op_in : int_set }

(** val zset_diff : int_set -> int_set -> int_set **)

let zset_diff s1 s2 =
  filter (fun x -> negb (is_mem x s2)) s1

(** val inout_join : inout_state -> inout_state -> inout_state **)

let inout_join a b =
  { io_over_out = (is_union a.io_over_out b.io_over_out); io_over_in =
    (is_union a.io_over_in b.io_over_in); io_under_out =
    (is_inter a.io_under_out b.io_under_out); io_op_in =
    (is_union a.io_op_in b.io_op_in) }

(** val inout_seq : inout_state -> inout_state -> inout_state **)

let inout_seq a b =
  { io_over_out = (is_union a.io_over_out b.io_over_out); io_over_in =
    (is_union a.io_over_in b.io_over_in); io_under_out =
    (is_union a.io_under_out b.io_under_out); io_op_in =
    (is_union a.io_op_in (zset_diff b.io_op_in a.io_under_out)) }

type sm_map = (base_id * pmem_cell) list

(** val sm_top : sm_map **)

let sm_top =
  []

(** val sm_find : base_id -> sm_map -> pmem_cell **)

let sm_find b m =
  match am_find b m with
  | Some c -> c
  | None -> pmem_cell_top Zarith_shim.z_zero

(** val sm_remove : base_id -> sm_map -> sm_map **)

let sm_remove =
  am_remove

(** val sm_join : Zarith_shim.z -> sm_map -> sm_map -> sm_map **)

let sm_join sc m1 m2 =
  am_merge (fun _ c1 c2 -> Some (pmem_cell_join sc c1 c2)) (fun _ _ -> None)
    (fun _ _ -> None) m1 m2

(** val sm_narrow : sm_map -> sm_map -> sm_map **)

let sm_narrow m1 m2 =
  am_merge (fun _ c1 c2 -> Some (pmem_cell_narrow c1 c2)) (fun _ c1 -> Some
    c1) (fun _ c2 -> Some c2) m1 m2

(** val sm_is_included : sm_map -> sm_map -> bool **)

let sm_is_included m1 m2 =
  forallb (fun kv ->
    match am_find (fst kv) m1 with
    | Some c1 -> pmem_cell_is_included c1 (snd kv)
    | None -> false) m2

type sexp =
| SEConst of Zarith_shim.z
| SELval of Zarith_shim.z
| SEAddr of Zarith_shim.z
| SEBin of binop * sexp * sexp

type hce_key =
| HCELval of Zarith_shim.z
| HCEExp of sexp

(** val hce_of_exp : sexp -> hce_key **)

let hce_of_exp e = match e with
| SELval lv -> HCELval lv
| _ -> HCEExp e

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

(** val split_ival_states : Zarith_shim.z -> ival -> ival list **)

let split_ival_states max_card iv = match iv with
| ISet s ->
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero (Z.of_nat (length s)))
       (Zarith_shim.z_leb (Z.of_nat (length s)) max_card)
  then map (fun z0 -> ISet (z0 :: [])) s
  else iv :: []
| _ -> iv :: []

type watch_spec =
| WPValue of cval
| WPCardinal of Zarith_shim.z

(** val cv_intersects_bool : cval -> cval -> bool **)

let cv_intersects_bool v1 v2 =
  match cv_narrow v1 v2 with
  | CVTop (_, _) -> true
  | CVMap m -> (match m with
                | [] -> false
                | _ :: _ -> true)

(** val watch_triggers : watch_spec -> cval -> bool **)

let watch_triggers w cur =
  match w with
  | WPValue target -> cv_intersects_bool cur target
  | WPCardinal max_n ->
    (match cur with
     | CVTop (_, _) -> true
     | CVMap m ->
       existsb (fun kv ->
         match snd kv with
         | ISet s -> Zarith_shim.z_ltb max_n (Z.of_nat (length s))
         | _ -> true) m)

(** val base_set_remove_escaping : int_set -> base_set -> base_set **)

let base_set_remove_escaping escaping = function
| BSTop -> BSTop
| BSFin l -> BSFin (zset_diff l escaping)

(** val cval_contains_escaping : int_set -> cval -> bool **)

let cval_contains_escaping escaping = function
| CVTop (bs, _) ->
  (match bs with
   | BSTop -> (match escaping with
               | [] -> false
               | _ :: _ -> true)
   | BSFin l -> existsb (fun b -> is_mem b escaping) l)
| CVMap m -> existsb (fun kv -> is_mem (fst kv) escaping) m

(** val cval_strip_escaping : int_set -> cval -> cval **)

let cval_strip_escaping escaping = function
| CVTop (bs, org) -> CVTop ((base_set_remove_escaping escaping bs), org)
| CVMap m -> CVMap (filter (fun kv -> negb (is_mem (fst kv) escaping)) m)

(** val cell_make_escaping : int_set -> pmem_cell -> pmem_cell **)

let cell_make_escaping escaping c =
  let has_esc = cval_contains_escaping escaping c.pc_v in
  { pc_v = (cval_strip_escaping escaping c.pc_v); pc_init = c.pc_init;
  pc_esc = ((||) c.pc_esc has_esc) }

type rec_req_status =
| ReqValid
| ReqUnknown
| ReqInvalid

(** val buggy_recursion_check_spec :
    bool -> rec_req_status -> rec_req_status **)

let buggy_recursion_check_spec has_assigns prev =
  if has_assigns then ReqUnknown else prev

(** val fixed_recursion_check_spec :
    bool -> rec_req_status -> rec_req_status **)

let fixed_recursion_check_spec _ _ =
  ReqUnknown

(** val buggy_inout_assign :
    bool -> bool -> Zarith_shim.z -> inout_state -> inout_state **)

let buggy_inout_assign exact _ loc st =
  let over_out' = is_insert loc st.io_over_out in
  let under_out' =
    if exact then is_insert loc st.io_under_out else st.io_under_out
  in
  { io_over_out = over_out'; io_over_in = st.io_over_in; io_under_out =
  under_out'; io_op_in = st.io_op_in }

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

(** val buggy_inout_overwrite :
    int_set -> int_set -> inout_state -> inout_state **)

let buggy_inout_overwrite out_locs _ st =
  { io_over_out = (is_union st.io_over_out out_locs); io_over_in =
    st.io_over_in; io_under_out = st.io_under_out; io_op_in = st.io_op_in }

(** val fixed_inout_overwrite :
    int_set -> int_set -> inout_state -> inout_state **)

let fixed_inout_overwrite out_locs in_locs st =
  { io_over_out = (is_union st.io_over_out out_locs); io_over_in =
    (is_union st.io_over_in in_locs); io_under_out = st.io_under_out;
    io_op_in = (is_union st.io_op_in (zset_diff in_locs st.io_under_out)) }

type sm_remove_target =
| SMRTop
| SMRBases of base_id list

type sm_remove_res =
| SMROk of sm_map
| SMRErrorTop

(** val sm_remove_list : base_id list -> sm_map -> sm_map **)

let rec sm_remove_list bs m =
  match bs with
  | [] -> m
  | b :: rest -> sm_remove_list rest (sm_remove b m)

(** val buggy_sm_remove : sm_remove_target -> sm_map -> sm_remove_res **)

let buggy_sm_remove tgt m =
  match tgt with
  | SMRTop -> SMRErrorTop
  | SMRBases bs -> SMROk (sm_remove_list bs m)

(** val fixed_sm_remove : sm_remove_target -> sm_map -> sm_remove_res **)

let fixed_sm_remove tgt m =
  match tgt with
  | SMRTop -> SMROk sm_top
  | SMRBases bs -> SMROk (sm_remove_list bs m)

type domain_mode =
| DMDisabled
| DMEnabled
| DMRestricted of Zarith_shim.z

type pretty_res =
| PROk of Zarith_shim.z
| PRAssertFailure

(** val buggy_domain_mode_pretty : domain_mode -> pretty_res **)

let buggy_domain_mode_pretty _ =
  PRAssertFailure

(** val fixed_domain_mode_pretty : domain_mode -> pretty_res **)

let fixed_domain_mode_pretty = function
| DMDisabled -> PROk Zarith_shim.z_zero
| DMEnabled -> PROk Zarith_shim.z_one
| DMRestricted fn_id ->
  PROk
    (Zarith_shim.z_add (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_max Zarith_shim.z_zero fn_id))

(** val ceil_div_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let ceil_div_pos n0 d =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_fdiv
         (Zarith_shim.z_sub (Zarith_shim.z_add n0 d) Zarith_shim.z_one) d

(** val auto_unroll_bound :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z option **)

let auto_unroll_bound init_lo init_hi d_lo d_hi exit_bound exit_ge max_unroll =
  if (||)
       ((||) (Zarith_shim.z_ltb max_unroll Zarith_shim.z_zero)
         (Zarith_shim.z_ltb init_hi init_lo))
       (Zarith_shim.z_ltb d_hi d_lo)
  then None
  else if exit_ge
       then if Zarith_shim.z_leb d_lo Zarith_shim.z_zero
            then None
            else let k =
                   ceil_div_pos (Zarith_shim.z_sub exit_bound init_lo) d_lo
                 in
                 if Zarith_shim.z_leb k max_unroll then Some k else None
       else if Zarith_shim.z_leb Zarith_shim.z_zero d_hi
            then None
            else let k =
                   ceil_div_pos (Zarith_shim.z_sub init_hi exit_bound)
                     (Zarith_shim.z_opp d_hi)
                 in
                 if Zarith_shim.z_leb k max_unroll then Some k else None

type unroll_bucket =
| UnrollExact of int
| UnrollTail of int

(** val assign_unroll_bucket : int -> int -> unroll_bucket **)

let assign_unroll_bucket k n0 =
  if Nat.ltb n0 k then UnrollExact n0 else UnrollTail k

type split_return_mode =
| SRNone
| SRFull
| SRValues of Zarith_shim.z list

type split_bucket =
| SBExact of Zarith_shim.z
| SBOther of Zarith_shim.z list
| SBAll

(** val z_in_list : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_in_list v = function
| [] -> false
| k :: tl -> if Zarith_shim.z_eqb v k then true else z_in_list v tl

(** val split_return_classify :
    split_return_mode -> Zarith_shim.z -> split_bucket **)

let split_return_classify mode v =
  match mode with
  | SRNone -> SBAll
  | SRFull -> SBExact v
  | SRValues ks -> if z_in_list v ks then SBExact v else SBOther ks

type z_itv = { zi_lo : Zarith_shim.z; zi_hi : Zarith_shim.z }

(** val split_return_extract_keys :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> z_itv list **)

let rec split_return_extract_keys lo hi = function
| [] -> []
| k :: tl ->
  if (&&) (Zarith_shim.z_leb lo k) (Zarith_shim.z_leb k hi)
  then { zi_lo = k; zi_hi = k } :: (split_return_extract_keys lo hi tl)
  else split_return_extract_keys lo hi tl

(** val split_return_abstract : split_return_mode -> z_itv -> z_itv list **)

let split_return_abstract mode i =
  if Zarith_shim.z_ltb i.zi_hi i.zi_lo
  then []
  else (match mode with
        | SRValues ks -> i :: (split_return_extract_keys i.zi_lo i.zi_hi ks)
        | _ -> i :: [])

type slevel_dir =
| SDNone
| SDMerge
| SDLocal of Zarith_shim.z
| SDFull of Zarith_shim.z
| SDDefault

(** val slevel_step :
    Zarith_shim.z list -> slevel_dir -> ((Zarith_shim.z
    list * Zarith_shim.z) * bool) option **)

let slevel_step st = function
| SDNone -> (match st with
             | [] -> None
             | cur :: _ -> Some ((st, cur), false))
| SDMerge -> (match st with
              | [] -> None
              | cur :: _ -> Some ((st, cur), true))
| SDLocal n0 ->
  if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
  then None
  else Some (((n0 :: st), n0), false)
| SDFull cap ->
  if Zarith_shim.z_ltb cap Zarith_shim.z_zero
  then None
  else Some (((cap :: st), cap), false)
| SDDefault ->
  (match st with
   | [] -> None
   | _ :: l ->
     (match l with
      | [] -> None
      | cur :: tl -> Some (((cur :: tl), cur), false)))

(** val z_itv_join : z_itv -> z_itv -> z_itv **)

let z_itv_join a b =
  { zi_lo = (Zarith_shim.z_min a.zi_lo b.zi_lo); zi_hi =
    (Zarith_shim.z_max a.zi_hi b.zi_hi) }

(** val partition_insert_budgeted :
    int -> z_itv list -> z_itv -> z_itv list **)

let partition_insert_budgeted cap ps a =
  if Nat.ltb (length ps) cap
  then a :: ps
  else (match ps with
        | [] -> a :: []
        | hd :: tl -> (z_itv_join hd a) :: tl)

(** val pph_apply_decision : bool -> z_itv -> z_itv -> z_itv list **)

let pph_apply_decision keep_separate a1 a2 =
  if keep_separate then a1 :: (a2 :: []) else (z_itv_join a1 a2) :: []

type basic_loc =
| BLVar of Zarith_shim.z
| BLHeap of Zarith_shim.z
| BLInputMem

(** val basic_loc_eqb : basic_loc -> basic_loc -> bool **)

let basic_loc_eqb x y =
  match x with
  | BLVar a -> (match y with
                | BLVar b -> Zarith_shim.z_eqb a b
                | _ -> false)
  | BLHeap a -> (match y with
                 | BLHeap b -> Zarith_shim.z_eqb a b
                 | _ -> false)
  | BLInputMem -> (match y with
                   | BLInputMem -> true
                   | _ -> false)

(** val bl_mem : basic_loc -> basic_loc list -> bool **)

let rec bl_mem x = function
| [] -> false
| y :: tl -> if basic_loc_eqb x y then true else bl_mem x tl

(** val bl_union : basic_loc list -> basic_loc list -> basic_loc list **)

let bl_union =
  app

(** val bl_subset : basic_loc list -> basic_loc list -> bool **)

let bl_subset l1 l2 =
  forallb (fun x -> bl_mem x l2) l1

type pt_map = (basic_loc * basic_loc list) list

(** val pt_lookup : basic_loc -> pt_map -> basic_loc list **)

let rec pt_lookup k = function
| [] -> []
| p :: tl ->
  let (k', vs) = p in if basic_loc_eqb k k' then vs else pt_lookup k tl

(** val pt_set : basic_loc -> basic_loc list -> pt_map -> pt_map **)

let rec pt_set k vs = function
| [] -> (k, vs) :: []
| p :: tl ->
  let (k', vs') = p in
  if basic_loc_eqb k k' then (k, vs) :: tl else (k', vs') :: (pt_set k vs tl)

(** val pt_join : pt_map -> pt_map -> pt_map **)

let rec pt_join m1 m2 =
  match m1 with
  | [] -> m2
  | p :: tl ->
    let (k, vs) = p in
    let rest = pt_join tl m2 in pt_set k (bl_union vs (pt_lookup k rest)) rest

(** val pt_included : pt_map -> pt_map -> bool **)

let pt_included m_sub m_sup =
  forallb (fun kv -> bl_subset (snd kv) (pt_lookup (fst kv) m_sup)) m_sub

(** val pt_widen_is_fixpoint : pt_map -> pt_map -> bool **)

let pt_widen_is_fixpoint m1 m2 =
  pt_included m2 m1

(** val pt_do_assignment :
    Zarith_shim.z option -> bool -> basic_loc list -> basic_loc -> pt_map ->
    pt_map **)

let pt_do_assignment alloc_stmt weak_update target_locs ml pt =
  let base_targets =
    match ml with
    | BLVar _ ->
      if weak_update
      then bl_union target_locs (pt_lookup ml pt)
      else target_locs
    | _ -> bl_union target_locs (pt_lookup ml pt)
  in
  let final_targets =
    match alloc_stmt with
    | Some sid -> (BLHeap sid) :: base_targets
    | None -> base_targets
  in
  pt_set ml final_targets pt

(** val pt_step_locs : pt_map -> basic_loc list -> basic_loc list **)

let rec pt_step_locs pt = function
| [] -> []
| ml :: tl -> bl_union (pt_lookup ml pt) (pt_step_locs pt tl)

(** val recursive_locs_fuel :
    int -> pt_map -> basic_loc list -> basic_loc list **)

let rec recursive_locs_fuel fuel pt locs =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> locs)
    (fun fuel' ->
    recursive_locs_fuel fuel' pt (bl_union locs (pt_step_locs pt locs)))
    fuel

type basic_access =
| BAReads of basic_loc
| BAWritesTo of basic_loc * bool

(** val basic_edge_accesses :
    basic_loc list -> bool -> basic_loc list -> basic_access list **)

let basic_edge_accesses written partial read =
  app (map (fun ml -> BAWritesTo (ml, partial)) written)
    (map (fun x -> BAReads x) read)

type eva_vertex_kind =
| EVLoopHead
| EVStmtStart
| EVInternal

(** val eva_wto_priority : eva_vertex_kind -> Zarith_shim.z **)

let eva_wto_priority = function
| EVInternal -> Zarith_shim.z_zero
| _ -> Zarith_shim.z_one

type wto_elem =
| WNode of Zarith_shim.z
| WComp of Zarith_shim.z * wto_elem list

type wto = wto_elem list

(** val wto_elem_flatten : wto_elem -> Zarith_shim.z list **)

let rec wto_elem_flatten = function
| WNode v -> v :: []
| WComp (h, body) -> h :: (flat_map wto_elem_flatten body)

(** val wto_flatten : wto -> Zarith_shim.z list **)

let wto_flatten w =
  flat_map wto_elem_flatten w

(** val wto_elem_heads : wto_elem -> Zarith_shim.z list **)

let rec wto_elem_heads = function
| WNode _ -> []
| WComp (h, body) -> h :: (flat_map wto_elem_heads body)

(** val wto_heads : wto -> Zarith_shim.z list **)

let wto_heads w =
  flat_map wto_elem_heads w

(** val wto_elem_index :
    Zarith_shim.z list -> Zarith_shim.z -> wto_elem -> Zarith_shim.z list
    option **)

let rec wto_elem_index acc target = function
| WNode v -> if Zarith_shim.z_eqb v target then Some acc else None
| WComp (h, body) ->
  let acc' = h :: acc in
  if Zarith_shim.z_eqb h target
  then Some acc'
  else let rec find_in = function
       | [] -> None
       | x :: xs ->
         (match wto_elem_index acc' target x with
          | Some idx -> Some idx
          | None -> find_in xs)
       in find_in body

(** val wto_index_of : wto -> Zarith_shim.z -> Zarith_shim.z list option **)

let rec wto_index_of w target =
  match w with
  | [] -> None
  | e :: es ->
    (match wto_elem_index [] target e with
     | Some idx -> Some idx
     | None -> wto_index_of es target)

type widen_hints = Zarith_shim.z list

(** val wh_join : widen_hints -> widen_hints -> widen_hints **)

let wh_join =
  app

(** val find_upper_hint :
    widen_hints -> Zarith_shim.z -> Zarith_shim.z option **)

let rec find_upper_hint hints new_hi =
  match hints with
  | [] -> None
  | t :: tl ->
    let rest = find_upper_hint tl new_hi in
    if Zarith_shim.z_leb new_hi t
    then (match rest with
          | Some r -> Some (Zarith_shim.z_min t r)
          | None -> Some t)
    else rest

(** val widen_upper_with_hints :
    widen_hints -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let widen_upper_with_hints hints old_hi new_hi =
  if Zarith_shim.z_leb new_hi old_hi
  then Some old_hi
  else find_upper_hint hints new_hi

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

(** val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_mem x = function
| [] -> false
| y :: tl -> if Zarith_shim.z_eqb x y then true else z_mem x tl

(** val z_disjoint_b : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let z_disjoint_b l1 l2 =
  forallb (fun x -> negb (z_mem x l2)) l1

type sl_binding = { sle_key : Zarith_shim.z; sle_lo : Zarith_shim.z;
                    sle_hi : Zarith_shim.z;
                    sle_dep_bases : Zarith_shim.z list;
                    sle_val_bases : Zarith_shim.z list }

type sl_state = sl_binding list

(** val sl_extract_with_alarms :
    sl_state -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option * bool **)

let rec sl_extract_with_alarms st key =
  match st with
  | [] -> (None, false)
  | b :: tl ->
    if Zarith_shim.z_eqb b.sle_key key
    then ((Some (b.sle_lo, b.sle_hi)), true)
    else sl_extract_with_alarms tl key

(** val sl_binding_keep : Zarith_shim.z list -> sl_binding -> bool **)

let sl_binding_keep dead_bases b =
  (&&) (z_disjoint_b b.sle_dep_bases dead_bases)
    (z_disjoint_b b.sle_val_bases dead_bases)

(** val sl_remove_bases : Zarith_shim.z list -> sl_state -> sl_state **)

let sl_remove_bases dead_bases st =
  filter (sl_binding_keep dead_bases) st

(** val sl_free_dispatch :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let sl_free_dispatch free_bases_opt st =
  match free_bases_opt with
  | Some dead -> sl_remove_bases dead st
  | None -> []

(** val sl_leave_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let sl_leave_scope =
  sl_remove_bases

type eqk_ty =
| EKTyInt of Zarith_shim.z * bool
| EKTyFloat32
| EKTyFloat64
| EKTyPtr

type eqk_unop =
| EKUNeg
| EKUBNot
| EKULNot

type eqk_binop =
| EKBPlusA
| EKBMinusA
| EKBMult
| EKBDiv
| EKBMod
| EKBBAnd
| EKBBOx
| EKBBOr
| EKBLt
| EKBLe
| EKBGt
| EKBGe
| EKBEq
| EKBNe
| EKBPlusPI
| EKBMinusPI

type eqk_offset =
| EKOffNo
| EKOffField of Zarith_shim.z * eqk_offset
| EKOffIndex of eqk_expr * Zarith_shim.z * eqk_offset
and eqk_lval =
| EKLVar of Zarith_shim.z * eqk_offset * eqk_ty
| EKLMem of eqk_expr * eqk_offset * eqk_ty
and eqk_expr =
| EKConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EKConstF32 of Zarith_shim.z
| EKConstF64 of Zarith_shim.z
| EKLval of eqk_lval
| EKAddrOf of eqk_lval
| EKStartOf of eqk_lval
| EKUnop of eqk_unop * eqk_expr * eqk_ty
| EKBinop of eqk_binop * eqk_expr * eqk_expr * eqk_ty
| EKCast of eqk_ty * eqk_expr

(** val encode_bool_z : bool -> Zarith_shim.z **)

let encode_bool_z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val encode_eqk_ty_k :
    eqk_ty -> Zarith_shim.z list -> Zarith_shim.z list **)

let encode_eqk_ty_k ty k =
  match ty with
  | EKTyInt (w, s) ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one)))) :: (w :: ((encode_bool_z s) :: k))
  | EKTyFloat32 ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) :: k
  | EKTyFloat64 ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))) :: k
  | EKTyPtr ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))) :: k

(** val encode_eqk_unop : eqk_unop -> Zarith_shim.z **)

let encode_eqk_unop = function
| EKUNeg ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| EKUBNot ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| EKULNot ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val encode_eqk_binop : eqk_binop -> Zarith_shim.z **)

let encode_eqk_binop = function
| EKBPlusA ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBMinusA ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBMult ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBDiv ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBMod ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBBAnd ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBBOx ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBBOr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBLe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBGt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBGe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBEq ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBNe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| EKBPlusPI ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| EKBMinusPI ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val encode_eqk_expr_k :
    eqk_expr -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec encode_eqk_expr_k e k =
  match e with
  | EKConstInt (v, w, s) ->
    Zarith_shim.z_zero :: (v :: (w :: ((encode_bool_z s) :: k)))
  | EKConstF32 bits -> Zarith_shim.z_one :: (bits :: k)
  | EKConstF64 bits -> (Zarith_shim.z_2p Zarith_shim.z_one) :: (bits :: k)
  | EKLval lv ->
    (Zarith_shim.z_2p1 Zarith_shim.z_one) :: (encode_eqk_lval_k lv k)
  | EKAddrOf lv ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)) :: (encode_eqk_lval_k lv k)
  | EKStartOf lv ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one)) :: (encode_eqk_lval_k lv k)
  | EKUnop (op, sub, ty) ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one)) :: ((encode_eqk_unop op) :: (encode_eqk_expr_k sub
                                                        (encode_eqk_ty_k ty k)))
  | EKBinop (op, e1, e2, ty) ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one)) :: ((encode_eqk_binop op) :: (encode_eqk_expr_k e1
                                                         (encode_eqk_expr_k e2
                                                           (encode_eqk_ty_k ty
                                                             k))))
  | EKCast (dst, sub) ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) :: (encode_eqk_ty_k dst (encode_eqk_expr_k sub k))

(** val encode_eqk_lval_k :
    eqk_lval -> Zarith_shim.z list -> Zarith_shim.z list **)

and encode_eqk_lval_k lv k =
  match lv with
  | EKLVar (base, off, ty) ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one))) :: (base :: (encode_eqk_offset_k off
                                         (encode_eqk_ty_k ty k)))
  | EKLMem (addr, off, ty) ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one))) :: (encode_eqk_expr_k addr
                                (encode_eqk_offset_k off
                                  (encode_eqk_ty_k ty k)))

(** val encode_eqk_offset_k :
    eqk_offset -> Zarith_shim.z list -> Zarith_shim.z list **)

and encode_eqk_offset_k off k =
  match off with
  | EKOffNo ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one)))) :: k
  | EKOffField (bit_off, rest) ->
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one)))) :: (bit_off :: (encode_eqk_offset_k rest k))
  | EKOffIndex (idx, elem_bits, rest) ->
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one)))) :: (elem_bits :: (encode_eqk_expr_k idx
                                               (encode_eqk_offset_k rest k)))

(** val encode_eqk_expr : eqk_expr -> Zarith_shim.z list **)

let encode_eqk_expr e =
  encode_eqk_expr_k e []

(** val encode_eqk_lval : eqk_lval -> Zarith_shim.z list **)

let encode_eqk_lval lv =
  encode_eqk_lval_k lv []

(** val encode_eqk_offset : eqk_offset -> Zarith_shim.z list **)

let encode_eqk_offset off =
  encode_eqk_offset_k off []

(** val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec zlist_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match l2 with
     | [] -> false
     | y :: ys -> (&&) (Zarith_shim.z_eqb x y) (zlist_eqb xs ys))

(** val eqk_expr_key_eqb : eqk_expr -> eqk_expr -> bool **)

let eqk_expr_key_eqb e1 e2 =
  zlist_eqb (encode_eqk_expr e1) (encode_eqk_expr e2)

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

(** val buggy_rational_of_string : rat_str_lit -> q option **)

let buggy_rational_of_string = function
| RSLDec (neg, mant, exp) ->
  if Zarith_shim.z_ltb mant Zarith_shim.z_zero
  then None
  else let mag = scale_q_by_base_exp mant false exp in
       Some (if neg then qopp mag else mag)
| RSLHex (_, _, _) ->
  Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| RSLDecTinyExp (_, _) ->
  Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| _ -> None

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

type ext_q =
| EQNegInf
| EQFin of q
| EQPosInf
| EQNaN

(** val eq_is_valid : ext_q -> bool **)

let eq_is_valid = function
| EQNaN -> false
| _ -> true

(** val eq_leb : ext_q -> ext_q -> bool **)

let eq_leb x y =
  match x with
  | EQNegInf -> (match y with
                 | EQNaN -> false
                 | _ -> true)
  | EQFin a ->
    (match y with
     | EQFin b -> qle_bool a b
     | EQPosInf -> true
     | _ -> false)
  | EQPosInf -> (match y with
                 | EQPosInf -> true
                 | _ -> false)
  | EQNaN -> false

(** val eq_ltb : ext_q -> ext_q -> bool **)

let eq_ltb x y =
  match x with
  | EQNegInf -> (match y with
                 | EQNegInf -> false
                 | EQNaN -> false
                 | _ -> true)
  | EQFin a ->
    (match y with
     | EQFin b -> negb (qle_bool b a)
     | EQPosInf -> true
     | _ -> false)
  | _ -> false

(** val eq_min : ext_q -> ext_q -> ext_q **)

let eq_min x y =
  match x with
  | EQNaN -> EQNaN
  | _ -> (match y with
          | EQNaN -> EQNaN
          | _ -> if eq_leb x y then x else y)

(** val eq_max : ext_q -> ext_q -> ext_q **)

let eq_max x y =
  match x with
  | EQNaN -> EQNaN
  | _ -> (match y with
          | EQNaN -> EQNaN
          | _ -> if eq_leb x y then y else x)

(** val eq_neg : ext_q -> ext_q **)

let eq_neg = function
| EQNegInf -> EQPosInf
| EQFin a -> EQFin (qopp a)
| EQPosInf -> EQNegInf
| EQNaN -> EQNaN

(** val eq_add : ext_q -> ext_q -> ext_q **)

let eq_add x y =
  match x with
  | EQNegInf ->
    (match y with
     | EQNegInf -> EQNegInf
     | EQFin _ -> EQNegInf
     | _ -> EQNaN)
  | EQFin a -> (match y with
                | EQFin b -> EQFin (qplus a b)
                | x0 -> x0)
  | EQPosInf ->
    (match y with
     | EQNegInf -> EQNaN
     | EQFin _ -> EQPosInf
     | x0 -> x0)
  | EQNaN -> EQNaN

(** val eq_sub : ext_q -> ext_q -> ext_q **)

let eq_sub x y =
  eq_add x (eq_neg y)

(** val q_sgn : q -> Zarith_shim.z **)

let q_sgn a =
  if qeq_bool a { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then Zarith_shim.z_zero
  else if qle_bool { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } a
       then Zarith_shim.z_one
       else Zarith_shim.z_opp Zarith_shim.z_one

(** val eq_mul : ext_q -> ext_q -> ext_q **)

let eq_mul x y =
  match x with
  | EQNegInf ->
    (match y with
     | EQNegInf -> EQPosInf
     | EQFin a ->
       if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_zero
       then EQNaN
       else if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_one
            then EQNegInf
            else EQPosInf
     | EQPosInf -> EQNegInf
     | EQNaN -> EQNaN)
  | EQFin a ->
    (match y with
     | EQNegInf ->
       if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_zero
       then EQNaN
       else if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_one
            then EQNegInf
            else EQPosInf
     | EQFin b -> EQFin (qmult a b)
     | EQPosInf ->
       if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_zero
       then EQNaN
       else if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_one
            then EQPosInf
            else EQNegInf
     | EQNaN -> EQNaN)
  | EQPosInf ->
    (match y with
     | EQFin a ->
       if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_zero
       then EQNaN
       else if Zarith_shim.z_eqb (q_sgn a) Zarith_shim.z_one
            then EQPosInf
            else EQNegInf
     | x0 -> x0)
  | EQNaN -> EQNaN

(** val eq_div : ext_q -> ext_q -> ext_q **)

let eq_div x y =
  match x with
  | EQFin _ ->
    (match y with
     | EQFin b ->
       if qeq_bool b { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       then EQNaN
       else eq_mul x (EQFin (qinv b))
     | EQNaN -> EQNaN
     | _ -> EQFin { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
  | EQNaN -> EQNaN
  | _ ->
    (match y with
     | EQFin b ->
       if qeq_bool b { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       then EQNaN
       else eq_mul x (EQFin (qinv b))
     | _ -> EQNaN)

type field_itv = { fi_lo : ext_q; fi_hi : ext_q }

(** val fi_top : field_itv **)

let fi_top =
  { fi_lo = EQNegInf; fi_hi = EQPosInf }

(** val fi_between : ext_q -> ext_q -> field_itv **)

let fi_between l u =
  if (&&) ((&&) (eq_is_valid l) (eq_is_valid u)) (eq_leb l u)
  then { fi_lo = l; fi_hi = u }
  else fi_top

(** val fi_is_included : field_itv -> field_itv -> bool **)

let fi_is_included l r =
  (&&) (eq_leb r.fi_lo l.fi_lo) (eq_leb l.fi_hi r.fi_hi)

(** val fi_join : field_itv -> field_itv -> field_itv **)

let fi_join l r =
  fi_between (eq_min l.fi_lo r.fi_lo) (eq_max l.fi_hi r.fi_hi)

(** val fi_narrow : field_itv -> field_itv -> field_itv option **)

let fi_narrow l r =
  if (||) (eq_ltb l.fi_hi r.fi_lo) (eq_ltb r.fi_hi l.fi_lo)
  then None
  else Some (fi_between (eq_max l.fi_lo r.fi_lo) (eq_min l.fi_hi r.fi_hi))

(** val fi_neg : field_itv -> field_itv **)

let fi_neg b =
  fi_between (eq_neg b.fi_hi) (eq_neg b.fi_lo)

(** val fi_add : field_itv -> field_itv -> field_itv **)

let fi_add l r =
  fi_between (eq_add l.fi_lo r.fi_lo) (eq_add l.fi_hi r.fi_hi)

(** val fi_sub : field_itv -> field_itv -> field_itv **)

let fi_sub l r =
  fi_between (eq_sub l.fi_lo r.fi_hi) (eq_sub l.fi_hi r.fi_lo)

(** val eq_min4 : ext_q -> ext_q -> ext_q -> ext_q -> ext_q **)

let eq_min4 a b c d =
  eq_min (eq_min a b) (eq_min c d)

(** val eq_max4 : ext_q -> ext_q -> ext_q -> ext_q -> ext_q **)

let eq_max4 a b c d =
  eq_max (eq_max a b) (eq_max c d)

(** val fi_mul : field_itv -> field_itv -> field_itv **)

let fi_mul l r =
  let a = eq_mul l.fi_lo r.fi_lo in
  let b = eq_mul l.fi_lo r.fi_hi in
  let c = eq_mul l.fi_hi r.fi_lo in
  let d = eq_mul l.fi_hi r.fi_hi in
  fi_between (eq_min4 a b c d) (eq_max4 a b c d)

(** val fi_div : field_itv -> field_itv -> field_itv **)

let fi_div l r =
  if (||)
       (eq_ltb (EQFin { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
         r.fi_lo)
       (eq_ltb r.fi_hi (EQFin { qnum = Zarith_shim.z_zero; qden =
         Zarith_shim.z_one }))
  then let a = eq_div l.fi_lo r.fi_lo in
       let b = eq_div l.fi_lo r.fi_hi in
       let c = eq_div l.fi_hi r.fi_lo in
       let d = eq_div l.fi_hi r.fi_hi in
       fi_between (eq_min4 a b c d) (eq_max4 a b c d)
  else fi_top

(** val fi_backward_lt : field_itv -> field_itv -> field_itv option **)

let fi_backward_lt left right =
  let lo = left.fi_lo in
  let hi = eq_min left.fi_hi right.fi_hi in
  if eq_leb lo hi then Some { fi_lo = lo; fi_hi = hi } else None

(** val fi_backward_gt : field_itv -> field_itv -> field_itv option **)

let fi_backward_gt left right =
  let hi = left.fi_hi in
  let lo = eq_max left.fi_lo right.fi_lo in
  if eq_leb lo hi then Some { fi_lo = lo; fi_hi = hi } else None

(** val fi_sqrt : field_itv -> field_itv **)

let fi_sqrt b =
  if eq_ltb b.fi_hi (EQFin { qnum = Zarith_shim.z_zero; qden =
       Zarith_shim.z_one })
  then fi_top
  else fi_between (EQFin { qnum = Zarith_shim.z_zero; qden =
         Zarith_shim.z_one })
         (eq_max (EQFin { qnum = Zarith_shim.z_one; qden =
           Zarith_shim.z_one }) b.fi_hi)

(** val api_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z **)

let api_base_alignof_abs =
  fixed_base_alignof_abs

(** val api_convert_abs_targets :
    abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list **)

let api_convert_abs_targets =
  fixed_convert_abs_targets

(** val api_int_set_complement_under :
    Zarith_shim.z -> Zarith_shim.z -> int_set ->
    (Zarith_shim.z * Zarith_shim.z) option **)

let api_int_set_complement_under =
  fixed_int_set_complement_under

(** val api_int_set_scale : Zarith_shim.z -> int_set -> int_set **)

let api_int_set_scale =
  fixed_int_set_scale

(** val api_pmem_cell_join :
    Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell **)

let api_pmem_cell_join =
  pmem_cell_join

(** val api_pmem_cell_narrow : pmem_cell -> pmem_cell -> pmem_cell **)

let api_pmem_cell_narrow =
  pmem_cell_narrow

(** val api_pmem_cell_is_included : pmem_cell -> pmem_cell -> bool **)

let api_pmem_cell_is_included =
  pmem_cell_is_included

(** val api_pmem_read :
    Zarith_shim.z -> base_id -> Zarith_shim.z -> pmem_state -> pmem_cell **)

let api_pmem_read =
  pmem_read

(** val api_pmem_write :
    base_id -> Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_state ->
    pmem_state **)

let api_pmem_write =
  pmem_write

(** val api_gm_join : garbled_mix -> garbled_mix -> garbled_mix **)

let api_gm_join =
  gm_join

(** val api_gm_narrow : garbled_mix -> garbled_mix -> garbled_mix **)

let api_gm_narrow =
  gm_narrow

(** val api_gm_is_included : garbled_mix -> garbled_mix -> bool **)

let api_gm_is_included =
  gm_is_included

(** val api_ptr_is_aligned : Zarith_shim.z -> cval -> bool **)

let api_ptr_is_aligned =
  ptr_is_aligned

(** val api_ival_assume_aligned :
    Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let api_ival_assume_aligned =
  ival_assume_aligned

(** val api_bits_convert_absolute :
    Zarith_shim.z -> abs_range list -> cval -> cval **)

let api_bits_convert_absolute =
  bits_convert_absolute_addresses

(** val api_bits_remove_absolute :
    Zarith_shim.z -> abs_range list -> cval -> cval **)

let api_bits_remove_absolute =
  bits_remove_absolute_addresses

(** val api_final_empty_struct : ctype_shape -> bool **)

let api_final_empty_struct =
  final_empty_struct_exact

(** val api_valid_offset :
    bool -> base_validity_ext -> access_kind -> Zarith_shim.z -> bool **)

let api_valid_offset =
  valid_offset_bool

(** val api_int_set_periodic :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    int_set **)

let api_int_set_periodic =
  int_set_inject_periodic

(** val api_int_set_fuse : int_set -> (Zarith_shim.z * Zarith_shim.z) list **)

let api_int_set_fuse =
  int_set_fuse_intervals

(** val api_bm_forward : bit_op -> bit_mask -> bit_mask -> bit_mask **)

let api_bm_forward =
  bm_forward

(** val api_bm_to_rem_modu : bit_mask -> Zarith_shim.z * Zarith_shim.z **)

let api_bm_to_rem_modu =
  bm_to_rem_modu

(** val api_ov_join : offsm_val -> offsm_val -> offsm_val **)

let api_ov_join =
  ov_join

(** val api_ov_narrow : offsm_val -> offsm_val -> offsm_val option **)

let api_ov_narrow =
  ov_narrow

(** val api_ov_is_included : offsm_val -> offsm_val -> bool **)

let api_ov_is_included =
  ov_is_included

(** val api_ov_inject_int : Zarith_shim.z -> Zarith_shim.z -> offsm_val **)

let api_ov_inject_int =
  ov_inject_int

(** val api_ov_forward_unop : unop -> offsm_val -> offsm_val **)

let api_ov_forward_unop =
  ov_forward_unop

(** val api_ov_forward_binop :
    binop -> offsm_val -> offsm_val -> offsm_val **)

let api_ov_forward_binop =
  ov_forward_binop

(** val api_ov_shift :
    bool -> bool -> Zarith_shim.z -> offsm_val -> offsm_val **)

let api_ov_shift =
  ov_shift

(** val api_ov_forward_cast :
    Zarith_shim.z -> Zarith_shim.z -> bool -> offsm_val -> offsm_val **)

let api_ov_forward_cast =
  ov_forward_cast

(** val api_ov_backward_binop :
    binop -> offsm_val -> offsm_val -> offsm_val -> (offsm_val * offsm_val)
    option **)

let api_ov_backward_binop =
  ov_backward_binop

(** val api_co_mutual_reduce :
    Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option **)

let api_co_mutual_reduce =
  co_mutual_reduce

(** val api_amq_send :
    Zarith_shim.z -> pmem_cell -> abs_mqueue -> abs_mqueue **)

let api_amq_send =
  amq_send

(** val api_amq_recv : abs_mqueue -> pmem_cell * abs_mqueue **)

let api_amq_recv =
  amq_recv

(** val api_irq_lock : irq_state -> irq_state **)

let api_irq_lock =
  irq_lock

(** val api_irq_unlock : irq_state -> irq_state **)

let api_irq_unlock =
  irq_unlock

(** val api_irq_can_preempt : irq_state -> Zarith_shim.z -> bool **)

let api_irq_can_preempt =
  irq_can_preempt

(** val api_pthread_mutex_lock :
    thread_id -> mutex_state -> Zarith_shim.z * mutex_state **)

let api_pthread_mutex_lock =
  pthread_mutex_lock_op

(** val api_pthread_mutex_unlock :
    thread_id -> mutex_state -> Zarith_shim.z * mutex_state **)

let api_pthread_mutex_unlock =
  pthread_mutex_unlock_op

(** val api_pthread_mutex_trylock :
    bool -> mutex_state -> Zarith_shim.z list **)

let api_pthread_mutex_trylock =
  fixed_pthread_mutex_trylock

(** val api_pthread_join_ret : cval -> cval **)

let api_pthread_join_ret =
  fixed_pthread_join_ret

(** val api_apply_interferences_multi :
    Zarith_shim.z -> thread_id -> mutex_id list -> base_id -> Zarith_shim.z ->
    interf_chunk list -> pmem_cell -> pmem_cell **)

let api_apply_interferences_multi =
  apply_interferences_multi

(** val api_mt_fp_join : mt_fp_state -> mt_fp_state -> mt_fp_state **)

let api_mt_fp_join =
  mt_fp_join

(** val api_mt_fp_leb : mt_fp_state -> mt_fp_state -> bool **)

let api_mt_fp_leb =
  mt_fp_leb

(** val api_apply_spec_cell :
    Zarith_shim.z -> base_id -> spec_assigns -> pmem_cell -> pmem_cell ->
    pmem_cell **)

let api_apply_spec_cell =
  apply_spec_cell

(** val api_merge_call_status : call_status -> call_status -> call_status **)

let api_merge_call_status =
  merge_call_status

(** val api_recursion_decide :
    Zarith_shim.z -> Zarith_shim.z -> rec_action **)

let api_recursion_decide =
  recursion_decide

(** val api_recursion_check_spec :
    bool -> rec_req_status -> rec_req_status **)

let api_recursion_check_spec =
  fixed_recursion_check_spec

(** val api_signal_async_merge :
    Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell **)

let api_signal_async_merge =
  signal_async_merge

(** val api_inout_join : inout_state -> inout_state -> inout_state **)

let api_inout_join =
  inout_join

(** val api_inout_seq : inout_state -> inout_state -> inout_state **)

let api_inout_seq =
  inout_seq

(** val api_inout_assign :
    bool -> bool -> Zarith_shim.z -> inout_state -> inout_state **)

let api_inout_assign =
  fixed_inout_assign

(** val api_inout_overwrite :
    int_set -> int_set -> inout_state -> inout_state **)

let api_inout_overwrite =
  fixed_inout_overwrite

(** val api_sm_find : base_id -> sm_map -> pmem_cell **)

let api_sm_find =
  sm_find

(** val api_sm_join : Zarith_shim.z -> sm_map -> sm_map -> sm_map **)

let api_sm_join =
  sm_join

(** val api_sm_narrow : sm_map -> sm_map -> sm_map **)

let api_sm_narrow =
  sm_narrow

(** val api_sm_is_included : sm_map -> sm_map -> bool **)

let api_sm_is_included =
  sm_is_included

(** val api_sm_remove : sm_remove_target -> sm_map -> sm_remove_res **)

let api_sm_remove =
  fixed_sm_remove

(** val api_domain_mode_pretty : domain_mode -> pretty_res **)

let api_domain_mode_pretty =
  fixed_domain_mode_pretty

(** val api_hce_of_exp : sexp -> hce_key **)

let api_hce_of_exp =
  hce_of_exp

(** val api_sexp_replace :
    hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option **)

let api_sexp_replace =
  sexp_replace

(** val api_split_ival_states : Zarith_shim.z -> ival -> ival list **)

let api_split_ival_states =
  split_ival_states

(** val api_watch_triggers : watch_spec -> cval -> bool **)

let api_watch_triggers =
  watch_triggers

(** val api_cell_make_escaping : int_set -> pmem_cell -> pmem_cell **)

let api_cell_make_escaping =
  cell_make_escaping

(** val api_auto_unroll_bound :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z option **)

let api_auto_unroll_bound =
  auto_unroll_bound

(** val api_assign_unroll_bucket : int -> int -> unroll_bucket **)

let api_assign_unroll_bucket =
  assign_unroll_bucket

(** val api_split_return_classify :
    split_return_mode -> Zarith_shim.z -> split_bucket **)

let api_split_return_classify =
  split_return_classify

(** val api_split_return_abstract :
    split_return_mode -> z_itv -> z_itv list **)

let api_split_return_abstract =
  split_return_abstract

(** val api_slevel_step :
    Zarith_shim.z list -> slevel_dir -> ((Zarith_shim.z
    list * Zarith_shim.z) * bool) option **)

let api_slevel_step =
  slevel_step

(** val api_partition_insert_budgeted :
    int -> z_itv list -> z_itv -> z_itv list **)

let api_partition_insert_budgeted =
  partition_insert_budgeted

(** val api_pph_apply_decision : bool -> z_itv -> z_itv -> z_itv list **)

let api_pph_apply_decision =
  pph_apply_decision

(** val api_pt_lookup : basic_loc -> pt_map -> basic_loc list **)

let api_pt_lookup =
  pt_lookup

(** val api_pt_join : pt_map -> pt_map -> pt_map **)

let api_pt_join =
  pt_join

(** val api_pt_included : pt_map -> pt_map -> bool **)

let api_pt_included =
  pt_included

(** val api_pt_widen_is_fixpoint : pt_map -> pt_map -> bool **)

let api_pt_widen_is_fixpoint =
  pt_widen_is_fixpoint

(** val api_pt_do_assignment :
    Zarith_shim.z option -> bool -> basic_loc list -> basic_loc -> pt_map ->
    pt_map **)

let api_pt_do_assignment =
  pt_do_assignment

(** val api_recursive_locs_fuel :
    int -> pt_map -> basic_loc list -> basic_loc list **)

let api_recursive_locs_fuel =
  recursive_locs_fuel

(** val api_basic_edge_accesses :
    basic_loc list -> bool -> basic_loc list -> basic_access list **)

let api_basic_edge_accesses =
  basic_edge_accesses

(** val api_eva_wto_priority : eva_vertex_kind -> Zarith_shim.z **)

let api_eva_wto_priority =
  eva_wto_priority

(** val api_wto_flatten : wto -> Zarith_shim.z list **)

let api_wto_flatten =
  wto_flatten

(** val api_wto_heads : wto -> Zarith_shim.z list **)

let api_wto_heads =
  wto_heads

(** val api_wto_index_of :
    wto -> Zarith_shim.z -> Zarith_shim.z list option **)

let api_wto_index_of =
  wto_index_of

(** val api_wh_join : widen_hints -> widen_hints -> widen_hints **)

let api_wh_join =
  wh_join

(** val api_find_upper_hint :
    widen_hints -> Zarith_shim.z -> Zarith_shim.z option **)

let api_find_upper_hint =
  find_upper_hint

(** val api_widen_upper_with_hints :
    widen_hints -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_widen_upper_with_hints =
  widen_upper_with_hints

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

(** val api_sl_extract_with_alarms :
    sl_state -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option * bool **)

let api_sl_extract_with_alarms =
  sl_extract_with_alarms

(** val api_sl_remove_bases : Zarith_shim.z list -> sl_state -> sl_state **)

let api_sl_remove_bases =
  sl_remove_bases

(** val api_sl_free_dispatch :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let api_sl_free_dispatch =
  sl_free_dispatch

(** val api_sl_leave_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let api_sl_leave_scope =
  sl_leave_scope

(** val api_encode_eqk_expr : eqk_expr -> Zarith_shim.z list **)

let api_encode_eqk_expr =
  encode_eqk_expr

(** val api_encode_eqk_lval : eqk_lval -> Zarith_shim.z list **)

let api_encode_eqk_lval =
  encode_eqk_lval

(** val api_encode_eqk_offset : eqk_offset -> Zarith_shim.z list **)

let api_encode_eqk_offset =
  encode_eqk_offset

(** val api_eqk_expr_key_eqb : eqk_expr -> eqk_expr -> bool **)

let api_eqk_expr_key_eqb =
  eqk_expr_key_eqb

(** val api_numerors_classify_str_bytes :
    Zarith_shim.z list -> Zarith_shim.z **)

let api_numerors_classify_str_bytes =
  numerors_classify_str_bytes

(** val api_num_literal_to_q : num_literal -> q option **)

let api_num_literal_to_q =
  num_literal_to_q

(** val api_numerors_rational_of_string_guard :
    num_literal -> (q * q) option **)

let api_numerors_rational_of_string_guard =
  numerors_rational_of_string_guard

(** val api_numerors_eval_constant :
    numerors_const_input -> numerors_const_res **)

let api_numerors_eval_constant =
  numerors_eval_constant

(** val api_rational_of_string : rat_str_lit -> q option **)

let api_rational_of_string =
  fixed_rational_of_string

(** val api_fi_between : ext_q -> ext_q -> field_itv **)

let api_fi_between =
  fi_between

(** val api_fi_is_included : field_itv -> field_itv -> bool **)

let api_fi_is_included =
  fi_is_included

(** val api_fi_join : field_itv -> field_itv -> field_itv **)

let api_fi_join =
  fi_join

(** val api_fi_narrow : field_itv -> field_itv -> field_itv option **)

let api_fi_narrow =
  fi_narrow

(** val api_fi_neg : field_itv -> field_itv **)

let api_fi_neg =
  fi_neg

(** val api_fi_add : field_itv -> field_itv -> field_itv **)

let api_fi_add =
  fi_add

(** val api_fi_sub : field_itv -> field_itv -> field_itv **)

let api_fi_sub =
  fi_sub

(** val api_fi_mul : field_itv -> field_itv -> field_itv **)

let api_fi_mul =
  fi_mul

(** val api_fi_div : field_itv -> field_itv -> field_itv **)

let api_fi_div =
  fi_div

(** val api_fi_sqrt : field_itv -> field_itv **)

let api_fi_sqrt =
  fi_sqrt

(** val api_fi_backward_lt : field_itv -> field_itv -> field_itv option **)

let api_fi_backward_lt =
  fi_backward_lt

(** val api_fi_backward_gt : field_itv -> field_itv -> field_itv option **)

let api_fi_backward_gt =
  fi_backward_gt

(** val api_base_alignof_abs_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_base_alignof_abs_upstream =
  buggy_base_alignof_abs

(** val api_final_empty_struct_upstream : ctype_shape -> bool **)

let api_final_empty_struct_upstream =
  buggy_final_empty_struct

(** val api_convert_abs_targets_upstream :
    abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list **)

let api_convert_abs_targets_upstream =
  buggy_convert_abs_targets

(** val api_int_set_complement_under_upstream :
    Zarith_shim.z -> Zarith_shim.z -> int_set ->
    (Zarith_shim.z * Zarith_shim.z) option **)

let api_int_set_complement_under_upstream =
  buggy_int_set_complement_under

(** val api_int_set_scale_upstream : Zarith_shim.z -> int_set -> int_set **)

let api_int_set_scale_upstream =
  buggy_int_set_scale

(** val api_pthread_mutex_trylock_upstream :
    mutex_state -> Zarith_shim.z list **)

let api_pthread_mutex_trylock_upstream =
  buggy_pthread_mutex_trylock

(** val api_pthread_join_ret_upstream : cval -> cval -> cval **)

let api_pthread_join_ret_upstream =
  buggy_pthread_join_ret

(** val api_recursion_check_spec_upstream :
    bool -> rec_req_status -> rec_req_status **)

let api_recursion_check_spec_upstream =
  buggy_recursion_check_spec

(** val api_inout_assign_upstream :
    bool -> bool -> Zarith_shim.z -> inout_state -> inout_state **)

let api_inout_assign_upstream =
  buggy_inout_assign

(** val api_inout_overwrite_upstream :
    int_set -> int_set -> inout_state -> inout_state **)

let api_inout_overwrite_upstream =
  buggy_inout_overwrite

(** val api_sm_remove_upstream :
    sm_remove_target -> sm_map -> sm_remove_res **)

let api_sm_remove_upstream =
  buggy_sm_remove

(** val api_domain_mode_pretty_upstream : domain_mode -> pretty_res **)

let api_domain_mode_pretty_upstream =
  buggy_domain_mode_pretty

(** val api_rational_of_string_upstream : rat_str_lit -> q option **)

let api_rational_of_string_upstream =
  buggy_rational_of_string
