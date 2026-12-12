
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

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n1 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n1)
    n0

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

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

(** val size_from_validity : base_validity -> Zarith_shim.z or_bottom0 **)

let size_from_validity = function
| VInvalid -> Bottom0
| VEmpty -> Value0 Zarith_shim.z_zero
| VKnown (_, hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add hi Zarith_shim.z_one)
  then Value0 (Zarith_shim.z_add hi Zarith_shim.z_one)
  else Bottom0
| VUnknown (_, _, max_hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  then Value0 (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  else Bottom0
| VVariable (_, _, max_alloc) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  then Value0 (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  else Bottom0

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

type base_id = Zarith_shim.z

type base_id0 = base_id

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

type lty =
| LInteger
| LInt of Zarith_shim.z * bool
| LPtr

type label =
| LHere
| LPre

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

type rel =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

type term =
| TConst of Zarith_shim.z
| TVar of int
| TAddr of base_id0 * Zarith_shim.z
| TLoad of lty * term
| TUnop of unop * term
| TBinop of binop * term * term
| TPtrAdd of Zarith_shim.z * term * term
| TCast of Zarith_shim.z * bool * term
| TCoerce of term
| TBaseAddr of term
| TOffset of term
| TBlockLength of term
| TIf of pred * term * term
| TAt of label * term
and pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImplies of pred * pred
| PIf of pred * pred * pred
| PForall of Zarith_shim.z * Zarith_shim.z * pred
| PExists of Zarith_shim.z * Zarith_shim.z * pred
| PValid of bool * Zarith_shim.z * term * term * term
| PSeparated of Zarith_shim.z * term * term * term * Zarith_shim.z * 
   term * term * term
| PInitialized of term
| PAt of label * pred

(** val int_ty : lty **)

let int_ty =
  LInt ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))), true)

(** val etype : term -> lty **)

let rec etype = function
| TAddr (_, _) -> LPtr
| TLoad (ty, _) -> ty
| TUnop (op, t0) -> (match op with
                     | ULNot -> int_ty
                     | _ -> etype t0)
| TBinop (op, t1, _) -> (match op with
                         | BMod -> int_ty
                         | _ -> etype t1)
| TPtrAdd (_, _, _) -> LPtr
| TCast (bits, sg, _) -> LInt (bits, sg)
| TCoerce t0 -> etype t0
| TBaseAddr _ -> LPtr
| TIf (_, t1, _) -> etype t1
| TAt (_, t0) -> etype t0
| _ -> int_ty

type lval =
| VInt of Zarith_shim.z
| VPtr of base_id0 * Zarith_shim.z

type cmem = base_id0 -> Zarith_shim.z -> lval option

type cenv = { ce_env : model_env; ce_here : cmem; ce_pre : cmem;
              ce_vars : Zarith_shim.z list }

(** val ce_at : label -> cenv -> cenv **)

let ce_at l e =
  match l with
  | LHere -> e
  | LPre ->
    { ce_env = e.ce_env; ce_here = e.ce_pre; ce_pre = e.ce_pre; ce_vars =
      e.ce_vars }

(** val ce_push : Zarith_shim.z -> cenv -> cenv **)

let ce_push i e =
  { ce_env = e.ce_env; ce_here = e.ce_here; ce_pre = e.ce_pre; ce_vars =
    (i :: e.ce_vars) }

(** val range_valid :
    model_env -> bool -> base_id0 -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let range_valid env w b o n0 =
  (&&)
    ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n0)
      (match validity_bounds (env_validity env b) with
       | Some p ->
         let (vmin, vmax) = p in
         (&&)
           (Zarith_shim.z_leb vmin
             (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one))) o))
           (Zarith_shim.z_leb
             (Zarith_shim.z_sub
               (Zarith_shim.z_add
                 (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one))) o)
                 (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one))) n0))
               Zarith_shim.z_one)
             vmax)
       | None -> false))
    ((||) (negb w) (negb (env b).bi_read_only))

(** val block_length : model_env -> base_id0 -> Zarith_shim.z option **)

let block_length env b =
  match size_from_validity (env_validity env b) with
  | Bottom0 -> None
  | Value0 s ->
    Some
      (Zarith_shim.z_fdiv s (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val c_unop : unop -> lval -> lval option **)

let c_unop op v =
  match op with
  | UNeg ->
    (match v with
     | VInt z0 -> Some (VInt (Zarith_shim.z_opp z0))
     | VPtr (_, _) -> None)
  | UBNot ->
    (match v with
     | VInt z0 -> Some (VInt (Zarith_shim.z_lnot z0))
     | VPtr (_, _) -> None)
  | ULNot ->
    (match v with
     | VInt z0 ->
       Some (VInt
         (if Zarith_shim.z_eqb z0 Zarith_shim.z_zero
          then Zarith_shim.z_one
          else Zarith_shim.z_zero))
     | VPtr (_, _) -> None)

(** val c_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let c_binop op x y =
  match op with
  | BAdd -> Some (Zarith_shim.z_add x y)
  | BSub -> Some (Zarith_shim.z_sub x y)
  | BMul -> Some (Zarith_shim.z_mul x y)
  | BDiv ->
    if Zarith_shim.z_eqb y Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot x y)
  | BMod ->
    if Zarith_shim.z_eqb y Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem x y)

(** val rel_b : rel -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rel_b r x y =
  match r with
  | RLt -> Zarith_shim.z_ltb x y
  | RLe -> Zarith_shim.z_leb x y
  | RGt -> Zarith_shim.z_ltb y x
  | RGe -> Zarith_shim.z_leb y x
  | REq -> Zarith_shim.z_eqb x y
  | RNe -> negb (Zarith_shim.z_eqb x y)

(** val rel_neg : rel -> rel **)

let rel_neg = function
| RLt -> RGe
| RLe -> RGt
| RGt -> RLe
| RGe -> RLt
| REq -> RNe
| RNe -> REq

(** val c_rel : rel -> lval -> lval -> bool option **)

let c_rel r v1 v2 =
  match v1 with
  | VInt x ->
    (match v2 with
     | VInt y -> Some (rel_b r x y)
     | VPtr (_, _) -> None)
  | VPtr (b1, o1) ->
    (match v2 with
     | VInt _ -> None
     | VPtr (b2, o2) ->
       if Zarith_shim.z_eqb b1 b2
       then Some (rel_b r o1 o2)
       else (match r with
             | REq -> Some false
             | RNe -> Some true
             | _ -> None))

(** val knot : bool option -> bool option **)

let knot a =
  option_map negb a

(** val kand : bool option -> bool option -> bool option **)

let kand a b =
  match a with
  | Some b0 -> if b0 then b else Some false
  | None ->
    (match b with
     | Some b0 -> if b0 then None else Some false
     | None -> None)

(** val kor : bool option -> bool option -> bool option **)

let kor a b =
  match a with
  | Some b0 -> if b0 then Some true else b
  | None ->
    (match b with
     | Some b0 -> if b0 then Some true else None
     | None -> None)

(** val c_valid :
    model_env -> bool -> Zarith_shim.z -> base_id0 -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let c_valid env w es b o l h =
  if Zarith_shim.z_ltb h l
  then true
  else range_valid env w b (Zarith_shim.z_add o (Zarith_shim.z_mul l es))
         (Zarith_shim.z_mul
           (Zarith_shim.z_add (Zarith_shim.z_sub h l) Zarith_shim.z_one) es)

(** val bytes_disjoint :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bytes_disjoint o1 n1 o2 n2 =
  (||) (Zarith_shim.z_leb (Zarith_shim.z_add o1 n1) o2)
    (Zarith_shim.z_leb (Zarith_shim.z_add o2 n2) o1)

(** val c_separated :
    Zarith_shim.z -> base_id0 -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> base_id0 -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let c_separated es1 b1 o1 l1 h1 es2 b2 o2 l2 h2 =
  if (||) (Zarith_shim.z_ltb h1 l1) (Zarith_shim.z_ltb h2 l2)
  then true
  else if negb (Zarith_shim.z_eqb b1 b2)
       then true
       else bytes_disjoint (Zarith_shim.z_add o1 (Zarith_shim.z_mul l1 es1))
              (Zarith_shim.z_mul
                (Zarith_shim.z_add (Zarith_shim.z_sub h1 l1)
                  Zarith_shim.z_one)
                es1)
              (Zarith_shim.z_add o2 (Zarith_shim.z_mul l2 es2))
              (Zarith_shim.z_mul
                (Zarith_shim.z_add (Zarith_shim.z_sub h2 l2)
                  Zarith_shim.z_one)
                es2)

(** val ceval : cenv -> term -> lval option **)

let rec ceval e = function
| TConst z0 -> Some (VInt z0)
| TVar n0 -> option_map (fun x -> VInt x) (nth_error e.ce_vars n0)
| TAddr (b, o) -> Some (VPtr (b, o))
| TLoad (_, p) ->
  (match ceval e p with
   | Some l -> (match l with
                | VInt _ -> None
                | VPtr (b, o) -> e.ce_here b o)
   | None -> None)
| TUnop (op, t0) ->
  (match ceval e t0 with
   | Some v -> c_unop op v
   | None -> None)
| TBinop (op, t1, t2) ->
  (match ceval e t1 with
   | Some l ->
     (match l with
      | VInt x ->
        (match ceval e t2 with
         | Some l0 ->
           (match l0 with
            | VInt y -> option_map (fun x0 -> VInt x0) (c_binop op x y)
            | VPtr (_, _) -> None)
         | None -> None)
      | VPtr (_, _) -> None)
   | None -> None)
| TPtrAdd (es, p, i) ->
  (match ceval e p with
   | Some l ->
     (match l with
      | VInt _ -> None
      | VPtr (b, o) ->
        (match ceval e i with
         | Some l0 ->
           (match l0 with
            | VInt k ->
              Some (VPtr (b, (Zarith_shim.z_add o (Zarith_shim.z_mul k es))))
            | VPtr (_, _) -> None)
         | None -> None))
   | None -> None)
| TCast (bits, sg, t0) ->
  (match ceval e t0 with
   | Some l ->
     (match l with
      | VInt z0 -> Some (VInt (z_cast bits sg z0))
      | VPtr (_, _) -> None)
   | None -> None)
| TCoerce t0 -> ceval e t0
| TBaseAddr p ->
  (match ceval e p with
   | Some l ->
     (match l with
      | VInt _ -> None
      | VPtr (b, _) -> Some (VPtr (b, Zarith_shim.z_zero)))
   | None -> None)
| TOffset p ->
  (match ceval e p with
   | Some l -> (match l with
                | VInt _ -> None
                | VPtr (_, o) -> Some (VInt o))
   | None -> None)
| TBlockLength p ->
  (match ceval e p with
   | Some l ->
     (match l with
      | VInt _ -> None
      | VPtr (b, _) -> option_map (fun x -> VInt x) (block_length e.ce_env b))
   | None -> None)
| TIf (c, t1, t2) ->
  (match peval e c with
   | Some b -> if b then ceval e t1 else ceval e t2
   | None -> None)
| TAt (l, t0) -> ceval (ce_at l e) t0

(** val peval : cenv -> pred -> bool option **)

and peval e = function
| PTrue -> Some true
| PFalse -> Some false
| PRel (r, t1, t2) ->
  (match ceval e t1 with
   | Some v1 ->
     (match ceval e t2 with
      | Some v2 -> c_rel r v1 v2
      | None -> None)
   | None -> None)
| PNot p0 -> knot (peval e p0)
| PAnd (p1, p2) -> kand (peval e p1) (peval e p2)
| POr (p1, p2) -> kor (peval e p1) (peval e p2)
| PImplies (p1, p2) -> kor (knot (peval e p1)) (peval e p2)
| PIf (c, p1, p2) ->
  (match peval e c with
   | Some b -> if b then peval e p1 else peval e p2
   | None -> None)
| PForall (lo, hi, q) ->
  let rec go n0 i =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Some true)
      (fun n' ->
      kand (peval (ce_push i e) q)
        (go n' (Zarith_shim.z_add i Zarith_shim.z_one)))
      n0
  in go
       ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
         (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one))
       lo
| PExists (lo, hi, q) ->
  let rec go n0 i =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Some false)
      (fun n' ->
      kor (peval (ce_push i e) q)
        (go n' (Zarith_shim.z_add i Zarith_shim.z_one)))
      n0
  in go
       ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
         (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one))
       lo
| PValid (w, es, p0, lo, hi) ->
  (match ceval e p0 with
   | Some l0 ->
     (match l0 with
      | VInt _ -> None
      | VPtr (b, o) ->
        (match ceval e lo with
         | Some l1 ->
           (match l1 with
            | VInt l ->
              (match ceval e hi with
               | Some l2 ->
                 (match l2 with
                  | VInt h -> Some (c_valid e.ce_env w es b o l h)
                  | VPtr (_, _) -> None)
               | None -> None)
            | VPtr (_, _) -> None)
         | None -> None))
   | None -> None)
| PSeparated (es1, p1, lo1, hi1, es2, p2, lo2, hi2) ->
  (match ceval e p1 with
   | Some l ->
     (match l with
      | VInt _ -> None
      | VPtr (b1, o1) ->
        (match ceval e lo1 with
         | Some l0 ->
           (match l0 with
            | VInt l1 ->
              (match ceval e hi1 with
               | Some l3 ->
                 (match l3 with
                  | VInt h1 ->
                    (match ceval e p2 with
                     | Some l4 ->
                       (match l4 with
                        | VInt _ -> None
                        | VPtr (b2, o2) ->
                          (match ceval e lo2 with
                           | Some l5 ->
                             (match l5 with
                              | VInt l2 ->
                                (match ceval e hi2 with
                                 | Some l6 ->
                                   (match l6 with
                                    | VInt h2 ->
                                      Some
                                        (c_separated es1 b1 o1 l1 h1 es2 b2 o2
                                          l2 h2)
                                    | VPtr (_, _) -> None)
                                 | None -> None)
                              | VPtr (_, _) -> None)
                           | None -> None))
                     | None -> None)
                  | VPtr (_, _) -> None)
               | None -> None)
            | VPtr (_, _) -> None)
         | None -> None))
   | None -> None)
| PInitialized p0 ->
  (match ceval e p0 with
   | Some l ->
     (match l with
      | VInt _ -> None
      | VPtr (b, o) ->
        Some (match e.ce_here b o with
              | Some _ -> true
              | None -> false))
   | None -> None)
| PAt (l, p0) -> peval (ce_at l e) p0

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

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t =
  { min = (option_map0 (Zarith_shim.z_add i) t.min); max =
    (option_map0 (Zarith_shim.z_add i) t.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t.rem) t.modu); modu = t.modu }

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

(** val bitwise_signed_not : itv -> itv **)

let bitwise_signed_not t =
  add_singleton_int (Zarith_shim.z_opp Zarith_shim.z_one) (neg t)

(** val bitwise_unsigned_not : Zarith_shim.z -> itv -> itv **)

let bitwise_unsigned_not size t =
  cast size false (bitwise_signed_not t)

(** val is_singleton_val : itv -> Zarith_shim.z option **)

let is_singleton_val t =
  match t.min with
  | Some a ->
    (match t.max with
     | Some b -> if Zarith_shim.z_eqb a b then Some a else None
     | None -> None)
  | None -> None

type status =
| STrue
| SFalse
| SUnknown

(** val status_of_bool : bool -> status **)

let status_of_bool = function
| true -> STrue
| false -> SFalse

(** val status_of_truth : truth -> status **)

let status_of_truth = function
| True -> STrue
| False -> SFalse
| Unknown -> SUnknown

(** val snot : status -> status **)

let snot = function
| STrue -> SFalse
| SFalse -> STrue
| SUnknown -> SUnknown

(** val sand : status -> status -> status **)

let sand a b =
  match a with
  | STrue -> b
  | SFalse -> SFalse
  | SUnknown -> (match b with
                 | STrue -> SUnknown
                 | x -> x)

(** val sor : status -> status -> status **)

let sor a b =
  match a with
  | STrue -> STrue
  | SFalse -> b
  | SUnknown -> (match b with
                 | STrue -> STrue
                 | _ -> SUnknown)

(** val smerge : status -> status -> status **)

let smerge a b =
  match a with
  | STrue -> (match b with
              | STrue -> STrue
              | _ -> SUnknown)
  | SFalse -> (match b with
               | STrue -> SUnknown
               | x -> x)
  | SUnknown -> SUnknown

(** val sall : ('a1 -> status) -> 'a1 list -> status **)

let sall f = function
| [] -> SUnknown
| x :: r -> fold_left (fun acc y -> smerge acc (f y)) r (f x)

type aval =
| AInt of itv
| APtr of (base_id0 * itv) list

(** val aval_join : aval -> aval -> aval option **)

let aval_join a b =
  match a with
  | AInt i -> (match b with
               | AInt j -> Some (AInt (join i j))
               | APtr _ -> None)
  | APtr l1 ->
    (match b with
     | AInt _ -> None
     | APtr l2 -> Some (APtr (app l1 l2)))

(** val truth_is_true : truth -> bool **)

let truth_is_true = function
| True -> true
| _ -> false

type acell =
| ACVal of aval
| ACUninit

type astate = ((base_id0 * Zarith_shim.z) * acell) list

(** val afind : base_id0 -> Zarith_shim.z -> astate -> acell option **)

let rec afind b o = function
| [] -> None
| p :: r ->
  let (p0, c) = p in
  let (b', o') = p0 in
  if (&&) (Zarith_shim.z_eqb b' b) (Zarith_shim.z_eqb o' o)
  then Some c
  else afind b o r

(** val aset : base_id0 -> Zarith_shim.z -> acell -> astate -> astate **)

let aset b o c s =
  ((b, o), c) :: s

(** val akill : (base_id0 -> Zarith_shim.z -> bool) -> astate -> astate **)

let rec akill k = function
| [] -> []
| p :: r ->
  let (p0, c) = p in
  let (b, o) = p0 in if k b o then akill k r else ((b, o), c) :: (akill k r)

(** val a_load : astate -> (base_id0 * itv) list -> aval option **)

let rec a_load st = function
| [] -> None
| p :: r ->
  let (b, i) = p in
  (match is_singleton_val i with
   | Some o ->
     (match afind b o st with
      | Some a ->
        (match a with
         | ACVal v ->
           (match r with
            | [] -> Some v
            | _ :: _ ->
              (match a_load st r with
               | Some v' -> aval_join v v'
               | None -> None))
         | ACUninit -> None)
      | None -> None)
   | None -> None)

(** val opt_add :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_add a b =
  match a with
  | Some x ->
    (match b with
     | Some y -> Some (Zarith_shim.z_add x y)
     | None -> None)
  | None -> None

(** val opt_scale :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_scale es a =
  option_map (fun x -> Zarith_shim.z_mul x es) a

(** val hull_lo : Zarith_shim.z -> itv -> itv -> Zarith_shim.z option **)

let hull_lo es io il =
  opt_add io.min (opt_scale es il.min)

(** val hull_first_hi :
    Zarith_shim.z -> itv -> itv -> Zarith_shim.z option **)

let hull_first_hi es io il =
  opt_add io.max (opt_scale es il.max)

(** val hull_hi : Zarith_shim.z -> itv -> itv -> Zarith_shim.z option **)

let hull_hi es io ih =
  opt_add io.max
    (opt_scale es
      (option_map (fun x -> Zarith_shim.z_add x Zarith_shim.z_one) ih.max))

(** val hull_valid :
    model_env -> bool -> Zarith_shim.z -> base_id0 -> itv -> itv -> itv ->
    bool **)

let hull_valid env w es b io il ih =
  match hull_lo es io il with
  | Some s ->
    (match hull_hi es io ih with
     | Some e ->
       (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero es)
         (range_valid env w b s (Zarith_shim.z_sub e s))
     | None -> false)
  | None -> false

(** val never_valid :
    model_env -> bool -> Zarith_shim.z -> base_id0 -> itv -> itv -> bool **)

let never_valid env w es b io il =
  (||)
    ((||) (Zarith_shim.z_leb es Zarith_shim.z_zero)
      ((&&) w (env b).bi_read_only))
    (match validity_bounds (env_validity env b) with
     | Some p ->
       let (vmin, vmax) = p in
       (||)
         (match hull_first_hi es io il with
          | Some sm ->
            Zarith_shim.z_ltb
              (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one))) sm)
              vmin
          | None -> false)
         (match hull_lo es io il with
          | Some sm ->
            Zarith_shim.z_ltb vmax
              (Zarith_shim.z_sub
                (Zarith_shim.z_add
                  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p Zarith_shim.z_one))) sm)
                  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p Zarith_shim.z_one))) es))
                Zarith_shim.z_one)
          | None -> false)
     | None -> true)

(** val a_valid_base :
    model_env -> bool -> Zarith_shim.z -> bool -> itv -> itv ->
    (base_id0 * itv) -> status **)

let a_valid_base env w es nonempty il ih bi =
  if hull_valid env w es (fst bi) (snd bi) il ih
  then STrue
  else if (&&) nonempty (never_valid env w es (fst bi) (snd bi) il)
       then SFalse
       else SUnknown

(** val a_valid :
    model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv
    -> status **)

let a_valid env w es l il ih =
  if truth_is_true (forward_comp Lt ih il)
  then STrue
  else sall
         (a_valid_base env w es (truth_is_true (forward_comp Le il ih)) il ih)
         l

(** val hull :
    Zarith_shim.z -> itv -> itv -> itv -> (Zarith_shim.z * Zarith_shim.z)
    option **)

let hull es io il ih =
  match hull_lo es io il with
  | Some s ->
    (match hull_hi es io ih with
     | Some e -> Some (s, e)
     | None -> None)
  | None -> None

(** val a_sep_pair :
    Zarith_shim.z -> itv -> itv -> Zarith_shim.z -> itv -> itv ->
    (base_id0 * itv) -> (base_id0 * itv) -> bool **)

let a_sep_pair es1 il1 ih1 es2 il2 ih2 x y =
  (||) (negb (Zarith_shim.z_eqb (fst x) (fst y)))
    ((&&)
      ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero es1)
        (Zarith_shim.z_ltb Zarith_shim.z_zero es2))
      (match hull es1 (snd x) il1 ih1 with
       | Some p ->
         let (s1, e1) = p in
         (match hull es2 (snd y) il2 ih2 with
          | Some p0 ->
            let (s2, e2) = p0 in
            (||) (Zarith_shim.z_leb e1 s2) (Zarith_shim.z_leb e2 s1)
          | None -> false)
       | None -> false))

(** val a_sep_exact :
    Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
    (base_id0 * itv) list -> itv -> itv -> bool option **)

let a_sep_exact es1 l1 il1 ih1 es2 l2 il2 ih2 =
  match l1 with
  | [] -> None
  | p :: l ->
    let (b1, i1) = p in
    (match l with
     | [] ->
       (match l2 with
        | [] -> None
        | p0 :: l0 ->
          let (b2, i2) = p0 in
          (match l0 with
           | [] ->
             (match is_singleton_val i1 with
              | Some o1 ->
                (match is_singleton_val il1 with
                 | Some a1 ->
                   (match is_singleton_val ih1 with
                    | Some h1 ->
                      (match is_singleton_val i2 with
                       | Some o2 ->
                         (match is_singleton_val il2 with
                          | Some a2 ->
                            (match is_singleton_val ih2 with
                             | Some h2 ->
                               Some
                                 (c_separated es1 b1 o1 a1 h1 es2 b2 o2 a2 h2)
                             | None -> None)
                          | None -> None)
                       | None -> None)
                    | None -> None)
                 | None -> None)
              | None -> None)
           | _ :: _ -> None))
     | _ :: _ -> None)

(** val a_separated :
    Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
    (base_id0 * itv) list -> itv -> itv -> status **)

let a_separated es1 l1 il1 ih1 es2 l2 il2 ih2 =
  if (||) (truth_is_true (forward_comp Lt ih1 il1))
       (truth_is_true (forward_comp Lt ih2 il2))
  then STrue
  else if forallb (fun x -> forallb (a_sep_pair es1 il1 ih1 es2 il2 ih2 x) l2)
            l1
       then STrue
       else (match a_sep_exact es1 l1 il1 ih1 es2 l2 il2 ih2 with
             | Some r -> status_of_bool r
             | None -> SUnknown)

(** val a_init_base : astate -> (base_id0 * itv) -> status **)

let a_init_base st bi =
  match is_singleton_val (snd bi) with
  | Some o ->
    (match afind (fst bi) o st with
     | Some a -> (match a with
                  | ACVal _ -> STrue
                  | ACUninit -> SFalse)
     | None -> SUnknown)
  | None -> SUnknown

(** val a_initialized : astate -> (base_id0 * itv) list -> status **)

let a_initialized st l =
  sall (a_init_base st) l

type aenv = { ae_env : model_env; ae_here : astate; ae_pre : astate;
              ae_vars : itv list }

(** val ae_at : label -> aenv -> aenv **)

let ae_at l a =
  match l with
  | LHere -> a
  | LPre ->
    { ae_env = a.ae_env; ae_here = a.ae_pre; ae_pre = a.ae_pre; ae_vars =
      a.ae_vars }

(** val ae_push : itv -> aenv -> aenv **)

let ae_push i a =
  { ae_env = a.ae_env; ae_here = a.ae_here; ae_pre = a.ae_pre; ae_vars =
    (i :: a.ae_vars) }

(** val lnot_itv : itv -> itv **)

let lnot_itv i =
  match forward_comp Eq i (inject_singleton Zarith_shim.z_zero) with
  | True -> inject_singleton Zarith_shim.z_one
  | False -> inject_singleton Zarith_shim.z_zero
  | Unknown -> inject_range (Some Zarith_shim.z_zero) (Some Zarith_shim.z_one)

(** val bnot_itv : bool -> lty -> itv -> itv **)

let bnot_itv up ty i =
  if up
  then (match ty with
        | LInt (bits, sg) ->
          if sg
          then bitwise_signed_not i
          else if Zarith_shim.z_leb Zarith_shim.z_one bits
               then bitwise_unsigned_not bits i
               else bitwise_signed_not i
        | _ -> bitwise_signed_not i)
  else bitwise_signed_not i

(** val a_unop : bool -> unop -> lty -> aval -> aval option **)

let a_unop up op ty v =
  match op with
  | UNeg -> (match v with
             | AInt i -> Some (AInt (neg i))
             | APtr _ -> None)
  | UBNot ->
    (match v with
     | AInt i -> Some (AInt (bnot_itv up ty i))
     | APtr _ -> None)
  | ULNot ->
    (match v with
     | AInt i -> Some (AInt (lnot_itv i))
     | APtr _ -> None)

(** val a_binop : binop -> itv -> itv -> itv option **)

let a_binop op i j =
  match op with
  | BAdd -> Some (add i j)
  | BSub -> Some (sub i j)
  | BMul -> Some (mul i j)
  | BDiv ->
    if mem Zarith_shim.z_zero j
    then None
    else (match div i j with
          | Bottom -> None
          | Value r -> Some r)
  | BMod ->
    if mem Zarith_shim.z_zero j
    then None
    else (match c_rem i j with
          | Bottom -> None
          | Value r -> Some r)

(** val to_irel : rel -> relation **)

let to_irel = function
| RLt -> Lt
| RLe -> Le
| RGt -> Gt
| RGe -> Ge
| REq -> Eq
| RNe -> Ne

(** val irel_status : rel -> itv -> itv -> status **)

let irel_status r i j =
  status_of_truth (forward_comp (to_irel r) i j)

(** val bases_disjoint :
    (base_id0 * itv) list -> (base_id0 * itv) list -> bool **)

let bases_disjoint l1 l2 =
  forallb (fun x ->
    forallb (fun y -> negb (Zarith_shim.z_eqb (fst x) (fst y))) l2) l1

(** val a_rel : rel -> aval -> aval -> status **)

let a_rel r a1 a2 =
  match a1 with
  | AInt i -> (match a2 with
               | AInt j -> irel_status r i j
               | APtr _ -> SUnknown)
  | APtr l1 ->
    (match a2 with
     | AInt _ -> SUnknown
     | APtr l2 ->
       if bases_disjoint l1 l2
       then (match r with
             | REq -> SFalse
             | RNe -> STrue
             | _ -> SUnknown)
       else (match l1 with
             | [] -> SUnknown
             | p :: l ->
               let (b1, i1) = p in
               (match l with
                | [] ->
                  (match l2 with
                   | [] -> SUnknown
                   | p0 :: l0 ->
                     let (b2, i2) = p0 in
                     (match l0 with
                      | [] ->
                        if Zarith_shim.z_eqb b1 b2
                        then irel_status r i1 i2
                        else SUnknown
                      | _ :: _ -> SUnknown))
                | _ :: _ -> SUnknown)))

(** val a_ptr_add :
    Zarith_shim.z -> (base_id0 * itv) list -> itv -> (base_id0 * itv) list **)

let a_ptr_add es l k =
  map (fun bi -> ((fst bi), (add (snd bi) (mul k (inject_singleton es))))) l

(** val a_base_addr : (base_id0 * itv) list -> (base_id0 * itv) list **)

let a_base_addr l =
  map (fun bi -> ((fst bi), (inject_singleton Zarith_shim.z_zero))) l

(** val a_join_map :
    ((base_id0 * itv) -> itv option) -> (base_id0 * itv) list -> itv option **)

let rec a_join_map f = function
| [] -> None
| x :: r ->
  (match f x with
   | Some i ->
     (match r with
      | [] -> Some i
      | _ :: _ ->
        (match a_join_map f r with
         | Some j -> Some (join i j)
         | None -> None))
   | None -> None)

(** val f_offset : (base_id0 * itv) -> itv option **)

let f_offset bi =
  Some (snd bi)

(** val f_block_length : model_env -> (base_id0 * itv) -> itv option **)

let f_block_length env bi =
  option_map inject_singleton (block_length env (fst bi))

(** val aeval : bool -> aenv -> term -> aval option **)

let rec aeval up a = function
| TConst z0 -> Some (AInt (inject_singleton z0))
| TVar n0 -> option_map (fun x -> AInt x) (nth_error a.ae_vars n0)
| TAddr (b, o) -> Some (APtr ((b, (inject_singleton o)) :: []))
| TLoad (_, p) ->
  (match aeval up a p with
   | Some a0 -> (match a0 with
                 | AInt _ -> None
                 | APtr l -> a_load a.ae_here l)
   | None -> None)
| TUnop (op, t0) ->
  (match aeval up a t0 with
   | Some v -> a_unop up op (etype t0) v
   | None -> None)
| TBinop (op, t1, t2) ->
  (match aeval up a t1 with
   | Some a0 ->
     (match a0 with
      | AInt i ->
        (match aeval up a t2 with
         | Some a1 ->
           (match a1 with
            | AInt j -> option_map (fun x -> AInt x) (a_binop op i j)
            | APtr _ -> None)
         | None -> None)
      | APtr _ -> None)
   | None -> None)
| TPtrAdd (es, p, i) ->
  (match aeval up a p with
   | Some a0 ->
     (match a0 with
      | AInt _ -> None
      | APtr l ->
        (match aeval up a i with
         | Some a1 ->
           (match a1 with
            | AInt k -> Some (APtr (a_ptr_add es l k))
            | APtr _ -> None)
         | None -> None))
   | None -> None)
| TCast (bits, sg, t0) ->
  (match aeval up a t0 with
   | Some a0 ->
     (match a0 with
      | AInt i ->
        if Zarith_shim.z_leb Zarith_shim.z_one bits
        then Some (AInt (cast bits sg i))
        else None
      | APtr _ -> None)
   | None -> None)
| TCoerce t0 -> aeval up a t0
| TBaseAddr p ->
  (match aeval up a p with
   | Some a0 ->
     (match a0 with
      | AInt _ -> None
      | APtr l -> Some (APtr (a_base_addr l)))
   | None -> None)
| TOffset p ->
  (match aeval up a p with
   | Some a0 ->
     (match a0 with
      | AInt _ -> None
      | APtr l -> option_map (fun x -> AInt x) (a_join_map f_offset l))
   | None -> None)
| TBlockLength p ->
  (match aeval up a p with
   | Some a0 ->
     (match a0 with
      | AInt _ -> None
      | APtr l ->
        option_map (fun x -> AInt x) (a_join_map (f_block_length a.ae_env) l))
   | None -> None)
| TIf (c, t1, t2) ->
  (match apred up a c with
   | STrue -> aeval up a t1
   | SFalse -> aeval up a t2
   | SUnknown -> None)
| TAt (l, t0) -> aeval up (ae_at l a) t0

(** val apred : bool -> aenv -> pred -> status **)

and apred up a = function
| PTrue -> STrue
| PFalse -> SFalse
| PRel (r, t1, t2) ->
  (match aeval up a t1 with
   | Some a1 ->
     (match aeval up a t2 with
      | Some a2 -> a_rel r a1 a2
      | None -> SUnknown)
   | None -> SUnknown)
| PNot p0 -> snot (apred up a p0)
| PAnd (p1, p2) -> sand (apred up a p1) (apred up a p2)
| POr (p1, p2) -> sor (apred up a p1) (apred up a p2)
| PImplies (p1, p2) -> sor (snot (apred up a p1)) (apred up a p2)
| PIf (c, p1, p2) ->
  (match apred up a c with
   | STrue -> apred up a p1
   | SFalse -> apred up a p2
   | SUnknown -> SUnknown)
| PForall (lo, hi, q) ->
  if Zarith_shim.z_ltb hi lo
  then STrue
  else apred up (ae_push (inject_range (Some lo) (Some hi)) a) q
| PExists (lo, hi, q) ->
  if Zarith_shim.z_ltb hi lo
  then SFalse
  else apred up (ae_push (inject_range (Some lo) (Some hi)) a) q
| PValid (w, es, p0, lo, hi) ->
  (match aeval up a p0 with
   | Some a0 ->
     (match a0 with
      | AInt _ -> SUnknown
      | APtr l ->
        (match aeval up a lo with
         | Some a1 ->
           (match a1 with
            | AInt il ->
              (match aeval up a hi with
               | Some a2 ->
                 (match a2 with
                  | AInt ih -> a_valid a.ae_env w es l il ih
                  | APtr _ -> SUnknown)
               | None -> SUnknown)
            | APtr _ -> SUnknown)
         | None -> SUnknown))
   | None -> SUnknown)
| PSeparated (es1, p1, lo1, hi1, es2, p2, lo2, hi2) ->
  (match aeval up a p1 with
   | Some a0 ->
     (match a0 with
      | AInt _ -> SUnknown
      | APtr l1 ->
        (match aeval up a lo1 with
         | Some a1 ->
           (match a1 with
            | AInt il1 ->
              (match aeval up a hi1 with
               | Some a2 ->
                 (match a2 with
                  | AInt ih1 ->
                    (match aeval up a p2 with
                     | Some a3 ->
                       (match a3 with
                        | AInt _ -> SUnknown
                        | APtr l2 ->
                          (match aeval up a lo2 with
                           | Some a4 ->
                             (match a4 with
                              | AInt il2 ->
                                (match aeval up a hi2 with
                                 | Some a5 ->
                                   (match a5 with
                                    | AInt ih2 ->
                                      a_separated es1 l1 il1 ih1 es2 l2 il2
                                        ih2
                                    | APtr _ -> SUnknown)
                                 | None -> SUnknown)
                              | APtr _ -> SUnknown)
                           | None -> SUnknown))
                     | None -> SUnknown)
                  | APtr _ -> SUnknown)
               | None -> SUnknown)
            | APtr _ -> SUnknown)
         | None -> SUnknown))
   | None -> SUnknown)
| PInitialized p0 ->
  (match aeval up a p0 with
   | Some a0 ->
     (match a0 with
      | AInt _ -> SUnknown
      | APtr l -> a_initialized a.ae_here l)
   | None -> SUnknown)
| PAt (l, p0) -> apred up (ae_at l a) p0

(** val rel_swap : rel -> rel **)

let rel_swap = function
| RLt -> RGt
| RLe -> RGe
| RGt -> RLt
| RGe -> RLe
| x -> x

(** val set_here : aenv -> astate -> aenv **)

let set_here a s =
  { ae_env = a.ae_env; ae_here = s; ae_pre = a.ae_pre; ae_vars = a.ae_vars }

(** val reduce_side : aenv -> rel -> term -> term -> aenv option **)

let reduce_side a r t1 t2 =
  match t1 with
  | TLoad (_, p) ->
    (match p with
     | TAddr (b, o) ->
       (match afind b o a.ae_here with
        | Some a0 ->
          (match a0 with
           | ACVal v ->
             (match v with
              | AInt i ->
                (match aeval false a t2 with
                 | Some a1 ->
                   (match a1 with
                    | AInt j ->
                      (match backward_comp_left (to_irel r) i j with
                       | Bottom -> None
                       | Value i' ->
                         Some
                           (set_here a (aset b o (ACVal (AInt i')) a.ae_here)))
                    | APtr _ -> Some a)
                 | None -> Some a)
              | APtr _ -> Some a)
           | ACUninit -> Some a)
        | None -> Some a)
     | _ -> Some a)
  | _ -> Some a

(** val reduce_rec : aenv -> bool -> pred -> aenv option **)

let rec reduce_rec a pos = function
| PRel (r, t1, t2) ->
  (match reduce_side a (if pos then r else rel_neg r) t1 t2 with
   | Some a1 -> reduce_side a1 (rel_swap (if pos then r else rel_neg r)) t2 t1
   | None -> None)
| PNot q -> reduce_rec a (negb pos) q
| PAnd (p1, p2) ->
  if pos
  then (match reduce_rec a true p1 with
        | Some a1 -> reduce_rec a1 true p2
        | None -> None)
  else (match apred false a p1 with
        | STrue -> reduce_rec a false p2
        | _ ->
          (match apred false a p2 with
           | STrue -> reduce_rec a false p1
           | _ -> Some a))
| POr (p1, p2) ->
  if pos
  then (match apred false a p1 with
        | SFalse -> reduce_rec a true p2
        | _ ->
          (match apred false a p2 with
           | SFalse -> reduce_rec a true p1
           | _ -> Some a))
  else (match reduce_rec a false p1 with
        | Some a1 -> reduce_rec a1 false p2
        | None -> None)
| PImplies (p1, p2) ->
  if pos
  then (match apred false a p1 with
        | STrue -> reduce_rec a true p2
        | _ ->
          (match apred false a p2 with
           | SFalse -> reduce_rec a false p1
           | _ -> Some a))
  else (match reduce_rec a true p1 with
        | Some a1 -> reduce_rec a1 false p2
        | None -> None)
| PIf (c, p1, p2) ->
  (match apred false a c with
   | STrue -> reduce_rec a pos p1
   | SFalse -> reduce_rec a pos p2
   | SUnknown -> Some a)
| _ -> Some a

(** val contradicts : bool -> status -> bool **)

let contradicts pos s =
  if pos
  then (match s with
        | SFalse -> true
        | _ -> false)
  else (match s with
        | STrue -> true
        | _ -> false)

(** val reduce : aenv -> bool -> pred -> aenv option **)

let reduce a pos p =
  if contradicts pos (apred false a p) then None else reduce_rec a pos p

type annot_kind =
| KAssert
| KCheck
| KAdmit

(** val annot_transfer :
    annot_kind -> aenv -> pred -> status * aenv option **)

let annot_transfer k a p =
  ((apred false a p), (match k with
                       | KCheck -> Some a
                       | _ -> reduce a true p))

type behavior = { bh_assumes : pred; bh_ensures : pred }

type contract = { ct_requires : pred; ct_assigns : term list;
                  ct_behaviors : behavior list }

(** val locs_zone : aenv -> term list -> (base_id0 * itv) list option **)

let rec locs_zone a = function
| [] -> Some []
| t :: r ->
  (match aeval false a t with
   | Some a0 ->
     (match a0 with
      | AInt _ -> None
      | APtr l ->
        (match locs_zone a r with
         | Some z0 -> Some (app l z0)
         | None -> None))
   | None -> None)

(** val in_zone :
    (base_id0 * itv) list -> base_id0 -> Zarith_shim.z -> bool **)

let in_zone z0 b o =
  existsb (fun bi -> (&&) (Zarith_shim.z_eqb (fst bi) b) (mem o (snd bi))) z0

(** val havoc : aenv -> term list -> astate **)

let havoc a ts =
  match locs_zone a ts with
  | Some z0 -> akill (in_zone z0) a.ae_here
  | None -> []

(** val call_env : aenv -> astate -> aenv **)

let call_env a s =
  { ae_env = a.ae_env; ae_here = s; ae_pre = a.ae_here; ae_vars = a.ae_vars }

(** val reduce_behaviors : aenv -> behavior list -> aenv -> aenv option **)

let rec reduce_behaviors apre bs apost =
  match bs with
  | [] -> Some apost
  | bh :: r ->
    (match apred false apre bh.bh_assumes with
     | STrue ->
       (match reduce apost true bh.bh_ensures with
        | Some a1 -> reduce_behaviors apre r a1
        | None -> None)
     | _ -> reduce_behaviors apre r apost)

(** val call_transfer : aenv -> contract -> aenv option **)

let call_transfer a c =
  match reduce a true c.ct_requires with
  | Some a1 ->
    reduce_behaviors a1 c.ct_behaviors (call_env a1 (havoc a1 c.ct_assigns))
  | None -> None

(** val complete_pred : behavior list -> pred **)

let rec complete_pred = function
| [] -> PFalse
| bh :: r -> POr (bh.bh_assumes, (complete_pred r))

(** val disjoint_with : pred -> behavior list -> pred **)

let rec disjoint_with a = function
| [] -> PTrue
| bh :: r -> PAnd ((PNot (PAnd (a, bh.bh_assumes))), (disjoint_with a r))

(** val disjoint_pred : behavior list -> pred **)

let rec disjoint_pred = function
| [] -> PTrue
| bh :: r -> PAnd ((disjoint_with bh.bh_assumes r), (disjoint_pred r))

(** val complete_status : aenv -> behavior list -> status **)

let complete_status a bs =
  apred false a (complete_pred bs)

(** val disjoint_status : aenv -> behavior list -> status **)

let disjoint_status a bs =
  apred false a (disjoint_pred bs)

(** val pop_var : aenv -> aenv -> aenv **)

let pop_var a a1 =
  { ae_env = a1.ae_env; ae_here = a1.ae_here; ae_pre = a1.ae_pre; ae_vars =
    a.ae_vars }

(** val reduce_nexists_upstream :
    aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option **)

let reduce_nexists_upstream a lo hi q =
  option_map (pop_var a)
    (reduce_rec (ae_push (inject_range (Some lo) (Some hi)) a) true q)

(** val reduce_nexists :
    aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option **)

let reduce_nexists a lo hi q =
  reduce a false (PExists (lo, hi, q))

(** val aligned_itv : Zarith_shim.z -> itv **)

let aligned_itv n0 =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu = n0 }

(** val reduce_aligned : bool -> itv -> Zarith_shim.z -> itv or_bottom **)

let reduce_aligned pos i n0 =
  if pos then narrow i (aligned_itv n0) else Value i

(** val reduce_aligned_upstream :
    bool -> itv -> Zarith_shim.z -> itv or_bottom **)

let reduce_aligned_upstream _ i n0 =
  narrow i (aligned_itv n0)

type set_res = { sr_over : itv option; sr_under : itv option; sr_empty : bool }

(** val o_is_bottom : itv option -> bool **)

let o_is_bottom = function
| Some _ -> false
| None -> true

(** val o_included : itv option -> itv option -> bool **)

let o_included a b =
  match a with
  | Some x -> (match b with
               | Some y -> is_included x y
               | None -> false)
  | None -> true

(** val o_intersects : itv option -> itv option -> bool **)

let o_intersects a b =
  match a with
  | Some x ->
    (match b with
     | Some y -> (match narrow x y with
                  | Bottom -> false
                  | Value _ -> true)
     | None -> false)
  | None -> false

(** val o_mem : Zarith_shim.z -> itv option -> bool **)

let o_mem z0 = function
| Some i -> mem z0 i
| None -> false

(** val subset_upstream : set_res -> set_res -> status **)

let subset_upstream l r =
  if r.sr_empty
  then if o_is_bottom l.sr_over
       then STrue
       else if negb ((||) (o_is_bottom l.sr_under) l.sr_empty)
            then SFalse
            else SUnknown
  else if o_included l.sr_over r.sr_under
       then STrue
       else if (||) (negb (o_included l.sr_under r.sr_over))
                 (negb (o_intersects l.sr_over r.sr_over))
            then SFalse
            else SUnknown

(** val witness : itv -> Zarith_shim.z **)

let witness u =
  match u.min with
  | Some a -> a
  | None -> (match u.max with
             | Some b -> b
             | None -> u.rem)

(** val subset_status : set_res -> set_res -> status **)

let subset_status l r =
  if o_included l.sr_over r.sr_under
  then STrue
  else (match l.sr_under with
        | Some u -> if o_mem (witness u) r.sr_over then SUnknown else SFalse
        | None -> SUnknown)

(** val comprehension_upstream : set_res -> set_res **)

let comprehension_upstream body =
  { sr_over = body.sr_over; sr_under = body.sr_under; sr_empty = true }

(** val comprehension : set_res -> set_res **)

let comprehension body =
  { sr_over = body.sr_over; sr_under = None; sr_empty = true }

(** val set_separated : set_res -> set_res -> status **)

let set_separated l r =
  if negb (o_intersects l.sr_over r.sr_over)
  then STrue
  else (match l.sr_under with
        | Some u ->
          (match r.sr_under with
           | Some v ->
             if Zarith_shim.z_eqb (witness u) (witness v)
             then SFalse
             else SUnknown
           | None -> SUnknown)
        | None -> SUnknown)

type iflag =
| FInit
| FUninit
| FMaybe

(** val reduce_not_initialized_upstream : iflag list -> iflag list option **)

let rec reduce_not_initialized_upstream = function
| [] -> Some []
| i :: r ->
  (match i with
   | FInit -> None
   | _ ->
     option_map (fun x -> FUninit :: x) (reduce_not_initialized_upstream r))

(** val reduce_not_initialized : iflag list -> iflag list option **)

let reduce_not_initialized l = match l with
| [] -> Some l
| i :: l0 ->
  (match i with
   | FInit -> (match l0 with
               | [] -> None
               | _ :: _ -> Some l)
   | _ -> (match l0 with
           | [] -> Some (FUninit :: [])
           | _ :: _ -> Some l))

(** val cast_bool : Zarith_shim.z -> bool -> itv -> itv **)

let cast_bool _ _ i =
  lnot_itv (lnot_itv i)

(** val cast_bool_upstream : Zarith_shim.z -> bool -> itv -> itv **)

let cast_bool_upstream src_bits src_signed i =
  if (&&) (negb src_signed)
       (Zarith_shim.z_leb src_bits (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
  then i
  else lnot_itv (lnot_itv i)

(** val is_integral : lty -> bool **)

let is_integral = function
| LPtr -> false
| _ -> true

(** val int_only_res_type : lty -> lty option **)

let int_only_res_type ty =
  if is_integral ty then Some int_ty else None

(** val block_length_etype_upstream : lty **)

let block_length_etype_upstream =
  LPtr

(** val block_length_etype : lty **)

let block_length_etype =
  etype (TBlockLength (TAddr (Zarith_shim.z_zero, Zarith_shim.z_zero)))

(** val int_range : Zarith_shim.z -> itv **)

let int_range bits =
  inject_range (Some
    (Zarith_shim.z_opp
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_sub bits Zarith_shim.z_one))))
    (Some
    (Zarith_shim.z_sub
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_sub bits Zarith_shim.z_one))
      Zarith_shim.z_one))

(** val cast_f2i_upstream : Zarith_shim.z -> itv -> itv option **)

let cast_f2i_upstream bits i =
  match narrow i (int_range bits) with
  | Bottom -> None
  | Value t -> Some t

(** val cast_f2i : Zarith_shim.z -> itv -> itv option **)

let cast_f2i bits i =
  if is_included i (int_range bits) then Some i else None

type num =
| NInt of itv
| NFloat

(** val narrow_by_real_upstream : num -> num **)

let narrow_by_real_upstream _ =
  NFloat

(** val narrow_by_real : num -> num **)

let narrow_by_real v =
  v

(** val num_add_int : num -> Zarith_shim.z -> num option **)

let num_add_int v k =
  match v with
  | NInt i -> Some (NInt (add i (inject_singleton k)))
  | NFloat -> None

(** val valid_const_upstream :
    bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
    -> itv -> status **)

let valid_const_upstream is_const env w es l il ih =
  if (&&) w is_const then SFalse else a_valid env w es l il ih

(** val valid_const :
    bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
    -> itv -> status **)

let valid_const _ =
  a_valid

(** val valid_at_upstream :
    model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list
    -> itv -> itv -> status **)

let valid_at_upstream env_here _ w es l il ih =
  a_valid env_here w es l il ih

(** val valid_at :
    model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list
    -> itv -> itv -> status **)

let valid_at _ =
  a_valid

(** val behavior_clause_status_upstream : status -> status -> status **)

let behavior_clause_status_upstream sa se =
  match sa with
  | SFalse -> STrue
  | _ -> se

(** val behavior_clause_status : status -> status -> status **)

let behavior_clause_status sa se =
  match sa with
  | STrue -> se
  | SFalse -> STrue
  | SUnknown -> (match se with
                 | STrue -> STrue
                 | _ -> SUnknown)

(** val api_itv_single : Zarith_shim.z -> itv **)

let api_itv_single =
  inject_singleton

(** val api_itv_range :
    Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let api_itv_range =
  inject_range

(** val api_itv_mem : Zarith_shim.z -> itv -> bool **)

let api_itv_mem =
  mem

(** val api_itv_bounds :
    itv -> Zarith_shim.z option * Zarith_shim.z option **)

let api_itv_bounds i =
  (i.min, i.max)

(** val api_aval_int : itv -> aval **)

let api_aval_int i =
  AInt i

(** val api_aval_ptr : (base_id0 * itv) list -> aval **)

let api_aval_ptr l =
  APtr l

(** val api_cell_val : aval -> acell **)

let api_cell_val v =
  ACVal v

(** val api_cell_uninit : acell **)

let api_cell_uninit =
  ACUninit

(** val api_state_empty : astate **)

let api_state_empty =
  []

(** val api_state_set :
    Zarith_shim.z -> Zarith_shim.z -> acell -> astate -> astate **)

let api_state_set =
  aset

(** val api_state_find :
    Zarith_shim.z -> Zarith_shim.z -> astate -> acell option **)

let api_state_find =
  afind

(** val api_base_valid : Zarith_shim.z -> bool -> base_info **)

let api_base_valid size_bytes read_only =
  { bi_kind = BKGlobal; bi_validity = (VKnown (Zarith_shim.z_zero,
    (Zarith_shim.z_sub
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) size_bytes)
      Zarith_shim.z_one)));
    bi_read_only = read_only }

(** val api_base_invalid : base_info **)

let api_base_invalid =
  { bi_kind = BKGlobal; bi_validity = VInvalid; bi_read_only = false }

(** val api_env_make : model_env -> astate -> astate -> itv list -> aenv **)

let api_env_make env here pre vars =
  { ae_env = env; ae_here = here; ae_pre = pre; ae_vars = vars }

(** val api_env_here : aenv -> astate **)

let api_env_here a =
  a.ae_here

(** val api_cenv_make :
    model_env -> cmem -> cmem -> Zarith_shim.z list -> cenv **)

let api_cenv_make env here pre vars =
  { ce_env = env; ce_here = here; ce_pre = pre; ce_vars = vars }

(** val api_etype : term -> lty **)

let api_etype =
  etype

(** val api_eval_term : aenv -> term -> aval option **)

let api_eval_term a t =
  aeval false a t

(** val api_eval_pred : aenv -> pred -> status **)

let api_eval_pred a p =
  apred false a p

(** val api_eval_term_upstream : aenv -> term -> aval option **)

let api_eval_term_upstream a t =
  aeval true a t

(** val api_eval_pred_upstream : aenv -> pred -> status **)

let api_eval_pred_upstream a p =
  apred true a p

(** val api_concrete_term : cenv -> term -> lval option **)

let api_concrete_term =
  ceval

(** val api_concrete_pred : cenv -> pred -> bool option **)

let api_concrete_pred =
  peval

(** val api_valid :
    model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv
    -> status **)

let api_valid =
  a_valid

(** val api_separated :
    Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
    (base_id0 * itv) list -> itv -> itv -> status **)

let api_separated =
  a_separated

(** val api_initialized : astate -> (base_id0 * itv) list -> status **)

let api_initialized =
  a_initialized

(** val api_concrete_valid :
    model_env -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_concrete_valid =
  c_valid

(** val api_concrete_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_concrete_separated =
  c_separated

(** val api_reduce : aenv -> bool -> pred -> aenv option **)

let api_reduce =
  reduce

(** val api_annot : annot_kind -> aenv -> pred -> status * aenv option **)

let api_annot =
  annot_transfer

(** val api_locs_zone : aenv -> term list -> (base_id0 * itv) list option **)

let api_locs_zone =
  locs_zone

(** val api_in_zone :
    (base_id0 * itv) list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_in_zone =
  in_zone

(** val api_call : aenv -> contract -> aenv option **)

let api_call =
  call_transfer

(** val api_complete : aenv -> behavior list -> status **)

let api_complete =
  complete_status

(** val api_disjoint : aenv -> behavior list -> status **)

let api_disjoint =
  disjoint_status

(** val api_reduce_nexists :
    aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option **)

let api_reduce_nexists =
  reduce_nexists

(** val api_reduce_nexists_upstream :
    aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option **)

let api_reduce_nexists_upstream =
  reduce_nexists_upstream

(** val api_bottom_to_option : itv or_bottom -> itv option **)

let api_bottom_to_option = function
| Bottom -> None
| Value t -> Some t

(** val api_reduce_aligned : bool -> itv -> Zarith_shim.z -> itv option **)

let api_reduce_aligned pos i n0 =
  api_bottom_to_option (reduce_aligned pos i n0)

(** val api_reduce_aligned_upstream :
    bool -> itv -> Zarith_shim.z -> itv option **)

let api_reduce_aligned_upstream pos i n0 =
  api_bottom_to_option (reduce_aligned_upstream pos i n0)

(** val api_set_make : itv option -> itv option -> bool -> set_res **)

let api_set_make over under empty =
  { sr_over = over; sr_under = under; sr_empty = empty }

(** val api_subset : set_res -> set_res -> status **)

let api_subset =
  subset_status

(** val api_subset_upstream : set_res -> set_res -> status **)

let api_subset_upstream =
  subset_upstream

(** val api_comprehension : set_res -> set_res **)

let api_comprehension =
  comprehension

(** val api_comprehension_upstream : set_res -> set_res **)

let api_comprehension_upstream =
  comprehension_upstream

(** val api_set_separated : set_res -> set_res -> status **)

let api_set_separated =
  set_separated

(** val api_reduce_not_initialized : iflag list -> iflag list option **)

let api_reduce_not_initialized =
  reduce_not_initialized

(** val api_reduce_not_initialized_upstream :
    iflag list -> iflag list option **)

let api_reduce_not_initialized_upstream =
  reduce_not_initialized_upstream

(** val api_cast_bool : Zarith_shim.z -> bool -> itv -> itv **)

let api_cast_bool =
  cast_bool

(** val api_cast_bool_upstream : Zarith_shim.z -> bool -> itv -> itv **)

let api_cast_bool_upstream =
  cast_bool_upstream

(** val api_int_only_res_type : lty -> lty option **)

let api_int_only_res_type =
  int_only_res_type

(** val api_block_length_etype : lty **)

let api_block_length_etype =
  block_length_etype

(** val api_block_length_etype_upstream : lty **)

let api_block_length_etype_upstream =
  block_length_etype_upstream

(** val api_cast_f2i : Zarith_shim.z -> itv -> itv option **)

let api_cast_f2i =
  cast_f2i

(** val api_cast_f2i_upstream : Zarith_shim.z -> itv -> itv option **)

let api_cast_f2i_upstream =
  cast_f2i_upstream

(** val api_narrow_by_real : num -> num **)

let api_narrow_by_real =
  narrow_by_real

(** val api_narrow_by_real_upstream : num -> num **)

let api_narrow_by_real_upstream =
  narrow_by_real_upstream

(** val api_num_add_int : num -> Zarith_shim.z -> num option **)

let api_num_add_int =
  num_add_int

(** val api_valid_const :
    bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
    -> itv -> status **)

let api_valid_const =
  valid_const

(** val api_valid_const_upstream :
    bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
    -> itv -> status **)

let api_valid_const_upstream =
  valid_const_upstream

(** val api_valid_at :
    model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list
    -> itv -> itv -> status **)

let api_valid_at =
  valid_at

(** val api_valid_at_upstream :
    model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list
    -> itv -> itv -> status **)

let api_valid_at_upstream =
  valid_at_upstream

(** val api_behavior_clause : status -> status -> status **)

let api_behavior_clause =
  behavior_clause_status

(** val api_behavior_clause_upstream : status -> status -> status **)

let api_behavior_clause_upstream =
  behavior_clause_status_upstream
