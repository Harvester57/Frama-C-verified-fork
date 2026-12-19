
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _ :: l' -> Stdlib.succ (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



(** val mul : int -> int -> int **)

let rec mul n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun p -> (+) m (mul p m))
    n0

(** val sub : int -> int -> int **)

let rec sub n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> n0)
    (fun k ->
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> n0)
      (fun l -> sub k l)
      m)
    n0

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

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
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

  (** val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1 **)

  let iter n0 f x =
    Zarith_shim.z_case
      (fun _ -> x)
      (fun p -> Coq_Pos.iter f x p)
      (fun _ -> x)
      n0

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

(** val z_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_lt_dec x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    (Zarith_shim.z_compare x y)

(** val z_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_le_dec x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    (Zarith_shim.z_compare x y)

(** val z_le_gt_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_le_gt_dec =
  z_le_dec

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val seq : int -> int -> int list **)

let rec seq start len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Stdlib.succ start) len0))
    len

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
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

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z **)

let rec shift_nat n0 z0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> z0)
    (fun n1 -> Zarith_shim.z_2p (shift_nat n1 z0))
    n0

(** val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let shift_pos n0 z0 =
  Coq_Pos.iter (fun x -> Zarith_shim.z_2p x) z0 n0

(** val two_power_nat : int -> Zarith_shim.z **)

let two_power_nat n0 =
  (shift_nat n0 Zarith_shim.z_one)

(** val two_power_pos : Zarith_shim.z -> Zarith_shim.z **)

let two_power_pos x =
  (shift_pos x Zarith_shim.z_one)

(** val two_p : Zarith_shim.z -> Zarith_shim.z **)

let two_p x =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_one)
    (fun y -> two_power_pos y)
    (fun _ -> Zarith_shim.z_zero)
    x

type ksa_err =
| KErrNone
| KErrInvalidFormat
| KErrNotAscii
| KErrTypeMismatch
| KErrMissingVar
| KErrOutOfBounds
| KErrContractUnsound
| KErrCrash
| KErrParse
| KErrSyntax
| KErrDomain

type 'a ksa_res =
| KOk of 'a
| KErr of ksa_err

type bstring = Zarith_shim.z list

(** val bstring_eqb : bstring -> bstring -> bool **)

let rec bstring_eqb s1 s2 =
  match s1 with
  | [] -> (match s2 with
           | [] -> true
           | _ :: _ -> false)
  | a :: t1 ->
    (match s2 with
     | [] -> false
     | b :: t2 -> (&&) (Zarith_shim.z_eqb a b) (bstring_eqb t1 t2))

(** val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_mem x = function
| [] -> false
| y :: ys -> (||) (Zarith_shim.z_eqb x y) (z_mem x ys)

type loc_id = Zarith_shim.z

(** val lOC_ERRNO : loc_id **)

let lOC_ERRNO =
  Zarith_shim.z_one

(** val lOC_OPTARG : loc_id **)

let lOC_OPTARG =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val lOC_GLOBAL_HEAP : loc_id **)

let lOC_GLOBAL_HEAP =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

type byte_range = { br_base : loc_id; br_lo : Zarith_shim.z;
                    br_hi : Zarith_shim.z }

(** val in_byte_range :
    Zarith_shim.z -> Zarith_shim.z -> byte_range -> bool **)

let in_byte_range b off r =
  (&&) ((&&) (Zarith_shim.z_eqb b r.br_base) (Zarith_shim.z_leb r.br_lo off))
    (Zarith_shim.z_ltb off r.br_hi)

type zone = byte_range list

(** val zone_mem : Zarith_shim.z -> Zarith_shim.z -> zone -> bool **)

let rec zone_mem b off = function
| [] -> false
| r :: rs -> (||) (in_byte_range b off r) (zone_mem b off rs)

type c_int_kind =
| CIKBool
| CIKChar
| CIKSChar
| CIKUChar
| CIKShort
| CIKUShort
| CIKInt
| CIKUInt
| CIKLong
| CIKULong
| CIKLongLong
| CIKULongLong
| CIKInt128
| CIKUInt128

(** val c_int_signed : c_int_kind -> bool **)

let c_int_signed = function
| CIKBool -> false
| CIKUChar -> false
| CIKUShort -> false
| CIKUInt -> false
| CIKULong -> false
| CIKULongLong -> false
| CIKUInt128 -> false
| _ -> true

(** val c_int_size : c_int_kind -> Zarith_shim.z **)

let c_int_size = function
| CIKBool -> Zarith_shim.z_one
| CIKChar -> Zarith_shim.z_one
| CIKSChar -> Zarith_shim.z_one
| CIKUChar -> Zarith_shim.z_one
| CIKShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CIKUShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CIKInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CIKUInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CIKInt128 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| CIKUInt128 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val c_int_bits : c_int_kind -> Zarith_shim.z **)

let c_int_bits k = match k with
| CIKBool -> Zarith_shim.z_one
| _ ->
  Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) (c_int_size k)

(** val c_int_min : c_int_kind -> Zarith_shim.z **)

let c_int_min k =
  if c_int_signed k
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (c_int_bits k) Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val c_int_max : c_int_kind -> Zarith_shim.z **)

let c_int_max k = match k with
| CIKBool -> Zarith_shim.z_one
| _ ->
  if c_int_signed k
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (c_int_bits k) Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (c_int_bits k))
         Zarith_shim.z_one

(** val c_int_in_range : c_int_kind -> Zarith_shim.z -> bool **)

let c_int_in_range k v =
  (&&) (Zarith_shim.z_leb (c_int_min k) v) (Zarith_shim.z_leb v (c_int_max k))

(** val c_int_promote : c_int_kind -> c_int_kind **)

let c_int_promote k = match k with
| CIKBool -> CIKInt
| CIKChar -> CIKInt
| CIKSChar -> CIKInt
| CIKUChar -> CIKInt
| CIKShort -> CIKInt
| CIKUShort -> CIKInt
| _ -> k

type c_float_kind =
| CFKFloat
| CFKDouble
| CFKLongDouble

(** val c_float_size : c_float_kind -> Zarith_shim.z **)

let c_float_size = function
| CFKFloat -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CFKDouble ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CFKLongDouble ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

type c_qual = { cq_const : bool; cq_volatile : bool }

type node_id = Zarith_shim.z

type cfg_edge = node_id * node_id

type length_modifier =
| LMNone
| LMhh
| LMh
| LMl
| LMll
| LMj
| LMz
| LMt
| LML

type precision_spec =
| PNone
| PInt of Zarith_shim.z
| PStar

type scanf_conv =
| SC_d
| SC_i
| SC_u
| SC_o
| SC_x
| SC_f
| SC_f64
| SC_c
| SC_s
| SC_brackets of bstring
| SC_p
| SC_n

type printf_conv =
| PC_d
| PC_i
| PC_u
| PC_o
| PC_x
| PC_f
| PC_f64
| PC_c
| PC_s
| PC_p
| PC_n

type scanf_spec = { ss_suppress : bool; ss_width : Zarith_shim.z option;
                    ss_lm : length_modifier; ss_conv : scanf_conv }

type arg_dir =
| ArgIn
| ArgInArray of precision_spec option
| ArgOut
| ArgOutArray
| ArgInOut

type c_signedness =
| CSigned
| CUnsigned

type var_ctype =
| VTInt of c_int_kind
| VTFloat of c_float_kind
| VTPtr of var_ctype
| VTVoid

type var_fun_sig = { vfs_fixed : var_ctype list; vfs_variadic : bool;
                     vfs_ret : var_ctype }

(** val scanf_arg_dir_upstream : scanf_spec -> arg_dir **)

let scanf_arg_dir_upstream s =
  match s.ss_conv with
  | SC_s -> ArgOutArray
  | _ -> ArgOut

(** val scanf_arg_dir : scanf_spec -> arg_dir **)

let scanf_arg_dir s =
  match s.ss_conv with
  | SC_c ->
    (match s.ss_width with
     | Some w ->
       if Zarith_shim.z_gtb w Zarith_shim.z_one then ArgOutArray else ArgOut
     | None -> ArgOut)
  | SC_s -> ArgOutArray
  | SC_brackets _ -> ArgOutArray
  | _ -> ArgOut

(** val type_scanf_format : scanf_spec list -> (scanf_spec * arg_dir) list **)

let rec type_scanf_format = function
| [] -> []
| s :: rest ->
  if s.ss_suppress
  then type_scanf_format rest
  else (s, (scanf_arg_dir s)) :: (type_scanf_format rest)

(** val infer_scanf_spec_from_arg_upstream :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let infer_scanf_spec_from_arg_upstream = function
| VTPtr pointed ->
  (match pointed with
   | VTInt c ->
     (match c with
      | CIKChar -> KOk ((VTPtr (VTInt CIKChar)), ArgOut)
      | CIKSChar -> KOk ((VTPtr (VTInt CIKChar)), ArgOut)
      | CIKUChar -> KOk ((VTPtr (VTInt CIKChar)), ArgOut)
      | CIKInt128 -> KErr KErrCrash
      | CIKUInt128 -> KErr KErrCrash
      | _ -> KOk ((VTPtr pointed), ArgOut))
   | VTFloat c ->
     (match c with
      | CFKDouble -> KOk ((VTPtr (VTFloat CFKFloat)), ArgOut)
      | _ -> KOk ((VTPtr pointed), ArgOut))
   | _ -> KOk ((VTPtr pointed), ArgOut))
| _ -> KErr KErrTypeMismatch

(** val infer_scanf_spec_from_arg :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let infer_scanf_spec_from_arg = function
| VTPtr pointed ->
  (match pointed with
   | VTInt c ->
     (match c with
      | CIKChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKSChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKUChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKInt128 -> KErr KErrInvalidFormat
      | CIKUInt128 -> KErr KErrInvalidFormat
      | _ -> KOk ((VTPtr pointed), ArgOut))
   | _ -> KOk ((VTPtr pointed), ArgOut))
| _ -> KErr KErrTypeMismatch

type global_format_var = { gfv_qual : c_qual; gfv_init : bstring option }

(** val static_string_upstream : global_format_var -> bstring option **)

let static_string_upstream g =
  g.gfv_init

(** val static_string : global_format_var -> bstring option **)

let static_string g =
  if (&&) g.gfv_qual.cq_const (negb g.gfv_qual.cq_volatile)
  then g.gfv_init
  else None

type c_str_buf = { csb_non_null : bool; csb_readable_len : Zarith_shim.z;
                   csb_nul_pos : Zarith_shim.z option }

(** val valid_read_string_b : c_str_buf -> bool **)

let valid_read_string_b b =
  (&&) b.csb_non_null
    (match b.csb_nul_pos with
     | Some k ->
       (&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
         (Zarith_shim.z_ltb k b.csb_readable_len)
     | None -> false)

(** val valid_read_range_b : c_str_buf -> Zarith_shim.z -> bool **)

let valid_read_range_b b n0 =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then true
  else (&&) b.csb_non_null (Zarith_shim.z_leb n0 b.csb_readable_len)

(** val valid_read_nstring_acsl : c_str_buf -> Zarith_shim.z -> bool **)

let valid_read_nstring_acsl b n0 =
  (||) (valid_read_range_b b n0) (valid_read_string_b b)

(** val printf_s_precond_upstream :
    c_str_buf -> Zarith_shim.z option -> bool **)

let printf_s_precond_upstream b = function
| Some n0 -> valid_read_nstring_acsl b n0
| None -> valid_read_string_b b

(** val printf_s_precond : c_str_buf -> Zarith_shim.z option -> bool **)

let printf_s_precond b = function
| Some n0 ->
  if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
  then valid_read_string_b b
  else valid_read_nstring_acsl b n0
| None -> valid_read_string_b b

(** val parse_precision_literal_upstream :
    Zarith_shim.z -> precision_spec ksa_res **)

let parse_precision_literal_upstream n0 =
  KOk (PInt n0)

(** val parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res **)

let parse_precision_literal n0 =
  if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
  then KErr KErrInvalidFormat
  else KOk (PInt n0)

(** val scanf_ensures_init_upstream_b : bool -> bool **)

let scanf_ensures_init_upstream_b is_init =
  is_init

(** val scanf_ensures_init_b :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool **)

let scanf_ensures_init_b idx ret_val is_init =
  (||) (negb (Zarith_shim.z_ltb idx ret_val)) is_init

type var_acsl_plan =
| VPlanTrue
| VPlanValidReadString
| VPlanValidReadNStringConst of Zarith_shim.z
| VPlanValidReadNStringDyn
| VPlanPrecLtZero
| VPlanPrecGeZero
| VPlanResLe of Zarith_shim.z
| VPlanInitialized
| VPlanAnd of var_acsl_plan * var_acsl_plan
| VPlanOr of var_acsl_plan * var_acsl_plan

(** val printf_s_precond_plan : precision_spec -> var_acsl_plan **)

let printf_s_precond_plan = function
| PNone -> VPlanValidReadString
| PInt n0 ->
  if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
  then VPlanValidReadString
  else VPlanValidReadNStringConst n0
| PStar ->
  VPlanAnd ((VPlanOr (VPlanPrecLtZero, VPlanValidReadNStringDyn)), (VPlanOr
    (VPlanPrecGeZero, VPlanValidReadString)))

(** val scanf_init_plan :
    bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
    option * Zarith_shim.z **)

let scanf_init_plan is_scanf ret_is_void is_n out_idx =
  if (&&) is_scanf (negb ret_is_void)
  then if is_n
       then (None, out_idx)
       else ((Some (VPlanOr ((VPlanResLe out_idx), VPlanInitialized))),
              (Zarith_shim.z_add out_idx Zarith_shim.z_one))
  else ((Some VPlanInitialized), out_idx)

(** val cHAR_NUL : Zarith_shim.z **)

let cHAR_NUL =
  Zarith_shim.z_zero

(** val cHAR_SUB : Zarith_shim.z **)

let cHAR_SUB =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val cHAR_RBRACKET : Zarith_shim.z **)

let cHAR_RBRACKET =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val buffer_get_upstream : bstring -> int -> Zarith_shim.z * int **)

let buffer_get_upstream ws i =
  match nth_error ws i with
  | Some c ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero c)
         (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
    then (c, (Stdlib.succ i))
    else (cHAR_SUB, i)
  | None -> (cHAR_NUL, i)

(** val buffer_get : bstring -> int -> Zarith_shim.z * int **)

let buffer_get ws i =
  match nth_error ws i with
  | Some c ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero c)
         (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
    then (c, (Stdlib.succ i))
    else (cHAR_SUB, (Stdlib.succ i))
  | None -> (cHAR_NUL, i)

(** val scan_brackets_upstream_aux :
    bstring -> int -> bstring -> (bstring * int) ksa_res **)

let rec scan_brackets_upstream_aux xs idx acc =
  match xs with
  | [] -> KOk ((rev acc), idx)
  | c :: rest ->
    if Zarith_shim.z_eqb c cHAR_NUL
    then KOk ((rev acc), idx)
    else if Zarith_shim.z_eqb c cHAR_RBRACKET
         then KOk ((rev acc), (Stdlib.succ idx))
         else scan_brackets_upstream_aux rest (Stdlib.succ idx) (c :: acc)

(** val parse_scanset_upstream : bstring -> int -> (bstring * int) ksa_res **)

let parse_scanset_upstream ws i =
  scan_brackets_upstream_aux (skipn i ws) i []

(** val scan_brackets_aux :
    bstring -> int -> bstring -> (bstring * int) ksa_res **)

let rec scan_brackets_aux xs idx acc =
  match xs with
  | [] -> KErr KErrInvalidFormat
  | c :: rest ->
    if Zarith_shim.z_eqb c cHAR_NUL
    then KErr KErrInvalidFormat
    else if Zarith_shim.z_eqb c cHAR_RBRACKET
         then KOk ((rev acc), (Stdlib.succ idx))
         else scan_brackets_aux rest (Stdlib.succ idx) (c :: acc)

(** val parse_scanset : bstring -> int -> (bstring * int) ksa_res **)

let parse_scanset ws i =
  scan_brackets_aux (skipn i ws) i []

(** val parse_uint_aux :
    bstring -> Zarith_shim.z -> Zarith_shim.z * bstring **)

let rec parse_uint_aux xs acc =
  match xs with
  | [] -> (acc, [])
  | c :: rest ->
    if (&&)
         (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) c)
         (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           Zarith_shim.z_one))))))
    then parse_uint_aux rest
           (Zarith_shim.z_add
             (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one))) acc)
             (Zarith_shim.z_sub c (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one)))))))
    else (acc, xs)

(** val parse_opt_width : bstring -> Zarith_shim.z option * bstring **)

let parse_opt_width xs = match xs with
| [] -> (None, [])
| c :: rest ->
  if (&&)
       (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) c)
       (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one))))))
  then let (w, rem) =
         parse_uint_aux rest
           (Zarith_shim.z_sub c (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
             Zarith_shim.z_one))))))
       in
       ((Some w), rem)
  else (None, xs)

(** val parse_length_mod : bstring -> length_modifier * bstring **)

let parse_length_mod xs = match xs with
| [] -> (LMNone, xs)
| z0 :: rest ->
  (Zarith_shim.z_case
     (fun _ -> (LMNone, xs))
     (fun p ->
     Zarith_shim.z_pos_case
       (fun _ -> (LMNone, xs))
       (fun p0 ->
       Zarith_shim.z_pos_case
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun _ -> (LMNone, xs))
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMz, rest))
                   p5)
                 (fun _ -> (LMNone, xs))
                 (fun _ -> (LMNone, xs))
                 p4)
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMj, rest))
                   p5)
                 (fun _ -> (LMNone, xs))
                 (fun _ -> (LMNone, xs))
                 p4)
               (fun _ -> (LMNone, xs))
               p3)
             (fun _ -> (LMNone, xs))
             (fun _ -> (LMNone, xs))
             p2)
           (fun _ -> (LMNone, xs))
           p1)
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ -> (LMNone, xs))
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ ->
                   match rest with
                   | [] -> (LMl, rest)
                   | z1 :: rest0 ->
                     (Zarith_shim.z_case
                        (fun _ -> (LMl, rest))
                        (fun p6 ->
                        Zarith_shim.z_pos_case
                          (fun _ -> (LMl, rest))
                          (fun p7 ->
                          Zarith_shim.z_pos_case
                            (fun _ -> (LMl, rest))
                            (fun p8 ->
                            Zarith_shim.z_pos_case
                              (fun p9 ->
                              Zarith_shim.z_pos_case
                                (fun p10 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> (LMl, rest))
                                  (fun p11 ->
                                  Zarith_shim.z_pos_case
                                    (fun p12 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> (LMl, rest))
                                      (fun _ -> (LMl, rest))
                                      (fun _ -> (LMll, rest0))
                                      p12)
                                    (fun _ -> (LMl, rest))
                                    (fun _ -> (LMl, rest))
                                    p11)
                                  (fun _ -> (LMl, rest))
                                  p10)
                                (fun _ -> (LMl, rest))
                                (fun _ -> (LMl, rest))
                                p9)
                              (fun _ -> (LMl, rest))
                              (fun _ -> (LMl, rest))
                              p8)
                            (fun _ -> (LMl, rest))
                            p7)
                          (fun _ -> (LMl, rest))
                          p6)
                        (fun _ -> (LMl, rest))
                        z1))
                   p5)
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LML, rest))
                   p5)
                 (fun _ -> (LMNone, xs))
                 p4)
               (fun _ -> (LMNone, xs))
               p3)
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMt, rest))
                   p5)
                 (fun _ -> (LMNone, xs))
                 (fun _ -> (LMNone, xs))
                 p4)
               (fun _ -> (LMNone, xs))
               (fun _ -> (LMNone, xs))
               p3)
             (fun _ -> (LMNone, xs))
             p2)
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ -> (LMNone, xs))
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (LMNone, xs))
                   (fun _ -> (LMNone, xs))
                   (fun _ ->
                   match rest with
                   | [] -> (LMh, rest)
                   | z1 :: rest0 ->
                     (Zarith_shim.z_case
                        (fun _ -> (LMh, rest))
                        (fun p6 ->
                        Zarith_shim.z_pos_case
                          (fun _ -> (LMh, rest))
                          (fun p7 ->
                          Zarith_shim.z_pos_case
                            (fun _ -> (LMh, rest))
                            (fun p8 ->
                            Zarith_shim.z_pos_case
                              (fun _ -> (LMh, rest))
                              (fun p9 ->
                              Zarith_shim.z_pos_case
                                (fun p10 ->
                                Zarith_shim.z_pos_case
                                  (fun _ -> (LMh, rest))
                                  (fun p11 ->
                                  Zarith_shim.z_pos_case
                                    (fun p12 ->
                                    Zarith_shim.z_pos_case
                                      (fun _ -> (LMh, rest))
                                      (fun _ -> (LMh, rest))
                                      (fun _ -> (LMhh, rest0))
                                      p12)
                                    (fun _ -> (LMh, rest))
                                    (fun _ -> (LMh, rest))
                                    p11)
                                  (fun _ -> (LMh, rest))
                                  p10)
                                (fun _ -> (LMh, rest))
                                (fun _ -> (LMh, rest))
                                p9)
                              (fun _ -> (LMh, rest))
                              p8)
                            (fun _ -> (LMh, rest))
                            p7)
                          (fun _ -> (LMh, rest))
                          p6)
                        (fun _ -> (LMh, rest))
                        z1))
                   p5)
                 (fun _ -> (LMNone, xs))
                 (fun _ -> (LMNone, xs))
                 p4)
               (fun _ -> (LMNone, xs))
               p3)
             (fun _ -> (LMNone, xs))
             (fun _ -> (LMNone, xs))
             p2)
           (fun _ -> (LMNone, xs))
           p1)
         (fun _ -> (LMNone, xs))
         p0)
       (fun _ -> (LMNone, xs))
       p)
     (fun _ -> (LMNone, xs))
     z0)

(** val parse_scanf_spec : bstring -> (scanf_spec * bstring) ksa_res **)

let parse_scanf_spec xs = match xs with
| [] ->
  let sup = false in
  let (wid, xs2) = parse_opt_width xs in
  let (lm, xs3) = parse_length_mod xs2 in
  (match xs3 with
   | [] -> KErr KErrInvalidFormat
   | z0 :: r ->
     (Zarith_shim.z_case
        (fun _ -> KErr KErrInvalidFormat)
        (fun p ->
        Zarith_shim.z_pos_case
          (fun p0 ->
          Zarith_shim.z_pos_case
            (fun p1 ->
            Zarith_shim.z_pos_case
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_o }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ ->
                      match scan_brackets_aux r 0 [] with
                      | KOk p6 ->
                        let (cs, consumed) = p6 in
                        KOk ({ ss_suppress = sup; ss_width = wid; ss_lm = lm;
                        ss_conv = (SC_brackets cs) }, (skipn consumed r))
                      | KErr e -> KErr e)
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_s }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_c }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun _ -> KErr KErrInvalidFormat)
              p1)
            (fun p1 ->
            Zarith_shim.z_pos_case
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun _ -> KErr KErrInvalidFormat)
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_u }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_i }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun _ -> KErr KErrInvalidFormat)
              p1)
            (fun _ -> KErr KErrInvalidFormat)
            p0)
          (fun p0 ->
          Zarith_shim.z_pos_case
            (fun p1 ->
            Zarith_shim.z_pos_case
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_n }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_f }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun _ -> KErr KErrInvalidFormat)
              (fun _ -> KErr KErrInvalidFormat)
              p1)
            (fun p1 ->
            Zarith_shim.z_pos_case
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun _ -> KErr KErrInvalidFormat)
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_d }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun p2 ->
              Zarith_shim.z_pos_case
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_x }, r))
                      p5)
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_x }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun p3 ->
                Zarith_shim.z_pos_case
                  (fun p4 ->
                  Zarith_shim.z_pos_case
                    (fun p5 ->
                    Zarith_shim.z_pos_case
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KErr KErrInvalidFormat)
                      (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                      ss_lm = lm; ss_conv = SC_p }, r))
                      p5)
                    (fun _ -> KErr KErrInvalidFormat)
                    (fun _ -> KErr KErrInvalidFormat)
                    p4)
                  (fun _ -> KErr KErrInvalidFormat)
                  (fun _ -> KErr KErrInvalidFormat)
                  p3)
                (fun _ -> KErr KErrInvalidFormat)
                p2)
              (fun _ -> KErr KErrInvalidFormat)
              p1)
            (fun _ -> KErr KErrInvalidFormat)
            p0)
          (fun _ -> KErr KErrInvalidFormat)
          p)
        (fun _ -> KErr KErrInvalidFormat)
        z0))
| z0 :: r ->
  (Zarith_shim.z_case
     (fun _ ->
     let sup = false in
     let (wid, xs2) = parse_opt_width xs in
     let (lm, xs3) = parse_length_mod xs2 in
     (match xs3 with
      | [] -> KErr KErrInvalidFormat
      | z1 :: r0 ->
        (Zarith_shim.z_case
           (fun _ -> KErr KErrInvalidFormat)
           (fun p ->
           Zarith_shim.z_pos_case
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_o }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ ->
                         match scan_brackets_aux r0 0 [] with
                         | KOk p6 ->
                           let (cs, consumed) = p6 in
                           KOk ({ ss_suppress = sup; ss_width = wid; ss_lm =
                           lm; ss_conv = (SC_brackets cs) },
                           (skipn consumed r0))
                         | KErr e -> KErr e)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_s }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_c }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_u }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_i }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_n }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_f }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_d }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_x }, r0))
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_x }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_p }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun _ -> KErr KErrInvalidFormat)
             p)
           (fun _ -> KErr KErrInvalidFormat)
           z1)))
     (fun p ->
     Zarith_shim.z_pos_case
       (fun _ ->
       let sup = false in
       let (wid, xs2) = parse_opt_width xs in
       let (lm, xs3) = parse_length_mod xs2 in
       (match xs3 with
        | [] -> KErr KErrInvalidFormat
        | z1 :: r0 ->
          (Zarith_shim.z_case
             (fun _ -> KErr KErrInvalidFormat)
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_o }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ ->
                           match scan_brackets_aux r0 0 [] with
                           | KOk p7 ->
                             let (cs, consumed) = p7 in
                             KOk ({ ss_suppress = sup; ss_width = wid; ss_lm =
                             lm; ss_conv = (SC_brackets cs) },
                             (skipn consumed r0))
                           | KErr e -> KErr e)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_s }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_c }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_u }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_i }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_n }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_f }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_d }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_x }, r0))
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_x }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_p }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun _ -> KErr KErrInvalidFormat)
             z1)))
       (fun p0 ->
       Zarith_shim.z_pos_case
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun _ ->
           let sup = false in
           let (wid, xs2) = parse_opt_width xs in
           let (lm, xs3) = parse_length_mod xs2 in
           (match xs3 with
            | [] -> KErr KErrInvalidFormat
            | z1 :: r0 ->
              (Zarith_shim.z_case
                 (fun _ -> KErr KErrInvalidFormat)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_o }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ ->
                               match scan_brackets_aux r0 0 [] with
                               | KOk p9 ->
                                 let (cs, consumed) = p9 in
                                 KOk ({ ss_suppress = sup; ss_width = wid;
                                 ss_lm = lm; ss_conv = (SC_brackets cs) },
                                 (skipn consumed r0))
                               | KErr e -> KErr e)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_s }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_c }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_u }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_i }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_n }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_f }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_d }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_x }, r0))
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_x }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_p }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 z1)))
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ ->
               let sup = false in
               let (wid, xs2) = parse_opt_width xs in
               let (lm, xs3) = parse_length_mod xs2 in
               (match xs3 with
                | [] -> KErr KErrInvalidFormat
                | z1 :: r0 ->
                  (Zarith_shim.z_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_o }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ ->
                                   match scan_brackets_aux r0 0 [] with
                                   | KOk p11 ->
                                     let (cs, consumed) = p11 in
                                     KOk ({ ss_suppress = sup; ss_width = wid;
                                     ss_lm = lm; ss_conv = (SC_brackets cs) },
                                     (skipn consumed r0))
                                   | KErr e -> KErr e)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_s }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_c }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_u }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_i }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_n }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_f }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_d }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_x }, r0))
                                   p10)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_x }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_p }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     z1)))
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun _ ->
                 let sup = false in
                 let (wid, xs2) = parse_opt_width xs in
                 let (lm, xs3) = parse_length_mod xs2 in
                 (match xs3 with
                  | [] -> KErr KErrInvalidFormat
                  | z1 :: r0 ->
                    (Zarith_shim.z_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_o }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr
                                   KErrInvalidFormat)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ ->
                                     match scan_brackets_aux r0 0 [] with
                                     | KOk p12 ->
                                       let (cs, consumed) = p12 in
                                       KOk ({ ss_suppress = sup; ss_width =
                                       wid; ss_lm = lm; ss_conv = (SC_brackets
                                       cs) }, (skipn consumed r0))
                                     | KErr e -> KErr e)
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_s }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_c }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_u }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_i }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_n }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_f }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_d }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_p }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       z1)))
                 (fun _ ->
                 let sup = false in
                 let (wid, xs2) = parse_opt_width xs in
                 let (lm, xs3) = parse_length_mod xs2 in
                 (match xs3 with
                  | [] -> KErr KErrInvalidFormat
                  | z1 :: r0 ->
                    (Zarith_shim.z_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_o }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr
                                   KErrInvalidFormat)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ ->
                                     match scan_brackets_aux r0 0 [] with
                                     | KOk p12 ->
                                       let (cs, consumed) = p12 in
                                       KOk ({ ss_suppress = sup; ss_width =
                                       wid; ss_lm = lm; ss_conv = (SC_brackets
                                       cs) }, (skipn consumed r0))
                                     | KErr e -> KErr e)
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_s }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_c }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_u }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_i }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_n }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_f }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_d }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_p }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       z1)))
                 (fun _ ->
                 let sup = true in
                 let (wid, xs2) = parse_opt_width r in
                 let (lm, xs3) = parse_length_mod xs2 in
                 (match xs3 with
                  | [] -> KErr KErrInvalidFormat
                  | z1 :: r0 ->
                    (Zarith_shim.z_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_o }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr
                                   KErrInvalidFormat)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ ->
                                     match scan_brackets_aux r0 0 [] with
                                     | KOk p12 ->
                                       let (cs, consumed) = p12 in
                                       KOk ({ ss_suppress = sup; ss_width =
                                       wid; ss_lm = lm; ss_conv = (SC_brackets
                                       cs) }, (skipn consumed r0))
                                     | KErr e -> KErr e)
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_s }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_c }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_u }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_i }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_n }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_f }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_d }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_x }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun p11 ->
                                   Zarith_shim.z_pos_case
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KErr
                                     KErrInvalidFormat)
                                     (fun _ -> KOk ({ ss_suppress = sup;
                                     ss_width = wid; ss_lm = lm; ss_conv =
                                     SC_p }, r0))
                                     p11)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       z1)))
                 p4)
               (fun _ ->
               let sup = false in
               let (wid, xs2) = parse_opt_width xs in
               let (lm, xs3) = parse_length_mod xs2 in
               (match xs3 with
                | [] -> KErr KErrInvalidFormat
                | z1 :: r0 ->
                  (Zarith_shim.z_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_o }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ ->
                                   match scan_brackets_aux r0 0 [] with
                                   | KOk p11 ->
                                     let (cs, consumed) = p11 in
                                     KOk ({ ss_suppress = sup; ss_width = wid;
                                     ss_lm = lm; ss_conv = (SC_brackets cs) },
                                     (skipn consumed r0))
                                   | KErr e -> KErr e)
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_s }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_c }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_u }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_i }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_n }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_f }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_d }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_x }, r0))
                                   p10)
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_x }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun p10 ->
                                 Zarith_shim.z_pos_case
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KErr KErrInvalidFormat)
                                   (fun _ -> KOk ({ ss_suppress = sup;
                                   ss_width = wid; ss_lm = lm; ss_conv =
                                   SC_p }, r0))
                                   p10)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     z1)))
               p3)
             (fun _ ->
             let sup = false in
             let (wid, xs2) = parse_opt_width xs in
             let (lm, xs3) = parse_length_mod xs2 in
             (match xs3 with
              | [] -> KErr KErrInvalidFormat
              | z1 :: r0 ->
                (Zarith_shim.z_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_o },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ ->
                                 match scan_brackets_aux r0 0 [] with
                                 | KOk p10 ->
                                   let (cs, consumed) = p10 in
                                   KOk ({ ss_suppress = sup; ss_width = wid;
                                   ss_lm = lm; ss_conv = (SC_brackets cs) },
                                   (skipn consumed r0))
                                 | KErr e -> KErr e)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_s },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_c },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_u },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_i },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_n },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_f },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_d },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_x },
                                 r0))
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_x },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_p },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   z1)))
             (fun _ ->
             let sup = false in
             let (wid, xs2) = parse_opt_width xs in
             let (lm, xs3) = parse_length_mod xs2 in
             (match xs3 with
              | [] -> KErr KErrInvalidFormat
              | z1 :: r0 ->
                (Zarith_shim.z_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_o },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ ->
                                 match scan_brackets_aux r0 0 [] with
                                 | KOk p10 ->
                                   let (cs, consumed) = p10 in
                                   KOk ({ ss_suppress = sup; ss_width = wid;
                                   ss_lm = lm; ss_conv = (SC_brackets cs) },
                                   (skipn consumed r0))
                                 | KErr e -> KErr e)
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_s },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_c },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_u },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_i },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_n },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_f },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_d },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_x },
                                 r0))
                                 p9)
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_x },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun p9 ->
                               Zarith_shim.z_pos_case
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KErr KErrInvalidFormat)
                                 (fun _ -> KOk ({ ss_suppress = sup;
                                 ss_width = wid; ss_lm = lm; ss_conv = SC_p },
                                 r0))
                                 p9)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   z1)))
             p2)
           (fun _ ->
           let sup = false in
           let (wid, xs2) = parse_opt_width xs in
           let (lm, xs3) = parse_length_mod xs2 in
           (match xs3 with
            | [] -> KErr KErrInvalidFormat
            | z1 :: r0 ->
              (Zarith_shim.z_case
                 (fun _ -> KErr KErrInvalidFormat)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_o }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ ->
                               match scan_brackets_aux r0 0 [] with
                               | KOk p9 ->
                                 let (cs, consumed) = p9 in
                                 KOk ({ ss_suppress = sup; ss_width = wid;
                                 ss_lm = lm; ss_conv = (SC_brackets cs) },
                                 (skipn consumed r0))
                               | KErr e -> KErr e)
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_s }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_c }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_u }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_i }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_n }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_f }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_d }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_x }, r0))
                               p8)
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_x }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun p8 ->
                             Zarith_shim.z_pos_case
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KErr KErrInvalidFormat)
                               (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                               wid; ss_lm = lm; ss_conv = SC_p }, r0))
                               p8)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 z1)))
           p1)
         (fun _ ->
         let sup = false in
         let (wid, xs2) = parse_opt_width xs in
         let (lm, xs3) = parse_length_mod xs2 in
         (match xs3 with
          | [] -> KErr KErrInvalidFormat
          | z1 :: r0 ->
            (Zarith_shim.z_case
               (fun _ -> KErr KErrInvalidFormat)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_o }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ ->
                             match scan_brackets_aux r0 0 [] with
                             | KOk p8 ->
                               let (cs, consumed) = p8 in
                               KOk ({ ss_suppress = sup; ss_width = wid;
                               ss_lm = lm; ss_conv = (SC_brackets cs) },
                               (skipn consumed r0))
                             | KErr e -> KErr e)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_s }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_c }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_u }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_i }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_n }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_f }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_d }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_x }, r0))
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_x }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_p }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               z1)))
         (fun _ ->
         let sup = false in
         let (wid, xs2) = parse_opt_width xs in
         let (lm, xs3) = parse_length_mod xs2 in
         (match xs3 with
          | [] -> KErr KErrInvalidFormat
          | z1 :: r0 ->
            (Zarith_shim.z_case
               (fun _ -> KErr KErrInvalidFormat)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_o }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ ->
                             match scan_brackets_aux r0 0 [] with
                             | KOk p8 ->
                               let (cs, consumed) = p8 in
                               KOk ({ ss_suppress = sup; ss_width = wid;
                               ss_lm = lm; ss_conv = (SC_brackets cs) },
                               (skipn consumed r0))
                             | KErr e -> KErr e)
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_s }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_c }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_u }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_i }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_n }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_f }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_d }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_x }, r0))
                             p7)
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_x }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun p7 ->
                           Zarith_shim.z_pos_case
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KErr KErrInvalidFormat)
                             (fun _ -> KOk ({ ss_suppress = sup; ss_width =
                             wid; ss_lm = lm; ss_conv = SC_p }, r0))
                             p7)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               z1)))
         p0)
       (fun _ ->
       let sup = false in
       let (wid, xs2) = parse_opt_width xs in
       let (lm, xs3) = parse_length_mod xs2 in
       (match xs3 with
        | [] -> KErr KErrInvalidFormat
        | z1 :: r0 ->
          (Zarith_shim.z_case
             (fun _ -> KErr KErrInvalidFormat)
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_o }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ ->
                           match scan_brackets_aux r0 0 [] with
                           | KOk p7 ->
                             let (cs, consumed) = p7 in
                             KOk ({ ss_suppress = sup; ss_width = wid; ss_lm =
                             lm; ss_conv = (SC_brackets cs) },
                             (skipn consumed r0))
                           | KErr e -> KErr e)
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_s }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_c }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_u }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_i }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_n }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_f }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_d }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_x }, r0))
                           p6)
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_x }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun p6 ->
                         Zarith_shim.z_pos_case
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KErr KErrInvalidFormat)
                           (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                           ss_lm = lm; ss_conv = SC_p }, r0))
                           p6)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun _ -> KErr KErrInvalidFormat)
             z1)))
       p)
     (fun _ ->
     let sup = false in
     let (wid, xs2) = parse_opt_width xs in
     let (lm, xs3) = parse_length_mod xs2 in
     (match xs3 with
      | [] -> KErr KErrInvalidFormat
      | z1 :: r0 ->
        (Zarith_shim.z_case
           (fun _ -> KErr KErrInvalidFormat)
           (fun p ->
           Zarith_shim.z_pos_case
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_o }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ ->
                         match scan_brackets_aux r0 0 [] with
                         | KOk p6 ->
                           let (cs, consumed) = p6 in
                           KOk ({ ss_suppress = sup; ss_width = wid; ss_lm =
                           lm; ss_conv = (SC_brackets cs) },
                           (skipn consumed r0))
                         | KErr e -> KErr e)
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_s }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_c }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_u }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_i }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun p0 ->
             Zarith_shim.z_pos_case
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_n }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_f }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun p1 ->
               Zarith_shim.z_pos_case
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> KErr KErrInvalidFormat)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_d }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun p2 ->
                 Zarith_shim.z_pos_case
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_x }, r0))
                         p5)
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_x }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun p3 ->
                   Zarith_shim.z_pos_case
                     (fun p4 ->
                     Zarith_shim.z_pos_case
                       (fun p5 ->
                       Zarith_shim.z_pos_case
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KErr KErrInvalidFormat)
                         (fun _ -> KOk ({ ss_suppress = sup; ss_width = wid;
                         ss_lm = lm; ss_conv = SC_p }, r0))
                         p5)
                       (fun _ -> KErr KErrInvalidFormat)
                       (fun _ -> KErr KErrInvalidFormat)
                       p4)
                     (fun _ -> KErr KErrInvalidFormat)
                     (fun _ -> KErr KErrInvalidFormat)
                     p3)
                   (fun _ -> KErr KErrInvalidFormat)
                   p2)
                 (fun _ -> KErr KErrInvalidFormat)
                 p1)
               (fun _ -> KErr KErrInvalidFormat)
               p0)
             (fun _ -> KErr KErrInvalidFormat)
             p)
           (fun _ -> KErr KErrInvalidFormat)
           z1)))
     z0)

(** val format_of_ikind :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let format_of_ikind = function
| CIKBool -> KOk (LMNone, PC_d)
| CIKChar -> KOk (LMNone, PC_c)
| CIKSChar -> KOk (LMhh, PC_d)
| CIKUChar -> KOk (LMhh, PC_u)
| CIKShort -> KOk (LMh, PC_d)
| CIKUShort -> KOk (LMh, PC_u)
| CIKInt -> KOk (LMNone, PC_d)
| CIKUInt -> KOk (LMNone, PC_u)
| CIKLong -> KOk (LMl, PC_d)
| CIKULong -> KOk (LMl, PC_u)
| CIKLongLong -> KOk (LMll, PC_d)
| CIKULongLong -> KOk (LMll, PC_u)
| _ -> KErr KErrInvalidFormat

(** val format_of_ikind_upstream :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let format_of_ikind_upstream k = match k with
| CIKInt128 -> KErr KErrCrash
| CIKUInt128 -> KErr KErrCrash
| _ -> format_of_ikind k

(** val vPAR_ID : Zarith_shim.z **)

let vPAR_ID =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))

(** val vPAR_TYPE : var_ctype **)

let vPAR_TYPE =
  VTPtr (VTPtr VTVoid)

type va_formal = { vf_id : Zarith_shim.z; vf_is_ghost : bool;
                   vf_ty : var_ctype }

(** val list_last_opt : 'a1 list -> 'a1 option **)

let rec list_last_opt = function
| [] -> None
| x :: rest -> (match rest with
                | [] -> Some x
                | _ :: _ -> list_last_opt rest)

(** val va_start_find_vpar_upstream : va_formal list -> va_formal ksa_res **)

let va_start_find_vpar_upstream fs =
  match list_last_opt fs with
  | Some f -> KOk f
  | None -> KErr KErrMissingVar

(** val va_start_find_vpar : va_formal list -> va_formal ksa_res **)

let rec va_start_find_vpar = function
| [] -> KErr KErrMissingVar
| f :: rest ->
  if (&&) (negb f.vf_is_ghost) (Zarith_shim.z_eqb f.vf_id vPAR_ID)
  then KOk f
  else va_start_find_vpar rest

(** val int_conv_signedness : scanf_conv -> c_signedness option **)

let int_conv_signedness = function
| SC_d -> Some CSigned
| SC_i -> Some CSigned
| SC_u -> Some CUnsigned
| SC_o -> Some CUnsigned
| SC_x -> Some CUnsigned
| SC_n -> Some CSigned
| _ -> None

(** val type_int_lm : length_modifier -> scanf_conv -> c_int_kind option **)

let type_int_lm lm c =
  match int_conv_signedness c with
  | Some c0 ->
    (match c0 with
     | CSigned ->
       (match lm with
        | LMNone -> Some CIKInt
        | LMhh -> Some CIKSChar
        | LMh -> Some CIKShort
        | LMll -> Some CIKLongLong
        | LMj -> Some CIKLongLong
        | LML -> None
        | _ -> Some CIKLong)
     | CUnsigned ->
       (match lm with
        | LMNone -> Some CIKUInt
        | LMhh -> Some CIKUChar
        | LMh -> Some CIKUShort
        | LMll -> Some CIKULongLong
        | LMj -> Some CIKULongLong
        | LML -> None
        | _ -> Some CIKULong))
  | None -> None

(** val type_int_lm_upstream :
    length_modifier -> scanf_conv -> c_int_kind option **)

let type_int_lm_upstream lm c =
  match lm with
  | LMz ->
    (match int_conv_signedness c with
     | Some c0 ->
       (match c0 with
        | CSigned -> Some CIKULong
        | CUnsigned -> type_int_lm lm c)
     | None -> type_int_lm lm c)
  | LMt ->
    (match int_conv_signedness c with
     | Some c0 ->
       (match c0 with
        | CSigned -> type_int_lm lm c
        | CUnsigned -> Some CIKLong)
     | None -> type_int_lm lm c)
  | _ -> type_int_lm lm c

type vf_class =
| VFGeneric
| VFBuiltin
| VFFormatFun
| VFOverload
| VFMisc

(** val translate_fun_sig : var_fun_sig -> var_fun_sig **)

let translate_fun_sig sig0 =
  if sig0.vfs_variadic
  then { vfs_fixed = (app sig0.vfs_fixed (vPAR_TYPE :: [])); vfs_variadic =
         false; vfs_ret = sig0.vfs_ret }
  else sig0

(** val funptr_compat_upstream :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let funptr_compat_upstream cls fixed ret =
  let orig = { vfs_fixed = fixed; vfs_variadic = true; vfs_ret = ret } in
  let fp_sig = translate_fun_sig orig in
  (match cls with
   | VFGeneric -> KOk (fp_sig, (translate_fun_sig orig))
   | VFBuiltin -> KErr KErrTypeMismatch
   | _ -> KOk (fp_sig, orig))

(** val funptr_compat :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let funptr_compat cls fixed ret =
  let tr =
    translate_fun_sig { vfs_fixed = fixed; vfs_variadic = true; vfs_ret =
      ret }
  in
  (match cls with
   | VFGeneric -> KOk (tr, tr)
   | _ -> KErr KErrTypeMismatch)

(** val default_arg_promote : var_ctype -> var_ctype **)

let default_arg_promote t = match t with
| VTInt k -> VTInt (c_int_promote k)
| VTFloat c -> (match c with
                | CFKFloat -> VTFloat CFKDouble
                | _ -> t)
| _ -> t

type overload_fun =
| OvfOpen
| OvfOpenAt
| OvfFcntl
| OvfIoctl

type overload_variant =
| OvOpen2
| OvOpen3
| OvOpenAt3
| OvOpenAt4
| OvFcntl2
| OvFcntl3Int
| OvFcntl3Ptr
| OvIoctl2
| OvIoctl3Int
| OvIoctl3Ptr

(** val is_char_ptr : var_ctype -> bool **)

let is_char_ptr = function
| VTPtr v ->
  (match v with
   | VTInt c -> (match c with
                 | CIKChar -> true
                 | _ -> false)
   | _ -> false)
| _ -> false

(** val is_int_type : var_ctype -> bool **)

let is_int_type = function
| VTInt _ -> true
| _ -> false

(** val is_ptr_type : var_ctype -> bool **)

let is_ptr_type = function
| VTPtr _ -> true
| _ -> false

(** val dispatch_overload :
    overload_fun -> var_ctype list -> overload_variant ksa_res **)

let dispatch_overload fn args =
  match fn with
  | OvfOpen ->
    (match args with
     | [] -> KErr KErrTypeMismatch
     | t0 :: l ->
       (match l with
        | [] -> KErr KErrTypeMismatch
        | t1 :: l0 ->
          (match l0 with
           | [] ->
             if (&&) (is_char_ptr t0) (is_int_type t1)
             then KOk OvOpen2
             else KErr KErrTypeMismatch
           | t2 :: l1 ->
             (match l1 with
              | [] ->
                if (&&) ((&&) (is_char_ptr t0) (is_int_type t1))
                     (is_int_type t2)
                then KOk OvOpen3
                else KErr KErrTypeMismatch
              | _ :: _ -> KErr KErrTypeMismatch))))
  | OvfOpenAt ->
    (match args with
     | [] -> KErr KErrTypeMismatch
     | t0 :: l ->
       (match l with
        | [] -> KErr KErrTypeMismatch
        | t1 :: l0 ->
          (match l0 with
           | [] -> KErr KErrTypeMismatch
           | t2 :: l1 ->
             (match l1 with
              | [] ->
                if (&&) ((&&) (is_int_type t0) (is_char_ptr t1))
                     (is_int_type t2)
                then KOk OvOpenAt3
                else KErr KErrTypeMismatch
              | t3 :: l2 ->
                (match l2 with
                 | [] ->
                   if (&&)
                        ((&&) ((&&) (is_int_type t0) (is_char_ptr t1))
                          (is_int_type t2))
                        (is_int_type t3)
                   then KOk OvOpenAt4
                   else KErr KErrTypeMismatch
                 | _ :: _ -> KErr KErrTypeMismatch)))))
  | OvfFcntl ->
    (match args with
     | [] -> KErr KErrTypeMismatch
     | t0 :: l ->
       (match l with
        | [] -> KErr KErrTypeMismatch
        | t1 :: l0 ->
          (match l0 with
           | [] ->
             if (&&) (is_int_type t0) (is_int_type t1)
             then KOk OvFcntl2
             else KErr KErrTypeMismatch
           | t2 :: l1 ->
             (match l1 with
              | [] ->
                if (&&) (is_int_type t0) (is_int_type t1)
                then if is_int_type t2
                     then KOk OvFcntl3Int
                     else if is_ptr_type t2
                          then KOk OvFcntl3Ptr
                          else KErr KErrTypeMismatch
                else KErr KErrTypeMismatch
              | _ :: _ -> KErr KErrTypeMismatch))))
  | OvfIoctl ->
    (match args with
     | [] -> KErr KErrTypeMismatch
     | t0 :: l ->
       (match l with
        | [] -> KErr KErrTypeMismatch
        | t1 :: l0 ->
          (match l0 with
           | [] ->
             if (&&) (is_int_type t0) (is_int_type t1)
             then KOk OvIoctl2
             else KErr KErrTypeMismatch
           | t2 :: l1 ->
             (match l1 with
              | [] ->
                if (&&) (is_int_type t0) (is_int_type t1)
                then if is_int_type t2
                     then KOk OvIoctl3Int
                     else if is_ptr_type t2
                          then KOk OvIoctl3Ptr
                          else KErr KErrTypeMismatch
                else KErr KErrTypeMismatch
              | _ :: _ -> KErr KErrTypeMismatch))))

type stmt_id = Zarith_shim.z

type stmt_label =
| LCase of Zarith_shim.z
| LDefault
| LNamed of Zarith_shim.z

type stmt_kind =
| SKJump of stmt_id
| SKDestructor of Zarith_shim.z
| SKAssign of Zarith_shim.z
| SKSwitch of stmt_id list * stmt_id

type cfg_stmt = { st_id : stmt_id; st_labels : stmt_label list;
                  st_kind : stmt_kind }

type prog_stmts = cfg_stmt list

(** val has_case_val : Zarith_shim.z -> stmt_label list -> bool **)

let rec has_case_val v = function
| [] -> false
| s :: rest ->
  (match s with
   | LCase k -> (||) (Zarith_shim.z_eqb v k) (has_case_val v rest)
   | _ -> has_case_val v rest)

(** val has_default : stmt_label list -> bool **)

let rec has_default = function
| [] -> false
| s :: rest -> (match s with
                | LDefault -> true
                | _ -> has_default rest)

(** val lookup_stmt : prog_stmts -> stmt_id -> cfg_stmt option **)

let rec lookup_stmt p sid =
  match p with
  | [] -> None
  | s :: rest ->
    if Zarith_shim.z_eqb s.st_id sid then Some s else lookup_stmt rest sid

(** val find_case_target :
    prog_stmts -> stmt_id list -> Zarith_shim.z -> stmt_id option **)

let rec find_case_target p cases v =
  match cases with
  | [] -> None
  | sid :: rest ->
    (match lookup_stmt p sid with
     | Some s ->
       if has_case_val v s.st_labels
       then Some sid
       else find_case_target p rest v
     | None -> find_case_target p rest v)

(** val find_default_target : prog_stmts -> stmt_id list -> stmt_id option **)

let rec find_default_target p = function
| [] -> None
| sid :: rest ->
  (match lookup_stmt p sid with
   | Some s ->
     if has_default s.st_labels then Some sid else find_default_target p rest
   | None -> find_default_target p rest)

(** val switch_dispatch :
    prog_stmts -> stmt_id list -> stmt_id -> Zarith_shim.z -> stmt_id **)

let switch_dispatch p cases fallthrough scrutinee =
  match find_case_target p cases scrutinee with
  | Some sid -> sid
  | None ->
    (match find_default_target p cases with
     | Some sid -> sid
     | None -> fallthrough)

(** val clear_stmt_labels : stmt_id -> cfg_stmt -> cfg_stmt **)

let clear_stmt_labels target_sid s =
  if Zarith_shim.z_eqb s.st_id target_sid
  then { st_id = s.st_id; st_labels = []; st_kind = s.st_kind }
  else s

(** val remap_sid : stmt_id -> stmt_id -> stmt_id -> stmt_id **)

let remap_sid old_sid new_sid sid =
  if Zarith_shim.z_eqb sid old_sid then new_sid else sid

(** val expand_prog :
    prog_stmts -> cfg_stmt -> stmt_id -> stmt_id -> stmt_id -> prog_stmts **)

let expand_prog p ts target_sid destr_sid vla_id =
  { st_id = destr_sid; st_labels = ts.st_labels; st_kind = (SKDestructor
    vla_id) } :: (map (clear_stmt_labels target_sid) p)

(** val expand_destructors_upstream :
    prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
    prog_stmts * stmt_id list **)

let expand_destructors_upstream p cases target_sid destr_sid vla_id =
  match lookup_stmt p target_sid with
  | Some ts -> ((expand_prog p ts target_sid destr_sid vla_id), cases)
  | None -> (p, cases)

(** val expand_destructors_verified :
    prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
    prog_stmts * stmt_id list **)

let expand_destructors_verified p cases target_sid destr_sid vla_id =
  match lookup_stmt p target_sid with
  | Some ts ->
    ((expand_prog p ts target_sid destr_sid vla_id),
      (map (remap_sid target_sid destr_sid) cases))
  | None -> (p, cases)

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type lval_offset =
| ONoOffset
| OField of field_id * bool * bool * bool * lval_offset
| OIndex of Zarith_shim.z * lval_offset

type lval =
| LVar of var_id * bool * lval_offset
| LMem of Zarith_shim.z * lval_offset

type access_kind =
| ARead
| AWrite

type mem_access = { ma_lval : lval; ma_kind : access_kind;
                    ma_val : Zarith_shim.z }

(** val may_overlap_offset : lval_offset -> lval_offset -> bool **)

let rec may_overlap_offset o1 o2 =
  match o1 with
  | ONoOffset -> true
  | OField (f1, s1, _, _, r1) ->
    (match o2 with
     | OField (f2, s2, _, _, r2) ->
       if (||) (negb s1) (negb s2)
       then true
       else (&&) (Zarith_shim.z_eqb f1 f2) (may_overlap_offset r1 r2)
     | _ -> true)
  | OIndex (_, r1) ->
    (match o2 with
     | OIndex (_, r2) -> may_overlap_offset r1 r2
     | _ -> true)

(** val offset_addr_taken : lval_offset -> bool **)

let rec offset_addr_taken = function
| ONoOffset -> false
| OField (_, is_s, fa, ufa, r) ->
  (||) ((||) fa ((&&) (negb is_s) ufa)) (offset_addr_taken r)
| OIndex (_, r) -> offset_addr_taken r

(** val may_overlap_lval_upstream : lval -> lval -> bool **)

let may_overlap_lval_upstream lv1 lv2 =
  match lv1 with
  | LVar (v1, va, o1) ->
    (match lv2 with
     | LVar (v2, _, o2) ->
       (&&) (Zarith_shim.z_eqb v1 v2) (may_overlap_offset o1 o2)
     | LMem (_, _) -> va)
  | LMem (_, _) ->
    (match lv2 with
     | LVar (_, va, _) -> va
     | LMem (_, _) -> true)

(** val may_overlap_lval_verified : lval -> lval -> bool **)

let may_overlap_lval_verified lv1 lv2 =
  match lv1 with
  | LVar (v1, va, o1) ->
    (match lv2 with
     | LVar (v2, _, o2) ->
       (&&) (Zarith_shim.z_eqb v1 v2) (may_overlap_offset o1 o2)
     | LMem (_, _) -> (||) va (offset_addr_taken o1))
  | LMem (_, _) ->
    (match lv2 with
     | LVar (_, va, o) -> (||) va (offset_addr_taken o)
     | LMem (_, _) -> true)

(** val is_write : access_kind -> bool **)

let is_write = function
| ARead -> false
| AWrite -> true

(** val has_unseq_conflict_fn :
    (lval -> lval -> bool) -> mem_access -> mem_access -> bool **)

let has_unseq_conflict_fn ov a1 a2 =
  (&&) ((||) (is_write a1.ma_kind) (is_write a2.ma_kind))
    (ov a1.ma_lval a2.ma_lval)

(** val has_unseq_conflict_upstream : mem_access -> mem_access -> bool **)

let has_unseq_conflict_upstream =
  has_unseq_conflict_fn may_overlap_lval_upstream

(** val has_unseq_conflict_verified : mem_access -> mem_access -> bool **)

let has_unseq_conflict_verified =
  has_unseq_conflict_fn may_overlap_lval_verified

type bit_field_desc = { bf_id : Zarith_shim.z; bf_off : Zarith_shim.z;
                        bf_width : Zarith_shim.z; bf_typ_bits : Zarith_shim.z;
                        bf_is_bitfield : bool; bf_volatile : bool;
                        bf_elem_bits : Zarith_shim.z;
                        bf_array_len : Zarith_shim.z }

type matched_offset =
| MField of Zarith_shim.z * bool
| MFieldIndex of Zarith_shim.z * Zarith_shim.z * bool

(** val offset_matches_upstream : Zarith_shim.z -> bit_field_desc -> bool **)

let offset_matches_upstream req_size f =
  Zarith_shim.z_eqb req_size f.bf_typ_bits

(** val offset_matches_verified : Zarith_shim.z -> bit_field_desc -> bool **)

let offset_matches_verified req_size f =
  if f.bf_is_bitfield
  then Zarith_shim.z_eqb req_size f.bf_width
  else Zarith_shim.z_eqb req_size f.bf_typ_bits

(** val find_offset_upstream :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let rec find_offset_upstream fields offset req_size =
  match fields with
  | [] -> None
  | f :: rest ->
    if Zarith_shim.z_leb (Zarith_shim.z_add f.bf_off f.bf_width) offset
    then find_offset_upstream rest offset req_size
    else let rem = Zarith_shim.z_sub offset f.bf_off in
         if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_array_len)
              (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_elem_bits)
         then let idx = Zarith_shim.z_fdiv rem f.bf_elem_bits in
              if (&&)
                   (Zarith_shim.z_eqb (Zarith_shim.z_fmod rem f.bf_elem_bits)
                     Zarith_shim.z_zero)
                   (Zarith_shim.z_eqb req_size f.bf_elem_bits)
              then Some (MFieldIndex (f.bf_id, idx, f.bf_volatile))
              else None
         else if (&&) (Zarith_shim.z_eqb rem Zarith_shim.z_zero)
                   (offset_matches_upstream req_size f)
              then Some (MField (f.bf_id, f.bf_volatile))
              else None

(** val find_offset_verified :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let rec find_offset_verified fields offset req_size =
  match fields with
  | [] -> None
  | f :: rest ->
    if (||) (Zarith_shim.z_ltb offset f.bf_off)
         (Zarith_shim.z_leb (Zarith_shim.z_add f.bf_off f.bf_width) offset)
    then find_offset_verified rest offset req_size
    else let rem = Zarith_shim.z_sub offset f.bf_off in
         if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_array_len)
              (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_elem_bits)
         then let idx = Zarith_shim.z_fdiv rem f.bf_elem_bits in
              if (&&)
                   ((&&)
                     ((&&)
                       ((&&)
                         (Zarith_shim.z_eqb
                           (Zarith_shim.z_fmod rem f.bf_elem_bits)
                           Zarith_shim.z_zero)
                         (Zarith_shim.z_leb Zarith_shim.z_zero idx))
                       (Zarith_shim.z_ltb idx f.bf_array_len))
                     (Zarith_shim.z_eqb req_size f.bf_elem_bits))
                   (Zarith_shim.z_leb (Zarith_shim.z_add rem req_size)
                     f.bf_width)
              then Some (MFieldIndex (f.bf_id, idx, f.bf_volatile))
              else find_offset_verified rest offset req_size
         else if (&&)
                   ((&&) (Zarith_shim.z_eqb rem Zarith_shim.z_zero)
                     (offset_matches_verified req_size f))
                   (Zarith_shim.z_leb req_size f.bf_width)
              then Some (MField (f.bf_id, f.bf_volatile))
              else find_offset_verified rest offset req_size

(** val align_up : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let align_up off align =
  if Zarith_shim.z_leb align Zarith_shim.z_zero
  then off
  else let m = Zarith_shim.z_fmod off align in
       if Zarith_shim.z_eqb m Zarith_shim.z_zero
       then off
       else Zarith_shim.z_add off (Zarith_shim.z_sub align m)

(** val struct_layout_acc :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    Zarith_shim.z * Zarith_shim.z **)

let rec struct_layout_acc cur_off cur_align = function
| [] -> ((align_up cur_off cur_align), cur_align)
| p :: rest ->
  let (sz, al) = p in
  let a = Zarith_shim.z_max Zarith_shim.z_one al in
  let off' = align_up cur_off a in
  struct_layout_acc (Zarith_shim.z_add off' sz)
    (Zarith_shim.z_max cur_align a) rest

(** val struct_size_aligned :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z * Zarith_shim.z **)

let struct_size_aligned fields =
  struct_layout_acc Zarith_shim.z_zero Zarith_shim.z_one fields

type sg_status = { sg_is_root : bool; sg_root : node_id }

type sg_state = node_id -> sg_status

(** val sg_upd : sg_state -> node_id -> sg_status -> sg_state **)

let sg_upd st v s x =
  if Zarith_shim.z_eqb x v then s else st x

(** val has_diff_pred_root : cfg_edge list -> sg_state -> node_id -> bool **)

let rec has_diff_pred_root edges st v =
  match edges with
  | [] -> false
  | c :: rest ->
    let (u, w) = c in
    (||)
      ((&&) (Zarith_shim.z_eqb w v)
        (negb (Zarith_shim.z_eqb (st u).sg_root (st v).sg_root)))
      (has_diff_pred_root rest st v)

(** val sg_update_vertex :
    cfg_edge list -> sg_state -> node_id -> sg_state * bool **)

let sg_update_vertex edges st v =
  if (&&) (negb (st v).sg_is_root) (has_diff_pred_root edges st v)
  then ((sg_upd st v { sg_is_root = true; sg_root = v }), true)
  else (st, false)

(** val sg_pass :
    cfg_edge list -> node_id list -> sg_state -> sg_state * bool **)

let rec sg_pass edges order st =
  match order with
  | [] -> (st, false)
  | v :: rest ->
    let (st1, ch1) = sg_update_vertex edges st v in
    let (st2, ch2) = sg_pass edges rest st1 in (st2, ((||) ch1 ch2))

(** val service_graph_compute_upstream :
    cfg_edge list -> node_id list -> sg_state -> sg_state **)

let service_graph_compute_upstream edges order init =
  fst (sg_pass edges order init)

(** val sg_fixpoint :
    int -> cfg_edge list -> node_id list -> sg_state -> sg_state **)

let rec sg_fixpoint fuel edges order st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> st)
    (fun fuel' ->
    let (st', changed) = sg_pass edges order st in
    if changed then sg_fixpoint fuel' edges order st' else st')
    fuel

(** val service_graph_compute_verified :
    cfg_edge list -> node_id list -> sg_state -> sg_state **)

let service_graph_compute_verified edges order init =
  sg_fixpoint (Stdlib.succ (length order)) edges order init

type exn_ty = Zarith_shim.z

type handler_lbl = Zarith_shim.z

(** val tY_EXN_STRUCT : exn_ty **)

let tY_EXN_STRUCT =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val lBL_RET : handler_lbl **)

let lBL_RET =
  Zarith_shim.z_zero

type catch_frame = { cf_typed : (exn_ty * handler_lbl) list;
                     cf_catch_all : handler_lbl option }

type handler_stack = catch_frame list

type throw_stmt =
| ThrowVal of exn_ty
| ThrowRethrow

(** val assoc_exn :
    exn_ty -> (exn_ty * handler_lbl) list -> handler_lbl option **)

let rec assoc_exn ty = function
| [] -> None
| p :: rest ->
  let (t, lbl) = p in
  if Zarith_shim.z_eqb ty t then Some lbl else assoc_exn ty rest

(** val flat_typed_lookup : exn_ty -> handler_stack -> handler_lbl option **)

let rec flat_typed_lookup ty = function
| [] -> None
| f :: rest ->
  (match assoc_exn ty f.cf_typed with
   | Some lbl -> Some lbl
   | None -> flat_typed_lookup ty rest)

(** val innermost_catch_all : handler_stack -> handler_lbl option **)

let rec innermost_catch_all = function
| [] -> None
| f :: rest ->
  (match f.cf_catch_all with
   | Some lbl -> Some lbl
   | None -> innermost_catch_all rest)

(** val exn_dispatch_upstream :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let exn_dispatch_upstream stack _ th =
  let lookup_ty =
    match th with
    | ThrowVal t -> t
    | ThrowRethrow -> tY_EXN_STRUCT
  in
  (match flat_typed_lookup lookup_ty stack with
   | Some lbl -> lbl
   | None ->
     (match innermost_catch_all stack with
      | Some lbl -> lbl
      | None -> lBL_RET))

(** val effective_exn_ty : exn_ty -> throw_stmt -> exn_ty **)

let effective_exn_ty active_ty = function
| ThrowVal t -> t
| ThrowRethrow -> active_ty

(** val exn_dispatch_stack : handler_stack -> exn_ty -> handler_lbl **)

let rec exn_dispatch_stack stack eff_ty =
  match stack with
  | [] -> lBL_RET
  | f :: rest ->
    (match assoc_exn eff_ty f.cf_typed with
     | Some lbl -> lbl
     | None ->
       (match f.cf_catch_all with
        | Some lbl -> lbl
        | None -> exn_dispatch_stack rest eff_ty))

(** val exn_dispatch_verified :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let exn_dispatch_verified stack active_ty th =
  exn_dispatch_stack stack (effective_exn_ty active_ty th)

type dep_zone =
| DepZone of zone
| DepTop

(** val dep_zone_join : dep_zone -> dep_zone -> dep_zone **)

let dep_zone_join d1 d2 =
  match d1 with
  | DepZone z1 ->
    (match d2 with
     | DepZone z2 -> DepZone (app z1 z2)
     | DepTop -> DepTop)
  | DepTop -> DepTop

type dep_summary = { ds_zone : dep_zone; ds_alloc : bool }

(** val dep_empty : dep_summary **)

let dep_empty =
  { ds_zone = (DepZone []); ds_alloc = false }

(** val dep_join : dep_summary -> dep_summary -> dep_summary **)

let dep_join d1 d2 =
  { ds_zone = (dep_zone_join d1.ds_zone d2.ds_zone); ds_alloc =
    ((||) d1.ds_alloc d2.ds_alloc) }

type logic_label =
| LHere
| LPre
| LPost
| LOld
| LStmt of Zarith_shim.z

type acsl_term =
| ATConst of Zarith_shim.z
| ATLval of loc_id * Zarith_shim.z
| ATAdd of acsl_term * acsl_term
| ATApp of logic_label list * acsl_term_list
and acsl_term_list =
| ATNil
| ATCons of acsl_term * acsl_term_list

type acsl_pred =
| APEq of acsl_term * acsl_term
| APAnd of acsl_pred * acsl_pred
| APValid of logic_label * acsl_term

(** val logic_deps_term_upstream : acsl_term -> dep_summary **)

let rec logic_deps_term_upstream = function
| ATConst _ -> dep_empty
| ATLval (b, off) ->
  { ds_zone = (DepZone ({ br_base = b; br_lo = off; br_hi =
    (Zarith_shim.z_add off Zarith_shim.z_one) } :: [])); ds_alloc = false }
| ATAdd (t1, t2) ->
  dep_join (logic_deps_term_upstream t1) (logic_deps_term_upstream t2)
| ATApp (_, args) -> logic_deps_terms_upstream args

(** val logic_deps_terms_upstream : acsl_term_list -> dep_summary **)

and logic_deps_terms_upstream = function
| ATNil -> dep_empty
| ATCons (h, r) ->
  dep_join (logic_deps_term_upstream h) (logic_deps_terms_upstream r)

(** val logic_deps_pred_upstream : acsl_pred -> dep_summary **)

let rec logic_deps_pred_upstream = function
| APEq (t1, t2) ->
  dep_join (logic_deps_term_upstream t1) (logic_deps_term_upstream t2)
| APAnd (p1, p2) ->
  dep_join (logic_deps_pred_upstream p1) (logic_deps_pred_upstream p2)
| APValid (_, ptr) -> logic_deps_term_upstream ptr

(** val logic_deps_term_verified : acsl_term -> dep_summary **)

let rec logic_deps_term_verified = function
| ATConst _ -> dep_empty
| ATLval (b, off) ->
  { ds_zone = (DepZone ({ br_base = b; br_lo = off; br_hi =
    (Zarith_shim.z_add off Zarith_shim.z_one) } :: [])); ds_alloc = false }
| ATAdd (t1, t2) ->
  dep_join (logic_deps_term_verified t1) (logic_deps_term_verified t2)
| ATApp (lbls, args) ->
  (match lbls with
   | [] -> logic_deps_terms_verified args
   | _ :: _ -> { ds_zone = DepTop; ds_alloc = true })

(** val logic_deps_terms_verified : acsl_term_list -> dep_summary **)

and logic_deps_terms_verified = function
| ATNil -> dep_empty
| ATCons (h, r) ->
  dep_join (logic_deps_term_verified h) (logic_deps_terms_verified r)

(** val logic_deps_pred_verified : acsl_pred -> dep_summary **)

let rec logic_deps_pred_verified = function
| APEq (t1, t2) ->
  dep_join (logic_deps_term_verified t1) (logic_deps_term_verified t2)
| APAnd (p1, p2) ->
  dep_join (logic_deps_pred_verified p1) (logic_deps_pred_verified p2)
| APValid (_, ptr) ->
  dep_join (logic_deps_term_verified ptr) { ds_zone = (DepZone []); ds_alloc =
    true }

(** val loop_annot_target_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let loop_annot_target_upstream _ = function
| [] -> KErr KErrCrash
| b :: _ -> KOk b

(** val loop_annot_target_verified :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let loop_annot_target_verified loop_sid = function
| [] -> KOk loop_sid
| b :: _ -> KOk b

(** val resolve_contract_label_upstream :
    bool -> logic_label -> logic_label ksa_res **)

let resolve_contract_label_upstream _ lbl = match lbl with
| LPre -> KErr KErrCrash
| LPost -> KErr KErrCrash
| _ -> KOk lbl

(** val resolve_contract_label_verified :
    bool -> logic_label -> logic_label ksa_res **)

let resolve_contract_label_verified in_ensures = function
| LPre -> KOk LOld
| LPost -> KOk (if in_ensures then LHere else LPost)
| x -> KOk x

type fc_typ =
| FCVoid
| FCInt of c_int_kind
| FCPtr of fc_typ

(** val c_int_kind_eqb : c_int_kind -> c_int_kind -> bool **)

let c_int_kind_eqb k1 k2 =
  match k1 with
  | CIKBool -> (match k2 with
                | CIKBool -> true
                | _ -> false)
  | CIKChar -> (match k2 with
                | CIKChar -> true
                | _ -> false)
  | CIKSChar -> (match k2 with
                 | CIKSChar -> true
                 | _ -> false)
  | CIKUChar -> (match k2 with
                 | CIKUChar -> true
                 | _ -> false)
  | CIKShort -> (match k2 with
                 | CIKShort -> true
                 | _ -> false)
  | CIKUShort -> (match k2 with
                  | CIKUShort -> true
                  | _ -> false)
  | CIKInt -> (match k2 with
               | CIKInt -> true
               | _ -> false)
  | CIKUInt -> (match k2 with
                | CIKUInt -> true
                | _ -> false)
  | CIKLong -> (match k2 with
                | CIKLong -> true
                | _ -> false)
  | CIKULong -> (match k2 with
                 | CIKULong -> true
                 | _ -> false)
  | CIKLongLong -> (match k2 with
                    | CIKLongLong -> true
                    | _ -> false)
  | CIKULongLong -> (match k2 with
                     | CIKULongLong -> true
                     | _ -> false)
  | CIKInt128 -> (match k2 with
                  | CIKInt128 -> true
                  | _ -> false)
  | CIKUInt128 -> (match k2 with
                   | CIKUInt128 -> true
                   | _ -> false)

(** val fc_typ_eqb : fc_typ -> fc_typ -> bool **)

let rec fc_typ_eqb t1 t2 =
  match t1 with
  | FCVoid -> (match t2 with
               | FCVoid -> true
               | _ -> false)
  | FCInt k1 -> (match t2 with
                 | FCInt k2 -> c_int_kind_eqb k1 k2
                 | _ -> false)
  | FCPtr u1 -> (match t2 with
                 | FCPtr u2 -> fc_typ_eqb u1 u2
                 | _ -> false)

type fc_expr =
| FCEConst of c_int_kind * Zarith_shim.z
| FCEVar of Zarith_shim.z
| FCEAdd of fc_expr * fc_expr
| FCEDeref of fc_expr

type fc_stmt =
| FCSAssign of Zarith_shim.z * fc_expr
| FCSSeq of fc_stmt * fc_stmt
| FCSReturn of fc_expr option

type fc_env = (Zarith_shim.z * fc_typ) list

(** val fc_env_lookup : fc_env -> Zarith_shim.z -> fc_typ option **)

let rec fc_env_lookup env vid =
  match env with
  | [] -> None
  | p :: rest ->
    let (x, t) = p in
    if Zarith_shim.z_eqb x vid then Some t else fc_env_lookup rest vid

(** val filecheck_expr : fc_env -> fc_expr -> fc_typ option **)

let rec filecheck_expr env = function
| FCEConst (k, v) -> if c_int_in_range k v then Some (FCInt k) else None
| FCEVar vid -> fc_env_lookup env vid
| FCEAdd (e1, e2) ->
  (match filecheck_expr env e1 with
   | Some f ->
     (match f with
      | FCInt k1 ->
        (match filecheck_expr env e2 with
         | Some f0 ->
           (match f0 with
            | FCInt k2 ->
              if c_int_kind_eqb k1 k2
              then Some (FCInt (c_int_promote k1))
              else None
            | _ -> None)
         | None -> None)
      | _ -> None)
   | None -> None)
| FCEDeref e1 ->
  (match filecheck_expr env e1 with
   | Some f -> (match f with
                | FCPtr t -> Some t
                | _ -> None)
   | None -> None)

(** val filecheck_stmt : fc_env -> fc_typ -> fc_stmt -> bool **)

let rec filecheck_stmt env ret_ty = function
| FCSAssign (vid, e) ->
  (match fc_env_lookup env vid with
   | Some tv ->
     (match filecheck_expr env e with
      | Some te -> fc_typ_eqb tv te
      | None -> false)
   | None -> false)
| FCSSeq (s1, s2) ->
  (&&) (filecheck_stmt env ret_ty s1) (filecheck_stmt env ret_ty s2)
| FCSReturn e0 ->
  (match e0 with
   | Some e ->
     (match filecheck_expr env e with
      | Some te -> fc_typ_eqb ret_ty te
      | None -> false)
   | None -> fc_typ_eqb ret_ty FCVoid)

type c_stmt =
| CSAssign of Zarith_shim.z
| CSBreak
| CSGoto of Zarith_shim.z
| CSBlock of c_block
| CSIf of Zarith_shim.z * c_block * c_block
| CSIfGhostElse of Zarith_shim.z * c_block * c_block
| CSLoop of bool * Zarith_shim.z * c_block
and c_block =
| CBNil
| CBCons of c_stmt * c_block

(** val block_has_dangling_else_upstream : c_block -> bool **)

let rec block_has_dangling_else_upstream = function
| CBNil -> false
| CBCons (s, rest) ->
  (match rest with
   | CBNil -> stmt_has_dangling_else_upstream s
   | CBCons (_, _) -> false)

(** val stmt_has_dangling_else_upstream : c_stmt -> bool **)

and stmt_has_dangling_else_upstream = function
| CSBlock blk -> block_has_dangling_else_upstream blk
| CSIf (_, t, e) ->
  (match t with
   | CBNil -> true
   | CBCons (s0, rest) ->
     (match s0 with
      | CSGoto _ ->
        (match rest with
         | CBNil -> true
         | CBCons (_, _) ->
           (match e with
            | CBNil -> true
            | CBCons (s2, rest1) ->
              (match s2 with
               | CSGoto _ ->
                 (match rest1 with
                  | CBNil -> true
                  | CBCons (_, _) -> block_has_dangling_else_upstream e)
               | _ -> block_has_dangling_else_upstream e)))
      | _ ->
        (match e with
         | CBNil -> true
         | CBCons (s1, rest0) ->
           (match s1 with
            | CSGoto _ ->
              (match rest0 with
               | CBNil -> true
               | CBCons (_, _) -> block_has_dangling_else_upstream e)
            | _ -> block_has_dangling_else_upstream e))))
| CSIfGhostElse (_, _, _) -> true
| _ -> false

(** val block_has_dangling_else : c_block -> bool **)

let rec block_has_dangling_else = function
| CBNil -> false
| CBCons (s, rest) ->
  (match rest with
   | CBNil -> stmt_has_dangling_else s
   | CBCons (_, _) -> false)

(** val stmt_has_dangling_else : c_stmt -> bool **)

and stmt_has_dangling_else = function
| CSBlock blk -> block_has_dangling_else blk
| CSIf (_, t, e) ->
  (match t with
   | CBNil -> true
   | CBCons (s0, rest) ->
     (match s0 with
      | CSGoto _ ->
        (match rest with
         | CBNil -> true
         | CBCons (_, _) ->
           (match e with
            | CBNil -> true
            | CBCons (s2, rest1) ->
              (match s2 with
               | CSGoto _ ->
                 (match rest1 with
                  | CBNil -> true
                  | CBCons (_, _) -> block_has_dangling_else e)
               | _ -> block_has_dangling_else e)))
      | _ ->
        (match e with
         | CBNil -> true
         | CBCons (s1, rest0) ->
           (match s1 with
            | CSGoto _ ->
              (match rest0 with
               | CBNil -> true
               | CBCons (_, _) -> block_has_dangling_else e)
            | _ -> block_has_dangling_else e))))
| CSIfGhostElse (_, _, _) -> true
| CSLoop (_, _, body) -> block_has_dangling_else body
| _ -> false

type c_tok =
| CTAssign of Zarith_shim.z
| CTBreak
| CTGoto of Zarith_shim.z
| CTLBrace
| CTRBrace
| CTIf of Zarith_shim.z
| CTElse
| CTGhostElse
| CTLoop of bool * Zarith_shim.z

(** val print_c_stmt_with : (c_block -> bool) -> c_stmt -> c_tok list **)

let rec print_c_stmt_with de_fn = function
| CSAssign v -> (CTAssign v) :: []
| CSBreak -> CTBreak :: []
| CSGoto l -> (CTGoto l) :: []
| CSBlock blk ->
  CTLBrace :: (app (print_c_stmts_with de_fn blk) (CTRBrace :: []))
| CSIf (c, t, e) ->
  (match e with
   | CBNil -> (CTIf c) :: (print_c_branch_with de_fn false t)
   | CBCons (_, _) ->
     (CTIf
       c) :: (app (print_c_branch_with de_fn true t)
               (app (CTElse :: []) (print_c_branch_with de_fn false e))))
| CSIfGhostElse (c, t, ge) ->
  (CTIf
    c) :: (app (print_c_branch_with de_fn true t)
            (app (CTGhostElse :: []) (print_c_branch_with de_fn false ge)))
| CSLoop (is_for, c, body) ->
  (CTLoop (is_for, c)) :: (print_c_branch_with de_fn false body)

(** val print_c_stmts_with : (c_block -> bool) -> c_block -> c_tok list **)

and print_c_stmts_with de_fn = function
| CBNil -> []
| CBCons (s, rest) ->
  app (print_c_stmt_with de_fn s) (print_c_stmts_with de_fn rest)

(** val print_c_branch_with :
    (c_block -> bool) -> bool -> c_block -> c_tok list **)

and print_c_branch_with de_fn in_then = function
| CBNil -> CTLBrace :: (CTRBrace :: [])
| CBCons (s1, rest) ->
  (match rest with
   | CBNil ->
     (match s1 with
      | CSBlock b ->
        CTLBrace :: (CTLBrace :: (app (print_c_stmts_with de_fn b)
                                   (CTRBrace :: (CTRBrace :: []))))
      | _ ->
        if in_then
        then if de_fn (CBCons (s1, CBNil))
             then CTLBrace :: (app (print_c_stmt_with de_fn s1)
                                (CTRBrace :: []))
             else print_c_stmt_with de_fn s1
        else print_c_stmt_with de_fn s1)
   | CBCons (s2, sr) ->
     CTLBrace :: (app (print_c_stmt_with de_fn s1)
                   (app (print_c_stmt_with de_fn s2)
                     (app (print_c_stmts_with de_fn sr) (CTRBrace :: [])))))

(** val print_c_stmt : c_stmt -> c_tok list **)

let print_c_stmt s =
  print_c_stmt_with block_has_dangling_else s

(** val print_c_stmt_upstream : c_stmt -> c_tok list **)

let print_c_stmt_upstream s =
  print_c_stmt_with block_has_dangling_else_upstream s

(** val parse_c_stmt_k :
    int -> c_tok list -> (c_stmt * c_tok list) ksa_res **)

let rec parse_c_stmt_k fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KErr KErrSyntax
    | c0 :: rest ->
      (match c0 with
       | CTAssign v -> KOk ((CSAssign v), rest)
       | CTBreak -> KOk (CSBreak, rest)
       | CTGoto l -> KOk ((CSGoto l), rest)
       | CTLBrace ->
         (match parse_c_stmts_k n0 rest with
          | KOk p -> let (blk, r1) = p in KOk ((CSBlock blk), r1)
          | KErr e -> KErr e)
       | CTIf c ->
         (match parse_c_branch_k n0 rest with
          | KOk p ->
            let (t, r1) = p in
            (match r1 with
             | [] -> KOk ((CSIf (c, t, CBNil)), r1)
             | c1 :: r2 ->
               (match c1 with
                | CTElse ->
                  (match parse_c_branch_k n0 r2 with
                   | KOk p0 -> let (e, r3) = p0 in KOk ((CSIf (c, t, e)), r3)
                   | KErr err -> KErr err)
                | CTGhostElse ->
                  (match parse_c_branch_k n0 r2 with
                   | KOk p0 ->
                     let (ge, r3) = p0 in KOk ((CSIfGhostElse (c, t, ge)), r3)
                   | KErr err -> KErr err)
                | _ -> KOk ((CSIf (c, t, CBNil)), r1)))
          | KErr err -> KErr err)
       | CTLoop (is_for, c) ->
         (match parse_c_branch_k n0 rest with
          | KOk p ->
            let (body, r1) = p in KOk ((CSLoop (is_for, c, body)), r1)
          | KErr e -> KErr e)
       | _ -> KErr KErrSyntax))
    fuel

(** val parse_c_branch_k :
    int -> c_tok list -> (c_block * c_tok list) ksa_res **)

and parse_c_branch_k fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] ->
      (match parse_c_stmt_k n0 ts with
       | KOk p -> let (s, r1) = p in KOk ((CBCons (s, CBNil)), r1)
       | KErr err -> KErr err)
    | c :: rest ->
      (match c with
       | CTLBrace -> parse_c_stmts_k n0 rest
       | _ ->
         (match parse_c_stmt_k n0 ts with
          | KOk p -> let (s, r1) = p in KOk ((CBCons (s, CBNil)), r1)
          | KErr err -> KErr err)))
    fuel

(** val parse_c_stmts_k :
    int -> c_tok list -> (c_block * c_tok list) ksa_res **)

and parse_c_stmts_k fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] ->
      (match parse_c_stmt_k n0 ts with
       | KOk p ->
         let (s, r1) = p in
         (match parse_c_stmts_k n0 r1 with
          | KOk p0 -> let (blk, r2) = p0 in KOk ((CBCons (s, blk)), r2)
          | KErr err -> KErr err)
       | KErr err -> KErr err)
    | c :: rest ->
      (match c with
       | CTRBrace -> KOk (CBNil, rest)
       | _ ->
         (match parse_c_stmt_k n0 ts with
          | KOk p ->
            let (s, r1) = p in
            (match parse_c_stmts_k n0 r1 with
             | KOk p0 -> let (blk, r2) = p0 in KOk ((CBCons (s, blk)), r2)
             | KErr err -> KErr err)
          | KErr err -> KErr err)))
    fuel

(** val parse_c_stmt : c_tok list -> c_stmt ksa_res **)

let parse_c_stmt ts =
  match parse_c_stmt_k
          ((+) (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))) (length ts))
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))
          ts with
  | KOk p ->
    let (s, l) = p in (match l with
                       | [] -> KOk s
                       | _ :: _ -> KErr KErrSyntax)
  | KErr e -> KErr e

type ltype =
| LTInt
| LTInteger
| LTReal
| LTBool
| LTSet

(** val ltype_eqb : ltype -> ltype -> bool **)

let ltype_eqb t1 t2 =
  match t1 with
  | LTInt -> (match t2 with
              | LTInt -> true
              | _ -> false)
  | LTInteger -> (match t2 with
                  | LTInteger -> true
                  | _ -> false)
  | LTReal -> (match t2 with
               | LTReal -> true
               | _ -> false)
  | LTBool -> (match t2 with
               | LTBool -> true
               | _ -> false)
  | LTSet -> (match t2 with
              | LTSet -> true
              | _ -> false)

(** val is_plain_arithmetic : ltype -> bool **)

let is_plain_arithmetic = function
| LTBool -> false
| LTSet -> false
| _ -> true

(** val is_plain_integral : ltype -> bool **)

let is_plain_integral = function
| LTInt -> true
| LTInteger -> true
| _ -> false

(** val no_op_coerce_upstream : ltype -> ltype -> bool **)

let no_op_coerce_upstream ty t_ty =
  match ty with
  | LTInt -> false
  | LTInteger -> is_plain_integral t_ty
  | LTReal -> is_plain_arithmetic t_ty
  | LTBool -> ltype_eqb t_ty LTBool
  | LTSet -> true

(** val should_print_coerce_upstream : bool -> ltype -> ltype -> bool **)

let should_print_coerce_upstream dbg ty t_ty =
  (||) (negb (no_op_coerce_upstream ty t_ty)) dbg

(** val should_print_coerce : bool -> ltype -> ltype -> bool **)

let should_print_coerce dbg ty t_ty =
  (||) (negb (ltype_eqb ty t_ty)) dbg

type lt_binop =
| LBAdd
| LBDiv
| LBBitOr

type lterm =
| LTConst of Zarith_shim.z
| LTVar of Zarith_shim.z * ltype
| LTBin of lt_binop * lterm * lterm
| LTApp of bool * Zarith_shim.z * lterm
| LTCoerce of ltype * lterm

(** val lterm_type : lterm -> ltype **)

let rec lterm_type = function
| LTVar (_, ty) -> ty
| LTBin (op, e1, e2) ->
  (match op with
   | LBBitOr -> LTInteger
   | _ ->
     if (||) (ltype_eqb (lterm_type e1) LTReal)
          (ltype_eqb (lterm_type e2) LTReal)
     then LTReal
     else LTInteger)
| LTCoerce (ty, _) -> ty
| _ -> LTInteger

(** val lterm_well_typed : lterm -> bool **)

let rec lterm_well_typed = function
| LTConst _ -> true
| LTVar (_, ty) -> is_plain_arithmetic ty
| LTBin (op, e1, e2) ->
  (match op with
   | LBBitOr ->
     (&&)
       ((&&) ((&&) (lterm_well_typed e1) (lterm_well_typed e2))
         (is_plain_integral (lterm_type e1)))
       (is_plain_integral (lterm_type e2))
   | _ ->
     (&&)
       ((&&) ((&&) (lterm_well_typed e1) (lterm_well_typed e2))
         (is_plain_arithmetic (lterm_type e1)))
       (is_plain_arithmetic (lterm_type e2)))
| LTApp (_, _, arg) ->
  (&&) (lterm_well_typed arg) (is_plain_arithmetic (lterm_type arg))
| LTCoerce (ty, e) ->
  (&&) ((&&) (lterm_well_typed e) (is_plain_arithmetic ty))
    (is_plain_arithmetic (lterm_type e))

(** val rat_add :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) ->
    Zarith_shim.z * Zarith_shim.z **)

let rat_add a b =
  let (n1, d1) = a in
  let (n2, d2) = b in
  ((Zarith_shim.z_add (Zarith_shim.z_mul n1 d2) (Zarith_shim.z_mul n2 d1)),
  (Zarith_shim.z_mul d1 d2))

(** val rat_div :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) ->
    Zarith_shim.z * Zarith_shim.z **)

let rat_div a b =
  let (n1, d1) = a in
  let (n2, d2) = b in
  if Zarith_shim.z_eqb n2 Zarith_shim.z_zero
  then (Zarith_shim.z_zero, Zarith_shim.z_one)
  else if Zarith_shim.z_ltb n2 Zarith_shim.z_zero
       then ((Zarith_shim.z_opp (Zarith_shim.z_mul n1 d2)),
              (Zarith_shim.z_opp (Zarith_shim.z_mul d1 n2)))
       else ((Zarith_shim.z_mul n1 d2), (Zarith_shim.z_mul d1 n2))

(** val eval_lterm :
    (Zarith_shim.z -> Zarith_shim.z) -> lterm -> Zarith_shim.z * Zarith_shim.z **)

let rec eval_lterm env = function
| LTConst v -> (v, Zarith_shim.z_one)
| LTVar (id, _) -> ((env id), Zarith_shim.z_one)
| LTBin (op, e1, e2) ->
  (match op with
   | LBAdd -> rat_add (eval_lterm env e1) (eval_lterm env e2)
   | LBDiv ->
     let v1 = eval_lterm env e1 in
     let v2 = eval_lterm env e2 in
     if (||) (ltype_eqb (lterm_type e1) LTReal)
          (ltype_eqb (lterm_type e2) LTReal)
     then rat_div v1 v2
     else if Zarith_shim.z_eqb (fst v2) Zarith_shim.z_zero
          then (Zarith_shim.z_zero, Zarith_shim.z_one)
          else ((Zarith_shim.z_quot (fst v1) (fst v2)), Zarith_shim.z_one)
   | LBBitOr ->
     ((Zarith_shim.z_lor (fst (eval_lterm env e1)) (fst (eval_lterm env e2))),
       Zarith_shim.z_one))
| LTApp (overloaded, fn, arg) ->
  if overloaded
  then if Zarith_shim.z_eqb fn Zarith_shim.z_one
       then (match lterm_type arg with
             | LTReal ->
               ((Zarith_shim.z_2p Zarith_shim.z_one), Zarith_shim.z_one)
             | _ -> (Zarith_shim.z_one, Zarith_shim.z_one))
       else (match lterm_type arg with
             | LTInt ->
               ((Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 Zarith_shim.z_one))), Zarith_shim.z_one)
             | LTInteger ->
               ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p Zarith_shim.z_one)))), Zarith_shim.z_one)
             | _ ->
               ((Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))), Zarith_shim.z_one))
  else eval_lterm env arg
| LTCoerce (_, e) -> eval_lterm env e

(** val lPREC_ATOM : Zarith_shim.z **)

let lPREC_ATOM =
  Zarith_shim.z_zero

(** val lPREC_CAST : Zarith_shim.z **)

let lPREC_CAST =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val lPREC_DIV : Zarith_shim.z **)

let lPREC_DIV =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lPREC_ADD : Zarith_shim.z **)

let lPREC_ADD =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val lPREC_COMP : Zarith_shim.z **)

let lPREC_COMP =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val lPREC_BITOR : Zarith_shim.z **)

let lPREC_BITOR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val lPREC_MAX : Zarith_shim.z **)

let lPREC_MAX =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val lt_binop_prec : lt_binop -> Zarith_shim.z **)

let lt_binop_prec = function
| LBAdd -> lPREC_ADD
| LBDiv -> lPREC_DIV
| LBBitOr -> lPREC_BITOR

(** val lterm_prec : lterm -> Zarith_shim.z **)

let lterm_prec = function
| LTBin (op, _, _) -> lt_binop_prec op
| LTCoerce (_, _) -> lPREC_CAST
| _ -> lPREC_ATOM

(** val lterm_printed_prec : bool -> lterm -> Zarith_shim.z **)

let rec lterm_printed_prec dbg t = match t with
| LTCoerce (ty, e) ->
  if should_print_coerce dbg ty (lterm_type e)
  then lPREC_CAST
  else lterm_printed_prec dbg e
| _ -> lterm_prec t

(** val tcast_prec_upstream : lterm -> Zarith_shim.z **)

let tcast_prec_upstream e =
  Zarith_shim.z_add (lterm_prec e) Zarith_shim.z_one

type lt_tok =
| LTTConst of Zarith_shim.z
| LTTVar of Zarith_shim.z
| LTTApp of bool * Zarith_shim.z
| LTTCast of ltype
| LTTBin of lt_binop
| LTTLParen
| LTTRParen

(** val wrap_lt_parens : bool -> lt_tok list -> lt_tok list **)

let wrap_lt_parens need ts =
  if need then app (LTTLParen :: []) (app ts (LTTRParen :: [])) else ts

(** val print_lterm_raw : bool -> lterm -> lt_tok list **)

let rec print_lterm_raw dbg = function
| LTConst v -> (LTTConst v) :: []
| LTVar (id, _) -> (LTTVar id) :: []
| LTBin (op, e1, e2) ->
  let p = lt_binop_prec op in
  app
    (wrap_lt_parens
      (Zarith_shim.z_leb (Zarith_shim.z_add p Zarith_shim.z_one)
        (lterm_printed_prec dbg e1))
      (print_lterm_raw dbg e1))
    (app ((LTTBin op) :: [])
      (wrap_lt_parens (Zarith_shim.z_leb p (lterm_printed_prec dbg e2))
        (print_lterm_raw dbg e2)))
| LTApp (ov, fn, arg) ->
  app ((LTTApp (ov, fn)) :: (LTTLParen :: []))
    (app (print_lterm_raw dbg arg) (LTTRParen :: []))
| LTCoerce (ty, e) ->
  if should_print_coerce dbg ty (lterm_type e)
  then (LTTCast
         ty) :: (wrap_lt_parens
                  (Zarith_shim.z_leb
                    (Zarith_shim.z_add lPREC_CAST Zarith_shim.z_one)
                    (lterm_printed_prec dbg e))
                  (print_lterm_raw dbg e))
  else print_lterm_raw dbg e

(** val print_lterm_upstream_raw : bool -> lterm -> lt_tok list **)

let rec print_lterm_upstream_raw dbg = function
| LTConst v -> (LTTConst v) :: []
| LTVar (id, _) -> (LTTVar id) :: []
| LTBin (op, e1, e2) ->
  let p = lt_binop_prec op in
  app
    (wrap_lt_parens
      (Zarith_shim.z_leb (Zarith_shim.z_add p Zarith_shim.z_one)
        (lterm_prec e1))
      (print_lterm_upstream_raw dbg e1))
    (app ((LTTBin op) :: [])
      (wrap_lt_parens (Zarith_shim.z_leb p (lterm_prec e2))
        (print_lterm_upstream_raw dbg e2)))
| LTApp (ov, fn, arg) ->
  app ((LTTApp (ov, fn)) :: (LTTLParen :: []))
    (app (print_lterm_upstream_raw dbg arg) (LTTRParen :: []))
| LTCoerce (ty, e) ->
  if should_print_coerce_upstream dbg ty (lterm_type e)
  then (LTTCast
         ty) :: (wrap_lt_parens
                  (Zarith_shim.z_leb (tcast_prec_upstream e) (lterm_prec e))
                  (print_lterm_upstream_raw dbg e))
  else print_lterm_upstream_raw dbg e

(** val parse_lterm_prec :
    (Zarith_shim.z -> ltype) -> int -> Zarith_shim.z -> lt_tok list ->
    (lterm * lt_tok list) ksa_res **)

let rec parse_lterm_prec ty_env fuel max_prec ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match parse_lterm_primary ty_env n0 ts with
    | KOk p ->
      let (lhs, r1) = p in parse_lterm_infix ty_env n0 max_prec lhs r1
    | KErr e -> KErr e)
    fuel

(** val parse_lterm_primary :
    (Zarith_shim.z -> ltype) -> int -> lt_tok list -> (lterm * lt_tok list)
    ksa_res **)

and parse_lterm_primary ty_env fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KErr KErrSyntax
    | l :: rest ->
      (match l with
       | LTTConst v -> KOk ((LTConst v), rest)
       | LTTVar id -> KOk ((LTVar (id, (ty_env id))), rest)
       | LTTApp (ov, fn) ->
         (match rest with
          | [] -> KErr KErrSyntax
          | l0 :: rest0 ->
            (match l0 with
             | LTTLParen ->
               (match parse_lterm_prec ty_env n0 lPREC_MAX rest0 with
                | KOk p ->
                  let (arg, l1) = p in
                  (match l1 with
                   | [] -> KErr KErrSyntax
                   | l2 :: r1 ->
                     (match l2 with
                      | LTTRParen -> KOk ((LTApp (ov, fn, arg)), r1)
                      | _ -> KErr KErrSyntax))
                | KErr e -> KErr e)
             | _ -> KErr KErrSyntax))
       | LTTCast ty ->
         (match parse_lterm_prec ty_env n0 lPREC_CAST rest with
          | KOk p -> let (e, r1) = p in KOk ((LTCoerce (ty, e)), r1)
          | KErr e -> KErr e)
       | LTTLParen ->
         (match parse_lterm_prec ty_env n0 lPREC_MAX rest with
          | KOk p ->
            let (e, l0) = p in
            (match l0 with
             | [] -> KErr KErrSyntax
             | l1 :: r1 ->
               (match l1 with
                | LTTRParen -> KOk (e, r1)
                | _ -> KErr KErrSyntax))
          | KErr e -> KErr e)
       | _ -> KErr KErrSyntax))
    fuel

(** val parse_lterm_infix :
    (Zarith_shim.z -> ltype) -> int -> Zarith_shim.z -> lterm -> lt_tok list
    -> (lterm * lt_tok list) ksa_res **)

and parse_lterm_infix ty_env fuel max_prec lhs ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KOk (lhs, ts)
    | l :: rest ->
      (match l with
       | LTTBin op ->
         let p = lt_binop_prec op in
         if Zarith_shim.z_leb p max_prec
         then (match parse_lterm_prec ty_env n0
                       (Zarith_shim.z_sub p Zarith_shim.z_one) rest with
               | KOk p0 ->
                 let (rhs, r1) = p0 in
                 parse_lterm_infix ty_env n0 max_prec (LTBin (op, lhs, rhs))
                   r1
               | KErr e -> KErr e)
         else KOk (lhs, ts)
       | _ -> KOk (lhs, ts)))
    fuel

(** val parse_lterm :
    (Zarith_shim.z -> ltype) -> lt_tok list -> lterm ksa_res **)

let parse_lterm ty_env ts =
  match parse_lterm_prec ty_env
          ((+)
            (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
              (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))
              (length ts))
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            0)))))))))))
          lPREC_MAX ts with
  | KOk p ->
    let (t, l) = p in
    (match l with
     | [] -> if lterm_well_typed t then KOk t else KErr KErrTypeMismatch
     | _ :: _ -> KErr KErrSyntax)
  | KErr e -> KErr e

type stmt_meta = { sm_labels : Zarith_shim.z list;
                   sm_attrs : Zarith_shim.z list; sm_has_code_annot : 
                   bool; sm_has_contract : bool; sm_is_ghost : bool }

type annot_stmt =
| ASGoto of stmt_meta * Zarith_shim.z
| ASAssign of stmt_meta * Zarith_shim.z
| ASIf of stmt_meta * Zarith_shim.z * annot_block * annot_block * bool
and annot_block =
| ABNil
| ABCons of annot_stmt * annot_block

(** val annot_stmt_meta : annot_stmt -> stmt_meta **)

let annot_stmt_meta = function
| ASGoto (m, _) -> m
| ASAssign (m, _) -> m
| ASIf (m, _, _, _, _) -> m

(** val meta_has_spec : stmt_meta -> bool **)

let meta_has_spec m =
  (||) ((||) m.sm_has_code_annot m.sm_has_contract) m.sm_is_ghost

(** val may_be_skipped : annot_stmt -> bool **)

let may_be_skipped s =
  let m = annot_stmt_meta s in
  (match m.sm_labels with
   | [] ->
     (match m.sm_attrs with
      | [] -> negb (meta_has_spec m)
      | _ :: _ -> false)
   | _ :: _ -> false)

(** val is_elidable_goto_upstream :
    Zarith_shim.z -> bool -> annot_block -> bool **)

let is_elidable_goto_upstream next_id print_as_is blk =
  if print_as_is
  then false
  else (match blk with
        | ABNil -> false
        | ABCons (s, rest) ->
          (match s with
           | ASGoto (m, tgt) ->
             (match rest with
              | ABNil ->
                (&&) (Zarith_shim.z_eqb tgt next_id)
                  (match m.sm_labels with
                   | [] -> true
                   | _ :: _ -> false)
              | ABCons (_, _) -> false)
           | _ -> false))

(** val is_elidable_goto : Zarith_shim.z -> bool -> annot_block -> bool **)

let is_elidable_goto next_id print_as_is blk =
  if print_as_is
  then false
  else (match blk with
        | ABNil -> false
        | ABCons (s, rest) ->
          (match s with
           | ASGoto (_, tgt) ->
             (match rest with
              | ABNil ->
                (&&) (Zarith_shim.z_eqb tgt next_id) (may_be_skipped s)
              | ABCons (_, _) -> false)
           | _ -> false))

(** val elide_if_goto_with :
    (Zarith_shim.z -> bool -> annot_block -> bool) -> Zarith_shim.z -> bool ->
    annot_stmt -> annot_stmt **)

let elide_if_goto_with elide_fn next_id print_as_is s = match s with
| ASIf (m, c, t, e, ghost_else) ->
  if elide_fn next_id print_as_is e
  then ASIf (m, c, t, ABNil, false)
  else if (&&) (negb ghost_else) (elide_fn next_id print_as_is t)
       then ASIf (m, (Zarith_shim.z_opp c), e, ABNil, false)
       else ASIf (m, c, t, e, ghost_else)
| _ -> s

(** val elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let elide_if_goto =
  elide_if_goto_with is_elidable_goto

(** val elide_if_goto_upstream :
    Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let elide_if_goto_upstream =
  elide_if_goto_with is_elidable_goto_upstream

(** val is_octal_digit : Zarith_shim.z -> bool **)

let is_octal_digit c =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))) c)
    (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))

(** val is_printable_c_char : Zarith_shim.z -> bool **)

let is_printable_c_char b =
  (&&)
    ((&&)
      ((&&)
        (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))) b)
        (Zarith_shim.z_leb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
      (negb
        (Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))))
    (negb
      (Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))))))))

(** val encode_c_byte_octal : Zarith_shim.z -> bstring **)

let encode_c_byte_octal b =
  if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) :: [])
  else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
       then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: [])
       else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p Zarith_shim.z_one)))
            then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))))) :: [])
            else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                      (Zarith_shim.z_2p Zarith_shim.z_one)))
                 then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p
                        Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        Zarith_shim.z_one)))))) :: [])
                 else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           Zarith_shim.z_one)))
                      then (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: [])
                      else if is_printable_c_char b
                           then b :: []
                           else (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  Zarith_shim.z_one)))))) :: ((Zarith_shim.z_add
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p1
                                                                Zarith_shim.z_one)))))
                                                                (Zarith_shim.z_fdiv
                                                                  b
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  Zarith_shim.z_one)))))))) :: (
                                  (Zarith_shim.z_add (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                    Zarith_shim.z_one)))))
                                    (Zarith_shim.z_fmod
                                      (Zarith_shim.z_fdiv b (Zarith_shim.z_2p
                                        (Zarith_shim.z_2p (Zarith_shim.z_2p
                                        Zarith_shim.z_one))))
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p Zarith_shim.z_one))))) :: (
                                  (Zarith_shim.z_add (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                    Zarith_shim.z_one)))))
                                    (Zarith_shim.z_fmod b (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      Zarith_shim.z_one))))) :: [])))

(** val encode_c_string : bstring -> bstring **)

let encode_c_string bs =
  flat_map encode_c_byte_octal bs

(** val encode_ocaml_byte_upstream : Zarith_shim.z -> bstring **)

let encode_ocaml_byte_upstream b =
  if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) :: [])
  else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
       then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: [])
       else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p Zarith_shim.z_one)))
            then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))))) :: [])
            else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                      (Zarith_shim.z_2p Zarith_shim.z_one)))
                 then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p
                        Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        Zarith_shim.z_one)))))) :: [])
                 else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           Zarith_shim.z_one)))
                      then (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: [])
                      else if Zarith_shim.z_eqb b (Zarith_shim.z_2p
                                (Zarith_shim.z_2p (Zarith_shim.z_2p
                                Zarith_shim.z_one)))
                           then (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1
                                  Zarith_shim.z_one)))))) :: [])
                           else if is_printable_c_char b
                                then b :: []
                                else (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                       Zarith_shim.z_one)))))) :: ((Zarith_shim.z_add
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    Zarith_shim.z_one)))))
                                                                    (Zarith_shim.z_fdiv
                                                                    b
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    Zarith_shim.z_one)))))))) :: (
                                       (Zarith_shim.z_add (Zarith_shim.z_2p
                                         (Zarith_shim.z_2p (Zarith_shim.z_2p
                                         (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                         Zarith_shim.z_one)))))
                                         (Zarith_shim.z_fmod
                                           (Zarith_shim.z_fdiv b
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             (Zarith_shim.z_2p
                                             Zarith_shim.z_one))))
                                           (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p
                                           Zarith_shim.z_one))))) :: (
                                       (Zarith_shim.z_add (Zarith_shim.z_2p
                                         (Zarith_shim.z_2p (Zarith_shim.z_2p
                                         (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                         Zarith_shim.z_one)))))
                                         (Zarith_shim.z_fmod b
                                           (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p
                                           Zarith_shim.z_one))))) :: [])))

(** val encode_asm_string_upstream : bstring -> bstring **)

let encode_asm_string_upstream bs =
  flat_map encode_ocaml_byte_upstream bs

(** val ksa_cons : Zarith_shim.z -> bstring ksa_res -> bstring ksa_res **)

let ksa_cons b = function
| KOk bs -> KOk (b :: bs)
| KErr e -> KErr e

(** val decode_c_string : bstring -> bstring ksa_res **)

let rec decode_c_string = function
| [] -> KOk []
| c :: rest ->
  if Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p Zarith_shim.z_one))))))
  then (match rest with
        | [] -> KErr KErrSyntax
        | e1 :: r1 ->
          if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)))))
          then ksa_cons (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
                 (decode_c_string r1)
          else if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                    (Zarith_shim.z_2p Zarith_shim.z_one))))))
               then ksa_cons (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                      (Zarith_shim.z_2p Zarith_shim.z_one))))))
                      (decode_c_string r1)
               else if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                         (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
                    then ksa_cons (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p Zarith_shim.z_one)))
                           (decode_c_string r1)
                    else if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p
                              (Zarith_shim.z_2p (Zarith_shim.z_2p1
                              (Zarith_shim.z_2p (Zarith_shim.z_2p1
                              (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
                         then ksa_cons (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                (Zarith_shim.z_2p Zarith_shim.z_one)))
                                (decode_c_string r1)
                         else if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                   (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
                              then ksa_cons (Zarith_shim.z_2p1
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                     Zarith_shim.z_one))) (decode_c_string r1)
                              else if Zarith_shim.z_eqb e1 (Zarith_shim.z_2p
                                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                        (Zarith_shim.z_2p (Zarith_shim.z_2p
                                        (Zarith_shim.z_2p1
                                        Zarith_shim.z_one))))))
                                   then ksa_cons (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          Zarith_shim.z_one)))
                                          (decode_c_string r1)
                                   else if is_octal_digit e1
                                        then (match r1 with
                                              | [] ->
                                                KOk
                                                  ((Zarith_shim.z_sub e1
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p
                                                     (Zarith_shim.z_2p1
                                                     Zarith_shim.z_one)))))) :: [])
                                              | e2 :: r2 ->
                                                if is_octal_digit e2
                                                then (match r2 with
                                                      | [] ->
                                                        KOk
                                                          ((Zarith_shim.z_add
                                                             (Zarith_shim.z_mul
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p
                                                               Zarith_shim.z_one)))
                                                               (Zarith_shim.z_sub
                                                                 e1
                                                                 (Zarith_shim.z_2p
                                                                 (Zarith_shim.z_2p
                                                                 (Zarith_shim.z_2p
                                                                 (Zarith_shim.z_2p
                                                                 (Zarith_shim.z_2p1
                                                                 Zarith_shim.z_one)))))))
                                                             (Zarith_shim.z_sub
                                                               e2
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p
                                                               (Zarith_shim.z_2p1
                                                               Zarith_shim.z_one))))))) :: [])
                                                      | e3 :: r3 ->
                                                        if is_octal_digit e3
                                                        then let v =
                                                               Zarith_shim.z_add
                                                                 (Zarith_shim.z_add
                                                                   (Zarith_shim.z_mul
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one))))))
                                                                    (Zarith_shim.z_sub
                                                                    e1
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    Zarith_shim.z_one)))))))
                                                                   (Zarith_shim.z_mul
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one)))
                                                                    (Zarith_shim.z_sub
                                                                    e2
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    Zarith_shim.z_one))))))))
                                                                 (Zarith_shim.z_sub
                                                                   e3
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p1
                                                                   Zarith_shim.z_one))))))
                                                             in
                                                             if Zarith_shim.z_ltb
                                                                  v
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  Zarith_shim.z_one))))))))
                                                             then ksa_cons v
                                                                    (decode_c_string
                                                                    r3)
                                                             else KErr
                                                                    KErrOutOfBounds
                                                        else ksa_cons
                                                               (Zarith_shim.z_add
                                                                 (Zarith_shim.z_mul
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   Zarith_shim.z_one)))
                                                                   (Zarith_shim.z_sub
                                                                    e1
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    Zarith_shim.z_one)))))))
                                                                 (Zarith_shim.z_sub
                                                                   e2
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p
                                                                   (Zarith_shim.z_2p1
                                                                   Zarith_shim.z_one)))))))
                                                               (decode_c_string
                                                                 r2))
                                                else ksa_cons
                                                       (Zarith_shim.z_sub e1
                                                         (Zarith_shim.z_2p
                                                         (Zarith_shim.z_2p
                                                         (Zarith_shim.z_2p
                                                         (Zarith_shim.z_2p
                                                         (Zarith_shim.z_2p1
                                                         Zarith_shim.z_one))))))
                                                       (decode_c_string r1))
                                        else KErr KErrSyntax)
  else if is_printable_c_char c
       then ksa_cons c (decode_c_string rest)
       else KErr KErrSyntax

(** val display_comment : bool -> bool -> bool **)

let display_comment in_ghost keep_comments =
  (&&) (negb in_ghost) keep_comments

(** val tok_unspec_comment : bstring **)

let tok_unspec_comment =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: [])))))))))))))))

(** val tok_lbrace : bstring **)

let tok_lbrace =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: []

(** val unspec_seq_open_upstream : bool -> bool -> bool -> bstring **)

let unspec_seq_open_upstream req_braces _ _ =
  if req_braces then tok_unspec_comment else []

(** val unspec_seq_open : bool -> bool -> bool -> bstring **)

let unspec_seq_open req_braces in_ghost keep_comments =
  if req_braces
  then if display_comment in_ghost keep_comments
       then tok_unspec_comment
       else tok_lbrace
  else []

(** val scan_ghost_comment : bstring -> (bstring * bstring) ksa_res **)

let rec scan_ghost_comment = function
| [] -> KErr KErrSyntax
| x :: tl ->
  (match tl with
   | [] -> KErr KErrSyntax
   | y :: rest ->
     if (&&)
          (Zarith_shim.z_eqb x (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
            Zarith_shim.z_one))))))
          (Zarith_shim.z_eqb y (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
            Zarith_shim.z_one))))))
     then KOk ([], rest)
     else (match scan_ghost_comment tl with
           | KOk p -> let (body, rem) = p in KOk ((x :: body), rem)
           | KErr e -> KErr e))

type acsl_compound_kind =
| ACKUnion
| ACKUpdate
| ACKComp

(** val needs_lexpr_inner_parens : Zarith_shim.z -> bool **)

let needs_lexpr_inner_parens p =
  Zarith_shim.z_leb lPREC_COMP p

(** val needs_lexpr_inner_parens_upstream :
    acsl_compound_kind -> Zarith_shim.z -> bool **)

let needs_lexpr_inner_parens_upstream k p =
  match k with
  | ACKComp -> Zarith_shim.z_leb lPREC_BITOR p
  | _ -> false

(** val is_ascii_alpha : Zarith_shim.z -> bool **)

let is_ascii_alpha c =
  (||)
    ((&&)
      (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))) c)
      (Zarith_shim.z_leb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))))))))
    ((&&)
      (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) c)
      (Zarith_shim.z_leb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))

(** val is_ascii_digit : Zarith_shim.z -> bool **)

let is_ascii_digit c =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))) c)
    (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))

(** val is_ident_start : Zarith_shim.z -> bool **)

let is_ident_start c =
  (||) (is_ascii_alpha c)
    (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))

(** val is_ident_cont : Zarith_shim.z -> bool **)

let is_ident_cont c =
  (||) (is_ident_start c) (is_ascii_digit c)

(** val is_valid_acsl_ident : bstring -> bool **)

let is_valid_acsl_ident = function
| [] -> false
| c :: rest -> (&&) (is_ident_start c) (forallb is_ident_cont rest)

(** val needs_quote_upstream : bstring -> bool **)

let needs_quote_upstream s = match s with
| [] -> true
| _ :: _ -> negb (forallb is_ident_cont s)

(** val needs_quote : bstring -> bool **)

let needs_quote s =
  negb (is_valid_acsl_ident s)

(** val print_acsl_label_with : (bstring -> bool) -> bstring -> bstring **)

let print_acsl_label_with nq s =
  if nq s
  then (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) :: (app (encode_c_string s) ((Zarith_shim.z_2p
                                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                                     Zarith_shim.z_one))))) :: []))
  else s

(** val print_acsl_label : bstring -> bstring **)

let print_acsl_label =
  print_acsl_label_with needs_quote

(** val print_acsl_label_upstream : bstring -> bstring **)

let print_acsl_label_upstream =
  print_acsl_label_with needs_quote_upstream

(** val strip_trailing_quote : bstring -> bstring option **)

let rec strip_trailing_quote = function
| [] -> None
| c :: rest ->
  (match rest with
   | [] ->
     if Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))
     then Some []
     else None
   | _ :: _ ->
     (match strip_trailing_quote rest with
      | Some r -> Some (c :: r)
      | None -> None))

(** val parse_acsl_label : bstring -> bstring ksa_res **)

let parse_acsl_label s = match s with
| [] -> KErr KErrSyntax
| c :: rest ->
  if Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then (match strip_trailing_quote rest with
        | Some inner -> decode_c_string inner
        | None -> KErr KErrSyntax)
  else if is_valid_acsl_ident s then KOk s else KErr KErrSyntax

type named_pred =
| NPRel of Zarith_shim.z list * Zarith_shim.z * Zarith_shim.z
| NPAnd of Zarith_shim.z list * named_pred * named_pred
| NPChain of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

(** val fold_pand_chain_upstream : named_pred -> named_pred **)

let fold_pand_chain_upstream p = match p with
| NPAnd (names, p1, p2) ->
  (match names with
   | [] ->
     (match p1 with
      | NPRel (_, a, b1) ->
        (match p2 with
         | NPRel (_, b2, c) ->
           if Zarith_shim.z_eqb b1 b2 then NPChain (a, b1, c) else p
         | _ -> p)
      | _ -> p)
   | _ :: _ -> p)
| _ -> p

(** val fold_pand_chain : named_pred -> named_pred **)

let fold_pand_chain p = match p with
| NPAnd (names, p1, p2) ->
  (match names with
   | [] ->
     (match p1 with
      | NPRel (names0, a, b1) ->
        (match names0 with
         | [] ->
           (match p2 with
            | NPRel (names1, b2, c) ->
              (match names1 with
               | [] ->
                 if Zarith_shim.z_eqb b1 b2 then NPChain (a, b1, c) else p
               | _ :: _ -> p)
            | _ -> p)
         | _ :: _ -> p)
      | _ -> p)
   | _ :: _ -> p)
| _ -> p

type attrparam =
| APInt of Zarith_shim.z
| APId of Zarith_shim.z
| APCons of Zarith_shim.z * attrparam_list
and attrparam_list =
| APLNil
| APLCons of attrparam * attrparam_list

type ap_tok =
| APTInt of Zarith_shim.z
| APTId of Zarith_shim.z
| APTLParen
| APTRParen
| APTComma

(** val print_attrparam_with : bool -> attrparam -> ap_tok list **)

let rec print_attrparam_with use_comma = function
| APInt n0 -> (APTInt n0) :: []
| APId id -> (APTId id) :: []
| APCons (name, args) ->
  app ((APTId name) :: (APTLParen :: []))
    (app (print_attrparam_list_with use_comma args) (APTRParen :: []))

(** val print_attrparam_list_with : bool -> attrparam_list -> ap_tok list **)

and print_attrparam_list_with use_comma = function
| APLNil -> []
| APLCons (x, rest) ->
  (match rest with
   | APLNil -> print_attrparam_with use_comma x
   | APLCons (_, _) ->
     app (print_attrparam_with use_comma x)
       (app (if use_comma then APTComma :: [] else [])
         (print_attrparam_list_with use_comma rest)))

(** val print_attrparam : attrparam -> ap_tok list **)

let print_attrparam =
  print_attrparam_with true

(** val print_attrparam_upstream : attrparam -> ap_tok list **)

let print_attrparam_upstream =
  print_attrparam_with false

(** val parse_attrparam_k :
    int -> ap_tok list -> (attrparam * ap_tok list) ksa_res **)

let rec parse_attrparam_k fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KErr KErrSyntax
    | a :: rest ->
      (match a with
       | APTInt v -> KOk ((APInt v), rest)
       | APTId id ->
         (match rest with
          | [] -> KOk ((APId id), rest)
          | a0 :: rest0 ->
            (match a0 with
             | APTLParen ->
               (match rest0 with
                | [] ->
                  (match parse_attrparam_list_k n0 rest0 with
                   | KOk p ->
                     let (args, l) = p in
                     (match l with
                      | [] -> KErr KErrSyntax
                      | a1 :: r1 ->
                        (match a1 with
                         | APTRParen -> KOk ((APCons (id, args)), r1)
                         | _ -> KErr KErrSyntax))
                   | KErr e -> KErr e)
                | a1 :: rest1 ->
                  (match a1 with
                   | APTRParen -> KOk ((APCons (id, APLNil)), rest1)
                   | _ ->
                     (match parse_attrparam_list_k n0 rest0 with
                      | KOk p ->
                        let (args, l) = p in
                        (match l with
                         | [] -> KErr KErrSyntax
                         | a2 :: r1 ->
                           (match a2 with
                            | APTRParen -> KOk ((APCons (id, args)), r1)
                            | _ -> KErr KErrSyntax))
                      | KErr e -> KErr e)))
             | _ -> KOk ((APId id), rest)))
       | _ -> KErr KErrSyntax))
    fuel

(** val parse_attrparam_list_k :
    int -> ap_tok list -> (attrparam_list * ap_tok list) ksa_res **)

and parse_attrparam_list_k fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match parse_attrparam_k n0 ts with
    | KOk p ->
      let (a, r1) = p in
      (match r1 with
       | [] -> KOk ((APLCons (a, APLNil)), r1)
       | a0 :: r2 ->
         (match a0 with
          | APTComma ->
            (match parse_attrparam_list_k n0 r2 with
             | KOk p0 -> let (args, r3) = p0 in KOk ((APLCons (a, args)), r3)
             | KErr e -> KErr e)
          | _ -> KOk ((APLCons (a, APLNil)), r1)))
    | KErr e -> KErr e)
    fuel

(** val parse_attrparam : ap_tok list -> attrparam ksa_res **)

let parse_attrparam ts =
  match parse_attrparam_k
          ((+) (mul (Stdlib.succ (Stdlib.succ 0)) (length ts)) (Stdlib.succ
            (Stdlib.succ 0)))
          ts with
  | KOk p ->
    let (a, l) = p in (match l with
                       | [] -> KOk a
                       | _ :: _ -> KErr KErrSyntax)
  | KErr e -> KErr e

type c_unop =
| CUNeg
| CUNot
| CUBitNot

type c_binop =
| CBMul
| CBAdd
| CBLt
| CBAnd
| CBComma

type c_expr =
| CEVar of Zarith_shim.z
| CEInt of Zarith_shim.z * c_int_kind
| CEUnary of c_unop * c_expr
| CEBin of c_binop * c_expr * c_expr
| CETernary of c_expr * c_expr * c_expr

(** val c_binop_prec : c_binop -> Zarith_shim.z **)

let c_binop_prec = function
| CBMul ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| CBAdd ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
| CBLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| CBAnd ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))
| CBComma ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val c_expr_prec : c_expr -> Zarith_shim.z **)

let c_expr_prec = function
| CEUnary (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| CEBin (op, _, _) -> c_binop_prec op
| CETernary (_, _, _) ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))
| _ -> Zarith_shim.z_zero

type ce_tok =
| CETVar of Zarith_shim.z
| CETInt of Zarith_shim.z * c_int_kind
| CETUnop of c_unop
| CETBin of c_binop
| CETQMark
| CETColon
| CETLParen
| CETRParen

(** val wrap_ce_parens : bool -> ce_tok list -> ce_tok list **)

let wrap_ce_parens need ts =
  if need then app (CETLParen :: []) (app ts (CETRParen :: [])) else ts

(** val print_c_expr_raw : c_expr -> ce_tok list **)

let rec print_c_expr_raw = function
| CEVar id -> (CETVar id) :: []
| CEInt (v, k) -> (CETInt (v, k)) :: []
| CEUnary (op, e1) ->
  (CETUnop
    op) :: (wrap_ce_parens
             (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
               (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))
               (c_expr_prec e1))
             (print_c_expr_raw e1))
| CEBin (op, e1, e2) ->
  let p = c_binop_prec op in
  app
    (wrap_ce_parens
      (Zarith_shim.z_leb (Zarith_shim.z_add p Zarith_shim.z_one)
        (c_expr_prec e1))
      (print_c_expr_raw e1))
    (app ((CETBin op) :: [])
      (wrap_ce_parens (Zarith_shim.z_leb p (c_expr_prec e2))
        (print_c_expr_raw e2)))
| CETernary (c, t, f) ->
  app
    (wrap_ce_parens
      (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one)))))) (c_expr_prec c))
      (print_c_expr_raw c))
    (app (CETQMark :: [])
      (app (print_c_expr_raw t)
        (app (CETColon :: [])
          (wrap_ce_parens
            (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) (c_expr_prec f))
            (print_c_expr_raw f)))))

(** val print_c_expr : c_expr -> ce_tok list **)

let print_c_expr =
  print_c_expr_raw

(** val parse_c_expr_prec :
    int -> Zarith_shim.z -> ce_tok list -> (c_expr * ce_tok list) ksa_res **)

let rec parse_c_expr_prec fuel max_prec ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match parse_c_expr_primary n0 ts with
    | KOk p -> let (lhs, r1) = p in parse_c_expr_infix n0 max_prec lhs r1
    | KErr e -> KErr e)
    fuel

(** val parse_c_expr_primary :
    int -> ce_tok list -> (c_expr * ce_tok list) ksa_res **)

and parse_c_expr_primary fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KErr KErrSyntax
    | c :: rest ->
      (match c with
       | CETVar id -> KOk ((CEVar id), rest)
       | CETInt (v, k) -> KOk ((CEInt (v, k)), rest)
       | CETUnop op ->
         (match parse_c_expr_prec n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  rest with
          | KOk p -> let (e1, r1) = p in KOk ((CEUnary (op, e1)), r1)
          | KErr e -> KErr e)
       | CETLParen ->
         (match parse_c_expr_prec n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) rest with
          | KOk p ->
            let (e1, l) = p in
            (match l with
             | [] -> KErr KErrSyntax
             | c0 :: r1 ->
               (match c0 with
                | CETRParen -> KOk (e1, r1)
                | _ -> KErr KErrSyntax))
          | KErr e -> KErr e)
       | _ -> KErr KErrSyntax))
    fuel

(** val parse_c_expr_infix :
    int -> Zarith_shim.z -> c_expr -> ce_tok list -> (c_expr * ce_tok list)
    ksa_res **)

and parse_c_expr_infix fuel max_prec lhs ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KOk (lhs, ts)
    | c :: rest ->
      (match c with
       | CETBin op ->
         let p = c_binop_prec op in
         if Zarith_shim.z_leb p max_prec
         then (match parse_c_expr_prec n0
                       (Zarith_shim.z_sub p Zarith_shim.z_one) rest with
               | KOk p0 ->
                 let (rhs, r1) = p0 in
                 parse_c_expr_infix n0 max_prec (CEBin (op, lhs, rhs)) r1
               | KErr e -> KErr e)
         else KOk (lhs, ts)
       | CETQMark ->
         if Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) max_prec
         then (match parse_c_expr_prec n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) rest with
               | KOk p ->
                 let (t, l) = p in
                 (match l with
                  | [] -> KErr KErrSyntax
                  | c0 :: r1 ->
                    (match c0 with
                     | CETColon ->
                       (match parse_c_expr_prec n0 (Zarith_shim.z_2p1
                                (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                (Zarith_shim.z_2p Zarith_shim.z_one)))))) r1 with
                        | KOk p0 ->
                          let (f, r2) = p0 in
                          parse_c_expr_infix n0 max_prec (CETernary (lhs, t,
                            f)) r2
                        | KErr e -> KErr e)
                     | _ -> KErr KErrSyntax))
               | KErr e -> KErr e)
         else KOk (lhs, ts)
       | _ -> KOk (lhs, ts)))
    fuel

(** val parse_c_expr : ce_tok list -> c_expr ksa_res **)

let parse_c_expr ts =
  match parse_c_expr_prec
          ((+)
            (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
              (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))
              (length ts))
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            0)))))))))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
          Zarith_shim.z_one)))))) ts with
  | KOk p ->
    let (e, l) = p in (match l with
                       | [] -> KOk e
                       | _ :: _ -> KErr KErrSyntax)
  | KErr err -> KErr err

type acsl_binop =
| ABAnd
| ABXor
| ABOr
| ABImplies
| ABIff

type acsl_pred0 =
| APAtom of Zarith_shim.z
| APNot of acsl_pred0
| APBin of acsl_binop * acsl_pred0 * acsl_pred0

(** val acsl_binop_prec : acsl_binop -> Zarith_shim.z **)

let acsl_binop_prec = function
| ABAnd ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| ABXor ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| ABOr ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))
| ABImplies ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))
| ABIff ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val acsl_binop_right_assoc : acsl_binop -> bool **)

let acsl_binop_right_assoc = function
| ABImplies -> true
| _ -> false

(** val acsl_pred_prec : acsl_pred0 -> Zarith_shim.z **)

let acsl_pred_prec = function
| APAtom _ -> Zarith_shim.z_zero
| APNot _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| APBin (op, _, _) -> acsl_binop_prec op

type apred_tok =
| APTAtom of Zarith_shim.z
| APTNot
| APTBin of acsl_binop
| APTLP
| APTRP

(** val wrap_ap_parens : bool -> apred_tok list -> apred_tok list **)

let wrap_ap_parens need ts =
  if need then app (APTLP :: []) (app ts (APTRP :: [])) else ts

(** val print_acsl_pred_raw : acsl_pred0 -> apred_tok list **)

let rec print_acsl_pred_raw = function
| APAtom id -> (APTAtom id) :: []
| APNot p1 ->
  APTNot :: (wrap_ap_parens
              (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                (acsl_pred_prec p1))
              (print_acsl_pred_raw p1))
| APBin (op, p1, p2) ->
  let pr = acsl_binop_prec op in
  if acsl_binop_right_assoc op
  then app
         (wrap_ap_parens (Zarith_shim.z_leb pr (acsl_pred_prec p1))
           (print_acsl_pred_raw p1))
         (app ((APTBin op) :: [])
           (wrap_ap_parens
             (Zarith_shim.z_leb (Zarith_shim.z_add pr Zarith_shim.z_one)
               (acsl_pred_prec p2))
             (print_acsl_pred_raw p2)))
  else app
         (wrap_ap_parens
           (Zarith_shim.z_leb (Zarith_shim.z_add pr Zarith_shim.z_one)
             (acsl_pred_prec p1))
           (print_acsl_pred_raw p1))
         (app ((APTBin op) :: [])
           (wrap_ap_parens (Zarith_shim.z_leb pr (acsl_pred_prec p2))
             (print_acsl_pred_raw p2)))

(** val print_acsl_pred : acsl_pred0 -> apred_tok list **)

let print_acsl_pred =
  print_acsl_pred_raw

(** val parse_acsl_pred_prec :
    int -> Zarith_shim.z -> apred_tok list -> (acsl_pred0 * apred_tok list)
    ksa_res **)

let rec parse_acsl_pred_prec fuel max_prec ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match parse_acsl_pred_primary n0 ts with
    | KOk p -> let (lhs, r1) = p in parse_acsl_pred_infix n0 max_prec lhs r1
    | KErr e -> KErr e)
    fuel

(** val parse_acsl_pred_primary :
    int -> apred_tok list -> (acsl_pred0 * apred_tok list) ksa_res **)

and parse_acsl_pred_primary fuel ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KErr KErrSyntax
    | a :: rest ->
      (match a with
       | APTAtom id -> KOk ((APAtom id), rest)
       | APTNot ->
         (match parse_acsl_pred_prec n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  rest with
          | KOk p -> let (p1, r1) = p in KOk ((APNot p1), r1)
          | KErr e -> KErr e)
       | APTLP ->
         (match parse_acsl_pred_prec n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) rest with
          | KOk p ->
            let (p1, l) = p in
            (match l with
             | [] -> KErr KErrSyntax
             | a0 :: r1 ->
               (match a0 with
                | APTRP -> KOk (p1, r1)
                | _ -> KErr KErrSyntax))
          | KErr e -> KErr e)
       | _ -> KErr KErrSyntax))
    fuel

(** val parse_acsl_pred_infix :
    int -> Zarith_shim.z -> acsl_pred0 -> apred_tok list ->
    (acsl_pred0 * apred_tok list) ksa_res **)

and parse_acsl_pred_infix fuel max_prec lhs ts =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> KErr KErrParse)
    (fun n0 ->
    match ts with
    | [] -> KOk (lhs, ts)
    | a :: rest ->
      (match a with
       | APTBin op ->
         let pr = acsl_binop_prec op in
         if Zarith_shim.z_leb pr max_prec
         then let rhs_prec =
                if acsl_binop_right_assoc op
                then pr
                else Zarith_shim.z_sub pr Zarith_shim.z_one
              in
              (match parse_acsl_pred_prec n0 rhs_prec rest with
               | KOk p ->
                 let (rhs, r1) = p in
                 parse_acsl_pred_infix n0 max_prec (APBin (op, lhs, rhs)) r1
               | KErr e -> KErr e)
         else KOk (lhs, ts)
       | _ -> KOk (lhs, ts)))
    fuel

(** val parse_acsl_pred : apred_tok list -> acsl_pred0 ksa_res **)

let parse_acsl_pred ts =
  match parse_acsl_pred_prec
          ((+)
            (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
              (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))
              (length ts))
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            0)))))))))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
          Zarith_shim.z_one)))))) ts with
  | KOk p0 ->
    let (p, l) = p0 in (match l with
                        | [] -> KOk p
                        | _ :: _ -> KErr KErrSyntax)
  | KErr e -> KErr e

(** val zeq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zeq =
  Z.eq_dec

(** val zlt : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zlt =
  z_lt_dec

(** val zle : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zle =
  z_le_gt_dec

(** val proj_sumbool : bool -> bool **)

let proj_sumbool = function
| true -> true
| false -> false

(** val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z **)

let rec p_mod_two_p p n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Zarith_shim.z_zero)
    (fun m ->
    Zarith_shim.z_pos_case
      (fun q -> Zarith_shim.z_succ_double (p_mod_two_p q m))
      (fun q -> Zarith_shim.z_double (p_mod_two_p q m))
      (fun _ -> Zarith_shim.z_one)
      p)
    n0

(** val zshiftin : bool -> Zarith_shim.z -> Zarith_shim.z **)

let zshiftin b x =
  if b then Zarith_shim.z_succ_double x else Zarith_shim.z_double x

(** val zzero_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zzero_ext n0 x =
  Z.iter n0 (fun rec0 x0 ->
    zshiftin
      ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
        x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun _ -> Zarith_shim.z_zero) x

(** val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zsign_ext n0 x =
  Z.iter (Zarith_shim.z_pred n0) (fun rec0 x0 ->
    zshiftin
      ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
        x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun x0 ->
    if (&&)
         ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
           x0)
         (proj_sumbool (zlt Zarith_shim.z_zero n0))
    then Zarith_shim.z_opp Zarith_shim.z_one
    else Zarith_shim.z_zero) x

(** val z_one_bits :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let rec z_one_bits n0 x i =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun m ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
         x
    then i :: (z_one_bits m
                ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x)
                (Zarith_shim.z_add i Zarith_shim.z_one))
    else z_one_bits m ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x)
           (Zarith_shim.z_add i Zarith_shim.z_one))
    n0

(** val p_is_power2 : Zarith_shim.z -> bool **)

let rec p_is_power2 p =
  Zarith_shim.z_pos_case
    (fun _ -> false)
    (fun q -> p_is_power2 q)
    (fun _ -> true)
    p

(** val z_is_power2 : Zarith_shim.z -> Zarith_shim.z option **)

let z_is_power2 x =
  Zarith_shim.z_case
    (fun _ -> None)
    (fun p ->
    if p_is_power2 p then Some (Zarith_shim.z_log2 x) else None)
    (fun _ -> None)
    x

(** val zsize : Zarith_shim.z -> Zarith_shim.z **)

let zsize x =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_zero)
    (fun p ->
    ((fun p -> Zarith_shim.z_succ (Zarith_shim.z_log2 p)) p))
    (fun _ -> Zarith_shim.z_zero)
    x

type comparison0 =
| Ceq
| Cne
| Clt
| Cle
| Cgt
| Cge

module type WORDSIZE =
 sig
  val wordsize : int
 end

module Make =
 functor (WS:WORDSIZE) ->
 struct
  (** val wordsize : int **)

  let wordsize =
    WS.wordsize

  (** val zwordsize : Zarith_shim.z **)

  let zwordsize =
    Z.of_nat wordsize

  (** val modulus : Zarith_shim.z **)

  let modulus =
    two_power_nat wordsize

  (** val half_modulus : Zarith_shim.z **)

  let half_modulus =
    Zarith_shim.z_fdiv modulus (Zarith_shim.z_2p Zarith_shim.z_one)

  (** val max_unsigned : Zarith_shim.z **)

  let max_unsigned =
    Zarith_shim.z_sub modulus Zarith_shim.z_one

  (** val max_signed : Zarith_shim.z **)

  let max_signed =
    Zarith_shim.z_sub half_modulus Zarith_shim.z_one

  (** val min_signed : Zarith_shim.z **)

  let min_signed =
    Zarith_shim.z_opp half_modulus

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  (** val intval : int -> Zarith_shim.z **)

  let intval i =
    i

  (** val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z **)

  let coq_Z_mod_modulus x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> p_mod_two_p p wordsize)
      (fun p ->
      let r = p_mod_two_p p wordsize in
      if zeq r Zarith_shim.z_zero
      then Zarith_shim.z_zero
      else Zarith_shim.z_sub modulus r)
      x

  (** val unsigned : int -> Zarith_shim.z **)

  let unsigned n0 =
    n0

  (** val signed : int -> Zarith_shim.z **)

  let signed n0 =
    let x = unsigned n0 in
    if zlt x half_modulus then x else Zarith_shim.z_sub x modulus

  (** val repr : Zarith_shim.z -> int **)

  let repr =
    coq_Z_mod_modulus

  (** val zero : int **)

  let zero =
    repr Zarith_shim.z_zero

  (** val one : int **)

  let one =
    repr Zarith_shim.z_one

  (** val mone : int **)

  let mone =
    repr (Zarith_shim.z_opp Zarith_shim.z_one)

  (** val iwordsize : int **)

  let iwordsize =
    repr zwordsize

  (** val eq_dec : int -> int -> bool **)

  let eq_dec =
    zeq

  (** val eq : int -> int -> bool **)

  let eq x y =
    if zeq (unsigned x) (unsigned y) then true else false

  (** val lt : int -> int -> bool **)

  let lt x y =
    if zlt (signed x) (signed y) then true else false

  (** val ltu : int -> int -> bool **)

  let ltu x y =
    if zlt (unsigned x) (unsigned y) then true else false

  (** val neg : int -> int **)

  let neg x =
    repr (Zarith_shim.z_opp (unsigned x))

  (** val add : int -> int -> int **)

  let add x y =
    repr (Zarith_shim.z_add (unsigned x) (unsigned y))

  (** val sub : int -> int -> int **)

  let sub x y =
    repr (Zarith_shim.z_sub (unsigned x) (unsigned y))

  (** val mul : int -> int -> int **)

  let mul x y =
    repr (Zarith_shim.z_mul (unsigned x) (unsigned y))

  (** val divs : int -> int -> int **)

  let divs x y =
    repr (Zarith_shim.z_quot (signed x) (signed y))

  (** val mods : int -> int -> int **)

  let mods x y =
    repr (Zarith_shim.z_rem (signed x) (signed y))

  (** val divu : int -> int -> int **)

  let divu x y =
    repr (Zarith_shim.z_fdiv (unsigned x) (unsigned y))

  (** val modu : int -> int -> int **)

  let modu x y =
    repr (Zarith_shim.z_fmod (unsigned x) (unsigned y))

  (** val coq_and : int -> int -> int **)

  let coq_and x y =
    repr (Zarith_shim.z_land (unsigned x) (unsigned y))

  (** val coq_or : int -> int -> int **)

  let coq_or x y =
    repr (Zarith_shim.z_lor (unsigned x) (unsigned y))

  (** val xor : int -> int -> int **)

  let xor x y =
    repr (Zarith_shim.z_lxor (unsigned x) (unsigned y))

  (** val not : int -> int **)

  let not x =
    xor x mone

  (** val shl : int -> int -> int **)

  let shl x y =
    repr (Zarith_shim.z_shiftl (unsigned x) (unsigned y))

  (** val shru : int -> int -> int **)

  let shru x y =
    repr (Zarith_shim.z_shiftr (unsigned x) (unsigned y))

  (** val shr : int -> int -> int **)

  let shr x y =
    repr (Zarith_shim.z_shiftr (signed x) (unsigned y))

  (** val rol : int -> int -> int **)

  let rol x y =
    let n0 = Zarith_shim.z_fmod (unsigned y) zwordsize in
    repr
      (Zarith_shim.z_lor (Zarith_shim.z_shiftl (unsigned x) n0)
        (Zarith_shim.z_shiftr (unsigned x) (Zarith_shim.z_sub zwordsize n0)))

  (** val ror : int -> int -> int **)

  let ror x y =
    let n0 = Zarith_shim.z_fmod (unsigned y) zwordsize in
    repr
      (Zarith_shim.z_lor (Zarith_shim.z_shiftr (unsigned x) n0)
        (Zarith_shim.z_shiftl (unsigned x) (Zarith_shim.z_sub zwordsize n0)))

  (** val rolm : int -> int -> int -> int **)

  let rolm x a m =
    coq_and (rol x a) m

  (** val shrx : int -> int -> int **)

  let shrx x y =
    divs x (shl one y)

  (** val mulhu : int -> int -> int **)

  let mulhu x y =
    repr
      (Zarith_shim.z_fdiv (Zarith_shim.z_mul (unsigned x) (unsigned y))
        modulus)

  (** val mulhs : int -> int -> int **)

  let mulhs x y =
    repr
      (Zarith_shim.z_fdiv (Zarith_shim.z_mul (signed x) (signed y)) modulus)

  (** val negative : int -> int **)

  let negative x =
    if lt x zero then one else zero

  (** val add_carry : int -> int -> int -> int **)

  let add_carry x y cin =
    if zlt
         (Zarith_shim.z_add (Zarith_shim.z_add (unsigned x) (unsigned y))
           (unsigned cin))
         modulus
    then zero
    else one

  (** val add_overflow : int -> int -> int -> int **)

  let add_overflow x y cin =
    let s =
      Zarith_shim.z_add (Zarith_shim.z_add (signed x) (signed y)) (signed cin)
    in
    if (&&) (proj_sumbool (zle min_signed s))
         (proj_sumbool (zle s max_signed))
    then zero
    else one

  (** val sub_borrow : int -> int -> int -> int **)

  let sub_borrow x y bin =
    if zlt
         (Zarith_shim.z_sub (Zarith_shim.z_sub (unsigned x) (unsigned y))
           (unsigned bin))
         Zarith_shim.z_zero
    then one
    else zero

  (** val sub_overflow : int -> int -> int -> int **)

  let sub_overflow x y bin =
    let s =
      Zarith_shim.z_sub (Zarith_shim.z_sub (signed x) (signed y)) (signed bin)
    in
    if (&&) (proj_sumbool (zle min_signed s))
         (proj_sumbool (zle s max_signed))
    then zero
    else one

  (** val shr_carry : int -> int -> int **)

  let shr_carry x y =
    if (&&) (lt x zero) (negb (eq (coq_and x (sub (shl one y) one)) zero))
    then one
    else zero

  (** val zero_ext : Zarith_shim.z -> int -> int **)

  let zero_ext n0 x =
    repr (zzero_ext n0 (unsigned x))

  (** val sign_ext : Zarith_shim.z -> int -> int **)

  let sign_ext n0 x =
    repr (zsign_ext n0 (unsigned x))

  (** val one_bits : int -> int list **)

  let one_bits x =
    map repr (z_one_bits wordsize (unsigned x) Zarith_shim.z_zero)

  (** val is_power2 : int -> int option **)

  let is_power2 x =
    match z_is_power2 (unsigned x) with
    | Some i -> Some (repr i)
    | None -> None

  (** val cmp : comparison0 -> int -> int -> bool **)

  let cmp c x y =
    match c with
    | Ceq -> eq x y
    | Cne -> negb (eq x y)
    | Clt -> lt x y
    | Cle -> negb (lt y x)
    | Cgt -> lt y x
    | Cge -> negb (lt x y)

  (** val cmpu : comparison0 -> int -> int -> bool **)

  let cmpu c x y =
    match c with
    | Ceq -> eq x y
    | Cne -> negb (eq x y)
    | Clt -> ltu x y
    | Cle -> negb (ltu y x)
    | Cgt -> ltu y x
    | Cge -> negb (ltu x y)

  (** val notbool : int -> int **)

  let notbool x =
    if eq x zero then one else zero

  (** val divmodu2 : int -> int -> int -> (int * int) option **)

  let divmodu2 nhi nlo d =
    if eq_dec d zero
    then None
    else let (q, r) =
           Zarith_shim.z_fdiv_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (unsigned nhi) modulus)
               (unsigned nlo))
             (unsigned d)
         in
         if zle q max_unsigned then Some ((repr q), (repr r)) else None

  (** val divmods2 : int -> int -> int -> (int * int) option **)

  let divmods2 nhi nlo d =
    if eq_dec d zero
    then None
    else let (q, r) =
           Zarith_shim.z_quot_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (signed nhi) modulus)
               (unsigned nlo))
             (signed d)
         in
         if (&&) (proj_sumbool (zle min_signed q))
              (proj_sumbool (zle q max_signed))
         then Some ((repr q), (repr r))
         else None

  (** val testbit : int -> Zarith_shim.z -> bool **)

  let testbit x i =
    (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
      (unsigned x) i

  (** val int_of_one_bits : int list -> int **)

  let rec int_of_one_bits = function
  | [] -> zero
  | a :: b -> add (shl one a) (int_of_one_bits b)

  (** val no_overlap :
      int -> Zarith_shim.z -> int -> Zarith_shim.z -> bool **)

  let no_overlap ofs1 sz1 ofs2 sz2 =
    let x1 = unsigned ofs1 in
    let x2 = unsigned ofs2 in
    (&&)
      ((&&) (proj_sumbool (zlt (Zarith_shim.z_add x1 sz1) modulus))
        (proj_sumbool (zlt (Zarith_shim.z_add x2 sz2) modulus)))
      ((||) (proj_sumbool (zle (Zarith_shim.z_add x1 sz1) x2))
        (proj_sumbool (zle (Zarith_shim.z_add x2 sz2) x1)))

  (** val size : int -> Zarith_shim.z **)

  let size x =
    zsize (unsigned x)

  (** val unsigned_bitfield_extract :
      Zarith_shim.z -> Zarith_shim.z -> int -> int **)

  let unsigned_bitfield_extract pos width n0 =
    zero_ext width (shru n0 (repr pos))

  (** val signed_bitfield_extract :
      Zarith_shim.z -> Zarith_shim.z -> int -> int **)

  let signed_bitfield_extract pos width n0 =
    sign_ext width (shru n0 (repr pos))

  (** val bitfield_insert :
      Zarith_shim.z -> Zarith_shim.z -> int -> int -> int **)

  let bitfield_insert pos width n0 p =
    let mask0 =
      shl (repr (Zarith_shim.z_sub (two_p width) Zarith_shim.z_one))
        (repr pos)
    in
    coq_or (shl (zero_ext width p) (repr pos)) (coq_and n0 (not mask0))
 end

module Wordsize_8 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))))
 end

module Byte = Make(Wordsize_8)

module Wordsize_64 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
 end

module Int64 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Wordsize_64.wordsize

  (** val modulus : Zarith_shim.z **)

  let modulus =
    two_power_nat wordsize

  (** val half_modulus : Zarith_shim.z **)

  let half_modulus =
    Zarith_shim.z_fdiv modulus (Zarith_shim.z_2p Zarith_shim.z_one)

  (** val min_signed : Zarith_shim.z **)

  let min_signed =
    Zarith_shim.z_opp half_modulus

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  (** val intval : int -> Zarith_shim.z **)

  let intval i =
    i

  (** val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z **)

  let coq_Z_mod_modulus x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> p_mod_two_p p wordsize)
      (fun p ->
      let r = p_mod_two_p p wordsize in
      if zeq r Zarith_shim.z_zero
      then Zarith_shim.z_zero
      else Zarith_shim.z_sub modulus r)
      x

  (** val unsigned : int -> Zarith_shim.z **)

  let unsigned n0 =
    n0

  (** val signed : int -> Zarith_shim.z **)

  let signed n0 =
    let x = unsigned n0 in
    if zlt x half_modulus then x else Zarith_shim.z_sub x modulus

  (** val repr : Zarith_shim.z -> int **)

  let repr =
    coq_Z_mod_modulus

  (** val neg : int -> int **)

  let neg x =
    repr (Zarith_shim.z_opp (unsigned x))
 end

(** val eRRNO_EBADF : Zarith_shim.z **)

let eRRNO_EBADF =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val eRRNO_EINVAL : Zarith_shim.z **)

let eRRNO_EINVAL =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val eRRNO_ESPIPE : Zarith_shim.z **)

let eRRNO_ESPIPE =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val eRRNO_EOVERFLOW : Zarith_shim.z **)

let eRRNO_EOVERFLOW =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val eOF_VAL : Zarith_shim.z **)

let eOF_VAL =
  Zarith_shim.z_opp Zarith_shim.z_one

(** val aT_FDCWD : Zarith_shim.z **)

let aT_FDCWD =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))

(** val fC_MAX_OPEN_FILES : Zarith_shim.z **)

let fC_MAX_OPEN_FILES =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val lOC_RANDOM48_COUNTER : loc_id **)

let lOC_RANDOM48_COUNTER =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val lOC_XSUBI : loc_id **)

let lOC_XSUBI =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val lOC_MEMPTR : loc_id **)

let lOC_MEMPTR =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val lOC_STRINGP : loc_id **)

let lOC_STRINGP =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val lOC_STRINGP_BUF : loc_id **)

let lOC_STRINGP_BUF =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val lOC_FC_STRERROR : loc_id **)

let lOC_FC_STRERROR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val lOC_FC_STRSIGNAL : loc_id **)

let lOC_FC_STRSIGNAL =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_CTERMID_BUF : loc_id **)

let lOC_CTERMID_BUF =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_MBS_DST : loc_id **)

let lOC_MBS_DST =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_MBS_SRC_PTR : loc_id **)

let lOC_MBS_SRC_PTR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_WCSXFRM_DST : loc_id **)

let lOC_WCSXFRM_DST =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_ARGZ_PTR : loc_id **)

let lOC_ARGZ_PTR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_ARGZ_LEN : loc_id **)

let lOC_ARGZ_LEN =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_ARGZ_ARGV : loc_id **)

let lOC_ARGZ_ARGV =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_ENDPTR : loc_id **)

let lOC_ENDPTR =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val slot_range : loc_id -> byte_range **)

let slot_range loc =
  { br_base = loc; br_lo = Zarith_shim.z_zero; br_hi = Zarith_shim.z_one }

(** val span_range : loc_id -> Zarith_shim.z -> byte_range **)

let span_range loc n0 =
  { br_base = loc; br_lo = Zarith_shim.z_zero; br_hi = n0 }

(** val c99_uchar_of_int : Zarith_shim.z -> Zarith_shim.z **)

let c99_uchar_of_int c =
  Byte.unsigned (Byte.repr c)

(** val c99_schar_of_int : Zarith_shim.z -> Zarith_shim.z **)

let c99_schar_of_int c =
  Byte.signed (Byte.repr c)

(** val is_signed_char_byte : Zarith_shim.z -> bool **)

let is_signed_char_byte b =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))) b)
    (Zarith_shim.z_leb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val memset_verified : int -> Zarith_shim.z -> Zarith_shim.z list **)

let memset_verified n0 c =
  repeat (c99_schar_of_int c) n0

(** val memset_post_upstream : Zarith_shim.z list -> Zarith_shim.z -> bool **)

let memset_post_upstream buf c =
  forallb (fun b -> (&&) (is_signed_char_byte b) (Zarith_shim.z_eqb b c)) buf

(** val memset_post_verified : Zarith_shim.z list -> Zarith_shim.z -> bool **)

let memset_post_verified buf c =
  forallb (fun b ->
    (&&) (is_signed_char_byte b)
      (Zarith_shim.z_eqb (c99_uchar_of_int b) (c99_uchar_of_int c)))
    buf

(** val memchr_idx_upstream_aux :
    int -> Zarith_shim.z list -> Zarith_shim.z -> int option **)

let rec memchr_idx_upstream_aux idx buf c =
  match buf with
  | [] -> None
  | b :: rest ->
    if Zarith_shim.z_eqb b c
    then Some idx
    else memchr_idx_upstream_aux (Stdlib.succ idx) rest c

(** val memchr_idx_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> int option **)

let memchr_idx_upstream buf c =
  memchr_idx_upstream_aux 0 buf c

(** val memchr_idx_verified_aux :
    int -> Zarith_shim.z list -> Zarith_shim.z -> int option **)

let rec memchr_idx_verified_aux idx buf c =
  match buf with
  | [] -> None
  | b :: rest ->
    if Zarith_shim.z_eqb (c99_uchar_of_int b) (c99_uchar_of_int c)
    then Some idx
    else memchr_idx_verified_aux (Stdlib.succ idx) rest c

(** val memchr_idx_verified :
    Zarith_shim.z list -> Zarith_shim.z -> int option **)

let memchr_idx_verified buf c =
  memchr_idx_verified_aux 0 buf c

(** val ftell_errno_set : Zarith_shim.z list **)

let ftell_errno_set =
  eRRNO_EBADF :: (eRRNO_EOVERFLOW :: (eRRNO_ESPIPE :: []))

(** val ftell_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let ftell_post_upstream errno_pre res errno_post =
  (&&)
    ((||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
        (Zarith_shim.z_eqb errno_post errno_pre)))
    (z_mem errno_post ftell_errno_set)

(** val ftell_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let ftell_post_verified errno_pre res errno_post =
  (||)
    ((&&) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
      (z_mem errno_post ftell_errno_set))
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
      (Zarith_shim.z_eqb errno_post errno_pre))

(** val ungetc_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let ungetc_post_upstream c res =
  (||) (Zarith_shim.z_eqb res c) (Zarith_shim.z_eqb res eOF_VAL)

(** val ungetc_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool **)

let ungetc_post_verified c res =
  (||) (Zarith_shim.z_eqb res (c99_uchar_of_int c))
    (Zarith_shim.z_eqb res eOF_VAL)

(** val fgetpos_post_upstream : Zarith_shim.z -> bool -> bool **)

let fgetpos_post_upstream _ pos_init =
  pos_init

(** val fgetpos_post_verified : Zarith_shim.z -> bool -> bool **)

let fgetpos_post_verified res pos_init =
  (||) (negb (Zarith_shim.z_eqb res Zarith_shim.z_zero)) pos_init

(** val strnlen_upstream : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let strnlen_upstream =
  Zarith_shim.z_min

(** val strnlen_verified : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let strnlen_verified acsl_sl n0 =
  if Zarith_shim.z_leb Zarith_shim.z_zero acsl_sl
  then Zarith_shim.z_min acsl_sl n0
  else n0

(** val strncat_len_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let strncat_len_upstream dst_len acsl_sl n0 =
  Zarith_shim.z_add dst_len (strnlen_upstream acsl_sl n0)

(** val strncat_len_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let strncat_len_verified dst_len acsl_sl n0 =
  Zarith_shim.z_add dst_len (strnlen_verified acsl_sl n0)

(** val strtod_assigns_upstream : bool -> zone **)

let strtod_assigns_upstream = function
| true -> (slot_range lOC_ENDPTR) :: []
| false -> []

(** val strtod_assigns_verified : bool -> zone **)

let strtod_assigns_verified = function
| true -> (slot_range lOC_ENDPTR) :: ((slot_range lOC_ERRNO) :: [])
| false -> (slot_range lOC_ERRNO) :: []

(** val strtol_cannot_convert_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let strtol_cannot_convert_post_upstream _ res errno_post =
  (&&) (Zarith_shim.z_eqb res Zarith_shim.z_zero)
    (Zarith_shim.z_eqb errno_post eRRNO_EINVAL)

(** val strtol_cannot_convert_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z
    -> Zarith_shim.z -> bool **)

let strtol_cannot_convert_post_verified errno_pre res errno_post has_endptr endptr_post nptr =
  (&&)
    ((&&) (Zarith_shim.z_eqb res Zarith_shim.z_zero)
      ((||) (Zarith_shim.z_eqb errno_post errno_pre)
        (Zarith_shim.z_eqb errno_post eRRNO_EINVAL)))
    ((||) (negb has_endptr) (Zarith_shim.z_eqb endptr_post nptr))

type libc5_fn =
| FnRand48
| FnPosixMemalign
| FnUnsetenv
| FnMkstemp
| FnStrsep
| FnCtermid
| FnStrerror
| FnStrsignal

(** val libc5_assigns_upstream : libc5_fn -> Zarith_shim.z -> zone **)

let libc5_assigns_upstream f n0 =
  match f with
  | FnRand48 ->
    (span_range lOC_RANDOM48_COUNTER (Zarith_shim.z_2p1 Zarith_shim.z_one)) :: []
  | FnStrsep -> (span_range lOC_STRINGP_BUF n0) :: []
  | _ -> []

(** val libc5_assigns_verified : libc5_fn -> Zarith_shim.z -> zone **)

let libc5_assigns_verified f n0 =
  match f with
  | FnRand48 ->
    (span_range lOC_RANDOM48_COUNTER (Zarith_shim.z_2p1 Zarith_shim.z_one)) :: (
      (span_range lOC_XSUBI (Zarith_shim.z_2p1 Zarith_shim.z_one)) :: [])
  | FnPosixMemalign ->
    (slot_range lOC_MEMPTR) :: ((slot_range lOC_GLOBAL_HEAP) :: [])
  | FnStrsep ->
    (slot_range lOC_STRINGP) :: ((span_range lOC_STRINGP_BUF n0) :: [])
  | FnCtermid -> (span_range lOC_CTERMID_BUF n0) :: []
  | FnStrerror -> (slot_range lOC_FC_STRERROR) :: []
  | FnStrsignal -> (slot_range lOC_FC_STRSIGNAL) :: []
  | _ -> (slot_range lOC_ERRNO) :: []

type libc6_fn =
| FnMbsrtowcs
| FnWcsrtombs
| FnWcsxfrm
| FnArgzMutate
| FnArgzExtract

(** val libc6_assigns_upstream : libc6_fn -> Zarith_shim.z -> zone **)

let libc6_assigns_upstream f n0 =
  match f with
  | FnWcsxfrm -> (span_range lOC_WCSXFRM_DST Zarith_shim.z_one) :: []
  | FnArgzMutate -> (slot_range lOC_ARGZ_LEN) :: []
  | FnArgzExtract -> []
  | _ -> (span_range lOC_MBS_DST n0) :: []

(** val libc6_assigns_verified : libc6_fn -> Zarith_shim.z -> zone **)

let libc6_assigns_verified f n0 =
  match f with
  | FnWcsxfrm -> (span_range lOC_WCSXFRM_DST n0) :: []
  | FnArgzMutate ->
    (slot_range lOC_ARGZ_PTR) :: ((slot_range lOC_ARGZ_LEN) :: ((slot_range
                                                                  lOC_GLOBAL_HEAP) :: []))
  | FnArgzExtract -> (span_range lOC_ARGZ_ARGV n0) :: []
  | _ ->
    (span_range lOC_MBS_DST n0) :: ((slot_range lOC_MBS_SRC_PTR) :: (
      (slot_range lOC_ERRNO) :: []))

(** val ascii_tolower : Zarith_shim.z -> Zarith_shim.z **)

let ascii_tolower c =
  let u = c99_uchar_of_int c in
  if (&&)
       (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))) u)
       (Zarith_shim.z_leb u (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))
  then Zarith_shim.z_add u (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))
  else u

(** val strcasecmp_upstream : bstring -> bstring -> Zarith_shim.z **)

let rec strcasecmp_upstream s1 s2 =
  match s1 with
  | [] ->
    (match s2 with
     | [] -> Zarith_shim.z_zero
     | c2 :: _ -> ascii_tolower c2)
  | c1 :: t1 ->
    (match s2 with
     | [] -> Zarith_shim.z_opp (ascii_tolower c1)
     | c2 :: t2 ->
       let d = Zarith_shim.z_sub (ascii_tolower c2) (ascii_tolower c1) in
       if Zarith_shim.z_eqb d Zarith_shim.z_zero
       then strcasecmp_upstream t1 t2
       else d)

(** val strcasecmp_verified : bstring -> bstring -> Zarith_shim.z **)

let rec strcasecmp_verified s1 s2 =
  match s1 with
  | [] ->
    (match s2 with
     | [] -> Zarith_shim.z_zero
     | c2 :: _ -> Zarith_shim.z_opp (ascii_tolower c2))
  | c1 :: t1 ->
    (match s2 with
     | [] -> ascii_tolower c1
     | c2 :: t2 ->
       let d = Zarith_shim.z_sub (ascii_tolower c1) (ascii_tolower c2) in
       if Zarith_shim.z_eqb d Zarith_shim.z_zero
       then strcasecmp_verified t1 t2
       else d)

(** val isspace_c99 : Zarith_shim.z -> bool **)

let isspace_c99 c =
  (||)
    ((||)
      ((||)
        ((||)
          ((||)
            (Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one))))))
            (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))
          (Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one)))))
        (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p Zarith_shim.z_one)))))
      (Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))

(** val isblank_upstream : Zarith_shim.z -> Zarith_shim.z **)

let isblank_upstream c =
  if (||)
       ((||)
         (Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))
         (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))
       (isspace_c99 c)
  then Zarith_shim.z_one
  else Zarith_shim.z_zero

(** val isblank_verified : Zarith_shim.z -> Zarith_shim.z **)

let isblank_verified c =
  if (||)
       (Zarith_shim.z_eqb c (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))
       (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
  then Zarith_shim.z_one
  else Zarith_shim.z_zero

type scanf_arg_type =
| SATIntPtr
| SATFloatPtr
| SATDoublePtr

type scanf_spec0 =
| SSpecPercent
| SSpecInt of bool
| SSpecFloat of bool
| SSpecDouble of bool

type scanf_outcome =
| ScanfOk of Zarith_shim.z * int * Zarith_shim.z list
| ScanfUB of ksa_err

(** val scanf_exec_upstream_aux :
    scanf_spec0 list -> scanf_arg_type list -> Zarith_shim.z -> int ->
    Zarith_shim.z list -> scanf_outcome **)

let rec scanf_exec_upstream_aux fmt args assigned consumed written =
  match fmt with
  | [] -> ScanfOk (assigned, consumed, (rev written))
  | s :: rest ->
    (match s with
     | SSpecPercent -> ScanfOk (assigned, consumed, (rev written))
     | SSpecInt suppress ->
       if suppress
       then (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | _ :: args' ->
               scanf_exec_upstream_aux rest args' assigned (Stdlib.succ
                 consumed) written)
       else (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | s0 :: args' ->
               (match s0 with
                | SATIntPtr ->
                  scanf_exec_upstream_aux rest args'
                    (Zarith_shim.z_add assigned Zarith_shim.z_one)
                    (Stdlib.succ consumed) ((c_int_size CIKInt) :: written)
                | _ -> ScanfUB KErrTypeMismatch))
     | SSpecFloat suppress ->
       if suppress
       then (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | _ :: args' ->
               scanf_exec_upstream_aux rest args' assigned (Stdlib.succ
                 consumed) written)
       else (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | s0 :: args' ->
               (match s0 with
                | SATDoublePtr ->
                  scanf_exec_upstream_aux rest args'
                    (Zarith_shim.z_add assigned Zarith_shim.z_one)
                    (Stdlib.succ consumed)
                    ((c_float_size CFKDouble) :: written)
                | _ -> ScanfUB KErrTypeMismatch))
     | SSpecDouble suppress ->
       if suppress
       then (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | _ :: args' ->
               scanf_exec_upstream_aux rest args' assigned (Stdlib.succ
                 consumed) written)
       else (match args with
             | [] -> ScanfUB KErrOutOfBounds
             | s0 :: args' ->
               (match s0 with
                | SATDoublePtr ->
                  scanf_exec_upstream_aux rest args'
                    (Zarith_shim.z_add assigned Zarith_shim.z_one)
                    (Stdlib.succ consumed)
                    ((c_float_size CFKDouble) :: written)
                | _ -> ScanfUB KErrTypeMismatch)))

(** val scanf_exec_upstream :
    scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome **)

let scanf_exec_upstream fmt args _ =
  scanf_exec_upstream_aux fmt args Zarith_shim.z_zero 0 []

(** val scanf_exec_verified_aux :
    scanf_spec0 list -> scanf_arg_type list -> int -> Zarith_shim.z -> int ->
    Zarith_shim.z list -> scanf_outcome **)

let rec scanf_exec_verified_aux fmt args max_ok assigned consumed written =
  match fmt with
  | [] -> ScanfOk (assigned, consumed, (rev written))
  | s :: rest ->
    (match s with
     | SSpecPercent ->
       scanf_exec_verified_aux rest args max_ok assigned consumed written
     | SSpecInt suppress ->
       if suppress
       then ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               scanf_exec_verified_aux rest args m' assigned consumed written)
               max_ok)
       else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               match args with
               | [] -> ScanfUB KErrOutOfBounds
               | s0 :: args' ->
                 (match s0 with
                  | SATIntPtr ->
                    scanf_exec_verified_aux rest args' m'
                      (Zarith_shim.z_add assigned Zarith_shim.z_one)
                      (Stdlib.succ consumed) ((c_int_size CIKInt) :: written)
                  | _ -> ScanfUB KErrTypeMismatch))
               max_ok)
     | SSpecFloat suppress ->
       if suppress
       then ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               scanf_exec_verified_aux rest args m' assigned consumed written)
               max_ok)
       else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               match args with
               | [] -> ScanfUB KErrOutOfBounds
               | s0 :: args' ->
                 (match s0 with
                  | SATFloatPtr ->
                    scanf_exec_verified_aux rest args' m'
                      (Zarith_shim.z_add assigned Zarith_shim.z_one)
                      (Stdlib.succ consumed)
                      ((c_float_size CFKFloat) :: written)
                  | _ -> ScanfUB KErrTypeMismatch))
               max_ok)
     | SSpecDouble suppress ->
       if suppress
       then ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               scanf_exec_verified_aux rest args m' assigned consumed written)
               max_ok)
       else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ -> ScanfOk (assigned, consumed,
               (rev written)))
               (fun m' ->
               match args with
               | [] -> ScanfUB KErrOutOfBounds
               | s0 :: args' ->
                 (match s0 with
                  | SATDoublePtr ->
                    scanf_exec_verified_aux rest args' m'
                      (Zarith_shim.z_add assigned Zarith_shim.z_one)
                      (Stdlib.succ consumed)
                      ((c_float_size CFKDouble) :: written)
                  | _ -> ScanfUB KErrTypeMismatch))
               max_ok))

(** val scanf_exec_verified :
    scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome **)

let scanf_exec_verified fmt args max_ok =
  scanf_exec_verified_aux fmt args max_ok Zarith_shim.z_zero 0 []

(** val imaxdiv_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let imaxdiv_pre_upstream numer denom =
  (&&) (negb (Zarith_shim.z_eqb denom Zarith_shim.z_zero))
    ((||)
      (negb (Zarith_shim.z_eqb denom (Zarith_shim.z_opp Zarith_shim.z_one)))
      (negb
        (Zarith_shim.z_eqb (Int64.signed (Int64.neg (Int64.repr numer)))
          numer)))

(** val imaxdiv_pre_verified : Zarith_shim.z -> Zarith_shim.z -> bool **)

let imaxdiv_pre_verified numer denom =
  (&&) (negb (Zarith_shim.z_eqb denom Zarith_shim.z_zero))
    (negb
      ((&&) (Zarith_shim.z_eqb numer Int64.min_signed)
        (Zarith_shim.z_eqb denom (Zarith_shim.z_opp Zarith_shim.z_one))))

(** val imaxdiv_exec_verified :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) ksa_res **)

let imaxdiv_exec_verified numer denom =
  if imaxdiv_pre_verified numer denom
  then KOk ((Zarith_shim.z_quot numer denom), (Zarith_shim.z_rem numer denom))
  else KErr KErrDomain

(** val valid_dirfd : Zarith_shim.z -> bool **)

let valid_dirfd fd =
  (||) (Zarith_shim.z_eqb fd aT_FDCWD)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero fd)
      (Zarith_shim.z_ltb fd fC_MAX_OPEN_FILES))

(** val renameat_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let renameat_pre_upstream oldfd newfd =
  (&&) (valid_dirfd oldfd)
    ((||) (Zarith_shim.z_eqb oldfd aT_FDCWD)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero newfd)
        (Zarith_shim.z_ltb newfd fC_MAX_OPEN_FILES)))

(** val renameat_pre_verified : Zarith_shim.z -> Zarith_shim.z -> bool **)

let renameat_pre_verified oldfd newfd =
  (&&) (valid_dirfd oldfd) (valid_dirfd newfd)

(** val perror_pre_upstream : bstring option -> bool **)

let perror_pre_upstream = function
| Some _ -> true
| None -> false

(** val perror_pre_verified : bstring option -> bool **)

let perror_pre_verified _ =
  true

type fp_class =
| FPZero
| FPSubnormal
| FPNormal
| FPInf
| FPNaN

(** val fp_is_finite_cls : fp_class -> bool **)

let fp_is_finite_cls = function
| FPInf -> false
| FPNaN -> false
| _ -> true

(** val fp_is_inf_cls : fp_class -> bool **)

let fp_is_inf_cls = function
| FPInf -> true
| _ -> false

(** val fp_is_nan_cls : fp_class -> bool **)

let fp_is_nan_cls = function
| FPNaN -> true
| _ -> false

(** val fp_is_zero_cls : fp_class -> bool **)

let fp_is_zero_cls = function
| FPZero -> true
| _ -> false

(** val f64_sign : Zarith_shim.z -> bool **)

let f64_sign bits =
  Zarith_shim.z_eqb
    (Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))
      Zarith_shim.z_one)
    Zarith_shim.z_one

(** val f64_exp : Zarith_shim.z -> Zarith_shim.z **)

let f64_exp bits =
  Zarith_shim.z_land
    (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))

(** val f64_mant : Zarith_shim.z -> Zarith_shim.z **)

let f64_mant bits =
  Zarith_shim.z_land bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))

(** val f64_classify : Zarith_shim.z -> fp_class **)

let f64_classify bits =
  let e = f64_exp bits in
  let m = f64_mant bits in
  if Zarith_shim.z_eqb e (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))
  then if Zarith_shim.z_eqb m Zarith_shim.z_zero then FPInf else FPNaN
  else if Zarith_shim.z_eqb e Zarith_shim.z_zero
       then if Zarith_shim.z_eqb m Zarith_shim.z_zero
            then FPZero
            else FPSubnormal
       else FPNormal

(** val f32_sign : Zarith_shim.z -> bool **)

let f32_sign bits =
  Zarith_shim.z_eqb
    (Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      Zarith_shim.z_one)
    Zarith_shim.z_one

(** val f32_exp : Zarith_shim.z -> Zarith_shim.z **)

let f32_exp bits =
  Zarith_shim.z_land
    (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val f32_mant : Zarith_shim.z -> Zarith_shim.z **)

let f32_mant bits =
  Zarith_shim.z_land bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))

(** val f32_classify : Zarith_shim.z -> fp_class **)

let f32_classify bits =
  let e = f32_exp bits in
  let m = f32_mant bits in
  if Zarith_shim.z_eqb e (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  then if Zarith_shim.z_eqb m Zarith_shim.z_zero then FPInf else FPNaN
  else if Zarith_shim.z_eqb e Zarith_shim.z_zero
       then if Zarith_shim.z_eqb m Zarith_shim.z_zero
            then FPZero
            else FPSubnormal
       else FPNormal

(** val f32_EXPF_LO_UP : Zarith_shim.z **)

let f32_EXPF_LO_UP =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val f32_EXPF_LO_VER : Zarith_shim.z **)

let f32_EXPF_LO_VER =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val f32_EXPF_HI : Zarith_shim.z **)

let f32_EXPF_HI =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))

(** val frexp_check_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let frexp_check_post_upstream _ r_bits =
  (&&) (negb (f64_sign r_bits))
    (Zarith_shim.z_eqb (f64_exp r_bits) (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))

(** val frexp_check_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool **)

let frexp_check_post_verified x_bits r_bits =
  (&&) (eqb (f64_sign r_bits) (f64_sign x_bits))
    (Zarith_shim.z_eqb (f64_exp r_bits) (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))

(** val frexp_b64_normal_bits :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let frexp_b64_normal_bits x_bits =
  let s = if f64_sign x_bits then Zarith_shim.z_one else Zarith_shim.z_zero in
  let m = f64_mant x_bits in
  let e = f64_exp x_bits in
  let r_bits =
    Zarith_shim.z_lor
      (Zarith_shim.z_shiftl s (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))
      (Zarith_shim.z_lor
        (Zarith_shim.z_shiftl (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))) (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
        m)
  in
  (r_bits,
  (Zarith_shim.z_sub e (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))

type fmod_behavior =
| FmodNormal
| FmodDomainError
| FmodNanArg

(** val fmod_behaviors_upstream :
    fp_class -> fp_class -> fmod_behavior list **)

let fmod_behaviors_upstream cx cy =
  app
    (if (&&) ((&&) (fp_is_finite_cls cx) (negb (fp_is_nan_cls cy)))
          (negb (fp_is_zero_cls cy))
     then FmodNormal :: []
     else [])
    (app
      (if (||) (fp_is_inf_cls cx) (fp_is_zero_cls cy)
       then FmodDomainError :: []
       else [])
      (if (||) (fp_is_nan_cls cx) (fp_is_nan_cls cy)
       then FmodNanArg :: []
       else []))

(** val fmod_behaviors_verified :
    fp_class -> fp_class -> fmod_behavior list **)

let fmod_behaviors_verified cx cy =
  app
    (if (&&) ((&&) (fp_is_finite_cls cx) (negb (fp_is_nan_cls cy)))
          (negb (fp_is_zero_cls cy))
     then FmodNormal :: []
     else [])
    (app
      (if (&&) ((&&) (negb (fp_is_nan_cls cx)) (negb (fp_is_nan_cls cy)))
            ((||) (fp_is_inf_cls cx) (fp_is_zero_cls cy))
       then FmodDomainError :: []
       else [])
      (if (||) (fp_is_nan_cls cx) (fp_is_nan_cls cy)
       then FmodNanArg :: []
       else []))

(** val sqrt_exact_eq_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sqrt_exact_eq_upstream x_num x_den r_num r_den =
  Zarith_shim.z_eqb (Zarith_shim.z_mul (Zarith_shim.z_mul r_num r_num) x_den)
    (Zarith_shim.z_mul (Zarith_shim.z_mul x_num r_den) r_den)

(** val sqrt_rounded_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sqrt_rounded_post_verified x_num x_den r_num r_den =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero x_num)
          (Zarith_shim.z_ltb Zarith_shim.z_zero x_den))
        (Zarith_shim.z_leb Zarith_shim.z_zero r_num))
      (Zarith_shim.z_ltb Zarith_shim.z_zero r_den))
    (if Zarith_shim.z_eqb r_num Zarith_shim.z_zero
     then Zarith_shim.z_eqb x_num Zarith_shim.z_zero
     else (&&)
            (Zarith_shim.z_leb
              (Zarith_shim.z_mul
                (Zarith_shim.z_mul
                  (Zarith_shim.z_sub
                    (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
                      r_num)
                    Zarith_shim.z_one)
                  (Zarith_shim.z_sub
                    (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
                      r_num)
                    Zarith_shim.z_one))
                x_den)
              (Zarith_shim.z_mul
                (Zarith_shim.z_mul
                  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                    Zarith_shim.z_one)) x_num)
                  r_den)
                r_den))
            (Zarith_shim.z_leb
              (Zarith_shim.z_mul
                (Zarith_shim.z_mul
                  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                    Zarith_shim.z_one)) x_num)
                  r_den)
                r_den)
              (Zarith_shim.z_mul
                (Zarith_shim.z_mul
                  (Zarith_shim.z_add
                    (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
                      r_num)
                    Zarith_shim.z_one)
                  (Zarith_shim.z_add
                    (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
                      r_num)
                    Zarith_shim.z_one))
                x_den)))

(** val atan2_assigns_upstream : zone **)

let atan2_assigns_upstream =
  []

(** val atan2_assigns_verified : zone **)

let atan2_assigns_verified =
  { br_base = lOC_ERRNO; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: []

(** val f32_ordered_key : Zarith_shim.z -> Zarith_shim.z **)

let f32_ordered_key bits =
  let mag =
    Zarith_shim.z_land bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))))))))))))))))))
  in
  if f32_sign bits then Zarith_shim.z_opp mag else mag

(** val expf_no_error_guard_upstream : Zarith_shim.z -> bool **)

let expf_no_error_guard_upstream x_bits =
  (&&)
    ((&&) (fp_is_finite_cls (f32_classify x_bits))
      (Zarith_shim.z_leb (f32_ordered_key f32_EXPF_LO_UP)
        (f32_ordered_key x_bits)))
    (Zarith_shim.z_leb (f32_ordered_key x_bits) (f32_ordered_key f32_EXPF_HI))

(** val expf_no_error_guard_verified : Zarith_shim.z -> bool **)

let expf_no_error_guard_verified x_bits =
  (&&)
    ((&&) (fp_is_finite_cls (f32_classify x_bits))
      (Zarith_shim.z_leb (f32_ordered_key f32_EXPF_LO_VER)
        (f32_ordered_key x_bits)))
    (Zarith_shim.z_leb (f32_ordered_key x_bits) (f32_ordered_key f32_EXPF_HI))

(** val powf_finite_guard_upstream : Zarith_shim.z -> bool **)

let powf_finite_guard_upstream mag_exp =
  Zarith_shim.z_ltb mag_exp (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))

(** val powf_finite_guard_verified : Zarith_shim.z -> bool **)

let powf_finite_guard_verified mag_exp =
  Zarith_shim.z_ltb mag_exp (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))))

(** val finite_double_upstream : Zarith_shim.z -> bool **)

let finite_double_upstream bits =
  negb
    (Zarith_shim.z_eqb
      (Zarith_shim.z_shiftr
        (Zarith_shim.z_land
          (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
            Zarith_shim.z_one))))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          Zarith_shim.z_one)))))))))))))))
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))

(** val finite_double_verified : Zarith_shim.z -> bool **)

let finite_double_verified bits =
  negb
    (Zarith_shim.z_eqb
      (Zarith_shim.z_land
        (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          Zarith_shim.z_one))))))
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))

type float_macro_id =
| FM_FLT_MAX
| FM_FLT_MIN
| FM_FLT_EPSILON
| FM_FLT_TRUE_MIN
| FM_DBL_MAX

(** val float_macro_kind_upstream : float_macro_id -> c_float_kind **)

let float_macro_kind_upstream _ =
  CFKDouble

(** val float_macro_kind_verified : float_macro_id -> c_float_kind **)

let float_macro_kind_verified = function
| FM_DBL_MAX -> CFKDouble
| _ -> CFKFloat

(** val fE_ALL_EXCEPT : Zarith_shim.z **)

let fE_ALL_EXCEPT =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val fE_DEFAULT_STATE : Zarith_shim.z **)

let fE_DEFAULT_STATE =
  Zarith_shim.z_zero

type fenv_ptr =
| FenvDflSentinel
| FenvValidPtr of Zarith_shim.z
| FenvNullPtr

(** val fesetenv_upstream : fenv_ptr -> Zarith_shim.z ksa_res **)

let fesetenv_upstream = function
| FenvValidPtr v -> KOk v
| _ -> KErr KErrCrash

(** val fesetenv_verified : fenv_ptr -> Zarith_shim.z ksa_res **)

let fesetenv_verified = function
| FenvDflSentinel -> KOk fE_DEFAULT_STATE
| FenvValidPtr v -> KOk v
| FenvNullPtr -> KErr KErrCrash

(** val feupdateenv_upstream :
    Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res **)

let feupdateenv_upstream cur = function
| FenvValidPtr v ->
  KOk (Zarith_shim.z_lor v (Zarith_shim.z_land cur fE_ALL_EXCEPT))
| _ -> KErr KErrCrash

(** val feupdateenv_verified :
    Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res **)

let feupdateenv_verified cur = function
| FenvDflSentinel ->
  KOk
    (Zarith_shim.z_lor fE_DEFAULT_STATE
      (Zarith_shim.z_land cur fE_ALL_EXCEPT))
| FenvValidPtr v ->
  KOk (Zarith_shim.z_lor v (Zarith_shim.z_land cur fE_ALL_EXCEPT))
| FenvNullPtr -> KErr KErrCrash

(** val fetestexcept_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fetestexcept_upstream hw_state _ =
  Zarith_shim.z_land fE_ALL_EXCEPT hw_state

(** val fetestexcept_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fetestexcept_verified hw_state excepts =
  Zarith_shim.z_land (Zarith_shim.z_land fE_ALL_EXCEPT hw_state) excepts

(** val atomic_load_upstream :
    c_int_kind -> Zarith_shim.z -> Zarith_shim.z **)

let atomic_load_upstream k raw_bits =
  Zarith_shim.z_land raw_bits
    (Zarith_shim.z_sub
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (c_int_bits k))
      Zarith_shim.z_one)

(** val atomic_load_verified :
    c_int_kind -> Zarith_shim.z -> Zarith_shim.z **)

let atomic_load_verified k raw_bits =
  let bits = c_int_bits k in
  let u =
    Zarith_shim.z_land raw_bits
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
        Zarith_shim.z_one)
  in
  if c_int_signed k
  then if Zarith_shim.z_leb
            (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
              (Zarith_shim.z_sub bits Zarith_shim.z_one))
            u
       then Zarith_shim.z_sub u
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
       else u
  else u

(** val atomic_store_size_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let atomic_store_size_upstream ptr_sz _ =
  ptr_sz

(** val atomic_store_size_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let atomic_store_size_verified _ obj_sz =
  obj_sz

(** val atomic_store_postinc_upstream :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let atomic_store_postinc_upstream idx =
  ((Zarith_shim.z_add idx (Zarith_shim.z_2p Zarith_shim.z_one)),
    (Zarith_shim.z_add idx Zarith_shim.z_one))

(** val atomic_store_postinc_verified :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let atomic_store_postinc_verified idx =
  ((Zarith_shim.z_add idx Zarith_shim.z_one), idx)

(** val u64_byte : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let u64_byte v shift =
  Zarith_shim.z_land (Zarith_shim.z_shiftr v shift) (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val u64_to_be_bytes : Zarith_shim.z -> Zarith_shim.z list **)

let u64_to_be_bytes v =
  (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: (
    (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: (
    (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: (
    (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: (
    (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))) :: ((u64_byte v
                                                      (Zarith_shim.z_2p
                                                      (Zarith_shim.z_2p
                                                      (Zarith_shim.z_2p
                                                      (Zarith_shim.z_2p
                                                      Zarith_shim.z_one))))) :: (
    (u64_byte v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))) :: ((u64_byte v Zarith_shim.z_zero) :: [])))))))

(** val be_bytes_to_z_acc :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec be_bytes_to_z_acc acc = function
| [] -> acc
| b :: rest ->
  be_bytes_to_z_acc
    (Zarith_shim.z_add
      (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))))))
      b)
    rest

(** val be_bytes_to_z : Zarith_shim.z list -> Zarith_shim.z **)

let be_bytes_to_z bs =
  be_bytes_to_z_acc Zarith_shim.z_zero bs

(** val be_cas_desired_bytes_upstream :
    Zarith_shim.z -> int -> Zarith_shim.z list **)

let be_cas_desired_bytes_upstream desired obj_sz =
  firstn obj_sz (u64_to_be_bytes desired)

(** val be_cas_desired_bytes_verified :
    Zarith_shim.z -> int -> Zarith_shim.z list **)

let be_cas_desired_bytes_verified desired obj_sz =
  skipn
    (sub (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))))) obj_sz)
    (u64_to_be_bytes desired)

(** val sym_atomic_fetch_sub_8_expected : bstring **)

let sym_atomic_fetch_sub_8_expected =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))) :: [])))))))))))))))))))

(** val sym_atomic_fetch_sub_8_upstream : bstring **)

let sym_atomic_fetch_sub_8_upstream =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))) :: []))))))))))))))))))))

(** val gcc_atomic_fetch_sub_syms_upstream : bstring list **)

let gcc_atomic_fetch_sub_syms_upstream =
  sym_atomic_fetch_sub_8_upstream :: []

(** val gcc_atomic_fetch_sub_syms_verified : bstring list **)

let gcc_atomic_fetch_sub_syms_verified =
  sym_atomic_fetch_sub_8_expected :: []

(** val bstring_mem : bstring -> bstring list -> bool **)

let rec bstring_mem s = function
| [] -> false
| y :: ys -> (||) (bstring_eqb s y) (bstring_mem s ys)

(** val resolve_gcc_atomic_symbol_upstream : bstring -> bool **)

let resolve_gcc_atomic_symbol_upstream sym =
  bstring_mem sym gcc_atomic_fetch_sub_syms_upstream

(** val resolve_gcc_atomic_symbol_verified : bstring -> bool **)

let resolve_gcc_atomic_symbol_verified sym =
  bstring_mem sym gcc_atomic_fetch_sub_syms_verified

(** val ePERM : Zarith_shim.z **)

let ePERM =
  Zarith_shim.z_one

(** val eAGAIN : Zarith_shim.z **)

let eAGAIN =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val eINVAL : Zarith_shim.z **)

let eINVAL =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val eDEADLK : Zarith_shim.z **)

let eDEADLK =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val eOWNERDEAD : Zarith_shim.z **)

let eOWNERDEAD =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))

(** val eNOTRECOVERABLE : Zarith_shim.z **)

let eNOTRECOVERABLE =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))

(** val cLOCK_REALTIME : Zarith_shim.z **)

let cLOCK_REALTIME =
  Zarith_shim.z_zero

(** val cLOCK_MONOTONIC : Zarith_shim.z **)

let cLOCK_MONOTONIC =
  Zarith_shim.z_one

(** val cLOCK_PROCESS_CPUTIME_ID : Zarith_shim.z **)

let cLOCK_PROCESS_CPUTIME_ID =
  (Zarith_shim.z_2p Zarith_shim.z_one)

(** val cLOCK_THREAD_CPUTIME_ID : Zarith_shim.z **)

let cLOCK_THREAD_CPUTIME_ID =
  (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val cLOCK_MONOTONIC_RAW : Zarith_shim.z **)

let cLOCK_MONOTONIC_RAW =
  (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

(** val cLOCK_REALTIME_COARSE : Zarith_shim.z **)

let cLOCK_REALTIME_COARSE =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))

(** val cLOCK_MONOTONIC_COARSE : Zarith_shim.z **)

let cLOCK_MONOTONIC_COARSE =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val cLOCK_BOOTTIME : Zarith_shim.z **)

let cLOCK_BOOTTIME =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val mSG_TRUNC : Zarith_shim.z **)

let mSG_TRUNC =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val eAI_BADFLAGS : Zarith_shim.z **)

let eAI_BADFLAGS =
  Zarith_shim.z_opp Zarith_shim.z_one

(** val eAI_NONAME : Zarith_shim.z **)

let eAI_NONAME =
  Zarith_shim.z_opp (Zarith_shim.z_2p Zarith_shim.z_one)

(** val eAI_AGAIN : Zarith_shim.z **)

let eAI_AGAIN =
  Zarith_shim.z_opp (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val eAI_FAIL : Zarith_shim.z **)

let eAI_FAIL =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

(** val eAI_FAMILY : Zarith_shim.z **)

let eAI_FAMILY =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val eAI_SOCKTYPE : Zarith_shim.z **)

let eAI_SOCKTYPE =
  Zarith_shim.z_opp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val eAI_SERVICE : Zarith_shim.z **)

let eAI_SERVICE =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val eAI_MEMORY : Zarith_shim.z **)

let eAI_MEMORY =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val eAI_SYSTEM : Zarith_shim.z **)

let eAI_SYSTEM =
  Zarith_shim.z_opp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val eAI_OVERFLOW : Zarith_shim.z **)

let eAI_OVERFLOW =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val fC_MAX_OPEN_FILES0 : Zarith_shim.z **)

let fC_MAX_OPEN_FILES0 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val lOC_OPTARG_DEREF : loc_id **)

let lOC_OPTARG_DEREF =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_OPTIND : loc_id **)

let lOC_OPTIND =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))

(** val lOC_OPTERR : loc_id **)

let lOC_OPTERR =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val lOC_OPTOPT : loc_id **)

let lOC_OPTOPT =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val has_flag : Zarith_shim.z -> Zarith_shim.z -> bool **)

let has_flag flags mask0 =
  negb (Zarith_shim.z_eqb (Zarith_shim.z_land flags mask0) Zarith_shim.z_zero)

(** val strftime_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let strftime_post_upstream max res =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero res) (Zarith_shim.z_ltb res max)

(** val strftime_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool **)

let strftime_post_verified max res =
  if Zarith_shim.z_eqb max Zarith_shim.z_zero
  then Zarith_shim.z_eqb res Zarith_shim.z_zero
  else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
         (Zarith_shim.z_ltb res max)

(** val clock_supported_upstream : Zarith_shim.z -> bool **)

let clock_supported_upstream clk =
  (||) (Zarith_shim.z_eqb clk cLOCK_REALTIME)
    (Zarith_shim.z_eqb clk cLOCK_MONOTONIC)

(** val clock_supported_verified : Zarith_shim.z -> bool **)

let clock_supported_verified clk =
  z_mem clk
    (cLOCK_REALTIME :: (cLOCK_MONOTONIC :: (cLOCK_PROCESS_CPUTIME_ID :: (cLOCK_THREAD_CPUTIME_ID :: (cLOCK_MONOTONIC_RAW :: (cLOCK_REALTIME_COARSE :: (cLOCK_MONOTONIC_COARSE :: (cLOCK_BOOTTIME :: []))))))))

(** val clock_gettime_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let clock_gettime_post_upstream clk res =
  if clock_supported_upstream clk
  then Zarith_shim.z_eqb res Zarith_shim.z_zero
  else Zarith_shim.z_eqb res eINVAL

(** val clock_gettime_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let clock_gettime_post_verified clk res err =
  if clock_supported_verified clk
  then (||) (Zarith_shim.z_eqb res Zarith_shim.z_zero)
         ((&&) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
           (Zarith_shim.z_eqb err eINVAL))
  else (&&) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
         (Zarith_shim.z_eqb err eINVAL)

(** val timegm_post_upstream : Zarith_shim.z -> bool **)

let timegm_post_upstream res =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    (Zarith_shim.z_leb Zarith_shim.z_zero res)

(** val timegm_post_verified : Zarith_shim.z -> bool **)

let timegm_post_verified res =
  c_int_in_range CIKLong res

(** val ctime_r_assigns_upstream : loc_id -> zone **)

let ctime_r_assigns_upstream buf =
  { br_base = buf; br_lo = Zarith_shim.z_zero; br_hi =
    Zarith_shim.z_one } :: []

(** val ctime_r_assigns_verified : loc_id -> zone **)

let ctime_r_assigns_verified buf =
  { br_base = buf; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))) } :: []

(** val setitimer_post_upstream : bool -> bool -> bool **)

let setitimer_post_upstream _ old_init =
  old_init

(** val setitimer_post_verified : bool -> bool -> bool **)

let setitimer_post_verified old_is_null old_init =
  if old_is_null then true else old_init

(** val iov_total_bytes : Zarith_shim.z list -> Zarith_shim.z **)

let rec iov_total_bytes = function
| [] -> Zarith_shim.z_zero
| n0 :: ns -> Zarith_shim.z_add n0 (iov_total_bytes ns)

(** val recvmsg_post_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let recvmsg_post_upstream iovlens res =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
      (Zarith_shim.z_leb res (Z.of_nat (length iovlens))))

(** val recvmsg_post_verified :
    Zarith_shim.z list -> bool -> Zarith_shim.z -> bool **)

let recvmsg_post_verified iovlens msg_trunc res =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    (if msg_trunc
     then Zarith_shim.z_leb Zarith_shim.z_zero res
     else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
            (Zarith_shim.z_leb res (iov_total_bytes iovlens)))

(** val accept_assigns_upstream :
    loc_id -> loc_id -> Zarith_shim.z -> zone **)

let accept_assigns_upstream sock_loc addr_loc addr_len =
  { br_base = sock_loc; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: ({ br_base = addr_loc; br_lo =
    Zarith_shim.z_zero; br_hi = addr_len } :: [])

(** val accept_assigns_verified :
    loc_id -> loc_id -> loc_id -> Zarith_shim.z -> bool -> zone **)

let accept_assigns_verified sock_loc addr_loc addrlen_loc addr_len = function
| true ->
  { br_base = sock_loc; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: ({ br_base = lOC_ERRNO; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: [])
| false ->
  { br_base = sock_loc; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: ({ br_base = addr_loc; br_lo =
    Zarith_shim.z_zero; br_hi = addr_len } :: ({ br_base = addrlen_loc;
    br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: ({ br_base = lOC_ERRNO; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: [])))

(** val getsockname_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let getsockname_post_upstream old_len new_len =
  Zarith_shim.z_leb new_len old_len

(** val getsockname_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let getsockname_post_verified old_len new_len written_bytes =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero new_len)
    (Zarith_shim.z_eqb written_bytes (Zarith_shim.z_min old_len new_len))

(** val recv_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let recv_post_upstream len _ res init_bytes =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
        (Zarith_shim.z_leb res len))
      (Zarith_shim.z_eqb init_bytes res))

(** val recv_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let recv_post_verified len flags res init_bytes =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
      (if has_flag flags mSG_TRUNC
       then Zarith_shim.z_eqb init_bytes (Zarith_shim.z_min res len)
       else (&&) (Zarith_shim.z_leb res len)
              (Zarith_shim.z_eqb init_bytes res)))

(** val getaddrinfo_errors_upstream : Zarith_shim.z list **)

let getaddrinfo_errors_upstream =
  Zarith_shim.z_zero :: (eAI_AGAIN :: (eAI_BADFLAGS :: (eAI_FAIL :: (eAI_FAMILY :: (eAI_MEMORY :: (eAI_SERVICE :: (eAI_SOCKTYPE :: (eAI_SYSTEM :: []))))))))

(** val getaddrinfo_errors_verified : Zarith_shim.z list **)

let getaddrinfo_errors_verified =
  Zarith_shim.z_zero :: (eAI_AGAIN :: (eAI_BADFLAGS :: (eAI_FAIL :: (eAI_FAMILY :: (eAI_MEMORY :: (eAI_NONAME :: (eAI_OVERFLOW :: (eAI_SERVICE :: (eAI_SOCKTYPE :: (eAI_SYSTEM :: []))))))))))

(** val getaddrinfo_post_upstream : Zarith_shim.z -> bool **)

let getaddrinfo_post_upstream res =
  z_mem res getaddrinfo_errors_upstream

(** val getaddrinfo_post_verified : Zarith_shim.z -> bool **)

let getaddrinfo_post_verified res =
  z_mem res getaddrinfo_errors_verified

(** val dup_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let dup_post_upstream fildes res =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    ((&&) (Zarith_shim.z_leb fildes res)
      (Zarith_shim.z_ltb res fC_MAX_OPEN_FILES0))

(** val dup_post_verified : Zarith_shim.z -> bool **)

let dup_post_verified res =
  (||) (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero res)
      (Zarith_shim.z_ltb res fC_MAX_OPEN_FILES0))

(** val getgroups_assigns_upstream : zone **)

let getgroups_assigns_upstream =
  []

(** val getgroups_assigns_verified : loc_id -> Zarith_shim.z -> zone **)

let getgroups_assigns_verified grouplist_loc gidsetsize =
  if Zarith_shim.z_ltb Zarith_shim.z_zero gidsetsize
  then { br_base = grouplist_loc; br_lo = Zarith_shim.z_zero; br_hi =
         (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)) gidsetsize) } :: ({ br_base =
         lOC_ERRNO; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)) } :: [])
  else { br_base = lOC_ERRNO; br_lo = Zarith_shim.z_zero; br_hi =
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)) } :: []

(** val getopt_assigns_upstream : zone **)

let getopt_assigns_upstream =
  { br_base = lOC_OPTARG_DEREF; br_lo = Zarith_shim.z_zero; br_hi =
    Zarith_shim.z_one } :: ({ br_base = lOC_OPTIND; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: ({ br_base = lOC_OPTERR; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: ({ br_base = lOC_OPTOPT; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: [])))

(** val getopt_assigns_verified : zone **)

let getopt_assigns_verified =
  { br_base = lOC_OPTARG; br_lo = Zarith_shim.z_zero; br_hi =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) } :: ({ br_base = lOC_OPTIND; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: ({ br_base = lOC_OPTERR; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: ({ br_base = lOC_OPTOPT; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: [])))

(** val getopt_long_longopts_pre_upstream : c_qual -> bool -> bool **)

let getopt_long_longopts_pre_upstream q readable =
  (&&) readable (negb q.cq_const)

(** val getopt_long_longopts_pre_verified : c_qual -> bool -> bool **)

let getopt_long_longopts_pre_verified _ readable =
  readable

(** val pthread_cond_wait_post_upstream : Zarith_shim.z -> bool **)

let pthread_cond_wait_post_upstream res =
  Zarith_shim.z_eqb res Zarith_shim.z_zero

(** val pthread_cond_wait_errors_verified : Zarith_shim.z list **)

let pthread_cond_wait_errors_verified =
  Zarith_shim.z_zero :: (eINVAL :: (ePERM :: []))

(** val pthread_cond_wait_post_verified : Zarith_shim.z -> bool **)

let pthread_cond_wait_post_verified res =
  z_mem res pthread_cond_wait_errors_verified

(** val pthread_mutex_lock_errors_upstream : Zarith_shim.z list **)

let pthread_mutex_lock_errors_upstream =
  Zarith_shim.z_zero :: (eAGAIN :: (eINVAL :: (eDEADLK :: [])))

(** val pthread_mutex_lock_errors_verified : Zarith_shim.z list **)

let pthread_mutex_lock_errors_verified =
  Zarith_shim.z_zero :: (eAGAIN :: (eINVAL :: (eDEADLK :: (eOWNERDEAD :: (eNOTRECOVERABLE :: [])))))

(** val pthread_mutex_lock_post_upstream : Zarith_shim.z -> bool **)

let pthread_mutex_lock_post_upstream res =
  z_mem res pthread_mutex_lock_errors_upstream

(** val pthread_mutex_lock_post_verified : Zarith_shim.z -> bool **)

let pthread_mutex_lock_post_verified res =
  z_mem res pthread_mutex_lock_errors_verified

(** val pthread_once_assigns_upstream : loc_id -> zone **)

let pthread_once_assigns_upstream once_loc =
  { br_base = once_loc; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: []

(** val pthread_once_assigns_verified : loc_id -> zone -> zone **)

let pthread_once_assigns_verified once_loc cb_footprint =
  { br_base = once_loc; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: cb_footprint

(** val pthread_sigmask_post_upstream : Zarith_shim.z -> bool **)

let pthread_sigmask_post_upstream res =
  (||) (Zarith_shim.z_eqb res Zarith_shim.z_zero)
    (Zarith_shim.z_eqb res (Zarith_shim.z_opp Zarith_shim.z_one))

(** val pthread_sigmask_errors_verified : Zarith_shim.z list **)

let pthread_sigmask_errors_verified =
  Zarith_shim.z_zero :: (eINVAL :: [])

(** val pthread_sigmask_post_verified : Zarith_shim.z -> bool **)

let pthread_sigmask_post_verified res =
  z_mem res pthread_sigmask_errors_verified

(** val msgrcv_assigns_upstream : loc_id -> Zarith_shim.z -> zone **)

let msgrcv_assigns_upstream msgp_loc msgsz =
  { br_base = msgp_loc; br_lo = Zarith_shim.z_zero; br_hi = msgsz } :: []

(** val msgrcv_assigns_verified : loc_id -> Zarith_shim.z -> zone **)

let msgrcv_assigns_verified msgp_loc msgsz =
  { br_base = msgp_loc; br_lo = Zarith_shim.z_zero; br_hi =
    (Zarith_shim.z_add (c_int_size CIKLong) msgsz) } :: ({ br_base =
    lOC_ERRNO; br_lo = Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)) } :: [])

(** val utimensat_assigns_upstream : loc_id -> zone **)

let utimensat_assigns_upstream fs_loc =
  { br_base = fs_loc; br_lo = Zarith_shim.z_zero; br_hi =
    Zarith_shim.z_one } :: []

(** val utimensat_assigns_verified : loc_id -> zone **)

let utimensat_assigns_verified fs_loc =
  { br_base = fs_loc; br_lo = Zarith_shim.z_zero; br_hi =
    Zarith_shim.z_one } :: ({ br_base = lOC_ERRNO; br_lo = Zarith_shim.z_zero;
    br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)) } :: [])

(** val waitpid_post_upstream : Zarith_shim.z -> bool -> bool -> bool **)

let waitpid_post_upstream res stat_is_null stat_init =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero res) (negb stat_is_null)
  then stat_init
  else true

(** val waitpid_post_verified : Zarith_shim.z -> bool -> bool -> bool **)

let waitpid_post_verified res stat_is_null stat_init =
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero res) (negb stat_is_null)
  then stat_init
  else true

(** val sendfile_post_upstream : bool -> bool -> bool **)

let sendfile_post_upstream _ off_init =
  off_init

(** val sendfile_post_verified : bool -> bool -> bool **)

let sendfile_post_verified off_is_null off_init =
  if off_is_null then true else off_init

(** val pselect_const_pre_upstream :
    c_qual -> c_qual -> bool -> bool -> bool **)

let pselect_const_pre_upstream timeout_q sigmask_q timeout_readable sigmask_readable =
  (&&)
    ((&&) ((&&) timeout_readable (negb timeout_q.cq_const)) sigmask_readable)
    (negb sigmask_q.cq_const)

(** val pselect_const_pre_verified :
    c_qual -> c_qual -> bool -> bool -> bool **)

let pselect_const_pre_verified _ _ =
  (&&)

(** val setrlimit_assigns_upstream : loc_id -> loc_id -> zone **)

let setrlimit_assigns_upstream rlim_state_loc rlp_loc =
  { br_base = rlim_state_loc; br_lo = Zarith_shim.z_zero; br_hi =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))) } :: ({ br_base = rlp_loc; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))) } :: [])

(** val setrlimit_assigns_verified : loc_id -> zone **)

let setrlimit_assigns_verified rlim_state_loc =
  { br_base = rlim_state_loc; br_lo = Zarith_shim.z_zero; br_hi =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))) } :: ({ br_base = lOC_ERRNO; br_lo =
    Zarith_shim.z_zero; br_hi = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)) } :: [])

(** val lOC_PIPE_STATUS : loc_id **)

let lOC_PIPE_STATUS =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val lOC_FC_FOPEN_ARR : loc_id **)

let lOC_FC_FOPEN_ARR =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lOC_ICONV_OUTBUF : loc_id **)

let lOC_ICONV_OUTBUF =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lOC_ICONV_INBUF_PTR : loc_id **)

let lOC_ICONV_INBUF_PTR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lOC_ICONV_OUTBUF_PTR : loc_id **)

let lOC_ICONV_OUTBUF_PTR =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lOC_ICONV_INLEFT : loc_id **)

let lOC_ICONV_INLEFT =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lOC_ICONV_OUTLEFT : loc_id **)

let lOC_ICONV_OUTLEFT =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val strlcat_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let strlcat_post_upstream _ s0 _ d_post res =
  Zarith_shim.z_eqb res (Zarith_shim.z_add d_post s0)

(** val strlcat_post_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let strlcat_post_verified d0 s0 n0 _ res =
  Zarith_shim.z_eqb res (Zarith_shim.z_add (Zarith_shim.z_min d0 n0) s0)

(** val pclose_assigns_upstream : zone **)

let pclose_assigns_upstream =
  []

(** val pclose_assigns_verified : zone **)

let pclose_assigns_verified =
  (slot_range lOC_PIPE_STATUS) :: []

(** val realpath_bhv_active_upstream :
    Zarith_shim.z -> bool -> bool -> bool -> bool **)

let realpath_bhv_active_upstream idx file_nonnull res_nonnull allocable =
  if Zarith_shim.z_eqb idx Zarith_shim.z_zero
  then negb file_nonnull
  else if Zarith_shim.z_eqb idx Zarith_shim.z_one
       then (&&) ((&&) file_nonnull (negb res_nonnull)) allocable
       else if Zarith_shim.z_eqb idx (Zarith_shim.z_2p Zarith_shim.z_one)
            then (&&) ((&&) file_nonnull (negb res_nonnull)) (negb allocable)
            else if Zarith_shim.z_eqb idx (Zarith_shim.z_2p1
                      Zarith_shim.z_one)
                 then (&&) file_nonnull res_nonnull
                 else if Zarith_shim.z_eqb idx (Zarith_shim.z_2p
                           (Zarith_shim.z_2p Zarith_shim.z_one))
                      then file_nonnull
                      else false

(** val realpath_bhv_active_verified :
    Zarith_shim.z -> bool -> bool -> bool -> bool **)

let realpath_bhv_active_verified idx file_nonnull res_nonnull allocable =
  if Zarith_shim.z_eqb idx Zarith_shim.z_zero
  then negb file_nonnull
  else if Zarith_shim.z_eqb idx Zarith_shim.z_one
       then (&&) ((&&) file_nonnull (negb res_nonnull)) allocable
       else if Zarith_shim.z_eqb idx (Zarith_shim.z_2p Zarith_shim.z_one)
            then (&&) ((&&) file_nonnull (negb res_nonnull)) (negb allocable)
            else if Zarith_shim.z_eqb idx (Zarith_shim.z_2p1
                      Zarith_shim.z_one)
                 then (&&) file_nonnull res_nonnull
                 else false

(** val count_active :
    (Zarith_shim.z -> bool -> bool -> bool -> bool) -> int -> bool -> bool ->
    bool -> Zarith_shim.z **)

let count_active fn n0 f r a =
  Z.of_nat (length (filter (fun idx -> fn (Z.of_nat idx) f r a) (seq 0 n0)))

(** val realpath_disjoint_ok_upstream : bool -> bool -> bool -> bool **)

let realpath_disjoint_ok_upstream f r a =
  Zarith_shim.z_eqb
    (count_active realpath_bhv_active_upstream (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))) f r a)
    Zarith_shim.z_one

(** val realpath_disjoint_ok_verified : bool -> bool -> bool -> bool **)

let realpath_disjoint_ok_verified f r a =
  Zarith_shim.z_eqb
    (count_active realpath_bhv_active_verified (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ 0)))) f r a)
    Zarith_shim.z_one

(** val freopen_post_upstream : loc_id -> loc_id -> bool **)

let freopen_post_upstream _ res_loc =
  (||) (Zarith_shim.z_eqb res_loc Zarith_shim.z_zero)
    (Zarith_shim.z_eqb res_loc lOC_FC_FOPEN_ARR)

(** val freopen_post_verified : loc_id -> loc_id -> bool **)

let freopen_post_verified stream_loc res_loc =
  (||) (Zarith_shim.z_eqb res_loc Zarith_shim.z_zero)
    (Zarith_shim.z_eqb res_loc stream_loc)

(** val iconv_written_c99 : Zarith_shim.z -> zone **)

let iconv_written_c99 outlen =
  (span_range lOC_ICONV_OUTBUF outlen) :: ((slot_range lOC_ICONV_INBUF_PTR) :: (
    (slot_range lOC_ICONV_OUTBUF_PTR) :: ((slot_range lOC_ICONV_INLEFT) :: (
    (slot_range lOC_ICONV_OUTLEFT) :: ((slot_range lOC_ERRNO) :: [])))))

(** val iconv_assigns_upstream : Zarith_shim.z -> zone **)

let iconv_assigns_upstream _ =
  (span_range lOC_ICONV_OUTBUF Zarith_shim.z_one) :: []

(** val iconv_assigns_verified : Zarith_shim.z -> zone **)

let iconv_assigns_verified =
  iconv_written_c99

(** val format_length_reads_upstream : loc_id -> Zarith_shim.z -> zone **)

let format_length_reads_upstream _ _ =
  []

(** val format_length_reads_verified : loc_id -> Zarith_shim.z -> zone **)

let format_length_reads_verified fmt len =
  (span_range fmt (Zarith_shim.z_add len Zarith_shim.z_one)) :: []

(** val wformat_length_reads_upstream : loc_id -> Zarith_shim.z -> zone **)

let wformat_length_reads_upstream _ _ =
  []

(** val wformat_length_reads_verified : loc_id -> Zarith_shim.z -> zone **)

let wformat_length_reads_verified fmt wlen =
  (span_range fmt
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
      (Zarith_shim.z_add wlen Zarith_shim.z_one))) :: []

(** val assoc_z_lookup :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z **)

let rec assoc_z_lookup k = function
| [] -> Zarith_shim.z_zero
| p :: tl ->
  let (id, v) = p in if Zarith_shim.z_eqb k id then v else assoc_z_lookup k tl

(** val assoc_ltype_lookup :
    Zarith_shim.z -> (Zarith_shim.z * ltype) list -> ltype **)

let rec assoc_ltype_lookup k = function
| [] -> LTInt
| p :: tl ->
  let (id, ty) = p in
  if Zarith_shim.z_eqb k id then ty else assoc_ltype_lookup k tl

(** val assoc_sg_lookup :
    node_id -> (node_id * sg_status) list -> sg_status **)

let rec assoc_sg_lookup k = function
| [] -> { sg_is_root = false; sg_root = k }
| p :: tl ->
  let (id, st) = p in
  if Zarith_shim.z_eqb k id then st else assoc_sg_lookup k tl

(** val api_zone_mem : Zarith_shim.z -> Zarith_shim.z -> zone -> bool **)

let api_zone_mem =
  zone_mem

(** val api_c_int_in_range : c_int_kind -> Zarith_shim.z -> bool **)

let api_c_int_in_range =
  c_int_in_range

(** val api_var_scanf_arg_dir : scanf_spec -> arg_dir **)

let api_var_scanf_arg_dir =
  scanf_arg_dir

(** val api_var_scanf_arg_dir_upstream : scanf_spec -> arg_dir **)

let api_var_scanf_arg_dir_upstream =
  scanf_arg_dir_upstream

(** val api_var_type_scanf_format :
    scanf_spec list -> (scanf_spec * arg_dir) list **)

let api_var_type_scanf_format =
  type_scanf_format

(** val api_var_infer_scanf_spec :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let api_var_infer_scanf_spec =
  infer_scanf_spec_from_arg

(** val api_var_infer_scanf_spec_upstream :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let api_var_infer_scanf_spec_upstream =
  infer_scanf_spec_from_arg_upstream

(** val api_var_static_string : global_format_var -> bstring option **)

let api_var_static_string =
  static_string

(** val api_var_static_string_upstream :
    global_format_var -> bstring option **)

let api_var_static_string_upstream =
  static_string_upstream

(** val api_var_printf_s_precond :
    c_str_buf -> Zarith_shim.z option -> bool **)

let api_var_printf_s_precond =
  printf_s_precond

(** val api_var_printf_s_precond_upstream :
    c_str_buf -> Zarith_shim.z option -> bool **)

let api_var_printf_s_precond_upstream =
  printf_s_precond_upstream

(** val api_var_printf_s_precond_plan : precision_spec -> var_acsl_plan **)

let api_var_printf_s_precond_plan =
  printf_s_precond_plan

(** val api_var_parse_precision_literal :
    Zarith_shim.z -> precision_spec ksa_res **)

let api_var_parse_precision_literal =
  parse_precision_literal

(** val api_var_parse_precision_literal_upstream :
    Zarith_shim.z -> precision_spec ksa_res **)

let api_var_parse_precision_literal_upstream =
  parse_precision_literal_upstream

(** val api_var_scanf_ensures_init :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool **)

let api_var_scanf_ensures_init =
  scanf_ensures_init_b

(** val api_var_scanf_ensures_init_upstream : bool -> bool **)

let api_var_scanf_ensures_init_upstream =
  scanf_ensures_init_upstream_b

(** val api_var_scanf_init_plan :
    bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
    option * Zarith_shim.z **)

let api_var_scanf_init_plan =
  scanf_init_plan

(** val api_var_buffer_get : bstring -> int -> Zarith_shim.z * int **)

let api_var_buffer_get =
  buffer_get

(** val api_var_buffer_get_upstream :
    bstring -> int -> Zarith_shim.z * int **)

let api_var_buffer_get_upstream =
  buffer_get_upstream

(** val api_var_parse_scanset : bstring -> int -> (bstring * int) ksa_res **)

let api_var_parse_scanset =
  parse_scanset

(** val api_var_parse_scanset_upstream :
    bstring -> int -> (bstring * int) ksa_res **)

let api_var_parse_scanset_upstream =
  parse_scanset_upstream

(** val api_var_parse_scanf_spec :
    bstring -> (scanf_spec * bstring) ksa_res **)

let api_var_parse_scanf_spec =
  parse_scanf_spec

(** val api_var_format_of_ikind :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let api_var_format_of_ikind =
  format_of_ikind

(** val api_var_format_of_ikind_upstream :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let api_var_format_of_ikind_upstream =
  format_of_ikind_upstream

(** val api_var_va_start_find_vpar : va_formal list -> va_formal ksa_res **)

let api_var_va_start_find_vpar =
  va_start_find_vpar

(** val api_var_va_start_find_vpar_upstream :
    va_formal list -> va_formal ksa_res **)

let api_var_va_start_find_vpar_upstream =
  va_start_find_vpar_upstream

(** val api_var_type_int_lm :
    length_modifier -> scanf_conv -> c_int_kind option **)

let api_var_type_int_lm =
  type_int_lm

(** val api_var_type_int_lm_upstream :
    length_modifier -> scanf_conv -> c_int_kind option **)

let api_var_type_int_lm_upstream =
  type_int_lm_upstream

(** val api_var_funptr_compat :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let api_var_funptr_compat =
  funptr_compat

(** val api_var_funptr_compat_upstream :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let api_var_funptr_compat_upstream =
  funptr_compat_upstream

(** val api_var_default_arg_promote : var_ctype -> var_ctype **)

let api_var_default_arg_promote =
  default_arg_promote

(** val api_var_dispatch_overload :
    overload_fun -> var_ctype list -> overload_variant ksa_res **)

let api_var_dispatch_overload =
  dispatch_overload

(** val api_ana_expand_destructors :
    prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
    prog_stmts * stmt_id list **)

let api_ana_expand_destructors =
  expand_destructors_verified

(** val api_ana_expand_destructors_upstream :
    prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
    prog_stmts * stmt_id list **)

let api_ana_expand_destructors_upstream =
  expand_destructors_upstream

(** val api_ana_switch_dispatch :
    prog_stmts -> stmt_id list -> stmt_id -> Zarith_shim.z -> stmt_id **)

let api_ana_switch_dispatch =
  switch_dispatch

(** val api_ana_may_overlap_lval : lval -> lval -> bool **)

let api_ana_may_overlap_lval =
  may_overlap_lval_verified

(** val api_ana_may_overlap_lval_upstream : lval -> lval -> bool **)

let api_ana_may_overlap_lval_upstream =
  may_overlap_lval_upstream

(** val api_ana_has_unseq_conflict : mem_access -> mem_access -> bool **)

let api_ana_has_unseq_conflict =
  has_unseq_conflict_verified

(** val api_ana_has_unseq_conflict_upstream :
    mem_access -> mem_access -> bool **)

let api_ana_has_unseq_conflict_upstream =
  has_unseq_conflict_upstream

(** val api_ana_find_offset :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let api_ana_find_offset =
  find_offset_verified

(** val api_ana_find_offset_upstream :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let api_ana_find_offset_upstream =
  find_offset_upstream

(** val api_ana_struct_size_aligned :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z * Zarith_shim.z **)

let api_ana_struct_size_aligned =
  struct_size_aligned

(** val api_ana_service_graph_compute :
    cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
    sg_status **)

let api_ana_service_graph_compute edges order init_list query =
  service_graph_compute_verified edges order (fun v ->
    assoc_sg_lookup v init_list) query

(** val api_ana_service_graph_compute_upstream :
    cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
    sg_status **)

let api_ana_service_graph_compute_upstream edges order init_list query =
  service_graph_compute_upstream edges order (fun v ->
    assoc_sg_lookup v init_list) query

(** val api_ana_exn_dispatch :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let api_ana_exn_dispatch =
  exn_dispatch_verified

(** val api_ana_exn_dispatch_upstream :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let api_ana_exn_dispatch_upstream =
  exn_dispatch_upstream

(** val api_ana_logic_deps_pred : acsl_pred -> dep_summary **)

let api_ana_logic_deps_pred =
  logic_deps_pred_verified

(** val api_ana_logic_deps_pred_upstream : acsl_pred -> dep_summary **)

let api_ana_logic_deps_pred_upstream =
  logic_deps_pred_upstream

(** val api_ana_loop_annot_target :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let api_ana_loop_annot_target =
  loop_annot_target_verified

(** val api_ana_loop_annot_target_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let api_ana_loop_annot_target_upstream =
  loop_annot_target_upstream

(** val api_ana_resolve_contract_label :
    bool -> logic_label -> logic_label ksa_res **)

let api_ana_resolve_contract_label =
  resolve_contract_label_verified

(** val api_ana_resolve_contract_label_upstream :
    bool -> logic_label -> logic_label ksa_res **)

let api_ana_resolve_contract_label_upstream =
  resolve_contract_label_upstream

(** val api_ana_filecheck_expr : fc_env -> fc_expr -> fc_typ option **)

let api_ana_filecheck_expr =
  filecheck_expr

(** val api_ana_filecheck_stmt : fc_env -> fc_typ -> fc_stmt -> bool **)

let api_ana_filecheck_stmt =
  filecheck_stmt

(** val api_print_c_stmt : c_stmt -> c_tok list **)

let api_print_c_stmt =
  print_c_stmt

(** val api_print_c_stmt_upstream : c_stmt -> c_tok list **)

let api_print_c_stmt_upstream =
  print_c_stmt_upstream

(** val api_parse_c_stmt : c_tok list -> c_stmt ksa_res **)

let api_parse_c_stmt =
  parse_c_stmt

(** val api_print_lterm : bool -> lterm -> lt_tok list **)

let api_print_lterm =
  print_lterm_raw

(** val api_print_lterm_upstream : bool -> lterm -> lt_tok list **)

let api_print_lterm_upstream =
  print_lterm_upstream_raw

(** val api_parse_lterm :
    (Zarith_shim.z * ltype) list -> lt_tok list -> lterm ksa_res **)

let api_parse_lterm ty_list ts =
  parse_lterm (fun id -> assoc_ltype_lookup id ty_list) ts

(** val api_eval_lterm :
    (Zarith_shim.z * Zarith_shim.z) list -> lterm ->
    Zarith_shim.z * Zarith_shim.z **)

let api_eval_lterm env_list t =
  eval_lterm (fun id -> assoc_z_lookup id env_list) t

(** val api_elide_if_goto :
    Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let api_elide_if_goto =
  elide_if_goto

(** val api_elide_if_goto_upstream :
    Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let api_elide_if_goto_upstream =
  elide_if_goto_upstream

(** val api_encode_c_string : bstring -> bstring **)

let api_encode_c_string =
  encode_c_string

(** val api_encode_asm_string_upstream : bstring -> bstring **)

let api_encode_asm_string_upstream =
  encode_asm_string_upstream

(** val api_decode_c_string : bstring -> bstring ksa_res **)

let api_decode_c_string =
  decode_c_string

(** val api_unspec_seq_open : bool -> bool -> bool -> bstring **)

let api_unspec_seq_open =
  unspec_seq_open

(** val api_unspec_seq_open_upstream : bool -> bool -> bool -> bstring **)

let api_unspec_seq_open_upstream =
  unspec_seq_open_upstream

(** val api_scan_ghost_comment : bstring -> (bstring * bstring) ksa_res **)

let api_scan_ghost_comment =
  scan_ghost_comment

(** val api_needs_lexpr_inner_parens : Zarith_shim.z -> bool **)

let api_needs_lexpr_inner_parens =
  needs_lexpr_inner_parens

(** val api_needs_lexpr_inner_parens_upstream :
    acsl_compound_kind -> Zarith_shim.z -> bool **)

let api_needs_lexpr_inner_parens_upstream =
  needs_lexpr_inner_parens_upstream

(** val api_print_acsl_label : bstring -> bstring **)

let api_print_acsl_label =
  print_acsl_label

(** val api_print_acsl_label_upstream : bstring -> bstring **)

let api_print_acsl_label_upstream =
  print_acsl_label_upstream

(** val api_parse_acsl_label : bstring -> bstring ksa_res **)

let api_parse_acsl_label =
  parse_acsl_label

(** val api_fold_pand_chain : named_pred -> named_pred **)

let api_fold_pand_chain =
  fold_pand_chain

(** val api_fold_pand_chain_upstream : named_pred -> named_pred **)

let api_fold_pand_chain_upstream =
  fold_pand_chain_upstream

(** val api_print_attrparam : attrparam -> ap_tok list **)

let api_print_attrparam =
  print_attrparam

(** val api_print_attrparam_upstream : attrparam -> ap_tok list **)

let api_print_attrparam_upstream =
  print_attrparam_upstream

(** val api_parse_attrparam : ap_tok list -> attrparam ksa_res **)

let api_parse_attrparam =
  parse_attrparam

(** val api_print_c_expr : c_expr -> ce_tok list **)

let api_print_c_expr =
  print_c_expr

(** val api_parse_c_expr : ce_tok list -> c_expr ksa_res **)

let api_parse_c_expr =
  parse_c_expr

(** val api_print_acsl_pred : acsl_pred0 -> apred_tok list **)

let api_print_acsl_pred =
  print_acsl_pred

(** val api_parse_acsl_pred : apred_tok list -> acsl_pred0 ksa_res **)

let api_parse_acsl_pred =
  parse_acsl_pred

(** val api_libc_memset : int -> Zarith_shim.z -> Zarith_shim.z list **)

let api_libc_memset =
  memset_verified

(** val api_libc_memset_post : Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_libc_memset_post =
  memset_post_verified

(** val api_libc_memset_post_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_libc_memset_post_upstream =
  memset_post_upstream

(** val api_libc_memchr_idx :
    Zarith_shim.z list -> Zarith_shim.z -> int option **)

let api_libc_memchr_idx =
  memchr_idx_verified

(** val api_libc_memchr_idx_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> int option **)

let api_libc_memchr_idx_upstream =
  memchr_idx_upstream

(** val api_libc_ftell_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_ftell_post =
  ftell_post_verified

(** val api_libc_ftell_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_ftell_post_upstream =
  ftell_post_upstream

(** val api_libc_ungetc_post : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_ungetc_post =
  ungetc_post_verified

(** val api_libc_ungetc_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_ungetc_post_upstream =
  ungetc_post_upstream

(** val api_libc_fgetpos_post : Zarith_shim.z -> bool -> bool **)

let api_libc_fgetpos_post =
  fgetpos_post_verified

(** val api_libc_fgetpos_post_upstream : Zarith_shim.z -> bool -> bool **)

let api_libc_fgetpos_post_upstream =
  fgetpos_post_upstream

(** val api_libc_strnlen : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_libc_strnlen =
  strnlen_verified

(** val api_libc_strnlen_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_libc_strnlen_upstream =
  strnlen_upstream

(** val api_libc_strncat_len :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_libc_strncat_len =
  strncat_len_verified

(** val api_libc_strncat_len_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_libc_strncat_len_upstream =
  strncat_len_upstream

(** val api_libc_strtod_assigns : bool -> zone **)

let api_libc_strtod_assigns =
  strtod_assigns_verified

(** val api_libc_strtod_assigns_upstream : bool -> zone **)

let api_libc_strtod_assigns_upstream =
  strtod_assigns_upstream

(** val api_libc_strtol_cannot_convert_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z
    -> Zarith_shim.z -> bool **)

let api_libc_strtol_cannot_convert_post =
  strtol_cannot_convert_post_verified

(** val api_libc_strtol_cannot_convert_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_strtol_cannot_convert_post_upstream =
  strtol_cannot_convert_post_upstream

(** val api_libc5_assigns : libc5_fn -> Zarith_shim.z -> zone **)

let api_libc5_assigns =
  libc5_assigns_verified

(** val api_libc5_assigns_upstream : libc5_fn -> Zarith_shim.z -> zone **)

let api_libc5_assigns_upstream =
  libc5_assigns_upstream

(** val api_libc6_assigns : libc6_fn -> Zarith_shim.z -> zone **)

let api_libc6_assigns =
  libc6_assigns_verified

(** val api_libc6_assigns_upstream : libc6_fn -> Zarith_shim.z -> zone **)

let api_libc6_assigns_upstream =
  libc6_assigns_upstream

(** val api_libc_strcasecmp : bstring -> bstring -> Zarith_shim.z **)

let api_libc_strcasecmp =
  strcasecmp_verified

(** val api_libc_strcasecmp_upstream : bstring -> bstring -> Zarith_shim.z **)

let api_libc_strcasecmp_upstream =
  strcasecmp_upstream

(** val api_libc_isblank : Zarith_shim.z -> Zarith_shim.z **)

let api_libc_isblank =
  isblank_verified

(** val api_libc_isblank_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_libc_isblank_upstream =
  isblank_upstream

(** val api_libc_scanf_exec :
    scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome **)

let api_libc_scanf_exec =
  scanf_exec_verified

(** val api_libc_scanf_exec_upstream :
    scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome **)

let api_libc_scanf_exec_upstream =
  scanf_exec_upstream

(** val api_libc_imaxdiv_pre : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_imaxdiv_pre =
  imaxdiv_pre_verified

(** val api_libc_imaxdiv_pre_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_imaxdiv_pre_upstream =
  imaxdiv_pre_upstream

(** val api_libc_imaxdiv_exec :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) ksa_res **)

let api_libc_imaxdiv_exec =
  imaxdiv_exec_verified

(** val api_libc_renameat_pre : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_renameat_pre =
  renameat_pre_verified

(** val api_libc_renameat_pre_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_libc_renameat_pre_upstream =
  renameat_pre_upstream

(** val api_libc_perror_pre : bstring option -> bool **)

let api_libc_perror_pre =
  perror_pre_verified

(** val api_libc_perror_pre_upstream : bstring option -> bool **)

let api_libc_perror_pre_upstream =
  perror_pre_upstream

(** val api_math_f64_classify : Zarith_shim.z -> fp_class **)

let api_math_f64_classify =
  f64_classify

(** val api_math_f32_classify : Zarith_shim.z -> fp_class **)

let api_math_f32_classify =
  f32_classify

(** val api_math_frexp_check_post : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_math_frexp_check_post =
  frexp_check_post_verified

(** val api_math_frexp_check_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_math_frexp_check_post_upstream =
  frexp_check_post_upstream

(** val api_math_frexp_b64_normal_bits :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_math_frexp_b64_normal_bits =
  frexp_b64_normal_bits

(** val api_math_fmod_behaviors :
    fp_class -> fp_class -> fmod_behavior list **)

let api_math_fmod_behaviors =
  fmod_behaviors_verified

(** val api_math_fmod_behaviors_upstream :
    fp_class -> fp_class -> fmod_behavior list **)

let api_math_fmod_behaviors_upstream =
  fmod_behaviors_upstream

(** val api_math_sqrt_rounded_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_math_sqrt_rounded_post =
  sqrt_rounded_post_verified

(** val api_math_sqrt_exact_eq_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_math_sqrt_exact_eq_upstream =
  sqrt_exact_eq_upstream

(** val api_math_atan2_assigns : zone **)

let api_math_atan2_assigns =
  atan2_assigns_verified

(** val api_math_atan2_assigns_upstream : zone **)

let api_math_atan2_assigns_upstream =
  atan2_assigns_upstream

(** val api_math_expf_no_error_guard : Zarith_shim.z -> bool **)

let api_math_expf_no_error_guard =
  expf_no_error_guard_verified

(** val api_math_expf_no_error_guard_upstream : Zarith_shim.z -> bool **)

let api_math_expf_no_error_guard_upstream =
  expf_no_error_guard_upstream

(** val api_math_powf_finite_guard : Zarith_shim.z -> bool **)

let api_math_powf_finite_guard =
  powf_finite_guard_verified

(** val api_math_powf_finite_guard_upstream : Zarith_shim.z -> bool **)

let api_math_powf_finite_guard_upstream =
  powf_finite_guard_upstream

(** val api_math_finite_double : Zarith_shim.z -> bool **)

let api_math_finite_double =
  finite_double_verified

(** val api_math_finite_double_upstream : Zarith_shim.z -> bool **)

let api_math_finite_double_upstream =
  finite_double_upstream

(** val api_math_float_macro_kind : float_macro_id -> c_float_kind **)

let api_math_float_macro_kind =
  float_macro_kind_verified

(** val api_math_float_macro_kind_upstream :
    float_macro_id -> c_float_kind **)

let api_math_float_macro_kind_upstream =
  float_macro_kind_upstream

(** val api_fenv_fesetenv : fenv_ptr -> Zarith_shim.z ksa_res **)

let api_fenv_fesetenv =
  fesetenv_verified

(** val api_fenv_fesetenv_upstream : fenv_ptr -> Zarith_shim.z ksa_res **)

let api_fenv_fesetenv_upstream =
  fesetenv_upstream

(** val api_fenv_feupdateenv :
    Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res **)

let api_fenv_feupdateenv =
  feupdateenv_verified

(** val api_fenv_feupdateenv_upstream :
    Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res **)

let api_fenv_feupdateenv_upstream =
  feupdateenv_upstream

(** val api_fenv_fetestexcept :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_fenv_fetestexcept =
  fetestexcept_verified

(** val api_fenv_fetestexcept_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_fenv_fetestexcept_upstream =
  fetestexcept_upstream

(** val api_atomic_load : c_int_kind -> Zarith_shim.z -> Zarith_shim.z **)

let api_atomic_load =
  atomic_load_verified

(** val api_atomic_load_upstream :
    c_int_kind -> Zarith_shim.z -> Zarith_shim.z **)

let api_atomic_load_upstream =
  atomic_load_upstream

(** val api_atomic_store_size :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_atomic_store_size =
  atomic_store_size_verified

(** val api_atomic_store_size_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_atomic_store_size_upstream =
  atomic_store_size_upstream

(** val api_atomic_store_postinc :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_atomic_store_postinc =
  atomic_store_postinc_verified

(** val api_atomic_store_postinc_upstream :
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_atomic_store_postinc_upstream =
  atomic_store_postinc_upstream

(** val api_atomic_be_cas_bytes :
    Zarith_shim.z -> int -> Zarith_shim.z list **)

let api_atomic_be_cas_bytes =
  be_cas_desired_bytes_verified

(** val api_atomic_be_cas_bytes_upstream :
    Zarith_shim.z -> int -> Zarith_shim.z list **)

let api_atomic_be_cas_bytes_upstream =
  be_cas_desired_bytes_upstream

(** val api_atomic_be_bytes_to_z : Zarith_shim.z list -> Zarith_shim.z **)

let api_atomic_be_bytes_to_z =
  be_bytes_to_z

(** val api_atomic_resolve_gcc_sym : bstring -> bool **)

let api_atomic_resolve_gcc_sym =
  resolve_gcc_atomic_symbol_verified

(** val api_atomic_resolve_gcc_sym_upstream : bstring -> bool **)

let api_atomic_resolve_gcc_sym_upstream =
  resolve_gcc_atomic_symbol_upstream

(** val api_posix_strftime_post : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_strftime_post =
  strftime_post_verified

(** val api_posix_strftime_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_strftime_post_upstream =
  strftime_post_upstream

(** val api_posix_clock_gettime_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_clock_gettime_post =
  clock_gettime_post_verified

(** val api_posix_clock_gettime_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_clock_gettime_post_upstream =
  clock_gettime_post_upstream

(** val api_posix_timegm_post : Zarith_shim.z -> bool **)

let api_posix_timegm_post =
  timegm_post_verified

(** val api_posix_timegm_post_upstream : Zarith_shim.z -> bool **)

let api_posix_timegm_post_upstream =
  timegm_post_upstream

(** val api_posix_ctime_r_assigns : loc_id -> zone **)

let api_posix_ctime_r_assigns =
  ctime_r_assigns_verified

(** val api_posix_ctime_r_assigns_upstream : loc_id -> zone **)

let api_posix_ctime_r_assigns_upstream =
  ctime_r_assigns_upstream

(** val api_posix_setitimer_post : bool -> bool -> bool **)

let api_posix_setitimer_post =
  setitimer_post_verified

(** val api_posix_setitimer_post_upstream : bool -> bool -> bool **)

let api_posix_setitimer_post_upstream =
  setitimer_post_upstream

(** val api_posix_recvmsg_post :
    Zarith_shim.z list -> bool -> Zarith_shim.z -> bool **)

let api_posix_recvmsg_post =
  recvmsg_post_verified

(** val api_posix_recvmsg_post_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_posix_recvmsg_post_upstream =
  recvmsg_post_upstream

(** val api_posix_accept_assigns :
    loc_id -> loc_id -> loc_id -> Zarith_shim.z -> bool -> zone **)

let api_posix_accept_assigns =
  accept_assigns_verified

(** val api_posix_accept_assigns_upstream :
    loc_id -> loc_id -> Zarith_shim.z -> zone **)

let api_posix_accept_assigns_upstream =
  accept_assigns_upstream

(** val api_posix_getsockname_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_getsockname_post =
  getsockname_post_verified

(** val api_posix_getsockname_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_getsockname_post_upstream =
  getsockname_post_upstream

(** val api_posix_recv_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_recv_post =
  recv_post_verified

(** val api_posix_recv_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_recv_post_upstream =
  recv_post_upstream

(** val api_posix_getaddrinfo_post : Zarith_shim.z -> bool **)

let api_posix_getaddrinfo_post =
  getaddrinfo_post_verified

(** val api_posix_getaddrinfo_post_upstream : Zarith_shim.z -> bool **)

let api_posix_getaddrinfo_post_upstream =
  getaddrinfo_post_upstream

(** val api_posix_dup_post : Zarith_shim.z -> bool **)

let api_posix_dup_post =
  dup_post_verified

(** val api_posix_dup_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_posix_dup_post_upstream =
  dup_post_upstream

(** val api_posix_getgroups_assigns : loc_id -> Zarith_shim.z -> zone **)

let api_posix_getgroups_assigns =
  getgroups_assigns_verified

(** val api_posix_getgroups_assigns_upstream : zone **)

let api_posix_getgroups_assigns_upstream =
  getgroups_assigns_upstream

(** val api_posix_getopt_assigns : zone **)

let api_posix_getopt_assigns =
  getopt_assigns_verified

(** val api_posix_getopt_assigns_upstream : zone **)

let api_posix_getopt_assigns_upstream =
  getopt_assigns_upstream

(** val api_posix_getopt_long_pre : c_qual -> bool -> bool **)

let api_posix_getopt_long_pre =
  getopt_long_longopts_pre_verified

(** val api_posix_getopt_long_pre_upstream : c_qual -> bool -> bool **)

let api_posix_getopt_long_pre_upstream =
  getopt_long_longopts_pre_upstream

(** val api_posix_pthread_cond_wait_post : Zarith_shim.z -> bool **)

let api_posix_pthread_cond_wait_post =
  pthread_cond_wait_post_verified

(** val api_posix_pthread_cond_wait_post_upstream : Zarith_shim.z -> bool **)

let api_posix_pthread_cond_wait_post_upstream =
  pthread_cond_wait_post_upstream

(** val api_posix_pthread_mutex_lock_post : Zarith_shim.z -> bool **)

let api_posix_pthread_mutex_lock_post =
  pthread_mutex_lock_post_verified

(** val api_posix_pthread_mutex_lock_post_upstream : Zarith_shim.z -> bool **)

let api_posix_pthread_mutex_lock_post_upstream =
  pthread_mutex_lock_post_upstream

(** val api_posix_pthread_once_assigns : loc_id -> zone -> zone **)

let api_posix_pthread_once_assigns =
  pthread_once_assigns_verified

(** val api_posix_pthread_once_assigns_upstream : loc_id -> zone **)

let api_posix_pthread_once_assigns_upstream =
  pthread_once_assigns_upstream

(** val api_posix_pthread_sigmask_post : Zarith_shim.z -> bool **)

let api_posix_pthread_sigmask_post =
  pthread_sigmask_post_verified

(** val api_posix_pthread_sigmask_post_upstream : Zarith_shim.z -> bool **)

let api_posix_pthread_sigmask_post_upstream =
  pthread_sigmask_post_upstream

(** val api_posix_msgrcv_assigns : loc_id -> Zarith_shim.z -> zone **)

let api_posix_msgrcv_assigns =
  msgrcv_assigns_verified

(** val api_posix_msgrcv_assigns_upstream :
    loc_id -> Zarith_shim.z -> zone **)

let api_posix_msgrcv_assigns_upstream =
  msgrcv_assigns_upstream

(** val api_posix_utimensat_assigns : loc_id -> zone **)

let api_posix_utimensat_assigns =
  utimensat_assigns_verified

(** val api_posix_utimensat_assigns_upstream : loc_id -> zone **)

let api_posix_utimensat_assigns_upstream =
  utimensat_assigns_upstream

(** val api_posix_waitpid_post : Zarith_shim.z -> bool -> bool -> bool **)

let api_posix_waitpid_post =
  waitpid_post_verified

(** val api_posix_waitpid_post_upstream :
    Zarith_shim.z -> bool -> bool -> bool **)

let api_posix_waitpid_post_upstream =
  waitpid_post_upstream

(** val api_posix_sendfile_post : bool -> bool -> bool **)

let api_posix_sendfile_post =
  sendfile_post_verified

(** val api_posix_sendfile_post_upstream : bool -> bool -> bool **)

let api_posix_sendfile_post_upstream =
  sendfile_post_upstream

(** val api_posix_pselect_const_pre :
    c_qual -> c_qual -> bool -> bool -> bool **)

let api_posix_pselect_const_pre =
  pselect_const_pre_verified

(** val api_posix_pselect_const_pre_upstream :
    c_qual -> c_qual -> bool -> bool -> bool **)

let api_posix_pselect_const_pre_upstream =
  pselect_const_pre_upstream

(** val api_posix_setrlimit_assigns : loc_id -> zone **)

let api_posix_setrlimit_assigns =
  setrlimit_assigns_verified

(** val api_posix_setrlimit_assigns_upstream : loc_id -> loc_id -> zone **)

let api_posix_setrlimit_assigns_upstream =
  setrlimit_assigns_upstream

(** val api_libc_strlcat_post :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_libc_strlcat_post =
  strlcat_post_verified

(** val api_libc_strlcat_post_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_libc_strlcat_post_upstream =
  strlcat_post_upstream

(** val api_libc_pclose_assigns : zone **)

let api_libc_pclose_assigns =
  pclose_assigns_verified

(** val api_libc_pclose_assigns_upstream : zone **)

let api_libc_pclose_assigns_upstream =
  pclose_assigns_upstream

(** val api_libc_realpath_disjoint_ok : bool -> bool -> bool -> bool **)

let api_libc_realpath_disjoint_ok =
  realpath_disjoint_ok_verified

(** val api_libc_realpath_disjoint_ok_upstream :
    bool -> bool -> bool -> bool **)

let api_libc_realpath_disjoint_ok_upstream =
  realpath_disjoint_ok_upstream

(** val api_libc_freopen_post : loc_id -> loc_id -> bool **)

let api_libc_freopen_post =
  freopen_post_verified

(** val api_libc_freopen_post_upstream : loc_id -> loc_id -> bool **)

let api_libc_freopen_post_upstream =
  freopen_post_upstream

(** val api_libc_iconv_assigns : Zarith_shim.z -> zone **)

let api_libc_iconv_assigns =
  iconv_assigns_verified

(** val api_libc_iconv_assigns_upstream : Zarith_shim.z -> zone **)

let api_libc_iconv_assigns_upstream =
  iconv_assigns_upstream

(** val api_libc_format_length_reads : loc_id -> Zarith_shim.z -> zone **)

let api_libc_format_length_reads =
  format_length_reads_verified

(** val api_libc_format_length_reads_upstream :
    loc_id -> Zarith_shim.z -> zone **)

let api_libc_format_length_reads_upstream =
  format_length_reads_upstream

(** val api_libc_wformat_length_reads : loc_id -> Zarith_shim.z -> zone **)

let api_libc_wformat_length_reads =
  wformat_length_reads_verified

(** val api_libc_wformat_length_reads_upstream :
    loc_id -> Zarith_shim.z -> zone **)

let api_libc_wformat_length_reads_upstream =
  wformat_length_reads_upstream
