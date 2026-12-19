
(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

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

  (** val min : int -> int -> int **)

  let rec min n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> 0)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> 0)
        (fun m' -> Stdlib.succ (min n' m'))
        m)
      n0
 end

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

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n0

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

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val wg_cabs : Zarith_shim.z -> Zarith_shim.z **)

let wg_cabs x =
  if Zarith_shim.z_leb Zarith_shim.z_zero x then x else Zarith_shim.z_opp x

(** val wg_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_pow_int_ok x y =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero x)
    (Zarith_shim.z_leb Zarith_shim.z_zero y)

(** val wg_pow_int :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let wg_pow_int x y =
  if wg_pow_int_ok x y then Some (Zarith_shim.z_pow x y) else None

(** val wg_sqrt_lin1_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_sqrt_lin1_ok num den =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero den) (Zarith_shim.z_ltb den num)

(** val wg_sqrt_lin0_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_sqrt_lin0_ok num den =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero num) (Zarith_shim.z_ltb num den)

(** val wg_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_arctrig_domain_ok num den =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero den)
    (Zarith_shim.z_leb (Zarith_shim.z_abs num) den)

(** val to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uint bits v =
  Zarith_shim.z_fmod v
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)

(** val to_sint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_sint bits v =
  let h =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one)
  in
  Zarith_shim.z_sub
    (Zarith_shim.z_fmod (Zarith_shim.z_add v h)
      (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) h))
    h

(** val is_uintb : Zarith_shim.z -> Zarith_shim.z -> bool **)

let is_uintb bits v =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
    (Zarith_shim.z_ltb v
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits))

(** val encode_uint_bytes : int -> Zarith_shim.z -> Zarith_shim.z list **)

let rec encode_uint_bytes n0 v =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k ->
    (Zarith_shim.z_rem v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))))))) :: (encode_uint_bytes k
                                                        (Zarith_shim.z_quot v
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          (Zarith_shim.z_2p
                                                          Zarith_shim.z_one)))))))))))
    n0

(** val encode_sint_bytes : int -> Zarith_shim.z -> Zarith_shim.z list **)

let encode_sint_bytes n0 v =
  encode_uint_bytes n0
    (to_uint
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) (Z.of_nat n0))
      v)

(** val decode_le_raw : Zarith_shim.z list -> Zarith_shim.z **)

let rec decode_le_raw = function
| [] -> Zarith_shim.z_zero
| b :: tl ->
  Zarith_shim.z_add b
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))) (decode_le_raw tl))

(** val decode_uint_bytes : int -> Zarith_shim.z list -> Zarith_shim.z **)

let decode_uint_bytes n0 s =
  if (=) (length s) n0 then decode_le_raw s else Zarith_shim.z_zero

(** val decode_sint_bytes : int -> Zarith_shim.z list -> Zarith_shim.z **)

let decode_sint_bytes n0 s =
  to_sint
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) (Z.of_nat n0))
    (decode_uint_bytes n0 s)

(** val encode_init_bytes : int -> bool -> bool list **)

let encode_init_bytes n0 v =
  repeat v n0

(** val wg_float_encode_decode_guard_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_float_encode_decode_guard_upstream _ _ =
  true

(** val wg_float_encode_decode_guard_fixed :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_float_encode_decode_guard_fixed =
  is_uintb

type ref_access =
| RANone
| RARef
| RAArray
| RAValue
| RAAddr

(** val ra_rank : ref_access -> int **)

let ra_rank = function
| RANone -> 0
| RARef -> Stdlib.succ 0
| RAArray -> Stdlib.succ (Stdlib.succ 0)
| RAValue -> Stdlib.succ (Stdlib.succ (Stdlib.succ 0))
| RAAddr -> Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))

(** val ra_cup : ref_access -> ref_access -> ref_access **)

let ra_cup a b =
  if (<) (ra_rank a) (ra_rank b) then b else a

(** val ra_eqb : ref_access -> ref_access -> bool **)

let ra_eqb a b =
  (=) (ra_rank a) (ra_rank b)

type fn_usage_info = { fn_id : int; fn_code_usage : (int * ref_access) list;
                       fn_spec_globals : (int * ref_access) list;
                       fn_callees : int list }

(** val lookup_ra : int -> (int * ref_access) list -> ref_access **)

let rec lookup_ra x = function
| [] -> RANone
| p :: tl ->
  let (y, a) = p in
  if (=) x y then ra_cup a (lookup_ra x tl) else lookup_ra x tl

(** val find_fn : int -> fn_usage_info list -> fn_usage_info option **)

let rec find_fn f = function
| [] -> None
| info :: tl -> if (=) info.fn_id f then Some info else find_fn f tl

type usage_map = int -> int -> ref_access

(** val callee_contrib :
    fn_usage_info list -> usage_map -> int -> int -> ref_access **)

let callee_contrib prog u x g =
  match find_fn g prog with
  | Some ginfo -> ra_cup (lookup_ra x ginfo.fn_spec_globals) (u g x)
  | None -> RANone

(** val propagate_spec_once : fn_usage_info list -> usage_map -> usage_map **)

let propagate_spec_once prog u f x =
  match find_fn f prog with
  | Some info ->
    fold_left (fun acc g -> ra_cup acc (callee_contrib prog u x g))
      info.fn_callees (u f x)
  | None -> u f x

(** val refusage_init_spec_only : fn_usage_info list -> usage_map **)

let refusage_init_spec_only prog f x =
  match find_fn f prog with
  | Some info ->
    ra_cup (lookup_ra x info.fn_code_usage) (lookup_ra x info.fn_spec_globals)
  | None -> RANone

(** val refusage_upstream_once : fn_usage_info list -> usage_map **)

let refusage_upstream_once prog f x =
  match find_fn f prog with
  | Some info ->
    let base =
      ra_cup (lookup_ra x info.fn_code_usage)
        (lookup_ra x info.fn_spec_globals)
    in
    fold_left (fun acc g ->
      match find_fn g prog with
      | Some ginfo -> ra_cup acc (lookup_ra x ginfo.fn_spec_globals)
      | None -> acc) info.fn_callees base
  | None -> RANone

(** val iterate_prop : int -> fn_usage_info list -> usage_map -> usage_map **)

let rec iterate_prop fuel prog u =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> u)
    (fun k -> iterate_prop k prog (propagate_spec_once prog u))
    fuel

(** val tu_global_addrof : fn_usage_info list -> int -> ref_access **)

let tu_global_addrof prog x =
  fold_left (fun acc info ->
    if ra_eqb (lookup_ra x info.fn_code_usage) RAAddr then RAAddr else acc)
    prog RANone

(** val refusage_fixed : fn_usage_info list -> usage_map **)

let refusage_fixed prog =
  let fp = iterate_prop (length prog) prog (refusage_init_spec_only prog) in
  (fun f x -> ra_cup (fp f x) (tu_global_addrof prog x))

type var_place =
| VP_CVAL
| VP_HEAP

(** val place_of_access : ref_access -> var_place **)

let place_of_access = function
| RAAddr -> VP_HEAP
| _ -> VP_CVAL

(** val prog_288 : fn_usage_info list **)

let prog_288 =
  { fn_id = 0; fn_code_usage = ((0, RAValue) :: []); fn_spec_globals = [];
    fn_callees = ((Stdlib.succ 0) :: ((Stdlib.succ (Stdlib.succ
    0)) :: [])) } :: ({ fn_id = (Stdlib.succ 0); fn_code_usage = ((0,
    RAAddr) :: (((Stdlib.succ 0), RAValue) :: [])); fn_spec_globals =
    (((Stdlib.succ 0), RAValue) :: []); fn_callees = [] } :: ({ fn_id =
    (Stdlib.succ (Stdlib.succ 0)); fn_code_usage = (((Stdlib.succ 0),
    RARef) :: []); fn_spec_globals = (((Stdlib.succ 0), RARef) :: []);
    fn_callees = [] } :: []))

type arg_model =
| AMLocVar of int
| AMValVar of int
| AMEmpty

(** val arg_e_value : arg_model -> (int * ref_access) list **)

let arg_e_value = function
| AMLocVar x -> (x, RAAddr) :: []
| AMValVar x -> (x, RAValue) :: []
| AMEmpty -> []

(** val arg_load : arg_model -> (int * ref_access) list **)

let arg_load = function
| AMLocVar x -> (x, RAValue) :: []
| AMValVar x -> (x, RARef) :: []
| AMEmpty -> []

(** val wg_refusage_param_upstream :
    ref_access -> arg_model -> (int * ref_access) list **)

let wg_refusage_param_upstream a m =
  match a with
  | RANone -> []
  | RAValue -> arg_e_value m
  | RAAddr -> []
  | _ -> arg_load m

(** val wg_refusage_param_fixed :
    ref_access -> arg_model -> (int * ref_access) list **)

let wg_refusage_param_fixed a m =
  match a with
  | RANone -> []
  | RARef -> arg_load m
  | RAArray -> arg_load m
  | _ -> arg_e_value m

type vset_atom =
| VSEmpty
| VSSingle of Zarith_shim.z
| VSRange of Zarith_shim.z option * Zarith_shim.z option
| VSDescr of (Zarith_shim.z * bool) list

(** val vset_is_empty_fixed : vset_atom -> bool **)

let vset_is_empty_fixed = function
| VSEmpty -> true
| VSSingle _ -> false
| VSRange (lo, hi) ->
  (match lo with
   | Some a -> (match hi with
                | Some b -> Zarith_shim.z_ltb b a
                | None -> false)
   | None -> false)
| VSDescr entries -> forallb (fun p -> negb (snd p)) entries

(** val vset_is_empty_upstream : vset_atom -> bool **)

let vset_is_empty_upstream = function
| VSEmpty -> true
| VSSingle _ -> false
| VSRange (lo, hi) ->
  (match lo with
   | Some a -> (match hi with
                | Some b -> Zarith_shim.z_ltb b a
                | None -> false)
   | None -> false)
| VSDescr entries ->
  forallb (fun p ->
    (||) (negb (snd p)) (Zarith_shim.z_eqb (fst p) Zarith_shim.z_zero))
    entries

type ptr_seg = { ps_base : Zarith_shim.z; ps_lo : Zarith_shim.z;
                 ps_hi : Zarith_shim.z }

(** val seg_in : Zarith_shim.z -> Zarith_shim.z -> ptr_seg -> bool **)

let seg_in b o s =
  (&&) ((&&) (Zarith_shim.z_eqb b s.ps_base) (Zarith_shim.z_leb s.ps_lo o))
    (Zarith_shim.z_leb o s.ps_hi)

(** val seg_included : ptr_seg -> ptr_seg -> bool **)

let seg_included s t =
  (||) (Zarith_shim.z_ltb s.ps_hi s.ps_lo)
    ((&&)
      ((&&) (Zarith_shim.z_eqb s.ps_base t.ps_base)
        (Zarith_shim.z_leb t.ps_lo s.ps_lo))
      (Zarith_shim.z_leb s.ps_hi t.ps_hi))

(** val ptr_set_mem :
    Zarith_shim.z -> Zarith_shim.z -> ptr_seg list -> bool **)

let ptr_set_mem b o rs =
  existsb (seg_in b o) rs

(** val wg_ptr_subset_upstream : ptr_seg list -> ptr_seg list -> bool **)

let wg_ptr_subset_upstream ra rb =
  forallb (fun s -> existsb (fun t -> seg_included s t) rb) ra

(** val seg_covered_points :
    Zarith_shim.z -> Zarith_shim.z -> int -> ptr_seg list -> bool **)

let rec seg_covered_points b o cnt rb =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    (&&) (ptr_set_mem b o rb)
      (seg_covered_points b (Zarith_shim.z_add o Zarith_shim.z_one) k rb))
    cnt

(** val seg_in_union : ptr_seg -> ptr_seg list -> bool **)

let seg_in_union s rb =
  if Zarith_shim.z_ltb s.ps_hi s.ps_lo
  then true
  else seg_covered_points s.ps_base s.ps_lo
         (Z.to_nat
           (Zarith_shim.z_add (Zarith_shim.z_sub s.ps_hi s.ps_lo)
             Zarith_shim.z_one))
         rb

(** val wg_ptr_subset_fixed : ptr_seg list -> ptr_seg list -> bool **)

let wg_ptr_subset_fixed ra rb =
  forallb (fun s -> seg_in_union s rb) ra

(** val wg_ptr_comparable_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_ptr_comparable_upstream ba _ bb _ =
  Zarith_shim.z_eqb ba bb

type rte_kind =
| RTE_MemAccess
| RTE_DivMod
| RTE_SignedOverflow
| RTE_FloatToInt
| RTE_SpecialFloat

(** val all_rtes : rte_kind list **)

let all_rtes =
  RTE_MemAccess :: (RTE_DivMod :: (RTE_SignedOverflow :: (RTE_FloatToInt :: (RTE_SpecialFloat :: []))))

(** val wprte_missing_fixed :
    (rte_kind -> bool) -> (rte_kind -> bool) -> bool **)

let wprte_missing_fixed opt_on computed =
  existsb (fun k -> (&&) (opt_on k) (negb (computed k))) all_rtes

(** val wprte_status_upstream : (rte_kind -> bool) -> rte_kind -> bool **)

let wprte_status_upstream computed k = match k with
| RTE_SpecialFloat -> computed RTE_FloatToInt
| _ -> computed k

(** val wprte_missing_upstream :
    (rte_kind -> bool) -> (rte_kind -> bool) -> bool **)

let wprte_missing_upstream opt_on computed =
  existsb (fun k -> (&&) (opt_on k) (negb (wprte_status_upstream computed k)))
    all_rtes

type lb_kind =
| KB
| KZ
| KR
| KI of Zarith_shim.z
| KF of Zarith_shim.z
| KA

(** val lb_kind_eqb : lb_kind -> lb_kind -> bool **)

let lb_kind_eqb a b =
  match a with
  | KB -> (match b with
           | KB -> true
           | _ -> false)
  | KZ -> (match b with
           | KZ -> true
           | _ -> false)
  | KR -> (match b with
           | KR -> true
           | _ -> false)
  | KI w1 -> (match b with
              | KI w2 -> Zarith_shim.z_eqb w1 w2
              | _ -> false)
  | KF w1 -> (match b with
              | KF w2 -> Zarith_shim.z_eqb w1 w2
              | _ -> false)
  | KA -> (match b with
           | KA -> true
           | _ -> false)

(** val lb_kinds_eqb : lb_kind list -> lb_kind list -> bool **)

let rec lb_kinds_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: t1 ->
    (match l2 with
     | [] -> false
     | y :: t2 -> (&&) (lb_kind_eqb x y) (lb_kinds_eqb t1 t2))

type acsl_type =
| ATBool
| ATInt
| ATReal
| ATCInt of Zarith_shim.z
| ATCFloat of Zarith_shim.z
| ATOther

(** val lkind_of_acsl : acsl_type -> lb_kind **)

let lkind_of_acsl = function
| ATBool -> KB
| ATInt -> KZ
| ATReal -> KR
| ATCInt w -> KI w
| ATCFloat w -> KF w
| ATOther -> KA

(** val driver_kind_upstream : acsl_type -> lb_kind **)

let driver_kind_upstream = function
| ATInt -> KZ
| ATReal -> KR
| ATCInt w -> KI w
| ATCFloat w -> KF w
| _ -> KA

(** val driver_kind_fixed : acsl_type -> lb_kind **)

let driver_kind_fixed =
  lkind_of_acsl

type driver_table = ((int * lb_kind list) * int) list

(** val driver_lookup : driver_table -> int -> lb_kind list -> int option **)

let rec driver_lookup tbl name ks =
  match tbl with
  | [] -> None
  | p :: tl ->
    let (p0, link) = p in
    let (n0, sig_ks) = p0 in
    if (&&) ((=) name n0) (lb_kinds_eqb ks sig_ks)
    then Some link
    else driver_lookup tl name ks

(** val driver_register :
    (acsl_type -> lb_kind) -> driver_table -> int -> acsl_type list -> int ->
    driver_table **)

let driver_register kind_fn tbl name args link =
  ((name, (map kind_fn args)), link) :: tbl

(** val rec_ddata_entries_upstream :
    int -> int -> int list -> int list -> int list **)

let rec rec_ddata_entries_upstream fuel ts ctor_arg_ts seen =
  if existsb ((=) ts) seen
  then seen
  else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> ts :: seen)
          (fun k ->
          let seen' =
            fold_left (fun acc t -> rec_ddata_entries_upstream k t [] acc)
              ctor_arg_ts seen
          in
          ts :: seen')
          fuel)

(** val rec_ddata_entries_fixed : int -> int list -> int list -> int list **)

let rec_ddata_entries_fixed ts ctor_arg_ts seen =
  if existsb ((=) ts) seen
  then seen
  else let seen0 = ts :: seen in
       fold_left (fun acc t -> if existsb ((=) t) acc then acc else t :: acc)
         ctor_arg_ts seen0

(** val count_nat : int -> int list -> int **)

let rec count_nat x = function
| [] -> 0
| y :: tl -> (+) (if (=) x y then Stdlib.succ 0 else 0) (count_nat x tl)

(** val ocaml63_lsl1 : int -> Zarith_shim.z **)

let ocaml63_lsl1 k =
  let m =
    Zarith_shim.z_fmod (Zarith_shim.z_shiftl Zarith_shim.z_one (Z.of_nat k))
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
  in
  if Zarith_shim.z_ltb m
       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
  then m
  else Zarith_shim.z_sub m
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

type pverdict =
| PVValid
| PVUnknown
| PVTimeout
| PVFailed
| PVInvalid

type pscript =
| PSProver of pverdict
| PSTactic of int * pscript list
| PSError

(** val ps_pending : pscript -> int **)

let rec ps_pending = function
| PSProver p -> (match p with
                 | PVValid -> 0
                 | _ -> Stdlib.succ 0)
| PSTactic (_, subs) ->
  let rec go = function
  | [] -> 0
  | s :: rest -> (+) (ps_pending s) (go rest)
  in go subs
| PSError -> Stdlib.succ 0

(** val interval_sep_b :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> bool **)

let interval_sep_b a b =
  let (p, la) = a in
  let (ba, oa) = p in
  let (p0, lb) = b in
  let (bb, ob) = p0 in
  (||)
    ((||) (negb (Zarith_shim.z_eqb ba bb))
      (Zarith_shim.z_leb (Zarith_shim.z_add oa la) ob))
    (Zarith_shim.z_leb (Zarith_shim.z_add ob lb) oa)

(** val check_pairwise_sep_b :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let rec check_pairwise_sep_b = function
| [] -> true
| x :: rest ->
  (&&) (forallb (interval_sep_b x) rest) (check_pairwise_sep_b rest)

(** val caveat_main_sep_fixed :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let caveat_main_sep_fixed core nullables =
  (&&)
    ((&&) (check_pairwise_sep_b core)
      (forallb (fun pat ->
        let (y, ln) = pat in
        let (bn, on) = y in
        if Zarith_shim.z_eqb bn Zarith_shim.z_zero
        then true
        else forallb (interval_sep_b ((bn, on), ln)) core) nullables))
    (check_pairwise_sep_b
      (filter (fun pat ->
        let (y, _) = pat in
        let (bn, _) = y in negb (Zarith_shim.z_eqb bn Zarith_shim.z_zero))
        nullables))

(** val caveat_main_sep_upstream :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let caveat_main_sep_upstream core nullables = match nullables with
| [] -> check_pairwise_sep_b core
| _ :: _ ->
  (&&)
    (forallb (fun pat ->
      let (y, ln) = pat in
      let (bn, on) = y in
      if Zarith_shim.z_eqb bn Zarith_shim.z_zero
      then true
      else check_pairwise_sep_b (((bn, on), ln) :: core)) nullables)
    (check_pairwise_sep_b
      (filter (fun pat ->
        let (y, _) = pat in
        let (bn, _) = y in negb (Zarith_shim.z_eqb bn Zarith_shim.z_zero))
        nullables))

type dheap = { dh_alloc : (Zarith_shim.z -> Zarith_shim.z);
               dh_region : (Zarith_shim.z -> Zarith_shim.z);
               dh_mem : (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z);
               dh_next : Zarith_shim.z }

(** val is_freeable_b : dheap -> Zarith_shim.z -> bool **)

let is_freeable_b h b =
  (&&)
    ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero b)
      (Zarith_shim.z_ltb (Zarith_shim.z_2p Zarith_shim.z_one) (h.dh_region b)))
    (Zarith_shim.z_ltb Zarith_shim.z_zero (h.dh_alloc b))

(** val is_valid_rw_b :
    dheap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let is_valid_rw_b h b off len =
  (&&)
    ((&&)
      ((&&) (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero))
        (Zarith_shim.z_leb Zarith_shim.z_zero off))
      (Zarith_shim.z_leb Zarith_shim.z_zero len))
    (Zarith_shim.z_leb (Zarith_shim.z_add off len) (h.dh_alloc b))

(** val dh_malloc :
    dheap -> Zarith_shim.z -> (dheap * Zarith_shim.z) option **)

let dh_malloc h sz =
  if Zarith_shim.z_ltb Zarith_shim.z_zero sz
  then let b = h.dh_next in
       let alloc' = fun x ->
         if Zarith_shim.z_eqb x b then sz else h.dh_alloc x
       in
       let reg' = fun x -> if Zarith_shim.z_eqb x b then b else h.dh_region x
       in
       Some ({ dh_alloc = alloc'; dh_region = reg'; dh_mem = h.dh_mem;
       dh_next = (Zarith_shim.z_add b Zarith_shim.z_one) }, b)
  else None

(** val dh_free : dheap -> Zarith_shim.z -> dheap option **)

let dh_free h b =
  if is_freeable_b h b
  then let alloc' = fun x ->
         if Zarith_shim.z_eqb x b then Zarith_shim.z_zero else h.dh_alloc x
       in
       Some { dh_alloc = alloc'; dh_region = h.dh_region; dh_mem = h.dh_mem;
       dh_next = h.dh_next }
  else None

type rrange = { r_off : Zarith_shim.z; r_len : Zarith_shim.z; r_node : int }

(** val r_end : rrange -> Zarith_shim.z **)

let r_end r =
  Zarith_shim.z_add r.r_off r.r_len

(** val ranges_merge_fuel :
    (int -> int -> int) -> int -> rrange list -> rrange list -> rrange list **)

let rec ranges_merge_fuel merge_id fuel ra rb =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> app ra rb)
    (fun fuel' ->
    match ra with
    | [] -> rb
    | a :: wa ->
      (match rb with
       | [] -> ra
       | b :: wb ->
         let a' = r_end a in
         let b' = r_end b in
         if Zarith_shim.z_leb a' b.r_off
         then a :: (ranges_merge_fuel merge_id fuel' wa rb)
         else if Zarith_shim.z_leb b' a.r_off
              then b :: (ranges_merge_fuel merge_id fuel' ra wb)
              else let off = Zarith_shim.z_min a.r_off b.r_off in
                   let len = Zarith_shim.z_sub (Zarith_shim.z_max a' b') off
                   in
                   let nd = merge_id a.r_node b.r_node in
                   let r = { r_off = off; r_len = len; r_node = nd } in
                   if Zarith_shim.z_ltb a' b'
                   then ranges_merge_fuel merge_id fuel' wa (r :: wb)
                   else if Zarith_shim.z_ltb b' a'
                        then ranges_merge_fuel merge_id fuel' (r :: wa) wb
                        else r :: (ranges_merge_fuel merge_id fuel' wa wb)))
    fuel

(** val ranges_merge :
    (int -> int -> int) -> rrange list -> rrange list -> rrange list **)

let ranges_merge merge_id ra rb =
  ranges_merge_fuel merge_id
    ((+) ((+) (length ra) (length rb)) (Stdlib.succ 0)) ra rb

type rlayout =
| RBlob of Zarith_shim.z
| RCell of Zarith_shim.z * int option
| RCompound of Zarith_shim.z * rrange list

(** val rlayout_size : rlayout -> Zarith_shim.z **)

let rlayout_size = function
| RBlob s -> s
| RCell (s, _) -> s
| RCompound (s, _) -> s

(** val merge_opt_node :
    (int -> int -> int) -> int option -> int option -> int option **)

let merge_opt_node mid pa pb =
  match pa with
  | Some a -> (match pb with
               | Some b -> Some (mid a b)
               | None -> pa)
  | None -> pb

(** val rmerge_layout :
    (int -> int -> int) -> rlayout -> rlayout -> rlayout **)

let rmerge_layout mid a b =
  match a with
  | RBlob sx ->
    (match b with
     | RBlob sb -> RBlob (Zarith_shim.z_gcd sx sb)
     | RCell (sv, pv) -> RCell ((Zarith_shim.z_gcd sx sv), pv)
     | RCompound (sr, wr) ->
       if Zarith_shim.z_eqb (Zarith_shim.z_gcd sr sx) sr
       then RCompound (sr, wr)
       else RBlob (Zarith_shim.z_gcd sr sx))
  | RCell (sv, pv) ->
    (match b with
     | RBlob s -> RCell ((Zarith_shim.z_gcd s sv), pv)
     | RCell (sb, pb) ->
       RCell ((Zarith_shim.z_gcd sv sb), (merge_opt_node mid pv pb))
     | RCompound (sr, _) -> RCell ((Zarith_shim.z_gcd sr sv), pv))
  | RCompound (sr, wr) ->
    (match b with
     | RBlob sx ->
       if Zarith_shim.z_eqb (Zarith_shim.z_gcd sr sx) sr
       then RCompound (sr, wr)
       else RBlob (Zarith_shim.z_gcd sr sx)
     | RCell (sv, pv) -> RCell ((Zarith_shim.z_gcd sr sv), pv)
     | RCompound (sb, wb) ->
       if Zarith_shim.z_eqb sr sb
       then (match ranges_merge mid wr wb with
             | [] -> RCompound (sr, [])
             | r :: l ->
               (match l with
                | [] ->
                  if (&&) (Zarith_shim.z_eqb r.r_off Zarith_shim.z_zero)
                       (Zarith_shim.z_eqb r.r_len sr)
                  then RBlob sr
                  else RCompound (sr, (r :: []))
                | r0 :: l0 -> RCompound (sr, (r :: (r0 :: l0)))))
       else RBlob (Zarith_shim.z_gcd sr sb))

(** val radd_field_range_fixed :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int -> rlayout option **)

let radd_field_range_fixed struct_sz off len nd =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero struct_sz)
           (Zarith_shim.z_leb Zarith_shim.z_zero off))
         (Zarith_shim.z_ltb Zarith_shim.z_zero len))
       (Zarith_shim.z_leb (Zarith_shim.z_add off len) struct_sz)
  then if (&&) (Zarith_shim.z_eqb off Zarith_shim.z_zero)
            (Zarith_shim.z_eqb len struct_sz)
       then Some (RBlob struct_sz)
       else Some (RCompound (struct_sz, ({ r_off = off; r_len = len; r_node =
              nd } :: [])))
  else None

(** val radd_field_range_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int -> rlayout option **)

let radd_field_range_upstream struct_sz off len nd =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero struct_sz)
           (Zarith_shim.z_leb Zarith_shim.z_zero off))
         (Zarith_shim.z_ltb Zarith_shim.z_zero len))
       (Zarith_shim.z_leb (Zarith_shim.z_add off len) struct_sz)
  then Some (RCompound (struct_sz, ({ r_off = off; r_len = len; r_node =
         nd } :: [])))
  else None

type cexpr =
| CEVar of int
| CECst of Zarith_shim.z
| CEAdd of cexpr * cexpr
| CESub of cexpr * cexpr

type cpred =
| CPTrue
| CPFalse
| CPEq of cexpr * cexpr
| CPLe of cexpr * cexpr
| CPLt of cexpr * cexpr
| CPNot of cpred
| CPAnd of cpred * cpred
| CPOr of cpred * cpred

type rpred =
| RPTrue
| RPFalse
| RPAtom of int
| RPNot of rpred
| RPAnd of rpred * rpred
| RPOr of rpred * rpred
| RPImp of rpred * rpred

(** val is_pred_const_fixed : bool -> rpred -> bool **)

let rec is_pred_const_fixed cond = function
| RPTrue -> cond
| RPFalse -> negb cond
| RPAtom _ -> false
| RPNot q -> is_pred_const_fixed (negb cond) q
| RPAnd (p1, p2) ->
  if cond
  then (&&) (is_pred_const_fixed true p1) (is_pred_const_fixed true p2)
  else (||) (is_pred_const_fixed false p1) (is_pred_const_fixed false p2)
| RPOr (p1, p2) ->
  if cond
  then (||) (is_pred_const_fixed true p1) (is_pred_const_fixed true p2)
  else (&&) (is_pred_const_fixed false p1) (is_pred_const_fixed false p2)
| RPImp (p1, p2) ->
  if cond
  then (||) (is_pred_const_fixed false p1) (is_pred_const_fixed true p2)
  else (&&) (is_pred_const_fixed true p1) (is_pred_const_fixed false p2)

(** val is_pred_const_upstream : bool -> rpred -> bool **)

let rec is_pred_const_upstream cond = function
| RPTrue -> cond
| RPFalse -> negb cond
| RPAtom _ -> false
| RPNot q -> is_pred_const_upstream (negb cond) q
| RPAnd (p1, p2) ->
  if cond
  then (&&) (is_pred_const_upstream true p1) (is_pred_const_upstream true p2)
  else (||) (is_pred_const_upstream false p1)
         (is_pred_const_upstream false p2)
| RPOr (p1, p2) ->
  if cond
  then (&&) (is_pred_const_upstream true p1) (is_pred_const_upstream true p2)
  else (||) (is_pred_const_upstream false p1)
         (is_pred_const_upstream false p2)
| RPImp (p1, p2) ->
  if cond
  then (||) (is_pred_const_upstream false p1) (is_pred_const_upstream true p2)
  else (&&) (is_pred_const_upstream true p1) (is_pred_const_upstream false p2)

type ctor_stmt =
| CSkip
| CWriteGlob of int * cexpr
| CWriteIndirect
| CSeq of ctor_stmt * ctor_stmt
| CIf of cpred * ctor_stmt * ctor_stmt
| CWhile of int * cpred * ctor_stmt

(** val ctor_may_write : ctor_stmt -> bool * int list **)

let rec ctor_may_write = function
| CSkip -> (false, [])
| CWriteGlob (g, _) -> (false, (g :: []))
| CWriteIndirect -> (true, [])
| CSeq (s1, s2) ->
  let (u1, w1) = ctor_may_write s1 in
  let (u2, w2) = ctor_may_write s2 in (((||) u1 u2), (app w1 w2))
| CIf (_, s1, s2) ->
  let (u1, w1) = ctor_may_write s1 in
  let (u2, w2) = ctor_may_write s2 in (((||) u1 u2), (app w1 w2))
| CWhile (_, _, b) -> ctor_may_write b

(** val ctors_may_write :
    (Zarith_shim.z * ctor_stmt) list -> bool * int list **)

let rec ctors_may_write = function
| [] -> (false, [])
| p :: rest ->
  let (_, s) = p in
  let (u1, w1) = ctor_may_write s in
  let (u2, w2) = ctors_may_write rest in (((||) u1 u2), (app w1 w2))

(** val retained_inits_after_ctors :
    int list -> (int -> bool) -> (Zarith_shim.z * ctor_stmt) list -> int list **)

let retained_inits_after_ctors all_globs is_const cs =
  let (unk, written) = ctors_may_write cs in
  filter (fun g ->
    (||) (is_const g) ((&&) (negb unk) (negb (existsb ((=) g) written))))
    all_globs

type ieee_round_result =
| IRR_Zero
| IRR_Finite of bool * Zarith_shim.z * Zarith_shim.z
| IRR_Inf of bool
| IRR_NaN

(** val q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool **)

let q_is_finite _ den =
  negb (Zarith_shim.z_eqb den Zarith_shim.z_zero)

(** val f64_bits_is_finite : Zarith_shim.z -> bool **)

let f64_bits_is_finite bits =
  Zarith_shim.z_ltb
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
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))

(** val bin_exp_of_ratio : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let bin_exp_of_ratio n0 d =
  let e0 = Zarith_shim.z_sub (Zarith_shim.z_log2 n0) (Zarith_shim.z_log2 d) in
  let below =
    if Zarith_shim.z_leb Zarith_shim.z_zero e0
    then Zarith_shim.z_ltb n0 (Zarith_shim.z_shiftl d e0)
    else Zarith_shim.z_ltb (Zarith_shim.z_shiftl n0 (Zarith_shim.z_opp e0)) d
  in
  if below then Zarith_shim.z_sub e0 Zarith_shim.z_one else e0

(** val round_nearest_even_z :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_nearest_even_z num' den' =
  let (quo, rem) = Zarith_shim.z_fdiv_rem num' den' in
  let two_rem = Zarith_shim.z_shiftl rem Zarith_shim.z_one in
  if (||) (Zarith_shim.z_ltb den' two_rem)
       ((&&) (Zarith_shim.z_eqb two_rem den')
         ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
           quo))
  then Zarith_shim.z_add quo Zarith_shim.z_one
  else quo

(** val round_q_to_ieee :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    ieee_round_result **)

let round_q_to_ieee prec fl_emax num den =
  if Zarith_shim.z_eqb den Zarith_shim.z_zero
  then if Zarith_shim.z_eqb num Zarith_shim.z_zero
       then IRR_NaN
       else IRR_Inf (Zarith_shim.z_ltb num Zarith_shim.z_zero)
  else if Zarith_shim.z_eqb num Zarith_shim.z_zero
       then IRR_Zero
       else let neg =
              xorb (Zarith_shim.z_ltb num Zarith_shim.z_zero)
                (Zarith_shim.z_ltb den Zarith_shim.z_zero)
            in
            let n0 = Zarith_shim.z_abs num in
            let d = Zarith_shim.z_abs den in
            let e = bin_exp_of_ratio n0 d in
            let max_e = Zarith_shim.z_sub fl_emax Zarith_shim.z_one in
            let min_normal_e =
              Zarith_shim.z_sub (Zarith_shim.z_2p Zarith_shim.z_one) fl_emax
            in
            let smin =
              Zarith_shim.z_sub
                (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one)
                  fl_emax)
                prec
            in
            if Zarith_shim.z_ltb max_e e
            then IRR_Inf neg
            else if Zarith_shim.z_ltb e
                      (Zarith_shim.z_sub smin Zarith_shim.z_one)
                 then IRR_Zero
                 else let shift =
                        if Zarith_shim.z_leb min_normal_e e
                        then Zarith_shim.z_sub e
                               (Zarith_shim.z_sub prec Zarith_shim.z_one)
                        else smin
                      in
                      let num' =
                        if Zarith_shim.z_leb Zarith_shim.z_zero shift
                        then n0
                        else Zarith_shim.z_shiftl n0 (Zarith_shim.z_opp shift)
                      in
                      let den' =
                        if Zarith_shim.z_leb Zarith_shim.z_zero shift
                        then Zarith_shim.z_shiftl d shift
                        else d
                      in
                      let m = round_nearest_even_z num' den' in
                      if Zarith_shim.z_eqb m Zarith_shim.z_zero
                      then IRR_Zero
                      else if Zarith_shim.z_eqb m
                                (Zarith_shim.z_shiftl Zarith_shim.z_one prec)
                           then if Zarith_shim.z_eqb e max_e
                                then IRR_Inf neg
                                else IRR_Finite (neg,
                                       (Zarith_shim.z_shiftl Zarith_shim.z_one
                                         (Zarith_shim.z_sub prec
                                           Zarith_shim.z_one)),
                                       (Zarith_shim.z_add shift
                                         Zarith_shim.z_one))
                           else IRR_Finite (neg, m, shift)

(** val round_q_to_f32 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let round_q_to_f32 num den =
  round_q_to_ieee (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) num den

(** val round_q_to_f64 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let round_q_to_f64 num den =
  round_q_to_ieee (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) num den

(** val round_q_to_f32_double_upstream :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let round_q_to_f32_double_upstream num den =
  match round_q_to_f64 num den with
  | IRR_Finite (neg, m, sh) ->
    let s = if neg then Zarith_shim.z_opp m else m in
    if Zarith_shim.z_leb Zarith_shim.z_zero sh
    then round_q_to_f32 (Zarith_shim.z_shiftl s sh) Zarith_shim.z_one
    else round_q_to_f32 s
           (Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_opp sh))
  | x -> x

(** val probe_vc_vars_fixed :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let probe_vc_vars_fixed =
  app

(** val probe_vc_vars_upstream :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let probe_vc_vars_upstream probe_vars _ =
  probe_vars

type void_fun_obj =
| VFO_Char
| VFO_WarnChar
| VFO_CharArray of Zarith_shim.z
| VFO_FunPtr

(** val void_fun_object_kind :
    bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj **)

let void_fun_object_kind is_void sizeof_void sizeof_fun =
  if is_void
  then if Zarith_shim.z_ltb Zarith_shim.z_zero sizeof_void
       then if Zarith_shim.z_eqb sizeof_void Zarith_shim.z_one
            then VFO_Char
            else VFO_CharArray sizeof_void
       else VFO_WarnChar
  else if Zarith_shim.z_ltb Zarith_shim.z_zero sizeof_fun
       then if Zarith_shim.z_eqb sizeof_fun Zarith_shim.z_one
            then VFO_Char
            else VFO_CharArray sizeof_fun
       else VFO_FunPtr

(** val allow_var_alloc_sizeof : bool -> bool **)

let allow_var_alloc_sizeof =
  negb

(** val memvar_fun_uses_mem : bool -> bool **)

let memvar_fun_uses_mem is_fun =
  is_fun

type trunc_op =
| TR_Floor
| TR_Ceil
| TR_Truncate

(** val q_truncate_fixed :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let q_truncate_fixed op num den =
  if Zarith_shim.z_eqb den Zarith_shim.z_zero
  then None
  else let n0 =
         if Zarith_shim.z_ltb den Zarith_shim.z_zero
         then Zarith_shim.z_opp num
         else num
       in
       let d = Zarith_shim.z_abs den in
       (match op with
        | TR_Floor -> Some (Zarith_shim.z_fdiv n0 d)
        | TR_Ceil ->
          Some
            (Zarith_shim.z_opp (Zarith_shim.z_fdiv (Zarith_shim.z_opp n0) d))
        | TR_Truncate -> Some (Zarith_shim.z_quot n0 d))

(** val q_truncate_upstream :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let q_truncate_upstream op num den =
  if Zarith_shim.z_eqb den Zarith_shim.z_zero
  then None
  else (match round_q_to_f64 num den with
        | IRR_Zero -> Some Zarith_shim.z_zero
        | IRR_Finite (neg, m, sh) ->
          let abs_v =
            if Zarith_shim.z_leb Zarith_shim.z_zero sh
            then Zarith_shim.z_shiftl m sh
            else Zarith_shim.z_shiftr m (Zarith_shim.z_opp sh)
          in
          let s = if neg then Zarith_shim.z_opp abs_v else abs_v in
          let n0 =
            if Zarith_shim.z_ltb den Zarith_shim.z_zero
            then Zarith_shim.z_opp num
            else num
          in
          let d = Zarith_shim.z_abs den in
          let exact_fit = Zarith_shim.z_eqb (Zarith_shim.z_mul s d) n0 in
          let res =
            if exact_fit
            then s
            else (match op with
                  | TR_Floor ->
                    if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
                    then Zarith_shim.z_sub s Zarith_shim.z_one
                    else s
                  | TR_Ceil ->
                    if Zarith_shim.z_ltb Zarith_shim.z_zero n0
                    then Zarith_shim.z_add s Zarith_shim.z_one
                    else s
                  | TR_Truncate -> s)
          in
          let pow63 =
            Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          in
          let pow62 =
            Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          in
          if Zarith_shim.z_leb pow63 (Zarith_shim.z_abs res)
          then Some Zarith_shim.z_zero
          else let wrapped =
                 Zarith_shim.z_sub
                   (Zarith_shim.z_fmod (Zarith_shim.z_add res pow62) pow63)
                   pow62
               in
               Some wrapped
        | _ -> None)

type range_comb_action =
| RC_Empty
| RC_Direct
| RC_GuardedDescr

(** val range_comb_action_fixed :
    bool option -> bool option -> range_comb_action **)

let range_comb_action_fixed ne1 ne2 =
  match ne1 with
  | Some b ->
    if b
    then (match ne2 with
          | Some b0 -> if b0 then RC_Direct else RC_Empty
          | None -> RC_GuardedDescr)
    else RC_Empty
  | None ->
    (match ne2 with
     | Some b -> if b then RC_GuardedDescr else RC_Empty
     | None -> RC_GuardedDescr)

type polarity =
| Pol_Positive
| Pol_Negative
| Pol_NoPolarity

(** val pred_def_polarity : bool -> polarity **)

let pred_def_polarity = function
| true -> Pol_NoPolarity
| false -> Pol_Positive

(** val api_cabs : Zarith_shim.z -> Zarith_shim.z **)

let api_cabs =
  wg_cabs

(** val api_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_pow_int_ok =
  wg_pow_int_ok

(** val api_pow_int :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_pow_int =
  wg_pow_int

(** val api_sqrt_lin1_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sqrt_lin1_ok =
  wg_sqrt_lin1_ok

(** val api_sqrt_lin0_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sqrt_lin0_ok =
  wg_sqrt_lin0_ok

(** val api_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_arctrig_domain_ok =
  wg_arctrig_domain_ok

(** val api_encode_uint :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let api_encode_uint nbytes v =
  encode_uint_bytes (Z.to_nat nbytes) v

(** val api_decode_uint :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_decode_uint nbytes bs =
  decode_uint_bytes (Z.to_nat nbytes) bs

(** val api_encode_sint :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let api_encode_sint nbytes v =
  encode_sint_bytes (Z.to_nat nbytes) v

(** val api_decode_sint :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_decode_sint nbytes bs =
  decode_sint_bytes (Z.to_nat nbytes) bs

(** val api_encode_init : Zarith_shim.z -> bool -> bool list **)

let api_encode_init nbytes v =
  encode_init_bytes (Z.to_nat nbytes) v

(** val api_float_guard : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_float_guard =
  wg_float_encode_decode_guard_fixed

(** val api_float_guard_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_float_guard_upstream =
  wg_float_encode_decode_guard_upstream

(** val api_refusage_288_is_heap : bool **)

let api_refusage_288_is_heap =
  match place_of_access (refusage_fixed prog_288 0 0) with
  | VP_CVAL -> false
  | VP_HEAP -> true

(** val api_refusage_288_is_heap_upstream : bool **)

let api_refusage_288_is_heap_upstream =
  match place_of_access (refusage_upstream_once prog_288 0 0) with
  | VP_CVAL -> false
  | VP_HEAP -> true

(** val api_refusage_param_byaddr_ok : bool -> bool **)

let api_refusage_param_byaddr_ok is_byaddr =
  let a = if is_byaddr then RAAddr else RAValue in
  (match lookup_ra 0 (wg_refusage_param_fixed a (AMLocVar 0)) with
   | RAAddr -> true
   | _ -> false)

(** val api_refusage_param_byaddr_ok_upstream : bool -> bool **)

let api_refusage_param_byaddr_ok_upstream is_byaddr =
  let a = if is_byaddr then RAAddr else RAValue in
  (match lookup_ra 0 (wg_refusage_param_upstream a (AMLocVar 0)) with
   | RAAddr -> true
   | _ -> false)

(** val seg_of_triple :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> ptr_seg **)

let seg_of_triple = function
| (p, hi) -> let (b, lo) = p in { ps_base = b; ps_lo = lo; ps_hi = hi }

(** val api_ptr_subset :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_ptr_subset ra rb =
  wg_ptr_subset_fixed (map seg_of_triple ra) (map seg_of_triple rb)

(** val api_ptr_subset_upstream :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_ptr_subset_upstream ra rb =
  wg_ptr_subset_upstream (map seg_of_triple ra) (map seg_of_triple rb)

type ptr_comp_atom =
| PCNullA
| PCValidA
| PCNullB
| PCValidB
| PCSameBase

type ptr_comp_form =
| PCTrue
| PCFalse
| PCAtom of ptr_comp_atom
| PCNot of ptr_comp_form
| PCAnd of ptr_comp_form * ptr_comp_form
| PCOr of ptr_comp_form * ptr_comp_form

(** val pc_of_opt : ptr_comp_atom -> bool option -> ptr_comp_form **)

let pc_of_opt a = function
| Some b -> if b then PCTrue else PCFalse
| None -> PCAtom a

(** val pc_and : ptr_comp_form -> ptr_comp_form -> ptr_comp_form **)

let pc_and f1 f2 =
  match f1 with
  | PCTrue -> (match f2 with
               | PCFalse -> PCFalse
               | _ -> f2)
  | PCFalse -> PCFalse
  | _ ->
    (match f2 with
     | PCTrue -> f1
     | PCFalse -> PCFalse
     | _ -> PCAnd (f1, f2))

(** val pc_or : ptr_comp_form -> ptr_comp_form -> ptr_comp_form **)

let pc_or f1 f2 =
  match f1 with
  | PCTrue -> PCTrue
  | PCFalse -> (match f2 with
                | PCTrue -> PCTrue
                | _ -> f2)
  | _ -> (match f2 with
          | PCTrue -> PCTrue
          | PCFalse -> f1
          | _ -> PCOr (f1, f2))

(** val api_ptr_comparable :
    bool option -> bool option -> bool option -> bool option -> bool option ->
    ptr_comp_form **)

let api_ptr_comparable null_a valid_a null_b valid_b same_base =
  let na = pc_of_opt PCNullA null_a in
  let va = pc_of_opt PCValidA valid_a in
  let nb = pc_of_opt PCNullB null_b in
  let vb = pc_of_opt PCValidB valid_b in
  let sb = pc_of_opt PCSameBase same_base in
  pc_and (pc_or na va) (pc_and (pc_or nb vb) (pc_or na (pc_or nb sb)))

(** val api_ptr_comparable_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_ptr_comparable_upstream =
  wg_ptr_comparable_upstream

(** val api_wprte_missing_sf : bool -> bool -> bool -> bool **)

let api_wprte_missing_sf opt_sf comp_f2i comp_sf =
  let opt_on = fun k -> match k with
                        | RTE_SpecialFloat -> opt_sf
                        | _ -> false
  in
  let comp = fun k ->
    match k with
    | RTE_FloatToInt -> comp_f2i
    | RTE_SpecialFloat -> comp_sf
    | _ -> false
  in
  wprte_missing_fixed opt_on comp

(** val api_wprte_missing_sf_upstream : bool -> bool -> bool -> bool **)

let api_wprte_missing_sf_upstream opt_sf comp_f2i comp_sf =
  let opt_on = fun k -> match k with
                        | RTE_SpecialFloat -> opt_sf
                        | _ -> false
  in
  let comp = fun k ->
    match k with
    | RTE_FloatToInt -> comp_f2i
    | RTE_SpecialFloat -> comp_sf
    | _ -> false
  in
  wprte_missing_upstream opt_on comp

(** val api_rec_ddata_count :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_rec_ddata_count ts ctor_args =
  Z.of_nat
    (count_nat (Z.to_nat ts)
      (rec_ddata_entries_fixed (Z.to_nat ts) (map Z.to_nat ctor_args) []))

(** val api_rec_ddata_count_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_rec_ddata_count_upstream ts ctor_args =
  Z.of_nat
    (count_nat (Z.to_nat ts)
      (rec_ddata_entries_upstream (Stdlib.succ (Stdlib.succ 0)) (Z.to_nat ts)
        (map Z.to_nat ctor_args) []))

(** val api_driver_lookup_bool : bool -> bool **)

let api_driver_lookup_bool is_bool =
  let ty = if is_bool then ATBool else ATInt in
  (match driver_lookup
           (driver_register driver_kind_fixed [] (Stdlib.succ 0) (ty :: [])
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ
             0)))))))))))))))))))))))))))))))))))))))))))
           (Stdlib.succ 0) ((lkind_of_acsl ty) :: []) with
   | Some _ -> true
   | None -> false)

(** val api_driver_lookup_bool_upstream : bool -> bool **)

let api_driver_lookup_bool_upstream is_bool =
  let ty = if is_bool then ATBool else ATInt in
  (match driver_lookup
           (driver_register driver_kind_upstream [] (Stdlib.succ 0) (ty :: [])
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ
             0)))))))))))))))))))))))))))))))))))))))))))
           (Stdlib.succ 0) ((lkind_of_acsl ty) :: []) with
   | Some _ -> true
   | None -> false)

(** val api_vset_descr_is_empty : (Zarith_shim.z * bool) list -> bool **)

let api_vset_descr_is_empty entries =
  vset_is_empty_fixed (VSDescr entries)

(** val api_vset_descr_is_empty_upstream :
    (Zarith_shim.z * bool) list -> bool **)

let api_vset_descr_is_empty_upstream entries =
  vset_is_empty_upstream (VSDescr entries)

type land_leq_cond =
| LAndTrue
| LAndFalse
| LAndNotFound
| LAndAllNeg
| LAndAnyInRange of Zarith_shim.z
| LAndAnyInRangeOrAllNeg of Zarith_shim.z
| LAndAllNegAndAnyLeq of Zarith_shim.z

(** val opt_is_some : 'a1 option -> bool **)

let opt_is_some = function
| Some _ -> true
| None -> false

(** val opt_in_range : Zarith_shim.z -> Zarith_shim.z option -> bool **)

let opt_in_range n0 = function
| Some v ->
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v) (Zarith_shim.z_leb v n0)
| None -> false

(** val opt_is_neg : Zarith_shim.z option -> bool **)

let opt_is_neg = function
| Some v -> Zarith_shim.z_ltb v Zarith_shim.z_zero
| None -> false

(** val opt_is_nonneg : Zarith_shim.z option -> bool **)

let opt_is_nonneg = function
| Some v -> Zarith_shim.z_leb Zarith_shim.z_zero v
| None -> false

(** val opt_is_le : Zarith_shim.z -> Zarith_shim.z option -> bool **)

let opt_is_le n0 = function
| Some v -> Zarith_shim.z_leb v n0
| None -> false

(** val api_bitrange_land_leq_cond :
    bool -> Zarith_shim.z option list -> Zarith_shim.z -> land_leq_cond **)

let api_bitrange_land_leq_cond positive0 xs n0 =
  match xs with
  | [] -> LAndNotFound
  | _ :: _ ->
    if Zarith_shim.z_leb Zarith_shim.z_zero n0
    then if existsb (opt_in_range n0) xs
         then LAndTrue
         else if forallb opt_is_some xs
              then if positive0
                   then LAndFalse
                   else if forallb opt_is_neg xs then LAndTrue else LAndFalse
              else if positive0
                   then LAndAnyInRange n0
                   else if existsb opt_is_nonneg xs
                        then LAndAnyInRange n0
                        else LAndAnyInRangeOrAllNeg n0
    else if positive0
         then LAndNotFound
         else if existsb opt_is_nonneg xs
              then LAndFalse
              else if forallb opt_is_some xs
                   then if existsb (opt_is_le n0) xs
                        then LAndTrue
                        else LAndFalse
                   else if existsb (opt_is_le n0) xs
                        then LAndAllNeg
                        else LAndAllNegAndAnyLeq n0

(** val api_bitrange_land_leq_cond_upstream :
    bool -> Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_bitrange_land_leq_cond_upstream positive0 xs n0 =
  if Zarith_shim.z_leb Zarith_shim.z_zero n0
  then let case1 =
         existsb (fun v ->
           (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
             (Zarith_shim.z_leb v n0))
           xs
       in
       if positive0
       then case1
       else (||) case1
              (existsb (fun v -> Zarith_shim.z_ltb v Zarith_shim.z_zero) xs)
  else if positive0
       then false
       else let case1 = existsb (fun v -> Zarith_shim.z_leb v n0) xs in
            if Zarith_shim.z_ltb n0 (Zarith_shim.z_opp Zarith_shim.z_one)
            then case1
            else (||) case1
                   (existsb (fun v -> Zarith_shim.z_ltb v Zarith_shim.z_zero)
                     xs)

(** val bitwised_check_exact :
    int -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rec bitwised_check_exact n0 x y =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    let m = Zarith_shim.z_shiftl Zarith_shim.z_one (Z.of_nat k) in
    (&&) (Zarith_shim.z_eqb (Zarith_shim.z_land x m) (Zarith_shim.z_land y m))
      (bitwised_check_exact k x y))
    n0

(** val bitwised_check_upstream :
    int -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rec bitwised_check_upstream n0 x y =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    let m = ocaml63_lsl1 k in
    (&&) (Zarith_shim.z_eqb (Zarith_shim.z_land x m) (Zarith_shim.z_land y m))
      (bitwised_check_upstream k x y))
    n0

(** val api_bitwised_mask : Zarith_shim.z -> Zarith_shim.z **)

let api_bitwised_mask k =
  Zarith_shim.z_shiftl Zarith_shim.z_one k

(** val api_bitwised_mask_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_bitwised_mask_upstream k =
  ocaml63_lsl1 (Z.to_nat k)

(** val api_bitwised_eq :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bitwised_eq nbits x y =
  let vmax = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) nbits in
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero nbits)
            (Zarith_shim.z_leb Zarith_shim.z_zero x))
          (Zarith_shim.z_ltb x vmax))
        (Zarith_shim.z_leb Zarith_shim.z_zero y))
      (Zarith_shim.z_ltb y vmax))
    (bitwised_check_exact (Z.to_nat nbits) x y)

(** val api_bitwised_eq_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bitwised_eq_upstream nbits x y =
  let vmax = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) nbits in
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero nbits)
            (Zarith_shim.z_leb Zarith_shim.z_zero x))
          (Zarith_shim.z_ltb x vmax))
        (Zarith_shim.z_leb Zarith_shim.z_zero y))
      (Zarith_shim.z_ltb y vmax))
    (bitwised_check_upstream (Z.to_nat nbits) x y)

(** val api_tac_range_covers :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_tac_range_covers v a b =
  (&&) (Zarith_shim.z_leb a b)
    ((||)
      ((||) (Zarith_shim.z_ltb v a)
        ((&&) (Zarith_shim.z_leb a v) (Zarith_shim.z_leb v b)))
      (Zarith_shim.z_ltb b v))

(** val api_seq_repeat_len :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_seq_repeat_len elem_len n0 =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_mul elem_len n0

(** val api_proofscript_pending : bool list -> Zarith_shim.z **)

let api_proofscript_pending verdicts =
  let sc = PSTactic (0,
    (map (fun ok -> PSProver (if ok then PVValid else PVUnknown)) verdicts))
  in
  Z.of_nat (ps_pending sc)

(** val api_caveat_main_sep :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_caveat_main_sep =
  caveat_main_sep_fixed

(** val api_caveat_main_sep_upstream :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_caveat_main_sep_upstream =
  caveat_main_sep_upstream

(** val api_heap_malloc_free_roundtrip : Zarith_shim.z -> bool **)

let api_heap_malloc_free_roundtrip sz =
  let h0 = { dh_alloc = (fun _ -> Zarith_shim.z_zero); dh_region = (fun b ->
    if Zarith_shim.z_ltb (Zarith_shim.z_2p Zarith_shim.z_one) b
    then b
    else Zarith_shim.z_zero); dh_mem = (fun _ _ -> Zarith_shim.z_zero);
    dh_next = (Zarith_shim.z_2p1 Zarith_shim.z_one) }
  in
  (match dh_malloc h0 sz with
   | Some p ->
     let (h1, b) = p in
     (&&)
       ((&&) (is_valid_rw_b h1 b Zarith_shim.z_zero sz) (is_freeable_b h1 b))
       (match dh_free h1 b with
        | Some h2 ->
          (&&)
            ((&&) (negb (is_valid_rw_b h2 b Zarith_shim.z_zero sz))
              (negb (is_freeable_b h2 b)))
            (match dh_free h2 b with
             | Some _ -> false
             | None -> true)
        | None -> false)
   | None -> false)

(** val api_heap_free_region_allowed :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_heap_free_region_allowed region alloc_sz =
  let h = { dh_alloc = (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_one
    then alloc_sz
    else Zarith_shim.z_zero); dh_region = (fun _ -> region); dh_mem =
    (fun _ _ -> Zarith_shim.z_zero); dh_next = (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))) }
  in
  (match dh_free h Zarith_shim.z_one with
   | Some _ -> true
   | None -> false)

(** val api_region_merge_size :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_region_merge_size s1 s2 =
  rlayout_size (rmerge_layout Nat.min (RBlob s1) (RBlob s2))

(** val api_region_add_field_range_strict :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_region_add_field_range_strict sz off len =
  match radd_field_range_fixed sz off len 0 with
  | Some r0 ->
    (match r0 with
     | RBlob _ -> true
     | RCell (_, _) -> false
     | RCompound (s, l) ->
       (match l with
        | [] -> false
        | r :: l0 ->
          (match l0 with
           | [] ->
             negb
               ((&&) (Zarith_shim.z_eqb r.r_off Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb r.r_len s))
           | _ :: _ -> false)))
  | None -> false

(** val api_region_add_field_range_strict_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_region_add_field_range_strict_upstream sz off len =
  match radd_field_range_upstream sz off len 0 with
  | Some r0 ->
    (match r0 with
     | RBlob _ -> true
     | RCell (_, _) -> false
     | RCompound (s, l) ->
       (match l with
        | [] -> false
        | r :: l0 ->
          (match l0 with
           | [] ->
             negb
               ((&&) (Zarith_shim.z_eqb r.r_off Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb r.r_len s))
           | _ :: _ -> false)))
  | None -> false

(** val api_wpreached_por_false_is_dead : bool -> bool -> bool **)

let api_wpreached_por_false_is_dead p_is_false q_is_false =
  let p = if p_is_false then RPFalse else RPTrue in
  let q = if q_is_false then RPFalse else RPTrue in
  is_pred_const_fixed false (RPOr (p, q))

(** val api_wpreached_por_false_is_dead_upstream : bool -> bool -> bool **)

let api_wpreached_por_false_is_dead_upstream p_is_false q_is_false =
  let p = if p_is_false then RPFalse else RPTrue in
  let q = if q_is_false then RPFalse else RPTrue in
  is_pred_const_upstream false (RPOr (p, q))

(** val api_ctor_retained_globs :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list -> bool ->
    Zarith_shim.z list **)

let api_ctor_retained_globs all_globs const_globs written_globs has_indirect =
  let is_const = fun g ->
    existsb (fun c -> Zarith_shim.z_eqb (Z.of_nat g) c) const_globs
  in
  let mk_wr = fun w -> CWriteGlob ((Z.to_nat w), (CECst Zarith_shim.z_one)) in
  let body =
    fold_right (fun x x0 -> CSeq (x, x0))
      (if has_indirect then CWriteIndirect else CSkip)
      (map mk_wr written_globs)
  in
  map Z.of_nat
    (retained_inits_after_ctors (map Z.to_nat all_globs) is_const
      (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one)))))), body) :: []))

(** val api_q_to_float32 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let api_q_to_float32 =
  round_q_to_f32

(** val api_q_to_float32_upstream :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let api_q_to_float32_upstream =
  round_q_to_f32_double_upstream

(** val api_q_to_float64 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let api_q_to_float64 =
  round_q_to_f64

(** val api_f64_bits_is_finite : Zarith_shim.z -> bool **)

let api_f64_bits_is_finite =
  f64_bits_is_finite

(** val api_q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_q_is_finite =
  q_is_finite

(** val api_probe_vc_vars :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_probe_vc_vars =
  probe_vc_vars_fixed

(** val api_probe_vc_vars_upstream :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_probe_vc_vars_upstream =
  probe_vc_vars_upstream

(** val api_void_fun_object_kind :
    bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj **)

let api_void_fun_object_kind =
  void_fun_object_kind

(** val api_allow_var_alloc_sizeof : bool -> bool **)

let api_allow_var_alloc_sizeof =
  allow_var_alloc_sizeof

(** val api_memvar_fun_uses_mem : bool -> bool **)

let api_memvar_fun_uses_mem =
  memvar_fun_uses_mem

(** val api_q_truncate :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_q_truncate =
  q_truncate_fixed

(** val api_q_truncate_upstream :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_q_truncate_upstream =
  q_truncate_upstream

(** val api_range_comb_action :
    bool option -> bool option -> range_comb_action **)

let api_range_comb_action =
  range_comb_action_fixed

(** val api_pred_def_polarity : bool -> polarity **)

let api_pred_def_polarity =
  pred_def_polarity
