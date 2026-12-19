
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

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



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
  (** val eqb : int -> int -> bool **)

  let rec eqb n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> true)
        (fun _ -> false)
        m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> eqb n' m')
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
 end

module Coq_Pos =
 struct
  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let pow x =
    iter (Zarith_shim.z_mul x) Zarith_shim.z_one

  (** val square : Zarith_shim.z -> Zarith_shim.z **)

  let rec square p =
    Zarith_shim.z_pos_case
      (fun p0 -> Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_add (square p0) p0)))
      (fun p0 -> Zarith_shim.z_2p (Zarith_shim.z_2p (square p0)))
      (fun _ -> Zarith_shim.z_one)
      p
 end

module N =
 struct
  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_succ_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q0),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q0), r'))
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q0),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q0), r'))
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

module Coq_Z =
 struct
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

  (** val sgn : Zarith_shim.z -> Zarith_shim.z **)

  let sgn z0 =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun _ -> Zarith_shim.z_one)
      (fun _ -> Zarith_shim.z_opp Zarith_shim.z_one)
      z0

  (** val log2_up : Zarith_shim.z -> Zarith_shim.z **)

  let log2_up a =
    (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
      (fun _ -> Zarith_shim.z_zero)
      (fun _ ->
      Zarith_shim.z_succ (Zarith_shim.z_log2 (Zarith_shim.z_pred a)))
      (fun _ -> Zarith_shim.z_zero)
      (Zarith_shim.z_compare Zarith_shim.z_one a)
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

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

type ikind =
| IBool
| IChar
| ISChar
| IUChar
| IShort
| IUShort
| IInt
| IUInt
| ILong
| IULong
| ILongLong
| IULongLong

type fkind =
| FFloat
| FDouble
| FLongDouble

(** val ikind_eq_dec : ikind -> ikind -> bool **)

let ikind_eq_dec a b =
  match a with
  | IBool -> (match b with
              | IBool -> true
              | _ -> false)
  | IChar -> (match b with
              | IChar -> true
              | _ -> false)
  | ISChar -> (match b with
               | ISChar -> true
               | _ -> false)
  | IUChar -> (match b with
               | IUChar -> true
               | _ -> false)
  | IShort -> (match b with
               | IShort -> true
               | _ -> false)
  | IUShort -> (match b with
                | IUShort -> true
                | _ -> false)
  | IInt -> (match b with
             | IInt -> true
             | _ -> false)
  | IUInt -> (match b with
              | IUInt -> true
              | _ -> false)
  | ILong -> (match b with
              | ILong -> true
              | _ -> false)
  | IULong -> (match b with
               | IULong -> true
               | _ -> false)
  | ILongLong -> (match b with
                  | ILongLong -> true
                  | _ -> false)
  | IULongLong -> (match b with
                   | IULongLong -> true
                   | _ -> false)

(** val fkind_eq_dec : fkind -> fkind -> bool **)

let fkind_eq_dec a b =
  match a with
  | FFloat -> (match b with
               | FFloat -> true
               | _ -> false)
  | FDouble -> (match b with
                | FDouble -> true
                | _ -> false)
  | FLongDouble -> (match b with
                    | FLongDouble -> true
                    | _ -> false)

(** val ik_bits : ikind -> Zarith_shim.z **)

let ik_bits = function
| IBool ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| IChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| ISChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| IUChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| IShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| IUShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| IInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| IUInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ik_signed : ikind -> bool **)

let ik_signed = function
| IBool -> false
| IUChar -> false
| IUShort -> false
| IUInt -> false
| IULong -> false
| IULongLong -> false
| _ -> true

(** val ik_min : ikind -> Zarith_shim.z **)

let ik_min k = match k with
| IBool -> Zarith_shim.z_zero
| _ ->
  if ik_signed k
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (ik_bits k) Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val ik_max : ikind -> Zarith_shim.z **)

let ik_max k = match k with
| IBool -> Zarith_shim.z_one
| _ ->
  if ik_signed k
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (ik_bits k) Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (ik_bits k))
         Zarith_shim.z_one

(** val in_range : ikind -> Zarith_shim.z -> bool **)

let in_range k z0 =
  (&&) (Zarith_shim.z_leb (ik_min k) z0) (Zarith_shim.z_leb z0 (ik_max k))

(** val wrap : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let wrap k z0 =
  match k with
  | IBool ->
    if Zarith_shim.z_eqb z0 Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else Zarith_shim.z_one
  | _ ->
    let m = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (ik_bits k)
    in
    let r = Zarith_shim.z_fmod z0 m in
    if ik_signed k
    then if Zarith_shim.z_leb r (ik_max k) then r else Zarith_shim.z_sub r m
    else r

type ctype =
| CVoid
| CInt of ikind
| CBitField of ikind * Zarith_shim.z
| CEnum of ikind
| CFloat of fkind
| CPtr of ctype
| CArray of ctype * Zarith_shim.z option
| CFun of ctype * ctype list

type ltype =
| LInteger
| LReal
| LBoolean
| LC of ctype
| LVar of int
| LApp of int * ltype list
| LSet of ltype
| LArrow of ltype list * ltype

(** val is_c_integral : ctype -> bool **)

let is_c_integral = function
| CInt _ -> true
| CBitField (_, _) -> true
| CEnum _ -> true
| _ -> false

(** val is_c_float : ctype -> bool **)

let is_c_float = function
| CFloat _ -> true
| _ -> false

(** val is_integral_ltype : ltype -> bool **)

let is_integral_ltype = function
| LInteger -> true
| LC c -> is_c_integral c
| _ -> false

(** val is_real_ltype : ltype -> bool **)

let is_real_ltype = function
| LReal -> true
| LC c -> is_c_float c
| _ -> false

(** val is_arith_ltype : ltype -> bool **)

let is_arith_ltype t =
  (||) (is_integral_ltype t) (is_real_ltype t)

(** val ckind : ctype -> ikind option **)

let ckind = function
| CInt k -> Some k
| CBitField (k, _) -> Some k
| CEnum k -> Some k
| _ -> None

(** val c_min : ctype -> Zarith_shim.z option **)

let c_min = function
| CInt k -> Some (ik_min k)
| CBitField (k, w) ->
  if ik_signed k
  then Some
         (Zarith_shim.z_opp
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_sub w Zarith_shim.z_one)))
  else Some Zarith_shim.z_zero
| CEnum k -> Some (ik_min k)
| _ -> None

(** val c_max : ctype -> Zarith_shim.z option **)

let c_max = function
| CInt k -> Some (ik_max k)
| CBitField (k, w) ->
  if ik_signed k
  then Some
         (Zarith_shim.z_sub
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_sub w Zarith_shim.z_one))
           Zarith_shim.z_one)
  else Some
         (Zarith_shim.z_sub
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)
           Zarith_shim.z_one)
| CEnum k -> Some (ik_max k)
| _ -> None

(** val ctype_eqb : ctype -> ctype -> bool **)

let rec ctype_eqb a b =
  match a with
  | CVoid -> (match b with
              | CVoid -> true
              | _ -> false)
  | CInt k1 ->
    (match b with
     | CInt k2 -> if ikind_eq_dec k1 k2 then true else false
     | _ -> false)
  | CBitField (k1, w1) ->
    (match b with
     | CBitField (k2, w2) ->
       (&&) (if ikind_eq_dec k1 k2 then true else false)
         (Zarith_shim.z_eqb w1 w2)
     | _ -> false)
  | CEnum k1 ->
    (match b with
     | CEnum k2 -> if ikind_eq_dec k1 k2 then true else false
     | _ -> false)
  | CFloat f1 ->
    (match b with
     | CFloat f2 -> if fkind_eq_dec f1 f2 then true else false
     | _ -> false)
  | CPtr t1 -> (match b with
                | CPtr t2 -> ctype_eqb t1 t2
                | _ -> false)
  | CArray (t1, l1) ->
    (match b with
     | CArray (t2, l2) ->
       (&&) (ctype_eqb t1 t2)
         (match l1 with
          | Some x ->
            (match l2 with
             | Some y -> Zarith_shim.z_eqb x y
             | None -> false)
          | None -> (match l2 with
                     | Some _ -> false
                     | None -> true))
     | _ -> false)
  | CFun (r1, a1) ->
    (match b with
     | CFun (r2, a2) ->
       (&&) (ctype_eqb r1 r2)
         (let rec go l1 l2 =
            match l1 with
            | [] -> (match l2 with
                     | [] -> true
                     | _ :: _ -> false)
            | x :: xs ->
              (match l2 with
               | [] -> false
               | y :: ys -> (&&) (ctype_eqb x y) (go xs ys))
          in go a1 a2)
     | _ -> false)

(** val ltype_eqb : ltype -> ltype -> bool **)

let rec ltype_eqb a b =
  match a with
  | LInteger -> (match b with
                 | LInteger -> true
                 | _ -> false)
  | LReal -> (match b with
              | LReal -> true
              | _ -> false)
  | LBoolean -> (match b with
                 | LBoolean -> true
                 | _ -> false)
  | LC c1 -> (match b with
              | LC c2 -> ctype_eqb c1 c2
              | _ -> false)
  | LVar n1 -> (match b with
                | LVar n2 -> Nat.eqb n1 n2
                | _ -> false)
  | LApp (f1, a1) ->
    (match b with
     | LApp (f2, a2) ->
       (&&) (Nat.eqb f1 f2)
         (let rec go l1 l2 =
            match l1 with
            | [] -> (match l2 with
                     | [] -> true
                     | _ :: _ -> false)
            | x :: xs ->
              (match l2 with
               | [] -> false
               | y :: ys -> (&&) (ltype_eqb x y) (go xs ys))
          in go a1 a2)
     | _ -> false)
  | LSet t1 -> (match b with
                | LSet t2 -> ltype_eqb t1 t2
                | _ -> false)
  | LArrow (a1, r1) ->
    (match b with
     | LArrow (a2, r2) ->
       (&&) (ltype_eqb r1 r2)
         (let rec go l1 l2 =
            match l1 with
            | [] -> (match l2 with
                     | [] -> true
                     | _ :: _ -> false)
            | x :: xs ->
              (match l2 with
               | [] -> false
               | y :: ys -> (&&) (ltype_eqb x y) (go xs ys))
          in go a1 a2)
     | _ -> false)

type subst = (int * ltype) list

(** val lookup : subst -> int -> ltype option **)

let rec lookup s n0 =
  match s with
  | [] -> None
  | p :: r -> let (m, t) = p in if Nat.eqb m n0 then Some t else lookup r n0

(** val apply : subst -> ltype -> ltype **)

let rec apply s t = match t with
| LVar n0 -> (match lookup s n0 with
              | Some u -> u
              | None -> t)
| LApp (f, args) -> LApp (f, (map (apply s) args))
| LSet u -> LSet (apply s u)
| LArrow (args, r) -> LArrow ((map (apply s) args), (apply s r))
| _ -> t

(** val occurs : int -> ltype -> bool **)

let rec occurs n0 = function
| LVar m -> Nat.eqb n0 m
| LApp (_, args) -> existsb (occurs n0) args
| LSet u -> occurs n0 u
| LArrow (args, r) -> (||) (existsb (occurs n0) args) (occurs n0 r)
| _ -> false

(** val lsize : ltype -> int **)

let rec lsize = function
| LApp (_, args) ->
  Stdlib.succ (fold_right (fun u acc -> (+) (lsize u) acc) 0 args)
| LSet u -> Stdlib.succ (lsize u)
| LArrow (args, r) ->
  Stdlib.succ (fold_right (fun u acc -> (+) (lsize u) acc) (lsize r) args)
| _ -> Stdlib.succ 0

(** val bind : subst -> int -> ltype -> subst **)

let bind s n0 t =
  (n0, t) :: (map (fun p -> ((fst p), (apply ((n0, t) :: []) (snd p)))) s)

(** val unify_fuel : int -> subst -> ltype -> ltype -> subst option **)

let rec unify_fuel fuel s a b =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun f ->
    let a' = apply s a in
    let b' = apply s b in
    (match a' with
     | LVar n0 ->
       (match b' with
        | LVar m -> if Nat.eqb n0 m then Some s else Some (bind s n0 b')
        | _ -> if occurs n0 b' then None else Some (bind s n0 b'))
     | LApp (f1, a1) ->
       (match b' with
        | LVar m -> if occurs m a' then None else Some (bind s m a')
        | LApp (f2, a2) ->
          if Nat.eqb f1 f2
          then let rec go s0 l1 l2 =
                 match l1 with
                 | [] -> (match l2 with
                          | [] -> Some s0
                          | _ :: _ -> None)
                 | x :: xs ->
                   (match l2 with
                    | [] -> None
                    | y :: ys ->
                      (match unify_fuel f s0 x y with
                       | Some s1 -> go s1 xs ys
                       | None -> None))
               in go s a1 a2
          else None
        | _ -> if ltype_eqb a' b' then Some s else None)
     | LSet u1 ->
       (match b' with
        | LVar m -> if occurs m a' then None else Some (bind s m a')
        | LSet u2 -> unify_fuel f s u1 u2
        | _ -> if ltype_eqb a' b' then Some s else None)
     | LArrow (a1, r1) ->
       (match b' with
        | LVar m -> if occurs m a' then None else Some (bind s m a')
        | LArrow (a2, r2) ->
          (match unify_fuel f s r1 r2 with
           | Some s1 ->
             let rec go s0 l1 l2 =
               match l1 with
               | [] -> (match l2 with
                        | [] -> Some s0
                        | _ :: _ -> None)
               | x :: xs ->
                 (match l2 with
                  | [] -> None
                  | y :: ys ->
                    (match unify_fuel f s0 x y with
                     | Some s2 -> go s2 xs ys
                     | None -> None))
             in go s1 a1 a2
           | None -> None)
        | _ -> if ltype_eqb a' b' then Some s else None)
     | _ ->
       (match b' with
        | LVar m -> if occurs m a' then None else Some (bind s m a')
        | _ -> if ltype_eqb a' b' then Some s else None)))
    fuel

(** val unify : ltype -> ltype -> subst option **)

let unify a b =
  match unify_fuel ((+) (lsize a) (lsize b)) [] a b with
  | Some s -> if ltype_eqb (apply s a) (apply s b) then Some s else None
  | None -> None

(** val is_instance : ltype -> ltype -> bool **)

let is_instance a b =
  match unify a b with
  | Some _ -> true
  | None -> false

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod

type term =
| TK of Zarith_shim.z
| TV of int
| TNeg of term
| TBin of binop * term * term

type env = int -> Zarith_shim.z

(** val sem_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let sem_binop op a b =
  match op with
  | OAdd -> Zarith_shim.z_add a b
  | OSub -> Zarith_shim.z_sub a b
  | OMul -> Zarith_shim.z_mul a b
  | ODiv -> Zarith_shim.z_quot a b
  | OMod -> Zarith_shim.z_rem a b

(** val teval : env -> term -> Zarith_shim.z **)

let rec teval e = function
| TK z0 -> z0
| TV n0 -> e n0
| TNeg u -> Zarith_shim.z_opp (teval e u)
| TBin (op, a, b) -> sem_binop op (teval e a) (teval e b)

type rel =
| REq
| RNe
| RLt
| RLe
| RGt
| RGe

(** val sem_rel : rel -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sem_rel r a b =
  match r with
  | REq -> Zarith_shim.z_eqb a b
  | RNe -> negb (Zarith_shim.z_eqb a b)
  | RLt -> Zarith_shim.z_ltb a b
  | RLe -> Zarith_shim.z_leb a b
  | RGt -> Zarith_shim.z_gtb a b
  | RGe -> Zarith_shim.z_geb a b

type pred =
| PT
| PF
| PRel of rel * term * term
| PAnd of pred * pred
| POr of pred * pred
| PXor of pred * pred
| PNot of pred
| PImp of pred * pred
| PIff of pred * pred
| PIf of pred * pred * pred
| PForall of int list * pred
| PExists of int list * pred
| PLet of int * term * pred

(** val upd : env -> int -> Zarith_shim.z -> env **)

let upd e n0 z0 m =
  if Nat.eqb m n0 then z0 else e m

(** val pand : pred -> pred -> pred **)

let pand p1 p2 =
  match p1 with
  | PT -> p2
  | PF -> p1
  | _ -> (match p2 with
          | PT -> p1
          | PF -> p2
          | _ -> PAnd (p1, p2))

(** val por : pred -> pred -> pred **)

let por p1 p2 =
  match p1 with
  | PT -> p1
  | PF -> p2
  | _ -> (match p2 with
          | PT -> p2
          | PF -> p1
          | _ -> POr (p1, p2))

(** val pnot : pred -> pred **)

let pnot p = match p with
| PT -> PF
| PF -> PT
| PNot q0 -> q0
| _ -> PNot p

(** val pxor_upstream : pred -> pred -> pred **)

let pxor_upstream p1 p2 =
  match p1 with
  | PT -> (match p2 with
           | PT -> PF
           | _ -> p1)
  | PF -> p2
  | _ -> (match p2 with
          | PT -> p2
          | PF -> p1
          | _ -> PXor (p1, p2))

(** val pxor : pred -> pred -> pred **)

let pxor p1 p2 =
  match p1 with
  | PT -> (match p2 with
           | PT -> PF
           | _ -> pnot p2)
  | PF -> (match p2 with
           | PT -> pnot p1
           | _ -> p2)
  | _ -> (match p2 with
          | PT -> pnot p1
          | PF -> p1
          | _ -> PXor (p1, p2))

(** val pimplies : pred -> pred -> pred **)

let pimplies p1 p2 =
  match p1 with
  | PT -> p2
  | PF -> (match p2 with
           | PT -> p2
           | _ -> PT)
  | _ -> (match p2 with
          | PT -> p2
          | _ -> PImp (p1, p2))

(** val pif : pred -> pred -> pred -> pred **)

let pif c p2 p3 =
  match p2 with
  | PT -> (match p3 with
           | PT -> PT
           | _ -> PIf (c, p2, p3))
  | PF -> (match p3 with
           | PF -> PF
           | _ -> PIf (c, p2, p3))
  | _ -> PIf (c, p2, p3)

(** val piff : pred -> pred -> pred **)

let piff p2 p3 =
  match p2 with
  | PT -> p3
  | PF -> (match p3 with
           | PT -> p2
           | PF -> PT
           | _ -> PIff (p2, p3))
  | _ -> (match p3 with
          | PT -> p2
          | _ -> PIff (p2, p3))

(** val pforall : int list -> pred -> pred **)

let pforall vs p =
  match vs with
  | [] -> p
  | _ :: _ -> (match p with
               | PT -> p
               | _ -> PForall (vs, p))

(** val pexists : int list -> pred -> pred **)

let pexists vs p =
  match vs with
  | [] -> p
  | _ :: _ -> (match p with
               | PF -> p
               | _ -> PExists (vs, p))

(** val peval : env -> pred -> bool option **)

let rec peval e = function
| PT -> Some true
| PF -> Some false
| PRel (r, a, b) -> Some (sem_rel r (teval e a) (teval e b))
| PAnd (p0, q0) ->
  (match peval e p0 with
   | Some a ->
     (match peval e q0 with
      | Some b -> Some ((&&) a b)
      | None -> None)
   | None -> None)
| POr (p0, q0) ->
  (match peval e p0 with
   | Some a ->
     (match peval e q0 with
      | Some b -> Some ((||) a b)
      | None -> None)
   | None -> None)
| PXor (p0, q0) ->
  (match peval e p0 with
   | Some a ->
     (match peval e q0 with
      | Some b -> Some (xorb a b)
      | None -> None)
   | None -> None)
| PNot p0 -> (match peval e p0 with
              | Some a -> Some (negb a)
              | None -> None)
| PImp (p0, q0) ->
  (match peval e p0 with
   | Some a ->
     (match peval e q0 with
      | Some b -> Some (implb a b)
      | None -> None)
   | None -> None)
| PIff (p0, q0) ->
  (match peval e p0 with
   | Some a -> (match peval e q0 with
                | Some b -> Some (eqb a b)
                | None -> None)
   | None -> None)
| PIf (c, p0, q0) ->
  (match peval e c with
   | Some c' ->
     (match peval e p0 with
      | Some a ->
        (match peval e q0 with
         | Some b -> Some (if c' then a else b)
         | None -> None)
      | None -> None)
   | None -> None)
| PLet (v, t, p0) -> peval (upd e v (teval e t)) p0
| _ -> None

type fbop =
| FAdd
| FSub
| FMul
| FDiv
| FMod
| FBAnd
| FBOr
| FBXor
| FShl
| FShr
| FEq
| FNe
| FLe
| FGe
| FLt
| FGt
| FLAnd
| FLOr

type fuop =
| FNeg
| FBNot
| FLNot

type fterm =
| FK of Zarith_shim.z
| FVar of int
| FUn of fuop * fterm
| FBin of fbop * fterm * fterm

(** val b2z : bool -> Zarith_shim.z **)

let b2z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val sem_fbop : fbop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let sem_fbop op a b =
  match op with
  | FAdd -> Zarith_shim.z_add a b
  | FSub -> Zarith_shim.z_sub a b
  | FMul -> Zarith_shim.z_mul a b
  | FDiv -> Zarith_shim.z_quot a b
  | FMod -> Zarith_shim.z_rem a b
  | FBAnd -> Zarith_shim.z_land a b
  | FBOr -> Zarith_shim.z_lor a b
  | FBXor -> Zarith_shim.z_lxor a b
  | FShl -> Zarith_shim.z_shiftl a b
  | FShr -> Zarith_shim.z_shiftr a b
  | FEq -> b2z (Zarith_shim.z_eqb a b)
  | FNe -> b2z (negb (Zarith_shim.z_eqb a b))
  | FLe -> b2z (Zarith_shim.z_leb a b)
  | FGe -> b2z (Zarith_shim.z_geb a b)
  | FLt -> b2z (Zarith_shim.z_ltb a b)
  | FGt -> b2z (Zarith_shim.z_gtb a b)
  | FLAnd ->
    b2z
      ((&&) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))
  | FLOr ->
    b2z
      ((||) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))

(** val sem_fuop : fuop -> Zarith_shim.z -> Zarith_shim.z **)

let sem_fuop op a =
  match op with
  | FNeg -> Zarith_shim.z_opp a
  | FBNot -> Zarith_shim.z_lnot a
  | FLNot -> b2z (Zarith_shim.z_eqb a Zarith_shim.z_zero)

(** val fsem : (int -> Zarith_shim.z) -> fterm -> Zarith_shim.z **)

let rec fsem e = function
| FK z0 -> z0
| FVar n0 -> e n0
| FUn (op, u) -> sem_fuop op (fsem e u)
| FBin (op, a, b) -> sem_fbop op (fsem e a) (fsem e b)

(** val zediv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zediv a b =
  Zarith_shim.z_mul (Coq_Z.sgn b) (Zarith_shim.z_fdiv a (Zarith_shim.z_abs b))

(** val zerem : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zerem a b =
  Zarith_shim.z_fmod a (Zarith_shim.z_abs b)

type fres =
| FCrash
| FVal of Zarith_shim.z option

(** val fold_bop_upstream : fbop -> Zarith_shim.z -> Zarith_shim.z -> fres **)

let fold_bop_upstream op i1 i2 =
  match op with
  | FAdd -> FVal (Some (Zarith_shim.z_add i1 i2))
  | FSub -> FVal (Some (Zarith_shim.z_sub i1 i2))
  | FMul -> FVal (Some (Zarith_shim.z_mul i1 i2))
  | FDiv ->
    if Zarith_shim.z_eqb i2 Zarith_shim.z_zero
    then FCrash
    else FVal (Some (zediv i1 i2))
  | FMod ->
    if Zarith_shim.z_eqb i2 Zarith_shim.z_zero
    then FVal None
    else FVal (Some (zerem i1 i2))
  | FBAnd -> FVal (Some (Zarith_shim.z_land i1 i2))
  | FBOr -> FVal (Some (Zarith_shim.z_lor i1 i2))
  | FBXor -> FVal (Some (Zarith_shim.z_lxor i1 i2))
  | FShl ->
    if Zarith_shim.z_geb i2 Zarith_shim.z_zero
    then FVal (Some (Zarith_shim.z_shiftl i1 i2))
    else FVal None
  | FShr ->
    if Zarith_shim.z_geb i2 Zarith_shim.z_zero
    then FVal (Some (Zarith_shim.z_shiftr i1 i2))
    else FVal None
  | _ -> FVal (Some (sem_fbop op i1 i2))

(** val fold_upstream : fterm -> fres **)

let rec fold_upstream = function
| FK z0 -> FVal (Some z0)
| FVar _ -> FVal None
| FUn (op, u) ->
  (match fold_upstream u with
   | FCrash -> FCrash
   | FVal v ->
     (match v with
      | Some i -> FVal (Some (sem_fuop op i))
      | None -> FVal None))
| FBin (op, a, b) ->
  (match fold_upstream a with
   | FCrash -> FCrash
   | FVal v ->
     (match v with
      | Some i1 ->
        (match fold_upstream b with
         | FCrash -> FCrash
         | FVal v0 ->
           (match v0 with
            | Some i2 -> fold_bop_upstream op i1 i2
            | None -> FVal None))
      | None ->
        (match fold_upstream b with
         | FCrash -> FCrash
         | FVal _ -> FVal None)))

(** val fold_bop :
    fbop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let fold_bop op i1 i2 =
  match op with
  | FDiv ->
    if Zarith_shim.z_eqb i2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot i1 i2)
  | FMod ->
    if Zarith_shim.z_eqb i2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem i1 i2)
  | FShl ->
    if Zarith_shim.z_geb i2 Zarith_shim.z_zero
    then Some (sem_fbop op i1 i2)
    else None
  | FShr ->
    if Zarith_shim.z_geb i2 Zarith_shim.z_zero
    then Some (sem_fbop op i1 i2)
    else None
  | _ -> Some (sem_fbop op i1 i2)

(** val fold : fterm -> Zarith_shim.z option **)

let rec fold = function
| FK z0 -> Some z0
| FVar _ -> None
| FUn (op, u) ->
  (match fold u with
   | Some i -> Some (sem_fuop op i)
   | None -> None)
| FBin (op, a, b) ->
  (match fold a with
   | Some i1 ->
     (match fold b with
      | Some i2 -> fold_bop op i1 i2
      | None -> None)
   | None -> None)

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val inject_Z : Zarith_shim.z -> q **)

let inject_Z x =
  { qnum = x; qden = Zarith_shim.z_one }

(** val qeq_bool : q -> q -> bool **)

let qeq_bool x y =
  Zarith_shim.z_eqb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

(** val fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fexp prec emax e =
  Zarith_shim.z_max (Zarith_shim.z_sub e prec) (emin prec emax)

(** val digits2_pos : Zarith_shim.z -> Zarith_shim.z **)

let rec digits2_pos n0 =
  Zarith_shim.z_pos_case
    (fun p -> Zarith_shim.z_succ (digits2_pos p))
    (fun p -> Zarith_shim.z_succ (digits2_pos p))
    (fun _ -> Zarith_shim.z_one)
    n0

(** val zdigits2 : Zarith_shim.z -> Zarith_shim.z **)

let zdigits2 n0 =
  Zarith_shim.z_case
    (fun _ -> n0)
    (fun p -> (digits2_pos p))
    (fun p -> (digits2_pos p))
    n0

(** val iter_pos : ('a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1 **)

let rec iter_pos f n0 x =
  Zarith_shim.z_pos_case
    (fun n' -> iter_pos f n' (iter_pos f n' (f x)))
    (fun n' -> iter_pos f n' (iter_pos f n' x))
    (fun _ -> f x)
    n0

type location =
| Loc_Exact
| Loc_Inexact of int

type shr_record = { shr_m : Zarith_shim.z; shr_r : bool; shr_s : bool }

(** val shr_1 : shr_record -> shr_record **)

let shr_1 mrs =
  let { shr_m = m; shr_r = r; shr_s = s } = mrs in
  let s0 = (||) r s in
  (Zarith_shim.z_case
     (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = false; shr_s =
     s0 })
     (fun p0 ->
     Zarith_shim.z_pos_case
       (fun p -> { shr_m = p; shr_r = true; shr_s = s0 })
       (fun p -> { shr_m = p; shr_r = false; shr_s = s0 })
       (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = true; shr_s = s0 })
       p0)
     (fun p0 ->
     Zarith_shim.z_pos_case
       (fun p -> { shr_m = (Zarith_shim.z_opp p); shr_r = true; shr_s =
       s0 })
       (fun p -> { shr_m = (Zarith_shim.z_opp p); shr_r = false; shr_s =
       s0 })
       (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = true; shr_s = s0 })
       p0)
     m)

(** val loc_of_shr_record : shr_record -> location **)

let loc_of_shr_record mrs =
  let { shr_m = _; shr_r = shr_r0; shr_s = shr_s0 } = mrs in
  if shr_r0
  then if shr_s0 then Loc_Inexact 1 else Loc_Inexact 0
  else if shr_s0 then Loc_Inexact (-1) else Loc_Exact

(** val shr_record_of_loc : Zarith_shim.z -> location -> shr_record **)

let shr_record_of_loc m = function
| Loc_Exact -> { shr_m = m; shr_r = false; shr_s = false }
| Loc_Inexact c ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { shr_m = m; shr_r = true; shr_s = false })
     (fun _ -> { shr_m = m; shr_r = false; shr_s = true })
     (fun _ -> { shr_m = m; shr_r = true; shr_s = true })
     c)

(** val shr :
    shr_record -> Zarith_shim.z -> Zarith_shim.z -> shr_record * Zarith_shim.z **)

let shr mrs e n0 =
  Zarith_shim.z_case
    (fun _ -> (mrs, e))
    (fun p -> ((iter_pos shr_1 p mrs), (Zarith_shim.z_add e n0)))
    (fun _ -> (mrs, e))
    n0

(** val shr_fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    location -> shr_record * Zarith_shim.z **)

let shr_fexp prec emax m e l =
  shr (shr_record_of_loc m l) e
    (Zarith_shim.z_sub (fexp prec emax (Zarith_shim.z_add (zdigits2 m) e)) e)

(** val shl_align :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let shl_align mx ex ex' =
  Zarith_shim.z_case
    (fun _ -> (mx, ex))
    (fun _ -> (mx, ex))
    (fun d -> ((Pos.iter (fun x -> Zarith_shim.z_2p x) mx d),
    ex'))
    (Zarith_shim.z_sub ex' ex)

(** val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location_even nb_steps k =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then Loc_Exact
  else Loc_Inexact
         (Zarith_shim.z_compare
           (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) k)
           nb_steps)

(** val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location_odd nb_steps k =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then Loc_Exact
  else Loc_Inexact
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ -> (-1))
            (fun _ -> (-1))
            (fun _ ->
            1)
            (Zarith_shim.z_compare
              (Zarith_shim.z_add
                (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) k)
                Zarith_shim.z_one)
              nb_steps))

(** val new_location : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location nb_steps =
  if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
       nb_steps
  then new_location_even nb_steps
  else new_location_odd nb_steps

(** val sFdiv_core_binary :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z) * location **)

let sFdiv_core_binary prec emax m1 e1 m2 e2 =
  let d1 = zdigits2 m1 in
  let d2 = zdigits2 m2 in
  let e' =
    Zarith_shim.z_min
      (fexp prec emax
        (Zarith_shim.z_sub (Zarith_shim.z_add d1 e1)
          (Zarith_shim.z_add d2 e2)))
      (Zarith_shim.z_sub e1 e2)
  in
  let s = Zarith_shim.z_sub (Zarith_shim.z_sub e1 e2) e' in
  let m' =
    Zarith_shim.z_case
      (fun _ -> m1)
      (fun _ -> Zarith_shim.z_shiftl m1 s)
      (fun _ -> Zarith_shim.z_zero)
      s
  in
  let (q0, r) = Zarith_shim.z_fdiv_rem m' m2 in
  ((q0, e'), (new_location m2 r))

(** val cond_incr : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cond_incr b m =
  if b then Zarith_shim.z_add m Zarith_shim.z_one else m

(** val round_sign_DN : bool -> location -> bool **)

let round_sign_DN s = function
| Loc_Exact -> false
| Loc_Inexact _ -> s

(** val round_sign_UP : bool -> location -> bool **)

let round_sign_UP s = function
| Loc_Exact -> false
| Loc_Inexact _ -> negb s

(** val round_N : bool -> location -> bool **)

let round_N p = function
| Loc_Exact -> false
| Loc_Inexact c ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> p)
     (fun _ -> false)
     (fun _ -> true)
     c)

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val sF2B :
    Zarith_shim.z -> Zarith_shim.z -> spec_float -> binary_float **)

let sF2B _ _ = function
| S754_zero s -> B754_zero s
| S754_infinity s -> B754_infinity s
| S754_nan -> B754_nan
| S754_finite (s, m, e) -> B754_finite (s, m, e)

type mode =
| Mode_NE
| Mode_ZR
| Mode_DN
| Mode_UP
| Mode_NA

(** val choice_mode :
    mode -> bool -> Zarith_shim.z -> location -> Zarith_shim.z **)

let choice_mode m sx mx lx =
  match m with
  | Mode_NE ->
    cond_incr
      (round_N
        (negb
          ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
            mx))
        lx)
      mx
  | Mode_ZR -> mx
  | Mode_DN -> cond_incr (round_sign_DN sx lx) mx
  | Mode_UP -> cond_incr (round_sign_UP sx lx) mx
  | Mode_NA -> cond_incr (round_N true lx) mx

(** val overflow_to_inf : mode -> bool -> bool **)

let overflow_to_inf m s =
  match m with
  | Mode_ZR -> false
  | Mode_DN -> s
  | Mode_UP -> negb s
  | _ -> true

(** val binary_overflow :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> spec_float **)

let binary_overflow prec emax m s =
  if overflow_to_inf m s
  then S754_infinity s
  else S754_finite (s,
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_sub
             (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) prec)
             Zarith_shim.z_one)),
         (Zarith_shim.z_sub emax prec))

(** val binary_fit_aux :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> spec_float **)

let binary_fit_aux prec emax mode0 sx mx ex =
  if Zarith_shim.z_leb ex (Zarith_shim.z_sub emax prec)
  then S754_finite (sx, mx, ex)
  else binary_overflow prec emax mode0 sx

(** val binary_round_aux :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> location -> spec_float **)

let binary_round_aux prec emax mode0 sx mx ex lx =
  let (mrs', e') = shr_fexp prec emax mx ex lx in
  let (mrs'', e'') =
    shr_fexp prec emax
      (choice_mode mode0 sx mrs'.shr_m (loc_of_shr_record mrs')) e' Loc_Exact
  in
  (Zarith_shim.z_case
     (fun _ -> S754_zero sx)
     (fun m -> binary_fit_aux prec emax mode0 sx m e'')
     (fun _ -> S754_nan)
     mrs''.shr_m)

(** val shl_align_fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let shl_align_fexp prec emax mx ex =
  shl_align mx ex (fexp prec emax (Zarith_shim.z_add (digits2_pos mx) ex))

(** val binary_round :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> spec_float **)

let binary_round prec emax m sx mx ex =
  let (mz, ez) = shl_align_fexp prec emax mx ex in
  binary_round_aux prec emax m sx mz ez Loc_Exact

(** val binary_normalize :
    Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> binary_float **)

let binary_normalize prec emax mode0 m e szero =
  Zarith_shim.z_case
    (fun _ -> B754_zero szero)
    (fun m0 ->
    sF2B prec emax (binary_round prec emax mode0 false m0 e))
    (fun m0 -> sF2B prec emax (binary_round prec emax mode0 true m0 e))
    m

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

(** val bSN2B' :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0 **)

let bSN2B' = (fun _ _ x -> match x with B754_zero s -> B754_zero0 s | B754_infinity s -> B754_infinity0 s | B754_nan -> B754_nan0 (false, Zarith_shim.z_one) | B754_finite (s, m, e) -> B754_finite0 (s, m, e))

(** val binary_normalize0 :
    Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> binary_float0 **)

let binary_normalize0 prec emax mode0 m e szero =
  bSN2B' prec emax (binary_normalize prec emax mode0 m e szero)

type binary32 = binary_float0

type binary64 = binary_float0

(** val bofZ :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0 **)

let bofZ prec emax n0 =
  binary_normalize0 prec emax Mode_NE n0 Zarith_shim.z_zero false

(** val pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let rec pos_pow x y =
  Zarith_shim.z_pos_case
    (fun y0 -> Zarith_shim.z_mul x (Coq_Pos.square (pos_pow x y0)))
    (fun y0 -> Coq_Pos.square (pos_pow x y0))
    (fun _ -> x)
    y

(** val bparse :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> binary_float0 **)

let bparse prec emax base m e =
  Zarith_shim.z_case
    (fun _ -> bofZ prec emax m)
    (fun p ->
    if Zarith_shim.z_ltb (Zarith_shim.z_mul e (Zarith_shim.z_log2 base)) emax
    then bofZ prec emax (Zarith_shim.z_mul m (pos_pow base p))
    else B754_infinity0 false)
    (fun p ->
    if Zarith_shim.z_ltb
         (Zarith_shim.z_add (Zarith_shim.z_mul e (Zarith_shim.z_log2 base))
           (Coq_Z.log2_up m))
         (emin prec emax)
    then B754_zero0 false
    else bSN2B' prec emax
           (sF2B prec emax
             (let (p0, lz) =
                sFdiv_core_binary prec emax m Zarith_shim.z_zero
                  (pos_pow base p) Zarith_shim.z_zero
              in
              let (mz, ez) = p0 in
              binary_round_aux prec emax Mode_NE (xorb false false) mz ez lz)))
    e

type float = binary64

type float32 = binary32

module Float =
 struct
  (** val from_parsed :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float **)

  let from_parsed base intPart expPart =
    bparse (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) base
      intPart expPart
 end

module Float32 =
 struct
  (** val from_parsed :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float32 **)

  let from_parsed base intPart expPart =
    bparse (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) base
      intPart expPart
 end

(** val q_of_mant_exp : bool -> Zarith_shim.z -> Zarith_shim.z -> q **)

let q_of_mant_exp s m e =
  let n0 = if s then Zarith_shim.z_opp m else m in
  (Zarith_shim.z_case
     (fun _ -> inject_Z n0)
     (fun p ->
     inject_Z
       (Zarith_shim.z_mul n0
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) p)))
     (fun p -> { qnum = n0; qden =
     (Coq_Pos.pow (Zarith_shim.z_2p Zarith_shim.z_one) p) })
     e)

(** val q_of_binary :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> q option **)

let q_of_binary _ _ = function
| B754_zero0 _ -> Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| B754_finite0 (s, m, e) -> Some (q_of_mant_exp s m e)
| _ -> None

(** val q_of_double : float -> q option **)

let q_of_double f =
  q_of_binary (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f

(** val q_of_single : float32 -> q option **)

let q_of_single f =
  q_of_binary (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) f

type lreal = { r_lit : q; r_suffixed : bool; r_lower : q; r_nearest : 
               q; r_upper : q; r_finite : bool }

(** val lit_denote : lreal -> q **)

let lit_denote r =
  if r.r_suffixed then r.r_nearest else r.r_lit

(** val round_literal :
    fkind -> Zarith_shim.z -> Zarith_shim.z -> q option **)

let round_literal fk m e =
  match fk with
  | FFloat ->
    q_of_single
      (Float32.from_parsed (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))) m e)
  | _ ->
    q_of_double
      (Float.from_parsed (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))) m e)

(** val dec_value : Zarith_shim.z -> Zarith_shim.z -> q **)

let dec_value m e =
  Zarith_shim.z_case
    (fun _ -> inject_Z m)
    (fun p ->
    inject_Z
      (Zarith_shim.z_mul m
        (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p Zarith_shim.z_one))) p)))
    (fun p -> { qnum = m; qden =
    (Coq_Pos.pow (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one))) p) })
    e

(** val c_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal **)

let c_literal fk m e =
  match round_literal fk m e with
  | Some v ->
    { r_lit = (dec_value m e); r_suffixed = false; r_lower = v; r_nearest = v;
      r_upper = v; r_finite = true }
  | None ->
    { r_lit = (dec_value m e); r_suffixed = false; r_lower = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_nearest = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_upper = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_finite = false }

(** val acsl_suffixed_literal :
    fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal **)

let acsl_suffixed_literal fk m e =
  match round_literal fk m e with
  | Some v ->
    { r_lit = (dec_value m e); r_suffixed = true; r_lower = v; r_nearest = v;
      r_upper = v; r_finite = true }
  | None ->
    { r_lit = (dec_value m e); r_suffixed = true; r_lower = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_nearest = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_upper = { qnum =
      Zarith_shim.z_zero; qden = Zarith_shim.z_one }; r_finite = false }

type cterm =
| CTInt of Zarith_shim.z
| CTReal of lreal
| CTCastI of ikind * Zarith_shim.z
| CTCastF of fkind * lreal
| CTCoerce of cterm

(** val denote : cterm -> q **)

let rec denote = function
| CTInt v -> inject_Z v
| CTReal r -> lit_denote r
| CTCastI (k, v) -> inject_Z (wrap k v)
| CTCastF (_, r) -> r.r_nearest
| CTCoerce u -> denote u

type ltarget =
| ToInteger
| ToReal

(** val fits_in_int_upstream : ikind -> Zarith_shim.z -> bool **)

let fits_in_int_upstream k v =
  match k with
  | IBool ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
      (Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
  | _ -> in_range k v

(** val is_exact_float_upstream : lreal -> bool **)

let is_exact_float_upstream r =
  (&&) (qeq_bool r.r_upper r.r_lower) r.r_finite

(** val numeric_coerce_upstream : ltarget -> cterm -> cterm **)

let numeric_coerce_upstream lt t =
  match lt with
  | ToInteger ->
    (match t with
     | CTInt _ -> t
     | CTCastI (k, v) ->
       if fits_in_int_upstream k v then CTInt v else CTCoerce t
     | CTCoerce _ -> t
     | _ -> CTCoerce t)
  | ToReal ->
    (match t with
     | CTInt _ -> CTCoerce t
     | CTCastI (_, _) -> CTCoerce t
     | CTCastF (_, r) ->
       if is_exact_float_upstream r then CTReal r else CTCoerce t
     | _ -> t)

(** val fits_in_int : ikind -> Zarith_shim.z -> bool **)

let fits_in_int =
  in_range

(** val is_exact_float : lreal -> bool **)

let is_exact_float r =
  (&&) (is_exact_float_upstream r) (qeq_bool (lit_denote r) r.r_nearest)

(** val numeric_coerce : ltarget -> cterm -> cterm **)

let numeric_coerce lt t =
  match lt with
  | ToInteger ->
    (match t with
     | CTInt _ -> t
     | CTCastI (k, v) -> if fits_in_int k v then CTInt v else CTCoerce t
     | CTCoerce _ -> t
     | _ -> CTCoerce t)
  | ToReal ->
    (match t with
     | CTInt _ -> CTCoerce t
     | CTCastI (_, _) -> CTCoerce t
     | CTCastF (_, r) -> if is_exact_float r then CTReal r else CTCoerce t
     | _ -> t)

(** val fits_in_width :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let fits_in_width is_bool signed bits v =
  if is_bool
  then (||) (Zarith_shim.z_eqb v Zarith_shim.z_zero)
         (Zarith_shim.z_eqb v Zarith_shim.z_one)
  else if Zarith_shim.z_ltb Zarith_shim.z_zero bits
       then if signed
            then (&&)
                   (Zarith_shim.z_leb
                     (Zarith_shim.z_opp
                       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                         (Zarith_shim.z_sub bits Zarith_shim.z_one)))
                     v)
                   (Zarith_shim.z_leb v
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                         (Zarith_shim.z_sub bits Zarith_shim.z_one))
                       Zarith_shim.z_one))
            else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                   (Zarith_shim.z_leb v
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                         bits)
                       Zarith_shim.z_one))
       else false

(** val truncate_int_width :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let truncate_int_width is_bool signed bits v =
  if fits_in_width is_bool signed bits v
  then (v, false)
  else if is_bool
       then (Zarith_shim.z_one, true)
       else if Zarith_shim.z_ltb Zarith_shim.z_zero bits
            then let m =
                   Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits
                 in
                 let r = Zarith_shim.z_fmod v m in
                 let v' =
                   if signed
                   then if Zarith_shim.z_leb r
                             (Zarith_shim.z_sub
                               (Zarith_shim.z_pow (Zarith_shim.z_2p
                                 Zarith_shim.z_one)
                                 (Zarith_shim.z_sub bits Zarith_shim.z_one))
                               Zarith_shim.z_one)
                        then r
                        else Zarith_shim.z_sub r m
                   else r
                 in
                 (v', true)
            else (Zarith_shim.z_zero, true)

(** val fits_in_width_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let fits_in_width_upstream is_bool signed bits v =
  if is_bool
  then (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
         (Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
  else fits_in_width false signed bits v

(** val truncate_int_width_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let truncate_int_width_upstream is_bool signed bits v =
  if fits_in_width_upstream is_bool signed bits v
  then (v, false)
  else if Zarith_shim.z_ltb Zarith_shim.z_zero bits
       then let m =
              Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits
            in
            let r = Zarith_shim.z_fmod v m in
            let v' =
              if is_bool
              then r
              else if signed
                   then if Zarith_shim.z_leb r
                             (Zarith_shim.z_sub
                               (Zarith_shim.z_pow (Zarith_shim.z_2p
                                 Zarith_shim.z_one)
                                 (Zarith_shim.z_sub bits Zarith_shim.z_one))
                               Zarith_shim.z_one)
                        then r
                        else Zarith_shim.z_sub r m
                   else r
            in
            (v', true)
       else (Zarith_shim.z_zero, true)

(** val multichar_reduce_go :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec multichar_reduce_go radix acc = function
| [] -> acc
| c :: tl ->
  multichar_reduce_go radix
    (Zarith_shim.z_add (Zarith_shim.z_mul acc radix) c) tl

(** val type_acsl_wchar :
    bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let type_acsl_wchar signed bits codes =
  let raw =
    if Zarith_shim.z_ltb Zarith_shim.z_zero bits
    then multichar_reduce_go
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
           Zarith_shim.z_zero codes
    else Zarith_shim.z_zero
  in
  fst (truncate_int_width false signed bits raw)

(** val type_acsl_wchar_upstream : Zarith_shim.z list -> Zarith_shim.z **)

let type_acsl_wchar_upstream codes =
  multichar_reduce_go
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))
    Zarith_shim.z_zero codes

(** val check_acsl_narrow_char_codes : Zarith_shim.z list -> bool **)

let check_acsl_narrow_char_codes codes =
  forallb (fun v ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
      (Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))
    codes

(** val check_acsl_narrow_char_codes_upstream : Zarith_shim.z list -> bool **)

let check_acsl_narrow_char_codes_upstream _ =
  true

type allocation =
| AllocAny
| Alloc of int list * int list

type assigns =
| WritesAny
| Writes of int list

type behavior = { b_name : int; b_assumes : int list; b_requires : int list;
                  b_post : (int * int) list; b_assigns : assigns;
                  b_alloc : allocation }

(** val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool **)

let rec list_eqb eqb0 l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match l2 with
     | [] -> false
     | y :: ys -> (&&) (eqb0 x y) (list_eqb eqb0 xs ys))

(** val pair_eqb : (int * int) -> (int * int) -> bool **)

let pair_eqb p q0 =
  (&&) (Nat.eqb (fst p) (fst q0)) (Nat.eqb (snd p) (snd q0))

(** val is_same_assigns : assigns -> assigns -> bool **)

let is_same_assigns a1 a2 =
  match a1 with
  | WritesAny -> (match a2 with
                  | WritesAny -> true
                  | Writes _ -> false)
  | Writes l1 ->
    (match a2 with
     | WritesAny -> false
     | Writes l2 -> list_eqb Nat.eqb l1 l2)

(** val is_same_allocation : allocation -> allocation -> bool **)

let is_same_allocation a1 a2 =
  match a1 with
  | AllocAny -> (match a2 with
                 | AllocAny -> true
                 | Alloc (_, _) -> false)
  | Alloc (f1, a3) ->
    (match a2 with
     | AllocAny -> false
     | Alloc (f2, a4) ->
       (&&) (list_eqb Nat.eqb f1 f2) (list_eqb Nat.eqb a3 a4))

(** val is_same_behavior_upstream : behavior -> behavior -> bool **)

let is_same_behavior_upstream b1 b2 =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Nat.eqb b1.b_name b2.b_name)
          (list_eqb Nat.eqb b1.b_assumes b2.b_assumes))
        (list_eqb Nat.eqb b1.b_requires b2.b_requires))
      (list_eqb pair_eqb b1.b_post b2.b_post))
    (is_same_assigns b1.b_assigns b2.b_assigns)

(** val is_same_behavior : behavior -> behavior -> bool **)

let is_same_behavior b1 b2 =
  (&&) (is_same_behavior_upstream b1 b2)
    (is_same_allocation b1.b_alloc b2.b_alloc)

(** val merge_ip_list : int list -> int list -> int list **)

let merge_ip_list l1 l2 =
  fold_right (fun p acc -> if existsb (Nat.eqb p) acc then acc else p :: acc)
    l2 l1

(** val merge_post_cond :
    (int * int) list -> (int * int) list -> (int * int) list **)

let merge_post_cond l1 l2 =
  fold_right (fun pc acc ->
    if existsb (pair_eqb pc) acc then acc else pc :: acc) l2 l1

(** val merge_assigns : assigns -> assigns -> assigns **)

let merge_assigns a1 a2 =
  match a1 with
  | WritesAny -> a2
  | Writes l1 ->
    (match a2 with
     | WritesAny -> a1
     | Writes l2 -> Writes (merge_ip_list l1 l2))

(** val merge_allocation : allocation -> allocation -> allocation * bool **)

let merge_allocation fa1 fa2 =
  if is_same_allocation fa1 fa2
  then (fa1, false)
  else (match fa1 with
        | AllocAny -> (fa2, false)
        | Alloc (f, a) ->
          (match f with
           | [] ->
             (match a with
              | [] ->
                (match fa2 with
                 | AllocAny -> (fa1, false)
                 | Alloc (f0, a0) ->
                   (match f0 with
                    | [] ->
                      (match a0 with
                       | [] -> ((Alloc (f0, a)), false)
                       | _ :: _ -> ((Alloc (f, a0)), false))
                    | _ :: _ ->
                      (match a0 with
                       | [] -> ((Alloc (f0, a)), false)
                       | _ :: _ -> (fa1, true))))
              | _ :: _ ->
                (match fa2 with
                 | AllocAny -> (fa1, false)
                 | Alloc (f0, allocs) ->
                   (match allocs with
                    | [] -> ((Alloc (f0, a)), false)
                    | _ :: _ -> (fa1, true))))
           | _ :: _ ->
             (match a with
              | [] ->
                (match fa2 with
                 | AllocAny -> (fa1, false)
                 | Alloc (frees, a0) ->
                   (match frees with
                    | [] -> ((Alloc (f, a0)), false)
                    | _ :: _ -> (fa1, true)))
              | _ :: _ ->
                (match fa2 with
                 | AllocAny -> (fa1, false)
                 | Alloc (_, _) -> (fa1, true)))))

(** val merge_behavior_with :
    (behavior -> behavior -> bool) -> behavior -> behavior -> behavior * bool **)

let merge_behavior_with same old fresh =
  if same fresh old
  then (old, false)
  else let (al, lost) = merge_allocation old.b_alloc fresh.b_alloc in
       ({ b_name = old.b_name; b_assumes =
       (merge_ip_list old.b_assumes fresh.b_assumes); b_requires =
       (merge_ip_list old.b_requires fresh.b_requires); b_post =
       (merge_post_cond old.b_post fresh.b_post); b_assigns =
       (merge_assigns old.b_assigns fresh.b_assigns); b_alloc = al }, lost)

(** val merge_behavior_upstream : behavior -> behavior -> behavior * bool **)

let merge_behavior_upstream =
  merge_behavior_with is_same_behavior_upstream

(** val merge_behavior : behavior -> behavior -> behavior * bool **)

let merge_behavior =
  merge_behavior_with is_same_behavior

type arg =
| AX of Zarith_shim.z
| AK of Zarith_shim.z

type hyp =
| HP of arg
| HTrue
| HFalse
| HLe of arg * arg
| HAnd of hyp * hyp
| HOr of hyp * hyp
| HXor of hyp * hyp
| HNot of hyp
| HImp of hyp * hyp
| HIff of hyp * hyp
| HIf of hyp * hyp * hyp

type concl =
| CP of arg
| CImp of hyp * concl
| CIf of hyp * concl * concl

type polarity =
| Pos
| Neg
| Both

(** val invert : polarity -> polarity **)

let invert = function
| Pos -> Neg
| Neg -> Pos
| Both -> Both

(** val var_ok : polarity -> bool **)

let var_ok = function
| Pos -> true
| _ -> false

(** val check_hyp_upstream : polarity -> hyp -> bool **)

let rec check_hyp_upstream p = function
| HP _ -> var_ok p
| HAnd (h1, h2) -> (&&) (check_hyp_upstream p h1) (check_hyp_upstream p h2)
| HOr (h1, h2) -> (&&) (check_hyp_upstream p h1) (check_hyp_upstream p h2)
| HXor (h1, h2) -> (&&) (check_hyp_upstream p h1) (check_hyp_upstream p h2)
| HNot h0 -> check_hyp_upstream (invert p) h0
| HImp (h1, h2) ->
  (&&) (check_hyp_upstream (invert p) h1) (check_hyp_upstream p h2)
| HIff (h1, h2) ->
  (&&) (check_hyp_upstream Both h1) (check_hyp_upstream Both h2)
| HIf (c, h1, h2) ->
  (&&) ((&&) (check_hyp_upstream p c) (check_hyp_upstream p h1))
    (check_hyp_upstream p h2)
| _ -> true

(** val check_main_hyp_upstream : hyp -> bool **)

let rec check_main_hyp_upstream = function
| HP _ -> true
| HImp (h1, h2) ->
  (&&) (check_hyp_upstream Pos h1) (check_main_hyp_upstream h2)
| HIf (c, h1, h2) ->
  (&&) ((&&) (check_main_hyp_upstream c) (check_main_hyp_upstream h1))
    (check_main_hyp_upstream h2)
| _ -> false

(** val check_concl_upstream : concl -> bool **)

let rec check_concl_upstream = function
| CP _ -> true
| CImp (h, c0) -> (&&) (check_hyp_upstream Pos h) (check_concl_upstream c0)
| CIf (cond, c1, c2) ->
  (&&) ((&&) (check_main_hyp_upstream cond) (check_concl_upstream c1))
    (check_concl_upstream c2)

(** val check_def_upstream : concl list -> bool **)

let check_def_upstream cases =
  forallb check_concl_upstream cases

(** val check_hyp : polarity -> hyp -> bool **)

let rec check_hyp p = function
| HP _ -> var_ok p
| HAnd (h1, h2) -> (&&) (check_hyp p h1) (check_hyp p h2)
| HOr (h1, h2) -> (&&) (check_hyp p h1) (check_hyp p h2)
| HXor (h1, h2) -> (&&) (check_hyp Both h1) (check_hyp Both h2)
| HNot h0 -> check_hyp (invert p) h0
| HImp (h1, h2) -> (&&) (check_hyp (invert p) h1) (check_hyp p h2)
| HIff (h1, h2) -> (&&) (check_hyp Both h1) (check_hyp Both h2)
| HIf (c, h1, h2) ->
  (&&) ((&&) (check_hyp Both c) (check_hyp p h1)) (check_hyp p h2)
| _ -> true

(** val check_concl : concl -> bool **)

let rec check_concl = function
| CP _ -> true
| CImp (h, c0) -> (&&) (check_hyp Pos h) (check_concl c0)
| CIf (cond, c1, c2) ->
  (&&) ((&&) (check_hyp Both cond) (check_concl c1)) (check_concl c2)

(** val check_def : concl list -> bool **)

let check_def cases =
  forallb check_concl cases

(** val c_bits : ctype -> Zarith_shim.z option **)

let c_bits = function
| CInt k -> Some (ik_bits k)
| CBitField (_, w) -> Some w
| CEnum k -> Some (ik_bits k)
| _ -> None

(** val c_signed : ctype -> bool **)

let c_signed t =
  match ckind t with
  | Some k -> ik_signed k
  | None -> false

(** val implicit_int_upstream : ctype -> ctype -> bool **)

let implicit_int_upstream t1 t2 =
  if ctype_eqb t1 t2
  then true
  else (match c_bits t1 with
        | Some s1 ->
          (match c_bits t2 with
           | Some s2 ->
             (&&) ((&&) (is_c_integral t1) (is_c_integral t2))
               ((||) (Zarith_shim.z_ltb s1 s2)
                 ((&&) (Zarith_shim.z_eqb s1 s2)
                   (eqb (c_signed t1) (c_signed t2))))
           | None -> false)
        | None -> false)

(** val implicit_int : ctype -> ctype -> bool **)

let implicit_int t1 t2 =
  match c_min t1 with
  | Some lo1 ->
    (match c_max t1 with
     | Some hi1 ->
       (match c_min t2 with
        | Some lo2 ->
          (match c_max t2 with
           | Some hi2 ->
             (&&) (Zarith_shim.z_leb lo2 lo1) (Zarith_shim.z_leb hi1 hi2)
           | None -> false)
        | None -> false)
     | None -> false)
  | None -> false

(** val arith_promotion : ltype -> ltype option **)

let rec arith_promotion = function
| LInteger -> Some LInteger
| LReal -> Some LReal
| LC c ->
  if is_c_integral c
  then Some LInteger
  else if is_c_float c then Some LReal else None
| LSet u ->
  (match arith_promotion u with
   | Some v -> Some (LSet v)
   | None -> None)
| _ -> None

(** val arith_join : ltype -> ltype -> ltype option **)

let arith_join a b =
  match a with
  | LInteger ->
    (match b with
     | LInteger -> Some LInteger
     | LReal -> Some LReal
     | _ -> None)
  | LReal ->
    (match b with
     | LInteger -> Some LReal
     | LReal -> Some LReal
     | _ -> None)
  | _ -> None

(** val arith_binop_type : ltype -> ltype -> ltype option **)

let arith_binop_type t1 t2 =
  match arith_promotion t1 with
  | Some a ->
    (match arith_promotion t2 with
     | Some b -> arith_join a b
     | None -> None)
  | None -> None

type cast_elab =
| ENoop
| ENeZero
| ETruncate
| EWrap of ikind
| EError

(** val elab_cast : bool -> ltype -> ltype -> cast_elab **)

let elab_cast explicit src dst =
  match src with
  | LBoolean ->
    (match dst with
     | LInteger -> if explicit then ENoop else EError
     | LReal -> if is_arith_ltype src then ENoop else EError
     | LBoolean -> ENoop
     | LC t ->
       (match t with
        | CInt k ->
          if is_integral_ltype src
          then if explicit then EWrap k else EError
          else EError
        | _ -> EError)
     | _ -> EError)
  | LC _ ->
    (match dst with
     | LInteger ->
       if is_integral_ltype src
       then ENoop
       else if is_real_ltype src
            then if explicit then ETruncate else EError
            else EError
     | LReal -> if is_arith_ltype src then ENoop else EError
     | LBoolean -> if is_integral_ltype src then ENeZero else EError
     | LC t0 ->
       (match t0 with
        | CInt k ->
          if is_integral_ltype src
          then if explicit then EWrap k else EError
          else EError
        | _ -> EError)
     | _ -> EError)
  | LSet _ ->
    (match dst with
     | LInteger ->
       if is_integral_ltype src
       then ENoop
       else if is_real_ltype src
            then if explicit then ETruncate else EError
            else EError
     | LReal -> if is_arith_ltype src then ENoop else EError
     | LBoolean -> if is_integral_ltype src then ENeZero else EError
     | LC t0 ->
       (match t0 with
        | CInt k ->
          if is_integral_ltype src
          then if explicit then EWrap k else EError
          else EError
        | _ -> EError)
     | _ -> EError)
  | _ ->
    (match dst with
     | LInteger ->
       if is_integral_ltype src
       then ENoop
       else if is_real_ltype src
            then if explicit then ETruncate else EError
            else EError
     | LReal -> if is_arith_ltype src then ENoop else EError
     | LBoolean -> if is_integral_ltype src then ENeZero else EError
     | LC t ->
       (match t with
        | CInt k ->
          if is_integral_ltype src
          then if explicit then EWrap k else EError
          else EError
        | _ -> EError)
     | _ -> EError)

type lval =
| VInt of Zarith_shim.z
| VBool of bool

(** val run_cast : cast_elab -> lval -> lval option **)

let run_cast c v =
  match c with
  | ENoop -> Some v
  | ENeZero ->
    (match v with
     | VInt z0 ->
       Some (VBool (negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)))
     | VBool _ -> None)
  | EWrap k ->
    (match v with
     | VInt z0 -> Some (VInt (wrap k z0))
     | VBool b ->
       Some (VInt (if b then Zarith_shim.z_one else Zarith_shim.z_zero)))
  | _ -> None

(** val is_ptr_or_array : ctype -> bool **)

let is_ptr_or_array = function
| CPtr _ -> true
| CArray (_, _) -> true
| _ -> false

(** val pointee : ctype -> ctype option **)

let pointee = function
| CPtr u -> Some u
| CArray (u, _) -> Some u
| _ -> None

(** val type_ptr_sub_upstream : ctype -> ctype -> ltype option **)

let type_ptr_sub_upstream t1 t2 =
  if (&&) (is_ptr_or_array t1) (is_ptr_or_array t2)
  then Some LInteger
  else None

(** val type_ptr_sub : ctype -> ctype -> ltype option **)

let type_ptr_sub t1 t2 =
  match pointee t1 with
  | Some u1 ->
    (match pointee t2 with
     | Some u2 -> if ctype_eqb u1 u2 then Some LInteger else None
     | None -> None)
  | None -> None

type binding =
| BLogic of int
| BC of int

type scope = { locals : (int * int) list; cvars : (int * int) list }

(** val assoc : int -> (int * int) list -> int option **)

let rec assoc n0 = function
| [] -> None
| p :: r -> let (m, i) = p in if Nat.eqb m n0 then Some i else assoc n0 r

(** val lookup0 : scope -> int -> binding option **)

let lookup0 s n0 =
  match assoc n0 s.locals with
  | Some i -> Some (BLogic i)
  | None -> (match assoc n0 s.cvars with
             | Some i -> Some (BC i)
             | None -> None)

(** val tsubst : int -> term -> term -> term **)

let rec tsubst v u = function
| TK z0 -> TK z0
| TV n0 -> if Nat.eqb n0 v then u else TV n0
| TNeg a -> TNeg (tsubst v u a)
| TBin (op, a, b) -> TBin (op, (tsubst v u a), (tsubst v u b))

(** val psubst : int -> term -> pred -> pred **)

let rec psubst v u p = match p with
| PT -> PT
| PF -> PF
| PRel (r, a, b) -> PRel (r, (tsubst v u a), (tsubst v u b))
| PAnd (p0, q0) -> PAnd ((psubst v u p0), (psubst v u q0))
| POr (p0, q0) -> POr ((psubst v u p0), (psubst v u q0))
| PXor (p0, q0) -> PXor ((psubst v u p0), (psubst v u q0))
| PNot p0 -> PNot (psubst v u p0)
| PImp (p0, q0) -> PImp ((psubst v u p0), (psubst v u q0))
| PIff (p0, q0) -> PIff ((psubst v u p0), (psubst v u q0))
| PIf (c, p0, q0) -> PIf ((psubst v u c), (psubst v u p0), (psubst v u q0))
| _ -> p

type label =
| LHere
| LOld
| LPre
| LPost
| LLoopEntry
| LLoopCurrent
| LInit

type clause_kind =
| KRequires
| KAssumes
| KEnsures
| KAssigns
| KExits
| KAssert
| KLoopInvariant
| KLemma

(** val label_ok : clause_kind -> label -> bool **)

let label_ok k l =
  match k with
  | KRequires ->
    (match l with
     | LHere -> true
     | LPre -> true
     | LInit -> true
     | _ -> false)
  | KAssumes ->
    (match l with
     | LHere -> true
     | LPre -> true
     | LInit -> true
     | _ -> false)
  | KAssert -> (match l with
                | LOld -> false
                | LPost -> false
                | _ -> true)
  | KLoopInvariant -> (match l with
                       | LOld -> false
                       | LPost -> false
                       | _ -> true)
  | KLemma -> (match l with
               | LInit -> true
               | _ -> false)
  | _ -> (match l with
          | LLoopEntry -> false
          | LLoopCurrent -> false
          | _ -> true)

(** val default_label : clause_kind -> label **)

let default_label = function
| KEnsures -> LPost
| KAssigns -> LPost
| KExits -> LPost
| _ -> LHere

(** val api_ik_min : ikind -> Zarith_shim.z **)

let api_ik_min =
  ik_min

(** val api_ik_max : ikind -> Zarith_shim.z **)

let api_ik_max =
  ik_max

(** val api_wrap : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let api_wrap =
  wrap

(** val api_in_range : ikind -> Zarith_shim.z -> bool **)

let api_in_range =
  in_range

(** val api_unify : ltype -> ltype -> subst option **)

let api_unify =
  unify

(** val api_is_instance : ltype -> ltype -> bool **)

let api_is_instance =
  is_instance

(** val api_apply_subst : subst -> ltype -> ltype **)

let api_apply_subst =
  apply

(** val api_env_of_list : Zarith_shim.z list -> env **)

let api_env_of_list l n0 =
  nth n0 l Zarith_shim.z_zero

(** val api_teval : env -> term -> Zarith_shim.z **)

let api_teval =
  teval

(** val api_peval : env -> pred -> bool option **)

let api_peval =
  peval

(** val api_pand : pred -> pred -> pred **)

let api_pand =
  pand

(** val api_por : pred -> pred -> pred **)

let api_por =
  por

(** val api_pnot : pred -> pred **)

let api_pnot =
  pnot

(** val api_pxor : pred -> pred -> pred **)

let api_pxor =
  pxor

(** val api_pxor_upstream : pred -> pred -> pred **)

let api_pxor_upstream =
  pxor_upstream

(** val api_pimplies : pred -> pred -> pred **)

let api_pimplies =
  pimplies

(** val api_pif : pred -> pred -> pred -> pred **)

let api_pif =
  pif

(** val api_piff : pred -> pred -> pred **)

let api_piff =
  piff

(** val api_pforall : int list -> pred -> pred **)

let api_pforall =
  pforall

(** val api_pexists : int list -> pred -> pred **)

let api_pexists =
  pexists

(** val api_fold : fterm -> Zarith_shim.z option **)

let api_fold =
  fold

(** val api_fold_upstream : fterm -> fres **)

let api_fold_upstream =
  fold_upstream

(** val api_fsem : (int -> Zarith_shim.z) -> fterm -> Zarith_shim.z **)

let api_fsem =
  fsem

(** val api_c_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal **)

let api_c_literal =
  c_literal

(** val api_suffixed_literal :
    fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal **)

let api_suffixed_literal =
  acsl_suffixed_literal

(** val api_denote : cterm -> q **)

let api_denote =
  denote

(** val api_numeric_coerce : ltarget -> cterm -> cterm **)

let api_numeric_coerce =
  numeric_coerce

(** val api_numeric_coerce_upstream : ltarget -> cterm -> cterm **)

let api_numeric_coerce_upstream =
  numeric_coerce_upstream

(** val api_qeq : q -> q -> bool **)

let api_qeq =
  qeq_bool

(** val api_is_exact_float : lreal -> bool **)

let api_is_exact_float =
  is_exact_float

(** val api_is_exact_float_upstream : lreal -> bool **)

let api_is_exact_float_upstream =
  is_exact_float_upstream

(** val api_fits_in_int_width :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_fits_in_int_width =
  fits_in_width

(** val api_fits_in_int_width_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_fits_in_int_width_upstream =
  fits_in_width_upstream

(** val api_truncate_int_width :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let api_truncate_int_width =
  truncate_int_width

(** val api_truncate_int_width_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let api_truncate_int_width_upstream =
  truncate_int_width_upstream

(** val api_type_acsl_wchar :
    bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_type_acsl_wchar =
  type_acsl_wchar

(** val api_type_acsl_wchar_upstream : Zarith_shim.z list -> Zarith_shim.z **)

let api_type_acsl_wchar_upstream =
  type_acsl_wchar_upstream

(** val api_check_acsl_narrow_char_codes : Zarith_shim.z list -> bool **)

let api_check_acsl_narrow_char_codes =
  check_acsl_narrow_char_codes

(** val api_check_acsl_narrow_char_codes_upstream :
    Zarith_shim.z list -> bool **)

let api_check_acsl_narrow_char_codes_upstream =
  check_acsl_narrow_char_codes_upstream

(** val api_is_same_behavior : behavior -> behavior -> bool **)

let api_is_same_behavior =
  is_same_behavior

(** val api_is_same_behavior_upstream : behavior -> behavior -> bool **)

let api_is_same_behavior_upstream =
  is_same_behavior_upstream

(** val api_merge_behavior : behavior -> behavior -> behavior * bool **)

let api_merge_behavior =
  merge_behavior

(** val api_merge_behavior_upstream :
    behavior -> behavior -> behavior * bool **)

let api_merge_behavior_upstream =
  merge_behavior_upstream

(** val api_merge_allocation :
    allocation -> allocation -> allocation * bool **)

let api_merge_allocation =
  merge_allocation

(** val api_check_def : concl list -> bool **)

let api_check_def =
  check_def

(** val api_check_def_upstream : concl list -> bool **)

let api_check_def_upstream =
  check_def_upstream

(** val api_implicit_int : ctype -> ctype -> bool **)

let api_implicit_int =
  implicit_int

(** val api_implicit_int_upstream : ctype -> ctype -> bool **)

let api_implicit_int_upstream =
  implicit_int_upstream

(** val api_arith_binop_type : ltype -> ltype -> ltype option **)

let api_arith_binop_type =
  arith_binop_type

(** val api_elab_cast : bool -> ltype -> ltype -> cast_elab **)

let api_elab_cast =
  elab_cast

(** val api_run_cast : cast_elab -> lval -> lval option **)

let api_run_cast =
  run_cast

(** val api_type_ptr_sub : ctype -> ctype -> ltype option **)

let api_type_ptr_sub =
  type_ptr_sub

(** val api_type_ptr_sub_upstream : ctype -> ctype -> ltype option **)

let api_type_ptr_sub_upstream =
  type_ptr_sub_upstream

(** val api_lookup : scope -> int -> binding option **)

let api_lookup =
  lookup0

(** val api_psubst : int -> term -> pred -> pred **)

let api_psubst =
  psubst

(** val api_label_ok : clause_kind -> label -> bool **)

let api_label_ok =
  label_ok

(** val api_default_label : clause_kind -> label **)

let api_default_label =
  default_label
