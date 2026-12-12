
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



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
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

(** val seq : int -> int -> int list **)

let rec seq start len =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Stdlib.succ start) len0))
    len

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n0

(** val nth : int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n0 l default =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> default
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default
              | _ :: l' -> nth m l' default)
    n0

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n1 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n1)
    n0

(** val concat : 'a1 list list -> 'a1 list **)

let rec concat = function
| [] -> []
| x :: l0 -> app x (concat l0)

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

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

type ident = Zarith_shim.z

type ikind =
| KBool
| KChar
| KUChar
| KShort
| KUShort
| KInt
| KUInt
| KLong
| KULong
| KBits of bool * Zarith_shim.z

(** val ik_signed : ikind -> bool **)

let ik_signed = function
| KChar -> true
| KShort -> true
| KInt -> true
| KLong -> true
| KBits (sg, _) -> sg
| _ -> false

(** val ik_bits : ikind -> Zarith_shim.z **)

let ik_bits = function
| KBool -> Zarith_shim.z_one
| KChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KUChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| KUShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| KInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| KUInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| KBits (_, w) ->
  Zarith_shim.z_max Zarith_shim.z_one
    (Zarith_shim.z_min (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))) w)
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val wrap_u : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let wrap_u n0 z0 =
  Zarith_shim.z_fmod z0
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0)

(** val wrap_s : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let wrap_s n0 z0 =
  let m =
    Zarith_shim.z_fmod z0
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0)
  in
  if Zarith_shim.z_leb
       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
         (Zarith_shim.z_sub n0 Zarith_shim.z_one))
       m
  then Zarith_shim.z_sub m
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0)
  else m

(** val conv : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let conv k z0 =
  match k with
  | KBool ->
    if Zarith_shim.z_eqb z0 Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else Zarith_shim.z_one
  | _ -> if ik_signed k then wrap_s (ik_bits k) z0 else wrap_u (ik_bits k) z0

(** val min_of : ikind -> Zarith_shim.z **)

let min_of k = match k with
| KBool -> Zarith_shim.z_zero
| _ ->
  if ik_signed k
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (ik_bits k) Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val max_of : ikind -> Zarith_shim.z **)

let max_of k = match k with
| KBool -> Zarith_shim.z_one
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
  (&&) (Zarith_shim.z_leb (min_of k) z0) (Zarith_shim.z_leb z0 (max_of k))

(** val promote : ikind -> ikind **)

let promote k = match k with
| KInt -> k
| KUInt -> k
| KLong -> k
| KULong -> k
| KBits (sg, w) ->
  let bw = ik_bits (KBits (sg, w)) in
  if Zarith_shim.z_ltb bw (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then KInt
  else if Zarith_shim.z_eqb bw (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))
       then if sg then KInt else KUInt
       else if sg then KLong else KULong
| _ -> KInt

(** val uac : ikind -> ikind -> ikind **)

let uac k1 k2 =
  match promote k1 with
  | KUInt ->
    (match promote k2 with
     | KLong -> KLong
     | KULong -> KULong
     | _ -> KUInt)
  | KLong -> (match promote k2 with
              | KULong -> KULong
              | _ -> KLong)
  | KULong -> KULong
  | _ ->
    (match promote k2 with
     | KUInt -> KUInt
     | KLong -> KLong
     | KULong -> KULong
     | _ -> KInt)

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OAnd
| OOr
| OXor
| OLt
| OLe
| OGt
| OGe
| OEq
| ONe

(** val is_cmp : binop -> bool **)

let is_cmp = function
| OLt -> true
| OLe -> true
| OGt -> true
| OGe -> true
| OEq -> true
| ONe -> true
| _ -> false

(** val res_kind : binop -> ikind -> ikind -> ikind **)

let res_kind o k1 k2 =
  if is_cmp o
  then KInt
  else (match o with
        | OShl -> promote k1
        | OShr -> promote k1
        | _ -> uac k1 k2)

(** val op_kind : binop -> ikind -> ikind -> ikind **)

let op_kind o k1 k2 =
  match o with
  | OShl -> promote k1
  | OShr -> promote k1
  | _ -> uac k1 k2

(** val b2z : bool -> Zarith_shim.z **)

let b2z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val arith :
    binop -> ikind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let arith o k a b =
  let chk = fun r ->
    if ik_signed k
    then if in_range k r then Some r else None
    else Some (conv k r)
  in
  (match o with
   | OAdd -> chk (Zarith_shim.z_add a b)
   | OSub -> chk (Zarith_shim.z_sub a b)
   | OMul -> chk (Zarith_shim.z_mul a b)
   | ODiv ->
     if Zarith_shim.z_eqb b Zarith_shim.z_zero
     then None
     else chk (Zarith_shim.z_quot a b)
   | OMod ->
     if Zarith_shim.z_eqb b Zarith_shim.z_zero
     then None
     else if (&&) (ik_signed k) (negb (in_range k (Zarith_shim.z_quot a b)))
          then None
          else Some (Zarith_shim.z_rem a b)
   | OShl ->
     if (||) (Zarith_shim.z_ltb b Zarith_shim.z_zero)
          (Zarith_shim.z_leb (ik_bits k) b)
     then None
     else if ik_signed k
          then if Zarith_shim.z_ltb a Zarith_shim.z_zero
               then None
               else chk (Zarith_shim.z_shiftl a b)
          else Some (conv k (Zarith_shim.z_shiftl a b))
   | OShr ->
     if (||) (Zarith_shim.z_ltb b Zarith_shim.z_zero)
          (Zarith_shim.z_leb (ik_bits k) b)
     then None
     else Some (Zarith_shim.z_shiftr a b)
   | OAnd -> Some (conv k (Zarith_shim.z_land a b))
   | OOr -> Some (conv k (Zarith_shim.z_lor a b))
   | OXor -> Some (conv k (Zarith_shim.z_lxor a b))
   | OLt -> Some (b2z (Zarith_shim.z_ltb a b))
   | OLe -> Some (b2z (Zarith_shim.z_leb a b))
   | OGt -> Some (b2z (Zarith_shim.z_ltb b a))
   | OGe -> Some (b2z (Zarith_shim.z_leb b a))
   | OEq -> Some (b2z (Zarith_shim.z_eqb a b))
   | ONe -> Some (b2z (negb (Zarith_shim.z_eqb a b))))

(** val binop_eval :
    binop -> ikind -> Zarith_shim.z -> ikind -> Zarith_shim.z ->
    (Zarith_shim.z * ikind) option **)

let binop_eval o k1 a k2 b =
  let k = op_kind o k1 k2 in
  let b' =
    match o with
    | OShl -> conv (promote k2) b
    | OShr -> conv (promote k2) b
    | _ -> conv k b
  in
  (match arith o k (conv k a) b' with
   | Some r -> Some (r, (res_kind o k1 k2))
   | None -> None)

type label = Zarith_shim.z

type pexpr =
| PConst of Zarith_shim.z * ikind
| PLv of ident * pexpr
| PBin of binop * pexpr * pexpr
| PNot of pexpr
| PCast of ikind * pexpr

(** val pVar : ident -> pexpr **)

let pVar x =
  PLv (x, (PConst (Zarith_shim.z_zero, KInt)))

type state = { st_mem : (ident -> Zarith_shim.z -> Zarith_shim.z);
               st_trace : (ident * Zarith_shim.z list) list }

(** val peval :
    (ident -> ikind) -> (ident -> Zarith_shim.z -> Zarith_shim.z) -> pexpr ->
    (Zarith_shim.z * ikind) option **)

let rec peval tenv m = function
| PConst (z0, k) -> Some ((conv k z0), k)
| PLv (x, off) ->
  (match peval tenv m off with
   | Some p -> let (o, _) = p in Some ((m x o), (tenv x))
   | None -> None)
| PBin (o, a, b) ->
  (match peval tenv m a with
   | Some p ->
     let (va, ka) = p in
     (match peval tenv m b with
      | Some p0 -> let (vb, kb) = p0 in binop_eval o ka va kb vb
      | None -> None)
   | None -> None)
| PNot a ->
  (match peval tenv m a with
   | Some p ->
     let (va, _) = p in
     Some ((b2z (Zarith_shim.z_eqb va Zarith_shim.z_zero)), KInt)
   | None -> None)
| PCast (k, a) ->
  (match peval tenv m a with
   | Some p -> let (va, _) = p in Some ((conv k va), k)
   | None -> None)

(** val upd :
    (ident -> Zarith_shim.z -> Zarith_shim.z) -> ident -> Zarith_shim.z ->
    Zarith_shim.z -> ident -> Zarith_shim.z -> Zarith_shim.z **)

let upd m x o v y p =
  if (&&) (Zarith_shim.z_eqb y x) (Zarith_shim.z_eqb p o) then v else m y p

type stmt =
| SSkip
| SSet of ident * pexpr * pexpr
| SCall of ident option * ident * pexpr list
| SIf of pexpr * stmt * stmt
| SLoop of (label list * stmt) list
| SBlock of (label list * stmt) list
| SBreak
| SContinue
| SGoto of label
| SReturn of pexpr option

type item = label list * stmt

type outcome =
| ONormal
| OBreak
| OContinue
| OGoto of label
| OReturn of Zarith_shim.z option

(** val peval_list :
    (ident -> ikind) -> (ident -> Zarith_shim.z -> Zarith_shim.z) -> pexpr
    list -> Zarith_shim.z list option **)

let rec peval_list tenv m = function
| [] -> Some []
| e :: r ->
  (match peval tenv m e with
   | Some p ->
     let (v, _) = p in
     (match peval_list tenv m r with
      | Some vs -> Some (v :: vs)
      | None -> None)
   | None -> None)

(** val find_label : label -> item list -> item list option **)

let rec find_label l items = match items with
| [] -> None
| i :: r ->
  let (ls, _) = i in
  if existsb (Zarith_shim.z_eqb l) ls then Some items else find_label l r

(** val exec :
    (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z)
    -> int -> stmt -> state -> (outcome * state) option **)

let exec tenv oracle =
  let rec exec0 fuel s st =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> None)
      (fun n0 ->
      match s with
      | SSkip -> Some (ONormal, st)
      | SSet (x, off, e) ->
        (match peval tenv st.st_mem off with
         | Some p ->
           let (o, _) = p in
           (match peval tenv st.st_mem e with
            | Some p0 ->
              let (v, _) = p0 in
              Some (ONormal, { st_mem = (upd st.st_mem x o (conv (tenv x) v));
              st_trace = st.st_trace })
            | None -> None)
         | None -> None)
      | SCall (dst, f, args) ->
        (match peval_list tenv st.st_mem args with
         | Some vs ->
           let r = oracle f (length st.st_trace) vs in
           let tr = app st.st_trace ((f, vs) :: []) in
           (match dst with
            | Some x ->
              Some (ONormal, { st_mem =
                (upd st.st_mem x Zarith_shim.z_zero r); st_trace = tr })
            | None -> Some (ONormal, { st_mem = st.st_mem; st_trace = tr }))
         | None -> None)
      | SIf (c, s1, s2) ->
        (match peval tenv st.st_mem c with
         | Some p ->
           let (v, _) = p in
           exec0 n0
             (if Zarith_shim.z_eqb v Zarith_shim.z_zero then s2 else s1) st
         | None -> None)
      | SLoop body ->
        (match exec_items n0 body body st with
         | Some p ->
           let (o, st') = p in
           (match o with
            | ONormal -> exec0 n0 (SLoop body) st'
            | OBreak -> Some (ONormal, st')
            | OContinue -> exec0 n0 (SLoop body) st'
            | x -> Some (x, st'))
         | None -> None)
      | SBlock items -> exec_items n0 items items st
      | SBreak -> Some (OBreak, st)
      | SContinue -> Some (OContinue, st)
      | SGoto l -> Some ((OGoto l), st)
      | SReturn e0 ->
        (match e0 with
         | Some e ->
           (match peval tenv st.st_mem e with
            | Some p -> let (v, _) = p in Some ((OReturn (Some v)), st)
            | None -> None)
         | None -> Some ((OReturn None), st)))
      fuel
  and exec_items fuel all rest st =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> None)
      (fun n0 ->
      match rest with
      | [] -> Some (ONormal, st)
      | i :: r ->
        let (_, s) = i in
        (match exec0 n0 s st with
         | Some p ->
           let (o, st') = p in
           (match o with
            | ONormal -> exec_items n0 all r st'
            | OGoto l ->
              (match find_label l all with
               | Some r' -> exec_items n0 all r' st'
               | None -> Some ((OGoto l), st'))
            | x -> Some (x, st'))
         | None -> None))
      fuel
  in exec0

type cop =
| CCv of ikind
| CNe0

(** val app_op : cop -> pexpr -> pexpr **)

let app_op o e =
  match o with
  | CCv k -> PCast (k, e)
  | CNe0 -> PNot (PNot e)

(** val app_ops : cop list -> pexpr -> pexpr **)

let rec app_ops os e =
  match os with
  | [] -> e
  | o :: r -> app_ops r (app_op o e)

(** val ptype : (ident -> ikind) -> pexpr -> ikind **)

let rec ptype tenv = function
| PConst (_, k) -> k
| PLv (x, _) -> tenv x
| PBin (o, a, b) -> res_kind o (ptype tenv a) (ptype tenv b)
| PNot _ -> KInt
| PCast (k, _) -> k

(** val ik_size : ikind -> Zarith_shim.z **)

let ik_size k = match k with
| KBool ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| _ -> ik_bits k

(** val is_bool : ikind -> bool **)

let is_bool = function
| KBool -> true
| _ -> false

(** val collapse_up : ikind -> ikind -> bool **)

let collapse_up lv f =
  (&&) (eqb (ik_signed lv) (ik_signed f))
    (Zarith_shim.z_eqb (ik_size lv) (ik_size f))

(** val collapse_ok : ikind -> ikind -> bool **)

let collapse_ok lv f =
  (&&) (collapse_up lv f) (eqb (is_bool lv) (is_bool f))

type rhs =
| RPure of pexpr
| RCond of pexpr * rhs * rhs
| RCall of ident * pexpr list * ikind
| RAnd of pexpr * rhs
| ROr of pexpr * rhs

(** val rkind : (ident -> ikind) -> rhs -> ikind **)

let rec rkind tenv = function
| RPure e -> ptype tenv e
| RCond (_, r2, r3) -> uac (rkind tenv r2) (rkind tenv r3)
| RCall (_, _, rk) -> rk
| _ -> KInt

(** val reval :
    (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z)
    -> rhs -> state -> (Zarith_shim.z * state) option **)

let rec reval tenv oracle r st =
  match r with
  | RPure e ->
    (match peval tenv st.st_mem e with
     | Some p -> let (v, _) = p in Some (v, st)
     | None -> None)
  | RCond (c, r2, r3) ->
    (match peval tenv st.st_mem c with
     | Some p ->
       let (vc, _) = p in
       (match reval tenv oracle
                (if Zarith_shim.z_eqb vc Zarith_shim.z_zero then r3 else r2)
                st with
        | Some p0 ->
          let (v, st') = p0 in
          Some ((conv (uac (rkind tenv r2) (rkind tenv r3)) v), st')
        | None -> None)
     | None -> None)
  | RCall (f, args, _) ->
    (match peval_list tenv st.st_mem args with
     | Some vs ->
       Some ((oracle f (length st.st_trace) vs), { st_mem = st.st_mem;
         st_trace = (app st.st_trace ((f, vs) :: [])) })
     | None -> None)
  | RAnd (a, r1) ->
    (match peval tenv st.st_mem a with
     | Some p ->
       let (va, _) = p in
       if Zarith_shim.z_eqb va Zarith_shim.z_zero
       then Some (Zarith_shim.z_zero, st)
       else (match reval tenv oracle r1 st with
             | Some p0 ->
               let (v, st') = p0 in
               Some ((b2z (negb (Zarith_shim.z_eqb v Zarith_shim.z_zero))),
               st')
             | None -> None)
     | None -> None)
  | ROr (a, r1) ->
    (match peval tenv st.st_mem a with
     | Some p ->
       let (va, _) = p in
       if Zarith_shim.z_eqb va Zarith_shim.z_zero
       then (match reval tenv oracle r1 st with
             | Some p0 ->
               let (v, st') = p0 in
               Some ((b2z (negb (Zarith_shim.z_eqb v Zarith_shim.z_zero))),
               st')
             | None -> None)
       else Some (Zarith_shim.z_one, st)
     | None -> None)

(** val asg_src :
    (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z)
    -> ident -> rhs -> state -> state option **)

let asg_src tenv oracle x r st =
  match reval tenv oracle r st with
  | Some p ->
    let (v, st') = p in
    Some { st_mem = (upd st'.st_mem x Zarith_shim.z_zero (conv (tenv x) v));
    st_trace = st'.st_trace }
  | None -> None

(** val zero_off : pexpr **)

let zero_off =
  PConst (Zarith_shim.z_zero, KInt)

(** val low :
    (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt **)

let rec low tenv tmp x os = function
| RPure e -> SSet (x, zero_off, (app_ops os e))
| RCond (c, r2, r3) ->
  let k = uac (rkind tenv r2) (rkind tenv r3) in
  SIf (c, (low tenv tmp x ((CCv k) :: os) r2),
  (low tenv tmp x ((CCv k) :: os) r3))
| RCall (f, args, rk) ->
  (match os with
   | [] ->
     if collapse_ok (tenv x) rk
     then SCall ((Some x), f, args)
     else SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
            zero_off, (pVar (tmp rk))))) :: []))
   | _ :: _ ->
     SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
       zero_off, (app_ops os (pVar (tmp rk)))))) :: [])))
| RAnd (a, r1) ->
  SIf (a, (low tenv tmp x (CNe0 :: os) r1), (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_zero, KInt))))))
| ROr (a, r1) ->
  SIf (a, (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_one, KInt))))),
    (low tenv tmp x (CNe0 :: os) r1))

(** val low_up :
    (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt **)

let rec low_up tenv tmp x os = function
| RPure e -> SSet (x, zero_off, (app_ops os e))
| RCond (c, r2, r3) ->
  (match os with
   | [] -> SIf (c, (low_up tenv tmp x [] r2), (low_up tenv tmp x [] r3))
   | _ :: _ ->
     let k = uac (rkind tenv r2) (rkind tenv r3) in
     SIf (c, (low_up tenv tmp x ((CCv k) :: os) r2),
     (low_up tenv tmp x ((CCv k) :: os) r3)))
| RCall (f, args, rk) ->
  (match os with
   | [] ->
     if collapse_up (tenv x) rk
     then SCall ((Some x), f, args)
     else SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
            zero_off, (pVar (tmp rk))))) :: []))
   | _ :: _ ->
     SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
       zero_off, (app_ops os (pVar (tmp rk)))))) :: [])))
| RAnd (a, r1) ->
  SIf (a, (low_up tenv tmp x (CNe0 :: os) r1), (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_zero, KInt))))))
| ROr (a, r1) ->
  SIf (a, (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_one, KInt))))),
    (low_up tenv tmp x (CNe0 :: os) r1))

(** val asgop_src :
    (ident -> ikind) -> binop -> ident -> pexpr -> state -> state option **)

let asgop_src tenv o x e st =
  match peval tenv st.st_mem e with
  | Some p ->
    let (v, k) = p in
    (match binop_eval o (tenv x) (st.st_mem x Zarith_shim.z_zero) k v with
     | Some p0 ->
       let (r, _) = p0 in
       Some { st_mem = (upd st.st_mem x Zarith_shim.z_zero (conv (tenv x) r));
       st_trace = st.st_trace }
     | None -> None)
  | None -> None

(** val low_asgop : binop -> ident -> pexpr -> stmt **)

let low_asgop o x e =
  SSet (x, zero_off, (PBin (o, (pVar x), e)))

(** val postinc_src :
    (ident -> ikind) -> ident -> ident -> Zarith_shim.z -> state -> state
    option **)

let postinc_src tenv y x d st =
  let old = st.st_mem x Zarith_shim.z_zero in
  (match binop_eval OAdd (tenv x) old KInt d with
   | Some p ->
     let (r, _) = p in
     let m1 = upd st.st_mem x Zarith_shim.z_zero (conv (tenv x) r) in
     Some { st_mem = (upd m1 y Zarith_shim.z_zero (conv (tenv y) old));
     st_trace = st.st_trace }
   | None -> None)

(** val low_postinc :
    (ident -> ikind) -> (ikind -> ident) -> ident -> ident -> Zarith_shim.z ->
    stmt **)

let low_postinc tenv tmp y x d =
  SBlock (([], (SSet ((tmp (tenv x)), zero_off, (pVar x)))) :: (([], (SSet (x,
    zero_off, (PBin (OAdd, (pVar x), (PConst (d, KInt))))))) :: (([], (SSet
    (y, zero_off, (pVar (tmp (tenv x)))))) :: [])))

(** val rw_bc : label -> label -> stmt -> stmt **)

let rec rw_bc lb lc s = match s with
| SIf (c, s1, s2) -> SIf (c, (rw_bc lb lc s1), (rw_bc lb lc s2))
| SBlock items ->
  SBlock
    (let rec go = function
     | [] -> []
     | i :: r -> let (ls, s0) = i in (ls, (rw_bc lb lc s0)) :: (go r)
     in go items)
| SBreak -> SGoto lb
| SContinue -> SGoto lc
| _ -> s

(** val rw_items : label -> label -> item list -> item list **)

let rec rw_items lb lc = function
| [] -> []
| i :: r -> let (ls, s) = i in (ls, (rw_bc lb lc s)) :: (rw_items lb lc r)

(** val unroll : int -> label -> label -> item list -> stmt **)

let rec unroll k lb lc body =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> SLoop body)
    (fun k' -> SBlock (([], (SBlock (rw_items lb lc body))) :: (((lc :: []),
    (unroll k' lb lc body)) :: (((lb :: []), SSkip) :: []))))
    k

type ann = Zarith_shim.z -> Zarith_shim.z -> bool

type ulab =
| ULoopEntry
| UHere
| ULab of Zarith_shim.z

type loop_annot = { la_lab : ulab; la_pred : ann }

type unrolled_loop = { ul_copies : (loop_annot list * (Zarith_shim.z -> bool)
                                   list) list;
                       ul_res_annots : loop_annot list;
                       ul_res_invs : (Zarith_shim.z -> bool) list }

(** val rebind_ulab : Zarith_shim.z -> ulab -> ulab **)

let rebind_ulab linit u = match u with
| ULoopEntry -> ULab linit
| _ -> u

(** val rebind_la : Zarith_shim.z -> loop_annot -> loop_annot **)

let rebind_la linit a =
  { la_lab = (rebind_ulab linit a.la_lab); la_pred = a.la_pred }

(** val unroll_annot_fixed :
    Zarith_shim.z -> int -> loop_annot list -> (Zarith_shim.z -> bool) list ->
    unrolled_loop **)

let unroll_annot_fixed linit n0 annots invs =
  let rebound = map (rebind_la linit) annots in
  { ul_copies = (repeat (rebound, invs) n0); ul_res_annots = rebound;
  ul_res_invs = invs }

(** val unroll_annot_upstream :
    Zarith_shim.z -> int -> loop_annot list -> (Zarith_shim.z -> bool) list ->
    unrolled_loop **)

let unroll_annot_upstream linit n0 annots invs =
  let rebound = map (rebind_la linit) annots in
  { ul_copies = (repeat (rebound, []) n0); ul_res_annots = annots;
  ul_res_invs = invs }

(** val eval_ulab :
    Zarith_shim.z -> (int -> Zarith_shim.z) -> int -> int -> ulab ->
    Zarith_shim.z **)

let eval_ulab linit trace loop_entry_k k = function
| ULoopEntry -> trace loop_entry_k
| UHere -> trace k
| ULab l -> if Zarith_shim.z_eqb l linit then trace 0 else trace k

(** val eval_ul_invs :
    unrolled_loop -> (int -> Zarith_shim.z) -> int -> bool **)

let eval_ul_invs ul trace len =
  forallb (fun k ->
    match nth_error ul.ul_copies k with
    | Some p -> let (_, invs) = p in forallb (fun i -> i (trace k)) invs
    | None -> forallb (fun i -> i (trace k)) ul.ul_res_invs) (seq 0 len)

(** val entry_of_ul :
    Zarith_shim.z -> unrolled_loop -> (int -> Zarith_shim.z) -> int ->
    Zarith_shim.z **)

let entry_of_ul linit ul trace k =
  let n0 = length ul.ul_copies in
  (match nth_error ul.ul_copies k with
   | Some p ->
     let (l, _) = p in
     (match l with
      | [] ->
        (match ul.ul_res_annots with
         | [] -> trace n0
         | a :: _ -> eval_ulab linit trace n0 k a.la_lab)
      | a :: _ -> eval_ulab linit trace 0 k a.la_lab)
   | None ->
     (match ul.ul_res_annots with
      | [] -> trace n0
      | a :: _ -> eval_ulab linit trace n0 k a.la_lab))

(** val dummy_la : loop_annot **)

let dummy_la =
  { la_lab = ULoopEntry; la_pred = (fun _ _ -> true) }

(** val entry_fixed :
    (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let entry_fixed trace n0 k =
  entry_of_ul Zarith_shim.z_zero
    (unroll_annot_fixed Zarith_shim.z_zero n0 (dummy_la :: []) []) trace k

(** val entry_upstream :
    (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let entry_upstream trace n0 k =
  entry_of_ul Zarith_shim.z_zero
    (unroll_annot_upstream Zarith_shim.z_zero n0 (dummy_la :: []) []) trace k

(** val inv_obligations_fixed :
    (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool **)

let inv_obligations_fixed i trace n0 len =
  eval_ul_invs (unroll_annot_fixed Zarith_shim.z_zero n0 [] (i :: [])) trace
    len

(** val inv_obligations_upstream :
    (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool **)

let inv_obligations_upstream i trace n0 len =
  eval_ul_invs (unroll_annot_upstream Zarith_shim.z_zero n0 [] (i :: []))
    trace len

type name = Zarith_shim.z * Zarith_shim.z option

(** val copy_name_upstream :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let copy_name_upstream _ base k =
  (base, (Some k))

(** val max_suffix : name list -> Zarith_shim.z -> Zarith_shim.z **)

let max_suffix scope base =
  fold_right (fun nm acc ->
    if Zarith_shim.z_eqb (fst nm) base
    then (match snd nm with
          | Some j -> Zarith_shim.z_max j acc
          | None -> acc)
    else acc) Zarith_shim.z_zero scope

(** val copy_name_fixed :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let copy_name_fixed scope base k =
  (base, (Some
    (Zarith_shim.z_max k
      (Zarith_shim.z_add (max_suffix scope base) Zarith_shim.z_one))))

type lab_state = { ls_labels : (Zarith_shim.z * Zarith_shim.z list) list;
                   ls_gotos : Zarith_shim.z list }

(** val labels_of_id : lab_state -> Zarith_shim.z -> Zarith_shim.z list **)

let labels_of_id s id =
  match find (fun p -> Zarith_shim.z_eqb (fst p) id) s.ls_labels with
  | Some p -> let (_, l) = p in l
  | None -> []

(** val move_labels :
    lab_state -> Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z list) list **)

let move_labels s lid bid =
  (bid,
    (labels_of_id s lid)) :: (map (fun p ->
                               if Zarith_shim.z_eqb (fst p) lid
                               then (lid, [])
                               else p) s.ls_labels)

(** val retarget_upstream :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let retarget_upstream s lid bid copies =
  { ls_labels = (move_labels s lid bid); ls_gotos = (app s.ls_gotos copies) }

(** val retarget_fixed :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let retarget_fixed s lid bid copies =
  { ls_labels = (move_labels s lid bid); ls_gotos =
    (map (fun t -> if Zarith_shim.z_eqb t lid then bid else t)
      (app s.ls_gotos copies)) }

type slabel =
| LCase of Zarith_shim.z
| LDefault
| LUser of Zarith_shim.z

(** val is_default : slabel -> bool **)

let is_default = function
| LDefault -> true
| _ -> false

(** val is_case : Zarith_shim.z -> slabel -> bool **)

let is_case v = function
| LCase z0 -> Zarith_shim.z_eqb z0 v
| _ -> false

(** val has_default : slabel list -> bool **)

let has_default ls =
  existsb is_default ls

(** val has_case : Zarith_shim.z -> slabel list -> bool **)

let has_case v ls =
  existsb (is_case v) ls

(** val head_default : slabel list -> bool **)

let head_default = function
| [] -> false
| s :: _ -> (match s with
             | LDefault -> true
             | _ -> false)

(** val fires : Zarith_shim.z -> slabel list -> bool **)

let fires v ls =
  (||) (has_case v ls) (has_default ls)

(** val lab : slabel list list -> int -> slabel list **)

let lab items i =
  nth i items []

(** val first_match : int list -> (int -> bool) -> int option **)

let rec first_match order m =
  match order with
  | [] -> None
  | i :: r -> if m i then Some i else first_match r m

(** val order_by : (slabel list -> bool) -> slabel list list -> int list **)

let order_by key items =
  app (filter (fun i -> negb (key (lab items i))) (seq 0 (length items)))
    (filter (fun i -> key (lab items i)) (seq 0 (length items)))

(** val verified_order : slabel list list -> int list **)

let verified_order =
  order_by has_default

(** val upstream_order : slabel list list -> int list **)

let upstream_order =
  order_by head_default

(** val dispatch :
    int list -> slabel list list -> Zarith_shim.z -> int option **)

let dispatch order items v =
  first_match order (fun i -> fires v (lab items i))

(** val dispatch_fixed : slabel list list -> Zarith_shim.z -> int option **)

let dispatch_fixed items v =
  dispatch (verified_order items) items v

(** val dispatch_upstream :
    slabel list list -> Zarith_shim.z -> int option **)

let dispatch_upstream items v =
  dispatch (upstream_order items) items v

type alabel =
| APre
| AHere
| ALab of Zarith_shim.z

type aterm =
| TConst of Zarith_shim.z
| TAt of ident * alabel
| TAdd of aterm * aterm

type apred =
| ATrue
| AEq of aterm * aterm
| ALe of aterm * aterm
| AAnd of apred * apred
| ANot of apred

type lenv = alabel -> ident -> Zarith_shim.z

(** val eval_t : lenv -> aterm -> Zarith_shim.z **)

let rec eval_t e = function
| TConst z0 -> z0
| TAt (x, l) -> e l x
| TAdd (a, b) -> Zarith_shim.z_add (eval_t e a) (eval_t e b)

(** val eval_p : lenv -> apred -> bool **)

let rec eval_p e = function
| ATrue -> true
| AEq (a, b) -> Zarith_shim.z_eqb (eval_t e a) (eval_t e b)
| ALe (a, b) -> Zarith_shim.z_leb (eval_t e a) (eval_t e b)
| AAnd (p0, q) -> (&&) (eval_p e p0) (eval_p e q)
| ANot p0 -> negb (eval_p e p0)

(** val rebind : Zarith_shim.z -> alabel -> alabel **)

let rebind l l0 = match l0 with
| APre -> ALab l
| _ -> l0

(** val rebind_t : Zarith_shim.z -> aterm -> aterm **)

let rec rebind_t l = function
| TConst z0 -> TConst z0
| TAt (x, l0) -> TAt (x, (rebind l l0))
| TAdd (a, b) -> TAdd ((rebind_t l a), (rebind_t l b))

(** val inline_fixed : Zarith_shim.z -> apred -> apred **)

let rec inline_fixed l = function
| ATrue -> ATrue
| AEq (a, b) -> AEq ((rebind_t l a), (rebind_t l b))
| ALe (a, b) -> ALe ((rebind_t l a), (rebind_t l b))
| AAnd (p0, q) -> AAnd ((inline_fixed l p0), (inline_fixed l q))
| ANot p0 -> ANot (inline_fixed l p0)

(** val inline_upstream : Zarith_shim.z -> apred -> apred **)

let inline_upstream _ p =
  p

type inlined_annot =
| IA_Assert of apred
| IA_StmtContract of apred

(** val checked_annots : inlined_annot list -> apred list **)

let rec checked_annots = function
| [] -> []
| i :: r ->
  (match i with
   | IA_Assert p -> p :: (checked_annots r)
   | IA_StmtContract _ -> checked_annots r)

(** val inline_req_annot_fixed :
    Zarith_shim.z -> apred list -> inlined_annot list **)

let inline_req_annot_fixed l reqs =
  map (fun p -> IA_Assert (inline_fixed l p)) reqs

(** val inline_req_annot_upstream :
    Zarith_shim.z -> apred list -> inlined_annot list **)

let inline_req_annot_upstream l reqs =
  map (fun p -> IA_StmtContract (inline_upstream l p)) reqs

(** val inline_req_fixed : Zarith_shim.z -> apred list -> apred list **)

let inline_req_fixed l reqs =
  checked_annots (inline_req_annot_fixed l reqs)

(** val inline_req_upstream : Zarith_shim.z -> apred list -> apred list **)

let inline_req_upstream l reqs =
  checked_annots (inline_req_annot_upstream l reqs)

type bhv = { b_assumes : (Zarith_shim.z -> bool);
             b_requires : (Zarith_shim.z -> bool) list; b_special : bool;
             b_assigns : ident list option }

type ctr = { c_requires : (Zarith_shim.z -> bool) list;
             c_assigns : ident list option; c_bhvs : bhv list; c_cd : 
             bool }

(** val holds_all : (Zarith_shim.z -> bool) list -> Zarith_shim.z -> bool **)

let holds_all rs x =
  forallb (fun r -> r x) rs

(** val allows : ident list option -> ident -> bool **)

let allows a y =
  match a with
  | Some l -> existsb (Zarith_shim.z_eqb y) l
  | None -> true

(** val intersect_assigns :
    ident list option -> ident list option -> ident list option **)

let intersect_assigns a1 a2 =
  match a1 with
  | Some l1 ->
    (match a2 with
     | Some l2 -> Some (filter (fun y -> existsb (Zarith_shim.z_eqb y) l2) l1)
     | None -> a1)
  | None -> a2

(** val pre : ctr -> Zarith_shim.z -> bool **)

let pre c x =
  (&&) (holds_all c.c_requires x)
    (forallb (fun b -> (||) (negb (b.b_assumes x)) (holds_all b.b_requires x))
      c.c_bhvs)

(** val allowed : ctr -> Zarith_shim.z -> ident -> bool **)

let allowed c x y =
  (&&) (allows c.c_assigns y)
    (forallb (fun b -> (||) (negb (b.b_assumes x)) (allows b.b_assigns y))
      c.c_bhvs)

(** val no_special : ctr -> Zarith_shim.z -> bool **)

let no_special c x =
  forallb (fun b -> negb ((&&) b.b_special (b.b_assumes x))) c.c_bhvs

(** val kept : ctr -> bhv list **)

let kept c =
  filter (fun b -> negb b.b_special) c.c_bhvs

(** val removed : ctr -> bhv list **)

let removed c =
  filter (fun b -> b.b_special) c.c_bhvs

(** val sf_fixed : ctr -> ctr **)

let sf_fixed c =
  let nonmerge = { c_requires =
    (app c.c_requires (map (fun d x -> negb (d.b_assumes x)) (removed c)));
    c_assigns = c.c_assigns; c_bhvs = (kept c); c_cd = false }
  in
  (match kept c with
   | [] -> nonmerge
   | b :: l ->
     (match l with
      | [] ->
        if c.c_cd
        then { c_requires =
               (app c.c_requires (app b.b_requires (b.b_assumes :: [])));
               c_assigns = (intersect_assigns c.c_assigns b.b_assigns);
               c_bhvs = []; c_cd = true }
        else nonmerge
      | _ :: _ -> nonmerge))

(** val sf_upstream : ctr -> ctr **)

let sf_upstream c =
  let nonmerge = { c_requires =
    (app c.c_requires
      (map (fun d x ->
        (||) (negb (holds_all d.b_requires x)) (negb (d.b_assumes x)))
        (removed c)));
    c_assigns = c.c_assigns; c_bhvs = (kept c); c_cd = c.c_cd }
  in
  (match kept c with
   | [] -> nonmerge
   | b :: l ->
     (match l with
      | [] ->
        if c.c_cd
        then { c_requires =
               (app c.c_requires (app b.b_requires (b.b_assumes :: [])));
               c_assigns =
               (match b.b_assigns with
                | Some l0 -> Some l0
                | None -> c.c_assigns);
               c_bhvs = []; c_cd = true }
        else nonmerge
      | _ :: _ -> nonmerge))

(** val ret_rw : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt **)

let rec ret_rw r lret s = match s with
| SIf (c, s1, s2) -> SIf (c, (ret_rw r lret s1), (ret_rw r lret s2))
| SLoop b ->
  SLoop
    (let rec go = function
     | [] -> []
     | i :: t -> let (ls, s0) = i in (ls, (ret_rw r lret s0)) :: (go t)
     in go b)
| SBlock b ->
  SBlock
    (let rec go = function
     | [] -> []
     | i :: t -> let (ls, s0) = i in (ls, (ret_rw r lret s0)) :: (go t)
     in go b)
| SReturn e0 ->
  (match e0 with
   | Some e ->
     SBlock (([], (SSet (r, zero_off, e))) :: (([], (SGoto lret)) :: []))
   | None -> SGoto lret)
| _ -> s

(** val oneret_body : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt **)

let oneret_body r lret s =
  SBlock (([], (ret_rw r lret s)) :: (((lret :: []), (SReturn (Some
    (pVar r)))) :: []))

type gdef =
| GInit of Zarith_shim.z
| GTentative
| GExtern

type gdecl = { g_name : Zarith_shim.z; g_static : bool; g_def : gdef }

type tu = gdecl list

(** val is_static_named : Zarith_shim.z -> gdecl -> bool **)

let is_static_named x d =
  (&&) (Zarith_shim.z_eqb d.g_name x) d.g_static

(** val is_ext_named : Zarith_shim.z -> gdecl -> bool **)

let is_ext_named x d =
  (&&) (Zarith_shim.z_eqb d.g_name x) (negb d.g_static)

(** val resolve_decls : gdecl list -> Zarith_shim.z option **)

let resolve_decls ds =
  match filter (fun d -> match d.g_def with
                         | GInit _ -> true
                         | _ -> false) ds with
  | [] ->
    if existsb (fun d -> match d.g_def with
                         | GTentative -> true
                         | _ -> false)
         ds
    then Some Zarith_shim.z_zero
    else None
  | d :: l ->
    (match l with
     | [] -> (match d.g_def with
              | GInit v -> Some v
              | _ -> None)
     | _ :: _ -> None)

(** val has_static : tu -> Zarith_shim.z -> bool **)

let has_static u x =
  existsb (is_static_named x) u

(** val static_value : tu -> Zarith_shim.z -> Zarith_shim.z option **)

let static_value u x =
  resolve_decls (filter (is_static_named x) u)

(** val ext_decls : tu list -> Zarith_shim.z -> gdecl list **)

let ext_decls p x =
  filter (is_ext_named x) (concat p)

(** val ext_value : tu list -> Zarith_shim.z -> Zarith_shim.z option **)

let ext_value p x =
  resolve_decls (ext_decls p x)

(** val resolve_sep :
    tu list -> int -> Zarith_shim.z -> Zarith_shim.z option **)

let resolve_sep p i x =
  let u = nth i p [] in
  if has_static u x then static_value u x else ext_value p x

type mname =
| MExt of Zarith_shim.z
| MStat of int * Zarith_shim.z

(** val mname_eqb : mname -> mname -> bool **)

let mname_eqb a b =
  match a with
  | MExt x ->
    (match b with
     | MExt y -> Zarith_shim.z_eqb x y
     | MStat (_, _) -> false)
  | MStat (i, x) ->
    (match b with
     | MExt _ -> false
     | MStat (j, y) -> (&&) ((=) i j) (Zarith_shim.z_eqb x y))

(** val rename_ref : tu list -> int -> Zarith_shim.z -> mname **)

let rename_ref p i x =
  if has_static (nth i p []) x then MStat (i, x) else MExt x

type merge_acc =
| MNone
| MTent
| MInit of Zarith_shim.z
| MConflict

(** val combine_def : merge_acc -> gdef -> merge_acc **)

let combine_def a = function
| GInit v ->
  (match a with
   | MNone -> MInit v
   | MTent -> MInit v
   | _ -> MConflict)
| GTentative -> (match a with
                 | MNone -> MTent
                 | _ -> a)
| GExtern -> a

(** val acc_val : merge_acc -> Zarith_shim.z option **)

let acc_val = function
| MTent -> Some Zarith_shim.z_zero
| MInit v -> Some v
| _ -> None

(** val insert_decl :
    mname -> gdef -> (mname * merge_acc) list -> (mname * merge_acc) list **)

let rec insert_decl n0 d = function
| [] -> (n0, (combine_def MNone d)) :: []
| p :: r ->
  let (k, a) = p in
  if mname_eqb k n0
  then (k, (combine_def a d)) :: r
  else (k, a) :: (insert_decl n0 d r)

(** val decl_mname : int -> gdecl -> mname **)

let decl_mname i d =
  if d.g_static then MStat (i, d.g_name) else MExt d.g_name

(** val merge_tu :
    int -> tu -> (mname * merge_acc) list -> (mname * merge_acc) list **)

let rec merge_tu i u tbl =
  match u with
  | [] -> tbl
  | d :: r -> merge_tu i r (insert_decl (decl_mname i d) d.g_def tbl)

(** val merge_tus :
    int -> tu list -> (mname * merge_acc) list -> (mname * merge_acc) list **)

let rec merge_tus i p tbl =
  match p with
  | [] -> tbl
  | u :: r -> merge_tus (Stdlib.succ i) r (merge_tu i u tbl)

(** val merge : tu list -> (mname * Zarith_shim.z option) list **)

let merge p =
  map (fun e -> ((fst e), (acc_val (snd e)))) (merge_tus 0 p [])

(** val lookup :
    (mname * Zarith_shim.z option) list -> mname -> Zarith_shim.z option **)

let lookup m n0 =
  match find (fun e -> mname_eqb (fst e) n0) m with
  | Some p -> let (_, v) = p in v
  | None -> None

type graph = (Zarith_shim.z * Zarith_shim.z list) list

(** val refs_of : graph -> Zarith_shim.z -> Zarith_shim.z list **)

let refs_of g x =
  match find (fun e -> Zarith_shim.z_eqb (fst e) x) g with
  | Some p -> let (_, l) = p in l
  | None -> []

(** val mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let mem x l =
  existsb (Zarith_shim.z_eqb x) l

(** val step : graph -> Zarith_shim.z list -> Zarith_shim.z list **)

let step g k =
  app k (filter (fun y -> negb (mem y k)) (concat (map (refs_of g) k)))

(** val closed : graph -> Zarith_shim.z list -> bool **)

let closed g k =
  forallb (fun x -> forallb (fun y -> mem y k) (refs_of g x)) k

(** val keep_closure :
    int -> graph -> Zarith_shim.z list -> Zarith_shim.z list option **)

let rec keep_closure fuel g k =
  if closed g k
  then Some k
  else ((fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
          (fun _ -> None)
          (fun n0 -> keep_closure n0 g (step g k))
          fuel)

(** val kind_code : ikind -> Zarith_shim.z **)

let kind_code = function
| KBool -> Zarith_shim.z_zero
| KChar -> Zarith_shim.z_one
| KUChar -> (Zarith_shim.z_2p Zarith_shim.z_one)
| KShort -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| KUShort -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| KInt -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| KUInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KLong -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KULong ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KBits (sg, w) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero w
  then Zarith_shim.z_add
         (Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
           (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
             Zarith_shim.z_one)) w))
         (if sg then Zarith_shim.z_one else Zarith_shim.z_zero)
  else Zarith_shim.z_add
         (Zarith_shim.z_add
           (Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
             (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)) (Zarith_shim.z_opp w)))
           (Zarith_shim.z_2p Zarith_shim.z_one))
         (if sg then Zarith_shim.z_one else Zarith_shim.z_zero)

(** val decode_kind_code : Zarith_shim.z -> ikind option **)

let decode_kind_code c =
  if Zarith_shim.z_eqb c Zarith_shim.z_zero
  then Some KBool
  else if Zarith_shim.z_eqb c Zarith_shim.z_one
       then Some KChar
       else if Zarith_shim.z_eqb c (Zarith_shim.z_2p Zarith_shim.z_one)
            then Some KUChar
            else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1 Zarith_shim.z_one)
                 then Some KShort
                 else if Zarith_shim.z_eqb c (Zarith_shim.z_2p
                           (Zarith_shim.z_2p Zarith_shim.z_one))
                      then Some KUShort
                      else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1
                                (Zarith_shim.z_2p Zarith_shim.z_one))
                           then Some KInt
                           else if Zarith_shim.z_eqb c (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p1 Zarith_shim.z_one))
                                then Some KUInt
                                else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          Zarith_shim.z_one))
                                     then Some KLong
                                     else if Zarith_shim.z_eqb c
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               Zarith_shim.z_one)))
                                          then Some KULong
                                          else if Zarith_shim.z_leb
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p1
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p1
                                                    Zarith_shim.z_one)))))) c
                                               then let d =
                                                      Zarith_shim.z_sub c
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p1
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p1
                                                        Zarith_shim.z_one))))))
                                                    in
                                                    let q =
                                                      Zarith_shim.z_fdiv d
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        Zarith_shim.z_one))
                                                    in
                                                    let r =
                                                      Zarith_shim.z_fmod d
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        Zarith_shim.z_one))
                                                    in
                                                    if Zarith_shim.z_eqb r
                                                         Zarith_shim.z_zero
                                                    then Some (KBits (false,
                                                           q))
                                                    else if Zarith_shim.z_eqb
                                                              r
                                                              Zarith_shim.z_one
                                                         then Some (KBits
                                                                (true, q))
                                                         else if Zarith_shim.z_eqb
                                                                   r
                                                                   (Zarith_shim.z_2p
                                                                   Zarith_shim.z_one)
                                                              then Some (KBits
                                                                    (false,
                                                                    (Zarith_shim.z_opp
                                                                    q)))
                                                              else Some (KBits
                                                                    (true,
                                                                    (Zarith_shim.z_opp
                                                                    q)))
                                               else None

(** val api_tmp : ikind -> ident **)

let api_tmp k =
  Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))) (kind_code k)

(** val decode_tmp : ident -> ikind option **)

let decode_tmp y =
  if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))))))) y
  then decode_kind_code
         (Zarith_shim.z_sub y (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           Zarith_shim.z_one))))))))))))))))))))
  else None

(** val tenv_of : (ident * ikind) list -> ident -> ikind **)

let tenv_of l y =
  match decode_tmp y with
  | Some k -> k
  | None ->
    (match find (fun p -> Zarith_shim.z_eqb (fst p) y) l with
     | Some p -> let (_, k) = p in k
     | None -> KInt)

(** val mem_of :
    (ident * Zarith_shim.z) list -> ident -> Zarith_shim.z -> Zarith_shim.z **)

let mem_of l y o =
  if Zarith_shim.z_eqb o Zarith_shim.z_zero
  then (match find (fun p -> Zarith_shim.z_eqb (fst p) y) l with
        | Some p -> let (_, v) = p in v
        | None -> Zarith_shim.z_zero)
  else Zarith_shim.z_zero

(** val oracle_of :
    Zarith_shim.z list -> ident -> int -> Zarith_shim.z list -> Zarith_shim.z **)

let oracle_of orc _ n0 _ =
  nth n0 orc Zarith_shim.z_zero

(** val observe : state -> ident list -> Zarith_shim.z list **)

let observe st obs =
  map (fun y -> st.st_mem y Zarith_shim.z_zero) obs

(** val api_conv : ikind -> Zarith_shim.z -> Zarith_shim.z **)

let api_conv =
  conv

(** val api_uac : ikind -> ikind -> ikind **)

let api_uac =
  uac

(** val api_binop_eval :
    binop -> ikind -> Zarith_shim.z -> ikind -> Zarith_shim.z ->
    (Zarith_shim.z * ikind) option **)

let api_binop_eval =
  binop_eval

(** val api_run :
    (ident * ikind) list -> Zarith_shim.z list -> int -> stmt ->
    (ident * Zarith_shim.z) list -> ident list -> ((outcome * Zarith_shim.z
    list) * (ident * Zarith_shim.z list) list) option **)

let api_run tenvl orc fuel s init obs =
  match exec (tenv_of tenvl) (oracle_of orc) fuel s { st_mem = (mem_of init);
          st_trace = [] } with
  | Some p -> let (o, st) = p in Some ((o, (observe st obs)), st.st_trace)
  | None -> None

(** val api_asg_src :
    (ident * ikind) list -> Zarith_shim.z list -> ident -> rhs ->
    (ident * Zarith_shim.z) list -> ident list -> (Zarith_shim.z
    list * (ident * Zarith_shim.z list) list) option **)

let api_asg_src tenvl orc x r init obs =
  match asg_src (tenv_of tenvl) (oracle_of orc) x r { st_mem = (mem_of init);
          st_trace = [] } with
  | Some st -> Some ((observe st obs), st.st_trace)
  | None -> None

(** val api_lower : (ident * ikind) list -> ident -> rhs -> stmt **)

let api_lower tenvl x r =
  low (tenv_of tenvl) api_tmp x [] r

(** val api_lower_upstream : (ident * ikind) list -> ident -> rhs -> stmt **)

let api_lower_upstream tenvl x r =
  low_up (tenv_of tenvl) api_tmp x [] r

(** val api_collapse : ikind -> ikind -> bool **)

let api_collapse =
  collapse_ok

(** val api_collapse_upstream : ikind -> ikind -> bool **)

let api_collapse_upstream =
  collapse_up

(** val api_asgop_src :
    (ident * ikind) list -> binop -> ident -> pexpr -> (ident * Zarith_shim.z)
    list -> ident list -> Zarith_shim.z list option **)

let api_asgop_src tenvl o x e init obs =
  match asgop_src (tenv_of tenvl) o x e { st_mem = (mem_of init); st_trace =
          [] } with
  | Some st -> Some (observe st obs)
  | None -> None

(** val api_lower_asgop : binop -> ident -> pexpr -> stmt **)

let api_lower_asgop =
  low_asgop

(** val api_postinc_src :
    (ident * ikind) list -> ident -> ident -> Zarith_shim.z ->
    (ident * Zarith_shim.z) list -> ident list -> Zarith_shim.z list option **)

let api_postinc_src tenvl y x d init obs =
  match postinc_src (tenv_of tenvl) y x d { st_mem = (mem_of init); st_trace =
          [] } with
  | Some st -> Some (observe st obs)
  | None -> None

(** val api_lower_postinc :
    (ident * ikind) list -> ident -> ident -> Zarith_shim.z -> stmt **)

let api_lower_postinc tenvl y x d =
  low_postinc (tenv_of tenvl) api_tmp y x d

(** val api_unroll : int -> label -> label -> item list -> stmt **)

let api_unroll =
  unroll

(** val api_entry : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let api_entry =
  entry_fixed

(** val api_entry_upstream :
    (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let api_entry_upstream =
  entry_upstream

(** val api_inv_obligations :
    (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool **)

let api_inv_obligations =
  inv_obligations_fixed

(** val api_inv_obligations_upstream :
    (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool **)

let api_inv_obligations_upstream =
  inv_obligations_upstream

(** val api_copy_name :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let api_copy_name =
  copy_name_fixed

(** val api_copy_name_upstream :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let api_copy_name_upstream =
  copy_name_upstream

(** val api_retarget :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let api_retarget =
  retarget_fixed

(** val api_retarget_upstream :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let api_retarget_upstream =
  retarget_upstream

(** val api_labelled : lab_state -> bool **)

let api_labelled s =
  forallb (fun t -> match labels_of_id s t with
                    | [] -> false
                    | _ :: _ -> true)
    s.ls_gotos

(** val api_dispatch : slabel list list -> Zarith_shim.z -> int option **)

let api_dispatch =
  dispatch_fixed

(** val api_dispatch_upstream :
    slabel list list -> Zarith_shim.z -> int option **)

let api_dispatch_upstream =
  dispatch_upstream

(** val api_eval_pred : lenv -> apred -> bool **)

let api_eval_pred =
  eval_p

(** val api_inline_pred : Zarith_shim.z -> apred -> apred **)

let api_inline_pred =
  inline_fixed

(** val api_inline_pred_upstream : Zarith_shim.z -> apred -> apred **)

let api_inline_pred_upstream =
  inline_upstream

(** val api_inline_requires : Zarith_shim.z -> apred list -> apred list **)

let api_inline_requires =
  inline_req_fixed

(** val api_inline_requires_upstream :
    Zarith_shim.z -> apred list -> apred list **)

let api_inline_requires_upstream =
  inline_req_upstream

(** val api_sf : ctr -> ctr **)

let api_sf =
  sf_fixed

(** val api_sf_upstream : ctr -> ctr **)

let api_sf_upstream =
  sf_upstream

(** val api_sf_pre : ctr -> Zarith_shim.z -> bool **)

let api_sf_pre =
  pre

(** val api_sf_allowed : ctr -> Zarith_shim.z -> ident -> bool **)

let api_sf_allowed =
  allowed

(** val api_sf_no_special : ctr -> Zarith_shim.z -> bool **)

let api_sf_no_special =
  no_special

(** val api_oneret : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt **)

let api_oneret =
  oneret_body

(** val api_resolve_sep :
    tu list -> int -> Zarith_shim.z -> Zarith_shim.z option **)

let api_resolve_sep =
  resolve_sep

(** val api_merge : tu list -> (mname * Zarith_shim.z option) list **)

let api_merge =
  merge

(** val api_rename_ref : tu list -> int -> Zarith_shim.z -> mname **)

let api_rename_ref =
  rename_ref

(** val api_lookup :
    (mname * Zarith_shim.z option) list -> mname -> Zarith_shim.z option **)

let api_lookup =
  lookup

(** val api_keep_closure :
    int -> graph -> Zarith_shim.z list -> Zarith_shim.z list option **)

let api_keep_closure =
  keep_closure
