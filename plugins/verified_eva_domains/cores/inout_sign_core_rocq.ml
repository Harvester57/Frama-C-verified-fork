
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

module type EqLtLe =
 sig
  type t
 end

module MakeOrderTac =
 functor (O:EqLtLe) ->
 functor (P:sig
 end) ->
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
 end

module Coq_Pos =
 struct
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

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type sign = { s_pos : bool; s_zero : bool; s_neg : bool }

(** val s_top : sign **)

let s_top =
  { s_pos = true; s_zero = true; s_neg = true }

(** val s_pos_or_zero : sign **)

let s_pos_or_zero =
  { s_pos = true; s_zero = true; s_neg = false }

(** val s_posv : sign **)

let s_posv =
  { s_pos = true; s_zero = false; s_neg = false }

(** val s_neg_or_zero : sign **)

let s_neg_or_zero =
  { s_pos = false; s_zero = true; s_neg = true }

(** val s_negv : sign **)

let s_negv =
  { s_pos = false; s_zero = false; s_neg = true }

(** val s_zerov : sign **)

let s_zerov =
  { s_pos = false; s_zero = true; s_neg = false }

(** val s_non_zero : sign **)

let s_non_zero =
  { s_pos = true; s_zero = false; s_neg = true }

(** val s_empty : sign **)

let s_empty =
  { s_pos = false; s_zero = false; s_neg = false }

(** val sign_eqb : sign -> sign -> bool **)

let sign_eqb a b =
  (&&) ((&&) (eqb a.s_pos b.s_pos) (eqb a.s_zero b.s_zero))
    (eqb a.s_neg b.s_neg)

(** val ge_zero : sign -> bool **)

let ge_zero v =
  negb v.s_neg

(** val le_zero : sign -> bool **)

let le_zero v =
  negb v.s_pos

(** val s_is_included : sign -> sign -> bool **)

let s_is_included v1 v2 =
  let bincl = fun b1 b2 -> (||) (negb b1) b2 in
  (&&) ((&&) (bincl v1.s_pos v2.s_pos) (bincl v1.s_zero v2.s_zero))
    (bincl v1.s_neg v2.s_neg)

(** val s_join : sign -> sign -> sign **)

let s_join v1 v2 =
  { s_pos = ((||) v1.s_pos v2.s_pos); s_zero = ((||) v1.s_zero v2.s_zero);
    s_neg = ((||) v1.s_neg v2.s_neg) }

(** val s_narrow : sign -> sign -> sign option **)

let s_narrow v1 v2 =
  let r = { s_pos = ((&&) v1.s_pos v2.s_pos); s_zero =
    ((&&) v1.s_zero v2.s_zero); s_neg = ((&&) v1.s_neg v2.s_neg) }
  in
  if sign_eqb r s_empty then None else Some r

(** val inject_int : Zarith_shim.z -> sign **)

let inject_int i =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then s_negv
  else if Zarith_shim.z_ltb Zarith_shim.z_zero i then s_posv else s_zerov

(** val neg_unop : sign -> sign **)

let neg_unop v =
  { s_pos = v.s_neg; s_zero = v.s_zero; s_neg = v.s_pos }

(** val bitwise_not_signed : sign -> sign **)

let bitwise_not_signed v =
  { s_pos = v.s_neg; s_zero = v.s_neg; s_neg = ((||) v.s_pos v.s_zero) }

(** val logical_not : sign -> sign **)

let logical_not v =
  { s_pos = v.s_zero; s_zero = ((||) v.s_pos v.s_neg); s_neg = false }

(** val plus : sign -> sign -> sign **)

let plus v1 v2 =
  let neg = (||) v1.s_neg v2.s_neg in
  let pos = (||) v1.s_pos v2.s_pos in
  let same_sign =
    (||) ((&&) (le_zero v1) (le_zero v2)) ((&&) (ge_zero v1) (ge_zero v2))
  in
  let zero = (||) (negb same_sign) ((&&) v1.s_zero v2.s_zero) in
  { s_pos = pos; s_zero = zero; s_neg = neg }

(** val mul : sign -> sign -> sign **)

let mul v1 v2 =
  { s_pos = ((||) ((&&) v1.s_pos v2.s_pos) ((&&) v1.s_neg v2.s_neg)); s_zero =
    ((||) v1.s_zero v2.s_zero); s_neg =
    ((||) ((&&) v1.s_pos v2.s_neg) ((&&) v1.s_neg v2.s_pos)) }

(** val cdiv : sign -> sign -> sign **)

let cdiv v1 v2 =
  { s_pos =
    ((||) ((||) ((&&) v1.s_pos v2.s_pos) ((&&) v1.s_neg v2.s_neg)) v2.s_zero);
    s_zero = true; s_neg =
    ((||) ((||) ((&&) v1.s_pos v2.s_neg) ((&&) v1.s_neg v2.s_pos)) v2.s_zero) }

(** val cmod : sign -> sign -> sign **)

let cmod v1 v2 =
  { s_pos = ((||) v1.s_pos v2.s_zero); s_zero = true; s_neg =
    ((||) v1.s_neg v2.s_zero) }

(** val bitwise_and : sign -> sign -> sign **)

let bitwise_and v1 v2 =
  { s_pos =
    ((||) ((&&) v1.s_pos ((||) v2.s_pos v2.s_neg)) ((&&) v2.s_pos v1.s_neg));
    s_zero = ((||) ((||) ((||) v1.s_zero v1.s_pos) v2.s_zero) v2.s_pos);
    s_neg = ((&&) v1.s_neg v2.s_neg) }

(** val bitwise_or : sign -> sign -> sign **)

let bitwise_or v1 v2 =
  { s_pos =
    ((||) ((&&) v1.s_pos ((||) v2.s_pos v2.s_zero)) ((&&) v1.s_zero v2.s_pos));
    s_zero = ((&&) v1.s_zero v2.s_zero); s_neg = ((||) v1.s_neg v2.s_neg) }

(** val bitwise_xor : sign -> sign -> sign **)

let bitwise_xor v1 v2 =
  { s_pos =
    ((||)
      ((||) ((||) ((&&) v1.s_pos v2.s_pos) ((&&) v1.s_pos v2.s_zero))
        ((&&) v1.s_zero v2.s_pos))
      ((&&) v1.s_neg v2.s_neg));
    s_zero =
    ((||) ((||) ((&&) v1.s_zero v2.s_zero) ((&&) v1.s_pos v2.s_pos))
      ((&&) v1.s_neg v2.s_neg));
    s_neg =
    ((||) ((&&) v1.s_neg ((||) v2.s_pos v2.s_zero))
      ((&&) v2.s_neg ((||) v1.s_pos v1.s_zero))) }

(** val logical_and : sign -> sign -> sign **)

let logical_and v1 v2 =
  { s_pos = ((&&) ((||) v1.s_pos v1.s_neg) ((||) v2.s_pos v2.s_neg)); s_zero =
    ((||) v1.s_zero v2.s_zero); s_neg = false }

(** val logical_or : sign -> sign -> sign **)

let logical_or v1 v2 =
  { s_pos = ((||) ((||) ((||) v1.s_pos v1.s_neg) v2.s_pos) v2.s_neg); s_zero =
    v1.s_zero; s_neg = false }

type irange = { ir_bits : Zarith_shim.z; ir_signed : bool }

(** val ir_min : irange -> Zarith_shim.z **)

let ir_min r =
  if r.ir_signed
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub r.ir_bits Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val ir_max : irange -> Zarith_shim.z **)

let ir_max r =
  if r.ir_signed
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub r.ir_bits Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) r.ir_bits)
         Zarith_shim.z_one

(** val range_inclusion : irange -> irange -> bool **)

let range_inclusion r1 r2 =
  (&&) (Zarith_shim.z_leb (ir_min r2) (ir_min r1))
    (Zarith_shim.z_leb (ir_max r1) (ir_max r2))

(** val wrap : irange -> Zarith_shim.z -> Zarith_shim.z **)

let wrap r z0 =
  let m =
    Zarith_shim.z_fmod z0
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) r.ir_bits)
  in
  if (&&) r.ir_signed (Zarith_shim.z_ltb (ir_max r) m)
  then Zarith_shim.z_sub m
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) r.ir_bits)
  else m

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BBAnd
| BBXor
| BBOr
| BLAnd
| BLOr
| BOther

(** val bitwise_not : irange option -> sign -> sign **)

let bitwise_not ty v =
  match ty with
  | Some r ->
    if r.ir_signed
    then bitwise_not_signed v
    else { s_pos = ((||) v.s_pos v.s_zero); s_zero = v.s_pos; s_neg = false }
  | None -> s_top

(** val forward_binop : binop -> sign -> sign -> sign option **)

let forward_binop op v1 v2 =
  match op with
  | BPlusA -> Some (plus v1 v2)
  | BMinusA -> Some (plus v1 (neg_unop v2))
  | BMult -> Some (mul v1 v2)
  | BDiv -> if sign_eqb s_zerov v2 then None else Some (cdiv v1 v2)
  | BBAnd -> Some (bitwise_and v1 v2)
  | BBXor -> Some (bitwise_xor v1 v2)
  | BBOr -> Some (bitwise_or v1 v2)
  | BLAnd -> Some (logical_and v1 v2)
  | BLOr -> Some (logical_or v1 v2)
  | _ -> Some s_top

(** val rewrap_integer : irange -> sign -> sign **)

let rewrap_integer r v =
  if sign_eqb v s_zerov
  then v
  else if r.ir_signed then s_top else s_pos_or_zero

type scalar_typ =
| TSInt of irange
| TSOther

(** val forward_cast : scalar_typ -> scalar_typ -> sign -> sign **)

let forward_cast src dst v =
  match src with
  | TSInt rs ->
    (match dst with
     | TSInt rd ->
       if sign_eqb v s_zerov
       then v
       else if range_inclusion rs rd
            then v
            else if rd.ir_signed then s_top else s_pos_or_zero
     | TSOther -> s_top)
  | TSOther -> s_top

type sign_truth =
| STFalse
| STUnknown of sign
| STTrue

(** val assume_non_zero : sign -> sign_truth **)

let assume_non_zero v =
  if sign_eqb v s_zerov
  then STFalse
  else if v.s_zero
       then STUnknown { s_pos = v.s_pos; s_zero = false; s_neg = v.s_neg }
       else STTrue

type rel =
| RLt
| RGt
| RLe
| RGe
| REq
| RNe

(** val rel_opposite : rel -> rel **)

let rel_opposite = function
| RLt -> RGe
| RGt -> RLe
| RLe -> RGt
| RGe -> RLt
| REq -> RNe
| RNe -> REq

(** val rel_symmetric : rel -> rel **)

let rel_symmetric = function
| RLt -> RGt
| RGt -> RLt
| RLe -> RGe
| RGe -> RLe
| x -> x

(** val reduced : sign option -> sign option option **)

let reduced = function
| Some v -> Some (Some v)
| None -> None

(** val backward_comp_right : rel -> sign -> sign -> sign option option **)

let backward_comp_right op left right =
  match op with
  | RLt -> if ge_zero left then reduced (s_narrow right s_posv) else Some None
  | RGt -> if le_zero left then reduced (s_narrow right s_negv) else Some None
  | RLe ->
    if ge_zero left
    then if left.s_zero
         then reduced (s_narrow right s_pos_or_zero)
         else reduced (s_narrow right s_posv)
    else Some None
  | RGe ->
    if le_zero left
    then if left.s_zero
         then reduced (s_narrow right s_neg_or_zero)
         else reduced (s_narrow right s_negv)
    else Some None
  | REq -> reduced (s_narrow left right)
  | RNe ->
    if sign_eqb left s_zerov
    then reduced (s_narrow right s_non_zero)
    else Some None

(** val binop_rel : binop -> rel option **)

let binop_rel = function
| BLt -> Some RLt
| BGt -> Some RGt
| BLe -> Some RLe
| BGe -> Some RGe
| BEq -> Some REq
| BNe -> Some RNe
| _ -> None

(** val backward_binop :
    binop -> sign -> sign -> sign -> (sign option * sign option) option **)

let backward_binop op left right result =
  match binop_rel op with
  | Some r ->
    if sign_eqb s_zerov result
    then let op' = rel_opposite r in
         let sym = rel_symmetric op' in
         (match backward_comp_right op' left right with
          | Some right' ->
            (match backward_comp_right sym right left with
             | Some left' -> Some (left', right')
             | None -> None)
          | None -> None)
    else if negb result.s_zero
         then let sym = rel_symmetric r in
              (match backward_comp_right r left right with
               | Some right' ->
                 (match backward_comp_right sym right left with
                  | Some left' -> Some (left', right')
                  | None -> None)
               | None -> None)
         else Some (None, None)
  | None -> Some (None, None)

(** val cmp_value : rel -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let cmp_value op x y =
  match op with
  | RLt ->
    if Zarith_shim.z_ltb x y then Zarith_shim.z_one else Zarith_shim.z_zero
  | RGt ->
    if Zarith_shim.z_ltb y x then Zarith_shim.z_one else Zarith_shim.z_zero
  | RLe ->
    if Zarith_shim.z_leb x y then Zarith_shim.z_one else Zarith_shim.z_zero
  | RGe ->
    if Zarith_shim.z_leb y x then Zarith_shim.z_one else Zarith_shim.z_zero
  | REq ->
    if Zarith_shim.z_eqb x y then Zarith_shim.z_one else Zarith_shim.z_zero
  | RNe ->
    if Zarith_shim.z_eqb x y then Zarith_shim.z_zero else Zarith_shim.z_one

(** val math_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let math_binop op x y =
  match op with
  | BPlusA -> Some (Zarith_shim.z_add x y)
  | BMinusA -> Some (Zarith_shim.z_sub x y)
  | BMult -> Some (Zarith_shim.z_mul x y)
  | BDiv ->
    if Zarith_shim.z_eqb y Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot x y)
  | BMod ->
    if Zarith_shim.z_eqb y Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem x y)
  | BShiftlt -> Some (Zarith_shim.z_shiftl x y)
  | BShiftrt -> Some (Zarith_shim.z_shiftr x y)
  | BLt -> Some (cmp_value RLt x y)
  | BGt -> Some (cmp_value RGt x y)
  | BLe -> Some (cmp_value RLe x y)
  | BGe -> Some (cmp_value RGe x y)
  | BEq -> Some (cmp_value REq x y)
  | BNe -> Some (cmp_value RNe x y)
  | BBAnd -> Some (Zarith_shim.z_land x y)
  | BBXor -> Some (Zarith_shim.z_lxor x y)
  | BBOr -> Some (Zarith_shim.z_lor x y)
  | BLAnd ->
    Some
      (if (&&) (negb (Zarith_shim.z_eqb x Zarith_shim.z_zero))
            (negb (Zarith_shim.z_eqb y Zarith_shim.z_zero))
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | BLOr ->
    Some
      (if (||) (negb (Zarith_shim.z_eqb x Zarith_shim.z_zero))
            (negb (Zarith_shim.z_eqb y Zarith_shim.z_zero))
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | BOther -> None

(** val set_sign : Zarith_shim.z list -> sign **)

let set_sign s =
  { s_pos = (existsb (fun z0 -> Zarith_shim.z_ltb Zarith_shim.z_zero z0) s);
    s_zero = (existsb (fun z0 -> Zarith_shim.z_eqb z0 Zarith_shim.z_zero) s);
    s_neg = (existsb (fun z0 -> Zarith_shim.z_ltb z0 Zarith_shim.z_zero) s) }

type 'x compare =
| LT
| EQ
| GT

module type OrderedType =
 sig
  type t

  val compare : t -> t -> t compare

  val eq_dec : t -> t -> bool
 end

module OrderedTypeFacts =
 functor (O:OrderedType) ->
 struct
  module TO =
   struct
    type t = O.t
   end

  module IsTO =
   struct
   end

  module OrderTac = MakeOrderTac(TO)(IsTO)

  (** val eq_dec : O.t -> O.t -> bool **)

  let eq_dec =
    O.eq_dec

  (** val lt_dec : O.t -> O.t -> bool **)

  let lt_dec x y =
    match O.compare x y with
    | LT -> true
    | _ -> false

  (** val eqb : O.t -> O.t -> bool **)

  let eqb x y =
    if eq_dec x y then true else false
 end

module KeyOrderedType =
 functor (O:OrderedType) ->
 struct
  module MO = OrderedTypeFacts(O)
 end

module Raw =
 functor (X:OrderedType) ->
 struct
  module MX = OrderedTypeFacts(X)

  module PX = KeyOrderedType(X)

  type key = X.t

  type 'elt t = (X.t * 'elt) list

  (** val empty : 'a1 t **)

  let empty =
    []

  (** val is_empty : 'a1 t -> bool **)

  let is_empty = function
  | [] -> true
  | _ :: _ -> false

  (** val mem : key -> 'a1 t -> bool **)

  let rec mem k = function
  | [] -> false
  | p :: l ->
    let (k', _) = p in
    (match X.compare k k' with
     | LT -> false
     | EQ -> true
     | GT -> mem k l)

  (** val find : key -> 'a1 t -> 'a1 option **)

  let rec find k = function
  | [] -> None
  | p :: s' ->
    let (k', x) = p in
    (match X.compare k k' with
     | LT -> None
     | EQ -> Some x
     | GT -> find k s')

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let rec add k x s = match s with
  | [] -> (k, x) :: []
  | p :: l ->
    let (k', y) = p in
    (match X.compare k k' with
     | LT -> (k, x) :: s
     | EQ -> (k, x) :: l
     | GT -> (k', y) :: (add k x l))

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let rec remove k s = match s with
  | [] -> []
  | p :: l ->
    let (k', x) = p in
    (match X.compare k k' with
     | LT -> s
     | EQ -> l
     | GT -> (k', x) :: (remove k l))

  (** val elements : 'a1 t -> 'a1 t **)

  let elements m =
    m

  (** val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2 **)

  let rec fold f m acc =
    match m with
    | [] -> acc
    | p :: m' -> let (k, e) = p in fold f m' (f k e acc)

  (** val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool **)

  let rec equal cmp m m' =
    match m with
    | [] -> (match m' with
             | [] -> true
             | _ :: _ -> false)
    | p :: l ->
      let (x, e) = p in
      (match m' with
       | [] -> false
       | p0 :: l' ->
         let (x', e') = p0 in
         (match X.compare x x' with
          | EQ -> (&&) (cmp e e') (equal cmp l l')
          | _ -> false))

  (** val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let rec map f = function
  | [] -> []
  | p :: m' -> let (k, e) = p in (k, (f e)) :: (map f m')

  (** val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let rec mapi f = function
  | [] -> []
  | p :: m' -> let (k, e) = p in (k, (f k e)) :: (mapi f m')

  (** val option_cons :
      key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list **)

  let option_cons k o l =
    match o with
    | Some e -> (k, e) :: l
    | None -> l

  (** val map2_l :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t **)

  let rec map2_l f = function
  | [] -> []
  | p :: l -> let (k, e) = p in option_cons k (f (Some e) None) (map2_l f l)

  (** val map2_r :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t **)

  let rec map2_r f = function
  | [] -> []
  | p :: l' ->
    let (k, e') = p in option_cons k (f None (Some e')) (map2_r f l')

  (** val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t **)

  let rec map2 f m = match m with
  | [] -> map2_r f
  | p :: l ->
    let (k, e) = p in
    let rec map2_aux m' = match m' with
    | [] -> map2_l f m
    | p0 :: l' ->
      let (k', e') = p0 in
      (match X.compare k k' with
       | LT -> option_cons k (f (Some e) None) (map2 f l m')
       | EQ -> option_cons k (f (Some e) (Some e')) (map2 f l l')
       | GT -> option_cons k' (f None (Some e')) (map2_aux l'))
    in map2_aux

  (** val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t **)

  let rec combine m = match m with
  | [] -> map (fun e' -> (None, (Some e')))
  | p :: l ->
    let (k, e) = p in
    let rec combine_aux m' = match m' with
    | [] -> map (fun e0 -> ((Some e0), None)) m
    | p0 :: l' ->
      let (k', e') = p0 in
      (match X.compare k k' with
       | LT -> (k, ((Some e), None)) :: (combine l m')
       | EQ -> (k, ((Some e), (Some e'))) :: (combine l l')
       | GT -> (k', (None, (Some e'))) :: (combine_aux l'))
    in combine_aux

  (** val fold_right_pair :
      ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3 **)

  let fold_right_pair f l i =
    fold_right (fun p -> f (fst p) (snd p)) i l

  (** val map2_alt :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
      (key * 'a3) list **)

  let map2_alt f m m' =
    let m0 = combine m m' in
    let m1 = map (fun p -> f (fst p) (snd p)) m0 in
    fold_right_pair option_cons m1 []

  (** val at_least_one :
      'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option **)

  let at_least_one o o' =
    match o with
    | Some _ -> Some (o, o')
    | None -> (match o' with
               | Some _ -> Some (o, o')
               | None -> None)

  (** val at_least_one_then_f :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option ->
      'a3 option **)

  let at_least_one_then_f f o o' =
    match o with
    | Some _ -> f o o'
    | None -> (match o' with
               | Some _ -> f o o'
               | None -> None)
 end

module type Int =
 sig
  type t

  val i2z : t -> Zarith_shim.z

  val _0 : t

  val _1 : t

  val _2 : t

  val _3 : t

  val add : t -> t -> t

  val opp : t -> t

  val sub : t -> t -> t

  val mul : t -> t -> t

  val max : t -> t -> t

  val eqb : t -> t -> bool

  val ltb : t -> t -> bool

  val leb : t -> t -> bool

  val gt_le_dec : t -> t -> bool

  val ge_lt_dec : t -> t -> bool

  val eq_dec : t -> t -> bool
 end

module Z_as_Int =
 struct
  type t = Zarith_shim.z

  (** val _0 : Zarith_shim.z **)

  let _0 =
    Zarith_shim.z_zero

  (** val _1 : Zarith_shim.z **)

  let _1 =
    Zarith_shim.z_one

  (** val _2 : Zarith_shim.z **)

  let _2 =
    (Zarith_shim.z_2p Zarith_shim.z_one)

  (** val _3 : Zarith_shim.z **)

  let _3 =
    (Zarith_shim.z_2p1 Zarith_shim.z_one)

  (** val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let add =
    Zarith_shim.z_add

  (** val opp : Zarith_shim.z -> Zarith_shim.z **)

  let opp =
    Zarith_shim.z_opp

  (** val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let sub =
    Zarith_shim.z_sub

  (** val mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let mul =
    Zarith_shim.z_mul

  (** val max : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let max =
    Zarith_shim.z_max

  (** val eqb : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let eqb =
    Zarith_shim.z_eqb

  (** val ltb : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let ltb =
    Zarith_shim.z_ltb

  (** val leb : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let leb =
    Zarith_shim.z_leb

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let eq_dec =
    Z.eq_dec

  (** val gt_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let gt_le_dec i j =
    let b = Zarith_shim.z_ltb j i in if b then true else false

  (** val ge_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let ge_lt_dec i j =
    let b = Zarith_shim.z_ltb i j in if b then false else true

  (** val i2z : t -> Zarith_shim.z **)

  let i2z n0 =
    n0
 end

module Coq_Raw =
 functor (I:Int) ->
 functor (X:OrderedType) ->
 struct
  type key = X.t

  type 'elt tree =
  | Leaf
  | Node of 'elt tree * key * 'elt * 'elt tree * I.t

  (** val tree_rect :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2)
      -> 'a1 tree -> 'a2 **)

  let rec tree_rect leaf node = function
  | Leaf -> leaf
  | Node (t1, k, e, t2, t3) ->
    node t1 (tree_rect leaf node t1) k e t2 (tree_rect leaf node t2) t3

  (** val tree_rec :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2)
      -> 'a1 tree -> 'a2 **)

  let rec tree_rec leaf node = function
  | Leaf -> leaf
  | Node (t1, k, e, t2, t3) ->
    node t1 (tree_rec leaf node t1) k e t2 (tree_rec leaf node t2) t3

  (** val height : 'a1 tree -> I.t **)

  let height = function
  | Leaf -> I._0
  | Node (_, _, _, _, h) -> h

  (** val cardinal : 'a1 tree -> int **)

  let rec cardinal = function
  | Leaf -> 0
  | Node (l, _, _, r, _) -> Stdlib.succ ((+) (cardinal l) (cardinal r))

  (** val empty : 'a1 tree **)

  let empty =
    Leaf

  (** val is_empty : 'a1 tree -> bool **)

  let is_empty = function
  | Leaf -> true
  | Node (_, _, _, _, _) -> false

  (** val mem : X.t -> 'a1 tree -> bool **)

  let rec mem x = function
  | Leaf -> false
  | Node (l, y, _, r, _) ->
    (match X.compare x y with
     | LT -> mem x l
     | EQ -> true
     | GT -> mem x r)

  (** val find : X.t -> 'a1 tree -> 'a1 option **)

  let rec find x = function
  | Leaf -> None
  | Node (l, y, d, r, _) ->
    (match X.compare x y with
     | LT -> find x l
     | EQ -> Some d
     | GT -> find x r)

  (** val create : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let create l x e r =
    Node (l, x, e, r, (I.add (I.max (height l) (height r)) I._1))

  (** val assert_false : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let assert_false =
    create

  (** val bal : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let bal l x d r =
    let hl = height l in
    let hr = height r in
    if I.gt_le_dec hl (I.add hr I._2)
    then (match l with
          | Leaf -> assert_false l x d r
          | Node (ll, lx, ld, lr, _) ->
            if I.ge_lt_dec (height ll) (height lr)
            then create ll lx ld (create lr x d r)
            else (match lr with
                  | Leaf -> assert_false l x d r
                  | Node (lrl, lrx, lrd, lrr, _) ->
                    create (create ll lx ld lrl) lrx lrd (create lrr x d r)))
    else if I.gt_le_dec hr (I.add hl I._2)
         then (match r with
               | Leaf -> assert_false l x d r
               | Node (rl, rx, rd, rr, _) ->
                 if I.ge_lt_dec (height rr) (height rl)
                 then create (create l x d rl) rx rd rr
                 else (match rl with
                       | Leaf -> assert_false l x d r
                       | Node (rll, rlx, rld, rlr, _) ->
                         create (create l x d rll) rlx rld
                           (create rlr rx rd rr)))
         else create l x d r

  (** val add : key -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let rec add x d = function
  | Leaf -> Node (Leaf, x, d, Leaf, I._1)
  | Node (l, y, d', r, h) ->
    (match X.compare x y with
     | LT -> bal (add x d l) y d' r
     | EQ -> Node (l, y, d, r, h)
     | GT -> bal l y d' (add x d r))

  (** val remove_min :
      'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree * (key * 'a1) **)

  let rec remove_min l x d r =
    match l with
    | Leaf -> (r, (x, d))
    | Node (ll, lx, ld, lr, _) ->
      let (l', m) = remove_min ll lx ld lr in ((bal l' x d r), m)

  (** val merge : 'a1 tree -> 'a1 tree -> 'a1 tree **)

  let merge s1 s2 =
    match s1 with
    | Leaf -> s2
    | Node (_, _, _, _, _) ->
      (match s2 with
       | Leaf -> s1
       | Node (l2, x2, d2, r2, _) ->
         let (s2', p) = remove_min l2 x2 d2 r2 in
         let (x, d) = p in bal s1 x d s2')

  (** val remove : X.t -> 'a1 tree -> 'a1 tree **)

  let rec remove x = function
  | Leaf -> Leaf
  | Node (l, y, d, r, _) ->
    (match X.compare x y with
     | LT -> bal (remove x l) y d r
     | EQ -> merge l r
     | GT -> bal l y d (remove x r))

  (** val join : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let rec join l = match l with
  | Leaf -> add
  | Node (ll, lx, ld, lr, lh) ->
    (fun x d ->
      let rec join_aux r = match r with
      | Leaf -> add x d l
      | Node (rl, rx, rd, rr, rh) ->
        if I.gt_le_dec lh (I.add rh I._2)
        then bal ll lx ld (join lr x d r)
        else if I.gt_le_dec rh (I.add lh I._2)
             then bal (join_aux rl) rx rd rr
             else create l x d r
      in join_aux)

  type 'elt triple = { t_left : 'elt tree; t_opt : 'elt option;
                       t_right : 'elt tree }

  (** val t_left : 'a1 triple -> 'a1 tree **)

  let t_left t0 =
    t0.t_left

  (** val t_opt : 'a1 triple -> 'a1 option **)

  let t_opt t0 =
    t0.t_opt

  (** val t_right : 'a1 triple -> 'a1 tree **)

  let t_right t0 =
    t0.t_right

  (** val split : X.t -> 'a1 tree -> 'a1 triple **)

  let rec split x = function
  | Leaf -> { t_left = Leaf; t_opt = None; t_right = Leaf }
  | Node (l, y, d, r, _) ->
    (match X.compare x y with
     | LT ->
       let { t_left = ll; t_opt = o; t_right = rl } = split x l in
       { t_left = ll; t_opt = o; t_right = (join rl y d r) }
     | EQ -> { t_left = l; t_opt = (Some d); t_right = r }
     | GT ->
       let { t_left = rl; t_opt = o; t_right = rr } = split x r in
       { t_left = (join l y d rl); t_opt = o; t_right = rr })

  (** val concat : 'a1 tree -> 'a1 tree -> 'a1 tree **)

  let concat m1 m2 =
    match m1 with
    | Leaf -> m2
    | Node (_, _, _, _, _) ->
      (match m2 with
       | Leaf -> m1
       | Node (l2, x2, d2, r2, _) ->
         let (m2', xd) = remove_min l2 x2 d2 r2 in
         join m1 (fst xd) (snd xd) m2')

  (** val elements_aux : (key * 'a1) list -> 'a1 tree -> (key * 'a1) list **)

  let rec elements_aux acc = function
  | Leaf -> acc
  | Node (l, x, d, r, _) -> elements_aux ((x, d) :: (elements_aux acc r)) l

  (** val elements : 'a1 tree -> (key * 'a1) list **)

  let elements m =
    elements_aux [] m

  (** val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2 **)

  let rec fold f m a =
    match m with
    | Leaf -> a
    | Node (l, x, d, r, _) -> fold f r (f x d (fold f l a))

  type 'elt enumeration =
  | End
  | More of key * 'elt * 'elt tree * 'elt enumeration

  (** val enumeration_rect :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2 **)

  let rec enumeration_rect end0 more = function
  | End -> end0
  | More (k, e0, t0, e1) -> more k e0 t0 e1 (enumeration_rect end0 more e1)

  (** val enumeration_rec :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2 **)

  let rec enumeration_rec end0 more = function
  | End -> end0
  | More (k, e0, t0, e1) -> more k e0 t0 e1 (enumeration_rec end0 more e1)

  (** val cons : 'a1 tree -> 'a1 enumeration -> 'a1 enumeration **)

  let rec cons m e =
    match m with
    | Leaf -> e
    | Node (l, x, d, r, _) -> cons l (More (x, d, r, e))

  (** val equal_more :
      ('a1 -> 'a1 -> bool) -> X.t -> 'a1 -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool **)

  let equal_more cmp x1 d1 cont = function
  | End -> false
  | More (x2, d2, r2, e3) ->
    (match X.compare x1 x2 with
     | EQ -> if cmp d1 d2 then cont (cons r2 e3) else false
     | _ -> false)

  (** val equal_cont :
      ('a1 -> 'a1 -> bool) -> 'a1 tree -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool **)

  let rec equal_cont cmp m1 cont e2 =
    match m1 with
    | Leaf -> cont e2
    | Node (l1, x1, d1, r1, _) ->
      equal_cont cmp l1 (equal_more cmp x1 d1 (equal_cont cmp r1 cont)) e2

  (** val equal_end : 'a1 enumeration -> bool **)

  let equal_end = function
  | End -> true
  | More (_, _, _, _) -> false

  (** val equal : ('a1 -> 'a1 -> bool) -> 'a1 tree -> 'a1 tree -> bool **)

  let equal cmp m1 m2 =
    equal_cont cmp m1 equal_end (cons m2 End)

  (** val map : ('a1 -> 'a2) -> 'a1 tree -> 'a2 tree **)

  let rec map f = function
  | Leaf -> Leaf
  | Node (l, x, d, r, h) -> Node ((map f l), x, (f d), (map f r), h)

  (** val mapi : (key -> 'a1 -> 'a2) -> 'a1 tree -> 'a2 tree **)

  let rec mapi f = function
  | Leaf -> Leaf
  | Node (l, x, d, r, h) -> Node ((mapi f l), x, (f x d), (mapi f r), h)

  (** val map_option : (key -> 'a1 -> 'a2 option) -> 'a1 tree -> 'a2 tree **)

  let rec map_option f = function
  | Leaf -> Leaf
  | Node (l, x, d, r, _) ->
    (match f x d with
     | Some d' -> join (map_option f l) x d' (map_option f r)
     | None -> concat (map_option f l) (map_option f r))

  (** val map2_opt :
      (key -> 'a1 -> 'a2 option -> 'a3 option) -> ('a1 tree -> 'a3 tree) ->
      ('a2 tree -> 'a3 tree) -> 'a1 tree -> 'a2 tree -> 'a3 tree **)

  let rec map2_opt f mapl mapr m1 m2 =
    match m1 with
    | Leaf -> mapr m2
    | Node (l1, x1, d1, r1, _) ->
      (match m2 with
       | Leaf -> mapl m1
       | Node (_, _, _, _, _) ->
         let { t_left = l2'; t_opt = o2; t_right = r2' } = split x1 m2 in
         (match f x1 d1 o2 with
          | Some e ->
            join (map2_opt f mapl mapr l1 l2') x1 e
              (map2_opt f mapl mapr r1 r2')
          | None ->
            concat (map2_opt f mapl mapr l1 l2') (map2_opt f mapl mapr r1 r2')))

  (** val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 tree -> 'a2 tree -> 'a3
      tree **)

  let map2 f =
    map2_opt (fun _ d o -> f (Some d) o)
      (map_option (fun _ d -> f (Some d) None))
      (map_option (fun _ d' -> f None (Some d')))

  module Proofs =
   struct
    module MX = OrderedTypeFacts(X)

    module PX = KeyOrderedType(X)

    module L = Raw(X)

    (** val fold' : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2 **)

    let fold' f s =
      L.fold f (elements s)

    (** val flatten_e : 'a1 enumeration -> (key * 'a1) list **)

    let rec flatten_e = function
    | End -> []
    | More (x, e0, t0, r) -> (x, e0) :: (app (elements t0) (flatten_e r))
   end
 end

module IntMake =
 functor (I:Int) ->
 functor (X:OrderedType) ->
 struct
  module E = X

  module Raw = Coq_Raw(I)(X)

  type 'elt bst =
    'elt Raw.tree
    (* singleton inductive, whose constructor was Bst *)

  (** val this : 'a1 bst -> 'a1 Raw.tree **)

  let this b =
    b

  type 'elt t = 'elt bst

  type key = E.t

  (** val empty : 'a1 t **)

  let empty =
    Raw.empty

  (** val is_empty : 'a1 t -> bool **)

  let is_empty =
    Raw.is_empty

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let add =
    Raw.add

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let remove =
    Raw.remove

  (** val mem : key -> 'a1 t -> bool **)

  let mem =
    Raw.mem

  (** val find : key -> 'a1 t -> 'a1 option **)

  let find =
    Raw.find

  (** val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let map =
    Raw.map

  (** val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let mapi =
    Raw.mapi

  (** val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t **)

  let map2 =
    Raw.map2

  (** val elements : 'a1 t -> (key * 'a1) list **)

  let elements =
    Raw.elements

  (** val cardinal : 'a1 t -> int **)

  let cardinal =
    Raw.cardinal

  (** val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2 **)

  let fold =
    Raw.fold

  (** val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool **)

  let equal =
    Raw.equal
 end

module Make =
 functor (X:OrderedType) ->
 IntMake(Z_as_Int)(X)

module Z_as_OT =
 struct
  type t = Zarith_shim.z

  (** val compare :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z compare **)

  let compare x y =
    (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
      (fun _ -> EQ)
      (fun _ -> LT)
      (fun _ -> GT)
      (Zarith_shim.z_compare x y)

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let eq_dec =
    Z.eq_dec
 end

module ZM = Make(Z_as_OT)

(** val sm_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec sm_find k = function
| [] -> None
| p :: tl ->
  let (k', v) = p in if Zarith_shim.z_eqb k' k then Some v else sm_find k tl

type 'v vops = { v_top : 'v; v_join : ('v -> 'v -> 'v);
                 v_narrow : ('v -> 'v -> 'v option);
                 v_is_included : ('v -> 'v -> bool);
                 v_eqb : ('v -> 'v -> bool) }

type var_info = { vi_size : Zarith_shim.z; vi_typ : Zarith_shim.z;
                  vi_tracked : bool; vi_volatile : bool }

type env = (Zarith_shim.z * var_info) list

type offsets = Zarith_shim.z list option

type addr =
| ATopAll
| ATopBases of Zarith_shim.z list
| AMap of (Zarith_shim.z * offsets) list

type sloc = { sl_addr : addr; sl_size : Zarith_shim.z option }

(** val exact_addr : addr -> bool **)

let exact_addr = function
| AMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (_, o) = p in
     (match o with
      | Some l0 ->
        (match l0 with
         | [] -> false
         | _ :: l1 ->
           (match l1 with
            | [] -> (match l with
                     | [] -> true
                     | _ :: _ -> false)
            | _ :: _ -> false))
      | None -> false))
| _ -> false

(** val is_zero_offsets : offsets -> bool **)

let is_zero_offsets = function
| Some l ->
  (match l with
   | [] -> false
   | o :: l0 ->
     (match l0 with
      | [] -> Zarith_shim.z_eqb o Zarith_shim.z_zero
      | _ :: _ -> false))
| None -> false

(** val size_eqb : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let size_eqb s n0 =
  match s with
  | Some s' -> Zarith_shim.z_eqb s' n0
  | None -> false

(** val covers_base :
    env -> Zarith_shim.z -> offsets -> Zarith_shim.z option -> Zarith_shim.z
    -> bool **)

let covers_base e b os size typ =
  match sm_find b e with
  | Some vi ->
    (&&)
      ((&&)
        ((&&) ((&&) (negb vi.vi_volatile) vi.vi_tracked)
          (Zarith_shim.z_eqb typ vi.vi_typ))
        (is_zero_offsets os))
      (size_eqb size vi.vi_size)
  | None -> false

type 'v state = 'v ZM.t

(** val sm_top : 'a1 state **)

let sm_top =
  ZM.empty

(** val sm_bindings : 'a1 state -> (Zarith_shim.z * 'a1) list **)

let sm_bindings =
  ZM.elements

(** val sm_of_list : (Zarith_shim.z * 'a1) list -> 'a1 state **)

let sm_of_list l =
  fold_right (fun kv acc -> ZM.add (fst kv) (snd kv) acc) sm_top l

(** val add_renamed :
    (Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z * 'a1) list -> 'a1
    state -> 'a1 state **)

let add_renamed r l acc =
  fold_left (fun a kv -> ZM.add (r (fst kv)) (snd kv) a) l acc

(** val find_or_top : 'a1 vops -> Zarith_shim.z -> 'a1 state -> 'a1 **)

let find_or_top o b st =
  match ZM.find b st with
  | Some v -> v
  | None -> o.v_top

(** val store_canon :
    'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 state -> 'a1 state **)

let store_canon o b v st =
  if o.v_eqb v o.v_top then ZM.remove b st else ZM.add b v st

(** val add_base :
    'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> bool -> 'a1 ->
    'a1 state -> (Zarith_shim.z * offsets) -> 'a1 state **)

let add_base o e size typ exact v st = function
| (b, os) ->
  if covers_base e b os size typ
  then let v' = if exact then v else o.v_join v (find_or_top o b st) in
       store_canon o b v' st
  else ZM.remove b st

(** val remove_bases : Zarith_shim.z list -> 'a1 state -> 'a1 state **)

let remove_bases bs st =
  fold_left (fun acc b -> ZM.remove b acc) bs st

(** val sm_add :
    'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 -> 'a1 state -> 'a1 state **)

let sm_add o e l typ v st =
  match l.sl_addr with
  | ATopAll -> sm_top
  | ATopBases bs -> remove_bases bs st
  | AMap m ->
    fold_left (add_base o e l.sl_size typ (exact_addr l.sl_addr) v) m st

(** val find_base :
    'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> 'a1 state ->
    'a1 option -> (Zarith_shim.z * offsets) -> 'a1 option **)

let find_base o e size typ st acc = function
| (b, os) ->
  if covers_base e b os size typ
  then (match acc with
        | Some a -> Some (o.v_join a (find_or_top o b st))
        | None -> Some (find_or_top o b st))
  else Some o.v_top

(** val sm_find_loc :
    'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 state -> 'a1 **)

let sm_find_loc o e l typ st =
  match l.sl_addr with
  | AMap m ->
    (match fold_left (find_base o e l.sl_size typ st) m None with
     | Some v -> v
     | None -> o.v_top)
  | _ -> o.v_top

(** val sm_remove_loc : sloc -> 'a1 state -> 'a1 state option **)

let sm_remove_loc l st =
  match l.sl_addr with
  | ATopAll -> None
  | ATopBases bs -> Some (remove_bases bs st)
  | AMap m -> Some (remove_bases (map fst m) st)

(** val sm_remove_loc_fixed : sloc -> 'a1 state -> 'a1 state **)

let sm_remove_loc_fixed l st =
  match sm_remove_loc l st with
  | Some s -> s
  | None -> sm_top

(** val sm_remove_variables : Zarith_shim.z list -> 'a1 state -> 'a1 state **)

let sm_remove_variables =
  remove_bases

(** val join_opt : 'a1 vops -> 'a1 option -> 'a1 option -> 'a1 option **)

let join_opt o a b =
  match a with
  | Some v1 ->
    (match b with
     | Some v2 ->
       let r = o.v_join v1 v2 in if o.v_eqb r o.v_top then None else Some r
     | None -> None)
  | None -> None

(** val sm_join : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state **)

let sm_join o s1 s2 =
  ZM.map2 (join_opt o) s1 s2

(** val sm_is_included : 'a1 vops -> 'a1 state -> 'a1 state -> bool **)

let sm_is_included o s1 s2 =
  forallb (fun kv ->
    match ZM.find (fst kv) s1 with
    | Some v1 -> o.v_is_included v1 (snd kv)
    | None -> false) (ZM.elements s2)

(** val narrow_step :
    'a1 vops -> 'a1 state -> 'a1 state option -> (Zarith_shim.z * 'a1) -> 'a1
    state option **)

let narrow_step o s2 acc kv =
  match acc with
  | Some r ->
    (match ZM.find (fst kv) s2 with
     | Some v2 ->
       (match o.v_narrow (snd kv) v2 with
        | Some w -> Some (ZM.add (fst kv) w r)
        | None -> None)
     | None -> Some (ZM.add (fst kv) (snd kv) r))
  | None -> None

(** val sm_narrow : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state option **)

let sm_narrow o s1 s2 =
  fold_left (narrow_step o s2) (ZM.elements s1) (Some s2)

type subst = (Zarith_shim.z * Zarith_shim.z) list

(** val subst_key : subst -> Zarith_shim.z -> Zarith_shim.z **)

let subst_key sub0 k =
  match sm_find k sub0 with
  | Some c -> c
  | None -> k

(** val in_dom : Zarith_shim.z -> subst -> bool **)

let in_dom k sub0 =
  existsb (fun p -> Zarith_shim.z_eqb (fst p) k) sub0

(** val replace_key : subst -> 'a1 state -> 'a1 state option **)

let replace_key sub0 st =
  let l = ZM.elements st in
  let collision =
    existsb (fun kv ->
      match sm_find (fst kv) sub0 with
      | Some c ->
        (match ZM.find c st with
         | Some _ -> negb (in_dom c sub0)
         | None -> false)
      | None -> false) l
  in
  if collision then None else Some (add_renamed (subst_key sub0) l sm_top)

(** val revert_subst : subst -> subst **)

let revert_subst sub0 =
  map (fun p -> ((snd p), (fst p))) sub0

(** val sm_start_recursive_call :
    Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state option **)

let sm_start_recursive_call withdrawal sub0 st =
  replace_key sub0 (remove_bases withdrawal st)

(** val inter_step : 'a1 state -> 'a1 state -> Zarith_shim.z -> 'a1 state **)

let inter_step st acc b =
  match ZM.find b st with
  | Some v -> ZM.add b v acc
  | None -> acc

(** val sm_inter_with_shape : Zarith_shim.z list -> 'a1 state -> 'a1 state **)

let sm_inter_with_shape bases st =
  fold_left (inter_step st) bases sm_top

(** val sm_disjoint_union : 'a1 state -> 'a1 state -> 'a1 state option **)

let sm_disjoint_union s1 s2 =
  let l = ZM.elements s2 in
  if existsb (fun kv ->
       match ZM.find (fst kv) s1 with
       | Some _ -> true
       | None -> false) l
  then None
  else Some (add_renamed (fun k -> k) l s1)

(** val sm_finalize_recursive_call :
    Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state -> 'a1 state option **)

let sm_finalize_recursive_call withdrawal sub0 pre post =
  match sm_disjoint_union post (sm_inter_with_shape withdrawal pre) with
  | Some s -> replace_key (revert_subst sub0) s
  | None -> None

(** val sm_overwrite :
    Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state **)

let sm_overwrite bases on by_ =
  add_renamed (fun k -> k) (ZM.elements by_) (remove_bases bases on)

(** val sm_reuse :
    Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state **)

let sm_reuse =
  sm_overwrite

(** val sign_vops : sign vops **)

let sign_vops =
  { v_top = s_top; v_join = s_join; v_narrow = s_narrow; v_is_included =
    s_is_included; v_eqb = sign_eqb }

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val insert_itv :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec insert_itv lo hi = function
| [] -> (lo, hi) :: []
| p :: tl ->
  let (a, b) = p in
  if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
  then (lo, hi) :: ((a, b) :: tl)
  else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
       then (a, b) :: (insert_itv lo hi tl)
       else insert_itv (Zarith_shim.z_min lo a) (Zarith_shim.z_max hi b) tl

(** val itv_of_list :
    (Zarith_shim.z * Zarith_shim.z) list -> int_intervals **)

let itv_of_list l = match l with
| [] -> IItvBot
| _ :: _ -> IItvList l

(** val itv_contained_in_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let itv_contained_in_list lo hi l =
  existsb (fun pat ->
    let (a, b) = pat in (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b))
    l

(** val itv_list_included :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_included l1 l2 =
  forallb (fun pat -> let (lo, hi) = pat in itv_contained_in_list lo hi l2) l1

(** val itv_is_included : int_intervals -> int_intervals -> bool **)

let itv_is_included s1 s2 =
  match s1 with
  | IItvBot -> true
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_included l1 l2)

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

(** val itv_join : int_intervals -> int_intervals -> int_intervals **)

let itv_join s1 s2 =
  match s1 with
  | IItvBot -> s2
  | IItvTop -> (match s2 with
                | IItvBot -> s1
                | _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvTop
     | IItvList l2 -> IItvList (itv_list_union l1 l2))

(** val intersect_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec intersect_one lo hi = function
| [] -> []
| p :: tl ->
  let (a, b) = p in
  let l' = Zarith_shim.z_max lo a in
  let r' = Zarith_shim.z_min hi b in
  if Zarith_shim.z_leb l' r'
  then insert_itv l' r' (intersect_one lo hi tl)
  else intersect_one lo hi tl

(** val itv_list_inter :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_inter l1 l2 =
  match l1 with
  | [] -> []
  | p :: tl ->
    let (lo, hi) = p in
    itv_list_union (intersect_one lo hi l2) (itv_list_inter tl l2)

(** val itv_narrow : int_intervals -> int_intervals -> int_intervals **)

let itv_narrow s1 s2 =
  match s1 with
  | IItvBot -> IItvBot
  | IItvTop -> (match s2 with
                | IItvBot -> IItvBot
                | _ -> s2)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> IItvBot
     | IItvTop -> s1
     | IItvList l2 -> itv_of_list (itv_list_inter l1 l2))

(** val diff_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec diff_one a b = function
| [] -> []
| p :: tl ->
  let (lo, hi) = p in
  if (||) (Zarith_shim.z_ltb hi a) (Zarith_shim.z_ltb b lo)
  then (lo, hi) :: (diff_one a b tl)
  else let rest = diff_one a b tl in
       let with_right =
         if Zarith_shim.z_ltb b hi
         then ((Zarith_shim.z_add b Zarith_shim.z_one), hi) :: rest
         else rest
       in
       if Zarith_shim.z_ltb lo a
       then (lo, (Zarith_shim.z_sub a Zarith_shim.z_one)) :: with_right
       else with_right

(** val itv_list_diff :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_diff l1 = function
| [] -> l1
| p :: tl -> let (a, b) = p in itv_list_diff (diff_one a b l1) tl

(** val itv_diff : int_intervals -> int_intervals -> int_intervals **)

let itv_diff s1 s2 =
  match s1 with
  | IItvBot -> IItvBot
  | IItvTop ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvBot
     | IItvList _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvBot
     | IItvList l2 -> itv_of_list (itv_list_diff l1 l2))

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

(** val bs_memb : base_id0 -> base_set0 -> bool **)

let bs_memb b = function
| BSTop -> Zarith_shim.z_leb Zarith_shim.z_zero b
| BSFin l -> existsb (Zarith_shim.z_eqb b) l

(** val am_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec am_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k' k
  then Some v
  else if Zarith_shim.z_ltb k k' then None else am_find k r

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

(** val am_filter :
    (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let am_filter f m =
  am_filter_map (fun k v -> if f k v then Some v else None) m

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

(** val am_forall2 :
    (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
    (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list -> bool **)

let am_forall2 pb pl pr m1 m2 =
  forallb snd
    (am_merge (fun k a b -> Some (pb k a b)) (fun k a -> Some (pl k a))
      (fun k b -> Some (pr k b)) m1 m2)

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val ls_inter :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_inter l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> None) (fun _ _ -> None)
      (tag l1) (tag l2))

(** val ls_filter :
    (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_filter f l =
  map fst (am_filter (fun k _ -> f k) (tag l))

(** val bs_union : base_set0 -> base_set0 -> base_set0 **)

let bs_union s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val bs_inter : base_set0 -> base_set0 -> base_set0 **)

let bs_inter s1 s2 =
  match s1 with
  | BSTop -> s2
  | BSFin l1 ->
    (match s2 with
     | BSTop -> s1
     | BSFin l2 -> BSFin (ls_inter l1 l2))

(** val bs_included : base_set0 -> base_set0 -> bool **)

let bs_included s1 s2 =
  match s1 with
  | BSTop -> (match s2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val itv_nonbot : int_intervals -> int_intervals option **)

let itv_nonbot s =
  if itv_is_bottom s then None else Some s

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_top : zone **)

let z_top =
  ZTop (BSTop, Zarith_shim.z_zero)

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_mem_base : base_id0 -> zone -> bool **)

let z_mem_base b = function
| ZTop (bs, _) -> bs_memb b bs
| ZMap m -> (match am_find b m with
             | Some _ -> true
             | None -> false)

(** val z_is_included : zone -> zone -> bool **)

let z_is_included z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match z2 with
     | ZTop (s2, _) -> bs_included s1 s2
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 ->
       am_forall2 (fun _ -> itv_is_included) (fun _ _ -> false) (fun _ _ ->
         true) m1 m2)

(** val z_join_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_join_map m1 m2 =
  am_merge (fun _ a b -> Some (itv_join a b)) (fun _ a -> Some a) (fun _ b ->
    Some b) m1 m2

(** val z_join : zone -> zone -> zone **)

let z_join z1 z2 =
  match z1 with
  | ZTop (s1, o) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap _ -> z1)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap m -> ZTop ((BSFin (ls_union l (map fst m))), o)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, o) ->
       (match bs with
        | BSTop -> z2
        | BSFin l -> ZTop ((BSFin (ls_union (map fst m1) l)), o))
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val z_narrow_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_narrow_map m1 m2 =
  am_merge (fun _ a b -> itv_nonbot (itv_narrow a b)) (fun _ _ -> None)
    (fun _ _ -> None) m1 m2

(** val z_narrow : zone -> zone -> zone **)

let z_narrow z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_inter s1 s2), o1)
        | ZMap _ -> z2)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_inter s1 s2), o1)
        | ZMap m ->
          ZMap (am_filter (fun k _ -> existsb (Zarith_shim.z_eqb k) l) m)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> z1
        | BSFin l ->
          ZMap (am_filter (fun k _ -> existsb (Zarith_shim.z_eqb k) l) m1))
     | ZMap m2 -> ZMap (z_narrow_map m1 m2))

(** val z_diff_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_diff_map m1 m2 =
  am_merge (fun _ a b -> itv_nonbot (itv_diff a b)) (fun _ a -> Some a)
    (fun _ _ -> None) m1 m2

(** val z_diff : zone -> zone -> zone **)

let z_diff z1 z2 =
  match z1 with
  | ZTop (_, _) -> z1
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> ZMap []
        | BSFin l ->
          ZMap
            (am_filter (fun k _ -> negb (existsb (Zarith_shim.z_eqb k) l)) m1))
     | ZMap m2 -> ZMap (z_diff_map m1 m2))

(** val z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let z_filter_base f z0 = match z0 with
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> ZTop ((BSFin (ls_filter f l)), o))
| ZMap m -> ZMap (am_filter (fun k _ -> f k) m)

(** val z_link : zone -> zone -> zone **)

let z_link z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match z2 with
     | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o1)
     | ZMap _ -> z1)
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> z2
     | ZMap m2 -> ZMap (z_join_map m1 m2))

type inout = { over_outputs : zone; over_inputs : zone; under_outputs : 
               zone; operational_inputs : zone }

(** val io_empty : inout **)

let io_empty =
  { over_outputs = z_bottom; over_inputs = z_bottom; under_outputs = z_bottom;
    operational_inputs = z_bottom }

(** val io_top : inout **)

let io_top =
  { over_outputs = z_top; over_inputs = z_top; under_outputs = z_bottom;
    operational_inputs = z_top }

(** val io_join : inout -> inout -> inout **)

let io_join c1 c2 =
  { over_outputs = (z_join c1.over_outputs c2.over_outputs); over_inputs =
    (z_join c1.over_inputs c2.over_inputs); under_outputs =
    (z_narrow c1.under_outputs c2.under_outputs); operational_inputs =
    (z_join c1.operational_inputs c2.operational_inputs) }

(** val io_narrow : inout -> inout -> inout **)

let io_narrow c1 c2 =
  { over_outputs = (z_narrow c1.over_outputs c2.over_outputs); over_inputs =
    (z_narrow c1.over_inputs c2.over_inputs); under_outputs =
    (z_link c1.under_outputs c2.under_outputs); operational_inputs =
    (z_narrow c1.operational_inputs c2.operational_inputs) }

(** val io_is_included : inout -> inout -> bool **)

let io_is_included c1 c2 =
  (&&)
    ((&&)
      ((&&) (z_is_included c1.over_outputs c2.over_outputs)
        (z_is_included c1.over_inputs c2.over_inputs))
      (z_is_included c2.under_outputs c1.under_outputs))
    (z_is_included c1.operational_inputs c2.operational_inputs)

(** val catenate : inout -> inout -> inout **)

let catenate c1 c2 =
  { over_outputs = (z_join c1.over_outputs c2.over_outputs); over_inputs =
    (z_join c1.over_inputs c2.over_inputs); under_outputs =
    (z_link c1.under_outputs c2.under_outputs); operational_inputs =
    (z_join c1.operational_inputs
      (z_diff c2.operational_inputs c1.under_outputs)) }

(** val effects_assume : zone -> inout **)

let effects_assume inputs =
  { over_outputs = z_bottom; over_inputs = inputs; under_outputs = z_bottom;
    operational_inputs = inputs }

(** val effects_assign : zone -> zone -> bool -> inout **)

let effects_assign inputs outputs exact =
  { over_outputs = outputs; over_inputs = inputs; under_outputs =
    (if exact then outputs else z_bottom); operational_inputs = inputs }

(** val io_remove_variables : Zarith_shim.z list -> inout -> inout **)

let io_remove_variables vars c =
  let keep = fun b -> negb (existsb (Zarith_shim.z_eqb b) vars) in
  { over_outputs = (z_filter_base keep c.over_outputs); over_inputs =
  (z_filter_base keep c.over_inputs); under_outputs =
  (z_filter_base keep c.under_outputs); operational_inputs =
  (z_filter_base keep c.operational_inputs) }

(** val io_assign : zone -> zone -> bool -> inout -> inout **)

let io_assign inputs outputs exact st =
  catenate st (effects_assign inputs outputs exact)

(** val io_assume : zone -> inout -> inout **)

let io_assume inputs st =
  catenate st (effects_assume inputs)

(** val io_finalize_call_upstream : inout -> inout -> inout **)

let io_finalize_call_upstream =
  catenate

(** val z_rename_over : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone **)

let z_rename_over ren = function
| ZTop (_, _) -> z_top
| ZMap m ->
  fold_left (fun acc kv -> z_join acc (z_inject (ren (fst kv)) (snd kv))) m
    z_bottom

(** val z_rename_under : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone **)

let z_rename_under ren = function
| ZTop (_, _) -> z_bottom
| ZMap m ->
  fold_left (fun acc kv -> z_link acc (z_inject (ren (fst kv)) (snd kv))) m
    z_bottom

(** val io_rename : (Zarith_shim.z -> Zarith_shim.z) -> inout -> inout **)

let io_rename ren c =
  { over_outputs = (z_rename_over ren c.over_outputs); over_inputs =
    (z_rename_over ren c.over_inputs); under_outputs =
    (z_rename_under ren c.under_outputs); operational_inputs =
    (z_rename_over ren c.operational_inputs) }

(** val io_finalize_call_fixed :
    zone -> (Zarith_shim.z -> Zarith_shim.z) option -> inout -> inout -> inout **)

let io_finalize_call_fixed args_reads ren pre post =
  catenate (catenate pre (effects_assume args_reads))
    (match ren with
     | Some r -> io_rename r post
     | None -> post)

(** val io_entry_state_upstream : inout list -> inout **)

let io_entry_state_upstream inits =
  fold_left catenate inits io_empty

(** val io_entry_state_fixed : inout list -> inout **)

let io_entry_state_fixed _ =
  io_empty

type constant =
| CInt of Zarith_shim.z * Zarith_shim.z
| CReal of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z option
| COther of Zarith_shim.z

type unop =
| UNeg
| UBNot
| ULNot

type binop0 =
| BPlus
| BMinus
| BMult0
| BOtherOp of Zarith_shim.z

type exp =
| EConst of constant
| ELval of lval
| EUnOp of unop * exp
| EBinOp of binop0 * exp * exp
| ECast of Zarith_shim.z * exp
| EAddrOf of lval
| EStartOf of lval
and lval =
| LVar of Zarith_shim.z
| LMem of exp
| LIndex of lval * exp

(** val pow52 : Zarith_shim.z **)

let pow52 =
  Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))

(** val sign_bit64 : Zarith_shim.z **)

let sign_bit64 =
  Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val is_nan_bits : Zarith_shim.z -> bool **)

let is_nan_bits bits =
  (&&)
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
    (negb
      (Zarith_shim.z_eqb
        (Zarith_shim.z_land bits (Zarith_shim.z_sub pow52 Zarith_shim.z_one))
        Zarith_shim.z_zero))

(** val is_zero_bits : Zarith_shim.z -> bool **)

let is_zero_bits bits =
  (||) (Zarith_shim.z_eqb bits Zarith_shim.z_zero)
    (Zarith_shim.z_eqb bits sign_bit64)

(** val float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let float_eq_upstream a b =
  (||) ((&&) (is_zero_bits a) (is_zero_bits b))
    ((&&) (Zarith_shim.z_eqb a b) (negb (is_nan_bits a)))

(** val float_eq_fixed : Zarith_shim.z -> Zarith_shim.z -> bool **)

let float_eq_fixed =
  Zarith_shim.z_eqb

(** val opt_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_eqb a b =
  match a with
  | Some x -> (match b with
               | Some y -> Zarith_shim.z_eqb x y
               | None -> false)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val const_eqb :
    (Zarith_shim.z -> Zarith_shim.z -> bool) -> constant -> constant -> bool **)

let const_eqb feq c1 c2 =
  match c1 with
  | CInt (n1, k1) ->
    (match c2 with
     | CInt (n2, k2) ->
       (&&) (Zarith_shim.z_eqb n1 n2) (Zarith_shim.z_eqb k1 k2)
     | _ -> false)
  | CReal (f1, k1, r1) ->
    (match c2 with
     | CReal (f2, k2, r2) ->
       (&&) ((&&) (feq f1 f2) (Zarith_shim.z_eqb k1 k2)) (opt_eqb r1 r2)
     | _ -> false)
  | COther t1 ->
    (match c2 with
     | COther t2 -> Zarith_shim.z_eqb t1 t2
     | _ -> false)

(** val unop_eqb : unop -> unop -> bool **)

let unop_eqb a b =
  match a with
  | UNeg -> (match b with
             | UNeg -> true
             | _ -> false)
  | UBNot -> (match b with
              | UBNot -> true
              | _ -> false)
  | ULNot -> (match b with
              | ULNot -> true
              | _ -> false)

(** val binop_eqb : binop0 -> binop0 -> bool **)

let binop_eqb a b =
  match a with
  | BPlus -> (match b with
              | BPlus -> true
              | _ -> false)
  | BMinus -> (match b with
               | BMinus -> true
               | _ -> false)
  | BMult0 -> (match b with
               | BMult0 -> true
               | _ -> false)
  | BOtherOp x ->
    (match b with
     | BOtherOp y -> Zarith_shim.z_eqb x y
     | _ -> false)

(** val exp_eqb :
    (Zarith_shim.z -> Zarith_shim.z -> bool) -> exp -> exp -> bool **)

let rec exp_eqb feq e1 e2 =
  match e1 with
  | EConst c1 -> (match e2 with
                  | EConst c2 -> const_eqb feq c1 c2
                  | _ -> false)
  | ELval l1 -> (match e2 with
                 | ELval l2 -> lval_eqb feq l1 l2
                 | _ -> false)
  | EUnOp (o1, a1) ->
    (match e2 with
     | EUnOp (o2, a2) -> (&&) (unop_eqb o1 o2) (exp_eqb feq a1 a2)
     | _ -> false)
  | EBinOp (o1, a1, b1) ->
    (match e2 with
     | EBinOp (o2, a2, b2) ->
       (&&) ((&&) (binop_eqb o1 o2) (exp_eqb feq a1 a2)) (exp_eqb feq b1 b2)
     | _ -> false)
  | ECast (t1, a1) ->
    (match e2 with
     | ECast (t2, a2) -> (&&) (Zarith_shim.z_eqb t1 t2) (exp_eqb feq a1 a2)
     | _ -> false)
  | EAddrOf l1 ->
    (match e2 with
     | EAddrOf l2 -> lval_eqb feq l1 l2
     | _ -> false)
  | EStartOf l1 ->
    (match e2 with
     | EStartOf l2 -> lval_eqb feq l1 l2
     | _ -> false)

(** val lval_eqb :
    (Zarith_shim.z -> Zarith_shim.z -> bool) -> lval -> lval -> bool **)

and lval_eqb feq l1 l2 =
  match l1 with
  | LVar v1 -> (match l2 with
                | LVar v2 -> Zarith_shim.z_eqb v1 v2
                | _ -> false)
  | LMem a1 -> (match l2 with
                | LMem a2 -> exp_eqb feq a1 a2
                | _ -> false)
  | LIndex (x1, a1) ->
    (match l2 with
     | LIndex (x2, a2) -> (&&) (lval_eqb feq x1 x2) (exp_eqb feq a1 a2)
     | _ -> false)

(** val exp_eqb_upstream : exp -> exp -> bool **)

let exp_eqb_upstream =
  exp_eqb float_eq_upstream

(** val exp_eqb_fixed : exp -> exp -> bool **)

let exp_eqb_fixed =
  exp_eqb float_eq_fixed

(** val lval_eqb_upstream : lval -> lval -> bool **)

let lval_eqb_upstream =
  lval_eqb float_eq_upstream

(** val lval_eqb_fixed : lval -> lval -> bool **)

let lval_eqb_fixed =
  lval_eqb float_eq_fixed

(** val hashcons :
    (exp -> exp -> bool) -> exp list -> exp -> exp list * exp **)

let hashcons eqb0 tbl e =
  match find (fun r -> eqb0 r e) tbl with
  | Some r -> (tbl, r)
  | None -> ((app tbl (e :: [])), e)

(** val hashcons_upstream : exp list -> exp -> exp list * exp **)

let hashcons_upstream =
  hashcons exp_eqb_upstream

(** val hashcons_fixed : exp list -> exp -> exp list * exp **)

let hashcons_fixed =
  hashcons exp_eqb_fixed

(** val syntactic_lvalues : exp -> lval list * lval list **)

let rec syntactic_lvalues = function
| EConst _ -> ([], [])
| ELval lv -> ((lv :: []), [])
| EUnOp (_, a) -> syntactic_lvalues a
| EBinOp (_, a, b) ->
  let (r1, a1) = syntactic_lvalues a in
  let (r2, a2) = syntactic_lvalues b in ((app r2 r1), (app a2 a1))
| ECast (_, a) -> syntactic_lvalues a
| EAddrOf lv -> ([], (lv :: []))
| EStartOf lv -> ([], (lv :: []))

type kill_type =
| Modified
| Deleted

(** val replace :
    (lval -> lval -> bool) -> kill_type -> lval -> exp -> exp -> exp option **)

let rec replace leq kind late heir e = match e with
| EConst _ -> Some e
| ELval lv -> Some (if leq lv late then heir else e)
| EUnOp (op, a) ->
  (match replace leq kind late heir a with
   | Some a' -> Some (EUnOp (op, a'))
   | None -> None)
| EBinOp (op, a, b) ->
  (match replace leq kind late heir a with
   | Some a' ->
     (match replace leq kind late heir b with
      | Some b' -> Some (EBinOp (op, a', b'))
      | None -> None)
   | None -> None)
| ECast (t0, a) ->
  (match replace leq kind late heir a with
   | Some a' -> Some (ECast (t0, a'))
   | None -> None)
| EAddrOf lv ->
  (match kind with
   | Modified -> Some e
   | Deleted -> if leq lv late then None else Some e)
| EStartOf lv ->
  (match kind with
   | Modified -> Some e
   | Deleted -> if leq lv late then None else Some e)

(** val replace_upstream : kill_type -> lval -> exp -> exp -> exp option **)

let replace_upstream =
  replace lval_eqb_upstream

(** val replace_fixed : kill_type -> lval -> exp -> exp -> exp option **)

let replace_fixed =
  replace lval_eqb_fixed

(** val api_sign : bool -> bool -> bool -> sign **)

let api_sign pos zero neg =
  { s_pos = pos; s_zero = zero; s_neg = neg }

(** val api_sign_flags : sign -> bool * (bool * bool) **)

let api_sign_flags s =
  (s.s_pos, (s.s_zero, s.s_neg))

(** val api_sign_top : sign **)

let api_sign_top =
  s_top

(** val api_sign_join : sign -> sign -> sign **)

let api_sign_join =
  s_join

(** val api_sign_narrow : sign -> sign -> sign option **)

let api_sign_narrow =
  s_narrow

(** val api_sign_is_included : sign -> sign -> bool **)

let api_sign_is_included =
  s_is_included

(** val api_sign_eqb : sign -> sign -> bool **)

let api_sign_eqb =
  sign_eqb

(** val api_inject_int : Zarith_shim.z -> sign **)

let api_inject_int =
  inject_int

(** val api_neg_unop : sign -> sign **)

let api_neg_unop =
  neg_unop

(** val api_bitwise_not : bool -> Zarith_shim.z -> sign -> sign **)

let api_bitwise_not signed bits v =
  bitwise_not (Some { ir_bits = bits; ir_signed = signed }) v

(** val api_logical_not : sign -> sign **)

let api_logical_not =
  logical_not

(** val api_plus : sign -> sign -> sign **)

let api_plus =
  plus

(** val api_mul : sign -> sign -> sign **)

let api_mul =
  mul

(** val api_cdiv : sign -> sign -> sign **)

let api_cdiv =
  cdiv

(** val api_cmod : sign -> sign -> sign **)

let api_cmod =
  cmod

(** val api_bitwise_and : sign -> sign -> sign **)

let api_bitwise_and =
  bitwise_and

(** val api_bitwise_or : sign -> sign -> sign **)

let api_bitwise_or =
  bitwise_or

(** val api_bitwise_xor : sign -> sign -> sign **)

let api_bitwise_xor =
  bitwise_xor

(** val api_logical_and : sign -> sign -> sign **)

let api_logical_and =
  logical_and

(** val api_logical_or : sign -> sign -> sign **)

let api_logical_or =
  logical_or

(** val binop_of_code : Zarith_shim.z -> binop **)

let binop_of_code c =
  Zarith_shim.z_case
    (fun _ -> BPlusA)
    (fun p ->
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 ->
        Zarith_shim.z_pos_case
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BBOr)
            p2)
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BEq)
            p2)
          (fun _ -> BLt)
          p1)
        (fun p1 ->
        Zarith_shim.z_pos_case
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BBAnd)
            p2)
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun p3 ->
            Zarith_shim.z_pos_case
              (fun _ -> BOther)
              (fun _ -> BOther)
              (fun _ -> BLOr)
              p3)
            (fun _ -> BLe)
            p2)
          (fun _ -> BShiftlt)
          p1)
        (fun _ -> BDiv)
        p0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 ->
        Zarith_shim.z_pos_case
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BBXor)
            p2)
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BGe)
            p2)
          (fun _ -> BShiftrt)
          p1)
        (fun p1 ->
        Zarith_shim.z_pos_case
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun _ -> BOther)
            (fun _ -> BNe)
            p2)
          (fun p2 ->
          Zarith_shim.z_pos_case
            (fun _ -> BOther)
            (fun p3 ->
            Zarith_shim.z_pos_case
              (fun _ -> BOther)
              (fun _ -> BOther)
              (fun _ -> BLAnd)
              p3)
            (fun _ -> BGt)
            p2)
          (fun _ -> BMod)
          p1)
        (fun _ -> BMult)
        p0)
      (fun _ -> BMinusA)
      p)
    (fun _ -> BOther)
    c

(** val api_forward_binop : Zarith_shim.z -> sign -> sign -> sign option **)

let api_forward_binop code a b =
  forward_binop (binop_of_code code) a b

(** val api_math_binop :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_math_binop code x y =
  math_binop (binop_of_code code) x y

(** val api_rewrap_integer : Zarith_shim.z -> bool -> sign -> sign **)

let api_rewrap_integer bits signed v =
  rewrap_integer { ir_bits = bits; ir_signed = signed } v

(** val api_wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_wrap bits signed z0 =
  wrap { ir_bits = bits; ir_signed = signed } z0

(** val api_forward_cast :
    Zarith_shim.z -> bool -> Zarith_shim.z -> bool -> sign -> sign **)

let api_forward_cast sbits ssigned dbits dsigned v =
  forward_cast (TSInt { ir_bits = sbits; ir_signed = ssigned }) (TSInt
    { ir_bits = dbits; ir_signed = dsigned }) v

(** val api_assume_non_zero : sign -> Zarith_shim.z * sign **)

let api_assume_non_zero v =
  match assume_non_zero v with
  | STFalse -> (Zarith_shim.z_zero, v)
  | STUnknown v' -> (Zarith_shim.z_one, v')
  | STTrue -> ((Zarith_shim.z_2p Zarith_shim.z_one), v)

(** val rel_of_code : Zarith_shim.z -> rel **)

let rel_of_code c =
  Zarith_shim.z_case
    (fun _ -> RLt)
    (fun p ->
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun _ -> RNe)
        (fun _ -> RNe)
        (fun _ -> RGe)
        p0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun _ -> RNe)
        (fun p1 ->
        Zarith_shim.z_pos_case
          (fun _ -> RNe)
          (fun _ -> RNe)
          (fun _ -> REq)
          p1)
        (fun _ -> RLe)
        p0)
      (fun _ -> RGt)
      p)
    (fun _ -> RNe)
    c

(** val api_backward_comp_right :
    Zarith_shim.z -> sign -> sign -> sign option option **)

let api_backward_comp_right code left right =
  backward_comp_right (rel_of_code code) left right

(** val api_backward_binop :
    Zarith_shim.z -> sign -> sign -> sign -> (sign option * sign option)
    option **)

let api_backward_binop code left right result =
  backward_binop (binop_of_code code) left right result

(** val api_cmp_value :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_cmp_value code x y =
  cmp_value (rel_of_code code) x y

(** val api_sign_of_ints : Zarith_shim.z list -> sign **)

let api_sign_of_ints =
  set_sign

(** val api_reduce_with_ints : Zarith_shim.z list -> sign -> sign option **)

let api_reduce_with_ints l s =
  s_narrow s (set_sign l)

(** val api_sign_mem : sign -> Zarith_shim.z -> bool **)

let api_sign_mem s z0 =
  if Zarith_shim.z_ltb Zarith_shim.z_zero z0
  then s.s_pos
  else if Zarith_shim.z_eqb z0 Zarith_shim.z_zero then s.s_zero else s.s_neg

(** val api_var_info :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> var_info **)

let api_var_info size typ tracked volatile =
  { vi_size = size; vi_typ = typ; vi_tracked = tracked; vi_volatile =
    volatile }

(** val api_loc_map :
    (Zarith_shim.z * Zarith_shim.z list option) list -> Zarith_shim.z option
    -> sloc **)

let api_loc_map m size =
  { sl_addr = (AMap m); sl_size = size }

(** val api_loc_garbled :
    Zarith_shim.z list -> Zarith_shim.z option -> sloc **)

let api_loc_garbled bs size =
  { sl_addr = (ATopBases bs); sl_size = size }

(** val api_loc_top : Zarith_shim.z option -> sloc **)

let api_loc_top size =
  { sl_addr = ATopAll; sl_size = size }

(** val api_sm_top : sign state **)

let api_sm_top =
  sm_top

(** val api_sm_add :
    env -> sloc -> Zarith_shim.z -> sign -> sign state -> sign state **)

let api_sm_add e l typ v st =
  sm_add sign_vops e l typ v st

(** val api_sm_find : env -> sloc -> Zarith_shim.z -> sign state -> sign **)

let api_sm_find e l typ st =
  sm_find_loc sign_vops e l typ st

(** val api_sm_binding : Zarith_shim.z -> sign state -> sign option **)

let api_sm_binding =
  ZM.find

(** val api_sm_bindings : sign state -> (Zarith_shim.z * sign) list **)

let api_sm_bindings =
  sm_bindings

(** val api_sm_of_list : (Zarith_shim.z * sign) list -> sign state **)

let api_sm_of_list =
  sm_of_list

(** val api_sm_remove_upstream : sloc -> sign state -> sign state option **)

let api_sm_remove_upstream =
  sm_remove_loc

(** val api_sm_remove : sloc -> sign state -> sign state **)

let api_sm_remove =
  sm_remove_loc_fixed

(** val api_sm_remove_variables :
    Zarith_shim.z list -> sign state -> sign state **)

let api_sm_remove_variables =
  sm_remove_variables

(** val api_sm_join : sign state -> sign state -> sign state **)

let api_sm_join a b =
  sm_join sign_vops a b

(** val api_sm_is_included : sign state -> sign state -> bool **)

let api_sm_is_included a b =
  sm_is_included sign_vops a b

(** val api_sm_narrow : sign state -> sign state -> sign state option **)

let api_sm_narrow a b =
  sm_narrow sign_vops a b

(** val api_sm_reuse :
    Zarith_shim.z list -> sign state -> sign state -> sign state **)

let api_sm_reuse =
  sm_reuse

(** val api_sm_start_recursive_call :
    Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state
    -> sign state option **)

let api_sm_start_recursive_call =
  sm_start_recursive_call

(** val api_sm_finalize_recursive_call :
    Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state
    -> sign state -> sign state option **)

let api_sm_finalize_recursive_call =
  sm_finalize_recursive_call

(** val api_zone_bottom : zone **)

let api_zone_bottom =
  z_bottom

(** val api_zone_top : zone **)

let api_zone_top =
  z_top

(** val api_zone_var : Zarith_shim.z -> zone **)

let api_zone_var b =
  z_inject b IItvTop

(** val api_zone_join : zone -> zone -> zone **)

let api_zone_join =
  z_join

(** val api_zone_mem_base : Zarith_shim.z -> zone -> bool **)

let api_zone_mem_base =
  z_mem_base

(** val api_zone_is_included : zone -> zone -> bool **)

let api_zone_is_included =
  z_is_included

(** val api_io : zone -> zone -> zone -> zone -> inout **)

let api_io oo oi uo opi =
  { over_outputs = oo; over_inputs = oi; under_outputs = uo;
    operational_inputs = opi }

(** val api_io_view : inout -> zone * (zone * (zone * zone)) **)

let api_io_view c =
  (c.over_outputs, (c.over_inputs, (c.under_outputs, c.operational_inputs)))

(** val api_io_empty : inout **)

let api_io_empty =
  io_empty

(** val api_io_top : inout **)

let api_io_top =
  io_top

(** val api_io_join : inout -> inout -> inout **)

let api_io_join =
  io_join

(** val api_io_narrow : inout -> inout -> inout **)

let api_io_narrow =
  io_narrow

(** val api_io_is_included : inout -> inout -> bool **)

let api_io_is_included =
  io_is_included

(** val api_catenate : inout -> inout -> inout **)

let api_catenate =
  catenate

(** val api_io_assign : zone -> zone -> bool -> inout -> inout **)

let api_io_assign =
  io_assign

(** val api_io_assume : zone -> inout -> inout **)

let api_io_assume =
  io_assume

(** val api_io_remove_variables : Zarith_shim.z list -> inout -> inout **)

let api_io_remove_variables =
  io_remove_variables

(** val api_io_finalize_call_upstream : inout -> inout -> inout **)

let api_io_finalize_call_upstream =
  io_finalize_call_upstream

(** val api_io_finalize_call :
    zone -> (Zarith_shim.z * Zarith_shim.z) list -> inout -> inout -> inout **)

let api_io_finalize_call args sub0 pre post =
  io_finalize_call_fixed args
    (match sub0 with
     | [] -> None
     | _ :: _ -> Some (subst_key sub0))
    pre post

(** val api_io_entry_state_upstream : inout list -> inout **)

let api_io_entry_state_upstream =
  io_entry_state_upstream

(** val api_io_entry_state : inout list -> inout **)

let api_io_entry_state =
  io_entry_state_fixed

(** val api_ecint : Zarith_shim.z -> Zarith_shim.z -> exp **)

let api_ecint n0 ik =
  EConst (CInt (n0, ik))

(** val api_ecreal :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> exp **)

let api_ecreal bits fk repr =
  EConst (CReal (bits, fk, repr))

(** val api_evar : Zarith_shim.z -> exp **)

let api_evar v =
  ELval (LVar v)

(** val api_emul : exp -> exp -> exp **)

let api_emul a b =
  EBinOp (BMult0, a, b)

(** val api_eplus : exp -> exp -> exp **)

let api_eplus a b =
  EBinOp (BPlus, a, b)

(** val api_eaddrof_var : Zarith_shim.z -> exp **)

let api_eaddrof_var v =
  EAddrOf (LVar v)

(** val api_eindex_var : Zarith_shim.z -> exp -> exp **)

let api_eindex_var a i =
  ELval (LIndex ((LVar a), i))

(** val api_float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_float_eq_upstream =
  float_eq_upstream

(** val api_exp_eqb_upstream : exp -> exp -> bool **)

let api_exp_eqb_upstream =
  exp_eqb_upstream

(** val api_exp_eqb : exp -> exp -> bool **)

let api_exp_eqb =
  exp_eqb_fixed

(** val api_hashcons_upstream : exp list -> exp -> exp list * exp **)

let api_hashcons_upstream =
  hashcons_upstream

(** val api_hashcons : exp list -> exp -> exp list * exp **)

let api_hashcons =
  hashcons_fixed

(** val api_replace_upstream :
    bool -> Zarith_shim.z -> exp -> exp -> exp option **)

let api_replace_upstream deleted late_var heir e =
  replace_upstream (if deleted then Deleted else Modified) (LVar late_var)
    heir e

(** val api_replace : bool -> Zarith_shim.z -> exp -> exp -> exp option **)

let api_replace deleted late_var heir e =
  replace_fixed (if deleted then Deleted else Modified) (LVar late_var) heir e

(** val api_syntactic_read_count : exp -> int **)

let api_syntactic_read_count e =
  length (fst (syntactic_lvalues e))

(** val api_syntactic_addr_count : exp -> int **)

let api_syntactic_addr_count e =
  length (snd (syntactic_lvalues e))
