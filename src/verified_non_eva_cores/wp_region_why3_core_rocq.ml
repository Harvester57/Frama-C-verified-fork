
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



(** val mul : int -> int -> int **)

let rec mul n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun p -> (+) m (mul p m))
    n0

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
  (** val pred_N : Zarith_shim.z -> Zarith_shim.z **)

  let pred_N x =
    Zarith_shim.z_pos_case
      (fun p -> (Zarith_shim.z_2p p))
      (fun p -> (Zarith_shim.z_pred_double p))
      (fun _ -> Zarith_shim.z_zero)
      x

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
  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat z0 =
    Zarith_shim.z_case
      (fun _ -> 0)
      (fun p -> Pos.to_nat p)
      (fun _ -> 0)
      z0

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

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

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

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

(** val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list **)

let rec combine l l' =
  match l with
  | [] -> []
  | x :: tl ->
    (match l' with
     | [] -> []
     | y :: tl' -> (x, y) :: (combine tl tl'))

(** val max_uint : Zarith_shim.z -> Zarith_shim.z **)

let max_uint w =
  Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w

(** val max_sint : Zarith_shim.z -> Zarith_shim.z **)

let max_sint w =
  Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
    (Zarith_shim.z_sub w Zarith_shim.z_one)

(** val to_uintw : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uintw w x =
  Zarith_shim.z_fmod x (max_uint w)

(** val to_sintw : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_sintw w x =
  Zarith_shim.z_sub
    (Zarith_shim.z_fmod (Zarith_shim.z_add x (max_sint w)) (max_uint w))
    (max_sint w)

(** val cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let cdiv =
  Zarith_shim.z_quot

(** val cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let cmod =
  Zarith_shim.z_rem

(** val land0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let land0 =
  Zarith_shim.z_land

(** val lor0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let lor0 =
  Zarith_shim.z_lor

(** val lxor0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let lxor0 =
  Zarith_shim.z_lxor

(** val lnot : Zarith_shim.z -> Zarith_shim.z **)

let lnot x =
  Zarith_shim.z_sub (Zarith_shim.z_opp x) Zarith_shim.z_one

(** val lsl0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let lsl0 =
  Zarith_shim.z_shiftl

(** val lsr0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let lsr0 =
  Zarith_shim.z_shiftr

type addr = { base : Zarith_shim.z; offset : Zarith_shim.z }

type malloc = Zarith_shim.z -> Zarith_shim.z

(** val separatedb :
    addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool **)

let separatedb p lp q lq =
  (||)
    ((||)
      ((||)
        ((||) (Zarith_shim.z_leb lp Zarith_shim.z_zero)
          (Zarith_shim.z_leb lq Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb p.base q.base)))
      (Zarith_shim.z_leb (Zarith_shim.z_add q.offset lq) p.offset))
    (Zarith_shim.z_leb (Zarith_shim.z_add p.offset lp) q.offset)

(** val includedb : addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool **)

let includedb p lp q lq =
  (||) (negb (Zarith_shim.z_gtb lp Zarith_shim.z_zero))
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_geb lq Zarith_shim.z_zero)
          (Zarith_shim.z_eqb p.base q.base))
        (Zarith_shim.z_leb q.offset p.offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.offset lp)
        (Zarith_shim.z_add q.offset lq)))

(** val valid_rwb : malloc -> addr -> Zarith_shim.z -> bool **)

let valid_rwb m p n0 =
  (||) (negb (Zarith_shim.z_gtb n0 Zarith_shim.z_zero))
    ((&&)
      ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero p.base)
        (Zarith_shim.z_leb Zarith_shim.z_zero p.offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.offset n0) (m p.base)))

(** val zz : Zarith_shim.z -> int **)

let zz z0 =
  Z.to_nat
    (if Zarith_shim.z_leb Zarith_shim.z_zero z0
     then Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) z0
     else Zarith_shim.z_sub
            (Zarith_shim.z_mul (Zarith_shim.z_opp (Zarith_shim.z_2p
              Zarith_shim.z_one)) z0)
            Zarith_shim.z_one)

(** val decode_le : Zarith_shim.z list -> Zarith_shim.z **)

let rec decode_le = function
| [] -> Zarith_shim.z_zero
| b :: tl ->
  Zarith_shim.z_add b
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))) (decode_le tl))

(** val encode_le : int -> Zarith_shim.z -> Zarith_shim.z list **)

let rec encode_le n0 v =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k ->
    (Zarith_shim.z_rem v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))))))) :: (encode_le k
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

type block = Zarith_shim.z -> Zarith_shim.z

(** val bset : block -> Zarith_shim.z -> Zarith_shim.z -> block **)

let bset b o v i =
  if Zarith_shim.z_eqb i o then v else b i

(** val to_seq_n : block -> Zarith_shim.z -> int -> Zarith_shim.z list **)

let rec to_seq_n a b n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k ->
    (a b) :: (to_seq_n a (Zarith_shim.z_add b Zarith_shim.z_one) k))
    n0

(** val to_seq :
    block -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let to_seq a b e =
  to_seq_n a b (Z.to_nat (Zarith_shim.z_sub e b))

(** val bwrite_seq : block -> Zarith_shim.z -> Zarith_shim.z list -> block **)

let rec bwrite_seq b o = function
| [] -> b
| h :: tl ->
  bset (bwrite_seq b (Zarith_shim.z_add o Zarith_shim.z_one) tl) o h

type memory = Zarith_shim.z -> block

(** val mset : memory -> Zarith_shim.z -> block -> memory **)

let mset m k b i =
  if Zarith_shim.z_eqb i k then b else m i

(** val memcpy_upstream :
    memory -> addr -> memory -> addr -> Zarith_shim.z -> memory **)

let memcpy_upstream mt pt0 ms ps size =
  mset mt pt0.base
    (bwrite_seq (mt pt0.base) pt0.offset (to_seq (ms ps.base) ps.offset size))

(** val memcpy_fixed :
    memory -> addr -> memory -> addr -> Zarith_shim.z -> memory **)

let memcpy_fixed mt pt0 ms ps size =
  mset mt pt0.base
    (bwrite_seq (mt pt0.base) pt0.offset
      (to_seq (ms ps.base) ps.offset (Zarith_shim.z_add ps.offset size)))

(** val repeat_n : 'a1 list -> int -> 'a1 list **)

let rec repeat_n xs n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> app xs (repeat_n xs k))
    n0

(** val vrepeat : 'a1 list -> Zarith_shim.z -> 'a1 list **)

let vrepeat xs n0 =
  repeat_n xs (Z.to_nat n0)

(** val vnth : 'a1 -> 'a1 list -> Zarith_shim.z -> 'a1 **)

let vnth dflt l n0 =
  nth (Z.to_nat n0) l dflt

type vset =
| VEmpty
| VSingle of Zarith_shim.z
| VRange of Zarith_shim.z * Zarith_shim.z
| VRangeSup of Zarith_shim.z
| VRangeInf of Zarith_shim.z
| VAll
| VUnion of vset * vset
| VInter of vset * vset

type cell = int

type value =
| VPtr of cell
| VInt of Zarith_shim.z

type pexp =
| EAddr of cell
| ERead of cell
| EDeref of cell
| ERoundTrip of pexp
| EInt of Zarith_shim.z

type stmt =
| SAssign of cell * pexp
| SStore of cell * pexp
| SCopy of cell list * cell list
| SByteCopy of cell * cell

type state = cell -> value

(** val upd : state -> cell -> value -> state **)

let upd st c v d =
  if (=) d c then v else st d

(** val eval : state -> pexp -> value **)

let rec eval st = function
| EAddr c -> VPtr c
| ERead c -> st c
| EDeref c ->
  (match st c with
   | VPtr d -> st d
   | VInt _ -> VInt Zarith_shim.z_zero)
| ERoundTrip e' -> eval st e'
| EInt z0 -> VInt z0

(** val copy : state -> state -> cell list -> cell list -> state **)

let rec copy st0 st dst src =
  match dst with
  | [] -> st
  | d :: dl ->
    (match src with
     | [] -> st
     | s :: sl -> copy st0 (upd st d (st0 s)) dl sl)

(** val exec_stmt : state -> stmt -> state **)

let exec_stmt st = function
| SAssign (c, e) -> upd st c (eval st e)
| SStore (c, e) ->
  (match st c with
   | VPtr d -> upd st d (eval st e)
   | VInt _ -> st)
| SCopy (dst, src) -> copy st st dst src
| SByteCopy (dst, src) -> upd st dst (st src)

(** val exec : state -> stmt list -> state **)

let exec st p =
  fold_left exec_stmt p st

type node = int

type sol = { rg : (cell -> node); pt : (node -> node) }

(** val enode : sol -> pexp -> node option **)

let rec enode s = function
| EAddr c -> Some (s.rg c)
| ERead c -> Some (s.pt (s.rg c))
| EDeref c -> Some (s.pt (s.pt (s.rg c)))
| ERoundTrip e' -> enode s e'
| EInt _ -> None

(** val oeqb : node -> node option -> bool **)

let oeqb a = function
| Some n0 -> (=) a n0
| None -> true

(** val sat_copyb : sol -> cell list -> cell list -> bool **)

let rec sat_copyb s dst src =
  match dst with
  | [] -> true
  | d :: dl ->
    (match src with
     | [] -> true
     | c :: cl ->
       (&&) ((=) (s.pt (s.rg d)) (s.pt (s.rg c))) (sat_copyb s dl cl))

(** val sat_stmtb : sol -> stmt -> bool **)

let sat_stmtb s = function
| SAssign (c, e) -> oeqb (s.pt (s.rg c)) (enode s e)
| SStore (c, e) -> oeqb (s.pt (s.pt (s.rg c))) (enode s e)
| SCopy (dst, src) -> sat_copyb s dst src
| SByteCopy (dst, src) -> (=) (s.pt (s.rg dst)) (s.pt (s.rg src))

(** val checkb : sol -> stmt list -> bool **)

let checkb s p =
  forallb (sat_stmtb s) p

(** val max_cell_exp : pexp -> int **)

let rec max_cell_exp = function
| EAddr c -> Stdlib.succ c
| ERead c -> Stdlib.succ c
| EDeref c -> Stdlib.succ c
| ERoundTrip e' -> max_cell_exp e'
| EInt _ -> 0

(** val max_cell_stmt : stmt -> int **)

let max_cell_stmt = function
| SAssign (c, e) -> Nat.max (Stdlib.succ c) (max_cell_exp e)
| SStore (c, e) -> Nat.max (Stdlib.succ c) (max_cell_exp e)
| SCopy (dst, src) ->
  Nat.max (fold_left (fun acc x -> Nat.max acc (Stdlib.succ x)) dst 0)
    (fold_left (fun acc x -> Nat.max acc (Stdlib.succ x)) src 0)
| SByteCopy (dst, src) -> Nat.max (Stdlib.succ dst) (Stdlib.succ src)

(** val max_cell_prog : stmt list -> int **)

let max_cell_prog p =
  fold_left (fun acc t -> Nat.max acc (max_cell_stmt t)) p 0

type ufs = { uf_rep : (node -> node); uf_pt : (node -> node option);
             uf_next : node }

(** val uf_merge : ufs -> node -> node -> ufs **)

let uf_merge u a b =
  let ra = u.uf_rep a in
  let rb = u.uf_rep b in
  { uf_rep = (fun x -> let r = u.uf_rep x in if (=) r ra then rb else r);
  uf_pt = (fun x ->
  if (=) x rb
  then (match u.uf_pt rb with
        | Some p -> Some p
        | None -> u.uf_pt ra)
  else u.uf_pt x); uf_next = u.uf_next }

(** val uf_union : int -> ufs -> node -> node -> ufs **)

let rec uf_union fuel u a b =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> u)
    (fun f ->
    let ra = u.uf_rep a in
    let rb = u.uf_rep b in
    if (=) ra rb
    then u
    else let pa = u.uf_pt ra in
         let pb = u.uf_pt rb in
         let u1 = uf_merge u ra rb in
         (match pa with
          | Some x -> (match pb with
                       | Some y -> uf_union f u1 x y
                       | None -> u1)
          | None -> u1))
    fuel

(** val uf_pointee : ufs -> node -> ufs * node **)

let uf_pointee u a =
  let ra = u.uf_rep a in
  (match u.uf_pt ra with
   | Some p -> (u, (u.uf_rep p))
   | None ->
     let n0 = u.uf_next in
     ({ uf_rep = u.uf_rep; uf_pt = (fun x ->
     if (=) x ra then Some n0 else u.uf_pt x); uf_next = (Stdlib.succ n0) },
     n0))

(** val uf_enode : ufs -> pexp -> ufs * node option **)

let rec uf_enode u = function
| EAddr c -> (u, (Some c))
| ERead c -> let (u1, n0) = uf_pointee u c in (u1, (Some n0))
| EDeref c ->
  let (u1, n0) = uf_pointee u c in
  let (u2, m) = uf_pointee u1 n0 in (u2, (Some m))
| ERoundTrip e' -> uf_enode u e'
| EInt _ -> (u, None)

(** val uf_stmt : int -> ufs -> stmt -> ufs **)

let uf_stmt fuel u = function
| SAssign (c, e) ->
  let (u1, n0) = uf_pointee u c in
  let (u2, m) = uf_enode u1 e in
  (match m with
   | Some k -> uf_union fuel u2 n0 k
   | None -> u2)
| SStore (c, e) ->
  let (u1, n0) = uf_pointee u c in
  let (u2, n2) = uf_pointee u1 n0 in
  let (u3, m) = uf_enode u2 e in
  (match m with
   | Some k -> uf_union fuel u3 n2 k
   | None -> u3)
| SCopy (dst, src) ->
  fold_left (fun u0 dc ->
    let (u1, n0) = uf_pointee u0 (fst dc) in
    let (u2, m) = uf_pointee u1 (snd dc) in uf_union fuel u2 n0 m)
    (combine dst src) u
| SByteCopy (dst, src) ->
  let (u1, n0) = uf_pointee u dst in
  let (u2, m) = uf_pointee u1 src in uf_union fuel u2 n0 m

(** val uf_sol : ufs -> sol **)

let uf_sol u =
  { rg = (fun c -> u.uf_rep c); pt = (fun n0 ->
    match u.uf_pt (u.uf_rep n0) with
    | Some p -> u.uf_rep p
    | None -> u.uf_next) }

(** val solve_raw : int -> int -> int -> stmt list -> ufs **)

let solve_raw ncells fuel rounds p =
  let base0 = Nat.max ncells (max_cell_prog p) in
  let u0 = { uf_rep = (fun x -> x); uf_pt = (fun _ -> None); uf_next = base0 }
  in
  let rec iter0 r u =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> u)
      (fun r' -> iter0 r' (fold_left (uf_stmt fuel) p u))
      r
  in iter0 rounds u0

(** val solve : int -> stmt list -> sol option **)

let solve ncells p =
  let base0 = Nat.max ncells (max_cell_prog p) in
  let fuel = Stdlib.succ
    ((+) base0
      (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))
        (length p)))
  in
  let s =
    uf_sol
      (solve_raw base0
        (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))) fuel)
        (Stdlib.succ (length p)) p)
  in
  if checkb s p then Some s else None

type rgraph = { parents : (int -> int list); depth : (int -> int) }

(** val incl_search :
    (int -> int -> bool) -> rgraph -> int -> int -> int -> bool **)

let rec incl_search prune g fuel t n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> false)
    (fun f ->
    if (=) n0 t
    then true
    else if prune (g.depth n0) (g.depth t)
         then existsb (incl_search prune g f t) (g.parents n0)
         else false)
    fuel

(** val prune_upstream : int -> int -> bool **)

let prune_upstream =
  Nat.leb

(** val prune_fixed : int -> int -> bool **)

let prune_fixed d dt =
  Nat.leb dt d

(** val included_upstream : rgraph -> int -> int -> bool **)

let included_upstream g s t =
  incl_search prune_upstream g (Stdlib.succ (g.depth s)) t s

(** val included_fixed : rgraph -> int -> int -> bool **)

let included_fixed g s t =
  incl_search prune_fixed g (Stdlib.succ (g.depth s)) t s

(** val separated_r :
    (rgraph -> int -> int -> bool) -> rgraph -> int -> int -> bool **)

let separated_r incl g r1 r2 =
  (&&) (negb (incl g r1 r2)) (negb (incl g r2 r1))

(** val drop_region_upstream : stmt list -> stmt list **)

let rec drop_region_upstream = function
| [] -> []
| t :: tl ->
  (match t with
   | SAssign (_, e) ->
     (match e with
      | ERoundTrip _ -> drop_region_upstream tl
      | _ -> t :: (drop_region_upstream tl))
   | SStore (_, e) ->
     (match e with
      | ERoundTrip _ -> drop_region_upstream tl
      | _ -> t :: (drop_region_upstream tl))
   | SCopy (_, _) -> t :: (drop_region_upstream tl)
   | SByteCopy (_, _) -> drop_region_upstream tl)

(** val init_stmts : (cell * pexp) list -> stmt list **)

let init_stmts inits =
  map (fun ce -> SAssign ((fst ce), (snd ce))) inits

(** val abs_upstream : cell -> cell list -> stmt list **)

let abs_upstream _ _ =
  []

(** val abs_fixed : cell -> cell list -> stmt list **)

let abs_fixed c taken =
  map (fun d -> SAssign (c, (EAddr d))) taken

(** val sep_memval_upstream :
    addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool **)

let sep_memval_upstream p lp q lq =
  (&&) (Zarith_shim.z_eqb p.base q.base)
    ((||) (Zarith_shim.z_leb (Zarith_shim.z_add q.offset lq) p.offset)
      (Zarith_shim.z_leb (Zarith_shim.z_add p.offset lp) q.offset))

(** val sep_memval_range_upstream :
    addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool **)

let sep_memval_range_upstream p lp q lq =
  (||)
    ((||)
      ((||)
        ((||) (Zarith_shim.z_leb lp Zarith_shim.z_zero)
          (Zarith_shim.z_leb lq Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb p.base q.base)))
      (Zarith_shim.z_ltb (Zarith_shim.z_add q.offset lq) p.offset))
    (Zarith_shim.z_ltb (Zarith_shim.z_add p.offset lp) q.offset)

(** val memval_init_upstream :
    (Zarith_shim.z * Zarith_shim.z) list -> addr -> bool **)

let memval_init_upstream _ _ =
  true

(** val memval_init_fixed :
    (Zarith_shim.z * Zarith_shim.z) list -> addr -> bool **)

let memval_init_fixed inited p =
  existsb (fun bo ->
    (&&) (Zarith_shim.z_eqb (fst bo) p.base)
      (Zarith_shim.z_eqb (snd bo) p.offset))
    inited

type base_validity =
| BEmpty
| BInvalid
| BKnown of Zarith_shim.z * Zarith_shim.z

(** val vset_of_validity_upstream : base_validity -> vset **)

let vset_of_validity_upstream = function
| BEmpty -> VEmpty
| BInvalid -> VSingle Zarith_shim.z_zero
| BKnown (lo, hi) -> VRange (lo, hi)

(** val vset_of_validity_fixed : base_validity -> vset **)

let vset_of_validity_fixed = function
| BKnown (lo, hi) -> VRange (lo, hi)
| _ -> VEmpty

(** val valid_base_offset :
    (base_validity -> vset) -> base_validity -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let valid_base_offset vs_of v ofs len =
  if Zarith_shim.z_leb len Zarith_shim.z_zero
  then true
  else (match vs_of v with
        | VSingle x ->
          (&&) (Zarith_shim.z_eqb ofs x)
            (Zarith_shim.z_eqb len Zarith_shim.z_one)
        | VRange (lo, hi) ->
          (&&) (Zarith_shim.z_leb lo ofs)
            (Zarith_shim.z_leb
              (Zarith_shim.z_sub (Zarith_shim.z_add ofs len)
                Zarith_shim.z_one)
              hi)
        | VRangeSup hi ->
          Zarith_shim.z_leb
            (Zarith_shim.z_sub (Zarith_shim.z_add ofs len) Zarith_shim.z_one)
            hi
        | VRangeInf lo -> Zarith_shim.z_leb lo ofs
        | VAll -> true
        | _ -> false)

type rinput =
| RIntToPtr
| RField of Zarith_shim.z * Zarith_shim.z
| RIncompleteArray
| RPlain of Zarith_shim.z * Zarith_shim.z

type rlayout =
| RLRange of Zarith_shim.z * Zarith_shim.z
| RLUnbounded
| RLUnknownPtr

(** val region_node_upstream : rinput -> rlayout option **)

let region_node_upstream = function
| RField (off, len) ->
  if Zarith_shim.z_leb len Zarith_shim.z_zero
  then None
  else Some (RLRange (off,
         (Zarith_shim.z_sub (Zarith_shim.z_add off len) Zarith_shim.z_one)))
| RPlain (off, len) ->
  if Zarith_shim.z_leb len Zarith_shim.z_zero
  then Some RLUnbounded
  else Some (RLRange (off,
         (Zarith_shim.z_sub (Zarith_shim.z_add off len) Zarith_shim.z_one)))
| _ -> None

(** val region_node_fixed : rinput -> rlayout option **)

let region_node_fixed = function
| RIntToPtr -> Some RLUnknownPtr
| RField (off, len) ->
  if Zarith_shim.z_leb len Zarith_shim.z_zero
  then Some RLUnbounded
  else Some (RLRange (off,
         (Zarith_shim.z_sub (Zarith_shim.z_add off len) Zarith_shim.z_one)))
| RIncompleteArray -> Some RLUnbounded
| RPlain (off, len) ->
  if Zarith_shim.z_leb len Zarith_shim.z_zero
  then Some RLUnbounded
  else Some (RLRange (off,
         (Zarith_shim.z_sub (Zarith_shim.z_add off len) Zarith_shim.z_one)))

type rstep =
| RS
| RI

type robj =
| OInt
| OArray of robj
| OPtr of robj

(** val obj_of_path_upstream : robj -> rstep list -> robj option **)

let rec obj_of_path_upstream o = function
| [] -> Some o
| r :: tl ->
  (match r with
   | RS -> (match o with
            | OPtr t -> obj_of_path_upstream t tl
            | _ -> None)
   | RI -> (match o with
            | OArray t -> obj_of_path_upstream t tl
            | _ -> None))

(** val obj_of_path_fixed : robj -> rstep list -> robj option **)

let rec obj_of_path_fixed o = function
| [] -> Some o
| r :: tl ->
  (match r with
   | RS -> (match o with
            | OPtr t -> obj_of_path_fixed t tl
            | _ -> None)
   | RI ->
     (match o with
      | OArray t -> obj_of_path_fixed t tl
      | _ -> obj_of_path_fixed o tl))

(** val may_alias : sol -> cell -> cell -> bool **)

let may_alias s p q =
  (=) (s.pt (s.rg p)) (s.pt (s.rg q))

(** val st_zero : state **)

let st_zero _ =
  VInt Zarith_shim.z_zero

type ctype =
| TPrim of Zarith_shim.z
| TStruct of ((int * Zarith_shim.z) * ctype) list
| TUnion of (int * ctype) list

type lval = { lbase : int; lview : ctype option; lfields : int list }

(** val find_struct_field :
    int -> ((int * Zarith_shim.z) * ctype) list -> (Zarith_shim.z * ctype)
    option **)

let rec find_struct_field f = function
| [] -> None
| p :: tl ->
  let (p0, ft) = p in
  let (fid, ofs) = p0 in
  if (=) fid f then Some (ofs, ft) else find_struct_field f tl

(** val find_union_field : int -> (int * ctype) list -> ctype option **)

let rec find_union_field f = function
| [] -> None
| p :: tl ->
  let (fid, ft) = p in if (=) fid f then Some ft else find_union_field f tl

(** val eval_fields : ctype -> int list -> Zarith_shim.z option **)

let rec eval_fields t = function
| [] -> Some Zarith_shim.z_zero
| f :: tl ->
  (match t with
   | TPrim _ -> None
   | TStruct fs ->
     (match find_struct_field f fs with
      | Some p ->
        let (ofs, ft) = p in
        (match eval_fields ft tl with
         | Some rest -> Some (Zarith_shim.z_add ofs rest)
         | None -> None)
      | None -> None)
   | TUnion fs ->
     (match find_union_field f fs with
      | Some ft -> eval_fields ft tl
      | None -> None))

(** val lval_cell : (int -> ctype) -> lval -> (int * Zarith_shim.z) option **)

let lval_cell ty_of lv =
  let root_ty = match lv.lview with
                | Some vt -> vt
                | None -> ty_of lv.lbase in
  (match eval_fields root_ty lv.lfields with
   | Some ofs -> Some (lv.lbase, ofs)
   | None -> None)

(** val vertex_of_cell : (int * Zarith_shim.z) -> int * int **)

let vertex_of_cell c =
  ((fst c), (zz (snd c)))

(** val vertex_of_lval_fixed :
    (int -> ctype) -> lval -> (int * int) option **)

let vertex_of_lval_fixed ty_of lv =
  match lval_cell ty_of lv with
  | Some c -> Some (vertex_of_cell c)
  | None -> None

(** val vertex_of_lval_upstream :
    (int -> ctype) -> lval -> (int * int list) option **)

let vertex_of_lval_upstream _ lv =
  Some (lv.lbase, lv.lfields)

(** val inst_upstream : (int -> int) -> (int -> int) -> int -> int **)

let inst_upstream _ _ v =
  (+) (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
    v

(** val inst_fixed_on :
    int list -> (int -> int) -> (int -> int) -> int -> int **)

let inst_fixed_on globals sv cv v =
  match find (fun g -> (=) (sv g) v) globals with
  | Some g -> cv g
  | None ->
    (+) (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
      v

type astate = int -> int -> int

(** val depth_ok : int list -> astate -> astate -> int -> bool **)

let depth_ok vars s s' d =
  forallb (fun v1 ->
    forallb (fun v2 ->
      (||) (negb ((=) (s v1 d) (s v2 d))) ((=) (s' v1 d) (s' v2 d))) vars)
    vars

(** val incl_upstream : int list -> int -> astate -> astate -> bool **)

let incl_upstream vars _ s s' =
  (&&) (depth_ok vars s s' 0) (depth_ok vars s s' (Stdlib.succ 0))

(** val astate_of_list : ((int * int) * int) list -> astate **)

let astate_of_list tbl v d =
  match find (fun e -> (&&) ((=) (fst (fst e)) v) ((=) (snd (fst e)) d)) tbl with
  | Some e -> snd e
  | None -> v

(** val bind_targets_upstream : int -> int list -> int list option **)

let bind_targets_upstream nargs arities =
  if forallb ((=) nargs) arities then Some arities else None

(** val bind_targets_fixed : int -> int list -> int list option **)

let bind_targets_fixed nargs arities =
  Some (filter ((=) nargs) arities)

type edge_label =
| ELPtr
| ELField of int

(** val is_field_edge : (edge_label * int) -> bool **)

let is_field_edge e =
  match fst e with
  | ELPtr -> false
  | ELField _ -> true

(** val find_field_dst : int -> (edge_label * int) list -> int option **)

let find_field_dst f edges =
  match find (fun e ->
          match fst e with
          | ELPtr -> false
          | ELField f' -> (=) f f') edges with
  | Some p -> let (_, dst) = p in Some dst
  | None -> None

(** val fsucc_opt_upstream :
    (edge_label * int) list -> int -> int option option **)

let fsucc_opt_upstream edges f =
  if forallb is_field_edge edges then Some (find_field_dst f edges) else None

(** val fsucc_opt_fixed :
    (edge_label * int) list -> int -> int option option **)

let fsucc_opt_fixed edges f =
  Some (find_field_dst f edges)

type mem_exp =
| MLval of int
| MRef of int
| MConstAddr of Zarith_shim.z

(** val lhost_mem_upstream : int -> mem_exp -> int option **)

let lhost_mem_upstream _ = function
| MLval v -> Some v
| MRef v -> Some v
| MConstAddr _ -> None

(** val lhost_mem_fixed : int -> mem_exp -> int option **)

let lhost_mem_fixed fallback = function
| MLval v -> Some v
| MRef v -> Some v
| MConstAddr _ -> Some fallback

(** val edge_label_eqb : edge_label -> edge_label -> bool **)

let edge_label_eqb l1 l2 =
  match l1 with
  | ELPtr -> (match l2 with
              | ELPtr -> true
              | ELField _ -> false)
  | ELField f1 -> (match l2 with
                   | ELPtr -> false
                   | ELField f2 -> (=) f1 f2)

type alias_graph = { ag_varmap : (int * int) list;
                     ag_vmap : (int * int list) list;
                     ag_edges : (int * (edge_label * int) list) list }

(** val assoc_nat : int -> (int * 'a1) list -> 'a1 option **)

let rec assoc_nat k = function
| [] -> None
| p :: tl -> let (k', v) = p in if (=) k' k then Some v else assoc_nat k tl

(** val assoc_edge : edge_label -> (edge_label * int) list -> int option **)

let rec assoc_edge lbl = function
| [] -> None
| p :: tl ->
  let (lbl', dst) = p in
  if edge_label_eqb lbl' lbl then Some dst else assoc_edge lbl tl

(** val ag_vmap_of : alias_graph -> int -> int list **)

let ag_vmap_of g v =
  match assoc_nat v g.ag_vmap with
  | Some vs -> vs
  | None -> []

(** val ag_succs_of : alias_graph -> int -> (edge_label * int) list **)

let ag_succs_of g v =
  match assoc_nat v g.ag_edges with
  | Some es -> es
  | None -> []

(** val nat_mem : int -> int list -> bool **)

let nat_mem x l =
  existsb ((=) x) l

(** val nat_subset : int list -> int list -> bool **)

let nat_subset xs ys =
  forallb (fun x -> nat_mem x ys) xs

(** val build_roots :
    (int * int) list -> (int * int) list -> (int * int) list option **)

let rec build_roots vm vm' =
  match vm with
  | [] -> Some []
  | p :: tl ->
    let (var, v) = p in
    (match assoc_nat var vm' with
     | Some v' ->
       (match build_roots tl vm' with
        | Some rest -> Some ((v, v') :: rest)
        | None -> None)
     | None -> None)

(** val match_edges :
    (edge_label * int) list -> (edge_label * int) list -> (int * int) list ->
    (int * int) list option **)

let rec match_edges es es' acc =
  match es with
  | [] -> Some acc
  | p :: tl ->
    let (lbl, succ) = p in
    (match assoc_edge lbl es' with
     | Some succ' -> match_edges tl es' ((succ, succ') :: acc)
     | None -> None)

(** val graph_incl_wl :
    int -> alias_graph -> alias_graph -> (int * int) list -> (int * int) list
    -> (int * int) list option **)

let rec graph_incl_wl fuel s s' phi = function
| [] -> Some phi
| p :: ws ->
  let (v, v') = p in
  ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
     (fun _ -> None)
     (fun fuel' ->
     match assoc_nat v phi with
     | Some prev ->
       if (=) prev v' then graph_incl_wl fuel' s s' phi ws else None
     | None ->
       if nat_subset (ag_vmap_of s v) (ag_vmap_of s' v')
       then (match match_edges (ag_succs_of s v) (ag_succs_of s' v') ws with
             | Some ws' -> graph_incl_wl fuel' s s' ((v, v') :: phi) ws'
             | None -> None)
       else None)
     fuel)

(** val total_edges : (int * (edge_label * int) list) list -> int **)

let rec total_edges = function
| [] -> 0
| p :: tl -> let (_, es) = p in (+) (length es) (total_edges tl)

(** val graph_incl_phi :
    alias_graph -> alias_graph -> (int * int) list option **)

let graph_incl_phi s s' =
  match build_roots s.ag_varmap s'.ag_varmap with
  | Some roots ->
    graph_incl_wl ((+) (length roots) (total_edges s.ag_edges)) s s' [] roots
  | None -> None

(** val graph_incl : alias_graph -> alias_graph -> bool **)

let graph_incl s s' =
  match graph_incl_phi s s' with
  | Some _ -> true
  | None -> false

(** val api_to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_uint =
  to_uintw

(** val api_to_sint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_sint =
  to_sintw

(** val api_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_cdiv =
  cdiv

(** val api_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_cmod =
  cmod

(** val api_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_land =
  land0

(** val api_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_lor =
  lor0

(** val api_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_lxor =
  lxor0

(** val api_lnot : Zarith_shim.z -> Zarith_shim.z **)

let api_lnot =
  lnot

(** val api_lsl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_lsl =
  lsl0

(** val api_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_lsr =
  lsr0

(** val api_bit_test : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bit_test =
  (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)

(** val api_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_separated b1 o1 l1 b2 o2 l2 =
  separatedb { base = b1; offset = o1 } l1 { base = b2; offset = o2 } l2

(** val api_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_included b1 o1 l1 b2 o2 l2 =
  includedb { base = b1; offset = o1 } l1 { base = b2; offset = o2 } l2

(** val api_sep_memval_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sep_memval_upstream b1 o1 l1 b2 o2 l2 =
  sep_memval_upstream { base = b1; offset = o1 } l1 { base = b2; offset = o2 }
    l2

(** val api_sep_memval_range_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sep_memval_range_upstream b1 o1 l1 b2 o2 l2 =
  sep_memval_range_upstream { base = b1; offset = o1 } l1 { base = b2;
    offset = o2 } l2

(** val api_memval_init :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let api_memval_init inited b o =
  memval_init_fixed inited { base = b; offset = o }

(** val api_memval_init_upstream :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let api_memval_init_upstream inited b o =
  memval_init_upstream inited { base = b; offset = o }

(** val api_memval_valid_base :
    base_validity -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_memval_valid_base v ofs len =
  valid_base_offset vset_of_validity_fixed v ofs len

(** val api_memval_valid_base_upstream :
    base_validity -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_memval_valid_base_upstream v ofs len =
  valid_base_offset vset_of_validity_upstream v ofs len

(** val api_valid_rw :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_valid_rw sizes b o n0 =
  valid_rwb (fun k ->
    match find (fun e -> Zarith_shim.z_eqb (fst e) k) sizes with
    | Some e -> snd e
    | None -> Zarith_shim.z_zero) { base = b; offset = o } n0

(** val api_decode : Zarith_shim.z list -> Zarith_shim.z **)

let api_decode =
  decode_le

(** val api_encode : int -> Zarith_shim.z -> Zarith_shim.z list **)

let api_encode =
  encode_le

(** val api_decode_be : Zarith_shim.z list -> Zarith_shim.z **)

let api_decode_be l =
  decode_le (rev l)

(** val mem_of_list :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> memory **)

let mem_of_list l b o =
  match find (fun e ->
          (&&) (Zarith_shim.z_eqb (fst (fst e)) b)
            (Zarith_shim.z_eqb (snd (fst e)) o))
          l with
  | Some e -> snd e
  | None -> Zarith_shim.z_zero

(** val api_memcpy_read :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_memcpy_read mt ms tb to0 sb so size b o =
  memcpy_fixed (mem_of_list mt) { base = tb; offset = to0 } (mem_of_list ms)
    { base = sb; offset = so } size b o

(** val api_memcpy_read_upstream :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_memcpy_read_upstream mt ms tb to0 sb so size b o =
  memcpy_upstream (mem_of_list mt) { base = tb; offset = to0 }
    (mem_of_list ms) { base = sb; offset = so } size b o

(** val api_vrepeat :
    Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z list **)

let api_vrepeat =
  vrepeat

(** val api_vnth : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z **)

let api_vnth l n0 =
  vnth Zarith_shim.z_zero l n0

(** val graph_of_list : (int * (int list * int)) list -> rgraph **)

let graph_of_list l =
  { parents = (fun n0 ->
    match find (fun e -> (=) (fst e) n0) l with
    | Some e -> fst (snd e)
    | None -> []); depth = (fun n0 ->
    match find (fun e -> (=) (fst e) n0) l with
    | Some e -> snd (snd e)
    | None -> 0) }

(** val api_region_included :
    (int * (int list * int)) list -> int -> int -> bool **)

let api_region_included g s t =
  included_fixed (graph_of_list g) s t

(** val api_region_included_upstream :
    (int * (int list * int)) list -> int -> int -> bool **)

let api_region_included_upstream g s t =
  included_upstream (graph_of_list g) s t

(** val api_region_separated :
    (int * (int list * int)) list -> int -> int -> bool **)

let api_region_separated g s t =
  separated_r included_fixed (graph_of_list g) s t

(** val api_region_separated_upstream :
    (int * (int list * int)) list -> int -> int -> bool **)

let api_region_separated_upstream g s t =
  separated_r included_upstream (graph_of_list g) s t

(** val api_exec_target : stmt list -> cell -> cell option **)

let api_exec_target p c =
  match exec st_zero p c with
  | VPtr d -> Some d
  | VInt _ -> None

(** val api_may_alias : int -> stmt list -> cell -> cell -> bool option **)

let api_may_alias ncells p a b =
  match solve ncells p with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val drop_upstream : stmt list -> stmt list **)

let rec drop_upstream = function
| [] -> []
| t :: tl ->
  (match t with
   | SAssign (_, e) ->
     (match e with
      | ERoundTrip _ -> drop_upstream tl
      | _ -> t :: (drop_upstream tl))
   | SStore (_, e) ->
     (match e with
      | ERoundTrip _ -> drop_upstream tl
      | _ -> t :: (drop_upstream tl))
   | _ -> drop_upstream tl)

(** val api_may_alias_upstream :
    int -> stmt list -> cell -> cell -> bool option **)

let api_may_alias_upstream ncells p a b =
  match solve ncells (drop_upstream p) with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val api_region_may_alias :
    int -> (cell * pexp) list -> stmt list -> cell -> cell -> bool option **)

let api_region_may_alias ncells inits body a b =
  match solve ncells (app (init_stmts inits) body) with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val api_region_may_alias_upstream :
    int -> (cell * pexp) list -> stmt list -> cell -> cell -> bool option **)

let api_region_may_alias_upstream ncells _ body a b =
  match solve ncells (drop_region_upstream body) with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val api_contract_may_alias :
    int -> cell -> cell list -> stmt list -> cell -> cell -> bool option **)

let api_contract_may_alias ncells assigned taken body a b =
  match solve ncells (app (abs_fixed assigned taken) body) with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val api_contract_may_alias_upstream :
    int -> cell -> cell list -> stmt list -> cell -> cell -> bool option **)

let api_contract_may_alias_upstream ncells assigned taken body a b =
  match solve ncells (app (abs_upstream assigned taken) body) with
  | Some s -> Some (may_alias s a b)
  | None -> None

(** val api_check : int -> stmt list -> bool **)

let api_check ncells p =
  match solve ncells p with
  | Some _ -> true
  | None -> false

(** val env_of_list : (int * ctype) list -> int -> ctype **)

let env_of_list tys b =
  match find (fun e -> (=) (fst e) b) tys with
  | Some e -> snd e
  | None ->
    TPrim (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))

(** val api_alias_lval_vertex :
    (int * ctype) list -> lval -> (int * int) option **)

let api_alias_lval_vertex tys lv =
  vertex_of_lval_fixed (env_of_list tys) lv

(** val api_alias_lval_vertex_upstream :
    (int * ctype) list -> lval -> (int * int list) option **)

let api_alias_lval_vertex_upstream tys lv =
  vertex_of_lval_upstream (env_of_list tys) lv

(** val map_of_list : (int * int) list -> int -> int **)

let map_of_list m x =
  match find (fun e -> (=) (fst e) x) m with
  | Some e -> snd e
  | None -> x

(** val api_alias_inst_summary :
    int list -> (int * int) list -> (int * int) list -> int -> int **)

let api_alias_inst_summary globals sv cv v =
  inst_fixed_on globals (map_of_list sv) (map_of_list cv) v

(** val api_alias_inst_summary_upstream :
    int list -> (int * int) list -> (int * int) list -> int -> int **)

let api_alias_inst_summary_upstream _ sv cv v =
  inst_upstream (map_of_list sv) (map_of_list cv) v

(** val api_alias_incl : alias_graph -> alias_graph -> bool **)

let api_alias_incl =
  graph_incl

(** val api_alias_incl_upstream :
    int list -> int -> ((int * int) * int) list -> ((int * int) * int) list ->
    bool **)

let api_alias_incl_upstream vars maxd s s' =
  incl_upstream vars maxd (astate_of_list s) (astate_of_list s')

(** val api_region_node : rinput -> rlayout option **)

let api_region_node =
  region_node_fixed

(** val api_region_node_upstream : rinput -> rlayout option **)

let api_region_node_upstream =
  region_node_upstream

(** val api_obj_path : robj -> rstep list -> robj option **)

let api_obj_path =
  obj_of_path_fixed

(** val api_obj_path_upstream : robj -> rstep list -> robj option **)

let api_obj_path_upstream =
  obj_of_path_upstream

(** val api_bind_targets : int -> int list -> int list option **)

let api_bind_targets =
  bind_targets_fixed

(** val api_bind_targets_upstream : int -> int list -> int list option **)

let api_bind_targets_upstream =
  bind_targets_upstream

(** val api_alias_fsucc :
    (edge_label * int) list -> int -> int option option **)

let api_alias_fsucc =
  fsucc_opt_fixed

(** val api_alias_fsucc_upstream :
    (edge_label * int) list -> int -> int option option **)

let api_alias_fsucc_upstream =
  fsucc_opt_upstream

(** val api_alias_lhost_mem : int -> mem_exp -> int option **)

let api_alias_lhost_mem =
  lhost_mem_fixed

(** val api_alias_lhost_mem_upstream : int -> mem_exp -> int option **)

let api_alias_lhost_mem_upstream =
  lhost_mem_upstream
