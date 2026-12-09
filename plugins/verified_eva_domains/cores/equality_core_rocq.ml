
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

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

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

(** val itv_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_intersects l1 l2 =
  existsb (fun pat ->
    let (a1, b1) = pat in
    existsb (fun pat0 ->
      let (a2, b2) = pat0 in
      (&&) (Zarith_shim.z_leb a1 b2) (Zarith_shim.z_leb a2 b1)) l2)
    l1

(** val itv_intersects : int_intervals -> int_intervals -> bool **)

let itv_intersects s1 s2 =
  match s1 with
  | IItvBot -> false
  | IItvTop -> (match s2 with
                | IItvBot -> false
                | _ -> true)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_intersects l1 l2)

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

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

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

(** val bs_intersects : base_set0 -> base_set0 -> bool **)

let bs_intersects s1 s2 =
  match s1 with
  | BSTop -> true
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> existsb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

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

(** val z_find : base_id0 -> zone -> int_intervals **)

let z_find b = function
| ZTop (bs, _) -> if bs_memb b bs then IItvTop else IItvBot
| ZMap m -> (match am_find b m with
             | Some s -> s
             | None -> IItvBot)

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

(** val zmap_intersects :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool **)

let zmap_intersects m1 m2 =
  existsb (fun kv ->
    match am_find (fst kv) m2 with
    | Some s2 -> itv_intersects (snd kv) s2
    | None -> false) m1

(** val z_intersects : zone -> zone -> bool **)

let z_intersects z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m -> (match m with
                     | [] -> false
                     | _ :: _ -> true))
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> (match m1 with
                    | [] -> false
                    | _ :: _ -> true)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 -> zmap_intersects m1 m2)

type scalar_ty =
| TyInt of Zarith_shim.z * bool
| TyFloat of bool
| TyPtr

type unop =
| UNeg
| UBitNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BBitAnd
| BBitOr
| BBitXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BLe
| BGt
| BGe

type sym_expr =
| EConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EConstFloat of Zarith_shim.z * bool
| ELVar of Zarith_shim.z * scalar_ty * bool
| ELMem of sym_expr * scalar_ty * bool
| EAddrOf of sym_expr
| EUnOp of unop * sym_expr * scalar_ty
| EBinOp of binop * sym_expr * sym_expr * scalar_ty
| ECast of scalar_ty * sym_expr

type kill_type =
| KModified
| KDeleted

type call_init_mode =
| CallISCaller
| CallISFormals
| CallISEmpty

type 'a trivial =
| Trivial
| NonTrivial of 'a

(** val is_lval : sym_expr -> bool **)

let is_lval = function
| ELVar (_, _, _) -> true
| ELMem (_, _, _) -> true
| _ -> false

(** val expr_ty : sym_expr -> scalar_ty **)

let expr_ty = function
| EConstInt (_, bits, s) -> TyInt (bits, s)
| EConstFloat (_, d) -> TyFloat d
| ELVar (_, ty, _) -> ty
| ELMem (_, ty, _) -> ty
| EAddrOf _ -> TyPtr
| EUnOp (_, _, ty) -> ty
| EBinOp (_, _, _, ty) -> ty
| ECast (ty, _) -> ty

(** val expr_height : sym_expr -> int **)

let rec expr_height = function
| ELMem (ptr, _, _) -> Stdlib.succ (expr_height ptr)
| EAddrOf lv -> Stdlib.succ (expr_height lv)
| EUnOp (_, e1, _) -> Stdlib.succ (expr_height e1)
| EBinOp (_, e1, e2, _) ->
  Stdlib.succ (Nat.max (expr_height e1) (expr_height e2))
| ECast (_, e1) -> Stdlib.succ (expr_height e1)
| _ -> 0

(** val expr_is_volatile : sym_expr -> bool **)

let rec expr_is_volatile = function
| ELVar (_, _, vol) -> vol
| ELMem (ptr, _, vol) -> (||) vol (expr_is_volatile ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_is_volatile ptr
   | _ -> false)
| EUnOp (_, e1, _) -> expr_is_volatile e1
| EBinOp (_, e1, e2, _) -> (||) (expr_is_volatile e1) (expr_is_volatile e2)
| ECast (_, e1) -> expr_is_volatile e1
| _ -> false

(** val bool_cmp : bool -> bool -> int **)

let bool_cmp a b =
  if a then if b then 0 else 1 else if b then (-1) else 0

(** val lex_cmp : int -> int -> int **)

let lex_cmp c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let scalar_ty_cmp t1 t2 =
  match t1 with
  | TyInt (b1, s1) ->
    (match t2 with
     | TyInt (b2, s2) ->
       lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2)
     | _ -> (-1))
  | TyFloat d1 ->
    (match t2 with
     | TyInt (_, _) -> 1
     | TyFloat d2 -> bool_cmp d1 d2
     | TyPtr -> (-1))
  | TyPtr -> (match t2 with
              | TyPtr -> 0
              | _ -> 1)

(** val scalar_ty_eqb : scalar_ty -> scalar_ty -> bool **)

let scalar_ty_eqb t1 t2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (scalar_ty_cmp t1 t2)

(** val unop_tag : unop -> Zarith_shim.z **)

let unop_tag = function
| UNeg -> Zarith_shim.z_zero
| UBitNot -> Zarith_shim.z_one
| ULNot -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val unop_cmp : unop -> unop -> int **)

let unop_cmp u1 u2 =
  Zarith_shim.z_compare (unop_tag u1) (unop_tag u2)

(** val binop_tag : binop -> Zarith_shim.z **)

let binop_tag = function
| BAdd -> Zarith_shim.z_zero
| BSub -> Zarith_shim.z_one
| BMul -> (Zarith_shim.z_2p Zarith_shim.z_one)
| BDiv -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| BMod -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitAnd -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitOr -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BBitXor -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BShl ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BShr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BEq ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BNe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BLe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val binop_cmp : binop -> binop -> int **)

let binop_cmp b1 b2 =
  Zarith_shim.z_compare (binop_tag b1) (binop_tag b2)

(** val expr_ctor_tag : sym_expr -> Zarith_shim.z **)

let expr_ctor_tag = function
| EConstInt (_, _, _) -> Zarith_shim.z_zero
| EConstFloat (_, _) -> Zarith_shim.z_one
| ELVar (_, _, _) -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ELMem (_, _, _) -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| EAddrOf _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| EUnOp (_, _, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| EBinOp (_, _, _, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| ECast (_, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val sym_expr_cmp : sym_expr -> sym_expr -> int **)

let rec sym_expr_cmp e1 e2 =
  match e1 with
  | EConstInt (v1, b1, s1) ->
    (match e2 with
     | EConstInt (v2, b2, s2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2)
         (lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EConstFloat (v1, d1) ->
    (match e2 with
     | EConstFloat (v2, d2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2) (bool_cmp d1 d2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELVar (id1, t1, v1) ->
    (match e2 with
     | ELVar (id2, t2, v2) ->
       lex_cmp (Zarith_shim.z_compare id1 id2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELMem (p1, t1, v1) ->
    (match e2 with
     | ELMem (p2, t2, v2) ->
       lex_cmp (sym_expr_cmp p1 p2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EAddrOf l1 ->
    (match e2 with
     | EAddrOf l2 -> sym_expr_cmp l1 l2
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EUnOp (o1, a1, t1) ->
    (match e2 with
     | EUnOp (o2, a2, t2) ->
       lex_cmp (unop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2) (scalar_ty_cmp t1 t2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EBinOp (o1, a1, b1, t1) ->
    (match e2 with
     | EBinOp (o2, a2, b2, t2) ->
       lex_cmp (binop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2)
           (lex_cmp (sym_expr_cmp b1 b2) (scalar_ty_cmp t1 t2)))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ECast (t1, a1) ->
    (match e2 with
     | ECast (t2, a2) -> lex_cmp (scalar_ty_cmp t1 t2) (sym_expr_cmp a1 a2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))

(** val sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let sym_expr_eqb e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (sym_expr_cmp e1 e2)

type cval =
| CVInt of Zarith_shim.z * Zarith_shim.z * bool
| CVFloat of Zarith_shim.z * bool
| CVPtr of Zarith_shim.z * Zarith_shim.z

(** val ieee_neg_zero : bool -> Zarith_shim.z **)

let ieee_neg_zero = function
| true ->
  Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))
| false ->
  Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))

(** val ieee_is_nan : Zarith_shim.z -> bool -> bool **)

let ieee_is_nan bits64 = function
| true ->
  let exp =
    Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits64 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))
  in
  let frac =
    Zarith_shim.z_land bits64
      (Zarith_shim.z_sub
        (Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
        Zarith_shim.z_one)
  in
  (&&)
    (Zarith_shim.z_eqb exp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))
    (negb (Zarith_shim.z_eqb frac Zarith_shim.z_zero))
| false ->
  let exp =
    Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits64 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  in
  let frac =
    Zarith_shim.z_land bits64
      (Zarith_shim.z_sub
        (Zarith_shim.z_shiftl Zarith_shim.z_one (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          Zarith_shim.z_one)))))
        Zarith_shim.z_one)
  in
  (&&)
    (Zarith_shim.z_eqb exp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
    (negb (Zarith_shim.z_eqb frac Zarith_shim.z_zero))

(** val ieee_is_zero : Zarith_shim.z -> bool -> bool **)

let ieee_is_zero bits64 is_double =
  (||) (Zarith_shim.z_eqb bits64 Zarith_shim.z_zero)
    (Zarith_shim.z_eqb bits64 (ieee_neg_zero is_double))

(** val cval_c99_eq : cval -> cval -> bool option **)

let cval_c99_eq v1 v2 =
  match v1 with
  | CVInt (a, b1, s1) ->
    (match v2 with
     | CVInt (b, b2, s2) ->
       if (&&) (Zarith_shim.z_eqb b1 b2) (eqb s1 s2)
       then Some (Zarith_shim.z_eqb a b)
       else None
     | _ -> None)
  | CVFloat (a, d1) ->
    (match v2 with
     | CVFloat (b, d2) ->
       if eqb d1 d2
       then if (||) (ieee_is_nan a d1) (ieee_is_nan b d2)
            then Some false
            else if (&&) (ieee_is_zero a d1) (ieee_is_zero b d2)
                 then Some true
                 else Some (Zarith_shim.z_eqb a b)
       else None
     | _ -> None)
  | CVPtr (b1, o1) ->
    (match v2 with
     | CVPtr (b2, o2) ->
       if Zarith_shim.z_eqb b1 b2
       then Some (Zarith_shim.z_eqb o1 o2)
       else None
     | _ -> None)

module SymExprOT =
 struct
  type t = sym_expr

  (** val compare : t -> t -> sym_expr compare **)

  let compare x y =
    (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
      (fun _ -> EQ)
      (fun _ -> LT)
      (fun _ -> GT)
      (sym_expr_cmp x y)

  (** val eq_dec : t -> t -> bool **)

  let eq_dec x y =
    if sym_expr_eqb x y then true else false
 end

module DM = Make(SymExprOT)

type dep_map = zone DM.t

(** val dep_empty : dep_map **)

let dep_empty =
  DM.empty

(** val dep_find : sym_expr -> dep_map -> zone option **)

let dep_find =
  DM.find

(** val dep_add : sym_expr -> zone -> dep_map -> dep_map **)

let dep_add =
  DM.add

(** val dep_remove : sym_expr -> dep_map -> dep_map **)

let dep_remove =
  DM.remove

(** val dep_bindings : dep_map -> (sym_expr * zone) list **)

let dep_bindings =
  DM.elements

(** val expr_deps : dep_map -> sym_expr -> zone **)

let rec expr_deps dm e = match e with
| ELVar (_, _, _) -> (match dep_find e dm with
                      | Some z0 -> z0
                      | None -> z_top)
| ELMem (ptr, _, _) ->
  let z_cell = match dep_find e dm with
               | Some z0 -> z0
               | None -> z_top in
  z_join z_cell (expr_deps dm ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_deps dm ptr
   | _ -> z_bottom)
| EUnOp (_, e1, _) -> expr_deps dm e1
| EBinOp (_, e1, e2, _) -> z_join (expr_deps dm e1) (expr_deps dm e2)
| ECast (_, e1) -> expr_deps dm e1
| _ -> z_bottom

type eq_class = sym_expr list

type eq_set = eq_class list

type eq_domain_state = { eds_eqs : eq_set; eds_deps : dep_map;
                         eds_modified : zone }

(** val to_trivial_class : sym_expr list -> eq_class trivial **)

let to_trivial_class l = match l with
| [] -> Trivial
| _ :: l0 -> (match l0 with
              | [] -> Trivial
              | _ :: _ -> NonTrivial l)

(** val eq_pair : sym_expr -> sym_expr -> eq_class trivial **)

let eq_pair e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> Trivial)
    (fun _ -> NonTrivial (e1 :: (e2 :: [])))
    (fun _ -> NonTrivial (e2 :: (e1 :: [])))
    (sym_expr_cmp e1 e2)

(** val eq_mem : sym_expr -> eq_class -> bool **)

let rec eq_mem e = function
| [] -> false
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> true)
     (fun _ -> false)
     (fun _ -> eq_mem e rest)
     (sym_expr_cmp e x))

(** val eq_add : sym_expr -> eq_class -> eq_class **)

let rec eq_add e c = match c with
| [] -> e :: []
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> c)
     (fun _ -> e :: c)
     (fun _ -> x :: (eq_add e rest))
     (sym_expr_cmp e x))

(** val eq_remove_raw : sym_expr -> eq_class -> sym_expr list **)

let rec eq_remove_raw e c = match c with
| [] -> []
| x :: rest ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> rest)
     (fun _ -> c)
     (fun _ -> x :: (eq_remove_raw e rest))
     (sym_expr_cmp e x))

(** val eq_remove : sym_expr -> eq_class -> eq_class trivial **)

let eq_remove e c =
  to_trivial_class (eq_remove_raw e c)

(** val eq_union : eq_class -> eq_class -> eq_class **)

let rec eq_union c1 c2 =
  match c1 with
  | [] -> c2
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> c1
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> x :: (eq_union r1 r2))
         (fun _ -> x :: (eq_union r1 l2))
         (fun _ -> y :: (aux r2))
         (sym_expr_cmp x y))
    in aux c2

(** val eq_inter_raw : eq_class -> eq_class -> sym_expr list **)

let rec eq_inter_raw c1 c2 =
  match c1 with
  | [] -> []
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> []
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> x :: (eq_inter_raw r1 r2))
         (fun _ -> eq_inter_raw r1 l2)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_inter : eq_class -> eq_class -> eq_class trivial **)

let eq_inter c1 c2 =
  to_trivial_class (eq_inter_raw c1 c2)

(** val eq_intersects : eq_class -> eq_class -> bool **)

let rec eq_intersects c1 c2 =
  match c1 with
  | [] -> false
  | x :: r1 ->
    let rec aux l2 = match l2 with
    | [] -> false
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> true)
         (fun _ -> eq_intersects r1 l2)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_subset : eq_class -> eq_class -> bool **)

let rec eq_subset c1 c2 =
  match c1 with
  | [] -> true
  | x :: r1 ->
    let rec aux = function
    | [] -> false
    | y :: r2 ->
      ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
         (fun _ -> eq_subset r1 r2)
         (fun _ -> false)
         (fun _ -> aux r2)
         (sym_expr_cmp x y))
    in aux c2

(** val eq_equal : eq_class -> eq_class -> bool **)

let rec eq_equal c1 c2 =
  match c1 with
  | [] -> (match c2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: r1 ->
    (match c2 with
     | [] -> false
     | y :: r2 -> (&&) (sym_expr_eqb x y) (eq_equal r1 r2))

(** val eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial **)

let eq_filter p c =
  to_trivial_class (filter p c)

(** val eq_choose : eq_class -> sym_expr option **)

let eq_choose = function
| [] -> None
| x :: _ -> Some x

(** val eq_cardinal : eq_class -> int **)

let eq_cardinal =
  length

(** val eqs_insert_disjoint : eq_class -> eq_set -> eq_set **)

let rec eqs_insert_disjoint c = function
| [] -> c :: []
| c' :: rest ->
  (match c with
   | [] -> c :: (c' :: rest)
   | h :: _ ->
     (match c' with
      | [] -> c :: (c' :: rest)
      | h' :: _ ->
        ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
           (fun _ -> c :: (c' :: rest))
           (fun _ -> c :: (c' :: rest))
           (fun _ -> c' :: (eqs_insert_disjoint c rest))
           (sym_expr_cmp h h'))))

(** val eqs_add_class : eq_class -> eq_set -> eq_set **)

let eqs_add_class c s =
  let overlapping = filter (fun c' -> eq_intersects c c') s in
  let disjoint = filter (fun c' -> negb (eq_intersects c c')) s in
  let merged = fold_left eq_union overlapping c in
  eqs_insert_disjoint merged disjoint

(** val eqs_empty : eq_set **)

let eqs_empty =
  []

(** val eqs_is_empty : eq_set -> bool **)

let eqs_is_empty = function
| [] -> true
| _ :: _ -> false

(** val eqs_find : sym_expr -> eq_set -> eq_class option **)

let rec eqs_find e = function
| [] -> None
| c :: rest -> if eq_mem e c then Some c else eqs_find e rest

(** val eqs_contains : sym_expr -> eq_set -> bool **)

let eqs_contains e s =
  match eqs_find e s with
  | Some _ -> true
  | None -> false

(** val eqs_mem : eq_class -> eq_set -> bool **)

let eqs_mem target s =
  existsb (fun c -> eq_subset target c) s

(** val eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set **)

let eqs_unite e1 e2 s =
  match eq_pair e1 e2 with
  | Trivial -> s
  | NonTrivial c -> eqs_add_class c s

(** val eqs_union : eq_set -> eq_set -> eq_set **)

let rec eqs_union s1 s2 =
  match s1 with
  | [] -> s2
  | c :: rest -> eqs_union rest (eqs_add_class c s2)

(** val eqs_inter_class : eq_class -> eq_set -> eq_set -> eq_set **)

let rec eqs_inter_class c1 s2 acc =
  match s2 with
  | [] -> acc
  | c2 :: r2 ->
    let acc' =
      match eq_inter c1 c2 with
      | Trivial -> acc
      | NonTrivial c -> eqs_insert_disjoint c acc
    in
    eqs_inter_class c1 r2 acc'

(** val eqs_inter_aux : eq_set -> eq_set -> eq_set -> eq_set **)

let rec eqs_inter_aux s1 s2 acc =
  match s1 with
  | [] -> acc
  | c1 :: r1 -> eqs_inter_aux r1 s2 (eqs_inter_class c1 s2 acc)

(** val eqs_inter : eq_set -> eq_set -> eq_set **)

let eqs_inter s1 s2 =
  eqs_inter_aux s1 s2 []

(** val eqs_subset : eq_set -> eq_set -> bool **)

let eqs_subset s1 s2 =
  forallb (fun c1 -> eqs_mem c1 s2) s1

(** val eqs_equal : eq_set -> eq_set -> bool **)

let rec eqs_equal s1 s2 =
  match s1 with
  | [] -> (match s2 with
           | [] -> true
           | _ :: _ -> false)
  | c1 :: r1 ->
    (match s2 with
     | [] -> false
     | c2 :: r2 -> (&&) (eq_equal c1 c2) (eqs_equal r1 r2))

(** val eqs_remove_expr : sym_expr -> eq_set -> eq_set **)

let rec eqs_remove_expr e = function
| [] -> []
| c :: rest ->
  if eq_mem e c
  then (match eq_remove e c with
        | Trivial -> rest
        | NonTrivial c' -> eqs_insert_disjoint c' rest)
  else c :: (eqs_remove_expr e rest)

(** val eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set **)

let rec eqs_filter_exprs p = function
| [] -> []
| c :: rest ->
  (match eq_filter p c with
   | Trivial -> eqs_filter_exprs p rest
   | NonTrivial c' -> eqs_insert_disjoint c' (eqs_filter_exprs p rest))

(** val eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set **)

let eqs_kill_zone dm z0 s =
  eqs_filter_exprs (fun e -> negb (z_intersects (expr_deps dm e) z0)) s

(** val eqs_cardinal : eq_set -> int **)

let eqs_cardinal =
  length

(** val dep_join_opt : zone option -> zone option -> zone option **)

let dep_join_opt o1 o2 =
  match o1 with
  | Some z1 -> (match o2 with
                | Some z2 -> Some (z_join z1 z2)
                | None -> None)
  | None -> None

(** val dep_join : dep_map -> dep_map -> dep_map **)

let dep_join dm1 dm2 =
  DM.map2 dep_join_opt dm1 dm2

(** val eqd_empty : eq_domain_state **)

let eqd_empty =
  { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = z_bottom }

(** val eqd_top : eq_domain_state **)

let eqd_top =
  { eds_eqs = eqs_empty; eds_deps = dep_empty; eds_modified = z_top }

(** val eqd_is_included : eq_domain_state -> eq_domain_state -> bool **)

let eqd_is_included s1 s2 =
  (&&) (eqs_subset s2.eds_eqs s1.eds_eqs)
    (z_is_included s1.eds_modified s2.eds_modified)

(** val eqd_join : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_join s1 s2 =
  { eds_eqs = (eqs_inter s1.eds_eqs s2.eds_eqs); eds_deps =
    (dep_join s1.eds_deps s2.eds_deps); eds_modified =
    (z_join s1.eds_modified s2.eds_modified) }

(** val eqd_widen : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_widen =
  eqd_join

(** val eqd_narrow : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_narrow s1 s2 =
  { eds_eqs = (eqs_union s1.eds_eqs s2.eds_eqs); eds_deps = s1.eds_deps;
    eds_modified = (z_narrow s1.eds_modified s2.eds_modified) }

(** val eqd_concat : eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_concat pre post =
  let pre_killed = eqs_kill_zone pre.eds_deps post.eds_modified pre.eds_eqs in
  { eds_eqs = (eqs_union pre_killed post.eds_eqs); eds_deps =
  (dep_join pre.eds_deps post.eds_deps); eds_modified =
  (z_join pre.eds_modified post.eds_modified) }

(** val eqd_kill_zone :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_kill_zone kt z0 s =
  let eqs' = eqs_kill_zone s.eds_deps z0 s.eds_eqs in
  let mod' =
    match kt with
    | KModified -> z_join s.eds_modified z0
    | KDeleted -> s.eds_modified
  in
  { eds_eqs = eqs'; eds_deps = s.eds_deps; eds_modified = mod' }

(** val lval_indirect_deps : dep_map -> sym_expr -> zone **)

let lval_indirect_deps dm = function
| ELMem (ptr, _, _) -> expr_deps dm ptr
| _ -> z_bottom

(** val eqd_assign :
    sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_assign lv e write_zone s =
  let s_killed = eqd_kill_zone KModified write_zone s in
  let dm = s.eds_deps in
  let can_unite =
    (&&)
      ((&&)
        ((&&)
          ((&&) ((&&) (is_lval lv) (negb (expr_is_volatile lv)))
            (negb (expr_is_volatile e)))
          (scalar_ty_eqb (expr_ty lv) (expr_ty e)))
        (negb (z_intersects (expr_deps dm e) write_zone)))
      (negb (z_intersects (lval_indirect_deps dm lv) write_zone))
  in
  if can_unite
  then { eds_eqs = (eqs_unite lv e s_killed.eds_eqs); eds_deps =
         s_killed.eds_deps; eds_modified = s_killed.eds_modified }
  else s_killed

(** val is_float_ty : scalar_ty -> bool **)

let is_float_ty = function
| TyFloat _ -> true
| _ -> false

(** val eqd_assume_eq :
    sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state **)

let eqd_assume_eq e1 e2 no_signed_zero_conflict s =
  let ty1 = expr_ty e1 in
  let ty2 = expr_ty e2 in
  let float_ok = if is_float_ty ty1 then no_signed_zero_conflict else true in
  if (&&)
       ((&&) ((&&) (negb (expr_is_volatile e1)) (negb (expr_is_volatile e2)))
         (scalar_ty_eqb ty1 ty2))
       float_ok
  then { eds_eqs = (eqs_unite e1 e2 s.eds_eqs); eds_deps = s.eds_deps;
         eds_modified = s.eds_modified }
  else s

(** val eqd_find_equivalents :
    sym_expr -> eq_domain_state -> sym_expr list **)

let eqd_find_equivalents e s =
  match eqs_find e s.eds_eqs with
  | Some c -> filter (fun x -> negb (sym_expr_eqb x e)) c
  | None -> []

(** val min_height_expr : sym_expr -> sym_expr list -> sym_expr **)

let rec min_height_expr best = function
| [] -> best
| x :: rest ->
  if Nat.ltb (expr_height x) (expr_height best)
  then min_height_expr x rest
  else min_height_expr best rest

(** val eqd_substitute : sym_expr -> eq_domain_state -> sym_expr **)

let eqd_substitute e s =
  match eqs_find e s.eds_eqs with
  | Some c -> min_height_expr e c
  | None -> e

(** val eqs_choose : eq_domain_state -> eq_class option **)

let eqs_choose s =
  match s.eds_eqs with
  | [] -> None
  | c :: _ -> Some c

(** val eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state **)

let eqd_enter_scope z0 s =
  eqd_kill_zone KDeleted z0 s

(** val eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state **)

let eqd_leave_scope z0 s =
  eqd_kill_zone KDeleted z0 s

(** val eqd_bind_formals :
    ((sym_expr * sym_expr) * zone) list -> eq_domain_state -> eq_domain_state **)

let rec eqd_bind_formals formals s =
  match formals with
  | [] -> s
  | p :: rest ->
    let (p0, wz) = p in
    let (formal, actual) = p0 in
    eqd_bind_formals rest (eqd_assign formal actual wz s)

(** val eqd_start_call :
    call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state
    -> eq_domain_state **)

let eqd_start_call mode formals s =
  match mode with
  | CallISCaller ->
    let s0 = { eds_eqs = s.eds_eqs; eds_deps = s.eds_deps; eds_modified =
      z_bottom }
    in
    eqd_bind_formals formals s0
  | CallISFormals ->
    let s0 = { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified =
      z_bottom }
    in
    eqd_bind_formals formals s0
  | CallISEmpty ->
    { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified = z_bottom }

(** val eqd_finalize_call :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_call mode pre post =
  match mode with
  | CallISCaller ->
    { eds_eqs = post.eds_eqs; eds_deps = post.eds_deps; eds_modified =
      (z_join pre.eds_modified post.eds_modified) }
  | _ -> eqd_concat pre post

(** val z_add_all_bits : base_id0 list -> zone -> zone **)

let z_add_all_bits bases z0 =
  fold_left (fun acc b ->
    if Zarith_shim.z_leb Zarith_shim.z_zero b
    then z_join acc (z_inject b IItvTop)
    else acc) bases z0

(** val z_revert_subst : (base_id0 * base_id0) list -> zone -> zone **)

let z_revert_subst subst z0 =
  fold_left (fun acc p ->
    let (c, o) = p in
    if Zarith_shim.z_leb Zarith_shim.z_zero o
    then z_join acc (z_inject o (z_find c z0))
    else acc) subst z0

(** val eqd_start_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state **)

let eqd_start_recursive_call mode subst withdrawal s =
  let rec_zone =
    z_add_all_bits (app (map fst subst) (app (map snd subst) withdrawal))
      z_bottom
  in
  (match mode with
   | CallISCaller ->
     let s_killed = eqd_leave_scope rec_zone s in
     { eds_eqs = s_killed.eds_eqs; eds_deps = s_killed.eds_deps;
     eds_modified = z_bottom }
   | _ ->
     { eds_eqs = eqs_empty; eds_deps = s.eds_deps; eds_modified = z_bottom })

(** val eqd_finalize_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_recursive_call mode subst withdrawal pre post =
  let post_rec_zone =
    z_add_all_bits (app (map fst subst) (app (map snd subst) withdrawal))
      z_bottom
  in
  let post_eqs = eqs_kill_zone post.eds_deps post_rec_zone post.eds_eqs in
  let mod_reverted =
    z_add_all_bits (map fst subst) (z_revert_subst subst post.eds_modified)
  in
  let post_reverted = { eds_eqs = post_eqs; eds_deps = post.eds_deps;
    eds_modified = mod_reverted }
  in
  eqd_finalize_call mode pre post_reverted

(** val eqd_relate : eq_domain_state -> base_set0 **)

let eqd_relate s =
  if eqs_is_empty s.eds_eqs then BSFin [] else BSTop

(** val is_addr_of : sym_expr -> bool **)

let is_addr_of = function
| EAddrOf _ -> true
| _ -> false

(** val eqd_kill_zone_upstream :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let eqd_kill_zone_upstream kt z0 s =
  let pred = fun e ->
    match kt with
    | KModified ->
      if is_addr_of e
      then true
      else negb (z_intersects (expr_deps s.eds_deps e) z0)
    | KDeleted -> negb (z_intersects (expr_deps s.eds_deps e) z0)
  in
  let eqs' = eqs_filter_exprs pred s.eds_eqs in
  let mod' =
    match kt with
    | KModified -> z_join s.eds_modified z0
    | KDeleted -> z_diff s.eds_modified z0
  in
  { eds_eqs = eqs'; eds_deps = s.eds_deps; eds_modified = mod' }

(** val eqd_leave_scope_upstream :
    zone -> eq_domain_state -> eq_domain_state **)

let eqd_leave_scope_upstream z0 s =
  eqd_kill_zone_upstream KDeleted z0 s

(** val eqd_finalize_call_upstream :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_call_upstream mode pre post =
  match mode with
  | CallISCaller ->
    { eds_eqs = post.eds_eqs; eds_deps = post.eds_deps; eds_modified =
      (z_join pre.eds_modified post.eds_modified) }
  | _ -> eqd_concat pre post

(** val eqs_add_class_upstream : eq_class -> eq_set -> eq_set **)

let eqs_add_class_upstream c s =
  let overlapping = filter (fun c' -> eq_intersects c c') s in
  let merged = fold_left eq_union overlapping c in
  let kept =
    filter (fun c' -> match c' with
                      | [] -> false
                      | h :: _ -> negb (eq_mem h c))
      s
  in
  eqs_insert_disjoint merged kept

(** val eqs_union_upstream : eq_set -> eq_set -> eq_set **)

let rec eqs_union_upstream s1 s2 =
  match s1 with
  | [] -> s2
  | c :: rest -> eqs_union_upstream rest (eqs_add_class_upstream c s2)

(** val eqs_choose_upstream : eq_domain_state -> eq_class option **)

let eqs_choose_upstream s =
  match dep_bindings s.eds_deps with
  | [] -> (match s.eds_eqs with
           | [] -> None
           | c :: _ -> Some c)
  | p :: _ ->
    let (e, _) = p in
    (match eqs_find e s.eds_eqs with
     | Some c -> Some c
     | None -> Some [])

(** val eqd_finalize_recursive_call_upstream :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let eqd_finalize_recursive_call_upstream mode _ _ pre post =
  eqd_finalize_call mode pre post

(** val eq_aty : scalar_ty **)

let eq_aty =
  TyInt (Zarith_shim.z_zero, false)

(** val eq_sentinel : base_id0 -> zone **)

let eq_sentinel b =
  z_inject b
    (itv_of_list (((Zarith_shim.z_opp Zarith_shim.z_one), (Zarith_shim.z_opp
      Zarith_shim.z_one)) :: []))

(** val eq_zone_of_vars : (base_id0 * zone) list -> zone **)

let eq_zone_of_vars vars =
  fold_left (fun acc p -> z_join acc (z_join (snd p) (eq_sentinel (fst p))))
    vars z_bottom

type eq_coffset =
| ECOffNo
| ECOffField of Zarith_shim.z * eq_coffset
| ECOffIndex of eq_cexp * Zarith_shim.z * eq_coffset
and eq_clval =
| ECLVar of base_id0 * eq_coffset * scalar_ty * bool * zone
| ECLMem of eq_cexp * eq_coffset * scalar_ty * bool * zone
and eq_cexp =
| ECConstInt of Zarith_shim.z * Zarith_shim.z * bool
| ECConstF32 of Zarith_shim.z
| ECConstF64 of Zarith_shim.z
| ECLval of eq_clval
| ECAddrOf of eq_clval
| ECStartOf of eq_clval
| ECUnop of unop * eq_cexp * scalar_ty
| ECBinop of binop * eq_cexp * eq_cexp * scalar_ty
| ECPtrArith of bool * eq_cexp * eq_cexp * Zarith_shim.z
| ECCast of scalar_ty * eq_cexp

(** val eq_as_ptr : sym_expr -> sym_expr **)

let eq_as_ptr a =
  match expr_ty a with
  | TyPtr -> a
  | _ -> ECast (TyPtr, a)

(** val eq_scaled : sym_expr -> Zarith_shim.z -> sym_expr **)

let eq_scaled i bits =
  EBinOp (BMul, i, (EConstInt (bits, Zarith_shim.z_zero, false)), eq_aty)

(** val eq_scalar_ty_valid : scalar_ty -> bool **)

let eq_scalar_ty_valid = function
| TyInt (bits, _) -> Zarith_shim.z_ltb Zarith_shim.z_zero bits
| _ -> true

(** val eq_encode_cexp :
    eq_cexp -> (sym_expr * (sym_expr * zone) list) option **)

let rec eq_encode_cexp = function
| ECConstInt (v, bits, signed) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero bits
  then Some ((EConstInt (v, bits, signed)), [])
  else None
| ECConstF32 bits64 -> Some ((EConstFloat (bits64, false)), [])
| ECConstF64 bits64 -> Some ((EConstFloat (bits64, true)), [])
| ECLval lv -> eq_encode_clval lv
| ECAddrOf lv ->
  (match eq_encode_addr lv with
   | Some p -> let (ka, ds) = p in Some ((eq_as_ptr ka), ds)
   | None -> None)
| ECStartOf lv ->
  (match eq_encode_addr lv with
   | Some p -> let (ka, ds) = p in Some ((eq_as_ptr ka), ds)
   | None -> None)
| ECUnop (op, e1, ty) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp e1 with
        | Some p -> let (k1, d1) = p in Some ((EUnOp (op, k1, ty)), d1)
        | None -> None)
  else None
| ECBinop (op, e1, e2, ty) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp e1 with
        | Some p ->
          let (k1, d1) = p in
          (match eq_encode_cexp e2 with
           | Some p0 ->
             let (k2, d2) = p0 in
             Some ((EBinOp (op, k1, k2, ty)), (app d1 d2))
           | None -> None)
        | None -> None)
  else None
| ECPtrArith (is_sub, p, i, elem_bits) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero elem_bits
  then (match eq_encode_cexp p with
        | Some p0 ->
          let (kp, dp) = p0 in
          (match eq_encode_cexp i with
           | Some p1 ->
             let (ki, di) = p1 in
             let op = if is_sub then BSub else BAdd in
             Some
             ((eq_as_ptr (EBinOp (op, kp, (eq_scaled ki elem_bits), eq_aty))),
             (app dp di))
           | None -> None)
        | None -> None)
  else None
| ECCast (dst_ty, e1) ->
  if eq_scalar_ty_valid dst_ty
  then (match eq_encode_cexp e1 with
        | Some p -> let (k1, d1) = p in Some ((ECast (dst_ty, k1)), d1)
        | None -> None)
  else None

(** val eq_encode_clval :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_clval = function
| ECLVar (vid, off, ty, vol, rz) ->
  (match off with
   | ECOffNo ->
     if eq_scalar_ty_valid ty
     then let k = ELVar (vid, ty, vol) in Some (k, ((k, rz) :: []))
     else None
   | _ ->
     if eq_scalar_ty_valid ty
     then let marker = ELVar (vid, eq_aty, false) in
          let base = ECast (TyPtr, marker) in
          (match eq_encode_offset base off with
           | Some p ->
             let (ka, doff) = p in
             let k = ELMem (ka, ty, vol) in
             Some (k, ((k, rz) :: ((marker, (eq_sentinel vid)) :: doff)))
           | None -> None)
     else None)
| ECLMem (ptr, off, ty, vol, rz) ->
  if eq_scalar_ty_valid ty
  then (match eq_encode_cexp ptr with
        | Some p ->
          let (kp, dp) = p in
          (match eq_encode_offset kp off with
           | Some p0 ->
             let (ka, doff) = p0 in
             let k = ELMem (ka, ty, vol) in
             Some (k, ((k, rz) :: (app dp doff)))
           | None -> None)
        | None -> None)
  else None

(** val eq_encode_addr :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_addr = function
| ECLVar (vid, off, _, _, _) ->
  let marker = ELVar (vid, eq_aty, false) in
  let base = ECast (TyPtr, marker) in
  (match eq_encode_offset base off with
   | Some p ->
     let (ka, doff) = p in Some (ka, ((marker, (eq_sentinel vid)) :: doff))
   | None -> None)
| ECLMem (ptr, off, _, _, _) ->
  (match eq_encode_cexp ptr with
   | Some p ->
     let (kp, dp) = p in
     (match eq_encode_offset kp off with
      | Some p0 -> let (ka, doff) = p0 in Some (ka, (app dp doff))
      | None -> None)
   | None -> None)

(** val eq_encode_offset :
    sym_expr -> eq_coffset -> (sym_expr * (sym_expr * zone) list) option **)

and eq_encode_offset addr = function
| ECOffNo -> Some (addr, [])
| ECOffField (bits, rest) ->
  let addr' = EBinOp (BAdd, addr, (EConstInt (bits, Zarith_shim.z_zero,
    false)), eq_aty)
  in
  eq_encode_offset addr' rest
| ECOffIndex (idx, elt_bits, rest) ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero elt_bits
  then (match eq_encode_cexp idx with
        | Some p ->
          let (ki, di) = p in
          let addr' = EBinOp (BAdd, addr, (eq_scaled ki elt_bits), eq_aty) in
          (match eq_encode_offset addr' rest with
           | Some p0 -> let (ka, drest) = p0 in Some (ka, (app di drest))
           | None -> None)
        | None -> None)
  else None

(** val eq_register_deps :
    (sym_expr * zone) list -> eq_domain_state -> eq_domain_state **)

let eq_register_deps ds s =
  let dm' = fold_left (fun dm p -> dep_add (fst p) (snd p) dm) ds s.eds_deps
  in
  { eds_eqs = s.eds_eqs; eds_deps = dm'; eds_modified = s.eds_modified }

(** val api_ty_int : Zarith_shim.z -> bool -> scalar_ty **)

let api_ty_int bits signed =
  TyInt (bits, signed)

(** val api_ty_float : bool -> scalar_ty **)

let api_ty_float is_double =
  TyFloat is_double

(** val api_ty_ptr : scalar_ty **)

let api_ty_ptr =
  TyPtr

(** val api_econst_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> sym_expr **)

let api_econst_int v bits signed =
  EConstInt (v, bits, signed)

(** val api_econst_float : Zarith_shim.z -> bool -> sym_expr **)

let api_econst_float bits64 is_double =
  EConstFloat (bits64, is_double)

(** val api_elvar : Zarith_shim.z -> scalar_ty -> bool -> sym_expr **)

let api_elvar vid ty vol =
  ELVar (vid, ty, vol)

(** val api_elmem : sym_expr -> scalar_ty -> bool -> sym_expr **)

let api_elmem ptr ty vol =
  ELMem (ptr, ty, vol)

(** val api_eaddrof : sym_expr -> sym_expr **)

let api_eaddrof lv =
  EAddrOf lv

(** val api_eunop : unop -> sym_expr -> scalar_ty -> sym_expr **)

let api_eunop op e ty =
  EUnOp (op, e, ty)

(** val api_ebinop :
    binop -> sym_expr -> sym_expr -> scalar_ty -> sym_expr **)

let api_ebinop op e1 e2 ty =
  EBinOp (op, e1, e2, ty)

(** val api_ecast : scalar_ty -> sym_expr -> sym_expr **)

let api_ecast ty e =
  ECast (ty, e)

(** val api_is_lval : sym_expr -> bool **)

let api_is_lval =
  is_lval

(** val api_expr_ty : sym_expr -> scalar_ty **)

let api_expr_ty =
  expr_ty

(** val api_expr_height : sym_expr -> int **)

let api_expr_height =
  expr_height

(** val api_expr_is_volatile : sym_expr -> bool **)

let api_expr_is_volatile =
  expr_is_volatile

(** val api_scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let api_scalar_ty_cmp =
  scalar_ty_cmp

(** val api_scalar_ty_eqb : scalar_ty -> scalar_ty -> bool **)

let api_scalar_ty_eqb =
  scalar_ty_eqb

(** val api_sym_expr_cmp : sym_expr -> sym_expr -> int **)

let api_sym_expr_cmp =
  sym_expr_cmp

(** val api_sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let api_sym_expr_eqb =
  sym_expr_eqb

(** val api_ieee_neg_zero : bool -> Zarith_shim.z **)

let api_ieee_neg_zero =
  ieee_neg_zero

(** val api_ieee_is_nan : Zarith_shim.z -> bool -> bool **)

let api_ieee_is_nan =
  ieee_is_nan

(** val api_ieee_is_zero : Zarith_shim.z -> bool -> bool **)

let api_ieee_is_zero =
  ieee_is_zero

(** val api_cval_c99_eq : cval -> cval -> bool option **)

let api_cval_c99_eq =
  cval_c99_eq

(** val api_dep_empty : dep_map **)

let api_dep_empty =
  dep_empty

(** val api_dep_bindings : dep_map -> (sym_expr * zone) list **)

let api_dep_bindings =
  dep_bindings

(** val api_dep_find : sym_expr -> dep_map -> zone option **)

let api_dep_find =
  dep_find

(** val api_dep_add : sym_expr -> zone -> dep_map -> dep_map **)

let api_dep_add =
  dep_add

(** val api_dep_remove : sym_expr -> dep_map -> dep_map **)

let api_dep_remove =
  dep_remove

(** val api_dep_join : dep_map -> dep_map -> dep_map **)

let api_dep_join =
  dep_join

(** val api_expr_deps : dep_map -> sym_expr -> zone **)

let api_expr_deps =
  expr_deps

(** val api_eq_pair : sym_expr -> sym_expr -> eq_class trivial **)

let api_eq_pair =
  eq_pair

(** val api_eq_mem : sym_expr -> eq_class -> bool **)

let api_eq_mem =
  eq_mem

(** val api_eq_add : sym_expr -> eq_class -> eq_class **)

let api_eq_add =
  eq_add

(** val api_eq_remove : sym_expr -> eq_class -> eq_class trivial **)

let api_eq_remove =
  eq_remove

(** val api_eq_union : eq_class -> eq_class -> eq_class **)

let api_eq_union =
  eq_union

(** val api_eq_inter : eq_class -> eq_class -> eq_class trivial **)

let api_eq_inter =
  eq_inter

(** val api_eq_intersects : eq_class -> eq_class -> bool **)

let api_eq_intersects =
  eq_intersects

(** val api_eq_subset : eq_class -> eq_class -> bool **)

let api_eq_subset =
  eq_subset

(** val api_eq_equal : eq_class -> eq_class -> bool **)

let api_eq_equal =
  eq_equal

(** val api_eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial **)

let api_eq_filter =
  eq_filter

(** val api_eq_choose : eq_class -> sym_expr option **)

let api_eq_choose =
  eq_choose

(** val api_eq_cardinal : eq_class -> int **)

let api_eq_cardinal =
  eq_cardinal

(** val api_eqs_empty : eq_set **)

let api_eqs_empty =
  eqs_empty

(** val api_eqs_is_empty : eq_set -> bool **)

let api_eqs_is_empty =
  eqs_is_empty

(** val api_eqs_find : sym_expr -> eq_set -> eq_class option **)

let api_eqs_find =
  eqs_find

(** val api_eqs_contains : sym_expr -> eq_set -> bool **)

let api_eqs_contains =
  eqs_contains

(** val api_eqs_mem : eq_class -> eq_set -> bool **)

let api_eqs_mem =
  eqs_mem

(** val api_eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set **)

let api_eqs_unite =
  eqs_unite

(** val api_eqs_union : eq_set -> eq_set -> eq_set **)

let api_eqs_union =
  eqs_union

(** val api_eqs_inter : eq_set -> eq_set -> eq_set **)

let api_eqs_inter =
  eqs_inter

(** val api_eqs_subset : eq_set -> eq_set -> bool **)

let api_eqs_subset =
  eqs_subset

(** val api_eqs_equal : eq_set -> eq_set -> bool **)

let api_eqs_equal =
  eqs_equal

(** val api_eqs_remove_expr : sym_expr -> eq_set -> eq_set **)

let api_eqs_remove_expr =
  eqs_remove_expr

(** val api_eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set **)

let api_eqs_filter_exprs =
  eqs_filter_exprs

(** val api_eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set **)

let api_eqs_kill_zone =
  eqs_kill_zone

(** val api_eqs_cardinal : eq_set -> int **)

let api_eqs_cardinal =
  eqs_cardinal

(** val api_eqs_choose : eq_domain_state -> eq_class option **)

let api_eqs_choose =
  eqs_choose

(** val api_state_make : eq_set -> dep_map -> zone -> eq_domain_state **)

let api_state_make eqs deps modified =
  { eds_eqs = eqs; eds_deps = deps; eds_modified = modified }

(** val api_state_eqs : eq_domain_state -> eq_set **)

let api_state_eqs s =
  s.eds_eqs

(** val api_state_deps : eq_domain_state -> dep_map **)

let api_state_deps s =
  s.eds_deps

(** val api_state_modified : eq_domain_state -> zone **)

let api_state_modified s =
  s.eds_modified

(** val api_eqd_empty : eq_domain_state **)

let api_eqd_empty =
  eqd_empty

(** val api_eqd_top : eq_domain_state **)

let api_eqd_top =
  eqd_top

(** val api_eqd_is_included : eq_domain_state -> eq_domain_state -> bool **)

let api_eqd_is_included =
  eqd_is_included

(** val api_eqd_join :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_join =
  eqd_join

(** val api_eqd_widen :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_widen =
  eqd_widen

(** val api_eqd_narrow :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_narrow =
  eqd_narrow

(** val api_eqd_concat :
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_concat =
  eqd_concat

(** val api_eqd_kill_zone :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_kill_zone =
  eqd_kill_zone

(** val api_eqd_assign :
    sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_assign =
  eqd_assign

(** val api_eqd_assume_eq :
    sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state **)

let api_eqd_assume_eq =
  eqd_assume_eq

(** val api_eqd_find_equivalents :
    sym_expr -> eq_domain_state -> sym_expr list **)

let api_eqd_find_equivalents =
  eqd_find_equivalents

(** val api_eqd_substitute : sym_expr -> eq_domain_state -> sym_expr **)

let api_eqd_substitute =
  eqd_substitute

(** val api_eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_enter_scope =
  eqd_enter_scope

(** val api_eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_leave_scope =
  eqd_leave_scope

(** val api_eqd_start_call :
    call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state
    -> eq_domain_state **)

let api_eqd_start_call =
  eqd_start_call

(** val api_eqd_finalize_call :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_call =
  eqd_finalize_call

(** val api_eqd_start_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state **)

let api_eqd_start_recursive_call =
  eqd_start_recursive_call

(** val api_eqd_finalize_recursive_call :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_recursive_call =
  eqd_finalize_recursive_call

(** val api_eqd_relate : eq_domain_state -> base_set0 **)

let api_eqd_relate =
  eqd_relate

(** val api_eq_sentinel : base_id0 -> zone **)

let api_eq_sentinel =
  eq_sentinel

(** val api_eq_zone_of_vars : (base_id0 * zone) list -> zone **)

let api_eq_zone_of_vars =
  eq_zone_of_vars

(** val api_eq_encode_cexp :
    eq_cexp -> (sym_expr * (sym_expr * zone) list) option **)

let api_eq_encode_cexp =
  eq_encode_cexp

(** val api_eq_encode_clval :
    eq_clval -> (sym_expr * (sym_expr * zone) list) option **)

let api_eq_encode_clval =
  eq_encode_clval

(** val api_eq_register_deps :
    (sym_expr * zone) list -> eq_domain_state -> eq_domain_state **)

let api_eq_register_deps =
  eq_register_deps

(** val api_eqd_kill_zone_upstream :
    kill_type -> zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_kill_zone_upstream =
  eqd_kill_zone_upstream

(** val api_eqd_leave_scope_upstream :
    zone -> eq_domain_state -> eq_domain_state **)

let api_eqd_leave_scope_upstream =
  eqd_leave_scope_upstream

(** val api_eqd_finalize_call_upstream :
    call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_call_upstream =
  eqd_finalize_call_upstream

(** val api_eqd_finalize_recursive_call_upstream :
    call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
    eq_domain_state -> eq_domain_state -> eq_domain_state **)

let api_eqd_finalize_recursive_call_upstream =
  eqd_finalize_recursive_call_upstream

(** val api_eqs_union_upstream : eq_set -> eq_set -> eq_set **)

let api_eqs_union_upstream =
  eqs_union_upstream

(** val api_eqs_choose_upstream : eq_domain_state -> eq_class option **)

let api_eqs_choose_upstream =
  eqs_choose_upstream
