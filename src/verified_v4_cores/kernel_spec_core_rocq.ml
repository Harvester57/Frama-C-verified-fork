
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
 end

module Coq_Z =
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

(** val concat : 'a1 list list -> 'a1 list **)

let rec concat = function
| [] -> []
| x :: l0 -> app x (concat l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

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

(** val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z **)

let rec shift_nat n0 z0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> z0)
    (fun n1 -> Zarith_shim.z_2p (shift_nat n1 z0))
    n0

(** val two_power_nat : int -> Zarith_shim.z **)

let two_power_nat n0 =
  (shift_nat n0 Zarith_shim.z_one)

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val inject_Z : Zarith_shim.z -> q **)

let inject_Z x =
  { qnum = x; qden = Zarith_shim.z_one }

(** val qcompare : q -> q -> int **)

let qcompare p q0 =
  Zarith_shim.z_compare (Zarith_shim.z_mul p.qnum q0.qden)
    (Zarith_shim.z_mul q0.qnum p.qden)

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

(** val qminus : q -> q -> q **)

let qminus x y =
  qplus x (qopp y)

type emitted =
| ETrue
| EFalseIfReach
| EFalseAndReach
| EDontKnow

type emission = { em_emitter : Zarith_shim.z; em_status : emitted;
                  em_hyps : Zarith_shim.z list }

type pkind =
| KNormal
| KAdmitted
| KCheck
| KUnverifiable

type cstatus =
| CNeverTried
| CConsideredValid
| CValid
| CValidUnderHyp
| CUnknown
| CInvalid
| CInvalidUnderHyp
| CInvalidButDead
| CValidButDead
| CUnknownButDead
| CInconsistent

type lstatus =
| LNeverTried
| LBest of emitted * emission list
| LInconsistent of emission list * emission list

type hstat =
| HValid
| HUnknown
| HInvalid
| HDead

type hyps_status =
| HSValid of Zarith_shim.z list
| HSUnknown
| HSInvalid
| HSInconsistent

type pentry = { pe_id : Zarith_shim.z; pe_kind : pkind; pe_ems : emission list }

type pdb = pentry list

(** val db_find : pdb -> Zarith_shim.z -> pentry option **)

let rec db_find db p =
  match db with
  | [] -> None
  | e :: r -> if Zarith_shim.z_eqb e.pe_id p then Some e else db_find r p

(** val db_kind : pdb -> Zarith_shim.z -> pkind **)

let db_kind db p =
  match db_find db p with
  | Some e -> e.pe_kind
  | None -> KNormal

(** val db_ems : pdb -> Zarith_shim.z -> emission list **)

let db_ems db p =
  match db_find db p with
  | Some e -> e.pe_ems
  | None -> []

type rtext =
| TDash
| TExtern
| TValid
| TBug
| TPartial
| TAlarm
| TDead
| TUnsound

type rcat =
| RProved
| RPending
| RSkip
| RReview
| RInvalid

(** val rsev : rcat -> Zarith_shim.z **)

let rsev = function
| RProved -> Zarith_shim.z_zero
| RPending -> (Zarith_shim.z_2p Zarith_shim.z_one)
| RSkip -> Zarith_shim.z_one
| RReview -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| RInvalid -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

type callsite = { cs_direct : bool; cs_status : cstatus }

type gmem = Zarith_shim.z -> Zarith_shim.z

type ginfo = { gi_ghost : (Zarith_shim.z -> bool);
               gi_ptr : (Zarith_shim.z -> bool);
               gi_pghost : (Zarith_shim.z -> bool) }

type gexpr =
| GConst of Zarith_shim.z
| GVar of Zarith_shim.z
| GDeref of Zarith_shim.z
| GAdd of gexpr * gexpr

type glval =
| LVar of Zarith_shim.z
| LDeref of Zarith_shim.z

type ginstr =
| ISet of glval * gexpr
| IAddr of Zarith_shim.z * Zarith_shim.z
| IBuiltin of glval * gexpr
| IAsm of glval * gexpr
| ICall of Zarith_shim.z

type gstmt =
| SSkip
| SInstr of ginstr
| SGhost of gstmt
| SSeq of gstmt * gstmt
| SIf of gexpr * gstmt * gstmt
| SWhile of gexpr * gstmt
| SWhileVar of Zarith_shim.z * gexpr * gstmt

type gfenv = (Zarith_shim.z * gstmt) list

(** val gf_find : gfenv -> Zarith_shim.z -> gstmt option **)

let rec gf_find fe f =
  match fe with
  | [] -> None
  | p :: r ->
    let (g, b) = p in if Zarith_shim.z_eqb g f then Some b else gf_find r f

type gfun_term = { gft_id : Zarith_shim.z; gft_body : gstmt;
                   gft_has_decreases : bool; gft_terminates_ok : bool }

type gtfenv = gfun_term list

(** val gtf_find : gtfenv -> Zarith_shim.z -> gfun_term option **)

let rec gtf_find tfe f =
  match tfe with
  | [] -> None
  | e :: r -> if Zarith_shim.z_eqb e.gft_id f then Some e else gtf_find r f

type cty =
| CInt
| CChar
| CVoid
| CPtr of bool * cty
| CStruct of bool

type proto = { pr_params : cty list; pr_variadic : bool }

type aloc =
| ADeref of int * int
| AElem of int
| ARange of int
| AField of int * int
| AVarargs
| AGlobals
| AAll

type aclause = aloc list option

type gmode =
| GMAcsl
| GMFramac
| GMSafe

type asm_in =
| AInPtr of int
| AInAddrOf of int
| AInScalar

type asm_stmt = { asm_outs : int list; asm_ins : asm_in list;
                  asm_memory : bool }

type asmloc =
| ALObj of int
| ALThrough of int
| ALAll

type cval =
| VZ of Zarith_shim.z
| VF of Zarith_shim.z

type ival =
| ISmall of Zarith_shim.z list
| IItv of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| IFloat of Zarith_shim.z * Zarith_shim.z * bool
| IItvOpt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| IFloatEmpty of bool
| IEmpty

type apred =
| PTrue
| PFalse
| PAnd of apred * apred
| POr of apred * apred
| PEqZ of Zarith_shim.z
| PGeZ of Zarith_shim.z
| PLeZ of Zarith_shim.z
| PTruncModEq of Zarith_shim.z * Zarith_shim.z
| PFloorModEq of Zarith_shim.z * Zarith_shim.z
| PGeQ of q
| PLeQ of q
| PIsNaN

(** val zeq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zeq =
  Coq_Z.eq_dec

module PTree =
 struct
  type 'a tree' =
  | Node001 of 'a tree'
  | Node010 of 'a
  | Node011 of 'a * 'a tree'
  | Node100 of 'a tree'
  | Node101 of 'a tree' * 'a tree'
  | Node110 of 'a tree' * 'a
  | Node111 of 'a tree' * 'a * 'a tree'

  type 'a tree =
  | Empty
  | Nodes of 'a tree'

  type 'a t = 'a tree

  (** val empty : 'a1 t **)

  let empty =
    Empty

  (** val get' : Zarith_shim.z -> 'a1 tree' -> 'a1 option **)

  let rec get' p m =
    Zarith_shim.z_pos_case
      (fun q0 ->
      match m with
      | Node001 m' -> get' q0 m'
      | Node011 (_, m') -> get' q0 m'
      | Node101 (_, m') -> get' q0 m'
      | Node111 (_, _, m') -> get' q0 m'
      | _ -> None)
      (fun q0 ->
      match m with
      | Node100 m' -> get' q0 m'
      | Node101 (m', _) -> get' q0 m'
      | Node110 (m', _) -> get' q0 m'
      | Node111 (m', _, _) -> get' q0 m'
      | _ -> None)
      (fun _ ->
      match m with
      | Node010 x -> Some x
      | Node011 (x, _) -> Some x
      | Node110 (_, x) -> Some x
      | Node111 (_, x, _) -> Some x
      | _ -> None)
      p

  (** val get : Zarith_shim.z -> 'a1 tree -> 'a1 option **)

  let get p = function
  | Empty -> None
  | Nodes m' -> get' p m'

  (** val set0 : Zarith_shim.z -> 'a1 -> 'a1 tree' **)

  let rec set0 p x =
    Zarith_shim.z_pos_case
      (fun q0 -> Node001 (set0 q0 x))
      (fun q0 -> Node100 (set0 q0 x))
      (fun _ -> Node010 x)
      p

  (** val set' : Zarith_shim.z -> 'a1 -> 'a1 tree' -> 'a1 tree' **)

  let rec set' p x m =
    Zarith_shim.z_pos_case
      (fun q0 ->
      match m with
      | Node001 r -> Node001 (set' q0 x r)
      | Node010 y -> Node011 (y, (set0 q0 x))
      | Node011 (y, r) -> Node011 (y, (set' q0 x r))
      | Node100 l -> Node101 (l, (set0 q0 x))
      | Node101 (l, r) -> Node101 (l, (set' q0 x r))
      | Node110 (l, y) -> Node111 (l, y, (set0 q0 x))
      | Node111 (l, y, r) -> Node111 (l, y, (set' q0 x r)))
      (fun q0 ->
      match m with
      | Node001 r -> Node101 ((set0 q0 x), r)
      | Node010 y -> Node110 ((set0 q0 x), y)
      | Node011 (y, r) -> Node111 ((set0 q0 x), y, r)
      | Node100 l -> Node100 (set' q0 x l)
      | Node101 (l, r) -> Node101 ((set' q0 x l), r)
      | Node110 (l, y) -> Node110 ((set' q0 x l), y)
      | Node111 (l, y, r) -> Node111 ((set' q0 x l), y, r))
      (fun _ ->
      match m with
      | Node001 r -> Node011 (x, r)
      | Node010 _ -> Node010 x
      | Node011 (_, r) -> Node011 (x, r)
      | Node100 l -> Node110 (l, x)
      | Node101 (l, r) -> Node111 (l, x, r)
      | Node110 (l, _) -> Node110 (l, x)
      | Node111 (l, _, r) -> Node111 (l, x, r))
      p

  (** val set : Zarith_shim.z -> 'a1 -> 'a1 tree -> 'a1 tree **)

  let set p x = function
  | Empty -> Nodes (set0 p x)
  | Nodes m' -> Nodes (set' p x m')
 end

(** val is_true_em : emission -> bool **)

let is_true_em e =
  match e.em_status with
  | ETrue -> true
  | _ -> false

(** val is_false_em : emission -> bool **)

let is_false_em e =
  match e.em_status with
  | ETrue -> false
  | EDontKnow -> false
  | _ -> true

(** val is_far_em : emission -> bool **)

let is_far_em e =
  match e.em_status with
  | EFalseAndReach -> true
  | _ -> false

(** val local_status : emission list -> lstatus **)

let local_status es = match es with
| [] -> LNeverTried
| _ :: _ ->
  let ts = filter is_true_em es in
  let fs = filter is_false_em es in
  (match ts with
   | [] ->
     (match fs with
      | [] -> LBest (EDontKnow, es)
      | _ :: _ ->
        (match filter is_far_em fs with
         | [] -> LBest (EFalseIfReach, fs)
         | e :: l -> LBest (EFalseAndReach, (e :: l))))
   | _ :: _ ->
     (match fs with
      | [] -> LBest (ETrue, ts)
      | _ :: _ -> LInconsistent (ts, fs)))

(** val em_list : lstatus -> emission list **)

let em_list = function
| LNeverTried -> []
| LBest (_, es) -> es
| LInconsistent (v, i) -> app v i

(** val reduce : cstatus -> hstat **)

let reduce = function
| CConsideredValid -> HValid
| CValid -> HValid
| CInvalid -> HInvalid
| CInvalidButDead -> HDead
| CValidButDead -> HDead
| CUnknownButDead -> HDead
| _ -> HUnknown

(** val hconj_up : hstat -> hstat -> hstat **)

let hconj_up a b =
  match a with
  | HUnknown -> (match b with
                 | HInvalid -> HInvalid
                 | _ -> HUnknown)
  | HInvalid -> HInvalid
  | _ -> (match b with
          | HDead -> HValid
          | x -> x)

(** val hconj_v : hstat -> hstat -> hstat **)

let hconj_v a b =
  match a with
  | HValid -> (match b with
               | HDead -> HUnknown
               | x -> x)
  | HInvalid -> HInvalid
  | _ -> (match b with
          | HInvalid -> HInvalid
          | _ -> HUnknown)

(** val hvalidb : hstat -> bool **)

let hvalidb = function
| HValid -> true
| _ -> false

(** val choose : hyps_status -> Zarith_shim.z -> hstat -> hyps_status **)

let choose acc e h =
  match acc with
  | HSValid l ->
    (match h with
     | HValid -> HSValid (app l (e :: []))
     | HInvalid -> HSInconsistent
     | _ -> HSValid l)
  | HSUnknown ->
    (match h with
     | HValid -> HSValid (e :: [])
     | HInvalid -> HSInvalid
     | _ -> HSUnknown)
  | HSInvalid -> (match h with
                  | HValid -> HSInconsistent
                  | _ -> HSInvalid)
  | HSInconsistent -> HSInconsistent

(** val hyps_of : (emission * hstat) list -> hyps_status **)

let hyps_of res =
  fold_left (fun acc eh -> choose acc (fst eh).em_emitter (snd eh)) res
    HSUnknown

(** val merge : bool -> (emission * hstat) list -> lstatus -> cstatus **)

let merge fixd4 res l =
  match hyps_of res with
  | HSValid _ ->
    (match l with
     | LNeverTried -> CNeverTried
     | LBest (s, _) ->
       (match s with
        | ETrue -> CValid
        | EDontKnow -> CUnknown
        | _ -> CInvalid)
     | LInconsistent (_, _) ->
       let vm =
         existsb (fun eh -> (&&) (is_true_em (fst eh)) (hvalidb (snd eh))) res
       in
       let im =
         existsb (fun eh -> (&&) (is_false_em (fst eh)) (hvalidb (snd eh)))
           res
       in
       if negb vm
       then if fixd4 then CInvalid else CInvalidButDead
       else if negb im
            then if fixd4 then CValid else CValidButDead
            else CInconsistent)
  | HSUnknown ->
    (match l with
     | LNeverTried -> CNeverTried
     | LBest (s, _) ->
       (match s with
        | ETrue -> CValidUnderHyp
        | EDontKnow -> CUnknown
        | _ -> CInvalidUnderHyp)
     | LInconsistent (_, _) -> CUnknown)
  | HSInvalid ->
    (match l with
     | LNeverTried -> CNeverTried
     | LBest (s, _) ->
       (match s with
        | ETrue -> CValidButDead
        | EDontKnow -> CUnknownButDead
        | _ -> CInvalidButDead)
     | LInconsistent (_, _) -> CUnknownButDead)
  | HSInconsistent ->
    (match l with
     | LNeverTried -> CNeverTried
     | _ -> CInconsistent)

(** val hyp_fold_v : hstat list -> hstat **)

let hyp_fold_v hs =
  fold_left hconj_v hs HValid

(** val pos_of_Z : Zarith_shim.z -> Zarith_shim.z **)

let pos_of_Z z0 =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_one)
    (fun p -> Zarith_shim.z_2p p)
    (fun p -> Zarith_shim.z_2p1 p)
    z0

(** val dedup_db_aux : unit PTree.t -> pdb -> pdb **)

let rec dedup_db_aux seen = function
| [] -> []
| pe :: rest ->
  let k = pos_of_Z pe.pe_id in
  (match PTree.get k seen with
   | Some _ -> dedup_db_aux seen rest
   | None -> pe :: (dedup_db_aux (PTree.set k () seen) rest))

(** val dedup_db : pdb -> pdb **)

let dedup_db db =
  dedup_db_aux PTree.empty db

(** val cstatus_eqb : cstatus -> cstatus -> bool **)

let cstatus_eqb a b =
  match a with
  | CNeverTried -> (match b with
                    | CNeverTried -> true
                    | _ -> false)
  | CConsideredValid -> (match b with
                         | CConsideredValid -> true
                         | _ -> false)
  | CValid -> (match b with
               | CValid -> true
               | _ -> false)
  | CValidUnderHyp -> (match b with
                       | CValidUnderHyp -> true
                       | _ -> false)
  | CUnknown -> (match b with
                 | CUnknown -> true
                 | _ -> false)
  | CInvalid -> (match b with
                 | CInvalid -> true
                 | _ -> false)
  | CInvalidUnderHyp -> (match b with
                         | CInvalidUnderHyp -> true
                         | _ -> false)
  | CInvalidButDead -> (match b with
                        | CInvalidButDead -> true
                        | _ -> false)
  | CValidButDead -> (match b with
                      | CValidButDead -> true
                      | _ -> false)
  | CUnknownButDead -> (match b with
                        | CUnknownButDead -> true
                        | _ -> false)
  | CInconsistent -> (match b with
                      | CInconsistent -> true
                      | _ -> false)

(** val env_get : cstatus PTree.t -> Zarith_shim.z -> cstatus **)

let env_get env p =
  match PTree.get (pos_of_Z p) env with
  | Some s -> s
  | None -> CUnknown

(** val step_entry : cstatus PTree.t -> pentry -> cstatus **)

let step_entry env pe =
  let l = local_status pe.pe_ems in
  (match pe.pe_kind with
   | KAdmitted -> CConsideredValid
   | KUnverifiable ->
     (match l with
      | LNeverTried -> CConsideredValid
      | _ ->
        merge true
          (map (fun e -> (e,
            (hyp_fold_v (map (fun h -> reduce (env_get env h)) e.em_hyps))))
            (em_list l))
          l)
   | _ ->
     (match l with
      | LNeverTried -> CNeverTried
      | _ ->
        merge true
          (map (fun e -> (e,
            (hyp_fold_v (map (fun h -> reduce (env_get env h)) e.em_hyps))))
            (em_list l))
          l))

(** val step_all :
    pdb -> cstatus PTree.t -> cstatus PTree.t -> bool -> cstatus
    PTree.t * bool **)

let rec step_all entries prev next changed =
  match entries with
  | [] -> (next, changed)
  | pe :: rest ->
    let s = step_entry prev pe in
    let old = env_get prev pe.pe_id in
    let ch = (||) changed (negb (cstatus_eqb old s)) in
    step_all rest prev (PTree.set (pos_of_Z pe.pe_id) s next) ch

(** val iter_fix : int -> pdb -> cstatus PTree.t -> cstatus PTree.t **)

let rec iter_fix fuel entries env =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> env)
    (fun f ->
    let (next, changed) = step_all entries env PTree.empty false in
    if changed then iter_fix f entries next else next)
    fuel

(** val consolidate_iter : pdb -> Zarith_shim.z -> cstatus **)

let consolidate_iter db p =
  match db_find db p with
  | Some _ ->
    let entries = dedup_db db in
    env_get (iter_fix (Stdlib.succ (length entries)) entries PTree.empty) p
  | None -> CNeverTried

(** val consolidate : pdb -> Zarith_shim.z -> cstatus **)

let consolidate =
  consolidate_iter

type memo = (Zarith_shim.z * cstatus) list

(** val mfind : memo -> Zarith_shim.z -> cstatus option **)

let rec mfind m p =
  match m with
  | [] -> None
  | p0 :: r ->
    let (q0, s) = p0 in if Zarith_shim.z_eqb q0 p then Some s else mfind r p

(** val cycle_status : pdb -> Zarith_shim.z -> cstatus **)

let cycle_status db p =
  match local_status (db_ems db p) with
  | LNeverTried -> CNeverTried
  | LBest (s, _) -> (match s with
                     | ETrue -> CConsideredValid
                     | _ -> CUnknown)
  | LInconsistent (_, _) -> CUnknown

(** val cons_up :
    pdb -> int -> Zarith_shim.z list -> memo -> Zarith_shim.z ->
    cstatus * memo **)

let rec cons_up db fuel path mm p =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (CUnknown, mm))
    (fun f ->
    match mfind mm p with
    | Some s -> (s, mm)
    | None ->
      if existsb (Zarith_shim.z_eqb p) path
      then ((cycle_status db p), ((p, (cycle_status db p)) :: mm))
      else let l = local_status (db_ems db p) in
           (match db_kind db p with
            | KNormal ->
              (match l with
               | LNeverTried -> (CNeverTried, ((p, CNeverTried) :: mm))
               | LBest (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m'))
               | LInconsistent (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m')))
            | KAdmitted -> (CConsideredValid, ((p, CConsideredValid) :: mm))
            | KCheck ->
              (match l with
               | LNeverTried -> (CNeverTried, ((p, CNeverTried) :: mm))
               | LBest (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m'))
               | LInconsistent (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m')))
            | KUnverifiable ->
              (match l with
               | LNeverTried ->
                 (CConsideredValid, ((p, CConsideredValid) :: mm))
               | LBest (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m'))
               | LInconsistent (_, _) ->
                 let go_h =
                   let rec go_h hs acc m0 =
                     match hs with
                     | [] -> (acc, m0)
                     | h :: t0 ->
                       let (s, m1) = cons_up db f (p :: path) m0 h in
                       go_h t0 (hconj_up acc (reduce s)) m1
                   in go_h
                 in
                 let go_e =
                   let rec go_e es m0 =
                     match es with
                     | [] -> ([], m0)
                     | e :: t0 ->
                       let (h, m1) = go_h e.em_hyps HValid m0 in
                       let (r, m2) = go_e t0 m1 in (((e, h) :: r), m2)
                   in go_e
                 in
                 let (res, m') = go_e (em_list l) mm in
                 let s = merge false res l in (s, ((p, s) :: m')))))
    fuel

(** val query_up : pdb -> int -> Zarith_shim.z list -> memo -> memo **)

let rec query_up db fuel order mm =
  match order with
  | [] -> mm
  | q0 :: r -> query_up db fuel r (snd (cons_up db fuel [] mm q0))

(** val consolidate_upstream :
    pdb -> Zarith_shim.z list -> Zarith_shim.z -> cstatus **)

let consolidate_upstream db order p =
  let fuel = Stdlib.succ (length db) in
  fst (cons_up db fuel [] (query_up db fuel order []) p)

(** val dump : cstatus -> rtext **)

let dump = function
| CNeverTried -> TDash
| CConsideredValid -> TExtern
| CValid -> TValid
| CValidUnderHyp -> TPartial
| CUnknown -> TDash
| CInvalid -> TBug
| CInvalidUnderHyp -> TAlarm
| CInconsistent -> TUnsound
| _ -> TDead

(** val max_cat : rcat list -> rcat **)

let max_cat l =
  fold_left (fun a c -> if Zarith_shim.z_ltb (rsev a) (rsev c) then c else a)
    l RProved

(** val classify_base : cstatus -> rcat **)

let classify_base = function
| CNeverTried -> RSkip
| CValidUnderHyp -> RPending
| CUnknown -> RReview
| CInvalid -> RInvalid
| CInvalidUnderHyp -> RPending
| CInconsistent -> RInvalid
| _ -> RProved

(** val classify_up : cstatus -> rcat list -> rcat **)

let classify_up s pend =
  match classify_base s with
  | RPending -> (match pend with
                 | [] -> RPending
                 | _ :: _ -> max_cat pend)
  | x -> x

(** val classify_v : cstatus -> rcat list -> rcat **)

let classify_v s pend =
  match s with
  | CInvalidUnderHyp -> RInvalid
  | _ -> classify_up s pend

(** val proxy : bool -> callsite list -> cstatus **)

let proxy all_sites sites =
  let used = if all_sites then sites else filter (fun c -> c.cs_direct) sites
  in
  (match used with
   | [] -> if all_sites then CUnknown else CValid
   | _ :: _ ->
     (match fold_left hconj_up (map (fun c -> reduce c.cs_status) used) HValid with
      | HValid -> CValid
      | HInvalid -> CInvalid
      | _ -> CUnknown))

(** val proxy_up : callsite list -> cstatus **)

let proxy_up =
  proxy false

(** val proxy_v : callsite list -> cstatus **)

let proxy_v =
  proxy true

(** val upd : gmem -> Zarith_shim.z -> Zarith_shim.z -> gmem **)

let upd m l v x =
  if Zarith_shim.z_eqb x l then v else m x

(** val geval : gmem -> gexpr -> Zarith_shim.z **)

let rec geval m = function
| GConst z0 -> z0
| GVar x -> m x
| GDeref p -> m (m p)
| GAdd (a, b) -> Zarith_shim.z_add (geval m a) (geval m b)

(** val gloc : gmem -> glval -> Zarith_shim.z **)

let gloc m = function
| LVar x -> x
| LDeref p -> m p

(** val gexec : gfenv -> int -> gstmt -> gmem -> gmem option **)

let rec gexec fe fuel s m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun f ->
    match s with
    | SSkip -> Some m
    | SInstr i ->
      (match i with
       | ISet (lv, e) -> Some (upd m (gloc m lv) (geval m e))
       | IAddr (p, x) -> Some (upd m p x)
       | IBuiltin (lv, e) -> Some (upd m (gloc m lv) (geval m e))
       | IAsm (lv, e) -> Some (upd m (gloc m lv) (geval m e))
       | ICall g ->
         (match gf_find fe g with
          | Some b -> gexec fe f b m
          | None -> Some m))
    | SGhost a -> gexec fe f a m
    | SSeq (a, b) ->
      (match gexec fe f a m with
       | Some m1 -> gexec fe f b m1
       | None -> None)
    | SIf (e, a, b) ->
      if Zarith_shim.z_eqb (geval m e) Zarith_shim.z_zero
      then gexec fe f b m
      else gexec fe f a m
    | SWhile (e, b) ->
      if Zarith_shim.z_eqb (geval m e) Zarith_shim.z_zero
      then Some m
      else (match gexec fe f b m with
            | Some m1 -> gexec fe f (SWhile (e, b)) m1
            | None -> None)
    | SWhileVar (vid, e, b) ->
      if Zarith_shim.z_eqb (geval m e) Zarith_shim.z_zero
      then Some m
      else (match gexec fe f b m with
            | Some m1 -> gexec fe f (SWhileVar (vid, e, b)) m1
            | None -> None))
    fuel

(** val erase : gstmt -> gstmt **)

let rec erase s = match s with
| SGhost _ -> SSkip
| SSeq (a, b) -> SSeq ((erase a), (erase b))
| SIf (e, a, b) -> SIf (e, (erase a), (erase b))
| SWhile (e, b) -> SWhile (e, (erase b))
| SWhileVar (vid, e, b) -> SWhileVar (vid, e, (erase b))
| _ -> s

(** val reads_ghost : ginfo -> gexpr -> bool **)

let reads_ghost gi =
  let gh = gi.gi_ghost in
  let ptr = gi.gi_ptr in
  let pg = gi.gi_pghost in
  let rec reads_ghost0 = function
  | GConst _ -> false
  | GVar x -> gh x
  | GDeref p -> (||) ((||) (gh p) (pg p)) (negb (ptr p))
  | GAdd (a, b) -> (||) (reads_ghost0 a) (reads_ghost0 b)
  in reads_ghost0

(** val lv_ok_ng : ginfo -> glval -> bool **)

let lv_ok_ng gi =
  let gh = gi.gi_ghost in
  let ptr = gi.gi_ptr in
  let pg = gi.gi_pghost in
  (fun lv ->
  match lv with
  | LVar x -> (&&) (negb (gh x)) (negb (ptr x))
  | LDeref p -> (&&) ((&&) (ptr p) (negb (gh p))) (negb (pg p)))

(** val lv_ok_g : ginfo -> glval -> bool **)

let lv_ok_g gi =
  let gh = gi.gi_ghost in
  let ptr = gi.gi_ptr in
  let pg = gi.gi_pghost in
  (fun lv ->
  match lv with
  | LVar x -> (&&) (gh x) (negb (ptr x))
  | LDeref p -> (&&) (ptr p) (pg p))

(** val addr_ok : ginfo -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let addr_ok gi =
  let gh = gi.gi_ghost in
  let ptr = gi.gi_ptr in
  let pg = gi.gi_pghost in
  (fun p x -> (&&) ((&&) (ptr p) (negb (ptr x))) (eqb (gh x) (pg p)))

(** val instr_ok_ng : ginfo -> ginstr -> bool **)

let instr_ok_ng gi =
  let gh = gi.gi_ghost in
  (fun i ->
  match i with
  | ISet (lv, e) -> (&&) (lv_ok_ng gi lv) (negb (reads_ghost gi e))
  | IAddr (p, x) -> (&&) (addr_ok gi p x) (negb (gh p))
  | IBuiltin (lv, e) -> (&&) (lv_ok_ng gi lv) (negb (reads_ghost gi e))
  | IAsm (lv, e) -> (&&) (lv_ok_ng gi lv) (negb (reads_ghost gi e))
  | ICall _ -> false)

(** val ghost_leaf : ginfo -> gstmt -> bool **)

let ghost_leaf gi =
  let gh = gi.gi_ghost in
  let rec ghost_leaf0 = function
  | SSkip -> true
  | SInstr i ->
    (match i with
     | ISet (lv, _) -> lv_ok_g gi lv
     | IAddr (p, x) -> (&&) (addr_ok gi p x) (gh p)
     | IBuiltin (lv, _) -> lv_ok_g gi lv
     | IAsm (lv, _) -> lv_ok_g gi lv
     | ICall _ -> false)
  | SGhost a -> ghost_leaf0 a
  | SSeq (a, b) -> (&&) (ghost_leaf0 a) (ghost_leaf0 b)
  | SIf (_, a, b) -> (&&) (ghost_leaf0 a) (ghost_leaf0 b)
  | _ -> false
  in ghost_leaf0

(** val ghost_body_up : ginfo -> gstmt -> bool **)

let ghost_body_up gi =
  let gh = gi.gi_ghost in
  let rec ghost_body_up0 = function
  | SSkip -> true
  | SInstr i ->
    (match i with
     | ISet (lv, _) -> lv_ok_g gi lv
     | IAddr (p, x) -> (&&) (addr_ok gi p x) (gh p)
     | ICall _ -> false
     | _ -> true)
  | SGhost a -> ghost_body_up0 a
  | SSeq (a, b) -> (&&) (ghost_body_up0 a) (ghost_body_up0 b)
  | SIf (_, a, b) -> (&&) (ghost_body_up0 a) (ghost_body_up0 b)
  | SWhile (_, b) -> ghost_body_up0 b
  | SWhileVar (_, _, b) -> ghost_body_up0 b
  in ghost_body_up0

(** val const_true : gexpr -> bool **)

let const_true = function
| GConst z0 -> negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)
| _ -> false

(** val chk_g : ginfo -> gfenv -> bool -> gstmt -> bool **)

let chk_g gi fe =
  let gh = gi.gi_ghost in
  let rec chk_g0 q0 = function
  | SSkip -> true
  | SInstr i ->
    (match i with
     | ISet (lv, _) -> lv_ok_g gi lv
     | IAddr (p, x) -> (&&) (addr_ok gi p x) (gh p)
     | IBuiltin (lv, _) -> (||) q0 (lv_ok_g gi lv)
     | IAsm (lv, _) -> (||) q0 (lv_ok_g gi lv)
     | ICall g ->
       (match gf_find fe g with
        | Some b -> if q0 then ghost_body_up gi b else ghost_leaf gi b
        | None -> false))
  | SGhost a -> chk_g0 q0 a
  | SSeq (a, b) -> (&&) (chk_g0 q0 a) (chk_g0 q0 b)
  | SIf (_, a, b) -> (&&) (chk_g0 q0 a) (chk_g0 q0 b)
  | SWhile (e, b) -> (&&) ((&&) q0 (negb (const_true e))) (chk_g0 q0 b)
  | SWhileVar (_, e, b) -> (&&) ((&&) q0 (negb (const_true e))) (chk_g0 q0 b)
  in chk_g0

(** val chk : ginfo -> gfenv -> bool -> gstmt -> bool **)

let rec chk gi fe q0 = function
| SSkip -> true
| SInstr i -> instr_ok_ng gi i
| SGhost a -> chk_g gi fe q0 a
| SSeq (a, b) -> (&&) (chk gi fe q0 a) (chk gi fe q0 b)
| SIf (e, a, b) ->
  (&&) ((&&) (negb (reads_ghost gi e)) (chk gi fe q0 a)) (chk gi fe q0 b)
| SWhile (e, b) -> (&&) (negb (reads_ghost gi e)) (chk gi fe q0 b)
| SWhileVar (_, e, b) -> (&&) (negb (reads_ghost gi e)) (chk gi fe q0 b)

(** val ghost_check : ginfo -> gfenv -> gstmt -> bool **)

let ghost_check gi fe =
  chk gi fe false

(** val ghost_check_upstream : ginfo -> gfenv -> gstmt -> bool **)

let ghost_check_upstream gi fe =
  chk gi fe true

(** val stmt_calls : gstmt -> Zarith_shim.z list **)

let rec stmt_calls = function
| SSkip -> []
| SInstr i -> (match i with
               | ICall g -> g :: []
               | _ -> [])
| SGhost a -> stmt_calls a
| SSeq (a, b) -> app (stmt_calls a) (stmt_calls b)
| SIf (_, a, b) -> app (stmt_calls a) (stmt_calls b)
| SWhile (_, b) -> stmt_calls b
| SWhileVar (_, _, b) -> stmt_calls b

(** val ghost_root_calls : gstmt -> Zarith_shim.z list **)

let rec ghost_root_calls = function
| SGhost a -> stmt_calls a
| SSeq (a, b) -> app (ghost_root_calls a) (ghost_root_calls b)
| SIf (_, a, b) -> app (ghost_root_calls a) (ghost_root_calls b)
| SWhile (_, b) -> ghost_root_calls b
| SWhileVar (_, _, b) -> ghost_root_calls b
| _ -> []

(** val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_mem x = function
| [] -> false
| y :: r -> (||) (Zarith_shim.z_eqb x y) (z_mem x r)

(** val direct_callees : gtfenv -> Zarith_shim.z -> Zarith_shim.z list **)

let direct_callees tfe g =
  match gtf_find tfe g with
  | Some fg -> stmt_calls fg.gft_body
  | None -> []

(** val add_unique :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec add_unique acc = function
| [] -> acc
| x :: r -> add_unique (if z_mem x acc then acc else x :: acc) r

(** val reach_iter :
    gtfenv -> int -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec reach_iter tfe fuel vis =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> vis)
    (fun k ->
    let next = add_unique vis (flat_map (direct_callees tfe) vis) in
    if Nat.eqb (length next) (length vis) then vis else reach_iter tfe k next)
    fuel

(** val closed_under_calls : gtfenv -> Zarith_shim.z list -> bool **)

let closed_under_calls tfe vis =
  forallb (fun g -> forallb (fun h -> z_mem h vis) (direct_callees tfe g)) vis

(** val reachable_funs :
    gtfenv -> Zarith_shim.z list -> Zarith_shim.z list **)

let reachable_funs tfe roots =
  reach_iter tfe (Stdlib.succ (length tfe)) (add_unique [] roots)

(** val reach_pos : gtfenv -> Zarith_shim.z -> Zarith_shim.z list **)

let reach_pos tfe g =
  reach_iter tfe (Stdlib.succ (length tfe))
    (add_unique [] (direct_callees tfe g))

(** val chk_g_body : ginfo -> gtfenv -> gstmt -> bool **)

let rec chk_g_body gi tfe = function
| SSkip -> true
| SInstr i ->
  (match i with
   | ISet (lv, _) -> lv_ok_g gi lv
   | IAddr (p, x) -> (&&) (addr_ok gi p x) (gi.gi_ghost p)
   | IBuiltin (lv, _) -> lv_ok_g gi lv
   | IAsm (lv, _) -> lv_ok_g gi lv
   | ICall g ->
     (match gtf_find tfe g with
      | Some fg -> fg.gft_terminates_ok
      | None -> false))
| SGhost a -> chk_g_body gi tfe a
| SSeq (a, b) -> (&&) (chk_g_body gi tfe a) (chk_g_body gi tfe b)
| SIf (_, a, b) -> (&&) (chk_g_body gi tfe a) (chk_g_body gi tfe b)
| SWhile (_, _) -> false
| SWhileVar (_, _, b) -> chk_g_body gi tfe b

(** val chk_mixed_term : ginfo -> gtfenv -> gstmt -> bool **)

let rec chk_mixed_term gi tfe = function
| SSkip -> true
| SInstr i -> instr_ok_ng gi i
| SGhost a -> chk_g_body gi tfe a
| SSeq (a, b) -> (&&) (chk_mixed_term gi tfe a) (chk_mixed_term gi tfe b)
| SIf (e, a, b) ->
  (&&) ((&&) (negb (reads_ghost gi e)) (chk_mixed_term gi tfe a))
    (chk_mixed_term gi tfe b)
| SWhile (e, b) -> (&&) (negb (reads_ghost gi e)) (chk_mixed_term gi tfe b)
| SWhileVar (_, e, b) ->
  (&&) (negb (reads_ghost gi e)) (chk_mixed_term gi tfe b)

(** val gfun_ok : ginfo -> gtfenv -> Zarith_shim.z -> bool **)

let gfun_ok gi tfe g =
  match gtf_find tfe g with
  | Some fg ->
    (&&)
      ((&&) ((&&) fg.gft_terminates_ok (chk_g_body gi tfe fg.gft_body))
        (closed_under_calls tfe (reach_pos tfe g)))
      ((||) fg.gft_has_decreases (negb (z_mem g (reach_pos tfe g))))
  | None -> false

(** val ghost_check_term : ginfo -> gtfenv -> gstmt -> bool **)

let ghost_check_term gi tfe s =
  let vis = reachable_funs tfe (ghost_root_calls s) in
  (&&) ((&&) (chk_mixed_term gi tfe s) (closed_under_calls tfe vis))
    (forallb (gfun_ok gi tfe) vis)

(** val aloc_eqb : aloc -> aloc -> bool **)

let aloc_eqb a b =
  match a with
  | ADeref (i, d) ->
    (match b with
     | ADeref (j, e) -> (&&) (Nat.eqb i j) (Nat.eqb d e)
     | _ -> false)
  | AElem i -> (match b with
                | AElem j -> Nat.eqb i j
                | _ -> false)
  | ARange i -> (match b with
                 | ARange j -> Nat.eqb i j
                 | _ -> false)
  | AField (i, d) ->
    (match b with
     | AField (j, e) -> (&&) (Nat.eqb i j) (Nat.eqb d e)
     | _ -> false)
  | AVarargs -> (match b with
                 | AVarargs -> true
                 | _ -> false)
  | AGlobals -> (match b with
                 | AGlobals -> true
                 | _ -> false)
  | AAll -> (match b with
             | AAll -> true
             | _ -> false)

(** val aloc_covers : aloc -> aloc -> bool **)

let aloc_covers a l =
  match a with
  | ARange i ->
    (match l with
     | ADeref (j, d) ->
       ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> aloc_eqb a l)
          (fun n0 ->
          (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ -> Nat.eqb i j)
            (fun _ -> aloc_eqb a l)
            n0)
          d)
     | _ -> aloc_eqb a l)
  | AAll -> true
  | _ -> aloc_eqb a l

(** val covers : aclause -> aloc -> bool **)

let covers c l =
  match c with
  | Some ls -> existsb (fun a -> aloc_covers a l) ls
  | None -> true

(** val mapi_from : (int -> 'a1 -> 'a2) -> int -> 'a1 list -> 'a2 list **)

let rec mapi_from f k = function
| [] -> []
| x :: r -> (f k x) :: (mapi_from f (Stdlib.succ k) r)

(** val is_ptr_ty : cty -> bool **)

let is_ptr_ty = function
| CPtr (_, _) -> true
| _ -> false

(** val up_param : int -> cty -> aloc list **)

let up_param i = function
| CPtr (c, u) ->
  if (||) (is_ptr_ty u) c
  then []
  else (match u with
        | CChar -> (ARange i) :: []
        | CVoid -> (ARange i) :: []
        | _ -> (AElem i) :: [])
| _ -> []

(** val infer_up : proto -> aclause **)

let infer_up pr =
  Some (concat (mapi_from up_param 0 pr.pr_params))

(** val vlocs : int -> int -> cty -> aloc list **)

let rec vlocs i d = function
| CPtr (c, u) ->
  app (if c then [] else (ADeref (i, (Stdlib.succ d))) :: [])
    (vlocs i (Stdlib.succ d) u)
| CStruct ptr_fields -> if ptr_fields then (AField (i, d)) :: [] else []
| _ -> []

(** val infer_v : proto -> aclause **)

let infer_v pr =
  Some
    (AGlobals :: (app (if pr.pr_variadic then AVarargs :: [] else [])
                   (concat
                     (mapi_from (fun i t0 -> vlocs i 0 t0) 0 pr.pr_params))))

(** val populate_assigns :
    (proto -> aclause) -> gmode -> bool -> proto -> aclause **)

let populate_assigns infer m has_body pr =
  match m with
  | GMAcsl -> None
  | GMFramac -> infer pr
  | GMSafe -> if has_body then Some [] else None

(** val populate_assigns_up : gmode -> bool -> proto -> aclause **)

let populate_assigns_up =
  populate_assigns infer_up

(** val populate_assigns_v : gmode -> bool -> proto -> aclause **)

let populate_assigns_v =
  populate_assigns infer_v

(** val populate_allocates_up : gmode -> bool -> aloc list option **)

let populate_allocates_up m has_body =
  match m with
  | GMSafe -> if has_body then Some [] else None
  | _ -> Some []

(** val populate_allocates_v : gmode -> bool -> aloc list option **)

let populate_allocates_v m has_body = match has_body with
| true -> populate_allocates_up m has_body
| false -> None

(** val asm_assigns_up : asm_stmt -> asmloc list **)

let asm_assigns_up a =
  app (map (fun x -> ALObj x) a.asm_outs)
    (concat
      (map (fun i -> match i with
                     | AInPtr k -> (ALThrough k) :: []
                     | _ -> [])
        a.asm_ins))

(** val asm_assigns_v : asm_stmt -> asmloc list **)

let asm_assigns_v a =
  if a.asm_memory then ALAll :: [] else asm_assigns_up a

(** val asmloc_eqb : asmloc -> asmloc -> bool **)

let asmloc_eqb a b =
  match a with
  | ALObj x -> (match b with
                | ALObj y -> Nat.eqb x y
                | _ -> false)
  | ALThrough x -> (match b with
                    | ALThrough y -> Nat.eqb x y
                    | _ -> false)
  | ALAll -> (match b with
              | ALAll -> true
              | _ -> false)

(** val asm_covers : asmloc list -> asmloc -> bool **)

let asm_covers ls l =
  existsb (fun a -> match a with
                    | ALAll -> true
                    | _ -> asmloc_eqb a l) ls

(** val qabs : q -> q **)

let qabs x =
  let { qnum = n0; qden = d } = x in
  { qnum = (Zarith_shim.z_abs n0); qden = d }

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan of bool * Zarith_shim.z
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val fF2B :
    Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float **)

let fF2B _ _ = function
| F754_zero s -> B754_zero s
| F754_infinity s -> B754_infinity s
| F754_nan (b, pl) -> B754_nan (b, pl)
| F754_finite (s, m, e) -> B754_finite (s, m, e)

(** val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z **)

let rec p_mod_two_p p n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Zarith_shim.z_zero)
    (fun m ->
    Zarith_shim.z_pos_case
      (fun q0 -> Zarith_shim.z_succ_double (p_mod_two_p q0 m))
      (fun q0 -> Zarith_shim.z_double (p_mod_two_p q0 m))
      (fun _ -> Zarith_shim.z_one)
      p)
    n0

(** val split_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (bool * Zarith_shim.z) * Zarith_shim.z **)

let split_bits mw ew x =
  let mm = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw in
  let em = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew in
  (((Zarith_shim.z_leb (Zarith_shim.z_mul mm em) x),
  (Zarith_shim.z_fmod x mm)),
  (Zarith_shim.z_fmod (Zarith_shim.z_fdiv x mm) em))

(** val binary_float_of_bits_aux :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float **)

let binary_float_of_bits_aux mw ew =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  (fun x ->
  let (p, ex) = split_bits mw ew x in
  let (sx, mx) = p in
  if Zarith_shim.z_eqb ex Zarith_shim.z_zero
  then (Zarith_shim.z_case
          (fun _ -> F754_zero sx)
          (fun px -> F754_finite (sx, px, (emin prec emax)))
          (fun _ -> F754_nan (false, Zarith_shim.z_one))
          mx)
  else if Zarith_shim.z_eqb ex
            (Zarith_shim.z_sub
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
              Zarith_shim.z_one)
       then (Zarith_shim.z_case
               (fun _ -> F754_infinity sx)
               (fun plx -> F754_nan (sx, plx))
               (fun _ -> F754_nan (false, Zarith_shim.z_one))
               mx)
       else (Zarith_shim.z_case
               (fun _ -> F754_nan (false, Zarith_shim.z_one))
               (fun px -> F754_finite (sx, px,
               (Zarith_shim.z_sub (Zarith_shim.z_add ex (emin prec emax))
                 Zarith_shim.z_one)))
               (fun _ -> F754_nan (false,
               Zarith_shim.z_one))
               (Zarith_shim.z_add mx
                 (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw))))

(** val binary_float_of_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float **)

let binary_float_of_bits mw ew x =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  fF2B prec emax (binary_float_of_bits_aux mw ew x)

type binary64 = binary_float

(** val b64_of_bits : Zarith_shim.z -> binary64 **)

let b64_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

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

  (** val repr : Zarith_shim.z -> int **)

  let repr =
    coq_Z_mod_modulus
 end

type float = binary64

module Float =
 struct
  (** val of_bits : Int64.int -> float **)

  let of_bits b =
    b64_of_bits (Int64.unsigned b)
 end

(** val b64 : Zarith_shim.z -> float **)

let b64 bits =
  Float.of_bits (Int64.repr bits)

(** val qme : Zarith_shim.z -> Zarith_shim.z -> q **)

let qme z0 e =
  if Zarith_shim.z_leb Zarith_shim.z_zero e
  then inject_Z
         (Zarith_shim.z_mul z0
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) e))
  else { qnum = z0; qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_opp e))) }

type ext =
| XNaN
| XNegInf
| XPosInf
| XFin of q

(** val ext_of : float -> ext **)

let ext_of = function
| B754_zero _ -> XFin { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| B754_infinity s -> if s then XNegInf else XPosInf
| B754_nan (_, _) -> XNaN
| B754_finite (s, m, e) -> XFin (qme (if s then Zarith_shim.z_opp m else m) e)

(** val ext_bits : Zarith_shim.z -> ext **)

let ext_bits bits =
  ext_of (b64 bits)

(** val pow10 : Zarith_shim.z -> q **)

let pow10 z0 =
  if Zarith_shim.z_leb Zarith_shim.z_zero z0
  then inject_Z
         (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one))) z0)
  else { qnum = Zarith_shim.z_one; qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
             (Zarith_shim.z_2p Zarith_shim.z_one))) (Zarith_shim.z_opp z0))) }

(** val round_ne : q -> Zarith_shim.z **)

let round_ne x =
  let fl = Zarith_shim.z_fdiv x.qnum x.qden in
  let r = qminus x (inject_Z fl) in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ ->
     if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
          fl
     then fl
     else Zarith_shim.z_add fl Zarith_shim.z_one)
     (fun _ -> fl)
     (fun _ ->
     Zarith_shim.z_add fl Zarith_shim.z_one)
     (qcompare r { qnum = Zarith_shim.z_one; qden = (Zarith_shim.z_2p
       Zarith_shim.z_one) }))

(** val qltb : q -> q -> bool **)

let qltb x y =
  negb (qle_bool y x)

(** val log10_aux : int -> Zarith_shim.z -> Zarith_shim.z **)

let rec log10_aux fuel n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Zarith_shim.z_zero)
    (fun f ->
    if Zarith_shim.z_ltb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))
    then Zarith_shim.z_zero
    else Zarith_shim.z_add Zarith_shim.z_one
           (log10_aux f
             (Zarith_shim.z_fdiv n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one))))))
    fuel

(** val zlog10 : Zarith_shim.z -> Zarith_shim.z **)

let zlog10 n0 =
  log10_aux
    (Coq_Z.to_nat
      (Zarith_shim.z_add (Zarith_shim.z_log2 n0) Zarith_shim.z_one))
    n0

(** val q12 : q -> q **)

let q12 q0 =
  if qeq_bool q0 { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  else let a = qabs q0 in
       let l =
         Zarith_shim.z_sub (zlog10 (Zarith_shim.z_abs q0.qnum))
           (zlog10 q0.qden)
       in
       let k =
         if qltb a (pow10 l) then Zarith_shim.z_sub l Zarith_shim.z_one else l
       in
       let s =
         Zarith_shim.z_sub (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one))) k
       in
       let r = round_ne (qmult a (pow10 s)) in
       let v = qmult (inject_Z r) (pow10 (Zarith_shim.z_opp s)) in
       if qltb q0 { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       then qopp v
       else v

(** val ext_le : ext -> ext -> bool **)

let ext_le a b =
  match a with
  | XNaN -> false
  | XNegInf -> (match b with
                | XNaN -> false
                | _ -> true)
  | XPosInf -> (match b with
                | XPosInf -> true
                | _ -> false)
  | XFin x ->
    (match b with
     | XPosInf -> true
     | XFin y -> qle_bool x y
     | _ -> false)

(** val opt_lo_ok : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let opt_lo_ok lo z0 =
  match lo with
  | Some k -> Zarith_shim.z_leb k z0
  | None -> true

(** val opt_hi_ok : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let opt_hi_ok hi z0 =
  match hi with
  | Some k -> Zarith_shim.z_leb z0 k
  | None -> true

(** val in_gamma : ival -> cval -> bool **)

let in_gamma a v =
  match a with
  | ISmall l ->
    (match v with
     | VZ z0 -> existsb (Zarith_shim.z_eqb z0) l
     | VF _ -> false)
  | IItv (lo, hi, r, m) ->
    (match v with
     | VZ z0 ->
       (&&) ((&&) (Zarith_shim.z_leb lo z0) (Zarith_shim.z_leb z0 hi))
         ((||) (Zarith_shim.z_leb m Zarith_shim.z_one)
           (Zarith_shim.z_eqb (Zarith_shim.z_fmod (Zarith_shim.z_sub z0 r) m)
             Zarith_shim.z_zero))
     | VF _ -> false)
  | IFloat (lo, hi, nan) ->
    (match v with
     | VZ _ -> false
     | VF b ->
       (match ext_bits b with
        | XNaN -> nan
        | x -> (&&) (ext_le (ext_bits lo) x) (ext_le x (ext_bits hi))))
  | IItvOpt (lo, hi, r, m) ->
    (match v with
     | VZ z0 ->
       (&&) ((&&) (opt_lo_ok lo z0) (opt_hi_ok hi z0))
         ((||) (Zarith_shim.z_leb m Zarith_shim.z_one)
           (Zarith_shim.z_eqb (Zarith_shim.z_fmod (Zarith_shim.z_sub z0 r) m)
             Zarith_shim.z_zero))
     | VF _ -> false)
  | IFloatEmpty nan ->
    (match v with
     | VZ _ -> false
     | VF b -> (match ext_bits b with
                | XNaN -> nan
                | _ -> false))
  | IEmpty -> false

(** val eval_pred : apred -> cval -> bool **)

let rec eval_pred p v =
  match p with
  | PTrue -> true
  | PFalse -> false
  | PAnd (a, b) -> (&&) (eval_pred a v) (eval_pred b v)
  | POr (a, b) -> (||) (eval_pred a v) (eval_pred b v)
  | PEqZ k -> (match v with
               | VZ z0 -> Zarith_shim.z_eqb z0 k
               | VF _ -> false)
  | PGeZ k -> (match v with
               | VZ z0 -> Zarith_shim.z_leb k z0
               | VF _ -> false)
  | PLeZ k -> (match v with
               | VZ z0 -> Zarith_shim.z_leb z0 k
               | VF _ -> false)
  | PTruncModEq (m, r) ->
    (match v with
     | VZ z0 -> Zarith_shim.z_eqb (Zarith_shim.z_rem z0 m) r
     | VF _ -> false)
  | PFloorModEq (m, r) ->
    (match v with
     | VZ z0 ->
       Zarith_shim.z_eqb (Zarith_shim.z_rem (Zarith_shim.z_sub z0 r) m)
         Zarith_shim.z_zero
     | VF _ -> false)
  | PGeQ q0 ->
    (match v with
     | VZ z0 -> qle_bool q0 (inject_Z z0)
     | VF b -> ext_le (XFin q0) (ext_bits b))
  | PLeQ q0 ->
    (match v with
     | VZ z0 -> qle_bool (inject_Z z0) q0
     | VF b -> ext_le (ext_bits b) (XFin q0))
  | PIsNaN ->
    (match v with
     | VZ _ -> false
     | VF b -> (match ext_bits b with
                | XNaN -> true
                | _ -> false))

(** val small_pred : Zarith_shim.z list -> apred **)

let small_pred l =
  fold_right (fun k acc -> POr ((PEqZ k), acc)) PFalse l

(** val lo_pred : (q -> q) -> Zarith_shim.z -> apred **)

let lo_pred round lo =
  match ext_bits lo with
  | XFin q0 -> PGeQ (round q0)
  | _ -> PTrue

(** val hi_pred : (q -> q) -> Zarith_shim.z -> apred **)

let hi_pred round hi =
  match ext_bits hi with
  | XFin q0 -> PLeQ (round q0)
  | _ -> PTrue

(** val opt_lo_pred : Zarith_shim.z option -> apred **)

let opt_lo_pred = function
| Some k -> PGeZ k
| None -> PTrue

(** val opt_hi_pred : Zarith_shim.z option -> apred **)

let opt_hi_pred = function
| Some k -> PLeZ k
| None -> PTrue

(** val value2acsl_up : ival -> apred **)

let value2acsl_up = function
| ISmall l -> small_pred l
| IItv (lo, hi, r, m) ->
  PAnd ((PGeZ lo), (PAnd ((PLeZ hi),
    (if Zarith_shim.z_leb m Zarith_shim.z_one
     then PTrue
     else PTruncModEq (m, r)))))
| IFloat (lo, hi, nan) ->
  if nan then PFalse else PAnd ((lo_pred q12 lo), (hi_pred q12 hi))
| IItvOpt (lo, hi, r, m) ->
  PAnd ((opt_lo_pred lo), (PAnd ((opt_hi_pred hi),
    (if Zarith_shim.z_leb m Zarith_shim.z_one
     then PTrue
     else PTruncModEq (m, r)))))
| IFloatEmpty nan -> if nan then PFalse else PTrue
| IEmpty -> PTrue

(** val value2acsl_v : ival -> apred **)

let value2acsl_v = function
| ISmall l -> small_pred l
| IItv (lo, hi, r, m) ->
  PAnd ((PGeZ lo), (PAnd ((PLeZ hi),
    (if Zarith_shim.z_leb m Zarith_shim.z_one
     then PTrue
     else PFloorModEq (m, r)))))
| IFloat (lo, hi, nan) ->
  let range = PAnd ((lo_pred (fun q0 -> q0) lo), (hi_pred (fun q0 -> q0) hi))
  in
  if nan then POr (PIsNaN, range) else range
| IItvOpt (lo, hi, r, m) ->
  PAnd ((opt_lo_pred lo), (PAnd ((opt_hi_pred hi),
    (if Zarith_shim.z_leb m Zarith_shim.z_one
     then PTrue
     else PFloorModEq (m, r)))))
| IFloatEmpty nan -> if nan then PIsNaN else PTrue
| IEmpty -> PTrue

(** val api_local_status : emission list -> lstatus **)

let api_local_status =
  local_status

(** val api_reduce : cstatus -> hstat **)

let api_reduce =
  reduce

(** val api_merge : (emission * hstat) list -> lstatus -> cstatus **)

let api_merge res l =
  merge true res l

(** val api_merge_upstream : (emission * hstat) list -> lstatus -> cstatus **)

let api_merge_upstream res l =
  merge false res l

(** val api_consolidate : pdb -> Zarith_shim.z -> cstatus **)

let api_consolidate =
  consolidate

(** val api_consolidate_upstream :
    pdb -> Zarith_shim.z list -> Zarith_shim.z -> cstatus **)

let api_consolidate_upstream =
  consolidate_upstream

(** val api_dump : cstatus -> rtext **)

let api_dump =
  dump

(** val api_classify : cstatus -> rcat list -> rcat **)

let api_classify =
  classify_v

(** val api_classify_upstream : cstatus -> rcat list -> rcat **)

let api_classify_upstream =
  classify_up

(** val api_rsev : rcat -> Zarith_shim.z **)

let api_rsev =
  rsev

(** val api_proxy : callsite list -> cstatus **)

let api_proxy =
  proxy_v

(** val api_proxy_upstream : callsite list -> cstatus **)

let api_proxy_upstream =
  proxy_up

(** val api_ghost_check : ginfo -> gfenv -> gstmt -> bool **)

let api_ghost_check =
  ghost_check

(** val api_ghost_check_upstream : ginfo -> gfenv -> gstmt -> bool **)

let api_ghost_check_upstream =
  ghost_check_upstream

(** val api_ghost_check_term : ginfo -> gtfenv -> gstmt -> bool **)

let api_ghost_check_term =
  ghost_check_term

(** val api_ghost_exec : gfenv -> int -> gstmt -> gmem -> gmem option **)

let api_ghost_exec =
  gexec

(** val api_ghost_erase : gstmt -> gstmt **)

let api_ghost_erase =
  erase

(** val api_ghost_eval : gmem -> gexpr -> Zarith_shim.z **)

let api_ghost_eval =
  geval

(** val api_ghost_agree_on :
    ginfo -> Zarith_shim.z list -> gmem -> gmem -> bool **)

let api_ghost_agree_on gi locs m1 m2 =
  forallb (fun l -> (||) (gi.gi_ghost l) (Zarith_shim.z_eqb (m1 l) (m2 l)))
    locs

(** val api_infer_assigns : proto -> aclause **)

let api_infer_assigns =
  infer_v

(** val api_infer_assigns_upstream : proto -> aclause **)

let api_infer_assigns_upstream =
  infer_up

(** val api_populate_assigns : gmode -> bool -> proto -> aclause **)

let api_populate_assigns =
  populate_assigns_v

(** val api_populate_assigns_upstream : gmode -> bool -> proto -> aclause **)

let api_populate_assigns_upstream =
  populate_assigns_up

(** val api_populate_allocates : gmode -> bool -> aloc list option **)

let api_populate_allocates =
  populate_allocates_v

(** val api_populate_allocates_upstream :
    gmode -> bool -> aloc list option **)

let api_populate_allocates_upstream =
  populate_allocates_up

(** val api_covers : aclause -> aloc -> bool **)

let api_covers =
  covers

(** val api_asm_assigns : asm_stmt -> asmloc list **)

let api_asm_assigns =
  asm_assigns_v

(** val api_asm_assigns_upstream : asm_stmt -> asmloc list **)

let api_asm_assigns_upstream =
  asm_assigns_up

(** val api_asm_covers : asmloc list -> asmloc -> bool **)

let api_asm_covers =
  asm_covers

(** val api_value2acsl : ival -> apred **)

let api_value2acsl =
  value2acsl_v

(** val api_value2acsl_upstream : ival -> apred **)

let api_value2acsl_upstream =
  value2acsl_up

(** val api_eval_pred : apred -> cval -> bool **)

let api_eval_pred =
  eval_pred

(** val api_in_gamma : ival -> cval -> bool **)

let api_in_gamma =
  in_gamma

(** val api_ext_bits : Zarith_shim.z -> ext **)

let api_ext_bits =
  ext_bits

(** val api_q12 : q -> q **)

let api_q12 =
  q12
