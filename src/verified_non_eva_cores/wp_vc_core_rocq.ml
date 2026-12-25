
(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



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

(** val seq : int -> int -> int list **)

let rec seq start len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Stdlib.succ start) len0))
    len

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

type var = int

type mem = var -> Zarith_shim.z -> Zarith_shim.z

(** val upd : mem -> var -> Zarith_shim.z -> Zarith_shim.z -> mem **)

let upd m x i v y j =
  if (&&) (Nat.eqb y x) (Zarith_shim.z_eqb j i) then v else m y j

(** val mem0 : mem **)

let mem0 _ _ =
  Zarith_shim.z_zero

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OLt
| OLe
| OEq
| ONe
| OLand
| OLor
| OBand
| OBor
| OBxor
| OShl
| OShr

(** val b2z : bool -> Zarith_shim.z **)

let b2z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val binop_sem :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let binop_sem o a b =
  match o with
  | OAdd -> Zarith_shim.z_add a b
  | OSub -> Zarith_shim.z_sub a b
  | OMul -> Zarith_shim.z_mul a b
  | ODiv -> Zarith_shim.z_quot a b
  | OMod -> Zarith_shim.z_rem a b
  | OLt -> b2z (Zarith_shim.z_ltb a b)
  | OLe -> b2z (Zarith_shim.z_leb a b)
  | OEq -> b2z (Zarith_shim.z_eqb a b)
  | ONe -> b2z (negb (Zarith_shim.z_eqb a b))
  | OLand ->
    b2z
      ((&&) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))
  | OLor ->
    b2z
      ((||) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))
  | OBand -> Zarith_shim.z_land a b
  | OBor -> Zarith_shim.z_lor a b
  | OBxor -> Zarith_shim.z_lxor a b
  | OShl -> Zarith_shim.z_shiftl a b
  | OShr -> Zarith_shim.z_shiftr a b

type expr =
| EConst of Zarith_shim.z
| EVar of var
| EIdx of var * expr
| EBin of binop * expr * expr
| ENeg of expr
| ENot of expr

type label =
| LHere
| LPre
| LOld
| LPost
| LInit
| LLoopEntry
| LLoopCurrent
| LStmt of int
| LLoop of int
| LIter of int
| LCallSite

type aloc =
| ALoc of var * Zarith_shim.z
| ARange of var * Zarith_shim.z * Zarith_shim.z
| AAll of var

type rel =
| RLt
| RLe
| REq
| RNe

(** val rel_dec : rel -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rel_dec r a b =
  match r with
  | RLt -> Zarith_shim.z_ltb a b
  | RLe -> Zarith_shim.z_leb a b
  | REq -> Zarith_shim.z_eqb a b
  | RNe -> negb (Zarith_shim.z_eqb a b)

type term =
| TConst of Zarith_shim.z
| TVar of var
| TIdx of var * term
| TLog of int
| TResult
| TBin of binop * term * term
| TNeg of term
| TNot of term
| TAt of term * label

type pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImp of pred * pred
| PForall of int * pred
| PExists of int * pred
| PAt of pred * label
| PLet of var * term * term * pred
| PBind of var list * term list * pred
| PHavoc of aloc list * pred
| PSnap of label * pred
| PSetRes of term * pred
| PForallRes of pred

type stmt =
| SSkip
| SAssign of var * expr
| SStore of var * expr * expr
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt
| SWhile of int * pred * aloc list * term option * expr * stmt
| SBreak
| SContinue
| SReturn of expr
| SAssert of pred
| SLabel of int * stmt
| SSwitch of expr * cases
| SCall of var * int * expr list
and cases =
| CNil
| CCase of Zarith_shim.z option * stmt * cases

(** val select_case : Zarith_shim.z -> cases -> cases option **)

let rec select_case v cs = match cs with
| CNil -> None
| CCase (v0, _, rest) ->
  (match v0 with
   | Some z0 -> if Zarith_shim.z_eqb z0 v then Some cs else select_case v rest
   | None -> select_case v rest)

(** val select_default : cases -> cases **)

let rec select_default cs = match cs with
| CNil -> CNil
| CCase (v, _, rest) ->
  (match v with
   | Some _ -> select_default rest
   | None -> cs)

(** val select : Zarith_shim.z -> cases -> cases **)

let select v cs =
  match select_case v cs with
  | Some c -> c
  | None -> select_default cs

(** val norm_label_here : label -> label **)

let norm_label_here l = match l with
| LOld -> LPre
| LPost -> LHere
| LLoopCurrent -> LHere
| _ -> l

type lterm =
| LVar of int
| LBnd of int
| LCst of Zarith_shim.z
| LOp of binop * lterm * lterm
| LNeg of lterm
| LWrap of Zarith_shim.z * Zarith_shim.z * lterm
| LIte of lterm * lterm * lterm

type lform =
| FTrue
| FFalse
| FCmp of rel * lterm * lterm
| FNot of lform
| FAnd of lform * lform
| FOr of lform * lform
| FImp of lform * lform
| FXor of lform * lform
| FSep of lterm * lterm * lterm * lterm
| FForall of lform
| FExists of lform

type genv = int -> Zarith_shim.z

(** val wrap :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let wrap lo hi a =
  Zarith_shim.z_add lo
    (Zarith_shim.z_fmod (Zarith_shim.z_sub a lo)
      (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one))

(** val leval : genv -> Zarith_shim.z list -> lterm -> Zarith_shim.z **)

let rec leval g b = function
| LVar n0 -> g n0
| LBnd k -> nth k b Zarith_shim.z_zero
| LCst z0 -> z0
| LOp (o, x, y) -> binop_sem o (leval g b x) (leval g b y)
| LNeg x -> Zarith_shim.z_opp (leval g b x)
| LWrap (lo, hi, x) -> wrap lo hi (leval g b x)
| LIte (c, x, y) ->
  if Zarith_shim.z_eqb (leval g b c) Zarith_shim.z_zero
  then leval g b y
  else leval g b x

(** val sep_dec :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sep_dec p lp q lq =
  (||)
    ((||)
      ((||) (Zarith_shim.z_leb lp Zarith_shim.z_zero)
        (Zarith_shim.z_leb lq Zarith_shim.z_zero))
      (Zarith_shim.z_leb (Zarith_shim.z_add p lp) q))
    (Zarith_shim.z_leb (Zarith_shim.z_add q lq) p)

(** val fdec : genv -> Zarith_shim.z list -> lform -> bool **)

let rec fdec g b = function
| FTrue -> true
| FCmp (r, x, y) -> rel_dec r (leval g b x) (leval g b y)
| FNot p -> negb (fdec g b p)
| FAnd (p, q) -> (&&) (fdec g b p) (fdec g b q)
| FOr (p, q) -> (||) (fdec g b p) (fdec g b q)
| FImp (p, q) -> (||) (negb (fdec g b p)) (fdec g b q)
| FXor (p, q) -> xorb (fdec g b p) (fdec g b q)
| FSep (p, lp, q, lq) ->
  sep_dec (leval g b p) (leval g b lp) (leval g b q) (leval g b lq)
| _ -> false

type step =
| Have of lform
| When of lform
| Core of lform
| Init of lform
| Typ of lform
| Branch of lform * seqn * seqn
| Either of alts
and seqn =
| SNil
| SCons of step * seqn
and alts =
| ANil
| ACons of seqn * alts

type sequent = { hyps : seqn; goal : lform }

(** val sapp : seqn -> seqn -> seqn **)

let rec sapp a b =
  match a with
  | SNil -> b
  | SCons (s, r) -> SCons (s, (sapp r b))

(** val tclosed : lterm -> bool **)

let rec tclosed = function
| LBnd _ -> false
| LOp (_, a, b) -> (&&) (tclosed a) (tclosed b)
| LNeg a -> tclosed a
| LWrap (_, _, a) -> tclosed a
| LIte (c, a, b) -> (&&) ((&&) (tclosed c) (tclosed a)) (tclosed b)
| _ -> true

(** val tocc : int -> lterm -> bool **)

let rec tocc x = function
| LVar n0 -> Nat.eqb n0 x
| LOp (_, a, b) -> (||) (tocc x a) (tocc x b)
| LNeg a -> tocc x a
| LWrap (_, _, a) -> tocc x a
| LIte (c, a, b) -> (||) ((||) (tocc x c) (tocc x a)) (tocc x b)
| _ -> false

(** val simp_seqn : seqn -> seqn option **)

let rec simp_seqn = function
| SNil -> Some SNil
| SCons (s, r) ->
  (match s with
   | Have p ->
     (match p with
      | FTrue -> simp_seqn r
      | FFalse -> None
      | _ -> option_map (fun x -> SCons (s, x)) (simp_seqn r))
   | When p ->
     (match p with
      | FTrue -> simp_seqn r
      | FFalse -> None
      | _ -> option_map (fun x -> SCons (s, x)) (simp_seqn r))
   | Core p ->
     (match p with
      | FFalse -> None
      | _ -> option_map (fun x -> SCons (s, x)) (simp_seqn r))
   | Branch (c, a, b) ->
     (match c with
      | FTrue -> option_map (sapp a) (simp_seqn r)
      | FFalse -> option_map (sapp b) (simp_seqn r)
      | _ -> option_map (fun x -> SCons (s, x)) (simp_seqn r))
   | _ -> option_map (fun x -> SCons (s, x)) (simp_seqn r))

(** val simp : sequent -> sequent option **)

let simp s =
  match s.goal with
  | FTrue -> None
  | _ -> option_map (fun q -> { hyps = q; goal = s.goal }) (simp_seqn s.hyps)

(** val fweak : (lform -> bool) -> bool -> lform -> lform **)

let rec fweak acc pos p = match p with
| FCmp (_, _, _) -> if acc p then p else if pos then FTrue else FFalse
| FNot q -> FNot (fweak acc (negb pos) q)
| FAnd (a, b) -> FAnd ((fweak acc pos a), (fweak acc pos b))
| FOr (a, b) -> FOr ((fweak acc pos a), (fweak acc pos b))
| FImp (a, b) -> FImp ((fweak acc (negb pos) a), (fweak acc pos b))
| FSep (_, _, _, _) -> if acc p then p else if pos then FTrue else FFalse
| FForall q -> FForall (fweak acc pos q)
| FExists q -> FExists (fweak acc pos q)
| _ -> p

(** val filter_step : bool -> (lform -> bool) -> step -> step **)

let rec filter_step keep_cond acc = function
| Have p -> Have (fweak acc true p)
| When p -> When (fweak acc true p)
| Core p -> Core (fweak acc true p)
| Init p -> Init (fweak acc true p)
| Typ p -> Typ (fweak acc true p)
| Branch (c, a, b) ->
  Branch ((if keep_cond then c else fweak acc true c),
    (filter_seqn keep_cond acc a), (filter_seqn keep_cond acc b))
| Either al -> Either (filter_alts keep_cond acc al)

(** val filter_seqn : bool -> (lform -> bool) -> seqn -> seqn **)

and filter_seqn keep_cond acc = function
| SNil -> SNil
| SCons (s, r) ->
  SCons ((filter_step keep_cond acc s), (filter_seqn keep_cond acc r))

(** val filter_alts : bool -> (lform -> bool) -> alts -> alts **)

and filter_alts keep_cond acc = function
| ANil -> ANil
| ACons (q, r) ->
  ACons ((filter_seqn keep_cond acc q), (filter_alts keep_cond acc r))

(** val filter_seq : (lform -> bool) -> sequent -> sequent **)

let filter_seq acc s =
  { hyps = (filter_seqn true acc s.hyps); goal = s.goal }

type tactic = sequent -> sequent list option

(** val with_hyp : sequent -> lform -> lform -> sequent **)

let with_hyp s p g =
  { hyps = (SCons ((Have p), s.hyps)); goal = g }

(** val lc : Zarith_shim.z -> lterm **)

let lc z0 =
  LCst z0

(** val cmp : rel -> lterm -> lterm -> lform **)

let cmp r a b =
  FCmp (r, a, b)

(** val tac_split : tactic **)

let tac_split s =
  match s.goal with
  | FAnd (p, q) ->
    Some ({ hyps = s.hyps; goal = p } :: ({ hyps = s.hyps; goal = q } :: []))
  | FImp (p, q) -> Some ((with_hyp s p q) :: [])
  | FXor (p, q) ->
    Some ({ hyps = s.hyps; goal = (FOr (p, q)) } :: ({ hyps = s.hyps; goal =
      (FImp (p, (FNot q))) } :: ({ hyps = s.hyps; goal = (FImp (q, (FNot
      p))) } :: [])))
  | _ -> None

(** val tac_nf_xor : tactic **)

let tac_nf_xor s =
  match s.goal with
  | FXor (p, q) ->
    Some ({ hyps = s.hyps; goal = (FOr (p, q)) } :: ({ hyps = s.hyps; goal =
      (FOr ((FNot p), (FNot q))) } :: []))
  | _ -> None

(** val zrange : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let zrange lo hi =
  map (fun i -> Zarith_shim.z_add lo (Z.of_nat i))
    (seq 0
      (Z.to_nat
        (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one)))

(** val tac_range : lterm -> Zarith_shim.z -> Zarith_shim.z -> tactic **)

let tac_range e lo hi s =
  if tclosed e
  then Some
         (app ((with_hyp s (cmp RLt e (lc lo)) s.goal) :: [])
           (app
             (map (fun v -> with_hyp s (cmp REq e (lc v)) s.goal)
               (zrange lo hi))
             ((with_hyp s (cmp RLt (lc hi) e) s.goal) :: [])))
  else None

(** val focc : int -> lform -> bool **)

let rec focc x = function
| FCmp (_, a, b) -> (||) (tocc x a) (tocc x b)
| FNot p -> focc x p
| FAnd (p, q) -> (||) (focc x p) (focc x q)
| FOr (p, q) -> (||) (focc x p) (focc x q)
| FImp (p, q) -> (||) (focc x p) (focc x q)
| FXor (p, q) -> (||) (focc x p) (focc x q)
| FSep (p, lp, q, lq) ->
  (||) ((||) ((||) (tocc x p) (tocc x lp)) (tocc x q)) (tocc x lq)
| FForall p -> focc x p
| FExists p -> focc x p
| _ -> false

(** val binop_eqb : binop -> binop -> bool **)

let binop_eqb a b =
  match a with
  | OAdd -> (match b with
             | OAdd -> true
             | _ -> false)
  | OSub -> (match b with
             | OSub -> true
             | _ -> false)
  | OMul -> (match b with
             | OMul -> true
             | _ -> false)
  | ODiv -> (match b with
             | ODiv -> true
             | _ -> false)
  | OMod -> (match b with
             | OMod -> true
             | _ -> false)
  | OLt -> (match b with
            | OLt -> true
            | _ -> false)
  | OLe -> (match b with
            | OLe -> true
            | _ -> false)
  | OEq -> (match b with
            | OEq -> true
            | _ -> false)
  | ONe -> (match b with
            | ONe -> true
            | _ -> false)
  | OLand -> (match b with
              | OLand -> true
              | _ -> false)
  | OLor -> (match b with
             | OLor -> true
             | _ -> false)
  | OBand -> (match b with
              | OBand -> true
              | _ -> false)
  | OBor -> (match b with
             | OBor -> true
             | _ -> false)
  | OBxor -> (match b with
              | OBxor -> true
              | _ -> false)
  | OShl -> (match b with
             | OShl -> true
             | _ -> false)
  | OShr -> (match b with
             | OShr -> true
             | _ -> false)

(** val lterm_eqb : lterm -> lterm -> bool **)

let rec lterm_eqb a b =
  match a with
  | LVar n0 -> (match b with
                | LVar m -> Nat.eqb n0 m
                | _ -> false)
  | LBnd n0 -> (match b with
                | LBnd m -> Nat.eqb n0 m
                | _ -> false)
  | LCst z0 -> (match b with
                | LCst w -> Zarith_shim.z_eqb z0 w
                | _ -> false)
  | LOp (o, x, y) ->
    (match b with
     | LOp (o', x', y') ->
       (&&) ((&&) (binop_eqb o o') (lterm_eqb x x')) (lterm_eqb y y')
     | _ -> false)
  | LNeg x -> (match b with
               | LNeg x' -> lterm_eqb x x'
               | _ -> false)
  | LWrap (l, h, x) ->
    (match b with
     | LWrap (l', h', x') ->
       (&&) ((&&) (Zarith_shim.z_eqb l l') (Zarith_shim.z_eqb h h'))
         (lterm_eqb x x')
     | _ -> false)
  | LIte (c, x, y) ->
    (match b with
     | LIte (c', x', y') ->
       (&&) ((&&) (lterm_eqb c c') (lterm_eqb x x')) (lterm_eqb y y')
     | _ -> false)

(** val trepl : lterm -> lterm -> lterm -> lterm **)

let rec trepl u v t =
  if lterm_eqb t u
  then v
  else (match t with
        | LOp (o, x, y) -> LOp (o, (trepl u v x), (trepl u v y))
        | LNeg x -> LNeg (trepl u v x)
        | LWrap (lo, hi, x) -> LWrap (lo, hi, (trepl u v x))
        | LIte (c, x, y) -> LIte ((trepl u v c), (trepl u v x), (trepl u v y))
        | _ -> t)

(** val frepl : lterm -> lterm -> lform -> lform **)

let rec frepl u v f = match f with
| FCmp (r, a, b) -> FCmp (r, (trepl u v a), (trepl u v b))
| FNot p -> FNot (frepl u v p)
| FAnd (p, q) -> FAnd ((frepl u v p), (frepl u v q))
| FOr (p, q) -> FOr ((frepl u v p), (frepl u v q))
| FImp (p, q) -> FImp ((frepl u v p), (frepl u v q))
| FXor (p, q) -> FXor ((frepl u v p), (frepl u v q))
| FSep (p, lp, q, lq) ->
  FSep ((trepl u v p), (trepl u v lp), (trepl u v q), (trepl u v lq))
| FForall p -> FForall (frepl u v p)
| FExists p -> FExists (frepl u v p)
| _ -> f

(** val nonneg : lterm -> lform **)

let nonneg a =
  cmp RLe (lc Zarith_shim.z_zero) a

(** val tac_congruence : sequent -> sequent list option **)

let tac_congruence s =
  match s.goal with
  | FCmp (r, x, b) ->
    (match r with
     | RLe ->
       (match x with
        | LOp (o, a, y) ->
          (match o with
           | ODiv ->
             (match y with
              | LCst k ->
                if (&&)
                     ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero k)
                       (tclosed a))
                     (tclosed b)
                then Some ({ hyps = s.hyps; goal = (nonneg a) } :: ({ hyps =
                       s.hyps; goal =
                       (cmp RLt a (LOp (OMul, (lc k), (LOp (OAdd, b,
                         (lc Zarith_shim.z_one)))))) } :: []))
                else None
              | _ -> None)
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val tac_compute_ite : lterm -> lterm -> lterm -> tactic **)

let tac_compute_ite c x y s =
  if (&&) ((&&) (tclosed c) (tclosed x)) (tclosed y)
  then let t = LIte (c, x, y) in
       Some
       ((with_hyp s (cmp RNe c (lc Zarith_shim.z_zero)) (frepl t x s.goal)) :: (
       (with_hyp s (cmp REq c (lc Zarith_shim.z_zero)) (frepl t y s.goal)) :: []))
  else None

(** val sep_cases : lterm -> lterm -> lterm -> lterm -> lform **)

let sep_cases p lp q lq =
  FOr ((cmp RLe lp (lc Zarith_shim.z_zero)), (FOr
    ((cmp RLe lq (lc Zarith_shim.z_zero)), (FOr
    ((cmp RLe (LOp (OAdd, p, lp)) q), (cmp RLe (LOp (OAdd, q, lq)) p))))))

(** val tac_separated : tactic **)

let tac_separated s =
  match s.goal with
  | FNot p0 ->
    (match p0 with
     | FSep (p, lp, q, lq) ->
       Some ((with_hyp s (sep_cases p lp q lq) FFalse) :: [])
     | _ -> None)
  | _ -> None

type bclause = { b_guard : (var * Zarith_shim.z) option; b_locs : aloc list }

(** val guard_holds : mem -> bclause -> bool **)

let guard_holds m c =
  match c.b_guard with
  | Some p -> let (x, z0) = p in Zarith_shim.z_eqb (m x Zarith_shim.z_zero) z0
  | None -> true

type frame = aloc list option

(** val frame_fixed : mem -> bclause list -> frame **)

let frame_fixed m cls =
  match filter (guard_holds m) cls with
  | [] -> None
  | b :: l -> Some (flat_map (fun b0 -> b0.b_locs) (b :: l))

type call_kind =
| Direct of int
| Indirect of int list option

(** val dead_exit_fixed : call_kind list -> bool **)

let dead_exit_fixed ks =
  forallb (fun k ->
    match k with
    | Direct _ -> false
    | Indirect targets ->
      (match targets with
       | Some l -> (match l with
                    | [] -> true
                    | _ :: _ -> false)
       | None -> false))
    ks

(** val to_int64 : Zarith_shim.z -> Zarith_shim.z option **)

let to_int64 z0 =
  if (&&)
       (Zarith_shim.z_leb
         (Zarith_shim.z_opp
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
         z0)
       (Zarith_shim.z_ltb z0
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  then Some z0
  else None

(** val sig_fixed : int -> int list **)

let sig_fixed nl =
  seq 0 nl

(** val step_dec : genv -> step -> bool **)

let rec step_dec g = function
| Have p -> fdec g [] p
| When p -> fdec g [] p
| Core p -> fdec g [] p
| Init p -> fdec g [] p
| Typ p -> fdec g [] p
| Branch (c, a, b) -> if fdec g [] c then seqn_dec g a else seqn_dec g b
| Either al -> alts_dec g al

(** val seqn_dec : genv -> seqn -> bool **)

and seqn_dec g = function
| SNil -> true
| SCons (s, rest) -> (&&) (step_dec g s) (seqn_dec g rest)

(** val alts_dec : genv -> alts -> bool **)

and alts_dec g = function
| ANil -> false
| ACons (q, rest) -> (||) (seqn_dec g q) (alts_dec g rest)

(** val seq_holds : genv -> sequent -> bool **)

let seq_holds g s =
  (||) (negb (seqn_dec g s.hyps)) (fdec g [] s.goal)

(** val api_genv_of_list : Zarith_shim.z list -> genv **)

let api_genv_of_list l n0 =
  nth n0 l Zarith_shim.z_zero

(** val mem_of_list : ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem **)

let rec mem_of_list = function
| [] -> mem0
| p :: r -> let (p0, v) = p in let (x, i) = p0 in upd (mem_of_list r) x i v

(** val api_mem_of_list :
    ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem **)

let api_mem_of_list =
  mem_of_list

(** val api_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_binop =
  binop_sem

(** val api_norm_label_here : label -> label **)

let api_norm_label_here =
  norm_label_here

(** val api_select : Zarith_shim.z -> cases -> cases **)

let api_select =
  select

(** val api_frame : mem -> bclause list -> frame **)

let api_frame =
  frame_fixed

(** val api_dead_exit : call_kind list -> bool **)

let api_dead_exit =
  dead_exit_fixed

(** val api_sig : int -> int list **)

let api_sig =
  sig_fixed

(** val api_seq_holds : genv -> sequent -> bool **)

let api_seq_holds =
  seq_holds

(** val api_simp : sequent -> sequent option **)

let api_simp =
  simp

(** val api_filter_var : int -> sequent -> sequent **)

let api_filter_var x s =
  filter_seq (fun p -> negb (focc x p)) s

(** val api_tac_split : sequent -> sequent list option **)

let api_tac_split =
  tac_split

(** val api_tac_nf_xor : sequent -> sequent list option **)

let api_tac_nf_xor =
  tac_nf_xor

(** val api_tac_range :
    lterm -> Zarith_shim.z -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_range =
  tac_range

(** val api_tac_congruence : sequent -> sequent list option **)

let api_tac_congruence =
  tac_congruence

(** val api_tac_compute_ite :
    lterm -> lterm -> lterm -> sequent -> sequent list option **)

let api_tac_compute_ite =
  tac_compute_ite

(** val api_tac_separated : sequent -> sequent list option **)

let api_tac_separated =
  tac_separated

(** val api_refuted_at : sequent list option -> genv -> sequent -> bool **)

let api_refuted_at r g s =
  match r with
  | Some l -> (&&) (forallb (seq_holds g) l) (negb (seq_holds g s))
  | None -> false
