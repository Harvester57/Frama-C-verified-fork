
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

type var = int

type mem = var -> Zarith_shim.z -> Zarith_shim.z

(** val upd : mem -> var -> Zarith_shim.z -> Zarith_shim.z -> mem **)

let upd m x i v y j =
  if (&&) (Nat.eqb y x) (Zarith_shim.z_eqb j i) then v else m y j

(** val bind : mem -> var list -> Zarith_shim.z list -> mem **)

let rec bind m xs vs =
  match xs with
  | [] -> m
  | x :: xs' ->
    (match vs with
     | [] -> m
     | v :: vs' -> bind (upd m x Zarith_shim.z_zero v) xs' vs')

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

(** val eval : mem -> expr -> Zarith_shim.z **)

let rec eval m = function
| EConst z0 -> z0
| EVar x -> m x Zarith_shim.z_zero
| EIdx (x, i) -> m x (eval m i)
| EBin (o, a, b) -> binop_sem o (eval m a) (eval m b)
| ENeg a -> Zarith_shim.z_opp (eval m a)
| ENot a -> b2z (Zarith_shim.z_eqb (eval m a) Zarith_shim.z_zero)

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

(** val label_eqb : label -> label -> bool **)

let label_eqb a b =
  match a with
  | LHere -> (match b with
              | LHere -> true
              | _ -> false)
  | LPre -> (match b with
             | LPre -> true
             | _ -> false)
  | LOld -> (match b with
             | LOld -> true
             | _ -> false)
  | LPost -> (match b with
              | LPost -> true
              | _ -> false)
  | LInit -> (match b with
              | LInit -> true
              | _ -> false)
  | LLoopEntry -> (match b with
                   | LLoopEntry -> true
                   | _ -> false)
  | LLoopCurrent -> (match b with
                     | LLoopCurrent -> true
                     | _ -> false)
  | LStmt n0 -> (match b with
                 | LStmt n' -> Nat.eqb n0 n'
                 | _ -> false)
  | LLoop n0 -> (match b with
                 | LLoop n' -> Nat.eqb n0 n'
                 | _ -> false)
  | LIter n0 -> (match b with
                 | LIter n' -> Nat.eqb n0 n'
                 | _ -> false)
  | LCallSite -> (match b with
                  | LCallSite -> true
                  | _ -> false)

type aloc =
| ALoc of var * Zarith_shim.z
| ARange of var * Zarith_shim.z * Zarith_shim.z
| AAll of var

(** val aloc_incl1 : aloc -> aloc -> bool **)

let aloc_incl1 a b =
  match a with
  | ALoc (x, i) ->
    (match b with
     | ALoc (y, j) -> (&&) (Nat.eqb x y) (Zarith_shim.z_eqb i j)
     | ARange (y, lo, hi) ->
       (&&) ((&&) (Nat.eqb x y) (Zarith_shim.z_leb lo i))
         (Zarith_shim.z_leb i hi)
     | AAll y ->
       (match a with
        | ALoc (x0, _) -> Nat.eqb x0 y
        | ARange (x0, _, _) -> Nat.eqb x0 y
        | AAll x0 -> Nat.eqb x0 y))
  | ARange (x, lo, hi) ->
    (match b with
     | ALoc (y, j) ->
       (&&) ((&&) (Nat.eqb x y) (Zarith_shim.z_eqb lo j))
         (Zarith_shim.z_eqb hi j)
     | ARange (y, lo', hi') ->
       (&&) ((&&) (Nat.eqb x y) (Zarith_shim.z_leb lo' lo))
         (Zarith_shim.z_leb hi hi')
     | AAll y ->
       (match a with
        | ALoc (x0, _) -> Nat.eqb x0 y
        | ARange (x0, _, _) -> Nat.eqb x0 y
        | AAll x0 -> Nat.eqb x0 y))
  | AAll _ ->
    (match b with
     | AAll y ->
       (match a with
        | ALoc (x, _) -> Nat.eqb x y
        | ARange (x, _, _) -> Nat.eqb x y
        | AAll x -> Nat.eqb x y)
     | _ -> false)

(** val alocs_incl : aloc list -> aloc list -> bool **)

let alocs_incl a b =
  forallb (fun a0 -> existsb (aloc_incl1 a0) b) a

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

type ctx = { c_mem : mem; c_lab : (label -> mem option);
             c_log : (int -> Zarith_shim.z); c_res : Zarith_shim.z }

(** val set_mem : ctx -> mem -> ctx **)

let set_mem c m =
  { c_mem = m; c_lab = c.c_lab; c_log = c.c_log; c_res = c.c_res }

(** val set_lab : ctx -> label -> mem -> ctx **)

let set_lab c l m =
  { c_mem = c.c_mem; c_lab = (fun l' ->
    if label_eqb l' l then Some m else c.c_lab l'); c_log = c.c_log; c_res =
    c.c_res }

(** val set_res : ctx -> Zarith_shim.z -> ctx **)

let set_res c v =
  { c_mem = c.c_mem; c_lab = c.c_lab; c_log = c.c_log; c_res = v }

(** val lab_mem : ctx -> label -> mem option **)

let lab_mem c l = match l with
| LHere -> Some c.c_mem
| _ -> c.c_lab l

(** val teval : ctx -> term -> Zarith_shim.z **)

let rec teval c = function
| TConst z0 -> z0
| TVar x -> c.c_mem x Zarith_shim.z_zero
| TIdx (x, i) -> c.c_mem x (teval c i)
| TLog n0 -> c.c_log n0
| TResult -> c.c_res
| TBin (o, a, b) -> binop_sem o (teval c a) (teval c b)
| TNeg a -> Zarith_shim.z_opp (teval c a)
| TNot a -> b2z (Zarith_shim.z_eqb (teval c a) Zarith_shim.z_zero)
| TAt (t0, l) ->
  (match lab_mem c l with
   | Some m -> teval (set_mem c m) t0
   | None -> Zarith_shim.z_zero)

(** val term_of_expr : expr -> term **)

let rec term_of_expr = function
| EConst z0 -> TConst z0
| EVar x -> TVar x
| EIdx (x, i) -> TIdx (x, (term_of_expr i))
| EBin (o, a, b) -> TBin (o, (term_of_expr a), (term_of_expr b))
| ENeg a -> TNeg (term_of_expr a)
| ENot a -> TNot (term_of_expr a)

(** val log0 : int -> Zarith_shim.z **)

let log0 _ =
  Zarith_shim.z_zero

(** val ctx_of : (label -> mem option) -> mem -> ctx **)

let ctx_of l m =
  { c_mem = m; c_lab = l; c_log = log0; c_res = Zarith_shim.z_zero }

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

type fdecl = { f_formals : var list; f_req : pred; f_ens : pred;
               f_asg : aloc list; f_body : stmt }

type fenv = int -> fdecl option

type post = { q_n : pred; q_b : pred; q_c : pred; q_r : pred }

type lenv = label -> mem option

(** val nolab : lenv **)

let nolab _ =
  None

(** val lset : lenv -> label -> mem -> lenv **)

let lset le l m l' =
  if label_eqb l' l then Some m else le l'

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

(** val var_dec : int -> term option -> pred **)

let var_dec k = function
| Some t ->
  PAnd ((PRel (RLe, (TConst Zarith_shim.z_zero), (TAt (t, (LIter k))))), (PRel
    (RLt, t, (TAt (t, (LIter k))))))
| None -> PTrue

(** val nolabels : stmt -> bool **)

let rec nolabels = function
| SSeq (s1, s2) -> (&&) (nolabels s1) (nolabels s2)
| SIf (_, s1, s2) -> (&&) (nolabels s1) (nolabels s2)
| SWhile (_, _, _, _, _, b) -> nolabels b
| SLabel (_, _) -> false
| SSwitch (_, cs) -> nolabels_cases cs
| _ -> true

(** val nolabels_cases : cases -> bool **)

and nolabels_cases = function
| CNil -> true
| CCase (_, s, rest) -> (&&) (nolabels s) (nolabels_cases rest)

(** val lab_ok : (label -> bool) -> label -> bool **)

let lab_ok ok l =
  (||) (label_eqb l LHere) (ok l)

(** val tok : (label -> bool) -> bool -> term -> bool **)

let rec tok ok res = function
| TIdx (_, i) -> tok ok res i
| TResult -> res
| TBin (_, a, b) -> (&&) (tok ok res a) (tok ok res b)
| TNeg i -> tok ok res i
| TNot i -> tok ok res i
| TAt (t0, l) -> (&&) (lab_ok ok l) (tok ok res t0)
| _ -> true

(** val pok : (label -> bool) -> bool -> pred -> bool **)

let rec pok ok res = function
| PTrue -> true
| PFalse -> true
| PRel (_, a, b) -> (&&) (tok ok res a) (tok ok res b)
| PNot p0 -> pok ok res p0
| PAnd (p0, q) -> (&&) (pok ok res p0) (pok ok res q)
| POr (p0, q) -> (&&) (pok ok res p0) (pok ok res q)
| PImp (p0, q) -> (&&) (pok ok res p0) (pok ok res q)
| PForall (_, p0) -> pok ok res p0
| PExists (_, p0) -> pok ok res p0
| PAt (p0, l) -> (&&) (lab_ok ok l) (pok ok res p0)
| _ -> false

(** val trelabel : (label -> label) -> term -> term **)

let rec trelabel f t = match t with
| TIdx (x, i) -> TIdx (x, (trelabel f i))
| TBin (o, a, b) -> TBin (o, (trelabel f a), (trelabel f b))
| TNeg a -> TNeg (trelabel f a)
| TNot a -> TNot (trelabel f a)
| TAt (t0, l) -> TAt ((trelabel f t0), (f l))
| _ -> t

(** val prelabel : (label -> label) -> pred -> pred **)

let rec prelabel f p = match p with
| PRel (r, a, b) -> PRel (r, (trelabel f a), (trelabel f b))
| PNot p0 -> PNot (prelabel f p0)
| PAnd (p0, q) -> PAnd ((prelabel f p0), (prelabel f q))
| POr (p0, q) -> POr ((prelabel f p0), (prelabel f q))
| PImp (p0, q) -> PImp ((prelabel f p0), (prelabel f q))
| PForall (n0, p0) -> PForall (n0, (prelabel f p0))
| PExists (n0, p0) -> PExists (n0, (prelabel f p0))
| PAt (p0, l) -> PAt ((prelabel f p0), (f l))
| _ -> p

(** val norm_label : int option -> label -> label **)

let norm_label k l = match l with
| LOld -> LPre
| LLoopEntry -> (match k with
                 | Some k0 -> LLoop k0
                 | None -> LLoopEntry)
| LLoopCurrent -> (match k with
                   | Some k0 -> LIter k0
                   | None -> LLoopCurrent)
| _ -> l

(** val norm_label_here : label -> label **)

let norm_label_here l = match l with
| LOld -> LPre
| LPost -> LHere
| LLoopCurrent -> LHere
| _ -> l

(** val tflat : term -> term **)

let rec tflat t = match t with
| TIdx (x, i) -> TIdx (x, (tflat i))
| TBin (o, a, b) -> TBin (o, (tflat a), (tflat b))
| TNeg a -> TNeg (tflat a)
| TNot a -> TNot (tflat a)
| TAt (t0, l) ->
  (match tflat t0 with
   | TAt (u, l') -> if label_eqb l' LHere then TAt (u, l) else TAt (u, l')
   | x -> TAt (x, l))
| _ -> t

(** val tformals : var list -> term -> term **)

let rec tformals xs t = match t with
| TVar x -> if existsb (Nat.eqb x) xs then TAt ((TVar x), LPre) else t
| TIdx (x, i) -> TIdx (x, (tformals xs i))
| TBin (o, a, b) -> TBin (o, (tformals xs a), (tformals xs b))
| TNeg a -> TNeg (tformals xs a)
| TNot a -> TNot (tformals xs a)
| _ -> t

type asg =
| AsNothing
| AsLoc of var * term
| AsRange of var * term * term
| AsAll of var
| AsUnion of asg * asg

(** val tconst : term -> Zarith_shim.z option **)

let rec tconst = function
| TConst z0 -> Some z0
| TBin (o, a, b) ->
  (match tconst a with
   | Some x ->
     (match tconst b with
      | Some y -> Some (binop_sem o x y)
      | None -> None)
   | None -> None)
| TNeg a -> option_map Zarith_shim.z_opp (tconst a)
| _ -> None

(** val compile_asg : asg -> aloc list option **)

let rec compile_asg = function
| AsNothing -> Some []
| AsLoc (x, i) -> option_map (fun z0 -> (ALoc (x, z0)) :: []) (tconst i)
| AsRange (x, lo, hi) ->
  (match tconst lo with
   | Some l ->
     (match tconst hi with
      | Some h -> Some ((ARange (x, l, h)) :: [])
      | None -> None)
   | None -> None)
| AsAll x -> Some ((AAll x) :: [])
| AsUnion (a0, b) ->
  (match compile_asg a0 with
   | Some a1 ->
     (match compile_asg b with
      | Some b0 -> Some (app a1 b0)
      | None -> None)
   | None -> None)

(** val formal_alocs : var list -> aloc list **)

let formal_alocs xs =
  map (fun x -> ALoc (x, Zarith_shim.z_zero)) xs

(** val call_alocs : fdecl -> aloc list **)

let call_alocs fd =
  app fd.f_asg (formal_alocs fd.f_formals)

(** val swrites : fenv -> stmt -> aloc list **)

let rec swrites fe = function
| SAssign (x, _) -> (ALoc (x, Zarith_shim.z_zero)) :: []
| SStore (x, i, _) ->
  (match i with
   | EConst z0 -> (ALoc (x, z0)) :: []
   | _ -> (AAll x) :: [])
| SSeq (a, b) -> app (swrites fe a) (swrites fe b)
| SIf (_, a, b) -> app (swrites fe a) (swrites fe b)
| SWhile (_, _, _, _, _, b) -> swrites fe b
| SLabel (_, s0) -> swrites fe s0
| SSwitch (_, cs) -> swrites_cases fe cs
| SCall (r, f, _) ->
  (ALoc (r,
    Zarith_shim.z_zero)) :: (match fe f with
                             | Some fd -> call_alocs fd
                             | None -> [])
| _ -> []

(** val swrites_cases : fenv -> cases -> aloc list **)

and swrites_cases fe = function
| CNil -> []
| CCase (_, s, rest) -> app (swrites fe s) (swrites_cases fe rest)

(** val visible : int list -> label -> bool **)

let visible k = function
| LLoop k0 -> existsb (Nat.eqb k0) k
| LIter k0 -> existsb (Nat.eqb k0) k
| LCallSite -> false
| _ -> true

(** val uok : int list -> pred -> bool **)

let uok k p =
  pok (visible k) false p

(** val var_ok : int list -> term option -> bool **)

let var_ok k = function
| Some t -> tok (visible k) false t
| None -> true

(** val wf : int list -> stmt -> bool **)

let rec wf k = function
| SSeq (a, b) -> (&&) (wf k a) (wf k b)
| SIf (_, a, b) -> (&&) (wf k a) (wf k b)
| SWhile (k0, inv, _, var0, _, b) ->
  (&&)
    ((&&)
      ((&&) ((&&) (negb (existsb (Nat.eqb k0) k)) (uok (k0 :: k) inv))
        (var_ok (k0 :: k) var0))
      (nolabels b))
    (wf (k0 :: k) b)
| SAssert p -> uok k p
| SLabel (_, s0) -> wf k s0
| SSwitch (_, cs) -> wf_cases k cs
| _ -> true

(** val wf_cases : int list -> cases -> bool **)

and wf_cases k = function
| CNil -> true
| CCase (_, s, rest) -> (&&) (wf k s) (wf_cases k rest)

(** val ens_labels : label -> bool **)

let ens_labels l =
  (||) (label_eqb l LPre) (label_eqb l LPost)

(** val wf_fd : fdecl -> bool **)

let wf_fd fd =
  (&&) ((&&) (wf [] fd.f_body) (pok (fun _ -> false) false fd.f_req))
    (pok ens_labels true fd.f_ens)

(** val tc : expr -> term **)

let tc =
  term_of_expr

(** val ptrue_e : expr -> pred **)

let ptrue_e e =
  PRel (RNe, (tc e), (TConst Zarith_shim.z_zero))

(** val pfalse_e : expr -> pred **)

let pfalse_e e =
  PRel (REq, (tc e), (TConst Zarith_shim.z_zero))

(** val pin1 : aloc -> var -> term -> pred **)

let pin1 a x t =
  match a with
  | ALoc (y, j) -> if Nat.eqb x y then PRel (REq, t, (TConst j)) else PFalse
  | ARange (y, lo, hi) ->
    if Nat.eqb x y
    then PAnd ((PRel (RLe, (TConst lo), t)), (PRel (RLe, t, (TConst hi))))
    else PFalse
  | AAll y -> if Nat.eqb x y then PTrue else PFalse

(** val pin_alocs : aloc list -> var -> term -> pred **)

let rec pin_alocs a x t =
  match a with
  | [] -> PFalse
  | a0 :: a' -> POr ((pin1 a0 x t), (pin_alocs a' x t))

(** val frames_pred : aloc list list -> var -> term -> pred **)

let rec frames_pred f x t =
  match f with
  | [] -> PTrue
  | a :: f' -> PAnd ((pin_alocs a x t), (frames_pred f' x t))

(** val frames_incl : aloc list list -> aloc list -> bool **)

let frames_incl f b =
  forallb (fun a -> alocs_incl b a) f

(** val seq_post : post -> pred -> post **)

let seq_post q p =
  { q_n = p; q_b = q.q_b; q_c = q.q_c; q_r = q.q_r }

(** val switch_post : post -> post **)

let switch_post q =
  { q_n = q.q_n; q_b = q.q_n; q_c = q.q_c; q_r = q.q_r }

(** val inv_at : int -> pred -> pred **)

let inv_at k inv =
  PSnap ((LIter k), inv)

(** val body_post : int -> pred -> term option -> post -> post **)

let body_post k inv var0 q =
  let nxt = PAnd ((var_dec k var0), (inv_at k inv)) in
  { q_n = nxt; q_b = q.q_n; q_c = nxt; q_r = q.q_r }

(** val pre_cs : label -> label **)

let pre_cs l =
  if label_eqb l LPre then LCallSite else l

(** val build_switch : term -> (Zarith_shim.z * pred) list -> pred -> pred **)

let rec build_switch t ms wd =
  match ms with
  | [] -> wd
  | p :: ms' ->
    let (z0, w) = p in
    PAnd ((PImp ((PRel (REq, t, (TConst z0))), w)), (PImp ((PRel (RNe, t,
    (TConst z0))), (build_switch t ms' wd))))

(** val wp : fenv -> aloc list list -> stmt -> post -> pred **)

let rec wp fe f s q =
  match s with
  | SSkip -> q.q_n
  | SAssign (x, e) ->
    PAnd ((frames_pred f x (TConst Zarith_shim.z_zero)), (PLet (x, (TConst
      Zarith_shim.z_zero), (tc e), q.q_n)))
  | SStore (x, i, e) ->
    PAnd ((frames_pred f x (tc i)), (PLet (x, (tc i), (tc e), q.q_n)))
  | SSeq (a, b) -> wp fe f a (seq_post q (wp fe f b q))
  | SIf (c, a, b) ->
    PAnd ((PImp ((ptrue_e c), (wp fe f a q))), (PImp ((pfalse_e c),
      (wp fe f b q))))
  | SWhile (k, inv, a, var0, c, b) ->
    if frames_incl f a
    then PSnap ((LLoop k), (PAnd ((inv_at k inv), (PHavoc (a, (PImp
           ((inv_at k inv), (PAnd ((PImp ((ptrue_e c), (PSnap ((LIter k),
           (wp fe (a :: f) b (body_post k inv var0 q)))))), (PImp
           ((pfalse_e c), q.q_n)))))))))))
    else PFalse
  | SBreak -> q.q_b
  | SContinue -> q.q_c
  | SReturn e -> PSetRes ((tc e), q.q_r)
  | SAssert p -> PAnd (p, q.q_n)
  | SLabel (n0, s0) -> PSnap ((LStmt n0), (wp fe f s0 q))
  | SSwitch (e, cs) ->
    let (p, wd) = wp_cases fe f cs (switch_post q) in
    let (_, ms) = p in build_switch (tc e) ms wd
  | SCall (r, f0, args) ->
    (match fe f0 with
     | Some fd ->
       if frames_incl f ((ALoc (r, Zarith_shim.z_zero)) :: (call_alocs fd))
       then PBind (fd.f_formals, (map tc args), (PAnd (fd.f_req, (PSnap
              (LCallSite, (PHavoc ((call_alocs fd), (PForallRes (PImp ((PSnap
              (LPost, (prelabel pre_cs fd.f_ens))), (PLet (r, (TConst
              Zarith_shim.z_zero), TResult, q.q_n))))))))))))
       else PFalse
     | None -> PFalse)

(** val wp_cases :
    fenv -> aloc list list -> cases -> post -> (pred * (Zarith_shim.z * pred)
    list) * pred **)

and wp_cases fe f cs q =
  match cs with
  | CNil -> ((q.q_n, []), q.q_n)
  | CCase (v, s, rest) ->
    let (p, wd) = wp_cases fe f rest q in
    let (w, ms) = p in
    let w' = wp fe f s (seq_post q w) in
    ((w', (match v with
           | Some z0 -> (z0, w') :: ms
           | None -> ms)),
    (match v with
     | Some _ -> wd
     | None -> w'))

(** val fpost : fdecl -> post **)

let fpost fd =
  let e = PSnap (LPost, fd.f_ens) in
  { q_n = (PSetRes ((TConst Zarith_shim.z_zero), e)); q_b = PFalse; q_c =
  PFalse; q_r = e }

(** val fvc : fenv -> fdecl -> pred **)

let fvc fe fd =
  PImp (fd.f_req, (wp fe ((call_alocs fd) :: []) fd.f_body (fpost fd)))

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

(** val qf : lform -> bool **)

let rec qf = function
| FNot q -> qf q
| FAnd (a, b) -> (&&) (qf a) (qf b)
| FOr (a, b) -> (&&) (qf a) (qf b)
| FImp (a, b) -> (&&) (qf a) (qf b)
| FXor (a, b) -> (&&) (qf a) (qf b)
| FForall _ -> false
| FExists _ -> false
| _ -> true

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

(** val tsubst : int -> lterm -> lterm -> lterm **)

let rec tsubst x u t = match t with
| LVar n0 -> if Nat.eqb n0 x then u else t
| LOp (o, a, b) -> LOp (o, (tsubst x u a), (tsubst x u b))
| LNeg a -> LNeg (tsubst x u a)
| LWrap (lo, hi, a) -> LWrap (lo, hi, (tsubst x u a))
| LIte (c, a, b) -> LIte ((tsubst x u c), (tsubst x u a), (tsubst x u b))
| _ -> t

(** val fsubst : int -> lterm -> lform -> lform **)

let rec fsubst x u f = match f with
| FCmp (r, a, b) -> FCmp (r, (tsubst x u a), (tsubst x u b))
| FNot p -> FNot (fsubst x u p)
| FAnd (p, q) -> FAnd ((fsubst x u p), (fsubst x u q))
| FOr (p, q) -> FOr ((fsubst x u p), (fsubst x u q))
| FImp (p, q) -> FImp ((fsubst x u p), (fsubst x u q))
| FXor (p, q) -> FXor ((fsubst x u p), (fsubst x u q))
| FSep (p, lp, q, lq) ->
  FSep ((tsubst x u p), (tsubst x u lp), (tsubst x u q), (tsubst x u lq))
| FForall p -> FForall (fsubst x u p)
| FExists p -> FExists (fsubst x u p)
| _ -> f

(** val step_subst : int -> lterm -> step -> step **)

let rec step_subst x u = function
| Have p -> Have (fsubst x u p)
| When p -> When (fsubst x u p)
| Core p -> Core (fsubst x u p)
| Init p -> Init (fsubst x u p)
| Typ p -> Typ (fsubst x u p)
| Branch (c, a, b) ->
  Branch ((fsubst x u c), (seqn_subst x u a), (seqn_subst x u b))
| Either al -> Either (alts_subst x u al)

(** val seqn_subst : int -> lterm -> seqn -> seqn **)

and seqn_subst x u = function
| SNil -> SNil
| SCons (s, r) -> SCons ((step_subst x u s), (seqn_subst x u r))

(** val alts_subst : int -> lterm -> alts -> alts **)

and alts_subst x u = function
| ANil -> ANil
| ACons (q, r) -> ACons ((seqn_subst x u q), (alts_subst x u r))

(** val tocc : int -> lterm -> bool **)

let rec tocc x = function
| LVar n0 -> Nat.eqb n0 x
| LOp (_, a, b) -> (||) (tocc x a) (tocc x b)
| LNeg a -> tocc x a
| LWrap (_, _, a) -> tocc x a
| LIte (c, a, b) -> (||) ((||) (tocc x c) (tocc x a)) (tocc x b)
| _ -> false

(** val as_def : lform -> (int * lterm) option **)

let as_def = function
| FCmp (r, x0, t) ->
  (match r with
   | REq ->
     (match x0 with
      | LVar x ->
        if (&&) (tclosed t) (negb (tocc x t)) then Some (x, t) else None
      | _ -> None)
   | _ -> None)
| _ -> None

(** val find_def : seqn -> ((int * lterm) * seqn) option **)

let rec find_def = function
| SNil -> None
| SCons (s, r) ->
  (match s with
   | Have p ->
     (match as_def p with
      | Some p0 -> Some (p0, r)
      | None ->
        (match find_def r with
         | Some p0 -> let (p1, r') = p0 in Some (p1, (SCons ((Have p), r')))
         | None -> None))
   | _ ->
     (match find_def r with
      | Some p -> let (p0, r') = p in Some (p0, (SCons (s, r')))
      | None -> None))

(** val letify : sequent -> sequent option **)

let letify s =
  match find_def s.hyps with
  | Some p ->
    let (p0, r) = p in
    let (x, t) = p0 in
    Some { hyps = (seqn_subst x t r); goal = (fsubst x t s.goal) }
  | None -> None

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

(** val clean : (lform -> bool) -> seqn -> seqn **)

let rec clean drop = function
| SNil -> SNil
| SCons (s, r) ->
  (match s with
   | Have p ->
     if drop p then clean drop r else SCons ((Have p), (clean drop r))
   | Typ p -> if drop p then clean drop r else SCons ((Typ p), (clean drop r))
   | _ -> SCons (s, (clean drop r)))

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

(** val filter_seq_upstream : (lform -> bool) -> sequent -> sequent **)

let filter_seq_upstream acc s =
  { hyps = (filter_seqn false acc s.hyps); goal = s.goal }

(** val split_goal : sequent -> sequent list option **)

let split_goal s =
  match s.goal with
  | FAnd (p, q) ->
    Some ({ hyps = s.hyps; goal = p } :: ({ hyps = s.hyps; goal = q } :: []))
  | _ -> None

(** val split_branch : sequent -> sequent list option **)

let split_branch s =
  match s.hyps with
  | SNil -> None
  | SCons (s0, r) ->
    (match s0 with
     | Have p0 ->
       (match p0 with
        | FOr (p, q) ->
          Some ({ hyps = (SCons ((Have p), r)); goal = s.goal } :: ({ hyps =
            (SCons ((Have q), r)); goal = s.goal } :: []))
        | _ -> None)
     | Branch (c, a, b) ->
       if negb (qf c)
       then None
       else Some ({ hyps = (SCons ((Have c), (sapp a r))); goal =
              s.goal } :: ({ hyps = (SCons ((Have (FNot c)), (sapp b r)));
              goal = s.goal } :: []))
     | _ -> None)

type tactic = sequent -> sequent list option

(** val with_hyp : sequent -> lform -> lform -> sequent **)

let with_hyp s p g =
  { hyps = (SCons ((Have p), s.hyps)); goal = g }

(** val lv : int -> lterm **)

let lv n0 =
  LVar n0

(** val lc : Zarith_shim.z -> lterm **)

let lc z0 =
  LCst z0

(** val cmp : rel -> lterm -> lterm -> lform **)

let cmp r a b =
  FCmp (r, a, b)

(** val tac_cut : lform -> tactic **)

let tac_cut p s =
  Some ({ hyps = s.hyps; goal = p } :: ((with_hyp s p s.goal) :: []))

(** val drop_nth : int -> seqn -> seqn **)

let rec drop_nth n0 q =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match q with
              | SNil -> SNil
              | SCons (_, r) -> r)
    (fun n' ->
    match q with
    | SNil -> SNil
    | SCons (s, r) -> SCons (s, (drop_nth n' r)))
    n0

(** val tac_clear : int -> tactic **)

let tac_clear n0 s =
  Some ({ hyps = (drop_nth n0 s.hyps); goal = s.goal } :: [])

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

(** val tac_split_upstream : tactic **)

let tac_split_upstream s =
  match s.goal with
  | FXor (p, q) ->
    Some ({ hyps = s.hyps; goal = (FImp (p, (FNot q))) } :: ({ hyps = s.hyps;
      goal = (FImp (q, (FNot p))) } :: []))
  | _ -> tac_split s

(** val tac_nf_xor : tactic **)

let tac_nf_xor s =
  match s.goal with
  | FXor (p, q) ->
    Some ({ hyps = s.hyps; goal = (FOr (p, q)) } :: ({ hyps = s.hyps; goal =
      (FOr ((FNot p), (FNot q))) } :: []))
  | _ -> None

(** val tac_nf_xor_upstream : tactic **)

let tac_nf_xor_upstream s =
  match s.goal with
  | FXor (p, q) ->
    Some ({ hyps = s.hyps; goal = (FImp ((FNot p), q)) } :: ({ hyps = s.hyps;
      goal = (FImp ((FNot q), p)) } :: []))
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

(** val step_occ : int -> step -> bool **)

let rec step_occ x = function
| Have p -> focc x p
| When p -> focc x p
| Core p -> focc x p
| Init p -> focc x p
| Typ p -> focc x p
| Branch (c, a, b) -> (||) ((||) (focc x c) (seqn_occ x a)) (seqn_occ x b)
| Either al -> alts_occ x al

(** val seqn_occ : int -> seqn -> bool **)

and seqn_occ x = function
| SNil -> false
| SCons (s, r) -> (||) (step_occ x s) (seqn_occ x r)

(** val alts_occ : int -> alts -> bool **)

and alts_occ x = function
| ANil -> false
| ACons (q, r) -> (||) (seqn_occ x q) (alts_occ x r)

(** val tac_induction : int -> int -> Zarith_shim.z -> tactic **)

let tac_induction x y n0 s =
  if (||)
       ((||) ((||) (seqn_occ x s.hyps) (seqn_occ y s.hyps)) (focc y s.goal))
       (Nat.eqb x y)
  then None
  else let g = s.goal in
       let gy = fsubst x (lv y) g in
       Some ({ hyps = s.hyps; goal = (fsubst x (lc n0) g) } :: ({ hyps =
       (SCons ((Have (cmp RLe (lc n0) (lv y))), (SCons ((Have gy), s.hyps))));
       goal =
       (fsubst x (LOp (OAdd, (lv y), (lc Zarith_shim.z_one))) g) } :: ({ hyps =
       (SCons ((Have (cmp RLe (lv y) (lc n0))), (SCons ((Have gy), s.hyps))));
       goal =
       (fsubst x (LOp (OSub, (lv y), (lc Zarith_shim.z_one))) g) } :: [])))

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

(** val tac_rewrite : tactic **)

let tac_rewrite s =
  match s.hyps with
  | SNil -> None
  | SCons (s0, _) ->
    (match s0 with
     | Have p ->
       (match p with
        | FCmp (r, u, v) ->
          (match r with
           | REq ->
             if (&&) (tclosed u) (tclosed v)
             then Some ({ hyps = s.hyps; goal = (frepl u v s.goal) } :: [])
             else None
           | _ -> None)
        | _ -> None)
     | _ -> None)

(** val rewrite_under : sequent -> lform -> lterm -> lterm -> sequent list **)

let rewrite_under s c u v =
  { hyps = s.hyps; goal = c } :: ((with_hyp s c (frepl u v s.goal)) :: [])

(** val nonneg : lterm -> lform **)

let nonneg a =
  cmp RLe (lc Zarith_shim.z_zero) a

(** val tac_shift_left : lterm -> Zarith_shim.z -> tactic **)

let tac_shift_left a k s =
  if (&&) (tclosed a) (Zarith_shim.z_leb Zarith_shim.z_zero k)
  then Some
         (rewrite_under s FTrue (LOp (OShl, a, (lc k))) (LOp (OMul, a,
           (lc (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k)))))
  else None

(** val tac_shift_right : lterm -> Zarith_shim.z -> tactic **)

let tac_shift_right a k s =
  if (&&) (tclosed a) (Zarith_shim.z_leb Zarith_shim.z_zero k)
  then Some
         (rewrite_under s (nonneg a) (LOp (OShr, a, (lc k))) (LOp (ODiv, a,
           (lc (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k)))))
  else None

(** val tac_modmask : lterm -> Zarith_shim.z -> tactic **)

let tac_modmask a k s =
  if (&&) (tclosed a) (Zarith_shim.z_leb Zarith_shim.z_zero k)
  then Some
         (rewrite_under s (nonneg a) (LOp (OMod, a,
           (lc (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k))))
           (LOp (OBand, a,
           (lc
             (Zarith_shim.z_sub
               (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k)
               Zarith_shim.z_one)))))
  else None

(** val ov_value : Zarith_shim.z -> Zarith_shim.z -> lterm -> lterm **)

let ov_value lo hi a =
  LOp (OAdd, (lc lo), (LOp (OMod, (LOp (OSub, a, (lc lo))),
    (lc (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one)))))

(** val tac_overflow : Zarith_shim.z -> Zarith_shim.z -> lterm -> tactic **)

let tac_overflow lo hi a s =
  if (&&) (tclosed a) (Zarith_shim.z_leb lo hi)
  then let w = LWrap (lo, hi, a) in
       Some
       ((with_hyp s (FAnd ((cmp RLe (lc lo) a), (cmp RLe a (lc hi))))
          (frepl w a s.goal)) :: ((with_hyp s (cmp RLt a (lc lo)) s.goal) :: (
       (with_hyp s (cmp RLt (lc hi) a) (frepl w (ov_value lo hi a) s.goal)) :: [])))
  else None

(** val tac_overflow_upstream :
    Zarith_shim.z -> Zarith_shim.z -> lterm -> tactic **)

let tac_overflow_upstream lo hi a s =
  if (&&) (tclosed a) (Zarith_shim.z_leb lo hi)
  then let w = LWrap (lo, hi, a) in
       Some
       ((with_hyp s (FAnd ((cmp RLe (lc lo) a), (cmp RLe a (lc hi))))
          (frepl w a s.goal)) :: ((with_hyp s (cmp RLt a (lc lo))
                                    (frepl w (ov_value lo hi a) s.goal)) :: (
       (with_hyp s (cmp RLt (lc hi) a) (frepl w (ov_value lo hi a) s.goal)) :: [])))
  else None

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

(** val tac_congruence_upstream : sequent -> sequent list option **)

let tac_congruence_upstream s =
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
                then Some ({ hyps = s.hyps; goal =
                       (cmp RLe a (LOp (OMul, (lc k), (LOp (OAdd, b,
                         (lc Zarith_shim.z_one)))))) } :: [])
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

(** val tac_compute_ite_upstream : lterm -> lterm -> lterm -> tactic **)

let tac_compute_ite_upstream c x y s =
  if (&&) ((&&) (tclosed c) (tclosed x)) (tclosed y)
  then let t = LIte (c, x, y) in
       Some
       ((with_hyp s (cmp RNe y (lc Zarith_shim.z_zero)) (frepl t c s.goal)) :: (
       (with_hyp s (cmp REq y (lc Zarith_shim.z_zero)) (frepl t x s.goal)) :: []))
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

(** val tac_separated_upstream : tactic **)

let tac_separated_upstream s =
  match s.goal with
  | FNot p0 ->
    (match p0 with
     | FSep (p, lp, q, lq) ->
       let l = cmp RLe (LOp (OAdd, p, lp)) q in
       let r = cmp RLe (LOp (OAdd, q, lq)) p in
       Some
       ((with_hyp s l FFalse) :: ((with_hyp s r FFalse) :: ((with_hyp s (FNot
                                                              (FAnd (l, r)))
                                                              FTrue) :: [])))
     | _ -> None)
  | _ -> None

(** val tac_filter : (lform -> bool) -> tactic **)

let tac_filter acc s =
  Some ((filter_seq acc s) :: [])

(** val tac_filter_upstream : (lform -> bool) -> tactic **)

let tac_filter_upstream acc s =
  Some ((filter_seq_upstream acc s) :: [])

(** val tac_lemma : lform list -> int -> int -> tactic **)

let tac_lemma db cur j s =
  if Nat.ltb j cur
  then Some ((with_hyp s (nth j db FTrue) s.goal) :: [])
  else None

(** val tac_lemma_upstream : lform list -> int -> int -> tactic **)

let tac_lemma_upstream db _ j s =
  if Nat.ltb j (length db)
  then Some ((with_hyp s (nth j db FTrue) s.goal) :: [])
  else None

type bclause = { b_guard : (var * Zarith_shim.z) option; b_locs : aloc list }

(** val guard_holds : mem -> bclause -> bool **)

let guard_holds m c =
  match c.b_guard with
  | Some p -> let (x, z0) = p in Zarith_shim.z_eqb (m x Zarith_shim.z_zero) z0
  | None -> true

type frame = aloc list option

(** val frame_upstream : bclause list -> frame **)

let frame_upstream cls =
  Some (flat_map (fun b -> b.b_locs) cls)

(** val frame_fixed : mem -> bclause list -> frame **)

let frame_fixed m cls =
  match filter (guard_holds m) cls with
  | [] -> None
  | b :: l -> Some (flat_map (fun b0 -> b0.b_locs) (b :: l))

type call_kind =
| Direct of int
| Indirect of int list option

(** val calls_upstream : call_kind list -> int list **)

let calls_upstream ks =
  flat_map (fun k ->
    match k with
    | Direct f -> f :: []
    | Indirect targets -> (match targets with
                           | Some l -> l
                           | None -> []))
    ks

(** val dead_exit_upstream : call_kind list -> bool **)

let dead_exit_upstream ks =
  match calls_upstream ks with
  | [] -> true
  | _ :: _ -> false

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

(** val case_values_upstream :
    Zarith_shim.z list -> Zarith_shim.z list option **)

let case_values_upstream vs =
  fold_right (fun z0 acc ->
    match to_int64 z0 with
    | Some z' -> (match acc with
                  | Some l -> Some (z' :: l)
                  | None -> None)
    | None -> None) (Some []) vs

(** val case_values_fixed :
    Zarith_shim.z list -> Zarith_shim.z list option **)

let case_values_fixed vs =
  Some vs

(** val sig_upstream_pass1 : int list -> int list **)

let sig_upstream_pass1 reads =
  reads

(** val sig_upstream_final : (int -> int) -> int list -> int list **)

let sig_upstream_final perm reads =
  app reads
    (filter (fun l -> negb (existsb (Nat.eqb l) reads)) (map perm reads))

(** val sig_fixed : int -> int list **)

let sig_fixed nl =
  seq 0 nl

(** val swap01 : int -> int **)

let swap01 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Stdlib.succ 0)
    (fun n0 ->
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> 0)
      (fun _ -> l)
      n0)
    l

(** val step_qf : step -> bool **)

let rec step_qf = function
| Have p -> qf p
| When p -> qf p
| Core p -> qf p
| Init p -> qf p
| Typ p -> qf p
| Branch (c, a, b) -> (&&) ((&&) (qf c) (seqn_qf a)) (seqn_qf b)
| Either al -> alts_qf al

(** val seqn_qf : seqn -> bool **)

and seqn_qf = function
| SNil -> true
| SCons (s, rest) -> (&&) (step_qf s) (seqn_qf rest)

(** val alts_qf : alts -> bool **)

and alts_qf = function
| ANil -> true
| ACons (q, rest) -> (&&) (seqn_qf q) (alts_qf rest)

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

(** val seq_qf : sequent -> bool **)

let seq_qf s =
  (&&) (seqn_qf s.hyps) (qf s.goal)

(** val seq_holds : genv -> sequent -> bool **)

let seq_holds g s =
  (||) (negb (seqn_dec g s.hyps)) (fdec g [] s.goal)

(** val pqf : pred -> bool **)

let rec pqf = function
| PTrue -> true
| PFalse -> true
| PRel (_, _, _) -> true
| PNot p0 -> pqf p0
| PAnd (p0, q) -> (&&) (pqf p0) (pqf q)
| POr (p0, q) -> (&&) (pqf p0) (pqf q)
| PImp (p0, q) -> (&&) (pqf p0) (pqf q)
| PAt (p0, _) -> pqf p0
| PLet (_, _, _, p0) -> pqf p0
| PBind (_, _, p0) -> pqf p0
| PSnap (_, p0) -> pqf p0
| PSetRes (_, p0) -> pqf p0
| _ -> false

(** val pdec : ctx -> pred -> bool **)

let rec pdec c = function
| PTrue -> true
| PRel (r, a, b) -> rel_dec r (teval c a) (teval c b)
| PNot p0 -> negb (pdec c p0)
| PAnd (p0, q) -> (&&) (pdec c p0) (pdec c q)
| POr (p0, q) -> (||) (pdec c p0) (pdec c q)
| PImp (p0, q) -> (||) (negb (pdec c p0)) (pdec c q)
| PAt (p0, l) ->
  (match lab_mem c l with
   | Some m -> pdec (set_mem c m) p0
   | None -> false)
| PLet (x, i, v, p0) ->
  pdec (set_mem c (upd c.c_mem x (teval c i) (teval c v))) p0
| PBind (xs, ts, p0) ->
  pdec (set_mem c (bind c.c_mem xs (map (teval c) ts))) p0
| PSnap (l, p0) -> pdec (set_lab c l c.c_mem) p0
| PSetRes (v, p0) -> pdec (set_res c (teval c v)) p0
| _ -> false

(** val entry_ctx : mem -> ctx **)

let entry_ctx m =
  ctx_of (lset nolab LPre m) m

(** val vc_at : fenv -> fdecl -> mem -> bool option **)

let vc_at fe fd m =
  let p = fvc fe fd in if pqf p then Some (pdec (entry_ctx m) p) else None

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

(** val api_mem_read : mem -> var -> Zarith_shim.z -> Zarith_shim.z **)

let api_mem_read m =
  m

(** val fenv_of_list : (int * fdecl) list -> fenv **)

let rec fenv_of_list l x =
  match l with
  | [] -> None
  | p :: r ->
    let (f, d) = p in if Nat.eqb x f then Some d else fenv_of_list r x

(** val api_fenv_of_list : (int * fdecl) list -> fenv **)

let api_fenv_of_list =
  fenv_of_list

(** val api_eval : mem -> expr -> Zarith_shim.z **)

let api_eval =
  eval

(** val api_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_binop =
  binop_sem

(** val api_norm_label : int option -> label -> label **)

let api_norm_label =
  norm_label

(** val api_norm_label_here : label -> label **)

let api_norm_label_here =
  norm_label_here

(** val api_prelabel_norm : int option -> pred -> pred **)

let api_prelabel_norm k p =
  prelabel (norm_label k) p

(** val api_compile_asg : asg -> aloc list option **)

let api_compile_asg =
  compile_asg

(** val api_tflat : term -> term **)

let api_tflat =
  tflat

(** val api_tformals : var list -> term -> term **)

let api_tformals =
  tformals

(** val api_wp : fenv -> aloc list list -> stmt -> post -> pred **)

let api_wp =
  wp

(** val api_fvc : fenv -> fdecl -> pred **)

let api_fvc =
  fvc

(** val api_wf : int list -> stmt -> bool **)

let api_wf =
  wf

(** val api_pqf : pred -> bool **)

let api_pqf =
  pqf

(** val api_pdec : mem -> pred -> bool **)

let api_pdec m p =
  pdec (entry_ctx m) p

(** val api_vc_at : fenv -> fdecl -> mem -> bool option **)

let api_vc_at =
  vc_at

(** val api_wf_fd : fdecl -> bool **)

let api_wf_fd =
  wf_fd

(** val api_swrites : fenv -> stmt -> aloc list **)

let api_swrites =
  swrites

(** val api_call_alocs : fdecl -> aloc list **)

let api_call_alocs =
  call_alocs

(** val api_select : Zarith_shim.z -> cases -> cases **)

let api_select =
  select

(** val api_frame : mem -> bclause list -> frame **)

let api_frame =
  frame_fixed

(** val api_frame_upstream : bclause list -> frame **)

let api_frame_upstream =
  frame_upstream

(** val api_dead_exit : call_kind list -> bool **)

let api_dead_exit =
  dead_exit_fixed

(** val api_dead_exit_upstream : call_kind list -> bool **)

let api_dead_exit_upstream =
  dead_exit_upstream

(** val api_case_values : Zarith_shim.z list -> Zarith_shim.z list option **)

let api_case_values =
  case_values_fixed

(** val api_case_values_upstream :
    Zarith_shim.z list -> Zarith_shim.z list option **)

let api_case_values_upstream =
  case_values_upstream

(** val api_sig : int -> int list **)

let api_sig =
  sig_fixed

(** val api_sig_upstream : int list -> int list **)

let api_sig_upstream reads =
  sig_upstream_final swap01 (sig_upstream_pass1 reads)

(** val api_fdec : genv -> lform -> bool **)

let api_fdec g p =
  fdec g [] p

(** val api_seq_holds : genv -> sequent -> bool **)

let api_seq_holds =
  seq_holds

(** val api_seq_qf : sequent -> bool **)

let api_seq_qf =
  seq_qf

(** val api_letify : sequent -> sequent option **)

let api_letify =
  letify

(** val api_simp : sequent -> sequent option **)

let api_simp =
  simp

(** val api_clean_var : int -> sequent -> sequent **)

let api_clean_var x s =
  { hyps = (clean (focc x) s.hyps); goal = s.goal }

(** val api_filter_var : int -> sequent -> sequent **)

let api_filter_var x s =
  filter_seq (fun p -> negb (focc x p)) s

(** val api_filter_var_upstream : int -> sequent -> sequent **)

let api_filter_var_upstream x s =
  filter_seq_upstream (fun p -> negb (focc x p)) s

(** val api_split_goal : sequent -> sequent list option **)

let api_split_goal =
  split_goal

(** val api_split_branch : sequent -> sequent list option **)

let api_split_branch =
  split_branch

(** val api_tac_cut : lform -> sequent -> sequent list option **)

let api_tac_cut =
  tac_cut

(** val api_tac_clear : int -> sequent -> sequent list option **)

let api_tac_clear =
  tac_clear

(** val api_tac_split : sequent -> sequent list option **)

let api_tac_split =
  tac_split

(** val api_tac_split_upstream : sequent -> sequent list option **)

let api_tac_split_upstream =
  tac_split_upstream

(** val api_tac_nf_xor : sequent -> sequent list option **)

let api_tac_nf_xor =
  tac_nf_xor

(** val api_tac_nf_xor_upstream : sequent -> sequent list option **)

let api_tac_nf_xor_upstream =
  tac_nf_xor_upstream

(** val api_tac_range :
    lterm -> Zarith_shim.z -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_range =
  tac_range

(** val api_tac_induction :
    int -> int -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_induction =
  tac_induction

(** val api_tac_rewrite : sequent -> sequent list option **)

let api_tac_rewrite =
  tac_rewrite

(** val api_tac_shift_left :
    lterm -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_shift_left =
  tac_shift_left

(** val api_tac_shift_right :
    lterm -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_shift_right =
  tac_shift_right

(** val api_tac_modmask :
    lterm -> Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_modmask =
  tac_modmask

(** val api_tac_overflow :
    Zarith_shim.z -> Zarith_shim.z -> lterm -> sequent -> sequent list option **)

let api_tac_overflow =
  tac_overflow

(** val api_tac_overflow_upstream :
    Zarith_shim.z -> Zarith_shim.z -> lterm -> sequent -> sequent list option **)

let api_tac_overflow_upstream =
  tac_overflow_upstream

(** val api_tac_congruence : sequent -> sequent list option **)

let api_tac_congruence =
  tac_congruence

(** val api_tac_congruence_upstream : sequent -> sequent list option **)

let api_tac_congruence_upstream =
  tac_congruence_upstream

(** val api_tac_compute_ite :
    lterm -> lterm -> lterm -> sequent -> sequent list option **)

let api_tac_compute_ite =
  tac_compute_ite

(** val api_tac_compute_ite_upstream :
    lterm -> lterm -> lterm -> sequent -> sequent list option **)

let api_tac_compute_ite_upstream =
  tac_compute_ite_upstream

(** val api_tac_separated : sequent -> sequent list option **)

let api_tac_separated =
  tac_separated

(** val api_tac_separated_upstream : sequent -> sequent list option **)

let api_tac_separated_upstream =
  tac_separated_upstream

(** val api_tac_filter_var : int -> sequent -> sequent list option **)

let api_tac_filter_var x s =
  tac_filter (fun p -> negb (focc x p)) s

(** val api_tac_filter_var_upstream :
    int -> sequent -> sequent list option **)

let api_tac_filter_var_upstream x s =
  tac_filter_upstream (fun p -> negb (focc x p)) s

(** val api_tac_lemma :
    lform list -> int -> int -> sequent -> sequent list option **)

let api_tac_lemma =
  tac_lemma

(** val api_tac_lemma_upstream :
    lform list -> int -> int -> sequent -> sequent list option **)

let api_tac_lemma_upstream =
  tac_lemma_upstream

(** val api_refuted_at : sequent list option -> genv -> sequent -> bool **)

let api_refuted_at r g s =
  match r with
  | Some l -> (&&) (forallb (seq_holds g) l) (negb (seq_holds g s))
  | None -> false
