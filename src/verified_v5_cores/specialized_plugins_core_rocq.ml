
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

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

  let rec eqb n m =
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
      n

  (** val divmod : int -> int -> int -> int -> int * int **)

  let rec divmod x y q u =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> (q, u))
      (fun x' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> divmod x' y (Stdlib.succ q) y)
        (fun u' -> divmod x' y q u')
        u)
      x

  (** val div : int -> int -> int **)

  let div x y =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> y)
      (fun y' -> fst (divmod x y' 0 y'))
      y
 end

module Pos =
 struct
  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n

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

type loc = Zarith_shim.z

type zone = loc list

type stmt_id = Zarith_shim.z

type fun_id = Zarith_shim.z

type state_id = Zarith_shim.z

type bhv_id = Zarith_shim.z

type tu_id = Zarith_shim.z

(** val z_mem : loc -> zone -> bool **)

let rec z_mem x = function
| [] -> false
| y :: tl -> (||) (Zarith_shim.z_eqb x y) (z_mem x tl)

(** val z_add : loc -> zone -> zone **)

let z_add x z0 =
  if z_mem x z0 then z0 else x :: z0

(** val z_union : zone -> zone -> zone **)

let rec z_union z1 z2 =
  match z1 with
  | [] -> z2
  | x :: tl -> z_add x (z_union tl z2)

(** val z_inter : zone -> zone -> zone **)

let rec z_inter z1 z2 =
  match z1 with
  | [] -> []
  | x :: tl -> if z_mem x z2 then z_add x (z_inter tl z2) else z_inter tl z2

(** val z_diff : zone -> zone -> zone **)

let rec z_diff z1 z2 =
  match z1 with
  | [] -> []
  | x :: tl -> if z_mem x z2 then z_diff tl z2 else z_add x (z_diff tl z2)

(** val z_subset : zone -> zone -> bool **)

let rec z_subset z1 z2 =
  match z1 with
  | [] -> true
  | x :: tl -> (&&) (z_mem x z2) (z_subset tl z2)

(** val z_empty : zone **)

let z_empty =
  []

(** val z_singleton : loc -> zone **)

let z_singleton x =
  x :: []

(** val z_range : loc -> int -> zone **)

let rec z_range base len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n ->
    base :: (z_range (Zarith_shim.z_add base Zarith_shim.z_one) n))
    len

type store = loc -> Zarith_shim.z

(** val store_upd : store -> loc -> Zarith_shim.z -> store **)

let store_upd s x v y =
  if Zarith_shim.z_eqb y x then v else s y

type bmem = Zarith_shim.z -> Zarith_shim.z

type rel_op =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

(** val rel_op_eqb : rel_op -> rel_op -> bool **)

let rel_op_eqb r1 r2 =
  match r1 with
  | RLt -> (match r2 with
            | RLt -> true
            | _ -> false)
  | RLe -> (match r2 with
            | RLe -> true
            | _ -> false)
  | RGt -> (match r2 with
            | RGt -> true
            | _ -> false)
  | RGe -> (match r2 with
            | RGe -> true
            | _ -> false)
  | REq -> (match r2 with
            | REq -> true
            | _ -> false)
  | RNe -> (match r2 with
            | RNe -> true
            | _ -> false)

(** val eval_rel : rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_rel r v1 v2 =
  match r with
  | RLt -> Zarith_shim.z_ltb v1 v2
  | RLe -> Zarith_shim.z_leb v1 v2
  | RGt -> Zarith_shim.z_ltb v2 v1
  | RGe -> Zarith_shim.z_leb v2 v1
  | REq -> Zarith_shim.z_eqb v1 v2
  | RNe -> negb (Zarith_shim.z_eqb v1 v2)

(** val sym_rel : rel_op -> rel_op **)

let sym_rel = function
| RLt -> RGt
| RLe -> RGe
| RGt -> RLt
| RGe -> RLe
| x -> x

(** val neg_rel : rel_op -> rel_op **)

let neg_rel = function
| RLt -> RGe
| RLe -> RGt
| RGt -> RLe
| RGe -> RLt
| REq -> RNe
| RNe -> REq

type bool3 =
| B3True
| B3False
| B3Undef

(** val b3_of_bool : bool -> bool3 **)

let b3_of_bool = function
| true -> B3True
| false -> B3False

(** val b3_not : bool3 -> bool3 **)

let b3_not = function
| B3True -> B3False
| B3False -> B3True
| B3Undef -> B3Undef

(** val b3_and : bool3 -> bool3 -> bool3 **)

let b3_and v1 v2 =
  match v1 with
  | B3True -> v2
  | B3False -> B3False
  | B3Undef -> (match v2 with
                | B3True -> B3Undef
                | x -> x)

(** val b3_or : bool3 -> bool3 -> bool3 **)

let b3_or v1 v2 =
  match v1 with
  | B3True -> B3True
  | B3False -> v2
  | B3Undef -> (match v2 with
                | B3True -> B3True
                | _ -> B3Undef)

type binop =
| BAdd
| BSub
| BMul
| BEq
| BLt

type expr =
| EConst of Zarith_shim.z
| EVar of loc
| ELoad of expr * zone
| EBinop of binop * expr * expr

type dgraph = { dg_nodes : zone;
                dg_edges : (Zarith_shim.z * Zarith_shim.z) list }

(** val dg_succs : dgraph -> Zarith_shim.z -> zone **)

let dg_succs g u =
  fold_right (fun e acc ->
    if Zarith_shim.z_eqb (fst e) u then z_add (snd e) acc else acc) []
    g.dg_edges

(** val dg_preds : dgraph -> Zarith_shim.z -> zone **)

let dg_preds g v =
  fold_right (fun e acc ->
    if Zarith_shim.z_eqb (snd e) v then z_add (fst e) acc else acc) []
    g.dg_edges

(** val dg_step : dgraph -> zone -> zone **)

let rec dg_step g = function
| [] -> []
| u :: tl -> z_union (dg_succs g u) (dg_step g tl)

(** val dg_reach_fuel : int -> dgraph -> zone -> zone **)

let rec dg_reach_fuel fuel g vis =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> vis)
    (fun n -> dg_reach_fuel n g (z_union vis (dg_step g vis)))
    fuel

(** val dg_reach : dgraph -> zone -> zone **)

let dg_reach g roots =
  dg_reach_fuel (length g.dg_nodes) g (z_inter roots g.dg_nodes)

type aorai_event =
| EvCall of fun_id * bhv_id list
| EvRet of fun_id

type aorai_term =
| ATConst of Zarith_shim.z
| ATVar of loc
| ATAdd of aorai_term * aorai_term
| ATSub of aorai_term * aorai_term

(** val eval_aorai_term : store -> aorai_term -> Zarith_shim.z **)

let rec eval_aorai_term s = function
| ATConst n -> n
| ATVar x -> s x
| ATAdd (t1, t2) ->
  Zarith_shim.z_add (eval_aorai_term s t1) (eval_aorai_term s t2)
| ATSub (t1, t2) ->
  Zarith_shim.z_sub (eval_aorai_term s t1) (eval_aorai_term s t2)

(** val aorai_term_eqb : aorai_term -> aorai_term -> bool **)

let rec aorai_term_eqb t1 t2 =
  match t1 with
  | ATConst n1 ->
    (match t2 with
     | ATConst n2 -> Zarith_shim.z_eqb n1 n2
     | _ -> false)
  | ATVar x1 ->
    (match t2 with
     | ATVar x2 -> Zarith_shim.z_eqb x1 x2
     | _ -> false)
  | ATAdd (a1, b1) ->
    (match t2 with
     | ATAdd (a2, b2) -> (&&) (aorai_term_eqb a1 a2) (aorai_term_eqb b1 b2)
     | _ -> false)
  | ATSub (a1, b1) ->
    (match t2 with
     | ATSub (a2, b2) -> (&&) (aorai_term_eqb a1 a2) (aorai_term_eqb b1 b2)
     | _ -> false)

(** val aorai_term_vars : aorai_term -> zone **)

let rec aorai_term_vars = function
| ATConst _ -> []
| ATVar x -> x :: []
| ATAdd (t1, t2) -> z_union (aorai_term_vars t1) (aorai_term_vars t2)
| ATSub (t1, t2) -> z_union (aorai_term_vars t1) (aorai_term_vars t2)

type aorai_cond =
| ACTrue
| ACFalse
| ACCall of fun_id * bhv_id option
| ACRet of fun_id
| ACRel of rel_op * aorai_term * aorai_term
| ACNot of aorai_cond
| ACAnd of aorai_cond * aorai_cond
| ACOr of aorai_cond * aorai_cond

(** val eval_aorai_cond : aorai_event -> store -> aorai_cond -> bool **)

let rec eval_aorai_cond ev s = function
| ACTrue -> true
| ACFalse -> false
| ACCall (kf, bhv) ->
  (match bhv with
   | Some b ->
     (match ev with
      | EvCall (kf', bs) -> (&&) (Zarith_shim.z_eqb kf kf') (z_mem b bs)
      | EvRet _ -> false)
   | None ->
     (match ev with
      | EvCall (kf', _) -> Zarith_shim.z_eqb kf kf'
      | EvRet _ -> false))
| ACRet kf ->
  (match ev with
   | EvCall (_, _) -> false
   | EvRet kf' -> Zarith_shim.z_eqb kf kf')
| ACRel (r, t1, t2) ->
  eval_rel r (eval_aorai_term s t1) (eval_aorai_term s t2)
| ACNot c1 -> negb (eval_aorai_cond ev s c1)
| ACAnd (c1, c2) -> (&&) (eval_aorai_cond ev s c1) (eval_aorai_cond ev s c2)
| ACOr (c1, c2) -> (||) (eval_aorai_cond ev s c1) (eval_aorai_cond ev s c2)

type rel_atom = (rel_op * aorai_term) * aorai_term

(** val rel_atom_eqb : rel_atom -> rel_atom -> bool **)

let rel_atom_eqb a1 a2 =
  let (p, t2) = a1 in
  let (r1, t1) = p in
  let (p0, u2) = a2 in
  let (r2, u1) = p0 in
  (&&) ((&&) (rel_op_eqb r1 r2) (aorai_term_eqb t1 u1)) (aorai_term_eqb t2 u2)

(** val aorai_swap_rel : rel_atom -> rel_atom **)

let aorai_swap_rel = function
| (p, t2) -> let (r, t1) = p in (((sym_rel r), t2), t1)

(** val aorai_swap_rel_upstream : rel_atom -> rel_atom **)

let aorai_swap_rel_upstream = function
| (p, t2) -> let (r, t1) = p in (((sym_rel r), t1), t2)

(** val aorai_contradict_rel : rel_atom -> rel_atom -> bool **)

let aorai_contradict_rel a1 a2 =
  let na2 = let (p, u2) = a2 in let (r, u1) = p in (((neg_rel r), u1), u2) in
  (||) (rel_atom_eqb a1 na2) (rel_atom_eqb (aorai_swap_rel a1) na2)

(** val aorai_contradict_rel_upstream : rel_atom -> rel_atom -> bool **)

let aorai_contradict_rel_upstream a1 a2 =
  let na2 = let (p, u2) = a2 in let (r, u1) = p in (((neg_rel r), u1), u2) in
  (||) (rel_atom_eqb a1 na2) (rel_atom_eqb (aorai_swap_rel_upstream a1) na2)

type aorai_lit =
| LitCall of fun_id * bhv_id option
| LitNotCall of fun_id * bhv_id option
| LitRet of fun_id
| LitNotRet of fun_id
| LitRel of rel_op * aorai_term * aorai_term

type aorai_clause = aorai_lit list

type aorai_dnf = aorai_clause list

(** val option_z_eqb :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let option_z_eqb o1 o2 =
  match o1 with
  | Some x -> (match o2 with
               | Some y -> Zarith_shim.z_eqb x y
               | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val aorai_lit_eqb : aorai_lit -> aorai_lit -> bool **)

let aorai_lit_eqb l1 l2 =
  match l1 with
  | LitCall (k1, b1) ->
    (match l2 with
     | LitCall (k2, b2) -> (&&) (Zarith_shim.z_eqb k1 k2) (option_z_eqb b1 b2)
     | _ -> false)
  | LitNotCall (k1, b1) ->
    (match l2 with
     | LitNotCall (k2, b2) ->
       (&&) (Zarith_shim.z_eqb k1 k2) (option_z_eqb b1 b2)
     | _ -> false)
  | LitRet k1 ->
    (match l2 with
     | LitRet k2 -> Zarith_shim.z_eqb k1 k2
     | _ -> false)
  | LitNotRet k1 ->
    (match l2 with
     | LitNotRet k2 -> Zarith_shim.z_eqb k1 k2
     | _ -> false)
  | LitRel (r1, t1, u1) ->
    (match l2 with
     | LitRel (r2, t2, u2) ->
       (&&) ((&&) (rel_op_eqb r1 r2) (aorai_term_eqb t1 t2))
         (aorai_term_eqb u1 u2)
     | _ -> false)

(** val aorai_clause_eqb : aorai_clause -> aorai_clause -> bool **)

let rec aorai_clause_eqb c1 c2 =
  match c1 with
  | [] -> (match c2 with
           | [] -> true
           | _ :: _ -> false)
  | l1 :: tl1 ->
    (match c2 with
     | [] -> false
     | l2 :: tl2 -> (&&) (aorai_lit_eqb l1 l2) (aorai_clause_eqb tl1 tl2))

(** val aorai_neg_lit : aorai_lit -> aorai_lit **)

let aorai_neg_lit = function
| LitCall (kf, b) -> LitNotCall (kf, b)
| LitNotCall (kf, b) -> LitCall (kf, b)
| LitRet kf -> LitNotRet kf
| LitNotRet kf -> LitRet kf
| LitRel (r, t1, t2) -> LitRel ((neg_rel r), t1, t2)

(** val dnf_and_clause : aorai_clause -> aorai_dnf -> aorai_dnf **)

let dnf_and_clause cl d =
  map (fun cl2 -> app cl cl2) d

(** val dnf_and : aorai_dnf -> aorai_dnf -> aorai_dnf **)

let dnf_and d1 d2 =
  flat_map (fun cl -> dnf_and_clause cl d2) d1

(** val aorai_to_dnf_pol : bool -> aorai_cond -> aorai_dnf **)

let rec aorai_to_dnf_pol pol = function
| ACTrue -> if pol then [] :: [] else []
| ACFalse -> if pol then [] else [] :: []
| ACCall (kf, b) ->
  if pol
  then ((LitCall (kf, b)) :: []) :: []
  else ((LitNotCall (kf, b)) :: []) :: []
| ACRet kf ->
  if pol then ((LitRet kf) :: []) :: [] else ((LitNotRet kf) :: []) :: []
| ACRel (r, t1, t2) ->
  if pol
  then ((LitRel (r, t1, t2)) :: []) :: []
  else ((LitRel ((neg_rel r), t1, t2)) :: []) :: []
| ACNot c1 -> aorai_to_dnf_pol (negb pol) c1
| ACAnd (c1, c2) ->
  if pol
  then dnf_and (aorai_to_dnf_pol true c1) (aorai_to_dnf_pol true c2)
  else app (aorai_to_dnf_pol false c1) (aorai_to_dnf_pol false c2)
| ACOr (c1, c2) ->
  if pol
  then app (aorai_to_dnf_pol true c1) (aorai_to_dnf_pol true c2)
  else dnf_and (aorai_to_dnf_pol false c1) (aorai_to_dnf_pol false c2)

(** val aorai_to_dnf : aorai_cond -> aorai_dnf **)

let aorai_to_dnf c =
  aorai_to_dnf_pol true c

type pos_ev_acc =
| PEvNone
| PEvCall of fun_id * bhv_id list
| PEvRet of fun_id

(** val pos_ev_to_lits : pos_ev_acc -> aorai_clause **)

let pos_ev_to_lits = function
| PEvNone -> []
| PEvCall (kf, bhvs) ->
  (match bhvs with
   | [] -> (LitCall (kf, None)) :: []
   | b :: bs -> map (fun x -> LitCall (kf, (Some x))) (b :: bs))
| PEvRet kf -> (LitRet kf) :: []

(** val collect_pos_ev : pos_ev_acc -> aorai_clause -> pos_ev_acc option **)

let rec collect_pos_ev acc = function
| [] -> Some acc
| a :: tl ->
  (match a with
   | LitCall (kf, bhv) ->
     (match bhv with
      | Some b ->
        (match acc with
         | PEvNone -> collect_pos_ev (PEvCall (kf, (b :: []))) tl
         | PEvCall (kf', bs) ->
           if Zarith_shim.z_eqb kf kf'
           then collect_pos_ev (PEvCall (kf', (z_add b bs))) tl
           else None
         | PEvRet _ -> None)
      | None ->
        (match acc with
         | PEvNone -> collect_pos_ev (PEvCall (kf, [])) tl
         | PEvCall (kf', bs) ->
           if Zarith_shim.z_eqb kf kf'
           then collect_pos_ev (PEvCall (kf', bs)) tl
           else None
         | PEvRet _ -> None))
   | LitRet kf ->
     (match acc with
      | PEvNone -> collect_pos_ev (PEvRet kf) tl
      | PEvCall (_, _) -> None
      | PEvRet kf' ->
        if Zarith_shim.z_eqb kf kf'
        then collect_pos_ev (PEvRet kf') tl
        else None)
   | _ -> collect_pos_ev acc tl)

(** val filter_non_pos_lits :
    pos_ev_acc -> aorai_clause -> aorai_clause option **)

let rec filter_non_pos_lits p = function
| [] -> Some []
| l :: tl ->
  (match l with
   | LitNotCall (kf, bhv) ->
     (match bhv with
      | Some b ->
        (match p with
         | PEvNone -> option_map (fun x -> l :: x) (filter_non_pos_lits p tl)
         | PEvCall (kf', bs) ->
           if Zarith_shim.z_eqb kf kf'
           then if z_mem b bs
                then None
                else option_map (fun x -> l :: x) (filter_non_pos_lits p tl)
           else filter_non_pos_lits p tl
         | PEvRet _ -> filter_non_pos_lits p tl)
      | None ->
        (match p with
         | PEvNone -> option_map (fun x -> l :: x) (filter_non_pos_lits p tl)
         | PEvCall (kf', _) ->
           if Zarith_shim.z_eqb kf kf' then None else filter_non_pos_lits p tl
         | PEvRet _ -> filter_non_pos_lits p tl))
   | LitNotRet kf ->
     (match p with
      | PEvNone -> option_map (fun x -> l :: x) (filter_non_pos_lits p tl)
      | PEvCall (_, _) -> filter_non_pos_lits p tl
      | PEvRet kf' ->
        if Zarith_shim.z_eqb kf kf' then None else filter_non_pos_lits p tl)
   | LitRel (_, _, _) ->
     option_map (fun x -> l :: x) (filter_non_pos_lits p tl)
   | _ -> filter_non_pos_lits p tl)

(** val aorai_positive_call_ret : aorai_clause -> aorai_clause option **)

let aorai_positive_call_ret cl =
  match collect_pos_ev PEvNone cl with
  | Some p ->
    (match filter_non_pos_lits p cl with
     | Some rest -> Some (app (pos_ev_to_lits p) rest)
     | None -> None)
  | None -> None

type pos_ev_up =
| PEvUpNone
| PEvUpCall of fun_id * bhv_id option
| PEvUpRet of fun_id

(** val collect_pos_ev_upstream :
    pos_ev_up -> aorai_clause -> pos_ev_up option **)

let rec collect_pos_ev_upstream acc = function
| [] -> Some acc
| a :: tl ->
  (match a with
   | LitCall (kf, b) ->
     (match acc with
      | PEvUpNone -> collect_pos_ev_upstream (PEvUpCall (kf, b)) tl
      | PEvUpCall (kf', b') ->
        if Zarith_shim.z_eqb kf kf'
        then (match b with
              | Some x ->
                (match b' with
                 | Some _ ->
                   collect_pos_ev_upstream (PEvUpCall (kf', (Some x))) tl
                 | None -> collect_pos_ev_upstream (PEvUpCall (kf', None)) tl)
              | None -> collect_pos_ev_upstream (PEvUpCall (kf', None)) tl)
        else None
      | PEvUpRet _ -> None)
   | LitRet kf ->
     (match acc with
      | PEvUpNone -> collect_pos_ev_upstream (PEvUpRet kf) tl
      | PEvUpCall (_, _) -> None
      | PEvUpRet kf' ->
        if Zarith_shim.z_eqb kf kf'
        then collect_pos_ev_upstream (PEvUpRet kf') tl
        else None)
   | _ -> collect_pos_ev_upstream acc tl)

(** val filter_non_pos_upstream :
    pos_ev_up -> aorai_clause -> aorai_clause option **)

let rec filter_non_pos_upstream p = function
| [] -> Some []
| l :: tl ->
  (match l with
   | LitNotCall (kf, b) ->
     (match p with
      | PEvUpNone ->
        option_map (fun x -> l :: x) (filter_non_pos_upstream p tl)
      | PEvUpCall (kf', b') ->
        if Zarith_shim.z_eqb kf kf'
        then (match b' with
              | Some x ->
                (match b with
                 | Some y ->
                   if Zarith_shim.z_eqb x y
                   then None
                   else option_map (fun x0 -> l :: x0)
                          (filter_non_pos_upstream p tl)
                 | None -> None)
              | None -> None)
        else filter_non_pos_upstream p tl
      | PEvUpRet _ -> filter_non_pos_upstream p tl)
   | LitNotRet kf ->
     (match p with
      | PEvUpNone ->
        option_map (fun x -> l :: x) (filter_non_pos_upstream p tl)
      | PEvUpCall (_, _) -> filter_non_pos_upstream p tl
      | PEvUpRet kf' ->
        if Zarith_shim.z_eqb kf kf'
        then None
        else filter_non_pos_upstream p tl)
   | LitRel (_, _, _) ->
     option_map (fun x -> l :: x) (filter_non_pos_upstream p tl)
   | _ -> filter_non_pos_upstream p tl)

(** val aorai_positive_call_ret_upstream :
    aorai_clause -> aorai_clause option **)

let aorai_positive_call_ret_upstream cl =
  match collect_pos_ev_upstream PEvUpNone cl with
  | Some p ->
    (match filter_non_pos_upstream p cl with
     | Some rest ->
       let head =
         match p with
         | PEvUpNone -> []
         | PEvUpCall (kf, b) -> (LitCall (kf, b)) :: []
         | PEvUpRet kf -> (LitRet kf) :: []
       in
       Some (app head rest)
     | None -> None)
  | None -> None

(** val lit_contradicts_rel : rel_atom -> aorai_clause -> bool **)

let rec lit_contradicts_rel a = function
| [] -> false
| a0 :: tl ->
  (match a0 with
   | LitRel (r, t1, t2) ->
     (||) (aorai_contradict_rel a ((r, t1), t2)) (lit_contradicts_rel a tl)
   | _ -> lit_contradicts_rel a tl)

(** val aorai_clause_has_rel_contra : aorai_clause -> bool **)

let rec aorai_clause_has_rel_contra = function
| [] -> false
| a :: tl ->
  (match a with
   | LitRel (r, t1, t2) ->
     (||) (lit_contradicts_rel ((r, t1), t2) tl)
       (aorai_clause_has_rel_contra tl)
   | _ -> aorai_clause_has_rel_contra tl)

(** val aorai_simplify_clause : aorai_clause -> aorai_clause option **)

let aorai_simplify_clause cl =
  match aorai_positive_call_ret cl with
  | Some cl1 -> if aorai_clause_has_rel_contra cl1 then None else Some cl1
  | None -> None

(** val aorai_simplify_clauses_acc : aorai_dnf -> aorai_dnf -> aorai_dnf **)

let rec aorai_simplify_clauses_acc acc = function
| [] -> acc
| cl :: tl ->
  (match aorai_simplify_clause cl with
   | Some cl' ->
     (match cl' with
      | [] -> [] :: []
      | l :: l0 ->
        (match l0 with
         | [] ->
           if existsb (aorai_clause_eqb ((aorai_neg_lit l) :: [])) acc
           then [] :: []
           else aorai_simplify_clauses_acc ((l :: []) :: acc) tl
         | _ :: _ -> aorai_simplify_clauses_acc (cl' :: acc) tl))
   | None -> aorai_simplify_clauses_acc acc tl)

(** val aorai_simplify_clauses : aorai_dnf -> aorai_dnf **)

let aorai_simplify_clauses d =
  aorai_simplify_clauses_acc [] d

(** val aorai_negative_clause : aorai_clause -> aorai_clause **)

let aorai_negative_clause cl =
  map aorai_neg_lit cl

(** val aorai_simplify_clauses_upstream_acc :
    aorai_dnf -> aorai_dnf -> aorai_dnf **)

let rec aorai_simplify_clauses_upstream_acc acc = function
| [] -> acc
| cl :: tl ->
  (match cl with
   | [] -> [] :: []
   | _ :: _ ->
     if existsb (aorai_clause_eqb (aorai_negative_clause cl)) acc
     then [] :: []
     else aorai_simplify_clauses_upstream_acc (cl :: acc) tl)

(** val aorai_simplify_clauses_upstream : aorai_dnf -> aorai_dnf **)

let aorai_simplify_clauses_upstream d =
  aorai_simplify_clauses_upstream_acc [] d

(** val aorai_cond_of_lit : aorai_lit -> aorai_cond **)

let aorai_cond_of_lit = function
| LitCall (kf, b) -> ACCall (kf, b)
| LitNotCall (kf, b) -> ACNot (ACCall (kf, b))
| LitRet kf -> ACRet kf
| LitNotRet kf -> ACNot (ACRet kf)
| LitRel (r, t1, t2) -> ACRel (r, t1, t2)

(** val aorai_cond_of_clause : aorai_clause -> aorai_cond **)

let rec aorai_cond_of_clause = function
| [] -> ACTrue
| l :: tl ->
  (match tl with
   | [] -> aorai_cond_of_lit l
   | _ :: _ -> ACAnd ((aorai_cond_of_lit l), (aorai_cond_of_clause tl)))

(** val aorai_cond_of_dnf : aorai_dnf -> aorai_cond **)

let rec aorai_cond_of_dnf = function
| [] -> ACFalse
| cl :: tl ->
  (match tl with
   | [] -> aorai_cond_of_clause cl
   | _ :: _ -> ACOr ((aorai_cond_of_clause cl), (aorai_cond_of_dnf tl)))

(** val aorai_simplify_cond : aorai_cond -> aorai_cond **)

let aorai_simplify_cond c =
  aorai_cond_of_dnf (aorai_simplify_clauses (aorai_to_dnf c))

(** val aorai_cmp_to_Z : int -> Zarith_shim.z **)

let aorai_cmp_to_Z c =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> Zarith_shim.z_zero)
    (fun _ -> Zarith_shim.z_opp Zarith_shim.z_one)
    (fun _ -> Zarith_shim.z_one)
    c

(** val aorai_eval_rel_val :
    rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let aorai_eval_rel_val r v1 v2 =
  let c = aorai_cmp_to_Z (Zarith_shim.z_compare v1 v2) in
  (match r with
   | RLt -> Zarith_shim.z_ltb c Zarith_shim.z_zero
   | RLe -> Zarith_shim.z_leb c Zarith_shim.z_zero
   | RGt -> Zarith_shim.z_ltb Zarith_shim.z_zero c
   | RGe -> Zarith_shim.z_leb Zarith_shim.z_zero c
   | REq -> Zarith_shim.z_eqb c Zarith_shim.z_zero
   | RNe -> negb (Zarith_shim.z_eqb c Zarith_shim.z_zero))

(** val aorai_eval_rel_val_upstream :
    rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let aorai_eval_rel_val_upstream r v1 v2 =
  let c = aorai_cmp_to_Z (Zarith_shim.z_compare v1 v2) in
  (match r with
   | RLt -> Zarith_shim.z_ltb Zarith_shim.z_zero c
   | RLe -> Zarith_shim.z_leb Zarith_shim.z_zero c
   | RGt -> Zarith_shim.z_ltb c Zarith_shim.z_zero
   | RGe -> Zarith_shim.z_leb c Zarith_shim.z_zero
   | REq -> Zarith_shim.z_eqb Zarith_shim.z_zero c
   | RNe -> negb (Zarith_shim.z_eqb Zarith_shim.z_zero c))

type init_var_info = { ivi_init : Zarith_shim.z option; ivi_volatile : 
                       bool; ivi_extern : bool }

type init_env = { ie_lib_entry : bool; ie_vars : (loc * init_var_info) list }

(** val lookup_init_var :
    (loc * init_var_info) list -> loc -> init_var_info option **)

let rec lookup_init_var vars x =
  match vars with
  | [] -> None
  | p :: tl ->
    let (y, info) = p in
    if Zarith_shim.z_eqb x y then Some info else lookup_init_var tl x

(** val aorai_eval_var_init : init_env -> loc -> Zarith_shim.z option **)

let aorai_eval_var_init env x =
  if env.ie_lib_entry
  then None
  else (match lookup_init_var env.ie_vars x with
        | Some info ->
          if (||) info.ivi_volatile info.ivi_extern
          then None
          else Some
                 (match info.ivi_init with
                  | Some v -> v
                  | None -> Zarith_shim.z_zero)
        | None -> None)

(** val aorai_eval_var_init_upstream :
    init_env -> loc -> Zarith_shim.z option **)

let aorai_eval_var_init_upstream env x =
  if env.ie_lib_entry
  then None
  else (match lookup_init_var env.ie_vars x with
        | Some info ->
          Some
            (match info.ivi_init with
             | Some v -> v
             | None -> Zarith_shim.z_zero)
        | None -> None)

(** val aorai_eval_term_init :
    init_env -> aorai_term -> Zarith_shim.z option **)

let rec aorai_eval_term_init env = function
| ATConst n -> Some n
| ATVar x -> aorai_eval_var_init env x
| ATAdd (t1, t2) ->
  (match aorai_eval_term_init env t1 with
   | Some v1 ->
     (match aorai_eval_term_init env t2 with
      | Some v2 -> Some (Zarith_shim.z_add v1 v2)
      | None -> None)
   | None -> None)
| ATSub (t1, t2) ->
  (match aorai_eval_term_init env t1 with
   | Some v1 ->
     (match aorai_eval_term_init env t2 with
      | Some v2 -> Some (Zarith_shim.z_sub v1 v2)
      | None -> None)
   | None -> None)

(** val aorai_eval_term_init_upstream :
    init_env -> aorai_term -> Zarith_shim.z option **)

let rec aorai_eval_term_init_upstream env = function
| ATConst n -> Some n
| ATVar x -> aorai_eval_var_init_upstream env x
| ATAdd (t1, t2) ->
  (match aorai_eval_term_init_upstream env t1 with
   | Some v1 ->
     (match aorai_eval_term_init_upstream env t2 with
      | Some v2 -> Some (Zarith_shim.z_add v1 v2)
      | None -> None)
   | None -> None)
| ATSub (t1, t2) ->
  (match aorai_eval_term_init_upstream env t1 with
   | Some v1 ->
     (match aorai_eval_term_init_upstream env t2 with
      | Some v2 -> Some (Zarith_shim.z_sub v1 v2)
      | None -> None)
   | None -> None)

(** val aorai_eval_rel_init : init_env -> fun_id -> aorai_cond -> bool3 **)

let rec aorai_eval_rel_init env main_kf = function
| ACTrue -> B3True
| ACCall (kf, bhv) ->
  (match bhv with
   | Some _ -> if Zarith_shim.z_eqb kf main_kf then B3Undef else B3False
   | None -> b3_of_bool (Zarith_shim.z_eqb kf main_kf))
| ACRel (r, t1, t2) ->
  (match aorai_eval_term_init env t1 with
   | Some v1 ->
     (match aorai_eval_term_init env t2 with
      | Some v2 -> b3_of_bool (aorai_eval_rel_val r v1 v2)
      | None -> B3Undef)
   | None -> B3Undef)
| ACNot c1 -> b3_not (aorai_eval_rel_init env main_kf c1)
| ACAnd (c1, c2) ->
  b3_and (aorai_eval_rel_init env main_kf c1)
    (aorai_eval_rel_init env main_kf c2)
| ACOr (c1, c2) ->
  b3_or (aorai_eval_rel_init env main_kf c1)
    (aorai_eval_rel_init env main_kf c2)
| _ -> B3False

(** val aorai_eval_rel_init_upstream :
    init_env -> fun_id -> aorai_cond -> bool3 **)

let rec aorai_eval_rel_init_upstream env main_kf = function
| ACTrue -> B3True
| ACCall (kf, bhv) ->
  (match bhv with
   | Some _ -> if Zarith_shim.z_eqb kf main_kf then B3Undef else B3False
   | None -> b3_of_bool (Zarith_shim.z_eqb kf main_kf))
| ACRel (r, t1, t2) ->
  (match aorai_eval_term_init_upstream env t1 with
   | Some v1 ->
     (match aorai_eval_term_init_upstream env t2 with
      | Some v2 -> b3_of_bool (aorai_eval_rel_val_upstream r v1 v2)
      | None -> B3Undef)
   | None -> B3Undef)
| ACNot c1 -> aorai_eval_rel_init_upstream env main_kf c1
| ACAnd (c1, c2) ->
  b3_and (aorai_eval_rel_init_upstream env main_kf c1)
    (aorai_eval_rel_init_upstream env main_kf c2)
| ACOr (c1, c2) ->
  b3_or (aorai_eval_rel_init_upstream env main_kf c1)
    (aorai_eval_rel_init_upstream env main_kf c2)
| _ -> B3False

type aorai_range =
| RFixed of Zarith_shim.z
| RInterval of Zarith_shim.z * Zarith_shim.z
| RUnbounded of Zarith_shim.z
| RUnknown

(** val aorai_included_range : aorai_range -> aorai_range -> bool **)

let aorai_included_range r1 r2 =
  match r1 with
  | RFixed c1 ->
    (match r2 with
     | RFixed c2 -> Zarith_shim.z_eqb c1 c2
     | RInterval (lo2, hi2) ->
       (&&) (Zarith_shim.z_leb lo2 c1) (Zarith_shim.z_leb c1 hi2)
     | RUnbounded lo2 -> Zarith_shim.z_leb lo2 c1
     | RUnknown -> true)
  | RInterval (lo1, hi1) ->
    (match r2 with
     | RFixed c2 -> (&&) (Zarith_shim.z_eqb lo1 c2) (Zarith_shim.z_eqb hi1 c2)
     | RInterval (lo2, hi2) ->
       (&&) (Zarith_shim.z_leb lo2 lo1) (Zarith_shim.z_leb hi1 hi2)
     | RUnbounded lo2 -> Zarith_shim.z_leb lo2 lo1
     | RUnknown -> true)
  | RUnbounded lo1 ->
    (match r2 with
     | RUnbounded lo2 -> Zarith_shim.z_leb lo2 lo1
     | RUnknown -> true
     | _ -> false)
  | RUnknown -> (match r2 with
                 | RUnknown -> true
                 | _ -> false)

(** val aorai_included_range_upstream : aorai_range -> aorai_range -> bool **)

let aorai_included_range_upstream r1 r2 =
  match r1 with
  | RFixed c1 ->
    (match r2 with
     | RFixed c2 -> Zarith_shim.z_eqb c1 c2
     | RInterval (lo2, hi2) ->
       (&&) (Zarith_shim.z_leb lo2 c1) (Zarith_shim.z_leb c1 hi2)
     | RUnbounded lo2 -> Zarith_shim.z_leb lo2 c1
     | RUnknown -> true)
  | RInterval (lo1, hi1) ->
    (match r2 with
     | RFixed c2 -> (&&) (Zarith_shim.z_eqb lo1 c2) (Zarith_shim.z_eqb hi1 c2)
     | RInterval (lo2, hi2) ->
       (&&) (Zarith_shim.z_leb lo2 lo1) (Zarith_shim.z_leb hi1 hi2)
     | RUnbounded lo2 -> Zarith_shim.z_leb lo1 lo2
     | RUnknown -> true)
  | RUnbounded lo1 ->
    (match r2 with
     | RUnbounded lo2 -> Zarith_shim.z_leb lo1 lo2
     | RUnknown -> true
     | _ -> false)
  | RUnknown -> (match r2 with
                 | RUnknown -> true
                 | _ -> false)

(** val aorai_merge_range : aorai_range -> aorai_range -> aorai_range **)

let aorai_merge_range r1 r2 =
  match r1 with
  | RFixed c ->
    (match r2 with
     | RFixed c2 ->
       if Zarith_shim.z_eqb c c2
       then RFixed c
       else RInterval ((Zarith_shim.z_min c c2), (Zarith_shim.z_max c c2))
     | RInterval (lo, hi) ->
       RInterval ((Zarith_shim.z_min c lo), (Zarith_shim.z_max c hi))
     | RUnbounded lo -> RUnbounded (Zarith_shim.z_min c lo)
     | RUnknown -> RUnknown)
  | RInterval (lo1, hi1) ->
    (match r2 with
     | RFixed c ->
       RInterval ((Zarith_shim.z_min c lo1), (Zarith_shim.z_max c hi1))
     | RInterval (lo2, hi2) ->
       RInterval ((Zarith_shim.z_min lo1 lo2), (Zarith_shim.z_max hi1 hi2))
     | RUnbounded lo2 -> RUnbounded (Zarith_shim.z_min lo1 lo2)
     | RUnknown -> RUnknown)
  | RUnbounded lo1 ->
    (match r2 with
     | RFixed c -> RUnbounded (Zarith_shim.z_min c lo1)
     | RInterval (lo2, _) -> RUnbounded (Zarith_shim.z_min lo2 lo1)
     | RUnbounded lo2 -> RUnbounded (Zarith_shim.z_min lo1 lo2)
     | RUnknown -> RUnknown)
  | RUnknown -> RUnknown

(** val aorai_compose_range : aorai_range -> aorai_range -> aorai_range **)

let aorai_compose_range r1 r2 =
  match r1 with
  | RFixed c ->
    (match r2 with
     | RFixed c2 -> RFixed (Zarith_shim.z_add c c2)
     | RInterval (lo, hi) ->
       RInterval ((Zarith_shim.z_add c lo), (Zarith_shim.z_add c hi))
     | RUnbounded lo -> RUnbounded (Zarith_shim.z_add c lo)
     | RUnknown -> RUnknown)
  | RInterval (lo1, hi1) ->
    (match r2 with
     | RFixed c ->
       RInterval ((Zarith_shim.z_add c lo1), (Zarith_shim.z_add c hi1))
     | RInterval (lo2, hi2) ->
       RInterval ((Zarith_shim.z_add lo1 lo2), (Zarith_shim.z_add hi1 hi2))
     | RUnbounded lo2 -> RUnbounded (Zarith_shim.z_add lo1 lo2)
     | RUnknown -> RUnknown)
  | RUnbounded lo1 ->
    (match r2 with
     | RFixed c -> RUnbounded (Zarith_shim.z_add c lo1)
     | RInterval (lo2, _) -> RUnbounded (Zarith_shim.z_add lo2 lo1)
     | RUnbounded lo2 -> RUnbounded (Zarith_shim.z_add lo1 lo2)
     | RUnknown -> RUnknown)
  | RUnknown -> RUnknown

(** val aorai_join_range : aorai_range -> aorai_range -> aorai_range **)

let aorai_join_range old cur =
  if aorai_included_range cur old then old else aorai_merge_range old cur

(** val aorai_join_range_upstream :
    aorai_range -> aorai_range -> aorai_range **)

let aorai_join_range_upstream old cur =
  if aorai_included_range_upstream cur old
  then old
  else aorai_merge_range old cur

type state_rel = (state_id * state_id) list

(** val compose_state_rel : state_rel -> state_rel -> state_rel **)

let compose_state_rel r_pre r_post =
  flat_map (fun p ->
    flat_map (fun q ->
      if Zarith_shim.z_eqb (snd p) (fst q)
      then ((fst p), (snd q)) :: []
      else []) r_post)
    r_pre

(** val aorai_exit_loops : state_rel list -> state_rel -> state_rel **)

let rec aorai_exit_loops exited_loops cur =
  match exited_loops with
  | [] -> cur
  | l_pre :: rest -> aorai_exit_loops rest (compose_state_rel l_pre cur)

(** val aorai_exit_loops_upstream :
    state_rel list -> state_rel -> state_rel **)

let aorai_exit_loops_upstream exited_loops cur =
  match exited_loops with
  | [] -> cur
  | l_pre :: _ -> compose_state_rel l_pre cur

type aorai_action = { act_var : loc; act_rhs : aorai_term }

(** val exec_aorai_action : store -> aorai_action -> store **)

let exec_aorai_action s a =
  store_upd s a.act_var (eval_aorai_term s a.act_rhs)

(** val exec_aorai_actions : store -> aorai_action list -> store **)

let rec exec_aorai_actions s = function
| [] -> s
| a :: tl -> exec_aorai_actions (exec_aorai_action s a) tl

(** val action_written_locs : aorai_action list -> zone **)

let action_written_locs acts =
  fold_right (fun a acc -> z_add a.act_var acc) [] acts

(** val action_read_locs : aorai_action list -> zone **)

let action_read_locs acts =
  fold_right (fun a acc -> z_union (aorai_term_vars a.act_rhs) acc) [] acts

type state_label =
| LblPre
| LblLoopEntry
| LblHere

type post_guard_spec = { pg_label : state_label; pg_cond : aorai_cond }

(** val aorai_post_guard :
    aorai_cond -> aorai_action list -> post_guard_spec **)

let aorai_post_guard guard _ =
  { pg_label = LblPre; pg_cond = guard }

(** val aorai_post_guard_upstream :
    aorai_cond -> aorai_action list -> post_guard_spec **)

let aorai_post_guard_upstream guard _ =
  { pg_label = LblHere; pg_cond = guard }

type loop_inv_eq = { li_lhs_var : loc; li_rhs_label : state_label;
                     li_rhs_var : loc; li_offset : Zarith_shim.z }

(** val aorai_loop_inv_label : state_label -> state_label **)

let aorai_loop_inv_label start =
  start

(** val aorai_loop_inv_label_upstream : state_label -> state_label **)

let aorai_loop_inv_label_upstream _ =
  LblPre

(** val mk_loop_inv_eq :
    state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq **)

let mk_loop_inv_eq start lhs rhs off =
  { li_lhs_var = lhs; li_rhs_label = (aorai_loop_inv_label start);
    li_rhs_var = rhs; li_offset = off }

(** val mk_loop_inv_eq_upstream :
    state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq **)

let mk_loop_inv_eq_upstream start lhs rhs off =
  { li_lhs_var = lhs; li_rhs_label = (aorai_loop_inv_label_upstream start);
    li_rhs_var = rhs; li_offset = off }

type aorai_trans = { tr_src : state_id; tr_dst : state_id;
                     tr_guard : aorai_cond; tr_actions : aorai_action list }

(** val aorai_other_guard : aorai_cond list -> aorai_cond **)

let aorai_other_guard explicit_guards =
  fold_right (fun g acc -> ACAnd ((ACNot g), acc)) ACTrue explicit_guards

(** val aorai_default_trans :
    state_id -> state_id -> aorai_cond list -> aorai_action list ->
    aorai_trans **)

let aorai_default_trans src dst explicit_guards other_acts =
  { tr_src = src; tr_dst = dst; tr_guard =
    (aorai_other_guard explicit_guards); tr_actions = other_acts }

(** val aorai_default_trans_upstream :
    state_id -> state_id -> aorai_cond list -> aorai_action list ->
    aorai_trans **)

let aorai_default_trans_upstream src dst explicit_guards _ =
  { tr_src = src; tr_dst = dst; tr_guard =
    (aorai_other_guard explicit_guards); tr_actions = [] }

(** val aorai_parse_sub_left_aux :
    aorai_term -> aorai_term list -> aorai_term **)

let rec aorai_parse_sub_left_aux acc = function
| [] -> acc
| t :: rest -> aorai_parse_sub_left_aux (ATSub (acc, t)) rest

(** val aorai_parse_sub_left : aorai_term -> aorai_term list -> aorai_term **)

let aorai_parse_sub_left =
  aorai_parse_sub_left_aux

(** val aorai_parse_sub_right_upstream :
    aorai_term -> aorai_term list -> aorai_term **)

let rec aorai_parse_sub_right_upstream head = function
| [] -> head
| t :: rest -> ATSub (head, (aorai_parse_sub_right_upstream t rest))

type aorai_automaton = { aa_states : state_id list; aa_reject : state_id;
                         aa_cur_state_loc : loc; aa_history_locs : loc list;
                         aa_bhv_reads : (bhv_id * zone) list;
                         aa_trans : aorai_trans list }

(** val lookup_bhv_reads : (bhv_id * zone) list -> bhv_id -> zone **)

let rec lookup_bhv_reads tbl b =
  match tbl with
  | [] -> []
  | p :: tl ->
    let (b', z0) = p in
    if Zarith_shim.z_eqb b b' then z0 else lookup_bhv_reads tl b

(** val aorai_cond_read_locs : (bhv_id * zone) list -> aorai_cond -> zone **)

let rec aorai_cond_read_locs bhv_tbl = function
| ACCall (_, bhv) ->
  (match bhv with
   | Some b -> lookup_bhv_reads bhv_tbl b
   | None -> [])
| ACRel (_, t1, t2) -> z_union (aorai_term_vars t1) (aorai_term_vars t2)
| ACNot c1 -> aorai_cond_read_locs bhv_tbl c1
| ACAnd (c1, c2) ->
  z_union (aorai_cond_read_locs bhv_tbl c1) (aorai_cond_read_locs bhv_tbl c2)
| ACOr (c1, c2) ->
  z_union (aorai_cond_read_locs bhv_tbl c1) (aorai_cond_read_locs bhv_tbl c2)
| _ -> []

(** val aorai_cond_read_locs_upstream : aorai_cond -> zone **)

let rec aorai_cond_read_locs_upstream = function
| ACRel (_, t1, t2) -> z_union (aorai_term_vars t1) (aorai_term_vars t2)
| ACNot c1 -> aorai_cond_read_locs_upstream c1
| ACAnd (c1, c2) ->
  z_union (aorai_cond_read_locs_upstream c1)
    (aorai_cond_read_locs_upstream c2)
| ACOr (c1, c2) ->
  z_union (aorai_cond_read_locs_upstream c1)
    (aorai_cond_read_locs_upstream c2)
| _ -> []

(** val find_enabled_trans :
    aorai_trans list -> state_id -> aorai_event -> store -> aorai_trans option **)

let rec find_enabled_trans trs st ev s =
  match trs with
  | [] -> None
  | tr :: tl ->
    if (&&) (Zarith_shim.z_eqb tr.tr_src st)
         (eval_aorai_cond ev s tr.tr_guard)
    then Some tr
    else find_enabled_trans tl st ev s

(** val shift_history : loc list -> Zarith_shim.z -> store -> store **)

let rec shift_history hlocs incoming s =
  match hlocs with
  | [] -> s
  | h :: tl ->
    let prev = s h in shift_history tl prev (store_upd s h incoming)

(** val aorai_all_action_writes : aorai_automaton -> zone **)

let aorai_all_action_writes a =
  fold_right (fun tr acc -> z_union (action_written_locs tr.tr_actions) acc)
    [] a.aa_trans

(** val aorai_all_trans_reads : aorai_automaton -> zone **)

let aorai_all_trans_reads a =
  fold_right (fun tr acc ->
    z_union (aorai_cond_read_locs a.aa_bhv_reads tr.tr_guard)
      (z_union (action_read_locs tr.tr_actions) acc))
    [] a.aa_trans

(** val aorai_all_trans_reads_upstream : aorai_automaton -> zone **)

let aorai_all_trans_reads_upstream a =
  fold_right (fun tr acc ->
    z_union (aorai_cond_read_locs_upstream tr.tr_guard)
      (z_union (action_read_locs tr.tr_actions) acc))
    [] a.aa_trans

(** val aorai_sync_assigns : aorai_automaton -> zone **)

let aorai_sync_assigns a =
  z_add a.aa_cur_state_loc
    (z_union a.aa_history_locs (aorai_all_action_writes a))

(** val aorai_sync_assigns_upstream : aorai_automaton -> zone **)

let aorai_sync_assigns_upstream a =
  z_add a.aa_cur_state_loc (aorai_all_action_writes a)

(** val aorai_sync_from : aorai_automaton -> zone **)

let aorai_sync_from a =
  z_union (aorai_sync_assigns a) (aorai_all_trans_reads a)

(** val aorai_sync_from_upstream : aorai_automaton -> zone **)

let aorai_sync_from_upstream a =
  z_union (aorai_sync_assigns_upstream a) (aorai_all_trans_reads_upstream a)

(** val effective_reach :
    aorai_automaton -> bool -> state_id list -> state_id list **)

let effective_reach a spec_off reach =
  if spec_off then a.aa_states else reach

(** val effective_reach_upstream : bool -> state_id list -> state_id list **)

let effective_reach_upstream spec_off reach =
  if spec_off then [] else reach

(** val filter_reach_trans :
    state_id list -> aorai_trans list -> aorai_trans list **)

let filter_reach_trans eff_reach trs =
  filter (fun tr -> z_mem tr.tr_src eff_reach) trs

type sync_result = { sr_state : state_id; sr_store : store; sr_assigns : 
                     zone; sr_from : zone }

(** val aorai_sync_step :
    aorai_automaton -> bool -> state_id list -> state_id -> aorai_event ->
    store -> sync_result **)

let aorai_sync_step a spec_off reach st ev s =
  let eff = effective_reach a spec_off reach in
  let trs = filter_reach_trans eff a.aa_trans in
  (match find_enabled_trans trs st ev s with
   | Some tr ->
     let st' = tr.tr_dst in
     let s_act = exec_aorai_actions s tr.tr_actions in
     let s_hist = shift_history a.aa_history_locs st s_act in
     let s_out = store_upd s_hist a.aa_cur_state_loc st' in
     { sr_state = st'; sr_store = s_out; sr_assigns = (aorai_sync_assigns a);
     sr_from = (aorai_sync_from a) }
   | None ->
     let st' = a.aa_reject in
     let s_hist = shift_history a.aa_history_locs st s in
     let s_out = store_upd s_hist a.aa_cur_state_loc st' in
     { sr_state = st'; sr_store = s_out; sr_assigns = (aorai_sync_assigns a);
     sr_from = (aorai_sync_from a) })

(** val aorai_sync_step_upstream :
    aorai_automaton -> bool -> state_id list -> state_id -> aorai_event ->
    store -> sync_result **)

let aorai_sync_step_upstream a spec_off reach st ev s =
  let eff = effective_reach_upstream spec_off reach in
  let trs = filter_reach_trans eff a.aa_trans in
  (match find_enabled_trans trs st ev s with
   | Some tr ->
     let st' = tr.tr_dst in
     let s_act = exec_aorai_actions s tr.tr_actions in
     let s_hist = shift_history a.aa_history_locs st s_act in
     let s_out = store_upd s_hist a.aa_cur_state_loc st' in
     { sr_state = st'; sr_store = s_out; sr_assigns =
     (aorai_sync_assigns_upstream a); sr_from = (aorai_sync_from_upstream a) }
   | None ->
     let st' = a.aa_reject in
     let s_hist = shift_history a.aa_history_locs st s in
     let s_out = store_upd s_hist a.aa_cur_state_loc st' in
     { sr_state = st'; sr_store = s_out; sr_assigns =
     (aorai_sync_assigns_upstream a); sr_from = (aorai_sync_from_upstream a) })

type sp_ctype =
| CTChar
| CTInt
| CTBool
| CTBitfield of Zarith_shim.z
| CTFloat
| CTStruct of Zarith_shim.z * bool * bool
| CTUnion of Zarith_shim.z
| CTArray of Zarith_shim.z * Zarith_shim.z option
| CTFun
| CTVoid

(** val ct_sizeof : sp_ctype -> Zarith_shim.z **)

let ct_sizeof = function
| CTChar -> Zarith_shim.z_one
| CTInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CTBool -> Zarith_shim.z_one
| CTBitfield _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CTFloat ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CTStruct (sz, _, _) -> sz
| CTUnion sz -> sz
| CTArray (elem_sz, opt_len) ->
  (match opt_len with
   | Some n -> Zarith_shim.z_mul elem_sz n
   | None -> Zarith_shim.z_zero)
| _ -> Zarith_shim.z_zero

(** val ct_has_unique_repr : sp_ctype -> bool **)

let ct_has_unique_repr = function
| CTChar -> true
| CTInt -> true
| CTStruct (sz, has_pad, has_fam) ->
  (&&) ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz) (negb has_pad))
    (negb has_fam)
| CTArray (elem_sz, opt_len) ->
  (match opt_len with
   | Some n ->
     (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz)
       (Zarith_shim.z_ltb Zarith_shim.z_zero n)
   | None -> false)
| _ -> false

(** val ct_all_ones_valid : sp_ctype -> bool **)

let ct_all_ones_valid = function
| CTChar -> true
| CTInt -> true
| CTStruct (sz, has_pad, has_fam) ->
  (&&) ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz) (negb has_pad))
    (negb has_fam)
| CTArray (elem_sz, opt_len) ->
  (match opt_len with
   | Some n ->
     (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz)
       (Zarith_shim.z_ltb Zarith_shim.z_zero n)
   | None -> false)
| _ -> false

(** val ct_is_union : sp_ctype -> bool **)

let ct_is_union = function
| CTUnion _ -> true
| _ -> false

(** val ct_is_char_composed : sp_ctype -> bool **)

let ct_is_char_composed = function
| CTChar -> true
| CTArray (elem_sz, opt_len) ->
  (match opt_len with
   | Some n ->
     (&&) (Zarith_shim.z_eqb elem_sz Zarith_shim.z_one)
       (Zarith_shim.z_ltb Zarith_shim.z_zero n)
   | None -> false)
| _ -> false

(** val ct_is_complete_non_void : sp_ctype -> bool **)

let ct_is_complete_non_void = function
| CTArray (_, opt_len) -> (match opt_len with
                           | Some _ -> true
                           | None -> false)
| CTVoid -> false
| _ -> true

(** val ct_supported_inst : sp_ctype -> bool **)

let ct_supported_inst = function
| CTBitfield w ->
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero w)
    (Zarith_shim.z_leb w (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| CTStruct (sz, _, has_fam) ->
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz) (negb has_fam)
| CTUnion sz -> Zarith_shim.z_ltb Zarith_shim.z_zero sz
| CTArray (elem_sz, opt_len) ->
  (match opt_len with
   | Some n ->
     (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz)
       (Zarith_shim.z_ltb Zarith_shim.z_zero n)
   | None -> false)
| CTFun -> false
| CTVoid -> false
| _ -> true

(** val bmem_slice_eqb :
    bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> int -> bool **)

let rec bmem_slice_eqb m1 m2 a1 a2 n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    (&&) (Zarith_shim.z_eqb (m1 a1) (m2 a2))
      (bmem_slice_eqb m1 m2 (Zarith_shim.z_add a1 Zarith_shim.z_one)
        (Zarith_shim.z_add a2 Zarith_shim.z_one) k))
    n

(** val bmem_elems_eqb :
    bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
    bool **)

let rec bmem_elems_eqb m_dst m_src dst src elem_sz count =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    (&&) (bmem_slice_eqb m_dst m_src dst src (Z.to_nat elem_sz))
      (bmem_elems_eqb m_dst m_src (Zarith_shim.z_add dst elem_sz)
        (Zarith_shim.z_add src elem_sz) elem_sz k))
    count

(** val inst_memmove_post :
    bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let inst_memmove_post m_pre m_post dst src elem_sz count =
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz)
       (Zarith_shim.z_leb Zarith_shim.z_zero count)
  then bmem_elems_eqb m_post m_pre dst src elem_sz (Z.to_nat count)
  else false

(** val inst_memmove_post_upstream :
    bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let inst_memmove_post_upstream m_post dst src elem_sz count =
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz)
       (Zarith_shim.z_leb Zarith_shim.z_zero count)
  then bmem_elems_eqb m_post m_post dst src elem_sz (Z.to_nat count)
  else false

(** val inst_memset_aligned : sp_ctype -> Zarith_shim.z -> bool **)

let inst_memset_aligned t len =
  let sz = ct_sizeof t in
  (&&)
    ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz)
      (Zarith_shim.z_leb Zarith_shim.z_zero len))
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod len sz) Zarith_shim.z_zero)

(** val inst_memset_aligned_upstream : sp_ctype -> Zarith_shim.z -> bool **)

let inst_memset_aligned_upstream t len =
  if ct_is_char_composed t
  then Zarith_shim.z_leb Zarith_shim.z_zero len
  else let sz = ct_sizeof t in
       (&&)
         ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz)
           (Zarith_shim.z_leb Zarith_shim.z_zero len))
         (Zarith_shim.z_eqb (Zarith_shim.z_fmod len sz) Zarith_shim.z_zero)

(** val inst_memset_assigns_bytes :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z **)

let inst_memset_assigns_bytes t len =
  let sz = ct_sizeof t in
  if Zarith_shim.z_ltb Zarith_shim.z_zero sz
  then Zarith_shim.z_mul (Zarith_shim.z_fdiv len sz) sz
  else Zarith_shim.z_zero

(** val inst_memset_byte_val :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z option **)

let inst_memset_byte_val t byte_val =
  let b =
    Zarith_shim.z_fmod byte_val (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  in
  if Zarith_shim.z_eqb b Zarith_shim.z_zero
  then if (&&) (ct_supported_inst t) (negb (ct_is_union t))
       then Some Zarith_shim.z_zero
       else None
  else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
       then (match t with
             | CTChar ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
             | CTInt ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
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
                 Zarith_shim.z_one)))))))))))))))))))))))))))))))
             | CTBool -> None
             | CTBitfield w ->
               if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero w)
                    (Zarith_shim.z_leb w (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one))))))
               then Some
                      (Zarith_shim.z_sub
                        (Zarith_shim.z_pow (Zarith_shim.z_2p
                          Zarith_shim.z_one) w)
                        Zarith_shim.z_one)
               else None
             | _ ->
               if ct_all_ones_valid t
               then Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                      Zarith_shim.z_one)))))))
               else None)
       else if ct_is_char_composed t then Some b else None

(** val inst_memset_byte_val_upstream :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z option **)

let inst_memset_byte_val_upstream t byte_val =
  let b =
    Zarith_shim.z_fmod byte_val (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  in
  if Zarith_shim.z_eqb b Zarith_shim.z_zero
  then if (&&) (ct_is_complete_non_void t) (negb (ct_is_union t))
       then Some Zarith_shim.z_zero
       else None
  else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
       then (match t with
             | CTChar ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
             | CTInt ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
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
                 Zarith_shim.z_one)))))))))))))))))))))))))))))))
             | CTBool ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
             | CTBitfield _ ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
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
                 Zarith_shim.z_one)))))))))))))))))))))))))))))))
             | CTStruct (_, _, _) ->
               Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
             | CTArray (_, opt_len) ->
               (match opt_len with
                | Some _ ->
                  Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                    Zarith_shim.z_one)))))))
                | None -> None)
             | _ -> None)
       else if ct_is_char_composed t then Some b else None

(** val inst_memcmp_iff_admissible : sp_ctype -> bool **)

let inst_memcmp_iff_admissible =
  ct_has_unique_repr

(** val inst_memcmp_iff_upstream : sp_ctype -> bool **)

let inst_memcmp_iff_upstream =
  ct_is_complete_non_void

(** val inst_calloc_count :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let inst_calloc_count t num size =
  let sz = ct_sizeof t in
  if (&&)
       ((&&)
         ((&&) ((&&) (ct_supported_inst t) (negb (ct_is_union t)))
           (Zarith_shim.z_leb Zarith_shim.z_zero num))
         (Zarith_shim.z_ltb Zarith_shim.z_zero size))
       (Zarith_shim.z_eqb (Zarith_shim.z_fmod size sz) Zarith_shim.z_zero)
  then Some (Zarith_shim.z_fdiv (Zarith_shim.z_mul num size) sz)
  else None

(** val inst_calloc_count_upstream :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let inst_calloc_count_upstream t num size =
  let sz = ct_sizeof t in
  if (&&)
       ((&&)
         ((&&)
           ((&&) (ct_is_complete_non_void t)
             (Zarith_shim.z_ltb Zarith_shim.z_zero sz))
           (Zarith_shim.z_leb Zarith_shim.z_zero num))
         (Zarith_shim.z_leb Zarith_shim.z_zero size))
       (Zarith_shim.z_eqb (Zarith_shim.z_fmod size sz) Zarith_shim.z_zero)
  then Some num
  else None

(** val inst_never_allocable : Zarith_shim.z -> Zarith_shim.z -> bool **)

let inst_never_allocable max_sz i =
  (||) (Zarith_shim.z_ltb i Zarith_shim.z_zero) (Zarith_shim.z_ltb max_sz i)

(** val inst_never_allocable_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let inst_never_allocable_upstream max_sz i =
  (&&) (Zarith_shim.z_ltb i Zarith_shim.z_zero) (Zarith_shim.z_ltb max_sz i)

type sp_arg_kind =
| ArgValueOf of sp_ctype
| ArgOfNull of sp_ctype

type sp_stdlib_op =
| OpMemcpy
| OpMemmove
| OpMemset
| OpMemcmp
| OpMalloc
| OpCalloc
| OpFree

type sp_callee = { sc_op : sp_stdlib_op; sc_has_body : bool;
                   sc_key_arg : sp_arg_kind }

(** val inst_can_specialize : sp_callee -> bool **)

let inst_can_specialize c =
  if c.sc_has_body
  then false
  else (match c.sc_key_arg with
        | ArgValueOf t -> ct_supported_inst t
        | ArgOfNull _ -> false)

(** val inst_can_specialize_upstream : sp_callee -> bool **)

let inst_can_specialize_upstream c =
  let t = match c.sc_key_arg with
          | ArgValueOf ty -> ty
          | ArgOfNull ty -> ty in
  (match c.sc_op with
   | OpFree -> true
   | _ -> ct_is_complete_non_void t)

type loop_stmt =
| SSkip
| SAssign of loc * expr
| SSeq of loop_stmt * loop_stmt
| SIf of expr * loop_stmt * loop_stmt
| SContinue
| SBreak
| SFor of loop_stmt * expr * loop_stmt * loop_stmt
| SDoWhile of loop_stmt * expr

(** val stmt_is_simple : loop_stmt -> bool **)

let rec stmt_is_simple = function
| SSkip -> true
| SAssign (_, _) -> true
| SSeq (s1, s2) -> (&&) (stmt_is_simple s1) (stmt_is_simple s2)
| SIf (_, s1, s2) -> (&&) (stmt_is_simple s1) (stmt_is_simple s2)
| _ -> false

(** val rewrite_continue : loop_stmt -> loop_stmt -> loop_stmt **)

let rec rewrite_continue inc = function
| SSeq (s1, s2) -> SSeq ((rewrite_continue inc s1), (rewrite_continue inc s2))
| SIf (c, s1, s2) ->
  SIf (c, (rewrite_continue inc s1), (rewrite_continue inc s2))
| SContinue -> SSeq (inc, SContinue)
| SFor (init, c, inc', body) ->
  SFor ((rewrite_continue inc init), c, inc', body)
| x -> x

(** val acsl_unroll_for : loop_stmt -> loop_stmt **)

let acsl_unroll_for st = match st with
| SFor (init, c, inc, body) ->
  if stmt_is_simple inc
  then SSeq (init, (SIf (c, (SDoWhile ((SSeq ((rewrite_continue inc body),
         inc)), c)), SSkip)))
  else st
| _ -> st

(** val acsl_unroll_for_upstream : loop_stmt -> loop_stmt **)

let acsl_unroll_for_upstream st = match st with
| SFor (init, c, inc, body) ->
  SSeq (init, (SIf (c, (SDoWhile ((SSeq (body, inc)), c)), SSkip)))
| _ -> st

type var_name = Zarith_shim.z

type var_id = Zarith_shim.z

type acsl_label =
| LblInit
| LblPre0
| LblHere0
| LblOld
| LblPost
| LblCStmt of stmt_id

type acsl_linkage =
| LinkStatic
| LinkExtern

type acsl_global = { ag_tu : tu_id; ag_name : var_name;
                     ag_link : acsl_linkage; ag_vid : var_id }

type acsl_local = { al_name : var_name; al_vid : var_id }

type acsl_fun_env = { af_tu : tu_id; af_formals : acsl_local list;
                      af_locals : acsl_local list; af_c_labels : stmt_id list }

(** val lookup_local : acsl_local list -> var_name -> var_id option **)

let rec lookup_local xs name =
  match xs with
  | [] -> None
  | l :: tl ->
    if Zarith_shim.z_eqb l.al_name name
    then Some l.al_vid
    else lookup_local tl name

(** val lookup_static_tu :
    acsl_global list -> tu_id -> var_name -> var_id option **)

let rec lookup_static_tu gs tu name =
  match gs with
  | [] -> None
  | g :: tl ->
    (match g.ag_link with
     | LinkStatic ->
       if (&&) (Zarith_shim.z_eqb g.ag_tu tu)
            (Zarith_shim.z_eqb g.ag_name name)
       then Some g.ag_vid
       else lookup_static_tu tl tu name
     | LinkExtern -> lookup_static_tu tl tu name)

(** val lookup_extern : acsl_global list -> var_name -> var_id option **)

let rec lookup_extern gs name =
  match gs with
  | [] -> None
  | g :: tl ->
    (match g.ag_link with
     | LinkStatic -> lookup_extern tl name
     | LinkExtern ->
       if Zarith_shim.z_eqb g.ag_name name
       then Some g.ag_vid
       else lookup_extern tl name)

(** val lookup_global_tu :
    acsl_global list -> tu_id -> var_name -> var_id option **)

let lookup_global_tu gs tu name =
  match lookup_static_tu gs tu name with
  | Some vid -> Some vid
  | None -> lookup_extern gs name

(** val lookup_global_any_upstream :
    acsl_global list -> var_name -> var_id option **)

let rec lookup_global_any_upstream gs name =
  match gs with
  | [] -> None
  | g :: tl ->
    if Zarith_shim.z_eqb g.ag_name name
    then Some g.ag_vid
    else lookup_global_any_upstream tl name

(** val acsl_resolve_var :
    bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name ->
    var_id option **)

let acsl_resolve_var in_funspec gs fn lbl name =
  match lbl with
  | LblInit -> lookup_global_tu gs fn.af_tu name
  | LblPre0 ->
    (match lookup_local fn.af_formals name with
     | Some vid -> Some vid
     | None -> lookup_global_tu gs fn.af_tu name)
  | LblCStmt _ ->
    if in_funspec
    then None
    else (match lookup_local fn.af_locals name with
          | Some vid -> Some vid
          | None ->
            (match lookup_local fn.af_formals name with
             | Some vid -> Some vid
             | None -> lookup_global_tu gs fn.af_tu name))
  | _ ->
    if in_funspec
    then (match lookup_local fn.af_formals name with
          | Some vid -> Some vid
          | None -> lookup_global_tu gs fn.af_tu name)
    else (match lookup_local fn.af_locals name with
          | Some vid -> Some vid
          | None ->
            (match lookup_local fn.af_formals name with
             | Some vid -> Some vid
             | None -> lookup_global_tu gs fn.af_tu name))

(** val acsl_resolve_var_upstream :
    bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name ->
    var_id option **)

let acsl_resolve_var_upstream in_funspec gs fn lbl name =
  if in_funspec
  then (match lookup_local fn.af_formals name with
        | Some vid -> Some vid
        | None -> lookup_global_tu gs fn.af_tu name)
  else (match lbl with
        | LblInit -> lookup_global_any_upstream gs name
        | _ ->
          (match lookup_local fn.af_locals name with
           | Some vid -> Some vid
           | None ->
             (match lookup_local fn.af_formals name with
              | Some vid -> Some vid
              | None -> lookup_global_tu gs fn.af_tu name)))

type acsl_error =
| ErrDuplicateTerminates
| ErrDuplicateDecreases
| ErrBodyLabelInFunspec of stmt_id
| ErrIncludeCycle of Zarith_shim.z
| ErrInvalidCallIndex of Zarith_shim.z
| ErrEmptyMarkupTarget

type 'a acsl_result =
| AcslOk of 'a
| AcslErr of acsl_error

type 'a acsl_upstream_outcome =
| UpOk of 'a
| UpCrash
| UpDiverge

type acsl_funspec = { fs_terminates : Zarith_shim.z option;
                      fs_decreases : Zarith_shim.z option;
                      fs_labels_used : acsl_label list; fs_assigns : 
                      zone }

(** val acsl_first_bad_funspec_label : acsl_label list -> stmt_id option **)

let rec acsl_first_bad_funspec_label = function
| [] -> None
| a :: tl ->
  (match a with
   | LblCStmt sid -> Some sid
   | _ -> acsl_first_bad_funspec_label tl)

(** val opt_merge_clause :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_merge_clause o1 o2 =
  match o1 with
  | Some v -> (match o2 with
               | Some _ -> None
               | None -> Some v)
  | None -> o2

(** val acsl_merge_funspec :
    acsl_funspec -> acsl_funspec -> acsl_funspec acsl_result **)

let acsl_merge_funspec existing imported =
  match acsl_first_bad_funspec_label imported.fs_labels_used with
  | Some sid -> AcslErr (ErrBodyLabelInFunspec sid)
  | None ->
    (match existing.fs_terminates with
     | Some _ ->
       (match imported.fs_terminates with
        | Some _ -> AcslErr ErrDuplicateTerminates
        | None ->
          (match existing.fs_decreases with
           | Some _ ->
             (match imported.fs_decreases with
              | Some _ -> AcslErr ErrDuplicateDecreases
              | None ->
                AcslOk { fs_terminates =
                  (opt_merge_clause existing.fs_terminates
                    imported.fs_terminates);
                  fs_decreases =
                  (opt_merge_clause existing.fs_decreases
                    imported.fs_decreases);
                  fs_labels_used =
                  (app existing.fs_labels_used imported.fs_labels_used);
                  fs_assigns =
                  (z_union existing.fs_assigns imported.fs_assigns) })
           | None ->
             AcslOk { fs_terminates =
               (opt_merge_clause existing.fs_terminates
                 imported.fs_terminates);
               fs_decreases =
               (opt_merge_clause existing.fs_decreases imported.fs_decreases);
               fs_labels_used =
               (app existing.fs_labels_used imported.fs_labels_used);
               fs_assigns =
               (z_union existing.fs_assigns imported.fs_assigns) }))
     | None ->
       (match existing.fs_decreases with
        | Some _ ->
          (match imported.fs_decreases with
           | Some _ -> AcslErr ErrDuplicateDecreases
           | None ->
             AcslOk { fs_terminates =
               (opt_merge_clause existing.fs_terminates
                 imported.fs_terminates);
               fs_decreases =
               (opt_merge_clause existing.fs_decreases imported.fs_decreases);
               fs_labels_used =
               (app existing.fs_labels_used imported.fs_labels_used);
               fs_assigns =
               (z_union existing.fs_assigns imported.fs_assigns) })
        | None ->
          AcslOk { fs_terminates =
            (opt_merge_clause existing.fs_terminates imported.fs_terminates);
            fs_decreases =
            (opt_merge_clause existing.fs_decreases imported.fs_decreases);
            fs_labels_used =
            (app existing.fs_labels_used imported.fs_labels_used);
            fs_assigns = (z_union existing.fs_assigns imported.fs_assigns) }))

(** val acsl_merge_funspec_upstream :
    acsl_funspec -> acsl_funspec -> acsl_funspec acsl_upstream_outcome **)

let acsl_merge_funspec_upstream existing imported =
  match existing.fs_terminates with
  | Some _ ->
    (match imported.fs_terminates with
     | Some _ -> UpCrash
     | None ->
       (match existing.fs_decreases with
        | Some _ ->
          (match imported.fs_decreases with
           | Some _ -> UpCrash
           | None ->
             UpOk { fs_terminates =
               (opt_merge_clause existing.fs_terminates
                 imported.fs_terminates);
               fs_decreases =
               (opt_merge_clause existing.fs_decreases imported.fs_decreases);
               fs_labels_used =
               (app existing.fs_labels_used imported.fs_labels_used);
               fs_assigns =
               (z_union existing.fs_assigns imported.fs_assigns) })
        | None ->
          UpOk { fs_terminates =
            (opt_merge_clause existing.fs_terminates imported.fs_terminates);
            fs_decreases =
            (opt_merge_clause existing.fs_decreases imported.fs_decreases);
            fs_labels_used =
            (app existing.fs_labels_used imported.fs_labels_used);
            fs_assigns = (z_union existing.fs_assigns imported.fs_assigns) }))
  | None ->
    (match existing.fs_decreases with
     | Some _ ->
       (match imported.fs_decreases with
        | Some _ -> UpCrash
        | None ->
          UpOk { fs_terminates =
            (opt_merge_clause existing.fs_terminates imported.fs_terminates);
            fs_decreases =
            (opt_merge_clause existing.fs_decreases imported.fs_decreases);
            fs_labels_used =
            (app existing.fs_labels_used imported.fs_labels_used);
            fs_assigns = (z_union existing.fs_assigns imported.fs_assigns) })
     | None ->
       UpOk { fs_terminates =
         (opt_merge_clause existing.fs_terminates imported.fs_terminates);
         fs_decreases =
         (opt_merge_clause existing.fs_decreases imported.fs_decreases);
         fs_labels_used =
         (app existing.fs_labels_used imported.fs_labels_used); fs_assigns =
         (z_union existing.fs_assigns imported.fs_assigns) })

(** val lookup_inc :
    (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
    Zarith_shim.z list **)

let rec lookup_inc g f =
  match g with
  | [] -> []
  | p :: tl ->
    let (k, cs) = p in if Zarith_shim.z_eqb k f then cs else lookup_inc tl f

(** val acsl_resolve_list :
    (Zarith_shim.z -> Zarith_shim.z list acsl_result) -> Zarith_shim.z list ->
    Zarith_shim.z list acsl_result **)

let rec acsl_resolve_list step = function
| [] -> AcslOk []
| c :: tl ->
  (match step c with
   | AcslOk r1 ->
     (match acsl_resolve_list step tl with
      | AcslOk r2 -> AcslOk (app r1 r2)
      | AcslErr e -> AcslErr e)
   | AcslErr e -> AcslErr e)

(** val acsl_resolve_includes_aux :
    int -> (Zarith_shim.z * Zarith_shim.z list) list -> zone -> Zarith_shim.z
    -> Zarith_shim.z list acsl_result **)

let rec acsl_resolve_includes_aux fuel g visited f =
  if z_mem f visited
  then AcslErr (ErrIncludeCycle f)
  else (match lookup_inc g f with
        | [] -> AcslOk (f :: [])
        | z0 :: l ->
          ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
             (fun _ -> AcslErr (ErrIncludeCycle f))
             (fun fuel' ->
             let vis' = z_add f visited in
             (match acsl_resolve_list (acsl_resolve_includes_aux fuel' g vis')
                      (z0 :: l) with
              | AcslOk rs -> AcslOk (f :: rs)
              | AcslErr e -> AcslErr e))
             fuel))

(** val acsl_resolve_includes :
    (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
    Zarith_shim.z list acsl_result **)

let acsl_resolve_includes g f =
  acsl_resolve_includes_aux (length g) g [] f

(** val acsl_resolve_includes_upstream :
    int -> (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
    Zarith_shim.z list acsl_upstream_outcome **)

let rec acsl_resolve_includes_upstream fuel g f =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> UpDiverge)
    (fun fuel' ->
    let go =
      let rec go = function
      | [] -> UpOk []
      | c :: tl ->
        (match acsl_resolve_includes_upstream fuel' g c with
         | UpOk r1 ->
           (match go tl with
            | UpOk r2 -> UpOk (app r1 r2)
            | UpCrash -> UpCrash
            | UpDiverge -> UpDiverge)
         | x -> x)
      in go
    in
    (match go (lookup_inc g f) with
     | UpOk rs -> UpOk (f :: rs)
     | x -> x))
    fuel

type acsl_markup =
| MkCall of Zarith_shim.z
| MkIndirectCall
| MkStmtLabel of stmt_id

type acsl_call_table = { ct_direct_calls : (Zarith_shim.z * stmt_id) list;
                         ct_indirect_calls : stmt_id list;
                         ct_labeled_stmts : stmt_id list }

(** val lookup_direct_calls :
    (Zarith_shim.z * stmt_id) list -> Zarith_shim.z -> stmt_id list **)

let rec lookup_direct_calls cs idx =
  match cs with
  | [] -> []
  | p :: tl ->
    let (k, sid) = p in
    if Zarith_shim.z_eqb k idx
    then sid :: (lookup_direct_calls tl idx)
    else lookup_direct_calls tl idx

(** val acsl_resolve_markup :
    acsl_call_table -> acsl_markup -> stmt_id list acsl_result **)

let acsl_resolve_markup tbl = function
| MkCall idx ->
  if Zarith_shim.z_leb idx Zarith_shim.z_zero
  then AcslErr (ErrInvalidCallIndex idx)
  else (match lookup_direct_calls tbl.ct_direct_calls idx with
        | [] -> AcslErr ErrEmptyMarkupTarget
        | s :: tl -> AcslOk (s :: tl))
| MkIndirectCall ->
  (match tbl.ct_indirect_calls with
   | [] -> AcslErr ErrEmptyMarkupTarget
   | s :: tl -> AcslOk (s :: tl))
| MkStmtLabel sid ->
  if z_mem sid tbl.ct_labeled_stmts
  then AcslOk (sid :: [])
  else AcslErr ErrEmptyMarkupTarget

(** val acsl_resolve_markup_upstream :
    acsl_call_table -> acsl_markup -> stmt_id list acsl_result **)

let acsl_resolve_markup_upstream tbl = function
| MkCall idx ->
  if Zarith_shim.z_eqb idx Zarith_shim.z_zero
  then AcslOk []
  else (match lookup_direct_calls tbl.ct_direct_calls idx with
        | [] -> AcslErr ErrEmptyMarkupTarget
        | s :: tl -> AcslOk (s :: tl))
| MkIndirectCall -> AcslOk tbl.ct_indirect_calls
| MkStmtLabel sid ->
  if z_mem sid tbl.ct_labeled_stmts
  then AcslOk (sid :: [])
  else AcslErr ErrEmptyMarkupTarget

type op_state = { os_over_in : zone; os_under_out : zone; os_over_out : 
                  zone; os_nonterm_in : zone }

(** val op_state_join : op_state -> op_state -> op_state **)

let op_state_join s1 s2 =
  { os_over_in = (z_union s1.os_over_in s2.os_over_in); os_under_out =
    (z_inter s1.os_under_out s2.os_under_out); os_over_out =
    (z_union s1.os_over_out s2.os_over_out); os_nonterm_in =
    (z_union s1.os_nonterm_in s2.os_nonterm_in) }

(** val inout_nonterm_subcall : op_state -> zone -> op_state **)

let inout_nonterm_subcall st sub_in =
  { os_over_in = st.os_over_in; os_under_out = st.os_under_out; os_over_out =
    st.os_over_out; os_nonterm_in =
    (z_union st.os_nonterm_in (z_diff sub_in st.os_under_out)) }

(** val inout_nonterm_subcall_upstream : op_state -> zone -> op_state **)

let inout_nonterm_subcall_upstream st sub_in =
  { os_over_in = st.os_over_in; os_under_out = st.os_under_out; os_over_out =
    st.os_over_out; os_nonterm_in =
    (z_union st.os_nonterm_in (z_diff sub_in st.os_over_out)) }

(** val inout_add_read : zone -> op_state -> op_state **)

let inout_add_read deps st =
  { os_over_in = (z_union st.os_over_in (z_diff deps st.os_under_out));
    os_under_out = st.os_under_out; os_over_out = st.os_over_out;
    os_nonterm_in = st.os_nonterm_in }

(** val inout_add_out :
    zone -> zone -> bool -> zone -> zone -> op_state -> op_state **)

let inout_add_out vol_z pad_z is_exact lv_zone lv_deps st =
  let new_in = z_diff lv_deps st.os_under_out in
  let sure_lv = if is_exact then z_diff (z_diff lv_zone vol_z) pad_z else []
  in
  { os_over_in = (z_union st.os_over_in new_in); os_under_out =
  (z_union st.os_under_out sure_lv); os_over_out =
  (z_union st.os_over_out lv_zone); os_nonterm_in = st.os_nonterm_in }

(** val inout_add_out_upstream :
    bool -> zone -> zone -> op_state -> op_state **)

let inout_add_out_upstream is_exact lv_zone lv_deps st =
  let new_in = z_diff lv_deps st.os_under_out in
  let sure_lv = if is_exact then lv_zone else [] in
  { os_over_in = (z_union st.os_over_in new_in); os_under_out =
  (z_union st.os_under_out sure_lv); os_over_out =
  (z_union st.os_over_out lv_zone); os_nonterm_in = st.os_nonterm_in }

type init_field = { if_target : zone; if_deps : zone; if_exact : bool }

(** val fold_init_fields :
    zone -> zone -> init_field list -> op_state -> op_state **)

let rec fold_init_fields vol_z pad_z inits acc =
  match inits with
  | [] -> acc
  | fi :: tl ->
    fold_init_fields vol_z pad_z tl
      (inout_add_out vol_z pad_z fi.if_exact fi.if_target fi.if_deps acc)

(** val inout_compound_init :
    zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state **)

let inout_compound_init vol_z pad_z fold_implicit full_zone inits acc =
  let data = fold_init_fields vol_z pad_z inits acc in
  if fold_implicit
  then data
  else inout_add_out vol_z pad_z true full_zone [] data

(** val inout_compound_init_upstream :
    zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state **)

let inout_compound_init_upstream vol_z pad_z fold_implicit full_zone inits acc =
  let data = fold_init_fields vol_z pad_z inits acc in
  if fold_implicit then data else inout_add_out_upstream true full_zone [] acc

type deref_stmt =
| DSReadMem of loc * Zarith_shim.z * int
| DSAddrOfMem of loc * Zarith_shim.z * int
| DSSizeOfMem of loc * Zarith_shim.z * int
| DSCall of fun_id
| DSSeq of deref_stmt * deref_stmt

(** val lookup_fun_zone : (fun_id * zone) list -> fun_id -> zone **)

let rec lookup_fun_zone env f =
  match env with
  | [] -> []
  | p :: tl ->
    let (g, z0) = p in
    if Zarith_shim.z_eqb f g then z0 else lookup_fun_zone tl f

(** val inout_derefs : (fun_id * zone) list -> deref_stmt -> zone **)

let rec inout_derefs env = function
| DSReadMem (base, off, sz) -> z_range (Zarith_shim.z_add base off) sz
| DSCall f -> lookup_fun_zone env f
| DSSeq (s1, s2) -> z_union (inout_derefs env s1) (inout_derefs env s2)
| _ -> []

(** val inout_derefs_upstream : deref_stmt -> zone **)

let rec inout_derefs_upstream = function
| DSReadMem (base, _, sz) -> z_range base sz
| DSAddrOfMem (base, _, sz) -> z_range base sz
| DSSizeOfMem (base, _, sz) -> z_range base sz
| DSCall _ -> []
| DSSeq (s1, s2) ->
  z_union (inout_derefs_upstream s1) (inout_derefs_upstream s2)

type asm_instr = { asm_outs : zone; asm_ins : zone; asm_exact_outs : bool }

(** val inout_asm : zone -> zone -> asm_instr -> op_state -> op_state **)

let inout_asm vol_z pad_z a st =
  inout_add_out vol_z pad_z a.asm_exact_outs a.asm_outs []
    (inout_add_read a.asm_ins st)

(** val inout_asm_upstream : op_state -> asm_instr -> op_state **)

let inout_asm_upstream st _ =
  st

(** val inout_asm_raw_inputs : asm_instr -> zone **)

let inout_asm_raw_inputs a =
  a.asm_ins

(** val inout_asm_raw_inputs_upstream : asm_instr -> zone **)

let inout_asm_raw_inputs_upstream a =
  z_union a.asm_outs a.asm_ins

type inout_stmt =
| ISkip
| IRead of zone
| IAssign of zone * zone * bool
| IAsm of asm_instr
| ICallNonterm of zone
| ISeq of inout_stmt * inout_stmt
| IIf of zone * inout_stmt * inout_stmt

(** val inout_eval : zone -> zone -> inout_stmt -> op_state -> op_state **)

let rec inout_eval vol_z pad_z s st =
  match s with
  | ISkip -> st
  | IRead deps -> inout_add_read deps st
  | IAssign (lv_zone, lv_deps, is_exact) ->
    inout_add_out vol_z pad_z is_exact lv_zone lv_deps st
  | IAsm a -> inout_asm vol_z pad_z a st
  | ICallNonterm sub_in -> inout_nonterm_subcall st sub_in
  | ISeq (s1, s2) -> inout_eval vol_z pad_z s2 (inout_eval vol_z pad_z s1 st)
  | IIf (cond_deps, s1, s2) ->
    let st_c = inout_add_read cond_deps st in
    op_state_join (inout_eval vol_z pad_z s1 st_c)
      (inout_eval vol_z pad_z s2 st_c)

(** val cg_subgraph : dgraph -> zone -> dgraph **)

let cg_subgraph g roots =
  let v_reach = dg_reach g roots in
  let e_reach =
    filter (fun e -> (&&) (z_mem (fst e) v_reach) (z_mem (snd e) v_reach))
      g.dg_edges
  in
  { dg_nodes = v_reach; dg_edges = e_reach }

(** val edge_endpoints : (Zarith_shim.z * Zarith_shim.z) list -> zone **)

let rec edge_endpoints = function
| [] -> []
| p :: tl -> let (u, v) = p in z_add u (z_add v (edge_endpoints tl))

(** val cg_subgraph_upstream : dgraph -> zone -> dgraph option **)

let cg_subgraph_upstream g roots =
  if z_subset roots g.dg_nodes
  then let v_reach = dg_reach g roots in
       let e_reach =
         filter (fun e ->
           (&&) (z_mem (fst e) v_reach) (z_mem (snd e) v_reach)) g.dg_edges
       in
       Some { dg_nodes = (edge_endpoints e_reach); dg_edges = e_reach }
  else None

(** val cg_service_roots : dgraph -> zone -> zone **)

let cg_service_roots g roots =
  let valid = z_inter roots g.dg_nodes in z_union valid (dg_step g valid)

(** val cg_service_roots_upstream : dgraph -> zone -> zone option **)

let cg_service_roots_upstream g roots =
  if z_subset roots g.dg_nodes
  then Some (z_union roots (dg_step g roots))
  else None

(** val cg_in_degree : dgraph -> Zarith_shim.z -> int **)

let cg_in_degree g v =
  length (dg_preds g v)

(** val cg_out_degree : dgraph -> Zarith_shim.z -> int **)

let cg_out_degree g u =
  length (dg_succs g u)

(** val cg_is_uncalled_leaf :
    dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let cg_is_uncalled_leaf g entry u =
  (&&)
    ((&&) (negb (Zarith_shim.z_eqb u entry)) (Nat.eqb (cg_in_degree g u) 0))
    (Nat.eqb (cg_out_degree g u) 0)

(** val cg_is_uncalled_leaf_upstream :
    (Zarith_shim.z -> bool) -> dgraph -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let cg_is_uncalled_leaf_upstream is_def g entry u =
  (&&)
    ((&&) (negb (Zarith_shim.z_eqb u entry)) (Nat.eqb (cg_in_degree g u) 0))
    (negb (is_def u))

(** val cg_prune_uncalled : dgraph -> fun_id -> dgraph **)

let cg_prune_uncalled g entry =
  cg_subgraph g (entry :: [])

(** val cg_prune_uncalled_upstream : dgraph -> fun_id -> dgraph **)

let cg_prune_uncalled_upstream g entry =
  let kept =
    filter (fun u ->
      (||) (Zarith_shim.z_eqb u entry) (negb (Nat.eqb (cg_in_degree g u) 0)))
      g.dg_nodes
  in
  let es =
    filter (fun e -> (&&) (z_mem (fst e) kept) (z_mem (snd e) kept))
      g.dg_edges
  in
  { dg_nodes = kept; dg_edges = es }

(** val edge_mem :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec edge_mem e = function
| [] -> false
| p :: tl ->
  let (a, b) = p in
  (||) ((&&) (Zarith_shim.z_eqb (fst e) a) (Zarith_shim.z_eqb (snd e) b))
    (edge_mem e tl)

(** val dedup_edges :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list **)

let rec dedup_edges = function
| [] -> []
| e :: tl ->
  let rest = dedup_edges tl in if edge_mem e rest then rest else e :: rest

(** val cg_nb_calls : dgraph -> int **)

let cg_nb_calls g =
  length (dedup_edges g.dg_edges)

(** val cg_nb_calls_upstream : dgraph -> int **)

let cg_nb_calls_upstream g =
  Nat.div (length (dedup_edges g.dg_edges)) (Stdlib.succ (Stdlib.succ 0))

type c_int_width =
| W8
| W16
| W32
| W64

(** val int_modulus : c_int_width -> Zarith_shim.z **)

let int_modulus = function
| W8 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))
| W16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))
| W32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))
| W64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val int_half_modulus : c_int_width -> Zarith_shim.z **)

let int_half_modulus = function
| W8 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| W16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))
| W32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))
| W64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val int_min : c_int_width -> bool -> Zarith_shim.z **)

let int_min w = function
| true -> Zarith_shim.z_opp (int_half_modulus w)
| false -> Zarith_shim.z_zero

(** val int_max : c_int_width -> bool -> Zarith_shim.z **)

let int_max w = function
| true -> Zarith_shim.z_sub (int_half_modulus w) Zarith_shim.z_one
| false -> Zarith_shim.z_sub (int_modulus w) Zarith_shim.z_one

(** val loop_not_cond : rel_op -> rel_op **)

let loop_not_cond =
  neg_rel

(** val loop_not_cond_upstream : rel_op -> rel_op **)

let loop_not_cond_upstream = function
| RLt -> RGt
| RLe -> RGe
| RGt -> RLt
| RGe -> RLe
| REq -> RNe
| RNe -> REq

type var_info = { vi_id : loc; vi_addrof : bool; vi_glob : bool;
                  vi_volatile : bool }

type loop_instr =
| LISetAffine of loc * loc * Zarith_shim.z
| LISetUnknown of loc
| LICall of loc option * bool
| LIAsm of zone

type abs_counter =
| ACAffine of loc * Zarith_shim.z
| ACUnknown

(** val loop_store_transfer :
    var_info -> loop_instr -> abs_counter -> abs_counter **)

let loop_store_transfer vi ins st =
  if (||) vi.vi_addrof vi.vi_volatile
  then ACUnknown
  else (match ins with
        | LISetAffine (dst, src, delta) ->
          if Zarith_shim.z_eqb dst vi.vi_id
          then (match st with
                | ACAffine (base, off) ->
                  if Zarith_shim.z_eqb src vi.vi_id
                  then ACAffine (base, (Zarith_shim.z_add off delta))
                  else ACUnknown
                | ACUnknown -> ACUnknown)
          else st
        | LISetUnknown dst ->
          if Zarith_shim.z_eqb dst vi.vi_id then ACUnknown else st
        | LICall (ret, mod_globs) ->
          let ret_kills =
            match ret with
            | Some r -> Zarith_shim.z_eqb r vi.vi_id
            | None -> false
          in
          if (||) ret_kills ((&&) vi.vi_glob mod_globs) then ACUnknown else st
        | LIAsm outs -> if z_mem vi.vi_id outs then ACUnknown else st)

(** val loop_store_transfer_upstream :
    var_info -> loop_instr -> abs_counter -> abs_counter **)

let loop_store_transfer_upstream vi ins st =
  if vi.vi_addrof
  then ACUnknown
  else (match ins with
        | LISetAffine (dst, src, delta) ->
          if Zarith_shim.z_eqb dst vi.vi_id
          then (match st with
                | ACAffine (base, off) ->
                  if Zarith_shim.z_eqb src vi.vi_id
                  then ACAffine (base, (Zarith_shim.z_add off delta))
                  else ACUnknown
                | ACUnknown -> ACUnknown)
          else st
        | LISetUnknown dst ->
          if Zarith_shim.z_eqb dst vi.vi_id then ACUnknown else st
        | _ -> st)

(** val loop_no_wrap_check :
    c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let loop_no_wrap_check w signed cast_ty init inc n =
  let ok_main =
    (&&)
      ((&&)
        ((&&) (Zarith_shim.z_leb (int_min w signed) init)
          (Zarith_shim.z_leb init (int_max w signed)))
        (Zarith_shim.z_leb (int_min w signed)
          (Zarith_shim.z_add init (Zarith_shim.z_mul n inc))))
      (Zarith_shim.z_leb (Zarith_shim.z_add init (Zarith_shim.z_mul n inc))
        (int_max w signed))
  in
  let ok_cast =
    match cast_ty with
    | Some p ->
      let (cw, cs) = p in
      (&&)
        ((&&)
          ((&&) (Zarith_shim.z_leb (int_min cw cs) init)
            (Zarith_shim.z_leb init (int_max cw cs)))
          (Zarith_shim.z_leb (int_min cw cs)
            (Zarith_shim.z_add init (Zarith_shim.z_mul n inc))))
        (Zarith_shim.z_leb (Zarith_shim.z_add init (Zarith_shim.z_mul n inc))
          (int_max cw cs))
    | None -> true
  in
  (&&) ok_main ok_cast

(** val loop_no_wrap_check_upstream :
    c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let loop_no_wrap_check_upstream _ _ _ _ _ _ =
  true

type loop_spec = { ls_width : c_int_width; ls_signed : bool;
                   ls_cast : (c_int_width * bool) option;
                   ls_init : Zarith_shim.z; ls_inc : Zarith_shim.z;
                   ls_offset : Zarith_shim.z; ls_bound : Zarith_shim.z;
                   ls_rel : rel_op; ls_do_while : bool;
                   ls_counter_clean : bool }

(** val raw_guard_iters :
    rel_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let raw_guard_iters rel delta inc =
  if Zarith_shim.z_ltb Zarith_shim.z_zero inc
  then (match rel with
        | RLt ->
          if Zarith_shim.z_leb delta Zarith_shim.z_zero
          then Some Zarith_shim.z_zero
          else Some
                 (Zarith_shim.z_fdiv
                   (Zarith_shim.z_sub (Zarith_shim.z_add delta inc)
                     Zarith_shim.z_one)
                   inc)
        | RLe ->
          if Zarith_shim.z_ltb delta Zarith_shim.z_zero
          then Some Zarith_shim.z_zero
          else Some
                 (Zarith_shim.z_add (Zarith_shim.z_fdiv delta inc)
                   Zarith_shim.z_one)
        | RGt ->
          if Zarith_shim.z_leb Zarith_shim.z_zero delta
          then Some Zarith_shim.z_zero
          else None
        | RGe ->
          if Zarith_shim.z_ltb Zarith_shim.z_zero delta
          then Some Zarith_shim.z_zero
          else None
        | REq ->
          if Zarith_shim.z_eqb delta Zarith_shim.z_zero
          then Some Zarith_shim.z_one
          else Some Zarith_shim.z_zero
        | RNe ->
          if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero delta)
               (Zarith_shim.z_eqb (Zarith_shim.z_fmod delta inc)
                 Zarith_shim.z_zero)
          then Some (Zarith_shim.z_fdiv delta inc)
          else None)
  else if Zarith_shim.z_ltb inc Zarith_shim.z_zero
       then let step = Zarith_shim.z_opp inc in
            let neg_delta = Zarith_shim.z_opp delta in
            (match rel with
             | RLt ->
               if Zarith_shim.z_leb Zarith_shim.z_zero neg_delta
               then Some Zarith_shim.z_zero
               else None
             | RLe ->
               if Zarith_shim.z_ltb Zarith_shim.z_zero neg_delta
               then Some Zarith_shim.z_zero
               else None
             | RGt ->
               if Zarith_shim.z_leb neg_delta Zarith_shim.z_zero
               then Some Zarith_shim.z_zero
               else Some
                      (Zarith_shim.z_fdiv
                        (Zarith_shim.z_sub (Zarith_shim.z_add neg_delta step)
                          Zarith_shim.z_one)
                        step)
             | RGe ->
               if Zarith_shim.z_ltb neg_delta Zarith_shim.z_zero
               then Some Zarith_shim.z_zero
               else Some
                      (Zarith_shim.z_add (Zarith_shim.z_fdiv neg_delta step)
                        Zarith_shim.z_one)
             | REq ->
               if Zarith_shim.z_eqb neg_delta Zarith_shim.z_zero
               then Some Zarith_shim.z_one
               else Some Zarith_shim.z_zero
             | RNe ->
               if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero neg_delta)
                    (Zarith_shim.z_eqb (Zarith_shim.z_fmod neg_delta step)
                      Zarith_shim.z_zero)
               then Some (Zarith_shim.z_fdiv neg_delta step)
               else None)
       else None

(** val loop_bound_compute : loop_spec -> Zarith_shim.z option **)

let loop_bound_compute l =
  if negb l.ls_counter_clean
  then None
  else if Zarith_shim.z_eqb l.ls_inc Zarith_shim.z_zero
       then None
       else let delta =
              Zarith_shim.z_sub (Zarith_shim.z_sub l.ls_bound l.ls_init)
                l.ls_offset
            in
            (match raw_guard_iters l.ls_rel delta l.ls_inc with
             | Some n ->
               if loop_no_wrap_check l.ls_width l.ls_signed l.ls_cast
                    l.ls_init l.ls_inc n
               then Some
                      (if l.ls_do_while
                       then Zarith_shim.z_add n Zarith_shim.z_one
                       else n)
               else None
             | None -> None)

(** val loop_bound_compute_upstream :
    loop_spec -> bool -> Zarith_shim.z option **)

let loop_bound_compute_upstream l from_eva_ne =
  if Zarith_shim.z_eqb l.ls_inc Zarith_shim.z_zero
  then None
  else let smaller = Zarith_shim.z_ltb Zarith_shim.z_zero l.ls_inc in
       let delta_bug =
         if smaller
         then Zarith_shim.z_sub (Zarith_shim.z_sub l.ls_bound l.ls_init)
                l.ls_offset
         else Zarith_shim.z_add (Zarith_shim.z_sub l.ls_bound l.ls_init)
                l.ls_offset
       in
       let rel_bug =
         if from_eva_ne
         then (match l.ls_rel with
               | RNe -> if smaller then RLt else RGt
               | x -> x)
         else l.ls_rel
       in
       raw_guard_iters rel_bug delta_bug l.ls_inc

(** val region_compile_preds :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let region_compile_preds g tset is_back_edge n =
  filter (fun pred -> (&&) (z_mem pred tset) (negb (is_back_edge pred n)))
    (dg_preds g n)

(** val region_compile_preds_upstream :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let region_compile_preds_upstream g tset is_back_edge n =
  filter (fun pred -> (&&) (z_mem n tset) (negb (is_back_edge pred n)))
    (dg_preds g n)

(** val region_compile_list_fuel :
    (Zarith_shim.z -> zone) -> int -> zone -> zone option **)

let rec region_compile_list_fuel preds_fn fuel ns =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match ns with
              | [] -> Some []
              | _ :: _ -> None)
    (fun f ->
    let rec go = function
    | [] -> Some []
    | u :: tl ->
      (match region_compile_list_fuel preds_fn f (preds_fn u) with
       | Some vis_u ->
         (match go tl with
          | Some vis_tl -> Some (z_add u (z_union vis_u vis_tl))
          | None -> None)
       | None -> None)
    in go ns)
    fuel

(** val region_compile_fuel :
    (Zarith_shim.z -> zone) -> int -> Zarith_shim.z -> zone option **)

let region_compile_fuel preds_fn fuel n =
  region_compile_list_fuel preds_fn fuel (n :: [])

(** val region_step_upstream :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let region_step_upstream g tset is_back_edge cur =
  if z_mem cur tset
  then region_compile_preds_upstream g tset is_back_edge cur
  else filter (fun pred -> negb (is_back_edge pred cur)) (dg_preds g cur)

type nt_stmt_kind =
| NTLoop
| NTGoto
| NTRet
| NTCall of bool * bool * bool * bool
| NTOther

type nt_node = { ntn_id : stmt_id; ntn_kind : nt_stmt_kind;
                 ntn_eva_before : bool; ntn_eva_after_empty : bool;
                 ntn_has_ub_alarm : bool; ntn_syntactic_dead : bool }

type nt_cfg = { nt_nodes : nt_node list; nt_edges : (stmt_id * stmt_id) list;
                nt_entry : stmt_id; nt_ret : stmt_id }

(** val nt_node_ids : nt_cfg -> zone **)

let nt_node_ids cfg =
  map (fun n -> n.ntn_id) cfg.nt_nodes

(** val nt_graph : nt_cfg -> dgraph **)

let nt_graph cfg =
  { dg_nodes = (nt_node_ids cfg); dg_edges = cfg.nt_edges }

(** val nt_reach_from : nt_cfg -> stmt_id -> zone **)

let nt_reach_from cfg u =
  dg_reach (nt_graph cfg) (z_singleton u)

(** val nt_reach_plus : nt_cfg -> stmt_id -> zone **)

let nt_reach_plus cfg u =
  dg_reach (nt_graph cfg) (dg_succs (nt_graph cfg) u)

(** val nt_node_is_exit_or_ub : nt_node -> bool **)

let nt_node_is_exit_or_ub n =
  (||) n.ntn_has_ub_alarm
    (match n.ntn_kind with
     | NTCall (_, _, _, is_exit) -> is_exit
     | _ -> false)

(** val nt_no_ub_or_exit_in : nt_cfg -> zone -> bool **)

let nt_no_ub_or_exit_in cfg z0 =
  forallb (fun n ->
    if z_mem n.ntn_id z0 then negb (nt_node_is_exit_or_ub n) else true)
    cfg.nt_nodes

(** val nt_is_closed_cycle : nt_cfg -> stmt_id -> bool **)

let nt_is_closed_cycle cfg u =
  (&&)
    ((&&) (z_mem u (nt_reach_plus cfg u))
      (negb (z_mem cfg.nt_ret (nt_reach_from cfg u))))
    (nt_no_ub_or_exit_in cfg (nt_reach_from cfg u))

type nt_call_outcome =
| NTCTerminates
| NTCNonTerm
| NTCUbAlarm
| NTCExitIgnored

(** val nonterm_call_status :
    bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome **)

let nonterm_call_status spec_terminates_false is_recursive _ is_exit_fn eva_after_empty = function
| true -> NTCUbAlarm
| false ->
  if is_exit_fn
  then NTCExitIgnored
  else if (||) ((||) spec_terminates_false is_recursive) eva_after_empty
       then NTCNonTerm
       else NTCTerminates

(** val nonterm_call_status_upstream :
    bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome **)

let nonterm_call_status_upstream _ is_recursive has_assigns _ eva_after_empty _ =
  if eva_after_empty
  then NTCNonTerm
  else if (&&) is_recursive (negb has_assigns)
       then NTCNonTerm
       else NTCTerminates

type nt_warning =
| NTWarnCycle of stmt_id
| NTWarnCall of stmt_id
| NTWarnStmt of stmt_id
| NTWarnUnreachReturn of stmt_id
| NTWarnDeadStmt of stmt_id

(** val nonterm_node_warns : nt_cfg -> nt_node -> nt_warning list **)

let nonterm_node_warns cfg n =
  if negb n.ntn_eva_before
  then []
  else (match n.ntn_kind with
        | NTRet -> []
        | NTCall (stf, is_rec, has_asgn, is_ex) ->
          (match nonterm_call_status stf is_rec has_asgn is_ex
                   n.ntn_eva_after_empty n.ntn_has_ub_alarm with
           | NTCNonTerm -> (NTWarnCall n.ntn_id) :: []
           | _ -> [])
        | NTOther ->
          if (&&) n.ntn_eva_after_empty (negb n.ntn_has_ub_alarm)
          then (NTWarnStmt n.ntn_id) :: []
          else []
        | _ ->
          if nt_is_closed_cycle cfg n.ntn_id
          then (NTWarnCycle n.ntn_id) :: []
          else if (&&) n.ntn_eva_after_empty (negb n.ntn_has_ub_alarm)
               then (NTWarnStmt n.ntn_id) :: []
               else [])

(** val nt_ret_reachable : nt_cfg -> bool **)

let nt_ret_reachable cfg =
  existsb (fun n ->
    (&&) (Zarith_shim.z_eqb n.ntn_id cfg.nt_ret) n.ntn_eva_before)
    cfg.nt_nodes

(** val nt_has_reachable_exit : nt_cfg -> bool **)

let nt_has_reachable_exit cfg =
  existsb (fun n ->
    (&&) n.ntn_eva_before
      (match n.ntn_kind with
       | NTCall (_, _, _, is_ex) -> is_ex
       | _ -> false))
    cfg.nt_nodes

(** val nonterm_stmt_warns : nt_cfg -> nt_warning list **)

let nonterm_stmt_warns cfg =
  flat_map (nonterm_node_warns cfg) cfg.nt_nodes

(** val nonterm_unreach_ret_warns : nt_cfg -> nt_warning list **)

let nonterm_unreach_ret_warns cfg =
  let sw = nonterm_stmt_warns cfg in
  let only_exit =
    (&&) (nt_has_reachable_exit cfg)
      (match sw with
       | [] -> true
       | _ :: _ -> false)
  in
  if (&&) (negb (nt_ret_reachable cfg)) (negb only_exit)
  then (NTWarnUnreachReturn cfg.nt_ret) :: []
  else []

(** val nonterm_dead_warns : nt_cfg -> nt_warning list **)

let nonterm_dead_warns cfg =
  flat_map (fun n ->
    if n.ntn_syntactic_dead then (NTWarnDeadStmt n.ntn_id) :: [] else [])
    cfg.nt_nodes

(** val nonterm_analyze : nt_cfg -> bool -> nt_warning list **)

let nonterm_analyze cfg dead_code =
  app (nonterm_stmt_warns cfg)
    (app (nonterm_unreach_ret_warns cfg)
      (if dead_code then nonterm_dead_warns cfg else []))

(** val nonterm_node_warns_upstream : nt_cfg -> nt_node -> nt_warning list **)

let nonterm_node_warns_upstream cfg n =
  if negb n.ntn_eva_before
  then []
  else (match n.ntn_kind with
        | NTLoop ->
          if nt_is_closed_cycle cfg n.ntn_id
          then (NTWarnCycle n.ntn_id) :: []
          else if n.ntn_eva_after_empty
               then (NTWarnStmt n.ntn_id) :: []
               else []
        | NTRet -> []
        | NTCall (stf, is_rec, has_asgn, is_ex) ->
          (match nonterm_call_status_upstream stf is_rec has_asgn is_ex
                   n.ntn_eva_after_empty n.ntn_has_ub_alarm with
           | NTCNonTerm -> (NTWarnCall n.ntn_id) :: []
           | _ -> [])
        | _ ->
          if n.ntn_eva_after_empty then (NTWarnStmt n.ntn_id) :: [] else [])

(** val nonterm_analyze_upstream : nt_cfg -> bool -> nt_warning list **)

let nonterm_analyze_upstream cfg dead_code =
  let sw = flat_map (nonterm_node_warns_upstream cfg) cfg.nt_nodes in
  if dead_code
  then app sw (nonterm_dead_warns cfg)
  else app sw
         (if (&&) (negb (nt_ret_reachable cfg))
               (match sw with
                | [] -> true
                | _ :: _ -> false)
          then (NTWarnUnreachReturn cfg.nt_ret) :: []
          else [])

type vpath =
| VPVar of Zarith_shim.z
| VPDeref of vpath
| VPField of vpath * Zarith_shim.z
| VPIndex of vpath * Zarith_shim.z option

(** val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_Z_eqb o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val vpath_eqb : vpath -> vpath -> bool **)

let rec vpath_eqb p1 p2 =
  match p1 with
  | VPVar a -> (match p2 with
                | VPVar b -> Zarith_shim.z_eqb a b
                | _ -> false)
  | VPDeref q1 -> (match p2 with
                   | VPDeref q2 -> vpath_eqb q1 q2
                   | _ -> false)
  | VPField (q1, f1) ->
    (match p2 with
     | VPField (q2, f2) -> (&&) (vpath_eqb q1 q2) (Zarith_shim.z_eqb f1 f2)
     | _ -> false)
  | VPIndex (q1, i1) ->
    (match p2 with
     | VPIndex (q2, i2) -> (&&) (vpath_eqb q1 q2) (opt_Z_eqb i1 i2)
     | _ -> false)

type vbase_type =
| VBTInt
| VBTUint
| VBTPtr of bool * bool * vbase_type

(** val vbase_type_eqb : vbase_type -> vbase_type -> bool **)

let rec vbase_type_eqb t1 t2 =
  match t1 with
  | VBTInt -> (match t2 with
               | VBTInt -> true
               | _ -> false)
  | VBTUint -> (match t2 with
                | VBTUint -> true
                | _ -> false)
  | VBTPtr (c1, v1, b1) ->
    (match t2 with
     | VBTPtr (c2, v2, b2) ->
       (&&) ((&&) (eqb c1 c2) (eqb v1 v2)) (vbase_type_eqb b1 b2)
     | _ -> false)

type vqual_type = { vqt_const : bool; vqt_vol : bool; vqt_base : vbase_type }

(** val vol_type_compat : bool -> vqual_type -> vqual_type -> bool **)

let vol_type_compat is_write lv_ty hook_ty =
  (&&)
    ((&&) ((&&) lv_ty.vqt_vol hook_ty.vqt_vol)
      (vbase_type_eqb lv_ty.vqt_base hook_ty.vqt_base))
    (if is_write then negb lv_ty.vqt_const else true)

type vol_binding = { vb_path : vpath; vb_type : vqual_type;
                     vb_read_hook : fun_id option;
                     vb_write_hook : fun_id option }

(** val vol_match_lpath :
    bool -> vpath -> vqual_type -> vol_binding -> bool **)

let vol_match_lpath is_write lv_path lv_ty b =
  (&&) (vpath_eqb lv_path b.vb_path)
    (vol_type_compat is_write lv_ty b.vb_type)

(** val vol_norm_upstream : vpath -> vpath **)

let rec vol_norm_upstream = function
| VPVar x -> VPVar x
| VPDeref q -> vol_norm_upstream q
| VPField (q, f) -> VPField ((vol_norm_upstream q), f)
| VPIndex (q, _) -> vol_norm_upstream q

(** val vol_match_lpath_upstream : vpath -> vol_binding -> bool **)

let vol_match_lpath_upstream lv_path b =
  vpath_eqb (vol_norm_upstream lv_path) (vol_norm_upstream b.vb_path)

(** val vol_lookup_hook :
    bool -> vpath -> vqual_type -> vol_binding list -> fun_id option **)

let rec vol_lookup_hook is_write lv_path lv_ty = function
| [] -> None
| b :: tl ->
  if vol_match_lpath is_write lv_path lv_ty b
  then if is_write then b.vb_write_hook else b.vb_read_hook
  else vol_lookup_hook is_write lv_path lv_ty tl

(** val vol_lookup_hook_upstream :
    bool -> vpath -> vol_binding list -> fun_id option **)

let rec vol_lookup_hook_upstream is_write lv_path = function
| [] -> None
| b :: tl ->
  if vol_match_lpath_upstream lv_path b
  then if is_write then b.vb_write_hook else b.vb_read_hook
  else vol_lookup_hook_upstream is_write lv_path tl

type stub_sig = { ss_first_is_fun_ptr : bool; ss_expected_arity : int;
                  ss_actual_args : int }

(** val stub_arity_wf : stub_sig -> bool **)

let stub_arity_wf st =
  (&&) st.ss_first_is_fun_ptr
    (Nat.eqb st.ss_expected_arity (Stdlib.succ st.ss_actual_args))

type vol_instr =
| VISet of vpath * vqual_type * bool * Zarith_shim.z
| VIRead of vpath * vqual_type * bool
| VILocalInitAssign of vpath * vqual_type * bool * Zarith_shim.z
| VILocalInitCons of vpath * vqual_type * bool * fun_id
| VICallPtr of stub_sig * fun_id

type vol_rewrite_res =
| VRHookWrite of fun_id * vpath * vqual_type * Zarith_shim.z
| VRHookRead of fun_id * vpath * vqual_type
| VRHookConsWrite of fun_id * fun_id * vpath * vqual_type
| VRStubCall of fun_id * int
| VRKeep of vol_instr
| VRReject of Zarith_shim.z
| VRCrash

(** val vol_rewrite_instr :
    vol_binding list -> vol_instr -> vol_rewrite_res **)

let vol_rewrite_instr bs ins = match ins with
| VISet (lv, ty, bf, val0) ->
  if bf
  then VRReject Zarith_shim.z_one
  else (match vol_lookup_hook true lv ty bs with
        | Some h -> VRHookWrite (h, lv, ty, val0)
        | None -> VRKeep ins)
| VIRead (lv, ty, bf) ->
  if bf
  then VRReject Zarith_shim.z_one
  else (match vol_lookup_hook false lv ty bs with
        | Some h -> VRHookRead (h, lv, ty)
        | None -> VRKeep ins)
| VILocalInitAssign (lv, ty, bf, val0) ->
  if bf
  then VRReject Zarith_shim.z_one
  else (match vol_lookup_hook true lv ty bs with
        | Some h -> VRHookWrite (h, lv, ty, val0)
        | None -> VRKeep ins)
| VILocalInitCons (lv, ty, bf, callee) ->
  if bf
  then VRReject Zarith_shim.z_one
  else (match vol_lookup_hook true lv ty bs with
        | Some h -> VRHookConsWrite (callee, h, lv, ty)
        | None -> VRKeep ins)
| VICallPtr (st, sid) ->
  if stub_arity_wf st
  then VRStubCall (sid, st.ss_expected_arity)
  else VRReject (Zarith_shim.z_2p Zarith_shim.z_one)

(** val vol_rewrite_instr_upstream :
    vol_binding list -> vol_instr -> vol_rewrite_res **)

let vol_rewrite_instr_upstream bs ins = match ins with
| VISet (lv, ty, bf, val0) ->
  (match vol_lookup_hook_upstream true lv bs with
   | Some h -> if bf then VRCrash else VRHookWrite (h, lv, ty, val0)
   | None -> VRKeep ins)
| VIRead (lv, ty, bf) ->
  if ty.vqt_const
  then VRKeep ins
  else (match vol_lookup_hook_upstream false lv bs with
        | Some h -> if bf then VRCrash else VRHookRead (h, lv, ty)
        | None -> VRKeep ins)
| VICallPtr (st, sid) ->
  if stub_arity_wf st then VRStubCall (sid, st.ss_expected_arity) else VRCrash
| _ -> VRKeep ins

type ipdg_edge_kind =
| EDData
| EDAddr
| EDCtrl
| EDInCtrl

type ipdg_edge = { ie_src : stmt_id; ie_dst : stmt_id;
                   ie_kind : ipdg_edge_kind }

type pdg_status =
| PdgExact of ipdg_edge list
| PdgTop
| PdgBottom

type ipdg = { ipdg_nodes : zone; ipdg_status : pdg_status }

(** val ipdg_fwd_edges :
    ipdg_edge list -> (Zarith_shim.z * Zarith_shim.z) list **)

let ipdg_fwd_edges es =
  map (fun e -> (e.ie_src, e.ie_dst)) es

(** val ipdg_bwd_edges :
    ipdg_edge list -> (Zarith_shim.z * Zarith_shim.z) list **)

let ipdg_bwd_edges es =
  map (fun e -> (e.ie_dst, e.ie_src)) es

(** val ipdg_edge_kept_upstream : ipdg_edge -> bool **)

let ipdg_edge_kept_upstream e =
  match e.ie_kind with
  | EDData -> true
  | EDCtrl -> true
  | _ -> false

(** val sec_slice_bwd : ipdg -> zone -> zone **)

let sec_slice_bwd g sinks =
  match g.ipdg_status with
  | PdgExact es ->
    dg_reach { dg_nodes = g.ipdg_nodes; dg_edges = (ipdg_bwd_edges es) } sinks
  | PdgTop -> g.ipdg_nodes
  | PdgBottom -> z_empty

(** val sec_slice_fwd : ipdg -> zone -> zone **)

let sec_slice_fwd g seeds =
  match g.ipdg_status with
  | PdgExact es ->
    dg_reach { dg_nodes = g.ipdg_nodes; dg_edges = (ipdg_fwd_edges es) } seeds
  | PdgTop -> g.ipdg_nodes
  | PdgBottom -> z_empty

(** val sec_slice_upstream : bool -> ipdg -> zone -> zone **)

let sec_slice_upstream is_fwd g roots =
  match g.ipdg_status with
  | PdgExact es ->
    let es' = filter ipdg_edge_kept_upstream es in
    let pairs = if is_fwd then ipdg_fwd_edges es' else ipdg_bwd_edges es' in
    dg_reach { dg_nodes = g.ipdg_nodes; dg_edges = pairs } roots
  | _ -> z_empty

type sec_top_res =
| SecSlice of zone
| SecCrashTop

(** val sec_handle_top : ipdg -> bool -> zone -> sec_top_res **)

let sec_handle_top g _ seeds =
  SecSlice (sec_slice_fwd g seeds)

(** val sec_handle_top_upstream : ipdg -> bool -> zone -> sec_top_res **)

let sec_handle_top_upstream g is_impact seeds =
  match g.ipdg_status with
  | PdgExact _ -> SecSlice (sec_slice_upstream true g seeds)
  | _ -> if is_impact then SecCrashTop else SecSlice z_empty

type cp_val =
| CPInt of Zarith_shim.z
| CPFloatBits of Zarith_shim.z * bool
| CPPtr of bool * Zarith_shim.z * Zarith_shim.z

type cp_binop =
| CPBAdd
| CPBSub
| CPBMul
| CPBDiv

type cp_expr =
| CPEConst of cp_val
| CPEVar of loc * bool
| CPEDeref of cp_expr * bool * loc
| CPEBinop of cp_binop * cp_expr * cp_expr

(** val cp_has_volatile : cp_expr -> bool **)

let rec cp_has_volatile = function
| CPEConst _ -> false
| CPEVar (_, is_vol) -> is_vol
| CPEDeref (ptr, ptr_is_vol, _) -> (||) ptr_is_vol (cp_has_volatile ptr)
| CPEBinop (_, e1, e2) -> (||) (cp_has_volatile e1) (cp_has_volatile e2)

(** val cp_fold_expr : cp_expr -> cp_val option -> cp_expr **)

let cp_fold_expr e eva_cand =
  if cp_has_volatile e
  then e
  else (match eva_cand with
        | Some v -> CPEConst v
        | None -> e)

(** val cp_fold_expr_upstream : cp_expr -> cp_val option -> cp_expr **)

let cp_fold_expr_upstream e = function
| Some v -> CPEConst v
| None -> e

type cp_float_lit =
| CFLHexExact of Zarith_shim.z
| CFLDecTrunc of Zarith_shim.z
| CFLInvalidInf

(** val cp_format_float : Zarith_shim.z -> bool -> cp_float_lit option **)

let cp_format_float sig_bits = function
| true -> Some (CFLHexExact sig_bits)
| false -> None

(** val cp_format_float_upstream :
    Zarith_shim.z -> bool -> cp_float_lit option **)

let cp_format_float_upstream sig_bits = function
| true ->
  Some (CFLDecTrunc
    (Zarith_shim.z_fdiv sig_bits (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))))))))))))
| false -> Some CFLInvalidInf

(** val cp_parse_float : cp_float_lit -> cp_val option **)

let cp_parse_float = function
| CFLHexExact bits -> Some (CPFloatBits (bits, true))
| CFLDecTrunc tbits ->
  Some (CPFloatBits
    ((Zarith_shim.z_mul tbits (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))))))))))),
    true))
| CFLInvalidInf -> None

type cp_guard_res =
| CPFoldVal of cp_val
| CPFoldPtrIndex of Zarith_shim.z * Zarith_shim.z
| CPNoFold
| CPCrashDivZero

(** val cp_guard_fold : bool -> cp_val -> cp_guard_res **)

let cp_guard_fold has_ub_alarm cand =
  if has_ub_alarm
  then CPNoFold
  else (match cand with
        | CPInt n -> CPFoldVal (CPInt n)
        | CPFloatBits (b, fin) ->
          if fin then CPFoldVal (CPFloatBits (b, true)) else CPNoFold
        | CPPtr (is_heap, elem_sz, off) ->
          if is_heap
          then CPNoFold
          else if Zarith_shim.z_ltb Zarith_shim.z_zero elem_sz
               then CPFoldPtrIndex ((Zarith_shim.z_fdiv off elem_sz),
                      (Zarith_shim.z_fmod off elem_sz))
               else CPNoFold)

(** val cp_guard_fold_upstream : bool -> bool -> cp_val -> cp_guard_res **)

let cp_guard_fold_upstream _ scf_logic = function
| CPPtr (is_heap, elem_sz, off) ->
  if (&&) is_heap (negb scf_logic)
  then CPNoFold
  else if Zarith_shim.z_eqb elem_sz Zarith_shim.z_zero
       then CPCrashDivZero
       else CPFoldPtrIndex ((Zarith_shim.z_fdiv off elem_sz),
              (Zarith_shim.z_fmod off elem_sz))
| x -> CPFoldVal x

(** val cp_fold_verified : cp_expr -> bool -> cp_val option -> cp_expr **)

let cp_fold_verified e has_ub_alarm = function
| Some cand ->
  (match cp_guard_fold has_ub_alarm cand with
   | CPFoldVal v -> cp_fold_expr e (Some v)
   | _ -> e)
| None -> e

(** val api_b3_and : bool3 -> bool3 -> bool3 **)

let api_b3_and =
  b3_and

(** val api_b3_or : bool3 -> bool3 -> bool3 **)

let api_b3_or =
  b3_or

(** val api_b3_not : bool3 -> bool3 **)

let api_b3_not =
  b3_not

(** val api_aorai_swap_rel : rel_atom -> rel_atom **)

let api_aorai_swap_rel =
  aorai_swap_rel

(** val api_aorai_contradict_rel : rel_atom -> rel_atom -> bool **)

let api_aorai_contradict_rel =
  aorai_contradict_rel

(** val api_aorai_simplify_clauses : aorai_dnf -> aorai_dnf **)

let api_aorai_simplify_clauses =
  aorai_simplify_clauses

(** val api_aorai_positive_call_ret : aorai_clause -> aorai_clause option **)

let api_aorai_positive_call_ret =
  aorai_positive_call_ret

(** val api_aorai_simplify_cond : aorai_cond -> aorai_cond **)

let api_aorai_simplify_cond =
  aorai_simplify_cond

(** val api_aorai_eval_rel_init :
    init_env -> fun_id -> aorai_cond -> bool3 **)

let api_aorai_eval_rel_init =
  aorai_eval_rel_init

(** val api_aorai_included_range : aorai_range -> aorai_range -> bool **)

let api_aorai_included_range =
  aorai_included_range

(** val api_aorai_merge_range : aorai_range -> aorai_range -> aorai_range **)

let api_aorai_merge_range =
  aorai_merge_range

(** val api_aorai_join_range : aorai_range -> aorai_range -> aorai_range **)

let api_aorai_join_range =
  aorai_join_range

(** val api_aorai_compose_range :
    aorai_range -> aorai_range -> aorai_range **)

let api_aorai_compose_range =
  aorai_compose_range

(** val api_aorai_exit_loops : state_rel list -> state_rel -> state_rel **)

let api_aorai_exit_loops =
  aorai_exit_loops

(** val api_aorai_post_guard :
    aorai_cond -> aorai_action list -> post_guard_spec **)

let api_aorai_post_guard =
  aorai_post_guard

(** val api_aorai_loop_inv_label : state_label -> state_label **)

let api_aorai_loop_inv_label =
  aorai_loop_inv_label

(** val api_aorai_mk_loop_inv_eq :
    state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq **)

let api_aorai_mk_loop_inv_eq =
  mk_loop_inv_eq

(** val api_aorai_default_trans :
    state_id -> state_id -> aorai_cond list -> aorai_action list ->
    aorai_trans **)

let api_aorai_default_trans =
  aorai_default_trans

(** val api_aorai_parse_sub_left :
    aorai_term -> aorai_term list -> aorai_term **)

let api_aorai_parse_sub_left =
  aorai_parse_sub_left

(** val api_aorai_sync_step :
    aorai_automaton -> bool -> state_id list -> state_id -> aorai_event ->
    store -> sync_result **)

let api_aorai_sync_step =
  aorai_sync_step

(** val api_inst_memmove_post :
    bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_inst_memmove_post =
  inst_memmove_post

(** val api_inst_memset_aligned : sp_ctype -> Zarith_shim.z -> bool **)

let api_inst_memset_aligned =
  inst_memset_aligned

(** val api_inst_memset_assigns_bytes :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z **)

let api_inst_memset_assigns_bytes =
  inst_memset_assigns_bytes

(** val api_inst_memset_byte_val :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inst_memset_byte_val =
  inst_memset_byte_val

(** val api_inst_memcmp_iff : sp_ctype -> bool **)

let api_inst_memcmp_iff =
  inst_memcmp_iff_admissible

(** val api_inst_calloc_count :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inst_calloc_count =
  inst_calloc_count

(** val api_inst_never_allocable : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_inst_never_allocable =
  inst_never_allocable

(** val api_inst_can_specialize : sp_callee -> bool **)

let api_inst_can_specialize =
  inst_can_specialize

(** val api_acsl_unroll_for : loop_stmt -> loop_stmt **)

let api_acsl_unroll_for =
  acsl_unroll_for

(** val api_acsl_resolve_var :
    bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name ->
    var_id option **)

let api_acsl_resolve_var =
  acsl_resolve_var

(** val api_acsl_merge_funspec :
    acsl_funspec -> acsl_funspec -> acsl_funspec acsl_result **)

let api_acsl_merge_funspec =
  acsl_merge_funspec

(** val api_acsl_resolve_includes :
    (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
    Zarith_shim.z list acsl_result **)

let api_acsl_resolve_includes =
  acsl_resolve_includes

(** val api_acsl_resolve_markup :
    acsl_call_table -> acsl_markup -> stmt_id list acsl_result **)

let api_acsl_resolve_markup =
  acsl_resolve_markup

(** val api_inout_nonterm_subcall : op_state -> zone -> op_state **)

let api_inout_nonterm_subcall =
  inout_nonterm_subcall

(** val api_inout_compound_init :
    zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state **)

let api_inout_compound_init =
  inout_compound_init

(** val api_inout_add_read : zone -> op_state -> op_state **)

let api_inout_add_read =
  inout_add_read

(** val api_inout_add_out :
    zone -> zone -> bool -> zone -> zone -> op_state -> op_state **)

let api_inout_add_out =
  inout_add_out

(** val api_inout_derefs : (fun_id * zone) list -> deref_stmt -> zone **)

let api_inout_derefs =
  inout_derefs

(** val api_inout_asm : zone -> zone -> asm_instr -> op_state -> op_state **)

let api_inout_asm =
  inout_asm

(** val api_inout_asm_raw_inputs : asm_instr -> zone **)

let api_inout_asm_raw_inputs =
  inout_asm_raw_inputs

(** val api_inout_eval :
    zone -> zone -> inout_stmt -> op_state -> op_state **)

let api_inout_eval =
  inout_eval

(** val api_cg_subgraph : dgraph -> zone -> dgraph **)

let api_cg_subgraph =
  cg_subgraph

(** val api_cg_service_roots : dgraph -> zone -> zone **)

let api_cg_service_roots =
  cg_service_roots

(** val api_cg_is_uncalled_leaf :
    dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_cg_is_uncalled_leaf =
  cg_is_uncalled_leaf

(** val api_cg_prune_uncalled : dgraph -> fun_id -> dgraph **)

let api_cg_prune_uncalled =
  cg_prune_uncalled

(** val api_cg_nb_calls : dgraph -> int **)

let api_cg_nb_calls =
  cg_nb_calls

(** val api_loop_not_cond : rel_op -> rel_op **)

let api_loop_not_cond =
  loop_not_cond

(** val api_loop_store_transfer :
    var_info -> loop_instr -> abs_counter -> abs_counter **)

let api_loop_store_transfer =
  loop_store_transfer

(** val api_loop_no_wrap_check :
    c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_loop_no_wrap_check =
  loop_no_wrap_check

(** val api_loop_bound_compute : loop_spec -> Zarith_shim.z option **)

let api_loop_bound_compute =
  loop_bound_compute

(** val api_region_compile_preds :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let api_region_compile_preds =
  region_compile_preds

(** val api_region_compile_fuel :
    (Zarith_shim.z -> zone) -> int -> Zarith_shim.z -> zone option **)

let api_region_compile_fuel =
  region_compile_fuel

(** val api_nonterm_analyze : nt_cfg -> bool -> nt_warning list **)

let api_nonterm_analyze =
  nonterm_analyze

(** val api_nonterm_call_status :
    bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome **)

let api_nonterm_call_status =
  nonterm_call_status

(** val api_vol_match_lpath :
    bool -> vpath -> vqual_type -> vol_binding -> bool **)

let api_vol_match_lpath =
  vol_match_lpath

(** val api_vol_rewrite_instr :
    vol_binding list -> vol_instr -> vol_rewrite_res **)

let api_vol_rewrite_instr =
  vol_rewrite_instr

(** val api_sec_slice_bwd : ipdg -> zone -> zone **)

let api_sec_slice_bwd =
  sec_slice_bwd

(** val api_sec_slice_fwd : ipdg -> zone -> zone **)

let api_sec_slice_fwd =
  sec_slice_fwd

(** val api_sec_handle_top : ipdg -> bool -> zone -> sec_top_res **)

let api_sec_handle_top =
  sec_handle_top

(** val api_cp_fold_expr : cp_expr -> cp_val option -> cp_expr **)

let api_cp_fold_expr =
  cp_fold_expr

(** val api_cp_format_float : Zarith_shim.z -> bool -> cp_float_lit option **)

let api_cp_format_float =
  cp_format_float

(** val api_cp_parse_float : cp_float_lit -> cp_val option **)

let api_cp_parse_float =
  cp_parse_float

(** val api_cp_guard_fold : bool -> cp_val -> cp_guard_res **)

let api_cp_guard_fold =
  cp_guard_fold

(** val api_cp_fold_verified : cp_expr -> bool -> cp_val option -> cp_expr **)

let api_cp_fold_verified =
  cp_fold_verified

(** val api_aorai_swap_rel_upstream : rel_atom -> rel_atom **)

let api_aorai_swap_rel_upstream =
  aorai_swap_rel_upstream

(** val api_aorai_contradict_rel_upstream : rel_atom -> rel_atom -> bool **)

let api_aorai_contradict_rel_upstream =
  aorai_contradict_rel_upstream

(** val api_aorai_simplify_clauses_upstream : aorai_dnf -> aorai_dnf **)

let api_aorai_simplify_clauses_upstream =
  aorai_simplify_clauses_upstream

(** val api_aorai_positive_call_ret_upstream :
    aorai_clause -> aorai_clause option **)

let api_aorai_positive_call_ret_upstream =
  aorai_positive_call_ret_upstream

(** val api_aorai_eval_rel_init_upstream :
    init_env -> fun_id -> aorai_cond -> bool3 **)

let api_aorai_eval_rel_init_upstream =
  aorai_eval_rel_init_upstream

(** val api_aorai_included_range_upstream :
    aorai_range -> aorai_range -> bool **)

let api_aorai_included_range_upstream =
  aorai_included_range_upstream

(** val api_aorai_join_range_upstream :
    aorai_range -> aorai_range -> aorai_range **)

let api_aorai_join_range_upstream =
  aorai_join_range_upstream

(** val api_aorai_exit_loops_upstream :
    state_rel list -> state_rel -> state_rel **)

let api_aorai_exit_loops_upstream =
  aorai_exit_loops_upstream

(** val api_aorai_post_guard_upstream :
    aorai_cond -> aorai_action list -> post_guard_spec **)

let api_aorai_post_guard_upstream =
  aorai_post_guard_upstream

(** val api_aorai_loop_inv_label_upstream : state_label -> state_label **)

let api_aorai_loop_inv_label_upstream =
  aorai_loop_inv_label_upstream

(** val api_aorai_mk_loop_inv_eq_upstream :
    state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq **)

let api_aorai_mk_loop_inv_eq_upstream =
  mk_loop_inv_eq_upstream

(** val api_aorai_default_trans_upstream :
    state_id -> state_id -> aorai_cond list -> aorai_action list ->
    aorai_trans **)

let api_aorai_default_trans_upstream =
  aorai_default_trans_upstream

(** val api_aorai_parse_sub_right_upstream :
    aorai_term -> aorai_term list -> aorai_term **)

let api_aorai_parse_sub_right_upstream =
  aorai_parse_sub_right_upstream

(** val api_aorai_sync_step_upstream :
    aorai_automaton -> bool -> state_id list -> state_id -> aorai_event ->
    store -> sync_result **)

let api_aorai_sync_step_upstream =
  aorai_sync_step_upstream

(** val api_inst_memmove_post_upstream :
    bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let api_inst_memmove_post_upstream =
  inst_memmove_post_upstream

(** val api_inst_memset_aligned_upstream :
    sp_ctype -> Zarith_shim.z -> bool **)

let api_inst_memset_aligned_upstream =
  inst_memset_aligned_upstream

(** val api_inst_memset_byte_val_upstream :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inst_memset_byte_val_upstream =
  inst_memset_byte_val_upstream

(** val api_inst_memcmp_iff_upstream : sp_ctype -> bool **)

let api_inst_memcmp_iff_upstream =
  inst_memcmp_iff_upstream

(** val api_inst_calloc_count_upstream :
    sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inst_calloc_count_upstream =
  inst_calloc_count_upstream

(** val api_inst_never_allocable_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_inst_never_allocable_upstream =
  inst_never_allocable_upstream

(** val api_inst_can_specialize_upstream : sp_callee -> bool **)

let api_inst_can_specialize_upstream =
  inst_can_specialize_upstream

(** val api_acsl_unroll_for_upstream : loop_stmt -> loop_stmt **)

let api_acsl_unroll_for_upstream =
  acsl_unroll_for_upstream

(** val api_acsl_resolve_var_upstream :
    bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name ->
    var_id option **)

let api_acsl_resolve_var_upstream =
  acsl_resolve_var_upstream

(** val api_acsl_merge_funspec_upstream :
    acsl_funspec -> acsl_funspec -> acsl_funspec acsl_upstream_outcome **)

let api_acsl_merge_funspec_upstream =
  acsl_merge_funspec_upstream

(** val api_acsl_resolve_includes_upstream :
    int -> (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
    Zarith_shim.z list acsl_upstream_outcome **)

let api_acsl_resolve_includes_upstream =
  acsl_resolve_includes_upstream

(** val api_acsl_resolve_markup_upstream :
    acsl_call_table -> acsl_markup -> stmt_id list acsl_result **)

let api_acsl_resolve_markup_upstream =
  acsl_resolve_markup_upstream

(** val api_inout_nonterm_subcall_upstream : op_state -> zone -> op_state **)

let api_inout_nonterm_subcall_upstream =
  inout_nonterm_subcall_upstream

(** val api_inout_compound_init_upstream :
    zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state **)

let api_inout_compound_init_upstream =
  inout_compound_init_upstream

(** val api_inout_add_out_upstream :
    bool -> zone -> zone -> op_state -> op_state **)

let api_inout_add_out_upstream =
  inout_add_out_upstream

(** val api_inout_derefs_upstream : deref_stmt -> zone **)

let api_inout_derefs_upstream =
  inout_derefs_upstream

(** val api_inout_asm_upstream : op_state -> asm_instr -> op_state **)

let api_inout_asm_upstream =
  inout_asm_upstream

(** val api_inout_asm_raw_inputs_upstream : asm_instr -> zone **)

let api_inout_asm_raw_inputs_upstream =
  inout_asm_raw_inputs_upstream

(** val api_cg_subgraph_upstream : dgraph -> zone -> dgraph option **)

let api_cg_subgraph_upstream =
  cg_subgraph_upstream

(** val api_cg_service_roots_upstream : dgraph -> zone -> zone option **)

let api_cg_service_roots_upstream =
  cg_service_roots_upstream

(** val api_cg_is_uncalled_leaf_upstream :
    (Zarith_shim.z -> bool) -> dgraph -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let api_cg_is_uncalled_leaf_upstream =
  cg_is_uncalled_leaf_upstream

(** val api_cg_prune_uncalled_upstream : dgraph -> fun_id -> dgraph **)

let api_cg_prune_uncalled_upstream =
  cg_prune_uncalled_upstream

(** val api_cg_nb_calls_upstream : dgraph -> int **)

let api_cg_nb_calls_upstream =
  cg_nb_calls_upstream

(** val api_loop_not_cond_upstream : rel_op -> rel_op **)

let api_loop_not_cond_upstream =
  loop_not_cond_upstream

(** val api_loop_store_transfer_upstream :
    var_info -> loop_instr -> abs_counter -> abs_counter **)

let api_loop_store_transfer_upstream =
  loop_store_transfer_upstream

(** val api_loop_no_wrap_check_upstream :
    c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_loop_no_wrap_check_upstream =
  loop_no_wrap_check_upstream

(** val api_loop_bound_compute_upstream :
    loop_spec -> bool -> Zarith_shim.z option **)

let api_loop_bound_compute_upstream =
  loop_bound_compute_upstream

(** val api_region_compile_preds_upstream :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let api_region_compile_preds_upstream =
  region_compile_preds_upstream

(** val api_region_step_upstream :
    dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) ->
    Zarith_shim.z -> zone **)

let api_region_step_upstream =
  region_step_upstream

(** val api_nonterm_analyze_upstream : nt_cfg -> bool -> nt_warning list **)

let api_nonterm_analyze_upstream =
  nonterm_analyze_upstream

(** val api_nonterm_call_status_upstream :
    bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome **)

let api_nonterm_call_status_upstream =
  nonterm_call_status_upstream

(** val api_vol_match_lpath_upstream : vpath -> vol_binding -> bool **)

let api_vol_match_lpath_upstream =
  vol_match_lpath_upstream

(** val api_vol_rewrite_instr_upstream :
    vol_binding list -> vol_instr -> vol_rewrite_res **)

let api_vol_rewrite_instr_upstream =
  vol_rewrite_instr_upstream

(** val api_sec_slice_upstream : bool -> ipdg -> zone -> zone **)

let api_sec_slice_upstream =
  sec_slice_upstream

(** val api_sec_handle_top_upstream : ipdg -> bool -> zone -> sec_top_res **)

let api_sec_handle_top_upstream =
  sec_handle_top_upstream

(** val api_cp_fold_expr_upstream : cp_expr -> cp_val option -> cp_expr **)

let api_cp_fold_expr_upstream =
  cp_fold_expr_upstream

(** val api_cp_format_float_upstream :
    Zarith_shim.z -> bool -> cp_float_lit option **)

let api_cp_format_float_upstream =
  cp_format_float_upstream

(** val api_cp_guard_fold_upstream :
    bool -> bool -> cp_val -> cp_guard_res **)

let api_cp_guard_fold_upstream =
  cp_guard_fold_upstream
