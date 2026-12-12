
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

(** val compOpp : int -> int **)

let compOpp r =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> 0)
    (fun _ -> 1)
    (fun _ -> (-1))
    r

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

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

module Coq_Z =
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

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

type qint =
| QIKint of Zarith_shim.z
| QIVar of Zarith_shim.z
| QIAdd of qint * qint
| QISub of qint * qint
| QIMul of qint * qint
| QITimes of Zarith_shim.z * qint
| QIDiv of qint * qint
| QIMod of qint * qint
| QIIf of qbool * qint * qint
| QIAget of qarr * qint
and qarr =
| QAVar of Zarith_shim.z
| QAAcst of qint
| QAAset of qarr * qint * qint
and qbool =
| QBTrue
| QBFalse
| QBVar of Zarith_shim.z
| QBNot of qbool
| QBAnd of qbool * qbool
| QBOr of qbool * qbool
| QBImply of qbool * qbool
| QBIf of qbool * qbool * qbool
| QBEq of qint * qint
| QBNeq of qint * qint
| QBLt of qint * qint
| QBLeq of qint * qint
| QBAeq of qarr * qarr

(** val qint_eqb : qint -> qint -> bool **)

let rec qint_eqb a b =
  match a with
  | QIKint x -> (match b with
                 | QIKint y -> Zarith_shim.z_eqb x y
                 | _ -> false)
  | QIVar x -> (match b with
                | QIVar y -> Zarith_shim.z_eqb x y
                | _ -> false)
  | QIAdd (a1, a2) ->
    (match b with
     | QIAdd (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QISub (a1, a2) ->
    (match b with
     | QISub (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QIMul (a1, a2) ->
    (match b with
     | QIMul (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QITimes (k1, a1) ->
    (match b with
     | QITimes (k2, b1) -> (&&) (Zarith_shim.z_eqb k1 k2) (qint_eqb a1 b1)
     | _ -> false)
  | QIDiv (a1, a2) ->
    (match b with
     | QIDiv (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QIMod (a1, a2) ->
    (match b with
     | QIMod (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QIIf (c1, a1, a2) ->
    (match b with
     | QIIf (c2, b1, b2) ->
       (&&) ((&&) (qbool_eqb c1 c2) (qint_eqb a1 b1)) (qint_eqb a2 b2)
     | _ -> false)
  | QIAget (m1, k1) ->
    (match b with
     | QIAget (m2, k2) -> (&&) (qarr_eqb m1 m2) (qint_eqb k1 k2)
     | _ -> false)

(** val qarr_eqb : qarr -> qarr -> bool **)

and qarr_eqb m1 m2 =
  match m1 with
  | QAVar x -> (match m2 with
                | QAVar y -> Zarith_shim.z_eqb x y
                | _ -> false)
  | QAAcst v1 -> (match m2 with
                  | QAAcst v2 -> qint_eqb v1 v2
                  | _ -> false)
  | QAAset (a1, k1, v1) ->
    (match m2 with
     | QAAset (a2, k2, v2) ->
       (&&) ((&&) (qarr_eqb a1 a2) (qint_eqb k1 k2)) (qint_eqb v1 v2)
     | _ -> false)

(** val qbool_eqb : qbool -> qbool -> bool **)

and qbool_eqb p q =
  match p with
  | QBTrue -> (match q with
               | QBTrue -> true
               | _ -> false)
  | QBFalse -> (match q with
                | QBFalse -> true
                | _ -> false)
  | QBVar x -> (match q with
                | QBVar y -> Zarith_shim.z_eqb x y
                | _ -> false)
  | QBNot a -> (match q with
                | QBNot b -> qbool_eqb a b
                | _ -> false)
  | QBAnd (a1, a2) ->
    (match q with
     | QBAnd (b1, b2) -> (&&) (qbool_eqb a1 b1) (qbool_eqb a2 b2)
     | _ -> false)
  | QBOr (a1, a2) ->
    (match q with
     | QBOr (b1, b2) -> (&&) (qbool_eqb a1 b1) (qbool_eqb a2 b2)
     | _ -> false)
  | QBImply (a1, a2) ->
    (match q with
     | QBImply (b1, b2) -> (&&) (qbool_eqb a1 b1) (qbool_eqb a2 b2)
     | _ -> false)
  | QBIf (c1, a1, a2) ->
    (match q with
     | QBIf (c2, b1, b2) ->
       (&&) ((&&) (qbool_eqb c1 c2) (qbool_eqb a1 b1)) (qbool_eqb a2 b2)
     | _ -> false)
  | QBEq (a1, a2) ->
    (match q with
     | QBEq (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QBNeq (a1, a2) ->
    (match q with
     | QBNeq (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QBLt (a1, a2) ->
    (match q with
     | QBLt (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QBLeq (a1, a2) ->
    (match q with
     | QBLeq (b1, b2) -> (&&) (qint_eqb a1 b1) (qint_eqb a2 b2)
     | _ -> false)
  | QBAeq (m1, m2) ->
    (match q with
     | QBAeq (n1, n2) -> (&&) (qarr_eqb m1 n1) (qarr_eqb m2 n2)
     | _ -> false)

(** val qed_not : qbool -> qbool **)

let qed_not p = match p with
| QBTrue -> QBFalse
| QBFalse -> QBTrue
| QBNot a -> a
| QBEq (a, b) -> QBNeq (a, b)
| QBNeq (a, b) -> QBEq (a, b)
| QBLt (a, b) -> QBLeq (b, a)
| QBLeq (a, b) -> QBLt (b, a)
| _ -> QBNot p

(** val qed_and_pair : qbool -> qbool -> qbool **)

let qed_and_pair a b =
  if qbool_eqb a b
  then a
  else if qbool_eqb a (qed_not b) then QBFalse else QBAnd (a, b)

(** val qed_and : qbool -> qbool -> qbool **)

let qed_and p q =
  match p with
  | QBTrue -> (match q with
               | QBFalse -> QBFalse
               | _ -> q)
  | QBFalse -> QBFalse
  | _ ->
    (match q with
     | QBTrue -> p
     | QBFalse -> QBFalse
     | _ -> qed_and_pair p q)

(** val qed_or_pair : qbool -> qbool -> qbool **)

let qed_or_pair a b =
  if qbool_eqb a b
  then a
  else if qbool_eqb a (qed_not b) then QBTrue else QBOr (a, b)

(** val qed_or : qbool -> qbool -> qbool **)

let qed_or p q =
  match p with
  | QBTrue -> QBTrue
  | QBFalse -> (match q with
                | QBTrue -> QBTrue
                | _ -> q)
  | _ -> (match q with
          | QBTrue -> QBTrue
          | QBFalse -> p
          | _ -> qed_or_pair p q)

(** val qed_imply_pair : qbool -> qbool -> qbool **)

let qed_imply_pair a b =
  if qbool_eqb a b
  then QBTrue
  else if qbool_eqb a (qed_not b) then b else QBImply (a, b)

(** val qed_imply : qbool -> qbool -> qbool **)

let qed_imply p q =
  match p with
  | QBTrue -> (match q with
               | QBTrue -> QBTrue
               | _ -> q)
  | QBFalse -> QBTrue
  | _ ->
    (match q with
     | QBTrue -> QBTrue
     | QBFalse -> qed_not p
     | _ -> qed_imply_pair p q)

(** val qed_if_branch : qbool -> qbool -> qbool -> qbool **)

let qed_if_branch c p q =
  if qbool_eqb p q
  then p
  else (match p with
        | QBTrue -> (match q with
                     | QBFalse -> c
                     | _ -> qed_or c q)
        | QBFalse ->
          (match q with
           | QBTrue -> qed_not c
           | _ -> qed_and (qed_not c) q)
        | _ ->
          (match q with
           | QBTrue -> qed_imply c p
           | QBFalse -> qed_and c p
           | _ -> QBIf (c, p, q)))

(** val qed_if : qbool -> qbool -> qbool -> qbool **)

let qed_if c p q =
  match c with
  | QBTrue -> p
  | QBFalse -> q
  | _ -> qed_if_branch c p q

(** val consequence_atom : qbool -> qbool -> bool option **)

let consequence_atom h p =
  if qbool_eqb p h
  then Some true
  else if (||) (qbool_eqb p (qed_not h)) (qbool_eqb (qed_not p) h)
       then Some false
       else None

(** val consequence_and_bin :
    qbool -> qbool -> (qbool -> qbool -> qbool) -> qbool **)

let consequence_and_bin a' b' mk =
  match a' with
  | QBTrue -> (match b' with
               | QBFalse -> QBFalse
               | _ -> b')
  | QBFalse -> QBFalse
  | _ -> (match b' with
          | QBTrue -> a'
          | QBFalse -> QBFalse
          | _ -> mk a' b')

(** val qed_consequence_imply : bool -> qbool -> qbool -> qbool **)

let qed_consequence_imply buggy a' b' =
  match a' with
  | QBTrue -> b'
  | QBFalse -> if buggy then QBFalse else QBTrue
  | _ -> qed_imply a' b'

(** val qed_consequence_gen : bool -> qbool -> qbool -> qbool **)

let rec qed_consequence_gen upstream_buggy h p =
  match consequence_atom h p with
  | Some b -> if b then QBTrue else QBFalse
  | None ->
    (match p with
     | QBNot a -> qed_not (qed_consequence_gen upstream_buggy h a)
     | QBAnd (a, b) ->
       if upstream_buggy
       then consequence_and_bin (qed_consequence_gen true h a)
              (qed_consequence_gen true h b) qed_and
       else qed_and (qed_consequence_gen false h a)
              (qed_consequence_gen false h b)
     | QBOr (a, b) ->
       if upstream_buggy
       then consequence_and_bin (qed_consequence_gen true h a)
              (qed_consequence_gen true h b) qed_or
       else qed_or (qed_consequence_gen false h a)
              (qed_consequence_gen false h b)
     | QBImply (a, b) ->
       qed_consequence_imply upstream_buggy
         (qed_consequence_gen upstream_buggy h a)
         (qed_consequence_gen upstream_buggy h b)
     | QBIf (c, a, b) ->
       qed_if (qed_consequence_gen upstream_buggy h c)
         (qed_consequence_gen upstream_buggy h a)
         (qed_consequence_gen upstream_buggy h b)
     | _ -> p)

(** val qed_consequence : qbool -> qbool -> qbool **)

let qed_consequence h p =
  qed_consequence_gen false h p

(** val qed_consequence_upstream : qbool -> qbool -> qbool **)

let qed_consequence_upstream h p =
  qed_consequence_gen true h p

(** val qed_times_rec : Zarith_shim.z -> qint -> qint **)

let rec qed_times_rec k a = match a with
| QIKint c -> QIKint (Zarith_shim.z_mul k c)
| QIAdd (x, y) -> QIAdd ((qed_times_rec k x), (qed_times_rec k y))
| QISub (x, y) -> QISub ((qed_times_rec k x), (qed_times_rec k y))
| QITimes (k', x) ->
  let kk = Zarith_shim.z_mul k k' in
  if Zarith_shim.z_eqb kk Zarith_shim.z_zero
  then QIKint Zarith_shim.z_zero
  else if Zarith_shim.z_eqb kk Zarith_shim.z_one then x else QITimes (kk, x)
| _ -> QITimes (k, a)

(** val qed_times : Zarith_shim.z -> qint -> qint **)

let qed_times k a =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then QIKint Zarith_shim.z_zero
  else if Zarith_shim.z_eqb k Zarith_shim.z_one then a else qed_times_rec k a

(** val qed_add_pair : qint -> qint -> qint **)

let qed_add_pair a b =
  if qint_eqb a b
  then qed_times (Zarith_shim.z_2p Zarith_shim.z_one) a
  else QIAdd (a, b)

(** val qed_add : qint -> qint -> qint **)

let qed_add a b =
  match a with
  | QIKint c1 ->
    (match b with
     | QIKint c2 -> QIKint (Zarith_shim.z_add c1 c2)
     | _ ->
       if Zarith_shim.z_eqb c1 Zarith_shim.z_zero then b else QIAdd (a, b))
  | QITimes (k, x) ->
    (match b with
     | QIKint c2 ->
       if Zarith_shim.z_eqb c2 Zarith_shim.z_zero then a else QIAdd (a, b)
     | QITimes (k0, y) ->
       if qint_eqb x y
       then qed_times (Zarith_shim.z_add k k0) x
       else QIAdd (a, b)
     | _ ->
       if qint_eqb x b
       then qed_times (Zarith_shim.z_add k Zarith_shim.z_one) x
       else QIAdd (a, b))
  | _ ->
    (match b with
     | QIKint c2 ->
       if Zarith_shim.z_eqb c2 Zarith_shim.z_zero then a else QIAdd (a, b)
     | QITimes (k, y) ->
       if qint_eqb a y
       then qed_times (Zarith_shim.z_add Zarith_shim.z_one k) y
       else QIAdd (a, b)
     | _ -> qed_add_pair a b)

(** val qed_sub_pair : qint -> qint -> qint **)

let qed_sub_pair a b =
  if qint_eqb a b
  then QIKint Zarith_shim.z_zero
  else qed_add a (qed_times (Zarith_shim.z_opp Zarith_shim.z_one) b)

(** val qed_sub : qint -> qint -> qint **)

let qed_sub a b =
  match a with
  | QIKint c1 ->
    (match b with
     | QIKint c2 -> QIKint (Zarith_shim.z_sub c1 c2)
     | _ ->
       if Zarith_shim.z_eqb c1 Zarith_shim.z_zero
       then qed_times (Zarith_shim.z_opp Zarith_shim.z_one) b
       else qed_sub_pair a b)
  | _ ->
    (match b with
     | QIKint c2 ->
       if Zarith_shim.z_eqb c2 Zarith_shim.z_zero then a else qed_sub_pair a b
     | _ -> qed_sub_pair a b)

(** val qed_mul : qint -> qint -> qint **)

let qed_mul a b =
  match a with
  | QIKint k -> qed_times k b
  | QITimes (k, x) ->
    (match b with
     | QIKint k0 -> qed_times k0 a
     | QITimes (k0, y) -> qed_times (Zarith_shim.z_mul k k0) (QIMul (x, y))
     | _ -> qed_times k (QIMul (x, b)))
  | _ ->
    (match b with
     | QIKint k -> qed_times k a
     | QITimes (k, y) -> qed_times k (QIMul (a, y))
     | _ -> QIMul (a, b))

(** val qed_div : qint -> qint -> qint **)

let qed_div a b = match b with
| QIKint k' ->
  if Zarith_shim.z_eqb k' Zarith_shim.z_one
  then a
  else if Zarith_shim.z_eqb k' (Zarith_shim.z_opp Zarith_shim.z_one)
       then qed_times (Zarith_shim.z_opp Zarith_shim.z_one) a
       else if Zarith_shim.z_eqb k' Zarith_shim.z_zero
            then QIDiv (a, b)
            else (match a with
                  | QIKint c1 -> QIKint (Zarith_shim.z_quot c1 k')
                  | QITimes (k, e) ->
                    if Zarith_shim.z_eqb (Zarith_shim.z_rem k k')
                         Zarith_shim.z_zero
                    then qed_times (Zarith_shim.z_quot k k') e
                    else QIDiv (a, b)
                  | _ -> QIDiv (a, b))
| _ ->
  (match a with
   | QIKint c ->
     if Zarith_shim.z_eqb c Zarith_shim.z_zero
     then QIKint Zarith_shim.z_zero
     else QIDiv (a, b)
   | _ -> QIDiv (a, b))

(** val qed_mod : qint -> qint -> qint **)

let qed_mod a b = match b with
| QIKint k' ->
  if (||) (Zarith_shim.z_eqb k' Zarith_shim.z_one)
       (Zarith_shim.z_eqb k' (Zarith_shim.z_opp Zarith_shim.z_one))
  then QIKint Zarith_shim.z_zero
  else if Zarith_shim.z_eqb k' Zarith_shim.z_zero
       then QIMod (a, b)
       else (match a with
             | QIKint c1 -> QIKint (Zarith_shim.z_rem c1 k')
             | QITimes (k, _) ->
               if Zarith_shim.z_eqb (Zarith_shim.z_rem k k')
                    Zarith_shim.z_zero
               then QIKint Zarith_shim.z_zero
               else QIMod (a, b)
             | _ -> QIMod (a, b))
| _ ->
  (match a with
   | QIKint c ->
     if Zarith_shim.z_eqb c Zarith_shim.z_zero
     then QIKint Zarith_shim.z_zero
     else QIMod (a, b)
   | _ -> QIMod (a, b))

(** val qed_gcd_cong_eq : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool **)

let qed_gcd_cong_eq g k0 x =
  if Zarith_shim.z_ltb Zarith_shim.z_one g
  then if Zarith_shim.z_eqb (Zarith_shim.z_fmod k0 g) Zarith_shim.z_zero
       then QBEq (x, (QIKint (Zarith_shim.z_opp (Zarith_shim.z_fdiv k0 g))))
       else QBFalse
  else QBEq ((QIAdd ((QITimes (g, x)), (QIKint k0))), (QIKint
         Zarith_shim.z_zero))

(** val qed_gcd_cong_lt : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool **)

let qed_gcd_cong_lt g k0 x =
  if Zarith_shim.z_ltb Zarith_shim.z_one g
  then QBLt (x, (QIKint (Zarith_shim.z_opp (Zarith_shim.z_fdiv k0 g))))
  else QBLt ((QIAdd ((QITimes (g, x)), (QIKint k0))), (QIKint
         Zarith_shim.z_zero))

(** val qed_ratio_max_le :
    Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool **)

let qed_ratio_max_le c a k b =
  if Zarith_shim.z_ltb Zarith_shim.z_zero k
  then let m = Zarith_shim.z_sub b c in
       QBLeq (a, (QIKint
       (Zarith_shim.z_add (Zarith_shim.z_mul m k)
         (if Zarith_shim.z_leb Zarith_shim.z_zero m
          then Zarith_shim.z_sub k Zarith_shim.z_one
          else Zarith_shim.z_zero))))
  else QBLeq ((QIAdd ((QIKint c), (QIDiv (a, (QIKint k))))), (QIKint b))

(** val qed_ratio_min_le :
    Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool **)

let qed_ratio_min_le c a k b =
  if Zarith_shim.z_ltb Zarith_shim.z_zero k
  then let m = Zarith_shim.z_sub b c in
       QBLeq ((QIKint
       (Zarith_shim.z_sub (Zarith_shim.z_mul m k)
         (if Zarith_shim.z_leb m Zarith_shim.z_zero
          then Zarith_shim.z_sub k Zarith_shim.z_one
          else Zarith_shim.z_zero))),
       a)
  else QBLeq ((QIKint b), (QIAdd ((QIKint c), (QIDiv (a, (QIKint k))))))

(** val qed_aget : qarr -> qint -> qint **)

let rec qed_aget m k =
  match m with
  | QAVar _ -> QIAget (m, k)
  | QAAcst v -> v
  | QAAset (m', k', v) ->
    if qint_eqb k k'
    then v
    else (match k with
          | QIKint z1 ->
            (match k' with
             | QIKint z2 ->
               if Zarith_shim.z_eqb z1 z2 then v else qed_aget m' k
             | _ -> QIAget (m, k))
          | _ -> QIAget (m, k))

(** val qed_aset : qarr -> qint -> qint -> qarr **)

let qed_aset m k v =
  match m with
  | QAVar _ -> QAAset (m, k, v)
  | QAAcst v0 -> if qint_eqb v v0 then QAAcst v0 else QAAset (m, k, v)
  | QAAset (m', k', _) ->
    if qint_eqb k k' then QAAset (m', k, v) else QAAset (m, k, v)

(** val qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool **)

let qed_eq_acst_aset m k v v0 =
  match m with
  | QAAcst v1 ->
    if qint_eqb v1 v0
    then QBEq (v, v0)
    else QBAeq ((QAAset (m, k, v)), (QAAcst v0))
  | _ ->
    (match v with
     | QIKint z1 ->
       (match v0 with
        | QIKint z2 ->
          if Zarith_shim.z_eqb z1 z2
          then QBAeq ((QAAset (m, k, v)), (QAAcst v0))
          else QBFalse
        | _ -> QBAeq ((QAAset (m, k, v)), (QAAcst v0)))
     | _ -> QBAeq ((QAAset (m, k, v)), (QAAcst v0)))

(** val qed_eq_acst_aset_upstream : qarr -> qint -> qint -> qint -> qbool **)

let qed_eq_acst_aset_upstream m _ v v0 =
  qed_and (QBEq (v, v0)) (QBAeq (m, (QAAcst v0)))

(** val qed_subst_int_gen : bool -> Zarith_shim.z -> qint -> qint -> qint **)

let rec qed_subst_int_gen rec_acst x s = function
| QIKint z0 -> QIKint z0
| QIVar y -> if Zarith_shim.z_eqb y x then s else QIVar y
| QIAdd (a, b) ->
  QIAdd ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QISub (a, b) ->
  QISub ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QIMul (a, b) ->
  QIMul ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QITimes (k, a) -> QITimes (k, (qed_subst_int_gen rec_acst x s a))
| QIDiv (a, b) ->
  QIDiv ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QIMod (a, b) ->
  QIMod ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QIIf (c, a, b) ->
  QIIf ((qed_subst_bool_gen rec_acst x s c),
    (qed_subst_int_gen rec_acst x s a), (qed_subst_int_gen rec_acst x s b))
| QIAget (m, k) ->
  QIAget ((qed_subst_arr_gen rec_acst x s m),
    (qed_subst_int_gen rec_acst x s k))

(** val qed_subst_arr_gen : bool -> Zarith_shim.z -> qint -> qarr -> qarr **)

and qed_subst_arr_gen rec_acst x s = function
| QAVar y -> QAVar y
| QAAcst v ->
  QAAcst (if rec_acst then qed_subst_int_gen rec_acst x s v else v)
| QAAset (m', k, v) ->
  QAAset ((qed_subst_arr_gen rec_acst x s m'),
    (qed_subst_int_gen rec_acst x s k), (qed_subst_int_gen rec_acst x s v))

(** val qed_subst_bool_gen :
    bool -> Zarith_shim.z -> qint -> qbool -> qbool **)

and qed_subst_bool_gen rec_acst x s = function
| QBNot a -> QBNot (qed_subst_bool_gen rec_acst x s a)
| QBAnd (a, b) ->
  QBAnd ((qed_subst_bool_gen rec_acst x s a),
    (qed_subst_bool_gen rec_acst x s b))
| QBOr (a, b) ->
  QBOr ((qed_subst_bool_gen rec_acst x s a),
    (qed_subst_bool_gen rec_acst x s b))
| QBImply (a, b) ->
  QBImply ((qed_subst_bool_gen rec_acst x s a),
    (qed_subst_bool_gen rec_acst x s b))
| QBIf (c, a, b) ->
  QBIf ((qed_subst_bool_gen rec_acst x s c),
    (qed_subst_bool_gen rec_acst x s a), (qed_subst_bool_gen rec_acst x s b))
| QBEq (a, b) ->
  QBEq ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QBNeq (a, b) ->
  QBNeq ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QBLt (a, b) ->
  QBLt ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QBLeq (a, b) ->
  QBLeq ((qed_subst_int_gen rec_acst x s a),
    (qed_subst_int_gen rec_acst x s b))
| QBAeq (m1, m2) ->
  QBAeq ((qed_subst_arr_gen rec_acst x s m1),
    (qed_subst_arr_gen rec_acst x s m2))
| x0 -> x0

(** val qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr **)

let qed_subst_arr x s m =
  qed_subst_arr_gen true x s m

(** val qed_subst_arr_upstream : Zarith_shim.z -> qint -> qarr -> qarr **)

let qed_subst_arr_upstream x s m =
  qed_subst_arr_gen false x s m

type cint =
| CBool
| UInt8
| SInt8
| UInt16
| SInt16
| UInt32
| SInt32
| UInt64
| SInt64
| UInt128
| SInt128

(** val cint_bits : cint -> Zarith_shim.z **)

let cint_bits = function
| CBool -> Zarith_shim.z_one
| UInt8 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| SInt8 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| UInt16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| SInt16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| UInt32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| SInt32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| UInt64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| SInt64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))

(** val cint_signed : cint -> bool **)

let cint_signed = function
| SInt8 -> true
| SInt16 -> true
| SInt32 -> true
| SInt64 -> true
| SInt128 -> true
| _ -> false

(** val is_cbool : cint -> bool **)

let is_cbool = function
| CBool -> true
| _ -> false

(** val cint_min : cint -> Zarith_shim.z **)

let cint_min iota =
  if cint_signed iota
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (cint_bits iota) Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val cint_max : cint -> Zarith_shim.z **)

let cint_max iota =
  if cint_signed iota
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub (cint_bits iota) Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (cint_bits iota))
         Zarith_shim.z_one

(** val is_cint_b : cint -> Zarith_shim.z -> bool **)

let is_cint_b iota x =
  (&&) (Zarith_shim.z_leb (cint_min iota) x)
    (Zarith_shim.z_leb x (cint_max iota))

(** val to_cint : cint -> Zarith_shim.z -> Zarith_shim.z **)

let to_cint iota x =
  match iota with
  | CBool ->
    if Zarith_shim.z_eqb x Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else Zarith_shim.z_one
  | _ ->
    if cint_signed iota
    then let half =
           Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_sub (cint_bits iota) Zarith_shim.z_one)
         in
         let modulus =
           Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (cint_bits iota)
         in
         Zarith_shim.z_sub
           (Zarith_shim.z_fmod (Zarith_shim.z_add x half) modulus) half
    else Zarith_shim.z_fmod x
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (cint_bits iota))

(** val simplify_range_comp :
    cint -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let simplify_range_comp iota iota' x =
  if (&&) (Zarith_shim.z_leb (cint_min iota) (cint_min iota'))
       (Zarith_shim.z_leb (cint_max iota') (cint_max iota))
  then to_cint iota' x
  else if (&&) ((&&) (negb (is_cbool iota)) (negb (is_cbool iota')))
            (Zarith_shim.z_leb (cint_bits iota) (cint_bits iota'))
       then to_cint iota x
       else to_cint iota (to_cint iota' x)

(** val simplify_f_to_bounds :
    cint -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let simplify_f_to_bounds iota lo hi x =
  if (&&) (Zarith_shim.z_leb (cint_min iota) lo)
       (Zarith_shim.z_leb hi (cint_max iota))
  then x
  else to_cint iota x

(** val simplify_leq_lo :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let simplify_leq_lo iota x _ =
  if Zarith_shim.z_leb x (cint_min iota)
  then Some true
  else if Zarith_shim.z_ltb (cint_max iota) x then Some false else None

(** val simplify_leq_hi :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let simplify_leq_hi iota _ y =
  if Zarith_shim.z_leb (cint_max iota) y
  then Some true
  else if Zarith_shim.z_ltb y (cint_min iota) then Some false else None

(** val simplify_is_cint_bounds :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let simplify_is_cint_bounds iota lo hi =
  if (&&) (Zarith_shim.z_leb (cint_min iota) lo)
       (Zarith_shim.z_leb hi (cint_max iota))
  then Some true
  else if (||) (Zarith_shim.z_ltb hi (cint_min iota))
            (Zarith_shim.z_ltb (cint_max iota) lo)
       then Some false
       else None

(** val cint_downcast : bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let cint_downcast warn_unsigned iota x =
  match iota with
  | CBool -> to_cint CBool x
  | _ ->
    if (&&) warn_unsigned (negb (cint_signed iota)) then x else to_cint iota x

(** val cint_downcast_upstream :
    bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let cint_downcast_upstream warn_unsigned iota x =
  if (&&) warn_unsigned (negb (cint_signed iota)) then x else to_cint iota x

(** val cint_overflow : bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let cint_overflow warn_flag iota x =
  if warn_flag then x else to_cint iota x

(** val cint_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let cint_cdiv =
  Zarith_shim.z_quot

(** val cint_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let cint_cmod =
  Zarith_shim.z_rem

(** val cmath_iabs : Zarith_shim.z -> Zarith_shim.z **)

let cmath_iabs =
  Zarith_shim.z_abs

(** val cmath_pow_simp_opt :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let cmath_pow_simp_opt a_pos_known a e =
  if a_pos_known
  then if Zarith_shim.z_eqb e Zarith_shim.z_zero
       then Some Zarith_shim.z_one
       else if Zarith_shim.z_eqb e Zarith_shim.z_one then Some a else None
  else None

(** val cmath_pow_simp_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let cmath_pow_simp_upstream a e =
  if Zarith_shim.z_eqb e Zarith_shim.z_zero
  then Some Zarith_shim.z_one
  else if Zarith_shim.z_eqb e Zarith_shim.z_one then Some a else None

(** val z_lnot : Zarith_shim.z -> Zarith_shim.z **)

let z_lnot =
  Zarith_shim.z_lnot

(** val z_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let z_land =
  Zarith_shim.z_land

(** val z_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let z_lor =
  Zarith_shim.z_lor

(** val z_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let z_lxor =
  Zarith_shim.z_lxor

(** val to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uint n0 x =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_fmod x
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0)

(** val is_uint_b : Zarith_shim.z -> Zarith_shim.z -> bool **)

let is_uint_b n0 x =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero x)
    (Zarith_shim.z_ltb x
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0))

type sign_val = { sv_neg : bool; sv_zero : bool; sv_pos : bool }

(** val sign_gt_zero : sign_val -> bool **)

let sign_gt_zero s =
  (&&) ((&&) (negb s.sv_neg) (negb s.sv_zero)) s.sv_pos

(** val sign_ge_zero : sign_val -> bool **)

let sign_ge_zero s =
  negb s.sv_neg

(** val sign_lt_zero : sign_val -> bool **)

let sign_lt_zero s =
  (&&) ((&&) s.sv_neg (negb s.sv_zero)) (negb s.sv_pos)

(** val smp_cmp_with_lsl :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_cmp_with_lsl sa p q =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero p)
       (Zarith_shim.z_leb Zarith_shim.z_zero q)
  then if sign_gt_zero sa
       then Some (Zarith_shim.z_leb p q)
       else if sign_lt_zero sa then Some (Zarith_shim.z_leb q p) else None
  else None

(** val smp_cmp_with_lsl_upstream :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_cmp_with_lsl_upstream sa p q =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero p)
       (Zarith_shim.z_leb Zarith_shim.z_zero q)
  then if (&&) (negb sa.sv_zero) sa.sv_pos
       then Some (Zarith_shim.z_leb p q)
       else if (&&) (negb sa.sv_zero) sa.sv_neg
            then Some (Zarith_shim.z_leb q p)
            else None
  else None

(** val smp_bitk_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let smp_bitk_lsr k n0 =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
       (Zarith_shim.z_leb Zarith_shim.z_zero n0)
  then Some (Zarith_shim.z_add k n0)
  else None

(** val smp_bitk_lsr_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let smp_bitk_lsr_upstream k n0 =
  if Zarith_shim.z_leb Zarith_shim.z_zero n0
  then Some (Zarith_shim.z_add k n0)
  else None

(** val smp_bitk_lsl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option **)

let smp_bitk_lsl k n0 =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
       (Zarith_shim.z_leb Zarith_shim.z_zero n0)
  then if Zarith_shim.z_ltb k n0
       then Some None
       else Some (Some (Zarith_shim.z_sub k n0))
  else None

(** val smp_bitk_lsl_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option **)

let smp_bitk_lsl_upstream k n0 =
  if Zarith_shim.z_leb Zarith_shim.z_zero n0
  then if Zarith_shim.z_ltb k n0
       then Some None
       else Some (Some (Zarith_shim.z_sub k n0))
  else None

(** val smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_bitk_power2 exp k =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero exp)
       (Zarith_shim.z_leb Zarith_shim.z_zero k)
  then Some (Zarith_shim.z_eqb exp k)
  else None

(** val smp_bitk_power2_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_bitk_power2_upstream exp k =
  if Zarith_shim.z_leb Zarith_shim.z_zero exp
  then Some (Zarith_shim.z_eqb exp k)
  else None

(** val smp_eq_with_lsl_cst :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_eq_with_lsl_cst se a1 b1 =
  if sign_ge_zero se
  then if (||)
            ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero a1)
              (Zarith_shim.z_ltb b1 a1))
            ((&&) (Zarith_shim.z_leb a1 Zarith_shim.z_zero)
              (Zarith_shim.z_ltb a1 b1))
       then Some false
       else None
  else None

(** val smp_eq_with_lsl_cst_upstream :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_eq_with_lsl_cst_upstream se a1 b1 =
  if negb (sign_lt_zero se)
  then if (||)
            ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero a1)
              (Zarith_shim.z_ltb b1 a1))
            ((&&) (Zarith_shim.z_leb a1 Zarith_shim.z_zero)
              (Zarith_shim.z_ltb a1 b1))
       then Some false
       else None
  else None

(** val shift_cap : Zarith_shim.z **)

let shift_cap =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val pow2_62 : Zarith_shim.z **)

let pow2_62 =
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
    (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

type shift_eval_res =
| ShiftOk of Zarith_shim.z
| ShiftUnchanged
| ShiftOverflow

(** val smp_shift_lsl_safe :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let smp_shift_lsl_safe c1 c2 =
  if Zarith_shim.z_ltb c2 Zarith_shim.z_zero
  then None
  else if Zarith_shim.z_eqb c1 Zarith_shim.z_zero
       then Some Zarith_shim.z_zero
       else if Zarith_shim.z_leb c2 shift_cap
            then Some (Zarith_shim.z_shiftl c1 c2)
            else None

(** val smp_shift_lsr_safe :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let smp_shift_lsr_safe c1 c2 =
  if Zarith_shim.z_ltb c2 Zarith_shim.z_zero
  then None
  else if Zarith_shim.z_eqb c1 Zarith_shim.z_zero
       then Some Zarith_shim.z_zero
       else if Zarith_shim.z_eqb c1 (Zarith_shim.z_opp Zarith_shim.z_one)
            then Some (Zarith_shim.z_opp Zarith_shim.z_one)
            else if Zarith_shim.z_leb c2 shift_cap
                 then Some (Zarith_shim.z_shiftr c1 c2)
                 else if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero c1)
                           (Zarith_shim.z_ltb (Zarith_shim.z_log2 c1) c2)
                      then Some Zarith_shim.z_zero
                      else if (&&)
                                (Zarith_shim.z_ltb c1 (Zarith_shim.z_opp
                                  Zarith_shim.z_one))
                                (Zarith_shim.z_ltb
                                  (Zarith_shim.z_log2 (Zarith_shim.z_lnot c1))
                                  c2)
                           then Some (Zarith_shim.z_opp Zarith_shim.z_one)
                           else None

(** val smp_shift_lsl_upstream :
    Zarith_shim.z -> Zarith_shim.z -> shift_eval_res **)

let smp_shift_lsl_upstream c1 c2 =
  if Zarith_shim.z_ltb c2 Zarith_shim.z_zero
  then ShiftUnchanged
  else if Zarith_shim.z_leb pow2_62 c2
       then ShiftOverflow
       else if Zarith_shim.z_eqb c1 Zarith_shim.z_zero
            then ShiftOk Zarith_shim.z_zero
            else if Zarith_shim.z_leb c2 shift_cap
                 then ShiftOk (Zarith_shim.z_shiftl c1 c2)
                 else ShiftOverflow

(** val smp_eq_with_land_mask :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_eq_with_land_mask a2 b1 =
  if negb
       (Zarith_shim.z_eqb (Zarith_shim.z_land b1 (Zarith_shim.z_lnot a2))
         Zarith_shim.z_zero)
  then Some false
  else None

(** val smp_leq_with_land : Zarith_shim.z -> Zarith_shim.z -> bool **)

let smp_leq_with_land a1 b =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero a1) (Zarith_shim.z_leb a1 b)

(** val smp_leq_with_lsr_lo :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let smp_leq_with_lsr_lo x a p =
  Zarith_shim.z_leb (Zarith_shim.z_shiftl a p) x

(** val smp_leq_with_lsr_hi :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let smp_leq_with_lsr_hi a y p =
  Zarith_shim.z_ltb a
    (Zarith_shim.z_shiftl (Zarith_shim.z_add y Zarith_shim.z_one) p)

(** val smp_eq_with_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let smp_eq_with_lsr e b1 a2 =
  (&&) (Zarith_shim.z_leb (Zarith_shim.z_shiftl b1 a2) e)
    (Zarith_shim.z_ltb e
      (Zarith_shim.z_shiftl (Zarith_shim.z_add b1 Zarith_shim.z_one) a2))

(** val to_uint_land_rewrite :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uint_land_rewrite n0 x y =
  z_land (to_uint n0 x) (to_uint n0 y)

(** val to_uint_lor_rewrite :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uint_lor_rewrite n0 x y =
  z_lor (to_uint n0 x) (to_uint n0 y)

(** val to_uint_lnot_rewrite :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let to_uint_lnot_rewrite n0 x =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_sub
         (Zarith_shim.z_sub
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0)
           Zarith_shim.z_one)
         (to_uint n0 x)

(** val is_uint_lor_rewrite :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let is_uint_lor_rewrite n0 x y =
  (&&) (is_uint_b n0 x) (is_uint_b n0 y)

(** val tac_bitrange_land_leq :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let tac_bitrange_land_leq es n0 =
  match es with
  | [] -> false
  | _ :: _ ->
    if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
    then forallb (fun e -> Zarith_shim.z_leb e n0) es
    else if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
         then (||)
                (forallb (fun e -> Zarith_shim.z_ltb e Zarith_shim.z_zero) es)
                (existsb (fun e -> Zarith_shim.z_eqb e Zarith_shim.z_zero) es)
         else (||)
                (existsb (fun e ->
                  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero e)
                    (Zarith_shim.z_leb e n0))
                  es)
                (forallb (fun e -> Zarith_shim.z_ltb e Zarith_shim.z_zero) es)

(** val tac_bitrange_land_leq_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let tac_bitrange_land_leq_upstream es n0 =
  match es with
  | [] -> false
  | _ :: _ ->
    if Zarith_shim.z_leb n0 Zarith_shim.z_zero
    then existsb (fun e -> Zarith_shim.z_leb e n0) es
    else existsb (fun e ->
           (&&) (Zarith_shim.z_leb Zarith_shim.z_zero e)
             (Zarith_shim.z_leb e n0))
           es

type bw_mask = { bm_set : Zarith_shim.z; bm_unset : Zarith_shim.z }

(** val mask_top : bw_mask **)

let mask_top =
  { bm_set = Zarith_shim.z_zero; bm_unset = Zarith_shim.z_zero }

(** val mask_lnot : bw_mask -> bw_mask **)

let mask_lnot m =
  { bm_set = m.bm_unset; bm_unset = m.bm_set }

(** val mask_land : bw_mask -> bw_mask -> bw_mask **)

let mask_land m1 m2 =
  { bm_set = (Zarith_shim.z_land m1.bm_set m2.bm_set); bm_unset =
    (Zarith_shim.z_lor m1.bm_unset m2.bm_unset) }

(** val mask_lor : bw_mask -> bw_mask -> bw_mask **)

let mask_lor m1 m2 =
  { bm_set = (Zarith_shim.z_lor m1.bm_set m2.bm_set); bm_unset =
    (Zarith_shim.z_land m1.bm_unset m2.bm_unset) }

(** val mask_lxor : bw_mask -> bw_mask -> bw_mask **)

let mask_lxor m1 m2 =
  { bm_set =
    (Zarith_shim.z_lor (Zarith_shim.z_land m1.bm_set m2.bm_unset)
      (Zarith_shim.z_land m1.bm_unset m2.bm_set));
    bm_unset =
    (Zarith_shim.z_lor (Zarith_shim.z_land m1.bm_set m2.bm_set)
      (Zarith_shim.z_land m1.bm_unset m2.bm_unset)) }

(** val mask_to_uint : Zarith_shim.z -> bw_mask -> bw_mask **)

let mask_to_uint n0 m =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then { bm_set = Zarith_shim.z_zero; bm_unset = (Zarith_shim.z_opp
         Zarith_shim.z_one) }
  else if Zarith_shim.z_leb n0 shift_cap
       then { bm_set =
              (Zarith_shim.z_land m.bm_set
                ((fun n -> Zarith_shim.z_pred (Zarith_shim.z_shiftl Zarith_shim.z_one n))
                  n0));
              bm_unset =
              (Zarith_shim.z_lor m.bm_unset
                (Zarith_shim.z_lnot
                  ((fun n -> Zarith_shim.z_pred (Zarith_shim.z_shiftl Zarith_shim.z_one n))
                    n0))) }
       else mask_top

(** val mask_bittest : bw_mask -> Zarith_shim.z -> bool option **)

let mask_bittest m k =
  if Zarith_shim.z_ltb k Zarith_shim.z_zero
  then None
  else if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            m.bm_set k
       then Some true
       else if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                 m.bm_unset k
            then Some false
            else None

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

(** val sFcompare : spec_float -> spec_float -> int option **)

let sFcompare f1 f2 =
  match f1 with
  | S754_zero _ ->
    (match f2 with
     | S754_zero _ -> Some 0
     | S754_infinity s -> Some (if s then 1 else (-1))
     | S754_nan -> None
     | S754_finite (s, _, _) -> Some (if s then 1 else (-1)))
  | S754_infinity s ->
    (match f2 with
     | S754_infinity s0 ->
       Some (if s then if s0 then 0 else (-1) else if s0 then 1 else 0)
     | S754_nan -> None
     | _ -> Some (if s then (-1) else 1))
  | S754_nan -> None
  | S754_finite (s1, m1, e1) ->
    (match f2 with
     | S754_zero _ -> Some (if s1 then (-1) else 1)
     | S754_infinity s -> Some (if s then 1 else (-1))
     | S754_nan -> None
     | S754_finite (s2, m2, e2) ->
       Some
         (if s1
          then if s2
               then ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                       (fun _ -> compOpp (Pos.compare_cont 0 m1 m2))
                       (fun _ -> 1)
                       (fun _ -> (-1))
                       (Zarith_shim.z_compare e1 e2))
               else (-1)
          else if s2
               then 1
               else ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                       (fun _ -> Pos.compare_cont 0 m1 m2)
                       (fun _ -> (-1))
                       (fun _ -> 1)
                       (Zarith_shim.z_compare e1 e2))))

(** val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cond_Zopp b m =
  if b then Zarith_shim.z_opp m else m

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
  let (q, r) = Zarith_shim.z_fdiv_rem m' m2 in ((q, e'), (new_location m2 r))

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

(** val b2SF :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float **)

let b2SF _ _ = function
| B754_zero s -> S754_zero s
| B754_infinity s -> S754_infinity s
| B754_nan -> S754_nan
| B754_finite (s, m, e) -> S754_finite (s, m, e)

(** val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool **)

let bsign _ _ = function
| B754_zero s -> s
| B754_infinity s -> s
| B754_nan -> false
| B754_finite (s, _, _) -> s

(** val is_finite : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool **)

let is_finite _ _ = function
| B754_zero _ -> true
| B754_finite (_, _, _) -> true
| _ -> false

(** val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool **)

let is_nan _ _ = function
| B754_nan -> true
| _ -> false

(** val bopp :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float **)

let bopp _ _ x = match x with
| B754_zero sx -> B754_zero (negb sx)
| B754_infinity sx -> B754_infinity (negb sx)
| B754_nan -> x
| B754_finite (sx, mx, ex) -> B754_finite ((negb sx), mx, ex)

(** val bcompare :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int
    option **)

let bcompare prec emax f1 f2 =
  sFcompare (b2SF prec emax f1) (b2SF prec emax f2)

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

(** val bmult :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bmult prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy -> B754_zero (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_zero (xorb sx sy)
     | _ -> B754_nan)
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> B754_infinity (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_infinity (xorb sx sy)
     | _ -> B754_nan)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero sy -> B754_zero (xorb sx sy)
     | B754_infinity sy -> B754_infinity (xorb sx sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       sF2B prec emax
         (binary_round_aux prec emax m (xorb sx sy) (Zarith_shim.z_mul mx my)
           (Zarith_shim.z_add ex ey) Loc_Exact))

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

(** val fplus_naive :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fplus_naive sx mx ex sy my ey ez =
  Zarith_shim.z_add (cond_Zopp sx (fst (shl_align mx ex ez)))
    (cond_Zopp sy (fst (shl_align my ey ez)))

(** val bplus :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bplus prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy ->
       if eqb sx sy
       then x
       else (match m with
             | Mode_DN -> B754_zero true
             | _ -> B754_zero false)
     | B754_nan -> B754_nan
     | _ -> y)
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> if eqb sx sy then x else B754_nan
     | B754_nan -> B754_nan
     | _ -> x)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero _ -> x
     | B754_infinity _ -> y
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       let ez = Zarith_shim.z_min ex ey in
       binary_normalize prec emax m (fplus_naive sx mx ex sy my ey ez) ez
         (match m with
          | Mode_DN -> true
          | _ -> false))

(** val bminus :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bminus prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy ->
       if eqb sx (negb sy)
       then x
       else (match m with
             | Mode_DN -> B754_zero true
             | _ -> B754_zero false)
     | B754_infinity sy -> B754_infinity (negb sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) -> B754_finite ((negb sy), my, ey))
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> if eqb sx (negb sy) then x else B754_nan
     | B754_nan -> B754_nan
     | _ -> x)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero _ -> x
     | B754_infinity sy -> B754_infinity (negb sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       let ez = Zarith_shim.z_min ex ey in
       binary_normalize prec emax m (fplus_naive sx mx ex (negb sy) my ey ez)
         ez (match m with
             | Mode_DN -> true
             | _ -> false))

(** val bdiv :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bdiv prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_infinity sy -> B754_zero (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_zero (xorb sx sy)
     | _ -> B754_nan)
  | B754_infinity sx ->
    (match y with
     | B754_zero sy -> B754_infinity (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_infinity (xorb sx sy)
     | _ -> B754_nan)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero sy -> B754_infinity (xorb sx sy)
     | B754_infinity sy -> B754_zero (xorb sx sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       sF2B prec emax
         (let (p, lz) = sFdiv_core_binary prec emax mx ex my ey in
          let (mz, ez) = p in
          binary_round_aux prec emax m (xorb sx sy) mz ez lz))

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

(** val b2BSN :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float **)

let b2BSN _ _ = function
| B754_zero0 s -> B754_zero s
| B754_infinity0 s -> B754_infinity s
| B754_nan0 (_, _) -> B754_nan
| B754_finite0 (s, m, e) -> B754_finite (s, m, e)

(** val fF2B :
    Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0 **)

let fF2B _ _ = function
| F754_zero s -> B754_zero0 s
| F754_infinity s -> B754_infinity0 s
| F754_nan (b, pl) -> B754_nan0 (b, pl)
| F754_finite (s, m, e) -> B754_finite0 (s, m, e)

(** val bsign0 : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool **)

let bsign0 _ _ = function
| B754_zero0 s -> s
| B754_infinity0 s -> s
| B754_nan0 (s, _) -> s
| B754_finite0 (s, _, _) -> s

(** val get_nan_pl :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z **)

let get_nan_pl _ _ = function
| B754_nan0 (_, pl) -> pl
| _ -> Zarith_shim.z_one

(** val build_nan :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 **)

let build_nan prec emax x =
  B754_nan0 ((bsign0 prec emax x), (get_nan_pl prec emax x))

(** val bSN2B :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
    binary_float0 **)

let bSN2B prec emax nan = function
| B754_zero s -> B754_zero0 s
| B754_infinity s -> B754_infinity0 s
| B754_nan -> build_nan prec emax nan
| B754_finite (s, m, e) -> B754_finite0 (s, m, e)

(** val join_bits :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z
    -> Zarith_shim.z **)

let join_bits mw ew s m e =
  Zarith_shim.z_add
    (Zarith_shim.z_shiftl
      (Zarith_shim.z_add
        (if s
         then Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew
         else Zarith_shim.z_zero)
        e)
      mw)
    m

(** val split_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (bool * Zarith_shim.z) * Zarith_shim.z **)

let split_bits mw ew x =
  let mm = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw in
  let em = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew in
  (((Zarith_shim.z_leb (Zarith_shim.z_mul mm em) x),
  (Zarith_shim.z_fmod x mm)),
  (Zarith_shim.z_fmod (Zarith_shim.z_fdiv x mm) em))

(** val bits_of_binary_float :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z **)

let bits_of_binary_float mw ew =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  (fun x ->
  match x with
  | B754_zero0 sx -> join_bits mw ew sx Zarith_shim.z_zero Zarith_shim.z_zero
  | B754_infinity0 sx ->
    join_bits mw ew sx Zarith_shim.z_zero
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_nan0 (sx, plx) ->
    join_bits mw ew sx plx
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_finite0 (sx, mx, ex) ->
    let m =
      Zarith_shim.z_sub mx
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw)
    in
    if Zarith_shim.z_leb Zarith_shim.z_zero m
    then join_bits mw ew sx m
           (Zarith_shim.z_add (Zarith_shim.z_sub ex (emin prec emax))
             Zarith_shim.z_one)
    else join_bits mw ew sx mx Zarith_shim.z_zero)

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
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0 **)

let binary_float_of_bits mw ew x =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  fF2B prec emax (binary_float_of_bits_aux mw ew x)

type binary32 = binary_float0

(** val b32_of_bits : Zarith_shim.z -> binary32 **)

let b32_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val bits_of_b32 : binary32 -> Zarith_shim.z **)

let bits_of_b32 =
  bits_of_binary_float (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type binary64 = binary_float0

(** val b64_of_bits : Zarith_shim.z -> binary64 **)

let b64_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val bits_of_b64 : binary64 -> Zarith_shim.z **)

let bits_of_b64 =
  bits_of_binary_float (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

type f32 = binary_float

type f64 = binary_float

(** val f32_qnan_payload : Zarith_shim.z **)

let f32_qnan_payload =
  Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))))))

(** val f64_qnan_payload : Zarith_shim.z **)

let f64_qnan_payload =
  Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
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
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))

(** val f32_canonical_nan : binary_float0 **)

let f32_canonical_nan =
  B754_nan0 (false, f32_qnan_payload)

(** val f64_canonical_nan : binary_float0 **)

let f64_canonical_nan =
  B754_nan0 (false, f64_qnan_payload)

(** val f32_of_bits : Zarith_shim.z -> f32 **)

let f32_of_bits z0 =
  b2BSN (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
    (b32_of_bits z0)

(** val bits_of_f32 : f32 -> Zarith_shim.z **)

let bits_of_f32 x =
  bits_of_b32
    (bSN2B (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      f32_canonical_nan x)

(** val f64_of_bits : Zarith_shim.z -> f64 **)

let f64_of_bits z0 =
  b2BSN (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (b64_of_bits z0)

(** val bits_of_f64 : f64 -> Zarith_shim.z **)

let bits_of_f64 x =
  bits_of_b64
    (bSN2B (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      f64_canonical_nan x)

(** val f32_zero : bool -> f32 **)

let f32_zero s =
  B754_zero s

(** val f32_pos_zero : f32 **)

let f32_pos_zero =
  f32_zero false

(** val f32_inf : bool -> f32 **)

let f32_inf s =
  B754_infinity s

(** val f32_pos_inf : f32 **)

let f32_pos_inf =
  f32_inf false

(** val f32_neg_inf : f32 **)

let f32_neg_inf =
  f32_inf true

(** val f32_nan : f32 **)

let f32_nan =
  B754_nan

(** val f64_zero : bool -> f64 **)

let f64_zero s =
  B754_zero s

(** val f64_inf : bool -> f64 **)

let f64_inf s =
  B754_infinity s

(** val f64_nan : f64 **)

let f64_nan =
  B754_nan

(** val b32_opp : f32 -> f32 **)

let b32_opp x =
  bopp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val b32_plus : mode -> f32 -> f32 -> f32 **)

let b32_plus m x y =
  bplus (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m x y

(** val b32_minus : mode -> f32 -> f32 -> f32 **)

let b32_minus m x y =
  bminus (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m x y

(** val b32_mult : mode -> f32 -> f32 -> f32 **)

let b32_mult m x y =
  bmult (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m x y

(** val b32_div : mode -> f32 -> f32 -> f32 **)

let b32_div m x y =
  bdiv (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m x y

(** val b32_compare : f32 -> f32 -> int option **)

let b32_compare x y =
  bcompare (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x y

(** val f32_sign : f32 -> bool **)

let f32_sign x =
  bsign (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val cfloat_of_Z_mode : mode -> Zarith_shim.z -> f32 **)

let cfloat_of_Z_mode m z0 =
  binary_normalize (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m z0
    Zarith_shim.z_zero false

(** val cfloat_f64_of_Z_mode : mode -> Zarith_shim.z -> f64 **)

let cfloat_f64_of_Z_mode m z0 =
  binary_normalize (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) m z0
    Zarith_shim.z_zero false

(** val f32_is_finite : f32 -> bool **)

let f32_is_finite x =
  is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val f32_is_nan : f32 -> bool **)

let f32_is_nan x =
  is_nan (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val f32_is_inf : f32 -> bool **)

let f32_is_inf = function
| B754_infinity _ -> true
| _ -> false

(** val f32_is_zero : f32 -> bool **)

let f32_is_zero x =
  match b32_compare x f32_pos_zero with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> false)
       (fun _ -> false)
       c)
  | None -> false

(** val f32_is_pos_zero : f32 -> bool **)

let f32_is_pos_zero x =
  (&&) (f32_is_zero x) (negb (f32_sign x))

(** val f32_is_neg_zero : f32 -> bool **)

let f32_is_neg_zero x =
  (&&) (f32_is_zero x) (f32_sign x)

(** val f32_feq : f32 -> f32 -> bool **)

let f32_feq x y =
  match b32_compare x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> false)
       (fun _ -> false)
       c)
  | None -> false

(** val cfloat_f32_neg : f32 -> f32 **)

let cfloat_f32_neg =
  b32_opp

(** val cfloat_f32_add : f32 -> f32 -> f32 **)

let cfloat_f32_add x y =
  b32_plus Mode_NE x y

(** val cfloat_f32_sub : f32 -> f32 -> f32 **)

let cfloat_f32_sub x y =
  b32_minus Mode_NE x y

(** val cfloat_f32_mul : f32 -> f32 -> f32 **)

let cfloat_f32_mul x y =
  b32_mult Mode_NE x y

(** val cfloat_f32_div : f32 -> f32 -> f32 **)

let cfloat_f32_div x y =
  b32_div Mode_NE x y

(** val cfloat_f32_fold_upstream : f32 -> f32 **)

let cfloat_f32_fold_upstream x =
  if f32_is_neg_zero x then f32_pos_zero else x

(** val cfloat_round_of_real_f32 : f32 -> f32 option **)

let cfloat_round_of_real_f32 b =
  if f32_is_finite b
  then Some (if f32_is_neg_zero b then f32_pos_zero else b)
  else None

(** val cfloat_round_of_real_f32_upstream : f32 -> f32 **)

let cfloat_round_of_real_f32_upstream b =
  b

(** val f32_max_real_num : Zarith_shim.z **)

let f32_max_real_num =
  Zarith_shim.z_mul
    (Zarith_shim.z_sub
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      Zarith_shim.z_one)
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val cfloat_mlw_overflow_upstream : Zarith_shim.z -> bool **)

let cfloat_mlw_overflow_upstream z0 =
  Zarith_shim.z_ltb f32_max_real_num (Zarith_shim.z_abs z0)

(** val cfloat_mlw_rtz_upstream : Zarith_shim.z -> f32 **)

let cfloat_mlw_rtz_upstream z0 =
  if Zarith_shim.z_ltb f32_max_real_num z0
  then f32_pos_inf
  else if Zarith_shim.z_ltb z0 (Zarith_shim.z_opp f32_max_real_num)
       then f32_neg_inf
       else cfloat_of_Z_mode Mode_ZR z0

type fsign =
| FPos
| FNeg

(** val cfloat_sign_f32 : f32 -> fsign option **)

let cfloat_sign_f32 x =
  if f32_is_nan x then None else if f32_sign x then Some FNeg else Some FPos

(** val cfloat_sign_f32_upstream : f32 -> fsign **)

let cfloat_sign_f32_upstream x =
  if f32_sign x then FNeg else FPos

(** val cfloat_f32_to_bool : f32 -> bool **)

let cfloat_f32_to_bool x =
  negb (f32_is_zero x)

(** val cfloat_f32_to_bool_struct_upstream : f32 -> bool **)

let cfloat_f32_to_bool_struct_upstream x =
  negb (f32_is_pos_zero x)

(** val cfloat_f64_to_f32_mode : mode -> f64 -> f32 **)

let cfloat_f64_to_f32_mode m = function
| B754_zero s -> f32_zero s
| B754_infinity s -> f32_inf s
| B754_nan -> f32_nan
| B754_finite (s, mant, exp) ->
  binary_normalize (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) m
    (cond_Zopp s mant) exp s

(** val cfloat_f32_to_f64_mode : mode -> f32 -> f64 **)

let cfloat_f32_to_f64_mode m = function
| B754_zero s -> f64_zero s
| B754_infinity s -> f64_inf s
| B754_nan -> f64_nan
| B754_finite (s, mant, exp) ->
  binary_normalize (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) m
    (cond_Zopp s mant) exp s

(** val cfloat_f64_to_f32 : f64 -> f32 **)

let cfloat_f64_to_f32 x =
  cfloat_f64_to_f32_mode Mode_NE x

(** val cfloat_f32_to_f64 : f32 -> f64 **)

let cfloat_f32_to_f64 x =
  cfloat_f32_to_f64_mode Mode_NE x

(** val cfloat_z_to_f32_single : Zarith_shim.z -> f32 **)

let cfloat_z_to_f32_single z0 =
  cfloat_of_Z_mode Mode_NE z0

(** val cfloat_z_to_f64 : Zarith_shim.z -> f64 **)

let cfloat_z_to_f64 z0 =
  cfloat_f64_of_Z_mode Mode_NE z0

(** val cfloat_z_to_f32_double_upstream : Zarith_shim.z -> f32 **)

let cfloat_z_to_f32_double_upstream z0 =
  cfloat_f64_to_f32 (cfloat_z_to_f64 z0)

(** val membytes_f32_of_int : Zarith_shim.z -> f32 option **)

let membytes_f32_of_int i =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero i)
       (Zarith_shim.z_ltb i
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
  then Some (f32_of_bits i)
  else None

(** val membytes_int_of_f32 : f32 -> Zarith_shim.z **)

let membytes_int_of_f32 =
  bits_of_f32

(** val membytes_codec_upstream : Zarith_shim.z -> f32 **)

let membytes_codec_upstream =
  f32_of_bits

type wp_addr = { a_base : Zarith_shim.z; a_offset : Zarith_shim.z }

(** val addr_shift : wp_addr -> Zarith_shim.z -> wp_addr **)

let addr_shift p k =
  { a_base = p.a_base; a_offset = (Zarith_shim.z_add p.a_offset k) }

(** val addr_eqb : wp_addr -> wp_addr -> bool **)

let addr_eqb p q =
  (&&) (Zarith_shim.z_eqb p.a_base q.a_base)
    (Zarith_shim.z_eqb p.a_offset q.a_offset)

(** val r_eq_shift : wp_addr -> wp_addr -> bool **)

let r_eq_shift p q =
  if Zarith_shim.z_eqb p.a_base q.a_base
  then Zarith_shim.z_eqb (Zarith_shim.z_sub p.a_offset q.a_offset)
         Zarith_shim.z_zero
  else false

type alloc_table = Zarith_shim.z -> Zarith_shim.z

(** val valid_rd : alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let valid_rd alloc p n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    ((&&)
      ((&&) (negb (Zarith_shim.z_eqb p.a_base Zarith_shim.z_zero))
        (Zarith_shim.z_leb Zarith_shim.z_zero p.a_offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset n0) (alloc p.a_base)))

(** val valid_rw : alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let valid_rw alloc p n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    ((&&)
      ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero p.a_base)
        (Zarith_shim.z_leb Zarith_shim.z_zero p.a_offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset n0) (alloc p.a_base)))

(** val valid_obj : alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let valid_obj alloc p n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    ((&&)
      ((&&) (negb (Zarith_shim.z_eqb p.a_base Zarith_shim.z_zero))
        (Zarith_shim.z_leb Zarith_shim.z_zero p.a_offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset n0) (alloc p.a_base)))

(** val valid_obj_upstream :
    alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let valid_obj_upstream alloc p _ =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero p.a_offset)
    (Zarith_shim.z_leb p.a_offset (alloc p.a_base))

(** val r_invalid : alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let r_invalid alloc p n0 =
  (||)
    ((||)
      ((||)
        ((||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
          (Zarith_shim.z_eqb p.a_base Zarith_shim.z_zero))
        (Zarith_shim.z_leb (alloc p.a_base) Zarith_shim.z_zero))
      (Zarith_shim.z_leb (alloc p.a_base) p.a_offset))
    (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset n0) Zarith_shim.z_zero)

(** val r_separated :
    wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let r_separated p a q b =
  (||)
    ((||)
      ((||)
        ((||) (Zarith_shim.z_leb a Zarith_shim.z_zero)
          (Zarith_shim.z_leb b Zarith_shim.z_zero))
        (negb (Zarith_shim.z_eqb p.a_base q.a_base)))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset a) q.a_offset))
    (Zarith_shim.z_leb (Zarith_shim.z_add q.a_offset b) p.a_offset)

(** val r_included :
    wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let r_included p a q b =
  (||) (Zarith_shim.z_leb a Zarith_shim.z_zero)
    ((&&)
      ((&&) (Zarith_shim.z_eqb p.a_base q.a_base)
        (Zarith_shim.z_leb q.a_offset p.a_offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset a)
        (Zarith_shim.z_add q.a_offset b)))

type range_bound = Zarith_shim.z option

type addr_range = (Zarith_shim.z * range_bound) * range_bound

(** val memaddr_range_of_rseg :
    wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range **)

let memaddr_range_of_rseg p elem_sz lo hi =
  if Zarith_shim.z_leb elem_sz Zarith_shim.z_zero
  then ((p.a_base, (Some Zarith_shim.z_one)), (Some Zarith_shim.z_zero))
  else let lo' =
         match lo with
         | Some l ->
           Some (Zarith_shim.z_add p.a_offset (Zarith_shim.z_mul l elem_sz))
         | None -> None
       in
       let hi' =
         match hi with
         | Some h ->
           Some
             (Zarith_shim.z_sub
               (Zarith_shim.z_add p.a_offset
                 (Zarith_shim.z_mul (Zarith_shim.z_add h Zarith_shim.z_one)
                   elem_sz))
               Zarith_shim.z_one)
         | None -> None
       in
       ((p.a_base, lo'), hi')

(** val memaddr_range_upstream :
    wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range **)

let memaddr_range_upstream p elem_sz lo hi =
  match lo with
  | Some l ->
    (match hi with
     | Some h ->
       ((p.a_base, (Some
         (Zarith_shim.z_add p.a_offset (Zarith_shim.z_mul l elem_sz)))), (Some
         (Zarith_shim.z_add p.a_offset
           (Zarith_shim.z_mul (Zarith_shim.z_add h Zarith_shim.z_one) elem_sz))))
     | None -> ((p.a_base, (Some (Zarith_shim.z_mul l elem_sz))), None))
  | None ->
    (match hi with
     | Some h ->
       ((p.a_base, None), (Some
         (Zarith_shim.z_mul (Zarith_shim.z_add h Zarith_shim.z_one) elem_sz)))
     | None -> ((p.a_base, None), None))

(** val range_is_empty : addr_range -> bool **)

let range_is_empty = function
| (p, hi) ->
  let (_, lo) = p in
  (match lo with
   | Some l -> (match hi with
                | Some h -> Zarith_shim.z_ltb h l
                | None -> false)
   | None -> false)

(** val range_included : addr_range -> addr_range -> bool **)

let range_included r1 r2 =
  if range_is_empty r1
  then true
  else let (p, hi1) = r1 in
       let (b1, lo1) = p in
       let (p0, hi2) = r2 in
       let (b2, lo2) = p0 in
       (&&)
         ((&&) (Zarith_shim.z_eqb b1 b2)
           (match lo2 with
            | Some l2 ->
              (match lo1 with
               | Some l1 -> Zarith_shim.z_leb l2 l1
               | None -> false)
            | None -> true))
         (match hi1 with
          | Some h1 ->
            (match hi2 with
             | Some h2 -> Zarith_shim.z_leb h1 h2
             | None -> true)
          | None -> (match hi2 with
                     | Some _ -> false
                     | None -> true))

(** val memvar_included_delta_upstream : addr_range -> addr_range -> bool **)

let memvar_included_delta_upstream r1 r2 =
  let (p, hi1) = r1 in
  let (b1, lo1) = p in
  let (p0, hi2) = r2 in
  let (b2, lo2) = p0 in
  (&&)
    ((&&) (Zarith_shim.z_eqb b1 b2)
      (match lo2 with
       | Some l2 ->
         (match lo1 with
          | Some l1 -> Zarith_shim.z_leb l2 l1
          | None -> true)
       | None -> true))
    (match hi1 with
     | Some h1 ->
       (match hi2 with
        | Some h2 -> Zarith_shim.z_leb h1 h2
        | None -> true)
     | None -> true)

(** val ptr_modulus : Zarith_shim.z -> Zarith_shim.z **)

let ptr_modulus ptr_bits =
  if Zarith_shim.z_leb ptr_bits Zarith_shim.z_zero
  then Zarith_shim.z_one
  else Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ptr_bits

(** val addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr **)

let addr_of_int_trunc ptr_bits v =
  { a_base = Zarith_shim.z_zero; a_offset =
    (Zarith_shim.z_fmod v (ptr_modulus ptr_bits)) }

(** val int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z **)

let int_of_addr_trunc ptr_bits p =
  Zarith_shim.z_fmod p.a_offset (ptr_modulus ptr_bits)

(** val int_of_addr_upstream : Zarith_shim.z -> Zarith_shim.z **)

let int_of_addr_upstream v =
  v

type chunk_kind =
| CM_Bool
| CM_U8
| CM_S8
| CM_U16
| CM_S16
| CM_U32
| CM_S32
| CM_U64
| CM_S64
| CM_U128
| CM_S128
| CM_F32
| CM_F64
| CM_Ptr
| CM_Alloc
| CM_Init

(** val chunk_eqb : chunk_kind -> chunk_kind -> bool **)

let chunk_eqb c1 c2 =
  match c1 with
  | CM_Bool -> (match c2 with
                | CM_Bool -> true
                | _ -> false)
  | CM_U8 -> (match c2 with
              | CM_U8 -> true
              | _ -> false)
  | CM_S8 -> (match c2 with
              | CM_S8 -> true
              | _ -> false)
  | CM_U16 -> (match c2 with
               | CM_U16 -> true
               | _ -> false)
  | CM_S16 -> (match c2 with
               | CM_S16 -> true
               | _ -> false)
  | CM_U32 -> (match c2 with
               | CM_U32 -> true
               | _ -> false)
  | CM_S32 -> (match c2 with
               | CM_S32 -> true
               | _ -> false)
  | CM_U64 -> (match c2 with
               | CM_U64 -> true
               | _ -> false)
  | CM_S64 -> (match c2 with
               | CM_S64 -> true
               | _ -> false)
  | CM_U128 -> (match c2 with
                | CM_U128 -> true
                | _ -> false)
  | CM_S128 -> (match c2 with
                | CM_S128 -> true
                | _ -> false)
  | CM_F32 -> (match c2 with
               | CM_F32 -> true
               | _ -> false)
  | CM_F64 -> (match c2 with
               | CM_F64 -> true
               | _ -> false)
  | CM_Ptr -> (match c2 with
               | CM_Ptr -> true
               | _ -> false)
  | CM_Alloc -> (match c2 with
                 | CM_Alloc -> true
                 | _ -> false)
  | CM_Init -> (match c2 with
                | CM_Init -> true
                | _ -> false)

(** val chunk_rank : chunk_kind -> Zarith_shim.z **)

let chunk_rank = function
| CM_Bool -> Zarith_shim.z_zero
| CM_U8 -> Zarith_shim.z_one
| CM_S8 -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CM_U16 -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| CM_S16 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CM_U32 -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| CM_S32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| CM_U64 -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| CM_S64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_U128 ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_S128 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_F32 ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_F64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| CM_Ptr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| CM_Alloc ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| CM_Init ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val chunk_rank_upstream : chunk_kind -> Zarith_shim.z **)

let chunk_rank_upstream = function
| CM_Bool -> Zarith_shim.z_zero
| CM_U8 -> Zarith_shim.z_one
| CM_S8 -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CM_U16 -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| CM_S16 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CM_U32 -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| CM_S32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| CM_U64 -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| CM_S64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_U128 ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_F32 ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_Ptr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| CM_Alloc ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| CM_Init ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

type typed_mem = wp_addr -> Zarith_shim.z

(** val tm_write : typed_mem -> wp_addr -> Zarith_shim.z -> typed_mem **)

let tm_write m p v q =
  if addr_eqb p q then v else m q

(** val memloader_2d_get :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let memloader_2d_get m base_p rows cols k1 k2 =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k1)
           (Zarith_shim.z_ltb k1 rows))
         (Zarith_shim.z_leb Zarith_shim.z_zero k2))
       (Zarith_shim.z_ltb k2 cols)
  then Some
         (m
           (addr_shift base_p
             (Zarith_shim.z_add (Zarith_shim.z_mul k1 cols) k2)))
  else None

(** val memloader_2d_get_rev_upstream :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let memloader_2d_get_rev_upstream m base_p rows cols k1 k2 =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k1)
           (Zarith_shim.z_ltb k1 rows))
         (Zarith_shim.z_leb Zarith_shim.z_zero k2))
       (Zarith_shim.z_ltb k2 cols)
  then Some
         (m
           (addr_shift base_p
             (Zarith_shim.z_add (Zarith_shim.z_mul k2 cols) k1)))
  else None

(** val memloader_oob_get_upstream :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z **)

let memloader_oob_get_upstream m base_p _ cols k1 k2 =
  m (addr_shift base_p (Zarith_shim.z_add (Zarith_shim.z_mul k1 cols) k2))

type field_layout = { fl_byte_off : Zarith_shim.z; fl_size : Zarith_shim.z;
                      fl_chunk : chunk_kind }

(** val field_layout_eqb : field_layout -> field_layout -> bool **)

let field_layout_eqb f1 f2 =
  (&&)
    ((&&) (Zarith_shim.z_eqb f1.fl_byte_off f2.fl_byte_off)
      (Zarith_shim.z_eqb f1.fl_size f2.fl_size))
    (chunk_eqb f1.fl_chunk f2.fl_chunk)

(** val layout_fits : field_layout list -> field_layout list -> bool **)

let rec layout_fits dst src =
  match dst with
  | [] -> (match src with
           | [] -> true
           | _ :: _ -> false)
  | d :: ds ->
    (match src with
     | [] -> false
     | s :: ss -> (&&) (field_layout_eqb d s) (layout_fits ds ss))

(** val layout_fits_upstream :
    field_layout list -> field_layout list -> bool **)

let rec layout_fits_upstream dst src =
  match dst with
  | [] -> true
  | d :: ds ->
    (match src with
     | [] -> false
     | s :: ss ->
       (&&) (chunk_eqb d.fl_chunk s.fl_chunk) (layout_fits_upstream ds ss))

type typed_field = { tf_layout : field_layout; tf_ptee : chunk_kind option }

(** val option_chunk_eqb : chunk_kind option -> chunk_kind option -> bool **)

let option_chunk_eqb o1 o2 =
  match o1 with
  | Some c1 -> (match o2 with
                | Some c2 -> chunk_eqb c1 c2
                | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val typed_fields_fit : typed_field list -> typed_field list -> bool **)

let rec typed_fields_fit dst src =
  match dst with
  | [] -> (match src with
           | [] -> true
           | _ :: _ -> false)
  | d :: ds ->
    (match src with
     | [] -> false
     | s :: ss ->
       (&&)
         ((&&) (field_layout_eqb d.tf_layout s.tf_layout)
           (option_chunk_eqb d.tf_ptee s.tf_ptee))
         (typed_fields_fit ds ss))

(** val layout_fits_typed :
    Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
    bool **)

let layout_fits_typed dst_bytes src_bytes dst src =
  (&&) (Zarith_shim.z_eqb dst_bytes src_bytes) (typed_fields_fit dst src)

(** val layout_fits_typed_upstream :
    Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
    bool **)

let layout_fits_typed_upstream _ _ dst src =
  layout_fits_upstream (map (fun t -> t.tf_layout) dst)
    (map (fun t -> t.tf_layout) src)

(** val cstring_char_val : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cstring_char_val signed_char byte =
  let u =
    Zarith_shim.z_fmod byte (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  in
  if signed_char
  then if Zarith_shim.z_ltb u (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
       then u
       else Zarith_shim.z_sub u (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one))))))))
  else u

(** val cstring_char_val_upstream : Zarith_shim.z -> Zarith_shim.z **)

let cstring_char_val_upstream byte =
  Zarith_shim.z_fmod byte (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))

type var_usage =
| U_NoAccess
| U_ByRef
| U_ByArray
| U_ByValue
| U_ByAddr

(** val refusage_param : var_usage -> var_usage **)

let refusage_param u =
  u

(** val refusage_param_upstream : var_usage -> var_usage **)

let refusage_param_upstream = function
| U_ByAddr -> U_NoAccess
| x -> x

(** val memvar_range_check_2d :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let memvar_range_check_2d n0 m k lo hi =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k) (Zarith_shim.z_ltb k n0))
      (Zarith_shim.z_leb Zarith_shim.z_zero lo))
    (Zarith_shim.z_ltb hi m)

(** val memvar_range_check_2d_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let memvar_range_check_2d_upstream n0 m k lo hi =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k) (Zarith_shim.z_ltb k n0))
      (Zarith_shim.z_leb Zarith_shim.z_zero lo))
    (Zarith_shim.z_ltb hi (Zarith_shim.z_mul n0 m))

type cmp_res =
| CmpTrue
| CmpFalse
| CmpUnknown

(** val memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let memvar_loc_lt same_var o1 o2 =
  if same_var
  then if Zarith_shim.z_ltb o1 o2 then CmpTrue else CmpFalse
  else CmpUnknown

(** val memvar_loc_lt_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let memvar_loc_lt_upstream same_var o1 o2 =
  if same_var
  then if Zarith_shim.z_ltb o1 o2 then CmpTrue else CmpFalse
  else CmpTrue

(** val memvar_loc_eq_nullable :
    bool -> bool -> bool -> bool -> bool -> cmp_res **)

let memvar_loc_eq_nullable nullable1 nullable2 same_var is_null1 is_null2 =
  if (&&) is_null1 is_null2
  then CmpTrue
  else if same_var
       then if eqb is_null1 is_null2 then CmpTrue else CmpFalse
       else if (&&) nullable1 nullable2 then CmpUnknown else CmpFalse

(** val memvar_loc_eq_nullable_upstream :
    bool -> bool -> bool -> bool -> bool -> cmp_res **)

let memvar_loc_eq_nullable_upstream _ _ same_var _ _ =
  if same_var then CmpTrue else CmpFalse

(** val memvar_cref_initialized : bool -> bool **)

let memvar_cref_initialized sinit_p =
  sinit_p

(** val memvar_cref_initialized_upstream : bool -> bool **)

let memvar_cref_initialized_upstream _ =
  true

(** val memvar_valid_base : bool -> bool -> bool -> bool **)

let memvar_valid_base is_const for_write allocated =
  (&&) allocated (negb ((&&) is_const for_write))

(** val memvar_valid_base_upstream : bool -> bool -> bool -> bool -> bool **)

let memvar_valid_base_upstream is_glob is_const for_write allocated =
  (&&) allocated (negb ((&&) ((&&) is_glob is_const) for_write))

(** val typed_cast_sound : chunk_kind -> chunk_kind -> bool **)

let typed_cast_sound =
  chunk_eqb

type split_typed_heap = chunk_kind -> typed_mem

(** val sth_read :
    split_typed_heap -> chunk_kind -> wp_addr -> Zarith_shim.z **)

let sth_read h =
  h

(** val sth_write :
    split_typed_heap -> chunk_kind -> wp_addr -> Zarith_shim.z ->
    split_typed_heap **)

let sth_write h c p v c' =
  if chunk_eqb c c' then tm_write (h c') p v else h c'

(** val typed_cast_unsafe_read_after_write_upstream :
    chunk_kind -> chunk_kind -> split_typed_heap -> wp_addr -> Zarith_shim.z
    -> Zarith_shim.z **)

let typed_cast_unsafe_read_after_write_upstream write_chunk read_chunk h p new_val =
  sth_read (sth_write h write_chunk p new_val) read_chunk p

type byte_heap = wp_addr -> Zarith_shim.z

(** val bh_write_u32_le :
    byte_heap -> wp_addr -> Zarith_shim.z -> byte_heap **)

let bh_write_u32_le bh p v =
  let b0 =
    Zarith_shim.z_fmod v (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  in
  let b1 =
    Zarith_shim.z_fmod
      (Zarith_shim.z_fdiv v (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))
  in
  let b2 =
    Zarith_shim.z_fmod
      (Zarith_shim.z_fdiv v (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))
  in
  let b3 =
    Zarith_shim.z_fmod
      (Zarith_shim.z_fdiv v (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))))))))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))
  in
  tm_write
    (tm_write
      (tm_write (tm_write bh p b0) (addr_shift p Zarith_shim.z_one) b1)
      (addr_shift p (Zarith_shim.z_2p Zarith_shim.z_one)) b2)
    (addr_shift p (Zarith_shim.z_2p1 Zarith_shim.z_one)) b3

(** val bh_read_s32_le : byte_heap -> wp_addr -> Zarith_shim.z **)

let bh_read_s32_le bh p =
  let u =
    Zarith_shim.z_add
      (Zarith_shim.z_add
        (Zarith_shim.z_add (bh p)
          (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))))) (bh (addr_shift p Zarith_shim.z_one))))
        (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))))))))))))
          (bh (addr_shift p (Zarith_shim.z_2p Zarith_shim.z_one)))))
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))))))))))))))))))))))
        (bh (addr_shift p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
  in
  if Zarith_shim.z_ltb u (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))))))))))))))))))))))))))))
  then u
  else Zarith_shim.z_sub u (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))))))))))))))))))))))))))))

(** val api_qed_not : qbool -> qbool **)

let api_qed_not =
  qed_not

(** val api_qed_and : qbool -> qbool -> qbool **)

let api_qed_and =
  qed_and

(** val api_qed_or : qbool -> qbool -> qbool **)

let api_qed_or =
  qed_or

(** val api_qed_imply : qbool -> qbool -> qbool **)

let api_qed_imply =
  qed_imply

(** val api_qed_if : qbool -> qbool -> qbool -> qbool **)

let api_qed_if =
  qed_if

(** val api_qed_consequence : qbool -> qbool -> qbool **)

let api_qed_consequence =
  qed_consequence

(** val api_qed_consequence_upstream : qbool -> qbool -> qbool **)

let api_qed_consequence_upstream =
  qed_consequence_upstream

(** val api_qed_add : qint -> qint -> qint **)

let api_qed_add =
  qed_add

(** val api_qed_sub : qint -> qint -> qint **)

let api_qed_sub =
  qed_sub

(** val api_qed_mul : qint -> qint -> qint **)

let api_qed_mul =
  qed_mul

(** val api_qed_times : Zarith_shim.z -> qint -> qint **)

let api_qed_times =
  qed_times

(** val api_qed_div : qint -> qint -> qint **)

let api_qed_div =
  qed_div

(** val api_qed_mod : qint -> qint -> qint **)

let api_qed_mod =
  qed_mod

(** val api_qed_gcd_cong_eq :
    Zarith_shim.z -> Zarith_shim.z -> qint -> qbool **)

let api_qed_gcd_cong_eq =
  qed_gcd_cong_eq

(** val api_qed_gcd_cong_lt :
    Zarith_shim.z -> Zarith_shim.z -> qint -> qbool **)

let api_qed_gcd_cong_lt =
  qed_gcd_cong_lt

(** val api_qed_ratio_max_le :
    Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool **)

let api_qed_ratio_max_le =
  qed_ratio_max_le

(** val api_qed_ratio_min_le :
    Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool **)

let api_qed_ratio_min_le =
  qed_ratio_min_le

(** val api_qed_aget : qarr -> qint -> qint **)

let api_qed_aget =
  qed_aget

(** val api_qed_aset : qarr -> qint -> qint -> qarr **)

let api_qed_aset =
  qed_aset

(** val api_qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool **)

let api_qed_eq_acst_aset =
  qed_eq_acst_aset

(** val api_qed_eq_acst_aset_upstream :
    qarr -> qint -> qint -> qint -> qbool **)

let api_qed_eq_acst_aset_upstream =
  qed_eq_acst_aset_upstream

(** val api_qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr **)

let api_qed_subst_arr =
  qed_subst_arr

(** val api_qed_subst_arr_upstream : Zarith_shim.z -> qint -> qarr -> qarr **)

let api_qed_subst_arr_upstream =
  qed_subst_arr_upstream

(** val api_cint_min : cint -> Zarith_shim.z **)

let api_cint_min =
  cint_min

(** val api_cint_max : cint -> Zarith_shim.z **)

let api_cint_max =
  cint_max

(** val api_is_cint : cint -> Zarith_shim.z -> bool **)

let api_is_cint =
  is_cint_b

(** val api_to_cint : cint -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_cint =
  to_cint

(** val api_simplify_range_comp :
    cint -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let api_simplify_range_comp =
  simplify_range_comp

(** val api_simplify_f_to_bounds :
    cint -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_simplify_f_to_bounds =
  simplify_f_to_bounds

(** val api_simplify_leq_lo :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_simplify_leq_lo =
  simplify_leq_lo

(** val api_simplify_leq_hi :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_simplify_leq_hi =
  simplify_leq_hi

(** val api_simplify_is_cint_bounds :
    cint -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_simplify_is_cint_bounds =
  simplify_is_cint_bounds

(** val api_cint_downcast : bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let api_cint_downcast =
  cint_downcast

(** val api_cint_downcast_upstream :
    bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let api_cint_downcast_upstream =
  cint_downcast_upstream

(** val api_cint_overflow : bool -> cint -> Zarith_shim.z -> Zarith_shim.z **)

let api_cint_overflow =
  cint_overflow

(** val api_cint_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_cint_cdiv =
  cint_cdiv

(** val api_cint_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_cint_cmod =
  cint_cmod

(** val api_cmath_iabs : Zarith_shim.z -> Zarith_shim.z **)

let api_cmath_iabs =
  cmath_iabs

(** val api_cmath_pow_simp :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_cmath_pow_simp =
  cmath_pow_simp_opt

(** val api_cmath_pow_simp_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_cmath_pow_simp_upstream =
  cmath_pow_simp_upstream

(** val api_z_lnot : Zarith_shim.z -> Zarith_shim.z **)

let api_z_lnot =
  z_lnot

(** val api_z_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_z_land =
  z_land

(** val api_z_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_z_lor =
  z_lor

(** val api_z_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_z_lxor =
  z_lxor

(** val api_to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_uint =
  to_uint

(** val api_is_uint : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_is_uint =
  is_uint_b

(** val api_smp_cmp_with_lsl :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_cmp_with_lsl =
  smp_cmp_with_lsl

(** val api_smp_cmp_with_lsl_upstream :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_cmp_with_lsl_upstream =
  smp_cmp_with_lsl_upstream

(** val api_smp_bitk_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_bitk_lsr =
  smp_bitk_lsr

(** val api_smp_bitk_lsr_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_bitk_lsr_upstream =
  smp_bitk_lsr_upstream

(** val api_smp_bitk_lsl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option **)

let api_smp_bitk_lsl =
  smp_bitk_lsl

(** val api_smp_bitk_lsl_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option **)

let api_smp_bitk_lsl_upstream =
  smp_bitk_lsl_upstream

(** val api_smp_bitk_power2 :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_bitk_power2 =
  smp_bitk_power2

(** val api_smp_bitk_power2_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_bitk_power2_upstream =
  smp_bitk_power2_upstream

(** val api_smp_eq_with_lsl_cst :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_eq_with_lsl_cst =
  smp_eq_with_lsl_cst

(** val api_smp_eq_with_lsl_cst_upstream :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_eq_with_lsl_cst_upstream =
  smp_eq_with_lsl_cst_upstream

(** val api_smp_shift_lsl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_shift_lsl =
  smp_shift_lsl_safe

(** val api_smp_shift_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_shift_lsr =
  smp_shift_lsr_safe

(** val api_smp_shift_lsl_upstream :
    Zarith_shim.z -> Zarith_shim.z -> shift_eval_res **)

let api_smp_shift_lsl_upstream =
  smp_shift_lsl_upstream

(** val api_smp_eq_with_land_mask :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_eq_with_land_mask =
  smp_eq_with_land_mask

(** val api_smp_leq_with_land : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_smp_leq_with_land =
  smp_leq_with_land

(** val api_smp_leq_with_lsr_lo :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_smp_leq_with_lsr_lo =
  smp_leq_with_lsr_lo

(** val api_smp_leq_with_lsr_hi :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_smp_leq_with_lsr_hi =
  smp_leq_with_lsr_hi

(** val api_smp_eq_with_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_smp_eq_with_lsr =
  smp_eq_with_lsr

(** val api_to_uint_land :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_uint_land =
  to_uint_land_rewrite

(** val api_to_uint_lor :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_uint_lor =
  to_uint_lor_rewrite

(** val api_to_uint_lnot : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_to_uint_lnot =
  to_uint_lnot_rewrite

(** val api_is_uint_lor :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_is_uint_lor =
  is_uint_lor_rewrite

(** val api_tac_bitrange_land_leq :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_tac_bitrange_land_leq =
  tac_bitrange_land_leq

(** val api_tac_bitrange_land_leq_upstream :
    Zarith_shim.z list -> Zarith_shim.z -> bool **)

let api_tac_bitrange_land_leq_upstream =
  tac_bitrange_land_leq_upstream

(** val api_mask_lnot : bw_mask -> bw_mask **)

let api_mask_lnot =
  mask_lnot

(** val api_mask_land : bw_mask -> bw_mask -> bw_mask **)

let api_mask_land =
  mask_land

(** val api_mask_lor : bw_mask -> bw_mask -> bw_mask **)

let api_mask_lor =
  mask_lor

(** val api_mask_lxor : bw_mask -> bw_mask -> bw_mask **)

let api_mask_lxor =
  mask_lxor

(** val api_mask_to_uint : Zarith_shim.z -> bw_mask -> bw_mask **)

let api_mask_to_uint =
  mask_to_uint

(** val api_mask_bittest : bw_mask -> Zarith_shim.z -> bool option **)

let api_mask_bittest =
  mask_bittest

(** val api_f32_is_finite : Zarith_shim.z -> bool **)

let api_f32_is_finite b =
  f32_is_finite (f32_of_bits b)

(** val api_f32_is_nan : Zarith_shim.z -> bool **)

let api_f32_is_nan b =
  f32_is_nan (f32_of_bits b)

(** val api_f32_is_inf : Zarith_shim.z -> bool **)

let api_f32_is_inf b =
  f32_is_inf (f32_of_bits b)

(** val api_f32_is_neg_zero : Zarith_shim.z -> bool **)

let api_f32_is_neg_zero b =
  f32_is_neg_zero (f32_of_bits b)

(** val api_f32_feq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_f32_feq a b =
  f32_feq (f32_of_bits a) (f32_of_bits b)

(** val api_f32_neg : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_neg a =
  bits_of_f32 (cfloat_f32_neg (f32_of_bits a))

(** val api_f32_add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f32_add a b =
  bits_of_f32 (cfloat_f32_add (f32_of_bits a) (f32_of_bits b))

(** val api_f32_sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f32_sub a b =
  bits_of_f32 (cfloat_f32_sub (f32_of_bits a) (f32_of_bits b))

(** val api_f32_mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f32_mul a b =
  bits_of_f32 (cfloat_f32_mul (f32_of_bits a) (f32_of_bits b))

(** val api_f32_div : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f32_div a b =
  bits_of_f32 (cfloat_f32_div (f32_of_bits a) (f32_of_bits b))

(** val api_f32_fold_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_fold_upstream a =
  bits_of_f32 (cfloat_f32_fold_upstream (f32_of_bits a))

(** val api_f32_round_of_real : Zarith_shim.z -> Zarith_shim.z option **)

let api_f32_round_of_real a =
  match cfloat_round_of_real_f32 (f32_of_bits a) with
  | Some r -> Some (bits_of_f32 r)
  | None -> None

(** val api_f32_round_of_real_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_round_of_real_upstream a =
  bits_of_f32 (cfloat_round_of_real_f32_upstream (f32_of_bits a))

(** val api_f32_of_Z_rne : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_of_Z_rne z0 =
  bits_of_f32 (cfloat_of_Z_mode Mode_NE z0)

(** val api_f32_of_Z_rtz : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_of_Z_rtz z0 =
  bits_of_f32 (cfloat_of_Z_mode Mode_ZR z0)

(** val api_f32_of_Z_rtn : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_of_Z_rtn z0 =
  bits_of_f32 (cfloat_of_Z_mode Mode_DN z0)

(** val api_f32_of_Z_rtp : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_of_Z_rtp z0 =
  bits_of_f32 (cfloat_of_Z_mode Mode_UP z0)

(** val api_f32_mlw_overflow_upstream : Zarith_shim.z -> bool **)

let api_f32_mlw_overflow_upstream =
  cfloat_mlw_overflow_upstream

(** val api_f32_mlw_rtz_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_mlw_rtz_upstream z0 =
  bits_of_f32 (cfloat_mlw_rtz_upstream z0)

(** val api_f32_sign : Zarith_shim.z -> fsign option **)

let api_f32_sign a =
  cfloat_sign_f32 (f32_of_bits a)

(** val api_f32_sign_upstream : Zarith_shim.z -> fsign **)

let api_f32_sign_upstream a =
  cfloat_sign_f32_upstream (f32_of_bits a)

(** val api_f32_to_bool : Zarith_shim.z -> bool **)

let api_f32_to_bool a =
  cfloat_f32_to_bool (f32_of_bits a)

(** val api_f32_to_bool_upstream : Zarith_shim.z -> bool **)

let api_f32_to_bool_upstream a =
  cfloat_f32_to_bool_struct_upstream (f32_of_bits a)

(** val api_f32_to_f64 : Zarith_shim.z -> Zarith_shim.z **)

let api_f32_to_f64 a =
  bits_of_f64 (cfloat_f32_to_f64 (f32_of_bits a))

(** val api_f64_to_f32 : Zarith_shim.z -> Zarith_shim.z **)

let api_f64_to_f32 a =
  bits_of_f32 (cfloat_f64_to_f32 (f64_of_bits a))

(** val api_z_to_f32_single : Zarith_shim.z -> Zarith_shim.z **)

let api_z_to_f32_single z0 =
  bits_of_f32 (cfloat_z_to_f32_single z0)

(** val api_z_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_z_to_f32_double_upstream z0 =
  bits_of_f32 (cfloat_z_to_f32_double_upstream z0)

(** val api_membytes_f32_of_int : Zarith_shim.z -> Zarith_shim.z option **)

let api_membytes_f32_of_int i =
  match membytes_f32_of_int i with
  | Some r -> Some (bits_of_f32 r)
  | None -> None

(** val api_membytes_int_of_f32 : Zarith_shim.z -> Zarith_shim.z **)

let api_membytes_int_of_f32 a =
  membytes_int_of_f32 (f32_of_bits a)

(** val api_membytes_codec_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_membytes_codec_upstream i =
  bits_of_f32 (membytes_codec_upstream i)

(** val api_addr_shift : wp_addr -> Zarith_shim.z -> wp_addr **)

let api_addr_shift =
  addr_shift

(** val api_r_eq_shift : wp_addr -> wp_addr -> bool **)

let api_r_eq_shift =
  r_eq_shift

(** val api_valid_rd : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_valid_rd alloc_sz p n0 =
  valid_rd (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_valid_rw : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_valid_rw alloc_sz p n0 =
  valid_rw (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_valid_obj : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_valid_obj alloc_sz p n0 =
  valid_obj (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_valid_obj_upstream :
    Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_valid_obj_upstream alloc_sz p n0 =
  valid_obj_upstream (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_r_invalid : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_r_invalid alloc_sz p n0 =
  r_invalid (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_r_separated :
    wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_r_separated =
  r_separated

(** val api_r_included :
    wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_r_included =
  r_included

(** val api_memaddr_range :
    wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range **)

let api_memaddr_range =
  memaddr_range_of_rseg

(** val api_memaddr_range_upstream :
    wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range **)

let api_memaddr_range_upstream =
  memaddr_range_upstream

(** val api_range_included : addr_range -> addr_range -> bool **)

let api_range_included =
  range_included

(** val api_memvar_included_delta_upstream :
    addr_range -> addr_range -> bool **)

let api_memvar_included_delta_upstream =
  memvar_included_delta_upstream

(** val api_addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr **)

let api_addr_of_int_trunc =
  addr_of_int_trunc

(** val api_int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z **)

let api_int_of_addr_trunc =
  int_of_addr_trunc

(** val api_int_of_addr_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_int_of_addr_upstream =
  int_of_addr_upstream

(** val api_chunk_rank : chunk_kind -> Zarith_shim.z **)

let api_chunk_rank =
  chunk_rank

(** val api_chunk_rank_upstream : chunk_kind -> Zarith_shim.z **)

let api_chunk_rank_upstream =
  chunk_rank_upstream

(** val api_memloader_2d_get :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_memloader_2d_get =
  memloader_2d_get

(** val api_memloader_2d_get_rev_upstream :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_memloader_2d_get_rev_upstream =
  memloader_2d_get_rev_upstream

(** val api_memloader_oob_get_upstream :
    typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z **)

let api_memloader_oob_get_upstream =
  memloader_oob_get_upstream

(** val api_layout_fits : field_layout list -> field_layout list -> bool **)

let api_layout_fits =
  layout_fits

(** val api_layout_fits_upstream :
    field_layout list -> field_layout list -> bool **)

let api_layout_fits_upstream =
  layout_fits_upstream

(** val api_layout_fits_typed :
    Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
    bool **)

let api_layout_fits_typed =
  layout_fits_typed

(** val api_layout_fits_typed_upstream :
    Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
    bool **)

let api_layout_fits_typed_upstream =
  layout_fits_typed_upstream

(** val api_cstring_char_val : bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_cstring_char_val =
  cstring_char_val

(** val api_cstring_char_val_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_cstring_char_val_upstream =
  cstring_char_val_upstream

(** val api_refusage_param : var_usage -> var_usage **)

let api_refusage_param =
  refusage_param

(** val api_refusage_param_upstream : var_usage -> var_usage **)

let api_refusage_param_upstream =
  refusage_param_upstream

(** val api_memvar_range_check_2d :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_memvar_range_check_2d =
  memvar_range_check_2d

(** val api_memvar_range_check_2d_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_memvar_range_check_2d_upstream =
  memvar_range_check_2d_upstream

(** val api_memvar_loc_lt :
    bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let api_memvar_loc_lt =
  memvar_loc_lt

(** val api_memvar_loc_lt_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let api_memvar_loc_lt_upstream =
  memvar_loc_lt_upstream

(** val api_memvar_loc_eq_nullable :
    bool -> bool -> bool -> bool -> bool -> cmp_res **)

let api_memvar_loc_eq_nullable =
  memvar_loc_eq_nullable

(** val api_memvar_loc_eq_nullable_upstream :
    bool -> bool -> bool -> bool -> bool -> cmp_res **)

let api_memvar_loc_eq_nullable_upstream =
  memvar_loc_eq_nullable_upstream

(** val api_memvar_cref_init : bool -> bool **)

let api_memvar_cref_init =
  memvar_cref_initialized

(** val api_memvar_cref_init_upstream : bool -> bool **)

let api_memvar_cref_init_upstream =
  memvar_cref_initialized_upstream

(** val api_memvar_valid_base : bool -> bool -> bool -> bool **)

let api_memvar_valid_base =
  memvar_valid_base

(** val api_memvar_valid_base_upstream :
    bool -> bool -> bool -> bool -> bool **)

let api_memvar_valid_base_upstream =
  memvar_valid_base_upstream

(** val api_typed_cast_sound : chunk_kind -> chunk_kind -> bool **)

let api_typed_cast_sound =
  typed_cast_sound

(** val api_typed_cast_unsafe_upstream :
    chunk_kind -> chunk_kind -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let api_typed_cast_unsafe_upstream write_chunk read_chunk init_val new_val =
  typed_cast_unsafe_read_after_write_upstream write_chunk read_chunk
    (fun _ _ -> init_val) { a_base = Zarith_shim.z_one; a_offset =
    Zarith_shim.z_zero } new_val

(** val api_byte_heap_u32_to_s32 : Zarith_shim.z -> Zarith_shim.z **)

let api_byte_heap_u32_to_s32 v =
  let p = { a_base = Zarith_shim.z_one; a_offset = Zarith_shim.z_zero } in
  bh_read_s32_le (bh_write_u32_le (fun _ -> Zarith_shim.z_zero) p v) p
