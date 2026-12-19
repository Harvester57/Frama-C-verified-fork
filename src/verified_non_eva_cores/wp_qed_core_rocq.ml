
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val compOpp : int -> int **)

let compOpp r =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> 0)
    (fun _ -> 1)
    (fun _ -> (-1))
    r

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

module Pos =
 struct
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
  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_n_case
      (fun _ -> false)
      (fun p -> Coq_Pos.testbit p n0)
      a
 end

module Z =
 struct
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

(** val cmath_pow_simp_opt :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let cmath_pow_simp_opt a_pos_known a e =
  if a_pos_known
  then if Zarith_shim.z_eqb e Zarith_shim.z_zero
       then Some Zarith_shim.z_one
       else if Zarith_shim.z_eqb e Zarith_shim.z_one then Some a else None
  else None

(** val cmath_pow_simp_q :
    bool -> 'a1 -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> 'a1 option **)

let cmath_pow_simp_q a_pos_known one_val base_val e_num e_den =
  if (&&) a_pos_known (negb (Zarith_shim.z_eqb e_den Zarith_shim.z_zero))
  then if Zarith_shim.z_eqb e_num Zarith_shim.z_zero
       then Some one_val
       else if Zarith_shim.z_eqb e_num e_den then Some base_val else None
  else None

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

(** val smp_bitk_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let smp_bitk_lsr k n0 =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
       (Zarith_shim.z_leb Zarith_shim.z_zero n0)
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

(** val smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option **)

let smp_bitk_power2 exp k =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero exp)
       (Zarith_shim.z_leb Zarith_shim.z_zero k)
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

(** val shift_cap : Zarith_shim.z **)

let shift_cap =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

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

type lsl_cmp_op =
| LslCmpEq
| LslCmpLeq

type lsl_cmp_input =
| LCI_ZeroL of sign_val
| LCI_ZeroR of sign_val
| LCI_Both of lsl_cmp_op * bool * bool * sign_val * sign_val * sign_val
   * Zarith_shim.z option * Zarith_shim.z option

type lsl_cmp_action =
| LCA_ZeroL
| LCA_ZeroR
| LCA_CmpBase
| LCA_CmpShiftLR
| LCA_CmpShiftRL
| LCA_ConstBool of bool
| LCA_ShiftR of Zarith_shim.z
| LCA_ShiftL of Zarith_shim.z
| LCA_NoSimp

(** val lsl_cmp_shift_cancel :
    Zarith_shim.z option -> Zarith_shim.z option -> lsl_cmp_action **)

let lsl_cmp_shift_cancel p_const q_const =
  match p_const with
  | Some zp ->
    (match q_const with
     | Some zq ->
       if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero zp)
            (Zarith_shim.z_leb Zarith_shim.z_zero zq)
       then if Zarith_shim.z_ltb zp zq
            then LCA_ShiftR (Zarith_shim.z_sub zq zp)
            else if Zarith_shim.z_ltb zq zp
                 then LCA_ShiftL (Zarith_shim.z_sub zp zq)
                 else LCA_CmpBase
       else LCA_NoSimp
     | None -> LCA_NoSimp)
  | None -> LCA_NoSimp

(** val smp_cmp_with_lsl_dispatch : lsl_cmp_input -> lsl_cmp_action **)

let smp_cmp_with_lsl_dispatch = function
| LCI_ZeroL sq -> if sign_ge_zero sq then LCA_ZeroL else LCA_NoSimp
| LCI_ZeroR sp -> if sign_ge_zero sp then LCA_ZeroR else LCA_NoSimp
| LCI_Both (op, same_base, same_shift, sa, sp, sq, p_const, q_const) ->
  if (&&) (sign_ge_zero sp) (sign_ge_zero sq)
  then if same_shift
       then LCA_CmpBase
       else if same_base
            then (match op with
                  | LslCmpEq ->
                    if negb sa.sv_zero
                    then LCA_CmpShiftLR
                    else lsl_cmp_shift_cancel p_const q_const
                  | LslCmpLeq ->
                    (match p_const with
                     | Some zp ->
                       (match q_const with
                        | Some zq ->
                          if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero zp)
                               (Zarith_shim.z_leb Zarith_shim.z_zero zq)
                          then if sign_gt_zero sa
                               then LCA_ConstBool (Zarith_shim.z_leb zp zq)
                               else if sign_lt_zero sa
                                    then LCA_ConstBool
                                           (Zarith_shim.z_leb zq zp)
                                    else lsl_cmp_shift_cancel p_const q_const
                          else LCA_NoSimp
                        | None ->
                          if sign_gt_zero sa
                          then LCA_CmpShiftLR
                          else if sign_lt_zero sa
                               then LCA_CmpShiftRL
                               else lsl_cmp_shift_cancel p_const q_const)
                     | None ->
                       if sign_gt_zero sa
                       then LCA_CmpShiftLR
                       else if sign_lt_zero sa
                            then LCA_CmpShiftRL
                            else lsl_cmp_shift_cancel p_const q_const))
            else lsl_cmp_shift_cancel p_const q_const
  else LCA_NoSimp

type tribool =
| TB_Yes
| TB_No
| TB_Maybe

type bitk_head =
| BH_Pow2
| BH_Kint of Zarith_shim.z
| BH_Lsr of bool * Zarith_shim.z option
| BH_Lsl of bool * Zarith_shim.z option * tribool
| BH_Land
| BH_Lor
| BH_Lxor
| BH_Lnot
| BH_ToCint of cint * tribool * tribool
| BH_Other

type bitk_action =
| BA_Pow2Eq
| BA_ConstBool of bool
| BA_LsrConst of Zarith_shim.z
| BA_LsrSym
| BA_LslConst of Zarith_shim.z
| BA_LslSym
| BA_Land
| BA_Lor
| BA_Lxor
| BA_Lnot
| BA_ToCintPass
| BA_NoSimp

(** val smp_bitk_dispatch :
    bool -> Zarith_shim.z option -> bitk_head -> bitk_action **)

let smp_bitk_dispatch k_nonneg k_const h =
  if negb k_nonneg
  then BA_NoSimp
  else (match h with
        | BH_Pow2 -> BA_Pow2Eq
        | BH_Kint za ->
          (match k_const with
           | Some zk ->
             if Zarith_shim.z_leb Zarith_shim.z_zero zk
             then BA_ConstBool
                    ((fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      za zk)
             else BA_NoSimp
           | None -> BA_NoSimp)
        | BH_Lsr (n_nonneg, n_const) ->
          if negb n_nonneg
          then BA_NoSimp
          else (match k_const with
                | Some zk ->
                  (match n_const with
                   | Some zn ->
                     (match smp_bitk_lsr zk zn with
                      | Some k' -> BA_LsrConst k'
                      | None -> BA_NoSimp)
                   | None -> BA_LsrSym)
                | None -> BA_LsrSym)
        | BH_Lsl (n_nonneg, n_const, n_le_k) ->
          if negb n_nonneg
          then BA_NoSimp
          else (match k_const with
                | Some zk ->
                  (match n_const with
                   | Some zn ->
                     (match smp_bitk_lsl zk zn with
                      | Some o ->
                        (match o with
                         | Some k' -> BA_LslConst k'
                         | None -> BA_ConstBool false)
                      | None -> BA_NoSimp)
                   | None ->
                     (match n_le_k with
                      | TB_Yes -> BA_LslSym
                      | TB_No -> BA_ConstBool false
                      | TB_Maybe -> BA_NoSimp))
                | None ->
                  (match n_le_k with
                   | TB_Yes -> BA_LslSym
                   | TB_No -> BA_ConstBool false
                   | TB_Maybe -> BA_NoSimp))
        | BH_Land -> BA_Land
        | BH_Lor -> BA_Lor
        | BH_Lxor -> BA_Lxor
        | BH_Lnot -> BA_Lnot
        | BH_ToCint (iota, k_le_smax, range_le_k) ->
          if is_cbool iota
          then BA_NoSimp
          else if cint_signed iota
               then (match k_le_smax with
                     | TB_Yes -> BA_ToCintPass
                     | _ -> BA_NoSimp)
               else (match range_le_k with
                     | TB_Yes -> BA_ConstBool false
                     | TB_No -> BA_ToCintPass
                     | TB_Maybe -> BA_NoSimp)
        | BH_Other -> BA_NoSimp)

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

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

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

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

(** val bcompare :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int
    option **)

let bcompare prec emax f1 f2 =
  sFcompare (b2SF prec emax f1) (b2SF prec emax f2)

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

type f32 = binary_float

(** val f32_qnan_payload : Zarith_shim.z **)

let f32_qnan_payload =
  Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))))))

(** val f32_canonical_nan : binary_float0 **)

let f32_canonical_nan =
  B754_nan0 (false, f32_qnan_payload)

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

(** val f32_zero : bool -> f32 **)

let f32_zero s =
  B754_zero s

(** val f32_pos_zero : f32 **)

let f32_pos_zero =
  f32_zero false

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

(** val f32_is_finite : f32 -> bool **)

let f32_is_finite x =
  is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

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

(** val f32_is_neg_zero : f32 -> bool **)

let f32_is_neg_zero x =
  (&&) (f32_is_zero x) (f32_sign x)

(** val cfloat_round_of_real_f32 : f32 -> f32 option **)

let cfloat_round_of_real_f32 b =
  if f32_is_finite b
  then Some (if f32_is_neg_zero b then f32_pos_zero else b)
  else None

(** val cfloat_f32_to_bool : f32 -> bool **)

let cfloat_f32_to_bool x =
  negb (f32_is_zero x)

type wp_addr = { a_base : Zarith_shim.z; a_offset : Zarith_shim.z }

type alloc_table = Zarith_shim.z -> Zarith_shim.z

(** val valid_obj : alloc_table -> wp_addr -> Zarith_shim.z -> bool **)

let valid_obj alloc p n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    ((&&)
      ((&&) (negb (Zarith_shim.z_eqb p.a_base Zarith_shim.z_zero))
        (Zarith_shim.z_leb Zarith_shim.z_zero p.a_offset))
      (Zarith_shim.z_leb (Zarith_shim.z_add p.a_offset n0) (alloc p.a_base)))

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

type field_layout = { fl_byte_off : Zarith_shim.z; fl_size : Zarith_shim.z;
                      fl_chunk : chunk_kind }

(** val field_layout_eqb : field_layout -> field_layout -> bool **)

let field_layout_eqb f1 f2 =
  (&&)
    ((&&) (Zarith_shim.z_eqb f1.fl_byte_off f2.fl_byte_off)
      (Zarith_shim.z_eqb f1.fl_size f2.fl_size))
    (chunk_eqb f1.fl_chunk f2.fl_chunk)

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

(** val memvar_range_check_2d :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let memvar_range_check_2d n0 m k lo hi =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k) (Zarith_shim.z_ltb k n0))
      (Zarith_shim.z_leb Zarith_shim.z_zero lo))
    (Zarith_shim.z_ltb hi m)

type cmp_res =
| CmpTrue
| CmpFalse
| CmpUnknown

(** val memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let memvar_loc_lt same_var o1 o2 =
  if same_var
  then if Zarith_shim.z_ltb o1 o2 then CmpTrue else CmpFalse
  else CmpUnknown

type memvar_cmp_op =
| MC_Eq
| MC_Neq
| MC_Lt
| MC_Leq

type memvar_loc_kind =
| MLK_Loc
| MLK_Ref
| MLK_Val

type memvar_cmp_action =
| MCA_Const of bool
| MCA_DelegateLoc
| MCA_CmpOffset

(** val memvar_distinct_action : memvar_cmp_op -> memvar_cmp_action **)

let memvar_distinct_action = function
| MC_Eq -> MCA_Const false
| MC_Neq -> MCA_Const true
| _ -> MCA_DelegateLoc

(** val memvar_same_ref_action : memvar_cmp_op -> memvar_cmp_action **)

let memvar_same_ref_action = function
| MC_Eq -> MCA_Const true
| MC_Leq -> MCA_Const true
| _ -> MCA_Const false

(** val memvar_cmp_const :
    memvar_cmp_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let memvar_cmp_const op z1 z2 =
  match op with
  | MC_Eq -> Zarith_shim.z_eqb z1 z2
  | MC_Neq -> negb (Zarith_shim.z_eqb z1 z2)
  | MC_Lt -> Zarith_shim.z_ltb z1 z2
  | MC_Leq -> Zarith_shim.z_leb z1 z2

(** val memvar_loc_compare :
    memvar_cmp_op -> memvar_loc_kind -> memvar_loc_kind -> bool ->
    Zarith_shim.z option -> Zarith_shim.z option -> memvar_cmp_action **)

let memvar_loc_compare op k1 k2 same_var o1 o2 =
  match k1 with
  | MLK_Loc ->
    (match k2 with
     | MLK_Ref -> memvar_distinct_action op
     | _ -> MCA_DelegateLoc)
  | MLK_Ref ->
    (match k2 with
     | MLK_Ref ->
       if same_var
       then memvar_same_ref_action op
       else memvar_distinct_action op
     | _ -> memvar_distinct_action op)
  | MLK_Val ->
    (match k2 with
     | MLK_Loc -> MCA_DelegateLoc
     | MLK_Ref -> memvar_distinct_action op
     | MLK_Val ->
       if same_var
       then (match o1 with
             | Some z1 ->
               (match o2 with
                | Some z2 -> MCA_Const (memvar_cmp_const op z1 z2)
                | None -> MCA_CmpOffset)
             | None -> MCA_CmpOffset)
       else memvar_distinct_action op)

(** val memvar_cref_initialized : bool -> bool **)

let memvar_cref_initialized sinit_p =
  sinit_p

(** val memvar_valid_base : bool -> bool -> bool -> bool **)

let memvar_valid_base is_const for_write allocated =
  (&&) allocated (negb ((&&) is_const for_write))

(** val typed_cast_sound : chunk_kind -> chunk_kind -> bool **)

let typed_cast_sound =
  chunk_eqb

(** val api_qed_consequence : qbool -> qbool -> qbool **)

let api_qed_consequence =
  qed_consequence

(** val api_qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool **)

let api_qed_eq_acst_aset =
  qed_eq_acst_aset

(** val api_qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr **)

let api_qed_subst_arr =
  qed_subst_arr

(** val api_cmath_pow_simp :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_cmath_pow_simp =
  cmath_pow_simp_opt

(** val api_cmath_pow_simp_q :
    bool -> 'a1 -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> 'a1 option **)

let api_cmath_pow_simp_q =
  cmath_pow_simp_q

(** val api_smp_cmp_with_lsl :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_cmp_with_lsl =
  smp_cmp_with_lsl

(** val api_smp_bitk_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_bitk_lsr =
  smp_bitk_lsr

(** val api_smp_bitk_lsl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option **)

let api_smp_bitk_lsl =
  smp_bitk_lsl

(** val api_smp_bitk_power2 :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_bitk_power2 =
  smp_bitk_power2

(** val api_smp_eq_with_lsl_cst :
    sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_smp_eq_with_lsl_cst =
  smp_eq_with_lsl_cst

(** val api_smp_shift_lsl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_shift_lsl =
  smp_shift_lsl_safe

(** val api_smp_shift_lsr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_smp_shift_lsr =
  smp_shift_lsr_safe

(** val api_smp_cmp_with_lsl_dispatch : lsl_cmp_input -> lsl_cmp_action **)

let api_smp_cmp_with_lsl_dispatch =
  smp_cmp_with_lsl_dispatch

(** val api_smp_bitk_dispatch :
    bool -> Zarith_shim.z option -> bitk_head -> bitk_action **)

let api_smp_bitk_dispatch =
  smp_bitk_dispatch

(** val api_f32_is_neg_zero : Zarith_shim.z -> bool **)

let api_f32_is_neg_zero b =
  f32_is_neg_zero (f32_of_bits b)

(** val api_f32_round_of_real : Zarith_shim.z -> Zarith_shim.z option **)

let api_f32_round_of_real a =
  match cfloat_round_of_real_f32 (f32_of_bits a) with
  | Some r -> Some (bits_of_f32 r)
  | None -> None

(** val api_f32_to_bool : Zarith_shim.z -> bool **)

let api_f32_to_bool a =
  cfloat_f32_to_bool (f32_of_bits a)

(** val api_valid_obj : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool **)

let api_valid_obj alloc_sz p n0 =
  valid_obj (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else alloc_sz) p n0

(** val api_addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr **)

let api_addr_of_int_trunc =
  addr_of_int_trunc

(** val api_int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z **)

let api_int_of_addr_trunc =
  int_of_addr_trunc

(** val api_chunk_rank : chunk_kind -> Zarith_shim.z **)

let api_chunk_rank =
  chunk_rank

(** val api_layout_fits_typed :
    Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
    bool **)

let api_layout_fits_typed =
  layout_fits_typed

(** val api_memvar_range_check_2d :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_memvar_range_check_2d =
  memvar_range_check_2d

(** val api_memvar_loc_lt :
    bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res **)

let api_memvar_loc_lt =
  memvar_loc_lt

(** val api_memvar_cref_init : bool -> bool **)

let api_memvar_cref_init =
  memvar_cref_initialized

(** val api_memvar_valid_base : bool -> bool -> bool -> bool **)

let api_memvar_valid_base =
  memvar_valid_base

(** val api_typed_cast_sound : chunk_kind -> chunk_kind -> bool **)

let api_typed_cast_sound =
  typed_cast_sound

(** val api_memvar_loc_compare :
    memvar_cmp_op -> memvar_loc_kind -> memvar_loc_kind -> bool ->
    Zarith_shim.z option -> Zarith_shim.z option -> memvar_cmp_action **)

let api_memvar_loc_compare =
  memvar_loc_compare
