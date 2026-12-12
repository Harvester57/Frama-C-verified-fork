
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

type ('a, 'b) sum =
| Inl of 'a
| Inr of 'b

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

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n
 end

module Coq_Pos =
 struct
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

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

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

type ikind =
| IBool
| IChar of bool
| IInt of Zarith_shim.z * bool

type fkind =
| FFloat
| FDouble

type quals = { q_const : bool; q_volatile : bool }

(** val quals_none : quals **)

let quals_none =
  { q_const = false; q_volatile = false }

(** val quals_const : quals **)

let quals_const =
  { q_const = true; q_volatile = false }

(** val quals_eqb : quals -> quals -> bool **)

let quals_eqb q1 q2 =
  (&&) (eqb q1.q_const q2.q_const) (eqb q1.q_volatile q2.q_volatile)

(** val quals_join : quals -> quals -> quals **)

let quals_join q1 q2 =
  { q_const = ((||) q1.q_const q2.q_const); q_volatile =
    ((||) q1.q_volatile q2.q_volatile) }

type ctyp =
| CTInt of ikind * quals
| CTFloat of fkind * quals
| CTPtr of Zarith_shim.z * quals
| CTComp of Zarith_shim.z * quals
| CTNamed of Zarith_shim.z * ctyp * quals
| CTFun of Zarith_shim.z * Zarith_shim.z * bool
| CTVoid

(** val ikind_eqb : ikind -> ikind -> bool **)

let ikind_eqb a b =
  match a with
  | IBool -> (match b with
              | IBool -> true
              | _ -> false)
  | IChar s1 -> (match b with
                 | IChar s2 -> eqb s1 s2
                 | _ -> false)
  | IInt (b1, s1) ->
    (match b with
     | IInt (b2, s2) -> (&&) (Zarith_shim.z_eqb b1 b2) (eqb s1 s2)
     | _ -> false)

(** val fkind_eqb : fkind -> fkind -> bool **)

let fkind_eqb a b =
  match a with
  | FFloat -> (match b with
               | FFloat -> true
               | FDouble -> false)
  | FDouble -> (match b with
                | FFloat -> false
                | FDouble -> true)

(** val ctyp_eqb : ctyp -> ctyp -> bool **)

let rec ctyp_eqb t1 t2 =
  match t1 with
  | CTInt (ik1, q1) ->
    (match t2 with
     | CTInt (ik2, q2) -> (&&) (ikind_eqb ik1 ik2) (quals_eqb q1 q2)
     | _ -> false)
  | CTFloat (fk1, q1) ->
    (match t2 with
     | CTFloat (fk2, q2) -> (&&) (fkind_eqb fk1 fk2) (quals_eqb q1 q2)
     | _ -> false)
  | CTPtr (a1, q1) ->
    (match t2 with
     | CTPtr (a2, q2) -> (&&) (Zarith_shim.z_eqb a1 a2) (quals_eqb q1 q2)
     | _ -> false)
  | CTComp (c1, q1) ->
    (match t2 with
     | CTComp (c2, q2) -> (&&) (Zarith_shim.z_eqb c1 c2) (quals_eqb q1 q2)
     | _ -> false)
  | CTNamed (id1, i1, q1) ->
    (match t2 with
     | CTNamed (id2, i2, q2) ->
       (&&) ((&&) (Zarith_shim.z_eqb id1 id2) (ctyp_eqb i1 i2))
         (quals_eqb q1 q2)
     | _ -> false)
  | CTFun (r1, n1, v1) ->
    (match t2 with
     | CTFun (r2, n2, v2) ->
       (&&) ((&&) (Zarith_shim.z_eqb r1 r2) (Zarith_shim.z_eqb n1 n2))
         (eqb v1 v2)
     | _ -> false)
  | CTVoid -> (match t2 with
               | CTVoid -> true
               | _ -> false)

(** val add_quals : quals -> ctyp -> ctyp **)

let add_quals q = function
| CTInt (ik, q0) -> CTInt (ik, (quals_join q q0))
| CTFloat (fk, q0) -> CTFloat (fk, (quals_join q q0))
| CTPtr (a, q0) -> CTPtr (a, (quals_join q q0))
| CTComp (c, q0) -> CTComp (c, (quals_join q q0))
| CTNamed (id, inner, q0) -> CTNamed (id, inner, (quals_join q q0))
| x -> x

(** val unroll_typ : ctyp -> ctyp **)

let rec unroll_typ t = match t with
| CTNamed (_, inner, q) -> add_quals q (unroll_typ inner)
| _ -> t

(** val remove_qualifiers : ctyp -> ctyp **)

let remove_qualifiers = function
| CTInt (ik, _) -> CTInt (ik, quals_none)
| CTFloat (fk, _) -> CTFloat (fk, quals_none)
| CTPtr (a, _) -> CTPtr (a, quals_none)
| CTComp (c, _) -> CTComp (c, quals_none)
| CTNamed (id, inner, _) -> CTNamed (id, inner, quals_none)
| x -> x

(** val is_float_typ : ctyp -> bool **)

let is_float_typ t =
  match unroll_typ t with
  | CTFloat (_, _) -> true
  | _ -> false

(** val c_int_typ : ctyp **)

let c_int_typ =
  CTInt ((IInt ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))), true)),
    quals_none)

(** val c_float_typ : ctyp **)

let c_float_typ =
  CTFloat (FFloat, quals_none)

(** val c_double_typ : ctyp **)

let c_double_typ =
  CTFloat (FDouble, quals_none)

type eva_rel =
| RLe
| RNe
| REq
| RGt
| RLt
| RGe

(** val invert_relation : eva_rel -> eva_rel **)

let invert_relation = function
| RLe -> RGt
| RNe -> REq
| REq -> RNe
| RGt -> RLe
| RLt -> RGe
| RGe -> RLt

(** val is_order_rel : eva_rel -> bool **)

let is_order_rel = function
| RNe -> false
| REq -> false
| _ -> true

type eva_binop =
| BPlusA
| BMinusA
| BMult
| BRel of eva_rel
| BLAnd
| BLOr

type eva_unop =
| UNeg
| ULNot

type eva_const =
| ECInt of Zarith_shim.z * ikind
| ECFloat32 of Zarith_shim.z
| ECFloat64 of Zarith_shim.z

type field_desc = { fd_id : Zarith_shim.z; fd_comp : Zarith_shim.z;
                    fd_typ : ctyp }

type eva_lval =
| LVVar of Zarith_shim.z * ctyp
| LVField of eva_lval * field_desc

(** val lval_typ : eva_lval -> ctyp **)

let lval_typ = function
| LVVar (_, t) -> t
| LVField (_, fd) -> fd.fd_typ

(** val field_belongs_upstream : field_desc -> ctyp -> bool **)

let field_belongs_upstream fd = function
| CTComp (cid, _) -> Zarith_shim.z_eqb cid fd.fd_comp
| _ -> false

(** val build_field_upstream : eva_lval -> field_desc -> eva_lval option **)

let build_field_upstream lv fd =
  if field_belongs_upstream fd (lval_typ lv)
  then Some (LVField (lv, fd))
  else None

(** val field_belongs : field_desc -> ctyp -> bool **)

let field_belongs fd t =
  match unroll_typ t with
  | CTComp (cid, _) -> Zarith_shim.z_eqb cid fd.fd_comp
  | _ -> false

(** val build_field : eva_lval -> field_desc -> eva_lval option **)

let build_field lv fd =
  if field_belongs fd (lval_typ lv) then Some (LVField (lv, fd)) else None

type eva_exp_node =
| ENConst of eva_const
| ENLval of eva_lval
| ENUnOp of eva_unop * eva_exp * ctyp
| ENBinOp of eva_binop * eva_exp * eva_exp * ctyp
| ENCast of ctyp * eva_exp
| ENAddrOf of eva_lval
and eva_exp =
| Mk_eva_exp of eva_exp_node * ctyp

(** val exp_node : eva_exp -> eva_exp_node **)

let exp_node = function
| Mk_eva_exp (n, _) -> n

(** val exp_typ : eva_exp -> ctyp **)

let exp_typ = function
| Mk_eva_exp (_, t) -> t

(** val type_of_exp_node : eva_exp_node -> ctyp **)

let type_of_exp_node = function
| ENConst c ->
  (match c with
   | ECInt (_, ik) -> CTInt (ik, quals_none)
   | ECFloat32 _ -> c_float_typ
   | ECFloat64 _ -> c_double_typ)
| ENLval lv -> remove_qualifiers (lval_typ lv)
| ENUnOp (_, _, t) -> t
| ENBinOp (_, _, _, t) -> t
| ENCast (dst, _) -> dst
| ENAddrOf _ -> CTPtr (Zarith_shim.z_one, quals_none)

(** val mk_exp : eva_exp_node -> eva_exp **)

let mk_exp n =
  Mk_eva_exp (n, (type_of_exp_node n))

(** val build_lval_upstream : eva_lval -> eva_exp **)

let build_lval_upstream lv =
  Mk_eva_exp ((ENLval lv), (lval_typ lv))

(** val build_lval : eva_lval -> eva_exp **)

let build_lval lv =
  mk_exp (ENLval lv)

type fclass =
| FNaN
| FReal of Zarith_shim.z

(** val eval_float_rel : eva_rel -> fclass -> fclass -> bool **)

let eval_float_rel r x y =
  match x with
  | FNaN -> (match r with
             | RNe -> true
             | _ -> false)
  | FReal a ->
    (match y with
     | FNaN -> (match r with
                | RNe -> true
                | _ -> false)
     | FReal b ->
       (match r with
        | RLe -> Zarith_shim.z_leb a b
        | RNe -> negb (Zarith_shim.z_eqb a b)
        | REq -> Zarith_shim.z_eqb a b
        | RGt -> Zarith_shim.z_ltb b a
        | RLt -> Zarith_shim.z_ltb a b
        | RGe -> Zarith_shim.z_leb b a))

(** val zero_const_for : ctyp -> eva_exp **)

let zero_const_for t =
  match unroll_typ t with
  | CTFloat (fk, _) ->
    (match fk with
     | FFloat -> mk_exp (ENConst (ECFloat32 Zarith_shim.z_zero))
     | FDouble -> mk_exp (ENConst (ECFloat64 Zarith_shim.z_zero)))
  | _ ->
    mk_exp (ENConst (ECInt (Zarith_shim.z_zero, (IInt ((Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))), true)))))

(** val normalize_condition_upstream : eva_exp -> bool -> eva_exp **)

let rec normalize_condition_upstream e positive0 =
  match exp_node e with
  | ENUnOp (op, inner, _) ->
    (match op with
     | UNeg ->
       let op0 = if positive0 then RNe else REq in
       mk_exp (ENBinOp ((BRel op0), e, (zero_const_for (exp_typ e)),
         c_int_typ))
     | ULNot -> normalize_condition_upstream inner (negb positive0))
  | ENBinOp (op, e1, e2, typ) ->
    (match op with
     | BRel r ->
       if positive0
       then e
       else mk_exp (ENBinOp ((BRel (invert_relation r)), e1, e2, typ))
     | _ ->
       let op0 = if positive0 then RNe else REq in
       mk_exp (ENBinOp ((BRel op0), e, (zero_const_for (exp_typ e)),
         c_int_typ)))
  | _ ->
    let op = if positive0 then RNe else REq in
    mk_exp (ENBinOp ((BRel op), e, (zero_const_for (exp_typ e)), c_int_typ))

(** val normalize_condition : eva_exp -> bool -> eva_exp **)

let rec normalize_condition e positive0 =
  match exp_node e with
  | ENUnOp (op, inner, _) ->
    (match op with
     | UNeg ->
       let op0 = if positive0 then RNe else REq in
       mk_exp (ENBinOp ((BRel op0), e, (zero_const_for (exp_typ e)),
         c_int_typ))
     | ULNot -> normalize_condition inner (negb positive0))
  | ENBinOp (op, e1, e2, typ) ->
    (match op with
     | BRel r ->
       if positive0
       then e
       else if (&&) (is_float_typ (exp_typ e1)) (is_order_rel r)
            then mk_exp (ENBinOp ((BRel REq), e,
                   (mk_exp (ENConst (ECInt (Zarith_shim.z_zero, (IInt
                     ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one))))), true)))))),
                   c_int_typ))
            else mk_exp (ENBinOp ((BRel (invert_relation r)), e1, e2, typ))
     | _ ->
       let op0 = if positive0 then RNe else REq in
       mk_exp (ENBinOp ((BRel op0), e, (zero_const_for (exp_typ e)),
         c_int_typ)))
  | _ ->
    let op = if positive0 then RNe else REq in
    mk_exp (ENBinOp ((BRel op), e, (zero_const_for (exp_typ e)), c_int_typ))

(** val eval_fcond : (Zarith_shim.z -> fclass) -> eva_exp -> bool option **)

let rec eval_fcond env e =
  match exp_node e with
  | ENConst c ->
    (match c with
     | ECInt (v, _) -> Some (negb (Zarith_shim.z_eqb v Zarith_shim.z_zero))
     | _ -> None)
  | ENUnOp (op, inner, _) ->
    (match op with
     | UNeg -> None
     | ULNot ->
       (match eval_fcond env inner with
        | Some b -> Some (negb b)
        | None -> None))
  | ENBinOp (op, e1, e2, _) ->
    (match op with
     | BRel r ->
       (match exp_node e1 with
        | ENConst _ ->
          (match exp_node e2 with
           | ENConst c0 ->
             (match c0 with
              | ECInt (v, _) ->
                (Zarith_shim.z_case
                   (fun _ ->
                   match eval_fcond env e1 with
                   | Some b ->
                     (match r with
                      | RNe -> Some b
                      | REq -> Some (negb b)
                      | _ -> None)
                   | None -> None)
                   (fun _ -> None)
                   (fun _ -> None)
                   v)
              | _ -> None)
           | _ -> None)
        | ENLval lv ->
          (match lv with
           | LVVar (v1, _) ->
             (match exp_node e2 with
              | ENConst c ->
                (match c with
                 | ECInt (v, _) ->
                   (Zarith_shim.z_case
                      (fun _ ->
                      match eval_fcond env e1 with
                      | Some b ->
                        (match r with
                         | RNe -> Some b
                         | REq -> Some (negb b)
                         | _ -> None)
                      | None -> None)
                      (fun _ -> None)
                      (fun _ -> None)
                      v)
                 | _ -> None)
              | ENLval lv0 ->
                (match lv0 with
                 | LVVar (v2, _) -> Some (eval_float_rel r (env v1) (env v2))
                 | LVField (_, _) -> None)
              | _ -> None)
           | LVField (_, _) ->
             (match exp_node e2 with
              | ENConst c ->
                (match c with
                 | ECInt (v, _) ->
                   (Zarith_shim.z_case
                      (fun _ ->
                      match eval_fcond env e1 with
                      | Some b ->
                        (match r with
                         | RNe -> Some b
                         | REq -> Some (negb b)
                         | _ -> None)
                      | None -> None)
                      (fun _ -> None)
                      (fun _ -> None)
                      v)
                 | _ -> None)
              | _ -> None))
        | _ ->
          (match exp_node e2 with
           | ENConst c ->
             (match c with
              | ECInt (v, _) ->
                (Zarith_shim.z_case
                   (fun _ ->
                   match eval_fcond env e1 with
                   | Some b ->
                     (match r with
                      | RNe -> Some b
                      | REq -> Some (negb b)
                      | _ -> None)
                   | None -> None)
                   (fun _ -> None)
                   (fun _ -> None)
                   v)
              | _ -> None)
           | _ -> None))
     | _ -> None)
  | _ -> None

(** val shift_round_even : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let shift_round_even n shift =
  if Zarith_shim.z_leb shift Zarith_shim.z_zero
  then n
  else let q = Zarith_shim.z_shiftr n shift in
       let rem = Zarith_shim.z_sub n (Zarith_shim.z_shiftl q shift) in
       let half =
         Zarith_shim.z_shiftl Zarith_shim.z_one
           (Zarith_shim.z_sub shift Zarith_shim.z_one)
       in
       let q' =
         if Zarith_shim.z_ltb half rem
         then Zarith_shim.z_add q Zarith_shim.z_one
         else if Zarith_shim.z_eqb rem half
              then if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
                        q
                   then Zarith_shim.z_add q Zarith_shim.z_one
                   else q
              else q
       in
       Zarith_shim.z_shiftl q' shift

(** val round_to_prec : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_to_prec prec n =
  if Zarith_shim.z_leb n Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else let msb = Zarith_shim.z_log2 n in
       shift_round_even n
         (Zarith_shim.z_sub (Zarith_shim.z_add msb Zarith_shim.z_one) prec)

(** val int_to_f32_single : Zarith_shim.z -> Zarith_shim.z **)

let int_to_f32_single n =
  round_to_prec (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) n

(** val int_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z **)

let int_to_f32_double_upstream n =
  round_to_prec (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))
    (round_to_prec (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))) n)

(** val to_integer : eva_exp -> Zarith_shim.z option **)

let rec to_integer e =
  match exp_node e with
  | ENConst c -> (match c with
                  | ECInt (v, _) -> Some v
                  | _ -> None)
  | ENCast (_, inner) -> to_integer inner
  | _ -> None

(** val const_zero : eva_exp **)

let const_zero =
  mk_exp (ENConst (ECInt (Zarith_shim.z_zero, (IInt ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))), true)))))

(** val const_one : eva_exp **)

let const_one =
  mk_exp (ENConst (ECInt (Zarith_shim.z_one, (IInt ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))), true)))))

(** val const_fold_land_lor_upstream :
    eva_binop -> eva_exp -> eva_exp -> eva_exp **)

let const_fold_land_lor_upstream op e1 e2 =
  match op with
  | BLAnd ->
    (match to_integer e1 with
     | Some v1 ->
       if Zarith_shim.z_eqb v1 Zarith_shim.z_zero then const_zero else e2
     | None ->
       (match to_integer e2 with
        | Some v2 ->
          if Zarith_shim.z_eqb v2 Zarith_shim.z_zero then const_zero else e1
        | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ))))
  | BLOr ->
    (match to_integer e1 with
     | Some v1 ->
       if negb (Zarith_shim.z_eqb v1 Zarith_shim.z_zero)
       then const_one
       else e2
     | None ->
       (match to_integer e2 with
        | Some v2 ->
          if negb (Zarith_shim.z_eqb v2 Zarith_shim.z_zero)
          then const_one
          else e1
        | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ))))
  | _ -> mk_exp (ENBinOp (op, e1, e2, c_int_typ))

(** val const_fold_land_lor : eva_binop -> eva_exp -> eva_exp -> eva_exp **)

let const_fold_land_lor op e1 e2 =
  match op with
  | BLAnd ->
    (match to_integer e1 with
     | Some v1 ->
       (match to_integer e2 with
        | Some v2 ->
          if (&&) (negb (Zarith_shim.z_eqb v1 Zarith_shim.z_zero))
               (negb (Zarith_shim.z_eqb v2 Zarith_shim.z_zero))
          then const_one
          else const_zero
        | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ)))
     | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ)))
  | BLOr ->
    (match to_integer e1 with
     | Some v1 ->
       (match to_integer e2 with
        | Some v2 ->
          if (||) (negb (Zarith_shim.z_eqb v1 Zarith_shim.z_zero))
               (negb (Zarith_shim.z_eqb v2 Zarith_shim.z_zero))
          then const_one
          else const_zero
        | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ)))
     | None -> mk_exp (ENBinOp (op, e1, e2, c_int_typ)))
  | _ -> mk_exp (ENBinOp (op, e1, e2, c_int_typ))

type vertex_info =
| VLoopHead of Zarith_shim.z
| VNoneInfo

type vertex = { v_key : Zarith_shim.z; v_start_of : Zarith_shim.z option;
                v_info : vertex_info; v_wto_index : Zarith_shim.z list }

(** val wto_priority_upstream : vertex -> Zarith_shim.z **)

let wto_priority_upstream v =
  match v.v_info with
  | VLoopHead _ -> Zarith_shim.z_one
  | VNoneInfo ->
    (match v.v_start_of with
     | Some _ -> Zarith_shim.z_one
     | None -> Zarith_shim.z_zero)

(** val wto_priority : vertex -> Zarith_shim.z **)

let wto_priority v =
  match v.v_info with
  | VLoopHead _ -> (Zarith_shim.z_2p Zarith_shim.z_one)
  | VNoneInfo ->
    (match v.v_start_of with
     | Some _ -> Zarith_shim.z_one
     | None -> Zarith_shim.z_zero)

(** val loop_stmt : vertex -> Zarith_shim.z option **)

let loop_stmt head =
  match head.v_info with
  | VLoopHead sid -> Some sid
  | VNoneInfo -> head.v_start_of

(** val is_wto_head : vertex -> bool **)

let is_wto_head v =
  match v.v_wto_index with
  | [] -> false
  | h :: _ -> Zarith_shim.z_eqb h v.v_key

(** val is_back_edge : vertex -> vertex -> bool **)

let is_back_edge src dst =
  (&&) (is_wto_head dst)
    (existsb (Zarith_shim.z_eqb dst.v_key) src.v_wto_index)

(** val strip_common_prefix :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z
    list * Zarith_shim.z list **)

let rec strip_common_prefix l1 l2 =
  match l1 with
  | [] -> (l1, l2)
  | x :: xs ->
    (match l2 with
     | [] -> (l1, l2)
     | y :: ys ->
       if Zarith_shim.z_eqb x y then strip_common_prefix xs ys else (l1, l2))

(** val wto_index_diff :
    vertex -> vertex -> Zarith_shim.z list * Zarith_shim.z list **)

let wto_index_diff v1 v2 =
  let (left_outer, entered_outer) =
    strip_common_prefix (rev v1.v_wto_index) (rev v2.v_wto_index)
  in
  ((rev left_outer), entered_outer)

type integer_range = { i_bits : Zarith_shim.z; i_signed : bool }

(** val range_eqb : integer_range -> integer_range -> bool **)

let range_eqb r1 r2 =
  (&&) (Zarith_shim.z_eqb r1.i_bits r2.i_bits) (eqb r1.i_signed r2.i_signed)

(** val range_lower_bound_opt : integer_range -> Zarith_shim.z option **)

let range_lower_bound_opt r =
  if Zarith_shim.z_leb r.i_bits Zarith_shim.z_zero
  then None
  else if r.i_signed
       then Some
              (Zarith_shim.z_opp
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                  (Zarith_shim.z_sub r.i_bits Zarith_shim.z_one)))
       else Some Zarith_shim.z_zero

(** val range_upper_bound_opt : integer_range -> Zarith_shim.z option **)

let range_upper_bound_opt r =
  if Zarith_shim.z_leb r.i_bits Zarith_shim.z_zero
  then None
  else if r.i_signed
       then Some
              (Zarith_shim.z_sub
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                  (Zarith_shim.z_sub r.i_bits Zarith_shim.z_one))
                Zarith_shim.z_one)
       else Some
              (Zarith_shim.z_sub
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                  r.i_bits)
                Zarith_shim.z_one)

(** val ik_attrs_range_upstream :
    ikind -> Zarith_shim.z option -> integer_range **)

let ik_attrs_range_upstream ik bf_size =
  let bits =
    match bf_size with
    | Some sz -> sz
    | None ->
      (match ik with
       | IInt (b, _) -> b
       | _ ->
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))
  in
  let sgn = match ik with
            | IBool -> false
            | IChar s -> s
            | IInt (_, s) -> s in
  { i_bits = bits; i_signed = sgn }

(** val ik_base_bits : ikind -> Zarith_shim.z **)

let ik_base_bits = function
| IBool -> Zarith_shim.z_one
| IChar _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| IInt (b, _) -> Zarith_shim.z_max Zarith_shim.z_one b

(** val ik_signed : ikind -> bool **)

let ik_signed = function
| IBool -> false
| IChar s -> s
| IInt (_, s) -> s

(** val ik_attrs_range :
    ikind -> Zarith_shim.z option -> integer_range option **)

let ik_attrs_range ik bf_size =
  let base = ik_base_bits ik in
  (match bf_size with
   | Some sz ->
     if (&&) (Zarith_shim.z_leb Zarith_shim.z_one sz)
          (Zarith_shim.z_leb sz base)
     then Some { i_bits = sz; i_signed = (ik_signed ik) }
     else None
   | None -> Some { i_bits = base; i_signed = (ik_signed ik) })

(** val range_inclusion : integer_range -> integer_range -> bool **)

let range_inclusion r1 r2 =
  if r1.i_signed
  then if r2.i_signed then Zarith_shim.z_leb r1.i_bits r2.i_bits else false
  else if r2.i_signed
       then Zarith_shim.z_ltb r1.i_bits r2.i_bits
       else Zarith_shim.z_leb r1.i_bits r2.i_bits

type scalar_typ =
| TSInt of integer_range
| TSPtr of integer_range * Zarith_shim.z
| TSFloat of fkind

(** val ptr_range_64 : integer_range **)

let ptr_range_64 =
  { i_bits = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))); i_signed = false }

(** val classify_as_scalar : ctyp -> scalar_typ option **)

let classify_as_scalar t =
  match unroll_typ t with
  | CTInt (ik, _) ->
    (match ik_attrs_range ik None with
     | Some r -> Some (TSInt r)
     | None -> None)
  | CTFloat (fk, _) -> Some (TSFloat fk)
  | CTPtr (al, _) ->
    Some (TSPtr (ptr_range_64, (Zarith_shim.z_max Zarith_shim.z_one al)))
  | _ -> None

(** val need_cast_upstream : ctyp -> ctyp -> bool **)

let need_cast_upstream dst src =
  match classify_as_scalar dst with
  | Some s ->
    (match s with
     | TSInt r1 ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSInt r2 -> negb (range_eqb r1 r2)
           | TSPtr (r2, _) -> negb (range_eqb r1 r2)
           | TSFloat _ -> true)
        | None -> true)
     | TSPtr (r1, _) ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSInt r2 -> negb (range_eqb r1 r2)
           | TSPtr (r2, _) -> negb (range_eqb r1 r2)
           | TSFloat _ -> true)
        | None -> true)
     | TSFloat f1 ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSFloat f2 -> negb (fkind_eqb f1 f2)
           | _ -> true)
        | None -> true))
  | None ->
    (match classify_as_scalar src with
     | Some _ -> true
     | None -> negb (ctyp_eqb dst src))

(** val need_cast : ctyp -> ctyp -> bool **)

let need_cast dst src =
  match classify_as_scalar dst with
  | Some s ->
    (match s with
     | TSInt r1 ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSInt r2 -> negb (range_eqb r1 r2)
           | _ -> true)
        | None -> true)
     | TSPtr (r1, al1) ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSPtr (r2, al2) ->
             negb
               ((&&) (range_eqb r1 r2)
                 (Zarith_shim.z_eqb (Zarith_shim.z_fmod al2 al1)
                   Zarith_shim.z_zero))
           | _ -> true)
        | None -> true)
     | TSFloat f1 ->
       (match classify_as_scalar src with
        | Some s0 ->
          (match s0 with
           | TSFloat f2 -> negb (fkind_eqb f1 f2)
           | _ -> true)
        | None -> true))
  | None ->
    (match classify_as_scalar src with
     | Some _ -> true
     | None -> negb (ctyp_eqb dst src))

(** val refine_fun_ptr : ctyp -> Zarith_shim.z -> ctyp option **)

let refine_fun_ptr t arg_count =
  match unroll_typ t with
  | CTFun (r, n, v) ->
    Some (CTFun (r,
      (if Zarith_shim.z_ltb n Zarith_shim.z_zero then arg_count else n), v))
  | _ -> None

(** val compatible_functions :
    ctyp -> Zarith_shim.z -> (Zarith_shim.z * ctyp) list -> Zarith_shim.z list **)

let compatible_functions ptr_typ arg_count callees =
  match refine_fun_ptr ptr_typ arg_count with
  | Some c ->
    (match c with
     | CTFun (ret_p, n_p, _) ->
       flat_map (fun pat ->
         let (fid, ft) = pat in
         (match unroll_typ ft with
          | CTFun (ret_f, n_f, var_f) ->
            if (&&) (Zarith_shim.z_eqb ret_p ret_f)
                 ((||) (Zarith_shim.z_eqb n_f n_p)
                   ((&&) var_f (Zarith_shim.z_leb n_f n_p)))
            then fid :: []
            else []
          | _ -> []))
         callees
     | _ -> [])
  | None -> []

(** val insert_sorted_Z :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec insert_sorted_Z x = function
| [] -> x :: []
| y :: ys ->
  if Zarith_shim.z_ltb x y
  then x :: (y :: ys)
  else if Zarith_shim.z_eqb x y then y :: ys else y :: (insert_sorted_Z x ys)

(** val next_upper_threshold :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let rec next_upper_threshold bound = function
| [] -> None
| h :: hs ->
  if Zarith_shim.z_leb bound h then Some h else next_upper_threshold bound hs

type addr_bits_abs =
| ABTop
| ABFin of Zarith_shim.z list

(** val dynamic_bases_of_lval_upstream :
    addr_bits_abs -> Zarith_shim.z list option **)

let dynamic_bases_of_lval_upstream = function
| ABTop -> None
| ABFin bs -> Some bs

(** val dynamic_bases_of_lval : addr_bits_abs -> Zarith_shim.z list **)

let dynamic_bases_of_lval = function
| ABTop -> []
| ABFin bs -> bs

type split_term =
| STTermVar of Zarith_shim.z
| STTermStr of Zarith_shim.z
| STPred of Zarith_shim.z
| STConditionalCases

type ext_payload_upstream =
| UExtTermVar of Zarith_shim.z
| UExtTermStr of Zarith_shim.z
| UExtPred of Zarith_shim.z

(** val export_split_upstream : split_term -> ext_payload_upstream **)

let export_split_upstream = function
| STTermVar v -> UExtTermVar v
| STTermStr id -> UExtTermStr id
| STPred p -> UExtPred p
| STConditionalCases -> UExtTermStr Zarith_shim.z_zero

(** val import_split_upstream : ext_payload_upstream -> split_term **)

let import_split_upstream = function
| UExtTermVar v -> STTermVar v
| UExtTermStr id ->
  if Zarith_shim.z_eqb id Zarith_shim.z_zero
  then STConditionalCases
  else STTermStr id
| UExtPred p -> STPred p

type ext_payload =
| VExtTermVar of Zarith_shim.z
| VExtTermStr of Zarith_shim.z
| VExtPred of Zarith_shim.z
| VExtCases

(** val export_split : split_term -> ext_payload **)

let export_split = function
| STTermVar v -> VExtTermVar v
| STTermStr id -> VExtTermStr id
| STPred p -> VExtPred p
| STConditionalCases -> VExtCases

(** val import_split : ext_payload -> split_term **)

let import_split = function
| VExtTermVar v -> STTermVar v
| VExtTermStr id -> STTermStr id
| VExtPred p -> STPred p
| VExtCases -> STConditionalCases

type res_error =
| ErrBottom
| ErrTop
| ErrDisabled

type 'a response =
| RConsolidated of 'a
| RByCallstack of (Zarith_shim.z * 'a) list
| RTop
| RBottom

type 'a point_state =
| PSBottom
| PSTop
| PSVal of 'a

type 'a request =
| ReqPoint of 'a point_state * (Zarith_shim.z * 'a) list option
| ReqCvalue of bool * 'a

(** val consolidated : 'a1 point_state -> 'a1 response **)

let consolidated = function
| PSBottom -> RBottom
| PSTop -> RTop
| PSVal v -> RConsolidated v

(** val req_response : 'a1 request -> 'a1 response **)

let req_response = function
| ReqPoint (st, _) -> consolidated st
| ReqCvalue (is_bot, v) -> if is_bot then RBottom else RConsolidated v

(** val req_callstacks : 'a1 request -> Zarith_shim.z list **)

let req_callstacks = function
| ReqPoint (st, by_cs) ->
  (match st with
   | PSVal _ -> (match by_cs with
                 | Some l -> map fst l
                 | None -> [])
   | _ -> [])
| ReqCvalue (_, _) -> []

(** val res_is_empty_upstream : 'a1 request -> bool **)

let res_is_empty_upstream rq =
  match req_callstacks rq with
  | [] -> true
  | _ :: _ -> false

(** val response_is_bottom : 'a1 response -> bool **)

let response_is_bottom = function
| RByCallstack cs -> (match cs with
                      | [] -> true
                      | _ :: _ -> false)
| RBottom -> true
| _ -> false

(** val res_is_empty : 'a1 request -> bool **)

let res_is_empty rq =
  response_is_bottom (req_response rq)

(** val res_by_callstack_upstream :
    'a1 request -> (Zarith_shim.z * 'a1) list option **)

let res_by_callstack_upstream = function
| ReqPoint (st, by_cs) ->
  (match st with
   | PSVal _ -> (match by_cs with
                 | Some l -> Some l
                 | None -> Some [])
   | _ -> Some [])
| ReqCvalue (_, _) -> None

(** val res_by_callstack : 'a1 request -> (Zarith_shim.z * 'a1) list **)

let res_by_callstack = function
| ReqPoint (st, by_cs) ->
  (match st with
   | PSVal _ -> (match by_cs with
                 | Some l -> l
                 | None -> [])
   | _ -> [])
| ReqCvalue (_, _) -> []

type 'v eval_outcome =
| EBot
| EVal of 'v

(** val res_is_bottom_upstream : 'a1 eval_outcome response -> bool **)

let res_is_bottom_upstream =
  response_is_bottom

(** val outcome_is_bot : 'a1 eval_outcome -> bool **)

let outcome_is_bot = function
| EBot -> true
| EVal _ -> false

(** val res_is_bottom : 'a1 eval_outcome response -> bool **)

let res_is_bottom = function
| RConsolidated o -> outcome_is_bot o
| RByCallstack l -> forallb (fun p -> outcome_is_bot (snd p)) l
| RTop -> false
| RBottom -> true

(** val callee_upstream :
    ((Zarith_shim.z * Zarith_shim.z) list, res_error) sum -> Zarith_shim.z
    list **)

let callee_upstream = function
| Inl l -> map fst l
| Inr _ -> []

(** val callee_verified :
    Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) list, res_error) sum ->
    (Zarith_shim.z list, res_error) sum **)

let callee_verified arg_count = function
| Inl l ->
  Inl
    (flat_map (fun pat ->
      let (fid, req_args) = pat in
      if Zarith_shim.z_leb req_args arg_count then fid :: [] else []) l)
| Inr err -> Inr err

type prop_emitted =
| PETrue
| PEFalseIfReachable
| PEDontKnow

type prop_consolidated =
| PCValid
| PCValidButDead
| PCInvalid
| PCUnknown

type prop_entry = { pe_id : Zarith_shim.z; pe_status : prop_emitted;
                    pe_reachable : bool }

(** val consolidate_prop : prop_entry -> prop_consolidated **)

let consolidate_prop e =
  match e.pe_status with
  | PETrue -> if e.pe_reachable then PCValid else PCValidButDead
  | PEFalseIfReachable -> PCInvalid
  | PEDontKnow -> PCUnknown

(** val eva_results_roundtrip_upstream :
    prop_entry list -> prop_entry list **)

let eva_results_roundtrip_upstream ps =
  map (fun e -> { pe_id = e.pe_id; pe_status = e.pe_status; pe_reachable =
    true }) ps

(** val eva_results_roundtrip : prop_entry list -> prop_entry list **)

let eva_results_roundtrip ps =
  map (fun e -> { pe_id = e.pe_id; pe_status = e.pe_status; pe_reachable =
    e.pe_reachable }) ps

type kinstr =
| KGlobal
| KStmt of Zarith_shim.z

(** val kinstr_eqb : kinstr -> kinstr -> bool **)

let kinstr_eqb k1 k2 =
  match k1 with
  | KGlobal -> (match k2 with
                | KGlobal -> true
                | KStmt _ -> false)
  | KStmt s1 ->
    (match k2 with
     | KGlobal -> false
     | KStmt s2 -> Zarith_shim.z_eqb s1 s2)

type red_record = { rr_ki : kinstr; rr_pid : Zarith_shim.z }

type red_table = red_record list

(** val red_mem : kinstr -> Zarith_shim.z -> red_table -> bool **)

let red_mem ki pid tbl =
  existsb (fun r ->
    (&&) (kinstr_eqb r.rr_ki ki) (Zarith_shim.z_eqb r.rr_pid pid)) tbl

(** val red_is_red_upstream :
    Zarith_shim.z -> kinstr -> Zarith_shim.z -> red_table -> bool **)

let red_is_red_upstream _ =
  red_mem

(** val red_is_red :
    Zarith_shim.z -> kinstr -> Zarith_shim.z -> red_table -> bool **)

let red_is_red entry_stmt ki pid tbl =
  (||) (red_mem ki pid tbl)
    (match ki with
     | KGlobal -> false
     | KStmt sid ->
       if Zarith_shim.z_eqb sid entry_stmt
       then red_mem KGlobal pid tbl
       else false)

(** val add_red : kinstr -> Zarith_shim.z -> red_table -> red_table **)

let add_red ki pid tbl =
  { rr_ki = ki; rr_pid = pid } :: tbl

type byte_cell = Zarith_shim.z option

type struct_elem = byte_cell list

(** val find_conflate_bottom : struct_elem -> Zarith_shim.z list option **)

let rec find_conflate_bottom = function
| [] -> Some []
| b :: rest ->
  (match b with
   | Some v ->
     (match find_conflate_bottom rest with
      | Some vs -> Some (v :: vs)
      | None -> None)
   | None -> None)

(** val find_aggregate_vals : struct_elem -> Zarith_shim.z list **)

let rec find_aggregate_vals = function
| [] -> []
| b :: rest ->
  (match b with
   | Some v -> v :: (find_aggregate_vals rest)
   | None -> find_aggregate_vals rest)

(** val list_intersects : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let list_intersects a b =
  existsb (fun x -> existsb (Zarith_shim.z_eqb x) b) a

(** val backward_location_upstream :
    bool -> (Zarith_shim.z * struct_elem) list -> Zarith_shim.z list ->
    Zarith_shim.z list **)

let backward_location_upstream _ elems target_vals =
  flat_map (fun pat ->
    let (idx, cells) = pat in
    (match find_conflate_bottom cells with
     | Some vs -> if list_intersects vs target_vals then idx :: [] else []
     | None -> []))
    elems

(** val backward_location :
    bool -> (Zarith_shim.z * struct_elem) list -> Zarith_shim.z list ->
    Zarith_shim.z list **)

let backward_location is_scalar elems target_vals =
  flat_map (fun pat ->
    let (idx, cells) = pat in
    let vs_opt =
      if is_scalar
      then find_conflate_bottom cells
      else Some (find_aggregate_vals cells)
    in
    (match vs_opt with
     | Some vs -> if list_intersects vs target_vals then idx :: [] else []
     | None -> []))
    elems

type builtin_sig = { bs_ret_id : Zarith_shim.z; bs_arity : Zarith_shim.z;
                     bs_variadic : bool }

(** val inconsistent_builtin_typ_upstream :
    ctyp -> builtin_sig -> bool option **)

let inconsistent_builtin_typ_upstream fn_typ expected =
  match fn_typ with
  | CTFun (ret_id, arity, _) ->
    Some
      (negb
        ((&&) (Zarith_shim.z_eqb ret_id expected.bs_ret_id)
          (Zarith_shim.z_eqb arity expected.bs_arity)))
  | _ -> None

(** val inconsistent_builtin_typ : ctyp -> builtin_sig -> bool **)

let inconsistent_builtin_typ fn_typ expected =
  match unroll_typ fn_typ with
  | CTFun (ret_id, arity, is_var) ->
    negb
      ((&&)
        ((&&) (Zarith_shim.z_eqb ret_id expected.bs_ret_id)
          (Zarith_shim.z_eqb arity expected.bs_arity))
        (eqb is_var expected.bs_variadic))
  | _ -> true

type 'a dispatch_outcome =
| DOk of 'a
| DAbortInvalidArgs of Zarith_shim.z * Zarith_shim.z

(** val dispatch_args_upstream :
    Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
    Zarith_shim.z list dispatch_outcome **)

let dispatch_args_upstream expected_arity is_variadic formal_args rest_args =
  let all = app formal_args rest_args in
  let found =
    (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
      (length all)
  in
  if (||) is_variadic (Zarith_shim.z_eqb found expected_arity)
  then DOk all
  else DAbortInvalidArgs (expected_arity, found)

(** val dispatch_args :
    Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
    Zarith_shim.z list dispatch_outcome **)

let dispatch_args expected_arity is_variadic formal_args rest_args =
  let used = if is_variadic then app formal_args rest_args else formal_args in
  let found =
    (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
      (length used)
  in
  if (||) is_variadic (Zarith_shim.z_eqb found expected_arity)
  then DOk used
  else DAbortInvalidArgs (expected_arity, found)

type cval_state = { cs_reachable : bool; cs_ret_val : Zarith_shim.z option;
                    cs_clobbered : Zarith_shim.z list }

type builtin_call_result =
| BStates of cval_state list
| BResult of Zarith_shim.z list
| BFull of (Zarith_shim.z option * cval_state) list * Zarith_shim.z list

(** val process_result_upstream :
    cval_state -> builtin_call_result -> cval_state list **)

let process_result_upstream post = function
| BStates ss ->
  map (fun s -> { cs_reachable = s.cs_reachable; cs_ret_val = s.cs_ret_val;
    cs_clobbered = [] }) ss
| BResult vs ->
  map (fun v -> { cs_reachable = post.cs_reachable; cs_ret_val = (Some v);
    cs_clobbered = [] }) vs
| BFull (ps, eclob) ->
  flat_map (fun pat ->
    let (rv, s) = pat in
    if s.cs_reachable
    then { cs_reachable = true; cs_ret_val = rv; cs_clobbered =
           (app eclob s.cs_clobbered) } :: []
    else []) ps

(** val process_result :
    cval_state -> builtin_call_result -> cval_state list **)

let process_result post = function
| BStates ss -> filter (fun c -> c.cs_reachable) ss
| BResult vs ->
  if post.cs_reachable
  then map (fun v -> { cs_reachable = true; cs_ret_val = (Some v);
         cs_clobbered = post.cs_clobbered }) vs
  else []
| BFull (ps, eclob) ->
  flat_map (fun pat ->
    let (rv, s) = pat in
    if s.cs_reachable
    then { cs_reachable = true; cs_ret_val = rv; cs_clobbered =
           (app eclob s.cs_clobbered) } :: []
    else []) ps

type assert_arg =
| AABottom
| AAZero
| AAMayZero of bool
| AANonZero

type assert_verdict =
| AVTrue
| AVUnknown
| AVFalseBottom
| AVTypeError
| AVFatalCrash

(** val frama_c_assert_upstream : bool -> assert_arg -> assert_verdict **)

let frama_c_assert_upstream is_scalar = function
| AAZero -> AVFalseBottom
| AAMayZero _ -> if is_scalar then AVUnknown else AVFatalCrash
| _ -> AVTrue

(** val frama_c_assert : bool -> assert_arg -> assert_verdict **)

let frama_c_assert is_scalar arg =
  if negb is_scalar
  then AVTypeError
  else (match arg with
        | AAMayZero _ -> AVUnknown
        | AANonZero -> AVTrue
        | _ -> AVFalseBottom)

type abs_query_val =
| AQVIntRange of Zarith_shim.z * Zarith_shim.z
| AQVTopInt
| AQVFloat
| AQVPointer

(** val abstract_cardinal : abs_query_val -> Zarith_shim.z **)

let abstract_cardinal = function
| AQVIntRange (lo, hi) ->
  if Zarith_shim.z_leb lo hi
  then Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one
  else Zarith_shim.z_zero
| _ -> Zarith_shim.z_opp Zarith_shim.z_one

(** val abstract_min : abs_query_val -> Zarith_shim.z option **)

let abstract_min = function
| AQVIntRange (lo, hi) -> if Zarith_shim.z_leb lo hi then Some lo else None
| _ -> None

(** val abstract_max : abs_query_val -> Zarith_shim.z option **)

let abstract_max = function
| AQVIntRange (lo, hi) -> if Zarith_shim.z_leb lo hi then Some hi else None
| _ -> None

(** val api_rel_of_code : Zarith_shim.z -> eva_rel **)

let api_rel_of_code c =
  if Zarith_shim.z_eqb c Zarith_shim.z_zero
  then RLt
  else if Zarith_shim.z_eqb c Zarith_shim.z_one
       then RLe
       else if Zarith_shim.z_eqb c (Zarith_shim.z_2p Zarith_shim.z_one)
            then RGt
            else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1 Zarith_shim.z_one)
                 then RGe
                 else if Zarith_shim.z_eqb c (Zarith_shim.z_2p
                           (Zarith_shim.z_2p Zarith_shim.z_one))
                      then REq
                      else RNe

(** val api_rel_to_code : eva_rel -> Zarith_shim.z **)

let api_rel_to_code = function
| RLe -> Zarith_shim.z_one
| RNe -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| REq -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| RGt -> (Zarith_shim.z_2p Zarith_shim.z_one)
| RLt -> Zarith_shim.z_zero
| RGe -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val api_invert_relation : Zarith_shim.z -> Zarith_shim.z **)

let api_invert_relation code =
  api_rel_to_code (invert_relation (api_rel_of_code code))

(** val api_eval_norm_float_cond_upstream :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> bool -> Zarith_shim.z ->
    bool option **)

let api_eval_norm_float_cond_upstream rel_code positive0 x_is_nan xv y_is_nan yv =
  let r = api_rel_of_code rel_code in
  let e1 = mk_exp (ENLval (LVVar (Zarith_shim.z_one, c_double_typ))) in
  let e2 =
    mk_exp (ENLval (LVVar ((Zarith_shim.z_2p Zarith_shim.z_one),
      c_double_typ)))
  in
  let cmp = mk_exp (ENBinOp ((BRel r), e1, e2, c_int_typ)) in
  let norm = normalize_condition_upstream cmp positive0 in
  let env = fun id ->
    if Zarith_shim.z_eqb id Zarith_shim.z_one
    then if x_is_nan then FNaN else FReal xv
    else if y_is_nan then FNaN else FReal yv
  in
  eval_fcond env norm

(** val api_eval_norm_float_cond :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> bool -> Zarith_shim.z ->
    bool option **)

let api_eval_norm_float_cond rel_code positive0 x_is_nan xv y_is_nan yv =
  let r = api_rel_of_code rel_code in
  let e1 = mk_exp (ENLval (LVVar (Zarith_shim.z_one, c_double_typ))) in
  let e2 =
    mk_exp (ENLval (LVVar ((Zarith_shim.z_2p Zarith_shim.z_one),
      c_double_typ)))
  in
  let cmp = mk_exp (ENBinOp ((BRel r), e1, e2, c_int_typ)) in
  let norm = normalize_condition cmp positive0 in
  let env = fun id ->
    if Zarith_shim.z_eqb id Zarith_shim.z_one
    then if x_is_nan then FNaN else FReal xv
    else if y_is_nan then FNaN else FReal yv
  in
  eval_fcond env norm

(** val api_const_fold_land_val_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let api_const_fold_land_val_upstream v1 v2 =
  let e1 =
    mk_exp (ENConst (ECInt (v1, (IInt ((Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))), true)))))
  in
  let e2 =
    mk_exp (ENCast ((CTPtr ((Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)), quals_none)),
      (mk_exp (ENConst (ECInt (v2, (IInt ((Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))), true))))))))
  in
  let res = const_fold_land_lor_upstream BLAnd e1 e2 in
  ((match to_integer res with
    | Some v -> v
    | None -> Zarith_shim.z_opp Zarith_shim.z_one),
  (ctyp_eqb (exp_typ res) c_int_typ))

(** val api_const_fold_land_val :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool **)

let api_const_fold_land_val v1 v2 =
  let e1 =
    mk_exp (ENConst (ECInt (v1, (IInt ((Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))), true)))))
  in
  let e2 =
    mk_exp (ENCast ((CTPtr ((Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)), quals_none)),
      (mk_exp (ENConst (ECInt (v2, (IInt ((Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))), true))))))))
  in
  let res = const_fold_land_lor BLAnd e1 e2 in
  ((match to_integer res with
    | Some v -> v
    | None -> Zarith_shim.z_opp Zarith_shim.z_one),
  (ctyp_eqb (exp_typ res) c_int_typ))

(** val api_int_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_int_to_f32_double_upstream =
  int_to_f32_double_upstream

(** val api_int_to_f32_single : Zarith_shim.z -> Zarith_shim.z **)

let api_int_to_f32_single =
  int_to_f32_single

(** val api_build_field_typedef_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_build_field_typedef_upstream cid fd_cid =
  let lv = LVVar (Zarith_shim.z_one, (CTNamed ((Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))), (CTComp (cid,
    quals_none)), quals_none)))
  in
  let fd = { fd_id = Zarith_shim.z_one; fd_comp = fd_cid; fd_typ = c_int_typ }
  in
  (match build_field_upstream lv fd with
   | Some _ -> true
   | None -> false)

(** val api_build_field_typedef : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_build_field_typedef cid fd_cid =
  let lv = LVVar (Zarith_shim.z_one, (CTNamed ((Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))), (CTComp (cid,
    quals_none)), quals_none)))
  in
  let fd = { fd_id = Zarith_shim.z_one; fd_comp = fd_cid; fd_typ = c_int_typ }
  in
  (match build_field lv fd with
   | Some _ -> true
   | None -> false)

(** val api_build_lval_const_typ_match_upstream : bool **)

let api_build_lval_const_typ_match_upstream =
  let lv = LVVar (Zarith_shim.z_one, (CTInt ((IInt ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))), true)), quals_const)))
  in
  ctyp_eqb (exp_typ (build_lval_upstream lv)) (exp_typ (mk_exp (ENLval lv)))

(** val api_build_lval_const_typ_match : bool **)

let api_build_lval_const_typ_match =
  let lv = LVVar (Zarith_shim.z_one, (CTInt ((IInt ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))), true)), quals_const)))
  in
  ctyp_eqb (exp_typ (build_lval lv)) (exp_typ (mk_exp (ENLval lv)))

(** val api_wto_priority_upstream : bool -> bool -> Zarith_shim.z **)

let api_wto_priority_upstream is_loop_head has_stmt =
  let v = { v_key = Zarith_shim.z_one; v_start_of =
    (if has_stmt then Some Zarith_shim.z_one else None); v_info =
    (if is_loop_head then VLoopHead Zarith_shim.z_one else VNoneInfo);
    v_wto_index = [] }
  in
  wto_priority_upstream v

(** val api_wto_priority : bool -> bool -> Zarith_shim.z **)

let api_wto_priority is_loop_head has_stmt =
  let v = { v_key = Zarith_shim.z_one; v_start_of =
    (if has_stmt then Some Zarith_shim.z_one else None); v_info =
    (if is_loop_head then VLoopHead Zarith_shim.z_one else VNoneInfo);
    v_wto_index = [] }
  in
  wto_priority v

(** val api_is_back_edge :
    Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z list -> bool **)

let api_is_back_edge src_idx dst_key dst_idx =
  let src = { v_key = Zarith_shim.z_zero; v_start_of = None; v_info =
    VNoneInfo; v_wto_index = src_idx }
  in
  let dst = { v_key = dst_key; v_start_of = None; v_info = VNoneInfo;
    v_wto_index = dst_idx }
  in
  is_back_edge src dst

(** val api_wto_index_diff :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z
    list * Zarith_shim.z list **)

let api_wto_index_diff idx1 idx2 =
  let v1 = { v_key = Zarith_shim.z_one; v_start_of = None; v_info = VNoneInfo;
    v_wto_index = idx1 }
  in
  let v2 = { v_key = (Zarith_shim.z_2p Zarith_shim.z_one); v_start_of = None;
    v_info = VNoneInfo; v_wto_index = idx2 }
  in
  wto_index_diff v1 v2

(** val api_loop_stmt :
    bool -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option **)

let api_loop_stmt is_loop_head loop_sid start_of =
  let v = { v_key = Zarith_shim.z_one; v_start_of = start_of; v_info =
    (if is_loop_head then VLoopHead loop_sid else VNoneInfo); v_wto_index =
    [] }
  in
  loop_stmt v

(** val api_range_lower_bound_opt :
    Zarith_shim.z -> bool -> Zarith_shim.z option **)

let api_range_lower_bound_opt bits signed =
  range_lower_bound_opt { i_bits = bits; i_signed = signed }

(** val api_range_upper_bound_opt :
    Zarith_shim.z -> bool -> Zarith_shim.z option **)

let api_range_upper_bound_opt bits signed =
  range_upper_bound_opt { i_bits = bits; i_signed = signed }

(** val api_range_inclusion :
    Zarith_shim.z -> bool -> Zarith_shim.z -> bool -> bool **)

let api_range_inclusion b1 s1 b2 s2 =
  range_inclusion { i_bits = b1; i_signed = s1 } { i_bits = b2; i_signed =
    s2 }

(** val api_ik_attrs_range_upstream :
    Zarith_shim.z -> bool -> Zarith_shim.z option -> Zarith_shim.z **)

let api_ik_attrs_range_upstream base_bits signed bf =
  (ik_attrs_range_upstream (IInt (base_bits, signed)) bf).i_bits

(** val api_ik_attrs_range :
    Zarith_shim.z -> bool -> Zarith_shim.z option -> Zarith_shim.z option **)

let api_ik_attrs_range base_bits signed bf =
  match ik_attrs_range (IInt (base_bits, signed)) bf with
  | Some r -> Some r.i_bits
  | None -> None

(** val api_need_cast_ptr_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_need_cast_ptr_upstream dst_align src_align =
  need_cast_upstream (CTPtr (dst_align, quals_none)) (CTPtr (src_align,
    quals_none))

(** val api_need_cast_ptr : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_need_cast_ptr dst_align src_align =
  need_cast (CTPtr (dst_align, quals_none)) (CTPtr (src_align, quals_none))

(** val api_need_cast_ulong_to_ptr_upstream : Zarith_shim.z -> bool **)

let api_need_cast_ulong_to_ptr_upstream dst_align =
  need_cast_upstream (CTPtr (dst_align, quals_none)) (CTInt ((IInt
    ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))), false)),
    quals_none))

(** val api_need_cast_ulong_to_ptr : Zarith_shim.z -> bool **)

let api_need_cast_ulong_to_ptr dst_align =
  need_cast (CTPtr (dst_align, quals_none)) (CTInt ((IInt ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))), false)), quals_none))

(** val api_compatible_functions_nonfun_safe :
    Zarith_shim.z -> Zarith_shim.z list **)

let api_compatible_functions_nonfun_safe arg_count =
  compatible_functions CTVoid arg_count ((Zarith_shim.z_one, (CTFun
    (Zarith_shim.z_zero, Zarith_shim.z_zero, false))) :: [])

(** val api_insert_sorted_z :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_insert_sorted_z =
  insert_sorted_Z

(** val api_next_upper_threshold :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let api_next_upper_threshold =
  next_upper_threshold

(** val api_dynamic_bases_top_upstream : Zarith_shim.z list option **)

let api_dynamic_bases_top_upstream =
  dynamic_bases_of_lval_upstream ABTop

(** val api_dynamic_bases_top : Zarith_shim.z list **)

let api_dynamic_bases_top =
  dynamic_bases_of_lval ABTop

(** val api_split_roundtrip_str0_is_cases_upstream : bool **)

let api_split_roundtrip_str0_is_cases_upstream =
  match import_split_upstream
          (export_split_upstream (STTermStr Zarith_shim.z_zero)) with
  | STConditionalCases -> true
  | _ -> false

(** val api_split_roundtrip_str0_is_cases : bool **)

let api_split_roundtrip_str0_is_cases =
  match import_split (export_split (STTermStr Zarith_shim.z_zero)) with
  | STConditionalCases -> true
  | _ -> false

(** val api_res_top_is_empty_upstream : bool **)

let api_res_top_is_empty_upstream =
  res_is_empty_upstream (ReqPoint (PSTop, None))

(** val api_res_top_is_empty : bool **)

let api_res_top_is_empty =
  res_is_empty (ReqPoint (PSTop, None))

(** val api_res_cvalue_is_empty_upstream : bool **)

let api_res_cvalue_is_empty_upstream =
  res_is_empty_upstream (ReqCvalue (false, Zarith_shim.z_zero))

(** val api_res_cvalue_is_empty : bool **)

let api_res_cvalue_is_empty =
  res_is_empty (ReqCvalue (false, Zarith_shim.z_zero))

(** val api_res_by_callstack_cvalue_upstream :
    (Zarith_shim.z * Zarith_shim.z) list option **)

let api_res_by_callstack_cvalue_upstream =
  res_by_callstack_upstream (ReqCvalue (false, Zarith_shim.z_zero))

(** val api_res_by_callstack_cvalue : (Zarith_shim.z * Zarith_shim.z) list **)

let api_res_by_callstack_cvalue =
  res_by_callstack (ReqCvalue (false, Zarith_shim.z_zero))

(** val api_res_eval_bot_is_bottom_upstream : bool **)

let api_res_eval_bot_is_bottom_upstream =
  res_is_bottom_upstream (RConsolidated EBot)

(** val api_res_eval_bot_is_bottom : bool **)

let api_res_eval_bot_is_bottom =
  res_is_bottom (RConsolidated EBot)

(** val api_res_callee_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let api_res_callee_upstream fid req_args =
  callee_upstream (Inl ((fid, req_args) :: []))

(** val api_res_callee :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list
    option **)

let api_res_callee arg_count fid req_args =
  match callee_verified arg_count (Inl ((fid, req_args) :: [])) with
  | Inl l -> Some l
  | Inr _ -> None

(** val api_eva_results_preserves_dead_upstream : bool **)

let api_eva_results_preserves_dead_upstream =
  let dead = { pe_id = Zarith_shim.z_one; pe_status = PETrue; pe_reachable =
    false }
  in
  (match eva_results_roundtrip_upstream (dead :: []) with
   | [] -> false
   | e :: l ->
     (match l with
      | [] ->
        (match consolidate_prop e with
         | PCValidButDead -> true
         | _ -> false)
      | _ :: _ -> false))

(** val api_eva_results_preserves_dead : bool **)

let api_eva_results_preserves_dead =
  let dead = { pe_id = Zarith_shim.z_one; pe_status = PETrue; pe_reachable =
    false }
  in
  (match eva_results_roundtrip (dead :: []) with
   | [] -> false
   | e :: l ->
     (match l with
      | [] ->
        (match consolidate_prop e with
         | PCValidButDead -> true
         | _ -> false)
      | _ :: _ -> false))

(** val api_red_kglobal_is_red_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_red_kglobal_is_red_upstream entry pid =
  red_is_red_upstream entry (KStmt entry) pid (add_red KGlobal pid [])

(** val api_red_kglobal_is_red : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_red_kglobal_is_red entry pid =
  red_is_red entry (KStmt entry) pid (add_red KGlobal pid [])

(** val api_backward_padded_struct_upstream :
    Zarith_shim.z -> Zarith_shim.z list **)

let api_backward_padded_struct_upstream target =
  let s0 = (Some Zarith_shim.z_one) :: (None :: (None :: (None :: ((Some
    (Zarith_shim.z_2p Zarith_shim.z_one)) :: []))))
  in
  let s1 = (Some (Zarith_shim.z_2p1
    Zarith_shim.z_one)) :: (None :: (None :: (None :: ((Some (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) :: []))))
  in
  backward_location_upstream false ((Zarith_shim.z_zero,
    s0) :: ((Zarith_shim.z_one, s1) :: [])) (target :: [])

(** val api_backward_padded_struct : Zarith_shim.z -> Zarith_shim.z list **)

let api_backward_padded_struct target =
  let s0 = (Some Zarith_shim.z_one) :: (None :: (None :: (None :: ((Some
    (Zarith_shim.z_2p Zarith_shim.z_one)) :: []))))
  in
  let s1 = (Some (Zarith_shim.z_2p1
    Zarith_shim.z_one)) :: (None :: (None :: (None :: ((Some (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))) :: []))))
  in
  backward_location false ((Zarith_shim.z_zero, s0) :: ((Zarith_shim.z_one,
    s1) :: [])) (target :: [])

(** val api_inconsistent_typedef_fn_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool option **)

let api_inconsistent_typedef_fn_upstream ret arity =
  inconsistent_builtin_typ_upstream (CTNamed (Zarith_shim.z_one, (CTFun (ret,
    arity, false)), quals_none)) { bs_ret_id = ret; bs_arity = arity;
    bs_variadic = false }

(** val api_inconsistent_typedef_fn :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_inconsistent_typedef_fn ret arity =
  inconsistent_builtin_typ (CTNamed (Zarith_shim.z_one, (CTFun (ret, arity,
    false)), quals_none)) { bs_ret_id = ret; bs_arity = arity; bs_variadic =
    false }

(** val api_dispatch_extra_args_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let api_dispatch_extra_args_ok_upstream expected formals rest =
  match dispatch_args_upstream expected false formals rest with
  | DOk _ -> true
  | DAbortInvalidArgs (_, _) -> false

(** val api_dispatch_extra_args_ok :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let api_dispatch_extra_args_ok expected formals rest =
  match dispatch_args expected false formals rest with
  | DOk _ -> true
  | DAbortInvalidArgs (_, _) -> false

(** val api_result_preserves_clobbered_upstream :
    Zarith_shim.z -> Zarith_shim.z list **)

let api_result_preserves_clobbered_upstream clob_base =
  let post = { cs_reachable = true; cs_ret_val = None; cs_clobbered =
    (clob_base :: []) }
  in
  (match process_result_upstream post (BResult (Zarith_shim.z_zero :: [])) with
   | [] -> []
   | s :: _ -> s.cs_clobbered)

(** val api_result_preserves_clobbered :
    Zarith_shim.z -> Zarith_shim.z list **)

let api_result_preserves_clobbered clob_base =
  let post = { cs_reachable = true; cs_ret_val = None; cs_clobbered =
    (clob_base :: []) }
  in
  (match process_result post (BResult (Zarith_shim.z_zero :: [])) with
   | [] -> []
   | s :: _ -> s.cs_clobbered)

(** val api_assert_verdict_code : assert_verdict -> Zarith_shim.z **)

let api_assert_verdict_code = function
| AVTrue -> Zarith_shim.z_zero
| AVUnknown -> Zarith_shim.z_one
| AVFalseBottom -> (Zarith_shim.z_2p Zarith_shim.z_one)
| AVTypeError -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| AVFatalCrash -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

(** val api_assert_arg_of_code : Zarith_shim.z -> assert_arg **)

let api_assert_arg_of_code c =
  if Zarith_shim.z_eqb c Zarith_shim.z_zero
  then AABottom
  else if Zarith_shim.z_eqb c Zarith_shim.z_one
       then AAZero
       else if Zarith_shim.z_eqb c (Zarith_shim.z_2p Zarith_shim.z_one)
            then AAMayZero true
            else AANonZero

(** val api_frama_c_assert_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_frama_c_assert_upstream is_scalar arg_code =
  api_assert_verdict_code
    (frama_c_assert_upstream is_scalar (api_assert_arg_of_code arg_code))

(** val api_frama_c_assert : bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_frama_c_assert is_scalar arg_code =
  api_assert_verdict_code
    (frama_c_assert is_scalar (api_assert_arg_of_code arg_code))

(** val api_abstract_cardinal_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_abstract_cardinal_range lo hi =
  abstract_cardinal (AQVIntRange (lo, hi))

(** val api_abstract_min_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_abstract_min_range lo hi =
  abstract_min (AQVIntRange (lo, hi))

(** val api_abstract_max_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_abstract_max_range lo hi =
  abstract_max (AQVIntRange (lo, hi))
