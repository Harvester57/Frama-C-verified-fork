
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

let rec shift_nat n z0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> z0)
    (fun n0 -> Zarith_shim.z_2p (shift_nat n0 z0))
    n

(** val two_power_nat : int -> Zarith_shim.z **)

let two_power_nat n =
  (shift_nat n Zarith_shim.z_one)

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val inject_Z : Zarith_shim.z -> q **)

let inject_Z x =
  { qnum = x; qden = Zarith_shim.z_one }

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

(** val proxy_v : callsite list -> cstatus **)

let proxy_v =
  proxy true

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

let rec p_mod_two_p p n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Zarith_shim.z_zero)
    (fun m ->
    Zarith_shim.z_pos_case
      (fun q0 -> Zarith_shim.z_succ_double (p_mod_two_p q0 m))
      (fun q0 -> Zarith_shim.z_double (p_mod_two_p q0 m))
      (fun _ -> Zarith_shim.z_one)
      p)
    n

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

  let unsigned n =
    n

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

(** val api_reduce : cstatus -> hstat **)

let api_reduce =
  reduce

(** val api_merge : (emission * hstat) list -> lstatus -> cstatus **)

let api_merge res l =
  merge true res l

(** val api_consolidate : pdb -> Zarith_shim.z -> cstatus **)

let api_consolidate =
  consolidate

(** val api_classify : cstatus -> rcat list -> rcat **)

let api_classify =
  classify_v

(** val api_proxy : callsite list -> cstatus **)

let api_proxy =
  proxy_v

(** val api_ghost_check : ginfo -> gfenv -> gstmt -> bool **)

let api_ghost_check =
  ghost_check

(** val api_ghost_check_term : ginfo -> gtfenv -> gstmt -> bool **)

let api_ghost_check_term =
  ghost_check_term

(** val api_value2acsl : ival -> apred **)

let api_value2acsl =
  value2acsl_v

(** val api_ext_bits : Zarith_shim.z -> ext **)

let api_ext_bits =
  ext_bits
