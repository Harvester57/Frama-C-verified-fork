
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

module Pos =
 struct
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

(** val seq : int -> int -> int list **)

let rec seq start len =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Stdlib.succ start) len0))
    len

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n

(** val nth : int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n l default =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> default
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default
              | _ :: l' -> nth m l' default)
    n

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n0 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n0)
    n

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

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

type ident = Zarith_shim.z

type ikind =
| KBool
| KChar
| KUChar
| KShort
| KUShort
| KInt
| KUInt
| KLong
| KULong
| KBits of bool * Zarith_shim.z

(** val ik_signed : ikind -> bool **)

let ik_signed = function
| KChar -> true
| KShort -> true
| KInt -> true
| KLong -> true
| KBits (sg, _) -> sg
| _ -> false

(** val ik_bits : ikind -> Zarith_shim.z **)

let ik_bits = function
| KBool -> Zarith_shim.z_one
| KChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KUChar ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| KUShort ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| KInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| KUInt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| KBits (_, w) ->
  Zarith_shim.z_max Zarith_shim.z_one
    (Zarith_shim.z_min (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))) w)
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val promote : ikind -> ikind **)

let promote k = match k with
| KInt -> k
| KUInt -> k
| KLong -> k
| KULong -> k
| KBits (sg, w) ->
  let bw = ik_bits (KBits (sg, w)) in
  if Zarith_shim.z_ltb bw (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then KInt
  else if Zarith_shim.z_eqb bw (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))
       then if sg then KInt else KUInt
       else if sg then KLong else KULong
| _ -> KInt

(** val uac : ikind -> ikind -> ikind **)

let uac k1 k2 =
  match promote k1 with
  | KUInt ->
    (match promote k2 with
     | KLong -> KLong
     | KULong -> KULong
     | _ -> KUInt)
  | KLong -> (match promote k2 with
              | KULong -> KULong
              | _ -> KLong)
  | KULong -> KULong
  | _ ->
    (match promote k2 with
     | KUInt -> KUInt
     | KLong -> KLong
     | KULong -> KULong
     | _ -> KInt)

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OAnd
| OOr
| OXor
| OLt
| OLe
| OGt
| OGe
| OEq
| ONe

(** val is_cmp : binop -> bool **)

let is_cmp = function
| OLt -> true
| OLe -> true
| OGt -> true
| OGe -> true
| OEq -> true
| ONe -> true
| _ -> false

(** val res_kind : binop -> ikind -> ikind -> ikind **)

let res_kind o k1 k2 =
  if is_cmp o
  then KInt
  else (match o with
        | OShl -> promote k1
        | OShr -> promote k1
        | _ -> uac k1 k2)

type label = Zarith_shim.z

type pexpr =
| PConst of Zarith_shim.z * ikind
| PLv of ident * pexpr
| PBin of binop * pexpr * pexpr
| PNot of pexpr
| PCast of ikind * pexpr

(** val pVar : ident -> pexpr **)

let pVar x =
  PLv (x, (PConst (Zarith_shim.z_zero, KInt)))

type stmt =
| SSkip
| SSet of ident * pexpr * pexpr
| SCall of ident option * ident * pexpr list
| SIf of pexpr * stmt * stmt
| SLoop of (label list * stmt) list
| SBlock of (label list * stmt) list
| SBreak
| SContinue
| SGoto of label
| SReturn of pexpr option

type cop =
| CCv of ikind
| CNe0

(** val app_op : cop -> pexpr -> pexpr **)

let app_op o e =
  match o with
  | CCv k -> PCast (k, e)
  | CNe0 -> PNot (PNot e)

(** val app_ops : cop list -> pexpr -> pexpr **)

let rec app_ops os e =
  match os with
  | [] -> e
  | o :: r -> app_ops r (app_op o e)

(** val ptype : (ident -> ikind) -> pexpr -> ikind **)

let rec ptype tenv = function
| PConst (_, k) -> k
| PLv (x, _) -> tenv x
| PBin (o, a, b) -> res_kind o (ptype tenv a) (ptype tenv b)
| PNot _ -> KInt
| PCast (k, _) -> k

(** val ik_size : ikind -> Zarith_shim.z **)

let ik_size k = match k with
| KBool ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| _ -> ik_bits k

(** val is_bool : ikind -> bool **)

let is_bool = function
| KBool -> true
| _ -> false

(** val collapse_up : ikind -> ikind -> bool **)

let collapse_up lv f =
  (&&) (eqb (ik_signed lv) (ik_signed f))
    (Zarith_shim.z_eqb (ik_size lv) (ik_size f))

(** val collapse_ok : ikind -> ikind -> bool **)

let collapse_ok lv f =
  (&&) (collapse_up lv f) (eqb (is_bool lv) (is_bool f))

type rhs =
| RPure of pexpr
| RCond of pexpr * rhs * rhs
| RCall of ident * pexpr list * ikind
| RAnd of pexpr * rhs
| ROr of pexpr * rhs

(** val rkind : (ident -> ikind) -> rhs -> ikind **)

let rec rkind tenv = function
| RPure e -> ptype tenv e
| RCond (_, r2, r3) -> uac (rkind tenv r2) (rkind tenv r3)
| RCall (_, _, rk) -> rk
| _ -> KInt

(** val zero_off : pexpr **)

let zero_off =
  PConst (Zarith_shim.z_zero, KInt)

(** val low :
    (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt **)

let rec low tenv tmp x os = function
| RPure e -> SSet (x, zero_off, (app_ops os e))
| RCond (c, r2, r3) ->
  let k = uac (rkind tenv r2) (rkind tenv r3) in
  SIf (c, (low tenv tmp x ((CCv k) :: os) r2),
  (low tenv tmp x ((CCv k) :: os) r3))
| RCall (f, args, rk) ->
  (match os with
   | [] ->
     if collapse_ok (tenv x) rk
     then SCall ((Some x), f, args)
     else SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
            zero_off, (pVar (tmp rk))))) :: []))
   | _ :: _ ->
     SBlock (([], (SCall ((Some (tmp rk)), f, args))) :: (([], (SSet (x,
       zero_off, (app_ops os (pVar (tmp rk)))))) :: [])))
| RAnd (a, r1) ->
  SIf (a, (low tenv tmp x (CNe0 :: os) r1), (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_zero, KInt))))))
| ROr (a, r1) ->
  SIf (a, (SSet (x, zero_off,
    (app_ops os (PConst (Zarith_shim.z_one, KInt))))),
    (low tenv tmp x (CNe0 :: os) r1))

type ann = Zarith_shim.z -> Zarith_shim.z -> bool

type ulab =
| ULoopEntry
| UHere
| ULab of Zarith_shim.z

type loop_annot = { la_lab : ulab; la_pred : ann }

type unrolled_loop = { ul_copies : (loop_annot list * (Zarith_shim.z -> bool)
                                   list) list;
                       ul_res_annots : loop_annot list;
                       ul_res_invs : (Zarith_shim.z -> bool) list }

(** val rebind_ulab : Zarith_shim.z -> ulab -> ulab **)

let rebind_ulab linit u = match u with
| ULoopEntry -> ULab linit
| _ -> u

(** val rebind_la : Zarith_shim.z -> loop_annot -> loop_annot **)

let rebind_la linit a =
  { la_lab = (rebind_ulab linit a.la_lab); la_pred = a.la_pred }

(** val unroll_annot_fixed :
    Zarith_shim.z -> int -> loop_annot list -> (Zarith_shim.z -> bool) list ->
    unrolled_loop **)

let unroll_annot_fixed linit n annots invs =
  let rebound = map (rebind_la linit) annots in
  { ul_copies = (repeat (rebound, invs) n); ul_res_annots = rebound;
  ul_res_invs = invs }

(** val eval_ulab :
    Zarith_shim.z -> (int -> Zarith_shim.z) -> int -> int -> ulab ->
    Zarith_shim.z **)

let eval_ulab linit trace loop_entry_k k = function
| ULoopEntry -> trace loop_entry_k
| UHere -> trace k
| ULab l -> if Zarith_shim.z_eqb l linit then trace 0 else trace k

(** val entry_of_ul :
    Zarith_shim.z -> unrolled_loop -> (int -> Zarith_shim.z) -> int ->
    Zarith_shim.z **)

let entry_of_ul linit ul trace k =
  let n = length ul.ul_copies in
  (match nth_error ul.ul_copies k with
   | Some p ->
     let (l, _) = p in
     (match l with
      | [] ->
        (match ul.ul_res_annots with
         | [] -> trace n
         | a :: _ -> eval_ulab linit trace n k a.la_lab)
      | a :: _ -> eval_ulab linit trace 0 k a.la_lab)
   | None ->
     (match ul.ul_res_annots with
      | [] -> trace n
      | a :: _ -> eval_ulab linit trace n k a.la_lab))

(** val dummy_la : loop_annot **)

let dummy_la =
  { la_lab = ULoopEntry; la_pred = (fun _ _ -> true) }

(** val entry_fixed :
    (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let entry_fixed trace n k =
  entry_of_ul Zarith_shim.z_zero
    (unroll_annot_fixed Zarith_shim.z_zero n (dummy_la :: []) []) trace k

type name = Zarith_shim.z * Zarith_shim.z option

(** val max_suffix : name list -> Zarith_shim.z -> Zarith_shim.z **)

let max_suffix scope base =
  fold_right (fun nm acc ->
    if Zarith_shim.z_eqb (fst nm) base
    then (match snd nm with
          | Some j -> Zarith_shim.z_max j acc
          | None -> acc)
    else acc) Zarith_shim.z_zero scope

(** val copy_name_fixed :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let copy_name_fixed scope base k =
  (base, (Some
    (Zarith_shim.z_max k
      (Zarith_shim.z_add (max_suffix scope base) Zarith_shim.z_one))))

type lab_state = { ls_labels : (Zarith_shim.z * Zarith_shim.z list) list;
                   ls_gotos : Zarith_shim.z list }

(** val labels_of_id : lab_state -> Zarith_shim.z -> Zarith_shim.z list **)

let labels_of_id s id =
  match find (fun p -> Zarith_shim.z_eqb (fst p) id) s.ls_labels with
  | Some p -> let (_, l) = p in l
  | None -> []

(** val move_labels :
    lab_state -> Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z list) list **)

let move_labels s lid bid =
  (bid,
    (labels_of_id s lid)) :: (map (fun p ->
                               if Zarith_shim.z_eqb (fst p) lid
                               then (lid, [])
                               else p) s.ls_labels)

(** val retarget_fixed :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let retarget_fixed s lid bid copies =
  { ls_labels = (move_labels s lid bid); ls_gotos =
    (map (fun t -> if Zarith_shim.z_eqb t lid then bid else t)
      (app s.ls_gotos copies)) }

type slabel =
| LCase of Zarith_shim.z
| LDefault
| LUser of Zarith_shim.z

(** val is_default : slabel -> bool **)

let is_default = function
| LDefault -> true
| _ -> false

(** val is_case : Zarith_shim.z -> slabel -> bool **)

let is_case v = function
| LCase z0 -> Zarith_shim.z_eqb z0 v
| _ -> false

(** val has_default : slabel list -> bool **)

let has_default ls =
  existsb is_default ls

(** val has_case : Zarith_shim.z -> slabel list -> bool **)

let has_case v ls =
  existsb (is_case v) ls

(** val fires : Zarith_shim.z -> slabel list -> bool **)

let fires v ls =
  (||) (has_case v ls) (has_default ls)

(** val lab : slabel list list -> int -> slabel list **)

let lab items i =
  nth i items []

(** val first_match : int list -> (int -> bool) -> int option **)

let rec first_match order m =
  match order with
  | [] -> None
  | i :: r -> if m i then Some i else first_match r m

(** val order_by : (slabel list -> bool) -> slabel list list -> int list **)

let order_by key items =
  app (filter (fun i -> negb (key (lab items i))) (seq 0 (length items)))
    (filter (fun i -> key (lab items i)) (seq 0 (length items)))

(** val verified_order : slabel list list -> int list **)

let verified_order =
  order_by has_default

(** val dispatch :
    int list -> slabel list list -> Zarith_shim.z -> int option **)

let dispatch order items v =
  first_match order (fun i -> fires v (lab items i))

(** val dispatch_fixed : slabel list list -> Zarith_shim.z -> int option **)

let dispatch_fixed items v =
  dispatch (verified_order items) items v

type alabel =
| APre
| AHere
| ALab of Zarith_shim.z

type aterm =
| TConst of Zarith_shim.z
| TAt of ident * alabel
| TAdd of aterm * aterm

type apred =
| ATrue
| AEq of aterm * aterm
| ALe of aterm * aterm
| AAnd of apred * apred
| ANot of apred

(** val rebind : Zarith_shim.z -> alabel -> alabel **)

let rebind l l0 = match l0 with
| APre -> ALab l
| _ -> l0

(** val rebind_t : Zarith_shim.z -> aterm -> aterm **)

let rec rebind_t l = function
| TConst z0 -> TConst z0
| TAt (x, l0) -> TAt (x, (rebind l l0))
| TAdd (a, b) -> TAdd ((rebind_t l a), (rebind_t l b))

(** val inline_fixed : Zarith_shim.z -> apred -> apred **)

let rec inline_fixed l = function
| ATrue -> ATrue
| AEq (a, b) -> AEq ((rebind_t l a), (rebind_t l b))
| ALe (a, b) -> ALe ((rebind_t l a), (rebind_t l b))
| AAnd (p0, q) -> AAnd ((inline_fixed l p0), (inline_fixed l q))
| ANot p0 -> ANot (inline_fixed l p0)

type inlined_annot =
| IA_Assert of apred
| IA_StmtContract of apred

(** val checked_annots : inlined_annot list -> apred list **)

let rec checked_annots = function
| [] -> []
| i :: r ->
  (match i with
   | IA_Assert p -> p :: (checked_annots r)
   | IA_StmtContract _ -> checked_annots r)

(** val inline_req_annot_fixed :
    Zarith_shim.z -> apred list -> inlined_annot list **)

let inline_req_annot_fixed l reqs =
  map (fun p -> IA_Assert (inline_fixed l p)) reqs

(** val inline_req_fixed : Zarith_shim.z -> apred list -> apred list **)

let inline_req_fixed l reqs =
  checked_annots (inline_req_annot_fixed l reqs)

type bhv = { b_assumes : (Zarith_shim.z -> bool);
             b_requires : (Zarith_shim.z -> bool) list; b_special : bool;
             b_assigns : ident list option }

type ctr = { c_requires : (Zarith_shim.z -> bool) list;
             c_assigns : ident list option; c_bhvs : bhv list; c_cd : 
             bool }

(** val holds_all : (Zarith_shim.z -> bool) list -> Zarith_shim.z -> bool **)

let holds_all rs x =
  forallb (fun r -> r x) rs

(** val intersect_assigns :
    ident list option -> ident list option -> ident list option **)

let intersect_assigns a1 a2 =
  match a1 with
  | Some l1 ->
    (match a2 with
     | Some l2 -> Some (filter (fun y -> existsb (Zarith_shim.z_eqb y) l2) l1)
     | None -> a1)
  | None -> a2

(** val pre : ctr -> Zarith_shim.z -> bool **)

let pre c x =
  (&&) (holds_all c.c_requires x)
    (forallb (fun b -> (||) (negb (b.b_assumes x)) (holds_all b.b_requires x))
      c.c_bhvs)

(** val kept : ctr -> bhv list **)

let kept c =
  filter (fun b -> negb b.b_special) c.c_bhvs

(** val removed : ctr -> bhv list **)

let removed c =
  filter (fun b -> b.b_special) c.c_bhvs

(** val sf_fixed : ctr -> ctr **)

let sf_fixed c =
  let nonmerge = { c_requires =
    (app c.c_requires (map (fun d x -> negb (d.b_assumes x)) (removed c)));
    c_assigns = c.c_assigns; c_bhvs = (kept c); c_cd = false }
  in
  (match kept c with
   | [] -> nonmerge
   | b :: l ->
     (match l with
      | [] ->
        if c.c_cd
        then { c_requires =
               (app c.c_requires (app b.b_requires (b.b_assumes :: [])));
               c_assigns = (intersect_assigns c.c_assigns b.b_assigns);
               c_bhvs = []; c_cd = true }
        else nonmerge
      | _ :: _ -> nonmerge))

(** val kind_code : ikind -> Zarith_shim.z **)

let kind_code = function
| KBool -> Zarith_shim.z_zero
| KChar -> Zarith_shim.z_one
| KUChar -> (Zarith_shim.z_2p Zarith_shim.z_one)
| KShort -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| KUShort -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| KInt -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| KUInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KLong -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KULong ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KBits (sg, w) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero w
  then Zarith_shim.z_add
         (Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
           (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
             Zarith_shim.z_one)) w))
         (if sg then Zarith_shim.z_one else Zarith_shim.z_zero)
  else Zarith_shim.z_add
         (Zarith_shim.z_add
           (Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
             (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)) (Zarith_shim.z_opp w)))
           (Zarith_shim.z_2p Zarith_shim.z_one))
         (if sg then Zarith_shim.z_one else Zarith_shim.z_zero)

(** val decode_kind_code : Zarith_shim.z -> ikind option **)

let decode_kind_code c =
  if Zarith_shim.z_eqb c Zarith_shim.z_zero
  then Some KBool
  else if Zarith_shim.z_eqb c Zarith_shim.z_one
       then Some KChar
       else if Zarith_shim.z_eqb c (Zarith_shim.z_2p Zarith_shim.z_one)
            then Some KUChar
            else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1 Zarith_shim.z_one)
                 then Some KShort
                 else if Zarith_shim.z_eqb c (Zarith_shim.z_2p
                           (Zarith_shim.z_2p Zarith_shim.z_one))
                      then Some KUShort
                      else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1
                                (Zarith_shim.z_2p Zarith_shim.z_one))
                           then Some KInt
                           else if Zarith_shim.z_eqb c (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p1 Zarith_shim.z_one))
                                then Some KUInt
                                else if Zarith_shim.z_eqb c (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          Zarith_shim.z_one))
                                     then Some KLong
                                     else if Zarith_shim.z_eqb c
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               Zarith_shim.z_one)))
                                          then Some KULong
                                          else if Zarith_shim.z_leb
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p1
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p
                                                    (Zarith_shim.z_2p1
                                                    Zarith_shim.z_one)))))) c
                                               then let d =
                                                      Zarith_shim.z_sub c
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p1
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p1
                                                        Zarith_shim.z_one))))))
                                                    in
                                                    let q =
                                                      Zarith_shim.z_fdiv d
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        Zarith_shim.z_one))
                                                    in
                                                    let r =
                                                      Zarith_shim.z_fmod d
                                                        (Zarith_shim.z_2p
                                                        (Zarith_shim.z_2p
                                                        Zarith_shim.z_one))
                                                    in
                                                    if Zarith_shim.z_eqb r
                                                         Zarith_shim.z_zero
                                                    then Some (KBits (false,
                                                           q))
                                                    else if Zarith_shim.z_eqb
                                                              r
                                                              Zarith_shim.z_one
                                                         then Some (KBits
                                                                (true, q))
                                                         else if Zarith_shim.z_eqb
                                                                   r
                                                                   (Zarith_shim.z_2p
                                                                   Zarith_shim.z_one)
                                                              then Some (KBits
                                                                    (false,
                                                                    (Zarith_shim.z_opp
                                                                    q)))
                                                              else Some (KBits
                                                                    (true,
                                                                    (Zarith_shim.z_opp
                                                                    q)))
                                               else None

(** val api_tmp : ikind -> ident **)

let api_tmp k =
  Zarith_shim.z_add (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))) (kind_code k)

(** val decode_tmp : ident -> ikind option **)

let decode_tmp y =
  if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
       (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))))))) y
  then decode_kind_code
         (Zarith_shim.z_sub y (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           Zarith_shim.z_one))))))))))))))))))))
  else None

(** val tenv_of : (ident * ikind) list -> ident -> ikind **)

let tenv_of l y =
  match decode_tmp y with
  | Some k -> k
  | None ->
    (match find (fun p -> Zarith_shim.z_eqb (fst p) y) l with
     | Some p -> let (_, k) = p in k
     | None -> KInt)

(** val api_lower : (ident * ikind) list -> ident -> rhs -> stmt **)

let api_lower tenvl x r =
  low (tenv_of tenvl) api_tmp x [] r

(** val api_collapse : ikind -> ikind -> bool **)

let api_collapse =
  collapse_ok

(** val api_entry : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z **)

let api_entry =
  entry_fixed

(** val api_copy_name :
    name list -> Zarith_shim.z -> Zarith_shim.z -> name **)

let api_copy_name =
  copy_name_fixed

(** val api_retarget :
    lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
    lab_state **)

let api_retarget =
  retarget_fixed

(** val api_dispatch : slabel list list -> Zarith_shim.z -> int option **)

let api_dispatch =
  dispatch_fixed

(** val api_inline_requires : Zarith_shim.z -> apred list -> apred list **)

let api_inline_requires =
  inline_req_fixed

(** val api_sf : ctr -> ctr **)

let api_sf =
  sf_fixed

(** val api_sf_pre : ctr -> Zarith_shim.z -> bool **)

let api_sf_pre =
  pre
