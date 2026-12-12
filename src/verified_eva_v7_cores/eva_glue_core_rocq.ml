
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

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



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

(** val nth : int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n l default0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> default0
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default0
              | _ :: l' -> nth m l' default0)
    n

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

type status =
| STrue
| SFalse
| SUnknown

(** val status_eqb : status -> status -> bool **)

let status_eqb a b =
  match a with
  | STrue -> (match b with
              | STrue -> true
              | _ -> false)
  | SFalse -> (match b with
               | SFalse -> true
               | _ -> false)
  | SUnknown -> (match b with
                 | SUnknown -> true
                 | _ -> false)

type alarm_kind =
| KDangling
| KUninit
| KValidRead
| KValidWrite
| KSignedOverflow
| KUnsignedOverflow
| KSignedDowncast
| KUnsignedDowncast
| KDivZero
| KShift
| KPtrCmp
| KPtrDowncast
| KSpecialFloat
| KInvalidPointer
| KInvalidBool

(** val kind_code : alarm_kind -> Zarith_shim.z **)

let kind_code = function
| KDangling -> Zarith_shim.z_zero
| KUninit -> Zarith_shim.z_one
| KValidRead -> (Zarith_shim.z_2p Zarith_shim.z_one)
| KValidWrite -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| KSignedOverflow -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| KUnsignedOverflow ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| KSignedDowncast -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KUnsignedDowncast ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| KDivZero ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KShift ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| KPtrCmp ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| KPtrDowncast ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| KSpecialFloat ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| KInvalidPointer ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| KInvalidBool ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))

type alarm = { a_kind : alarm_kind; a_id : Zarith_shim.z }

(** val alarm_eqb : alarm -> alarm -> bool **)

let alarm_eqb a b =
  (&&) (Zarith_shim.z_eqb (kind_code a.a_kind) (kind_code b.a_kind))
    (Zarith_shim.z_eqb a.a_id b.a_id)

type amap = (alarm * status) list

(** val find_m : alarm -> amap -> status option **)

let rec find_m a = function
| [] -> None
| p :: r -> let (k, s) = p in if alarm_eqb a k then Some s else find_m a r

(** val remove_m : alarm -> amap -> amap **)

let rec remove_m a = function
| [] -> []
| p :: r ->
  let (k, s) = p in
  if alarm_eqb a k then remove_m a r else (k, s) :: (remove_m a r)

(** val keys : amap -> alarm list **)

let keys m =
  map fst m

(** val build : (alarm -> status option) -> alarm list -> amap **)

let rec build g = function
| [] -> []
| k :: r ->
  (match g k with
   | Some s -> (k, s) :: (build g r)
   | None -> build g r)

(** val status_join : status -> status -> status **)

let status_join a b =
  match a with
  | STrue -> (match b with
              | STrue -> STrue
              | _ -> SUnknown)
  | SFalse -> (match b with
               | STrue -> SUnknown
               | x -> x)
  | SUnknown -> SUnknown

(** val status_inter : status -> status -> status option **)

let status_inter a b =
  match a with
  | STrue ->
    (match b with
     | STrue -> Some STrue
     | SFalse -> None
     | SUnknown -> Some a)
  | SFalse ->
    (match b with
     | STrue -> None
     | SFalse -> Some SFalse
     | SUnknown -> Some a)
  | SUnknown -> Some b

type t =
| Just of amap
| AllBut of amap

(** val default : t -> status **)

let default = function
| Just _ -> STrue
| AllBut _ -> SUnknown

(** val map_of : t -> amap **)

let map_of = function
| Just m -> m
| AllBut m -> m

(** val with_map : t -> amap -> t **)

let with_map s m =
  match s with
  | Just _ -> Just m
  | AllBut _ -> AllBut m

(** val none : t **)

let none =
  Just []

(** val all : t **)

let all =
  AllBut []

(** val find : alarm -> t -> status **)

let find a s =
  match find_m a (map_of s) with
  | Some st -> st
  | None -> default s

(** val set : alarm -> status -> t -> t **)

let set a st s =
  let m = remove_m a (map_of s) in
  if status_eqb st (default s)
  then with_map s m
  else with_map s ((a, st) :: m)

(** val singleton : status -> alarm -> t **)

let singleton st a =
  match st with
  | STrue -> none
  | _ -> Just ((a, st) :: [])

(** val is_empty : t -> bool **)

let is_empty = function
| Just m -> (match m with
             | [] -> true
             | _ :: _ -> false)
| AllBut _ -> false

(** val merge_closed :
    (status -> status -> status option) -> t -> t -> bool **)

let merge_closed f s1 s2 =
  match f (default s1) (default s2) with
  | Some s -> (match s with
               | STrue -> true
               | _ -> false)
  | None -> false

(** val merge_default :
    (status -> status -> status option) -> t -> t -> status **)

let merge_default f s1 s2 =
  if merge_closed f s1 s2 then STrue else SUnknown

(** val merge_val :
    bool -> (status -> status -> status option) -> t -> t -> alarm -> status
    option **)

let merge_val combine0 f s1 s2 a =
  match find_m a (map_of s1) with
  | Some p1 ->
    (match find_m a (map_of s2) with
     | Some p2 -> f p1 p2
     | None -> if combine0 then Some p1 else f p1 (default s2))
  | None ->
    (match find_m a (map_of s2) with
     | Some p2 -> if combine0 then Some p2 else f (default s1) p2
     | None -> Some (merge_default f s1 s2))

(** val merge_entry :
    bool -> (status -> status -> status option) -> t -> t -> alarm -> status
    option **)

let merge_entry combine0 f s1 s2 a =
  let ret = fun st ->
    if status_eqb st (merge_default f s1 s2) then None else Some st
  in
  (match find_m a (map_of s1) with
   | Some p1 ->
     (match find_m a (map_of s2) with
      | Some p2 -> (match f p1 p2 with
                    | Some st -> ret st
                    | None -> None)
      | None ->
        if combine0
        then Some p1
        else (match f p1 (default s2) with
              | Some st -> ret st
              | None -> None))
   | None ->
     (match find_m a (map_of s2) with
      | Some p2 ->
        if combine0
        then Some p2
        else (match f (default s1) p2 with
              | Some st -> ret st
              | None -> None)
      | None -> None))

(** val merge_keys : t -> t -> alarm list **)

let merge_keys s1 s2 =
  app (keys (map_of s1)) (keys (map_of s2))

(** val merge :
    bool -> (status -> status -> status option) -> t -> t -> t option **)

let merge combine0 f s1 s2 =
  if forallb (fun a ->
       match merge_val combine0 f s1 s2 a with
       | Some _ -> true
       | None -> false) (merge_keys s1 s2)
  then let m = build (merge_entry combine0 f s1 s2) (merge_keys s1 s2) in
       Some (if merge_closed f s1 s2 then Just m else AllBut m)
  else None

(** val union : t -> t -> t **)

let union s1 s2 =
  match merge false (fun a b -> Some (status_join a b)) s1 s2 with
  | Some s -> s
  | None -> all

(** val inter : t -> t -> t option **)

let inter s1 s2 =
  merge false status_inter s1 s2

(** val combine : t -> t -> t **)

let combine s1 s2 =
  match merge true status_inter s1 s2 with
  | Some s -> s
  | None -> all

type 'a or_bottom =
| Bottom
| Value of 'a

(** val product_alarms : t -> t -> bool * t **)

let product_alarms a1 a2 =
  match inter a1 a2 with
  | Some a -> (true, a)
  | None -> (false, none)

(** val inter_list : t list -> t option **)

let inter_list l =
  fold_right (fun s acc -> match acc with
                           | Some r -> inter s r
                           | None -> None)
    (Some all) l

(** val dangling : Zarith_shim.z -> alarm **)

let dangling lv =
  { a_kind = KDangling; a_id = lv }

(** val uninit : Zarith_shim.z -> alarm **)

let uninit lv =
  { a_kind = KUninit; a_id = lv }

(** val close_deref : Zarith_shim.z -> t -> t **)

let close_deref lv s =
  set (dangling lv) (find (dangling lv) s)
    (set (uninit lv) (find (uninit lv) s) none)

type 'a flagged = { fv : 'a or_bottom; finit : bool; fesc : bool }

(** val indeterminate_copy :
    Zarith_shim.z -> 'a1 or_bottom -> t -> 'a1 flagged * t **)

let indeterminate_copy lv v s =
  let init = status_eqb (find (uninit lv) s) STrue in
  let esc = negb (status_eqb (find (dangling lv) s) STrue) in
  ({ fv = v; finit = init; fesc = esc },
  (set (dangling lv) STrue (set (uninit lv) STrue s)))

(** val emitted_expr : t -> t list -> bool * t **)

let emitted_expr fwd doms =
  match inter_list doms with
  | Some d ->
    (match inter fwd d with
     | Some r -> (true, r)
     | None -> (false, none))
  | None -> (false, none)

(** val emitted_lval : Zarith_shim.z -> t -> t list -> bool * t **)

let emitted_lval lv loc doms =
  match inter_list doms with
  | Some d -> (true, (combine loc (close_deref lv d)))
  | None -> (false, none)

type cval =
| CInt of Zarith_shim.z
| CPtr of Zarith_shim.z

type cstate = { cvars : (Zarith_shim.z * cval) list;
                clive : Zarith_shim.z list }

(** val lookup :
    Zarith_shim.z -> (Zarith_shim.z * cval) list -> cval option **)

let rec lookup x = function
| [] -> None
| p :: r ->
  let (y, v) = p in if Zarith_shim.z_eqb x y then Some v else lookup x r

(** val rm_var :
    Zarith_shim.z -> (Zarith_shim.z * cval) list -> (Zarith_shim.z * cval)
    list **)

let rm_var x vs =
  filter (fun p -> negb (Zarith_shim.z_eqb (fst p) x)) vs

(** val upd : Zarith_shim.z -> cval -> cstate -> cstate **)

let upd x v s =
  { cvars = ((x, v) :: (rm_var x s.cvars)); clive = s.clive }

(** val memb : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let memb b l =
  existsb (Zarith_shim.z_eqb b) l

(** val kill_block : Zarith_shim.z -> cstate -> cstate **)

let kill_block b s =
  { cvars = s.cvars; clive =
    (filter (fun c -> negb (Zarith_shim.z_eqb c b)) s.clive) }

(** val dangb : cstate -> Zarith_shim.z -> bool **)

let dangb s x =
  match lookup x s.cvars with
  | Some c -> (match c with
               | CInt _ -> false
               | CPtr b -> negb (memb b s.clive))
  | None -> false

type stmt =
| SAddr of Zarith_shim.z * Zarith_shim.z
| SNondetAddr of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| SCopy of Zarith_shim.z * Zarith_shim.z
| SFreeUnless of Zarith_shim.z * Zarith_shim.z
| SFreeMaybe of Zarith_shim.z
| SLeave of Zarith_shim.z

(** val free_of : Zarith_shim.z -> cstate -> cstate **)

let free_of p s =
  match lookup p s.cvars with
  | Some c -> (match c with
               | CInt _ -> s
               | CPtr b -> kill_block b s)
  | None -> s

(** val exec_c : stmt -> cstate list -> cstate list **)

let exec_c st s =
  match st with
  | SAddr (x, b) -> map (upd x (CPtr b)) s
  | SNondetAddr (x, b1, b2) ->
    flat_map (fun s0 -> (upd x (CPtr b1) s0) :: ((upd x (CPtr b2) s0) :: []))
      s
  | SCopy (x, y) ->
    map (fun s0 ->
      match lookup y s0.cvars with
      | Some v -> upd x v s0
      | None -> s0) s
  | SFreeUnless (p, g) ->
    map (fun s0 ->
      match lookup p s0.cvars with
      | Some c ->
        (match c with
         | CInt _ -> s0
         | CPtr b -> if Zarith_shim.z_eqb b g then s0 else kill_block b s0)
      | None -> s0) s
  | SFreeMaybe p -> flat_map (fun s0 -> s0 :: ((free_of p s0) :: [])) s
  | SLeave v ->
    map (fun s0 -> { cvars = (rm_var v s0.cvars); clive =
      (kill_block v s0).clive }) s

type eqstate = (Zarith_shim.z * Zarith_shim.z) list

(** val mentions :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) -> bool **)

let mentions x p =
  (||) (Zarith_shim.z_eqb (fst p) x) (Zarith_shim.z_eqb (snd p) x)

(** val kill : Zarith_shim.z -> eqstate -> eqstate **)

let kill x e =
  filter (fun p -> negb (mentions x p)) e

(** val in_class : eqstate -> Zarith_shim.z -> bool **)

let in_class e x =
  existsb (mentions x) e

(** val exec_eq : stmt -> eqstate -> eqstate **)

let exec_eq st e =
  match st with
  | SAddr (x, _) -> kill x e
  | SNondetAddr (x, _, _) -> kill x e
  | SCopy (x, y) -> if Zarith_shim.z_eqb x y then e else (x, y) :: (kill x e)
  | SLeave v -> kill v e
  | _ -> e

(** val run_c : stmt list -> cstate list -> cstate list **)

let run_c prog s =
  fold_left (fun acc st -> exec_c st acc) prog s

(** val run_eq : stmt list -> eqstate -> eqstate **)

let run_eq prog e =
  fold_left (fun acc st -> exec_eq st acc) prog e

(** val cv_status : cstate list -> Zarith_shim.z -> status **)

let cv_status s x =
  if forallb (fun s0 -> negb (dangb s0 x)) s
  then STrue
  else if forallb (fun s0 -> dangb s0 x) s then SFalse else SUnknown

(** val cv_lval : cstate list -> Zarith_shim.z -> t **)

let cv_lval s x =
  set (dangling x) (cv_status s x) none

type coop = eqstate -> Zarith_shim.z -> t

(** val eq_coop_upstream : coop **)

let eq_coop_upstream e x =
  if in_class e x then none else all

(** val eq_coop_fixed : coop **)

let eq_coop_fixed _ _ =
  all

(** val read_alarms :
    coop -> cstate list -> eqstate -> Zarith_shim.z -> bool * t **)

let read_alarms c s e x =
  emitted_lval x none ((cv_lval s x) :: ((c e x) :: []))

type warn_flags = { w_signed_overflow : bool; w_unsigned_overflow : bool;
                    w_signed_downcast : bool; w_unsigned_downcast : bool;
                    w_pointer_downcast : bool; w_left_shift_negative : 
                    bool; w_right_shift_negative : bool;
                    w_invalid_pointer : bool; w_invalid_bool : bool;
                    w_special_float : Zarith_shim.z }

(** val kernel_defaults : warn_flags **)

let kernel_defaults =
  { w_signed_overflow = true; w_unsigned_overflow = false; w_signed_downcast =
    false; w_unsigned_downcast = false; w_pointer_downcast = true;
    w_left_shift_negative = true; w_right_shift_negative = false;
    w_invalid_pointer = false; w_invalid_bool = true; w_special_float =
    (Zarith_shim.z_2p Zarith_shim.z_one) }

(** val kind_enabled : warn_flags -> alarm_kind -> bool **)

let kind_enabled w = function
| KSignedOverflow -> w.w_signed_overflow
| KUnsignedOverflow -> w.w_unsigned_overflow
| KSignedDowncast -> w.w_signed_downcast
| KUnsignedDowncast -> w.w_unsigned_downcast
| KPtrDowncast -> w.w_pointer_downcast
| KSpecialFloat ->
  negb (Zarith_shim.z_eqb w.w_special_float Zarith_shim.z_zero)
| KInvalidPointer -> w.w_invalid_pointer
| KInvalidBool -> w.w_invalid_bool
| _ -> true

type domset = { d_cvalue : bool; d_symlocs : bool; d_equality : bool;
                d_gauges : bool; d_octagon : bool }

(** val precision_domains : Zarith_shim.z -> domset **)

let precision_domains n =
  { d_cvalue = true; d_symlocs = (Zarith_shim.z_leb Zarith_shim.z_one n);
    d_equality = (Zarith_shim.z_leb (Zarith_shim.z_2p Zarith_shim.z_one) n);
    d_gauges = (Zarith_shim.z_leb (Zarith_shim.z_2p1 Zarith_shim.z_one) n);
    d_octagon =
    (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      Zarith_shim.z_one)) n) }

(** val slevel_table : Zarith_shim.z list **)

let slevel_table =
  Zarith_shim.z_zero :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one))) :: ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one))))))) :: ((Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))) :: ((Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))) :: [])))))))))))

(** val table_get : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z **)

let table_get t0 n =
  if Zarith_shim.z_ltb n Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else nth (Z.to_nat n) t0 Zarith_shim.z_zero

type 'a opt = { o_val : 'a; o_is_set : bool; o_prev : 'a option }

(** val user_set : 'a1 -> 'a1 opt -> 'a1 opt **)

let user_set v o =
  { o_val = v; o_is_set = true; o_prev = o.o_prev }

(** val prec_set :
    ('a1 -> 'a1 -> bool) -> 'a1 -> bool -> 'a1 -> 'a1 opt -> 'a1 opt **)

let prec_set eqb dflt clear t0 o =
  let unchanged = match o.o_prev with
                  | Some p -> eqb o.o_val p
                  | None -> false
  in
  let already = (&&) o.o_is_set (negb unchanged) in
  if already
  then o
  else if clear
       then { o_val = dflt; o_is_set = false; o_prev = o.o_prev }
       else { o_val = t0; o_is_set = true; o_prev = (Some t0) }

type 'a vopt = { v_val : 'a; v_is_set : bool; v_owned : bool }

(** val vuser_set : 'a1 -> 'a1 vopt -> 'a1 vopt **)

let vuser_set v _ =
  { v_val = v; v_is_set = true; v_owned = false }

(** val vprec_set : 'a1 -> bool -> 'a1 -> 'a1 vopt -> 'a1 vopt **)

let vprec_set dflt clear t0 o =
  if (&&) o.v_is_set (negb o.v_owned)
  then o
  else if clear
       then { v_val = dflt; v_is_set = false; v_owned = false }
       else { v_val = t0; v_is_set = true; v_owned = true }

type shift_dir =
| ShLeft
| ShRight

(** val lhs_shift_msg_upstream : shift_dir -> shift_dir option **)

let lhs_shift_msg_upstream _ =
  Some ShLeft

(** val lhs_shift_msg_fixed : shift_dir -> shift_dir option **)

let lhs_shift_msg_fixed d =
  Some d

type cli_opt =
| OEqualityThroughCalls
| OEqualityThroughCallsFunction
| OEqualityCall

(** val registered : cli_opt -> bool **)

let registered = function
| OEqualityCall -> false
| _ -> true

(** val help_refers_upstream : cli_opt -> cli_opt list **)

let help_refers_upstream = function
| OEqualityThroughCallsFunction -> OEqualityCall :: []
| _ -> []

(** val help_refers_fixed : cli_opt -> cli_opt list **)

let help_refers_fixed = function
| OEqualityThroughCallsFunction -> OEqualityThroughCalls :: []
| _ -> []

type offs =
| OSet of Zarith_shim.z list
| OItv of Zarith_shim.z * Zarith_shim.z
| OTop

type bits =
| BTopAll
| BTopSet of Zarith_shim.z list
| BMap of (Zarith_shim.z * offs) list

(** val project_small_set : offs -> Zarith_shim.z list option **)

let project_small_set = function
| OSet l -> Some l
| _ -> None

type view =
| VTopAll
| VTopBases of Zarith_shim.z list
| VMap of (Zarith_shim.z * Zarith_shim.z list option) list

(** val view_of_bits : bits -> view **)

let view_of_bits = function
| BTopAll -> VTopAll
| BTopSet bs -> VTopBases bs
| BMap m -> VMap (map (fun p -> ((fst p), (project_small_set (snd p)))) m)

type itab = { it_map : (Zarith_shim.z * Zarith_shim.z) list;
              it_next : Zarith_shim.z }

(** val it_find :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z
    option **)

let rec it_find b = function
| [] -> None
| p :: r ->
  let (k, v) = p in if Zarith_shim.z_eqb k b then Some v else it_find b r

(** val null_base : Zarith_shim.z **)

let null_base =
  Zarith_shim.z_zero

(** val intern : Zarith_shim.z -> itab -> Zarith_shim.z * itab **)

let intern b t0 =
  if Zarith_shim.z_eqb b null_base
  then (Zarith_shim.z_zero, t0)
  else (match it_find b t0.it_map with
        | Some v -> (v, t0)
        | None ->
          (t0.it_next, { it_map = ((b, t0.it_next) :: t0.it_map); it_next =
            (Zarith_shim.z_add t0.it_next Zarith_shim.z_one) }))

(** val empty_itab : itab **)

let empty_itab =
  { it_map = []; it_next = Zarith_shim.z_one }

(** val byte_itv :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let byte_itv lo hi =
  ((Zarith_shim.z_fdiv lo (Zarith_shim.z_2p (Zarith_shim.z_2p
     (Zarith_shim.z_2p Zarith_shim.z_one)))),
    (Zarith_shim.z_fdiv hi (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))

type zone =
| ZBot
| ZTop
| ZItvs of ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

(** val over : zone option -> zone **)

let over = function
| Some z0 -> z0
| None -> ZTop

(** val under : zone option -> zone **)

let under = function
| Some z0 -> z0
| None -> ZBot

type vinfo = { vi_size : Zarith_shim.z; vi_typ : Zarith_shim.z;
               vi_tracked : bool; vi_volatile : bool }

(** val covers_base :
    (Zarith_shim.z -> vinfo option) -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z list option -> Zarith_shim.z -> bool **)

let covers_base env b typ offsets size =
  match env b with
  | Some vi ->
    (&&)
      ((&&)
        ((&&) ((&&) (negb vi.vi_volatile) vi.vi_tracked)
          (Zarith_shim.z_eqb vi.vi_typ typ))
        (match offsets with
         | Some l ->
           (match l with
            | [] -> false
            | z0 :: l0 ->
              (Zarith_shim.z_case
                 (fun _ ->
                 match l0 with
                 | [] -> true
                 | _ :: _ -> false)
                 (fun _ -> false)
                 (fun _ -> false)
                 z0))
         | None -> false))
      (Zarith_shim.z_eqb vi.vi_size size)
  | None -> false

type int_itv_native = { n_min : Zarith_shim.z option;
                        n_max : Zarith_shim.z option; n_rem : Zarith_shim.z;
                        n_modu : Zarith_shim.z }

type int_itv_core = { c_min : Zarith_shim.z option;
                      c_max : Zarith_shim.z option; c_rem : Zarith_shim.z;
                      c_modu : Zarith_shim.z }

(** val to_core : int_itv_native -> int_itv_core **)

let to_core t0 =
  { c_min = t0.n_min; c_max = t0.n_max; c_rem = t0.n_rem; c_modu = t0.n_modu }

(** val of_core : int_itv_core -> int_itv_native **)

let of_core v =
  { n_min = v.c_min; n_max = v.c_max; n_rem = v.c_rem; n_modu = v.c_modu }

type fval_native =
| NItv of Zarith_shim.z * Zarith_shim.z * bool
| NNaN

type fval_core =
| FItv of Zarith_shim.z * Zarith_shim.z * bool
| FNaN

(** val fval_to : fval_native -> fval_core **)

let fval_to = function
| NItv (b, e, n) -> FItv (b, e, n)
| NNaN -> FNaN

(** val fval_of : fval_core -> fval_native **)

let fval_of = function
| FItv (b, e, n) -> NItv (b, e, n)
| FNaN -> NNaN

(** val hull :
    Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) option **)

let hull = function
| [] -> None
| x :: r ->
  Some ((fold_left Zarith_shim.z_min r x), (fold_left Zarith_shim.z_max r x))

type rmode =
| RNE
| RUP
| RDN
| RTZ

(** val enter_round : rmode -> rmode -> rmode * rmode **)

let enter_round want cur =
  (cur, want)

(** val leave_round : rmode -> rmode -> rmode **)

let leave_round saved _ =
  saved

(** val stub :
    rmode -> rmode -> (rmode -> Zarith_shim.z) -> Zarith_shim.z * rmode **)

let stub want cur op =
  let (saved, m) = enter_round want cur in
  let r = op m in (r, (leave_round saved m))

(** val api_none : t **)

let api_none =
  none

(** val api_all : t **)

let api_all =
  all

(** val api_find : alarm -> t -> status **)

let api_find =
  find

(** val api_set : alarm -> status -> t -> t **)

let api_set =
  set

(** val api_singleton : status -> alarm -> t **)

let api_singleton =
  singleton

(** val api_is_empty : t -> bool **)

let api_is_empty =
  is_empty

(** val api_union : t -> t -> t **)

let api_union =
  union

(** val api_inter : t -> t -> t option **)

let api_inter =
  inter

(** val api_combine : t -> t -> t **)

let api_combine =
  combine

(** val api_status_join : status -> status -> status **)

let api_status_join =
  status_join

(** val api_status_inter : status -> status -> status option **)

let api_status_inter =
  status_inter

(** val api_dangling : Zarith_shim.z -> alarm **)

let api_dangling =
  dangling

(** val api_uninit : Zarith_shim.z -> alarm **)

let api_uninit =
  uninit

(** val api_close_deref : Zarith_shim.z -> t -> t **)

let api_close_deref =
  close_deref

(** val api_copy_flags : Zarith_shim.z -> t -> (bool * bool) * t **)

let api_copy_flags lv s =
  let (fl, a) = indeterminate_copy lv (Value ()) s in ((fl.finit, fl.fesc), a)

(** val api_product_alarms : t -> t -> bool * t **)

let api_product_alarms =
  product_alarms

(** val api_emitted_expr : t -> t list -> bool * t **)

let api_emitted_expr =
  emitted_expr

(** val api_emitted_lval : Zarith_shim.z -> t -> t list -> bool * t **)

let api_emitted_lval =
  emitted_lval

(** val api_exec_c : stmt -> cstate list -> cstate list **)

let api_exec_c =
  exec_c

(** val api_run_c : stmt list -> cstate list -> cstate list **)

let api_run_c =
  run_c

(** val api_run_eq : stmt list -> eqstate -> eqstate **)

let api_run_eq =
  run_eq

(** val api_dangb : cstate -> Zarith_shim.z -> bool **)

let api_dangb =
  dangb

(** val api_cv_status : cstate list -> Zarith_shim.z -> status **)

let api_cv_status =
  cv_status

(** val api_in_class : eqstate -> Zarith_shim.z -> bool **)

let api_in_class =
  in_class

(** val api_eq_coop : eqstate -> Zarith_shim.z -> t **)

let api_eq_coop =
  eq_coop_fixed

(** val api_eq_coop_upstream : eqstate -> Zarith_shim.z -> t **)

let api_eq_coop_upstream =
  eq_coop_upstream

(** val api_read_alarms :
    cstate list -> eqstate -> Zarith_shim.z -> bool * t **)

let api_read_alarms s e x =
  read_alarms eq_coop_fixed s e x

(** val api_read_alarms_upstream :
    cstate list -> eqstate -> Zarith_shim.z -> bool * t **)

let api_read_alarms_upstream s e x =
  read_alarms eq_coop_upstream s e x

(** val api_kernel_defaults : warn_flags **)

let api_kernel_defaults =
  kernel_defaults

(** val api_kind_enabled : warn_flags -> alarm_kind -> bool **)

let api_kind_enabled =
  kind_enabled

(** val api_precision_domains : Zarith_shim.z -> domset **)

let api_precision_domains =
  precision_domains

(** val api_slevel_of_precision : Zarith_shim.z -> Zarith_shim.z **)

let api_slevel_of_precision n =
  table_get slevel_table n

(** val api_prec_set :
    bool -> Zarith_shim.z -> Zarith_shim.z vopt -> Zarith_shim.z vopt **)

let api_prec_set clear t0 o =
  vprec_set Zarith_shim.z_zero clear t0 o

(** val api_prec_set_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z opt -> Zarith_shim.z opt **)

let api_prec_set_upstream clear t0 o =
  prec_set Zarith_shim.z_eqb Zarith_shim.z_zero clear t0 o

(** val api_user_set :
    Zarith_shim.z -> Zarith_shim.z vopt -> Zarith_shim.z vopt **)

let api_user_set =
  vuser_set

(** val api_user_set_upstream :
    Zarith_shim.z -> Zarith_shim.z opt -> Zarith_shim.z opt **)

let api_user_set_upstream =
  user_set

(** val api_lhs_shift_msg : shift_dir -> shift_dir option **)

let api_lhs_shift_msg =
  lhs_shift_msg_fixed

(** val api_lhs_shift_msg_upstream : shift_dir -> shift_dir option **)

let api_lhs_shift_msg_upstream =
  lhs_shift_msg_upstream

(** val api_help_refers : cli_opt -> cli_opt list **)

let api_help_refers =
  help_refers_fixed

(** val api_help_refers_upstream : cli_opt -> cli_opt list **)

let api_help_refers_upstream =
  help_refers_upstream

(** val api_registered : cli_opt -> bool **)

let api_registered =
  registered

(** val api_view_of_bits : bits -> view **)

let api_view_of_bits =
  view_of_bits

(** val api_intern : Zarith_shim.z -> itab -> Zarith_shim.z * itab **)

let api_intern =
  intern

(** val api_empty_itab : itab **)

let api_empty_itab =
  empty_itab

(** val api_byte_itv :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_byte_itv =
  byte_itv

(** val api_over : zone option -> zone **)

let api_over =
  over

(** val api_under : zone option -> zone **)

let api_under =
  under

(** val api_covers_base :
    (Zarith_shim.z -> vinfo option) -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z list option -> Zarith_shim.z -> bool **)

let api_covers_base =
  covers_base

(** val api_hull :
    Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_hull =
  hull

(** val api_int_itv_to_core : int_itv_native -> int_itv_core **)

let api_int_itv_to_core =
  to_core

(** val api_int_itv_of_core : int_itv_core -> int_itv_native **)

let api_int_itv_of_core =
  of_core

(** val api_fval_to : fval_native -> fval_core **)

let api_fval_to =
  fval_to

(** val api_fval_of : fval_core -> fval_native **)

let api_fval_of =
  fval_of

(** val api_stub_mode : rmode -> rmode -> rmode **)

let api_stub_mode want cur =
  snd (stub want cur (fun _ -> Zarith_shim.z_zero))
