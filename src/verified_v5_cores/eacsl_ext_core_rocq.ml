
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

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

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n0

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

(** val firstn : int -> 'a1 list -> 'a1 list **)

let rec firstn n0 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n1 -> match l with
               | [] -> []
               | a :: l0 -> a :: (firstn n1 l0))
    n0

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

type contract_assumes = bool list

(** val contract_get_assumes : contract_assumes -> int -> bool **)

let contract_get_assumes bs idx =
  nth idx bs false

(** val list_set_bool : bool list -> int -> bool -> bool list **)

let rec list_set_bool bs idx v =
  match bs with
  | [] -> []
  | hd :: tl ->
    ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
       (fun _ -> v :: tl)
       (fun k -> hd :: (list_set_bool tl k v))
       idx)

(** val contract_set_assumes :
    contract_assumes -> int -> bool -> contract_assumes **)

let contract_set_assumes =
  list_set_bool

(** val partial_count_aux :
    contract_assumes -> int list -> Zarith_shim.z -> Zarith_shim.z **)

let rec partial_count_aux bs clause acc =
  if Zarith_shim.z_leb (Zarith_shim.z_2p Zarith_shim.z_one) acc
  then (Zarith_shim.z_2p Zarith_shim.z_one)
  else (match clause with
        | [] -> acc
        | idx :: tl ->
          let acc' =
            Zarith_shim.z_add acc
              (if contract_get_assumes bs idx
               then Zarith_shim.z_one
               else Zarith_shim.z_zero)
          in
          partial_count_aux bs tl acc')

(** val partial_count_behaviors :
    contract_assumes -> int list -> Zarith_shim.z **)

let partial_count_behaviors bs clause =
  partial_count_aux bs clause Zarith_shim.z_zero

(** val partial_count_behaviors_upstream :
    contract_assumes -> int list -> Zarith_shim.z **)

let partial_count_behaviors_upstream bs = function
| [] -> Zarith_shim.z_zero
| i0 :: l ->
  (match l with
   | [] ->
     if contract_get_assumes bs i0
     then Zarith_shim.z_one
     else Zarith_shim.z_zero
   | i1 :: _ ->
     Zarith_shim.z_add
       (if contract_get_assumes bs i0
        then Zarith_shim.z_one
        else Zarith_shim.z_zero)
       (if contract_get_assumes bs i1
        then Zarith_shim.z_one
        else Zarith_shim.z_zero))

(** val check_complete_with :
    (contract_assumes -> int list -> Zarith_shim.z) -> contract_assumes -> int
    list -> bool **)

let check_complete_with cnt bs clause =
  Zarith_shim.z_leb Zarith_shim.z_one (cnt bs clause)

(** val check_disjoint_with :
    (contract_assumes -> int list -> Zarith_shim.z) -> contract_assumes -> int
    list -> bool **)

let check_disjoint_with cnt bs clause =
  Zarith_shim.z_leb (cnt bs clause) Zarith_shim.z_one

(** val check_complete : contract_assumes -> int list -> bool **)

let check_complete =
  check_complete_with partial_count_behaviors

(** val check_disjoint : contract_assumes -> int list -> bool **)

let check_disjoint =
  check_disjoint_with partial_count_behaviors

type behavior_eval = { bhv_assumes : bool; bhv_requires : bool;
                       bhv_ensures : bool }

(** val eval_contract_pre :
    bool -> behavior_eval list -> int list list -> int list list -> bool **)

let eval_contract_pre def_req bhvs complete_clauses disjoint_clauses =
  let bs = map (fun b -> b.bhv_assumes) bhvs in
  (&&)
    ((&&)
      ((&&) def_req
        (forallb (fun b -> implb b.bhv_assumes b.bhv_requires) bhvs))
      (forallb (check_complete bs) complete_clauses))
    (forallb (check_disjoint bs) disjoint_clauses)

(** val eval_contract_post : bool -> behavior_eval list -> bool **)

let eval_contract_post def_ens bhvs =
  (&&) def_ens (forallb (fun b -> implb b.bhv_assumes b.bhv_ensures) bhvs)

type at_entry = { at_occ : int; at_syn : int; at_pre_val : bool }

(** val at_lookup_by_occ : at_entry list -> int -> bool option **)

let rec at_lookup_by_occ tbl occ =
  match tbl with
  | [] -> None
  | e :: tl ->
    if Nat.eqb e.at_occ occ
    then Some e.at_pre_val
    else at_lookup_by_occ tl occ

(** val at_eval_verified : at_entry list -> int -> int -> bool -> bool **)

let at_eval_verified tbl occ _ post_val =
  match at_lookup_by_occ tbl occ with
  | Some v -> v
  | None -> post_val

(** val at_last_occ_for_syn : at_entry list -> int -> (int * bool) option **)

let rec at_last_occ_for_syn tbl syn =
  match tbl with
  | [] -> None
  | e :: tl ->
    (match at_last_occ_for_syn tl syn with
     | Some r -> Some r
     | None ->
       if Nat.eqb e.at_syn syn then Some (e.at_occ, e.at_pre_val) else None)

(** val at_eval_upstream : at_entry list -> int -> int -> bool -> bool **)

let at_eval_upstream tbl occ syn post_val =
  match at_last_occ_for_syn tbl syn with
  | Some p -> let (occ', v) = p in if Nat.eqb occ' occ then v else post_val
  | None -> post_val

(** val at_flat_index :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let at_flat_index _ n0 i j =
  Zarith_shim.z_add (Zarith_shim.z_mul i n0) j

(** val at_flat_write_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let at_flat_write_upstream m _ i j =
  Zarith_shim.z_add (Zarith_shim.z_mul j m) i

(** val at_multivar_roundtrip_ok :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z) -> (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z) -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let at_multivar_roundtrip_ok write_idx read_idx m n0 =
  if (||) (Zarith_shim.z_leb m Zarith_shim.z_zero)
       (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
  then true
  else let cells =
         flat_map (fun i ->
           map (fun j ->
             Zarith_shim.z_eqb (write_idx m n0 i j) (read_idx m n0 i j))
             (map Z.of_nat (seq 0 (Z.to_nat n0))))
           (map Z.of_nat (seq 0 (Z.to_nat m)))
       in
       forallb (fun b -> b) cells

(** val gmp_old_verified :
    (int * Zarith_shim.z) list -> Zarith_shim.z list **)

let gmp_old_verified steps =
  map snd steps

(** val assoc_nat_z :
    (int * Zarith_shim.z) list -> int -> Zarith_shim.z option **)

let rec assoc_nat_z m k =
  match m with
  | [] -> None
  | p :: tl ->
    let (k', v) = p in if Nat.eqb k' k then Some v else assoc_nat_z tl k

(** val gmp_old_upstream_aux :
    (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list -> Zarith_shim.z
    list **)

let rec gmp_old_upstream_aux cache = function
| [] -> []
| p :: tl ->
  let (syn, v) = p in
  (match assoc_nat_z cache syn with
   | Some stale -> stale :: (gmp_old_upstream_aux cache tl)
   | None -> v :: (gmp_old_upstream_aux ((syn, v) :: cache) tl))

(** val gmp_old_upstream :
    (int * Zarith_shim.z) list -> Zarith_shim.z list **)

let gmp_old_upstream steps =
  gmp_old_upstream_aux [] steps

type ctrl_frame =
| FLoop of int list
| FSwitch of int list

(** val frame_locals : ctrl_frame -> int list **)

let frame_locals = function
| FLoop ls -> ls
| FSwitch ls -> ls

(** val continue_delete_vars : ctrl_frame list -> int list **)

let rec continue_delete_vars = function
| [] -> []
| c :: tl ->
  (match c with
   | FLoop ls -> ls
   | FSwitch ls -> app ls (continue_delete_vars tl))

(** val continue_delete_vars_upstream : ctrl_frame list -> int list **)

let continue_delete_vars_upstream = function
| [] -> []
| f :: _ -> frame_locals f

(** val call_callee_sees_init : bool -> bool -> bool **)

let call_callee_sees_init lv_init_before_call = function
| true -> true
| false -> lv_init_before_call

(** val call_after_init : bool -> bool -> bool **)

let call_after_init _ _ =
  true

(** val call_init_verified : bool -> bool * bool **)

let call_init_verified lv_init =
  ((call_callee_sees_init lv_init false), (call_after_init lv_init false))

(** val call_init_upstream : bool -> bool * bool **)

let call_init_upstream lv_init =
  ((call_callee_sees_init lv_init true), (call_after_init lv_init true))

type c_arith_ty =
| TyU32
| TyI32
| TyI64
| TyGmp

(** val c_arith_ty_eqb : c_arith_ty -> c_arith_ty -> bool **)

let c_arith_ty_eqb a b =
  match a with
  | TyU32 -> (match b with
              | TyU32 -> true
              | _ -> false)
  | TyI32 -> (match b with
              | TyI32 -> true
              | _ -> false)
  | TyI64 -> (match b with
              | TyI64 -> true
              | _ -> false)
  | TyGmp -> (match b with
              | TyGmp -> true
              | _ -> false)

(** val ty_fits : c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let ty_fits ty lo hi =
  match ty with
  | TyU32 ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
      (Zarith_shim.z_leb hi (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))))))))))))))))))))))))))))
  | TyI32 ->
    (&&)
      (Zarith_shim.z_leb (Zarith_shim.z_opp (Zarith_shim.z_2p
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
        Zarith_shim.z_one)))))))))))))))))))))))))))))))) lo)
      (Zarith_shim.z_leb hi (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))))))))))))))))))))))
  | TyI64 ->
    (&&)
      (Zarith_shim.z_leb (Zarith_shim.z_opp (Zarith_shim.z_2p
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
        (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        lo)
      (Zarith_shim.z_leb hi (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  | TyGmp -> true

(** val select_body_ty :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty **)

let select_body_ty lo hi k =
  if ty_fits TyU32 (Zarith_shim.z_add lo k) (Zarith_shim.z_add hi k)
  then TyU32
  else if ty_fits TyI32 (Zarith_shim.z_add lo k) (Zarith_shim.z_add hi k)
       then TyI32
       else if ty_fits TyI64 (Zarith_shim.z_add lo k) (Zarith_shim.z_add hi k)
            then TyI64
            else TyGmp

(** val eval_add_in_ty :
    c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let eval_add_in_ty ty x k =
  match ty with
  | TyU32 ->
    Zarith_shim.z_fmod (Zarith_shim.z_add x k) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))))))))))))))))))))))))))
  | TyI32 ->
    Zarith_shim.z_sub
      (Zarith_shim.z_fmod
        (Zarith_shim.z_add (Zarith_shim.z_add x k) (Zarith_shim.z_2p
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
        (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))))))))))))))))))))))))))))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))))))))))))))))))))))))))))
  | TyI64 ->
    Zarith_shim.z_sub
      (Zarith_shim.z_fmod
        (Zarith_shim.z_add (Zarith_shim.z_add x k) (Zarith_shim.z_2p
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
          (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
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
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p
        Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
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
  | TyGmp -> Zarith_shim.z_add x k

(** val eval_pred_add_lt :
    c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_pred_add_lt ty x k bound =
  Zarith_shim.z_ltb (eval_add_in_ty ty x k) bound

(** val logic_fn_body_ty_verified :
    c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty **)

let logic_fn_body_ty_verified param_ty1 lo1 hi1 param_ty2 lo2 hi2 k =
  if (&&)
       ((&&) (c_arith_ty_eqb param_ty1 param_ty2) (Zarith_shim.z_eqb lo1 lo2))
       (Zarith_shim.z_eqb hi1 hi2)
  then select_body_ty lo1 hi1 k
  else select_body_ty lo2 hi2 k

(** val logic_fn_body_ty_upstream :
    c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty **)

let logic_fn_body_ty_upstream param_ty1 lo1 hi1 param_ty2 lo2 hi2 k =
  if c_arith_ty_eqb param_ty1 param_ty2
  then select_body_ty lo1 hi1 k
  else select_body_ty lo2 hi2 k

(** val spec_half_odd_b : Zarith_shim.z -> bool **)

let spec_half_odd_b n0 =
  Zarith_shim.z_leb Zarith_shim.z_zero n0

type inv_op =
| InvAdd
| InvSub
| InvDiv

(** val mode_invert_complete_verified :
    inv_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let mode_invert_complete_verified op formal c =
  match op with
  | InvAdd -> Some (Zarith_shim.z_sub formal c)
  | InvSub -> Some (Zarith_shim.z_add formal c)
  | InvDiv -> None

(** val mode_invert_complete_upstream :
    inv_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let mode_invert_complete_upstream op formal c =
  match op with
  | InvAdd -> Some (Zarith_shim.z_sub formal c)
  | InvSub -> Some (Zarith_shim.z_add formal c)
  | InvDiv -> Some (Zarith_shim.z_mul formal c)

(** val half_odd_upstream : Zarith_shim.z -> bool **)

let half_odd_upstream n0 =
  let k = Zarith_shim.z_mul n0 (Zarith_shim.z_2p Zarith_shim.z_one) in
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
      (Zarith_shim.z_eqb
        (Zarith_shim.z_rem k (Zarith_shim.z_2p Zarith_shim.z_one))
        Zarith_shim.z_one))
    (Zarith_shim.z_eqb
      (Zarith_shim.z_quot k (Zarith_shim.z_2p Zarith_shim.z_one)) n0)

type eval_res =
| RTrue
| RFalse
| RRteDiv0

(** val eval_ctor_verified : Zarith_shim.z -> Zarith_shim.z -> eval_res **)

let eval_ctor_verified x tag =
  if Zarith_shim.z_eqb tag Zarith_shim.z_one
  then if Zarith_shim.z_eqb x Zarith_shim.z_zero
       then RRteDiv0
       else if Zarith_shim.z_eqb
                 (Zarith_shim.z_quot (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p Zarith_shim.z_one))) x)
                 (Zarith_shim.z_2p Zarith_shim.z_one)
            then RTrue
            else RFalse
  else RFalse

(** val eval_ctor_upstream : Zarith_shim.z -> Zarith_shim.z -> eval_res **)

let eval_ctor_upstream x tag =
  if Zarith_shim.z_eqb x Zarith_shim.z_zero
  then RRteDiv0
  else if Zarith_shim.z_eqb
            (Zarith_shim.z_quot (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one))) x)
            (Zarith_shim.z_2p Zarith_shim.z_one)
       then if Zarith_shim.z_eqb tag Zarith_shim.z_one then RTrue else RFalse
       else RFalse

type lterm =
| LTConst of Zarith_shim.z
| LTNumof of Zarith_shim.z * Zarith_shim.z
| LTSum of Zarith_shim.z * Zarith_shim.z
| LTCall of int

(** val has_numof : lterm -> bool **)

let has_numof = function
| LTNumof (_, _) -> true
| _ -> false

(** val normalize_lterm : lterm -> lterm **)

let normalize_lterm t = match t with
| LTNumof (lo, hi) -> LTSum (lo, hi)
| _ -> t

type logic_prog = { lp_funs : (int * lterm) list; lp_annots : lterm list }

(** val prog_has_numof : logic_prog -> bool **)

let prog_has_numof p =
  (||) (existsb (fun kv -> has_numof (snd kv)) p.lp_funs)
    (existsb has_numof p.lp_annots)

(** val normalize_prog_verified : logic_prog -> logic_prog **)

let normalize_prog_verified p =
  { lp_funs =
    (map (fun kv -> ((fst kv), (normalize_lterm (snd kv)))) p.lp_funs);
    lp_annots = (map normalize_lterm p.lp_annots) }

(** val normalize_prog_upstream : logic_prog -> logic_prog **)

let normalize_prog_upstream p =
  { lp_funs = p.lp_funs; lp_annots = (map normalize_lterm p.lp_annots) }

type array_cmp_plan = (c_arith_ty * c_arith_ty) * c_arith_ty

(** val array_cmp_type_safe : array_cmp_plan -> bool **)

let array_cmp_type_safe = function
| (p, a2) ->
  let (cmp_ty, a1) = p in
  (&&) (c_arith_ty_eqb cmp_ty a1) (c_arith_ty_eqb cmp_ty a2)

(** val array_cmp_plan_verified :
    bool -> c_arith_ty -> c_arith_ty -> array_cmp_plan **)

let array_cmp_plan_verified gmp_only t1 t2 =
  if gmp_only
  then ((TyGmp, TyGmp), TyGmp)
  else if c_arith_ty_eqb t1 t2
       then ((t1, t1), t1)
       else ((TyI64, TyI64), TyI64)

(** val array_cmp_plan_upstream :
    bool -> c_arith_ty -> c_arith_ty -> array_cmp_plan **)

let array_cmp_plan_upstream gmp_only t1 t2 =
  if gmp_only
  then ((TyGmp, t1), t2)
  else if c_arith_ty_eqb t1 t2
       then ((t1, t1), t1)
       else ((TyI64, TyI64), TyI64)

type il_exp =
| ILConst of c_arith_ty * Zarith_shim.z
| ILVar of c_arith_ty * Zarith_shim.z
| ILCoerce of c_arith_ty * il_exp
| ILIf of il_exp * il_exp * il_exp

(** val il_typeof : il_exp -> c_arith_ty **)

let rec il_typeof = function
| ILConst (ty, _) -> ty
| ILVar (ty, _) -> ty
| ILCoerce (dst, _) -> dst
| ILIf (_, e1, _) -> il_typeof e1

(** val il_strip_coerce : il_exp -> il_exp **)

let il_strip_coerce e = match e with
| ILCoerce (_, inner) -> inner
| _ -> e

(** val il_opt_verified : il_exp -> il_exp **)

let il_opt_verified e = match e with
| ILIf (c0, e1, e2) ->
  (match c0 with
   | ILConst (_, c) ->
     if Zarith_shim.z_eqb c Zarith_shim.z_zero then e2 else e1
   | _ -> e)
| _ -> e

(** val il_opt_upstream : il_exp -> il_exp **)

let il_opt_upstream e = match e with
| ILIf (c0, e1, e2) ->
  (match c0 with
   | ILConst (_, c) ->
     if Zarith_shim.z_eqb c Zarith_shim.z_zero
     then il_strip_coerce e2
     else il_strip_coerce e1
   | _ -> e)
| _ -> e

(** val il_eval_raw : il_exp -> Zarith_shim.z **)

let rec il_eval_raw = function
| ILConst (_, v) -> v
| ILVar (_, v) -> v
| ILCoerce (_, inner) -> il_eval_raw inner
| ILIf (c, e1, e2) ->
  if Zarith_shim.z_eqb (il_eval_raw c) Zarith_shim.z_zero
  then il_eval_raw e2
  else il_eval_raw e1

(** val c_convert_pair :
    c_arith_ty -> c_arith_ty -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let c_convert_pair t1 t2 v1 v2 =
  match t1 with
  | TyU32 ->
    (match t2 with
     | TyI32 ->
       ((Zarith_shim.z_fmod v1 (Zarith_shim.z_2p (Zarith_shim.z_2p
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
          Zarith_shim.z_one))))))))))))))))))))))))))))))))),
         (Zarith_shim.z_fmod v2 (Zarith_shim.z_2p (Zarith_shim.z_2p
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
           Zarith_shim.z_one))))))))))))))))))))))))))))))))))
     | _ -> (v1, v2))
  | TyI32 ->
    (match t2 with
     | TyU32 ->
       ((Zarith_shim.z_fmod v1 (Zarith_shim.z_2p (Zarith_shim.z_2p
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
          Zarith_shim.z_one))))))))))))))))))))))))))))))))),
         (Zarith_shim.z_fmod v2 (Zarith_shim.z_2p (Zarith_shim.z_2p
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
           Zarith_shim.z_one))))))))))))))))))))))))))))))))))
     | _ -> (v1, v2))
  | _ -> (v1, v2)

(** val il_eval_eq : il_exp -> il_exp -> bool **)

let il_eval_eq e1 e2 =
  let (v1, v2) =
    c_convert_pair (il_typeof e1) (il_typeof e2) (il_eval_raw e1)
      (il_eval_raw e2)
  in
  Zarith_shim.z_eqb v1 v2

(** val nat_mem : int -> int list -> bool **)

let rec nat_mem x = function
| [] -> false
| h :: t -> if Nat.eqb x h then true else nat_mem x t

(** val back_step : (int * int) list -> int list -> int list **)

let rec back_step edges s =
  match edges with
  | [] -> s
  | p :: tl ->
    let (dst, src) = p in
    let s' = back_step tl s in if nat_mem dst s' then src :: s' else s'

(** val back_iter : int -> (int * int) list -> int list -> int list **)

let rec back_iter k edges s =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> s)
    (fun k' -> back_step edges (back_iter k' edges s))
    k

(** val rot_edges : (int * int) list **)

let rot_edges =
  (0, (Stdlib.succ 0)) :: (((Stdlib.succ 0), (Stdlib.succ (Stdlib.succ
    0))) :: (((Stdlib.succ (Stdlib.succ 0)), 0) :: []))

(** val mtrack_rec_verified : int -> bool **)

let mtrack_rec_verified param_idx =
  nat_mem param_idx
    (back_iter (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))) rot_edges
      (0 :: []))

(** val mtrack_rec_upstream : int -> bool **)

let mtrack_rec_upstream param_idx =
  nat_mem param_idx (0 :: [])

(** val mtrack_seed_contract_verified : bool -> bool -> bool **)

let mtrack_seed_contract_verified has_contract _ =
  has_contract

(** val mtrack_seed_contract_upstream : bool -> bool -> bool **)

let mtrack_seed_contract_upstream =
  (&&)

(** val global_mark_ro_verified :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let global_mark_ro_verified g_addr _ =
  g_addr

(** val global_mark_ro_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let global_mark_ro_upstream _ g_val =
  g_val

type rte_outcome =
| RtePass
| RteCleanAbort
| RteRawUb

(** val rte_array_cmp_verified : Zarith_shim.z -> rte_outcome **)

let rte_array_cmp_verified d =
  if Zarith_shim.z_eqb d Zarith_shim.z_zero then RteCleanAbort else RtePass

(** val rte_array_cmp_upstream : Zarith_shim.z -> rte_outcome **)

let rte_array_cmp_upstream d =
  if Zarith_shim.z_eqb d Zarith_shim.z_zero then RteRawUb else RtePass

type tblock = { tb_base : Zarith_shim.z; tb_size : Zarith_shim.z;
                tb_origin_ts : Zarith_shim.z; tb_alive : bool }

type tstate = { ts_clock : Zarith_shim.z; ts_blocks : tblock list }

(** val tstate_origin_ts : tblock list -> Zarith_shim.z -> Zarith_shim.z **)

let rec tstate_origin_ts blks ptr =
  match blks with
  | [] -> Zarith_shim.z_zero
  | b :: tl ->
    if (&&) ((&&) b.tb_alive (Zarith_shim.z_leb b.tb_base ptr))
         (Zarith_shim.z_ltb ptr (Zarith_shim.z_add b.tb_base b.tb_size))
    then b.tb_origin_ts
    else tstate_origin_ts tl ptr

(** val tstate_alloc :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> tstate * Zarith_shim.z **)

let tstate_alloc st base sz =
  let ts = Zarith_shim.z_add st.ts_clock Zarith_shim.z_one in
  let b = { tb_base = base; tb_size = sz; tb_origin_ts = ts; tb_alive = true }
  in
  ({ ts_clock = ts; ts_blocks = (b :: st.ts_blocks) }, ts)

(** val tblocks_free : tblock list -> Zarith_shim.z -> tblock list **)

let rec tblocks_free blks base =
  match blks with
  | [] -> []
  | b :: tl ->
    if (&&) (Zarith_shim.z_eqb b.tb_base base) b.tb_alive
    then { tb_base = b.tb_base; tb_size = b.tb_size; tb_origin_ts =
           b.tb_origin_ts; tb_alive = false } :: tl
    else b :: (tblocks_free tl base)

(** val tstate_free : tstate -> Zarith_shim.z -> tstate **)

let tstate_free st base =
  { ts_clock = st.ts_clock; ts_blocks = (tblocks_free st.ts_blocks base) }

(** val temporal_valid : tstate -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let temporal_valid st ptr ref_ts =
  let ots = tstate_origin_ts st.ts_blocks ptr in
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero ots)
    (Zarith_shim.z_eqb ref_ts ots)

(** val temporal_assign_end_verified :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let temporal_assign_end_verified st base _ =
  tstate_origin_ts st.ts_blocks base

(** val temporal_assign_end_upstream :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let temporal_assign_end_upstream st _ rhs =
  tstate_origin_ts st.ts_blocks rhs

(** val temporal_vla_init_verified :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let temporal_vla_init_verified st base sz =
  let (st1, _) = tstate_alloc st base sz in
  let ref_ts = tstate_origin_ts st1.ts_blocks base in
  temporal_valid st1 base ref_ts

(** val temporal_vla_init_upstream :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let temporal_vla_init_upstream st base sz =
  let ref_ts = tstate_origin_ts st.ts_blocks base in
  let (st1, _) = tstate_alloc st base sz in temporal_valid st1 base ref_ts

(** val temporal_fp_call_verified :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let temporal_fp_call_verified _ _ ret_ref_ts =
  ret_ref_ts

(** val temporal_fp_call_upstream :
    tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let temporal_fp_call_upstream st ret_addr _ =
  tstate_origin_ts st.ts_blocks ret_addr

type bt_block = { bt_ptr : Zarith_shim.z; bt_size : Zarith_shim.z;
                  bt_readonly : bool; bt_freeable : bool;
                  bt_init_bits : bool list }

(** val bt_contains_ptr : bt_block -> Zarith_shim.z -> bool **)

let bt_contains_ptr b addr =
  (&&) (Zarith_shim.z_leb b.bt_ptr addr)
    ((||) (Zarith_shim.z_ltb addr (Zarith_shim.z_add b.bt_ptr b.bt_size))
      ((&&) (Zarith_shim.z_eqb b.bt_size Zarith_shim.z_zero)
        (Zarith_shim.z_eqb addr b.bt_ptr)))

type pt_tree =
| PTEmpty
| PTLeaf of bt_block
| PTNode of Zarith_shim.z * pt_tree * pt_tree

(** val pt_insert : pt_tree -> bt_block -> pt_tree **)

let rec pt_insert t b =
  match t with
  | PTEmpty -> PTLeaf b
  | PTLeaf b0 ->
    if Zarith_shim.z_eqb b.bt_ptr b0.bt_ptr
    then PTLeaf b
    else if Zarith_shim.z_ltb b.bt_ptr b0.bt_ptr
         then PTNode (b0.bt_ptr, (PTLeaf b), (PTLeaf b0))
         else PTNode (b.bt_ptr, (PTLeaf b0), (PTLeaf b))
  | PTNode (pv, l, r) ->
    if Zarith_shim.z_ltb b.bt_ptr pv
    then PTNode (pv, (pt_insert l b), r)
    else PTNode (pv, l, (pt_insert r b))

(** val pt_lookup : pt_tree -> Zarith_shim.z -> bt_block option **)

let rec pt_lookup t addr =
  match t with
  | PTEmpty -> None
  | PTLeaf b -> if Zarith_shim.z_eqb b.bt_ptr addr then Some b else None
  | PTNode (pv, l, r) ->
    if Zarith_shim.z_ltb addr pv then pt_lookup l addr else pt_lookup r addr

(** val pt_lookup_upstream : pt_tree -> Zarith_shim.z -> bt_block option **)

let pt_lookup_upstream _ _ =
  None

(** val pt_find : pt_tree -> Zarith_shim.z -> bt_block option **)

let rec pt_find t addr =
  match t with
  | PTEmpty -> None
  | PTLeaf b -> if bt_contains_ptr b addr then Some b else None
  | PTNode (pv, l, r) ->
    if Zarith_shim.z_leb pv addr
    then (match pt_find r addr with
          | Some b -> Some b
          | None -> pt_find l addr)
    else pt_find l addr

type safe_loc = { sl_addr : Zarith_shim.z; sl_size : Zarith_shim.z;
                  sl_writeable : bool; sl_freeable : bool;
                  sl_initialized : bool }

type bt_state = { bs_trie : pt_tree; bs_safelocs : safe_loc list }

(** val find_safeloc :
    safe_loc list -> Zarith_shim.z -> Zarith_shim.z -> safe_loc option **)

let rec find_safeloc sls addr sz =
  match sls with
  | [] -> None
  | sl :: tl ->
    if (&&) (Zarith_shim.z_leb sl.sl_addr addr)
         (Zarith_shim.z_leb (Zarith_shim.z_add addr sz)
           (Zarith_shim.z_add sl.sl_addr sl.sl_size))
    then Some sl
    else find_safeloc tl addr sz

(** val bt_valid : bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bt_valid st addr sz =
  if Zarith_shim.z_leb sz Zarith_shim.z_zero
  then true
  else (match find_safeloc st.bs_safelocs addr sz with
        | Some sl -> sl.sl_writeable
        | None ->
          (match pt_find st.bs_trie addr with
           | Some b ->
             (&&) (negb b.bt_readonly)
               (Zarith_shim.z_leb sz
                 (Zarith_shim.z_sub b.bt_size
                   (Zarith_shim.z_sub addr b.bt_ptr)))
           | None -> false))

(** val bt_valid_read : bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bt_valid_read st addr sz =
  if Zarith_shim.z_leb sz Zarith_shim.z_zero
  then true
  else (match find_safeloc st.bs_safelocs addr sz with
        | Some _ -> true
        | None ->
          (match pt_find st.bs_trie addr with
           | Some b ->
             Zarith_shim.z_leb sz
               (Zarith_shim.z_sub b.bt_size (Zarith_shim.z_sub addr b.bt_ptr))
           | None -> false))

(** val range_all_init : bool list -> int -> int -> bool **)

let rec range_all_init bits off len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun len' ->
    (&&) (nth off bits false) (range_all_init bits (Stdlib.succ off) len'))
    len

(** val block_all_init : bt_block -> bool **)

let block_all_init b =
  range_all_init b.bt_init_bits 0 (Z.to_nat b.bt_size)

(** val bt_initialized :
    bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bt_initialized st addr sz =
  if Zarith_shim.z_leb sz Zarith_shim.z_zero
  then true
  else (match find_safeloc st.bs_safelocs addr sz with
        | Some sl -> sl.sl_initialized
        | None ->
          (match pt_find st.bs_trie addr with
           | Some b ->
             let off = Zarith_shim.z_sub addr b.bt_ptr in
             if Zarith_shim.z_leb sz (Zarith_shim.z_sub b.bt_size off)
             then range_all_init b.bt_init_bits (Z.to_nat off) (Z.to_nat sz)
             else false
           | None -> false))

(** val bt_initialized_upstream :
    bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bt_initialized_upstream st addr sz =
  match find_safeloc st.bs_safelocs addr sz with
  | Some sl -> sl.sl_initialized
  | None ->
    (match pt_find st.bs_trie addr with
     | Some b ->
       if block_all_init b
       then true
       else range_all_init b.bt_init_bits
              (Z.to_nat (Zarith_shim.z_sub addr b.bt_ptr)) (Z.to_nat sz)
     | None -> false)

(** val stdout_safeloc : Zarith_shim.z -> safe_loc **)

let stdout_safeloc addr =
  { sl_addr = addr; sl_size = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))); sl_writeable = true;
    sl_freeable = false; sl_initialized = true }

(** val bt_memory_init_verified : Zarith_shim.z -> bt_state **)

let bt_memory_init_verified stdout_addr =
  { bs_trie = PTEmpty; bs_safelocs = ((stdout_safeloc stdout_addr) :: []) }

(** val bt_memory_init_upstream : Zarith_shim.z -> bt_state **)

let bt_memory_init_upstream _ =
  { bs_trie = PTEmpty; bs_safelocs = [] }

(** val bt_freeable_with :
    (pt_tree -> Zarith_shim.z -> bt_block option) -> bool -> bt_state ->
    Zarith_shim.z -> bool **)

let bt_freeable_with lookup safeloc_bug st addr =
  if Zarith_shim.z_eqb addr Zarith_shim.z_zero
  then false
  else (match find_safeloc st.bs_safelocs addr Zarith_shim.z_one with
        | Some sl -> if safeloc_bug then true else sl.sl_freeable
        | None ->
          (match lookup st.bs_trie addr with
           | Some b -> b.bt_freeable
           | None -> false))

(** val bt_freeable_verified : bt_state -> Zarith_shim.z -> bool **)

let bt_freeable_verified =
  bt_freeable_with pt_lookup false

(** val seg_freeable_upstream : bt_state -> Zarith_shim.z -> bool **)

let seg_freeable_upstream =
  bt_freeable_with pt_lookup true

(** val bt_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let bt_separated a1 sz1 a2 sz2 =
  (||)
    ((||)
      ((||) (Zarith_shim.z_leb sz1 Zarith_shim.z_zero)
        (Zarith_shim.z_leb sz2 Zarith_shim.z_zero))
      (Zarith_shim.z_leb (Zarith_shim.z_add a1 sz1) a2))
    (Zarith_shim.z_leb (Zarith_shim.z_add a2 sz2) a1)

(** val bt_block_length :
    bt_state -> Zarith_shim.z -> Zarith_shim.z option **)

let bt_block_length st addr =
  match find_safeloc st.bs_safelocs addr Zarith_shim.z_one with
  | Some sl -> Some sl.sl_size
  | None -> option_map (fun b -> b.bt_size) (pt_find st.bs_trie addr)

(** val bt_base_addr : bt_state -> Zarith_shim.z -> Zarith_shim.z option **)

let bt_base_addr st addr =
  match find_safeloc st.bs_safelocs addr Zarith_shim.z_one with
  | Some sl -> Some sl.sl_addr
  | None -> option_map (fun b -> b.bt_ptr) (pt_find st.bs_trie addr)

(** val bt_offset : bt_state -> Zarith_shim.z -> Zarith_shim.z option **)

let bt_offset st addr =
  option_map (fun base -> Zarith_shim.z_sub addr base) (bt_base_addr st addr)

(** val object_pointer_verified :
    bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let object_pointer_verified st addr sz =
  (||)
    ((||) (Zarith_shim.z_eqb addr Zarith_shim.z_zero)
      (bt_valid_read st addr sz))
    (bt_valid_read st (Zarith_shim.z_sub addr sz) sz)

(** val object_pointer_upstream :
    bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let object_pointer_upstream st addr sz =
  (||) (bt_valid st addr sz) (bt_valid st (Zarith_shim.z_sub addr sz) sz)

(** val libc_memcpy_init_verified : bool list -> int -> bool list **)

let libc_memcpy_init_verified src_init n0 =
  firstn n0 src_init

(** val libc_memcpy_init_upstream : bool list -> int -> bool list **)

let libc_memcpy_init_upstream _ n0 =
  repeat true n0

(** val has_nul_within : Zarith_shim.z list -> int -> bool **)

let rec has_nul_within bytes n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> false)
    (fun n' ->
    match bytes with
    | [] -> false
    | b :: tl ->
      (||) (Zarith_shim.z_eqb b Zarith_shim.z_zero) (has_nul_within tl n'))
    n0

(** val has_nul_any : Zarith_shim.z list -> bool **)

let has_nul_any bytes =
  existsb (fun b -> Zarith_shim.z_eqb b Zarith_shim.z_zero) bytes

(** val libc_strncat_src_ok_verified : Zarith_shim.z list -> int -> bool **)

let libc_strncat_src_ok_verified src n0 =
  (||) (has_nul_within src n0) (Nat.leb n0 (length src))

(** val libc_strncat_src_ok_upstream : Zarith_shim.z list -> int -> bool **)

let libc_strncat_src_ok_upstream src _ =
  has_nul_any src

(** val stdio_argno_verified : Zarith_shim.z -> bool -> Zarith_shim.z **)

let stdio_argno_verified ind _ =
  ind

(** val stdio_argno_upstream : Zarith_shim.z -> bool -> Zarith_shim.z **)

let stdio_argno_upstream ind = function
| true -> Zarith_shim.z_zero
| false -> ind

(** val string_memcmp_ok_verified :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let string_memcmp_ok_verified valid1 valid2 _ _ _ =
  (&&) valid1 valid2

(** val string_memcmp_ok_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let string_memcmp_ok_upstream valid1 valid2 a1 a2 n0 =
  (&&) ((&&) valid1 valid2) (bt_separated a1 n0 a2 n0)

(** val ty_of_z : Zarith_shim.z -> c_arith_ty **)

let ty_of_z z0 =
  if Zarith_shim.z_eqb z0 Zarith_shim.z_zero
  then TyU32
  else if Zarith_shim.z_eqb z0 Zarith_shim.z_one
       then TyI32
       else if Zarith_shim.z_eqb z0 (Zarith_shim.z_2p Zarith_shim.z_one)
            then TyI64
            else TyGmp

(** val inv_op_of_z : Zarith_shim.z -> inv_op **)

let inv_op_of_z z0 =
  if Zarith_shim.z_eqb z0 Zarith_shim.z_zero
  then InvAdd
  else if Zarith_shim.z_eqb z0 Zarith_shim.z_one then InvSub else InvDiv

(** val z_of_eval_res : eval_res -> Zarith_shim.z **)

let z_of_eval_res = function
| RTrue -> Zarith_shim.z_one
| RFalse -> Zarith_shim.z_zero
| RRteDiv0 -> Zarith_shim.z_opp Zarith_shim.z_one

(** val z_of_rte_outcome : rte_outcome -> Zarith_shim.z **)

let z_of_rte_outcome = function
| RtePass -> Zarith_shim.z_zero
| RteCleanAbort -> Zarith_shim.z_one
| RteRawUb -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val lterm_of_z :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> lterm **)

let lterm_of_z tag lo hi =
  if Zarith_shim.z_eqb tag Zarith_shim.z_zero
  then LTConst lo
  else if Zarith_shim.z_eqb tag Zarith_shim.z_one
       then LTNumof (lo, hi)
       else if Zarith_shim.z_eqb tag (Zarith_shim.z_2p Zarith_shim.z_one)
            then LTSum (lo, hi)
            else LTCall (Z.to_nat lo)

(** val build_trie :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    pt_tree **)

let rec build_trie = function
| [] -> PTEmpty
| p :: tl ->
  let (p0, bits) = p in
  let (p1, fr) = p0 in
  let (p2, ro) = p1 in
  let (addr, sz) = p2 in
  pt_insert (build_trie tl) { bt_ptr = addr; bt_size = sz; bt_readonly = ro;
    bt_freeable = fr; bt_init_bits = bits }

(** val build_bt_state :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    bt_state **)

let build_bt_state blks sls =
  { bs_trie = (build_trie blks); bs_safelocs =
    (map (fun pat ->
      let (y, i) = pat in
      let (y0, f) = y in
      let (y1, w) = y0 in
      let (a, s) = y1 in
      { sl_addr = a; sl_size = s; sl_writeable = w; sl_freeable = f;
      sl_initialized = i }) sls) }

(** val api_contract_get_assumes : bool list -> int -> bool **)

let api_contract_get_assumes =
  contract_get_assumes

(** val api_contract_set_assumes : bool list -> int -> bool -> bool list **)

let api_contract_set_assumes =
  contract_set_assumes

(** val api_partial_count_behaviors :
    bool list -> int list -> Zarith_shim.z **)

let api_partial_count_behaviors =
  partial_count_behaviors

(** val api_partial_count_behaviors_upstream :
    bool list -> int list -> Zarith_shim.z **)

let api_partial_count_behaviors_upstream =
  partial_count_behaviors_upstream

(** val api_check_complete : bool list -> int list -> bool **)

let api_check_complete =
  check_complete

(** val api_check_disjoint : bool list -> int list -> bool **)

let api_check_disjoint =
  check_disjoint

(** val api_eval_contract_pre :
    bool -> ((bool * bool) * bool) list -> int list list -> int list list ->
    bool **)

let api_eval_contract_pre def_req bhvs cc dc =
  eval_contract_pre def_req
    (map (fun pat ->
      let (y, e) = pat in
      let (a, r) = y in { bhv_assumes = a; bhv_requires = r; bhv_ensures = e })
      bhvs)
    cc dc

(** val api_eval_contract_post :
    bool -> ((bool * bool) * bool) list -> bool **)

let api_eval_contract_post def_ens bhvs =
  eval_contract_post def_ens
    (map (fun pat ->
      let (y, e) = pat in
      let (a, r) = y in { bhv_assumes = a; bhv_requires = r; bhv_ensures = e })
      bhvs)

(** val api_at_eval :
    ((int * int) * bool) list -> int -> int -> bool -> bool **)

let api_at_eval tbl occ syn post =
  at_eval_verified
    (map (fun pat ->
      let (y, p) = pat in
      let (o, s) = y in { at_occ = o; at_syn = s; at_pre_val = p }) tbl)
    occ syn post

(** val api_at_eval_upstream :
    ((int * int) * bool) list -> int -> int -> bool -> bool **)

let api_at_eval_upstream tbl occ syn post =
  at_eval_upstream
    (map (fun pat ->
      let (y, p) = pat in
      let (o, s) = y in { at_occ = o; at_syn = s; at_pre_val = p }) tbl)
    occ syn post

(** val api_at_multivar_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_at_multivar_ok m n0 =
  at_multivar_roundtrip_ok at_flat_index at_flat_index m n0

(** val api_at_multivar_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_at_multivar_ok_upstream m n0 =
  at_multivar_roundtrip_ok at_flat_write_upstream at_flat_index m n0

(** val api_at_gmp_old : (int * Zarith_shim.z) list -> Zarith_shim.z list **)

let api_at_gmp_old =
  gmp_old_verified

(** val api_at_gmp_old_upstream :
    (int * Zarith_shim.z) list -> Zarith_shim.z list **)

let api_at_gmp_old_upstream =
  gmp_old_upstream

(** val api_continue_delete_vars : int list -> int list -> int list **)

let api_continue_delete_vars sw_ls loop_ls =
  continue_delete_vars ((FSwitch sw_ls) :: ((FLoop loop_ls) :: []))

(** val api_continue_delete_vars_upstream :
    int list -> int list -> int list **)

let api_continue_delete_vars_upstream sw_ls loop_ls =
  continue_delete_vars_upstream ((FSwitch sw_ls) :: ((FLoop loop_ls) :: []))

(** val api_call_init : bool -> bool * bool **)

let api_call_init =
  call_init_verified

(** val api_call_init_upstream : bool -> bool * bool **)

let api_call_init_upstream =
  call_init_upstream

(** val api_logic_fn_eval :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_logic_fn_eval t1 lo1 hi1 t2 lo2 hi2 x k bound =
  eval_pred_add_lt
    (logic_fn_body_ty_verified (ty_of_z t1) lo1 hi1 (ty_of_z t2) lo2 hi2 k) x
    k bound

(** val api_logic_fn_eval_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_logic_fn_eval_upstream t1 lo1 hi1 t2 lo2 hi2 x k bound =
  eval_pred_add_lt
    (logic_fn_body_ty_upstream (ty_of_z t1) lo1 hi1 (ty_of_z t2) lo2 hi2 k) x
    k bound

(** val api_inductive_invert :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inductive_invert op formal c =
  mode_invert_complete_verified (inv_op_of_z op) formal c

(** val api_inductive_invert_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_inductive_invert_upstream op formal c =
  mode_invert_complete_upstream (inv_op_of_z op) formal c

(** val api_half_odd_spec : Zarith_shim.z -> bool **)

let api_half_odd_spec =
  spec_half_odd_b

(** val api_half_odd_upstream : Zarith_shim.z -> bool **)

let api_half_odd_upstream =
  half_odd_upstream

(** val api_inductive_ctor :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_inductive_ctor x tag =
  z_of_eval_res (eval_ctor_verified x tag)

(** val api_inductive_ctor_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_inductive_ctor_upstream x tag =
  z_of_eval_res (eval_ctor_upstream x tag)

(** val api_normalize_prog_has_numof :
    (int * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z)) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_normalize_prog_has_numof funs anns =
  let p = { lp_funs =
    (map (fun pat ->
      let (k, y) = pat in
      let (y0, hi) = y in let (tg, lo) = y0 in (k, (lterm_of_z tg lo hi)))
      funs);
    lp_annots =
    (map (fun pat ->
      let (y, hi) = pat in let (tg, lo) = y in lterm_of_z tg lo hi) anns) }
  in
  prog_has_numof (normalize_prog_verified p)

(** val api_normalize_prog_has_numof_upstream :
    (int * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z)) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_normalize_prog_has_numof_upstream funs anns =
  let p = { lp_funs =
    (map (fun pat ->
      let (k, y) = pat in
      let (y0, hi) = y in let (tg, lo) = y0 in (k, (lterm_of_z tg lo hi)))
      funs);
    lp_annots =
    (map (fun pat ->
      let (y, hi) = pat in let (tg, lo) = y in lterm_of_z tg lo hi) anns) }
  in
  prog_has_numof (normalize_prog_upstream p)

(** val api_array_cmp_safe :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_array_cmp_safe gmp_only t1 t2 =
  array_cmp_type_safe
    (array_cmp_plan_verified gmp_only (ty_of_z t1) (ty_of_z t2))

(** val api_array_cmp_safe_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_array_cmp_safe_upstream gmp_only t1 t2 =
  array_cmp_type_safe
    (array_cmp_plan_upstream gmp_only (ty_of_z t1) (ty_of_z t2))

(** val api_interlang_if_eq :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_interlang_if_eq c x_val other_val u_val =
  let e = ILIf ((ILConst (TyI32, c)), (ILCoerce (TyI64, (ILVar (TyI32,
    x_val)))), (ILConst (TyI64, other_val)))
  in
  il_eval_eq (il_opt_verified e) (ILVar (TyU32, u_val))

(** val api_interlang_if_eq_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_interlang_if_eq_upstream c x_val other_val u_val =
  let e = ILIf ((ILConst (TyI32, c)), (ILCoerce (TyI64, (ILVar (TyI32,
    x_val)))), (ILConst (TyI64, other_val)))
  in
  il_eval_eq (il_opt_upstream e) (ILVar (TyU32, u_val))

(** val api_relevance_back_iter :
    int -> (int * int) list -> int list -> int list **)

let api_relevance_back_iter =
  back_iter

(** val api_mtrack_rec : int -> bool **)

let api_mtrack_rec =
  mtrack_rec_verified

(** val api_mtrack_rec_upstream : int -> bool **)

let api_mtrack_rec_upstream =
  mtrack_rec_upstream

(** val api_mtrack_seed_contract : bool -> bool -> bool **)

let api_mtrack_seed_contract =
  mtrack_seed_contract_verified

(** val api_mtrack_seed_contract_upstream : bool -> bool -> bool **)

let api_mtrack_seed_contract_upstream =
  mtrack_seed_contract_upstream

(** val api_global_mark_ro :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_global_mark_ro =
  global_mark_ro_verified

(** val api_global_mark_ro_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_global_mark_ro_upstream =
  global_mark_ro_upstream

(** val api_rte_array_cmp : Zarith_shim.z -> Zarith_shim.z **)

let api_rte_array_cmp d =
  z_of_rte_outcome (rte_array_cmp_verified d)

(** val api_rte_array_cmp_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_rte_array_cmp_upstream d =
  z_of_rte_outcome (rte_array_cmp_upstream d)

(** val api_temporal_uaf_reuse :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool * bool **)

let api_temporal_uaf_reuse clk base sz =
  let st0 = { ts_clock = clk; ts_blocks = [] } in
  let (st1, ts1) = tstate_alloc st0 base sz in
  let st2 = tstate_free st1 base in
  let (st3, ts2) = tstate_alloc st2 base sz in
  ((temporal_valid st3 base ts1), (temporal_valid st3 base ts2))

(** val api_temporal_one_past_end :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_one_past_end clk base sz =
  let (st1, _) = tstate_alloc { ts_clock = clk; ts_blocks = [] } base sz in
  let ref_ts =
    temporal_assign_end_verified st1 base (Zarith_shim.z_add base sz)
  in
  temporal_valid st1
    (Zarith_shim.z_sub (Zarith_shim.z_add base sz) Zarith_shim.z_one) ref_ts

(** val api_temporal_one_past_end_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_one_past_end_upstream clk base sz =
  let (st1, _) = tstate_alloc { ts_clock = clk; ts_blocks = [] } base sz in
  let ref_ts =
    temporal_assign_end_upstream st1 base (Zarith_shim.z_add base sz)
  in
  temporal_valid st1
    (Zarith_shim.z_sub (Zarith_shim.z_add base sz) Zarith_shim.z_one) ref_ts

(** val api_temporal_vla_init :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_vla_init clk base sz =
  temporal_vla_init_verified { ts_clock = clk; ts_blocks = [] } base sz

(** val api_temporal_vla_init_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_vla_init_upstream clk base sz =
  temporal_vla_init_upstream { ts_clock = clk; ts_blocks = [] } base sz

(** val api_temporal_fp_call :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_fp_call clk base sz =
  let (st1, ts1) = tstate_alloc { ts_clock = clk; ts_blocks = [] } base sz in
  let st2 = tstate_free st1 base in
  let (st3, _) = tstate_alloc st2 base sz in
  let res_ts = temporal_fp_call_verified st3 base ts1 in
  temporal_valid st3 base res_ts

(** val api_temporal_fp_call_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_temporal_fp_call_upstream clk base sz =
  let (st1, ts1) = tstate_alloc { ts_clock = clk; ts_blocks = [] } base sz in
  let st2 = tstate_free st1 base in
  let (st3, _) = tstate_alloc st2 base sz in
  let res_ts = temporal_fp_call_upstream st3 base ts1 in
  temporal_valid st3 base res_ts

(** val api_pt_lookup :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_pt_lookup blks addr =
  option_map (fun b -> b.bt_size) (pt_lookup (build_trie blks) addr)

(** val api_pt_lookup_upstream :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_pt_lookup_upstream blks addr =
  option_map (fun b -> b.bt_size) (pt_lookup_upstream (build_trie blks) addr)

(** val api_pt_find :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_pt_find blks addr =
  option_map (fun b -> b.bt_ptr) (pt_find (build_trie blks) addr)

(** val api_bt_valid :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bt_valid blks sls addr sz =
  bt_valid (build_bt_state blks sls) addr sz

(** val api_bt_valid_read :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bt_valid_read blks sls addr sz =
  bt_valid_read (build_bt_state blks sls) addr sz

(** val api_bt_initialized :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bt_initialized blks sls addr sz =
  bt_initialized (build_bt_state blks sls) addr sz

(** val api_bt_initialized_upstream :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bt_initialized_upstream blks sls addr sz =
  bt_initialized_upstream (build_bt_state blks sls) addr sz

(** val api_bt_safeloc_valid : Zarith_shim.z -> bool **)

let api_bt_safeloc_valid stdout_addr =
  bt_valid (bt_memory_init_verified stdout_addr) stdout_addr (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val api_bt_safeloc_valid_upstream : Zarith_shim.z -> bool **)

let api_bt_safeloc_valid_upstream stdout_addr =
  bt_valid (bt_memory_init_upstream stdout_addr) stdout_addr (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))

(** val api_freeable_safeloc : Zarith_shim.z -> bool **)

let api_freeable_safeloc stdout_addr =
  bt_freeable_verified (bt_memory_init_verified stdout_addr) stdout_addr

(** val api_freeable_safeloc_upstream : Zarith_shim.z -> bool **)

let api_freeable_safeloc_upstream stdout_addr =
  seg_freeable_upstream (bt_memory_init_verified stdout_addr) stdout_addr

(** val api_bt_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_bt_separated =
  bt_separated

(** val api_bt_block_length :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_bt_block_length blks sls addr =
  bt_block_length (build_bt_state blks sls) addr

(** val api_bt_offset :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z option **)

let api_bt_offset blks sls addr =
  bt_offset (build_bt_state blks sls) addr

(** val api_object_pointer :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_object_pointer blks sls addr sz =
  object_pointer_verified (build_bt_state blks sls) addr sz

(** val api_object_pointer_upstream :
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
    ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_object_pointer_upstream blks sls addr sz =
  object_pointer_upstream (build_bt_state blks sls) addr sz

(** val api_libc_memcpy_init : bool list -> int -> bool list **)

let api_libc_memcpy_init =
  libc_memcpy_init_verified

(** val api_libc_memcpy_init_upstream : bool list -> int -> bool list **)

let api_libc_memcpy_init_upstream =
  libc_memcpy_init_upstream

(** val api_libc_strncat_src_ok : Zarith_shim.z list -> int -> bool **)

let api_libc_strncat_src_ok =
  libc_strncat_src_ok_verified

(** val api_libc_strncat_src_ok_upstream :
    Zarith_shim.z list -> int -> bool **)

let api_libc_strncat_src_ok_upstream =
  libc_strncat_src_ok_upstream

(** val api_stdio_argno : Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_stdio_argno =
  stdio_argno_verified

(** val api_stdio_argno_upstream : Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_stdio_argno_upstream =
  stdio_argno_upstream

(** val api_string_memcmp_ok :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_string_memcmp_ok =
  string_memcmp_ok_verified

(** val api_string_memcmp_ok_upstream :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_string_memcmp_ok_upstream =
  string_memcmp_ok_upstream
