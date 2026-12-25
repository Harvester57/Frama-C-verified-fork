
(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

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

module Coq_Pos =
 struct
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

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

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

(** val wg_cabs : Zarith_shim.z -> Zarith_shim.z **)

let wg_cabs x =
  if Zarith_shim.z_leb Zarith_shim.z_zero x then x else Zarith_shim.z_opp x

(** val wg_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_pow_int_ok x y =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero x)
    (Zarith_shim.z_leb Zarith_shim.z_zero y)

(** val wg_pow_int :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let wg_pow_int x y =
  if wg_pow_int_ok x y then Some (Zarith_shim.z_pow x y) else None

(** val wg_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let wg_arctrig_domain_ok num den =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero den)
    (Zarith_shim.z_leb (Zarith_shim.z_abs num) den)

type ref_access =
| RANone
| RARef
| RAArray
| RAValue
| RAAddr

(** val ra_rank : ref_access -> int **)

let ra_rank = function
| RANone -> 0
| RARef -> Stdlib.succ 0
| RAArray -> Stdlib.succ (Stdlib.succ 0)
| RAValue -> Stdlib.succ (Stdlib.succ (Stdlib.succ 0))
| RAAddr -> Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))

(** val ra_cup : ref_access -> ref_access -> ref_access **)

let ra_cup a b =
  if (<) (ra_rank a) (ra_rank b) then b else a

(** val ra_eqb : ref_access -> ref_access -> bool **)

let ra_eqb a b =
  (=) (ra_rank a) (ra_rank b)

type fn_usage_info = { fn_id : int; fn_code_usage : (int * ref_access) list;
                       fn_spec_globals : (int * ref_access) list;
                       fn_callees : int list }

(** val lookup_ra : int -> (int * ref_access) list -> ref_access **)

let rec lookup_ra x = function
| [] -> RANone
| p :: tl ->
  let (y, a) = p in
  if (=) x y then ra_cup a (lookup_ra x tl) else lookup_ra x tl

(** val find_fn : int -> fn_usage_info list -> fn_usage_info option **)

let rec find_fn f = function
| [] -> None
| info :: tl -> if (=) info.fn_id f then Some info else find_fn f tl

type usage_map = int -> int -> ref_access

(** val callee_contrib :
    fn_usage_info list -> usage_map -> int -> int -> ref_access **)

let callee_contrib prog u x g =
  match find_fn g prog with
  | Some ginfo -> ra_cup (lookup_ra x ginfo.fn_spec_globals) (u g x)
  | None -> RANone

(** val propagate_spec_once : fn_usage_info list -> usage_map -> usage_map **)

let propagate_spec_once prog u f x =
  match find_fn f prog with
  | Some info ->
    fold_left (fun acc g -> ra_cup acc (callee_contrib prog u x g))
      info.fn_callees (u f x)
  | None -> u f x

(** val refusage_init_spec_only : fn_usage_info list -> usage_map **)

let refusage_init_spec_only prog f x =
  match find_fn f prog with
  | Some info ->
    ra_cup (lookup_ra x info.fn_code_usage) (lookup_ra x info.fn_spec_globals)
  | None -> RANone

(** val iterate_prop : int -> fn_usage_info list -> usage_map -> usage_map **)

let rec iterate_prop fuel prog u =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> u)
    (fun k -> iterate_prop k prog (propagate_spec_once prog u))
    fuel

(** val tu_global_addrof : fn_usage_info list -> int -> ref_access **)

let tu_global_addrof prog x =
  fold_left (fun acc info ->
    if ra_eqb (lookup_ra x info.fn_code_usage) RAAddr then RAAddr else acc)
    prog RANone

(** val refusage_fixed : fn_usage_info list -> usage_map **)

let refusage_fixed prog =
  let fp = iterate_prop (length prog) prog (refusage_init_spec_only prog) in
  (fun f x -> ra_cup (fp f x) (tu_global_addrof prog x))

type var_place =
| VP_CVAL
| VP_HEAP

(** val place_of_access : ref_access -> var_place **)

let place_of_access = function
| RAAddr -> VP_HEAP
| _ -> VP_CVAL

type arg_model =
| AMLocVar of int
| AMValVar of int
| AMEmpty

(** val arg_e_value : arg_model -> (int * ref_access) list **)

let arg_e_value = function
| AMLocVar x -> (x, RAAddr) :: []
| AMValVar x -> (x, RAValue) :: []
| AMEmpty -> []

(** val arg_load : arg_model -> (int * ref_access) list **)

let arg_load = function
| AMLocVar x -> (x, RAValue) :: []
| AMValVar x -> (x, RARef) :: []
| AMEmpty -> []

(** val wg_refusage_param_fixed :
    ref_access -> arg_model -> (int * ref_access) list **)

let wg_refusage_param_fixed a m =
  match a with
  | RANone -> []
  | RARef -> arg_load m
  | RAArray -> arg_load m
  | _ -> arg_e_value m

type vset_atom =
| VSEmpty
| VSSingle of Zarith_shim.z
| VSRange of Zarith_shim.z option * Zarith_shim.z option
| VSDescr of (Zarith_shim.z * bool) list

(** val vset_is_empty_fixed : vset_atom -> bool **)

let vset_is_empty_fixed = function
| VSEmpty -> true
| VSSingle _ -> false
| VSRange (lo, hi) ->
  (match lo with
   | Some a -> (match hi with
                | Some b -> Zarith_shim.z_ltb b a
                | None -> false)
   | None -> false)
| VSDescr entries -> forallb (fun p -> negb (snd p)) entries

type ptr_seg = { ps_base : Zarith_shim.z; ps_lo : Zarith_shim.z;
                 ps_hi : Zarith_shim.z }

(** val seg_in : Zarith_shim.z -> Zarith_shim.z -> ptr_seg -> bool **)

let seg_in b o s =
  (&&) ((&&) (Zarith_shim.z_eqb b s.ps_base) (Zarith_shim.z_leb s.ps_lo o))
    (Zarith_shim.z_leb o s.ps_hi)

(** val ptr_set_mem :
    Zarith_shim.z -> Zarith_shim.z -> ptr_seg list -> bool **)

let ptr_set_mem b o rs =
  existsb (seg_in b o) rs

(** val seg_covered_points :
    Zarith_shim.z -> Zarith_shim.z -> int -> ptr_seg list -> bool **)

let rec seg_covered_points b o cnt rb =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k ->
    (&&) (ptr_set_mem b o rb)
      (seg_covered_points b (Zarith_shim.z_add o Zarith_shim.z_one) k rb))
    cnt

(** val seg_in_union : ptr_seg -> ptr_seg list -> bool **)

let seg_in_union s rb =
  if Zarith_shim.z_ltb s.ps_hi s.ps_lo
  then true
  else seg_covered_points s.ps_base s.ps_lo
         (Z.to_nat
           (Zarith_shim.z_add (Zarith_shim.z_sub s.ps_hi s.ps_lo)
             Zarith_shim.z_one))
         rb

(** val wg_ptr_subset_fixed : ptr_seg list -> ptr_seg list -> bool **)

let wg_ptr_subset_fixed ra rb =
  forallb (fun s -> seg_in_union s rb) ra

type rte_kind =
| RTE_MemAccess
| RTE_DivMod
| RTE_SignedOverflow
| RTE_FloatToInt
| RTE_SpecialFloat

(** val all_rtes : rte_kind list **)

let all_rtes =
  RTE_MemAccess :: (RTE_DivMod :: (RTE_SignedOverflow :: (RTE_FloatToInt :: (RTE_SpecialFloat :: []))))

(** val wprte_missing_fixed :
    (rte_kind -> bool) -> (rte_kind -> bool) -> bool **)

let wprte_missing_fixed opt_on computed =
  existsb (fun k -> (&&) (opt_on k) (negb (computed k))) all_rtes

type lb_kind =
| KB
| KZ
| KR
| KI of Zarith_shim.z
| KF of Zarith_shim.z
| KA

(** val lb_kind_eqb : lb_kind -> lb_kind -> bool **)

let lb_kind_eqb a b =
  match a with
  | KB -> (match b with
           | KB -> true
           | _ -> false)
  | KZ -> (match b with
           | KZ -> true
           | _ -> false)
  | KR -> (match b with
           | KR -> true
           | _ -> false)
  | KI w1 -> (match b with
              | KI w2 -> Zarith_shim.z_eqb w1 w2
              | _ -> false)
  | KF w1 -> (match b with
              | KF w2 -> Zarith_shim.z_eqb w1 w2
              | _ -> false)
  | KA -> (match b with
           | KA -> true
           | _ -> false)

(** val lb_kinds_eqb : lb_kind list -> lb_kind list -> bool **)

let rec lb_kinds_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: t1 ->
    (match l2 with
     | [] -> false
     | y :: t2 -> (&&) (lb_kind_eqb x y) (lb_kinds_eqb t1 t2))

type acsl_type =
| ATBool
| ATInt
| ATReal
| ATCInt of Zarith_shim.z
| ATCFloat of Zarith_shim.z
| ATOther

(** val lkind_of_acsl : acsl_type -> lb_kind **)

let lkind_of_acsl = function
| ATBool -> KB
| ATInt -> KZ
| ATReal -> KR
| ATCInt w -> KI w
| ATCFloat w -> KF w
| ATOther -> KA

(** val driver_kind_fixed : acsl_type -> lb_kind **)

let driver_kind_fixed =
  lkind_of_acsl

type driver_table = ((int * lb_kind list) * int) list

(** val driver_lookup : driver_table -> int -> lb_kind list -> int option **)

let rec driver_lookup tbl name ks =
  match tbl with
  | [] -> None
  | p :: tl ->
    let (p0, link) = p in
    let (n0, sig_ks) = p0 in
    if (&&) ((=) name n0) (lb_kinds_eqb ks sig_ks)
    then Some link
    else driver_lookup tl name ks

(** val driver_register :
    (acsl_type -> lb_kind) -> driver_table -> int -> acsl_type list -> int ->
    driver_table **)

let driver_register kind_fn tbl name args link =
  ((name, (map kind_fn args)), link) :: tbl

(** val rec_ddata_entries_fixed : int -> int list -> int list -> int list **)

let rec_ddata_entries_fixed ts ctor_arg_ts seen =
  if existsb ((=) ts) seen
  then seen
  else let seen0 = ts :: seen in
       fold_left (fun acc t -> if existsb ((=) t) acc then acc else t :: acc)
         ctor_arg_ts seen0

(** val count_nat : int -> int list -> int **)

let rec count_nat x = function
| [] -> 0
| y :: tl -> (+) (if (=) x y then Stdlib.succ 0 else 0) (count_nat x tl)

(** val interval_sep_b :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> bool **)

let interval_sep_b a b =
  let (p, la) = a in
  let (ba, oa) = p in
  let (p0, lb) = b in
  let (bb, ob) = p0 in
  (||)
    ((||) (negb (Zarith_shim.z_eqb ba bb))
      (Zarith_shim.z_leb (Zarith_shim.z_add oa la) ob))
    (Zarith_shim.z_leb (Zarith_shim.z_add ob lb) oa)

(** val check_pairwise_sep_b :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let rec check_pairwise_sep_b = function
| [] -> true
| x :: rest ->
  (&&) (forallb (interval_sep_b x) rest) (check_pairwise_sep_b rest)

(** val caveat_main_sep_fixed :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let caveat_main_sep_fixed core nullables =
  (&&)
    ((&&) (check_pairwise_sep_b core)
      (forallb (fun pat ->
        let (y, ln) = pat in
        let (bn, on) = y in
        if Zarith_shim.z_eqb bn Zarith_shim.z_zero
        then true
        else forallb (interval_sep_b ((bn, on), ln)) core) nullables))
    (check_pairwise_sep_b
      (filter (fun pat ->
        let (y, _) = pat in
        let (bn, _) = y in negb (Zarith_shim.z_eqb bn Zarith_shim.z_zero))
        nullables))

type ieee_round_result =
| IRR_Zero
| IRR_Finite of bool * Zarith_shim.z * Zarith_shim.z
| IRR_Inf of bool
| IRR_NaN

(** val q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool **)

let q_is_finite _ den =
  negb (Zarith_shim.z_eqb den Zarith_shim.z_zero)

(** val f64_bits_is_finite : Zarith_shim.z -> bool **)

let f64_bits_is_finite bits =
  Zarith_shim.z_ltb
    (Zarith_shim.z_land
      (Zarith_shim.z_shiftr bits (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))

(** val bin_exp_of_ratio : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let bin_exp_of_ratio n0 d =
  let e0 = Zarith_shim.z_sub (Zarith_shim.z_log2 n0) (Zarith_shim.z_log2 d) in
  let below =
    if Zarith_shim.z_leb Zarith_shim.z_zero e0
    then Zarith_shim.z_ltb n0 (Zarith_shim.z_shiftl d e0)
    else Zarith_shim.z_ltb (Zarith_shim.z_shiftl n0 (Zarith_shim.z_opp e0)) d
  in
  if below then Zarith_shim.z_sub e0 Zarith_shim.z_one else e0

(** val round_nearest_even_z :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_nearest_even_z num' den' =
  let (quo, rem) = Zarith_shim.z_fdiv_rem num' den' in
  let two_rem = Zarith_shim.z_shiftl rem Zarith_shim.z_one in
  if (||) (Zarith_shim.z_ltb den' two_rem)
       ((&&) (Zarith_shim.z_eqb two_rem den')
         ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
           quo))
  then Zarith_shim.z_add quo Zarith_shim.z_one
  else quo

(** val round_q_to_ieee :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    ieee_round_result **)

let round_q_to_ieee prec fl_emax num den =
  if Zarith_shim.z_eqb den Zarith_shim.z_zero
  then if Zarith_shim.z_eqb num Zarith_shim.z_zero
       then IRR_NaN
       else IRR_Inf (Zarith_shim.z_ltb num Zarith_shim.z_zero)
  else if Zarith_shim.z_eqb num Zarith_shim.z_zero
       then IRR_Zero
       else let neg =
              xorb (Zarith_shim.z_ltb num Zarith_shim.z_zero)
                (Zarith_shim.z_ltb den Zarith_shim.z_zero)
            in
            let n0 = Zarith_shim.z_abs num in
            let d = Zarith_shim.z_abs den in
            let e = bin_exp_of_ratio n0 d in
            let max_e = Zarith_shim.z_sub fl_emax Zarith_shim.z_one in
            let min_normal_e =
              Zarith_shim.z_sub (Zarith_shim.z_2p Zarith_shim.z_one) fl_emax
            in
            let smin =
              Zarith_shim.z_sub
                (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one)
                  fl_emax)
                prec
            in
            if Zarith_shim.z_ltb max_e e
            then IRR_Inf neg
            else if Zarith_shim.z_ltb e
                      (Zarith_shim.z_sub smin Zarith_shim.z_one)
                 then IRR_Zero
                 else let shift =
                        if Zarith_shim.z_leb min_normal_e e
                        then Zarith_shim.z_sub e
                               (Zarith_shim.z_sub prec Zarith_shim.z_one)
                        else smin
                      in
                      let num' =
                        if Zarith_shim.z_leb Zarith_shim.z_zero shift
                        then n0
                        else Zarith_shim.z_shiftl n0 (Zarith_shim.z_opp shift)
                      in
                      let den' =
                        if Zarith_shim.z_leb Zarith_shim.z_zero shift
                        then Zarith_shim.z_shiftl d shift
                        else d
                      in
                      let m = round_nearest_even_z num' den' in
                      if Zarith_shim.z_eqb m Zarith_shim.z_zero
                      then IRR_Zero
                      else if Zarith_shim.z_eqb m
                                (Zarith_shim.z_shiftl Zarith_shim.z_one prec)
                           then if Zarith_shim.z_eqb e max_e
                                then IRR_Inf neg
                                else IRR_Finite (neg,
                                       (Zarith_shim.z_shiftl Zarith_shim.z_one
                                         (Zarith_shim.z_sub prec
                                           Zarith_shim.z_one)),
                                       (Zarith_shim.z_add shift
                                         Zarith_shim.z_one))
                           else IRR_Finite (neg, m, shift)

(** val round_q_to_f32 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let round_q_to_f32 num den =
  round_q_to_ieee (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) num den

(** val round_q_to_f64 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let round_q_to_f64 num den =
  round_q_to_ieee (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) num den

(** val probe_vc_vars_fixed :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let probe_vc_vars_fixed =
  app

type void_fun_obj =
| VFO_Char
| VFO_WarnChar
| VFO_CharArray of Zarith_shim.z
| VFO_FunPtr

(** val void_fun_object_kind :
    bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj **)

let void_fun_object_kind is_void sizeof_void sizeof_fun =
  if is_void
  then if Zarith_shim.z_ltb Zarith_shim.z_zero sizeof_void
       then if Zarith_shim.z_eqb sizeof_void Zarith_shim.z_one
            then VFO_Char
            else VFO_CharArray sizeof_void
       else VFO_WarnChar
  else if Zarith_shim.z_ltb Zarith_shim.z_zero sizeof_fun
       then if Zarith_shim.z_eqb sizeof_fun Zarith_shim.z_one
            then VFO_Char
            else VFO_CharArray sizeof_fun
       else VFO_FunPtr

(** val allow_var_alloc_sizeof : bool -> bool **)

let allow_var_alloc_sizeof =
  negb

(** val memvar_fun_uses_mem : bool -> bool **)

let memvar_fun_uses_mem is_fun =
  is_fun

type trunc_op =
| TR_Floor
| TR_Ceil
| TR_Truncate

(** val q_truncate_fixed :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let q_truncate_fixed op num den =
  if Zarith_shim.z_eqb den Zarith_shim.z_zero
  then None
  else let n0 =
         if Zarith_shim.z_ltb den Zarith_shim.z_zero
         then Zarith_shim.z_opp num
         else num
       in
       let d = Zarith_shim.z_abs den in
       (match op with
        | TR_Floor -> Some (Zarith_shim.z_fdiv n0 d)
        | TR_Ceil ->
          Some
            (Zarith_shim.z_opp (Zarith_shim.z_fdiv (Zarith_shim.z_opp n0) d))
        | TR_Truncate -> Some (Zarith_shim.z_quot n0 d))

type range_comb_action =
| RC_Empty
| RC_Direct
| RC_GuardedDescr

(** val range_comb_action_fixed :
    bool option -> bool option -> range_comb_action **)

let range_comb_action_fixed ne1 ne2 =
  match ne1 with
  | Some b ->
    if b
    then (match ne2 with
          | Some b0 -> if b0 then RC_Direct else RC_Empty
          | None -> RC_GuardedDescr)
    else RC_Empty
  | None ->
    (match ne2 with
     | Some b -> if b then RC_GuardedDescr else RC_Empty
     | None -> RC_GuardedDescr)

type polarity =
| Pol_Positive
| Pol_Negative
| Pol_NoPolarity

(** val pred_def_polarity : bool -> polarity **)

let pred_def_polarity = function
| true -> Pol_NoPolarity
| false -> Pol_Positive

(** val api_cabs : Zarith_shim.z -> Zarith_shim.z **)

let api_cabs =
  wg_cabs

(** val api_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_pow_int_ok =
  wg_pow_int_ok

(** val api_pow_int :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_pow_int =
  wg_pow_int

(** val api_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_arctrig_domain_ok =
  wg_arctrig_domain_ok

(** val api_refusage_param_byaddr_ok : bool -> bool **)

let api_refusage_param_byaddr_ok is_byaddr =
  let a = if is_byaddr then RAAddr else RAValue in
  (match lookup_ra 0 (wg_refusage_param_fixed a (AMLocVar 0)) with
   | RAAddr -> true
   | _ -> false)

(** val seg_of_triple :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> ptr_seg **)

let seg_of_triple = function
| (p, hi) -> let (b, lo) = p in { ps_base = b; ps_lo = lo; ps_hi = hi }

(** val api_ptr_subset :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_ptr_subset ra rb =
  wg_ptr_subset_fixed (map seg_of_triple ra) (map seg_of_triple rb)

type ptr_comp_atom =
| PCNullA
| PCValidA
| PCNullB
| PCValidB
| PCSameBase

type ptr_comp_form =
| PCTrue
| PCFalse
| PCAtom of ptr_comp_atom
| PCNot of ptr_comp_form
| PCAnd of ptr_comp_form * ptr_comp_form
| PCOr of ptr_comp_form * ptr_comp_form

(** val pc_of_opt : ptr_comp_atom -> bool option -> ptr_comp_form **)

let pc_of_opt a = function
| Some b -> if b then PCTrue else PCFalse
| None -> PCAtom a

(** val pc_and : ptr_comp_form -> ptr_comp_form -> ptr_comp_form **)

let pc_and f1 f2 =
  match f1 with
  | PCTrue -> (match f2 with
               | PCFalse -> PCFalse
               | _ -> f2)
  | PCFalse -> PCFalse
  | _ ->
    (match f2 with
     | PCTrue -> f1
     | PCFalse -> PCFalse
     | _ -> PCAnd (f1, f2))

(** val pc_or : ptr_comp_form -> ptr_comp_form -> ptr_comp_form **)

let pc_or f1 f2 =
  match f1 with
  | PCTrue -> PCTrue
  | PCFalse -> (match f2 with
                | PCTrue -> PCTrue
                | _ -> f2)
  | _ -> (match f2 with
          | PCTrue -> PCTrue
          | PCFalse -> f1
          | _ -> PCOr (f1, f2))

(** val api_ptr_comparable :
    bool option -> bool option -> bool option -> bool option -> bool option ->
    ptr_comp_form **)

let api_ptr_comparable null_a valid_a null_b valid_b same_base =
  let na = pc_of_opt PCNullA null_a in
  let va = pc_of_opt PCValidA valid_a in
  let nb = pc_of_opt PCNullB null_b in
  let vb = pc_of_opt PCValidB valid_b in
  let sb = pc_of_opt PCSameBase same_base in
  pc_and (pc_or na va) (pc_and (pc_or nb vb) (pc_or na (pc_or nb sb)))

(** val api_wprte_missing_sf : bool -> bool -> bool -> bool **)

let api_wprte_missing_sf opt_sf comp_f2i comp_sf =
  let opt_on = fun k -> match k with
                        | RTE_SpecialFloat -> opt_sf
                        | _ -> false
  in
  let comp = fun k ->
    match k with
    | RTE_FloatToInt -> comp_f2i
    | RTE_SpecialFloat -> comp_sf
    | _ -> false
  in
  wprte_missing_fixed opt_on comp

(** val api_rec_ddata_count :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_rec_ddata_count ts ctor_args =
  Z.of_nat
    (count_nat (Z.to_nat ts)
      (rec_ddata_entries_fixed (Z.to_nat ts) (map Z.to_nat ctor_args) []))

(** val api_driver_lookup_bool : bool -> bool **)

let api_driver_lookup_bool is_bool =
  let ty = if is_bool then ATBool else ATInt in
  (match driver_lookup
           (driver_register driver_kind_fixed [] (Stdlib.succ 0) (ty :: [])
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
             (Stdlib.succ (Stdlib.succ
             0)))))))))))))))))))))))))))))))))))))))))))
           (Stdlib.succ 0) ((lkind_of_acsl ty) :: []) with
   | Some _ -> true
   | None -> false)

(** val api_vset_descr_is_empty : (Zarith_shim.z * bool) list -> bool **)

let api_vset_descr_is_empty entries =
  vset_is_empty_fixed (VSDescr entries)

type land_leq_cond =
| LAndTrue
| LAndFalse
| LAndNotFound
| LAndAllNeg
| LAndAnyInRange of Zarith_shim.z
| LAndAnyInRangeOrAllNeg of Zarith_shim.z
| LAndAllNegAndAnyLeq of Zarith_shim.z

(** val opt_is_some : 'a1 option -> bool **)

let opt_is_some = function
| Some _ -> true
| None -> false

(** val opt_in_range : Zarith_shim.z -> Zarith_shim.z option -> bool **)

let opt_in_range n0 = function
| Some v ->
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v) (Zarith_shim.z_leb v n0)
| None -> false

(** val opt_is_neg : Zarith_shim.z option -> bool **)

let opt_is_neg = function
| Some v -> Zarith_shim.z_ltb v Zarith_shim.z_zero
| None -> false

(** val opt_is_nonneg : Zarith_shim.z option -> bool **)

let opt_is_nonneg = function
| Some v -> Zarith_shim.z_leb Zarith_shim.z_zero v
| None -> false

(** val opt_is_le : Zarith_shim.z -> Zarith_shim.z option -> bool **)

let opt_is_le n0 = function
| Some v -> Zarith_shim.z_leb v n0
| None -> false

(** val api_bitrange_land_leq_cond :
    bool -> Zarith_shim.z option list -> Zarith_shim.z -> land_leq_cond **)

let api_bitrange_land_leq_cond positive0 xs n0 =
  match xs with
  | [] -> LAndNotFound
  | _ :: _ ->
    if Zarith_shim.z_leb Zarith_shim.z_zero n0
    then if existsb (opt_in_range n0) xs
         then LAndTrue
         else if forallb opt_is_some xs
              then if positive0
                   then LAndFalse
                   else if forallb opt_is_neg xs then LAndTrue else LAndFalse
              else if positive0
                   then LAndAnyInRange n0
                   else if existsb opt_is_nonneg xs
                        then LAndAnyInRange n0
                        else LAndAnyInRangeOrAllNeg n0
    else if positive0
         then LAndNotFound
         else if existsb opt_is_nonneg xs
              then LAndFalse
              else if forallb opt_is_some xs
                   then if existsb (opt_is_le n0) xs
                        then LAndTrue
                        else LAndFalse
                   else if existsb (opt_is_le n0) xs
                        then LAndAllNeg
                        else LAndAllNegAndAnyLeq n0

(** val api_bitwised_mask : Zarith_shim.z -> Zarith_shim.z **)

let api_bitwised_mask k =
  Zarith_shim.z_shiftl Zarith_shim.z_one k

(** val api_tac_range_covers :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_tac_range_covers v a b =
  (&&) (Zarith_shim.z_leb a b)
    ((||)
      ((||) (Zarith_shim.z_ltb v a)
        ((&&) (Zarith_shim.z_leb a v) (Zarith_shim.z_leb v b)))
      (Zarith_shim.z_ltb b v))

(** val api_caveat_main_sep :
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool **)

let api_caveat_main_sep =
  caveat_main_sep_fixed

(** val api_q_to_float32 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let api_q_to_float32 =
  round_q_to_f32

(** val api_q_to_float64 :
    Zarith_shim.z -> Zarith_shim.z -> ieee_round_result **)

let api_q_to_float64 =
  round_q_to_f64

(** val api_f64_bits_is_finite : Zarith_shim.z -> bool **)

let api_f64_bits_is_finite =
  f64_bits_is_finite

(** val api_q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_q_is_finite =
  q_is_finite

(** val api_probe_vc_vars :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_probe_vc_vars =
  probe_vc_vars_fixed

(** val api_void_fun_object_kind :
    bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj **)

let api_void_fun_object_kind =
  void_fun_object_kind

(** val api_allow_var_alloc_sizeof : bool -> bool **)

let api_allow_var_alloc_sizeof =
  allow_var_alloc_sizeof

(** val api_memvar_fun_uses_mem : bool -> bool **)

let api_memvar_fun_uses_mem =
  memvar_fun_uses_mem

(** val api_q_truncate :
    trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_q_truncate =
  q_truncate_fixed

(** val api_range_comb_action :
    bool option -> bool option -> range_comb_action **)

let api_range_comb_action =
  range_comb_action_fixed

(** val api_pred_def_polarity : bool -> polarity **)

let api_pred_def_polarity =
  pred_def_polarity
