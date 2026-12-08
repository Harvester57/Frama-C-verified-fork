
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

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n0
 end

module Coq_Pos =
 struct
  type mask = Pos.mask =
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

  (** val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let shiftl p n0 =
    Zarith_shim.z_n_case
      (fun _ -> p)
      (fun n1 -> iter (fun x -> Zarith_shim.z_2p x) p n1)
      n0
 end

module N =
 struct
  (** val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let coq_land n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> Zarith_shim.z_zero)
        (fun q -> Zarith_shim.z_land p q)
        m)
      n0
 end

module Z =
 struct
 end

module Coq_Z =
 struct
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

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

(** val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let min_le_elt mn elt =
  match mn with
  | Some m -> Zarith_shim.z_leb m elt
  | None -> true

(** val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let max_ge_elt mx elt =
  match mx with
  | Some m -> Zarith_shim.z_geb m elt
  | None -> true

(** val min_is_lower :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let min_is_lower mn1 mn2 =
  match mn1 with
  | Some m1 ->
    (match mn2 with
     | Some m2 -> Zarith_shim.z_leb m1 m2
     | None -> false)
  | None -> true

(** val max_is_greater :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let max_is_greater mx1 mx2 =
  match mx1 with
  | Some m1 ->
    (match mx2 with
     | Some m2 -> Zarith_shim.z_geb m1 m2
     | None -> false)
  | None -> true

(** val min_min :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let min_min x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val max_max :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let max_max x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let bound_eqb x y =
  match x with
  | Some a -> (match y with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match y with
             | Some _ -> false
             | None -> true)

(** val itv_eqb : itv -> itv -> bool **)

let itv_eqb t1 t2 =
  (&&)
    ((&&) ((&&) (bound_eqb t1.min t2.min) (bound_eqb t1.max t2.max))
      (Zarith_shim.z_eqb t1.rem t2.rem))
    (Zarith_shim.z_eqb t1.modu t2.modu)

(** val round_up_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_add
      (Zarith_shim.z_mul
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_sub (Zarith_shim.z_sub z0 r) Zarith_shim.z_one) m)
        m)
      r)
    m

(** val round_down_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_mul (Zarith_shim.z_fdiv (Zarith_shim.z_sub z0 r) m) m) r

(** val top : itv **)

let top =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t.modu) t.rem)
      (min_le_elt t.min x))
    (max_ge_elt t.max x)

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

type flt = float

(** val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_inf prec emax =
  (fun _ _ -> Float_shim.f_inf) prec emax false

(** val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_inf prec emax =
  (fun _ _ -> Float_shim.f_inf) prec emax true

(** val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_min_fin prec emax =
  (fun _ _ -> Float_shim.f_neg) prec emax (Float_shim.f_max_fin prec emax)

(** val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_leb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ltb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_eqb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_min prec emax x y =
  if flt_leb prec emax x y then x else y

(** val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_max prec emax x y =
  if flt_leb prec emax x y then y else x

type fval =
| FNaN
| FItv of flt * flt * bool

type int_set = Zarith_shim.z list

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

(** val base_null : base_id **)

let base_null =
  Zarith_shim.z_zero

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

type cval_conc =
| CCInt of Zarith_shim.z
| CCFloat32 of flt
| CCFloat64 of flt
| CCPtr of base_id * Zarith_shim.z
| CCGarbled of base_set

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val nearest_le_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_le_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb h target
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_max b h)
         | None -> Some h
       in
       nearest_le_acc target best' tl
  else nearest_le_acc target best tl

(** val nearest_le :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_le target hs =
  nearest_le_acc target None hs

(** val nearest_ge_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_ge_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb target h
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_min b h)
         | None -> Some h
       in
       nearest_ge_acc target best' tl
  else nearest_ge_acc target best tl

(** val nearest_ge :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_ge target hs =
  nearest_ge_acc target None hs

(** val widen : Zarith_shim.z list -> itv -> itv -> itv **)

let widen hints t1 t2 =
  if itv_eqb t1 t2
  then t2
  else let m =
         Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
           (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
       in
       let r = Zarith_shim.z_fmod t1.rem m in
       let mn_base = min_min t1.min t2.min in
       let mx_base = max_max t1.max t2.max in
       let mn =
         if bound_eqb t1.min mn_base
         then mn_base
         else (match mn_base with
               | Some b ->
                 (match nearest_le b hints with
                  | Some v -> Some (round_up_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       let mx =
         if bound_eqb t1.max mx_base
         then mx_base
         else (match mx_base with
               | Some b ->
                 (match nearest_ge b hints with
                  | Some v -> Some (round_down_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       { min = mn; max = mx; rem = r; modu = m }

(** val is_included0 :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool **)

let is_included0 prec emax v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> true
             | FItv (_, _, n2) -> n2)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&) ((&&) (flt_leb prec emax lo2 lo1) (flt_leb prec emax hi1 hi2))
         ((||) (negb n1) n2))

(** val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let join0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo, hi, _) -> FItv (lo, hi, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
         ((||) n1 n2)))

(** val nearest_le_flt_acc :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
    option **)

let rec nearest_le_flt_acc prec emax target best = function
| [] -> best
| h :: tl ->
  if (&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax h))
       (flt_leb prec emax h target)
  then let best' =
         match best with
         | Some b -> Some (flt_max prec emax b h)
         | None -> Some h
       in
       nearest_le_flt_acc prec emax target best' tl
  else nearest_le_flt_acc prec emax target best tl

(** val nearest_le_flt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option **)

let nearest_le_flt prec emax target hs =
  nearest_le_flt_acc prec emax target None hs

(** val nearest_ge_flt_acc :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
    option **)

let rec nearest_ge_flt_acc prec emax target best = function
| [] -> best
| h :: tl ->
  if (&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax h))
       (flt_leb prec emax target h)
  then let best' =
         match best with
         | Some b -> Some (flt_min prec emax b h)
         | None -> Some h
       in
       nearest_ge_flt_acc prec emax target best' tl
  else nearest_ge_flt_acc prec emax target best tl

(** val nearest_ge_flt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option **)

let nearest_ge_flt prec emax target hs =
  nearest_ge_flt_acc prec emax target None hs

(** val widen_down_bound :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt **)

let widen_down_bound prec emax hints b =
  if flt_eqb prec emax b (flt_neg_inf prec emax)
  then flt_neg_inf prec emax
  else (match nearest_le_flt prec emax b hints with
        | Some h -> h
        | None ->
          let mf = flt_min_fin prec emax in
          if flt_ltb prec emax mf b then mf else flt_neg_inf prec emax)

(** val widen_up_bound :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt **)

let widen_up_bound prec emax hints e =
  if flt_eqb prec emax e (flt_pos_inf prec emax)
  then flt_pos_inf prec emax
  else (match nearest_ge_flt prec emax e hints with
        | Some h -> h
        | None ->
          let mf = Float_shim.f_max_fin prec emax in
          if flt_ltb prec emax e mf then mf else flt_pos_inf prec emax)

(** val widen0 :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> fval -> fval -> fval **)

let widen0 prec emax hints v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo2, hi2, _) -> FItv (lo2, hi2, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       let lo_base = flt_min prec emax lo1 lo2 in
       let hi_base = flt_max prec emax hi1 hi2 in
       let lo =
         if flt_eqb prec emax lo1 lo_base
         then lo_base
         else widen_down_bound prec emax hints lo_base
       in
       let hi =
         if flt_eqb prec emax hi1 hi_base
         then hi_base
         else widen_up_bound prec emax hints hi_base
       in
       FItv (lo, hi, ((||) n1 n2)))

(** val sorted_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_union l1 l2 =
  match l1 with
  | [] -> l2
  | x :: xs ->
    let rec aux = function
    | [] -> x :: xs
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then x :: (sorted_union xs (y :: ys))
      else if Zarith_shim.z_eqb x y
           then x :: (sorted_union xs ys)
           else y :: (aux ys)
    in aux l2

(** val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec sorted_subset_b l1 l2 =
  match l1 with
  | [] -> true
  | x :: xs ->
    let rec aux = function
    | [] -> false
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then false
      else if Zarith_shim.z_eqb x y then sorted_subset_b xs ys else aux ys
    in aux l2

(** val bs_subset_b : base_set -> base_set -> bool **)

let bs_subset_b bs1 bs2 =
  match bs1 with
  | BSTop -> (match bs2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> true
     | BSFin l2 -> sorted_subset_b l1 l2)

(** val bs_union : base_set -> base_set -> base_set **)

let bs_union bs1 bs2 =
  match bs1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (sorted_union l1 l2))

(** val cv_map_bases_list : (base_id * ival) list -> base_id list **)

let rec cv_map_bases_list = function
| [] -> []
| p :: rest ->
  let (k, _) = p in
  if Zarith_shim.z_ltb Zarith_shim.z_zero k
  then k :: (cv_map_bases_list rest)
  else cv_map_bases_list rest

(** val cv_map_bases : (base_id * ival) list -> base_set **)

let cv_map_bases m =
  BSFin (cv_map_bases_list m)

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val cv_inject_int : Zarith_shim.z -> cval **)

let cv_inject_int z0 =
  CVMap ((base_null, (ISet (z0 :: []))) :: [])

(** val iv_is_included : ival -> ival -> bool **)

let iv_is_included v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> false
           | _ :: _ -> sorted_subset_b s1 s2)
        | ITop iv2 -> forallb (fun z0 -> mem z0 iv2) s1
        | _ -> false))
  | IFloat32 fv1 ->
    (match v2 with
     | IFloat32 fv2 ->
       is_included0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) fv1 fv2
     | _ -> false)
  | IFloat64 fv1 ->
    (match v2 with
     | IFloat64 fv2 ->
       is_included0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2
     | _ -> false)
  | ITop iv1 -> (match v2 with
                 | ITop iv2 -> is_included iv1 iv2
                 | _ -> false)

(** val iv_join : Zarith_shim.z -> ival -> ival -> ival option **)

let iv_join sc v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ ->
             let u = sorted_union s1 s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length u))
                  sc
             then Some (ISet u)
             else Some (ITop (join (int_set_to_itv s1) (int_set_to_itv s2))))
        | ITop iv2 -> Some (ITop (join (int_set_to_itv s1) iv2))
        | _ -> None))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 fv2 ->
       Some (IFloat32
         (join0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) fv1 fv2))
     | _ -> None)
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 fv2 ->
       Some (IFloat64
         (join0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2))
     | _ -> None)
  | ITop iv1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (join iv1 (int_set_to_itv s2))))
     | ITop iv2 -> Some (ITop (join iv1 iv2))
     | _ -> None)

(** val iv_widen :
    Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option **)

let iv_widen sc hints v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ ->
             let u = sorted_union s1 s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length u))
                  sc
             then Some (ISet u)
             else Some (ITop
                    (widen hints (int_set_to_itv s1) (int_set_to_itv s2))))
        | ITop iv2 -> Some (ITop (widen hints (int_set_to_itv s1) iv2))
        | _ -> None))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 fv2 ->
       Some (IFloat32
         (widen0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) [] fv1 fv2))
     | _ -> None)
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 fv2 ->
       Some (IFloat64
         (widen0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) [] fv1 fv2))
     | _ -> None)
  | ITop iv1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (widen hints iv1 (int_set_to_itv s2))))
     | ITop iv2 -> Some (ITop (widen hints iv1 iv2))
     | _ -> None)

(** val cv_map_is_included :
    (base_id * ival) list -> (base_id * ival) list -> bool **)

let rec cv_map_is_included m1 m2 =
  match m1 with
  | [] -> true
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> false
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then false
      else if Zarith_shim.z_eqb k1 k2
           then (&&) (iv_is_included v1 v2) (cv_map_is_included rest1 rest2)
           else aux rest2
    in aux m2

(** val cv_map_merge_opt :
    (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
    list -> (base_id * ival) list option **)

let rec cv_map_merge_opt f m1 m2 =
  match m1 with
  | [] -> Some m2
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> Some ((k1, v1) :: rest1)
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then (match cv_map_merge_opt f rest1 ((k2, v2) :: rest2) with
            | Some r -> Some ((k1, v1) :: r)
            | None -> None)
      else if Zarith_shim.z_eqb k1 k2
           then (match f v1 v2 with
                 | Some v ->
                   (match cv_map_merge_opt f rest1 rest2 with
                    | Some r -> Some ((k1, v) :: r)
                    | None -> None)
                 | None -> None)
           else (match aux rest2 with
                 | Some r -> Some ((k2, v2) :: r)
                 | None -> None)
    in aux m2

(** val cv_is_included : cval -> cval -> bool **)

let cv_is_included v1 v2 =
  match v1 with
  | CVTop (bs1, _) ->
    (match v2 with
     | CVTop (bs2, _) -> bs_subset_b bs1 bs2
     | CVMap _ -> false)
  | CVMap m1 ->
    (match m1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, _) -> bs_subset_b (cv_map_bases m1) bs2
        | CVMap m2 -> cv_map_is_included m1 m2))

(** val cv_join : Zarith_shim.z -> cval -> cval -> cval **)

let cv_join sc v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_union bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> v1
        | _ :: _ -> CVTop ((bs_union bs1 (cv_map_bases m2)), o1)))
  | CVMap m1 ->
    (match m1 with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, o2) -> CVTop ((bs_union (cv_map_bases m1) bs2), o2)
        | CVMap m2 ->
          (match m2 with
           | [] -> v1
           | _ :: _ ->
             (match cv_map_merge_opt (iv_join sc) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

(** val cv_widen :
    Zarith_shim.z -> Zarith_shim.z list -> cval -> cval -> cval **)

let cv_widen sc hints v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_union bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> v1
        | _ :: _ -> CVTop ((bs_union bs1 (cv_map_bases m2)), o1)))
  | CVMap m1 ->
    (match m1 with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, o2) -> CVTop ((bs_union (cv_map_bases m1) bs2), o2)
        | CVMap m2 ->
          (match m2 with
           | [] -> v1
           | _ :: _ ->
             (match cv_map_merge_opt (iv_widen sc hints) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val insert_itv :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec insert_itv lo hi = function
| [] -> (lo, hi) :: []
| p :: tl ->
  let (a, b) = p in
  if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
  then (lo, hi) :: ((a, b) :: tl)
  else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
       then (a, b) :: (insert_itv lo hi tl)
       else insert_itv (Zarith_shim.z_min lo a) (Zarith_shim.z_max hi b) tl

(** val itv_contained_in_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let itv_contained_in_list lo hi l =
  existsb (fun pat ->
    let (a, b) = pat in (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b))
    l

(** val itv_list_included :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_included l1 l2 =
  forallb (fun pat -> let (lo, hi) = pat in itv_contained_in_list lo hi l2) l1

(** val itv_is_included : int_intervals -> int_intervals -> bool **)

let itv_is_included s1 s2 =
  match s1 with
  | IItvBot -> true
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_included l1 l2)

(** val itv_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_intersects l1 l2 =
  existsb (fun pat ->
    let (a1, b1) = pat in
    existsb (fun pat0 ->
      let (a2, b2) = pat0 in
      (&&) (Zarith_shim.z_leb a1 b2) (Zarith_shim.z_leb a2 b1)) l2)
    l1

(** val itv_intersects : int_intervals -> int_intervals -> bool **)

let itv_intersects s1 s2 =
  match s1 with
  | IItvBot -> false
  | IItvTop -> (match s2 with
                | IItvBot -> false
                | _ -> true)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_intersects l1 l2)

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

(** val itv_join : int_intervals -> int_intervals -> int_intervals **)

let itv_join s1 s2 =
  match s1 with
  | IItvBot -> s2
  | IItvTop -> (match s2 with
                | IItvBot -> s1
                | _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvTop
     | IItvList l2 -> IItvList (itv_list_union l1 l2))

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

(** val am_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec am_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k' k
  then Some v
  else if Zarith_shim.z_ltb k k' then None else am_find k r

(** val am_filter_map :
    (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list **)

let rec am_filter_map f = function
| [] -> []
| p :: r ->
  let (k, v) = p in
  (match f k v with
   | Some w -> (k, w) :: (am_filter_map f r)
   | None -> am_filter_map f r)

(** val opt_cons :
    Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let opt_cons k o l =
  match o with
  | Some c -> (k, c) :: l
  | None -> l

(** val am_merge :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 ->
    'a3 option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) ->
    (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a2) list ->
    (Zarith_shim.z * 'a3) list **)

let rec am_merge fb fl fr m1 m2 =
  match m1 with
  | [] -> am_filter_map fr m2
  | p :: r1 ->
    let (k1, a) = p in
    let rec merge_r m2' = match m2' with
    | [] -> am_filter_map fl m1
    | p0 :: r2 ->
      let (k2, b) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then opt_cons k1 (fl k1 a) (am_merge fb fl fr r1 m2')
      else if Zarith_shim.z_ltb k2 k1
           then opt_cons k2 (fr k2 b) (merge_r r2)
           else opt_cons k1 (fb k1 a b) (am_merge fb fl fr r1 r2)
    in merge_r m2

(** val am_forall2 :
    (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
    (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list -> bool **)

let am_forall2 pb pl pr m1 m2 =
  forallb snd
    (am_merge (fun k a b -> Some (pb k a b)) (fun k a -> Some (pl k a))
      (fun k b -> Some (pr k b)) m1 m2)

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val bs_union0 : base_set0 -> base_set0 -> base_set0 **)

let bs_union0 s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val bs_included : base_set0 -> base_set0 -> bool **)

let bs_included s1 s2 =
  match s1 with
  | BSTop -> (match s2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val bs_intersects : base_set0 -> base_set0 -> bool **)

let bs_intersects s1 s2 =
  match s1 with
  | BSTop -> true
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> existsb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_is_included : zone -> zone -> bool **)

let z_is_included z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match z2 with
     | ZTop (s2, _) -> bs_included s1 s2
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 ->
       am_forall2 (fun _ -> itv_is_included) (fun _ _ -> false) (fun _ _ ->
         true) m1 m2)

(** val z_join_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_join_map m1 m2 =
  am_merge (fun _ a b -> Some (itv_join a b)) (fun _ a -> Some a) (fun _ b ->
    Some b) m1 m2

(** val z_join : zone -> zone -> zone **)

let z_join z1 z2 =
  match z1 with
  | ZTop (s1, o) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union0 s1 s2), o)
        | ZMap _ -> z1)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union0 s1 s2), o)
        | ZMap m -> ZTop ((BSFin (ls_union l (map fst m))), o)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, o) ->
       (match bs with
        | BSTop -> z2
        | BSFin l -> ZTop ((BSFin (ls_union (map fst m1) l)), o))
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val zmap_intersects :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool **)

let zmap_intersects m1 m2 =
  existsb (fun kv ->
    match am_find (fst kv) m2 with
    | Some s2 -> itv_intersects (snd kv) s2
    | None -> false) m1

(** val z_intersects : zone -> zone -> bool **)

let z_intersects z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m -> (match m with
                     | [] -> false
                     | _ :: _ -> true))
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> (match m1 with
                    | [] -> false
                    | _ :: _ -> true)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 -> zmap_intersects m1 m2)

type scalar_ty =
| TyInt of Zarith_shim.z * bool
| TyFloat of bool
| TyPtr

type unop =
| UNeg
| UBitNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BBitAnd
| BBitOr
| BBitXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BLe
| BGt
| BGe

type sym_expr =
| EConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EConstFloat of Zarith_shim.z * bool
| ELVar of Zarith_shim.z * scalar_ty * bool
| ELMem of sym_expr * scalar_ty * bool
| EAddrOf of sym_expr
| EUnOp of unop * sym_expr * scalar_ty
| EBinOp of binop * sym_expr * sym_expr * scalar_ty
| ECast of scalar_ty * sym_expr

(** val is_lval : sym_expr -> bool **)

let is_lval = function
| ELVar (_, _, _) -> true
| ELMem (_, _, _) -> true
| _ -> false

(** val expr_ty : sym_expr -> scalar_ty **)

let expr_ty = function
| EConstInt (_, bits, s) -> TyInt (bits, s)
| EConstFloat (_, d) -> TyFloat d
| ELVar (_, ty, _) -> ty
| ELMem (_, ty, _) -> ty
| EAddrOf _ -> TyPtr
| EUnOp (_, _, ty) -> ty
| EBinOp (_, _, _, ty) -> ty
| ECast (ty, _) -> ty

(** val expr_is_volatile : sym_expr -> bool **)

let rec expr_is_volatile = function
| ELVar (_, _, vol) -> vol
| ELMem (ptr, _, vol) -> (||) vol (expr_is_volatile ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_is_volatile ptr
   | _ -> false)
| EUnOp (_, e1, _) -> expr_is_volatile e1
| EBinOp (_, e1, e2, _) -> (||) (expr_is_volatile e1) (expr_is_volatile e2)
| ECast (_, e1) -> expr_is_volatile e1
| _ -> false

(** val bool_cmp : bool -> bool -> int **)

let bool_cmp a b =
  if a then if b then 0 else 1 else if b then (-1) else 0

(** val lex_cmp : int -> int -> int **)

let lex_cmp c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let scalar_ty_cmp t1 t2 =
  match t1 with
  | TyInt (b1, s1) ->
    (match t2 with
     | TyInt (b2, s2) ->
       lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2)
     | _ -> (-1))
  | TyFloat d1 ->
    (match t2 with
     | TyInt (_, _) -> 1
     | TyFloat d2 -> bool_cmp d1 d2
     | TyPtr -> (-1))
  | TyPtr -> (match t2 with
              | TyPtr -> 0
              | _ -> 1)

(** val unop_tag : unop -> Zarith_shim.z **)

let unop_tag = function
| UNeg -> Zarith_shim.z_zero
| UBitNot -> Zarith_shim.z_one
| ULNot -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val unop_cmp : unop -> unop -> int **)

let unop_cmp u1 u2 =
  Zarith_shim.z_compare (unop_tag u1) (unop_tag u2)

(** val binop_tag : binop -> Zarith_shim.z **)

let binop_tag = function
| BAdd -> Zarith_shim.z_zero
| BSub -> Zarith_shim.z_one
| BMul -> (Zarith_shim.z_2p Zarith_shim.z_one)
| BDiv -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| BMod -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitAnd -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitOr -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BBitXor -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BShl ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BShr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BEq ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BNe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BLe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val binop_cmp : binop -> binop -> int **)

let binop_cmp b1 b2 =
  Zarith_shim.z_compare (binop_tag b1) (binop_tag b2)

(** val expr_ctor_tag : sym_expr -> Zarith_shim.z **)

let expr_ctor_tag = function
| EConstInt (_, _, _) -> Zarith_shim.z_zero
| EConstFloat (_, _) -> Zarith_shim.z_one
| ELVar (_, _, _) -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ELMem (_, _, _) -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| EAddrOf _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| EUnOp (_, _, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| EBinOp (_, _, _, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| ECast (_, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val sym_expr_cmp : sym_expr -> sym_expr -> int **)

let rec sym_expr_cmp e1 e2 =
  match e1 with
  | EConstInt (v1, b1, s1) ->
    (match e2 with
     | EConstInt (v2, b2, s2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2)
         (lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EConstFloat (v1, d1) ->
    (match e2 with
     | EConstFloat (v2, d2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2) (bool_cmp d1 d2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELVar (id1, t1, v1) ->
    (match e2 with
     | ELVar (id2, t2, v2) ->
       lex_cmp (Zarith_shim.z_compare id1 id2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELMem (p1, t1, v1) ->
    (match e2 with
     | ELMem (p2, t2, v2) ->
       lex_cmp (sym_expr_cmp p1 p2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EAddrOf l1 ->
    (match e2 with
     | EAddrOf l2 -> sym_expr_cmp l1 l2
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EUnOp (o1, a1, t1) ->
    (match e2 with
     | EUnOp (o2, a2, t2) ->
       lex_cmp (unop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2) (scalar_ty_cmp t1 t2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EBinOp (o1, a1, b1, t1) ->
    (match e2 with
     | EBinOp (o2, a2, b2, t2) ->
       lex_cmp (binop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2)
           (lex_cmp (sym_expr_cmp b1 b2) (scalar_ty_cmp t1 t2)))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ECast (t1, a1) ->
    (match e2 with
     | ECast (t2, a2) -> lex_cmp (scalar_ty_cmp t1 t2) (sym_expr_cmp a1 a2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))

(** val sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let sym_expr_eqb e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (sym_expr_cmp e1 e2)

(** val wrap_int : Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z **)

let wrap_int v bits signed =
  if Zarith_shim.z_leb bits Zarith_shim.z_zero
  then v
  else let m = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits in
       let u = Zarith_shim.z_fmod v m in
       if signed
       then let half =
              Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                (Zarith_shim.z_sub bits Zarith_shim.z_one)
            in
            if Zarith_shim.z_ltb u half then u else Zarith_shim.z_sub u m
       else u

(** val float_of_bits : Zarith_shim.z -> bool -> cval_conc **)

let float_of_bits bits = function
| true ->
  CCFloat64
    ((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
      bits)
| false ->
  CCFloat32
    ((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
      bits)

(** val conc_eq : cval_conc -> cval_conc -> bool option **)

let conc_eq v1 v2 =
  match v1 with
  | CCInt a ->
    (match v2 with
     | CCInt b -> Some (Zarith_shim.z_eqb a b)
     | _ -> None)
  | CCPtr (b1, o1) ->
    (match v2 with
     | CCPtr (b2, o2) ->
       if Zarith_shim.z_eqb b1 b2
       then Some (Zarith_shim.z_eqb o1 o2)
       else None
     | _ -> None)
  | _ -> None

(** val eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option **)

let eval_unop op v ty =
  match op with
  | UNeg ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (bits, s) ->
          Some (CCInt (wrap_int (Zarith_shim.z_opp a) bits s))
        | _ -> None)
     | _ -> None)
  | UBitNot ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (bits, s) ->
          Some (CCInt (wrap_int (Zarith_shim.z_lnot a) bits s))
        | _ -> None)
     | _ -> None)
  | ULNot ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (_, _) ->
          Some (CCInt
            (if Zarith_shim.z_eqb a Zarith_shim.z_zero
             then Zarith_shim.z_one
             else Zarith_shim.z_zero))
        | _ -> None)
     | _ -> None)

(** val eval_binop :
    binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option **)

let eval_binop op v1 v2 ty =
  match op with
  | BAdd ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_add a b) bits s))
           | _ -> None)
        | _ -> None)
     | CCPtr (base, ofs) ->
       (match v2 with
        | CCInt d ->
          (match ty with
           | TyPtr -> Some (CCPtr (base, (Zarith_shim.z_add ofs d)))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BSub ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_sub a b) bits s))
           | _ -> None)
        | _ -> None)
     | CCPtr (base, ofs) ->
       (match v2 with
        | CCInt d ->
          (match ty with
           | TyPtr -> Some (CCPtr (base, (Zarith_shim.z_sub ofs d)))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BMul ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_mul a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BDiv ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then None
             else Some (CCInt (wrap_int (Zarith_shim.z_quot a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BMod ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then None
             else Some (CCInt (wrap_int (Zarith_shim.z_rem a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitAnd ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_land a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitOr ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_lor a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitXor ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_lxor a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BEq ->
    (match ty with
     | TyInt (_, _) ->
       (match conc_eq v1 v2 with
        | Some b ->
          if b
          then Some (CCInt Zarith_shim.z_one)
          else Some (CCInt Zarith_shim.z_zero)
        | None -> None)
     | _ -> None)
  | BNe ->
    (match ty with
     | TyInt (_, _) ->
       (match conc_eq v1 v2 with
        | Some b ->
          if b
          then Some (CCInt Zarith_shim.z_zero)
          else Some (CCInt Zarith_shim.z_one)
        | None -> None)
     | _ -> None)
  | BLt ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_ltb a b
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BLe ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_leb a b
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BGt ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_ltb b a
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BGe ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_leb b a
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val eval_cast : scalar_ty -> cval_conc -> cval_conc option **)

let eval_cast ty v =
  match ty with
  | TyInt (bits, s) ->
    (match v with
     | CCInt a -> Some (CCInt (wrap_int a bits s))
     | _ -> None)
  | TyFloat is_double ->
    if is_double
    then (match v with
          | CCFloat64 f -> Some (CCFloat64 f)
          | _ -> None)
    else (match v with
          | CCFloat32 f -> Some (CCFloat32 f)
          | _ -> None)
  | TyPtr -> (match v with
              | CCPtr (b, o) -> Some (CCPtr (b, o))
              | _ -> None)

type cmem = { cm_cell : (base_id0 -> Zarith_shim.z -> cval_conc option);
              cm_live : (base_id0 -> bool) }

(** val cell : cmem -> base_id0 -> Zarith_shim.z -> cval_conc option **)

let cell st b p =
  if st.cm_live b then st.cm_cell b p else None

(** val cm_write : cmem -> base_id0 -> Zarith_shim.z -> cval_conc -> cmem **)

let cm_write st b p c =
  { cm_cell = (fun b' p' ->
    if (&&) (Zarith_shim.z_eqb b' b) (Zarith_shim.z_eqb p' p)
    then Some c
    else st.cm_cell b' p'); cm_live = st.cm_live }

(** val cm_kill : base_id0 list -> cmem -> cmem **)

let cm_kill d st =
  { cm_cell = st.cm_cell; cm_live = (fun b ->
    if existsb (Zarith_shim.z_eqb b) d then false else st.cm_live b) }

(** val raw_eval : cmem -> sym_expr -> cval_conc option **)

let rec raw_eval st = function
| EConstInt (v, bits, s) -> Some (CCInt (wrap_int v bits s))
| EConstFloat (bits64, d) -> Some (float_of_bits bits64 d)
| ELVar (vid, _, _) -> cell st vid Zarith_shim.z_zero
| ELMem (ptr, _, _) ->
  (match raw_eval st ptr with
   | Some c -> (match c with
                | CCPtr (b, ofs) -> cell st b ofs
                | _ -> None)
   | None -> None)
| EAddrOf lv ->
  (match lv with
   | ELVar (vid, _, _) -> Some (CCPtr (vid, Zarith_shim.z_zero))
   | ELMem (ptr, _, _) ->
     (match raw_eval st ptr with
      | Some c ->
        (match c with
         | CCPtr (b, ofs) -> Some (CCPtr (b, ofs))
         | _ -> None)
      | None -> None)
   | _ -> None)
| EUnOp (op, e1, ty) ->
  (match raw_eval st e1 with
   | Some v1 -> eval_unop op v1 ty
   | None -> None)
| EBinOp (op, e1, e2, ty) ->
  (match raw_eval st e1 with
   | Some v1 ->
     (match raw_eval st e2 with
      | Some v2 -> eval_binop op v1 v2 ty
      | None -> None)
   | None -> None)
| ECast (ty, e1) ->
  (match raw_eval st e1 with
   | Some v1 -> eval_cast ty v1
   | None -> None)

(** val eval_addr : cmem -> sym_expr -> (base_id0 * Zarith_shim.z) option **)

let eval_addr st = function
| ELVar (vid, _, _) -> Some (vid, Zarith_shim.z_zero)
| ELMem (ptr, _, _) ->
  (match raw_eval st ptr with
   | Some c -> (match c with
                | CCPtr (b, ofs) -> Some (b, ofs)
                | _ -> None)
   | None -> None)
| _ -> None

(** val key_vars : sym_expr -> base_id0 list **)

let rec key_vars = function
| ELVar (vid, _, _) -> vid :: []
| ELMem (ptr, _, _) -> key_vars ptr
| EAddrOf lv -> key_vars lv
| EUnOp (_, e1, _) -> key_vars e1
| EBinOp (_, e1, e2, _) -> app (key_vars e1) (key_vars e2)
| ECast (_, e1) -> key_vars e1
| _ -> []

(** val aval_base_list : cval -> base_id0 list **)

let aval_base_list = function
| CVTop (_, _) -> []
| CVMap m -> map fst m

(** val is_cvmap : cval -> bool **)

let is_cvmap = function
| CVTop (_, _) -> false
| CVMap _ -> true

(** val is_zmap : zone -> bool **)

let is_zmap = function
| ZTop (_, _) -> false
| ZMap _ -> true

(** val zone_base_list : zone -> base_id0 list **)

let zone_base_list = function
| ZTop (_, _) -> []
| ZMap m -> map fst m

type 'a kmap = (sym_expr * 'a) list

(** val kfind : sym_expr -> 'a1 kmap -> 'a1 option **)

let rec kfind k = function
| [] -> None
| p :: r -> let (k', a) = p in if sym_expr_eqb k k' then Some a else kfind k r

(** val kadd : sym_expr -> 'a1 -> 'a1 kmap -> 'a1 kmap **)

let rec kadd k a = function
| [] -> (k, a) :: []
| p :: r ->
  let (k', a') = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> (k, a) :: r)
     (fun _ -> (k, a) :: ((k', a') :: r))
     (fun _ -> (k', a') :: (kadd k a r))
     (sym_expr_cmp k k'))

(** val kremove : sym_expr -> 'a1 kmap -> 'a1 kmap **)

let kremove k m =
  filter (fun e -> negb (sym_expr_eqb k (fst e))) m

(** val kmem : sym_expr -> sym_expr list -> bool **)

let kmem k l =
  existsb (sym_expr_eqb k) l

type bmap = (base_id0 * sym_expr list) list

(** val bfind : base_id0 -> bmap -> sym_expr list **)

let bfind b m =
  flat_map (fun e -> if Zarith_shim.z_eqb b (fst e) then snd e else []) m

(** val badd : base_id0 -> sym_expr -> bmap -> bmap **)

let badd b k m =
  if kmem k (bfind b m) then m else (b, (k :: [])) :: m

(** val badd_all : base_id0 list -> sym_expr -> bmap -> bmap **)

let badd_all bs k m =
  fold_left (fun acc b -> badd b k acc) bs m

(** val bremove : sym_expr -> bmap -> bmap **)

let bremove k m =
  map (fun e -> ((fst e),
    (filter (fun k' -> negb (sym_expr_eqb k k')) (snd e)))) m

type sl_state = { sl_values : cval kmap; sl_zones : zone kmap; sl_deps : 
                  bmap; sl_syn : bmap }

(** val sl_top : sl_state **)

let sl_top =
  { sl_values = []; sl_zones = []; sl_deps = []; sl_syn = [] }

(** val sl_empty : sl_state **)

let sl_empty =
  sl_top

(** val sl_find : sym_expr -> sl_state -> cval option **)

let sl_find k s =
  kfind k s.sl_values

(** val sl_remove_key : sym_expr -> sl_state -> sl_state **)

let sl_remove_key k s =
  { sl_values = (kremove k s.sl_values); sl_zones = (kremove k s.sl_zones);
    sl_deps = (bremove k s.sl_deps); sl_syn = (bremove k s.sl_syn) }

(** val sl_remove_keys : sym_expr list -> sl_state -> sl_state **)

let rec sl_remove_keys ks s =
  match ks with
  | [] -> s
  | k :: r -> sl_remove_keys r (sl_remove_key k s)

(** val sl_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state **)

let sl_add_key k v z0 s =
  if expr_is_volatile k
  then s
  else (match v with
        | CVTop (_, _) -> s
        | CVMap vm ->
          (match z0 with
           | ZTop (_, _) -> s
           | ZMap zm ->
             { sl_values = (kadd k v s.sl_values); sl_zones =
               (kadd k z0 s.sl_zones); sl_deps =
               (badd_all (map fst zm) k s.sl_deps); sl_syn =
               (badd_all (app (key_vars k) (map fst vm)) k s.sl_syn) }))

(** val sl_kill_candidates : zone -> sl_state -> sym_expr list **)

let sl_kill_candidates zw s =
  flat_map (fun b -> bfind b s.sl_deps) (zone_base_list zw)

(** val sl_overwritten : zone -> sl_state -> sym_expr -> bool **)

let sl_overwritten zw s k =
  match kfind k s.sl_zones with
  | Some z0 -> z_intersects zw z0
  | None -> false

(** val sl_kill : zone -> sl_state -> sl_state **)

let sl_kill zw s =
  if is_zmap zw
  then sl_remove_keys (filter (sl_overwritten zw s) (sl_kill_candidates zw s))
         s
  else sl_top

(** val sl_gather_keys : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_keys d s =
  flat_map (fun b -> app (bfind b s.sl_syn) (bfind b s.sl_deps)) d

(** val sl_gather_deps : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_deps d s =
  flat_map (fun b -> bfind b s.sl_deps) d

(** val sl_gather_syn : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_syn d s =
  flat_map (fun b -> bfind b s.sl_syn) d

(** val sl_remove_bases : base_id0 list -> sl_state -> sl_state **)

let sl_remove_bases d s =
  sl_remove_keys (sl_gather_keys d s) s

(** val sl_remove_by_deps : base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_deps d s =
  sl_remove_keys (sl_gather_deps d s) s

(** val sl_remove_by_syn : base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_syn d s =
  sl_remove_keys (sl_gather_syn d s) s

(** val sl_prune : (sym_expr -> bool) -> sl_state -> sl_state **)

let sl_prune keep s =
  sl_remove_keys (filter (fun k -> negb (keep k)) (map fst s.sl_values)) s

(** val sl_combine_list :
    (cval -> cval -> cval) -> sl_state -> sl_state -> (sym_expr * cval) list
    -> sl_state **)

let rec sl_combine_list fv s1 s2 = function
| [] -> sl_top
| e :: r ->
  let acc = sl_combine_list fv s1 s2 r in
  let k = fst e in
  (match kfind k s1.sl_values with
   | Some v1 ->
     (match kfind k s2.sl_values with
      | Some v2 ->
        (match kfind k s1.sl_zones with
         | Some z1 ->
           (match kfind k s2.sl_zones with
            | Some z2 -> sl_add_key k (fv v1 v2) (z_join z1 z2) acc
            | None -> acc)
         | None -> acc)
      | None -> acc)
   | None -> acc)

(** val sl_combine :
    (cval -> cval -> cval) -> sl_state -> sl_state -> sl_state **)

let sl_combine fv s1 s2 =
  sl_combine_list fv s1 s2 s1.sl_values

(** val sl_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let sl_join sc s1 s2 =
  sl_combine (cv_join sc) s1 s2

(** val sl_widen :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let sl_widen sc hints s1 s2 =
  sl_combine (cv_widen sc hints) s1 s2

(** val sl_narrow : sl_state -> sl_state -> sl_state **)

let sl_narrow s1 _ =
  s1

(** val sl_is_included : sl_state -> sl_state -> bool **)

let sl_is_included s1 s2 =
  forallb (fun e ->
    let k = fst e in
    (match kfind k s2.sl_values with
     | Some v2 ->
       (match kfind k s2.sl_zones with
        | Some z2 ->
          (match kfind k s1.sl_values with
           | Some v1 ->
             (match kfind k s1.sl_zones with
              | Some z1 -> (&&) (cv_is_included v1 v2) (z_is_included z1 z2)
              | None -> false)
           | None -> false)
        | None -> true)
     | None -> true))
    s2.sl_values

(** val is_comparison : binop -> bool **)

let is_comparison = function
| BEq -> true
| BNe -> true
| BLt -> true
| BLe -> true
| BGt -> true
| BGe -> true
| _ -> false

(** val has_imprecise_lvalue : (sym_expr -> bool) -> sym_expr -> bool **)

let rec has_imprecise_lvalue imprecise_val = function
| ELVar (vid, ty, vol) -> imprecise_val (ELVar (vid, ty, vol))
| ELMem (ptr, ty, vol) -> imprecise_val (ELMem (ptr, ty, vol))
| EUnOp (_, e1, _) -> has_imprecise_lvalue imprecise_val e1
| EBinOp (op, e1, e2, _) ->
  (&&) (negb (is_comparison op))
    ((||) (has_imprecise_lvalue imprecise_val e1)
      (has_imprecise_lvalue imprecise_val e2))
| ECast (_, e1) -> has_imprecise_lvalue imprecise_val e1
| _ -> false

(** val interesting_exp :
    (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool **)

let interesting_exp imprecise_loc imprecise_val = function
| ELVar (vid, ty, vol) -> imprecise_loc (ELVar (vid, ty, vol))
| ELMem (ptr, ty, vol) -> imprecise_loc (ELMem (ptr, ty, vol))
| EBinOp (op, e1, e2, _) ->
  (&&)
    ((&&) (negb (is_comparison op)) (has_imprecise_lvalue imprecise_val e1))
    (has_imprecise_lvalue imprecise_val e2)
| _ -> false

type val_entry = { ve_key : sym_expr; ve_val : cval; ve_zone : zone }

(** val sl_update_one : val_entry -> sl_state -> sl_state **)

let sl_update_one e s =
  sl_add_key e.ve_key e.ve_val e.ve_zone (sl_remove_key e.ve_key s)

(** val sl_update : val_entry list -> sl_state -> sl_state **)

let rec sl_update ents s =
  match ents with
  | [] -> s
  | e :: r -> sl_update r (sl_update_one e s)

(** val sl_assume : val_entry list -> sl_state -> sl_state **)

let sl_assume =
  sl_update

(** val sl_extract : sym_expr -> sl_state -> cval option **)

let sl_extract =
  sl_find

(** val sl_store_value :
    sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state **)

let sl_store_value lv z_lv z_ind v exact s =
  let s1 = sl_kill z_lv s in
  if exact
  then s1
  else if negb (is_lval lv)
       then s1
       else if z_intersects z_lv z_ind
            then s1
            else sl_add_key lv v (z_join z_lv z_ind) s1

(** val sl_store_indeterminate : zone -> sl_state -> sl_state **)

let sl_store_indeterminate =
  sl_kill

(** val sl_assign :
    val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool
    -> bool -> sl_state -> sl_state **)

let sl_assign ents lv z_lv z_ind ov exact volatile scalar s =
  let s0 = sl_update ents s in
  if (||) volatile (negb scalar)
  then sl_store_indeterminate z_lv s0
  else (match ov with
        | Some v -> sl_store_value lv z_lv z_ind v exact s0
        | None -> sl_store_indeterminate z_lv s0)

(** val sl_logic_assign : zone -> sl_state -> sl_state **)

let sl_logic_assign =
  sl_kill

(** val sl_enter_scope : base_id0 list -> sl_state -> sl_state **)

let sl_enter_scope =
  sl_remove_bases

(** val sl_leave_scope : base_id0 list -> sl_state -> sl_state **)

let sl_leave_scope =
  sl_remove_bases

(** val sl_leave_scope_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_leave_scope_upstream =
  sl_remove_by_syn

(** val sl_free : base_id0 list -> sl_state -> sl_state **)

let sl_free =
  sl_remove_bases

(** val sl_free_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_free_upstream _ s =
  s

(** val sl_overwrite : base_id0 list -> sl_state -> sl_state **)

let sl_overwrite =
  sl_remove_by_deps

(** val sl_start_call :
    val_entry list -> base_id0 list option -> sl_state -> sl_state **)

let sl_start_call ents rec_bases s =
  let s0 = sl_update ents s in
  (match rec_bases with
   | Some d -> sl_remove_bases d s0
   | None -> s0)

(** val sl_start_call_upstream :
    val_entry list -> base_id0 list option -> sl_state -> sl_state **)

let sl_start_call_upstream ents rec_bases s =
  let s0 = sl_update ents s in
  (match rec_bases with
   | Some d -> sl_remove_by_syn d s0
   | None -> s0)

(** val sl_finalize_call : base_id0 list option -> sl_state -> sl_state **)

let sl_finalize_call rec_bases post =
  match rec_bases with
  | Some d -> sl_remove_bases d post
  | None -> post

(** val sl_finalize_call_upstream :
    base_id0 list option -> sl_state -> sl_state **)

let sl_finalize_call_upstream _ post =
  post

(** val sl_filter : base_id0 list -> sl_state -> sl_state **)

let sl_filter b s =
  let keys = sl_gather_keys b s in
  { sl_values = (filter (fun e -> kmem (fst e) keys) s.sl_values); sl_zones =
  (filter (fun e -> kmem (fst e) keys) s.sl_zones); sl_deps = []; sl_syn =
  [] }

(** val sl_rebuild_list : sl_state -> (sym_expr * cval) list -> sl_state **)

let rec sl_rebuild_list s = function
| [] -> sl_top
| e :: r ->
  let acc = sl_rebuild_list s r in
  (match kfind (fst e) s.sl_values with
   | Some v ->
     (match kfind (fst e) s.sl_zones with
      | Some z0 -> sl_add_key (fst e) v z0 acc
      | None -> acc)
   | None -> acc)

(** val sl_rebuild : sl_state -> sl_state **)

let sl_rebuild s =
  sl_rebuild_list s s.sl_values

(** val base_mem : base_id0 -> base_id0 list -> bool **)

let base_mem b b0 =
  existsb (Zarith_shim.z_eqb b) b0

(** val zone_within : base_id0 list -> zone -> bool **)

let zone_within b z0 =
  (&&) (is_zmap z0) (forallb (fun b0 -> base_mem b0 b) (zone_base_list z0))

(** val aval_within : base_id0 list -> cval -> bool **)

let aval_within b v =
  (&&) (is_cvmap v) (forallb (fun b0 -> base_mem b0 b) (aval_base_list v))

(** val sl_reuse_list :
    base_id0 list -> sl_state -> (sym_expr * cval) list -> sl_state ->
    sl_state **)

let rec sl_reuse_list b prev l acc =
  match l with
  | [] -> acc
  | e :: r ->
    let acc' = sl_reuse_list b prev r acc in
    (match kfind (fst e) prev.sl_values with
     | Some v ->
       (match kfind (fst e) prev.sl_zones with
        | Some z0 ->
          if (&&) (zone_within b z0) (aval_within b v)
          then sl_add_key (fst e) v z0 (sl_remove_key (fst e) acc')
          else acc'
        | None -> acc')
     | None -> acc')

(** val sl_reuse : base_id0 list -> sl_state -> sl_state -> sl_state **)

let sl_reuse b current_input previous_output =
  sl_reuse_list b previous_output previous_output.sl_values
    (sl_remove_bases b current_input)

(** val sl_diff_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_diff_upstream b s =
  let keys = sl_gather_keys b s in
  { sl_values = (filter (fun e -> negb (kmem (fst e) keys)) s.sl_values);
  sl_zones = (filter (fun e -> negb (kmem (fst e) keys)) s.sl_zones);
  sl_deps = (filter (fun e -> negb (base_mem (fst e) b)) s.sl_deps); sl_syn =
  (filter (fun e -> negb (base_mem (fst e) b)) s.sl_syn) }

(** val kmap_merge : 'a1 kmap -> 'a1 kmap -> 'a1 kmap **)

let kmap_merge into t =
  fold_right (fun e acc -> kadd (fst e) (snd e) acc) into t

(** val sl_merge_upstream : sl_state -> sl_state -> sl_state option **)

let sl_merge_upstream into t =
  if existsb (fun e ->
       match kfind (fst e) into.sl_values with
       | Some _ -> true
       | None -> false) t.sl_values
  then None
  else Some { sl_values = (kmap_merge into.sl_values t.sl_values); sl_zones =
         (kmap_merge into.sl_zones t.sl_zones); sl_deps =
         (app into.sl_deps t.sl_deps); sl_syn = (app into.sl_syn t.sl_syn) }

(** val sl_reuse_upstream :
    base_id0 list -> sl_state -> sl_state -> sl_state option **)

let sl_reuse_upstream b current_input previous_output =
  sl_merge_upstream (sl_diff_upstream b current_input)
    (sl_rebuild previous_output)

(** val sl_widen_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let sl_widen_upstream sc hints s1 s2 =
  { sl_values =
    (fold_right (fun e acc ->
      match kfind (fst e) s1.sl_values with
      | Some v1 ->
        (match kfind (fst e) s2.sl_values with
         | Some v2 -> kadd (fst e) (cv_widen sc hints v1 v2) acc
         | None -> acc)
      | None -> acc) [] s1.sl_values);
    sl_zones = s2.sl_zones; sl_deps = s2.sl_deps; sl_syn = s2.sl_syn }

(** val api_ty_int : Zarith_shim.z -> bool -> scalar_ty **)

let api_ty_int bits signed =
  TyInt (bits, signed)

(** val api_ty_float : bool -> scalar_ty **)

let api_ty_float is_double =
  TyFloat is_double

(** val api_ty_ptr : scalar_ty **)

let api_ty_ptr =
  TyPtr

(** val api_econst_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> sym_expr **)

let api_econst_int v bits signed =
  EConstInt (v, bits, signed)

(** val api_econst_float : Zarith_shim.z -> bool -> sym_expr **)

let api_econst_float bits64 is_double =
  EConstFloat (bits64, is_double)

(** val api_elvar : Zarith_shim.z -> scalar_ty -> bool -> sym_expr **)

let api_elvar vid ty vol =
  ELVar (vid, ty, vol)

(** val api_elmem : sym_expr -> scalar_ty -> bool -> sym_expr **)

let api_elmem ptr ty vol =
  ELMem (ptr, ty, vol)

(** val api_eaddrof : sym_expr -> sym_expr **)

let api_eaddrof lv =
  EAddrOf lv

(** val api_eunop : unop -> sym_expr -> scalar_ty -> sym_expr **)

let api_eunop op e ty =
  EUnOp (op, e, ty)

(** val api_ebinop :
    binop -> sym_expr -> sym_expr -> scalar_ty -> sym_expr **)

let api_ebinop op e1 e2 ty =
  EBinOp (op, e1, e2, ty)

(** val api_ecast : scalar_ty -> sym_expr -> sym_expr **)

let api_ecast ty e =
  ECast (ty, e)

(** val api_is_lval : sym_expr -> bool **)

let api_is_lval =
  is_lval

(** val api_expr_ty : sym_expr -> scalar_ty **)

let api_expr_ty =
  expr_ty

(** val api_expr_is_volatile : sym_expr -> bool **)

let api_expr_is_volatile =
  expr_is_volatile

(** val api_sym_expr_cmp : sym_expr -> sym_expr -> int **)

let api_sym_expr_cmp =
  sym_expr_cmp

(** val api_sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let api_sym_expr_eqb =
  sym_expr_eqb

(** val api_key_vars : sym_expr -> Zarith_shim.z list **)

let api_key_vars =
  key_vars

(** val api_conc_int : Zarith_shim.z -> cval_conc **)

let api_conc_int z0 =
  CCInt z0

(** val api_conc_ptr : Zarith_shim.z -> Zarith_shim.z -> cval_conc **)

let api_conc_ptr b ofs =
  CCPtr (b, ofs)

(** val api_conc_float : Zarith_shim.z -> bool -> cval_conc **)

let api_conc_float =
  float_of_bits

(** val api_conc_view :
    cval_conc -> Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let api_conc_view = function
| CCInt z0 -> (Zarith_shim.z_zero, (z0, Zarith_shim.z_zero))
| CCFloat32 f ->
  (Zarith_shim.z_one,
    (((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
       f),
    Zarith_shim.z_zero))
| CCFloat64 f ->
  ((Zarith_shim.z_2p Zarith_shim.z_one),
    (((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
       f),
    Zarith_shim.z_zero))
| CCPtr (b, o) -> ((Zarith_shim.z_2p1 Zarith_shim.z_one), (b, o))
| CCGarbled _ ->
  ((Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)),
    (Zarith_shim.z_zero, Zarith_shim.z_zero))

(** val api_wrap_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_wrap_int =
  wrap_int

(** val api_eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option **)

let api_eval_unop =
  eval_unop

(** val api_eval_binop :
    binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option **)

let api_eval_binop =
  eval_binop

(** val api_eval_cast : scalar_ty -> cval_conc -> cval_conc option **)

let api_eval_cast =
  eval_cast

(** val api_conc_eq : cval_conc -> cval_conc -> bool option **)

let api_conc_eq =
  conc_eq

(** val mem_lookup :
    Zarith_shim.z -> Zarith_shim.z ->
    ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> cval_conc option **)

let rec mem_lookup b p = function
| [] -> None
| p0 :: r ->
  let (p1, c) = p0 in
  let (b', p') = p1 in
  if (&&) (Zarith_shim.z_eqb b b') (Zarith_shim.z_eqb p p')
  then Some c
  else mem_lookup b p r

(** val api_mem_make :
    ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> Zarith_shim.z list
    -> cmem **)

let api_mem_make cells dead =
  { cm_cell = (fun b p -> mem_lookup b p cells); cm_live = (fun b ->
    negb (existsb (Zarith_shim.z_eqb b) dead)) }

(** val api_mem_write :
    cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc -> cmem **)

let api_mem_write =
  cm_write

(** val api_mem_kill : Zarith_shim.z list -> cmem -> cmem **)

let api_mem_kill =
  cm_kill

(** val api_mem_cell :
    cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc option **)

let api_mem_cell =
  cell

(** val api_raw_eval : cmem -> sym_expr -> cval_conc option **)

let api_raw_eval =
  raw_eval

(** val api_eval_addr :
    cmem -> sym_expr -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_eval_addr =
  eval_addr

(** val api_aval_int : Zarith_shim.z -> cval **)

let api_aval_int =
  cv_inject_int

(** val api_aval_ints : Zarith_shim.z list -> cval **)

let api_aval_ints zs =
  CVMap ((Zarith_shim.z_zero, (ISet zs)) :: [])

(** val api_aval_ptr : Zarith_shim.z -> Zarith_shim.z -> cval **)

let api_aval_ptr b ofs =
  CVMap ((b, (ISet (ofs :: []))) :: [])

(** val api_aval_join : Zarith_shim.z -> cval -> cval -> cval **)

let api_aval_join =
  cv_join

(** val api_aval_is_included : cval -> cval -> bool **)

let api_aval_is_included =
  cv_is_included

(** val api_aval_bases : cval -> Zarith_shim.z list **)

let api_aval_bases =
  aval_base_list

(** val api_zone_bottom : zone **)

let api_zone_bottom =
  z_bottom

(** val api_zone_base : Zarith_shim.z -> zone **)

let api_zone_base b =
  z_inject b IItvTop

(** val api_zone_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> zone **)

let api_zone_range b lo hi =
  z_inject b (IItvList ((lo, hi) :: []))

(** val api_zone_join : zone -> zone -> zone **)

let api_zone_join =
  z_join

(** val api_zone_intersects : zone -> zone -> bool **)

let api_zone_intersects =
  z_intersects

(** val api_zone_bases : zone -> Zarith_shim.z list **)

let api_zone_bases =
  zone_base_list

(** val api_top : sl_state **)

let api_top =
  sl_top

(** val api_empty : sl_state **)

let api_empty =
  sl_empty

(** val api_find : sym_expr -> sl_state -> cval option **)

let api_find =
  sl_find

(** val api_find_zone : sym_expr -> sl_state -> zone option **)

let api_find_zone k s =
  kfind k s.sl_zones

(** val api_keys : sl_state -> sym_expr list **)

let api_keys s =
  map fst s.sl_values

(** val api_cardinal : sl_state -> Zarith_shim.z **)

let api_cardinal s =
  (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
    (length s.sl_values)

(** val api_deps_of : Zarith_shim.z -> sl_state -> sym_expr list **)

let api_deps_of b s =
  bfind b s.sl_deps

(** val api_syn_of : Zarith_shim.z -> sl_state -> sym_expr list **)

let api_syn_of b s =
  bfind b s.sl_syn

(** val api_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state **)

let api_add_key =
  sl_add_key

(** val api_remove_key : sym_expr -> sl_state -> sl_state **)

let api_remove_key =
  sl_remove_key

(** val api_kill : zone -> sl_state -> sl_state **)

let api_kill =
  sl_kill

(** val api_remove_bases : Zarith_shim.z list -> sl_state -> sl_state **)

let api_remove_bases =
  sl_remove_bases

(** val api_prune : (sym_expr -> bool) -> sl_state -> sl_state **)

let api_prune =
  sl_prune

(** val api_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let api_join =
  sl_join

(** val api_widen :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_widen =
  sl_widen

(** val api_narrow : sl_state -> sl_state -> sl_state **)

let api_narrow =
  sl_narrow

(** val api_is_included : sl_state -> sl_state -> bool **)

let api_is_included =
  sl_is_included

(** val api_entry : sym_expr -> cval -> zone -> val_entry **)

let api_entry k v z0 =
  { ve_key = k; ve_val = v; ve_zone = z0 }

(** val api_interesting_exp :
    (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool **)

let api_interesting_exp =
  interesting_exp

(** val api_update : val_entry list -> sl_state -> sl_state **)

let api_update =
  sl_update

(** val api_assume : val_entry list -> sl_state -> sl_state **)

let api_assume =
  sl_assume

(** val api_extract : sym_expr -> sl_state -> cval option **)

let api_extract =
  sl_extract

(** val api_store_value :
    sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state **)

let api_store_value =
  sl_store_value

(** val api_store_indeterminate : zone -> sl_state -> sl_state **)

let api_store_indeterminate =
  sl_store_indeterminate

(** val api_assign :
    val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool
    -> bool -> sl_state -> sl_state **)

let api_assign =
  sl_assign

(** val api_logic_assign : zone -> sl_state -> sl_state **)

let api_logic_assign =
  sl_logic_assign

(** val api_enter_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let api_enter_scope =
  sl_enter_scope

(** val api_leave_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let api_leave_scope =
  sl_leave_scope

(** val api_free : Zarith_shim.z list -> sl_state -> sl_state **)

let api_free =
  sl_free

(** val api_overwrite : Zarith_shim.z list -> sl_state -> sl_state **)

let api_overwrite =
  sl_overwrite

(** val api_start_call :
    val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state **)

let api_start_call =
  sl_start_call

(** val api_finalize_call :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let api_finalize_call =
  sl_finalize_call

(** val api_filter : Zarith_shim.z list -> sl_state -> sl_state **)

let api_filter =
  sl_filter

(** val api_rebuild : sl_state -> sl_state **)

let api_rebuild =
  sl_rebuild

(** val api_reuse : Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_reuse =
  sl_reuse

(** val api_leave_scope_upstream :
    Zarith_shim.z list -> sl_state -> sl_state **)

let api_leave_scope_upstream =
  sl_leave_scope_upstream

(** val api_free_upstream : Zarith_shim.z list -> sl_state -> sl_state **)

let api_free_upstream =
  sl_free_upstream

(** val api_start_call_upstream :
    val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state **)

let api_start_call_upstream =
  sl_start_call_upstream

(** val api_finalize_call_upstream :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let api_finalize_call_upstream =
  sl_finalize_call_upstream

(** val api_reuse_upstream :
    Zarith_shim.z list -> sl_state -> sl_state -> sl_state option **)

let api_reuse_upstream =
  sl_reuse_upstream

(** val api_widen_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_widen_upstream =
  sl_widen_upstream
