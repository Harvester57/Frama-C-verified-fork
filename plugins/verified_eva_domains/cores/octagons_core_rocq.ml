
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



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg
 end

module Coq_Pos =
 struct
  type mask = Pos.mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg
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

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

(** val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let z_cast size signed v =
  let factor = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size in
  if signed
  then let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       Zarith_shim.z_sub
         (Zarith_shim.z_fmod (Zarith_shim.z_add v mask0) factor) mask0
  else Zarith_shim.z_fmod v factor

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some x -> Some (f x)
| None -> None

(** val opt_map2 :
    ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option **)

let opt_map2 f o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Some (f a b)
               | None -> None)
  | None -> None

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

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val make_or_bottom :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> itv or_bottom **)

let make_or_bottom mn mx r m =
  match mn with
  | Some a ->
    (match mx with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else Value { min = mn; max = mx; rem = r; modu = m }
     | None -> Value { min = mn; max = mx; rem = r; modu = m })
  | None -> Value { min = mn; max = mx; rem = r; modu = m }

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

type fprec =
| Single
| Double

(** val prec_of : fprec -> Zarith_shim.z **)

let prec_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| Double ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val emax_of : fprec -> Zarith_shim.z **)

let emax_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| Double ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

type flt = float

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

(** val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_zero prec emax =
  (fun _ _ -> Float_shim.f_zero) prec emax false

(** val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_zero prec emax =
  (fun _ _ -> Float_shim.f_zero) prec emax true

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

type truth =
| True
| False
| Unknown

(** val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval **)

let singleton prec emax x =
  if (fun _ _ -> Float_shim.f_is_nan) prec emax x
  then FNaN
  else FItv (x, x, false)

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then (a, (Zarith_shim.z_one, Zarith_shim.z_zero))
  else let q = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let (g, p) = euclid_ext_aux r b in
       let (u, v) = p in
       (g, (v, (Zarith_shim.z_sub u (Zarith_shim.z_mul q v))))

(** val euclid_ext :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let euclid_ext a b =
  euclid_ext_aux b a

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val compute_first_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_first_common mn1 mn2 r m =
  match mn1 with
  | Some a1 ->
    (match mn2 with
     | Some a2 -> Some (round_up_to_r (Zarith_shim.z_max a1 a2) r m)
     | None -> Some (round_up_to_r a1 r m))
  | None ->
    (match mn2 with
     | Some a -> Some (round_up_to_r a r m)
     | None -> None)

(** val compute_last_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_last_common mx1 mx2 r m =
  match mx1 with
  | Some b1 ->
    (match mx2 with
     | Some b2 -> Some (round_down_to_r (Zarith_shim.z_min b1 b2) r m)
     | None -> Some (round_down_to_r b1 r m))
  | None ->
    (match mx2 with
     | Some b -> Some (round_down_to_r b r m)
     | None -> None)

(** val narrow : itv -> itv -> itv or_bottom **)

let narrow t1 t2 =
  let (g, p) = euclid_ext t1.modu t2.modu in
  let (u, _) = p in
  let diff = Zarith_shim.z_sub t2.rem t1.rem in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod diff g) Zarith_shim.z_zero
  then let k1 = Zarith_shim.z_mul u (Zarith_shim.z_fdiv diff g) in
       let x0 = Zarith_shim.z_add t1.rem (Zarith_shim.z_mul k1 t1.modu) in
       let m = Zarith_shim.z_lcm t1.modu t2.modu in
       let r = Zarith_shim.z_fmod x0 m in
       let mn = compute_first_common t1.min t2.min r m in
       let mx = compute_last_common t1.max t2.max r m in
       make_or_bottom mn mx r m
  else Bottom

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

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map Zarith_shim.z_opp t.max); max =
    (option_map Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t =
  { min = (option_map (Zarith_shim.z_add i) t.min); max =
    (option_map (Zarith_shim.z_add i) t.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t.rem) t.modu); modu = t.modu }

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

(** val sub : itv -> itv -> itv **)

let sub t1 t2 =
  add t1 (neg t2)

(** val scale : Zarith_shim.z -> itv -> itv **)

let scale f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then inject_singleton Zarith_shim.z_zero
  else if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then let m = Zarith_shim.z_mul f t.modu in
            { min = (option_map (Zarith_shim.z_mul f) t.min); max =
            (option_map (Zarith_shim.z_mul f) t.max); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t.modu) in
            { min = (option_map (Zarith_shim.z_mul f) t.max); max =
            (option_map (Zarith_shim.z_mul f) t.min); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }

(** val cast : Zarith_shim.z -> bool -> itv -> itv **)

let cast size signed t =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then top
  else let factor =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size
       in
       let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       let best_effort =
         let m = Zarith_shim.z_gcd factor t.modu in
         let r = Zarith_shim.z_fmod t.rem m in
         let lo =
           if signed then Zarith_shim.z_opp mask0 else Zarith_shim.z_zero
         in
         let hi =
           if signed
           then Zarith_shim.z_sub mask0 Zarith_shim.z_one
           else Zarith_shim.z_sub factor Zarith_shim.z_one
         in
         { min = (Some (round_up_to_r lo r m)); max = (Some
         (round_down_to_r hi r m)); rem = r; modu = m }
       in
       (match t.min with
        | Some mn ->
          (match t.max with
           | Some mx ->
             let hb_mn =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mn mask0) factor
               else Zarith_shim.z_fdiv mn factor
             in
             let hb_mx =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mx mask0) factor
               else Zarith_shim.z_fdiv mx factor
             in
             if Zarith_shim.z_eqb hb_mn hb_mx
             then if Zarith_shim.z_eqb hb_mn Zarith_shim.z_zero
                  then t
                  else let mn' = z_cast size signed mn in
                       let mx' = z_cast size signed mx in
                       let r' = Zarith_shim.z_fmod mn' t.modu in
                       { min = (Some mn'); max = (Some mx'); rem = r'; modu =
                       t.modu }
             else best_effort
           | None -> best_effort)
        | None -> best_effort)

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

(** val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let neg0 prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

type var_id = Zarith_shim.z

type zone_id = Zarith_shim.z

(** val prec64 : Zarith_shim.z **)

let prec64 =
  prec_of Double

(** val emax64 : Zarith_shim.z **)

let emax64 =
  emax_of Double

type flt64 = flt

type fval64 = fval

type var_kind =
| VKInt
| VKFloat

(** val var_kind_eqb : var_kind -> var_kind -> bool **)

let var_kind_eqb k1 k2 =
  match k1 with
  | VKInt -> (match k2 with
              | VKInt -> true
              | VKFloat -> false)
  | VKFloat -> (match k2 with
                | VKInt -> false
                | VKFloat -> true)

type operation =
| OpAdd
| OpSub

type oct_rel_op =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

(** val invert_rel_op : oct_rel_op -> oct_rel_op **)

let invert_rel_op = function
| RLt -> RGe
| RLe -> RGt
| RGt -> RLe
| RGe -> RLt
| REq -> RNe
| RNe -> REq

type oct_truth =
| OTrue
| OFalse
| OUnknown

type 'a oct_result =
| OBot
| OVal of 'a

type var_pair = { vp_fst : var_id; vp_snd : var_id }

(** val make_pair : var_id -> var_id -> (var_pair * bool) option **)

let make_pair x y =
  if Zarith_shim.z_ltb x y
  then Some ({ vp_fst = x; vp_snd = y }, false)
  else if Zarith_shim.z_ltb y x
       then Some ({ vp_fst = y; vp_snd = x }, true)
       else None

(** val pair_compare : var_pair -> var_pair -> int **)

let pair_compare p1 p2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> Zarith_shim.z_compare p1.vp_snd p2.vp_snd)
    (fun _ -> (-1))
    (fun _ -> 1)
    (Zarith_shim.z_compare p1.vp_fst p2.vp_fst)

type oct_val =
| OVInt of itv
| OVFloat of fval64

(** val ov_kind : oct_val -> var_kind **)

let ov_kind = function
| OVInt _ -> VKInt
| OVFloat _ -> VKFloat

(** val itv_is_top : itv -> bool **)

let itv_is_top t =
  match t.min with
  | Some _ -> false
  | None ->
    (match t.max with
     | Some _ -> false
     | None ->
       (&&) (Zarith_shim.z_eqb t.rem Zarith_shim.z_zero)
         (Zarith_shim.z_eqb t.modu Zarith_shim.z_one))

(** val fval_is_top : fval64 -> bool **)

let fval_is_top = function
| FNaN -> false
| FItv (lo, hi, hn) ->
  (&&) ((&&) hn (flt_eqb prec64 emax64 lo (flt_neg_inf prec64 emax64)))
    (flt_eqb prec64 emax64 hi (flt_pos_inf prec64 emax64))

(** val ov_top : var_kind -> oct_val **)

let ov_top = function
| VKInt -> OVInt top
| VKFloat -> OVFloat (top0 prec64 emax64)

(** val ov_is_top : oct_val -> bool **)

let ov_is_top = function
| OVInt t -> itv_is_top t
| OVFloat fv -> fval_is_top fv

type diamond = { d_add : oct_val; d_sub : oct_val }

(** val diamond_kind : diamond -> var_kind **)

let diamond_kind d =
  ov_kind d.d_add

type oct_entry = { oe_pair : var_pair; oe_diamond : diamond }

type itv_entry = { ie_var : var_id; ie_val : oct_val }

type rel_entry = { re_var : var_id; re_adj : var_id list }

type dep_entry = { de_var : var_id; de_zones : zone_id list }

type oct_state = { os_octs : oct_entry list; os_itvs : itv_entry list;
                   os_rels : rel_entry list; os_deps : dep_entry list }

(** val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_mem x = function
| [] -> false
| y :: ys ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> true)
     (fun _ -> false)
     (fun _ -> z_mem x ys)
     (Zarith_shim.z_compare x y))

(** val oct_find_aux : var_pair -> oct_entry list -> diamond option **)

let rec oct_find_aux p = function
| [] -> None
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> Some e.oe_diamond)
     (fun _ -> None)
     (fun _ -> oct_find_aux p es)
     (pair_compare p e.oe_pair))

(** val oct_find : var_pair -> oct_state -> diamond option **)

let oct_find p st =
  oct_find_aux p st.os_octs

(** val itv_find_aux : var_id -> itv_entry list -> oct_val option **)

let rec itv_find_aux v = function
| [] -> None
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> Some e.ie_val)
     (fun _ -> None)
     (fun _ -> itv_find_aux v es)
     (Zarith_shim.z_compare v e.ie_var))

(** val itv_find : var_id -> oct_state -> oct_val option **)

let itv_find v st =
  itv_find_aux v st.os_itvs

(** val rel_find_aux : var_id -> rel_entry list -> var_id list **)

let rec rel_find_aux v = function
| [] -> []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> e.re_adj)
     (fun _ -> [])
     (fun _ -> rel_find_aux v es)
     (Zarith_shim.z_compare v e.re_var))

(** val rel_find : var_id -> oct_state -> var_id list **)

let rel_find v st =
  rel_find_aux v st.os_rels

(** val dep_find_aux : var_id -> dep_entry list -> zone_id list **)

let rec dep_find_aux v = function
| [] -> []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> e.de_zones)
     (fun _ -> [])
     (fun _ -> dep_find_aux v es)
     (Zarith_shim.z_compare v e.de_var))

(** val dep_find : var_id -> oct_state -> zone_id list **)

let dep_find v st =
  dep_find_aux v st.os_deps

(** val ov_is_included : oct_val -> oct_val -> bool **)

let ov_is_included v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> is_included t1 t2
     | OVFloat _ -> false)
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> false
     | OVFloat f2 -> is_included0 prec64 emax64 f1 f2)

(** val ov_join : oct_val -> oct_val -> oct_val **)

let ov_join v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (join t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (join0 prec64 emax64 f1 f2))

(** val fval_narrow_real : fval64 -> fval64 -> fval64 oct_result **)

let fval_narrow_real v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> OVal FNaN
     | FItv (_, _, n2) -> if n2 then OVal FNaN else OBot)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then OVal FNaN else OBot
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec64 emax64 lo1 lo2 in
       let hi = flt_min prec64 emax64 hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec64 emax64 lo hi
       then OVal (FItv (lo, hi, hn))
       else if (&&) (flt_eqb prec64 emax64 lo (flt_pos_zero prec64 emax64))
                 (flt_eqb prec64 emax64 hi (flt_neg_zero prec64 emax64))
            then OVal (FItv ((flt_neg_zero prec64 emax64),
                   (flt_pos_zero prec64 emax64), hn))
            else if hn then OVal FNaN else OBot)

(** val ov_narrow : oct_val -> oct_val -> oct_val oct_result **)

let ov_narrow v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 ->
       (match narrow t1 t2 with
        | Bottom -> OBot
        | Value t -> OVal (OVInt t))
     | OVFloat _ -> OBot)
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> OBot
     | OVFloat f2 ->
       (match fval_narrow_real f1 f2 with
        | OBot -> OBot
        | OVal f -> OVal (OVFloat f)))

(** val ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val **)

let ov_widen hints v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (widen hints t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (widen0 prec64 emax64 [] f1 f2))

(** val ov_neg : oct_val -> oct_val **)

let ov_neg = function
| OVInt t -> OVInt (neg t)
| OVFloat f -> OVFloat (neg0 prec64 emax64 f)

(** val fval_add_real : fval64 -> fval64 -> fval64 **)

let fval_add_real v1 v2 =
  match v1 with
  | FNaN -> top0 prec64 emax64
  | FItv (b1, e1, b) ->
    if b
    then top0 prec64 emax64
    else (match v2 with
          | FNaN -> top0 prec64 emax64
          | FItv (b2, e2, b0) ->
            if b0
            then top0 prec64 emax64
            else if (&&)
                      ((&&)
                        ((&&)
                          ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64
                            b1)
                          ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64
                            e1))
                        ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64 b2))
                      ((fun _ _ -> Float_shim.f_is_finite) prec64 emax64 e2)
                 then let lo =
                        Float_shim.f_add prec64 emax64 Float_shim.DN b1 b2
                      in
                      let hi =
                        Float_shim.f_add prec64 emax64 Float_shim.UP e1 e2
                      in
                      FItv (lo, hi, false)
                 else top0 prec64 emax64)

(** val fval_sub_real : fval64 -> fval64 -> fval64 **)

let fval_sub_real v1 v2 =
  fval_add_real v1 (neg0 prec64 emax64 v2)

(** val ov_add : oct_val -> oct_val -> oct_val **)

let ov_add v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (add t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (fval_add_real f1 f2))

(** val ov_sub : oct_val -> oct_val -> oct_val **)

let ov_sub v1 v2 =
  match v1 with
  | OVInt t1 ->
    (match v2 with
     | OVInt t2 -> OVInt (sub t1 t2)
     | OVFloat _ -> ov_top (ov_kind v1))
  | OVFloat f1 ->
    (match v2 with
     | OVInt _ -> ov_top (ov_kind v1)
     | OVFloat f2 -> OVFloat (fval_sub_real f1 f2))

(** val ov_apply : operation -> oct_val -> oct_val -> oct_val **)

let ov_apply op v1 v2 =
  match op with
  | OpAdd -> ov_add v1 v2
  | OpSub -> ov_sub v1 v2

(** val ov_singleton_int : Zarith_shim.z -> oct_val **)

let ov_singleton_int z0 =
  OVInt (inject_singleton z0)

(** val ov_range_int :
    Zarith_shim.z option -> Zarith_shim.z option -> oct_val **)

let ov_range_int mn mx =
  OVInt (inject_range mn mx)

(** val ov_singleton_float : flt64 -> oct_val **)

let ov_singleton_float f =
  OVFloat (singleton prec64 emax64 f)

(** val diamond_top : var_kind -> diamond **)

let diamond_top k =
  { d_add = (ov_top k); d_sub = (ov_top k) }

(** val diamond_is_top : diamond -> bool **)

let diamond_is_top d =
  (&&) (ov_is_top d.d_add) (ov_is_top d.d_sub)

(** val diamond_make : operation -> oct_val -> diamond **)

let diamond_make op v =
  match op with
  | OpAdd -> { d_add = v; d_sub = (ov_top (ov_kind v)) }
  | OpSub -> { d_add = (ov_top (ov_kind v)); d_sub = v }

(** val diamond_swap : bool -> diamond -> diamond **)

let diamond_swap sw d =
  if sw then { d_add = d.d_add; d_sub = (ov_neg d.d_sub) } else d

(** val diamond_neg : diamond -> diamond **)

let diamond_neg d =
  { d_add = (ov_neg d.d_add); d_sub = (ov_neg d.d_sub) }

(** val diamond_is_included : diamond -> diamond -> bool **)

let diamond_is_included d1 d2 =
  (&&) (ov_is_included d1.d_add d2.d_add) (ov_is_included d1.d_sub d2.d_sub)

(** val diamond_join : diamond -> diamond -> diamond **)

let diamond_join d1 d2 =
  { d_add = (ov_join d1.d_add d2.d_add); d_sub = (ov_join d1.d_sub d2.d_sub) }

(** val diamond_narrow : diamond -> diamond -> diamond oct_result **)

let diamond_narrow d1 d2 =
  match ov_narrow d1.d_add d2.d_add with
  | OBot -> OBot
  | OVal a ->
    (match ov_narrow d1.d_sub d2.d_sub with
     | OBot -> OBot
     | OVal s -> OVal { d_add = a; d_sub = s })

(** val diamond_widen :
    Zarith_shim.z list -> diamond -> diamond -> diamond **)

let diamond_widen hints d1 d2 =
  { d_add = (ov_widen hints d1.d_add d2.d_add); d_sub =
    (ov_widen hints d1.d_sub d2.d_sub) }

(** val diamond_from_intervals : oct_val -> oct_val -> diamond **)

let diamond_from_intervals v1 v2 =
  { d_add = (ov_add v1 v2); d_sub = (ov_sub v1 v2) }

(** val diamond_transitive : diamond -> diamond -> diamond oct_result **)

let diamond_transitive d_xy d_yz =
  let xz_add_1 = ov_sub d_xy.d_add d_yz.d_sub in
  let xz_add_2 = ov_add d_xy.d_sub d_yz.d_add in
  let xz_sub_1 = ov_sub d_xy.d_add d_yz.d_add in
  let xz_sub_2 = ov_add d_xy.d_sub d_yz.d_sub in
  (match ov_narrow xz_add_1 xz_add_2 with
   | OBot -> OBot
   | OVal a ->
     (match ov_narrow xz_sub_1 xz_sub_2 with
      | OBot -> OBot
      | OVal s -> OVal { d_add = a; d_sub = s }))

(** val z_insert :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec z_insert x = function
| [] -> x :: []
| y :: ys ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> y :: ys)
     (fun _ -> x :: (y :: ys))
     (fun _ -> y :: (z_insert x ys))
     (Zarith_shim.z_compare x y))

(** val z_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec z_union l1 l2 =
  match l1 with
  | [] -> l2
  | x :: xs -> z_insert x (z_union xs l2)

(** val z_sort_dedup : Zarith_shim.z list -> Zarith_shim.z list **)

let z_sort_dedup l =
  fold_right z_insert [] l

(** val rel_add_edge :
    var_id -> var_id -> rel_entry list -> rel_entry list **)

let rec rel_add_edge x y = function
| [] -> { re_var = x; re_adj = (y :: []) } :: []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { re_var = e.re_var; re_adj =
     (z_insert y e.re_adj) } :: es)
     (fun _ -> { re_var = x; re_adj = (y :: []) } :: (e :: es))
     (fun _ -> e :: (rel_add_edge x y es))
     (Zarith_shim.z_compare x e.re_var))

(** val rels_from_octs_acc :
    oct_entry list -> rel_entry list -> rel_entry list **)

let rec rels_from_octs_acc octs acc =
  match octs with
  | [] -> acc
  | e :: es ->
    let acc1 = rel_add_edge e.oe_pair.vp_fst e.oe_pair.vp_snd acc in
    let acc2 = rel_add_edge e.oe_pair.vp_snd e.oe_pair.vp_fst acc1 in
    rels_from_octs_acc es acc2

(** val rels_from_octs : oct_entry list -> rel_entry list **)

let rels_from_octs octs =
  rels_from_octs_acc octs []

(** val oct_insert :
    var_pair -> diamond -> oct_entry list -> oct_entry list **)

let rec oct_insert p d = function
| [] -> { oe_pair = p; oe_diamond = d } :: []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { oe_pair = p; oe_diamond = d } :: es)
     (fun _ -> { oe_pair = p; oe_diamond = d } :: (e :: es))
     (fun _ -> e :: (oct_insert p d es))
     (pair_compare p e.oe_pair))

(** val itv_insert : var_id -> oct_val -> itv_entry list -> itv_entry list **)

let rec itv_insert v ov = function
| [] -> { ie_var = v; ie_val = ov } :: []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { ie_var = v; ie_val = ov } :: es)
     (fun _ -> { ie_var = v; ie_val = ov } :: (e :: es))
     (fun _ -> e :: (itv_insert v ov es))
     (Zarith_shim.z_compare v e.ie_var))

(** val itv_remove : var_id -> itv_entry list -> itv_entry list **)

let rec itv_remove v = function
| [] -> []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> es)
     (fun _ -> e :: es)
     (fun _ -> e :: (itv_remove v es))
     (Zarith_shim.z_compare v e.ie_var))

(** val dep_insert :
    var_id -> zone_id list -> dep_entry list -> dep_entry list **)

let rec dep_insert v zs = function
| [] -> { de_var = v; de_zones = zs } :: []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { de_var = v; de_zones = zs } :: es)
     (fun _ -> { de_var = v; de_zones = zs } :: (e :: es))
     (fun _ -> e :: (dep_insert v zs es))
     (Zarith_shim.z_compare v e.de_var))

(** val dep_remove : var_id -> dep_entry list -> dep_entry list **)

let rec dep_remove v = function
| [] -> []
| e :: es ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> es)
     (fun _ -> e :: es)
     (fun _ -> e :: (dep_remove v es))
     (Zarith_shim.z_compare v e.de_var))

(** val dep_union_aux : dep_entry list -> dep_entry list -> dep_entry list **)

let rec dep_union_aux l1 l2 =
  match l1 with
  | [] -> l2
  | e :: es ->
    let rest = dep_union_aux es l2 in
    dep_insert e.de_var (z_union e.de_zones (dep_find_aux e.de_var rest)) rest

(** val oct_top : oct_state **)

let oct_top =
  { os_octs = []; os_itvs = []; os_rels = []; os_deps = [] }

(** val oct_is_top : oct_state -> bool **)

let oct_is_top st =
  match st.os_octs with
  | [] -> (match st.os_itvs with
           | [] -> true
           | _ :: _ -> false)
  | _ :: _ -> false

(** val oct_set_interval : var_id -> oct_val -> oct_state -> oct_state **)

let oct_set_interval v ov st =
  let itvs' =
    if ov_is_top ov
    then itv_remove v st.os_itvs
    else itv_insert v ov st.os_itvs
  in
  { os_octs = st.os_octs; os_itvs = itvs'; os_rels = st.os_rels; os_deps =
  st.os_deps }

(** val oct_narrow_interval :
    var_id -> oct_val -> oct_state -> oct_state oct_result **)

let oct_narrow_interval v ov st =
  match itv_find v st with
  | Some ov0 ->
    (match ov_narrow ov0 ov with
     | OBot -> OBot
     | OVal ov' -> OVal (oct_set_interval v ov' st))
  | None -> OVal (oct_set_interval v ov st)

(** val oct_set_deps : var_id -> zone_id list -> oct_state -> oct_state **)

let oct_set_deps v zs st =
  { os_octs = st.os_octs; os_itvs = st.os_itvs; os_rels = st.os_rels;
    os_deps = (dep_insert v (z_sort_dedup zs) st.os_deps) }

(** val oct_add_diamond_nosat :
    var_pair -> diamond -> oct_state -> oct_state oct_result **)

let oct_add_diamond_nosat p d st =
  if diamond_is_top d
  then OVal st
  else (match oct_find p st with
        | Some d0 ->
          (match diamond_narrow d0 d with
           | OBot -> OBot
           | OVal d' ->
             let octs' = oct_insert p d' st.os_octs in
             let rels1 = rel_add_edge p.vp_fst p.vp_snd st.os_rels in
             let rels2 = rel_add_edge p.vp_snd p.vp_fst rels1 in
             OVal { os_octs = octs'; os_itvs = st.os_itvs; os_rels = rels2;
             os_deps = st.os_deps })
        | None ->
          let octs' = oct_insert p d st.os_octs in
          let rels1 = rel_add_edge p.vp_fst p.vp_snd st.os_rels in
          let rels2 = rel_add_edge p.vp_snd p.vp_fst rels1 in
          OVal { os_octs = octs'; os_itvs = st.os_itvs; os_rels = rels2;
          os_deps = st.os_deps })

(** val oct_related_diamonds_aux :
    var_id -> var_id list -> oct_state -> (var_id * diamond) list **)

let rec oct_related_diamonds_aux x adj st =
  match adj with
  | [] -> []
  | z0 :: zs ->
    (match make_pair x z0 with
     | Some p0 ->
       let (p, sw) = p0 in
       (match oct_find p st with
        | Some d ->
          (z0, (diamond_swap sw d)) :: (oct_related_diamonds_aux x zs st)
        | None -> oct_related_diamonds_aux x zs st)
     | None -> oct_related_diamonds_aux x zs st)

(** val oct_related_diamonds :
    var_id -> oct_state -> (var_id * diamond) list **)

let oct_related_diamonds x st =
  oct_related_diamonds_aux x (rel_find x st) st

(** val oct_saturate_list :
    var_id -> diamond -> (var_id * diamond) list -> oct_state -> oct_state
    oct_result **)

let rec oct_saturate_list src d_src_mid adj st =
  match adj with
  | [] -> OVal st
  | p :: rest ->
    let (z0, d_mid_z) = p in
    (match make_pair src z0 with
     | Some p0 ->
       let (p1, sw) = p0 in
       if var_kind_eqb (diamond_kind d_src_mid) (diamond_kind d_mid_z)
       then (match diamond_transitive d_src_mid d_mid_z with
             | OBot -> OBot
             | OVal d_src_z ->
               (match oct_add_diamond_nosat p1 (diamond_swap sw d_src_z) st with
                | OBot -> OBot
                | OVal st' -> oct_saturate_list src d_src_mid rest st'))
       else oct_saturate_list src d_src_mid rest st
     | None -> oct_saturate_list src d_src_mid rest st)

(** val oct_add_diamond :
    bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result **)

let oct_add_diamond saturate x y d st =
  match make_pair x y with
  | Some p0 ->
    let (p, sw) = p0 in
    (match oct_add_diamond_nosat p (diamond_swap sw d) st with
     | OBot -> OBot
     | OVal st1 ->
       if saturate
       then let adj_y = oct_related_diamonds y st1 in
            (match oct_saturate_list x d adj_y st1 with
             | OBot -> OBot
             | OVal st2 ->
               let adj_x = oct_related_diamonds x st2 in
               oct_saturate_list y (diamond_swap true d) adj_x st2)
       else OVal st1)
  | None -> OVal st

(** val oct_add :
    bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
    oct_result **)

let oct_add saturate x y op v st =
  oct_add_diamond saturate x y (diamond_make op v) st

(** val oct_octs_included : oct_state -> oct_entry list -> bool **)

let rec oct_octs_included st1 = function
| [] -> true
| e :: es ->
  (match oct_find e.oe_pair st1 with
   | Some d1 ->
     (&&) (diamond_is_included d1 e.oe_diamond) (oct_octs_included st1 es)
   | None -> false)

(** val oct_itvs_included : oct_state -> itv_entry list -> bool **)

let rec oct_itvs_included st1 = function
| [] -> true
| e :: es ->
  (match itv_find e.ie_var st1 with
   | Some ov1 -> (&&) (ov_is_included ov1 e.ie_val) (oct_itvs_included st1 es)
   | None -> false)

(** val oct_is_included : oct_state -> oct_state -> bool **)

let oct_is_included st1 st2 =
  (&&) (oct_octs_included st1 st2.os_octs) (oct_itvs_included st1 st2.os_itvs)

(** val infer_diamond_opt : var_pair -> oct_state -> diamond option **)

let infer_diamond_opt p st =
  match itv_find p.vp_fst st with
  | Some v1 ->
    (match itv_find p.vp_snd st with
     | Some v2 ->
       if var_kind_eqb (ov_kind v1) (ov_kind v2)
       then Some (diamond_from_intervals v1 v2)
       else None
     | None -> None)
  | None -> None

(** val merge_octs_join_like :
    (diamond -> diamond -> diamond) -> bool -> oct_state -> oct_state ->
    oct_entry list -> oct_entry list -> oct_entry list **)

let rec merge_octs_join_like comb infer_itvs st1 st2 l1 =
  let rec go l2 =
    match l1 with
    | [] ->
      (match l2 with
       | [] -> []
       | e2 :: es2 ->
         if infer_itvs
         then (match infer_diamond_opt e2.oe_pair st1 with
               | Some d1 ->
                 if var_kind_eqb (diamond_kind d1)
                      (diamond_kind e2.oe_diamond)
                 then let d = comb d1 e2.oe_diamond in
                      if diamond_is_top d
                      then go es2
                      else { oe_pair = e2.oe_pair; oe_diamond =
                             d } :: (go es2)
                 else go es2
               | None -> go es2)
         else [])
    | e1 :: es1 ->
      (match l2 with
       | [] ->
         if infer_itvs
         then (match infer_diamond_opt e1.oe_pair st2 with
               | Some d2 ->
                 if var_kind_eqb (diamond_kind e1.oe_diamond)
                      (diamond_kind d2)
                 then let d = comb e1.oe_diamond d2 in
                      if diamond_is_top d
                      then merge_octs_join_like comb infer_itvs st1 st2 es1 []
                      else { oe_pair = e1.oe_pair; oe_diamond =
                             d } :: (merge_octs_join_like comb infer_itvs st1
                                      st2 es1 [])
                 else merge_octs_join_like comb infer_itvs st1 st2 es1 []
               | None -> merge_octs_join_like comb infer_itvs st1 st2 es1 [])
         else []
       | e2 :: es2 ->
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ ->
            let rest = merge_octs_join_like comb infer_itvs st1 st2 es1 es2 in
            if var_kind_eqb (diamond_kind e1.oe_diamond)
                 (diamond_kind e2.oe_diamond)
            then let d = comb e1.oe_diamond e2.oe_diamond in
                 if diamond_is_top d
                 then rest
                 else { oe_pair = e1.oe_pair; oe_diamond = d } :: rest
            else rest)
            (fun _ ->
            let rest =
              merge_octs_join_like comb infer_itvs st1 st2 es1 (e2 :: es2)
            in
            if infer_itvs
            then (match infer_diamond_opt e1.oe_pair st2 with
                  | Some d2 ->
                    if var_kind_eqb (diamond_kind e1.oe_diamond)
                         (diamond_kind d2)
                    then let d = comb e1.oe_diamond d2 in
                         if diamond_is_top d
                         then rest
                         else { oe_pair = e1.oe_pair; oe_diamond = d } :: rest
                    else rest
                  | None -> rest)
            else rest)
            (fun _ ->
            let rest = go es2 in
            if infer_itvs
            then (match infer_diamond_opt e2.oe_pair st1 with
                  | Some d1 ->
                    if var_kind_eqb (diamond_kind d1)
                         (diamond_kind e2.oe_diamond)
                    then let d = comb d1 e2.oe_diamond in
                         if diamond_is_top d
                         then rest
                         else { oe_pair = e2.oe_pair; oe_diamond = d } :: rest
                    else rest
                  | None -> rest)
            else rest)
            (pair_compare e1.oe_pair e2.oe_pair)))
  in go

(** val merge_itvs_join_like :
    (oct_val -> oct_val -> oct_val) -> itv_entry list -> itv_entry list ->
    itv_entry list **)

let rec merge_itvs_join_like comb l1 =
  let rec go l2 =
    match l1 with
    | [] -> []
    | e1 :: es1 ->
      (match l2 with
       | [] -> []
       | e2 :: es2 ->
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ ->
            let rest = merge_itvs_join_like comb es1 es2 in
            if var_kind_eqb (ov_kind e1.ie_val) (ov_kind e2.ie_val)
            then let ov = comb e1.ie_val e2.ie_val in
                 if ov_is_top ov
                 then rest
                 else { ie_var = e1.ie_var; ie_val = ov } :: rest
            else rest)
            (fun _ -> merge_itvs_join_like comb es1 (e2 :: es2))
            (fun _ -> go es2)
            (Zarith_shim.z_compare e1.ie_var e2.ie_var)))
  in go

(** val oct_join : bool -> oct_state -> oct_state -> oct_state **)

let oct_join infer_itvs st1 st2 =
  let octs =
    merge_octs_join_like diamond_join infer_itvs st1 st2 st1.os_octs
      st2.os_octs
  in
  let itvs = merge_itvs_join_like ov_join st1.os_itvs st2.os_itvs in
  let rels = rels_from_octs octs in
  let deps = dep_union_aux st1.os_deps st2.os_deps in
  { os_octs = octs; os_itvs = itvs; os_rels = rels; os_deps = deps }

(** val oct_widen :
    bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state **)

let oct_widen infer_itvs hints st1 st2 =
  let octs =
    merge_octs_join_like (diamond_widen hints) infer_itvs st1 st2 st1.os_octs
      st2.os_octs
  in
  let itvs = merge_itvs_join_like (ov_widen hints) st1.os_itvs st2.os_itvs in
  let rels = rels_from_octs octs in
  let deps = dep_union_aux st1.os_deps st2.os_deps in
  { os_octs = octs; os_itvs = itvs; os_rels = rels; os_deps = deps }

(** val merge_octs_narrow :
    oct_entry list -> oct_entry list -> oct_entry list oct_result **)

let rec merge_octs_narrow l1 =
  let rec go l2 =
    match l1 with
    | [] -> OVal l2
    | e1 :: es1 ->
      (match l2 with
       | [] -> OVal l1
       | e2 :: es2 ->
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ ->
            match diamond_narrow e1.oe_diamond e2.oe_diamond with
            | OBot -> OBot
            | OVal d ->
              (match merge_octs_narrow es1 es2 with
               | OBot -> OBot
               | OVal rest ->
                 OVal ({ oe_pair = e1.oe_pair; oe_diamond = d } :: rest)))
            (fun _ ->
            match merge_octs_narrow es1 (e2 :: es2) with
            | OBot -> OBot
            | OVal rest -> OVal (e1 :: rest))
            (fun _ ->
            match go es2 with
            | OBot -> OBot
            | OVal rest -> OVal (e2 :: rest))
            (pair_compare e1.oe_pair e2.oe_pair)))
  in go

(** val merge_itvs_narrow :
    itv_entry list -> itv_entry list -> itv_entry list oct_result **)

let rec merge_itvs_narrow l1 =
  let rec go l2 =
    match l1 with
    | [] -> OVal l2
    | e1 :: es1 ->
      (match l2 with
       | [] -> OVal l1
       | e2 :: es2 ->
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ ->
            match ov_narrow e1.ie_val e2.ie_val with
            | OBot -> OBot
            | OVal ov ->
              (match merge_itvs_narrow es1 es2 with
               | OBot -> OBot
               | OVal rest ->
                 OVal ({ ie_var = e1.ie_var; ie_val = ov } :: rest)))
            (fun _ ->
            match merge_itvs_narrow es1 (e2 :: es2) with
            | OBot -> OBot
            | OVal rest -> OVal (e1 :: rest))
            (fun _ ->
            match go es2 with
            | OBot -> OBot
            | OVal rest -> OVal (e2 :: rest))
            (Zarith_shim.z_compare e1.ie_var e2.ie_var)))
  in go

(** val oct_narrow : oct_state -> oct_state -> oct_state oct_result **)

let oct_narrow st1 st2 =
  match merge_octs_narrow st1.os_octs st2.os_octs with
  | OBot -> OBot
  | OVal octs ->
    (match merge_itvs_narrow st1.os_itvs st2.os_itvs with
     | OBot -> OBot
     | OVal itvs ->
       OVal { os_octs = octs; os_itvs = itvs; os_rels = (rels_from_octs octs);
         os_deps = (dep_union_aux st1.os_deps st2.os_deps) })

(** val oct_forget_var : var_id -> oct_state -> oct_state **)

let oct_forget_var x st =
  let octs' =
    filter (fun e ->
      (&&) (negb (Zarith_shim.z_eqb e.oe_pair.vp_fst x))
        (negb (Zarith_shim.z_eqb e.oe_pair.vp_snd x)))
      st.os_octs
  in
  let itvs' = itv_remove x st.os_itvs in
  let rels' = rels_from_octs octs' in
  let deps' = dep_remove x st.os_deps in
  { os_octs = octs'; os_itvs = itvs'; os_rels = rels'; os_deps = deps' }

(** val oct_kill_zone : zone_id -> oct_state -> oct_state **)

let oct_kill_zone z0 st =
  let killed = fun v -> z_mem z0 (dep_find v st) in
  let octs' =
    filter (fun e ->
      (&&) (negb (killed e.oe_pair.vp_fst)) (negb (killed e.oe_pair.vp_snd)))
      st.os_octs
  in
  let itvs' = filter (fun e -> negb (killed e.ie_var)) st.os_itvs in
  let rels' = rels_from_octs octs' in
  let deps' = filter (fun e -> negb (killed e.de_var)) st.os_deps in
  { os_octs = octs'; os_itvs = itvs'; os_rels = rels'; os_deps = deps' }

(** val oct_kill_zones : zone_id list -> oct_state -> oct_state **)

let oct_kill_zones zs st =
  fold_left (fun s z0 -> oct_kill_zone z0 s) zs st

(** val diff_if_one : itv -> itv -> itv or_bottom **)

let diff_if_one l r =
  match r.min with
  | Some a ->
    (match r.max with
     | Some b ->
       if Zarith_shim.z_eqb a b
       then (match l.min with
             | Some mn ->
               if Zarith_shim.z_eqb mn a
               then make_or_bottom (Some (Zarith_shim.z_add mn l.modu)) l.max
                      l.rem l.modu
               else (match l.max with
                     | Some mx ->
                       if Zarith_shim.z_eqb mx a
                       then make_or_bottom l.min (Some
                              (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                       else Value l
                     | None -> Value l)
             | None ->
               (match l.max with
                | Some mx ->
                  if Zarith_shim.z_eqb mx a
                  then make_or_bottom l.min (Some
                         (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                  else Value l
                | None -> Value l))
       else Value l
     | None -> Value l)
  | None -> Value l

(** val flt_ieee_ltb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_ltb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> false)
       (fun _ -> true)
       (fun _ -> false)
       c)
  | None -> false

(** val flt_ieee_leb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_leb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> true)
       (fun _ -> false)
       c)
  | None -> false

(** val flt_ieee_eqb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_eqb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> false)
       (fun _ -> false)
       c)
  | None -> false

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val forward_eq :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_eq prec emax b1 e1 b2 e2 =
  if (||) (flt_ieee_ltb prec emax e2 b1) (flt_ieee_ltb prec emax e1 b2)
  then False
  else if (&&) (flt_ieee_eqb prec emax b1 e1) (flt_ieee_eqb prec emax b2 e2)
       then True
       else Unknown

(** val forward_le :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_le prec emax b1 e1 b2 e2 =
  if flt_ieee_leb prec emax e1 b2
  then True
  else if flt_ieee_ltb prec emax e2 b1 then False else Unknown

(** val forward_lt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_lt prec emax b1 e1 b2 e2 =
  if flt_ieee_ltb prec emax e1 b2
  then True
  else if flt_ieee_leb prec emax e2 b1 then False else Unknown

(** val forward_comp :
    Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> truth **)

let forward_comp prec emax op v1 v2 =
  match v1 with
  | FNaN -> (match op with
             | Ne -> True
             | _ -> False)
  | FItv (b1, e1, n1) ->
    (match v2 with
     | FNaN -> (match op with
                | Ne -> True
                | _ -> False)
     | FItv (b2, e2, n2) ->
       let r =
         match op with
         | Lt -> forward_lt prec emax b1 e1 b2 e2
         | Le -> forward_le prec emax b1 e1 b2 e2
         | Gt -> forward_lt prec emax b2 e2 b1 e1
         | Ge -> forward_le prec emax b2 e2 b1 e1
         | Eq -> forward_eq prec emax b1 e1 b2 e2
         | Ne -> inv_truth (forward_eq prec emax b1 e1 b2 e2)
       in
       if (||) n1 n2
       then (match op with
             | Ne -> (match r with
                      | True -> True
                      | _ -> Unknown)
             | _ -> (match r with
                     | True -> Unknown
                     | x -> x))
       else r)

(** val comparison_range : oct_rel_op -> Zarith_shim.z -> itv **)

let comparison_range op c =
  match op with
  | RLt -> inject_range None (Some (Zarith_shim.z_sub c Zarith_shim.z_one))
  | RLe -> inject_range None (Some c)
  | RGt -> inject_range (Some (Zarith_shim.z_add c Zarith_shim.z_one)) None
  | RGe -> inject_range (Some c) None
  | REq -> inject_singleton c
  | RNe -> top

(** val fval_rel_of_oct_rel : oct_rel_op -> relation **)

let fval_rel_of_oct_rel = function
| RLt -> Lt
| RLe -> Le
| RGt -> Gt
| RGe -> Ge
| REq -> Eq
| RNe -> Ne

(** val oct_truth_of_fval_truth : truth -> oct_truth **)

let oct_truth_of_fval_truth = function
| True -> OTrue
| False -> OFalse
| Unknown -> OUnknown

(** val eval_rel_op_Z_bool :
    oct_rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_rel_op_Z_bool op x y =
  match op with
  | RLt -> Zarith_shim.z_ltb x y
  | RLe -> Zarith_shim.z_leb x y
  | RGt -> Zarith_shim.z_gtb x y
  | RGe -> Zarith_shim.z_geb x y
  | REq -> Zarith_shim.z_eqb x y
  | RNe -> negb (Zarith_shim.z_eqb x y)

(** val ov_narrow_or_left : oct_val -> oct_val -> oct_val **)

let ov_narrow_or_left v1 v2 =
  match ov_narrow v1 v2 with
  | OBot -> v1
  | OVal v -> v

(** val oct_eval_add :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let oct_eval_add x y k st =
  let v_oct =
    match make_pair x y with
    | Some p0 ->
      let (p, _) = p0 in
      (match oct_find p st with
       | Some d ->
         if var_kind_eqb (diamond_kind d) k then d.d_add else ov_top k
       | None -> ov_top k)
    | None -> ov_top k
  in
  (match itv_find x st with
   | Some vx ->
     (match itv_find y st with
      | Some vy ->
        if (&&) (var_kind_eqb (ov_kind vx) k) (var_kind_eqb (ov_kind vy) k)
        then ov_narrow_or_left v_oct (ov_add vx vy)
        else v_oct
      | None -> v_oct)
   | None -> v_oct)

(** val oct_eval_sub :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let oct_eval_sub x y k st =
  match make_pair x y with
  | Some p0 ->
    let (p, sw) = p0 in
    let v_oct =
      match oct_find p st with
      | Some d ->
        if var_kind_eqb (diamond_kind d) k
        then (diamond_swap sw d).d_sub
        else ov_top k
      | None -> ov_top k
    in
    (match itv_find x st with
     | Some vx ->
       (match itv_find y st with
        | Some vy ->
          if (&&) (var_kind_eqb (ov_kind vx) k) (var_kind_eqb (ov_kind vy) k)
          then ov_narrow_or_left v_oct (ov_sub vx vy)
          else v_oct
        | None -> v_oct)
     | None -> v_oct)
  | None ->
    (match k with
     | VKInt -> ov_singleton_int Zarith_shim.z_zero
     | VKFloat -> ov_top VKFloat)

(** val oct_eval_cmp :
    oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth **)

let oct_eval_cmp op x y k st =
  match k with
  | VKInt ->
    let v = oct_eval_sub x y VKInt st in
    (match op with
     | RNe ->
       let r = OVInt (comparison_range REq Zarith_shim.z_zero) in
       if ov_is_included v r
       then OFalse
       else (match ov_narrow v r with
             | OBot -> OTrue
             | OVal _ -> OUnknown)
     | _ ->
       let r = OVInt (comparison_range op Zarith_shim.z_zero) in
       if ov_is_included v r
       then OTrue
       else (match ov_narrow v r with
             | OBot -> OFalse
             | OVal _ -> OUnknown))
  | VKFloat ->
    (match itv_find x st with
     | Some o ->
       (match o with
        | OVInt _ -> OUnknown
        | OVFloat fx ->
          (match itv_find y st with
           | Some o0 ->
             (match o0 with
              | OVInt _ -> OUnknown
              | OVFloat fy ->
                oct_truth_of_fval_truth
                  (forward_comp prec64 emax64 (fval_rel_of_oct_rel op) fx fy))
           | None -> OUnknown))
     | None -> OUnknown)

(** val oct_infer_var_aux :
    var_kind -> oct_val -> (var_id * diamond) list -> oct_state -> oct_val **)

let rec oct_infer_var_aux k acc rels st =
  match rels with
  | [] -> acc
  | p :: rest ->
    let (y, d) = p in
    let acc' =
      if var_kind_eqb (diamond_kind d) k
      then (match itv_find y st with
            | Some vy ->
              if var_kind_eqb (ov_kind vy) k
              then let acc1 = ov_narrow_or_left acc (ov_sub d.d_add vy) in
                   ov_narrow_or_left acc1 (ov_add d.d_sub vy)
              else acc
            | None -> acc)
      else acc
    in
    oct_infer_var_aux k acc' rest st

(** val oct_infer_var_interval :
    var_id -> var_kind -> oct_state -> oct_val **)

let oct_infer_var_interval x k st =
  let init =
    match itv_find x st with
    | Some vx -> if var_kind_eqb (ov_kind vx) k then vx else ov_top k
    | None -> ov_top k
  in
  oct_infer_var_aux k init (oct_related_diamonds x st) st

(** val oct_assume_double :
    var_id -> oct_rel_op -> Zarith_shim.z -> oct_state -> oct_state oct_result **)

let oct_assume_double x cmp c st =
  match cmp with
  | RLt ->
    oct_narrow_interval x
      (ov_range_int None (Some
        (Zarith_shim.z_fdiv (Zarith_shim.z_sub c Zarith_shim.z_one)
          (Zarith_shim.z_2p Zarith_shim.z_one))))
      st
  | RLe ->
    oct_narrow_interval x
      (ov_range_int None (Some
        (Zarith_shim.z_fdiv c (Zarith_shim.z_2p Zarith_shim.z_one))))
      st
  | RGt ->
    oct_narrow_interval x
      (ov_range_int (Some
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_add c (Zarith_shim.z_2p Zarith_shim.z_one))
          (Zarith_shim.z_2p Zarith_shim.z_one)))
        None)
      st
  | RGe ->
    oct_narrow_interval x
      (ov_range_int (Some
        (Zarith_shim.z_fdiv (Zarith_shim.z_add c Zarith_shim.z_one)
          (Zarith_shim.z_2p Zarith_shim.z_one)))
        None)
      st
  | REq ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
         c
    then OBot
    else oct_narrow_interval x
           (ov_singleton_int
             (Zarith_shim.z_fdiv c (Zarith_shim.z_2p Zarith_shim.z_one)))
           st
  | RNe ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
         c
    then (match itv_find x st with
          | Some o ->
            (match o with
             | OVInt tx ->
               (match diff_if_one tx
                        (inject_singleton
                          (Zarith_shim.z_fdiv c (Zarith_shim.z_2p
                            Zarith_shim.z_one))) with
                | Bottom -> OBot
                | Value tx' -> OVal (oct_set_interval x (OVInt tx') st))
             | OVFloat _ -> OVal st)
          | None -> OVal st)
    else OVal st

(** val oct_assume_rel :
    bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
    oct_state -> oct_state oct_result **)

let oct_assume_rel saturate x y op_arith cmp c st =
  if Zarith_shim.z_eqb x y
  then (match op_arith with
        | OpAdd -> oct_assume_double x cmp c st
        | OpSub ->
          if eval_rel_op_Z_bool cmp Zarith_shim.z_zero c
          then OVal st
          else OBot)
  else (match cmp with
        | RNe ->
          let cur =
            match op_arith with
            | OpAdd -> oct_eval_add x y VKInt st
            | OpSub -> oct_eval_sub x y VKInt st
          in
          (match cur with
           | OVInt t ->
             (match diff_if_one t (inject_singleton c) with
              | Bottom -> OBot
              | Value t' -> oct_add saturate x y op_arith (OVInt t') st)
           | OVFloat _ -> OVal st)
        | _ ->
          oct_add saturate x y op_arith (OVInt (comparison_range cmp c)) st)

(** val oct_assume_cmp :
    bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state
    oct_result **)

let oct_assume_cmp saturate x y cmp st =
  oct_assume_rel saturate x y OpSub cmp Zarith_shim.z_zero st

(** val oct_reduce_from_intervals_aux :
    var_kind -> oct_val -> (var_id * diamond) list -> oct_state -> oct_state
    oct_result **)

let rec oct_reduce_from_intervals_aux k vx rels st =
  match rels with
  | [] -> OVal st
  | p :: rest ->
    let (y, d) = p in
    if var_kind_eqb (diamond_kind d) k
    then (match oct_narrow_interval y (ov_sub d.d_add vx) st with
          | OBot -> OBot
          | OVal st1 ->
            (match oct_narrow_interval y (ov_sub vx d.d_sub) st1 with
             | OBot -> OBot
             | OVal st2 -> oct_reduce_from_intervals_aux k vx rest st2))
    else oct_reduce_from_intervals_aux k vx rest st

(** val oct_reduce_from_intervals :
    var_id -> var_kind -> oct_state -> oct_state oct_result **)

let oct_reduce_from_intervals x k st =
  match itv_find x st with
  | Some vx ->
    if var_kind_eqb (ov_kind vx) k
    then oct_reduce_from_intervals_aux k vx (oct_related_diamonds x st) st
    else OVal st
  | None -> OVal st

(** val oct_assign_unknown : var_id -> oct_state -> oct_state **)

let oct_assign_unknown =
  oct_forget_var

(** val oct_assign_const : var_id -> oct_val -> oct_state -> oct_state **)

let oct_assign_const x c st =
  oct_set_interval x c (oct_forget_var x st)

(** val diamond_self_shift : bool -> bool -> oct_val -> diamond -> diamond **)

let diamond_self_shift is_fst neg_x delta d =
  if var_kind_eqb (diamond_kind d) (ov_kind delta)
  then if is_fst
       then if neg_x
            then { d_add = (ov_sub (ov_neg d.d_sub) delta); d_sub =
                   (ov_sub (ov_neg d.d_add) delta) }
            else { d_add = (ov_sub d.d_add delta); d_sub =
                   (ov_sub d.d_sub delta) }
       else if neg_x
            then { d_add = (ov_sub d.d_sub delta); d_sub =
                   (ov_add d.d_add delta) }
            else { d_add = (ov_sub d.d_add delta); d_sub =
                   (ov_add d.d_sub delta) }
  else diamond_top (diamond_kind d)

(** val oct_self_shift_entry :
    var_id -> bool -> oct_val -> oct_entry -> oct_entry **)

let oct_self_shift_entry x neg_x delta e =
  if Zarith_shim.z_eqb e.oe_pair.vp_fst x
  then { oe_pair = e.oe_pair; oe_diamond =
         (diamond_self_shift true neg_x delta e.oe_diamond) }
  else if Zarith_shim.z_eqb e.oe_pair.vp_snd x
       then { oe_pair = e.oe_pair; oe_diamond =
              (diamond_self_shift false neg_x delta e.oe_diamond) }
       else e

(** val oct_assign_self_shift :
    var_id -> bool -> oct_val -> oct_state -> oct_state **)

let oct_assign_self_shift x neg_x delta st =
  let octs' = map (oct_self_shift_entry x neg_x delta) st.os_octs in
  let st_octs = { os_octs = octs'; os_itvs = st.os_itvs; os_rels = st.os_rels;
    os_deps = st.os_deps }
  in
  (match itv_find x st with
   | Some vx ->
     if var_kind_eqb (ov_kind vx) (ov_kind delta)
     then let vx' =
            if neg_x then ov_sub (ov_neg vx) delta else ov_sub vx delta
          in
          oct_set_interval x vx' st_octs
     else { os_octs = octs'; os_itvs = (itv_remove x st.os_itvs); os_rels =
            st.os_rels; os_deps = st.os_deps }
   | None -> st_octs)

(** val oct_assign_copy_offset :
    bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
    oct_result **)

let oct_assign_copy_offset saturate x y neg_y c st =
  if Zarith_shim.z_eqb x y
  then OVal (oct_assign_self_shift x neg_y (ov_neg c) st)
  else let st1 = oct_forget_var x st in
       let st2 =
         match itv_find y st with
         | Some vy ->
           if var_kind_eqb (ov_kind vy) (ov_kind c)
           then let vx = if neg_y then ov_add (ov_neg vy) c else ov_add vy c
                in
                oct_set_interval x vx st1
           else st1
         | None -> st1
       in
       let rel_op = if neg_y then OpAdd else OpSub in
       oct_add saturate x y rel_op c st2

(** val int_min_bound : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_min_bound bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val int_max_bound : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_max_bound bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val itv_fits_bounds : Zarith_shim.z -> bool -> itv -> bool **)

let itv_fits_bounds bits signed t =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_one bits)
    (match t.min with
     | Some lo ->
       (match t.max with
        | Some hi ->
          (&&) (Zarith_shim.z_leb (int_min_bound bits signed) lo)
            (Zarith_shim.z_leb hi (int_max_bound bits signed))
        | None -> false)
     | None -> false)

(** val oct_assign_int_checked :
    bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
    -> oct_state -> oct_state oct_result **)

let oct_assign_int_checked saturate bits signed x y neg_y c st =
  let res_itv =
    match itv_find y st with
    | Some o ->
      (match o with
       | OVInt ty ->
         if neg_y
         then add_singleton_int c (neg ty)
         else add_singleton_int c ty
       | OVFloat _ -> top)
    | None -> top
  in
  if itv_fits_bounds bits signed res_itv
  then oct_assign_copy_offset saturate x y neg_y (ov_singleton_int c) st
  else let wrapped =
         if Zarith_shim.z_leb Zarith_shim.z_one bits
         then OVInt (cast bits signed res_itv)
         else ov_top VKInt
       in
       OVal (oct_assign_const x wrapped st)

(** val ov_scale_int : Zarith_shim.z -> oct_val -> oct_val **)

let ov_scale_int k = function
| OVInt t -> OVInt (scale k t)
| OVFloat _ -> ov_top VKFloat

type bit_ranges = (Zarith_shim.z * Zarith_shim.z) list option

type oct_mzone =
| OMZTop
| OMZMap of (zone_id * bit_ranges) list

(** val omz_bottom : oct_mzone **)

let omz_bottom =
  OMZMap []

(** val omz_top : oct_mzone **)

let omz_top =
  OMZTop

(** val bit_list_insert :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_insert lo hi rs =
  if Zarith_shim.z_ltb hi lo
  then rs
  else (match rs with
        | [] -> (lo, hi) :: []
        | p :: tl ->
          let (a, b) = p in
          if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
          then (lo, hi) :: ((a, b) :: tl)
          else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
               then (a, b) :: (bit_list_insert lo hi tl)
               else bit_list_insert (Zarith_shim.z_min lo a)
                      (Zarith_shim.z_max hi b) tl)

(** val bit_list_join :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_join rs1 rs2 =
  match rs1 with
  | [] -> rs2
  | p :: tl ->
    let (lo, hi) = p in bit_list_join tl (bit_list_insert lo hi rs2)

(** val bit_ranges_join : bit_ranges -> bit_ranges -> bit_ranges **)

let bit_ranges_join br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> Some (bit_list_join rs1 rs2)
     | None -> None)
  | None -> None

(** val bit_list_intersects_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec bit_list_intersects_one lo hi = function
| [] -> false
| p :: tl ->
  let (a, b) = p in
  if (&&) (Zarith_shim.z_leb lo b) (Zarith_shim.z_leb a hi)
  then true
  else bit_list_intersects_one lo hi tl

(** val bit_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec bit_list_intersects rs1 rs2 =
  match rs1 with
  | [] -> false
  | p :: tl ->
    let (lo, hi) = p in
    if bit_list_intersects_one lo hi rs2
    then true
    else bit_list_intersects tl rs2

(** val bit_ranges_is_empty : bit_ranges -> bool **)

let bit_ranges_is_empty = function
| Some l -> (match l with
             | [] -> true
             | _ :: _ -> false)
| None -> false

(** val bit_ranges_intersects : bit_ranges -> bit_ranges -> bool **)

let bit_ranges_intersects br1 br2 =
  if (||) (bit_ranges_is_empty br1) (bit_ranges_is_empty br2)
  then false
  else (match br1 with
        | Some rs1 ->
          (match br2 with
           | Some rs2 -> bit_list_intersects rs1 rs2
           | None -> true)
        | None -> true)

(** val bit_list_inter_one :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_inter_one lo hi = function
| [] -> []
| p :: tl ->
  let (a, b) = p in
  let x = Zarith_shim.z_max lo a in
  let y = Zarith_shim.z_min hi b in
  if Zarith_shim.z_leb x y
  then (x, y) :: (bit_list_inter_one lo hi tl)
  else bit_list_inter_one lo hi tl

(** val bit_list_inter :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec bit_list_inter rs1 rs2 =
  match rs1 with
  | [] -> []
  | p :: tl ->
    let (lo, hi) = p in
    bit_list_join (bit_list_inter_one lo hi rs2) (bit_list_inter tl rs2)

(** val bit_ranges_narrow : bit_ranges -> bit_ranges -> bit_ranges **)

let bit_ranges_narrow br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> Some (bit_list_inter rs1 rs2)
     | None -> br1)
  | None -> br2

(** val bit_range_covered :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let rec bit_range_covered lo hi = function
| [] -> false
| p :: tl ->
  let (a, b) = p in
  if (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b)
  then true
  else if (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb lo b)
       then bit_range_covered (Zarith_shim.z_add b Zarith_shim.z_one) hi tl
       else bit_range_covered lo hi tl

(** val bit_list_subset :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let rec bit_list_subset rs1 rs2 =
  match rs1 with
  | [] -> true
  | p :: tl ->
    let (lo, hi) = p in
    if Zarith_shim.z_ltb hi lo
    then bit_list_subset tl rs2
    else (&&) (bit_range_covered lo hi rs2) (bit_list_subset tl rs2)

(** val bit_ranges_subset : bit_ranges -> bit_ranges -> bool **)

let bit_ranges_subset br1 br2 =
  match br1 with
  | Some rs1 ->
    (match br2 with
     | Some rs2 -> bit_list_subset rs1 rs2
     | None -> true)
  | None -> (match br2 with
             | Some _ -> false
             | None -> true)

(** val omz_map_join :
    (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list ->
    (zone_id * bit_ranges) list **)

let rec omz_map_join = function
| [] -> (fun m2 -> m2)
| p :: t1 ->
  let (k1, br1) = p in
  let rec aux m2 = match m2 with
  | [] -> (k1, br1) :: t1
  | p0 :: t2 ->
    let (k2, br2) = p0 in
    if Zarith_shim.z_ltb k1 k2
    then (k1, br1) :: (omz_map_join t1 m2)
    else if Zarith_shim.z_ltb k2 k1
         then (k2, br2) :: (aux t2)
         else (k1, (bit_ranges_join br1 br2)) :: (omz_map_join t1 t2)
  in aux

(** val omz_join : oct_mzone -> oct_mzone -> oct_mzone **)

let omz_join z1 z2 =
  match z1 with
  | OMZTop -> OMZTop
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> OMZTop
     | OMZMap m2 -> OMZMap (omz_map_join m1 m2))

(** val omz_map_narrow :
    (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list ->
    (zone_id * bit_ranges) list **)

let rec omz_map_narrow = function
| [] -> (fun _ -> [])
| p :: t1 ->
  let (k1, br1) = p in
  let rec aux m2 = match m2 with
  | [] -> []
  | p0 :: t2 ->
    let (k2, br2) = p0 in
    if Zarith_shim.z_ltb k1 k2
    then omz_map_narrow t1 m2
    else if Zarith_shim.z_ltb k2 k1
         then aux t2
         else let br = bit_ranges_narrow br1 br2 in
              if bit_ranges_is_empty br
              then omz_map_narrow t1 t2
              else (k1, br) :: (omz_map_narrow t1 t2)
  in aux

(** val omz_narrow : oct_mzone -> oct_mzone -> oct_mzone **)

let omz_narrow z1 z2 =
  match z1 with
  | OMZTop -> z2
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> z1
     | OMZMap m2 -> OMZMap (omz_map_narrow m1 m2))

(** val omz_map_is_empty : (zone_id * bit_ranges) list -> bool **)

let rec omz_map_is_empty = function
| [] -> true
| p :: tl ->
  let (_, br) = p in (&&) (bit_ranges_is_empty br) (omz_map_is_empty tl)

(** val omz_map_intersects :
    (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list -> bool **)

let rec omz_map_intersects = function
| [] -> (fun _ -> false)
| p :: t1 ->
  let (k1, br1) = p in
  let rec aux m2 = match m2 with
  | [] -> false
  | p0 :: t2 ->
    let (k2, br2) = p0 in
    if Zarith_shim.z_ltb k1 k2
    then omz_map_intersects t1 m2
    else if Zarith_shim.z_ltb k2 k1
         then aux t2
         else (||) (bit_ranges_intersects br1 br2) (omz_map_intersects t1 t2)
  in aux

(** val omz_intersects : oct_mzone -> oct_mzone -> bool **)

let omz_intersects z1 z2 =
  match z1 with
  | OMZTop ->
    (match z2 with
     | OMZTop -> true
     | OMZMap m -> negb (omz_map_is_empty m))
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> negb (omz_map_is_empty m1)
     | OMZMap m2 -> omz_map_intersects m1 m2)

(** val omz_map_is_included :
    (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list -> bool **)

let rec omz_map_is_included = function
| [] -> (fun _ -> true)
| p :: t1 ->
  let (k1, br1) = p in
  let rec aux m2 = match m2 with
  | [] -> (&&) (bit_ranges_is_empty br1) (omz_map_is_included t1 [])
  | p0 :: t2 ->
    let (k2, br2) = p0 in
    if Zarith_shim.z_ltb k1 k2
    then (&&) (bit_ranges_is_empty br1) (omz_map_is_included t1 m2)
    else if Zarith_shim.z_ltb k2 k1
         then aux t2
         else (&&) (bit_ranges_subset br1 br2) (omz_map_is_included t1 t2)
  in aux

(** val omz_is_included : oct_mzone -> oct_mzone -> bool **)

let omz_is_included z1 z2 =
  match z1 with
  | OMZTop -> (match z2 with
               | OMZTop -> true
               | OMZMap _ -> false)
  | OMZMap m1 ->
    (match z2 with
     | OMZTop -> true
     | OMZMap m2 -> omz_map_is_included m1 m2)

(** val omz_bases : oct_mzone -> zone_id list **)

let omz_bases = function
| OMZTop -> []
| OMZMap m -> map fst m

type oct_vdep = { vd_var : var_id; vd_data : oct_mzone;
                  vd_indirect : oct_mzone }

(** val vdep_all_zone : oct_vdep -> oct_mzone **)

let vdep_all_zone d =
  omz_join d.vd_data d.vd_indirect

(** val vdep_intersects_mzone : oct_vdep -> oct_mzone -> bool **)

let vdep_intersects_mzone d z0 =
  (||) (omz_intersects d.vd_data z0) (omz_intersects d.vd_indirect z0)

(** val vdeps_find : var_id -> oct_vdep list -> oct_vdep option **)

let rec vdeps_find v = function
| [] -> None
| d :: tl ->
  if Zarith_shim.z_eqb v d.vd_var
  then Some d
  else if Zarith_shim.z_ltb v d.vd_var then None else vdeps_find v tl

(** val vdeps_add : oct_vdep -> oct_vdep list -> oct_vdep list **)

let rec vdeps_add d = function
| [] -> d :: []
| cur :: tl ->
  if Zarith_shim.z_ltb d.vd_var cur.vd_var
  then d :: (cur :: tl)
  else if Zarith_shim.z_eqb d.vd_var cur.vd_var
       then { vd_var = d.vd_var; vd_data = (omz_join cur.vd_data d.vd_data);
              vd_indirect = (omz_join cur.vd_indirect d.vd_indirect) } :: tl
       else cur :: (vdeps_add d tl)

(** val vdeps_remove : var_id -> oct_vdep list -> oct_vdep list **)

let rec vdeps_remove v = function
| [] -> []
| cur :: tl ->
  if Zarith_shim.z_ltb v cur.vd_var
  then cur :: tl
  else if Zarith_shim.z_eqb v cur.vd_var
       then tl
       else cur :: (vdeps_remove v tl)

(** val vdeps_union : oct_vdep list -> oct_vdep list -> oct_vdep list **)

let rec vdeps_union ds1 =
  let rec aux ds2 =
    match ds1 with
    | [] -> ds2
    | d1 :: t1 ->
      (match ds2 with
       | [] -> ds1
       | d2 :: t2 ->
         if Zarith_shim.z_ltb d1.vd_var d2.vd_var
         then d1 :: (vdeps_union t1 ds2)
         else if Zarith_shim.z_ltb d2.vd_var d1.vd_var
              then d2 :: (aux t2)
              else { vd_var = d1.vd_var; vd_data =
                     (omz_join d1.vd_data d2.vd_data); vd_indirect =
                     (omz_join d1.vd_indirect d2.vd_indirect) } :: (vdeps_union
                                                                    t1 t2))
  in aux

(** val zlist_merge : var_id list -> var_id list -> var_id list **)

let rec zlist_merge l1 =
  let rec aux l2 =
    match l1 with
    | [] -> l2
    | x :: t1 ->
      (match l2 with
       | [] -> l1
       | y :: t2 ->
         if Zarith_shim.z_ltb x y
         then x :: (zlist_merge t1 l2)
         else if Zarith_shim.z_ltb y x
              then y :: (aux t2)
              else x :: (zlist_merge t1 t2))
  in aux

(** val active_vars_in_core : oct_state -> var_id list **)

let active_vars_in_core st =
  zlist_merge (map (fun i -> i.ie_var) st.os_itvs)
    (map (fun r -> r.re_var) st.os_rels)

(** val vdeps_restrict : var_id list -> oct_vdep list -> oct_vdep list **)

let rec vdeps_restrict = function
| [] -> (fun _ -> [])
| k :: kt ->
  let rec aux ds = match ds with
  | [] -> []
  | d :: dt ->
    if Zarith_shim.z_ltb k d.vd_var
    then vdeps_restrict kt ds
    else if Zarith_shim.z_ltb d.vd_var k
         then aux dt
         else d :: (vdeps_restrict kt dt)
  in aux

(** val vdeps_is_included : oct_vdep list -> oct_vdep list -> bool **)

let rec vdeps_is_included ds1 ds2 =
  match ds1 with
  | [] -> (match ds2 with
           | [] -> true
           | _ :: _ -> false)
  | d1 :: t1 ->
    (match ds2 with
     | [] -> true
     | d2 :: t2 ->
       if Zarith_shim.z_ltb d1.vd_var d2.vd_var
       then vdeps_is_included t1 ds2
       else if Zarith_shim.z_ltb d2.vd_var d1.vd_var
            then false
            else (&&)
                   ((&&) (omz_is_included d1.vd_data d2.vd_data)
                     (omz_is_included d1.vd_indirect d2.vd_indirect))
                   (vdeps_is_included t1 t2))

type oct_ext_state = { oes_core : oct_state; oes_modified : oct_mzone;
                       oes_vdeps : oct_vdep list }

(** val oct_ext_top : oct_ext_state **)

let oct_ext_top =
  { oes_core = oct_top; oes_modified = omz_top; oes_vdeps = [] }

(** val oct_ext_empty : oct_ext_state **)

let oct_ext_empty =
  { oes_core = oct_top; oes_modified = omz_bottom; oes_vdeps = [] }

(** val oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool **)

let oct_ext_is_included s1 s2 =
  (&&)
    ((&&) (oct_is_included s1.oes_core s2.oes_core)
      (omz_is_included s1.oes_modified s2.oes_modified))
    (vdeps_is_included s1.oes_vdeps s2.oes_vdeps)

(** val oct_ext_join :
    bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let oct_ext_join infer_itvs s1 s2 =
  let core = oct_join infer_itvs s1.oes_core s2.oes_core in
  let modified = omz_join s1.oes_modified s2.oes_modified in
  let vdeps =
    vdeps_restrict (active_vars_in_core core)
      (vdeps_union s1.oes_vdeps s2.oes_vdeps)
  in
  { oes_core = core; oes_modified = modified; oes_vdeps = vdeps }

(** val oct_ext_widen :
    bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let oct_ext_widen infer_itvs hints s1 s2 =
  let core = oct_widen infer_itvs hints s1.oes_core s2.oes_core in
  let modified = omz_join s1.oes_modified s2.oes_modified in
  let vdeps =
    vdeps_restrict (active_vars_in_core core)
      (vdeps_union s1.oes_vdeps s2.oes_vdeps)
  in
  { oes_core = core; oes_modified = modified; oes_vdeps = vdeps }

(** val oct_ext_narrow :
    oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let oct_ext_narrow s1 s2 =
  match oct_narrow s1.oes_core s2.oes_core with
  | OBot -> OBot
  | OVal core ->
    let modified = omz_narrow s1.oes_modified s2.oes_modified in
    let vdeps =
      vdeps_restrict (active_vars_in_core core)
        (vdeps_union s1.oes_vdeps s2.oes_vdeps)
    in
    OVal { oes_core = core; oes_modified = modified; oes_vdeps = vdeps }

(** val oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state **)

let oct_ext_remove_var v s =
  { oes_core = (oct_forget_var v s.oes_core); oes_modified = s.oes_modified;
    oes_vdeps = (vdeps_remove v s.oes_vdeps) }

(** val oct_ext_register_var : oct_vdep -> oct_ext_state -> oct_ext_state **)

let oct_ext_register_var d s =
  let zids = omz_bases (vdep_all_zone d) in
  { oes_core = (oct_set_deps d.vd_var zids s.oes_core); oes_modified =
  s.oes_modified; oes_vdeps = (vdeps_add d s.oes_vdeps) }

(** val oct_ext_set_interval :
    bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state **)

let oct_ext_set_interval infer_itvs d ov s =
  if (||) (negb infer_itvs) (ov_is_top ov)
  then s
  else let s1 = oct_ext_register_var d s in
       { oes_core = (oct_set_interval d.vd_var ov s1.oes_core); oes_modified =
       s1.oes_modified; oes_vdeps = s1.oes_vdeps }

(** val oct_is_redundant :
    bool -> oct_state -> var_id -> var_id -> operation -> oct_val -> bool **)

let oct_is_redundant infer_itvs st x y op v =
  if negb infer_itvs
  then false
  else (match itv_find x st with
        | Some ix ->
          (match itv_find y st with
           | Some iy -> ov_is_included (ov_apply op ix iy) v
           | None -> false)
        | None -> false)

(** val oct_ext_add_rel :
    bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
    operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result **)

let oct_ext_add_rel saturate infer_itvs dx dy x y op v s =
  if (||) (Zarith_shim.z_eqb x y)
       ((||) (ov_is_top v) (oct_is_redundant infer_itvs s.oes_core x y op v))
  then OVal s
  else let s1 = match dx with
                | Some d -> oct_ext_register_var d s
                | None -> s
       in
       let s2 = match dy with
                | Some d -> oct_ext_register_var d s1
                | None -> s1
       in
       (match oct_add saturate x y op v s2.oes_core with
        | OBot -> OBot
        | OVal core ->
          OVal { oes_core = core; oes_modified = s2.oes_modified; oes_vdeps =
            s2.oes_vdeps })

(** val oct_ext_kill_mzone : oct_mzone -> oct_ext_state -> oct_ext_state **)

let oct_ext_kill_mzone z0 s =
  match z0 with
  | OMZTop -> oct_ext_top
  | OMZMap _ ->
    let modified = omz_join s.oes_modified z0 in
    let to_rem = filter (fun d -> vdep_intersects_mzone d z0) s.oes_vdeps in
    let s1 = fold_left (fun acc d -> oct_ext_remove_var d.vd_var acc) to_rem s
    in
    { oes_core = s1.oes_core; oes_modified = modified; oes_vdeps =
    s1.oes_vdeps }

(** val oct_ext_kill_varinfos :
    zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let oct_ext_kill_varinfos base_ids z0 s =
  match base_ids with
  | [] -> s
  | _ :: _ ->
    let core = oct_kill_zones base_ids s.oes_core in
    let to_rem = filter (fun d -> vdep_intersects_mzone d z0) s.oes_vdeps in
    let s1 = { oes_core = core; oes_modified = s.oes_modified; oes_vdeps =
      s.oes_vdeps }
    in
    fold_left (fun acc d -> oct_ext_remove_var d.vd_var acc) to_rem s1

type oct_ctyp =
| OTInt of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTPtr of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTFloat
| OTOther

(** val oct_ctyp_is_int : oct_ctyp -> bool **)

let oct_ctyp_is_int = function
| OTInt (_, _, _, _) -> true
| _ -> false

(** val oct_ctyp_is_ptr : oct_ctyp -> bool **)

let oct_ctyp_is_ptr = function
| OTPtr (_, _, _, _) -> true
| _ -> false

(** val oct_ctyp_is_int_or_ptr : oct_ctyp -> bool **)

let oct_ctyp_is_int_or_ptr t =
  (||) (oct_ctyp_is_int t) (oct_ctyp_is_ptr t)

(** val oct_ctyp_kind : oct_ctyp -> var_kind **)

let oct_ctyp_kind = function
| OTFloat -> VKFloat
| _ -> VKInt

(** val oct_may_overflow : bool -> oct_ctyp -> oct_val -> bool **)

let oct_may_overflow is_cast ty ov =
  match ty with
  | OTInt (lo, hi, ovf, dc) ->
    let alarm = if is_cast then dc else ovf in
    negb ((||) alarm (ov_is_included ov (ov_range_int (Some lo) (Some hi))))
  | OTPtr (lo, hi, ovf, dc) ->
    let alarm = if is_cast then dc else ovf in
    negb ((||) alarm (ov_is_included ov (ov_range_int (Some lo) (Some hi))))
  | OTFloat -> false
  | OTOther -> true

type oct_unop =
| OUNeg

type oct_binop =
| OBPlusA
| OBMinusA
| OBPlusPI of Zarith_shim.z option
| OBMinusPI of Zarith_shim.z option
| OBMinusPP of Zarith_shim.z option
| OBCmp of oct_rel_op

type oct_cexp =
| OConst of oct_val option * oct_ctyp
| OLval of var_id * oct_val * oct_val option * oct_ctyp
| OUnop of oct_unop * oct_cexp * oct_val option * oct_ctyp
| OBinop of oct_binop * oct_cexp * oct_cexp * oct_val option * oct_ctyp
| OCast of oct_ctyp * oct_cexp * oct_val option

(** val oct_cexp_val : oct_cexp -> oct_val option **)

let oct_cexp_val = function
| OConst (v, _) -> v
| OLval (_, _, v, _) -> v
| OUnop (_, _, v, _) -> v
| OBinop (_, _, _, v, _) -> v
| OCast (_, _, v) -> v

(** val oct_cexp_typ : oct_cexp -> oct_ctyp **)

let oct_cexp_typ = function
| OConst (_, ty) -> ty
| OLval (_, _, _, ty) -> ty
| OUnop (_, _, _, ty) -> ty
| OBinop (_, _, _, _, ty) -> ty
| OCast (ty, _, _) -> ty

type oct_lin = { ol_var : var_id; ol_sign : bool; ol_coeff : oct_val }

(** val neg_lin : oct_lin -> oct_lin **)

let neg_lin l =
  { ol_var = l.ol_var; ol_sign = (negb l.ol_sign); ol_coeff =
    (ov_neg l.ol_coeff) }

type oct_rewritten = { ro_sign : bool; ro_x : var_id; ro_y : var_id;
                       ro_op : operation; ro_val : oct_val }

type oct_constraint = { oc_x : var_id; oc_y : var_id; oc_op : operation;
                        oc_val : oct_val }

(** val oct_binop_arith_op :
    oct_binop -> (operation * Zarith_shim.z option option) option **)

let oct_binop_arith_op = function
| OBPlusA -> Some (OpAdd, None)
| OBMinusA -> Some (OpSub, None)
| OBPlusPI sz -> Some (OpAdd, (Some sz))
| OBMinusPI sz -> Some (OpSub, (Some sz))
| _ -> None

(** val oct_binop_guard :
    oct_ctyp -> operation -> oct_cexp -> oct_cexp -> bool **)

let oct_binop_guard ty op e1 e2 =
  if oct_ctyp_is_ptr ty
  then true
  else (match oct_cexp_val e1 with
        | Some ov1 ->
          (match oct_cexp_val e2 with
           | Some ov2 ->
             negb (oct_may_overflow false ty (ov_apply op ov1 ov2))
           | None -> false)
        | None -> false)

(** val oct_rewrite_exp : oct_cexp -> oct_lin list **)

let rec oct_rewrite_exp = function
| OConst (_, _) -> []
| OLval (v, off, _, _) ->
  { ol_var = v; ol_sign = true; ol_coeff = (ov_neg off) } :: []
| OUnop (_, e1, _, ty) ->
  (match oct_cexp_val e1 with
   | Some ov ->
     if oct_may_overflow false ty (ov_neg ov)
     then []
     else map neg_lin (oct_rewrite_exp e1)
   | None -> [])
| OBinop (bop, e1, e2, _, ty) ->
  (match oct_binop_arith_op bop with
   | Some p ->
     let (op, ptr_sz) = p in
     if negb (oct_binop_guard ty op e1 e2)
     then []
     else let is_ptr =
            (||) (oct_ctyp_is_ptr ty)
              (match ptr_sz with
               | Some _ -> true
               | None -> false)
          in
          let left_lin =
            match oct_cexp_val e2 with
            | Some ov2 ->
              let ov2_opt =
                if is_ptr
                then (match ptr_sz with
                      | Some o ->
                        (match o with
                         | Some sz ->
                           if Zarith_shim.z_ltb Zarith_shim.z_zero sz
                           then Some (ov_scale_int sz ov2)
                           else None
                         | None -> None)
                      | None -> None)
                else Some ov2
              in
              (match ov2_opt with
               | Some ov2' ->
                 let inv = match op with
                           | OpAdd -> ov_sub
                           | OpSub -> ov_add in
                 map (fun l -> { ol_var = l.ol_var; ol_sign = l.ol_sign;
                   ol_coeff = (inv l.ol_coeff ov2') }) (oct_rewrite_exp e1)
               | None -> [])
            | None -> []
          in
          let right_lin =
            if is_ptr
            then []
            else (match oct_cexp_val e1 with
                  | Some ov1 ->
                    map (fun l ->
                      let l' = match op with
                               | OpAdd -> l
                               | OpSub -> neg_lin l
                      in
                      { ol_var = l'.ol_var; ol_sign = l'.ol_sign; ol_coeff =
                      (ov_sub l'.ol_coeff ov1) }) (oct_rewrite_exp e2)
                  | None -> [])
          in
          app left_lin right_lin
   | None -> [])
| OCast (dst_ty, e1, _) ->
  let src_ty = oct_cexp_typ e1 in
  if (&&) (oct_ctyp_is_int dst_ty) (oct_ctyp_is_int src_ty)
  then (match oct_cexp_val e1 with
        | Some ov ->
          if oct_may_overflow true dst_ty ov then [] else oct_rewrite_exp e1
        | None -> [])
  else if (&&) (oct_ctyp_is_ptr dst_ty) (oct_ctyp_is_ptr src_ty)
       then oct_rewrite_exp e1
       else []

(** val oct_rewrite_binop :
    operation -> oct_cexp -> oct_cexp -> oct_rewritten list **)

let oct_rewrite_binop op e1 e2 =
  let vars1 = oct_rewrite_exp e1 in
  let vars2 =
    match op with
    | OpAdd -> oct_rewrite_exp e2
    | OpSub -> map neg_lin (oct_rewrite_exp e2)
  in
  fold_left (fun acc v1 ->
    fold_left (fun acc2 v2 ->
      match make_pair v1.ol_var v2.ol_var with
      | Some p0 ->
        let (p, sw) = p0 in
        let ro_op0 = if eqb v1.ol_sign v2.ol_sign then OpAdd else OpSub in
        let ro_sign0 =
          match ro_op0 with
          | OpAdd -> v1.ol_sign
          | OpSub -> if sw then v2.ol_sign else v1.ol_sign
        in
        let sum = ov_add v1.ol_coeff v2.ol_coeff in
        let ro_val0 = if ro_sign0 then sum else ov_neg sum in
        { ro_sign = ro_sign0; ro_x = p.vp_fst; ro_y = p.vp_snd; ro_op =
        ro_op0; ro_val = ro_val0 } :: acc2
      | None -> acc2) vars2 acc)
    vars1 []

(** val oct_comparison_range : oct_rel_op -> oct_val **)

let oct_comparison_range = function
| RLt -> ov_range_int None (Some (Zarith_shim.z_opp Zarith_shim.z_one))
| RLe -> ov_range_int None (Some Zarith_shim.z_zero)
| RGt -> ov_range_int (Some Zarith_shim.z_one) None
| RGe -> ov_range_int (Some Zarith_shim.z_zero) None
| REq -> ov_singleton_int Zarith_shim.z_zero
| RNe -> ov_top VKInt

(** val oct_constraints_from_binop :
    oct_cexp -> operation -> oct_cexp -> oct_val -> oct_constraint list **)

let oct_constraints_from_binop e1 op e2 ov =
  map (fun r ->
    let ov' = if r.ro_sign then ov else ov_neg ov in
    { oc_x = r.ro_x; oc_y = r.ro_y; oc_op = r.ro_op; oc_val =
    (ov_add ov' r.ro_val) }) (oct_rewrite_binop op e1 e2)

(** val ov_contains_zero_int : oct_val -> bool **)

let ov_contains_zero_int = function
| OVInt t ->
  let lo_ok =
    match t.min with
    | Some mn -> Zarith_shim.z_leb mn Zarith_shim.z_zero
    | None -> true
  in
  let hi_ok =
    match t.max with
    | Some mx -> Zarith_shim.z_leb Zarith_shim.z_zero mx
    | None -> true
  in
  (&&) ((&&) lo_ok hi_ok) (Zarith_shim.z_eqb t.rem Zarith_shim.z_zero)
| OVFloat _ -> true

(** val oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list **)

let oct_make_octagons ce ov =
  match ce with
  | OBinop (bop, e1, e2, _, ty) ->
    (match bop with
     | OBPlusPI sz_opt ->
       (match sz_opt with
        | Some sz ->
          (match oct_binop_arith_op bop with
           | Some p ->
             let (op, _) = p in
             if (&&) (Zarith_shim.z_eqb sz Zarith_shim.z_one)
                  (oct_binop_guard ty op e1 e2)
             then oct_constraints_from_binop e1 op e2 ov
             else []
           | None -> [])
        | None -> [])
     | OBMinusPI sz_opt ->
       (match sz_opt with
        | Some sz ->
          (match oct_binop_arith_op bop with
           | Some p ->
             let (op, _) = p in
             if (&&) (Zarith_shim.z_eqb sz Zarith_shim.z_one)
                  (oct_binop_guard ty op e1 e2)
             then oct_constraints_from_binop e1 op e2 ov
             else []
           | None -> [])
        | None -> [])
     | OBMinusPP sz_opt ->
       (match sz_opt with
        | Some sz ->
          if Zarith_shim.z_ltb Zarith_shim.z_zero sz
          then oct_constraints_from_binop e1 OpSub e2 (ov_scale_int sz ov)
          else []
        | None -> [])
     | OBCmp rop ->
       if negb (oct_ctyp_is_int_or_ptr (oct_cexp_typ e1))
       then []
       else let z0 = ov_singleton_int Zarith_shim.z_zero in
            let is_z = ov_is_included ov z0 in
            let has_z = ov_contains_zero_int ov in
            if (&&) has_z (negb is_z)
            then []
            else let rop' = if is_z then invert_rel_op rop else rop in
                 (match rop' with
                  | RNe -> []
                  | _ ->
                    oct_constraints_from_binop e1 OpSub e2
                      (oct_comparison_range rop'))
     | _ ->
       (match oct_binop_arith_op bop with
        | Some p ->
          let (op, _) = p in
          if oct_binop_guard ty op e1 e2
          then oct_constraints_from_binop e1 op e2 ov
          else []
        | None -> []))
  | _ -> []

(** val oct_eval_rewritten : oct_state -> oct_rewritten -> oct_val option **)

let oct_eval_rewritten st r =
  match make_pair r.ro_x r.ro_y with
  | Some p0 ->
    let (p, sw) = p0 in
    (match oct_find p st with
     | Some d ->
       let d' = diamond_swap sw d in
       let dv = match r.ro_op with
                | OpAdd -> d'.d_add
                | OpSub -> d'.d_sub in
       if ov_is_top dv then None else Some (ov_sub dv r.ro_val)
     | None -> None)
  | None -> None

(** val oct_eval_rewritten_list :
    oct_state -> var_kind -> oct_rewritten list -> oct_val oct_result **)

let oct_eval_rewritten_list st k rs =
  fold_left (fun acc r ->
    match acc with
    | OBot -> OBot
    | OVal cur ->
      (match oct_eval_rewritten st r with
       | Some ov ->
         let ov' = if r.ro_sign then ov else ov_neg ov in ov_narrow cur ov'
       | None -> OVal cur))
    rs (OVal (ov_top k))

(** val ov_is_zero_int : oct_val -> bool **)

let ov_is_zero_int v =
  let z0 = ov_singleton_int Zarith_shim.z_zero in
  (&&) (ov_is_included v z0) (ov_is_included z0 v)

(** val oct_eval_cexp : oct_state -> oct_cexp -> oct_val oct_result option **)

let oct_eval_cexp st = function
| OBinop (bop, e1, e2, _, ty) ->
  (match bop with
   | OBPlusA ->
     let op = match bop with
              | OBPlusA -> OpAdd
              | _ -> OpSub in
     let k = oct_ctyp_kind (oct_cexp_typ e1) in
     let rs = oct_rewrite_binop op e1 e2 in
     (match oct_eval_rewritten_list st k rs with
      | OBot -> Some OBot
      | OVal ov ->
        if ov_is_top ov
        then None
        else let ov2 =
               match oct_cexp_val e1 with
               | Some v1 ->
                 (match oct_cexp_val e2 with
                  | Some v2 -> ov_apply op v1 v2
                  | None -> ov_top k)
               | None -> ov_top k
             in
             (match ov_narrow ov ov2 with
              | OBot -> Some OBot
              | OVal narrowed ->
                if oct_may_overflow false ty narrowed
                then None
                else Some (OVal narrowed)))
   | OBMinusA ->
     let op = match bop with
              | OBPlusA -> OpAdd
              | _ -> OpSub in
     let k = oct_ctyp_kind (oct_cexp_typ e1) in
     let rs = oct_rewrite_binop op e1 e2 in
     (match oct_eval_rewritten_list st k rs with
      | OBot -> Some OBot
      | OVal ov ->
        if ov_is_top ov
        then None
        else let ov2 =
               match oct_cexp_val e1 with
               | Some v1 ->
                 (match oct_cexp_val e2 with
                  | Some v2 -> ov_apply op v1 v2
                  | None -> ov_top k)
               | None -> ov_top k
             in
             (match ov_narrow ov ov2 with
              | OBot -> Some OBot
              | OVal narrowed ->
                if oct_may_overflow false ty narrowed
                then None
                else Some (OVal narrowed)))
   | OBCmp rop ->
     if negb (oct_ctyp_is_int_or_ptr (oct_cexp_typ e1))
     then None
     else let k = oct_ctyp_kind (oct_cexp_typ e1) in
          let direct =
            match e1 with
            | OConst (_, _) -> None
            | OLval (v1, off1, _, _) ->
              (match e2 with
               | OConst (_, _) -> None
               | OLval (v2, off2, _, _) ->
                 if (&&) (ov_is_zero_int off1) (ov_is_zero_int off2)
                 then (match oct_eval_cmp rop v1 v2 k st with
                       | OTrue ->
                         Some (OVal (ov_singleton_int Zarith_shim.z_one))
                       | OFalse ->
                         Some (OVal (ov_singleton_int Zarith_shim.z_zero))
                       | OUnknown -> None)
                 else None
               | _ -> None)
            | _ -> None
          in
          (match direct with
           | Some res -> Some res
           | None ->
             let rs = oct_rewrite_binop OpSub e1 e2 in
             (match oct_eval_rewritten_list st k rs with
              | OBot -> Some OBot
              | OVal diff ->
                if ov_is_top diff
                then None
                else (match rop with
                      | RNe ->
                        let z0 = ov_singleton_int Zarith_shim.z_zero in
                        if ov_is_included diff z0
                        then Some (OVal (ov_singleton_int Zarith_shim.z_zero))
                        else (match ov_narrow diff z0 with
                              | OBot ->
                                Some (OVal
                                  (ov_singleton_int Zarith_shim.z_one))
                              | OVal _ -> None)
                      | _ ->
                        let rng = oct_comparison_range rop in
                        if ov_is_included diff rng
                        then Some (OVal (ov_singleton_int Zarith_shim.z_one))
                        else (match ov_narrow diff rng with
                              | OBot ->
                                Some (OVal
                                  (ov_singleton_int Zarith_shim.z_zero))
                              | OVal _ -> None))))
   | _ -> None)
| _ -> None

(** val oct_assign_cexp :
    bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
    oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
    oct_result **)

let oct_assign_cexp saturate infer_itvs lhs_var lhs_data lhs_indirect lhs_val lhs_cexp rhs_cexp rhs_var_deps s =
  let modified = omz_join s.oes_modified lhs_data in
  let s0 = { oes_core = s.oes_core; oes_modified = modified; oes_vdeps =
    s.oes_vdeps }
  in
  let other_vars =
    filter (fun d ->
      (&&) (negb (Zarith_shim.z_eqb d.vd_var lhs_var))
        (vdep_intersects_mzone d lhs_data))
      s0.oes_vdeps
  in
  let s1 =
    fold_left (fun acc d -> oct_ext_remove_var d.vd_var acc) other_vars s0
  in
  if omz_intersects lhs_data lhs_indirect
  then let core = oct_assign_unknown lhs_var s1.oes_core in
       let vdeps = vdeps_remove lhs_var s1.oes_vdeps in
       OVal { oes_core = core; oes_modified = s1.oes_modified; oes_vdeps =
       vdeps }
  else let vars = oct_rewrite_exp rhs_cexp in
       let self_opt = find (fun l -> Zarith_shim.z_eqb l.ol_var lhs_var) vars
       in
       let lhs_dep = { vd_var = lhs_var; vd_data = lhs_data; vd_indirect =
         lhs_indirect }
       in
       let s2 =
         match self_opt with
         | Some l ->
           if negb (ov_is_top l.ol_coeff)
           then let core =
                  oct_assign_self_shift lhs_var (negb l.ol_sign) l.ol_coeff
                    s1.oes_core
                in
                { oes_core = core; oes_modified = s1.oes_modified; oes_vdeps =
                s1.oes_vdeps }
           else let core = oct_assign_unknown lhs_var s1.oes_core in
                { oes_core = core; oes_modified = s1.oes_modified; oes_vdeps =
                (vdeps_remove lhs_var s1.oes_vdeps) }
         | None ->
           let core = oct_assign_unknown lhs_var s1.oes_core in
           { oes_core = core; oes_modified = s1.oes_modified; oes_vdeps =
           (vdeps_remove lhs_var s1.oes_vdeps) }
       in
       let s3 =
         match lhs_val with
         | Some ov -> oct_ext_set_interval infer_itvs lhs_dep ov s2
         | None -> s2
       in
       let octs = oct_rewrite_binop OpSub lhs_cexp rhs_cexp in
       let lookup_dep = fun v ->
         if Zarith_shim.z_eqb v lhs_var
         then Some lhs_dep
         else vdeps_find v rhs_var_deps
       in
       let is_other_safe = fun v ->
         match lookup_dep v with
         | Some d -> negb (vdep_intersects_mzone d lhs_data)
         | None -> false
       in
       let is_safe = fun r ->
         (||) ((&&) (Zarith_shim.z_eqb r.ro_x lhs_var) (is_other_safe r.ro_y))
           ((&&) (Zarith_shim.z_eqb r.ro_y lhs_var) (is_other_safe r.ro_x))
       in
       fold_left (fun acc r ->
         match acc with
         | OBot -> OBot
         | OVal st ->
           if is_safe r
           then oct_ext_add_rel saturate infer_itvs (lookup_dep r.ro_x)
                  (lookup_dep r.ro_y) r.ro_x r.ro_y r.ro_op r.ro_val st
           else OVal st)
         octs (OVal s3)

(** val oct_revert_recursion_mzone :
    (oct_mzone * oct_mzone) list -> oct_mzone -> oct_mzone **)

let oct_revert_recursion_mzone subst z0 = match z0 with
| OMZTop -> OMZTop
| OMZMap _ ->
  fold_left (fun acc p ->
    if omz_intersects z0 (fst p) then omz_join acc (snd p) else acc) subst z0

(** val oct_finalize_recursive :
    bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let oct_finalize_recursive intraprocedural subst pre post =
  let post_mod = oct_revert_recursion_mzone subst post.oes_modified in
  if intraprocedural
  then oct_ext_kill_mzone post_mod pre
  else { oes_core = post.oes_core; oes_modified =
         (omz_join post_mod pre.oes_modified); oes_vdeps = post.oes_vdeps }

(** val api_make_pair : var_id -> var_id -> (var_pair * bool) option **)

let api_make_pair =
  make_pair

(** val api_ov_top : var_kind -> oct_val **)

let api_ov_top =
  ov_top

(** val api_ov_is_top : oct_val -> bool **)

let api_ov_is_top =
  ov_is_top

(** val api_ov_kind : oct_val -> var_kind **)

let api_ov_kind =
  ov_kind

(** val api_ov_singleton_int : Zarith_shim.z -> oct_val **)

let api_ov_singleton_int =
  ov_singleton_int

(** val api_ov_range_int :
    Zarith_shim.z option -> Zarith_shim.z option -> oct_val **)

let api_ov_range_int =
  ov_range_int

(** val api_ov_singleton_float : flt64 -> oct_val **)

let api_ov_singleton_float =
  ov_singleton_float

(** val api_ov_is_included : oct_val -> oct_val -> bool **)

let api_ov_is_included =
  ov_is_included

(** val api_ov_join : oct_val -> oct_val -> oct_val **)

let api_ov_join =
  ov_join

(** val api_ov_narrow : oct_val -> oct_val -> oct_val oct_result **)

let api_ov_narrow =
  ov_narrow

(** val api_ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val **)

let api_ov_widen =
  ov_widen

(** val api_ov_neg : oct_val -> oct_val **)

let api_ov_neg =
  ov_neg

(** val api_ov_add : oct_val -> oct_val -> oct_val **)

let api_ov_add =
  ov_add

(** val api_ov_sub : oct_val -> oct_val -> oct_val **)

let api_ov_sub =
  ov_sub

(** val api_ov_apply : operation -> oct_val -> oct_val -> oct_val **)

let api_ov_apply =
  ov_apply

(** val api_diamond_top : var_kind -> diamond **)

let api_diamond_top =
  diamond_top

(** val api_diamond_is_top : diamond -> bool **)

let api_diamond_is_top =
  diamond_is_top

(** val api_diamond_make : operation -> oct_val -> diamond **)

let api_diamond_make =
  diamond_make

(** val api_diamond_swap : bool -> diamond -> diamond **)

let api_diamond_swap =
  diamond_swap

(** val api_diamond_neg : diamond -> diamond **)

let api_diamond_neg =
  diamond_neg

(** val api_diamond_is_included : diamond -> diamond -> bool **)

let api_diamond_is_included =
  diamond_is_included

(** val api_diamond_join : diamond -> diamond -> diamond **)

let api_diamond_join =
  diamond_join

(** val api_diamond_narrow : diamond -> diamond -> diamond oct_result **)

let api_diamond_narrow =
  diamond_narrow

(** val api_diamond_widen :
    Zarith_shim.z list -> diamond -> diamond -> diamond **)

let api_diamond_widen =
  diamond_widen

(** val api_diamond_from_intervals : oct_val -> oct_val -> diamond **)

let api_diamond_from_intervals =
  diamond_from_intervals

(** val api_diamond_transitive : diamond -> diamond -> diamond oct_result **)

let api_diamond_transitive =
  diamond_transitive

(** val api_oct_top : oct_state **)

let api_oct_top =
  oct_top

(** val api_oct_is_top : oct_state -> bool **)

let api_oct_is_top =
  oct_is_top

(** val api_oct_find : var_pair -> oct_state -> diamond option **)

let api_oct_find =
  oct_find

(** val api_itv_find : var_id -> oct_state -> oct_val option **)

let api_itv_find =
  itv_find

(** val api_rel_find : var_id -> oct_state -> var_id list **)

let api_rel_find =
  rel_find

(** val api_dep_find : var_id -> oct_state -> zone_id list **)

let api_dep_find =
  dep_find

(** val api_oct_related_diamonds :
    var_id -> oct_state -> (var_id * diamond) list **)

let api_oct_related_diamonds =
  oct_related_diamonds

(** val api_oct_set_interval : var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_set_interval =
  oct_set_interval

(** val api_oct_narrow_interval :
    var_id -> oct_val -> oct_state -> oct_state oct_result **)

let api_oct_narrow_interval =
  oct_narrow_interval

(** val api_oct_set_deps :
    var_id -> zone_id list -> oct_state -> oct_state **)

let api_oct_set_deps =
  oct_set_deps

(** val api_oct_add_diamond :
    bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result **)

let api_oct_add_diamond =
  oct_add_diamond

(** val api_oct_add :
    bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
    oct_result **)

let api_oct_add =
  oct_add

(** val api_oct_is_included : oct_state -> oct_state -> bool **)

let api_oct_is_included =
  oct_is_included

(** val api_oct_join : bool -> oct_state -> oct_state -> oct_state **)

let api_oct_join =
  oct_join

(** val api_oct_narrow : oct_state -> oct_state -> oct_state oct_result **)

let api_oct_narrow =
  oct_narrow

(** val api_oct_widen :
    bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state **)

let api_oct_widen =
  oct_widen

(** val api_oct_forget_var : var_id -> oct_state -> oct_state **)

let api_oct_forget_var =
  oct_forget_var

(** val api_oct_kill_zone : zone_id -> oct_state -> oct_state **)

let api_oct_kill_zone =
  oct_kill_zone

(** val api_oct_kill_zones : zone_id list -> oct_state -> oct_state **)

let api_oct_kill_zones =
  oct_kill_zones

(** val api_oct_eval_add :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_eval_add =
  oct_eval_add

(** val api_oct_eval_sub :
    var_id -> var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_eval_sub =
  oct_eval_sub

(** val api_oct_eval_cmp :
    oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth **)

let api_oct_eval_cmp =
  oct_eval_cmp

(** val api_oct_infer_var_interval :
    var_id -> var_kind -> oct_state -> oct_val **)

let api_oct_infer_var_interval =
  oct_infer_var_interval

(** val api_oct_assume_rel :
    bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
    oct_state -> oct_state oct_result **)

let api_oct_assume_rel =
  oct_assume_rel

(** val api_oct_assume_cmp :
    bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state
    oct_result **)

let api_oct_assume_cmp =
  oct_assume_cmp

(** val api_oct_reduce_from_intervals :
    var_id -> var_kind -> oct_state -> oct_state oct_result **)

let api_oct_reduce_from_intervals =
  oct_reduce_from_intervals

(** val api_oct_assign_const : var_id -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_const =
  oct_assign_const

(** val api_oct_assign_copy_offset :
    bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
    oct_result **)

let api_oct_assign_copy_offset =
  oct_assign_copy_offset

(** val api_oct_assign_self_shift :
    var_id -> bool -> oct_val -> oct_state -> oct_state **)

let api_oct_assign_self_shift =
  oct_assign_self_shift

(** val api_oct_assign_unknown : var_id -> oct_state -> oct_state **)

let api_oct_assign_unknown =
  oct_assign_unknown

(** val api_oct_assign_int_checked :
    bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
    -> oct_state -> oct_state oct_result **)

let api_oct_assign_int_checked =
  oct_assign_int_checked

(** val api_ov_scale_int : Zarith_shim.z -> oct_val -> oct_val **)

let api_ov_scale_int =
  ov_scale_int

(** val api_omz_bottom : oct_mzone **)

let api_omz_bottom =
  omz_bottom

(** val api_omz_top : oct_mzone **)

let api_omz_top =
  omz_top

(** val api_omz_join : oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_join =
  omz_join

(** val api_omz_narrow : oct_mzone -> oct_mzone -> oct_mzone **)

let api_omz_narrow =
  omz_narrow

(** val api_omz_intersects : oct_mzone -> oct_mzone -> bool **)

let api_omz_intersects =
  omz_intersects

(** val api_omz_is_included : oct_mzone -> oct_mzone -> bool **)

let api_omz_is_included =
  omz_is_included

(** val api_oct_ext_top : oct_ext_state **)

let api_oct_ext_top =
  oct_ext_top

(** val api_oct_ext_empty : oct_ext_state **)

let api_oct_ext_empty =
  oct_ext_empty

(** val api_oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool **)

let api_oct_ext_is_included =
  oct_ext_is_included

(** val api_oct_ext_join :
    bool -> oct_ext_state -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_join =
  oct_ext_join

(** val api_oct_ext_widen :
    bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let api_oct_ext_widen =
  oct_ext_widen

(** val api_oct_ext_narrow :
    oct_ext_state -> oct_ext_state -> oct_ext_state oct_result **)

let api_oct_ext_narrow =
  oct_ext_narrow

(** val api_oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_remove_var =
  oct_ext_remove_var

(** val api_oct_ext_register_var :
    oct_vdep -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_register_var =
  oct_ext_register_var

(** val api_oct_ext_set_interval :
    bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_set_interval =
  oct_ext_set_interval

(** val api_oct_ext_add_rel :
    bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
    operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result **)

let api_oct_ext_add_rel =
  oct_ext_add_rel

(** val api_oct_ext_kill_mzone :
    oct_mzone -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_kill_mzone =
  oct_ext_kill_mzone

(** val api_oct_ext_kill_varinfos :
    zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state **)

let api_oct_ext_kill_varinfos =
  oct_ext_kill_varinfos

(** val api_oct_rewrite_exp : oct_cexp -> oct_lin list **)

let api_oct_rewrite_exp =
  oct_rewrite_exp

(** val api_oct_rewrite_binop :
    operation -> oct_cexp -> oct_cexp -> oct_rewritten list **)

let api_oct_rewrite_binop =
  oct_rewrite_binop

(** val api_oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list **)

let api_oct_make_octagons =
  oct_make_octagons

(** val api_oct_eval_cexp :
    oct_state -> oct_cexp -> oct_val oct_result option **)

let api_oct_eval_cexp =
  oct_eval_cexp

(** val api_oct_assign_cexp :
    bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
    oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
    oct_result **)

let api_oct_assign_cexp =
  oct_assign_cexp

(** val api_oct_finalize_recursive :
    bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
    oct_ext_state **)

let api_oct_finalize_recursive =
  oct_finalize_recursive
