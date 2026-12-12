
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val fst : ('a1*'a2) -> 'a1 **)

let fst = function
| x,_ -> x

(** val snd : ('a1*'a2) -> 'a2 **)

let snd = function
| _,y -> y

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _::l' -> Stdlib.succ (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a::l1 -> a::(app l1 m)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
  (** val leb : int -> int -> bool **)

  let rec leb n0 m =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n0

  (** val max : int -> int -> int **)

  let rec max n0 m =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun n' ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> n0)
        (fun m' -> Stdlib.succ (max n' m'))
        m)
      n0
 end

module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

  (** val size_nat : Zarith_shim.z -> int **)

  let rec size_nat p =
    Zarith_shim.z_pos_case
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun _ -> Stdlib.succ 0)
      p

  (** val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec gcdn n0 a b =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun n1 ->
      Zarith_shim.z_pos_case
        (fun a' ->
        Zarith_shim.z_pos_case
          (fun b' ->
          (fun feq flt fgt c -> if c = 0 then feq () else if c < 0 then flt () else fgt ())
            (fun _ -> a)
            (fun _ ->
            gcdn n1
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                b' a')
              a)
            (fun _ ->
            gcdn n1
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                a' b')
              b)
            (Zarith_shim.z_compare a' b'))
          (fun b0 -> gcdn n1 a b0)
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun a0 ->
        Zarith_shim.z_pos_case
          (fun _ -> gcdn n1 a0 b)
          (fun b0 -> Zarith_shim.z_2p (gcdn n1 a0 b0))
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun _ -> Zarith_shim.z_one)
        a)
      n0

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
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z*Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let q,r = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
          Zarith_shim.z_one
      in
      if Zarith_shim.z_ltb r' b
      then (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q),r'
      else (Zarith_shim.z_add
             (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
             Zarith_shim.z_one),(Zarith_shim.z_sub r' b))
      (fun a' ->
      let q,r = pos_div_eucl a' b in
      let r' = Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r in
      if Zarith_shim.z_ltb r' b
      then (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q),r'
      else (Zarith_shim.z_add
             (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
             Zarith_shim.z_one),(Zarith_shim.z_sub r' b))
      (fun _ ->
      if Zarith_shim.z_leb (Zarith_shim.z_2p Zarith_shim.z_one) b
      then Zarith_shim.z_zero,Zarith_shim.z_one
      else Zarith_shim.z_one,Zarith_shim.z_zero)
      a
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a::l0 -> (f a)::(map f l0)

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x::l' -> app (rev l') (x::[])

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x::l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b::l0 -> fold_left f l0 (f a0 b)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b::l0 -> f b (fold_right f a0 l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a::l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x::l0 -> if f x then x::(filter f l0) else filter f l0

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x::tl -> if f x then Some x else find f tl

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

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
    ((&&) ((&&) (bound_eqb t1.min t2.min) (bound_eqb t1.max0 t2.max0))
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
  { min = None; max0 = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max0 = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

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
       else Value { min = mn; max0 = mx; rem = r; modu = m }
     | None -> Value { min = mn; max0 = mx; rem = r; modu = m })
  | None -> Value { min = mn; max0 = mx; rem = r; modu = m }

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max0 t1.max0))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then a,(Zarith_shim.z_one,Zarith_shim.z_zero)
  else let q = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let g,p = euclid_ext_aux r b in
       let u,v = p in g,(v,(Zarith_shim.z_sub u (Zarith_shim.z_mul q v)))

(** val euclid_ext :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z) **)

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
  let mx = max_max t1.max0 t2.max0 in
  { min = mn; max0 = mx; rem = r; modu = m }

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
  let g,p = euclid_ext t1.modu t2.modu in
  let u,_ = p in
  let diff = Zarith_shim.z_sub t2.rem t1.rem in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod diff g) Zarith_shim.z_zero
  then let k1 = Zarith_shim.z_mul u (Zarith_shim.z_fdiv diff g) in
       let x0 = Zarith_shim.z_add t1.rem (Zarith_shim.z_mul k1 t1.modu) in
       let m = Zarith_shim.z_lcm t1.modu t2.modu in
       let r = Zarith_shim.z_fmod x0 m in
       let mn = compute_first_common t1.min t2.min r m in
       let mx = compute_last_common t1.max0 t2.max0 r m in
       make_or_bottom mn mx r m
  else Bottom

(** val nearest_le_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_le_acc target best = function
| [] -> best
| h::tl ->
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
| h::tl ->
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
       let mx_base = max_max t1.max0 t2.max0 in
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
         if bound_eqb t1.max0 mx_base
         then mx_base
         else (match mx_base with
               | Some b ->
                 (match nearest_ge b hints with
                  | Some v -> Some (round_down_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       { min = mn; max0 = mx; rem = r; modu = m }

type base_id = Zarith_shim.z

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type comp_id = Zarith_shim.z

type base_id0 = base_id

type init =
| SurelyInit
| MaybeUninit

(** val init_is_included : init -> init -> bool **)

let init_is_included i1 i2 =
  match i1 with
  | SurelyInit -> true
  | MaybeUninit -> (match i2 with
                    | SurelyInit -> false
                    | MaybeUninit -> true)

(** val init_join : init -> init -> init **)

let init_join i1 i2 =
  match i1 with
  | SurelyInit -> i2
  | MaybeUninit -> MaybeUninit

(** val init_meet : init -> init -> init **)

let init_meet i1 i2 =
  match i1 with
  | SurelyInit -> SurelyInit
  | MaybeUninit -> i2

type bases =
| BasesTop
| BasesSet of base_id0 list

(** val zmem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec zmem b = function
| [] -> false
| x::q -> (||) (Zarith_shim.z_eqb x b) (zmem b q)

(** val bases_empty : bases **)

let bases_empty =
  BasesSet []

(** val bases_is_empty : bases -> bool **)

let bases_is_empty = function
| BasesTop -> false
| BasesSet l -> (match l with
                 | [] -> true
                 | _::_ -> false)

(** val bases_is_included : bases -> bases -> bool **)

let bases_is_included bs1 bs2 =
  match bs1 with
  | BasesTop -> (match bs2 with
                 | BasesTop -> true
                 | BasesSet _ -> false)
  | BasesSet l1 ->
    (match bs2 with
     | BasesTop -> true
     | BasesSet l2 -> forallb (fun b -> zmem b l2) l1)

(** val bases_join : bases -> bases -> bases **)

let bases_join bs1 bs2 =
  match bs1 with
  | BasesTop -> BasesTop
  | BasesSet l1 ->
    (match bs2 with
     | BasesTop -> BasesTop
     | BasesSet l2 ->
       BasesSet (app l1 (filter (fun b -> negb (zmem b l1)) l2)))

type bit =
| BUninit
| BZero of init
| BAny of bases * init

(** val bit_uninit : bit **)

let bit_uninit =
  BUninit

(** val bit_top : bit **)

let bit_top =
  BAny (BasesTop, MaybeUninit)

(** val bit_is_any : bit -> bool **)

let bit_is_any = function
| BAny (_, _) -> true
| _ -> false

(** val bit_init : bit -> init **)

let bit_init = function
| BUninit -> MaybeUninit
| BZero i -> i
| BAny (_, i) -> i

(** val bit_is_included : bit -> bit -> bool **)

let bit_is_included d1 d2 =
  (&&) (init_is_included (bit_init d1) (bit_init d2))
    (match d1 with
     | BUninit -> true
     | BZero _ -> (match d2 with
                   | BUninit -> false
                   | _ -> true)
     | BAny (s1, _) ->
       (match d2 with
        | BAny (s2, _) -> bases_is_included s1 s2
        | _ -> false))

(** val bit_join : bit -> bit -> bit **)

let bit_join d1 d2 =
  match d1 with
  | BUninit ->
    (match d2 with
     | BUninit -> BUninit
     | BZero _ -> BZero MaybeUninit
     | BAny (s, i) -> BAny (s, (init_join i (bit_init d1))))
  | BZero i1 ->
    (match d2 with
     | BUninit -> BZero MaybeUninit
     | BZero i2 -> BZero (init_join i1 i2)
     | BAny (s, i) -> BAny (s, (init_join i (bit_init d1))))
  | BAny (s, i) ->
    (match d2 with
     | BAny (s2, i2) -> BAny ((bases_join s s2), (init_join i i2))
     | _ -> BAny (s, (init_join i (bit_init d2))))

type sval =
| SBot
| SInt of itv
| SAny of bases

type mval = { mv_v : sval; mv_init : init }

(** val opt_mod_ok :
    Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let opt_mod_ok o r m =
  match o with
  | Some a -> Zarith_shim.z_eqb (Zarith_shim.z_fmod a m) r
  | None -> true

(** val itv_wfb : itv -> bool **)

let itv_wfb t =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero t.modu)
            (Zarith_shim.z_leb Zarith_shim.z_zero t.rem))
          (Zarith_shim.z_ltb t.rem t.modu))
        (opt_mod_ok t.min t.rem t.modu))
      (opt_mod_ok t.max0 t.rem t.modu))
    (match t.min with
     | Some a ->
       (match t.max0 with
        | Some b -> Zarith_shim.z_leb a b
        | None -> true)
     | None -> true)

(** val itv_is_zero : itv -> bool **)

let itv_is_zero t =
  match t.min with
  | Some a ->
    (match t.max0 with
     | Some b ->
       (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
         (Zarith_shim.z_eqb b Zarith_shim.z_zero)
     | None -> false)
  | None -> false

(** val itv_singleton : itv -> Zarith_shim.z option **)

let itv_singleton t =
  match t.min with
  | Some a ->
    (match t.max0 with
     | Some b -> if Zarith_shim.z_eqb a b then Some a else None
     | None -> None)
  | None -> None

(** val sv_join : sval -> sval -> sval **)

let sv_join s1 s2 =
  match s1 with
  | SBot -> s2
  | SInt a ->
    (match s2 with
     | SBot -> s1
     | SInt b ->
       if (&&) (itv_wfb a) (itv_wfb b) then SInt (join a b) else SInt top
     | SAny bs -> SAny bs)
  | SAny a ->
    (match s2 with
     | SBot -> s1
     | SInt _ -> SAny a
     | SAny b -> SAny (bases_join a b))

(** val sv_widen : Zarith_shim.z list -> sval -> sval -> sval **)

let sv_widen hints s1 s2 =
  match s1 with
  | SBot -> s2
  | SInt a ->
    (match s2 with
     | SBot -> s1
     | SInt b ->
       if (&&) (itv_wfb a) (itv_wfb b)
       then SInt (widen hints a b)
       else SInt top
     | SAny bs -> SAny bs)
  | SAny a ->
    (match s2 with
     | SBot -> s1
     | SInt _ -> SAny a
     | SAny b -> SAny (bases_join a b))

(** val sv_is_included : sval -> sval -> bool **)

let sv_is_included s1 s2 =
  match s1 with
  | SBot -> true
  | SInt a ->
    (match s2 with
     | SBot -> false
     | SInt b -> (&&) ((&&) (itv_wfb a) (itv_wfb b)) (is_included a b)
     | SAny _ -> true)
  | SAny a -> (match s2 with
               | SAny b -> bases_is_included a b
               | _ -> false)

(** val sv_narrow : sval -> sval -> sval option **)

let sv_narrow s1 s2 =
  match s1 with
  | SBot -> None
  | SInt a ->
    (match s2 with
     | SBot -> None
     | SInt b ->
       if (&&) (itv_wfb a) (itv_wfb b)
       then (match narrow a b with
             | Bottom -> None
             | Value t -> Some (SInt t))
       else Some (SInt a)
     | SAny _ -> Some (SInt a))
  | SAny a ->
    (match s2 with
     | SBot -> None
     | SInt b -> Some (SInt b)
     | SAny _ -> Some (SAny a))

(** val mv_join : mval -> mval -> mval **)

let mv_join v1 v2 =
  { mv_v = (sv_join v1.mv_v v2.mv_v); mv_init =
    (init_join v1.mv_init v2.mv_init) }

(** val mv_widen : Zarith_shim.z list -> mval -> mval -> mval **)

let mv_widen hints v1 v2 =
  { mv_v = (sv_widen hints v1.mv_v v2.mv_v); mv_init =
    (init_join v1.mv_init v2.mv_init) }

(** val mv_is_included : mval -> mval -> bool **)

let mv_is_included v1 v2 =
  (&&) (init_is_included v1.mv_init v2.mv_init)
    (sv_is_included v1.mv_v v2.mv_v)

(** val mv_narrow : mval -> mval -> mval option **)

let mv_narrow v1 v2 =
  let i = init_meet v1.mv_init v2.mv_init in
  (match sv_narrow v1.mv_v v2.mv_v with
   | Some s -> Some { mv_v = s; mv_init = i }
   | None ->
     (match i with
      | SurelyInit -> None
      | MaybeUninit -> Some { mv_v = SBot; mv_init = MaybeUninit }))

(** val mv_top : mval **)

let mv_top =
  { mv_v = (SAny BasesTop); mv_init = MaybeUninit }

(** val mv_uninit : mval **)

let mv_uninit =
  { mv_v = SBot; mv_init = MaybeUninit }

(** val mv_of_itv : itv -> mval **)

let mv_of_itv i =
  { mv_v = (SInt i); mv_init = SurelyInit }

(** val mv_of_int : Zarith_shim.z -> mval **)

let mv_of_int z0 =
  mv_of_itv (inject_singleton z0)

(** val mv_of_bit : bit -> mval **)

let mv_of_bit = function
| BUninit -> mv_uninit
| BZero i ->
  { mv_v = (SInt (inject_singleton Zarith_shim.z_zero)); mv_init = i }
| BAny (bs, i) ->
  if bases_is_empty bs
  then { mv_v = (SInt top); mv_init = i }
  else { mv_v = (SAny bs); mv_init = i }

(** val mv_to_bit : mval -> bit **)

let mv_to_bit v =
  match v.mv_v with
  | SBot -> BUninit
  | SInt i ->
    if itv_is_zero i then BZero v.mv_init else BAny (bases_empty, v.mv_init)
  | SAny bs -> BAny (bs, v.mv_init)

(** val mv_to_integer : mval -> Zarith_shim.z option **)

let mv_to_integer v =
  match v.mv_v with
  | SInt i -> itv_singleton i
  | _ -> None

(** val mv_is_initialized : mval -> bool **)

let mv_is_initialized v =
  match v.mv_init with
  | SurelyInit -> true
  | MaybeUninit -> false

type mbound =
| BConst of Zarith_shim.z
| BVar of var_id * Zarith_shim.z

type env = var_id -> Zarith_shim.z

type abound = mbound*Zarith_shim.z

type oracle = var_id -> itv

type side =
| SLeft
| SRight

type bioracle = side -> oracle

type mtyp =
| TVoid
| TInt of Zarith_shim.z * bool
| TFloat of Zarith_shim.z
| TPtr
| TArr of mtyp * Zarith_shim.z option
| TComp of comp_id * bool * Zarith_shim.z option

(** val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_z_eqb o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val typ_eqb : mtyp -> mtyp -> bool **)

let rec typ_eqb t1 t2 =
  match t1 with
  | TVoid -> (match t2 with
              | TVoid -> true
              | _ -> false)
  | TInt (b1, s1) ->
    (match t2 with
     | TInt (b2, s2) -> (&&) (Zarith_shim.z_eqb b1 b2) (eqb s1 s2)
     | _ -> false)
  | TFloat b1 ->
    (match t2 with
     | TFloat b2 -> Zarith_shim.z_eqb b1 b2
     | _ -> false)
  | TPtr -> (match t2 with
             | TPtr -> true
             | _ -> false)
  | TArr (e1, l1) ->
    (match t2 with
     | TArr (e2, l2) -> (&&) (typ_eqb e1 e2) (opt_z_eqb l1 l2)
     | _ -> false)
  | TComp (c1, s1, b1) ->
    (match t2 with
     | TComp (c2, s2, b2) ->
       (&&) ((&&) (Zarith_shim.z_eqb c1 c2) (eqb s1 s2)) (opt_z_eqb b1 b2)
     | _ -> false)

(** val typ_size : mtyp -> Zarith_shim.z option **)

let rec typ_size = function
| TVoid ->
  Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))
| TInt (bits, _) -> Some bits
| TFloat bits -> Some bits
| TPtr ->
  Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| TArr (elem, len) ->
  (match typ_size elem with
   | Some s ->
     (match len with
      | Some n0 -> Some (Zarith_shim.z_mul s n0)
      | None -> None)
   | None -> None)
| TComp (_, _, bits) -> bits

(** val are_typ_compatible : mtyp -> mtyp -> bool **)

let are_typ_compatible t1 t2 =
  (||) (typ_eqb t1 t2)
    (match typ_size t1 with
     | Some a ->
       (match typ_size t2 with
        | Some b -> Zarith_shim.z_eqb a b
        | None -> false)
     | None -> false)

type valuation = (field_id*Zarith_shim.z) list

type mem =
| MRaw of bit
| MScalar of mval * mtyp
| MStruct of comp_id * bit * (field_id*mem) list
| MDisj of comp_id * (valuation*mem) list
| MUnion of field_id * bit * mem
| MArray of mtyp * abound * (mem*abound) list * bit

(** val fld_find : field_id -> (field_id*'a1) list -> 'a1 option **)

let rec fld_find fi = function
| [] -> None
| p::q ->
  let k,v = p in if Zarith_shim.z_eqb k fi then Some v else fld_find fi q

(** val fld_remove :
    field_id -> (field_id*'a1) list -> (field_id*'a1) list **)

let fld_remove fi l =
  filter (fun kv -> negb (Zarith_shim.z_eqb (fst kv) fi)) l

(** val fld_add :
    field_id -> 'a1 -> (field_id*'a1) list -> (field_id*'a1) list **)

let fld_add fi v l =
  (fi,v)::(fld_remove fi l)

(** val raw_cases_step : bit -> bit option -> bit option **)

let raw_cases_step r = function
| Some b -> Some (bit_join r b)
| None -> Some r

(** val raw_gen : bool -> mem -> bit **)

let rec raw_gen union_pad = function
| MRaw b -> b
| MScalar (v, _) -> mv_to_bit v
| MStruct (_, pad, flds) ->
  fold_right (fun fm acc -> bit_join acc (raw_gen union_pad (snd fm))) pad
    flds
| MDisj (_, cases) ->
  (match fold_right (fun c acc ->
           raw_cases_step (raw_gen union_pad (snd c)) acc) None cases with
   | Some b -> b
   | None -> BUninit)
| MUnion (_, pad, m') ->
  if union_pad
  then bit_join (raw_gen union_pad m') pad
  else raw_gen union_pad m'
| MArray (_, _, segs, pad) ->
  fold_right (fun s acc -> bit_join acc (raw_gen union_pad (fst s))) pad segs

(** val raw : mem -> bit **)

let raw =
  raw_gen true

type aoffset =
| ANoOffset of mtyp
| AIndex of mbound * mbound * mtyp * aoffset
| AField of comp_id * bool * field_id * aoffset

(** val mb_eqb : mbound -> mbound -> bool **)

let mb_eqb a b =
  match a with
  | BConst x ->
    (match b with
     | BConst y -> Zarith_shim.z_eqb x y
     | BVar (_, _) -> false)
  | BVar (x, c) ->
    (match b with
     | BConst _ -> false
     | BVar (y, d) -> (&&) (Zarith_shim.z_eqb x y) (Zarith_shim.z_eqb c d))

(** val ao_append : aoffset -> aoffset -> aoffset **)

let rec ao_append o1 o2 =
  match o1 with
  | ANoOffset _ -> o2
  | AIndex (l, u, t, sub) -> AIndex (l, u, t, (ao_append sub o2))
  | AField (ci, s, fi, sub) -> AField (ci, s, fi, (ao_append sub o2))

(** val mb_add : mbound -> mbound -> mbound option **)

let mb_add a b =
  match a with
  | BConst x ->
    (match b with
     | BConst y -> Some (BConst (Zarith_shim.z_add x y))
     | BVar (v, y) -> Some (BVar (v, (Zarith_shim.z_add x y))))
  | BVar (v, x) ->
    (match b with
     | BConst y -> Some (BVar (v, (Zarith_shim.z_add x y)))
     | BVar (_, _) -> None)

(** val mb_value : oracle -> mbound -> Zarith_shim.z option **)

let mb_value o = function
| BConst c -> Some c
| BVar (x, c) ->
  (match itv_singleton (o x) with
   | Some v -> Some (Zarith_shim.z_add v c)
   | None -> None)

(** val mb_is_zero : oracle -> mbound -> bool **)

let mb_is_zero o b =
  match mb_value o b with
  | Some v -> Zarith_shim.z_eqb v Zarith_shim.z_zero
  | None -> false

(** val mb_same_value : oracle -> mbound -> mbound -> bool **)

let mb_same_value o l u =
  match mb_value o l with
  | Some a ->
    (match mb_value o u with
     | Some b -> Zarith_shim.z_eqb a b
     | None -> false)
  | None -> false

(** val ao_add_index : oracle -> aoffset -> mbound -> aoffset option **)

let rec ao_add_index o base d =
  match base with
  | ANoOffset _ -> if mb_is_zero o d then Some base else None
  | AIndex (l, u, t, sub) ->
    (match sub with
     | ANoOffset _ ->
       (match mb_add l d with
        | Some l' ->
          (match mb_add u d with
           | Some u' -> Some (AIndex (l', u', t, sub))
           | None -> None)
        | None -> None)
     | _ ->
       (match ao_add_index o sub d with
        | Some sub' -> Some (AIndex (l, u, t, sub'))
        | None -> None))
  | AField (ci, s, fi, sub) ->
    (match ao_add_index o sub d with
     | Some sub' -> Some (AField (ci, s, fi, sub'))
     | None -> None)

(** val ao_is_singleton : oracle -> aoffset -> bool **)

let rec ao_is_singleton o = function
| ANoOffset _ -> true
| AIndex (l, u, _, sub) ->
  (&&) ((||) (mb_eqb l u) (mb_same_value o l u)) (ao_is_singleton o sub)
| AField (_, _, _, sub) -> ao_is_singleton o sub

(** val mb_vars : mbound -> var_id list **)

let mb_vars = function
| BConst _ -> []
| BVar (x, _) -> x::[]

(** val ao_references : aoffset -> var_id list **)

let rec ao_references = function
| ANoOffset _ -> []
| AIndex (l, u, _, sub) ->
  app (mb_vars l) (app (mb_vars u) (ao_references sub))
| AField (_, _, _, sub) -> ao_references sub

(** val ao_of_var_address : mtyp -> aoffset **)

let ao_of_var_address x =
  ANoOffset x

type field_info = { fd_id : field_id; fd_typ : mtyp; fd_off : Zarith_shim.z;
                    fd_width : Zarith_shim.z; fd_volatile : bool }

type comp_info = { cmp_id : comp_id; cmp_struct : bool;
                   cmp_fields : field_info list }

type comp_env = comp_info list

(** val comp_find : comp_env -> comp_id -> comp_info option **)

let rec comp_find ce ci =
  match ce with
  | [] -> None
  | c::q -> if Zarith_shim.z_eqb c.cmp_id ci then Some c else comp_find q ci

(** val field_find : field_info list -> field_id -> field_info option **)

let rec field_find l fi =
  match l with
  | [] -> None
  | fd::q ->
    if Zarith_shim.z_eqb fd.fd_id fi then Some fd else field_find q fi

(** val comp_fields :
    comp_env -> comp_id -> bool -> field_info list option **)

let comp_fields ce ci is_struct =
  match comp_find ce ci with
  | Some c -> if eqb c.cmp_struct is_struct then Some c.cmp_fields else None
  | None -> None

type rsplit = { rs_qlo : Zarith_shim.z; rs_qhi : Zarith_shim.z;
                rs_lo : Zarith_shim.z; rs_hi : Zarith_shim.z;
                rs_rem : Zarith_shim.z; rs_mod : Zarith_shim.z }

(** val rng_split :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> rsplit **)

let rng_split s lo hi r m =
  let g = Zarith_shim.z_gcd m s in
  let r' = Zarith_shim.z_fmod r g in
  let qlo = Zarith_shim.z_fdiv lo s in
  let qhi = Zarith_shim.z_fdiv hi s in
  if Zarith_shim.z_eqb qlo qhi
  then { rs_qlo = qlo; rs_qhi = qhi; rs_lo = (Zarith_shim.z_fmod lo s);
         rs_hi = (Zarith_shim.z_fmod hi s); rs_rem = r'; rs_mod = g }
  else { rs_qlo = qlo; rs_qhi = qhi; rs_lo = r'; rs_hi =
         (Zarith_shim.z_add (Zarith_shim.z_sub s g) r'); rs_rem = r'; rs_mod =
         g }

(** val array_index_valid :
    Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let array_index_valid len qlo qhi =
  match len with
  | Some n0 ->
    (&&)
      ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n0)
        (Zarith_shim.z_leb Zarith_shim.z_zero qlo))
      (Zarith_shim.z_leb qhi (Zarith_shim.z_sub n0 Zarith_shim.z_one))
  | None -> false

(** val field_matches :
    Zarith_shim.z -> Zarith_shim.z -> field_info -> bool **)

let field_matches lo hi fd =
  if Zarith_shim.z_eqb fd.fd_width Zarith_shim.z_zero
  then (&&) (Zarith_shim.z_eqb lo fd.fd_off) (Zarith_shim.z_eqb hi fd.fd_off)
  else (&&) (Zarith_shim.z_leb fd.fd_off lo)
         (Zarith_shim.z_leb hi
           (Zarith_shim.z_sub (Zarith_shim.z_add fd.fd_off fd.fd_width)
             Zarith_shim.z_one))

(** val field_search :
    Zarith_shim.z -> Zarith_shim.z -> field_info list -> field_info option **)

let rec field_search lo hi = function
| [] -> None
| fd::q -> if field_matches lo hi fd then Some fd else field_search lo hi q

(** val ao_of_rng :
    int -> comp_env -> mtyp -> mtyp -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> aoffset option **)

let rec ao_of_rng fuel ce base_typ typ lo hi r m =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun fuel' ->
    if (&&)
         ((&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
           (Zarith_shim.z_eqb hi Zarith_shim.z_zero))
         (typ_eqb base_typ typ)
    then Some (ANoOffset typ)
    else (match base_typ with
          | TArr (elem, len) ->
            (match typ_size elem with
             | Some s ->
               if Zarith_shim.z_eqb s Zarith_shim.z_zero
               then if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                         (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                    then (match len with
                          | Some n0 ->
                            if Zarith_shim.z_ltb Zarith_shim.z_zero n0
                            then (match ao_of_rng fuel' ce elem typ lo hi r m with
                                  | Some sub ->
                                    Some (AIndex ((BConst Zarith_shim.z_zero),
                                      (BConst
                                      (Zarith_shim.z_sub n0 Zarith_shim.z_one)),
                                      elem, sub))
                                  | None -> None)
                            else None
                          | None -> None)
                    else None
               else if Zarith_shim.z_ltb Zarith_shim.z_zero s
                    then if array_index_valid len
                              (rng_split s lo hi r m).rs_qlo
                              (rng_split s lo hi r m).rs_qhi
                         then (match ao_of_rng fuel' ce elem typ
                                       (rng_split s lo hi r m).rs_lo
                                       (rng_split s lo hi r m).rs_hi
                                       (rng_split s lo hi r m).rs_rem
                                       (rng_split s lo hi r m).rs_mod with
                               | Some sub ->
                                 Some (AIndex ((BConst
                                   (rng_split s lo hi r m).rs_qlo), (BConst
                                   (rng_split s lo hi r m).rs_qhi), elem,
                                   sub))
                               | None -> None)
                         else None
                    else None
             | None -> None)
          | TComp (ci, is_struct, _) ->
            if is_struct
            then (match comp_fields ce ci true with
                  | Some fl ->
                    (match field_search lo hi fl with
                     | Some fd0 ->
                       if fd0.fd_volatile
                       then None
                       else (match field_find fl fd0.fd_id with
                             | Some fd ->
                               if fd.fd_volatile
                               then None
                               else (match ao_of_rng fuel' ce fd.fd_typ typ
                                             (Zarith_shim.z_sub lo fd.fd_off)
                                             (Zarith_shim.z_sub hi fd.fd_off)
                                             (Zarith_shim.z_fmod
                                               (Zarith_shim.z_sub r fd.fd_off)
                                               m)
                                             m with
                                     | Some sub ->
                                       Some (AField (ci, true, fd0.fd_id,
                                         sub))
                                     | None -> None)
                             | None -> None)
                     | None -> None)
                  | None -> None)
            else None
          | _ -> None))
    fuel

(** val typ_depth : mtyp -> int **)

let rec typ_depth = function
| TArr (elem, _) -> Stdlib.succ (typ_depth elem)
| _ -> Stdlib.succ 0

(** val fields_depth : field_info list -> int **)

let fields_depth l =
  fold_right (fun fd acc -> Nat.max (typ_depth fd.fd_typ) acc) 0 l

(** val ce_fuel : comp_env -> int **)

let ce_fuel ce =
  fold_right (fun c acc -> Stdlib.succ ((+) (fields_depth c.cmp_fields) acc))
    0 ce

(** val ao_of_ival_fuel : comp_env -> mtyp -> int **)

let ao_of_ival_fuel ce base_typ =
  Stdlib.succ ((+) (typ_depth base_typ) (ce_fuel ce))

(** val ao_of_ival : comp_env -> mtyp -> mtyp -> itv -> aoffset option **)

let ao_of_ival ce base_typ typ iv =
  match iv.min with
  | Some lo ->
    (match iv.max0 with
     | Some hi ->
       if Zarith_shim.z_ltb Zarith_shim.z_zero iv.modu
       then ao_of_rng (ao_of_ival_fuel ce base_typ) ce base_typ typ lo hi
              iv.rem iv.modu
       else None
     | None -> None)
  | None -> None

type bcmp =
| CEqual
| CLower
| CGreater
| CLowerOrEqual
| CGreaterOrEqual
| CUncomparable

(** val cmp_int : Zarith_shim.z -> Zarith_shim.z -> bcmp **)

let cmp_int i1 i2 =
  if Zarith_shim.z_eqb i1 i2
  then CEqual
  else if Zarith_shim.z_ltb i1 i2 then CLower else CGreater

(** val opt_add :
    Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z option **)

let opt_add o c =
  match o with
  | Some a -> Some (Zarith_shim.z_add a c)
  | None -> None

(** val b_lo : oracle -> mbound -> Zarith_shim.z option **)

let b_lo o = function
| BConst c -> Some c
| BVar (x, c) -> opt_add (o x).min c

(** val b_hi : oracle -> mbound -> Zarith_shim.z option **)

let b_hi o = function
| BConst c -> Some c
| BVar (x, c) -> opt_add (o x).max0 c

(** val opt_sub :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_sub o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_sub a b)
     | None -> None)
  | None -> None

(** val cmp_sign_lo : Zarith_shim.z -> bcmp **)

let cmp_sign_lo mn =
  if Zarith_shim.z_leb Zarith_shim.z_zero mn
  then if Zarith_shim.z_ltb Zarith_shim.z_zero mn
       then CGreater
       else CGreaterOrEqual
  else CUncomparable

(** val cmp_sign_hi : Zarith_shim.z -> bcmp **)

let cmp_sign_hi mx =
  if Zarith_shim.z_leb mx Zarith_shim.z_zero
  then if Zarith_shim.z_ltb mx Zarith_shim.z_zero
       then CLower
       else CLowerOrEqual
  else CUncomparable

(** val cmp_itv :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z option -> bcmp **)

let cmp_itv lo1 hi1 lo2 hi2 =
  match opt_sub lo1 hi2 with
  | Some mn ->
    (match opt_sub hi1 lo2 with
     | Some mx ->
       if (&&) (Zarith_shim.z_eqb mn Zarith_shim.z_zero)
            (Zarith_shim.z_eqb mx Zarith_shim.z_zero)
       then CEqual
       else if Zarith_shim.z_leb Zarith_shim.z_zero mn
            then cmp_sign_lo mn
            else cmp_sign_hi mx
     | None -> cmp_sign_lo mn)
  | None ->
    (match opt_sub hi1 lo2 with
     | Some mx -> cmp_sign_hi mx
     | None -> CUncomparable)

(** val b_cmp : oracle -> mbound -> mbound -> bcmp **)

let b_cmp o b1 b2 =
  match b1 with
  | BConst i1 ->
    (match b2 with
     | BConst i2 -> cmp_int i1 i2
     | BVar (_, _) -> cmp_itv (b_lo o b1) (b_hi o b1) (b_lo o b2) (b_hi o b2))
  | BVar (x1, i1) ->
    (match b2 with
     | BConst _ -> cmp_itv (b_lo o b1) (b_hi o b1) (b_lo o b2) (b_hi o b2)
     | BVar (x2, i2) ->
       if Zarith_shim.z_eqb x1 x2
       then cmp_int i1 i2
       else cmp_itv (b_lo o b1) (b_hi o b1) (b_lo o b2) (b_hi o b2))

(** val b_le : oracle -> mbound -> mbound -> bool **)

let b_le o b1 b2 =
  match b_cmp o b1 b2 with
  | CEqual -> true
  | CLower -> true
  | CLowerOrEqual -> true
  | _ -> false

(** val b_gt : oracle -> mbound -> mbound -> bool **)

let b_gt o b1 b2 =
  match b_cmp o b1 b2 with
  | CGreater -> true
  | _ -> false

(** val b_ge : oracle -> mbound -> mbound -> bool **)

let b_ge o b1 b2 =
  match b_cmp o b1 b2 with
  | CEqual -> true
  | CGreater -> true
  | CGreaterOrEqual -> true
  | _ -> false

(** val b_eq : oracle -> mbound -> mbound -> bool **)

let b_eq o b1 b2 =
  match b_cmp o b1 b2 with
  | CEqual -> true
  | _ -> false

(** val o_top : oracle **)

let o_top _ =
  top

(** val mb_succ : mbound -> mbound **)

let mb_succ = function
| BConst i -> BConst (Zarith_shim.z_add i Zarith_shim.z_one)
| BVar (x, i) -> BVar (x, (Zarith_shim.z_add i Zarith_shim.z_one))

(** val b_to_integer : oracle -> mbound -> Zarith_shim.z option **)

let b_to_integer o = function
| BConst c -> Some c
| BVar (x, c) -> opt_add (itv_singleton (o x)) c

(** val b_lower_bound : bioracle -> mbound -> mbound -> mbound option **)

let b_lower_bound bo b1 b2 =
  if b_eq o_top b1 b2
  then Some b1
  else (match b_lo (bo SLeft) b1 with
        | Some i1 ->
          (match b_lo (bo SRight) b2 with
           | Some i2 -> Some (BConst (Zarith_shim.z_min i1 i2))
           | None -> None)
        | None -> None)

(** val b_upper_bound : bioracle -> mbound -> mbound -> mbound option **)

let b_upper_bound bo b1 b2 =
  if b_eq o_top b1 b2
  then Some b1
  else (match b_hi (bo SLeft) b1 with
        | Some i1 ->
          (match b_hi (bo SRight) b2 with
           | Some i2 -> Some (BConst (Zarith_shim.z_max i1 i2))
           | None -> None)
        | None -> None)

(** val b_equivalent_bounds : oracle -> mbound -> mbound list **)

let b_equivalent_bounds o b = match b with
| BConst _ -> b::[]
| BVar (_, _) ->
  b::(match b_to_integer o b with
      | Some i -> (BConst i)::[]
      | None -> [])

(** val mb_incr :
    var_id -> Zarith_shim.z option -> mbound -> mbound option **)

let mb_incr x i b = match b with
| BConst _ -> Some b
| BVar (y, j) ->
  if Zarith_shim.z_eqb y x
  then (match i with
        | Some d -> Some (BVar (y, (Zarith_shim.z_sub j d)))
        | None -> None)
  else Some b

(** val mb_incr_or_const :
    oracle -> var_id -> Zarith_shim.z option -> mbound -> mbound option **)

let mb_incr_or_const o x i b =
  match mb_incr x i b with
  | Some v -> Some v
  | None ->
    (match b_to_integer o b with
     | Some c -> Some (BConst c)
     | None -> None)

(** val ab_birth : mbound -> abound **)

let ab_birth b =
  b,Zarith_shim.z_zero

(** val ab_everlasting : mbound -> abound **)

let ab_everlasting b =
  b,(Zarith_shim.z_opp Zarith_shim.z_one)

(** val ab_is_everlasting : abound -> bool **)

let ab_is_everlasting b =
  Zarith_shim.z_ltb (snd b) Zarith_shim.z_zero

(** val ab_aging : abound -> abound **)

let ab_aging b =
  (fst b),(if Zarith_shim.z_leb Zarith_shim.z_zero (snd b)
           then Zarith_shim.z_add (snd b) Zarith_shim.z_one
           else snd b)

(** val ab_age : abound -> Zarith_shim.z **)

let ab_age =
  snd

(** val ab_unify_age : abound -> abound -> abound **)

let ab_unify_age other b =
  (fst b),(Zarith_shim.z_min (snd other) (snd b))

(** val ab_lower_bound : bioracle -> abound -> abound -> abound option **)

let ab_lower_bound bo b1 b2 =
  match b_lower_bound bo (fst b1) (fst b2) with
  | Some b -> Some (b,(Zarith_shim.z_min (snd b1) (snd b2)))
  | None -> None

(** val ab_upper_bound : bioracle -> abound -> abound -> abound option **)

let ab_upper_bound bo b1 b2 =
  match b_upper_bound bo (fst b1) (fst b2) with
  | Some b -> Some (b,(Zarith_shim.z_min (snd b1) (snd b2)))
  | None -> None

(** val ab_incr_or_const :
    oracle -> var_id -> Zarith_shim.z option -> abound -> abound option **)

let ab_incr_or_const o x i b =
  match mb_incr_or_const o x i (fst b) with
  | Some b' -> Some (b',(snd b))
  | None -> None

type 'm sgm = { sg_start : abound; sg_segs : ('m*abound) list; sg_pad : bit }

type 'a tb =
| TBTop
| TBBot
| TBVal of 'a

(** val ocons : 'a1 option -> 'a1 list -> 'a1 list **)

let ocons x l =
  match x with
  | Some a -> a::l
  | None -> l

(** val seg_single : bit -> mbound -> mbound -> 'a1 -> 'a1 sgm **)

let seg_single pad l u v =
  { sg_start = (ab_birth l); sg_segs = ((v,(ab_birth u))::[]); sg_pad = pad }

(** val seg_map : ('a1 -> 'a2) -> 'a1 sgm -> 'a2 sgm **)

let seg_map h s =
  { sg_start = s.sg_start; sg_segs =
    (map (fun x -> (h (fst x)),(snd x)) s.sg_segs); sg_pad = s.sg_pad }

(** val segs_included :
    ('a1 -> 'a1 -> bool) -> ('a1*abound) list -> ('a1*abound) list -> bool **)

let rec segs_included inc s1 s2 =
  match s1 with
  | [] -> (match s2 with
           | [] -> true
           | _::_ -> false)
  | x1::q1 ->
    (match s2 with
     | [] -> false
     | x2::q2 ->
       (&&)
         ((&&) (inc (fst x1) (fst x2))
           (b_eq o_top (fst (snd x1)) (fst (snd x2))))
         (segs_included inc q1 q2))

(** val seg_is_included :
    ('a1 -> 'a1 -> bool) -> 'a1 sgm -> 'a1 sgm -> bool **)

let seg_is_included inc s1 s2 =
  (&&)
    ((&&) (b_eq o_top (fst s1.sg_start) (fst s2.sg_start))
      (bit_is_included s1.sg_pad s2.sg_pad))
    (segs_included inc s1.sg_segs s2.sg_segs)

(** val opt_red : ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 -> 'a1 option **)

let opt_red red acc x =
  match acc with
  | Some a -> Some (red a x)
  | None -> Some x

(** val seg_read_segs :
    oracle -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> mbound -> mbound ->
    mbound -> 'a2 option -> ('a1*abound) list -> mbound*'a2 option **)

let rec seg_read_segs o mp red lindex uindex l acc = function
| [] -> l,acc
| x::t ->
  seg_read_segs o mp red lindex uindex (fst (snd x))
    (if (||) (b_gt o l uindex) (b_le o (fst (snd x)) lindex)
     then acc
     else opt_red red acc (mp (fst x)))
    t

(** val seg_read :
    oracle -> (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 sgm
    -> mbound -> mbound -> 'a2 option **)

let seg_read o ofr mp red s lindex uindex =
  let acc0 =
    if b_le o (fst s.sg_start) lindex then None else Some (mp (ofr s.sg_pad))
  in
  let r = seg_read_segs o mp red lindex uindex (fst s.sg_start) acc0 s.sg_segs
  in
  if b_gt o (fst r) uindex
  then snd r
  else opt_red red (snd r) (mp (ofr s.sg_pad))

(** val seg_read_any :
    (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 sgm -> 'a2 **)

let seg_read_any ofr mp red s =
  fold_left (fun acc x -> red acc (mp (fst x))) s.sg_segs (mp (ofr s.sg_pad))

(** val absorb_age : oracle -> abound -> ('a1*abound) list -> abound **)

let rec absorb_age o u = function
| [] -> u
| x::t' ->
  if b_eq o (fst u) (fst (snd x))
  then absorb_age o (ab_unify_age (snd x) u) t'
  else u

(** val res_aux :
    oracle -> abound -> ('a1*abound) list -> ('a1*abound) list **)

let rec res_aux o l = function
| [] -> []
| x::t ->
  if b_eq o (fst l) (fst (snd x))
  then res_aux o l t
  else ((fst x),(absorb_age o (snd x) t))::(res_aux o (snd x) t)

(** val seg_remove_empty : oracle -> 'a1 sgm -> 'a1 sgm **)

let seg_remove_empty o s =
  { sg_start = s.sg_start; sg_segs = (res_aux o s.sg_start s.sg_segs);
    sg_pad = s.sg_pad }

(** val smash2 :
    oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) -> ('a1*abound) ->
    ('a1*abound) option **)

let smash2 o sm l s1 s2 =
  if b_ge o (fst l) (fst (snd s1))
  then if b_ge o (fst (snd s1)) (fst (snd s2)) then None else Some s2
  else if b_ge o (fst (snd s1)) (fst (snd s2))
       then Some ((fst s1),(snd s2))
       else Some ((sm (fst s1) (fst s2)),(snd s2))

(** val smash_head :
    oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) list ->
    ('a1*abound) list option **)

let smash_head o sm l = function
| [] -> None
| s1::l0 ->
  (match l0 with
   | [] -> None
   | s2::tail -> Some (ocons (smash2 o sm l s1 s2) tail))

(** val smash_all_aux :
    oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) option ->
    ('a1*abound) list -> 'a1 option*abound **)

let rec smash_all_aux o sm l cur = function
| [] -> (match cur with
         | Some c -> (Some (fst c)),(snd c)
         | None -> None,l)
| s::q ->
  (match cur with
   | Some c -> smash_all_aux o sm l (smash2 o sm l c s) q
   | None -> smash_all_aux o sm l (Some s) q)

(** val smash_all :
    oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) list -> 'a1
    option*abound **)

let smash_all o sm l segs =
  smash_all_aux o sm l None segs

(** val bjoin :
    ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 option -> 'a1 option **)

let bjoin f a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (f x y)
               | None -> Some x)
  | None -> b

(** val find_emerge :
    oracle -> oracle -> abound -> abound -> abound option **)

let find_emerge o_self o_other l u =
  match find (fun b -> b_eq o_other (fst l) b)
          (b_equivalent_bounds o_self (fst u)) with
  | Some b -> Some (b,(snd u))
  | None -> None

(** val emerge_one :
    oracle -> oracle -> abound -> ('a1*abound) list ->
    (('a1*abound)*('a1*abound) list) option **)

let emerge_one o_self o_other l = function
| [] -> None
| x::t ->
  (match find_emerge o_self o_other l (snd x) with
   | Some u -> Some (((fst x),u),t)
   | None -> None)

type 'm emerge =
| ELeft of 'm * abound * ('m*abound) list
| ERight of 'm * abound * ('m*abound) list
| ENone

(** val emerging :
    bioracle -> abound -> ('a1*abound) list -> ('a1*abound) list -> 'a1 emerge **)

let emerging bo l s1 s2 =
  match emerge_one (bo SLeft) (bo SRight) l s1 with
  | Some x ->
    (match emerge_one (bo SRight) (bo SLeft) l s2 with
     | Some _ -> ENone
     | None -> ELeft ((fst (fst x)), (snd (fst x)), (snd x)))
  | None ->
    (match emerge_one (bo SRight) (bo SLeft) l s2 with
     | Some y -> ERight ((fst (fst y)), (snd (fst y)), (snd y))
     | None -> ENone)

type uchoice =
| UUse1
| UUse2
| UMergeR
| UMergeL
| UMergeLR

(** val unify_choice : bcmp -> bcmp -> bool -> bool -> uchoice **)

let unify_choice cl cr ev1 ev2 =
  match cr with
  | CEqual -> UUse1
  | _ ->
    (match cl with
     | CEqual -> UUse2
     | _ ->
       if (&&) ev1 (negb ev2)
       then UMergeR
       else if (&&) ev2 (negb ev1)
            then UMergeL
            else (match cl with
                  | CEqual -> UMergeLR
                  | CGreater ->
                    (match cr with
                     | CEqual -> UMergeLR
                     | CLower -> UMergeLR
                     | CLowerOrEqual -> UMergeLR
                     | _ -> UMergeR)
                  | CGreaterOrEqual ->
                    (match cr with
                     | CEqual -> UMergeLR
                     | CLower -> UMergeLR
                     | CLowerOrEqual -> UMergeLR
                     | _ -> UMergeR)
                  | _ ->
                    (match cr with
                     | CLower -> UMergeL
                     | CLowerOrEqual -> UMergeL
                     | _ -> UMergeLR)))

(** val uend_w :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> bit -> abound -> ('a1
    option*abound) -> 'a1 option **)

let uend_w o sm ofr p u r =
  if b_eq o (fst u) (fst (snd r))
  then fst r
  else bjoin sm (Some (ofr p)) (fst r)

(** val unify_end :
    bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 ->
    'a1) -> bit -> bit -> abound -> ('a1*abound) list -> ('a1*abound) list ->
    ('a1*abound) list -> ('a1*abound) list option **)

let unify_end bo sm ofr f p1 p2 l s1 s2 acc =
  let r1 = smash_all (bo SLeft) (sm SLeft) l s1 in
  let r2 = smash_all (bo SRight) (sm SRight) l s2 in
  (match ab_upper_bound bo (snd r1) (snd r2) with
   | Some u ->
     Some
       (ocons
         (option_map (fun w -> w,u)
           (bjoin f (uend_w (bo SLeft) (sm SLeft) ofr p1 u r1)
             (uend_w (bo SRight) (sm SRight) ofr p2 u r2)))
         acc)
   | None -> None)

(** val unify_aux :
    int -> bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 ->
    'a1 -> 'a1) -> bit -> bit -> abound -> ('a1*abound) list -> ('a1*abound)
    list -> ('a1*abound) list -> ('a1*abound) list option **)

let rec unify_aux fuel bo sm ofr f p1 p2 l s1 s2 acc =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun n0 ->
    match emerging bo l s1 s2 with
    | ELeft (v, u, t) ->
      if b_eq (bo SLeft) (fst l) (fst u)
      then unify_aux n0 bo sm ofr f p1 p2 l t s2 acc
      else unify_aux n0 bo sm ofr f p1 p2 u t s2 ((v,u)::acc)
    | ERight (v, u, t) ->
      if b_eq (bo SRight) (fst l) (fst u)
      then unify_aux n0 bo sm ofr f p1 p2 l s1 t acc
      else unify_aux n0 bo sm ofr f p1 p2 u s1 t ((v,u)::acc)
    | ENone ->
      (match s1 with
       | [] ->
         (match s2 with
          | [] -> Some acc
          | _::_ -> unify_end bo sm ofr f p1 p2 l s1 s2 acc)
       | x1::t1 ->
         (match s2 with
          | [] -> unify_end bo sm ofr f p1 p2 l s1 s2 acc
          | x2::t2 ->
            (match unify_choice
                     (b_cmp (bo SLeft) (fst (snd x1)) (fst (snd x2)))
                     (b_cmp (bo SRight) (fst (snd x1)) (fst (snd x2)))
                     (ab_is_everlasting (snd x1)) (ab_is_everlasting (snd x2)) with
             | UUse1 ->
               unify_aux n0 bo sm ofr f p1 p2 (snd x1) t1 t2
                 (((f (fst x1) (fst x2)),(snd x1))::acc)
             | UUse2 ->
               unify_aux n0 bo sm ofr f p1 p2 (snd x2) t1 t2
                 (((f (fst x1) (fst x2)),(snd x2))::acc)
             | UMergeR ->
               (match smash_head (bo SRight) (sm SRight) l s2 with
                | Some s2' -> unify_aux n0 bo sm ofr f p1 p2 l s1 s2' acc
                | None -> unify_end bo sm ofr f p1 p2 l s1 s2 acc)
             | UMergeL ->
               (match smash_head (bo SLeft) (sm SLeft) l s1 with
                | Some s1' -> unify_aux n0 bo sm ofr f p1 p2 l s1' s2 acc
                | None -> unify_end bo sm ofr f p1 p2 l s1 s2 acc)
             | UMergeLR ->
               (match smash_head (bo SLeft) (sm SLeft) l s1 with
                | Some s1' ->
                  (match smash_head (bo SRight) (sm SRight) l s2 with
                   | Some s2' -> unify_aux n0 bo sm ofr f p1 p2 l s1' s2' acc
                   | None -> unify_end bo sm ofr f p1 p2 l s1 s2 acc)
                | None -> unify_end bo sm ofr f p1 p2 l s1 s2 acc)))))
    fuel

(** val seg_unify :
    bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 ->
    'a1) -> 'a1 sgm -> 'a1 sgm -> 'a1 sgm option **)

let seg_unify bo sm ofr f m1 m2 =
  let n1 = seg_remove_empty (bo SLeft) m1 in
  let n2 = seg_remove_empty (bo SRight) m2 in
  (match ab_lower_bound bo n1.sg_start n2.sg_start with
   | Some start ->
     let s1 =
       if b_eq (bo SLeft) (fst start) (fst n1.sg_start)
       then n1.sg_segs
       else ((ofr n1.sg_pad),n1.sg_start)::n1.sg_segs
     in
     let s2 =
       if b_eq (bo SRight) (fst start) (fst n2.sg_start)
       then n2.sg_segs
       else ((ofr n2.sg_pad),n2.sg_start)::n2.sg_segs
     in
     (match unify_aux (Stdlib.succ ((+) (length s1) (length s2))) bo sm ofr f
              n1.sg_pad n2.sg_pad start s1 s2 [] with
      | Some racc ->
        Some { sg_start = start; sg_segs = (rev racc); sg_pad =
          (bit_join n1.sg_pad n2.sg_pad) }
      | None -> None)
   | None -> None)

(** val upd_end :
    oracle -> ('a1 -> 'a1 option) -> bool -> abound -> abound -> abound -> 'a1
    -> abound -> ('a1*abound) list -> (abound*('a1*abound) list) tb **)

let upd_end o f same lindex uindex l v u tail =
  match f v with
  | Some nv ->
    TBVal
      ((if b_ge o (fst l) (fst lindex) then lindex else l),(app
                                                             (if b_ge o
                                                                   (fst l)
                                                                   (fst
                                                                    lindex)
                                                              then []
                                                              else (v,lindex)::[])
                                                             (app
                                                               (if same
                                                                then []
                                                                else 
                                                                  (nv,uindex)::[])
                                                               (app
                                                                 (if 
                                                                    b_ge o
                                                                    (fst
                                                                    uindex)
                                                                    (fst u)
                                                                  then []
                                                                  else 
                                                                    (v,u)::[])
                                                                 tail))))
  | None -> TBBot

(** val upd_over :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) ->
    bool -> bit -> abound -> abound -> abound -> 'a1 -> abound -> ('a1*abound)
    list -> (abound*('a1*abound) list) tb **)

let rec upd_over o sm ofr f same pad lindex uindex l v u s =
  if b_le o (fst uindex) (fst u)
  then upd_end o f same lindex uindex l v u s
  else (match s with
        | [] ->
          (match ab_upper_bound (fun _ -> o) u uindex with
           | Some u' ->
             upd_end o f same lindex uindex l (sm v (ofr pad)) u' []
           | None -> TBTop)
        | x::t ->
          upd_over o sm ofr f same pad lindex uindex l (sm v (fst x)) 
            (snd x) t)

(** val upd_below :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) ->
    bool -> bit -> abound -> abound -> abound -> ('a1*abound) list ->
    (abound*('a1*abound) list) tb **)

let rec upd_below o sm ofr f same pad lindex uindex l = function
| [] -> upd_end o f same lindex uindex l (ofr pad) uindex []
| x::t' ->
  if b_ge o (fst lindex) (fst (snd x))
  then (match upd_below o sm ofr f same pad lindex uindex (snd x) t' with
        | TBVal p -> TBVal (l,(((fst x),(fst p))::(snd p)))
        | x0 -> x0)
  else upd_over o sm ofr f same pad lindex uindex l (fst x) (snd x) t'

(** val seg_update_core :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) ->
    bool -> abound -> abound -> 'a1 sgm -> 'a1 sgm tb **)

let seg_update_core o sm ofr f same lindex uindex m =
  match if b_ge o (fst lindex) (fst m.sg_start)
        then upd_below o sm ofr f same m.sg_pad lindex uindex m.sg_start
               m.sg_segs
        else (match ab_lower_bound (fun _ -> o) lindex m.sg_start with
              | Some l' ->
                upd_over o sm ofr f same m.sg_pad lindex uindex l'
                  (ofr m.sg_pad) m.sg_start m.sg_segs
              | None -> TBTop) with
  | TBTop -> TBTop
  | TBBot -> TBBot
  | TBVal p ->
    TBVal { sg_start = (fst p); sg_segs = (snd p); sg_pad = m.sg_pad }

(** val segs_aging : ('a1*abound) list -> ('a1*abound) list **)

let rec segs_aging = function
| [] -> []
| x::t ->
  (match t with
   | [] -> x::[]
   | _::_ -> ((fst x),(ab_aging (snd x)))::(segs_aging t))

(** val seg_aging : 'a1 sgm -> 'a1 sgm **)

let seg_aging m =
  { sg_start = m.sg_start; sg_segs = (segs_aging m.sg_segs); sg_pad =
    m.sg_pad }

(** val seg_age_aux :
    Zarith_shim.z -> ('a1*abound) list -> Zarith_shim.z option **)

let rec seg_age_aux acc = function
| [] -> None
| x::t' ->
  (match t' with
   | [] -> Some acc
   | _::_ -> seg_age_aux (Zarith_shim.z_max acc (ab_age (snd x))) t')

(** val seg_age : ('a1*abound) list -> Zarith_shim.z option **)

let seg_age = function
| [] -> None
| x::t -> seg_age_aux (ab_age (snd x)) t

(** val rem_eld :
    int -> oracle -> ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> abound ->
    ('a1*abound) list -> ('a1*abound) list **)

let rec rem_eld n0 o sm limit l segs =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> segs)
    (fun n' ->
    match segs with
    | [] -> segs
    | x::t ->
      (match t with
       | [] -> segs
       | _::_ ->
         if Zarith_shim.z_leb limit (ab_age (snd x))
         then (match smash_head o sm l segs with
               | Some s' -> rem_eld n' o sm limit l s'
               | None -> segs)
         else x::(rem_eld n' o sm limit (snd x) t)))
    n0

(** val limit_aux :
    int -> oracle -> ('a1 -> 'a1 -> 'a1) -> int -> abound -> ('a1*abound) list
    -> ('a1*abound) list **)

let rec limit_aux n0 o sm limit start segs =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> segs)
    (fun n' ->
    if Nat.leb (length segs) limit
    then segs
    else (match seg_age segs with
          | Some oldest ->
            if Zarith_shim.z_ltb Zarith_shim.z_zero oldest
            then limit_aux n' o sm limit start
                   (rem_eld (length segs) o sm oldest start segs)
            else segs
          | None -> segs))
    n0

(** val seg_limit_size :
    oracle -> ('a1 -> 'a1 -> 'a1) -> int -> 'a1 sgm -> 'a1 sgm **)

let seg_limit_size o sm limit m =
  { sg_start = m.sg_start; sg_segs =
    (limit_aux (length m.sg_segs) o sm (Nat.max (Stdlib.succ 0) limit)
      m.sg_start m.sg_segs);
    sg_pad = m.sg_pad }

(** val seg_update :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> int -> ('a1 -> 'a1
    option) -> bool -> 'a1 sgm -> mbound -> mbound -> 'a1 sgm tb **)

let seg_update o sm ofr limit f same m lidx uidx =
  match seg_update_core o sm ofr f same
          (if same then ab_everlasting lidx else ab_birth lidx)
          (if same then ab_everlasting uidx else ab_birth uidx)
          (if same then m else seg_remove_empty o m) with
  | TBVal r -> TBVal (seg_limit_size o sm limit (seg_aging r))
  | x -> x

(** val seg_add_bounds :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> int -> mbound list -> 'a1
    sgm -> 'a1 sgm **)

let seg_add_bounds o sm ofr limit bounds m =
  fold_left (fun acc b ->
    match seg_update o sm ofr limit (fun x -> Some x) true acc b b with
    | TBVal m' -> m'
    | _ -> acc) bounds m

(** val segs_last_bound : abound -> ('a1*abound) list -> abound **)

let rec segs_last_bound l = function
| [] -> l
| x::q -> segs_last_bound (snd x) q

(** val seg_hull :
    oracle -> 'a1 sgm -> (Zarith_shim.z*Zarith_shim.z) option **)

let seg_hull o m =
  match m.sg_segs with
  | [] -> None
  | _::_ ->
    (match b_lo o (fst m.sg_start) with
     | Some a ->
       (match b_hi o (fst (segs_last_bound m.sg_start m.sg_segs)) with
        | Some b -> Some (a,b)
        | None -> None)
     | None -> None)

(** val ib_inner :
    (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> bit -> abound ->
    ('a1*abound) list -> ('a1*abound) -> ('a1*abound) list -> 'a1 sgm **)

let rec ib_inner inc sm p l acc cur = function
| [] -> { sg_start = l; sg_segs = (cur::acc); sg_pad = p }
| x::t ->
  (match inc (snd x) with
   | Some m' -> ib_inner inc sm p l (cur::acc) ((fst x),m') t
   | None -> ib_inner inc sm p l acc ((sm (fst cur) (fst x)),(snd cur)) t)

(** val ib_end :
    oracle -> (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1)
    -> ('a1 -> bit) -> bit -> abound -> ('a1*abound) list -> 'a1 sgm option **)

let rec ib_end o inc sm ofr rw p l = function
| [] -> None
| x::t ->
  (match inc (snd x) with
   | Some u' -> Some (ib_inner inc sm p l [] ((fst x),u') t)
   | None ->
     (match b_hi o (fst (snd x)) with
      | Some c ->
        Some
          (ib_inner inc sm p l [] ((sm (ofr p) (fst x)),(ab_birth (BConst c)))
            t)
      | None -> ib_end o inc sm ofr rw (bit_join p (rw (fst x))) l t))

(** val ib_start :
    oracle -> (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1)
    -> ('a1 -> bit) -> bit -> abound -> ('a1*abound) list -> 'a1 sgm option **)

let rec ib_start o inc sm ofr rw p l = function
| [] -> None
| x::t ->
  (match inc l with
   | Some l' -> ib_end o inc sm ofr rw p l' (rev (x::t))
   | None ->
     (match b_lo o (fst l) with
      | Some c ->
        ib_end o inc sm ofr rw p (ab_birth (BConst c))
          (rev (((sm (ofr p) (fst x)),(snd x))::t))
      | None -> ib_start o inc sm ofr rw (bit_join p (rw (fst x))) (snd x) t))

(** val seg_incr_bound :
    oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> bit) -> var_id ->
    Zarith_shim.z option -> 'a1 sgm -> 'a1 sgm option **)

let seg_incr_bound o sm ofr rw x i m =
  ib_start o (ab_incr_or_const o x i) sm ofr rw m.sg_pad m.sg_start
    (seg_remove_empty o m).sg_segs

type 'm strc = { st_pad : bit; st_flds : (field_id*'m) list }

(** val st_of_raw : bit -> 'a1 strc **)

let st_of_raw b =
  { st_pad = b; st_flds = [] }

(** val st_read : (bit -> 'a1) -> 'a1 strc -> field_id -> 'a1 **)

let st_read ofr s fi =
  match fld_find fi s.st_flds with
  | Some v -> v
  | None -> ofr s.st_pad

(** val st_update :
    (bit -> 'a1) -> ('a1 -> 'a1 option) -> 'a1 strc -> field_id -> 'a1 strc
    option **)

let st_update ofr fu s fi =
  match fu (st_read ofr s fi) with
  | Some v -> Some { st_pad = s.st_pad; st_flds = (fld_add fi v s.st_flds) }
  | None -> None

(** val st_is_included :
    ('a1 -> 'a1 -> bool) -> (bit -> 'a1) -> 'a1 strc -> 'a1 strc -> bool **)

let st_is_included inc ofr s1 s2 =
  (&&) (bit_is_included s1.st_pad s2.st_pad)
    (forallb (fun k -> inc (st_read ofr s1 k) (st_read ofr s2 k))
      (app (map fst s1.st_flds) (map fst s2.st_flds)))

(** val st_unify :
    (bit -> 'a1) -> ('a1 -> 'a1 -> 'a1) -> 'a1 strc -> 'a1 strc -> 'a1 strc **)

let st_unify ofr fu s1 s2 =
  { st_pad = (bit_join s1.st_pad s2.st_pad); st_flds =
    (app
      (map (fun kv -> (fst kv),(fu (snd kv) (st_read ofr s2 (fst kv))))
        s1.st_flds)
      (map (fun kv -> (fst kv),(fu (ofr s1.st_pad) (snd kv)))
        (filter (fun kv ->
          match fld_find (fst kv) s1.st_flds with
          | Some _ -> false
          | None -> true) s2.st_flds))) }

type 'm disj = (valuation*'m strc) list

(** val val_eqb : valuation -> valuation -> bool **)

let rec val_eqb a b =
  match a with
  | [] -> (match b with
           | [] -> true
           | _::_ -> false)
  | x::q1 ->
    (match b with
     | [] -> false
     | y::q2 ->
       (&&)
         ((&&) (Zarith_shim.z_eqb (fst x) (fst y))
           (Zarith_shim.z_eqb (snd x) (snd y)))
         (val_eqb q1 q2))

(** val dj_find : valuation -> 'a1 disj -> 'a1 strc option **)

let rec dj_find k = function
| [] -> None
| c::q -> if val_eqb (fst c) k then Some (snd c) else dj_find k q

(** val eval_key :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id -> 'a1 strc ->
    Zarith_shim.z option **)

let eval_key toint ofr key s =
  toint (st_read ofr s key)

(** val is_some : 'a1 option -> bool **)

let is_some = function
| Some _ -> true
| None -> false

(** val keys_candidates :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
    -> field_id list **)

let keys_candidates toint ofr fields s =
  filter (fun fi -> is_some (eval_key toint ofr fi s)) fields

(** val evaluate :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
    -> valuation **)

let rec evaluate toint ofr keys s =
  match keys with
  | [] -> []
  | fi::q ->
    (match eval_key toint ofr fi s with
     | Some v -> (fi,v)::(evaluate toint ofr q s)
     | None -> evaluate toint ofr q s)

(** val dj_keys : 'a1 disj -> field_id list **)

let dj_keys = function
| [] -> []
| c::_ -> map fst (fst c)

(** val key_add : field_id -> field_id list -> field_id list **)

let rec key_add fi keys = match keys with
| [] -> fi::[]
| k::q ->
  if Zarith_shim.z_eqb fi k
  then keys
  else if Zarith_shim.z_ltb fi k then fi::keys else k::(key_add fi q)

(** val key_remove : field_id -> field_id list -> field_id list **)

let key_remove fi keys =
  filter (fun k -> negb (Zarith_shim.z_eqb k fi)) keys

(** val key_inter : field_id list -> field_id list -> field_id list **)

let key_inter k1 k2 =
  filter (fun x -> zmem x k2) k1

(** val dj_insert :
    ('a1 strc -> 'a1 strc -> 'a1 strc) -> valuation -> 'a1 strc -> 'a1 disj ->
    'a1 disj **)

let rec dj_insert mg k s = function
| [] -> (k,s)::[]
| c::q ->
  if val_eqb (fst c) k
  then ((fst c),(mg s (snd c)))::q
  else c::(dj_insert mg k s q)

(** val dj_reevaluate :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
    'a1 strc) -> field_id list -> 'a1 disj -> 'a1 disj **)

let dj_reevaluate toint ofr mg keys d =
  fold_right (fun c acc ->
    dj_insert mg (evaluate toint ofr keys (snd c)) (snd c) acc) [] d

(** val dj_smash :
    ('a1 strc -> 'a1 strc -> 'a1 strc) -> 'a1 disj -> 'a1 strc **)

let dj_smash mg = function
| [] -> st_of_raw bit_top
| c::q -> fold_left (fun acc x -> mg (snd x) acc) q (snd c)

(** val dj_of_struct :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
    -> 'a1 disj **)

let dj_of_struct toint ofr fields s =
  ((evaluate toint ofr (keys_candidates toint ofr fields s) s),s)::[]

(** val dj_of_raw :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> bit ->
    'a1 disj **)

let dj_of_raw toint ofr fields b =
  dj_of_struct toint ofr fields (st_of_raw b)

(** val dj_is_included :
    ('a1 -> 'a1 -> bool) -> (bit -> 'a1) -> 'a1 disj -> 'a1 disj -> bool **)

let dj_is_included inc ofr d1 d2 =
  forallb (fun c ->
    match dj_find (fst c) d2 with
    | Some s2 -> st_is_included inc ofr (snd c) s2
    | None -> false) d1

(** val dj_unify :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
    'a1 strc) -> ('a1 strc -> 'a1 strc -> 'a1 strc) -> ('a1 -> 'a1 -> 'a1) ->
    'a1 disj -> 'a1 disj -> 'a1 disj **)

let dj_unify toint ofr mgl mgr fu d1 d2 =
  let keys = key_inter (dj_keys d1) (dj_keys d2) in
  let m1 = dj_reevaluate toint ofr mgl keys d1 in
  let m2 = dj_reevaluate toint ofr mgr keys d2 in
  app
    (map (fun c ->
      match dj_find (fst c) m2 with
      | Some s2 -> (fst c),(st_unify ofr fu (snd c) s2)
      | None -> c) m1)
    (filter (fun c -> negb (is_some (dj_find (fst c) m1))) m2)

(** val dj_read :
    (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 disj ->
    field_id -> 'a2 option **)

let dj_read ofr mp red d fi =
  fold_left (fun acc c -> opt_red red acc (mp (st_read ofr (snd c) fi))) d
    None

(** val dj_update :
    ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
    'a1 strc) -> ('a1 -> 'a1 option) -> 'a1 disj -> field_id -> 'a1 disj
    option **)

let dj_update toint ofr mg fu d fi =
  let d' =
    flat_map (fun c ->
      match st_update ofr fu (snd c) fi with
      | Some s -> ((fst c),s)::[]
      | None -> []) d
  in
  (match d' with
   | [] -> None
   | _::_ ->
     let is_key =
       forallb (fun c -> is_some (eval_key toint ofr fi (snd c))) d'
     in
     let old = dj_keys d' in
     if (||) is_key (zmem fi old)
     then Some
            (dj_reevaluate toint ofr mg
              (if is_key then key_add fi old else key_remove fi old) d')
     else Some d')

type cfg = { cfg_disj : bool; cfg_limit : int;
             cfg_keys : (comp_id -> field_id list) }

(** val of_strc : comp_id -> mem strc -> mem **)

let of_strc ci s =
  MStruct (ci, s.st_pad, s.st_flds)

(** val of_sgm : mtyp -> mem sgm -> mem **)

let of_sgm cell s =
  MArray (cell, s.sg_start, s.sg_segs, s.sg_pad)

(** val to_strc0 : mem -> mem strc **)

let to_strc0 m = match m with
| MStruct (_, pad, flds) -> { st_pad = pad; st_flds = flds }
| _ -> st_of_raw (raw m)

(** val to_d : (valuation*mem) list -> mem disj **)

let to_d cases =
  map (fun c -> (fst c),(to_strc0 (snd c))) cases

(** val of_d : comp_id -> mem disj -> (valuation*mem) list **)

let of_d ci d =
  map (fun c -> (fst c),(of_strc ci (snd c))) d

(** val collapse : mem -> mem -> mem **)

let collapse m1 m2 =
  MRaw (bit_join (raw m1) (raw m2))

(** val tm_top : mem **)

let tm_top =
  MRaw bit_top

(** val tm_is_top : mem -> bool **)

let tm_is_top = function
| MRaw b ->
  (match b with
   | BAny (bs, i) ->
     (match bs with
      | BasesTop -> (match i with
                     | SurelyInit -> false
                     | MaybeUninit -> true)
      | BasesSet _ -> false)
   | _ -> false)
| _ -> false

(** val of_value : mtyp -> mval -> mem **)

let of_value ty v =
  MScalar (v, ty)

(** val to_value : mtyp -> mem -> mval **)

let to_value ty m = match m with
| MScalar (v, t) -> if are_typ_compatible t ty then v else mv_of_bit (raw m)
| _ -> mv_of_bit (raw m)

(** val tm_toint : mem -> Zarith_shim.z option **)

let rec tm_toint = function
| MRaw b -> (match b with
             | BZero _ -> Some Zarith_shim.z_zero
             | _ -> None)
| MScalar (v, _) -> mv_to_integer v
| MUnion (_, _, m') -> tm_toint m'
| _ -> None

(** val mem_size : mem -> int **)

let rec mem_size = function
| MStruct (_, _, flds) ->
  Stdlib.succ (fold_right (fun kv acc -> (+) (mem_size (snd kv)) acc) 0 flds)
| MDisj (_, cases) ->
  Stdlib.succ (fold_right (fun c acc -> (+) (mem_size (snd c)) acc) 0 cases)
| MUnion (_, _, v) -> Stdlib.succ (mem_size v)
| MArray (_, _, segs, _) ->
  Stdlib.succ (fold_right (fun s acc -> (+) (mem_size (fst s)) acc) 0 segs)
| _ -> Stdlib.succ 0

(** val tm_weak_erase : bit -> mem -> mem **)

let rec tm_weak_erase b m = match m with
| MRaw b' -> MRaw (bit_join b' b)
| MScalar (v, ty) ->
  if bit_is_any b
  then MRaw (bit_join (mv_to_bit v) b)
  else MScalar ((mv_join (mv_of_bit b) v), ty)
| MStruct (ci, pad, flds) ->
  MStruct (ci, (bit_join b pad),
    (map (fun kv -> (fst kv),(tm_weak_erase b (snd kv))) flds))
| MDisj (ci, cases) ->
  (match cases with
   | [] -> MRaw b
   | _::_ ->
     MDisj (ci, (map (fun c -> (fst c),(tm_weak_erase b (snd c))) cases)))
| MUnion (fi, pad, v) -> MUnion (fi, (bit_join pad b), (tm_weak_erase b v))
| MArray (_, _, _, _) -> MRaw (bit_join (raw m) b)

(** val raw_to_array : oracle -> mem sgm -> bit -> mem sgm option **)

let raw_to_array o proto b =
  match seg_hull o proto with
  | Some lu ->
    if Zarith_shim.z_leb (fst lu) (snd lu)
    then Some (seg_single b (BConst (fst lu)) (BConst (snd lu)) (MRaw b))
    else None
  | None -> None

(** val u_arr :
    bioracle -> (side -> mem -> mem -> mem) -> (mem -> mem -> mem) -> mtyp ->
    mem sgm -> mem sgm -> mem -> mem **)

let u_arr bo sm rc cell a1 a2 fbk =
  match seg_unify bo sm (fun x -> MRaw x) rc a1 a2 with
  | Some r -> of_sgm cell r
  | None -> fbk

(** val u_struct :
    (mem -> mem -> mem) -> comp_id -> mem strc -> mem strc -> mem **)

let u_struct rc ci s1 s2 =
  of_strc ci (st_unify (fun x -> MRaw x) rc s1 s2)

(** val u_disj :
    (side -> mem -> mem -> mem) -> (mem -> mem -> mem) -> comp_id -> mem disj
    -> mem disj -> mem **)

let u_disj sm rc ci d1 d2 =
  MDisj (ci,
    (of_d ci
      (dj_unify tm_toint (fun x -> MRaw x)
        (st_unify (fun x -> MRaw x) (sm SLeft))
        (st_unify (fun x -> MRaw x) (sm SRight)) rc d1 d2)))

(** val unify_step :
    cfg -> bioracle -> (mval -> mval -> mval) -> (mem -> mem -> mem) -> (side
    -> mem -> mem -> mem) -> mem -> mem -> mem **)

let unify_step c bo fv rc sm m1 m2 =
  match m1 with
  | MRaw b1 ->
    (match m2 with
     | MRaw b2 -> MRaw (bit_join b1 b2)
     | MStruct (ci, pad, flds) ->
       u_struct rc ci (st_of_raw b1) { st_pad = pad; st_flds = flds }
     | MDisj (ci, cases) ->
       u_disj sm rc ci
         (dj_of_raw tm_toint (fun x -> MRaw x) (c.cfg_keys ci) b1)
         (to_d cases)
     | MArray (cell, st, sg, pd) ->
       (match raw_to_array (bo SRight) { sg_start = st; sg_segs = sg; sg_pad =
                pd } b1 with
        | Some a1 ->
          u_arr bo sm rc cell a1 { sg_start = st; sg_segs = sg; sg_pad = pd }
            (tm_weak_erase b1 m2)
        | None -> tm_weak_erase b1 m2)
     | _ -> tm_weak_erase b1 m2)
  | MScalar (v1, t1) ->
    (match m2 with
     | MRaw b2 -> tm_weak_erase b2 m1
     | MScalar (v2, t2) ->
       if are_typ_compatible t1 t2
       then MScalar ((fv v1 v2), t1)
       else collapse m1 m2
     | _ -> collapse m1 m2)
  | MStruct (ci1, pad1, flds1) ->
    (match m2 with
     | MRaw b2 ->
       u_struct rc ci1 { st_pad = pad1; st_flds = flds1 } (st_of_raw b2)
     | MStruct (ci2, pad2, flds2) ->
       if Zarith_shim.z_eqb ci1 ci2
       then u_struct rc ci1 { st_pad = pad1; st_flds = flds1 } { st_pad =
              pad2; st_flds = flds2 }
       else collapse m1 m2
     | _ -> collapse m1 m2)
  | MDisj (ci1, cases1) ->
    (match m2 with
     | MRaw b2 ->
       u_disj sm rc ci1 (to_d cases1)
         (dj_of_raw tm_toint (fun x -> MRaw x) (c.cfg_keys ci1) b2)
     | MDisj (ci2, cases2) ->
       if Zarith_shim.z_eqb ci1 ci2
       then u_disj sm rc ci1 (to_d cases1) (to_d cases2)
       else collapse m1 m2
     | _ -> collapse m1 m2)
  | MUnion (f1, p1, v1) ->
    (match m2 with
     | MRaw b2 -> tm_weak_erase b2 m1
     | MUnion (f2, p2, v2) ->
       if Zarith_shim.z_eqb f1 f2
       then MUnion (f1, (bit_join p1 p2), (rc v1 v2))
       else collapse m1 m2
     | _ -> collapse m1 m2)
  | MArray (c1, st1, sg1, pd1) ->
    (match m2 with
     | MRaw b2 ->
       (match raw_to_array (bo SLeft) { sg_start = st1; sg_segs = sg1;
                sg_pad = pd1 } b2 with
        | Some a2 ->
          u_arr bo sm rc c1 { sg_start = st1; sg_segs = sg1; sg_pad = pd1 } a2
            (tm_weak_erase b2 m1)
        | None -> tm_weak_erase b2 m1)
     | MArray (c2, st2, sg2, pd2) ->
       if are_typ_compatible c1 c2
       then u_arr bo sm rc c1 { sg_start = st1; sg_segs = sg1; sg_pad = pd1 }
              { sg_start = st2; sg_segs = sg2; sg_pad = pd2 } (collapse m1 m2)
       else collapse m1 m2
     | _ -> collapse m1 m2)

(** val tm_unify :
    int -> cfg -> bioracle -> (mval -> mval -> mval) -> mem -> mem -> mem **)

let rec tm_unify fuel c bo fv m1 m2 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> collapse m1 m2)
    (fun n0 ->
    unify_step c bo fv (tm_unify n0 c bo fv) (fun sd ->
      tm_unify n0 c (fun _ -> bo sd) mv_join) m1 m2)
    fuel

(** val tm_join : cfg -> bioracle -> mem -> mem -> mem **)

let tm_join c bo m1 m2 =
  tm_unify (Stdlib.succ ((+) (mem_size m1) (mem_size m2))) c bo mv_join m1 m2

(** val tm_widen :
    cfg -> bioracle -> Zarith_shim.z list -> mem -> mem -> mem **)

let tm_widen c bo hints m1 m2 =
  tm_unify (Stdlib.succ ((+) (mem_size m1) (mem_size m2))) c bo
    (mv_widen hints) m1 m2

(** val tm_smash : cfg -> oracle -> mem -> mem -> mem **)

let tm_smash c o m1 m2 =
  tm_join c (fun _ -> o) m1 m2

(** val tm_read :
    oracle -> (mtyp -> mem -> 'a1) -> ('a1 -> 'a1 -> 'a1) -> aoffset -> mem ->
    'a1 **)

let rec tm_read o mp red off m =
  match off with
  | ANoOffset ty -> mp ty m
  | AIndex (lo, hi, elem, sub) ->
    (match m with
     | MArray (cell, st, sg, pd) ->
       if are_typ_compatible cell elem
       then (match seg_read o (fun x -> MRaw x) (tm_read o mp red sub) red
                     { sg_start = st; sg_segs = sg; sg_pad = pd } lo hi with
             | Some r -> r
             | None ->
               seg_read_any (fun x -> MRaw x) (tm_read o mp red sub) red
                 { sg_start = st; sg_segs = sg; sg_pad = pd })
       else tm_read o mp red sub (MRaw (raw m))
     | _ -> tm_read o mp red sub (MRaw (raw m)))
  | AField (ci, is_struct, fi, sub) ->
    if is_struct
    then (match m with
          | MStruct (cj, pad, flds) ->
            if Zarith_shim.z_eqb cj ci
            then tm_read o mp red sub
                   (st_read (fun x -> MRaw x) { st_pad = pad; st_flds = flds }
                     fi)
            else tm_read o mp red sub (MRaw (raw m))
          | MDisj (cj, cases) ->
            (match if Zarith_shim.z_eqb cj ci
                   then dj_read (fun x -> MRaw x) (tm_read o mp red sub) red
                          (to_d cases) fi
                   else None with
             | Some r -> r
             | None -> tm_read o mp red sub (MRaw (raw m)))
          | _ -> tm_read o mp red sub (MRaw (raw m)))
    else (match m with
          | MUnion (fj, _, v) ->
            if Zarith_shim.z_eqb fj fi
            then tm_read o mp red sub v
            else tm_read o mp red sub (MRaw (raw m))
          | _ -> tm_read o mp red sub (MRaw (raw m)))

(** val tm_get : oracle -> mem -> aoffset -> mval **)

let tm_get o m off =
  tm_read o to_value mv_join off m

(** val tm_extract : cfg -> oracle -> mem -> aoffset -> mem **)

let tm_extract c o m off =
  tm_read o (fun _ x -> x) (tm_smash c o) off m

(** val fb : bit -> mem -> mem **)

let fb nb m =
  MRaw (bit_join (raw m) nb)

(** val mg_strc : cfg -> oracle -> mem strc -> mem strc -> mem strc **)

let mg_strc c o =
  st_unify (fun x -> MRaw x) (tm_smash c o)

(** val to_strc : cfg -> oracle -> comp_id -> mem -> mem strc **)

let to_strc c o ci m = match m with
| MStruct (cj, pad, flds) ->
  if Zarith_shim.z_eqb cj ci
  then { st_pad = pad; st_flds = flds }
  else st_of_raw (raw m)
| MDisj (cj, cases) ->
  if Zarith_shim.z_eqb cj ci
  then dj_smash (mg_strc c o) (to_d cases)
  else st_of_raw (raw m)
| _ -> st_of_raw (raw m)

(** val to_disj : cfg -> comp_id -> mem -> mem disj **)

let to_disj c ci m = match m with
| MStruct (cj, pad, flds) ->
  if Zarith_shim.z_eqb cj ci
  then dj_of_struct tm_toint (fun x -> MRaw x) (c.cfg_keys ci) { st_pad = pad;
         st_flds = flds }
  else dj_of_raw tm_toint (fun x -> MRaw x) (c.cfg_keys ci) (raw m)
| MDisj (cj, cases) ->
  if Zarith_shim.z_eqb cj ci
  then to_d cases
  else dj_of_raw tm_toint (fun x -> MRaw x) (c.cfg_keys ci) (raw m)
| _ -> dj_of_raw tm_toint (fun x -> MRaw x) (c.cfg_keys ci) (raw m)

(** val un_old : field_id -> mem -> bit*mem **)

let un_old fi m = match m with
| MUnion (fj, pad, v) ->
  if Zarith_shim.z_eqb fj fi then pad,v else (raw m),(MRaw (raw m))
| _ -> (raw m),(MRaw (raw m))

(** val upd_fresh :
    (mem -> mem option) -> mbound -> mbound -> mtyp -> mem -> mem option **)

let upd_fresh fu lo hi elem m =
  match fu (MRaw (raw m)) with
  | Some nv -> Some (of_sgm elem (seg_single (raw m) lo (mb_succ hi) nv))
  | None -> None

(** val upd_arr :
    cfg -> oracle -> bit -> (mem -> mem option) -> mbound -> mbound -> mtyp ->
    mem sgm -> mem -> mem option **)

let upd_arr c o nb fu lo hi cell a m =
  match seg_update o (tm_smash c o) (fun x -> MRaw x) c.cfg_limit fu false a
          lo (mb_succ hi) with
  | TBTop -> Some (fb nb m)
  | TBBot -> None
  | TBVal r -> Some (of_sgm cell r)

(** val tm_update :
    cfg -> oracle -> (bool -> mtyp -> mem -> mem option) -> bit -> bool ->
    aoffset -> mem -> mem option **)

let rec tm_update c o f nb weak off m =
  match off with
  | ANoOffset ty -> f weak ty m
  | AIndex (lo, hi, elem, sub) ->
    (match m with
     | MArray (cell, st, sg, pd) ->
       if are_typ_compatible cell elem
       then upd_arr c o nb (tm_update c o f nb weak sub) lo hi cell
              { sg_start = st; sg_segs = sg; sg_pad = pd } m
       else upd_fresh (tm_update c o f nb weak sub) lo hi elem m
     | _ -> upd_fresh (tm_update c o f nb weak sub) lo hi elem m)
  | AField (ci, is_struct, fi, sub) ->
    if is_struct
    then if c.cfg_disj
         then (match dj_update tm_toint (fun x -> MRaw x) (mg_strc c o)
                       (tm_update c o f nb weak sub) (to_disj c ci m) fi with
               | Some d -> Some (MDisj (ci, (of_d ci d)))
               | None -> None)
         else (match st_update (fun x -> MRaw x) (tm_update c o f nb weak sub)
                       (to_strc c o ci m) fi with
               | Some s -> Some (of_strc ci s)
               | None -> None)
    else (match tm_update c o f nb weak sub (snd (un_old fi m)) with
          | Some v -> Some (MUnion (fi, (fst (un_old fi m)), v))
          | None -> None)

(** val tm_set :
    cfg -> oracle -> bool -> mem -> aoffset -> mval -> mem option **)

let tm_set c o weak m off nv =
  tm_update c o (fun w ty x -> Some
    (of_value ty (if w then mv_join (to_value ty x) nv else nv)))
    (mv_to_bit nv) weak off m

(** val tm_erase :
    cfg -> oracle -> bool -> mem -> aoffset -> bit -> mem option **)

let tm_erase c o weak m off b =
  tm_update c o (fun w _ x -> Some (if w then tm_weak_erase b x else MRaw b))
    b weak off m

(** val tm_overwrite :
    cfg -> oracle -> bool -> mem -> aoffset -> mem -> mem option **)

let tm_overwrite c o weak dst off src =
  tm_update c o (fun w _ x -> Some (if w then tm_smash c o x src else src))
    (raw src) weak off dst

(** val tm_reinforce :
    cfg -> oracle -> (mval -> mval option) -> mem -> aoffset -> mem option **)

let tm_reinforce c o red m off =
  tm_update c o (fun w ty x ->
    if w then Some x else option_map (of_value ty) (red (to_value ty x)))
    bit_top false off m

(** val add_bounds : cfg -> oracle -> mtyp -> mbound list -> mem -> mem **)

let add_bounds c o ty bounds x = match x with
| MRaw b ->
  (match bounds with
   | [] -> x
   | l::l0 ->
     (match l0 with
      | [] -> x
      | u::rest ->
        if b_le o l u
        then of_sgm ty
               (seg_add_bounds o (tm_smash c o) (fun x0 -> MRaw x0)
                 c.cfg_limit rest (seg_single b l u x))
        else x))
| MArray (cell, st, sg, pd) ->
  of_sgm cell
    (seg_add_bounds o (tm_smash c o) (fun x0 -> MRaw x0) c.cfg_limit bounds
      { sg_start = st; sg_segs = sg; sg_pad = pd })
| _ -> x

(** val tm_segmentation_hint :
    cfg -> oracle -> mem -> aoffset -> mbound list -> mem option **)

let tm_segmentation_hint c o m off bounds =
  tm_update c o (fun _ ty x -> Some (add_bounds c o ty bounds x)) bit_top true
    off m

(** val is_mstruct : mem -> bool **)

let is_mstruct = function
| MStruct (_, _, _) -> true
| _ -> false

(** val tm_incl : int -> mem -> mem -> bool **)

let rec tm_incl fuel m1 m2 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> false)
    (fun n0 ->
    match m2 with
    | MRaw r -> bit_is_included (raw m1) r
    | MScalar (v2, t2) ->
      (match m1 with
       | MScalar (v1, t1) ->
         (&&) (are_typ_compatible t1 t2) (mv_is_included v1 v2)
       | _ -> false)
    | MStruct (c2, p2, f2) ->
      (match m1 with
       | MStruct (c1, p1, f1) ->
         (&&) (Zarith_shim.z_eqb c1 c2)
           (st_is_included (tm_incl n0) (fun x -> MRaw x) { st_pad = p1;
             st_flds = f1 } { st_pad = p2; st_flds = f2 })
       | _ -> false)
    | MDisj (c2, cs2) ->
      (match m1 with
       | MDisj (c1, cs1) ->
         (&&)
           ((&&) (Zarith_shim.z_eqb c1 c2)
             (forallb (fun c -> is_mstruct (snd c)) cs2))
           (dj_is_included (tm_incl n0) (fun x -> MRaw x) (to_d cs1)
             (to_d cs2))
       | _ -> false)
    | MUnion (f2, p2, v2) ->
      (match m1 with
       | MUnion (f1, p1, v1) ->
         (&&) ((&&) (Zarith_shim.z_eqb f1 f2) (bit_is_included p1 p2))
           (tm_incl n0 v1 v2)
       | _ -> false)
    | MArray (c2, s2, g2, d2) ->
      (match m1 with
       | MArray (c1, s1, g1, d1) ->
         (&&) (are_typ_compatible c1 c2)
           (seg_is_included (tm_incl n0) { sg_start = s1; sg_segs = g1;
             sg_pad = d1 } { sg_start = s2; sg_segs = g2; sg_pad = d2 })
       | _ -> false))
    fuel

(** val tm_is_included : mem -> mem -> bool **)

let tm_is_included m1 m2 =
  tm_incl (Stdlib.succ ((+) (mem_size m1) (mem_size m2))) m1 m2

(** val tm_incr :
    int -> cfg -> oracle -> var_id -> Zarith_shim.z option -> mem -> mem **)

let rec tm_incr fuel c o x i m =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> MRaw (raw m))
    (fun n0 ->
    match m with
    | MStruct (ci, pad, flds) ->
      MStruct (ci, pad,
        (map (fun kv -> (fst kv),(tm_incr n0 c o x i (snd kv))) flds))
    | MDisj (ci, cases) ->
      MDisj (ci, (map (fun k -> (fst k),(tm_incr n0 c o x i (snd k))) cases))
    | MUnion (fi, pad, v) -> MUnion (fi, pad, (tm_incr n0 c o x i v))
    | MArray (cell, st, sg, pd) ->
      (match seg_incr_bound o (tm_smash c o) (fun x0 -> MRaw x0) raw x i
               { sg_start = st; sg_segs = sg; sg_pad = pd } with
       | Some r -> of_sgm cell (seg_map (tm_incr n0 c o x i) r)
       | None -> MRaw (raw m))
    | _ -> m)
    fuel

(** val tm_incr_bound :
    cfg -> oracle -> var_id -> Zarith_shim.z option -> mem -> mem **)

let tm_incr_bound c o x i m =
  tm_incr (mem_size m) c o x i m

(** val api_mv_top : mval **)

let api_mv_top =
  mv_top

(** val api_mv_of_int : Zarith_shim.z -> mval **)

let api_mv_of_int =
  mv_of_int

(** val api_mv_of_itv : itv -> mval **)

let api_mv_of_itv =
  mv_of_itv

(** val api_mv_of_bit : bit -> mval **)

let api_mv_of_bit =
  mv_of_bit

(** val api_mv_to_bit : mval -> bit **)

let api_mv_to_bit =
  mv_to_bit

(** val api_mv_to_integer : mval -> Zarith_shim.z option **)

let api_mv_to_integer =
  mv_to_integer

(** val api_mv_is_initialized : mval -> bool **)

let api_mv_is_initialized =
  mv_is_initialized

(** val api_mv_join : mval -> mval -> mval **)

let api_mv_join =
  mv_join

(** val api_mv_narrow : mval -> mval -> mval option **)

let api_mv_narrow =
  mv_narrow

(** val api_mk_cfg : bool -> int -> (comp_id -> field_id list) -> cfg **)

let api_mk_cfg x x0 x1 =
  { cfg_disj = x; cfg_limit = x0; cfg_keys = x1 }

(** val encode_key : Zarith_shim.z -> Zarith_shim.z **)

let encode_key k =
  if Zarith_shim.z_leb Zarith_shim.z_zero k
  then Zarith_shim.z_double k
  else Zarith_shim.z_sub (Zarith_shim.z_opp (Zarith_shim.z_double k))
         Zarith_shim.z_one

(** val mask_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let mask_prefix u b =
  Zarith_shim.z_shiftl
    (Zarith_shim.z_shiftr u (Zarith_shim.z_add b Zarith_shim.z_one))
    (Zarith_shim.z_add b Zarith_shim.z_one)

(** val match_prefix :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let match_prefix u p b =
  Zarith_shim.z_eqb (mask_prefix u b) p

(** val branch_bit : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let branch_bit p1 p2 =
  Zarith_shim.z_log2 (Zarith_shim.z_lxor p1 p2)

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

(** val pt_find_aux :
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 option **)

let rec pt_find_aux k u = function
| Empty -> None
| Leaf (k', v) -> if Zarith_shim.z_eqb k k' then Some v else None
| Branch (_, b, l, r) ->
  if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
       u b
  then pt_find_aux k u r
  else pt_find_aux k u l

(** val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option **)

let pt_find k t =
  pt_find_aux k (encode_key k) t

(** val pt_mem : Zarith_shim.z -> 'a1 ptree -> bool **)

let pt_mem k t =
  match pt_find k t with
  | Some _ -> true
  | None -> false

(** val pt_empty : 'a1 ptree **)

let pt_empty =
  Empty

(** val pt_is_empty : 'a1 ptree -> bool **)

let pt_is_empty = function
| Empty -> true
| _ -> false

(** val mk_branch_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
    'a1 ptree -> 'a1 ptree **)

let mk_branch_hc intern p b l r =
  match l with
  | Empty -> r
  | _ -> (match r with
          | Empty -> l
          | _ -> intern (Branch (p, b, l, r)))

(** val join_ne_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
    'a1 ptree -> 'a1 ptree **)

let join_ne_hc intern p1 t1 p2 t2 =
  let b = branch_bit p1 p2 in
  let p = mask_prefix p1 b in
  if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
       p1 b
  then intern (Branch (p, b, t2, t1))
  else intern (Branch (p, b, t1, t2))

(** val join_opt_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
    'a1 ptree -> 'a1 ptree **)

let join_opt_hc intern p1 t1 p2 t2 =
  match t1 with
  | Empty -> t2
  | _ -> (match t2 with
          | Empty -> t1
          | _ -> join_ne_hc intern p1 t1 p2 t2)

(** val pt_add_aux :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
    ptree -> 'a1 ptree **)

let rec pt_add_aux intern k u v t = match t with
| Empty -> intern (Leaf (k, v))
| Leaf (k', _) ->
  if Zarith_shim.z_eqb k k'
  then intern (Leaf (k, v))
  else join_ne_hc intern u (intern (Leaf (k, v))) (encode_key k') t
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then intern (Branch (p, b, l, (pt_add_aux intern k u v r)))
       else intern (Branch (p, b, (pt_add_aux intern k u v l), r))
  else join_ne_hc intern u (intern (Leaf (k, v))) p t

(** val pt_add_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree **)

let pt_add_hc intern k v t =
  pt_add_aux intern k (encode_key k) v t

(** val pt_remove_aux :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
    'a1 ptree **)

let rec pt_remove_aux intern k u t = match t with
| Empty -> Empty
| Leaf (k', _) -> if Zarith_shim.z_eqb k k' then Empty else t
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then mk_branch_hc intern p b l (pt_remove_aux intern k u r)
       else mk_branch_hc intern p b (pt_remove_aux intern k u l) r
  else t

(** val pt_remove_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree **)

let pt_remove_hc intern k t =
  pt_remove_aux intern k (encode_key k) t

(** val pt_filter_map_hc :
    ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
    ptree -> 'a2 ptree **)

let rec pt_filter_map_hc intern f = function
| Empty -> Empty
| Leaf (k, v) ->
  (match f k v with
   | Some w -> intern (Leaf (k, w))
   | None -> Empty)
| Branch (p, b, l, r) ->
  mk_branch_hc intern p b (pt_filter_map_hc intern f l)
    (pt_filter_map_hc intern f r)

(** val pt_fold :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2 **)

let rec pt_fold f t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> f k v acc
  | Branch (_, _, l, r) -> pt_fold f r (pt_fold f l acc)

(** val pt_cardinal : 'a1 ptree -> int **)

let rec pt_cardinal = function
| Empty -> 0
| Leaf (_, _) -> Stdlib.succ 0
| Branch (_, _, l, r) -> (+) (pt_cardinal l) (pt_cardinal r)

(** val pt_to_list_acc :
    'a1 ptree -> (Zarith_shim.z*'a1) list -> (Zarith_shim.z*'a1) list **)

let rec pt_to_list_acc t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> (k,v)::acc
  | Branch (_, _, l, r) -> pt_to_list_acc l (pt_to_list_acc r acc)

(** val pt_to_list : 'a1 ptree -> (Zarith_shim.z*'a1) list **)

let pt_to_list t =
  pt_to_list_acc t []

(** val pt_generic_merge_hc :
    ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option)
    -> ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z
    -> 'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree **)

let rec pt_generic_merge_hc intern fast_same on_left on_right decide_both t1 =
  let rec go2 t2 =
    match fast_same t1 t2 with
    | Some res -> res
    | None ->
      (match t1 with
       | Empty -> on_right t2
       | Leaf (k1, v1) ->
         (match t2 with
          | Empty -> on_left t1
          | Leaf (k2, v2) ->
            if Zarith_shim.z_eqb k1 k2
            then (match decide_both k1 v1 v2 with
                  | Some c -> intern (Leaf (k1, c))
                  | None -> Empty)
            else join_opt_hc intern (encode_key k1) (on_left t1)
                   (encode_key k2) (on_right t2)
          | Branch (p2, b2, l2, r2) ->
            let u1 = encode_key k1 in
            if match_prefix u1 p2 b2
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u1 b2
                 then mk_branch_hc intern p2 b2 (on_right l2) (go2 r2)
                 else mk_branch_hc intern p2 b2 (go2 l2) (on_right r2)
            else join_opt_hc intern u1 (on_left t1) p2 (on_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> on_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u2 b1
                 then mk_branch_hc intern p1 b1 (on_left l1)
                        (pt_generic_merge_hc intern fast_same on_left on_right
                          decide_both r1 t2)
                 else mk_branch_hc intern p1 b1
                        (pt_generic_merge_hc intern fast_same on_left on_right
                          decide_both l1 t2)
                        (on_left r1)
            else join_opt_hc intern p1 (on_left t1) u2 (on_right t2)
          | Branch (p2, b2, l2, r2) ->
            if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
            then mk_branch_hc intern p1 b1
                   (pt_generic_merge_hc intern fast_same on_left on_right
                     decide_both l1 l2)
                   (pt_generic_merge_hc intern fast_same on_left on_right
                     decide_both r1 r2)
            else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                 then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                           p2 b1
                      then mk_branch_hc intern p1 b1 (on_left l1)
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both r1 t2)
                      else mk_branch_hc intern p1 b1
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both l1 t2)
                             (on_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then mk_branch_hc intern p2 b2 (on_right l2)
                                  (go2 r2)
                           else mk_branch_hc intern p2 b2 (go2 l2)
                                  (on_right r2)
                      else join_opt_hc intern p1 (on_left t1) p2 (on_right t2)))
  in go2

(** val pt_join_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1
    ptree -> 'a1 ptree **)

let pt_join_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun k v1 v2 -> Some
    (if val_fast_eq v1 v2 then v1 else decide k v1 v2)) t1 t2

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

(** val combine_mode : pred_mode -> bool -> bool -> bool **)

let combine_mode mode b1 b2 =
  match mode with
  | Pred_Universal -> (&&) b1 b2
  | Pred_Existential -> (||) b1 b2

(** val pt_binary_predicate :
    pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z
    -> 'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) ->
    'a1 ptree -> 'a2 ptree -> bool **)

let rec pt_binary_predicate mode decide_fast decide_both decide_left decide_right t1 =
  let rec go2 t2 =
    match decide_fast t1 t2 with
    | FD_True -> true
    | FD_False -> false
    | FD_Unknown ->
      (match t1 with
       | Empty -> decide_right t2
       | Leaf (k1, v1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, v2) ->
            if Zarith_shim.z_eqb k1 k2
            then decide_both k1 v1 v2
            else combine_mode mode (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            let u1 = encode_key k1 in
            if match_prefix u1 p2 b2
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u1 b2
                 then combine_mode mode (decide_right l2) (go2 r2)
                 else combine_mode mode (go2 l2) (decide_right r2)
            else combine_mode mode (decide_left t1) (decide_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                      u2 b1
                 then combine_mode mode (decide_left l1)
                        (pt_binary_predicate mode decide_fast decide_both
                          decide_left decide_right r1 t2)
                 else combine_mode mode
                        (pt_binary_predicate mode decide_fast decide_both
                          decide_left decide_right l1 t2)
                        (decide_left r1)
            else combine_mode mode (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
            then combine_mode mode
                   (pt_binary_predicate mode decide_fast decide_both
                     decide_left decide_right l1 l2)
                   (pt_binary_predicate mode decide_fast decide_both
                     decide_left decide_right r1 r2)
            else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                 then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                           p2 b1
                      then combine_mode mode (decide_left l1)
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right r1 t2)
                      else combine_mode mode
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right l1 t2)
                             (decide_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then combine_mode mode (decide_right l2) (go2 r2)
                           else combine_mode mode (go2 l2) (decide_right r2)
                      else combine_mode mode (decide_left t1)
                             (decide_right t2)))
  in go2

type pset = unit ptree

(** val ps_empty : pset **)

let ps_empty =
  pt_empty

(** val ps_is_empty : pset -> bool **)

let ps_is_empty =
  pt_is_empty

(** val ps_mem : Zarith_shim.z -> pset -> bool **)

let ps_mem =
  pt_mem

(** val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let ps_add_hc intern k s =
  pt_add_hc intern k () s

(** val ps_union_hc :
    (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset **)

let ps_union_hc intern fast_eq s1 s2 =
  pt_join_hc intern fast_eq (fun _ _ -> true) (fun _ _ _ -> ()) s1 s2

(** val ps_fold : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1 **)

let ps_fold f s acc =
  pt_fold (fun k _ a -> f k a) s acc

(** val ps_elements : pset -> Zarith_shim.z list **)

let ps_elements s =
  map fst (pt_to_list s)

(** val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset **)

let rec ps_of_list_hc intern = function
| [] -> ps_empty
| k::rest -> ps_add_hc intern k (ps_of_list_hc intern rest)

type ityp =
| IUnbounded
| ISigned of Zarith_shim.z
| IUnsigned of Zarith_shim.z

(** val c_unsigned : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let c_unsigned bits v =
  Zarith_shim.z_fmod v
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)

(** val ityp_eval : ityp -> Zarith_shim.z -> Zarith_shim.z **)

let ityp_eval ty v =
  match ty with
  | IUnsigned bits ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero bits then c_unsigned bits v else v
  | _ -> v

type bexp =
| BEConst of Zarith_shim.z
| BEVar of var_id
| BENeg of ityp * bexp
| BEAdd of ityp * bexp * bexp
| BESub of ityp * bexp * bexp
| BEAddrOf of base_id0 * bexp list
| BEStartOf of base_id0 * bexp list
| BEAddrDiff of base_id0 * bexp list * bexp list
| BECast of ityp * bexp
| BEOther of var_id list

(** val list_sum : Zarith_shim.z list -> Zarith_shim.z **)

let rec list_sum = function
| [] -> Zarith_shim.z_zero
| x::q -> Zarith_shim.z_add x (list_sum q)

(** val be_eval : env -> bexp -> Zarith_shim.z **)

let rec be_eval e = function
| BEConst c -> c
| BEVar x -> e x
| BENeg (ty, a) -> ityp_eval ty (Zarith_shim.z_opp (be_eval e a))
| BEAdd (ty, a, b) ->
  ityp_eval ty (Zarith_shim.z_add (be_eval e a) (be_eval e b))
| BESub (ty, a, b) ->
  ityp_eval ty (Zarith_shim.z_sub (be_eval e a) (be_eval e b))
| BEAddrOf (b, idxs) -> Zarith_shim.z_add b (list_sum (map (be_eval e) idxs))
| BEStartOf (b, idxs) -> Zarith_shim.z_add b (list_sum (map (be_eval e) idxs))
| BEAddrDiff (_, idxs1, idxs2) ->
  Zarith_shim.z_sub (list_sum (map (be_eval e) idxs1))
    (list_sum (map (be_eval e) idxs2))
| BECast (ty, a) -> ityp_eval ty (be_eval e a)
| BEOther _ -> Zarith_shim.z_zero

(** val be_vars : bexp -> var_id list **)

let rec be_vars = function
| BEConst _ -> []
| BEVar x -> x::[]
| BENeg (_, a) -> be_vars a
| BEAdd (_, a, b) -> app (be_vars a) (be_vars b)
| BESub (_, a, b) -> app (be_vars a) (be_vars b)
| BEAddrOf (_, idxs) -> flat_map be_vars idxs
| BEStartOf (_, idxs) -> flat_map be_vars idxs
| BEAddrDiff (_, idxs1, idxs2) ->
  app (flat_map be_vars idxs1) (flat_map be_vars idxs2)
| BECast (_, a) -> be_vars a
| BEOther vs -> vs

(** val be_linearity : var_id -> bexp -> Zarith_shim.z option **)

let rec be_linearity x ex =
  let lin_list =
    let rec lin_list = function
    | [] -> Some Zarith_shim.z_zero
    | h::t ->
      (match be_linearity x h with
       | Some l1 ->
         (match lin_list t with
          | Some l2 -> Some (Zarith_shim.z_add l1 l2)
          | None -> None)
       | None -> None)
    in lin_list
  in
  (match ex with
   | BEConst _ -> Some Zarith_shim.z_zero
   | BEVar y ->
     Some
       (if Zarith_shim.z_eqb y x
        then Zarith_shim.z_one
        else Zarith_shim.z_zero)
   | BENeg (ty, a) ->
     (match ty with
      | IUnsigned _ ->
        if zmem x (be_vars a) then None else Some Zarith_shim.z_zero
      | _ ->
        (match be_linearity x a with
         | Some l -> Some (Zarith_shim.z_opp l)
         | None -> None))
   | BEAdd (ty, a, b) ->
     (match ty with
      | IUnsigned _ ->
        if (||) (zmem x (be_vars a)) (zmem x (be_vars b))
        then None
        else Some Zarith_shim.z_zero
      | _ ->
        (match be_linearity x a with
         | Some l1 ->
           (match be_linearity x b with
            | Some l2 -> Some (Zarith_shim.z_add l1 l2)
            | None -> None)
         | None -> None))
   | BESub (ty, a, b) ->
     (match ty with
      | IUnsigned _ ->
        if (||) (zmem x (be_vars a)) (zmem x (be_vars b))
        then None
        else Some Zarith_shim.z_zero
      | _ ->
        (match be_linearity x a with
         | Some l1 ->
           (match be_linearity x b with
            | Some l2 -> Some (Zarith_shim.z_sub l1 l2)
            | None -> None)
         | None -> None))
   | BEAddrOf (_, idxs) -> lin_list idxs
   | BEStartOf (_, idxs) -> lin_list idxs
   | BEAddrDiff (_, idxs1, idxs2) ->
     (match lin_list idxs1 with
      | Some l1 ->
        (match lin_list idxs2 with
         | Some l2 -> Some (Zarith_shim.z_sub l1 l2)
         | None -> None)
      | None -> None)
   | BECast (ty, a) ->
     (match ty with
      | IUnsigned _ ->
        if zmem x (be_vars a) then None else Some Zarith_shim.z_zero
      | _ -> be_linearity x a)
   | BEOther vs -> if zmem x vs then None else Some Zarith_shim.z_zero)

(** val itv_singleton0 : Zarith_shim.z -> itv **)

let itv_singleton0 z0 =
  { min = (Some z0); max0 = (Some z0); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val itv_project_singleton : itv -> Zarith_shim.z option **)

let itv_project_singleton iv =
  match iv.min with
  | Some lo ->
    (match iv.max0 with
     | Some hi -> if Zarith_shim.z_eqb lo hi then Some lo else None
     | None -> None)
  | None -> None

(** val co_eval_exp : oracle -> bexp -> itv **)

let rec co_eval_exp o = function
| BEConst c -> itv_singleton0 c
| BEVar x -> o x
| BENeg (ty, a) ->
  (match itv_project_singleton (co_eval_exp o a) with
   | Some va -> itv_singleton0 (ityp_eval ty (Zarith_shim.z_opp va))
   | None -> top)
| BEAdd (ty, a, b) ->
  (match itv_project_singleton (co_eval_exp o a) with
   | Some va ->
     (match itv_project_singleton (co_eval_exp o b) with
      | Some vb -> itv_singleton0 (ityp_eval ty (Zarith_shim.z_add va vb))
      | None -> top)
   | None -> top)
| BESub (ty, a, b) ->
  (match itv_project_singleton (co_eval_exp o a) with
   | Some va ->
     (match itv_project_singleton (co_eval_exp o b) with
      | Some vb -> itv_singleton0 (ityp_eval ty (Zarith_shim.z_sub va vb))
      | None -> top)
   | None -> top)
| BECast (ty, a) ->
  (match itv_project_singleton (co_eval_exp o a) with
   | Some va -> itv_singleton0 (ityp_eval ty va)
   | None -> top)
| _ -> top

(** val guard_no_wrap :
    Zarith_shim.z -> oracle -> var_id -> Zarith_shim.z -> bool **)

let guard_no_wrap bits o x c =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero bits)
    (match b_lo o (BVar (x, c)) with
     | Some l ->
       (match b_hi o (BVar (x, c)) with
        | Some h ->
          (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l)
            (Zarith_shim.z_ltb h
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits))
        | None -> false)
     | None -> false)

(** val co_eval_const : oracle -> bexp -> mbound option **)

let co_eval_const o ex =
  match itv_project_singleton (co_eval_exp o ex) with
  | Some k -> Some (BConst k)
  | None -> None

(** val bound_of_exp_guarded : oracle -> bexp -> mbound option **)

let bound_of_exp_guarded o ex = match ex with
| BEConst c -> Some (BConst c)
| BEVar x -> Some (BVar (x, Zarith_shim.z_zero))
| BEAdd (ty, e1, e2) ->
  (match e1 with
   | BEConst c ->
     (match e2 with
      | BEVar x ->
        (match ty with
         | IUnsigned bits ->
           if guard_no_wrap bits o x c
           then Some (BVar (x, c))
           else co_eval_const o ex
         | _ -> Some (BVar (x, c)))
      | _ -> co_eval_const o ex)
   | BEVar x ->
     (match e2 with
      | BEConst c ->
        (match ty with
         | IUnsigned bits ->
           if guard_no_wrap bits o x c
           then Some (BVar (x, c))
           else co_eval_const o ex
         | _ -> Some (BVar (x, c)))
      | _ -> co_eval_const o ex)
   | _ -> co_eval_const o ex)
| BESub (ty, e1, e2) ->
  (match e1 with
   | BEVar x ->
     (match e2 with
      | BEConst c ->
        (match ty with
         | IUnsigned bits ->
           if guard_no_wrap bits o x (Zarith_shim.z_opp c)
           then Some (BVar (x, (Zarith_shim.z_opp c)))
           else co_eval_const o ex
         | _ -> Some (BVar (x, (Zarith_shim.z_opp c))))
      | _ -> co_eval_const o ex)
   | _ -> co_eval_const o ex)
| _ -> co_eval_const o ex

(** val incr_of_exp_guarded :
    oracle -> var_id -> bexp -> Zarith_shim.z option **)

let incr_of_exp_guarded o dst = function
| BEAdd (ty, e1, e2) ->
  (match e1 with
   | BEConst c ->
     (match e2 with
      | BEVar x ->
        if Zarith_shim.z_eqb x dst
        then (match ty with
              | IUnsigned bits ->
                if guard_no_wrap bits o dst c then Some c else None
              | _ -> Some c)
        else None
      | _ -> None)
   | BEVar x ->
     (match e2 with
      | BEConst c ->
        if Zarith_shim.z_eqb x dst
        then (match ty with
              | IUnsigned bits ->
                if guard_no_wrap bits o dst c then Some c else None
              | _ -> Some c)
        else None
      | _ -> None)
   | _ -> None)
| BESub (ty, e1, e2) ->
  (match e1 with
   | BEVar x ->
     (match e2 with
      | BEConst c ->
        if Zarith_shim.z_eqb x dst
        then (match ty with
              | IUnsigned bits ->
                if guard_no_wrap bits o dst (Zarith_shim.z_opp c)
                then Some (Zarith_shim.z_opp c)
                else None
              | _ -> Some (Zarith_shim.z_opp c))
        else None
      | _ -> None)
   | _ -> None)
| _ -> None

(** val ao_in_bounds : oracle -> mtyp -> aoffset -> bool **)

let rec ao_in_bounds o t = function
| AIndex (lo, hi, _, sub) ->
  (match t with
   | TArr (elem, len) ->
     (&&)
       ((&&)
         (match b_lo o lo with
          | Some l -> Zarith_shim.z_leb Zarith_shim.z_zero l
          | None -> false)
         (match len with
          | Some n0 ->
            (match b_hi o hi with
             | Some h -> Zarith_shim.z_ltb h n0
             | None -> false)
          | None -> true))
       (ao_in_bounds o elem sub)
   | _ -> true)
| _ -> true

(** val add_index_checked :
    oracle -> mtyp -> aoffset -> mbound -> aoffset option **)

let add_index_checked o t base d =
  match ao_add_index o base d with
  | Some o' -> if ao_in_bounds o t o' then Some o' else None
  | None -> None

type cloc = (base_id0*aoffset option) list

(** val cloc_empty : cloc **)

let cloc_empty =
  []

(** val cloc_singleton : base_id0 -> aoffset option -> cloc **)

let cloc_singleton b off =
  (b,off)::[]

(** val cloc_of_var : base_id0 -> mtyp -> cloc **)

let cloc_of_var b ty =
  (b,(Some (ao_of_var_address ty)))::[]

(** val cloc_bases : cloc -> base_id0 list **)

let cloc_bases loc =
  map fst loc

(** val cloc_to_singleton : cloc -> (base_id0*aoffset option) option **)

let cloc_to_singleton = function
| [] -> None
| p::l -> (match l with
           | [] -> Some p
           | _::_ -> None)

(** val cloc_is_singleton : (base_id0 -> bool) -> oracle -> cloc -> bool **)

let cloc_is_singleton is_weak o loc =
  match cloc_to_singleton loc with
  | Some p ->
    let b,o0 = p in
    (match o0 with
     | Some off -> (&&) (negb (is_weak b)) (ao_is_singleton o off)
     | None -> false)
  | None -> false

(** val cloc_to_singleton_var :
    (base_id0 -> mtyp option) -> cloc -> base_id0 option **)

let cloc_to_singleton_var base_typ loc =
  match cloc_to_singleton loc with
  | Some p ->
    let b,o = p in
    (match o with
     | Some a ->
       (match a with
        | ANoOffset t ->
          (match base_typ b with
           | Some bt -> if are_typ_compatible bt t then Some b else None
           | None -> None)
        | _ -> None)
     | None -> None)
  | None -> None

(** val cloc_references : cloc -> var_id list **)

let rec cloc_references = function
| [] -> []
| p::q ->
  let _,o = p in
  (match o with
   | Some off -> app (ao_references off) (cloc_references q)
   | None -> cloc_references q)

(** val cloc_add_opt_index :
    oracle -> mtyp -> mbound option -> aoffset -> aoffset option **)

let cloc_add_opt_index o base_typ idx base_off =
  match idx with
  | Some d -> add_index_checked o base_typ base_off d
  | None -> Some base_off

(** val cloc_append_offset_checked :
    comp_env -> oracle -> mtyp -> mtyp -> itv -> mbound option -> aoffset
    option -> aoffset option **)

let cloc_append_offset_checked ce o base_typ pointed_typ ival idx sub =
  match ao_of_ival ce base_typ pointed_typ ival with
  | Some base_off ->
    (match cloc_add_opt_index o base_typ idx base_off with
     | Some base_off' ->
       (match sub with
        | Some s -> Some (ao_append base_off' s)
        | None -> None)
     | None -> None)
  | None -> None

(** val cloc_of_lval_var : base_id0 -> aoffset option -> cloc **)

let cloc_of_lval_var b off =
  (b,off)::[]

(** val cloc_of_lval_mem :
    comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option
    -> aoffset option -> (base_id0*itv) list -> cloc **)

let cloc_of_lval_mem ce base_typ o pointed_typ idx sub pts =
  map (fun pat ->
    let b,iv = pat in
    let off =
      match base_typ b with
      | Some bt -> cloc_append_offset_checked ce o bt pointed_typ iv idx sub
      | None -> None
    in
    b,off) pts

(** val mb_vars_of : mbound -> var_id list **)

let mb_vars_of = function
| BConst _ -> []
| BVar (x, _) -> x::[]

(** val mem_vars : mem -> var_id list **)

let rec mem_vars = function
| MStruct (_, _, flds) -> flat_map (fun fm -> mem_vars (snd fm)) flds
| MDisj (_, cases) -> flat_map (fun c -> mem_vars (snd c)) cases
| MUnion (_, _, m') -> mem_vars m'
| MArray (_, start, segs, _) ->
  app (mb_vars_of (fst start))
    (flat_map (fun s -> app (mem_vars (fst s)) (mb_vars_of (fst (snd s))))
      segs)
| _ -> []

type cm_entry = mem*pset

type cm_hc = { hc_intern_map : (cm_entry ptree -> cm_entry ptree);
               hc_fast_eq_map : (cm_entry ptree -> cm_entry ptree -> bool);
               hc_intern_ps : (pset -> pset);
               hc_fast_eq_ps : (pset -> pset -> bool);
               hc_intern_mem : (mem -> mem);
               hc_fast_eq_mem : (mem -> mem -> bool);
               hc_intern_entry : (cm_entry -> cm_entry);
               hc_fast_eq_entry : (cm_entry -> cm_entry -> bool) }

(** val cm_hc_id : cm_hc **)

let cm_hc_id =
  { hc_intern_map = (fun t -> t); hc_fast_eq_map = (fun _ _ -> false);
    hc_intern_ps = (fun s -> s); hc_fast_eq_ps = (fun _ _ -> false);
    hc_intern_mem = (fun m -> m); hc_fast_eq_mem = (fun _ _ -> false);
    hc_intern_entry = (fun e -> e); hc_fast_eq_entry = (fun _ _ -> false) }

type cm_state = { cm_map : cm_entry ptree; cm_tracked : pset option }

(** val cm_top : cm_state **)

let cm_top =
  { cm_map = pt_empty; cm_tracked = None }

(** val cm_is_empty : cm_state -> bool **)

let cm_is_empty st =
  pt_is_empty st.cm_map

(** val cm_cardinal : cm_state -> int **)

let cm_cardinal st =
  pt_cardinal st.cm_map

(** val cm_find_entry : cm_state -> base_id0 -> cm_entry **)

let cm_find_entry st b =
  match pt_find b st.cm_map with
  | Some e -> e
  | None -> tm_top,ps_empty

(** val cm_find_mem : cm_state -> base_id0 -> mem **)

let cm_find_mem st b =
  fst (cm_find_entry st b)

(** val cm_find_refs_set : cm_state -> var_id -> pset **)

let cm_find_refs_set st x =
  snd (cm_find_entry st x)

(** val cm_find_refs : cm_state -> var_id -> base_id0 list **)

let cm_find_refs st x =
  ps_elements (cm_find_refs_set st x)

(** val cm_covers_base : pset option -> base_id0 -> bool **)

let cm_covers_base tracked b =
  match tracked with
  | Some bs -> ps_mem b bs
  | None -> true

(** val cm_put_entry_hc :
    cm_hc -> base_id0 -> mem -> pset -> cm_entry ptree -> cm_entry ptree **)

let cm_put_entry_hc hc b m r mp =
  if (&&) (tm_is_top m) (ps_is_empty r)
  then pt_remove_hc hc.hc_intern_map b mp
  else let e = hc.hc_intern_entry ((hc.hc_intern_mem m),r) in
       pt_add_hc hc.hc_intern_map b e mp

(** val cm_add_ref_one_hc :
    cm_hc -> cm_state -> base_id0 -> base_id0 -> cm_state **)

let cm_add_ref_one_hc hc st referee referer =
  let m,refs = cm_find_entry st referee in
  if ps_mem referer refs
  then st
  else let refs' = ps_add_hc hc.hc_intern_ps referer refs in
       { cm_map = (cm_put_entry_hc hc referee m refs' st.cm_map); cm_tracked =
       st.cm_tracked }

(** val cm_add_references_ps_hc :
    cm_hc -> cm_state -> base_id0 -> pset -> cm_state **)

let cm_add_references_ps_hc hc st referee referers' =
  if ps_is_empty referers'
  then st
  else let m,refs = cm_find_entry st referee in
       let refs' = ps_union_hc hc.hc_intern_ps hc.hc_fast_eq_ps refs referers'
       in
       if hc.hc_fast_eq_ps refs refs'
       then st
       else { cm_map = (cm_put_entry_hc hc referee m refs' st.cm_map);
              cm_tracked = st.cm_tracked }

(** val cm_add_references_hc :
    cm_hc -> cm_state -> base_id0 -> base_id0 list -> cm_state **)

let cm_add_references_hc hc st referee referers' =
  cm_add_references_ps_hc hc st referee
    (ps_of_list_hc hc.hc_intern_ps referers')

(** val cm_add_references :
    cm_state -> base_id0 -> base_id0 list -> cm_state **)

let cm_add_references st referee referers' =
  cm_add_references_hc cm_hc_id st referee referers'

(** val cm_write_base_hc :
    cm_hc -> cm_state -> base_id0 -> mem -> cm_state **)

let cm_write_base_hc hc st b m' =
  let m'' = hc.hc_intern_mem m' in
  (match pt_find b st.cm_map with
   | Some c ->
     let old_m,old_refs = c in
     if hc.hc_fast_eq_mem old_m m''
     then st
     else let st1 = { cm_map = (cm_put_entry_hc hc b m'' old_refs st.cm_map);
            cm_tracked = st.cm_tracked }
          in
          fold_left (fun s r -> cm_add_ref_one_hc hc s r b) (mem_vars m'') st1
   | None ->
     if tm_is_top m''
     then st
     else let st1 = { cm_map = (cm_put_entry_hc hc b m'' ps_empty st.cm_map);
            cm_tracked = st.cm_tracked }
          in
          fold_left (fun s r -> cm_add_ref_one_hc hc s r b) (mem_vars m'') st1)

(** val cm_write_base : cm_state -> base_id0 -> mem -> cm_state **)

let cm_write_base st b m' =
  cm_write_base_hc cm_hc_id st b m'

(** val cm_update_var_references_hc :
    cm_hc -> cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state ->
    cm_state **)

let cm_update_var_references_hc hc c o x incr st =
  let refs = cm_find_refs_set st x in
  if ps_is_empty refs
  then st
  else ps_fold (fun b s ->
         let m' = tm_incr_bound c o x incr (cm_find_mem s b) in
         cm_write_base_hc hc s b m') refs st

(** val cm_update_var_references_nodup :
    cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state -> cm_state **)

let cm_update_var_references_nodup c o x incr st =
  cm_update_var_references_hc cm_hc_id c o x incr st

(** val cm_update_references_hc :
    cm_hc -> cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option
    -> cm_state -> cm_state **)

let cm_update_references_hc hc c o base_typ dst src st =
  match cloc_to_singleton_var base_typ dst with
  | Some vi ->
    let incr =
      match src with
      | Some ex -> incr_of_exp_guarded o vi ex
      | None -> None
    in
    cm_update_var_references_hc hc c o vi incr st
  | None ->
    fold_left (fun s b -> cm_update_var_references_hc hc c o b None s)
      (cloc_bases dst) st

(** val cm_update_references :
    cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option ->
    cm_state -> cm_state **)

let cm_update_references c o base_typ dst src st =
  cm_update_references_hc cm_hc_id c o base_typ dst src st

(** val bm_get : oracle -> mem -> aoffset option -> mval **)

let bm_get o m = function
| Some ao -> tm_get o m ao
| None -> mv_top

(** val bm_extract : cfg -> oracle -> mem -> aoffset option -> mem **)

let bm_extract c o m = function
| Some ao -> tm_extract c o m ao
| None -> tm_top

(** val cm_get : oracle -> cm_state -> cloc -> mval option **)

let cm_get o st src =
  fold_left (fun acc pat ->
    let b,off = pat in
    let v = bm_get o (cm_find_mem st b) off in
    (match acc with
     | Some v0 -> Some (mv_join v0 v)
     | None -> Some v))
    src None

(** val cm_extract : cfg -> oracle -> cm_state -> cloc -> mem option **)

let cm_extract c o st src =
  fold_left (fun acc pat ->
    let b,off = pat in
    let m = bm_extract c o (cm_find_mem st b) off in
    (match acc with
     | Some m0 -> Some (tm_smash c o m0 m)
     | None -> Some m))
    src None

(** val bm_set :
    cfg -> oracle -> bool -> mval -> mem -> aoffset option -> mem **)

let bm_set c o weak nv m = function
| Some ao ->
  (match tm_set c o weak m ao nv with
   | Some m' -> m'
   | None -> tm_top)
| None -> tm_top

(** val bm_replace :
    cfg -> oracle -> bool -> mem -> mem -> aoffset option -> mem **)

let bm_replace c o weak src dst = function
| Some ao ->
  (match tm_overwrite c o weak dst ao src with
   | Some m' -> m'
   | None -> tm_top)
| None -> tm_top

(** val bm_erase :
    cfg -> oracle -> bool -> bit -> mem -> aoffset option -> mem **)

let bm_erase c o weak bv m = function
| Some ao ->
  (match tm_erase c o weak m ao bv with
   | Some m' -> m'
   | None -> tm_top)
| None -> tm_top

(** val bm_reinforce :
    cfg -> oracle -> (mval -> mval option) -> mem -> aoffset option -> mem
    option **)

let bm_reinforce c o red m = function
| Some ao -> tm_reinforce c o red m ao
| None -> Some m

(** val bm_segmentation_hint :
    cfg -> oracle -> mbound list -> mem -> aoffset option -> mem **)

let bm_segmentation_hint c o bounds m = function
| Some ao ->
  (match tm_segmentation_hint c o m ao bounds with
   | Some m' -> m'
   | None -> tm_top)
| None -> tm_top

(** val cm_write_hc :
    cm_hc -> (mem -> aoffset option -> mem) -> cm_state -> cloc -> cm_state **)

let cm_write_hc hc upd st dst =
  let step = fun s pat ->
    let b,off = pat in
    if cm_covers_base s.cm_tracked b
    then let m' = upd (cm_find_mem s b) off in cm_write_base_hc hc s b m'
    else s
  in
  fold_left step dst st

(** val cm_write_opt_hc :
    cm_hc -> (mem -> aoffset option -> mem option) -> cm_state -> cloc ->
    cm_state option **)

let cm_write_opt_hc hc upd st dst =
  let step = fun acc pat ->
    let b,off = pat in
    (match acc with
     | Some s ->
       if cm_covers_base s.cm_tracked b
       then (match upd (cm_find_mem s b) off with
             | Some m' -> Some (cm_write_base_hc hc s b m')
             | None -> None)
       else Some s
     | None -> None)
  in
  fold_left step dst (Some st)

(** val cm_set_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval
    -> cm_state **)

let cm_set_hc hc c is_weak o st dst v =
  let weak = negb (cloc_is_singleton is_weak o dst) in
  cm_write_hc hc (bm_set c o weak v) st dst

(** val cm_set :
    cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval ->
    cm_state **)

let cm_set c is_weak o st dst v =
  cm_set_hc cm_hc_id c is_weak o st dst v

(** val cm_replace_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc
    -> cm_state **)

let cm_replace_hc hc c is_weak o st dst src =
  match cm_extract c o st src with
  | Some v ->
    let weak = negb (cloc_is_singleton is_weak o dst) in
    cm_write_hc hc (bm_replace c o weak v) st dst
  | None -> st

(** val cm_replace :
    cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc ->
    cm_state **)

let cm_replace c is_weak o st dst src =
  cm_replace_hc cm_hc_id c is_weak o st dst src

(** val cm_erase_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state ->
    cloc -> bit -> cm_state **)

let cm_erase_hc hc c is_weak o force_weak st dst bv =
  let weak =
    match force_weak with
    | Some w -> w
    | None -> negb (cloc_is_singleton is_weak o dst)
  in
  cm_write_hc hc (bm_erase c o weak bv) st dst

(** val cm_erase :
    cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state -> cloc ->
    bit -> cm_state **)

let cm_erase c is_weak o force_weak st dst bv =
  cm_erase_hc cm_hc_id c is_weak o force_weak st dst bv

(** val cm_reinforce_hc :
    cm_hc -> cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc ->
    cm_state option **)

let cm_reinforce_hc hc c o red st dst =
  cm_write_opt_hc hc (bm_reinforce c o red) st dst

(** val cm_reinforce :
    cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc -> cm_state
    option **)

let cm_reinforce c o red st dst =
  cm_reinforce_hc cm_hc_id c o red st dst

(** val cm_segmentation_hint_hc :
    cm_hc -> cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state **)

let cm_segmentation_hint_hc hc c o st dst bounds =
  cm_write_hc hc (bm_segmentation_hint c o bounds) st dst

(** val cm_segmentation_hint :
    cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state **)

let cm_segmentation_hint c o st dst bounds =
  cm_segmentation_hint_hc cm_hc_id c o st dst bounds

(** val cm_remove_hc :
    cm_hc -> cfg -> oracle -> base_id0 -> cm_state -> cm_state **)

let cm_remove_hc hc c o vi st =
  let st1 = cm_update_var_references_hc hc c o vi None st in
  (match pt_find vi st1.cm_map with
   | Some c0 ->
     let old_m,old_refs = c0 in
     if tm_is_top old_m
     then st1
     else { cm_map = (cm_put_entry_hc hc vi tm_top old_refs st1.cm_map);
            cm_tracked = st1.cm_tracked }
   | None -> st1)

(** val cm_remove : cfg -> oracle -> base_id0 -> cm_state -> cm_state **)

let cm_remove c o vi st =
  cm_remove_hc cm_hc_id c o vi st

(** val cm_topify_entry_hc : cm_hc -> cm_entry -> cm_entry option **)

let cm_topify_entry_hc hc e =
  if ps_is_empty (snd e)
  then None
  else if tm_is_top (fst e)
       then Some e
       else Some (hc.hc_intern_entry ((hc.hc_intern_mem tm_top),(snd e)))

(** val cm_topify_only_hc : cm_hc -> cm_entry ptree -> cm_entry ptree **)

let cm_topify_only_hc hc t =
  pt_filter_map_hc hc.hc_intern_map (fun _ e -> cm_topify_entry_hc hc e) t

(** val cm_set_tracking_ps_hc : cm_hc -> cm_state -> pset -> cm_state **)

let cm_set_tracking_ps_hc hc st bases0 =
  let tracked' =
    match st.cm_tracked with
    | Some prev -> ps_union_hc hc.hc_intern_ps hc.hc_fast_eq_ps prev bases0
    | None -> bases0
  in
  let map' =
    pt_filter_map_hc hc.hc_intern_map (fun b e ->
      if ps_mem b tracked' then Some e else cm_topify_entry_hc hc e) st.cm_map
  in
  { cm_map = map'; cm_tracked = (Some tracked') }

(** val cm_set_tracking_hc :
    cm_hc -> cm_state -> base_id0 list -> cm_state **)

let cm_set_tracking_hc hc st bases0 =
  cm_set_tracking_ps_hc hc st (ps_of_list_hc hc.hc_intern_ps bases0)

(** val cm_set_tracking : cm_state -> base_id0 list -> cm_state **)

let cm_set_tracking st bases0 =
  cm_set_tracking_hc cm_hc_id st bases0

(** val cm_filter_ps_hc : cm_hc -> pset -> cm_state -> cm_state **)

let cm_filter_ps_hc hc keep st =
  let map' =
    pt_generic_merge_hc hc.hc_intern_map (fun _ _ -> None) (fun _ -> pt_empty)
      (cm_topify_only_hc hc) (fun _ _ e -> Some e) keep st.cm_map
  in
  { cm_map = map'; cm_tracked = st.cm_tracked }

(** val pt_all_mem_top : cm_entry ptree -> bool **)

let rec pt_all_mem_top = function
| Empty -> true
| Leaf (_, e) -> tm_is_top (fst e)
| Branch (_, _, l, r) -> (&&) (pt_all_mem_top l) (pt_all_mem_top r)

(** val cm_is_included_hc : cm_hc -> cm_state -> cm_state -> bool **)

let cm_is_included_hc hc st1 st2 =
  pt_binary_predicate Pred_Universal (fun t1 t2 ->
    if hc.hc_fast_eq_map t1 t2
    then FD_True
    else (match t2 with
          | Empty -> FD_True
          | _ -> FD_Unknown))
    (fun _ e1 e2 ->
    if hc.hc_fast_eq_entry e1 e2
    then true
    else if hc.hc_fast_eq_mem (fst e1) (fst e2)
         then true
         else tm_is_included (fst e1) (fst e2))
    (fun _ -> true) pt_all_mem_top st1.cm_map st2.cm_map

(** val cm_is_included : cm_state -> cm_state -> bool **)

let cm_is_included st1 st2 =
  cm_is_included_hc cm_hc_id st1 st2

(** val merge_tracked_hc :
    cm_hc -> pset option -> pset option -> pset option **)

let merge_tracked_hc hc t1 t2 =
  match t1 with
  | Some s1 ->
    (match t2 with
     | Some s2 -> Some (ps_union_hc hc.hc_intern_ps hc.hc_fast_eq_ps s1 s2)
     | None -> None)
  | None -> None

(** val cm_combine_both_hc :
    cm_hc -> (base_id0 -> mem -> mem -> mem) -> base_id0 -> cm_entry ->
    cm_entry -> cm_entry option **)

let cm_combine_both_hc hc comb_mem b e1 e2 =
  if hc.hc_fast_eq_entry e1 e2
  then Some e1
  else let m' =
         if hc.hc_fast_eq_mem (fst e1) (fst e2)
         then fst e1
         else hc.hc_intern_mem (comb_mem b (fst e1) (fst e2))
       in
       let r' = ps_union_hc hc.hc_intern_ps hc.hc_fast_eq_ps (snd e1) (snd e2)
       in
       if (&&) (tm_is_top m') (ps_is_empty r')
       then None
       else Some (hc.hc_intern_entry (m',r'))

(** val cm_join_hc :
    cm_hc -> cfg -> bioracle -> cm_state -> cm_state -> cm_state **)

let cm_join_hc hc c bo st1 st2 =
  let map' =
    pt_generic_merge_hc hc.hc_intern_map (fun t1 t2 ->
      if hc.hc_fast_eq_map t1 t2 then Some t1 else None)
      (cm_topify_only_hc hc) (cm_topify_only_hc hc)
      (cm_combine_both_hc hc (fun _ m1 m2 -> tm_join c bo m1 m2)) st1.cm_map
      st2.cm_map
  in
  { cm_map = map'; cm_tracked =
  (merge_tracked_hc hc st1.cm_tracked st2.cm_tracked) }

(** val cm_join : cfg -> bioracle -> cm_state -> cm_state -> cm_state **)

let cm_join c bo st1 st2 =
  cm_join_hc cm_hc_id c bo st1 st2

(** val cm_widen_hc :
    cm_hc -> cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state
    -> cm_state -> cm_state **)

let cm_widen_hc hc c bo hints st1 st2 =
  let map' =
    pt_generic_merge_hc hc.hc_intern_map (fun t1 t2 ->
      if hc.hc_fast_eq_map t1 t2 then Some t1 else None)
      (cm_topify_only_hc hc) (cm_topify_only_hc hc)
      (cm_combine_both_hc hc (fun b m1 m2 -> tm_widen c bo (hints b) m1 m2))
      st1.cm_map st2.cm_map
  in
  { cm_map = map'; cm_tracked =
  (merge_tracked_hc hc st1.cm_tracked st2.cm_tracked) }

(** val cm_widen :
    cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state ->
    cm_state -> cm_state **)

let cm_widen c bo hints st1 st2 =
  cm_widen_hc cm_hc_id c bo hints st1 st2

(** val cm_narrow_hc : cm_hc -> cm_state -> cm_state -> cm_state **)

let cm_narrow_hc hc st1 st2 =
  let map' =
    pt_generic_merge_hc hc.hc_intern_map (fun t1 t2 ->
      if hc.hc_fast_eq_map t1 t2 then Some t1 else None) (fun t -> t)
      (fun t -> t)
      (cm_combine_both_hc hc (fun _ m1 m2 -> if tm_is_top m1 then m2 else m1))
      st1.cm_map st2.cm_map
  in
  { cm_map = map'; cm_tracked =
  (merge_tracked_hc hc st1.cm_tracked st2.cm_tracked) }

(** val cm_narrow : cm_state -> cm_state -> cm_state **)

let cm_narrow st1 st2 =
  cm_narrow_hc cm_hc_id st1 st2

(** val cm_overwrite_ps_hc :
    cm_hc -> cfg -> pset -> cm_state -> cm_state -> cm_state **)

let cm_overwrite_ps_hc hc c mods on_st by_st =
  let invalidated =
    ps_fold (fun b s -> cm_update_var_references_hc hc c o_top b None s) mods
      on_st
  in
  let installed =
    ps_fold (fun b s -> cm_write_base_hc hc s b (cm_find_mem by_st b)) mods
      invalidated
  in
  { cm_map = installed.cm_map; cm_tracked =
  (merge_tracked_hc hc on_st.cm_tracked by_st.cm_tracked) }

(** val cm_overwrite_sound_op_hc :
    cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let cm_overwrite_sound_op_hc hc c modified on_st by_st =
  cm_overwrite_ps_hc hc c (ps_of_list_hc hc.hc_intern_ps modified) on_st by_st

(** val cm_overwrite_sound_op :
    cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let cm_overwrite_sound_op c modified on_st by_st =
  cm_overwrite_sound_op_hc cm_hc_id c modified on_st by_st

type dom_assigned_val =
| DAssign of mval
| DCopy of cloc
| DErase of bit

(** val dom_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bexp option -> dom_assigned_val -> cm_state -> cm_state **)

let dom_assign_hc hc c iw bt o dst src_exp av st =
  match dst with
  | Some dloc ->
    let st1 = cm_update_references_hc hc c o bt dloc src_exp st in
    (match av with
     | DAssign v -> cm_set_hc hc c iw o st1 dloc v
     | DCopy sloc -> cm_replace_hc hc c iw o st1 dloc sloc
     | DErase b -> cm_erase_hc hc c iw o None st1 dloc b)
  | None -> cm_top

(** val dom_assign :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> cloc
    option -> bexp option -> dom_assigned_val -> cm_state -> cm_state **)

let dom_assign c iw bt o dst src_exp av st =
  dom_assign_hc cm_hc_id c iw bt o dst src_exp av st

(** val dom_assume_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval ->
    mval option) -> cm_state -> cm_state option **)

let dom_assume_hc hc c iw o lv red st =
  match lv with
  | Some loc ->
    if cloc_is_singleton iw o loc
    then cm_reinforce_hc hc c o red st loc
    else Some st
  | None -> Some st

(** val dom_assume :
    cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval
    option) -> cm_state -> cm_state option **)

let dom_assume c iw o lv red st =
  dom_assume_hc cm_hc_id c iw o lv red st

type dom_arg = ((base_id0*mtyp)*bexp option)*dom_assigned_val

(** val dom_start_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> dom_arg list -> cm_state -> cm_state **)

let dom_start_call_hc hc c iw bt o args st =
  fold_left (fun s pat ->
    let y,av = pat in
    let y0,concrete = y in
    let formal,ftyp = y0 in
    dom_assign_hc hc c iw bt o (Some (cloc_of_var formal ftyp)) concrete av s)
    args st

(** val dom_start_call :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
    dom_arg list -> cm_state -> cm_state **)

let dom_start_call c iw bt o args st =
  dom_start_call_hc cm_hc_id c iw bt o args st

(** val dom_finalize_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> ((base_id0*mtyp)*mval) option -> cm_state -> cm_state **)

let dom_finalize_call_hc hc c iw bt o ret st =
  match ret with
  | Some p ->
    let p0,rval = p in
    let rvar,rtyp = p0 in
    dom_assign_hc hc c iw bt o (Some (cloc_of_var rvar rtyp)) None (DAssign
      rval) st
  | None -> st

(** val dom_finalize_call :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
    ((base_id0*mtyp)*mval) option -> cm_state -> cm_state **)

let dom_finalize_call c iw bt o ret st =
  dom_finalize_call_hc cm_hc_id c iw bt o ret st

(** val dom_enter_scope_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list ->
    cm_state -> cm_state **)

let dom_enter_scope_hc hc c iw o vars st =
  fold_left (fun s pat ->
    let vi,ty = pat in
    cm_erase_hc hc c iw o None s (cloc_of_var vi ty) bit_uninit) vars st

(** val dom_enter_scope :
    cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list -> cm_state ->
    cm_state **)

let dom_enter_scope c iw o vars st =
  dom_enter_scope_hc cm_hc_id c iw o vars st

(** val dom_leave_scope_hc :
    cm_hc -> cfg -> oracle -> base_id0 list -> cm_state -> cm_state **)

let dom_leave_scope_hc hc c o vars st =
  fold_left (fun s vi -> cm_remove_hc hc c o vi s) vars st

(** val dom_leave_scope :
    cfg -> oracle -> base_id0 list -> cm_state -> cm_state **)

let dom_leave_scope c o vars st =
  dom_leave_scope_hc cm_hc_id c o vars st

(** val map_some : ('a1 -> 'a2 option) -> 'a1 list -> 'a2 list **)

let rec map_some f = function
| [] -> []
| h::t -> (match f h with
           | Some b -> b::(map_some f t)
           | None -> map_some f t)

(** val dom_array_partition_hc :
    cm_hc -> cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state **)

let dom_array_partition_hc hc c o dst bound_exps st =
  match dst with
  | Some dloc ->
    let bounds = map_some (bound_of_exp_guarded o) bound_exps in
    cm_segmentation_hint_hc hc c o st dloc bounds
  | None -> st

(** val dom_array_partition :
    cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state **)

let dom_array_partition c o dst bound_exps st =
  dom_array_partition_hc cm_hc_id c o dst bound_exps st

(** val dom_eva_domain_scope_hc :
    cm_hc -> base_id0 list -> cm_state -> cm_state **)

let dom_eva_domain_scope_hc hc bases0 st =
  cm_set_tracking_hc hc st bases0

(** val dom_eva_domain_scope : base_id0 list -> cm_state -> cm_state **)

let dom_eva_domain_scope bases0 st =
  dom_eva_domain_scope_hc cm_hc_id bases0 st

(** val dom_memexec_reuse_hc :
    cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let dom_memexec_reuse_hc =
  cm_overwrite_sound_op_hc

(** val dom_memexec_reuse :
    cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let dom_memexec_reuse c modified current_input previous_output =
  dom_memexec_reuse_hc cm_hc_id c modified current_input previous_output

(** val md_cexp_bound_bounds :
    oracle -> bexp -> itv option -> (mbound*mbound) option **)

let md_cexp_bound_bounds o be cval_itv =
  match bound_of_exp_guarded o be with
  | Some b -> Some (b,b)
  | None ->
    (match cval_itv with
     | Some iv ->
       (match iv.min with
        | Some lo ->
          (match iv.max0 with
           | Some hi -> Some ((BConst lo),(BConst hi))
           | None -> None)
        | None -> None)
     | None ->
       let iv = co_eval_exp o be in
       (match iv.min with
        | Some lo ->
          (match iv.max0 with
           | Some hi -> Some ((BConst lo),(BConst hi))
           | None -> None)
        | None -> None))

type md_raw_offset =
| MRONoOffset of mtyp
| MROField of Zarith_shim.z * bool * Zarith_shim.z * bool * md_raw_offset
| MROIndex of mtyp * mtyp * bool * bexp * itv option * md_raw_offset

(** val md_cexp_aoffset_of_raw : oracle -> md_raw_offset -> aoffset option **)

let rec md_cexp_aoffset_of_raw o = function
| MRONoOffset host_ty -> Some (ANoOffset host_ty)
| MROField (cid, is_st, fid, is_vol, rest) ->
  if is_vol
  then None
  else (match md_cexp_aoffset_of_raw o rest with
        | Some sub_ao -> Some (AField (cid, is_st, fid, sub_ao))
        | None -> None)
| MROIndex (host_ty, elem_ty, is_arr, idx_be, idx_civ, rest) ->
  if is_arr
  then (match md_cexp_aoffset_of_raw o rest with
        | Some sub_ao ->
          (match md_cexp_bound_bounds o idx_be idx_civ with
           | Some p ->
             let lo_b,hi_b = p in
             let ao = AIndex (lo_b, hi_b, elem_ty, sub_ao) in
             if ao_in_bounds o host_ty ao then Some ao else None
           | None -> None)
        | None -> None)
  else None

(** val md_itv_scale8 : itv -> itv **)

let md_itv_scale8 iv =
  let m =
    if Zarith_shim.z_leb iv.modu Zarith_shim.z_zero
    then Zarith_shim.z_one
    else iv.modu
  in
  let r = Zarith_shim.z_fmod iv.rem m in
  { min =
  (option_map
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))
    iv.min);
  max0 =
  (option_map
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))
    iv.max0);
  rem =
  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) r);
  modu =
  (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) m) }

(** val md_cexp_bits_pts_go :
    (base_id0*itv option) list -> (base_id0*itv) list -> (base_id0*itv) list
    option **)

let rec md_cexp_bits_pts_go entries acc =
  match entries with
  | [] -> (match acc with
           | [] -> None
           | _::_ -> Some acc)
  | p::rest ->
    let b,oiv = p in
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then md_cexp_bits_pts_go rest acc
    else (match oiv with
          | Some iv -> md_cexp_bits_pts_go rest ((b,(md_itv_scale8 iv))::acc)
          | None -> None)

(** val md_cexp_bits_pts :
    (base_id0*itv option) list -> (base_id0*itv) list option **)

let md_cexp_bits_pts entries =
  md_cexp_bits_pts_go entries []

(** val md_cexp_cloc_of_var_raw :
    oracle -> base_id0 -> md_raw_offset -> cloc **)

let md_cexp_cloc_of_var_raw o b off =
  cloc_of_lval_var b (md_cexp_aoffset_of_raw o off)

(** val md_cexp_cloc_of_mem_raw :
    comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option
    -> md_raw_offset -> (base_id0*itv option) list -> cloc option **)

let md_cexp_cloc_of_mem_raw cenv bt o pointed_ty idx_opt off ptr_entries =
  match md_cexp_bits_pts ptr_entries with
  | Some pts ->
    let sub_ao = md_cexp_aoffset_of_raw o off in
    let cl = cloc_of_lval_mem cenv bt o pointed_ty idx_opt sub_ao pts in
    (match cl with
     | [] -> None
     | _::_ -> Some cl)
  | None -> None

(** val md_cexp_cloc_of_bases_go : base_id0 list -> cloc -> cloc option **)

let rec md_cexp_cloc_of_bases_go bs acc =
  match bs with
  | [] -> (match acc with
           | [] -> None
           | _::_ -> Some acc)
  | b::rest ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then md_cexp_cloc_of_bases_go rest acc
    else md_cexp_cloc_of_bases_go rest ((b,None)::acc)

(** val md_cexp_cloc_of_bases : base_id0 list -> cloc option **)

let md_cexp_cloc_of_bases bs =
  md_cexp_cloc_of_bases_go bs []

type md_extract_res =
| MDExtTop
| MDExtBottom
| MDExtVal of mval * bool

(** val md_cexp_extract_lval :
    bool -> bool -> oracle -> cm_state -> cloc option -> md_extract_res **)

let md_cexp_extract_lval is_scalar is_volatile o st cl_opt =
  if (||) (negb is_scalar) is_volatile
  then MDExtTop
  else (match cl_opt with
        | Some cl ->
          (match cm_get o st cl with
           | Some mv ->
             (match mv.mv_v with
              | SBot -> MDExtBottom
              | _ -> MDExtVal (mv, (mv_is_initialized mv)))
           | None -> MDExtBottom)
        | None -> MDExtTop)

(** val md_cexp_assume_reduce : mval -> bool -> mval -> mval option **)

let md_cexp_assume_reduce incoming escaping mv' =
  match mv_narrow incoming mv' with
  | Some v -> Some v
  | None -> if escaping then Some mv_uninit else None

(** val md_cexp_assume_step_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> mval ->
    bool -> cm_state -> cm_state option **)

let md_cexp_assume_step_hc hc c iw o cl_opt incoming escaping st =
  dom_assume_hc hc c iw o cl_opt (md_cexp_assume_reduce incoming escaping) st

(** val md_cexp_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> bool -> cloc option -> bexp option -> dom_assigned_val -> cm_state ->
    cm_state **)

let md_cexp_assign_hc hc c iw bt o size_is_zero dst src_exp av st =
  if size_is_zero then st else dom_assign_hc hc c iw bt o dst src_exp av st

(** val md_cexp_start_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> bool -> dom_arg list -> cm_state -> cm_state **)

let md_cexp_start_call_hc hc c iw bt o is_recursive args st =
  if is_recursive then cm_top else dom_start_call_hc hc c iw bt o args st

(** val md_cexp_finalize_call_hc : bool -> cm_state -> cm_state **)

let md_cexp_finalize_call_hc is_recursive post =
  if is_recursive then cm_top else post

(** val md_cexp_logic_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bool -> cm_state -> cm_state **)

let md_cexp_logic_assign_hc hc c iw bt o dst assigns_empty_from st =
  let b =
    if assigns_empty_from then BAny ((BasesSet []), SurelyInit) else bit_top
  in
  dom_assign_hc hc c iw bt o dst None (DErase b) st

(** val md_cexp_init_var_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bool -> cm_state -> cm_state **)

let md_cexp_init_var_hc hc c iw bt o dst is_zero st =
  let b = if is_zero then BZero SurelyInit else bit_top in
  dom_assign_hc hc c iw bt o dst None (DErase b) st

(** val md_cexp_init_var_type_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> base_id0 -> mtyp -> cm_state -> cm_state **)

let md_cexp_init_var_type_hc hc c iw bt o v ty st =
  dom_assign_hc hc c iw bt o (Some (cloc_of_var v ty)) None (DErase bit_top)
    st

(** val api_glue_ityp_eval : ityp -> Zarith_shim.z -> Zarith_shim.z **)

let api_glue_ityp_eval =
  ityp_eval

(** val api_glue_be_eval : env -> bexp -> Zarith_shim.z **)

let api_glue_be_eval =
  be_eval

(** val api_glue_be_vars : bexp -> var_id list **)

let api_glue_be_vars =
  be_vars

(** val api_glue_be_linearity : var_id -> bexp -> Zarith_shim.z option **)

let api_glue_be_linearity =
  be_linearity

(** val api_glue_co_eval_exp : oracle -> bexp -> itv **)

let api_glue_co_eval_exp =
  co_eval_exp

(** val api_glue_guard_no_wrap :
    Zarith_shim.z -> oracle -> var_id -> Zarith_shim.z -> bool **)

let api_glue_guard_no_wrap =
  guard_no_wrap

(** val api_glue_bound_of_exp_guarded : oracle -> bexp -> mbound option **)

let api_glue_bound_of_exp_guarded =
  bound_of_exp_guarded

(** val api_glue_incr_of_exp_guarded :
    oracle -> var_id -> bexp -> Zarith_shim.z option **)

let api_glue_incr_of_exp_guarded =
  incr_of_exp_guarded

(** val api_glue_ao_in_bounds : oracle -> mtyp -> aoffset -> bool **)

let api_glue_ao_in_bounds =
  ao_in_bounds

(** val api_glue_add_index_checked :
    oracle -> mtyp -> aoffset -> mbound -> aoffset option **)

let api_glue_add_index_checked =
  add_index_checked

(** val api_glue_cloc_empty : cloc **)

let api_glue_cloc_empty =
  cloc_empty

(** val api_glue_cloc_singleton : base_id0 -> aoffset option -> cloc **)

let api_glue_cloc_singleton =
  cloc_singleton

(** val api_glue_cloc_of_var : base_id0 -> mtyp -> cloc **)

let api_glue_cloc_of_var =
  cloc_of_var

(** val api_glue_cloc_bases : cloc -> base_id0 list **)

let api_glue_cloc_bases =
  cloc_bases

(** val api_glue_cloc_to_singleton :
    cloc -> (base_id0*aoffset option) option **)

let api_glue_cloc_to_singleton =
  cloc_to_singleton

(** val api_glue_cloc_is_singleton :
    (base_id0 -> bool) -> oracle -> cloc -> bool **)

let api_glue_cloc_is_singleton =
  cloc_is_singleton

(** val api_glue_cloc_to_singleton_var :
    (base_id0 -> mtyp option) -> cloc -> base_id0 option **)

let api_glue_cloc_to_singleton_var =
  cloc_to_singleton_var

(** val api_glue_cloc_references : cloc -> var_id list **)

let api_glue_cloc_references =
  cloc_references

(** val api_glue_cloc_append_offset_checked :
    comp_env -> oracle -> mtyp -> mtyp -> itv -> mbound option -> aoffset
    option -> aoffset option **)

let api_glue_cloc_append_offset_checked =
  cloc_append_offset_checked

(** val api_glue_cloc_of_lval_var : base_id0 -> aoffset option -> cloc **)

let api_glue_cloc_of_lval_var =
  cloc_of_lval_var

(** val api_glue_cloc_of_lval_mem :
    comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option
    -> aoffset option -> (base_id0*itv) list -> cloc **)

let api_glue_cloc_of_lval_mem =
  cloc_of_lval_mem

(** val api_glue_mk_cm_hc :
    (cm_entry ptree -> cm_entry ptree) -> (cm_entry ptree -> cm_entry ptree ->
    bool) -> (pset -> pset) -> (pset -> pset -> bool) -> (mem -> mem) -> (mem
    -> mem -> bool) -> (cm_entry -> cm_entry) -> (cm_entry -> cm_entry ->
    bool) -> cm_hc **)

let api_glue_mk_cm_hc x x0 x1 x2 x3 x4 x5 x6 =
  { hc_intern_map = x; hc_fast_eq_map = x0; hc_intern_ps = x1; hc_fast_eq_ps =
    x2; hc_intern_mem = x3; hc_fast_eq_mem = x4; hc_intern_entry = x5;
    hc_fast_eq_entry = x6 }

(** val api_glue_ps_empty : pset **)

let api_glue_ps_empty =
  ps_empty

(** val api_glue_ps_add_hc :
    (pset -> pset) -> Zarith_shim.z -> pset -> pset **)

let api_glue_ps_add_hc =
  ps_add_hc

(** val api_glue_mem_vars : mem -> var_id list **)

let api_glue_mem_vars =
  mem_vars

(** val api_glue_cm_top : cm_state **)

let api_glue_cm_top =
  cm_top

(** val api_glue_cm_is_empty : cm_state -> bool **)

let api_glue_cm_is_empty =
  cm_is_empty

(** val api_glue_cm_cardinal : cm_state -> int **)

let api_glue_cm_cardinal =
  cm_cardinal

(** val api_glue_cm_find_mem : cm_state -> base_id0 -> mem **)

let api_glue_cm_find_mem =
  cm_find_mem

(** val api_glue_cm_find_refs : cm_state -> var_id -> base_id0 list **)

let api_glue_cm_find_refs =
  cm_find_refs

(** val api_glue_cm_add_references :
    cm_state -> base_id0 -> base_id0 list -> cm_state **)

let api_glue_cm_add_references =
  cm_add_references

(** val api_glue_cm_add_references_hc :
    cm_hc -> cm_state -> base_id0 -> base_id0 list -> cm_state **)

let api_glue_cm_add_references_hc =
  cm_add_references_hc

(** val api_glue_cm_write_base : cm_state -> base_id0 -> mem -> cm_state **)

let api_glue_cm_write_base =
  cm_write_base

(** val api_glue_cm_write_base_hc :
    cm_hc -> cm_state -> base_id0 -> mem -> cm_state **)

let api_glue_cm_write_base_hc =
  cm_write_base_hc

(** val api_glue_cm_update_var_references :
    cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state -> cm_state **)

let api_glue_cm_update_var_references =
  cm_update_var_references_nodup

(** val api_glue_cm_update_var_references_hc :
    cm_hc -> cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state ->
    cm_state **)

let api_glue_cm_update_var_references_hc =
  cm_update_var_references_hc

(** val api_glue_cm_update_references :
    cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option ->
    cm_state -> cm_state **)

let api_glue_cm_update_references =
  cm_update_references

(** val api_glue_cm_update_references_hc :
    cm_hc -> cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option
    -> cm_state -> cm_state **)

let api_glue_cm_update_references_hc =
  cm_update_references_hc

(** val api_glue_cm_get : oracle -> cm_state -> cloc -> mval option **)

let api_glue_cm_get =
  cm_get

(** val api_glue_cm_extract :
    cfg -> oracle -> cm_state -> cloc -> mem option **)

let api_glue_cm_extract =
  cm_extract

(** val api_glue_cm_set :
    cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval ->
    cm_state **)

let api_glue_cm_set =
  cm_set

(** val api_glue_cm_set_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval
    -> cm_state **)

let api_glue_cm_set_hc =
  cm_set_hc

(** val api_glue_cm_replace :
    cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc ->
    cm_state **)

let api_glue_cm_replace =
  cm_replace

(** val api_glue_cm_replace_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc
    -> cm_state **)

let api_glue_cm_replace_hc =
  cm_replace_hc

(** val api_glue_cm_erase :
    cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state -> cloc ->
    bit -> cm_state **)

let api_glue_cm_erase =
  cm_erase

(** val api_glue_cm_erase_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state ->
    cloc -> bit -> cm_state **)

let api_glue_cm_erase_hc =
  cm_erase_hc

(** val api_glue_cm_reinforce :
    cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc -> cm_state
    option **)

let api_glue_cm_reinforce =
  cm_reinforce

(** val api_glue_cm_reinforce_hc :
    cm_hc -> cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc ->
    cm_state option **)

let api_glue_cm_reinforce_hc =
  cm_reinforce_hc

(** val api_glue_cm_segmentation_hint :
    cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state **)

let api_glue_cm_segmentation_hint =
  cm_segmentation_hint

(** val api_glue_cm_segmentation_hint_hc :
    cm_hc -> cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state **)

let api_glue_cm_segmentation_hint_hc =
  cm_segmentation_hint_hc

(** val api_glue_cm_remove :
    cfg -> oracle -> base_id0 -> cm_state -> cm_state **)

let api_glue_cm_remove =
  cm_remove

(** val api_glue_cm_remove_hc :
    cm_hc -> cfg -> oracle -> base_id0 -> cm_state -> cm_state **)

let api_glue_cm_remove_hc =
  cm_remove_hc

(** val api_glue_cm_set_tracking : cm_state -> base_id0 list -> cm_state **)

let api_glue_cm_set_tracking =
  cm_set_tracking

(** val api_glue_cm_set_tracking_hc :
    cm_hc -> cm_state -> base_id0 list -> cm_state **)

let api_glue_cm_set_tracking_hc =
  cm_set_tracking_hc

(** val api_glue_cm_filter_ps_hc : cm_hc -> pset -> cm_state -> cm_state **)

let api_glue_cm_filter_ps_hc =
  cm_filter_ps_hc

(** val api_glue_cm_is_included : cm_state -> cm_state -> bool **)

let api_glue_cm_is_included =
  cm_is_included

(** val api_glue_cm_is_included_hc : cm_hc -> cm_state -> cm_state -> bool **)

let api_glue_cm_is_included_hc =
  cm_is_included_hc

(** val api_glue_cm_join :
    cfg -> bioracle -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_join =
  cm_join

(** val api_glue_cm_join_hc :
    cm_hc -> cfg -> bioracle -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_join_hc =
  cm_join_hc

(** val api_glue_cm_widen :
    cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state ->
    cm_state -> cm_state **)

let api_glue_cm_widen =
  cm_widen

(** val api_glue_cm_widen_hc :
    cm_hc -> cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state
    -> cm_state -> cm_state **)

let api_glue_cm_widen_hc =
  cm_widen_hc

(** val api_glue_cm_narrow : cm_state -> cm_state -> cm_state **)

let api_glue_cm_narrow =
  cm_narrow

(** val api_glue_cm_narrow_hc : cm_hc -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_narrow_hc =
  cm_narrow_hc

(** val api_glue_cm_overwrite :
    cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_overwrite =
  cm_overwrite_sound_op

(** val api_glue_cm_overwrite_hc :
    cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_overwrite_hc =
  cm_overwrite_sound_op_hc

(** val api_glue_cm_overwrite_ps_hc :
    cm_hc -> cfg -> pset -> cm_state -> cm_state -> cm_state **)

let api_glue_cm_overwrite_ps_hc =
  cm_overwrite_ps_hc

(** val api_glue_dom_assign :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> cloc
    option -> bexp option -> dom_assigned_val -> cm_state -> cm_state **)

let api_glue_dom_assign =
  dom_assign

(** val api_glue_dom_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bexp option -> dom_assigned_val -> cm_state -> cm_state **)

let api_glue_dom_assign_hc =
  dom_assign_hc

(** val api_glue_dom_assume :
    cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval
    option) -> cm_state -> cm_state option **)

let api_glue_dom_assume =
  dom_assume

(** val api_glue_dom_assume_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval ->
    mval option) -> cm_state -> cm_state option **)

let api_glue_dom_assume_hc =
  dom_assume_hc

(** val api_glue_dom_start_call :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
    dom_arg list -> cm_state -> cm_state **)

let api_glue_dom_start_call =
  dom_start_call

(** val api_glue_dom_start_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> dom_arg list -> cm_state -> cm_state **)

let api_glue_dom_start_call_hc =
  dom_start_call_hc

(** val api_glue_dom_finalize_call :
    cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
    ((base_id0*mtyp)*mval) option -> cm_state -> cm_state **)

let api_glue_dom_finalize_call =
  dom_finalize_call

(** val api_glue_dom_finalize_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> ((base_id0*mtyp)*mval) option -> cm_state -> cm_state **)

let api_glue_dom_finalize_call_hc =
  dom_finalize_call_hc

(** val api_glue_dom_enter_scope :
    cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list -> cm_state ->
    cm_state **)

let api_glue_dom_enter_scope =
  dom_enter_scope

(** val api_glue_dom_enter_scope_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list ->
    cm_state -> cm_state **)

let api_glue_dom_enter_scope_hc =
  dom_enter_scope_hc

(** val api_glue_dom_leave_scope :
    cfg -> oracle -> base_id0 list -> cm_state -> cm_state **)

let api_glue_dom_leave_scope =
  dom_leave_scope

(** val api_glue_dom_leave_scope_hc :
    cm_hc -> cfg -> oracle -> base_id0 list -> cm_state -> cm_state **)

let api_glue_dom_leave_scope_hc =
  dom_leave_scope_hc

(** val api_glue_dom_array_partition :
    cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state **)

let api_glue_dom_array_partition =
  dom_array_partition

(** val api_glue_dom_array_partition_hc :
    cm_hc -> cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state **)

let api_glue_dom_array_partition_hc =
  dom_array_partition_hc

(** val api_glue_dom_eva_domain_scope :
    base_id0 list -> cm_state -> cm_state **)

let api_glue_dom_eva_domain_scope =
  dom_eva_domain_scope

(** val api_glue_dom_eva_domain_scope_hc :
    cm_hc -> base_id0 list -> cm_state -> cm_state **)

let api_glue_dom_eva_domain_scope_hc =
  dom_eva_domain_scope_hc

(** val api_glue_dom_memexec_reuse :
    cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let api_glue_dom_memexec_reuse =
  dom_memexec_reuse

(** val api_glue_dom_memexec_reuse_hc :
    cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state **)

let api_glue_dom_memexec_reuse_hc =
  dom_memexec_reuse_hc

(** val api_glue_cexp_bound_bounds :
    oracle -> bexp -> itv option -> (mbound*mbound) option **)

let api_glue_cexp_bound_bounds =
  md_cexp_bound_bounds

(** val api_glue_cexp_aoffset_of_raw :
    oracle -> md_raw_offset -> aoffset option **)

let api_glue_cexp_aoffset_of_raw =
  md_cexp_aoffset_of_raw

(** val api_glue_cexp_bits_pts :
    (base_id0*itv option) list -> (base_id0*itv) list option **)

let api_glue_cexp_bits_pts =
  md_cexp_bits_pts

(** val api_glue_cexp_cloc_of_var_raw :
    oracle -> base_id0 -> md_raw_offset -> cloc **)

let api_glue_cexp_cloc_of_var_raw =
  md_cexp_cloc_of_var_raw

(** val api_glue_cexp_cloc_of_mem_raw :
    comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option
    -> md_raw_offset -> (base_id0*itv option) list -> cloc option **)

let api_glue_cexp_cloc_of_mem_raw =
  md_cexp_cloc_of_mem_raw

(** val api_glue_cexp_cloc_of_bases : base_id0 list -> cloc option **)

let api_glue_cexp_cloc_of_bases =
  md_cexp_cloc_of_bases

(** val api_glue_cexp_extract_lval :
    bool -> bool -> oracle -> cm_state -> cloc option -> md_extract_res **)

let api_glue_cexp_extract_lval =
  md_cexp_extract_lval

(** val api_glue_cexp_assume_step_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> mval ->
    bool -> cm_state -> cm_state option **)

let api_glue_cexp_assume_step_hc =
  md_cexp_assume_step_hc

(** val api_glue_cexp_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> bool -> cloc option -> bexp option -> dom_assigned_val -> cm_state ->
    cm_state **)

let api_glue_cexp_assign_hc =
  md_cexp_assign_hc

(** val api_glue_cexp_start_call_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> bool -> dom_arg list -> cm_state -> cm_state **)

let api_glue_cexp_start_call_hc =
  md_cexp_start_call_hc

(** val api_glue_cexp_finalize_call_hc : bool -> cm_state -> cm_state **)

let api_glue_cexp_finalize_call_hc =
  md_cexp_finalize_call_hc

(** val api_glue_cexp_logic_assign_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bool -> cm_state -> cm_state **)

let api_glue_cexp_logic_assign_hc =
  md_cexp_logic_assign_hc

(** val api_glue_cexp_init_var_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> cloc option -> bool -> cm_state -> cm_state **)

let api_glue_cexp_init_var_hc =
  md_cexp_init_var_hc

(** val api_glue_cexp_init_var_type_hc :
    cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle
    -> base_id0 -> mtyp -> cm_state -> cm_state **)

let api_glue_cexp_init_var_type_hc =
  md_cexp_init_var_type_hc
