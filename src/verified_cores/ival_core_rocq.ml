
module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

  let rec gcdn n a b =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun n0 ->
      Zarith_shim.z_pos_case
        (fun a' ->
        Zarith_shim.z_pos_case
          (fun b' ->
          (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ -> a)
            (fun _ ->
            gcdn n0
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                b' a')
              a)
            (fun _ ->
            gcdn n0
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                a' b')
              b)
            (Zarith_shim.z_compare a' b'))
          (fun b0 -> gcdn n0 a b0)
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun a0 ->
        Zarith_shim.z_pos_case
          (fun _ -> gcdn n0 a0 b)
          (fun b0 -> Zarith_shim.z_2p (gcdn n0 a0 b0))
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun _ -> Zarith_shim.z_one)
        a)
      n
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

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some x -> Some (f x)
| None -> None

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

(** val top : itv **)

let top =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu =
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

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t.modu) t.rem)
      (min_le_elt t.min x))
    (max_ge_elt t.max x)

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map Zarith_shim.z_opp t.max); max =
    (option_map Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val infty_lt0 : Zarith_shim.z option -> bool **)

let infty_lt0 = function
| Some a -> Zarith_shim.z_ltb a Zarith_shim.z_zero
| None -> true

(** val infty_div :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let infty_div a b =
  match a with
  | Some va ->
    (match b with
     | Some vb -> Some (Zarith_shim.z_ediv va vb)
     | None -> Some Zarith_shim.z_zero)
  | None -> None

(** val infty_neg : Zarith_shim.z option -> Zarith_shim.z option **)

let infty_neg o =
  option_map Zarith_shim.z_opp o

(** val backward_mult_pos_left :
    Zarith_shim.z -> Zarith_shim.z option -> itv -> itv **)

let backward_mult_pos_left min_right max_right result =
  let min_res = result.min in
  let max_res = result.max in
  let min_left =
    infty_div min_res
      (if infty_lt0 min_res then Some min_right else max_right)
  in
  let max_left =
    infty_div max_res
      (if infty_lt0 max_res then max_right else Some min_right)
  in
  inject_range min_left max_left

(** val backward_mult_neg_left :
    Zarith_shim.z option -> Zarith_shim.z -> itv -> itv **)

let backward_mult_neg_left min_right max_right result =
  backward_mult_pos_left (Zarith_shim.z_opp max_right) (infty_neg min_right)
    (neg result)

(** val backward_mult_int_left : itv -> itv -> itv option or_bottom **)

let backward_mult_int_left right result =
  match right.min with
  | Some a ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb b Zarith_shim.z_zero)
            then if mem Zarith_shim.z_zero result then Value None else Bottom
            else if Zarith_shim.z_gtb a Zarith_shim.z_zero
                 then Value (Some (backward_mult_pos_left a (Some b) result))
                 else if Zarith_shim.z_geb a Zarith_shim.z_zero
                      then if mem Zarith_shim.z_zero result
                           then Value None
                           else Value (Some
                                  (backward_mult_pos_left Zarith_shim.z_one
                                    (Some b) result))
                      else if Zarith_shim.z_ltb b Zarith_shim.z_zero
                           then Value (Some
                                  (backward_mult_neg_left (Some a) b result))
                           else if Zarith_shim.z_eqb b Zarith_shim.z_zero
                                then if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (backward_mult_neg_left (Some a)
                                              (Zarith_shim.z_opp
                                              Zarith_shim.z_one) result))
                                else if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (join
                                              (backward_mult_pos_left
                                                Zarith_shim.z_one (Some b)
                                                result)
                                              (backward_mult_neg_left (Some a)
                                                (Zarith_shim.z_opp
                                                Zarith_shim.z_one) result)))
     | None ->
       if Zarith_shim.z_gtb a Zarith_shim.z_zero
       then Value (Some (backward_mult_pos_left a None result))
       else if Zarith_shim.z_geb a Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_pos_left Zarith_shim.z_one None result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one None
                            result)
                          (backward_mult_neg_left (Some a) (Zarith_shim.z_opp
                            Zarith_shim.z_one) result))))
  | None ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_ltb b Zarith_shim.z_zero
       then Value (Some (backward_mult_neg_left None b result))
       else if Zarith_shim.z_eqb b Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_neg_left None (Zarith_shim.z_opp
                          Zarith_shim.z_one) result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one (Some b)
                            result)
                          (backward_mult_neg_left None (Zarith_shim.z_opp
                            Zarith_shim.z_one) result)))
     | None -> Value None)

(** val wf_bool : itv -> bool **)

let wf_bool t =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero t.modu)
            (Zarith_shim.z_leb Zarith_shim.z_zero t.rem))
          (Zarith_shim.z_ltb t.rem t.modu))
        (match t.min with
         | Some a -> Zarith_shim.z_eqb (Zarith_shim.z_fmod a t.modu) t.rem
         | None -> true))
      (match t.max with
       | Some b -> Zarith_shim.z_eqb (Zarith_shim.z_fmod b t.modu) t.rem
       | None -> true))
    (match t.min with
     | Some a ->
       (match t.max with
        | Some b -> Zarith_shim.z_leb a b
        | None -> true)
     | None -> true)

(** val cardinal : itv -> Zarith_shim.z option **)

let cardinal t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx ->
       Some
         (Zarith_shim.z_add
           (Zarith_shim.z_ediv (Zarith_shim.z_sub mx mn) t.modu)
           Zarith_shim.z_one)
     | None -> None)
  | None -> None
