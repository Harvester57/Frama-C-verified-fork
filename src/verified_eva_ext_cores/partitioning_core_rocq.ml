
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y



module Nat =
 struct
  (** val divmod : int -> int -> int -> int -> int * int **)

  let rec divmod x y q u =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> (q, u))
      (fun x' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> divmod x' y (Stdlib.succ q) y)
        (fun u' -> divmod x' y q u')
        u)
      x

  (** val modulo : int -> int -> int **)

  let modulo x y =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> x)
      (fun y' ->
      (fun a b -> let d = a - b in if d < 0 then 0 else d) y'
        (snd (divmod x y' 0 y')))
      y
 end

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

type loop_marker = { lm_loop : Zarith_shim.z; lm_current : Zarith_shim.z;
                     lm_limit : Zarith_shim.z }

(** val take_n : int -> 'a1 list -> 'a1 list **)

let rec take_n cnt xs =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> match xs with
              | [] -> []
              | x :: r -> x :: (take_n k r))
    cnt

(** val cmp_lex : int -> int -> int **)

let cmp_lex c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val loop_marker_compare : loop_marker -> loop_marker -> int **)

let loop_marker_compare m1 m2 =
  cmp_lex (Zarith_shim.z_compare m1.lm_loop m2.lm_loop)
    (cmp_lex (Zarith_shim.z_compare m1.lm_current m2.lm_current)
      (Zarith_shim.z_compare m1.lm_limit m2.lm_limit))

type widen_config = { wc_delay : int; wc_period : int;
                      wc_hints : Zarith_shim.z list; wc_wfuel : int;
                      wc_nfuel : int }

type cmp_dir =
| CmpLt
| CmpLe
| CmpGt
| CmpGe
| CmpNe

type counter_kind =
| CKTemp of Zarith_shim.z
| CKVar of Zarith_shim.z

type loop_bound_spec = { lbs_counter : counter_kind; lbs_init : Zarith_shim.z;
                         lbs_bound : Zarith_shim.z; lbs_step : Zarith_shim.z;
                         lbs_cmp : cmp_dir; lbs_bits : Zarith_shim.z;
                         lbs_signed : bool; lbs_is_volatile : bool;
                         lbs_may_alias : bool; lbs_inner_modified : bool }

type unroll_decision =
| UDNoUnroll
| UDUnroll of int

(** val effective_period : widen_config -> int **)

let effective_period wc =
  Stdlib.max (Stdlib.succ 0) wc.wc_period

(** val should_widen : widen_config -> int -> bool **)

let should_widen wc iter =
  (&&)
    ((=)
      ((fun a b -> let r = a - b in if r < 0 then 0 else r) wc.wc_delay iter)
      0)
    ((=)
      (Nat.modulo
        ((fun a b -> let r = a - b in if r < 0 then 0 else r) iter
          wc.wc_delay)
        (effective_period wc))
      0)

(** val int_min_val : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_min_val bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val int_max_val : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_max_val bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val in_int_range : Zarith_shim.z -> bool -> Zarith_shim.z -> bool **)

let in_int_range bits signed x =
  (&&) (Zarith_shim.z_leb (int_min_val bits signed) x)
    (Zarith_shim.z_leb x (int_max_val bits signed))

(** val counter_at :
    Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z **)

let counter_at init step i =
  Zarith_shim.z_add init
    (Zarith_shim.z_mul
      ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        i)
      step)

(** val no_wraparound_b :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> int -> bool **)

let no_wraparound_b bits signed init step k =
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_one bits)
      (in_int_range bits signed init))
    (in_int_range bits signed (counter_at init step k))

(** val safe_unroll_precond_b : loop_bound_spec -> bool **)

let safe_unroll_precond_b spec =
  (&&)
    ((&&)
      ((&&) ((&&) (negb spec.lbs_is_volatile) (negb spec.lbs_may_alias))
        (negb spec.lbs_inner_modified))
      (Zarith_shim.z_leb Zarith_shim.z_one spec.lbs_bits))
    (negb (Zarith_shim.z_eqb spec.lbs_step Zarith_shim.z_zero))

(** val compute_trip_count : loop_bound_spec -> int option **)

let compute_trip_count spec =
  let init = spec.lbs_init in
  let bound = spec.lbs_bound in
  let step = spec.lbs_step in
  (match spec.lbs_cmp with
   | CmpLt ->
     if Zarith_shim.z_ltb Zarith_shim.z_zero step
     then if Zarith_shim.z_leb bound init
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_add (Zarith_shim.z_sub bound init) step)
                       Zarith_shim.z_one)
                     step))
     else None
   | CmpLe ->
     if Zarith_shim.z_ltb Zarith_shim.z_zero step
     then if Zarith_shim.z_ltb bound init
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_add (Zarith_shim.z_sub bound init) step)
                     step))
     else None
   | CmpGt ->
     if Zarith_shim.z_ltb step Zarith_shim.z_zero
     then let s = Zarith_shim.z_opp step in
          if Zarith_shim.z_leb init bound
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_add (Zarith_shim.z_sub init bound) s)
                       Zarith_shim.z_one)
                     s))
     else None
   | CmpGe ->
     if Zarith_shim.z_ltb step Zarith_shim.z_zero
     then let s = Zarith_shim.z_opp step in
          if Zarith_shim.z_ltb init bound
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_add (Zarith_shim.z_sub init bound) s) s))
     else None
   | CmpNe ->
     if Zarith_shim.z_eqb init bound
     then Some 0
     else if (&&)
               ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero step)
                 (Zarith_shim.z_ltb init bound))
               (Zarith_shim.z_eqb
                 (Zarith_shim.z_fmod (Zarith_shim.z_sub bound init) step)
                 Zarith_shim.z_zero)
          then Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv (Zarith_shim.z_sub bound init) step))
          else if (&&)
                    ((&&) (Zarith_shim.z_ltb step Zarith_shim.z_zero)
                      (Zarith_shim.z_ltb bound init))
                    (Zarith_shim.z_eqb
                      (Zarith_shim.z_fmod (Zarith_shim.z_sub init bound)
                        (Zarith_shim.z_opp step))
                      Zarith_shim.z_zero)
               then Some
                      ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                        (Zarith_shim.z_fdiv (Zarith_shim.z_sub init bound)
                          (Zarith_shim.z_opp step)))
               else None)

(** val auto_loop_unroll : loop_bound_spec -> int -> unroll_decision **)

let auto_loop_unroll spec limit =
  if safe_unroll_precond_b spec
  then (match compute_trip_count spec with
        | Some k ->
          if (&&)
               ((=)
                 ((fun a b -> let r = a - b in if r < 0 then 0 else r) k
                   limit)
                 0)
               (no_wraparound_b spec.lbs_bits spec.lbs_signed spec.lbs_init
                 spec.lbs_step k)
          then UDUnroll k
          else UDNoUnroll
        | None -> UDNoUnroll)
  else UDNoUnroll

(** val api_p_auto_loop_unroll :
    loop_bound_spec -> Zarith_shim.z -> unroll_decision **)

let api_p_auto_loop_unroll spec limit =
  auto_loop_unroll spec
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      limit)

(** val api_p_compute_trip_count : loop_bound_spec -> Zarith_shim.z option **)

let api_p_compute_trip_count spec =
  match compute_trip_count spec with
  | Some k ->
    Some
      ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        k)
  | None -> None

(** val api_p_no_wraparound :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let api_p_no_wraparound bits signed init step k =
  no_wraparound_b bits signed init step
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      k)

(** val api_p_should_widen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_p_should_widen delay period iter =
  should_widen { wc_delay =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      delay);
    wc_period =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      period);
    wc_hints = []; wc_wfuel = 0; wc_nfuel = 0 }
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      iter)
