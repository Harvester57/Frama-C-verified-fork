
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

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



(** val mul : int -> int -> int **)

let rec mul n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun p -> (+) m (mul p m))
    n0

(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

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

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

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

type bstring = Zarith_shim.z list

(** val bstring_prefixb : bstring -> bstring -> bool **)

let rec bstring_prefixb pre s =
  match pre with
  | [] -> true
  | x :: xs ->
    (match s with
     | [] -> false
     | y :: ys -> (&&) (Zarith_shim.z_eqb x y) (bstring_prefixb xs ys))

(** val bstring_containsb : bstring -> bstring -> bool **)

let rec bstring_containsb needle hay = match hay with
| [] -> bstring_prefixb needle []
| _ :: tl -> (||) (bstring_prefixb needle hay) (bstring_containsb needle tl)

(** val ch_tab : Zarith_shim.z **)

let ch_tab =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val ch_nl : Zarith_shim.z **)

let ch_nl =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val ch_vt : Zarith_shim.z **)

let ch_vt =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val ch_ff : Zarith_shim.z **)

let ch_ff =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val ch_cr : Zarith_shim.z **)

let ch_cr =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val ch_space : Zarith_shim.z **)

let ch_space =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_dquote : Zarith_shim.z **)

let ch_dquote =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_hash : Zarith_shim.z **)

let ch_hash =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_squote : Zarith_shim.z **)

let ch_squote =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_star : Zarith_shim.z **)

let ch_star =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_slash : Zarith_shim.z **)

let ch_slash =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val ch_0 : Zarith_shim.z **)

let ch_0 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_7 : Zarith_shim.z **)

let ch_7 =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_9 : Zarith_shim.z **)

let ch_9 =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_qmark : Zarith_shim.z **)

let ch_qmark =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_at : Zarith_shim.z **)

let ch_at =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_A : Zarith_shim.z **)

let ch_A =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_F : Zarith_shim.z **)

let ch_F =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_U : Zarith_shim.z **)

let ch_U =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_X : Zarith_shim.z **)

let ch_X =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_Z : Zarith_shim.z **)

let ch_Z =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_bslash : Zarith_shim.z **)

let ch_bslash =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_under : Zarith_shim.z **)

let ch_under =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_a : Zarith_shim.z **)

let ch_a =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_f : Zarith_shim.z **)

let ch_f =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_u : Zarith_shim.z **)

let ch_u =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_x : Zarith_shim.z **)

let ch_x =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_z : Zarith_shim.z **)

let ch_z =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_lbrace : Zarith_shim.z **)

let ch_lbrace =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_rbrace : Zarith_shim.z **)

let ch_rbrace =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val is_dec_digit : Zarith_shim.z -> bool **)

let is_dec_digit b =
  (&&) (Zarith_shim.z_leb ch_0 b) (Zarith_shim.z_leb b ch_9)

(** val is_oct_digit : Zarith_shim.z -> bool **)

let is_oct_digit b =
  (&&) (Zarith_shim.z_leb ch_0 b) (Zarith_shim.z_leb b ch_7)

(** val hex_digit_val : Zarith_shim.z -> Zarith_shim.z option **)

let hex_digit_val b =
  if (&&) (Zarith_shim.z_leb ch_0 b) (Zarith_shim.z_leb b ch_9)
  then Some (Zarith_shim.z_sub b ch_0)
  else if (&&) (Zarith_shim.z_leb ch_a b) (Zarith_shim.z_leb b ch_f)
       then Some
              (Zarith_shim.z_add (Zarith_shim.z_sub b ch_a) (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
       else if (&&) (Zarith_shim.z_leb ch_A b) (Zarith_shim.z_leb b ch_F)
            then Some
                   (Zarith_shim.z_add (Zarith_shim.z_sub b ch_A)
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     Zarith_shim.z_one))))
            else None

(** val is_ident_char : Zarith_shim.z -> bool **)

let is_ident_char b =
  (||)
    ((||)
      ((||) ((&&) (Zarith_shim.z_leb ch_a b) (Zarith_shim.z_leb b ch_z))
        ((&&) (Zarith_shim.z_leb ch_A b) (Zarith_shim.z_leb b ch_Z)))
      ((&&) (Zarith_shim.z_leb ch_0 b) (Zarith_shim.z_leb b ch_9)))
    (Zarith_shim.z_eqb b ch_under)

(** val is_c_blank : Zarith_shim.z -> bool **)

let is_c_blank b =
  (||)
    ((||)
      ((||) ((||) (Zarith_shim.z_eqb b ch_space) (Zarith_shim.z_eqb b ch_tab))
        (Zarith_shim.z_eqb b ch_vt))
      (Zarith_shim.z_eqb b ch_ff))
    (Zarith_shim.z_eqb b ch_cr)

type parse_err =
| ErrUnterminatedComment
| ErrUnterminatedString
| ErrInvalidEscape
| ErrHexOverflow
| ErrOctalOverflow
| ErrInvalidUCN
| ErrEmptyChar
| ErrUnexpectedEOF
| ErrUnexpectedToken
| ErrInconsistentRelChain
| ErrDroppedSpec
| ErrMalformedLineDir
| ErrCrash
| ErrSyntax

type 'a res =
| Ok of 'a
| Err of parse_err

type c_int_base =
| BaseDec
| BaseOct
| BaseHex
| BaseBin

type c_int_suffix =
| SufNone
| SufU
| SufL
| SufUL
| SufLL
| SufULL

type c_int_lit = { cil_base : c_int_base; cil_val : Zarith_shim.z;
                   cil_suf : c_int_suffix }

type c_int_kind =
| CIKChar
| CIKUChar
| CIKInt
| CIKUInt
| CIKLong
| CIKULong

type c_type =
| CTInt of c_int_kind
| CTPtr of c_type
| CTFn of c_type * c_type list

type c_param_decl =
| ParamNamed of Zarith_shim.z * c_type
| ParamAbstract of c_type

type c_unop =
| CUPlus
| CUMinus
| CUNot
| CUBNot

type c_binop =
| CBAdd
| CBSub
| CBMul
| CBDiv
| CBMod
| CBShl
| CBShr
| CBLt
| CBLe
| CBGt
| CBGe
| CBEq
| CBNe
| CBAnd
| CBXor
| CBOr
| CBLAnd
| CBLOr

type c_expr =
| CEConst of Zarith_shim.z
| CEVar of Zarith_shim.z
| CEUnop of c_unop * c_expr
| CEBinop of c_binop * c_expr * c_expr
| CETernary of c_expr * c_expr * c_expr

type c_tok =
| CTokInt of Zarith_shim.z
| CTokIdent of Zarith_shim.z
| CTokNamedType of Zarith_shim.z
| CTokLParen
| CTokRParen
| CTokPlus
| CTokMinus
| CTokStar
| CTokSlash
| CTokPercent
| CTokShl
| CTokShr
| CTokLt
| CTokLe
| CTokGt
| CTokGe
| CTokEqEq
| CTokNe
| CTokAmp
| CTokCaret
| CTokPipe
| CTokAmpAmp
| CTokPipePipe
| CTokBang
| CTokTilde
| CTokQMark
| CTokColon

type sym_class =
| SymIdent
| SymType

type acsl_polarity =
| PAssert
| PCheck
| PAdmit

type acsl_rel =
| ARLt
| ARLe
| ARGt
| ARGe
| AREq
| ARNe

type acsl_unop =
| AUPlus
| AUMinus
| AUNot
| AUBNot

type acsl_binop =
| ABAdd
| ABSub
| ABMul
| ABDiv
| ABMod
| ABShl
| ABShr
| ABBitAnd
| ABBitXor
| ABBitOr
| ABLAnd
| ABLXor
| ABLOr
| ABImp
| ABIff

type acsl_expr =
| AEInt of Zarith_shim.z
| AEVar of Zarith_shim.z
| AEUnop of acsl_unop * acsl_expr
| AEBinop of acsl_binop * acsl_expr * acsl_expr
| AERel of acsl_rel * acsl_expr * acsl_expr
| AEIte of acsl_expr * acsl_expr * acsl_expr
| AESizeof of acsl_expr
| AEForall of Zarith_shim.z * acsl_expr
| AEExists of Zarith_shim.z * acsl_expr
| AELet of Zarith_shim.z * acsl_expr * acsl_expr

type acsl_lex_state =
| STNormal
| STTest

type acsl_tok =
| ATokInt of Zarith_shim.z
| ATokIdent of Zarith_shim.z
| ATokCheck
| ATokAdmit
| ATokRequires
| ATokEnsures
| ATokAssert
| ATokInvariant
| ATokCheckRequires
| ATokAdmitRequires
| ATokIdentExt of Zarith_shim.z
| ATokQMark
| ATokColon
| ATokColon2
| ATokSemi
| ATokLParen
| ATokRParen
| ATokPlus
| ATokMinus
| ATokStar
| ATokSlash
| ATokPercent
| ATokBang
| ATokTilde
| ATokLt
| ATokLe
| ATokGt
| ATokGe
| ATokEqEq
| ATokNe
| ATokAmpAmp
| ATokHatHat
| ATokPipePipe
| ATokImp
| ATokIff
| ATokForall
| ATokExists
| ATokLet
| ATokEOF

type loop_clause_kind =
| LCInvariant of Zarith_shim.z
| LCAssigns of Zarith_shim.z list
| LCAllocates of Zarith_shim.z list
| LCVariant of Zarith_shim.z

type loop_annot = { la_bhvs : Zarith_shim.z list; la_kind : loop_clause_kind }

type spec_clause =
| SCRequires of Zarith_shim.z
| SCEnsures of Zarith_shim.z
| SCAssigns of Zarith_shim.z
| SCExt of Zarith_shim.z

type acsl_annot_kind =
| AKSpec of spec_clause list
| AKCodeAnnot of acsl_polarity * Zarith_shim.z
| AKDropped

(** val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec z_mem x = function
| [] -> false
| h :: tl -> (||) (Zarith_shim.z_eqb x h) (z_mem x tl)

(** val ch_1 : Zarith_shim.z **)

let ch_1 =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_B : Zarith_shim.z **)

let ch_B =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_L : Zarith_shim.z **)

let ch_L =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_b : Zarith_shim.z **)

let ch_b =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_e : Zarith_shim.z **)

let ch_e =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_l : Zarith_shim.z **)

let ch_l =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_s : Zarith_shim.z **)

let ch_s =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val c_int_max_u64 : Zarith_shim.z **)

let c_int_max_u64 =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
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
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val u64_modulus : Zarith_shim.z **)

let u64_modulus =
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
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val is_u_char : Zarith_shim.z -> bool **)

let is_u_char b =
  (||) (Zarith_shim.z_eqb b ch_u) (Zarith_shim.z_eqb b ch_U)

(** val is_l_char : Zarith_shim.z -> bool **)

let is_l_char b =
  (||) (Zarith_shim.z_eqb b ch_l) (Zarith_shim.z_eqb b ch_L)

(** val digit_val_base :
    c_int_base -> Zarith_shim.z -> Zarith_shim.z option **)

let digit_val_base base b =
  match base with
  | BaseDec ->
    if is_dec_digit b then Some (Zarith_shim.z_sub b ch_0) else None
  | BaseOct ->
    if is_oct_digit b then Some (Zarith_shim.z_sub b ch_0) else None
  | BaseHex -> hex_digit_val b
  | BaseBin ->
    if Zarith_shim.z_eqb b ch_0
    then Some Zarith_shim.z_zero
    else if Zarith_shim.z_eqb b ch_1 then Some Zarith_shim.z_one else None

(** val base_radix : c_int_base -> Zarith_shim.z **)

let base_radix = function
| BaseDec ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BaseOct ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BaseHex ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| BaseBin -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val split_digits :
    c_int_base -> bstring -> Zarith_shim.z list * bstring **)

let rec split_digits base = function
| [] -> ([], [])
| b :: tl ->
  (match digit_val_base base b with
   | Some d -> let (ds, rest) = split_digits base tl in ((d :: ds), rest)
   | None -> ([], (b :: tl)))

(** val eval_digits_acc :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec eval_digits_acc radix acc = function
| [] -> acc
| d :: tl ->
  eval_digits_acc radix (Zarith_shim.z_add (Zarith_shim.z_mul acc radix) d) tl

(** val eval_digits : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let eval_digits radix ds =
  eval_digits_acc radix Zarith_shim.z_zero ds

(** val parse_int_suffix : bstring -> c_int_suffix option **)

let parse_int_suffix = function
| [] -> Some SufNone
| c1 :: l ->
  (match l with
   | [] ->
     if is_u_char c1
     then Some SufU
     else if is_l_char c1 then Some SufL else None
   | c2 :: l0 ->
     (match l0 with
      | [] ->
        if (&&) (is_l_char c1) (Zarith_shim.z_eqb c1 c2)
        then Some SufLL
        else if (||) ((&&) (is_u_char c1) (is_l_char c2))
                  ((&&) (is_l_char c1) (is_u_char c2))
             then Some SufUL
             else None
      | c3 :: l1 ->
        (match l1 with
         | [] ->
           if (||)
                ((&&) ((&&) (is_u_char c1) (is_l_char c2))
                  (Zarith_shim.z_eqb c2 c3))
                ((&&) ((&&) (is_l_char c1) (Zarith_shim.z_eqb c1 c2))
                  (is_u_char c3))
           then Some SufULL
           else None
         | _ :: _ -> None)))

(** val finish_c_int :
    c_int_base -> Zarith_shim.z list -> bstring -> c_int_lit res **)

let finish_c_int base ds suf_bs =
  match parse_int_suffix suf_bs with
  | Some suf ->
    let v = eval_digits (base_radix base) ds in
    if Zarith_shim.z_leb v c_int_max_u64
    then Ok { cil_base = base; cil_val = v; cil_suf = suf }
    else Err ErrHexOverflow
  | None -> Err ErrSyntax

(** val lex_c_int : bstring -> c_int_lit res **)

let lex_c_int = function
| [] -> Err ErrSyntax
| b0 :: rest ->
  if Zarith_shim.z_eqb b0 ch_0
  then (match rest with
        | [] ->
          Ok { cil_base = BaseOct; cil_val = Zarith_shim.z_zero; cil_suf =
            SufNone }
        | b1 :: rest2 ->
          if (||) (Zarith_shim.z_eqb b1 ch_x) (Zarith_shim.z_eqb b1 ch_X)
          then let (ds, suf_bs) = split_digits BaseHex rest2 in
               (match ds with
                | [] -> Err ErrSyntax
                | _ :: _ -> finish_c_int BaseHex ds suf_bs)
          else if (||) (Zarith_shim.z_eqb b1 ch_b) (Zarith_shim.z_eqb b1 ch_B)
               then let (ds, suf_bs) = split_digits BaseBin rest2 in
                    (match ds with
                     | [] -> Err ErrSyntax
                     | _ :: _ -> finish_c_int BaseBin ds suf_bs)
               else let (ds, suf_bs) = split_digits BaseOct rest in
                    finish_c_int BaseOct ds suf_bs)
  else if is_dec_digit b0
       then let (ds, suf_bs) = split_digits BaseDec (b0 :: rest) in
            (match ds with
             | [] -> Err ErrSyntax
             | _ :: _ -> finish_c_int BaseDec ds suf_bs)
       else Err ErrSyntax

(** val scan_until_star_slash :
    bstring -> bstring -> (bstring * bstring) res **)

let rec scan_until_star_slash acc = function
| [] -> Err ErrUnterminatedComment
| x :: tl ->
  (match tl with
   | [] -> Err ErrUnterminatedComment
   | y :: rest ->
     if (&&) (Zarith_shim.z_eqb x ch_star) (Zarith_shim.z_eqb y ch_slash)
     then Ok ((rev acc), rest)
     else scan_until_star_slash (x :: acc) tl)

(** val scan_comment_or_annot :
    bstring -> ((bool * bstring) * bstring) res **)

let scan_comment_or_annot = function
| [] -> Err ErrSyntax
| c1 :: l ->
  (match l with
   | [] -> Err ErrSyntax
   | c2 :: rest ->
     if (&&) (Zarith_shim.z_eqb c1 ch_slash) (Zarith_shim.z_eqb c2 ch_star)
     then (match rest with
           | [] -> Err ErrUnterminatedComment
           | c3 :: rest' ->
             if Zarith_shim.z_eqb c3 ch_at
             then (match rest' with
                   | [] -> Err ErrUnterminatedComment
                   | c4 :: _ ->
                     if (||) (Zarith_shim.z_eqb c4 ch_lbrace)
                          (Zarith_shim.z_eqb c4 ch_rbrace)
                     then (match scan_until_star_slash [] rest with
                           | Ok v ->
                             let (body, rem) = v in Ok ((false, body), rem)
                           | Err e -> Err e)
                     else (match scan_until_star_slash [] rest' with
                           | Ok v ->
                             let (body, rem) = v in Ok ((true, body), rem)
                           | Err e -> Err e))
             else (match scan_until_star_slash [] rest with
                   | Ok v -> let (body, rem) = v in Ok ((false, body), rem)
                   | Err e -> Err e))
     else Err ErrSyntax)

(** val scan_comment_or_annot_upstream :
    bstring -> ((bool * bstring) * bstring) res **)

let scan_comment_or_annot_upstream = function
| [] -> Err ErrSyntax
| c1 :: l ->
  (match l with
   | [] -> Err ErrSyntax
   | c2 :: rest ->
     if (&&) (Zarith_shim.z_eqb c1 ch_slash) (Zarith_shim.z_eqb c2 ch_star)
     then (match rest with
           | [] -> Err ErrUnterminatedComment
           | c3 :: rest' ->
             if Zarith_shim.z_eqb c3 ch_at
             then (match rest' with
                   | [] -> Err ErrUnterminatedComment
                   | c4 :: rest'' ->
                     if (||) (Zarith_shim.z_eqb c4 ch_lbrace)
                          (Zarith_shim.z_eqb c4 ch_rbrace)
                     then (match scan_until_star_slash [] rest with
                           | Ok v ->
                             let (body, rem) = v in Ok ((false, body), rem)
                           | Err e -> Err e)
                     else if Zarith_shim.z_eqb c4 ch_star
                          then (match scan_until_star_slash [] rest'' with
                                | Ok v ->
                                  let (body, rem) = v in
                                  Ok ((true, body), rem)
                                | Err e -> Err e)
                          else (match scan_until_star_slash [] rest' with
                                | Ok v ->
                                  let (body, rem) = v in
                                  Ok ((true, body), rem)
                                | Err e -> Err e))
             else (match scan_until_star_slash [] rest with
                   | Ok v -> let (body, rem) = v in Ok ((false, body), rem)
                   | Err e -> Err e))
     else Err ErrSyntax)

(** val scan_linedir_body : bstring -> bstring -> (bstring * bstring) res **)

let rec scan_linedir_body acc = function
| [] -> Err ErrUnterminatedString
| b :: rest ->
  if Zarith_shim.z_eqb b ch_dquote
  then Ok ((rev acc), rest)
  else if Zarith_shim.z_eqb b ch_nl
       then Err ErrUnterminatedString
       else if Zarith_shim.z_eqb b ch_bslash
            then (match rest with
                  | [] -> Err ErrUnterminatedString
                  | b2 :: rest2 ->
                    if Zarith_shim.z_eqb b2 ch_bslash
                    then scan_linedir_body (ch_bslash :: acc) rest2
                    else if Zarith_shim.z_eqb b2 ch_dquote
                         then scan_linedir_body (ch_dquote :: acc) rest2
                         else if Zarith_shim.z_eqb b2 ch_nl
                              then Err ErrMalformedLineDir
                              else scan_linedir_body
                                     (b2 :: (ch_bslash :: acc)) rest2)
            else scan_linedir_body (b :: acc) rest

(** val scan_linedir_filename : bstring -> (bstring * bstring) res **)

let scan_linedir_filename = function
| [] -> Err ErrMalformedLineDir
| b :: rest ->
  if Zarith_shim.z_eqb b ch_dquote
  then scan_linedir_body [] rest
  else Err ErrMalformedLineDir

(** val scan_linedir_body_upstream :
    bstring -> bstring -> (bstring * bstring) res **)

let rec scan_linedir_body_upstream acc = function
| [] -> Err ErrUnterminatedString
| b :: rest ->
  if Zarith_shim.z_eqb b ch_dquote
  then Ok ((rev acc), rest)
  else if Zarith_shim.z_eqb b ch_bslash
       then (match rest with
             | [] -> Err ErrUnterminatedString
             | b2 :: rest2 ->
               if Zarith_shim.z_eqb b2 ch_dquote
               then scan_linedir_body_upstream (ch_dquote :: acc) rest2
               else scan_linedir_body_upstream (ch_bslash :: acc) rest)
       else scan_linedir_body_upstream (b :: acc) rest

(** val scan_linedir_filename_upstream :
    bstring -> (bstring * bstring) res **)

let scan_linedir_filename_upstream = function
| [] -> Err ErrMalformedLineDir
| b :: rest ->
  if Zarith_shim.z_eqb b ch_dquote
  then scan_linedir_body_upstream [] rest
  else Err ErrMalformedLineDir

(** val skip_ghost_sep : bool -> bool -> bstring -> (bool * bstring) res **)

let rec skip_ghost_sep in_cmt seen_sep = function
| [] -> if in_cmt then Err ErrUnterminatedComment else Ok (seen_sep, [])
| x :: tl ->
  if in_cmt
  then (match tl with
        | [] -> Err ErrUnterminatedComment
        | y :: rest ->
          if (&&) (Zarith_shim.z_eqb x ch_star) (Zarith_shim.z_eqb y ch_slash)
          then skip_ghost_sep false true rest
          else skip_ghost_sep true seen_sep tl)
  else if (||) (is_c_blank x) (Zarith_shim.z_eqb x ch_nl)
       then skip_ghost_sep false true tl
       else (match tl with
             | [] -> Ok (seen_sep, (x :: []))
             | y :: rest ->
               if (&&) (Zarith_shim.z_eqb x ch_slash)
                    (Zarith_shim.z_eqb y ch_star)
               then skip_ghost_sep true seen_sep rest
               else Ok (seen_sep, (x :: tl)))

(** val starts_with_else_kw : bstring -> bool **)

let starts_with_else_kw = function
| [] -> false
| c1 :: l ->
  (match l with
   | [] -> false
   | c2 :: l0 ->
     (match l0 with
      | [] -> false
      | c3 :: l1 ->
        (match l1 with
         | [] -> false
         | c4 :: rest ->
           (&&)
             ((&&)
               ((&&)
                 ((&&) (Zarith_shim.z_eqb c1 ch_e)
                   (Zarith_shim.z_eqb c2 ch_l))
                 (Zarith_shim.z_eqb c3 ch_s))
               (Zarith_shim.z_eqb c4 ch_e))
             (match rest with
              | [] -> true
              | c5 :: _ -> negb (is_ident_char c5)))))

(** val scan_ghost_else : bstring -> bool res **)

let scan_ghost_else after_ghost =
  match skip_ghost_sep false false after_ghost with
  | Ok v ->
    let (seen_sep, rest) = v in Ok ((&&) seen_sep (starts_with_else_kw rest))
  | Err e -> Err e

(** val scan_ghost_else_upstream : bstring -> bool res **)

let scan_ghost_else_upstream after_ghost =
  match skip_ghost_sep false false after_ghost with
  | Ok v ->
    let (seen_sep, rest) = v in
    if starts_with_else_kw rest
    then if seen_sep then Ok true else Err ErrCrash
    else Ok false
  | Err e -> Err e

(** val step_oneline_ghost : bool -> bool -> bool **)

let step_oneline_ghost _ _ =
  false

(** val step_oneline_ghost_upstream : bool -> bool -> bool **)

let step_oneline_ghost_upstream =
  (&&)

(** val is_utf8_cont : Zarith_shim.z -> bool **)

let is_utf8_cont b =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))) b)
    (Zarith_shim.z_leb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))))

(** val decode_utf8_codepoints : bstring -> Zarith_shim.z list res **)

let rec decode_utf8_codepoints = function
| [] -> Ok []
| b1 :: rest1 ->
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b1)
       (Zarith_shim.z_leb b1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  then (match decode_utf8_codepoints rest1 with
        | Ok cps -> Ok (b1 :: cps)
        | Err e -> Err e)
  else if (&&)
            (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
              b1)
            (Zarith_shim.z_leb b1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
       then (match rest1 with
             | [] -> Err ErrInvalidUCN
             | b2 :: rest2 ->
               if is_utf8_cont b2
               then let cp =
                      Zarith_shim.z_add
                        (Zarith_shim.z_mul
                          (Zarith_shim.z_sub b1 (Zarith_shim.z_2p
                            (Zarith_shim.z_2p (Zarith_shim.z_2p
                            (Zarith_shim.z_2p (Zarith_shim.z_2p
                            (Zarith_shim.z_2p (Zarith_shim.z_2p1
                            Zarith_shim.z_one))))))))
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          Zarith_shim.z_one)))))))
                        (Zarith_shim.z_sub b2 (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          Zarith_shim.z_one))))))))
                    in
                    (match decode_utf8_codepoints rest2 with
                     | Ok cps -> Ok (cp :: cps)
                     | Err e -> Err e)
               else Err ErrInvalidUCN)
       else if (&&)
                 (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))))) b1)
                 (Zarith_shim.z_leb b1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))))))
            then (match rest1 with
                  | [] -> Err ErrInvalidUCN
                  | b2 :: l ->
                    (match l with
                     | [] -> Err ErrInvalidUCN
                     | b3 :: rest3 ->
                       if (&&) (is_utf8_cont b2) (is_utf8_cont b3)
                       then let cp =
                              Zarith_shim.z_add
                                (Zarith_shim.z_add
                                  (Zarith_shim.z_mul
                                    (Zarith_shim.z_sub b1 (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                      Zarith_shim.z_one))))))))
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    Zarith_shim.z_one)))))))))))))
                                  (Zarith_shim.z_mul
                                    (Zarith_shim.z_sub b2 (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      Zarith_shim.z_one))))))))
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    Zarith_shim.z_one))))))))
                                (Zarith_shim.z_sub b3 (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  Zarith_shim.z_one))))))))
                            in
                            if (&&)
                                 (Zarith_shim.z_leb (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                                   Zarith_shim.z_one))))))))))) cp)
                                 (negb
                                   ((&&)
                                     (Zarith_shim.z_leb (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                       Zarith_shim.z_one))))))))))))))) cp)
                                     (Zarith_shim.z_leb cp (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                       Zarith_shim.z_one))))))))))))))))))
                            then (match decode_utf8_codepoints rest3 with
                                  | Ok cps -> Ok (cp :: cps)
                                  | Err e -> Err e)
                            else Err ErrInvalidUCN
                       else Err ErrInvalidUCN))
            else if (&&)
                      (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        Zarith_shim.z_one))))))) b1)
                      (Zarith_shim.z_leb b1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
                 then (match rest1 with
                       | [] -> Err ErrInvalidUCN
                       | b2 :: l ->
                         (match l with
                          | [] -> Err ErrInvalidUCN
                          | b3 :: l0 ->
                            (match l0 with
                             | [] -> Err ErrInvalidUCN
                             | b4 :: rest4 ->
                               if (&&)
                                    ((&&) (is_utf8_cont b2) (is_utf8_cont b3))
                                    (is_utf8_cont b4)
                               then let cp =
                                      Zarith_shim.z_add
                                        (Zarith_shim.z_add
                                          (Zarith_shim.z_add
                                            (Zarith_shim.z_mul
                                              (Zarith_shim.z_sub b1
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p1
                                                (Zarith_shim.z_2p1
                                                (Zarith_shim.z_2p1
                                                Zarith_shim.z_one))))))))
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              Zarith_shim.z_one)))))))))))))))))))
                                            (Zarith_shim.z_mul
                                              (Zarith_shim.z_sub b2
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                (Zarith_shim.z_2p
                                                Zarith_shim.z_one))))))))
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              Zarith_shim.z_one))))))))))))))
                                          (Zarith_shim.z_mul
                                            (Zarith_shim.z_sub b3
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              Zarith_shim.z_one))))))))
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            Zarith_shim.z_one))))))))
                                        (Zarith_shim.z_sub b4
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p
                                          Zarith_shim.z_one))))))))
                                    in
                                    if (&&)
                                         (Zarith_shim.z_leb (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p
                                           Zarith_shim.z_one))))))))))))))))
                                           cp)
                                         (Zarith_shim.z_leb cp
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           Zarith_shim.z_one)))))))))))))))))))))
                                    then (match decode_utf8_codepoints rest4 with
                                          | Ok cps -> Ok (cp :: cps)
                                          | Err e -> Err e)
                                    else Err ErrInvalidUCN
                               else Err ErrInvalidUCN)))
                 else Err ErrInvalidUCN

(** val decode_utf8_bytes_upstream : bstring -> Zarith_shim.z list res **)

let decode_utf8_bytes_upstream bs =
  Ok bs

(** val eval_hex_digits_res :
    Zarith_shim.z -> bstring -> Zarith_shim.z res **)

let rec eval_hex_digits_res acc = function
| [] -> Ok acc
| b :: tl ->
  (match hex_digit_val b with
   | Some d ->
     eval_hex_digits_res
       (Zarith_shim.z_add
         (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
         d)
       tl
   | None -> Err ErrInvalidEscape)

(** val decode_c_hex_escape :
    Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let decode_c_hex_escape esc_char digits max_val =
  if Zarith_shim.z_eqb esc_char ch_x
  then (match digits with
        | [] -> Err ErrInvalidEscape
        | _ :: _ ->
          (match eval_hex_digits_res Zarith_shim.z_zero digits with
           | Ok v ->
             if Zarith_shim.z_leb v max_val then Ok v else Err ErrHexOverflow
           | Err e -> Err e))
  else Err ErrInvalidEscape

(** val eval_hex_digits_u64_res :
    Zarith_shim.z -> bstring -> Zarith_shim.z res **)

let rec eval_hex_digits_u64_res acc = function
| [] -> Ok acc
| b :: tl ->
  (match hex_digit_val b with
   | Some d ->
     eval_hex_digits_u64_res
       (Zarith_shim.z_fmod
         (Zarith_shim.z_add
           (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
           d)
         u64_modulus)
       tl
   | None -> Err ErrInvalidEscape)

(** val decode_c_hex_escape_upstream :
    Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let decode_c_hex_escape_upstream esc_char digits max_val =
  if (||) (Zarith_shim.z_eqb esc_char ch_x) (Zarith_shim.z_eqb esc_char ch_X)
  then (match digits with
        | [] -> Err ErrInvalidEscape
        | _ :: _ ->
          (match eval_hex_digits_u64_res Zarith_shim.z_zero digits with
           | Ok v ->
             if Zarith_shim.z_leb v max_val then Ok v else Err ErrHexOverflow
           | Err e -> Err e))
  else Err ErrInvalidEscape

type lh_env = { lh_frames : (Zarith_shim.z * sym_class) list list;
                lh_typedef_stack : bool list }

(** val lh_empty : lh_env **)

let lh_empty =
  { lh_frames = ([] :: []); lh_typedef_stack = [] }

(** val lh_push : lh_env -> lh_env **)

let lh_push env =
  { lh_frames = ([] :: env.lh_frames); lh_typedef_stack =
    env.lh_typedef_stack }

(** val lh_pop : lh_env -> lh_env **)

let lh_pop env =
  match env.lh_frames with
  | [] -> env
  | _ :: tl -> { lh_frames = tl; lh_typedef_stack = env.lh_typedef_stack }

(** val lh_bind : Zarith_shim.z -> sym_class -> lh_env -> lh_env **)

let lh_bind id cls env =
  match env.lh_frames with
  | [] ->
    { lh_frames = (((id, cls) :: []) :: []); lh_typedef_stack =
      env.lh_typedef_stack }
  | f :: tl ->
    { lh_frames = (((id, cls) :: f) :: tl); lh_typedef_stack =
      env.lh_typedef_stack }

(** val lh_add_type : Zarith_shim.z -> lh_env -> lh_env **)

let lh_add_type id env =
  lh_bind id SymType env

(** val lh_add_ident : Zarith_shim.z -> lh_env -> lh_env **)

let lh_add_ident id env =
  lh_bind id SymIdent env

(** val frame_lookup :
    Zarith_shim.z -> (Zarith_shim.z * sym_class) list -> sym_class option **)

let rec frame_lookup id = function
| [] -> None
| p :: tl ->
  let (k, v) = p in
  if Zarith_shim.z_eqb id k then Some v else frame_lookup id tl

(** val frames_lookup :
    Zarith_shim.z -> (Zarith_shim.z * sym_class) list list -> sym_class **)

let rec frames_lookup id = function
| [] -> SymIdent
| f :: tl ->
  (match frame_lookup id f with
   | Some cls -> cls
   | None -> frames_lookup id tl)

(** val lh_classify : lh_env -> Zarith_shim.z -> sym_class **)

let lh_classify env id =
  frames_lookup id env.lh_frames

(** val lh_enter_typedef : lh_env -> bool -> lh_env **)

let lh_enter_typedef env is_td =
  { lh_frames = env.lh_frames; lh_typedef_stack =
    (is_td :: env.lh_typedef_stack) }

(** val lh_exit_typedef : lh_env -> lh_env **)

let lh_exit_typedef env =
  match env.lh_typedef_stack with
  | [] -> env
  | _ :: tl -> { lh_frames = env.lh_frames; lh_typedef_stack = tl }

(** val lh_is_typedef : lh_env -> bool **)

let lh_is_typedef env =
  match env.lh_typedef_stack with
  | [] -> false
  | b :: _ -> b

(** val lh_eval_for_scope : lh_env -> Zarith_shim.z -> lh_env **)

let lh_eval_for_scope env init_id =
  lh_pop (lh_add_ident init_id (lh_push env))

(** val lh_eval_ghost_proto : lh_env -> Zarith_shim.z list -> lh_env **)

let lh_eval_ghost_proto env param_ids =
  let env1 = lh_push env in
  let env2 = fold_left (fun e p -> lh_add_ident p e) param_ids env1 in
  lh_pop env2

type lh_env_upstream = { lhu_table : (Zarith_shim.z * sym_class) list;
                         lhu_undo : (Zarith_shim.z * sym_class option) list
                                    list;
                         lhu_typedef_decl : bool }

(** val lh_empty_upstream : lh_env_upstream **)

let lh_empty_upstream =
  { lhu_table = []; lhu_undo = ([] :: []); lhu_typedef_decl = false }

(** val assoc_lookup :
    Zarith_shim.z -> (Zarith_shim.z * sym_class) list -> sym_class option **)

let rec assoc_lookup id = function
| [] -> None
| p :: tl ->
  let (k, v) = p in
  if Zarith_shim.z_eqb id k then Some v else assoc_lookup id tl

(** val assoc_remove :
    Zarith_shim.z -> (Zarith_shim.z * sym_class) list ->
    (Zarith_shim.z * sym_class) list **)

let rec assoc_remove id = function
| [] -> []
| p :: tl ->
  let (k, v) = p in
  if Zarith_shim.z_eqb id k
  then assoc_remove id tl
  else (k, v) :: (assoc_remove id tl)

(** val assoc_set :
    Zarith_shim.z -> sym_class -> (Zarith_shim.z * sym_class) list ->
    (Zarith_shim.z * sym_class) list **)

let assoc_set id cls tbl =
  (id, cls) :: (assoc_remove id tbl)

(** val assoc_restore_one :
    (Zarith_shim.z * sym_class) list -> (Zarith_shim.z * sym_class option) ->
    (Zarith_shim.z * sym_class) list **)

let assoc_restore_one tbl = function
| (id, prev) ->
  (match prev with
   | Some cls -> assoc_set id cls tbl
   | None -> assoc_remove id tbl)

(** val lh_classify_upstream :
    lh_env_upstream -> Zarith_shim.z -> sym_class **)

let lh_classify_upstream env id =
  match assoc_lookup id env.lhu_table with
  | Some cls -> cls
  | None -> SymIdent

(** val lh_push_upstream : lh_env_upstream -> lh_env_upstream **)

let lh_push_upstream env =
  { lhu_table = env.lhu_table; lhu_undo = ([] :: env.lhu_undo);
    lhu_typedef_decl = env.lhu_typedef_decl }

(** val lh_pop_upstream : lh_env_upstream -> lh_env_upstream **)

let lh_pop_upstream env =
  match env.lhu_undo with
  | [] -> env
  | u :: tl ->
    { lhu_table = (fold_left assoc_restore_one u env.lhu_table); lhu_undo =
      tl; lhu_typedef_decl = env.lhu_typedef_decl }

(** val lh_add_type_upstream :
    Zarith_shim.z -> lh_env_upstream -> lh_env_upstream **)

let lh_add_type_upstream id env =
  { lhu_table = (assoc_set id SymType env.lhu_table); lhu_undo = env.lhu_undo;
    lhu_typedef_decl = env.lhu_typedef_decl }

(** val lh_add_ident_upstream :
    Zarith_shim.z -> lh_env_upstream -> lh_env_upstream **)

let lh_add_ident_upstream id env =
  let prev = assoc_lookup id env.lhu_table in
  let undo' =
    match env.lhu_undo with
    | [] -> ((id, prev) :: []) :: []
    | u :: tl -> ((id, prev) :: u) :: tl
  in
  { lhu_table = (assoc_set id SymIdent env.lhu_table); lhu_undo = undo';
  lhu_typedef_decl = env.lhu_typedef_decl }

(** val lh_typedef_nested_upstream : lh_env_upstream -> lh_env_upstream **)

let lh_typedef_nested_upstream env =
  { lhu_table = env.lhu_table; lhu_undo = env.lhu_undo; lhu_typedef_decl =
    false }

(** val lh_ghost_proto_upstream :
    lh_env_upstream -> Zarith_shim.z list -> lh_env_upstream **)

let lh_ghost_proto_upstream env param_ids =
  let env1 = lh_push_upstream env in
  fold_left (fun e p -> lh_add_ident_upstream p e) param_ids env1

(** val lh_for_init_upstream :
    lh_env_upstream -> Zarith_shim.z -> lh_env_upstream **)

let lh_for_init_upstream env init_id =
  lh_add_ident_upstream init_id env

(** val ch_i : Zarith_shim.z **)

let ch_i =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_l_lc : Zarith_shim.z **)

let ch_l_lc =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_n : Zarith_shim.z **)

let ch_n =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_e_lc : Zarith_shim.z **)

let ch_e_lc =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val is_hblank : Zarith_shim.z -> bool **)

let is_hblank b =
  (||) (Zarith_shim.z_eqb b ch_space) (Zarith_shim.z_eqb b ch_tab)

(** val skip_hblanks : bstring -> bstring **)

let rec skip_hblanks = function
| [] -> []
| b :: tl -> if is_hblank b then skip_hblanks tl else b :: tl

(** val skip_dec_digits : bstring -> int * bstring **)

let rec skip_dec_digits = function
| [] -> (0, [])
| b :: tl ->
  if is_dec_digit b
  then let (n0, rest) = skip_dec_digits tl in ((Stdlib.succ n0), rest)
  else (0, (b :: tl))

(** val strip_trailing_cr_rev : bstring -> bstring **)

let rec strip_trailing_cr_rev = function
| [] -> []
| b :: tl ->
  if Zarith_shim.z_eqb b ch_cr then strip_trailing_cr_rev tl else b :: tl

(** val strip_trailing_cr : bstring -> bstring **)

let strip_trailing_cr s =
  rev (strip_trailing_cr_rev (rev s))

(** val scan_ref_quoted : bstring -> bstring -> (bstring * bstring) option **)

let rec scan_ref_quoted acc = function
| [] -> None
| b :: tl ->
  if Zarith_shim.z_eqb b ch_dquote
  then Some ((rev acc), tl)
  else if Zarith_shim.z_eqb b ch_bslash
       then (match tl with
             | [] -> None
             | b2 :: tl2 ->
               if Zarith_shim.z_eqb b2 ch_bslash
               then scan_ref_quoted (ch_bslash :: acc) tl2
               else if Zarith_shim.z_eqb b2 ch_dquote
                    then scan_ref_quoted (ch_dquote :: acc) tl2
                    else scan_ref_quoted (b2 :: (ch_bslash :: acc)) tl2)
       else scan_ref_quoted (b :: acc) tl

(** val check_trailing_flags_aux : int -> bstring -> bool **)

let rec check_trailing_flags_aux fuel s =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> false)
    (fun fuel' ->
    let s1 = skip_hblanks s in
    (match s1 with
     | [] -> true
     | _ :: _ ->
       let (n0, rest) = skip_dec_digits s1 in
       ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> false)
          (fun _ ->
          match rest with
          | [] -> true
          | b :: _ ->
            if is_hblank b then check_trailing_flags_aux fuel' rest else false)
          n0)))
    fuel

(** val check_trailing_flags : bstring -> bool **)

let check_trailing_flags s =
  check_trailing_flags_aux (Stdlib.succ (length s)) s

(** val skip_optional_line_kw : bstring -> bstring **)

let skip_optional_line_kw s = match s with
| [] -> s
| c1 :: l ->
  (match l with
   | [] -> s
   | c2 :: l0 ->
     (match l0 with
      | [] -> s
      | c3 :: l1 ->
        (match l1 with
         | [] -> s
         | c4 :: l2 ->
           (match l2 with
            | [] -> s
            | b :: rest ->
              if (&&)
                   ((&&)
                     ((&&)
                       ((&&) (Zarith_shim.z_eqb c1 ch_l_lc)
                         (Zarith_shim.z_eqb c2 ch_i))
                       (Zarith_shim.z_eqb c3 ch_n))
                     (Zarith_shim.z_eqb c4 ch_e_lc))
                   (is_hblank b)
              then skip_hblanks rest
              else s))))

(** val scan_line_ref : bstring -> bstring option **)

let scan_line_ref line =
  let s0 = skip_hblanks (strip_trailing_cr line) in
  (match s0 with
   | [] -> None
   | b0 :: rest0 ->
     if Zarith_shim.z_eqb b0 ch_hash
     then let s1 = skip_optional_line_kw (skip_hblanks rest0) in
          let (ndig, rest1) = skip_dec_digits s1 in
          ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
             (fun _ -> None)
             (fun _ ->
             match rest1 with
             | [] -> None
             | b1 :: rest1' ->
               if is_hblank b1
               then (match skip_hblanks rest1' with
                     | [] -> None
                     | bq :: rest2 ->
                       if Zarith_shim.z_eqb bq ch_dquote
                       then (match scan_ref_quoted [] rest2 with
                             | Some p ->
                               let (fname, tail) = p in
                               if check_trailing_flags tail
                               then Some fname
                               else None
                             | None -> None)
                       else None)
               else None)
             ndig)
     else None)

(** val scan_ref_quoted_raw :
    bstring -> bstring -> (bstring * bstring) option **)

let rec scan_ref_quoted_raw acc = function
| [] -> None
| b :: tl ->
  if Zarith_shim.z_eqb b ch_dquote
  then Some ((rev acc), tl)
  else scan_ref_quoted_raw (b :: acc) tl

(** val check_single_flag_upstream : bstring -> bool **)

let check_single_flag_upstream = function
| [] -> false
| b :: tl ->
  if Zarith_shim.z_eqb b ch_space
  then let (n0, rest) = skip_dec_digits tl in
       ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> false)
          (fun _ -> match rest with
                    | [] -> true
                    | _ :: _ -> false)
          n0)
  else false

(** val scan_line_ref_upstream : bstring -> bstring option **)

let scan_line_ref_upstream = function
| [] -> None
| b0 :: rest0 ->
  if Zarith_shim.z_eqb b0 ch_hash
  then let s1 = skip_hblanks rest0 in
       let (ndig, rest1) = skip_dec_digits s1 in
       ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> None)
          (fun _ ->
          match rest1 with
          | [] -> None
          | b1 :: rest1' ->
            if Zarith_shim.z_eqb b1 ch_space
            then (match rest1' with
                  | [] -> None
                  | bq :: rest2 ->
                    if Zarith_shim.z_eqb bq ch_dquote
                    then (match scan_ref_quoted_raw [] rest2 with
                          | Some p ->
                            let (fname, tail) = p in
                            if check_single_flag_upstream tail
                            then Some fname
                            else None
                          | None -> None)
                    else None)
            else None)
          ndig)
  else None

(** val c_binop_info : c_tok -> (c_binop * int) option **)

let c_binop_info = function
| CTokPlus ->
  Some (CBAdd, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    0))))))))))
| CTokMinus ->
  Some (CBSub, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    0))))))))))
| CTokStar ->
  Some (CBMul, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0)))))))))))
| CTokSlash ->
  Some (CBDiv, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0)))))))))))
| CTokPercent ->
  Some (CBMod, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0)))))))))))
| CTokShl ->
  Some (CBShl, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))))))
| CTokShr ->
  Some (CBShr, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))))))
| CTokLt ->
  Some (CBLt, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ 0))))))))
| CTokLe ->
  Some (CBLe, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ 0))))))))
| CTokGt ->
  Some (CBGt, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ 0))))))))
| CTokGe ->
  Some (CBGe, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ (Stdlib.succ 0))))))))
| CTokEqEq ->
  Some (CBEq, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0)))))))
| CTokNe ->
  Some (CBNe, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0)))))))
| CTokAmp ->
  Some (CBAnd, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
    (Stdlib.succ 0))))))
| CTokCaret ->
  Some (CBXor, (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))
| CTokPipe -> Some (CBOr, (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))
| CTokAmpAmp -> Some (CBLAnd, (Stdlib.succ (Stdlib.succ 0)))
| CTokPipePipe -> Some (CBLOr, (Stdlib.succ 0))
| _ -> None

(** val c_unop_info : c_tok -> c_unop option **)

let c_unop_info = function
| CTokPlus -> Some CUPlus
| CTokMinus -> Some CUMinus
| CTokBang -> Some CUNot
| CTokTilde -> Some CUBNot
| _ -> None

(** val parse_c_prec :
    int -> int -> c_tok list -> (c_expr * c_tok list) res **)

let rec parse_c_prec fuel min_prec toks =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Err ErrUnexpectedEOF)
    (fun fuel' ->
    match parse_c_unary fuel' toks with
    | Ok v -> let (lhs, rest) = v in parse_c_loop fuel' min_prec lhs rest
    | Err e -> Err e)
    fuel

(** val parse_c_unary : int -> c_tok list -> (c_expr * c_tok list) res **)

and parse_c_unary fuel toks =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Err ErrUnexpectedEOF)
    (fun fuel' ->
    match toks with
    | [] -> Err ErrUnexpectedEOF
    | tok :: rest ->
      (match tok with
       | CTokInt v -> Ok ((CEConst v), rest)
       | CTokIdent id -> Ok ((CEVar id), rest)
       | CTokLParen ->
         (match parse_c_prec fuel' 0 rest with
          | Ok v ->
            let (e, l) = v in
            (match l with
             | [] -> Err ErrUnexpectedToken
             | c :: rest2 ->
               (match c with
                | CTokRParen -> Ok (e, rest2)
                | _ -> Err ErrUnexpectedToken))
          | Err e -> Err e)
       | _ ->
         (match c_unop_info tok with
          | Some uop ->
            (match parse_c_unary fuel' rest with
             | Ok v -> let (e, rest2) = v in Ok ((CEUnop (uop, e)), rest2)
             | Err e -> Err e)
          | None -> Err ErrUnexpectedToken)))
    fuel

(** val parse_c_loop :
    int -> int -> c_expr -> c_tok list -> (c_expr * c_tok list) res **)

and parse_c_loop fuel min_prec lhs toks =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Err ErrUnexpectedEOF)
    (fun fuel' ->
    match toks with
    | [] -> Ok (lhs, [])
    | tok :: rest ->
      (match c_binop_info tok with
       | Some p ->
         let (bop, prec) = p in
         if Nat.leb min_prec prec
         then (match parse_c_prec fuel' (Stdlib.succ prec) rest with
               | Ok v ->
                 let (rhs, rest2) = v in
                 parse_c_loop fuel' min_prec (CEBinop (bop, lhs, rhs)) rest2
               | Err e -> Err e)
         else Ok (lhs, (tok :: rest))
       | None ->
         (match tok with
          | CTokQMark ->
            if Nat.eqb min_prec 0
            then (match parse_c_prec fuel' 0 rest with
                  | Ok v ->
                    let (t_expr, l) = v in
                    (match l with
                     | [] -> Err ErrUnexpectedToken
                     | c :: rest2 ->
                       (match c with
                        | CTokColon ->
                          (match parse_c_prec fuel' 0 rest2 with
                           | Ok v0 ->
                             let (f_expr, rest3) = v0 in
                             Ok ((CETernary (lhs, t_expr, f_expr)), rest3)
                           | Err e -> Err e)
                        | _ -> Err ErrUnexpectedToken))
                  | Err e -> Err e)
            else Ok (lhs, (tok :: rest))
          | _ -> Ok (lhs, (tok :: rest)))))
    fuel

(** val parse_c_expr : c_tok list -> c_expr res **)

let parse_c_expr toks =
  match parse_c_prec
          ((+) (mul (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))) (length toks))
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0)))))
          0 toks with
  | Ok v ->
    let (e, l) = v in
    (match l with
     | [] -> Ok e
     | _ :: _ -> Err ErrUnexpectedToken)
  | Err e -> Err e

(** val eval_c_unop : c_unop -> Zarith_shim.z -> Zarith_shim.z **)

let eval_c_unop op v =
  match op with
  | CUPlus -> v
  | CUMinus -> Zarith_shim.z_opp v
  | CUNot ->
    if Zarith_shim.z_eqb v Zarith_shim.z_zero
    then Zarith_shim.z_one
    else Zarith_shim.z_zero
  | CUBNot -> Zarith_shim.z_lnot v

(** val eval_c_binop_strict :
    c_binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let eval_c_binop_strict op v1 v2 =
  match op with
  | CBAdd -> Some (Zarith_shim.z_add v1 v2)
  | CBSub -> Some (Zarith_shim.z_sub v1 v2)
  | CBMul -> Some (Zarith_shim.z_mul v1 v2)
  | CBDiv ->
    if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot v1 v2)
  | CBMod ->
    if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem v1 v2)
  | CBShl ->
    if Zarith_shim.z_ltb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftl v1 v2)
  | CBShr ->
    if Zarith_shim.z_ltb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftr v1 v2)
  | CBLt ->
    Some
      (if Zarith_shim.z_ltb v1 v2
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | CBLe ->
    Some
      (if Zarith_shim.z_leb v1 v2
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | CBGt ->
    Some
      (if Zarith_shim.z_gtb v1 v2
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | CBGe ->
    Some
      (if Zarith_shim.z_geb v1 v2
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | CBEq ->
    Some
      (if Zarith_shim.z_eqb v1 v2
       then Zarith_shim.z_one
       else Zarith_shim.z_zero)
  | CBNe ->
    Some
      (if Zarith_shim.z_eqb v1 v2
       then Zarith_shim.z_zero
       else Zarith_shim.z_one)
  | CBAnd -> Some (Zarith_shim.z_land v1 v2)
  | CBXor -> Some (Zarith_shim.z_lxor v1 v2)
  | CBOr -> Some (Zarith_shim.z_lor v1 v2)
  | CBLAnd ->
    Some
      (if Zarith_shim.z_eqb v1 Zarith_shim.z_zero
       then Zarith_shim.z_zero
       else if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
            then Zarith_shim.z_zero
            else Zarith_shim.z_one)
  | CBLOr ->
    Some
      (if Zarith_shim.z_eqb v1 Zarith_shim.z_zero
       then if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
            then Zarith_shim.z_zero
            else Zarith_shim.z_one
       else Zarith_shim.z_one)

(** val eval_c_expr :
    (Zarith_shim.z -> Zarith_shim.z) -> c_expr -> Zarith_shim.z option **)

let rec eval_c_expr env = function
| CEConst v -> Some v
| CEVar id -> Some (env id)
| CEUnop (op, e1) ->
  (match eval_c_expr env e1 with
   | Some v1 -> Some (eval_c_unop op v1)
   | None -> None)
| CEBinop (op, e1, e2) ->
  (match op with
   | CBLAnd ->
     (match eval_c_expr env e1 with
      | Some v1 ->
        if Zarith_shim.z_eqb v1 Zarith_shim.z_zero
        then Some Zarith_shim.z_zero
        else (match eval_c_expr env e2 with
              | Some v2 ->
                Some
                  (if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_one)
              | None -> None)
      | None -> None)
   | CBLOr ->
     (match eval_c_expr env e1 with
      | Some v1 ->
        if negb (Zarith_shim.z_eqb v1 Zarith_shim.z_zero)
        then Some Zarith_shim.z_one
        else (match eval_c_expr env e2 with
              | Some v2 ->
                Some
                  (if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_one)
              | None -> None)
      | None -> None)
   | _ ->
     (match eval_c_expr env e1 with
      | Some v1 ->
        (match eval_c_expr env e2 with
         | Some v2 -> eval_c_binop_strict op v1 v2
         | None -> None)
      | None -> None))
| CETernary (c, t, f) ->
  (match eval_c_expr env c with
   | Some vc ->
     if Zarith_shim.z_eqb vc Zarith_shim.z_zero
     then eval_c_expr env f
     else eval_c_expr env t
   | None -> None)

(** val parse_param_paren :
    lh_env -> c_type -> Zarith_shim.z -> c_param_decl **)

let parse_param_paren env ret_ty id =
  match lh_classify env id with
  | SymIdent -> ParamNamed (id, ret_ty)
  | SymType -> ParamAbstract (CTPtr (CTFn (ret_ty, ((CTInt CIKInt) :: []))))

(** val parse_param_paren_upstream :
    lh_env -> c_type -> Zarith_shim.z -> c_param_decl **)

let parse_param_paren_upstream _ ret_ty id =
  ParamNamed (id, ret_ty)

type c_decl_kind =
| DeclFun
| DeclTypedef
| DeclOnlyTypedef
| DeclLocalUninit

type c_stmt_item =
| StmtAssign of Zarith_shim.z
| StmtLabel of Zarith_shim.z * c_stmt_item
| StmtGhostSeq of c_stmt_item list
| StmtBlock of c_stmt_item list
| StmtContract of Zarith_shim.z * c_stmt_item

(** val attach_decl_spec :
    c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res **)

let attach_decl_spec dk = function
| Some sid ->
  (match dk with
   | DeclFun -> Ok (Some sid)
   | _ -> Err ErrDroppedSpec)
| None -> Ok None

(** val attach_decl_spec_upstream :
    c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res **)

let attach_decl_spec_upstream dk = function
| Some sid -> (match dk with
               | DeclFun -> Ok (Some sid)
               | _ -> Ok None)
| None -> Ok None

(** val attach_ghost_spec :
    Zarith_shim.z -> c_stmt_item list -> c_stmt_item **)

let attach_ghost_spec spec_id stmts =
  StmtContract (spec_id, (StmtBlock stmts))

(** val attach_ghost_spec_upstream :
    Zarith_shim.z -> c_stmt_item list -> c_stmt_item **)

let attach_ghost_spec_upstream spec_id = function
| [] -> StmtBlock []
| hd :: tl -> StmtBlock ((StmtContract (spec_id, hd)) :: tl)

(** val attach_label_spec :
    Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item **)

let attach_label_spec spec_id lbl body =
  StmtLabel (lbl, (StmtContract (spec_id, body)))

(** val attach_label_spec_upstream :
    Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item **)

let attach_label_spec_upstream spec_id lbl body =
  StmtContract (spec_id, (StmtLabel (lbl, body)))

(** val stmts_inside_contract :
    Zarith_shim.z -> c_stmt_item -> c_stmt_item list **)

let rec stmts_inside_contract sid = function
| StmtAssign _ -> []
| StmtLabel (_, body) -> stmts_inside_contract sid body
| StmtGhostSeq ss -> flat_map (stmts_inside_contract sid) ss
| StmtBlock ss -> flat_map (stmts_inside_contract sid) ss
| StmtContract (s, body) ->
  if Zarith_shim.z_eqb s sid
  then (match body with
        | StmtGhostSeq ss -> ss
        | StmtBlock ss -> ss
        | _ -> body :: [])
  else stmts_inside_contract sid body

(** val jump_target_stmt :
    Zarith_shim.z -> c_stmt_item -> c_stmt_item option **)

let rec jump_target_stmt target = function
| StmtAssign _ -> None
| StmtLabel (l, body) ->
  if Zarith_shim.z_eqb l target
  then Some body
  else jump_target_stmt target body
| StmtGhostSeq ss ->
  fold_right (fun s acc ->
    match jump_target_stmt target s with
    | Some r -> Some r
    | None -> acc) None ss
| StmtBlock ss ->
  fold_right (fun s acc ->
    match jump_target_stmt target s with
    | Some r -> Some r
    | None -> acc) None ss
| StmtContract (_, body) -> jump_target_stmt target body

(** val ch_8 : Zarith_shim.z **)

let ch_8 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val ch_C : Zarith_shim.z **)

let ch_C =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_T : Zarith_shim.z **)

let ch_T =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val ch_tilde : Zarith_shim.z **)

let ch_tilde =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

type pp_state =
| PPMain
| PPCComment
| PPCOneLine
| PPCString
| PPCChar
| PPBlockAnnot
| PPOneLineAnnot

(** val is_doxygen_brace : Zarith_shim.z -> bool **)

let is_doxygen_brace b =
  (||) (Zarith_shim.z_eqb b ch_lbrace) (Zarith_shim.z_eqb b ch_rbrace)

(** val pp_scan_go :
    pp_state -> bstring -> bstring -> (bool * bstring) list **)

let rec pp_scan_go st acc = function
| [] -> (match st with
         | PPOneLineAnnot -> (true, (rev acc)) :: []
         | _ -> [])
| c1 :: r1 ->
  (match st with
   | PPMain ->
     if Zarith_shim.z_eqb c1 ch_dquote
     then pp_scan_go PPCString [] r1
     else if Zarith_shim.z_eqb c1 ch_squote
          then pp_scan_go PPCChar [] r1
          else if Zarith_shim.z_eqb c1 ch_slash
               then (match r1 with
                     | [] -> []
                     | c2 :: r2 ->
                       if Zarith_shim.z_eqb c2 ch_slash
                       then (match r2 with
                             | [] -> []
                             | c3 :: r3 ->
                               if Zarith_shim.z_eqb c3 ch_at
                               then (match r3 with
                                     | [] -> (true, []) :: []
                                     | c4 :: r4 ->
                                       if is_doxygen_brace c4
                                       then pp_scan_go PPCOneLine [] r4
                                       else pp_scan_go PPOneLineAnnot [] r3)
                               else pp_scan_go PPCOneLine [] r2)
                       else if Zarith_shim.z_eqb c2 ch_star
                            then (match r2 with
                                  | [] -> []
                                  | c3 :: r3 ->
                                    if Zarith_shim.z_eqb c3 ch_at
                                    then (match r3 with
                                          | [] -> []
                                          | c4 :: r4 ->
                                            if is_doxygen_brace c4
                                            then pp_scan_go PPCComment [] r4
                                            else pp_scan_go PPBlockAnnot [] r3)
                                    else pp_scan_go PPCComment [] r2)
                            else pp_scan_go PPMain [] r1)
               else pp_scan_go PPMain [] r1
   | PPCComment ->
     if Zarith_shim.z_eqb c1 ch_star
     then (match r1 with
           | [] -> []
           | c2 :: r2 ->
             if Zarith_shim.z_eqb c2 ch_slash
             then pp_scan_go PPMain [] r2
             else pp_scan_go PPCComment [] r1)
     else pp_scan_go PPCComment [] r1
   | PPCOneLine ->
     if Zarith_shim.z_eqb c1 ch_nl
     then pp_scan_go PPMain [] r1
     else pp_scan_go PPCOneLine [] r1
   | PPCString ->
     if Zarith_shim.z_eqb c1 ch_bslash
     then (match r1 with
           | [] -> []
           | _ :: r2 -> pp_scan_go PPCString [] r2)
     else if Zarith_shim.z_eqb c1 ch_dquote
          then pp_scan_go PPMain [] r1
          else pp_scan_go PPCString [] r1
   | PPCChar ->
     if Zarith_shim.z_eqb c1 ch_bslash
     then (match r1 with
           | [] -> []
           | _ :: r2 -> pp_scan_go PPCChar [] r2)
     else if Zarith_shim.z_eqb c1 ch_squote
          then pp_scan_go PPMain [] r1
          else pp_scan_go PPCChar [] r1
   | PPBlockAnnot ->
     if Zarith_shim.z_eqb c1 ch_star
     then (match r1 with
           | [] -> []
           | c2 :: r2 ->
             if Zarith_shim.z_eqb c2 ch_slash
             then (false, (rev acc)) :: (pp_scan_go PPMain [] r2)
             else pp_scan_go PPBlockAnnot (c1 :: acc) r1)
     else pp_scan_go PPBlockAnnot (c1 :: acc) r1
   | PPOneLineAnnot ->
     if Zarith_shim.z_eqb c1 ch_nl
     then (true, (rev acc)) :: (pp_scan_go PPMain [] r1)
     else pp_scan_go PPOneLineAnnot (c1 :: acc) r1)

(** val pp_scan_annotations : bstring -> (bool * bstring) list **)

let pp_scan_annotations src =
  pp_scan_go PPMain [] src

(** val strip_newlines : bstring -> bstring **)

let strip_newlines s =
  filter (fun b ->
    (&&) (negb (Zarith_shim.z_eqb b ch_nl)) (negb (Zarith_shim.z_eqb b ch_cr)))
    s

(** val pp_emit_oneline : bstring -> bstring **)

let pp_emit_oneline body =
  app (ch_slash :: (ch_slash :: (ch_at :: [])))
    (app (strip_newlines body) (ch_nl :: []))

(** val pp_emit_oneline_upstream : bstring -> bstring **)

let pp_emit_oneline_upstream body =
  app (ch_slash :: (ch_star :: (ch_at :: [])))
    (app body (ch_star :: (ch_slash :: [])))

(** val strip_trailing_block_close : bstring -> bstring **)

let rec strip_trailing_block_close = function
| [] -> []
| x :: tl ->
  (match tl with
   | [] -> x :: []
   | y :: l ->
     (match l with
      | [] ->
        if (&&) (Zarith_shim.z_eqb x ch_star) (Zarith_shim.z_eqb y ch_slash)
        then []
        else x :: (y :: [])
      | _ :: _ -> x :: (strip_trailing_block_close tl)))

(** val has_premature_close : bstring -> bool **)

let has_premature_close = function
| [] -> false
| c1 :: l ->
  (match l with
   | [] -> false
   | c2 :: l0 ->
     (match l0 with
      | [] -> false
      | c3 :: rest ->
        if (&&)
             ((&&) (Zarith_shim.z_eqb c1 ch_slash)
               (Zarith_shim.z_eqb c2 ch_star))
             (Zarith_shim.z_eqb c3 ch_at)
        then bstring_containsb (ch_star :: (ch_slash :: []))
               (strip_trailing_block_close rest)
        else false))

(** val hex_digit_char : Zarith_shim.z -> Zarith_shim.z **)

let hex_digit_char n0 =
  if Zarith_shim.z_ltb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p Zarith_shim.z_one)))
  then Zarith_shim.z_add ch_0 n0
  else Zarith_shim.z_add ch_A
         (Zarith_shim.z_sub n0 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val pp_encode_byte : Zarith_shim.z -> bstring **)

let pp_encode_byte b =
  if Zarith_shim.z_eqb b ch_tilde
  then ch_tilde :: (ch_tilde :: [])
  else if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) b
       then ch_tilde :: ((hex_digit_char
                           (Zarith_shim.z_fdiv b (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: (
              (hex_digit_char
                (Zarith_shim.z_fmod b (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: []))
       else b :: []

(** val pp_encode_utf8 : bstring -> bstring **)

let rec pp_encode_utf8 = function
| [] -> []
| b :: rest -> app (pp_encode_byte b) (pp_encode_utf8 rest)

(** val pp_decode_utf8 : bstring -> bstring res **)

let rec pp_decode_utf8 = function
| [] -> Ok []
| b :: rest ->
  if Zarith_shim.z_eqb b ch_tilde
  then (match rest with
        | [] -> Err ErrInvalidEscape
        | c1 :: r1 ->
          if Zarith_shim.z_eqb c1 ch_tilde
          then (match pp_decode_utf8 r1 with
                | Ok out -> Ok (ch_tilde :: out)
                | Err e -> Err e)
          else (match r1 with
                | [] -> Err ErrInvalidEscape
                | c2 :: r2 ->
                  (match hex_digit_val c1 with
                   | Some h1 ->
                     (match hex_digit_val c2 with
                      | Some h2 ->
                        (match pp_decode_utf8 r2 with
                         | Ok out ->
                           Ok
                             ((Zarith_shim.z_add
                                (Zarith_shim.z_mul h1 (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p Zarith_shim.z_one)))))
                                h2) :: out)
                         | Err e -> Err e)
                      | None -> Err ErrInvalidEscape)
                   | None -> Err ErrInvalidEscape)))
  else (match pp_decode_utf8 rest with
        | Ok out -> Ok (b :: out)
        | Err e -> Err e)

(** val fc_utf8_prefix : bstring **)

let fc_utf8_prefix =
  ch_under :: (ch_under :: (ch_F :: (ch_C :: (ch_under :: (ch_U :: (ch_T :: (ch_F :: (ch_8 :: (ch_under :: [])))))))))

(** val dec_digits_of_byte : Zarith_shim.z -> bstring **)

let dec_digits_of_byte b =
  if Zarith_shim.z_ltb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p Zarith_shim.z_one)))
  then (Zarith_shim.z_add ch_0 b) :: []
  else if Zarith_shim.z_ltb b (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
       then (Zarith_shim.z_add ch_0
              (Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p Zarith_shim.z_one))))) :: ((Zarith_shim.z_add
                                                               ch_0
                                                               (Zarith_shim.z_fmod
                                                                 b
                                                                 (Zarith_shim.z_2p
                                                                 (Zarith_shim.z_2p1
                                                                 (Zarith_shim.z_2p
                                                                 Zarith_shim.z_one))))) :: [])
       else (Zarith_shim.z_add ch_0
              (Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))) :: ((Zarith_shim.z_add
                                                                   ch_0
                                                                   (Zarith_shim.z_fmod
                                                                    (Zarith_shim.z_fdiv
                                                                    b
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one))))
                                                                    (Zarith_shim.z_2p
                                                                    (Zarith_shim.z_2p1
                                                                    (Zarith_shim.z_2p
                                                                    Zarith_shim.z_one))))) :: (
              (Zarith_shim.z_add ch_0
                (Zarith_shim.z_fmod b (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p Zarith_shim.z_one))))) :: []))

(** val pp_encode_utf8_upstream : bstring -> bstring **)

let rec pp_encode_utf8_upstream = function
| [] -> []
| b :: rest ->
  if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))) b
  then app fc_utf8_prefix
         (app (dec_digits_of_byte b) (pp_encode_utf8_upstream rest))
  else b :: (pp_encode_utf8_upstream rest)

(** val take_dec_digits : bstring -> bstring * bstring **)

let rec take_dec_digits = function
| [] -> ([], [])
| b :: rest ->
  if is_dec_digit b
  then let (ds, rem) = take_dec_digits rest in ((b :: ds), rem)
  else ([], (b :: rest))

(** val parse_dec_digits_go : Zarith_shim.z -> bstring -> Zarith_shim.z **)

let rec parse_dec_digits_go acc = function
| [] -> acc
| d :: tl ->
  parse_dec_digits_go
    (Zarith_shim.z_add
      (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))))
      (Zarith_shim.z_sub d ch_0))
    tl

(** val drop_bytes : int -> bstring -> bstring **)

let rec drop_bytes n0 s =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> s)
    (fun n' -> match s with
               | [] -> []
               | _ :: tl -> drop_bytes n' tl)
    n0

(** val pp_decode_utf8_upstream_fuel : int -> bstring -> bstring res **)

let rec pp_decode_utf8_upstream_fuel fuel s =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match s with
              | [] -> Ok []
              | _ :: _ -> Err ErrCrash)
    (fun fuel' ->
    match s with
    | [] -> Ok []
    | b :: rest ->
      if bstring_prefixb fc_utf8_prefix s
      then let after_pre = drop_bytes (length fc_utf8_prefix) s in
           let (ds, rem) = take_dec_digits after_pre in
           (match ds with
            | [] ->
              (match pp_decode_utf8_upstream_fuel fuel' rest with
               | Ok out -> Ok (b :: out)
               | Err e -> Err e)
            | _ :: _ ->
              let v = parse_dec_digits_go Zarith_shim.z_zero ds in
              if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                   (Zarith_shim.z_ltb v (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))))))
              then (match pp_decode_utf8_upstream_fuel fuel' rem with
                    | Ok out -> Ok (v :: out)
                    | Err e -> Err e)
              else Err ErrCrash)
      else (match pp_decode_utf8_upstream_fuel fuel' rest with
            | Ok out -> Ok (b :: out)
            | Err e -> Err e))
    fuel

(** val pp_decode_utf8_upstream : bstring -> bstring res **)

let pp_decode_utf8_upstream s =
  pp_decode_utf8_upstream_fuel (length s) s

(** val pp_strip_line_directive : bstring list -> bstring list **)

let pp_strip_line_directive = function
| [] -> []
| l :: rest -> if bstring_prefixb (ch_hash :: []) l then rest else l :: rest

(** val pp_strip_line_directive_upstream : bstring list -> bstring list **)

let pp_strip_line_directive_upstream = function
| [] -> []
| _ :: rest -> rest

(** val last_byte : bstring -> Zarith_shim.z option **)

let rec last_byte = function
| [] -> None
| x :: tl -> (match tl with
              | [] -> Some x
              | _ :: _ -> last_byte tl)

(** val ends_with_bslash : bstring -> bool **)

let ends_with_bslash s =
  match last_byte s with
  | Some b -> Zarith_shim.z_eqb b ch_bslash
  | None -> false

(** val ends_with_pair : Zarith_shim.z -> Zarith_shim.z -> bstring -> bool **)

let rec ends_with_pair a b = function
| [] -> false
| x :: tl ->
  (match tl with
   | [] -> false
   | y :: l ->
     (match l with
      | [] -> (&&) (Zarith_shim.z_eqb x a) (Zarith_shim.z_eqb y b)
      | _ :: _ -> ends_with_pair a b tl))

(** val ends_with_line_splice : bstring -> bool **)

let ends_with_line_splice s =
  ends_with_pair ch_bslash ch_nl s

(** val pp_close_annot_comment : bstring -> bstring **)

let pp_close_annot_comment comment =
  if ends_with_bslash comment
  then app comment (ch_space :: (ch_nl :: []))
  else app comment (ch_nl :: [])

(** val pp_close_annot_comment_upstream : bstring -> bstring **)

let pp_close_annot_comment_upstream comment =
  app comment (ch_nl :: [])

(** val ch_bel : Zarith_shim.z **)

let ch_bel =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val ch_bs : Zarith_shim.z **)

let ch_bs =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val ch_b0 : Zarith_shim.z **)

let ch_b0 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_n0 : Zarith_shim.z **)

let ch_n0 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_r : Zarith_shim.z **)

let ch_r =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_t : Zarith_shim.z **)

let ch_t =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val ch_v : Zarith_shim.z **)

let ch_v =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val max_hex_val : bool -> Zarith_shim.z **)

let max_hex_val = function
| true ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))
| false ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val parse_hex_digits_go :
    Zarith_shim.z -> bstring -> Zarith_shim.z option **)

let rec parse_hex_digits_go acc = function
| [] -> Some acc
| d :: tl ->
  (match hex_digit_val d with
   | Some v ->
     parse_hex_digits_go
       (Zarith_shim.z_add
         (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
         v)
       tl
   | None -> None)

(** val lex_acsl_hex_escape : bstring -> bool -> Zarith_shim.z list res **)

let lex_acsl_hex_escape digits is_wide =
  match digits with
  | [] -> Err ErrInvalidEscape
  | _ :: _ ->
    (match parse_hex_digits_go Zarith_shim.z_zero digits with
     | Some v ->
       if Zarith_shim.z_leb v (max_hex_val is_wide)
       then Ok (v :: [])
       else Err ErrHexOverflow
     | None -> Err ErrInvalidEscape)

(** val lex_acsl_hex_chunks_upstream : bstring -> Zarith_shim.z list res **)

let rec lex_acsl_hex_chunks_upstream = function
| [] -> Ok []
| d1 :: l ->
  (match l with
   | [] ->
     (match hex_digit_val d1 with
      | Some v1 -> Ok (v1 :: [])
      | None -> Err ErrInvalidEscape)
   | d2 :: rest ->
     (match hex_digit_val d1 with
      | Some v1 ->
        (match hex_digit_val d2 with
         | Some v2 ->
           (match lex_acsl_hex_chunks_upstream rest with
            | Ok tl ->
              Ok
                ((Zarith_shim.z_add
                   (Zarith_shim.z_mul v1 (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))
                   v2) :: tl)
            | Err e -> Err e)
         | None -> Err ErrInvalidEscape)
      | None -> Err ErrInvalidEscape))

(** val lex_acsl_hex_escape_upstream :
    bstring -> bool -> Zarith_shim.z list res **)

let lex_acsl_hex_escape_upstream digits _ =
  match digits with
  | [] -> Err ErrInvalidEscape
  | _ :: _ -> lex_acsl_hex_chunks_upstream digits

(** val acsl_char_shift : bool -> Zarith_shim.z **)

let acsl_char_shift = function
| true ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))
| false ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))

(** val acsl_char_list_value_go :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec acsl_char_list_value_go base acc = function
| [] -> acc
| c :: tl ->
  acsl_char_list_value_go base
    (Zarith_shim.z_add (Zarith_shim.z_mul acc base) c) tl

(** val acsl_char_list_value : bool -> Zarith_shim.z list -> Zarith_shim.z **)

let acsl_char_list_value is_wide cs =
  acsl_char_list_value_go (acsl_char_shift is_wide) Zarith_shim.z_zero cs

(** val parse_oct_digits_go :
    Zarith_shim.z -> bstring -> Zarith_shim.z option **)

let rec parse_oct_digits_go acc = function
| [] -> Some acc
| d :: tl ->
  if is_oct_digit d
  then parse_oct_digits_go
         (Zarith_shim.z_add
           (Zarith_shim.z_mul acc (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))
           (Zarith_shim.z_sub d ch_0))
         tl
  else None

(** val lex_acsl_oct_escape : bstring -> Zarith_shim.z res **)

let lex_acsl_oct_escape digits = match digits with
| [] -> Err ErrInvalidEscape
| _ :: l ->
  (match l with
   | [] ->
     (match parse_oct_digits_go Zarith_shim.z_zero digits with
      | Some v ->
        if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
        then Ok v
        else Err ErrOctalOverflow
      | None -> Err ErrInvalidEscape)
   | _ :: l0 ->
     (match l0 with
      | [] ->
        (match parse_oct_digits_go Zarith_shim.z_zero digits with
         | Some v ->
           if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
           then Ok v
           else Err ErrOctalOverflow
         | None -> Err ErrInvalidEscape)
      | _ :: l1 ->
        (match l1 with
         | [] ->
           (match parse_oct_digits_go Zarith_shim.z_zero digits with
            | Some v ->
              if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))))))
              then Ok v
              else Err ErrOctalOverflow
            | None -> Err ErrInvalidEscape)
         | _ :: _ -> Err ErrInvalidEscape)))

(** val lex_acsl_oct_escape_upstream : bstring -> Zarith_shim.z res **)

let lex_acsl_oct_escape_upstream digits = match digits with
| [] -> Err ErrInvalidEscape
| _ :: l ->
  (match l with
   | [] ->
     (match parse_oct_digits_go Zarith_shim.z_zero digits with
      | Some v ->
        if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
        then Ok v
        else Err ErrCrash
      | None -> Err ErrInvalidEscape)
   | _ :: l0 ->
     (match l0 with
      | [] ->
        (match parse_oct_digits_go Zarith_shim.z_zero digits with
         | Some v ->
           if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
           then Ok v
           else Err ErrCrash
         | None -> Err ErrInvalidEscape)
      | _ :: l1 ->
        (match l1 with
         | [] ->
           (match parse_oct_digits_go Zarith_shim.z_zero digits with
            | Some v ->
              if Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))))))
              then Ok v
              else Err ErrCrash
            | None -> Err ErrInvalidEscape)
         | _ :: _ -> Err ErrInvalidEscape)))

(** val lex_acsl_hex_code : bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let lex_acsl_hex_code digits max_val =
  match digits with
  | [] -> Err ErrInvalidEscape
  | _ :: _ ->
    (match parse_hex_digits_go Zarith_shim.z_zero digits with
     | Some v ->
       if Zarith_shim.z_leb v max_val then Ok v else Err ErrHexOverflow
     | None -> Err ErrInvalidEscape)

(** val lex_acsl_oct_code : bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let lex_acsl_oct_code digits max_val =
  match digits with
  | [] -> Err ErrInvalidEscape
  | _ :: l ->
    (match l with
     | [] ->
       (match parse_oct_digits_go Zarith_shim.z_zero digits with
        | Some v ->
          if Zarith_shim.z_leb v max_val then Ok v else Err ErrOctalOverflow
        | None -> Err ErrInvalidEscape)
     | _ :: l0 ->
       (match l0 with
        | [] ->
          (match parse_oct_digits_go Zarith_shim.z_zero digits with
           | Some v ->
             if Zarith_shim.z_leb v max_val
             then Ok v
             else Err ErrOctalOverflow
           | None -> Err ErrInvalidEscape)
        | _ :: l1 ->
          (match l1 with
           | [] ->
             (match parse_oct_digits_go Zarith_shim.z_zero digits with
              | Some v ->
                if Zarith_shim.z_leb v max_val
                then Ok v
                else Err ErrOctalOverflow
              | None -> Err ErrInvalidEscape)
           | _ :: _ -> Err ErrInvalidEscape)))

(** val acsl_char_code_in_range : bool -> Zarith_shim.z -> bool **)

let acsl_char_code_in_range is_wide v =
  if is_wide
  then (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
         (Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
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
  else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
         (Zarith_shim.z_leb v (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))

(** val acsl_wchar_trunc_value :
    bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let acsl_wchar_trunc_value signed bits cs =
  if Zarith_shim.z_ltb Zarith_shim.z_zero bits
  then let m = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits in
       let raw = acsl_char_list_value_go m Zarith_shim.z_zero cs in
       let r = Zarith_shim.z_fmod raw m in
       if signed
       then if Zarith_shim.z_leb r
                 (Zarith_shim.z_sub
                   (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                     (Zarith_shim.z_sub bits Zarith_shim.z_one))
                   Zarith_shim.z_one)
            then r
            else Zarith_shim.z_sub r m
       else r
  else Zarith_shim.z_zero

(** val lex_acsl_simple_escape_opt : Zarith_shim.z -> Zarith_shim.z option **)

let lex_acsl_simple_escape_opt c =
  if Zarith_shim.z_eqb c ch_a
  then Some ch_bel
  else if Zarith_shim.z_eqb c ch_b0
       then Some ch_bs
       else if Zarith_shim.z_eqb c ch_f
            then Some ch_ff
            else if Zarith_shim.z_eqb c ch_n0
                 then Some ch_nl
                 else if Zarith_shim.z_eqb c ch_r
                      then Some ch_cr
                      else if Zarith_shim.z_eqb c ch_t
                           then Some ch_tab
                           else if Zarith_shim.z_eqb c ch_v
                                then Some ch_vt
                                else if Zarith_shim.z_eqb c ch_bslash
                                     then Some ch_bslash
                                     else if Zarith_shim.z_eqb c ch_squote
                                          then Some ch_squote
                                          else if Zarith_shim.z_eqb c
                                                    ch_dquote
                                               then Some ch_dquote
                                               else if Zarith_shim.z_eqb c
                                                         ch_qmark
                                                    then Some ch_qmark
                                                    else if Zarith_shim.z_eqb
                                                              c ch_0
                                                         then Some
                                                                Zarith_shim.z_zero
                                                         else None

(** val lex_acsl_simple_escape : Zarith_shim.z -> Zarith_shim.z res **)

let lex_acsl_simple_escape c =
  match lex_acsl_simple_escape_opt c with
  | Some v -> Ok v
  | None -> Err ErrInvalidEscape

(** val lex_acsl_simple_escape_upstream :
    Zarith_shim.z -> Zarith_shim.z list res **)

let lex_acsl_simple_escape_upstream c =
  match lex_acsl_simple_escape_opt c with
  | Some v -> Ok (v :: [])
  | None -> Ok (ch_bslash :: (c :: []))

(** val is_valid_unicode_scalar : Zarith_shim.z -> bool **)

let is_valid_unicode_scalar cp =
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero cp)
      (Zarith_shim.z_leb cp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))))))))))))))))))))
    (negb
      ((&&)
        (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))) cp)
        (Zarith_shim.z_leb cp (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))))))

(** val lex_acsl_ucn : Zarith_shim.z -> Zarith_shim.z res **)

let lex_acsl_ucn cp =
  if is_valid_unicode_scalar cp then Ok cp else Err ErrInvalidUCN

(** val lex_acsl_ucn_upstream : Zarith_shim.z -> Zarith_shim.z res **)

let lex_acsl_ucn_upstream cp =
  if is_valid_unicode_scalar cp then Ok cp else Err ErrCrash

(** val is_utf8_cont0 : Zarith_shim.z -> bool **)

let is_utf8_cont0 b =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))) b)
    (Zarith_shim.z_leb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))))

(** val lex_utf8_step : bstring -> (bstring * bstring) res **)

let lex_utf8_step = function
| [] -> Err ErrUnexpectedEOF
| b0 :: r0 ->
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b0)
       (Zarith_shim.z_leb b0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
  then Ok ((b0 :: []), r0)
  else if (&&)
            (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
              b0)
            (Zarith_shim.z_leb b0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
       then (match r0 with
             | [] -> Err ErrInvalidUCN
             | b1 :: r1 ->
               if is_utf8_cont0 b1
               then Ok ((b0 :: (b1 :: [])), r1)
               else Err ErrInvalidUCN)
       else if (&&)
                 (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))))) b0)
                 (Zarith_shim.z_leb b0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))))))
            then (match r0 with
                  | [] -> Err ErrInvalidUCN
                  | b1 :: l ->
                    (match l with
                     | [] -> Err ErrInvalidUCN
                     | b2 :: r2 ->
                       let ok_b1 =
                         if Zarith_shim.z_eqb b0 (Zarith_shim.z_2p
                              (Zarith_shim.z_2p (Zarith_shim.z_2p
                              (Zarith_shim.z_2p (Zarith_shim.z_2p
                              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                              Zarith_shim.z_one)))))))
                         then (&&)
                                (Zarith_shim.z_leb (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  Zarith_shim.z_one))))))) b1)
                                (Zarith_shim.z_leb b1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  Zarith_shim.z_one))))))))
                         else if Zarith_shim.z_eqb b0 (Zarith_shim.z_2p1
                                   (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                   Zarith_shim.z_one)))))))
                              then (&&)
                                     (Zarith_shim.z_leb (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       Zarith_shim.z_one))))))) b1)
                                     (Zarith_shim.z_leb b1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                                       Zarith_shim.z_one))))))))
                              else is_utf8_cont0 b1
                       in
                       if (&&) ok_b1 (is_utf8_cont0 b2)
                       then Ok ((b0 :: (b1 :: (b2 :: []))), r2)
                       else Err ErrInvalidUCN))
            else if (&&)
                      (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        Zarith_shim.z_one))))))) b0)
                      (Zarith_shim.z_leb b0 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
                 then (match r0 with
                       | [] -> Err ErrInvalidUCN
                       | b1 :: l ->
                         (match l with
                          | [] -> Err ErrInvalidUCN
                          | b2 :: l0 ->
                            (match l0 with
                             | [] -> Err ErrInvalidUCN
                             | b3 :: r3 ->
                               let ok_b1 =
                                 if Zarith_shim.z_eqb b0 (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                      Zarith_shim.z_one)))))))
                                 then (&&)
                                        (Zarith_shim.z_leb (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                                          Zarith_shim.z_one))))))) b1)
                                        (Zarith_shim.z_leb b1
                                          (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1
                                          (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                          Zarith_shim.z_one))))))))
                                 else if Zarith_shim.z_eqb b0
                                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           (Zarith_shim.z_2p1
                                           Zarith_shim.z_one)))))))
                                      then (&&)
                                             (Zarith_shim.z_leb
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               Zarith_shim.z_one))))))) b1)
                                             (Zarith_shim.z_leb b1
                                               (Zarith_shim.z_2p1
                                               (Zarith_shim.z_2p1
                                               (Zarith_shim.z_2p1
                                               (Zarith_shim.z_2p1
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               (Zarith_shim.z_2p
                                               Zarith_shim.z_one))))))))
                                      else is_utf8_cont0 b1
                               in
                               if (&&) ((&&) ok_b1 (is_utf8_cont0 b2))
                                    (is_utf8_cont0 b3)
                               then Ok ((b0 :: (b1 :: (b2 :: (b3 :: [])))),
                                      r3)
                               else Err ErrInvalidUCN)))
                 else Err ErrInvalidUCN

(** val take_high_bytes : bstring -> bstring * bstring **)

let rec take_high_bytes = function
| [] -> ([], [])
| b :: rest ->
  if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))) b
  then let (hi, rem) = take_high_bytes rest in ((b :: hi), rem)
  else ([], (b :: rest))

(** val lex_utf8_greedy_upstream : bstring -> (bstring * bstring) res **)

let lex_utf8_greedy_upstream = function
| [] -> Err ErrUnexpectedEOF
| b :: rest ->
  if Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))) b
  then Ok (take_high_bytes (b :: rest))
  else Ok ((b :: []), rest)

(** val pop_lex_state : acsl_lex_state list -> acsl_lex_state list **)

let pop_lex_state = function
| [] -> STNormal :: []
| _ :: l -> (match l with
             | [] -> STNormal :: []
             | h :: t -> h :: t)

(** val is_expr_continuation : acsl_tok -> bool **)

let is_expr_continuation = function
| ATokQMark -> true
| ATokSemi -> true
| ATokRParen -> true
| ATokPlus -> true
| ATokMinus -> true
| ATokStar -> true
| ATokSlash -> true
| ATokPercent -> true
| ATokLt -> true
| ATokLe -> true
| ATokGt -> true
| ATokGe -> true
| ATokEqEq -> true
| ATokNe -> true
| ATokAmpAmp -> true
| ATokHatHat -> true
| ATokPipePipe -> true
| ATokImp -> true
| ATokIff -> true
| _ -> false

(** val can_merge_polarity_requires : bool -> acsl_tok list -> bool **)

let can_merge_polarity_requires at_header rest =
  if at_header
  then (match rest with
        | [] -> false
        | next :: _ -> negb (is_expr_continuation next))
  else false

(** val step_state_verified :
    acsl_lex_state list -> acsl_tok -> (acsl_lex_state list * acsl_tok) * bool **)

let step_state_verified st t = match t with
| ATokQMark -> (((STTest :: st), ATokQMark), false)
| ATokColon ->
  (match st with
   | [] -> ((st, ATokColon), true)
   | a :: tl ->
     (match a with
      | STNormal -> ((st, ATokColon), true)
      | STTest ->
        (((match tl with
           | [] -> STNormal :: []
           | _ :: _ -> tl),
          ATokColon2), false)))
| ATokSemi -> ((st, ATokSemi), true)
| ATokLParen -> (((STNormal :: st), ATokLParen), false)
| ATokRParen -> (((pop_lex_state st), ATokRParen), false)
| _ -> ((st, t), false)

(** val lex_acsl_stream_go :
    acsl_lex_state list -> bool -> acsl_tok list -> acsl_lex_state
    list * acsl_tok list **)

let rec lex_acsl_stream_go st at_header = function
| [] -> (st, [])
| t :: r1 ->
  (match t with
   | ATokCheck ->
     (match r1 with
      | [] ->
        let (p, hdr1) = step_state_verified st t in
        let (st1, t1) = p in
        let (st', out) = lex_acsl_stream_go st1 hdr1 r1 in (st', (t1 :: out))
      | a :: rest ->
        (match a with
         | ATokRequires ->
           if can_merge_polarity_requires at_header rest
           then let (st', out) = lex_acsl_stream_go st false rest in
                (st', (ATokCheckRequires :: out))
           else let (st', out) = lex_acsl_stream_go st false r1 in
                (st', (ATokCheck :: out))
         | _ ->
           let (p, hdr1) = step_state_verified st t in
           let (st1, t1) = p in
           let (st', out) = lex_acsl_stream_go st1 hdr1 r1 in
           (st', (t1 :: out))))
   | ATokAdmit ->
     (match r1 with
      | [] ->
        let (p, hdr1) = step_state_verified st t in
        let (st1, t1) = p in
        let (st', out) = lex_acsl_stream_go st1 hdr1 r1 in (st', (t1 :: out))
      | a :: rest ->
        (match a with
         | ATokRequires ->
           if can_merge_polarity_requires at_header rest
           then let (st', out) = lex_acsl_stream_go st false rest in
                (st', (ATokAdmitRequires :: out))
           else let (st', out) = lex_acsl_stream_go st false r1 in
                (st', (ATokAdmit :: out))
         | _ ->
           let (p, hdr1) = step_state_verified st t in
           let (st1, t1) = p in
           let (st', out) = lex_acsl_stream_go st1 hdr1 r1 in
           (st', (t1 :: out))))
   | _ ->
     let (p, hdr1) = step_state_verified st t in
     let (st1, t1) = p in
     let (st', out) = lex_acsl_stream_go st1 hdr1 r1 in (st', (t1 :: out)))

(** val lex_acsl_stream_with_state :
    acsl_tok list -> acsl_lex_state list * acsl_tok list **)

let lex_acsl_stream_with_state raw =
  lex_acsl_stream_go (STNormal :: []) true raw

(** val lex_acsl_stream : acsl_tok list -> acsl_tok list **)

let lex_acsl_stream raw =
  snd (lex_acsl_stream_with_state raw)

(** val step_state_upstream :
    acsl_lex_state list -> acsl_tok -> acsl_lex_state list * acsl_tok **)

let step_state_upstream st t = match t with
| ATokQMark -> ((STTest :: st), ATokQMark)
| ATokColon ->
  (match st with
   | [] -> (st, ATokColon)
   | a :: tl ->
     (match a with
      | STNormal -> (st, ATokColon)
      | STTest ->
        ((match tl with
          | [] -> STNormal :: []
          | _ :: _ -> tl), ATokColon2)))
| ATokLParen -> ((STNormal :: st), ATokLParen)
| ATokRParen -> ((pop_lex_state st), ATokRParen)
| _ -> (st, t)

(** val lex_acsl_stream_upstream :
    acsl_lex_state list -> acsl_tok list -> acsl_lex_state list * acsl_tok
    list **)

let rec lex_acsl_stream_upstream st_in = function
| [] -> (st_in, [])
| t :: r1 ->
  (match t with
   | ATokCheck ->
     (match r1 with
      | [] ->
        let (st1, t1) = step_state_upstream st_in t in
        let (st', out) = lex_acsl_stream_upstream st1 r1 in (st', (t1 :: out))
      | t2 :: rest ->
        (match t2 with
         | ATokRequires ->
           let (st', out) = lex_acsl_stream_upstream st_in rest in
           (st', (ATokCheckRequires :: out))
         | _ ->
           let st1 = fst (step_state_upstream st_in t2) in
           let (st', out) = lex_acsl_stream_upstream st1 r1 in
           (st', (ATokCheck :: out))))
   | ATokAdmit ->
     (match r1 with
      | [] ->
        let (st1, t1) = step_state_upstream st_in t in
        let (st', out) = lex_acsl_stream_upstream st1 r1 in (st', (t1 :: out))
      | t2 :: rest ->
        (match t2 with
         | ATokRequires ->
           let (st', out) = lex_acsl_stream_upstream st_in rest in
           (st', (ATokAdmitRequires :: out))
         | _ ->
           let st1 = fst (step_state_upstream st_in t2) in
           let (st', out) = lex_acsl_stream_upstream st1 r1 in
           (st', (ATokAdmit :: out))))
   | _ ->
     let (st1, t1) = step_state_upstream st_in t in
     let (st', out) = lex_acsl_stream_upstream st1 r1 in (st', (t1 :: out)))

type rel_sense =
| RSNone
| RSLt
| RSGt
| RSEq

(** val step_rel_sense : rel_sense -> acsl_rel -> rel_sense option **)

let step_rel_sense cur = function
| ARLt -> (match cur with
           | RSGt -> None
           | _ -> Some RSLt)
| ARLe -> (match cur with
           | RSGt -> None
           | _ -> Some RSLt)
| AREq -> (match cur with
           | RSNone -> Some RSEq
           | x -> Some x)
| ARNe -> None
| _ -> (match cur with
        | RSLt -> None
        | _ -> Some RSGt)

(** val desugar_rel_chain_go :
    acsl_expr -> acsl_expr -> rel_sense -> (acsl_rel * acsl_expr) list ->
    acsl_expr res **)

let rec desugar_rel_chain_go acc prev sense = function
| [] -> Ok acc
| p :: tl ->
  let (r, next) = p in
  (match step_rel_sense sense r with
   | Some sense' ->
     desugar_rel_chain_go (AEBinop (ABLAnd, acc, (AERel (r, prev, next))))
       next sense' tl
   | None -> Err ErrInconsistentRelChain)

(** val desugar_rel_chain :
    acsl_expr -> (acsl_rel * acsl_expr) list -> acsl_expr res **)

let desugar_rel_chain first = function
| [] -> Ok first
| p :: tl ->
  let (r1, e1) = p in
  (match tl with
   | [] -> Ok (AERel (r1, first, e1))
   | _ :: _ ->
     (match step_rel_sense RSNone r1 with
      | Some s1 -> desugar_rel_chain_go (AERel (r1, first, e1)) e1 s1 tl
      | None -> Err ErrInconsistentRelChain))

(** val mk_unary_plus : acsl_expr -> acsl_expr **)

let mk_unary_plus e =
  AEUnop (AUPlus, e)

(** val mk_unary_plus_upstream : acsl_expr -> acsl_expr **)

let mk_unary_plus_upstream e =
  e

type pstate = (acsl_expr * acsl_tok list) res

(** val match_mul_op : acsl_tok -> acsl_binop option **)

let match_mul_op = function
| ATokStar -> Some ABMul
| ATokSlash -> Some ABDiv
| ATokPercent -> Some ABMod
| _ -> None

(** val match_add_op : acsl_tok -> acsl_binop option **)

let match_add_op = function
| ATokPlus -> Some ABAdd
| ATokMinus -> Some ABSub
| _ -> None

(** val match_rel_op : acsl_tok -> acsl_rel option **)

let match_rel_op = function
| ATokLt -> Some ARLt
| ATokLe -> Some ARLe
| ATokGt -> Some ARGt
| ATokGe -> Some ARGe
| ATokEqEq -> Some AREq
| ATokNe -> Some ARNe
| _ -> None

(** val match_land_op : acsl_tok -> acsl_binop option **)

let match_land_op = function
| ATokAmpAmp -> Some ABLAnd
| _ -> None

(** val match_lxor_op : acsl_tok -> acsl_binop option **)

let match_lxor_op = function
| ATokHatHat -> Some ABLXor
| _ -> None

(** val match_lor_op : acsl_tok -> acsl_binop option **)

let match_lor_op = function
| ATokPipePipe -> Some ABLOr
| _ -> None

(** val match_iff_op : acsl_tok -> acsl_binop option **)

let match_iff_op = function
| ATokIff -> Some ABIff
| _ -> None

(** val parse_primary :
    (acsl_tok list -> pstate) -> acsl_tok list -> pstate **)

let parse_primary parse_top = function
| [] -> Err ErrUnexpectedEOF
| a :: rest ->
  (match a with
   | ATokInt v -> Ok ((AEInt v), rest)
   | ATokIdent id -> Ok ((AEVar id), rest)
   | ATokLParen ->
     (match parse_top rest with
      | Ok v ->
        let (e, l) = v in
        (match l with
         | [] -> Err ErrUnexpectedToken
         | a0 :: rest' ->
           (match a0 with
            | ATokRParen -> Ok (e, rest')
            | _ -> Err ErrUnexpectedToken))
      | Err err -> Err err)
   | ATokEOF -> Err ErrUnexpectedEOF
   | _ -> Err ErrUnexpectedToken)

(** val parse_unary :
    (acsl_expr -> acsl_expr) -> int -> (acsl_tok list -> pstate) -> acsl_tok
    list -> pstate **)

let rec parse_unary mk_uplus fuel parse_top toks = match toks with
| [] -> parse_primary parse_top toks
| a :: rest ->
  (match a with
   | ATokPlus ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_unary mk_uplus fuel' parse_top rest with
        | Ok v -> let (e, rest') = v in Ok ((mk_uplus e), rest')
        | Err err -> Err err)
        fuel)
   | ATokMinus ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_unary mk_uplus fuel' parse_top rest with
        | Ok v -> let (e, rest') = v in Ok ((AEUnop (AUMinus, e)), rest')
        | Err err -> Err err)
        fuel)
   | ATokBang ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_unary mk_uplus fuel' parse_top rest with
        | Ok v -> let (e, rest') = v in Ok ((AEUnop (AUNot, e)), rest')
        | Err err -> Err err)
        fuel)
   | ATokTilde ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_unary mk_uplus fuel' parse_top rest with
        | Ok v -> let (e, rest') = v in Ok ((AEUnop (AUBNot, e)), rest')
        | Err err -> Err err)
        fuel)
   | _ -> parse_primary parse_top toks)

(** val parse_lassoc_loop :
    int -> (acsl_tok -> acsl_binop option) -> (acsl_tok list -> pstate) ->
    acsl_expr -> acsl_tok list -> pstate **)

let rec parse_lassoc_loop fuel match_op parse_rhs lhs toks = match toks with
| [] -> Ok (lhs, [])
| t :: rest ->
  (match match_op t with
   | Some op ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_rhs rest with
        | Ok v ->
          let (rhs, rest') = v in
          parse_lassoc_loop fuel' match_op parse_rhs (AEBinop (op, lhs, rhs))
            rest'
        | Err err -> Err err)
        fuel)
   | None -> Ok (lhs, toks))

(** val parse_rel_steps :
    int -> (acsl_tok list -> pstate) -> acsl_tok list ->
    ((acsl_rel * acsl_expr) list * acsl_tok list) res **)

let rec parse_rel_steps fuel parse_add toks = match toks with
| [] -> Ok ([], [])
| t :: rest ->
  (match match_rel_op t with
   | Some r ->
     ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> Err ErrSyntax)
        (fun fuel' ->
        match parse_add rest with
        | Ok v ->
          let (rhs, rest') = v in
          (match parse_rel_steps fuel' parse_add rest' with
           | Ok v0 ->
             let (steps, rest'') = v0 in Ok (((r, rhs) :: steps), rest'')
           | Err err -> Err err)
        | Err err -> Err err)
        fuel)
   | None -> Ok ([], toks))

(** val parse_imp :
    int -> (acsl_tok list -> pstate) -> acsl_tok list -> pstate **)

let rec parse_imp fuel parse_lor toks =
  match parse_lor toks with
  | Ok v ->
    let (lhs, rest) = v in
    (match rest with
     | [] -> Ok (lhs, rest)
     | a :: rest' ->
       (match a with
        | ATokImp ->
          ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
             (fun _ -> Err ErrSyntax)
             (fun fuel' ->
             match parse_imp fuel' parse_lor rest' with
             | Ok v0 ->
               let (rhs, rest'') = v0 in
               Ok ((AEBinop (ABImp, lhs, rhs)), rest'')
             | Err err -> Err err)
             fuel)
        | _ -> Ok (lhs, rest)))
  | Err err -> Err err

(** val parse_ternary :
    (acsl_tok list -> pstate) -> (acsl_tok list -> pstate) -> acsl_tok list ->
    pstate **)

let parse_ternary parse_top parse_iff toks =
  match parse_iff toks with
  | Ok v ->
    let (cond, rest) = v in
    (match rest with
     | [] -> Ok (cond, rest)
     | a :: rest1 ->
       (match a with
        | ATokQMark ->
          (match parse_top rest1 with
           | Ok v0 ->
             let (tbr, l) = v0 in
             (match l with
              | [] -> Err ErrUnexpectedToken
              | a0 :: rest2 ->
                (match a0 with
                 | ATokColon ->
                   (match parse_top rest2 with
                    | Ok v1 ->
                      let (fbr, rest3) = v1 in
                      Ok ((AEIte (cond, tbr, fbr)), rest3)
                    | Err err -> Err err)
                 | _ -> Err ErrUnexpectedToken))
           | Err err -> Err err)
        | _ -> Ok (cond, rest)))
  | Err err -> Err err

(** val parse_top_f :
    (acsl_expr -> acsl_expr) -> int -> acsl_tok list -> pstate **)

let rec parse_top_f mk_uplus fuel toks =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Err ErrSyntax)
    (fun fuel' ->
    let rec_top = parse_top_f mk_uplus fuel' in
    let p_un = parse_unary mk_uplus fuel' rec_top in
    let p_mul = fun ts ->
      match p_un ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_mul_op p_un e r
      | Err e -> Err e
    in
    let p_add = fun ts ->
      match p_mul ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_add_op p_mul e r
      | Err e -> Err e
    in
    let p_rel = fun ts ->
      match p_add ts with
      | Ok v ->
        let (first, r) = v in
        (match parse_rel_steps fuel' p_add r with
         | Ok v0 ->
           let (steps, r') = v0 in
           (match desugar_rel_chain first steps with
            | Ok e -> Ok (e, r')
            | Err e -> Err e)
         | Err e -> Err e)
      | Err e -> Err e
    in
    let p_land = fun ts ->
      match p_rel ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_land_op p_rel e r
      | Err e -> Err e
    in
    let p_lxor = fun ts ->
      match p_land ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_lxor_op p_land e r
      | Err e -> Err e
    in
    let p_lor = fun ts ->
      match p_lxor ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_lor_op p_lxor e r
      | Err e -> Err e
    in
    let p_imp = parse_imp fuel' p_lor in
    let p_iff = fun ts ->
      match p_imp ts with
      | Ok v ->
        let (e, r) = v in parse_lassoc_loop fuel' match_iff_op p_imp e r
      | Err e -> Err e
    in
    let p_tern = parse_ternary rec_top p_iff in
    (match toks with
     | [] -> p_tern toks
     | a :: l ->
       (match a with
        | ATokForall ->
          (match l with
           | [] -> Err ErrUnexpectedToken
           | a0 :: l0 ->
             (match a0 with
              | ATokIdent v ->
                (match l0 with
                 | [] -> Err ErrUnexpectedToken
                 | a1 :: rest ->
                   (match a1 with
                    | ATokIdent v0 ->
                      (match rest with
                       | [] -> Err ErrUnexpectedToken
                       | a2 :: rest0 ->
                         (match a2 with
                          | ATokSemi ->
                            (match rec_top rest0 with
                             | Ok v1 ->
                               let (body, rest') = v1 in
                               Ok ((AEForall (v0, body)), rest')
                             | Err e -> Err e)
                          | _ -> Err ErrUnexpectedToken))
                    | ATokSemi ->
                      (match rec_top rest with
                       | Ok v0 ->
                         let (body, rest') = v0 in
                         Ok ((AEForall (v, body)), rest')
                       | Err e -> Err e)
                    | _ -> Err ErrUnexpectedToken))
              | _ -> Err ErrUnexpectedToken))
        | ATokExists ->
          (match l with
           | [] -> Err ErrUnexpectedToken
           | a0 :: l0 ->
             (match a0 with
              | ATokIdent v ->
                (match l0 with
                 | [] -> Err ErrUnexpectedToken
                 | a1 :: rest ->
                   (match a1 with
                    | ATokIdent v0 ->
                      (match rest with
                       | [] -> Err ErrUnexpectedToken
                       | a2 :: rest0 ->
                         (match a2 with
                          | ATokSemi ->
                            (match rec_top rest0 with
                             | Ok v1 ->
                               let (body, rest') = v1 in
                               Ok ((AEExists (v0, body)), rest')
                             | Err e -> Err e)
                          | _ -> Err ErrUnexpectedToken))
                    | ATokSemi ->
                      (match rec_top rest with
                       | Ok v0 ->
                         let (body, rest') = v0 in
                         Ok ((AEExists (v, body)), rest')
                       | Err e -> Err e)
                    | _ -> Err ErrUnexpectedToken))
              | _ -> Err ErrUnexpectedToken))
        | ATokLet ->
          (match l with
           | [] -> Err ErrUnexpectedToken
           | a0 :: l0 ->
             (match a0 with
              | ATokIdent v ->
                (match l0 with
                 | [] -> Err ErrUnexpectedToken
                 | a1 :: rest ->
                   (match a1 with
                    | ATokColon ->
                      (match rec_top rest with
                       | Ok v0 ->
                         let (rhs, l1) = v0 in
                         (match l1 with
                          | [] -> Err ErrUnexpectedToken
                          | a2 :: rest1 ->
                            (match a2 with
                             | ATokSemi ->
                               (match rec_top rest1 with
                                | Ok v1 ->
                                  let (body, rest2) = v1 in
                                  Ok ((AELet (v, rhs, body)), rest2)
                                | Err e -> Err e)
                             | _ -> Err ErrUnexpectedToken))
                       | Err e -> Err e)
                    | ATokEqEq ->
                      (match rec_top rest with
                       | Ok v0 ->
                         let (rhs, l1) = v0 in
                         (match l1 with
                          | [] -> Err ErrUnexpectedToken
                          | a2 :: rest1 ->
                            (match a2 with
                             | ATokSemi ->
                               (match rec_top rest1 with
                                | Ok v1 ->
                                  let (body, rest2) = v1 in
                                  Ok ((AELet (v, rhs, body)), rest2)
                                | Err e -> Err e)
                             | _ -> Err ErrUnexpectedToken))
                       | Err e -> Err e)
                    | _ -> Err ErrUnexpectedToken))
              | _ -> Err ErrUnexpectedToken))
        | _ -> p_tern toks)))
    fuel

(** val parse_acsl_expr_with :
    (acsl_expr -> acsl_expr) -> acsl_tok list -> acsl_expr res **)

let parse_acsl_expr_with mk_uplus toks = match toks with
| [] -> Err ErrUnexpectedEOF
| a :: l ->
  (match a with
   | ATokEOF ->
     (match l with
      | [] -> Err ErrUnexpectedEOF
      | _ :: _ ->
        (match parse_top_f mk_uplus (Stdlib.succ (length toks)) toks with
         | Ok v ->
           let (e, l0) = v in
           (match l0 with
            | [] -> Ok e
            | a0 :: l1 ->
              (match a0 with
               | ATokEOF ->
                 (match l1 with
                  | [] -> Ok e
                  | _ :: _ -> Err ErrUnexpectedToken)
               | _ -> Err ErrUnexpectedToken))
         | Err e -> Err e))
   | _ ->
     (match parse_top_f mk_uplus (Stdlib.succ (length toks)) toks with
      | Ok v ->
        let (e, l0) = v in
        (match l0 with
         | [] -> Ok e
         | a0 :: l1 ->
           (match a0 with
            | ATokEOF ->
              (match l1 with
               | [] -> Ok e
               | _ :: _ -> Err ErrUnexpectedToken)
            | _ -> Err ErrUnexpectedToken))
      | Err e -> Err e))

(** val parse_acsl_expr : acsl_tok list -> acsl_expr res **)

let parse_acsl_expr toks =
  parse_acsl_expr_with mk_unary_plus toks

(** val parse_acsl_unary_plus_upstream : acsl_tok list -> acsl_expr res **)

let parse_acsl_unary_plus_upstream toks =
  parse_acsl_expr_with mk_unary_plus_upstream toks

(** val c_int_kind_sizeof : c_int_kind -> Zarith_shim.z **)

let c_int_kind_sizeof = function
| CIKChar -> Zarith_shim.z_one
| CIKUChar -> Zarith_shim.z_one
| CIKInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CIKUInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val c_int_promote : c_int_kind -> c_int_kind **)

let c_int_promote ik = match ik with
| CIKChar -> CIKInt
| CIKUChar -> CIKInt
| _ -> ik

(** val c_int_rank : c_int_kind -> Zarith_shim.z **)

let c_int_rank = function
| CIKChar -> Zarith_shim.z_zero
| CIKUChar -> Zarith_shim.z_one
| CIKInt -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CIKUInt -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| CIKLong -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| CIKULong -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))

(** val c_usual_arith_conv : c_int_kind -> c_int_kind -> c_int_kind **)

let c_usual_arith_conv k1 k2 =
  let p1 = c_int_promote k1 in
  let p2 = c_int_promote k2 in
  if Zarith_shim.z_leb (c_int_rank p1) (c_int_rank p2) then p2 else p1

(** val acsl_expr_type :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> c_int_kind **)

let rec acsl_expr_type ty_of_var = function
| AEVar id -> ty_of_var id
| AEUnop (op, e1) ->
  (match op with
   | AUNot -> CIKInt
   | _ -> c_int_promote (acsl_expr_type ty_of_var e1))
| AEBinop (op, e1, e2) ->
  (match op with
   | ABShl -> c_int_promote (acsl_expr_type ty_of_var e1)
   | ABShr -> c_int_promote (acsl_expr_type ty_of_var e1)
   | ABLAnd -> CIKInt
   | ABLXor -> CIKInt
   | ABLOr -> CIKInt
   | ABImp -> CIKInt
   | ABIff -> CIKInt
   | _ ->
     c_usual_arith_conv (acsl_expr_type ty_of_var e1)
       (acsl_expr_type ty_of_var e2))
| AEIte (_, t, f) ->
  c_usual_arith_conv (acsl_expr_type ty_of_var t) (acsl_expr_type ty_of_var f)
| AESizeof _ -> CIKULong
| AELet (_, _, body) -> acsl_expr_type ty_of_var body
| _ -> CIKInt

(** val acsl_sizeof_expr :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z **)

let acsl_sizeof_expr ty_of_var e =
  c_int_kind_sizeof (acsl_expr_type ty_of_var e)

(** val erase_unary_plus : acsl_expr -> acsl_expr **)

let rec erase_unary_plus = function
| AEUnop (op, e1) ->
  (match op with
   | AUPlus -> erase_unary_plus e1
   | _ -> AEUnop (op, (erase_unary_plus e1)))
| AEBinop (op, e1, e2) ->
  AEBinop (op, (erase_unary_plus e1), (erase_unary_plus e2))
| AERel (r, e1, e2) -> AERel (r, (erase_unary_plus e1), (erase_unary_plus e2))
| AEIte (c, t, f) ->
  AEIte ((erase_unary_plus c), (erase_unary_plus t), (erase_unary_plus f))
| AESizeof e1 -> AESizeof (erase_unary_plus e1)
| AEForall (v, b) -> AEForall (v, (erase_unary_plus b))
| AEExists (v, b) -> AEExists (v, (erase_unary_plus b))
| AELet (v, rhs, b) -> AELet (v, (erase_unary_plus rhs), (erase_unary_plus b))
| x -> x

(** val acsl_sizeof_expr_upstream :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z **)

let acsl_sizeof_expr_upstream ty_of_var e =
  acsl_sizeof_expr ty_of_var (erase_unary_plus e)

(** val z_to_bool : Zarith_shim.z -> bool **)

let z_to_bool v =
  negb (Zarith_shim.z_eqb v Zarith_shim.z_zero)

(** val bool_to_z : bool -> Zarith_shim.z **)

let bool_to_z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val eval_acsl_rel :
    acsl_rel -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let eval_acsl_rel r v1 v2 =
  match r with
  | ARLt -> bool_to_z (Zarith_shim.z_ltb v1 v2)
  | ARLe -> bool_to_z (Zarith_shim.z_leb v1 v2)
  | ARGt -> bool_to_z (Zarith_shim.z_gtb v1 v2)
  | ARGe -> bool_to_z (Zarith_shim.z_geb v1 v2)
  | AREq -> bool_to_z (Zarith_shim.z_eqb v1 v2)
  | ARNe -> bool_to_z (negb (Zarith_shim.z_eqb v1 v2))

(** val eval_acsl_unop : acsl_unop -> Zarith_shim.z -> Zarith_shim.z **)

let eval_acsl_unop op v =
  match op with
  | AUPlus -> v
  | AUMinus -> Zarith_shim.z_opp v
  | AUNot -> bool_to_z (Zarith_shim.z_eqb v Zarith_shim.z_zero)
  | AUBNot -> Zarith_shim.z_lnot v

(** val eval_acsl_binop :
    acsl_binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let eval_acsl_binop op v1 v2 =
  match op with
  | ABAdd -> Some (Zarith_shim.z_add v1 v2)
  | ABSub -> Some (Zarith_shim.z_sub v1 v2)
  | ABMul -> Some (Zarith_shim.z_mul v1 v2)
  | ABDiv ->
    if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot v1 v2)
  | ABMod ->
    if Zarith_shim.z_eqb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem v1 v2)
  | ABShl ->
    if Zarith_shim.z_ltb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftl v1 v2)
  | ABShr ->
    if Zarith_shim.z_ltb v2 Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftr v1 v2)
  | ABBitAnd -> Some (Zarith_shim.z_land v1 v2)
  | ABBitXor -> Some (Zarith_shim.z_lxor v1 v2)
  | ABBitOr -> Some (Zarith_shim.z_lor v1 v2)
  | ABLAnd -> Some (bool_to_z ((&&) (z_to_bool v1) (z_to_bool v2)))
  | ABLXor -> Some (bool_to_z (xorb (z_to_bool v1) (z_to_bool v2)))
  | ABLOr -> Some (bool_to_z ((||) (z_to_bool v1) (z_to_bool v2)))
  | ABImp -> Some (bool_to_z (implb (z_to_bool v1) (z_to_bool v2)))
  | ABIff -> Some (bool_to_z (eqb (z_to_bool v1) (z_to_bool v2)))

(** val eval_acsl_expr :
    (Zarith_shim.z -> Zarith_shim.z) -> acsl_expr -> Zarith_shim.z option **)

let rec eval_acsl_expr env = function
| AEInt v -> Some v
| AEVar id -> Some (env id)
| AEUnop (op, e1) ->
  (match eval_acsl_expr env e1 with
   | Some v -> Some (eval_acsl_unop op v)
   | None -> None)
| AEBinop (op, e1, e2) ->
  (match eval_acsl_expr env e1 with
   | Some v1 ->
     (match eval_acsl_expr env e2 with
      | Some v2 -> eval_acsl_binop op v1 v2
      | None -> None)
   | None -> None)
| AERel (r, e1, e2) ->
  (match eval_acsl_expr env e1 with
   | Some v1 ->
     (match eval_acsl_expr env e2 with
      | Some v2 -> Some (eval_acsl_rel r v1 v2)
      | None -> None)
   | None -> None)
| AEIte (c, t, f) ->
  (match eval_acsl_expr env c with
   | Some vc ->
     if z_to_bool vc then eval_acsl_expr env t else eval_acsl_expr env f
   | None -> None)
| AESizeof e1 -> Some (acsl_sizeof_expr (fun _ -> CIKInt) e1)
| AELet (v, rhs, body) ->
  (match eval_acsl_expr env rhs with
   | Some vr ->
     eval_acsl_expr (fun x -> if Zarith_shim.z_eqb x v then vr else env x)
       body
   | None -> None)
| _ -> None

(** val z_inter :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let z_inter xs ys =
  filter (fun x -> z_mem x ys) xs

(** val z_diff :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let z_diff xs ys =
  filter (fun x -> negb (z_mem x ys)) xs

(** val has_loop_assigns_for : Zarith_shim.z -> loop_annot list -> bool **)

let has_loop_assigns_for b annots =
  existsb (fun la ->
    match la.la_kind with
    | LCAssigns _ -> z_mem b la.la_bhvs
    | _ -> false) annots

(** val has_loop_alloc_for : Zarith_shim.z -> loop_annot list -> bool **)

let has_loop_alloc_for b annots =
  existsb (fun la ->
    match la.la_kind with
    | LCAllocates _ -> z_mem b la.la_bhvs
    | _ -> false) annots

(** val mk_opt_loop_annot :
    Zarith_shim.z list -> loop_clause_kind -> loop_annot list **)

let mk_opt_loop_annot bhvs k =
  match bhvs with
  | [] -> []
  | _ :: _ -> { la_bhvs = bhvs; la_kind = k } :: []

(** val merge_loop_annots_verified :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list option ->
    Zarith_shim.z list option -> loop_annot list -> (loop_annot
    list * Zarith_shim.z list) * Zarith_shim.z list **)

let rec merge_loop_annots_verified rem_a rem_fa a2 fa2 = function
| [] -> (([], rem_a), rem_fa)
| la :: tl ->
  (match la.la_kind with
   | LCAssigns locs1 ->
     (match a2 with
      | Some locs2 ->
        let common = z_inter la.la_bhvs rem_a in
        let only1 = z_diff la.la_bhvs rem_a in
        let rem_a' = z_diff rem_a la.la_bhvs in
        let (p, final_fa) = merge_loop_annots_verified rem_a' rem_fa a2 fa2 tl
        in
        let (tl', final_a) = p in
        (((app (mk_opt_loop_annot common (LCAssigns (app locs1 locs2)))
            (app (mk_opt_loop_annot only1 (LCAssigns locs1)) tl')),
        final_a), final_fa)
      | None ->
        let (p, final_fa) = merge_loop_annots_verified rem_a rem_fa a2 fa2 tl
        in
        let (tl', final_a) = p in (((la :: tl'), final_a), final_fa))
   | LCAllocates flocs1 ->
     (match fa2 with
      | Some flocs2 ->
        let common = z_inter la.la_bhvs rem_fa in
        let only1 = z_diff la.la_bhvs rem_fa in
        let rem_fa' = z_diff rem_fa la.la_bhvs in
        let (p, final_fa) = merge_loop_annots_verified rem_a rem_fa' a2 fa2 tl
        in
        let (tl', final_a) = p in
        (((app (mk_opt_loop_annot common (LCAllocates (app flocs1 flocs2)))
            (app (mk_opt_loop_annot only1 (LCAllocates flocs1)) tl')),
        final_a), final_fa)
      | None ->
        let (p, final_fa) = merge_loop_annots_verified rem_a rem_fa a2 fa2 tl
        in
        let (tl', final_a) = p in (((la :: tl'), final_a), final_fa))
   | _ ->
     let (p, final_fa) = merge_loop_annots_verified rem_a rem_fa a2 fa2 tl in
     let (tl', final_a) = p in (((la :: tl'), final_a), final_fa))

(** val concat_loop_assigns_alloc :
    Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list
    option -> loop_annot list -> loop_annot list **)

let concat_loop_assigns_alloc bhvs2 a2 fa2 annots =
  let (p, rem_fa) = merge_loop_annots_verified bhvs2 bhvs2 a2 fa2 annots in
  let (merged, rem_a) = p in
  let tail_a =
    match a2 with
    | Some locs2 -> mk_opt_loop_annot rem_a (LCAssigns locs2)
    | None -> []
  in
  let tail_fa =
    match fa2 with
    | Some flocs2 -> mk_opt_loop_annot rem_fa (LCAllocates flocs2)
    | None -> []
  in
  app merged (app tail_a tail_fa)

(** val merge_loop_annots_upstream :
    Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list
    option -> loop_annot list -> loop_annot list * Zarith_shim.z list **)

let rec merge_loop_annots_upstream rem a2 fa2 = function
| [] -> ([], rem)
| la :: tl ->
  (match la.la_kind with
   | LCAssigns locs1 ->
     (match a2 with
      | Some locs2 ->
        let common = z_inter la.la_bhvs rem in
        let only1 = z_diff la.la_bhvs rem in
        let rem' = z_diff rem la.la_bhvs in
        let (tl', final_rem) = merge_loop_annots_upstream rem' a2 fa2 tl in
        ((app (mk_opt_loop_annot common (LCAssigns (app locs1 locs2)))
           (app (mk_opt_loop_annot only1 (LCAssigns locs1)) tl')),
        final_rem)
      | None ->
        let (tl', final_rem) = merge_loop_annots_upstream rem a2 fa2 tl in
        ((la :: tl'), final_rem))
   | LCAllocates flocs1 ->
     (match fa2 with
      | Some flocs2 ->
        let common = z_inter la.la_bhvs rem in
        let only1 = z_diff la.la_bhvs rem in
        let rem' = z_diff rem la.la_bhvs in
        let (tl', final_rem) = merge_loop_annots_upstream rem' a2 fa2 tl in
        ((app (mk_opt_loop_annot common (LCAllocates (app flocs1 flocs2)))
           (app (mk_opt_loop_annot only1 (LCAllocates flocs1)) tl')),
        final_rem)
      | None ->
        let (tl', final_rem) = merge_loop_annots_upstream rem a2 fa2 tl in
        ((la :: tl'), final_rem))
   | _ ->
     let (tl', final_rem) = merge_loop_annots_upstream rem a2 fa2 tl in
     ((la :: tl'), final_rem))

(** val concat_loop_assigns_alloc_upstream :
    Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list
    option -> loop_annot list -> loop_annot list **)

let concat_loop_assigns_alloc_upstream bhvs2 a2 fa2 annots =
  let (merged, rem) = merge_loop_annots_upstream bhvs2 a2 fa2 annots in
  let tail_a =
    match a2 with
    | Some locs2 -> mk_opt_loop_annot rem (LCAssigns locs2)
    | None -> []
  in
  let tail_fa =
    match fa2 with
    | Some flocs2 -> mk_opt_loop_annot rem (LCAllocates flocs2)
    | None -> []
  in
  app merged (app tail_a tail_fa)

(** val is_non_ext_clause : spec_clause -> bool **)

let is_non_ext_clause = function
| SCExt _ -> false
| _ -> true

(** val filter_non_ext_clauses : spec_clause list -> spec_clause list **)

let filter_non_ext_clauses clauses =
  filter is_non_ext_clause clauses

(** val classify_acsl_annot : spec_clause list -> acsl_annot_kind **)

let classify_acsl_annot clauses = match clauses with
| [] -> AKDropped
| _ :: _ -> AKSpec (filter_non_ext_clauses clauses)

(** val classify_acsl_annot_upstream : spec_clause list -> acsl_annot_kind **)

let classify_acsl_annot_upstream clauses = match clauses with
| [] -> AKDropped
| s :: _ ->
  (match s with
   | SCExt _ -> AKDropped
   | _ -> AKSpec (filter_non_ext_clauses clauses))

(** val ch_3 : Zarith_shim.z **)

let ch_3 =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val escape_acsl_label : bstring -> bstring **)

let rec escape_acsl_label = function
| [] -> []
| c :: tl ->
  if (||) (Zarith_shim.z_eqb c ch_squote) (Zarith_shim.z_eqb c ch_dquote)
  then ch_bslash :: (c :: (escape_acsl_label tl))
  else c :: (escape_acsl_label tl)

(** val escape_acsl_label_upstream : bstring -> bstring **)

let rec escape_acsl_label_upstream = function
| [] -> []
| c1 :: rest ->
  (match rest with
   | [] -> c1 :: []
   | c2 :: tl ->
     if (&&) (negb (Zarith_shim.z_eqb c1 ch_bslash))
          (Zarith_shim.z_eqb c2 ch_squote)
     then c1 :: (ch_bslash :: (ch_3 :: (escape_acsl_label_upstream tl)))
     else if (&&) (negb (Zarith_shim.z_eqb c1 ch_bslash))
               (Zarith_shim.z_eqb c2 ch_dquote)
          then c1 :: (ch_bslash :: (ch_dquote :: (escape_acsl_label_upstream
                                                   tl)))
          else c1 :: (escape_acsl_label_upstream rest))

type tvar_env = Zarith_shim.z list list

(** val tvar_in_env : Zarith_shim.z -> tvar_env -> bool **)

let tvar_in_env v env =
  existsb (fun frame -> z_mem v frame) env

(** val check_case_tvars : tvar_env -> Zarith_shim.z list -> bool **)

let check_case_tvars env used =
  forallb (fun v -> tvar_in_env v env) used

(** val check_all_cases_tvars :
    tvar_env -> Zarith_shim.z list list -> bool **)

let check_all_cases_tvars env cases_used =
  forallb (check_case_tvars env) cases_used

(** val parse_inductive_cases_in_env :
    tvar_env -> Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z
    list res * tvar_env **)

let parse_inductive_cases_in_env outer tvars cases_used_tvars =
  let inner = tvars :: outer in
  if check_all_cases_tvars inner cases_used_tvars
  then ((Ok tvars), outer)
  else ((Err ErrSyntax), outer)

(** val parse_inductive_cases :
    Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res **)

let parse_inductive_cases tvars cases_used_tvars =
  fst (parse_inductive_cases_in_env [] tvars cases_used_tvars)

(** val parse_inductive_cases_upstream_in_env :
    tvar_env -> Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z
    list res * tvar_env **)

let parse_inductive_cases_upstream_in_env outer tvars cases_used_tvars =
  if check_all_cases_tvars outer cases_used_tvars
  then ((Ok tvars), outer)
  else ((Err ErrSyntax), outer)

(** val parse_inductive_cases_upstream :
    Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res **)

let parse_inductive_cases_upstream tvars cases_used_tvars =
  fst (parse_inductive_cases_upstream_in_env [] tvars cases_used_tvars)

(** val assoc_z_lookup :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z **)

let rec assoc_z_lookup k = function
| [] -> Zarith_shim.z_zero
| p :: tl ->
  let (id, v) = p in if Zarith_shim.z_eqb k id then v else assoc_z_lookup k tl

(** val assoc_ty_lookup :
    Zarith_shim.z -> (Zarith_shim.z * c_int_kind) list -> c_int_kind **)

let rec assoc_ty_lookup k = function
| [] -> CIKInt
| p :: tl ->
  let (id, ty) = p in
  if Zarith_shim.z_eqb k id then ty else assoc_ty_lookup k tl

(** val api_env_of_list :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z **)

let api_env_of_list xs k =
  assoc_z_lookup k xs

(** val api_ty_of_list :
    (Zarith_shim.z * c_int_kind) list -> Zarith_shim.z -> c_int_kind **)

let api_ty_of_list xs k =
  assoc_ty_lookup k xs

(** val api_lex_c_int : bstring -> c_int_lit res **)

let api_lex_c_int =
  lex_c_int

(** val api_scan_comment_or_annot :
    bstring -> ((bool * bstring) * bstring) res **)

let api_scan_comment_or_annot =
  scan_comment_or_annot

(** val api_scan_comment_or_annot_upstream :
    bstring -> ((bool * bstring) * bstring) res **)

let api_scan_comment_or_annot_upstream =
  scan_comment_or_annot_upstream

(** val api_scan_linedir_filename : bstring -> (bstring * bstring) res **)

let api_scan_linedir_filename =
  scan_linedir_filename

(** val api_scan_linedir_filename_upstream :
    bstring -> (bstring * bstring) res **)

let api_scan_linedir_filename_upstream =
  scan_linedir_filename_upstream

(** val api_scan_ghost_else : bstring -> bool res **)

let api_scan_ghost_else =
  scan_ghost_else

(** val api_scan_ghost_else_upstream : bstring -> bool res **)

let api_scan_ghost_else_upstream =
  scan_ghost_else_upstream

(** val api_step_oneline_ghost : bool -> bool -> bool **)

let api_step_oneline_ghost =
  step_oneline_ghost

(** val api_step_oneline_ghost_upstream : bool -> bool -> bool **)

let api_step_oneline_ghost_upstream =
  step_oneline_ghost_upstream

(** val api_decode_utf8_codepoints : bstring -> Zarith_shim.z list res **)

let api_decode_utf8_codepoints =
  decode_utf8_codepoints

(** val api_decode_utf8_bytes_upstream : bstring -> Zarith_shim.z list res **)

let api_decode_utf8_bytes_upstream =
  decode_utf8_bytes_upstream

(** val api_decode_c_hex_escape :
    Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let api_decode_c_hex_escape =
  decode_c_hex_escape

(** val api_decode_c_hex_escape_upstream :
    Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let api_decode_c_hex_escape_upstream =
  decode_c_hex_escape_upstream

(** val api_lh_empty : lh_env **)

let api_lh_empty =
  lh_empty

(** val api_lh_push : lh_env -> lh_env **)

let api_lh_push =
  lh_push

(** val api_lh_pop : lh_env -> lh_env **)

let api_lh_pop =
  lh_pop

(** val api_lh_add_type : Zarith_shim.z -> lh_env -> lh_env **)

let api_lh_add_type =
  lh_add_type

(** val api_lh_add_ident : Zarith_shim.z -> lh_env -> lh_env **)

let api_lh_add_ident =
  lh_add_ident

(** val api_lh_classify : lh_env -> Zarith_shim.z -> sym_class **)

let api_lh_classify =
  lh_classify

(** val api_lh_enter_typedef : lh_env -> bool -> lh_env **)

let api_lh_enter_typedef =
  lh_enter_typedef

(** val api_lh_exit_typedef : lh_env -> lh_env **)

let api_lh_exit_typedef =
  lh_exit_typedef

(** val api_lh_is_typedef : lh_env -> bool **)

let api_lh_is_typedef =
  lh_is_typedef

(** val api_lh_eval_for_scope : lh_env -> Zarith_shim.z -> lh_env **)

let api_lh_eval_for_scope =
  lh_eval_for_scope

(** val api_lh_eval_ghost_proto : lh_env -> Zarith_shim.z list -> lh_env **)

let api_lh_eval_ghost_proto =
  lh_eval_ghost_proto

(** val api_scan_line_ref : bstring -> bstring option **)

let api_scan_line_ref =
  scan_line_ref

(** val api_lh_empty_upstream : lh_env_upstream **)

let api_lh_empty_upstream =
  lh_empty_upstream

(** val api_lh_push_upstream : lh_env_upstream -> lh_env_upstream **)

let api_lh_push_upstream =
  lh_push_upstream

(** val api_lh_pop_upstream : lh_env_upstream -> lh_env_upstream **)

let api_lh_pop_upstream =
  lh_pop_upstream

(** val api_lh_add_type_upstream :
    Zarith_shim.z -> lh_env_upstream -> lh_env_upstream **)

let api_lh_add_type_upstream =
  lh_add_type_upstream

(** val api_lh_add_ident_upstream :
    Zarith_shim.z -> lh_env_upstream -> lh_env_upstream **)

let api_lh_add_ident_upstream =
  lh_add_ident_upstream

(** val api_lh_classify_upstream :
    lh_env_upstream -> Zarith_shim.z -> sym_class **)

let api_lh_classify_upstream =
  lh_classify_upstream

(** val api_lh_typedef_nested_upstream :
    lh_env_upstream -> lh_env_upstream **)

let api_lh_typedef_nested_upstream =
  lh_typedef_nested_upstream

(** val api_lh_ghost_proto_upstream :
    lh_env_upstream -> Zarith_shim.z list -> lh_env_upstream **)

let api_lh_ghost_proto_upstream =
  lh_ghost_proto_upstream

(** val api_lh_for_init_upstream :
    lh_env_upstream -> Zarith_shim.z -> lh_env_upstream **)

let api_lh_for_init_upstream =
  lh_for_init_upstream

(** val api_scan_line_ref_upstream : bstring -> bstring option **)

let api_scan_line_ref_upstream =
  scan_line_ref_upstream

(** val api_parse_c_expr : c_tok list -> c_expr res **)

let api_parse_c_expr =
  parse_c_expr

(** val api_eval_c_expr :
    (Zarith_shim.z -> Zarith_shim.z) -> c_expr -> Zarith_shim.z option **)

let api_eval_c_expr =
  eval_c_expr

(** val api_parse_param_paren :
    lh_env -> c_type -> Zarith_shim.z -> c_param_decl **)

let api_parse_param_paren =
  parse_param_paren

(** val api_parse_param_paren_upstream :
    lh_env -> c_type -> Zarith_shim.z -> c_param_decl **)

let api_parse_param_paren_upstream =
  parse_param_paren_upstream

(** val api_attach_decl_spec :
    c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res **)

let api_attach_decl_spec =
  attach_decl_spec

(** val api_attach_decl_spec_upstream :
    c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res **)

let api_attach_decl_spec_upstream =
  attach_decl_spec_upstream

(** val api_attach_ghost_spec :
    Zarith_shim.z -> c_stmt_item list -> c_stmt_item **)

let api_attach_ghost_spec =
  attach_ghost_spec

(** val api_attach_ghost_spec_upstream :
    Zarith_shim.z -> c_stmt_item list -> c_stmt_item **)

let api_attach_ghost_spec_upstream =
  attach_ghost_spec_upstream

(** val api_attach_label_spec :
    Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item **)

let api_attach_label_spec =
  attach_label_spec

(** val api_attach_label_spec_upstream :
    Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item **)

let api_attach_label_spec_upstream =
  attach_label_spec_upstream

(** val api_stmts_inside_contract :
    Zarith_shim.z -> c_stmt_item -> c_stmt_item list **)

let api_stmts_inside_contract =
  stmts_inside_contract

(** val api_jump_target_stmt :
    Zarith_shim.z -> c_stmt_item -> c_stmt_item option **)

let api_jump_target_stmt =
  jump_target_stmt

(** val api_pp_scan_annotations : bstring -> (bool * bstring) list **)

let api_pp_scan_annotations =
  pp_scan_annotations

(** val api_pp_emit_oneline : bstring -> bstring **)

let api_pp_emit_oneline =
  pp_emit_oneline

(** val api_pp_emit_oneline_upstream : bstring -> bstring **)

let api_pp_emit_oneline_upstream =
  pp_emit_oneline_upstream

(** val api_has_premature_close : bstring -> bool **)

let api_has_premature_close =
  has_premature_close

(** val api_pp_encode_utf8 : bstring -> bstring **)

let api_pp_encode_utf8 =
  pp_encode_utf8

(** val api_pp_encode_utf8_upstream : bstring -> bstring **)

let api_pp_encode_utf8_upstream =
  pp_encode_utf8_upstream

(** val api_pp_decode_utf8 : bstring -> bstring res **)

let api_pp_decode_utf8 =
  pp_decode_utf8

(** val api_pp_decode_utf8_upstream : bstring -> bstring res **)

let api_pp_decode_utf8_upstream =
  pp_decode_utf8_upstream

(** val api_pp_strip_line_directive : bstring list -> bstring list **)

let api_pp_strip_line_directive =
  pp_strip_line_directive

(** val api_pp_strip_line_directive_upstream :
    bstring list -> bstring list **)

let api_pp_strip_line_directive_upstream =
  pp_strip_line_directive_upstream

(** val api_pp_close_annot_comment : bstring -> bstring **)

let api_pp_close_annot_comment =
  pp_close_annot_comment

(** val api_pp_close_annot_comment_upstream : bstring -> bstring **)

let api_pp_close_annot_comment_upstream =
  pp_close_annot_comment_upstream

(** val api_ends_with_line_splice : bstring -> bool **)

let api_ends_with_line_splice =
  ends_with_line_splice

(** val api_lex_acsl_hex_escape :
    bstring -> bool -> Zarith_shim.z list res **)

let api_lex_acsl_hex_escape =
  lex_acsl_hex_escape

(** val api_lex_acsl_hex_escape_upstream :
    bstring -> bool -> Zarith_shim.z list res **)

let api_lex_acsl_hex_escape_upstream =
  lex_acsl_hex_escape_upstream

(** val api_acsl_char_list_value :
    bool -> Zarith_shim.z list -> Zarith_shim.z **)

let api_acsl_char_list_value =
  acsl_char_list_value

(** val api_lex_acsl_oct_escape : bstring -> Zarith_shim.z res **)

let api_lex_acsl_oct_escape =
  lex_acsl_oct_escape

(** val api_lex_acsl_oct_escape_upstream : bstring -> Zarith_shim.z res **)

let api_lex_acsl_oct_escape_upstream =
  lex_acsl_oct_escape_upstream

(** val api_lex_acsl_hex_code :
    bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let api_lex_acsl_hex_code =
  lex_acsl_hex_code

(** val api_lex_acsl_oct_code :
    bstring -> Zarith_shim.z -> Zarith_shim.z res **)

let api_lex_acsl_oct_code =
  lex_acsl_oct_code

(** val api_acsl_char_code_in_range : bool -> Zarith_shim.z -> bool **)

let api_acsl_char_code_in_range =
  acsl_char_code_in_range

(** val api_acsl_wchar_trunc_value :
    bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let api_acsl_wchar_trunc_value =
  acsl_wchar_trunc_value

(** val api_lex_acsl_simple_escape : Zarith_shim.z -> Zarith_shim.z res **)

let api_lex_acsl_simple_escape =
  lex_acsl_simple_escape

(** val api_lex_acsl_simple_escape_upstream :
    Zarith_shim.z -> Zarith_shim.z list res **)

let api_lex_acsl_simple_escape_upstream =
  lex_acsl_simple_escape_upstream

(** val api_lex_acsl_ucn : Zarith_shim.z -> Zarith_shim.z res **)

let api_lex_acsl_ucn =
  lex_acsl_ucn

(** val api_lex_acsl_ucn_upstream : Zarith_shim.z -> Zarith_shim.z res **)

let api_lex_acsl_ucn_upstream =
  lex_acsl_ucn_upstream

(** val api_lex_utf8_step : bstring -> (bstring * bstring) res **)

let api_lex_utf8_step =
  lex_utf8_step

(** val api_lex_utf8_greedy_upstream : bstring -> (bstring * bstring) res **)

let api_lex_utf8_greedy_upstream =
  lex_utf8_greedy_upstream

(** val api_lex_acsl_stream_with_state :
    acsl_tok list -> acsl_lex_state list * acsl_tok list **)

let api_lex_acsl_stream_with_state =
  lex_acsl_stream_with_state

(** val api_lex_acsl_stream : acsl_tok list -> acsl_tok list **)

let api_lex_acsl_stream =
  lex_acsl_stream

(** val api_lex_acsl_stream_upstream :
    acsl_lex_state list -> acsl_tok list -> acsl_lex_state list * acsl_tok
    list **)

let api_lex_acsl_stream_upstream =
  lex_acsl_stream_upstream

(** val api_desugar_rel_chain :
    acsl_expr -> (acsl_rel * acsl_expr) list -> acsl_expr res **)

let api_desugar_rel_chain =
  desugar_rel_chain

(** val api_parse_acsl_expr : acsl_tok list -> acsl_expr res **)

let api_parse_acsl_expr =
  parse_acsl_expr

(** val api_parse_acsl_unary_plus_upstream :
    acsl_tok list -> acsl_expr res **)

let api_parse_acsl_unary_plus_upstream =
  parse_acsl_unary_plus_upstream

(** val api_eval_acsl_expr :
    (Zarith_shim.z -> Zarith_shim.z) -> acsl_expr -> Zarith_shim.z option **)

let api_eval_acsl_expr =
  eval_acsl_expr

(** val api_acsl_expr_type :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> c_int_kind **)

let api_acsl_expr_type =
  acsl_expr_type

(** val api_acsl_sizeof_expr :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z **)

let api_acsl_sizeof_expr =
  acsl_sizeof_expr

(** val api_acsl_sizeof_expr_upstream :
    (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z **)

let api_acsl_sizeof_expr_upstream =
  acsl_sizeof_expr_upstream

(** val api_has_loop_assigns_for :
    Zarith_shim.z -> loop_annot list -> bool **)

let api_has_loop_assigns_for =
  has_loop_assigns_for

(** val api_has_loop_alloc_for : Zarith_shim.z -> loop_annot list -> bool **)

let api_has_loop_alloc_for =
  has_loop_alloc_for

(** val api_concat_loop_assigns_alloc :
    Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list
    option -> loop_annot list -> loop_annot list **)

let api_concat_loop_assigns_alloc =
  concat_loop_assigns_alloc

(** val api_concat_loop_assigns_alloc_upstream :
    Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list
    option -> loop_annot list -> loop_annot list **)

let api_concat_loop_assigns_alloc_upstream =
  concat_loop_assigns_alloc_upstream

(** val api_classify_acsl_annot : spec_clause list -> acsl_annot_kind **)

let api_classify_acsl_annot =
  classify_acsl_annot

(** val api_classify_acsl_annot_upstream :
    spec_clause list -> acsl_annot_kind **)

let api_classify_acsl_annot_upstream =
  classify_acsl_annot_upstream

(** val api_escape_acsl_label : bstring -> bstring **)

let api_escape_acsl_label =
  escape_acsl_label

(** val api_escape_acsl_label_upstream : bstring -> bstring **)

let api_escape_acsl_label_upstream =
  escape_acsl_label_upstream

(** val api_parse_inductive_cases :
    Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res **)

let api_parse_inductive_cases =
  parse_inductive_cases

(** val api_parse_inductive_cases_upstream :
    Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res **)

let api_parse_inductive_cases_upstream =
  parse_inductive_cases_upstream
