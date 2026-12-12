
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : ('a1*'a2) -> 'a1 **)

let fst = function
| x,_ -> x

(** val snd : ('a1*'a2) -> 'a2 **)

let snd = function
| _,y -> y

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a::l1 -> a::(app l1 m)



module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n

  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> compare_cont r p q)
        (fun q -> compare_cont 1 p q)
        (fun _ -> 1)
        y)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> compare_cont (-1) p q)
        (fun q -> compare_cont r p q)
        (fun _ -> 1)
        y)
      (fun _ ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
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
  | IsPos p -> IsPos ((fun p -> Zarith_shim.z_2p1 p) p)
  | IsNeg -> IsNeg

  (** val double_mask : mask -> mask **)

  let double_mask = function
  | IsPos p -> IsPos ((fun p -> Zarith_shim.z_2p p) p)
  | x0 -> x0

  (** val double_pred_mask : Zarith_shim.z -> mask **)

  let double_pred_mask x =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p -> IsPos ((fun p -> Zarith_shim.z_2p p)
      ((fun p -> Zarith_shim.z_2p p) p)))
      (fun p -> IsPos ((fun p -> Zarith_shim.z_2p p)
      (Zarith_shim.z_pred_double p)))
      (fun _ -> IsNul)
      x

  (** val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask **)

  let rec sub_mask x y =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> double_mask (sub_mask p q))
        (fun q -> succ_double_mask (sub_mask p q))
        (fun _ -> IsPos ((fun p -> Zarith_shim.z_2p p) p))
        y)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun q -> double_mask (sub_mask p q))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun _ ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun _ -> IsNeg)
        (fun _ -> IsNeg)
        (fun _ -> IsNul)
        y)
      x

  (** val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask **)

  and sub_mask_carry x y =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun q -> double_mask (sub_mask p q))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> double_mask (sub_mask_carry p q))
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun _ -> double_pred_mask p)
        y)
      (fun _ -> IsNeg)
      x

  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> compare_cont r p q)
        (fun q -> compare_cont 1 p q)
        (fun _ -> 1)
        y)
      (fun p ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun q -> compare_cont (-1) p q)
        (fun q -> compare_cont r p q)
        (fun _ -> 1)
        y)
      (fun _ ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x

  (** val size_nat : Zarith_shim.z -> int **)

  let rec size_nat p =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun _ -> Stdlib.succ 0)
      p

  (** val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec gcdn n a b =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun n0 ->
      (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
        (fun a' ->
        (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
          (fun b' ->
          (fun feq flt fgt c -> if c = 0 then feq () else if c < 0 then flt () else fgt ())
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
        (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
          (fun _ -> gcdn n0 a0 b)
          (fun b0 -> (fun p -> Zarith_shim.z_2p p) (gcdn n0 a0 b0))
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun _ -> Zarith_shim.z_one)
        a)
      n
 end

module Z =
 struct
  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z*Zarith_shim.z **)

  let rec pos_div_eucl a b =
    (fun fI fO fH p -> Zarith_shim.z_pos_case fI fO fH p)
      (fun a' ->
      let q,r = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
            Zarith_shim.z_one)) r)
          ((fun p -> p) Zarith_shim.z_one)
      in
      if Zarith_shim.z_ltb r' b
      then (Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
             Zarith_shim.z_one)) q),r'
      else (Zarith_shim.z_add
             (Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
               Zarith_shim.z_one)) q)
             ((fun p -> p) Zarith_shim.z_one)),(Zarith_shim.z_sub r' b))
      (fun a' ->
      let q,r = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
          Zarith_shim.z_one)) r
      in
      if Zarith_shim.z_ltb r' b
      then (Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
             Zarith_shim.z_one)) q),r'
      else (Zarith_shim.z_add
             (Zarith_shim.z_mul ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
               Zarith_shim.z_one)) q)
             ((fun p -> p) Zarith_shim.z_one)),(Zarith_shim.z_sub r' b))
      (fun _ ->
      if Zarith_shim.z_leb ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
           Zarith_shim.z_one)) b
      then Zarith_shim.z_zero,((fun p -> p) Zarith_shim.z_one)
      else ((fun p -> p) Zarith_shim.z_one),Zarith_shim.z_zero)
      a
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a::l0 -> (f a)::(map f l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x::l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b::l0 -> fold_left f l0 (f a0 b)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a::l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a::l0 -> (&&) (f a) (forallb f l0)

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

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

(** val round_up_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_add
      (Zarith_shim.z_mul
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_sub (Zarith_shim.z_sub z0 r) ((fun p -> p)
            Zarith_shim.z_one))
          m)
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
  { min = None; max = None; rem = Zarith_shim.z_zero; modu = ((fun p -> p)
    Zarith_shim.z_one) }

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    ((fun p -> p) Zarith_shim.z_one) }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = ((fun p -> p)
    Zarith_shim.z_one) }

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

type var_id = Zarith_shim.z

type int_range = { ir_bits : Zarith_shim.z; ir_signed : bool;
                   ir_is_bool : bool }

type overflow_cfg = { warn_signed_overflow : bool;
                      warn_unsigned_overflow : bool }

(** val default_overflow_cfg : overflow_cfg **)

let default_overflow_cfg =
  { warn_signed_overflow = true; warn_unsigned_overflow = false }

(** val overflow_forbidden : overflow_cfg -> int_range -> bool **)

let overflow_forbidden cfg r =
  if r.ir_is_bool
  then false
  else if r.ir_signed
       then cfg.warn_signed_overflow
       else cfg.warn_unsigned_overflow

(** val range_inf : int_range -> Zarith_shim.z **)

let range_inf r =
  if r.ir_is_bool
  then Zarith_shim.z_zero
  else if r.ir_signed
       then Zarith_shim.z_opp
              (Zarith_shim.z_pow ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
                Zarith_shim.z_one))
                (Zarith_shim.z_sub r.ir_bits ((fun p -> p) Zarith_shim.z_one)))
       else Zarith_shim.z_zero

(** val range_sup : int_range -> Zarith_shim.z **)

let range_sup r =
  if r.ir_is_bool
  then (fun p -> p) Zarith_shim.z_one
  else if r.ir_signed
       then Zarith_shim.z_sub
              (Zarith_shim.z_pow ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
                Zarith_shim.z_one))
                (Zarith_shim.z_sub r.ir_bits ((fun p -> p) Zarith_shim.z_one)))
              ((fun p -> p) Zarith_shim.z_one)
       else Zarith_shim.z_sub
              (Zarith_shim.z_pow ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
                Zarith_shim.z_one)) r.ir_bits)
              ((fun p -> p) Zarith_shim.z_one)

(** val range_size : int_range -> Zarith_shim.z **)

let range_size r =
  if r.ir_is_bool
  then (fun p -> p) ((fun p -> Zarith_shim.z_2p p) Zarith_shim.z_one)
  else Zarith_shim.z_pow ((fun p -> p) ((fun p -> Zarith_shim.z_2p p)
         Zarith_shim.z_one)) r.ir_bits

(** val range_inclusion : int_range -> int_range -> bool **)

let range_inclusion r1 r2 =
  if r2.ir_is_bool
  then r1.ir_is_bool
  else if r1.ir_is_bool
       then if r2.ir_signed
            then Zarith_shim.z_leb ((fun p -> p)
                   ((fun p -> Zarith_shim.z_2p p) Zarith_shim.z_one))
                   r2.ir_bits
            else Zarith_shim.z_leb ((fun p -> p) Zarith_shim.z_one) r2.ir_bits
       else if r1.ir_signed
            then if r2.ir_signed
                 then Zarith_shim.z_leb r1.ir_bits r2.ir_bits
                 else false
            else if r2.ir_signed
                 then Zarith_shim.z_leb r1.ir_bits
                        (Zarith_shim.z_sub r2.ir_bits ((fun p -> p)
                          Zarith_shim.z_one))
                 else Zarith_shim.z_leb r1.ir_bits r2.ir_bits

(** val c99_wrap : int_range -> Zarith_shim.z -> Zarith_shim.z **)

let c99_wrap r v =
  if r.ir_is_bool
  then if Zarith_shim.z_eqb v Zarith_shim.z_zero
       then Zarith_shim.z_zero
       else (fun p -> p) Zarith_shim.z_one
  else let inf = range_inf r in
       let sz = range_size r in
       Zarith_shim.z_add inf (Zarith_shim.z_fmod (Zarith_shim.z_sub v inf) sz)

type apron_itv =
| AItvBot
| AItv of Zarith_shim.z option * Zarith_shim.z option

(** val aitv_top : apron_itv **)

let aitv_top =
  AItv (None, None)

(** val aitv_is_bottom : apron_itv -> bool **)

let aitv_is_bottom = function
| AItvBot -> true
| AItv (o, o0) ->
  (match o with
   | Some lo ->
     (match o0 with
      | Some hi -> Zarith_shim.z_ltb hi lo
      | None -> false)
   | None -> false)

(** val aitv_is_top : apron_itv -> bool **)

let aitv_is_top = function
| AItvBot -> false
| AItv (o, o0) ->
  (match o with
   | Some _ -> false
   | None -> (match o0 with
              | Some _ -> false
              | None -> true))

(** val aitv_of_bounds :
    Zarith_shim.z option -> Zarith_shim.z option -> apron_itv **)

let aitv_of_bounds lo hi =
  match lo with
  | Some l ->
    (match hi with
     | Some h ->
       if Zarith_shim.z_ltb h l then AItvBot else AItv ((Some l), (Some h))
     | None -> AItv (lo, hi))
  | None -> AItv (lo, hi)

(** val aitv_singleton : Zarith_shim.z -> apron_itv **)

let aitv_singleton v =
  AItv ((Some v), (Some v))

type apron_unop =
| AUNeg

type apron_binop =
| ABAdd
| ABSub
| ABMul
| ABDiv
| ABMod

type apron_rel =
| AREq
| ARDiseq
| ARSupeq
| ARSup

type apron_texpr =
| ATCst of Zarith_shim.z
| ATItv of apron_itv
| ATVar of var_id
| ATUnop of apron_unop * apron_texpr
| ATBinop of apron_binop * apron_texpr * apron_texpr

type apron_tcons = { tc_expr : apron_texpr; tc_rel : apron_rel }

type c_typ =
| CTInt of int_range
| CTFloat
| CTPtr
| CTStruct

(** val is_integral_typ : c_typ -> bool **)

let is_integral_typ = function
| CTInt _ -> true
| _ -> false

type c_lval =
| LVVar of var_id * int_range
| LVVolatile of var_id * int_range
| LVBitfield of var_id * int_range
| LVMem of c_typ

type c_unop =
| CUNeg
| CUBNot
| CULNot

type c_binop =
| CBPlus
| CBMinus
| CBMult
| CBDiv
| CBMod
| CBShl
| CBShr
| CBBAnd
| CBBOr
| CBBXor

type c_rel =
| CRLe
| CRLt
| CRGe
| CRGt
| CREq
| CRNe

(** val opposite_c_rel : c_rel -> c_rel **)

let opposite_c_rel = function
| CRLe -> CRGt
| CRLt -> CRGe
| CRGe -> CRLt
| CRGt -> CRLe
| CREq -> CRNe
| CRNe -> CREq

type c_exp =
| CEConst of Zarith_shim.z * int_range
| CELval of c_lval
| CEUnop of c_unop * c_exp * int_range
| CEBinop of c_binop * c_exp * c_exp * int_range
| CECmp of c_rel * c_exp * c_exp * int_range
| CECast of c_typ * c_exp
| CEAddrOf of var_id
| CEFloat

(** val c_exp_typ : c_exp -> c_typ **)

let c_exp_typ = function
| CEConst (_, r) -> CTInt r
| CELval c ->
  (match c with
   | LVVar (_, r) -> CTInt r
   | LVVolatile (_, r) -> CTInt r
   | LVBitfield (_, r) -> CTInt r
   | LVMem t -> t)
| CEUnop (_, _, r) -> CTInt r
| CEBinop (_, _, _, r) -> CTInt r
| CECmp (_, _, _, r) -> CTInt r
| CECast (t, _) -> t
| CEAddrOf _ -> CTPtr
| CEFloat -> CTFloat

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then a,(((fun p -> p) Zarith_shim.z_one),Zarith_shim.z_zero)
  else let q = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let g,p = euclid_ext_aux r b in
       let u,v = p in g,(v,(Zarith_shim.z_sub u (Zarith_shim.z_mul q v)))

(** val euclid_ext :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z) **)

let euclid_ext a b =
  euclid_ext_aux b a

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
       let mx = compute_last_common t1.max t2.max r m in
       make_or_bottom mn mx r m
  else Bottom

type var_ranges_t = var_id -> int_range option

type eval_fn_t = apron_texpr -> apron_itv

type oracle_fn_t = c_exp -> apron_itv option

(** val expr_fits_in_range :
    var_ranges_t -> apron_texpr -> int_range -> bool **)

let expr_fits_in_range vr te r =
  match te with
  | ATVar x ->
    (match vr x with
     | Some rx -> range_inclusion rx r
     | None -> false)
  | _ -> false

(** val range_top_texpr : int_range -> apron_texpr **)

let range_top_texpr r =
  ATItv (AItv ((Some (range_inf r)), (Some (range_sup r))))

(** val reduce_fixed :
    var_ranges_t -> eval_fn_t -> apron_texpr -> int_range -> apron_texpr **)

let reduce_fixed vr eval_fn te r =
  if expr_fits_in_range vr te r
  then te
  else let iv = eval_fn te in
       if aitv_is_bottom iv
       then te
       else if r.ir_is_bool
            then (match iv with
                  | AItvBot -> range_top_texpr r
                  | AItv (o, o0) ->
                    (match o with
                     | Some mn ->
                       (match o0 with
                        | Some mx ->
                          if (&&) (Zarith_shim.z_eqb mn Zarith_shim.z_zero)
                               (Zarith_shim.z_eqb mx Zarith_shim.z_zero)
                          then ATCst Zarith_shim.z_zero
                          else if (||)
                                    (Zarith_shim.z_ltb Zarith_shim.z_zero mn)
                                    (Zarith_shim.z_ltb mx Zarith_shim.z_zero)
                               then ATCst ((fun p -> p) Zarith_shim.z_one)
                               else range_top_texpr r
                        | None ->
                          if Zarith_shim.z_ltb Zarith_shim.z_zero mn
                          then ATCst ((fun p -> p) Zarith_shim.z_one)
                          else range_top_texpr r)
                     | None ->
                       (match o0 with
                        | Some mx ->
                          if Zarith_shim.z_ltb mx Zarith_shim.z_zero
                          then ATCst ((fun p -> p) Zarith_shim.z_one)
                          else range_top_texpr r
                        | None -> range_top_texpr r)))
            else let inf = range_inf r in
                 let sup = range_sup r in
                 let sz = range_size r in
                 (match iv with
                  | AItvBot -> range_top_texpr r
                  | AItv (o, o0) ->
                    (match o with
                     | Some mn ->
                       (match o0 with
                        | Some mx ->
                          if Zarith_shim.z_leb sz (Zarith_shim.z_sub mx mn)
                          then range_top_texpr r
                          else let factor =
                                 Zarith_shim.z_fdiv (Zarith_shim.z_sub mn inf)
                                   sz
                               in
                               let shift = Zarith_shim.z_mul factor sz in
                               if Zarith_shim.z_ltb sup
                                    (Zarith_shim.z_sub mx shift)
                               then range_top_texpr r
                               else if Zarith_shim.z_eqb factor
                                         Zarith_shim.z_zero
                                    then te
                                    else ATBinop (ABSub, te, (ATCst shift))
                        | None -> range_top_texpr r)
                     | None -> range_top_texpr r))

(** val coerce_fixed :
    overflow_cfg -> bool -> var_ranges_t -> eval_fn_t -> int_range ->
    apron_texpr -> apron_texpr **)

let coerce_fixed cfg cast vr eval_fn r te =
  if (&&) (negb cast) (overflow_forbidden cfg r)
  then te
  else reduce_fixed vr eval_fn te r

(** val translate_binop_opt : c_binop -> apron_binop option **)

let translate_binop_opt = function
| CBPlus -> Some ABAdd
| CBMinus -> Some ABSub
| CBMult -> Some ABMul
| CBDiv -> Some ABDiv
| CBMod -> Some ABMod
| _ -> None

(** val fallback_oracle : oracle_fn_t -> c_exp -> apron_texpr option **)

let fallback_oracle oracle_fn e =
  if is_integral_typ (c_exp_typ e)
  then (match oracle_fn e with
        | Some iv -> Some (ATItv iv)
        | None -> None)
  else None

(** val translate_expr_fixed :
    overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp ->
    apron_texpr option **)

let rec translate_expr_fixed cfg vr eval_fn oracle_fn e =
  let raw =
    match e with
    | CEConst (c, _) -> Some (ATCst c)
    | CELval c ->
      (match c with
       | LVVar (x, _) ->
         (match vr x with
          | Some _ -> Some (ATVar x)
          | None -> None)
       | _ -> None)
    | CEUnop (c, e1, r) ->
      (match c with
       | CUNeg ->
         (match c_exp_typ e1 with
          | CTInt r1 ->
            (match translate_expr_fixed cfg vr eval_fn oracle_fn e1 with
             | Some te1 ->
               if r.ir_is_bool
               then let te1' = coerce_fixed cfg false vr eval_fn r1 te1 in
                    Some (reduce_fixed vr eval_fn (ATUnop (AUNeg, te1')) r)
               else Some (ATUnop (AUNeg, te1))
             | None -> None)
          | _ -> None)
       | _ -> None)
    | CEBinop (op, e1, e2, r) ->
      (match translate_binop_opt op with
       | Some aop ->
         (match c_exp_typ e1 with
          | CTInt r1 ->
            (match c_exp_typ e2 with
             | CTInt r2 ->
               (match translate_expr_fixed cfg vr eval_fn oracle_fn e1 with
                | Some te1 ->
                  (match translate_expr_fixed cfg vr eval_fn oracle_fn e2 with
                   | Some te2 ->
                     let need_c =
                       match op with
                       | CBDiv -> true
                       | CBMod -> true
                       | _ -> r.ir_is_bool
                     in
                     let te1' =
                       if need_c
                       then coerce_fixed cfg false vr eval_fn r1 te1
                       else te1
                     in
                     let te2' =
                       if need_c
                       then coerce_fixed cfg false vr eval_fn r2 te2
                       else te2
                     in
                     let res = ATBinop (aop, te1', te2') in
                     if r.ir_is_bool
                     then Some (reduce_fixed vr eval_fn res r)
                     else Some res
                   | None -> None)
                | None -> None)
             | _ -> None)
          | _ -> None)
       | None -> None)
    | CECast (c, e1) ->
      (match c with
       | CTInt dst ->
         (match c_exp_typ e1 with
          | CTInt src ->
            (match translate_expr_fixed cfg vr eval_fn oracle_fn e1 with
             | Some te1 ->
               let te1_c = coerce_fixed cfg false vr eval_fn src te1 in
               Some (coerce_fixed cfg true vr eval_fn dst te1_c)
             | None -> None)
          | _ -> None)
       | _ -> None)
    | _ -> None
  in
  (match raw with
   | Some te -> Some te
   | None -> fallback_oracle oracle_fn e)

(** val translate_relation_fixed : apron_texpr -> c_rel -> apron_tcons **)

let translate_relation_fixed e = function
| CRLe -> { tc_expr = (ATUnop (AUNeg, e)); tc_rel = ARSupeq }
| CRLt -> { tc_expr = (ATUnop (AUNeg, e)); tc_rel = ARSup }
| CRGe -> { tc_expr = e; tc_rel = ARSupeq }
| CRGt -> { tc_expr = e; tc_rel = ARSup }
| CREq -> { tc_expr = e; tc_rel = AREq }
| CRNe -> { tc_expr = e; tc_rel = ARDiseq }

(** val constraint_expr_fixed :
    overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp -> bool
    -> apron_tcons option **)

let rec constraint_expr_fixed cfg vr eval_fn oracle_fn e positive0 =
  match e with
  | CEUnop (c, e1, _) ->
    (match c with
     | CULNot ->
       constraint_expr_fixed cfg vr eval_fn oracle_fn e1 (negb positive0)
     | _ -> None)
  | CECmp (op, e1, e2, _) ->
    (match c_exp_typ e1 with
     | CTInt r1 ->
       (match c_exp_typ e2 with
        | CTInt r2 ->
          (match translate_expr_fixed cfg vr eval_fn oracle_fn e1 with
           | Some te1 ->
             (match translate_expr_fixed cfg vr eval_fn oracle_fn e2 with
              | Some te2 ->
                let te1' = coerce_fixed cfg false vr eval_fn r1 te1 in
                let te2' = coerce_fixed cfg false vr eval_fn r2 te2 in
                let op' = if positive0 then op else opposite_c_rel op in
                Some
                (translate_relation_fixed (ATBinop (ABSub, te1', te2')) op')
              | None -> None)
           | None -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val aitv_meet_bounds :
    apron_itv -> Zarith_shim.z -> Zarith_shim.z -> apron_itv **)

let aitv_meet_bounds iv inf sup =
  match iv with
  | AItvBot -> AItvBot
  | AItv (lo, hi) ->
    let lo' =
      match lo with
      | Some l -> Some (Zarith_shim.z_max l inf)
      | None -> Some inf
    in
    let hi' =
      match hi with
      | Some h -> Some (Zarith_shim.z_min h sup)
      | None -> Some sup
    in
    aitv_of_bounds lo' hi'

(** val truncate_interval_fixed :
    overflow_cfg -> int_range -> apron_itv -> apron_itv **)

let truncate_interval_fixed cfg r iv =
  if overflow_forbidden cfg r
  then aitv_meet_bounds iv (range_inf r) (range_sup r)
  else iv

(** val ival_to_apron_itv_fixed : itv or_bottom -> apron_itv **)

let ival_to_apron_itv_fixed = function
| Bottom -> AItvBot
| Value t -> aitv_of_bounds t.min t.max

(** val apron_itv_to_ival_fixed : apron_itv -> itv or_bottom **)

let apron_itv_to_ival_fixed iv = match iv with
| AItvBot -> Bottom
| AItv (lo, hi) ->
  if aitv_is_bottom iv then Bottom else Value (inject_range lo hi)

(** val reduce_apron_itv_fixed : itv -> itv option -> (itv*itv) or_bottom **)

let reduce_apron_itv_fixed cval_itv = function
| Some a_itv ->
  (match narrow a_itv cval_itv with
   | Bottom -> Bottom
   | Value red -> Value (red,red))
| None -> Value (cval_itv,cval_itv)

type env_t = var_id list

(** val env_mem : var_id -> env_t -> bool **)

let rec env_mem x = function
| [] -> false
| y::ys -> if Zarith_shim.z_eqb x y then true else env_mem x ys

(** val env_add_nodup : var_id list -> env_t -> env_t **)

let rec env_add_nodup xs e =
  match xs with
  | [] -> e
  | x::rest ->
    let e' = if env_mem x e then e else x::e in env_add_nodup rest e'

(** val env_remove : var_id list -> env_t -> env_t **)

let rec env_remove xs = function
| [] -> []
| y::ys -> if env_mem y xs then env_remove xs ys else y::(env_remove xs ys)

(** val env_lce : env_t -> env_t -> env_t **)

let env_lce e1 e2 =
  env_add_nodup e2 e1

type 's apronManager = { am_env : ('s -> env_t); am_top : (env_t -> 's);
                         am_bottom : (env_t -> 's);
                         am_is_bottom : ('s -> bool);
                         am_is_leq : ('s -> 's -> bool);
                         am_join : ('s -> 's -> 's);
                         am_widen : ('s -> 's -> 's);
                         am_meet : ('s -> 's -> 's);
                         am_change_env : ('s -> env_t -> 's);
                         am_forget : ('s -> var_id list -> 's);
                         am_assign : ('s -> var_id -> apron_texpr -> 's);
                         am_assign_array : ('s -> (var_id*apron_texpr) list ->
                                           's);
                         am_meet_tcons : ('s -> apron_tcons list -> 's);
                         am_bound_texpr : ('s -> apron_texpr -> apron_itv) }

(** val maybe_bottom : 'a1 apronManager -> 'a1 -> 'a1 or_bottom **)

let maybe_bottom m s =
  if m.am_is_bottom s then Bottom else Value s

(** val apron_reconcile : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1*'a1 **)

let apron_reconcile m s1 s2 =
  let e = env_lce (m.am_env s1) (m.am_env s2) in
  (m.am_change_env s1 e),(m.am_change_env s2 e)

(** val apron_is_included_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> bool **)

let apron_is_included_fixed m s1 s2 =
  let s1',s2' = apron_reconcile m s1 s2 in m.am_is_leq s1' s2'

(** val apron_join_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1 **)

let apron_join_fixed m s1 s2 =
  let s1',s2' = apron_reconcile m s1 s2 in m.am_join s1' s2'

(** val apron_widen_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1 **)

let apron_widen_fixed m s1 s2 =
  let s1',s2' = apron_reconcile m s1 s2 in m.am_widen s1' s2'

(** val apron_narrow_fixed :
    'a1 apronManager -> 'a1 -> 'a1 -> 'a1 or_bottom **)

let apron_narrow_fixed m s1 s2 =
  let s1',s2' = apron_reconcile m s1 s2 in maybe_bottom m (m.am_meet s1' s2')

(** val apron_enter_scope_fixed :
    'a1 apronManager -> var_id list -> 'a1 -> 'a1 **)

let apron_enter_scope_fixed m vars s =
  let e' = env_add_nodup vars (m.am_env s) in m.am_change_env s e'

(** val apron_leave_scope_fixed :
    'a1 apronManager -> var_id list -> 'a1 -> 'a1 **)

let apron_leave_scope_fixed m vars s =
  let s1 = m.am_forget s vars in
  let e' = env_remove vars (m.am_env s1) in m.am_change_env s1 e'

(** val apron_kill_bases : 'a1 apronManager -> var_id list -> 'a1 -> 'a1 **)

let apron_kill_bases m bases s =
  m.am_forget s bases

type loc_bases =
| LBSet of var_id list
| LBTop

(** val apron_kill_location : 'a1 apronManager -> loc_bases -> 'a1 -> 'a1 **)

let apron_kill_location m lb s =
  match lb with
  | LBSet bs -> apron_kill_bases m bs s
  | LBTop -> m.am_top (m.am_env s)

(** val apron_logic_assign : 'a1 apronManager -> loc_bases -> 'a1 -> 'a1 **)

let apron_logic_assign =
  apron_kill_location

(** val constraint_reduction : apron_texpr -> apron_itv -> apron_tcons **)

let constraint_reduction te iv =
  { tc_expr = (ATBinop (ABSub, te, (ATItv iv))); tc_rel = AREq }

(** val apron_update_fixed :
    'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t ->
    (c_exp*apron_itv) list -> 'a1 -> 'a1 or_bottom **)

let apron_update_fixed m cfg vr oracle_fn reduced s =
  let eval_fn = m.am_bound_texpr s in
  let cs =
    flat_map (fun p ->
      let e,iv = p in
      if aitv_is_top iv
      then []
      else (match c_exp_typ e with
            | CTInt r ->
              (match translate_expr_fixed cfg vr eval_fn oracle_fn e with
               | Some te ->
                 let te' = coerce_fixed cfg false vr eval_fn r te in
                 (constraint_reduction te' iv)::[]
               | None -> [])
            | _ -> []))
      reduced
  in
  (match cs with
   | [] -> Value s
   | _::_ -> maybe_bottom m (m.am_meet_tcons s cs))

(** val apron_assign_fixed :
    'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_lval
    -> loc_bases -> c_exp -> 'a1 -> 'a1 or_bottom **)

let apron_assign_fixed m cfg vr oracle_fn lv lb rhs s =
  let eval_fn = m.am_bound_texpr s in
  let s' =
    match lv with
    | LVVar (x, r) ->
      (match vr x with
       | Some _ ->
         (match c_exp_typ rhs with
          | CTInt r_rhs ->
            (match translate_expr_fixed cfg vr eval_fn oracle_fn rhs with
             | Some te ->
               let te1 = coerce_fixed cfg false vr eval_fn r_rhs te in
               let te2 = coerce_fixed cfg false vr eval_fn r te1 in
               m.am_assign s x te2
             | None -> apron_kill_location m lb s)
          | _ -> apron_kill_location m lb s)
       | None -> apron_kill_location m lb s)
    | _ -> apron_kill_location m lb s
  in
  maybe_bottom m s'

(** val apron_assume_fixed :
    'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_exp
    -> bool -> 'a1 -> 'a1 or_bottom **)

let apron_assume_fixed m cfg vr oracle_fn cond positive0 s =
  let eval_fn = m.am_bound_texpr s in
  (match constraint_expr_fixed cfg vr eval_fn oracle_fn cond positive0 with
   | Some tc -> maybe_bottom m (m.am_meet_tcons s (tc::[]))
   | None -> Value s)

type call_arg = { ca_formal : var_id; ca_formal_range : int_range;
                  ca_concrete : c_exp }

(** val apron_start_call_fixed :
    'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t ->
    call_arg list -> 'a1 -> 'a1 or_bottom **)

let apron_start_call_fixed m cfg vr oracle_fn args s =
  let eval_fn = m.am_bound_texpr s in
  let formal_vars = map (fun c -> c.ca_formal) args in
  let eqs =
    flat_map (fun a ->
      match c_exp_typ a.ca_concrete with
      | CTInt r_src ->
        (match translate_expr_fixed cfg vr eval_fn oracle_fn a.ca_concrete with
         | Some te ->
           let te1 = coerce_fixed cfg false vr eval_fn r_src te in
           let te2 = coerce_fixed cfg true vr eval_fn a.ca_formal_range te1 in
           (a.ca_formal,te2)::[]
         | None -> [])
      | _ -> []) args
  in
  let s_ext = apron_enter_scope_fixed m formal_vars s in
  let s_assigned = m.am_assign_array s_ext eqs in maybe_bottom m s_assigned

(** val apron_finalize_call_fixed :
    'a1 apronManager -> var_id list -> 'a1 -> 'a1 or_bottom **)

let apron_finalize_call_fixed m leaving_formals post =
  Value (apron_leave_scope_fixed m leaving_formals post)

(** val apron_memexec_overwrite :
    'a1 apronManager -> var_id list -> 'a1 -> 'a1 -> 'a1 **)

let apron_memexec_overwrite m bases on_s _ =
  apron_kill_bases m bases on_s

type box_state =
| BBot of env_t
| BState of env_t * (var_id*apron_itv) list

(** val box_lookup : (var_id*apron_itv) list -> var_id -> apron_itv **)

let rec box_lookup m x =
  match m with
  | [] -> aitv_top
  | p::rest ->
    let y,iv = p in if Zarith_shim.z_eqb x y then iv else box_lookup rest x

(** val box_set :
    (var_id*apron_itv) list -> var_id -> apron_itv -> (var_id*apron_itv) list **)

let rec box_set m x iv =
  match m with
  | [] -> (x,iv)::[]
  | p::rest ->
    let y,iv0 = p in
    if Zarith_shim.z_eqb x y
    then (x,iv)::rest
    else (y,iv0)::(box_set rest x iv)

(** val aitv_leq : apron_itv -> apron_itv -> bool **)

let aitv_leq i1 i2 =
  match i1 with
  | AItvBot -> true
  | AItv (lo1, hi1) ->
    (match i2 with
     | AItvBot -> false
     | AItv (lo2, hi2) ->
       if aitv_is_bottom i1
       then true
       else (&&)
              (match lo2 with
               | Some l2 ->
                 (match lo1 with
                  | Some l1 -> Zarith_shim.z_leb l2 l1
                  | None -> false)
               | None -> true)
              (match hi2 with
               | Some h2 ->
                 (match hi1 with
                  | Some h1 -> Zarith_shim.z_leb h1 h2
                  | None -> false)
               | None -> true))

(** val aitv_join : apron_itv -> apron_itv -> apron_itv **)

let aitv_join i1 i2 =
  if aitv_is_bottom i1
  then i2
  else if aitv_is_bottom i2
       then i1
       else (match i1 with
             | AItvBot -> aitv_top
             | AItv (lo1, hi1) ->
               (match i2 with
                | AItvBot -> aitv_top
                | AItv (lo2, hi2) ->
                  let lo =
                    match lo1 with
                    | Some l1 ->
                      (match lo2 with
                       | Some l2 -> Some (Zarith_shim.z_min l1 l2)
                       | None -> None)
                    | None -> None
                  in
                  let hi =
                    match hi1 with
                    | Some h1 ->
                      (match hi2 with
                       | Some h2 -> Some (Zarith_shim.z_max h1 h2)
                       | None -> None)
                    | None -> None
                  in
                  AItv (lo, hi)))

(** val aitv_widen : apron_itv -> apron_itv -> apron_itv **)

let aitv_widen i1 i2 =
  if aitv_is_bottom i1
  then i2
  else if aitv_is_bottom i2
       then i1
       else (match i1 with
             | AItvBot -> aitv_top
             | AItv (lo1, hi1) ->
               (match i2 with
                | AItvBot -> aitv_top
                | AItv (lo2, hi2) ->
                  let lo =
                    match lo1 with
                    | Some l1 ->
                      (match lo2 with
                       | Some l2 ->
                         if Zarith_shim.z_ltb l2 l1 then None else Some l1
                       | None -> None)
                    | None -> None
                  in
                  let hi =
                    match hi1 with
                    | Some h1 ->
                      (match hi2 with
                       | Some h2 ->
                         if Zarith_shim.z_ltb h1 h2 then None else Some h1
                       | None -> None)
                    | None -> None
                  in
                  AItv (lo, hi)))

(** val aitv_meet : apron_itv -> apron_itv -> apron_itv **)

let aitv_meet i1 i2 =
  match i1 with
  | AItvBot -> AItvBot
  | AItv (lo1, hi1) ->
    (match i2 with
     | AItvBot -> AItvBot
     | AItv (lo2, hi2) ->
       let lo =
         match lo1 with
         | Some l ->
           (match lo2 with
            | Some l2 -> Some (Zarith_shim.z_max l l2)
            | None -> Some l)
         | None -> lo2
       in
       let hi =
         match hi1 with
         | Some h ->
           (match hi2 with
            | Some h2 -> Some (Zarith_shim.z_min h h2)
            | None -> Some h)
         | None -> hi2
       in
       aitv_of_bounds lo hi)

(** val aitv_neg : apron_itv -> apron_itv **)

let aitv_neg = function
| AItvBot -> AItvBot
| AItv (lo, hi) ->
  aitv_of_bounds (option_map Zarith_shim.z_opp hi)
    (option_map Zarith_shim.z_opp lo)

(** val aitv_add : apron_itv -> apron_itv -> apron_itv **)

let aitv_add i1 i2 =
  match i1 with
  | AItvBot -> AItvBot
  | AItv (lo1, hi1) ->
    (match i2 with
     | AItvBot -> AItvBot
     | AItv (lo2, hi2) ->
       aitv_of_bounds (opt_map2 Zarith_shim.z_add lo1 lo2)
         (opt_map2 Zarith_shim.z_add hi1 hi2))

(** val aitv_sub : apron_itv -> apron_itv -> apron_itv **)

let aitv_sub i1 i2 =
  aitv_add i1 (aitv_neg i2)

(** val aitv_mul : apron_itv -> apron_itv -> apron_itv **)

let aitv_mul i1 i2 =
  match i1 with
  | AItvBot -> AItvBot
  | AItv (o, o0) ->
    (match o with
     | Some l1 ->
       (match o0 with
        | Some h1 ->
          (match i2 with
           | AItvBot -> AItvBot
           | AItv (o1, o2) ->
             (match o1 with
              | Some l2 ->
                (match o2 with
                 | Some h2 ->
                   if (||) (Zarith_shim.z_ltb h1 l1) (Zarith_shim.z_ltb h2 l2)
                   then AItvBot
                   else let p1 = Zarith_shim.z_mul l1 l2 in
                        let p2 = Zarith_shim.z_mul l1 h2 in
                        let p3 = Zarith_shim.z_mul h1 l2 in
                        let p4 = Zarith_shim.z_mul h1 h2 in
                        AItv ((Some
                        (Zarith_shim.z_min (Zarith_shim.z_min p1 p2)
                          (Zarith_shim.z_min p3 p4))),
                        (Some
                        (Zarith_shim.z_max (Zarith_shim.z_max p1 p2)
                          (Zarith_shim.z_max p3 p4))))
                 | None -> aitv_top)
              | None -> aitv_top))
        | None -> (match i2 with
                   | AItvBot -> AItvBot
                   | AItv (_, _) -> aitv_top))
     | None -> (match i2 with
                | AItvBot -> AItvBot
                | AItv (_, _) -> aitv_top))

(** val box_get : env_t -> (var_id*apron_itv) list -> var_id -> apron_itv **)

let box_get e m x =
  if env_mem x e then box_lookup m x else aitv_top

(** val box_eval_texpr :
    env_t -> (var_id*apron_itv) list -> apron_texpr -> apron_itv **)

let rec box_eval_texpr e m = function
| ATCst c -> aitv_singleton c
| ATItv iv -> iv
| ATVar x -> box_get e m x
| ATUnop (_, e1) -> aitv_neg (box_eval_texpr e m e1)
| ATBinop (a, e1, e2) ->
  (match a with
   | ABAdd -> aitv_add (box_eval_texpr e m e1) (box_eval_texpr e m e2)
   | ABSub -> aitv_sub (box_eval_texpr e m e1) (box_eval_texpr e m e2)
   | ABMul -> aitv_mul (box_eval_texpr e m e1) (box_eval_texpr e m e2)
   | _ -> aitv_top)

(** val box_env : box_state -> env_t **)

let box_env = function
| BBot e -> e
| BState (e, _) -> e

(** val box_top : env_t -> box_state **)

let box_top e =
  BState (e, [])

(** val box_bottom : env_t -> box_state **)

let box_bottom e =
  BBot e

(** val box_is_bottom : box_state -> bool **)

let box_is_bottom = function
| BBot _ -> true
| BState (e, m) -> existsb (fun x -> aitv_is_bottom (box_lookup m x)) e

(** val box_is_leq : box_state -> box_state -> bool **)

let box_is_leq s1 s2 =
  if box_is_bottom s1
  then true
  else (match s1 with
        | BBot _ -> (match s2 with
                     | BBot _ -> false
                     | BState (_, _) -> true)
        | BState (e1, m1) ->
          (match s2 with
           | BBot _ -> false
           | BState (_, m2) ->
             forallb (fun x -> aitv_leq (box_lookup m1 x) (box_lookup m2 x))
               e1))

(** val box_join : box_state -> box_state -> box_state **)

let box_join s1 s2 =
  if box_is_bottom s1
  then s2
  else if box_is_bottom s2
       then s1
       else (match s1 with
             | BBot _ -> s1
             | BState (e1, m1) ->
               (match s2 with
                | BBot _ -> s1
                | BState (_, m2) ->
                  BState (e1,
                    (map (fun x ->
                      x,(aitv_join (box_lookup m1 x) (box_lookup m2 x))) e1))))

(** val box_widen : box_state -> box_state -> box_state **)

let box_widen s1 s2 =
  if box_is_bottom s1
  then s2
  else if box_is_bottom s2
       then s1
       else (match s1 with
             | BBot _ -> s1
             | BState (e1, m1) ->
               (match s2 with
                | BBot _ -> s1
                | BState (_, m2) ->
                  BState (e1,
                    (map (fun x ->
                      x,(aitv_widen (box_lookup m1 x) (box_lookup m2 x))) e1))))

(** val box_meet : box_state -> box_state -> box_state **)

let box_meet s1 s2 =
  match s1 with
  | BBot e -> BBot e
  | BState (e1, m1) ->
    (match s2 with
     | BBot e -> BBot e
     | BState (_, m2) ->
       let m' =
         map (fun x -> x,(aitv_meet (box_lookup m1 x) (box_lookup m2 x))) e1
       in
       if existsb (fun p -> aitv_is_bottom (snd p)) m'
       then BBot e1
       else BState (e1, m'))

(** val box_change_env : box_state -> env_t -> box_state **)

let box_change_env s e =
  match s with
  | BBot _ -> BBot e
  | BState (e0, m) ->
    let m' = map (fun x -> x,(box_get e0 m x)) e in BState (e, m')

(** val box_forget : box_state -> var_id list -> box_state **)

let box_forget s xs =
  match s with
  | BBot e -> BBot e
  | BState (e, m) ->
    BState (e, (fold_left (fun acc x -> box_set acc x aitv_top) xs m))

(** val box_assign : box_state -> var_id -> apron_texpr -> box_state **)

let box_assign s x te =
  match s with
  | BBot e -> BBot e
  | BState (e, m) ->
    let iv = box_eval_texpr e m te in
    if aitv_is_bottom iv then BBot e else BState (e, (box_set m x iv))

(** val box_assign_array :
    box_state -> (var_id*apron_texpr) list -> box_state **)

let box_assign_array s eqs =
  match s with
  | BBot e -> BBot e
  | BState (e, m) ->
    let evaluated = map (fun p -> (fst p),(box_eval_texpr e m (snd p))) eqs in
    if existsb (fun p -> aitv_is_bottom (snd p)) evaluated
    then BBot e
    else BState (e,
           (fold_left (fun acc p -> box_set acc (fst p) (snd p)) evaluated m))

(** val box_refine_one :
    env_t -> (var_id*apron_itv) list -> apron_tcons -> box_state **)

let box_refine_one e m tc =
  let iv_e = box_eval_texpr e m tc.tc_expr in
  let unsat =
    match tc.tc_rel with
    | AREq ->
      (match iv_e with
       | AItvBot -> true
       | AItv (o, o0) ->
         (match o with
          | Some lo ->
            (match o0 with
             | Some hi ->
               (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                 (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
             | None -> Zarith_shim.z_ltb Zarith_shim.z_zero lo)
          | None ->
            (match o0 with
             | Some hi -> Zarith_shim.z_ltb hi Zarith_shim.z_zero
             | None -> false)))
    | ARDiseq ->
      (match iv_e with
       | AItvBot -> true
       | AItv (o, o0) ->
         (match o with
          | Some lo ->
            (match o0 with
             | Some hi ->
               (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
             | None -> false)
          | None -> false))
    | ARSupeq ->
      (match iv_e with
       | AItvBot -> true
       | AItv (_, o0) ->
         (match o0 with
          | Some hi -> Zarith_shim.z_ltb hi Zarith_shim.z_zero
          | None -> false))
    | ARSup ->
      (match iv_e with
       | AItvBot -> true
       | AItv (_, o0) ->
         (match o0 with
          | Some hi -> Zarith_shim.z_leb hi Zarith_shim.z_zero
          | None -> false))
  in
  if unsat
  then BBot e
  else (match tc.tc_rel with
        | AREq ->
          (match tc.tc_expr with
           | ATBinop (a, a0, a1) ->
             (match a with
              | ABSub ->
                (match a0 with
                 | ATVar x ->
                   (match a1 with
                    | ATCst c ->
                      let iv' = aitv_meet (box_get e m x) (aitv_singleton c)
                      in
                      if aitv_is_bottom iv'
                      then BBot e
                      else BState (e, (box_set m x iv'))
                    | ATItv iv ->
                      let iv' = aitv_meet (box_get e m x) iv in
                      if aitv_is_bottom iv'
                      then BBot e
                      else BState (e, (box_set m x iv'))
                    | _ -> BState (e, m))
                 | _ -> BState (e, m))
              | _ -> BState (e, m))
           | _ -> BState (e, m))
        | ARDiseq -> BState (e, m)
        | ARSupeq ->
          (match tc.tc_expr with
           | ATUnop (_, a0) ->
             (match a0 with
              | ATBinop (a1, a2, a3) ->
                (match a1 with
                 | ABSub ->
                   (match a2 with
                    | ATVar x ->
                      (match a3 with
                       | ATCst c ->
                         let iv' =
                           aitv_meet (box_get e m x) (AItv (None, (Some c)))
                         in
                         if aitv_is_bottom iv'
                         then BBot e
                         else BState (e, (box_set m x iv'))
                       | _ -> BState (e, m))
                    | _ -> BState (e, m))
                 | _ -> BState (e, m))
              | _ -> BState (e, m))
           | ATBinop (a, a0, a1) ->
             (match a with
              | ABSub ->
                (match a0 with
                 | ATVar x ->
                   (match a1 with
                    | ATCst c ->
                      let iv' =
                        aitv_meet (box_get e m x) (AItv ((Some c), None))
                      in
                      if aitv_is_bottom iv'
                      then BBot e
                      else BState (e, (box_set m x iv'))
                    | _ -> BState (e, m))
                 | _ -> BState (e, m))
              | _ -> BState (e, m))
           | _ -> BState (e, m))
        | ARSup ->
          (match tc.tc_expr with
           | ATUnop (_, a0) ->
             (match a0 with
              | ATBinop (a1, a2, a3) ->
                (match a1 with
                 | ABSub ->
                   (match a2 with
                    | ATVar x ->
                      (match a3 with
                       | ATCst c ->
                         let iv' =
                           aitv_meet (box_get e m x) (AItv (None, (Some
                             (Zarith_shim.z_sub c ((fun p -> p)
                               Zarith_shim.z_one)))))
                         in
                         if aitv_is_bottom iv'
                         then BBot e
                         else BState (e, (box_set m x iv'))
                       | _ -> BState (e, m))
                    | _ -> BState (e, m))
                 | _ -> BState (e, m))
              | _ -> BState (e, m))
           | ATBinop (a, a0, a1) ->
             (match a with
              | ABSub ->
                (match a0 with
                 | ATVar x ->
                   (match a1 with
                    | ATCst c ->
                      let iv' =
                        aitv_meet (box_get e m x) (AItv ((Some
                          (Zarith_shim.z_add c ((fun p -> p)
                            Zarith_shim.z_one))),
                          None))
                      in
                      if aitv_is_bottom iv'
                      then BBot e
                      else BState (e, (box_set m x iv'))
                    | _ -> BState (e, m))
                 | _ -> BState (e, m))
              | _ -> BState (e, m))
           | _ -> BState (e, m)))

(** val box_meet_tcons : box_state -> apron_tcons list -> box_state **)

let rec box_meet_tcons s = function
| [] -> s
| c::rest ->
  (match s with
   | BBot e -> BBot e
   | BState (e, m) -> box_meet_tcons (box_refine_one e m c) rest)

(** val box_bound_texpr : box_state -> apron_texpr -> apron_itv **)

let box_bound_texpr s te =
  match s with
  | BBot _ -> AItvBot
  | BState (e, m) -> box_eval_texpr e m te

(** val box_manager : box_state apronManager **)

let box_manager =
  { am_env = box_env; am_top = box_top; am_bottom = box_bottom; am_is_bottom =
    box_is_bottom; am_is_leq = box_is_leq; am_join = box_join; am_widen =
    box_widen; am_meet = box_meet; am_change_env = box_change_env; am_forget =
    box_forget; am_assign = box_assign; am_assign_array = box_assign_array;
    am_meet_tcons = box_meet_tcons; am_bound_texpr = box_bound_texpr }

(** val cmp_option_Z : Zarith_shim.z option -> Zarith_shim.z option -> int **)

let cmp_option_Z o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Zarith_shim.z_compare a b
               | None -> 1)
  | None -> (match o2 with
             | Some _ -> (-1)
             | None -> 0)

(** val cmp_lex : int -> int -> int **)

let cmp_lex c1 c2 =
  (fun feq flt fgt c -> if c = 0 then feq () else if c < 0 then flt () else fgt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val cmp_aitv : apron_itv -> apron_itv -> int **)

let cmp_aitv i1 i2 =
  match i1 with
  | AItvBot -> (match i2 with
                | AItvBot -> 0
                | AItv (_, _) -> (-1))
  | AItv (l1, h1) ->
    (match i2 with
     | AItvBot -> 1
     | AItv (l2, h2) -> cmp_lex (cmp_option_Z l1 l2) (cmp_option_Z h1 h2))

(** val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int **)

let rec cmp_list cmpA l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> 0
           | _::_ -> (-1))
  | x::xs ->
    (match l2 with
     | [] -> 1
     | y::ys -> cmp_lex (cmpA x y) (cmp_list cmpA xs ys))

(** val cmp_binding : (var_id*apron_itv) -> (var_id*apron_itv) -> int **)

let cmp_binding p1 p2 =
  cmp_lex (Zarith_shim.z_compare (fst p1) (fst p2))
    (cmp_aitv (snd p1) (snd p2))

(** val box_compare : box_state -> box_state -> int **)

let box_compare s1 s2 =
  match s1 with
  | BBot e1 ->
    (match s2 with
     | BBot e2 -> cmp_list Zarith_shim.z_compare e1 e2
     | BState (_, _) -> (-1))
  | BState (e1, m1) ->
    (match s2 with
     | BBot _ -> 1
     | BState (e2, m2) ->
       cmp_lex (cmp_list Zarith_shim.z_compare e1 e2)
         (cmp_list cmp_binding m1 m2))

type 'c ctxAbs = { ca_top : 'c; ca_narrow : ('c -> 'c -> 'c or_bottom) }

(** val ctx_prod_top : 'a1 ctxAbs -> 'a2 ctxAbs -> 'a1*'a2 **)

let ctx_prod_top aL aR =
  aL.ca_top,aR.ca_top

(** val ctx_prod_narrow :
    'a1 ctxAbs -> 'a2 ctxAbs -> ('a1*'a2) -> ('a1*'a2) -> ('a1*'a2) or_bottom **)

let ctx_prod_narrow aL aR p1 p2 =
  match aL.ca_narrow (fst p1) (fst p2) with
  | Bottom -> Bottom
  | Value l' ->
    (match aR.ca_narrow (snd p1) (snd p2) with
     | Bottom -> Bottom
     | Value r' -> Value (l',r'))

type 'a eva_truth =
| TrTrue
| TrTrueReduced of 'a
| TrFalse
| TrUnknown of 'a
| TrUnreachable

(** val narrow_any_truth :
    ('a1 -> 'a2 -> 'a3) -> 'a1 -> 'a1 eva_truth -> 'a2 -> 'a2 eva_truth -> 'a3
    eva_truth **)

let narrow_any_truth combine v1 t1 v2 t2 =
  match t1 with
  | TrTrue ->
    (match t2 with
     | TrTrue -> TrTrue
     | TrTrueReduced u2 -> TrTrueReduced (combine v1 u2)
     | TrUnknown u2 -> TrTrueReduced (combine v1 u2)
     | _ -> TrUnreachable)
  | TrTrueReduced u1 ->
    (match t2 with
     | TrTrue -> TrTrueReduced (combine u1 v2)
     | TrTrueReduced u2 -> TrTrueReduced (combine u1 u2)
     | TrUnknown u2 -> TrTrueReduced (combine u1 u2)
     | _ -> TrUnreachable)
  | TrFalse ->
    (match t2 with
     | TrFalse -> TrFalse
     | TrUnknown _ -> TrFalse
     | _ -> TrUnreachable)
  | TrUnknown u1 ->
    (match t2 with
     | TrTrue -> TrTrueReduced (combine u1 v2)
     | TrTrueReduced u2 -> TrTrueReduced (combine u1 u2)
     | TrFalse -> TrFalse
     | TrUnknown u2 -> TrUnknown (combine u1 u2)
     | TrUnreachable -> TrUnreachable)
  | TrUnreachable -> TrUnreachable

(** val narrow_truth :
    ('a1*'a1 eva_truth) -> ('a2*'a2 eva_truth) -> ('a1*'a2) eva_truth **)

let narrow_truth p1 p2 =
  narrow_any_truth (fun x x0 -> x,x0) (fst p1) (snd p1) (fst p2) (snd p2)

(** val narrow_truth_pair :
    (('a1*'a1)*('a1*'a1) eva_truth) -> (('a2*'a2)*('a2*'a2) eva_truth) ->
    (('a1*'a2)*('a1*'a2)) eva_truth **)

let narrow_truth_pair p1 p2 =
  narrow_any_truth (fun la rb -> ((fst la),(fst rb)),((snd la),(snd rb)))
    (fst p1) (snd p1) (fst p2) (snd p2)

type z_or_top =
| ZTop
| ZVal of Zarith_shim.z

type 'v valAbs =
  'v -> 'v -> 'v or_bottom
  (* singleton inductive, whose constructor was mk_val_abs *)

type ('v, 'zon, 'l, 'o) locAbs = { la_top : 'l; la_size : ('l -> z_or_top);
                                   la_is_volatile : ('l -> bool);
                                   la_enum_valid_bits : ('l -> 'zon);
                                   la_replace_base : ((Zarith_shim.z ->
                                                     Zarith_shim.z) -> 'l ->
                                                     'l);
                                   la_assume_no_overlap : (bool -> 'l -> 'l ->
                                                          ('l*'l) eva_truth);
                                   la_assume_valid_loc : (bool -> bool -> 'l
                                                         -> 'l eva_truth);
                                   la_no_offset : 'o;
                                   la_forward_field : (Zarith_shim.z -> 'o ->
                                                      'o);
                                   la_forward_index : ('v -> 'o -> 'o);
                                   la_forward_var : (Zarith_shim.z -> 'o -> 'l
                                                    or_bottom);
                                   la_forward_ptr : ('v -> 'o -> 'l or_bottom);
                                   la_eval_varinfo : (Zarith_shim.z -> 'l);
                                   la_to_value : ('l -> 'v or_bottom);
                                   la_backward_var : (Zarith_shim.z -> 'l ->
                                                     'o or_bottom);
                                   la_backward_field : (Zarith_shim.z -> 'o ->
                                                       'o or_bottom);
                                   la_backward_ptr : ('v -> 'o -> 'l ->
                                                     ('v*'o) or_bottom);
                                   la_backward_index : ('v -> 'o -> 'o ->
                                                       ('v*'o) or_bottom) }

(** val loc_prod_size_checked :
    ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> ('a3*'a5) ->
    z_or_top or_bottom **)

let loc_prod_size_checked aL aR p =
  match aL.la_size (fst p) with
  | ZTop -> Value (aR.la_size (snd p))
  | ZVal ls ->
    (match aR.la_size (snd p) with
     | ZTop -> Value (ZVal ls)
     | ZVal rs -> if Zarith_shim.z_eqb ls rs then Value (ZVal ls) else Bottom)

(** val loc_prod_is_volatile :
    ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> ('a3*'a5) ->
    bool **)

let loc_prod_is_volatile aL aR p =
  (&&) (aL.la_is_volatile (fst p)) (aR.la_is_volatile (snd p))

(** val loc_prod_assume_no_overlap :
    ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> bool ->
    ('a3*'a5) -> ('a3*'a5) -> (('a3*'a5)*('a3*'a5)) eva_truth **)

let loc_prod_assume_no_overlap aL aR partial p1 p2 =
  let lt = aL.la_assume_no_overlap partial (fst p1) (fst p2) in
  let rt = aR.la_assume_no_overlap partial (snd p1) (snd p2) in
  narrow_truth_pair (((fst p1),(fst p2)),lt) (((snd p1),(snd p2)),rt)

(** val loc_prod_assume_valid_loc :
    ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> bool -> bool
    -> ('a3*'a5) -> ('a3*'a5) eva_truth **)

let loc_prod_assume_valid_loc aL aR for_writing bitfield p =
  let lt = aL.la_assume_valid_loc for_writing bitfield (fst p) in
  let rt = aR.la_assume_valid_loc for_writing bitfield (snd p) in
  narrow_truth ((fst p),lt) ((snd p),rt)

(** val loc_prod_to_value :
    'a1 valAbs -> ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs
    -> ('a3*'a5) -> 'a1 or_bottom **)

let loc_prod_to_value vA aL aR p =
  match aL.la_to_value (fst p) with
  | Bottom -> Bottom
  | Value vl ->
    (match aR.la_to_value (snd p) with
     | Bottom -> Bottom
     | Value vr -> vA vl vr)

type simple_ctx = itv

(** val simple_ctx_abs : simple_ctx ctxAbs **)

let simple_ctx_abs =
  { ca_top = top; ca_narrow = narrow }

type simple_loc = { sl_base : Zarith_shim.z option; sl_offset : itv;
                    sl_size : z_or_top; sl_volatile : bool }

(** val simple_loc_top : simple_loc **)

let simple_loc_top =
  { sl_base = None; sl_offset = top; sl_size = ZTop; sl_volatile = true }

(** val simple_loc_abs : (itv, itv, simple_loc, itv) locAbs **)

let simple_loc_abs =
  { la_top = simple_loc_top; la_size = (fun s -> s.sl_size); la_is_volatile =
    (fun s -> s.sl_volatile); la_enum_valid_bits = (fun s -> s.sl_offset);
    la_replace_base = (fun subst l -> { sl_base =
    (option_map subst l.sl_base); sl_offset = l.sl_offset; sl_size =
    l.sl_size; sl_volatile = l.sl_volatile }); la_assume_no_overlap =
    (fun _ l1 l2 ->
    match l1.sl_base with
    | Some b1 ->
      (match l2.sl_base with
       | Some b2 ->
         if Zarith_shim.z_eqb b1 b2 then TrUnknown (l1,l2) else TrTrue
       | None -> TrUnknown (l1,l2))
    | None -> TrUnknown (l1,l2)); la_assume_valid_loc = (fun _ _ l ->
    TrUnknown l); la_no_offset = (inject_singleton Zarith_shim.z_zero);
    la_forward_field = (fun _ o -> o); la_forward_index = (fun _ o -> o);
    la_forward_var = (fun b o -> Value { sl_base = (Some b); sl_offset = o;
    sl_size = ZTop; sl_volatile = false }); la_forward_ptr = (fun v _ -> Value
    { sl_base = None; sl_offset = v; sl_size = ZTop; sl_volatile = true });
    la_eval_varinfo = (fun b -> { sl_base = (Some b); sl_offset =
    (inject_singleton Zarith_shim.z_zero); sl_size = ZTop; sl_volatile =
    false }); la_to_value = (fun l -> Value l.sl_offset); la_backward_var =
    (fun _ l -> Value l.sl_offset); la_backward_field = (fun _ o -> Value o);
    la_backward_ptr = (fun v o _ -> Value (v,o)); la_backward_index =
    (fun idx _ o -> Value (idx,o)) }

(** val api_apron_mk_range : Zarith_shim.z -> bool -> bool -> int_range **)

let api_apron_mk_range bits signed is_bool =
  { ir_bits = bits; ir_signed = signed; ir_is_bool = is_bool }

(** val api_apron_mk_cfg : bool -> bool -> overflow_cfg **)

let api_apron_mk_cfg warn_signed warn_unsigned =
  { warn_signed_overflow = warn_signed; warn_unsigned_overflow =
    warn_unsigned }

(** val api_apron_default_cfg : overflow_cfg **)

let api_apron_default_cfg =
  default_overflow_cfg

(** val api_apron_range_inf : int_range -> Zarith_shim.z **)

let api_apron_range_inf =
  range_inf

(** val api_apron_range_sup : int_range -> Zarith_shim.z **)

let api_apron_range_sup =
  range_sup

(** val api_apron_range_size : int_range -> Zarith_shim.z **)

let api_apron_range_size =
  range_size

(** val api_apron_range_inclusion : int_range -> int_range -> bool **)

let api_apron_range_inclusion =
  range_inclusion

(** val api_apron_c99_wrap : int_range -> Zarith_shim.z -> Zarith_shim.z **)

let api_apron_c99_wrap =
  c99_wrap

(** val api_apron_reduce :
    var_ranges_t -> eval_fn_t -> apron_texpr -> int_range -> apron_texpr **)

let api_apron_reduce =
  reduce_fixed

(** val api_apron_coerce :
    overflow_cfg -> bool -> var_ranges_t -> eval_fn_t -> int_range ->
    apron_texpr -> apron_texpr **)

let api_apron_coerce =
  coerce_fixed

(** val api_apron_translate_expr :
    overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp ->
    apron_texpr option **)

let api_apron_translate_expr =
  translate_expr_fixed

(** val api_apron_constraint_expr :
    overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp -> bool
    -> apron_tcons option **)

let api_apron_constraint_expr =
  constraint_expr_fixed

(** val api_apron_truncate_interval :
    overflow_cfg -> int_range -> apron_itv -> apron_itv **)

let api_apron_truncate_interval =
  truncate_interval_fixed

(** val api_apron_ival_to_aitv : itv or_bottom -> apron_itv **)

let api_apron_ival_to_aitv =
  ival_to_apron_itv_fixed

(** val api_apron_aitv_to_ival : apron_itv -> itv or_bottom **)

let api_apron_aitv_to_ival =
  apron_itv_to_ival_fixed

(** val api_apron_reduce_itv : itv -> itv option -> (itv*itv) or_bottom **)

let api_apron_reduce_itv =
  reduce_apron_itv_fixed

(** val api_apron_box_top : env_t -> box_state **)

let api_apron_box_top =
  box_top

(** val api_apron_box_bottom : env_t -> box_state **)

let api_apron_box_bottom =
  box_bottom

(** val api_apron_box_env : box_state -> env_t **)

let api_apron_box_env =
  box_env

(** val api_apron_box_is_bottom : box_state -> bool **)

let api_apron_box_is_bottom =
  box_is_bottom

(** val api_apron_box_bound : box_state -> apron_texpr -> apron_itv **)

let api_apron_box_bound =
  box_bound_texpr

(** val api_apron_box_compare : box_state -> box_state -> int **)

let api_apron_box_compare =
  box_compare

(** val api_apron_is_included : box_state -> box_state -> bool **)

let api_apron_is_included s1 s2 =
  apron_is_included_fixed box_manager s1 s2

(** val api_apron_join : box_state -> box_state -> box_state **)

let api_apron_join s1 s2 =
  apron_join_fixed box_manager s1 s2

(** val api_apron_widen : box_state -> box_state -> box_state **)

let api_apron_widen s1 s2 =
  apron_widen_fixed box_manager s1 s2

(** val api_apron_narrow : box_state -> box_state -> box_state or_bottom **)

let api_apron_narrow s1 s2 =
  apron_narrow_fixed box_manager s1 s2

(** val api_apron_enter_scope : var_id list -> box_state -> box_state **)

let api_apron_enter_scope vars s =
  apron_enter_scope_fixed box_manager vars s

(** val api_apron_leave_scope : var_id list -> box_state -> box_state **)

let api_apron_leave_scope vars s =
  apron_leave_scope_fixed box_manager vars s

(** val api_apron_kill_location : loc_bases -> box_state -> box_state **)

let api_apron_kill_location lb s =
  apron_kill_location box_manager lb s

(** val api_apron_logic_assign : loc_bases -> box_state -> box_state **)

let api_apron_logic_assign lb s =
  apron_logic_assign box_manager lb s

(** val api_apron_update :
    overflow_cfg -> var_ranges_t -> oracle_fn_t -> (c_exp*apron_itv) list ->
    box_state -> box_state or_bottom **)

let api_apron_update cfg vr oracle_fn reduced s =
  apron_update_fixed box_manager cfg vr oracle_fn reduced s

(** val api_apron_assign :
    overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_lval -> loc_bases ->
    c_exp -> box_state -> box_state or_bottom **)

let api_apron_assign cfg vr oracle_fn lv lb rhs s =
  apron_assign_fixed box_manager cfg vr oracle_fn lv lb rhs s

(** val api_apron_assume :
    overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_exp -> bool -> box_state
    -> box_state or_bottom **)

let api_apron_assume cfg vr oracle_fn cond positive0 s =
  apron_assume_fixed box_manager cfg vr oracle_fn cond positive0 s

(** val api_apron_start_call :
    overflow_cfg -> var_ranges_t -> oracle_fn_t -> call_arg list -> box_state
    -> box_state or_bottom **)

let api_apron_start_call cfg vr oracle_fn args s =
  apron_start_call_fixed box_manager cfg vr oracle_fn args s

(** val api_apron_finalize_call :
    var_id list -> box_state -> box_state or_bottom **)

let api_apron_finalize_call leaving_formals post =
  apron_finalize_call_fixed box_manager leaving_formals post

(** val api_apron_memexec_overwrite :
    var_id list -> box_state -> box_state -> box_state **)

let api_apron_memexec_overwrite bases on_s by_s =
  apron_memexec_overwrite box_manager bases on_s by_s

(** val api_ctx_prod_top : simple_ctx*simple_ctx **)

let api_ctx_prod_top =
  ctx_prod_top simple_ctx_abs simple_ctx_abs

(** val api_ctx_prod_narrow :
    (simple_ctx*simple_ctx) -> (simple_ctx*simple_ctx) ->
    (simple_ctx*simple_ctx) or_bottom **)

let api_ctx_prod_narrow p1 p2 =
  ctx_prod_narrow simple_ctx_abs simple_ctx_abs p1 p2

(** val api_loc_prod_size_checked :
    (simple_loc*simple_loc) -> z_or_top or_bottom **)

let api_loc_prod_size_checked p =
  loc_prod_size_checked simple_loc_abs simple_loc_abs p

(** val api_loc_prod_is_volatile : (simple_loc*simple_loc) -> bool **)

let api_loc_prod_is_volatile p =
  loc_prod_is_volatile simple_loc_abs simple_loc_abs p

(** val api_loc_prod_assume_no_overlap :
    bool -> (simple_loc*simple_loc) -> (simple_loc*simple_loc) ->
    ((simple_loc*simple_loc)*(simple_loc*simple_loc)) eva_truth **)

let api_loc_prod_assume_no_overlap partial p1 p2 =
  loc_prod_assume_no_overlap simple_loc_abs simple_loc_abs partial p1 p2

(** val api_loc_prod_assume_valid_loc :
    bool -> bool -> (simple_loc*simple_loc) -> (simple_loc*simple_loc)
    eva_truth **)

let api_loc_prod_assume_valid_loc fw bf p =
  loc_prod_assume_valid_loc simple_loc_abs simple_loc_abs fw bf p

(** val api_loc_prod_to_value : (simple_loc*simple_loc) -> itv or_bottom **)

let api_loc_prod_to_value p =
  loc_prod_to_value narrow simple_loc_abs simple_loc_abs p
