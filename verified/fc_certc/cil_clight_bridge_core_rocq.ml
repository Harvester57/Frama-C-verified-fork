
type __ = Obj.t
let __ = let rec f _ = Obj.repr f in Obj.repr f

(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : __ -> __ -> ('a1 * 'a2) -> 'a1 **)

let fst _ _ = function
| (x, _) -> x

(** val snd : __ -> __ -> ('a1 * 'a2) -> 'a2 **)

let snd _ _ = function
| (_, y) -> y

(** val app : __ -> 'a1 list -> 'a1 list -> 'a1 list **)

let rec app a l m =
  match l with
  | [] -> m
  | a0 :: l1 -> a0 :: (app a l1 m)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Pos =
 struct
  (** val add_carry : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec add_carry x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> Zarith_shim.z_2p1 (add_carry p q))
        (fun q -> Zarith_shim.z_2p (add_carry p q))
        (fun _ -> Zarith_shim.z_2p1 (Zarith_shim.z_succ p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> Zarith_shim.z_2p (add_carry p q))
        (fun q -> Zarith_shim.z_2p1 (Zarith_shim.z_add p q))
        (fun _ -> Zarith_shim.z_2p (Zarith_shim.z_succ p))
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun q -> Zarith_shim.z_2p1 (Zarith_shim.z_succ q))
        (fun q -> Zarith_shim.z_2p (Zarith_shim.z_succ q))
        (fun _ -> Zarith_shim.z_2p1 Zarith_shim.z_one)
        y)
      x

  (** val pred_double : Zarith_shim.z -> Zarith_shim.z **)

  let rec pred_double x =
    Zarith_shim.z_pos_case
      (fun p -> Zarith_shim.z_2p1 (Zarith_shim.z_2p p))
      (fun p -> Zarith_shim.z_2p1 (pred_double p))
      (fun _ -> Zarith_shim.z_one)
      x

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
      (fun p -> IsPos (Zarith_shim.z_2p (pred_double p)))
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
        (fun _ -> IsPos (pred_double p))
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
        (fun _ -> IsPos (pred_double p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> double_mask (sub_mask_carry p q))
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun _ -> double_pred_mask p)
        y)
      (fun _ -> IsNeg)
      x

  (** val iter : __ -> ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter a f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter a f (iter a f x n') n'))
      (fun n' -> iter a f (iter a f x n') n')
      (fun _ -> f x)
      n0

  (** val div2 : Zarith_shim.z -> Zarith_shim.z **)

  let div2 p =
    Zarith_shim.z_pos_case
      (fun p0 -> p0)
      (fun p0 -> p0)
      (fun _ -> Zarith_shim.z_one)
      p

  (** val div2_up : Zarith_shim.z -> Zarith_shim.z **)

  let div2_up p =
    Zarith_shim.z_pos_case
      (fun p0 -> Zarith_shim.z_succ p0)
      (fun p0 -> p0)
      (fun _ -> Zarith_shim.z_one)
      p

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
  (** val eqb : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let rec eqb p q =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun q0 -> eqb p0 q0)
        (fun _ -> false)
        (fun _ -> false)
        q)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun q0 -> eqb p0 q0)
        (fun _ -> false)
        q)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun _ -> false)
        (fun _ -> true)
        q)
      p
 end

module N =
 struct
  (** val succ_double : Zarith_shim.z -> Zarith_shim.z **)

  let succ_double x =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_one)
      (fun p -> (Zarith_shim.z_2p1 p))
      x

  (** val double : Zarith_shim.z -> Zarith_shim.z **)

  let double n0 =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> (Zarith_shim.z_2p p))
      n0

  (** val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let sub n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun n' ->
      Zarith_shim.z_n_case
        (fun _ -> n0)
        (fun m' ->
        match Pos.sub_mask n' m' with
        | Pos.IsPos p -> p
        | _ -> Zarith_shim.z_zero)
        m)
      n0

  (** val compare : Zarith_shim.z -> Zarith_shim.z -> int **)

  let compare n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_n_case
                  (fun _ -> 0)
                  (fun _ -> (-1))
                  m)
      (fun n' ->
      Zarith_shim.z_n_case
        (fun _ -> 1)
        (fun m' -> Zarith_shim.z_compare n' m')
        m)
      n0

  (** val leb : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let leb x y =
    (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
      (fun _ -> true)
      (fun _ -> true)
      (fun _ -> false)
      (compare x y)

  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = succ_double r in
      if leb b r' then ((succ_double q), (sub r' b)) else ((double q), r'))
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = double r in
      if leb b r' then ((succ_double q), (sub r' b)) else ((double q), r'))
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
 end

(** val map : __ -> __ -> ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map a b f = function
| [] -> []
| a0 :: l0 -> (f a0) :: (map a b f l0)

(** val flat_map : __ -> __ -> ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map a b f = function
| [] -> []
| x :: l0 -> app __ (f x) (flat_map a b f l0)

(** val forallb : __ -> ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb a f = function
| [] -> true
| a0 :: l0 -> (&&) (f a0) (forallb a f l0)

type bridge_error =
| MachdepMismatch of Zarith_shim.z
| TypeOrSignednessMismatch of Zarith_shim.z
| ImplicitCastMismatch of Zarith_shim.z
| VolatileMismatch of Zarith_shim.z
| BitfieldUnsupported of Zarith_shim.z
| EvalOrderSideEffectHazard of Zarith_shim.z
| FloatLiteralMismatch of Zarith_shim.z
| UnsupportedAsmOrGnuExt of Zarith_shim.z
| ControlFlowMismatch of Zarith_shim.z
| GlobalInitMismatch of Zarith_shim.z
| DuplicateStrongSymbol of Zarith_shim.z
| CrossTuInterfaceMismatch of Zarith_shim.z
| UnresolvedExtern of Zarith_shim.z
| CrossTuCompositeMismatch of Zarith_shim.z

type 'a validation_result =
| VOk of 'a
| VErr of bridge_error

(** val vbind :
    __ -> __ -> 'a1 validation_result -> ('a1 -> 'a2 validation_result) -> 'a2
    validation_result **)

let vbind _ _ r f =
  match r with
  | VOk a -> f a
  | VErr e -> VErr e

(** val bridge_error_code : bridge_error -> Zarith_shim.z **)

let bridge_error_code = function
| MachdepMismatch _ -> Zarith_shim.z_one
| TypeOrSignednessMismatch _ -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ImplicitCastMismatch _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| VolatileMismatch _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| BitfieldUnsupported _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| EvalOrderSideEffectHazard _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| FloatLiteralMismatch _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| UnsupportedAsmOrGnuExt _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| ControlFlowMismatch _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| GlobalInitMismatch _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| DuplicateStrongSymbol _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| CrossTuInterfaceMismatch _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| UnresolvedExtern _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| CrossTuCompositeMismatch _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))

(** val bridge_error_detail : bridge_error -> Zarith_shim.z **)

let bridge_error_detail = function
| MachdepMismatch c -> c
| TypeOrSignednessMismatch c -> c
| ImplicitCastMismatch c -> c
| VolatileMismatch c -> c
| BitfieldUnsupported c -> c
| EvalOrderSideEffectHazard c -> c
| FloatLiteralMismatch c -> c
| UnsupportedAsmOrGnuExt c -> c
| ControlFlowMismatch c -> c
| GlobalInitMismatch c -> c
| DuplicateStrongSymbol c -> c
| CrossTuInterfaceMismatch c -> c
| UnresolvedExtern c -> c
| CrossTuCompositeMismatch c -> c

type bsignedness =
| BSigned
| BUnsigned

type bintsize =
| BI8
| BI16
| BI32
| BIBool

type bfloatsize =
| BF32
| BF64

type btype =
| BTvoid
| BTint of bintsize * bsignedness * bool
| BTlong of bsignedness * bool
| BTfloat of bfloatsize * bool
| BTpointer of btype * bool
| BTarray of btype * Zarith_shim.z * bool
| BTstruct of Zarith_shim.z * bool
| BTunion of Zarith_shim.z * bool
| BTfunction of btype list * btype

(** val bsignedness_eqb : bsignedness -> bsignedness -> bool **)

let bsignedness_eqb s1 s2 =
  match s1 with
  | BSigned -> (match s2 with
                | BSigned -> true
                | BUnsigned -> false)
  | BUnsigned -> (match s2 with
                  | BSigned -> false
                  | BUnsigned -> true)

(** val bintsize_eqb : bintsize -> bintsize -> bool **)

let bintsize_eqb s1 s2 =
  match s1 with
  | BI8 -> (match s2 with
            | BI8 -> true
            | _ -> false)
  | BI16 -> (match s2 with
             | BI16 -> true
             | _ -> false)
  | BI32 -> (match s2 with
             | BI32 -> true
             | _ -> false)
  | BIBool -> (match s2 with
               | BIBool -> true
               | _ -> false)

(** val bfloatsize_eqb : bfloatsize -> bfloatsize -> bool **)

let bfloatsize_eqb s1 s2 =
  match s1 with
  | BF32 -> (match s2 with
             | BF32 -> true
             | BF64 -> false)
  | BF64 -> (match s2 with
             | BF32 -> false
             | BF64 -> true)

(** val btype_volatile : btype -> bool **)

let btype_volatile = function
| BTint (_, _, v) -> v
| BTlong (_, v) -> v
| BTfloat (_, v) -> v
| BTpointer (_, v) -> v
| BTarray (_, _, v) -> v
| BTstruct (_, v) -> v
| BTunion (_, v) -> v
| _ -> false

(** val btype_strip_volatile : btype -> btype **)

let btype_strip_volatile = function
| BTint (sz, sg, _) -> BTint (sz, sg, false)
| BTlong (sg, _) -> BTlong (sg, false)
| BTfloat (fsz, _) -> BTfloat (fsz, false)
| BTpointer (p, _) -> BTpointer (p, false)
| BTarray (e, n0, _) -> BTarray (e, n0, false)
| BTstruct (c, _) -> BTstruct (c, false)
| BTunion (c, _) -> BTunion (c, false)
| x -> x

(** val btype_eqb : btype -> btype -> bool **)

let rec btype_eqb t1 t2 =
  match t1 with
  | BTvoid -> (match t2 with
               | BTvoid -> true
               | _ -> false)
  | BTint (sz1, sg1, v1) ->
    (match t2 with
     | BTint (sz2, sg2, v2) ->
       (&&) ((&&) (bintsize_eqb sz1 sz2) (bsignedness_eqb sg1 sg2))
         (eqb v1 v2)
     | _ -> false)
  | BTlong (sg1, v1) ->
    (match t2 with
     | BTlong (sg2, v2) -> (&&) (bsignedness_eqb sg1 sg2) (eqb v1 v2)
     | _ -> false)
  | BTfloat (f1, v1) ->
    (match t2 with
     | BTfloat (f2, v2) -> (&&) (bfloatsize_eqb f1 f2) (eqb v1 v2)
     | _ -> false)
  | BTpointer (p1, v1) ->
    (match t2 with
     | BTpointer (p2, v2) -> (&&) (btype_eqb p1 p2) (eqb v1 v2)
     | _ -> false)
  | BTarray (e1, n1, v1) ->
    (match t2 with
     | BTarray (e2, n2, v2) ->
       (&&) ((&&) (btype_eqb e1 e2) (Zarith_shim.z_eqb n1 n2)) (eqb v1 v2)
     | _ -> false)
  | BTstruct (c1, v1) ->
    (match t2 with
     | BTstruct (c2, v2) -> (&&) (Zarith_shim.z_eqb c1 c2) (eqb v1 v2)
     | _ -> false)
  | BTunion (c1, v1) ->
    (match t2 with
     | BTunion (c2, v2) -> (&&) (Zarith_shim.z_eqb c1 c2) (eqb v1 v2)
     | _ -> false)
  | BTfunction (a1, r1) ->
    (match t2 with
     | BTfunction (a2, r2) ->
       (&&)
         (let rec list_eq l1 l2 =
            match l1 with
            | [] -> (match l2 with
                     | [] -> true
                     | _ :: _ -> false)
            | x1 :: t1' ->
              (match l2 with
               | [] -> false
               | x2 :: t2' -> (&&) (btype_eqb x1 x2) (list_eq t1' t2'))
          in list_eq a1 a2)
         (btype_eqb r1 r2)
     | _ -> false)

type cil_machdep =
| Mk_cil_machdep of Zarith_shim.z * bool * bool * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

(** val md_ptr_size : cil_machdep -> Zarith_shim.z **)

let md_ptr_size = function
| Mk_cil_machdep (md_ptr_size0, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
  md_ptr_size0

(** val md_big_endian : cil_machdep -> bool **)

let md_big_endian = function
| Mk_cil_machdep (_, md_big_endian0, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
  md_big_endian0

(** val md_char_signed : cil_machdep -> bool **)

let md_char_signed = function
| Mk_cil_machdep (_, _, md_char_signed0, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
  md_char_signed0

(** val md_sizeof_short : cil_machdep -> Zarith_shim.z **)

let md_sizeof_short = function
| Mk_cil_machdep (_, _, _, md_sizeof_short0, _, _, _, _, _, _, _, _, _, _, _,
                  _) ->
  md_sizeof_short0

(** val md_sizeof_int : cil_machdep -> Zarith_shim.z **)

let md_sizeof_int = function
| Mk_cil_machdep (_, _, _, _, md_sizeof_int0, _, _, _, _, _, _, _, _, _, _, _) ->
  md_sizeof_int0

(** val md_sizeof_long : cil_machdep -> Zarith_shim.z **)

let md_sizeof_long = function
| Mk_cil_machdep (_, _, _, _, _, md_sizeof_long0, _, _, _, _, _, _, _, _, _, _) ->
  md_sizeof_long0

(** val md_sizeof_longlong : cil_machdep -> Zarith_shim.z **)

let md_sizeof_longlong = function
| Mk_cil_machdep (_, _, _, _, _, _, md_sizeof_longlong0, _, _, _, _, _, _, _,
                  _, _) ->
  md_sizeof_longlong0

(** val md_sizeof_float : cil_machdep -> Zarith_shim.z **)

let md_sizeof_float = function
| Mk_cil_machdep (_, _, _, _, _, _, _, md_sizeof_float0, _, _, _, _, _, _, _,
                  _) ->
  md_sizeof_float0

(** val md_sizeof_double : cil_machdep -> Zarith_shim.z **)

let md_sizeof_double = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, md_sizeof_double0, _, _, _, _, _, _,
                  _) ->
  md_sizeof_double0

(** val md_alignof_short : cil_machdep -> Zarith_shim.z **)

let md_alignof_short = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, md_alignof_short0, _, _, _, _, _,
                  _) ->
  md_alignof_short0

(** val md_alignof_int : cil_machdep -> Zarith_shim.z **)

let md_alignof_int = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, md_alignof_int0, _, _, _, _, _) ->
  md_alignof_int0

(** val md_alignof_long : cil_machdep -> Zarith_shim.z **)

let md_alignof_long = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, _, md_alignof_long0, _, _, _,
                  _) ->
  md_alignof_long0

(** val md_alignof_longlong : cil_machdep -> Zarith_shim.z **)

let md_alignof_longlong = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, _, _, md_alignof_longlong0, _,
                  _, _) ->
  md_alignof_longlong0

(** val md_alignof_float : cil_machdep -> Zarith_shim.z **)

let md_alignof_float = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, _, _, _, md_alignof_float0, _,
                  _) ->
  md_alignof_float0

(** val md_alignof_double : cil_machdep -> Zarith_shim.z **)

let md_alignof_double = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, _, _, _, _,
                  md_alignof_double0, _) ->
  md_alignof_double0

(** val md_alignof_ptr : cil_machdep -> Zarith_shim.z **)

let md_alignof_ptr = function
| Mk_cil_machdep (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, md_alignof_ptr0) ->
  md_alignof_ptr0

type compcert_target_cfg =
| Mk_compcert_target_cfg of bool * bool * bool * Zarith_shim.z * Zarith_shim.z

(** val cc_ptr64 : compcert_target_cfg -> bool **)

let cc_ptr64 = function
| Mk_compcert_target_cfg (cc_ptr65, _, _, _, _) -> cc_ptr65

(** val cc_big_endian : compcert_target_cfg -> bool **)

let cc_big_endian = function
| Mk_compcert_target_cfg (_, cc_big_endian0, _, _, _) -> cc_big_endian0

(** val cc_char_signed : compcert_target_cfg -> bool **)

let cc_char_signed = function
| Mk_compcert_target_cfg (_, _, cc_char_signed0, _, _) -> cc_char_signed0

(** val cc_align_int64 : compcert_target_cfg -> Zarith_shim.z **)

let cc_align_int64 = function
| Mk_compcert_target_cfg (_, _, _, cc_align_int65, _) -> cc_align_int65

(** val cc_align_float64 : compcert_target_cfg -> Zarith_shim.z **)

let cc_align_float64 = function
| Mk_compcert_target_cfg (_, _, _, _, cc_align_float65) -> cc_align_float65

(** val cil_machdep_eqb : cil_machdep -> cil_machdep -> bool **)

let cil_machdep_eqb m1 m2 =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&)
                    ((&&)
                      ((&&)
                        ((&&)
                          ((&&)
                            ((&&)
                              ((&&)
                                (Zarith_shim.z_eqb (md_ptr_size m1)
                                  (md_ptr_size m2))
                                (eqb (md_big_endian m1) (md_big_endian m2)))
                              (eqb (md_char_signed m1) (md_char_signed m2)))
                            (Zarith_shim.z_eqb (md_sizeof_short m1)
                              (md_sizeof_short m2)))
                          (Zarith_shim.z_eqb (md_sizeof_int m1)
                            (md_sizeof_int m2)))
                        (Zarith_shim.z_eqb (md_sizeof_long m1)
                          (md_sizeof_long m2)))
                      (Zarith_shim.z_eqb (md_sizeof_longlong m1)
                        (md_sizeof_longlong m2)))
                    (Zarith_shim.z_eqb (md_sizeof_float m1)
                      (md_sizeof_float m2)))
                  (Zarith_shim.z_eqb (md_sizeof_double m1)
                    (md_sizeof_double m2)))
                (Zarith_shim.z_eqb (md_alignof_short m1)
                  (md_alignof_short m2)))
              (Zarith_shim.z_eqb (md_alignof_int m1) (md_alignof_int m2)))
            (Zarith_shim.z_eqb (md_alignof_long m1) (md_alignof_long m2)))
          (Zarith_shim.z_eqb (md_alignof_longlong m1)
            (md_alignof_longlong m2)))
        (Zarith_shim.z_eqb (md_alignof_float m1) (md_alignof_float m2)))
      (Zarith_shim.z_eqb (md_alignof_double m1) (md_alignof_double m2)))
    (Zarith_shim.z_eqb (md_alignof_ptr m1) (md_alignof_ptr m2))

(** val compcert_target_cfg_eqb :
    compcert_target_cfg -> compcert_target_cfg -> bool **)

let compcert_target_cfg_eqb c1 c2 =
  (&&)
    ((&&)
      ((&&)
        ((&&) (eqb (cc_ptr64 c1) (cc_ptr64 c2))
          (eqb (cc_big_endian c1) (cc_big_endian c2)))
        (eqb (cc_char_signed c1) (cc_char_signed c2)))
      (Zarith_shim.z_eqb (cc_align_int64 c1) (cc_align_int64 c2)))
    (Zarith_shim.z_eqb (cc_align_float64 c1) (cc_align_float64 c2))

type field_desc =
| Mk_field_desc of Zarith_shim.z * btype * Zarith_shim.z * bool

(** val fd_id : field_desc -> Zarith_shim.z **)

let fd_id = function
| Mk_field_desc (fd_id0, _, _, _) -> fd_id0

(** val fd_type : field_desc -> btype **)

let fd_type = function
| Mk_field_desc (_, fd_type0, _, _) -> fd_type0

(** val fd_offset : field_desc -> Zarith_shim.z **)

let fd_offset = function
| Mk_field_desc (_, _, fd_offset0, _) -> fd_offset0

(** val fd_is_bitfield : field_desc -> bool **)

let fd_is_bitfield = function
| Mk_field_desc (_, _, _, fd_is_bitfield0) -> fd_is_bitfield0

type comp_desc =
| Mk_comp_desc of Zarith_shim.z * bool * bool * Zarith_shim.z * Zarith_shim.z
   * field_desc list

(** val cd_id : comp_desc -> Zarith_shim.z **)

let cd_id = function
| Mk_comp_desc (cd_id0, _, _, _, _, _) -> cd_id0

(** val cd_is_struct : comp_desc -> bool **)

let cd_is_struct = function
| Mk_comp_desc (_, cd_is_struct0, _, _, _, _) -> cd_is_struct0

(** val cd_packed : comp_desc -> bool **)

let cd_packed = function
| Mk_comp_desc (_, _, cd_packed0, _, _, _) -> cd_packed0

(** val cd_sizeof : comp_desc -> Zarith_shim.z **)

let cd_sizeof = function
| Mk_comp_desc (_, _, _, cd_sizeof0, _, _) -> cd_sizeof0

(** val cd_alignof : comp_desc -> Zarith_shim.z **)

let cd_alignof = function
| Mk_comp_desc (_, _, _, _, cd_alignof0, _) -> cd_alignof0

(** val cd_fields : comp_desc -> field_desc list **)

let cd_fields = function
| Mk_comp_desc (_, _, _, _, _, cd_fields0) -> cd_fields0

type bunop =
| BNotbool
| BNotint
| BNeg
| BAbsfloat

type bbinop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BAnd
| BOr
| BXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BGt
| BLe
| BGe

(** val bunop_eqb : bunop -> bunop -> bool **)

let bunop_eqb o1 o2 =
  match o1 with
  | BNotbool -> (match o2 with
                 | BNotbool -> true
                 | _ -> false)
  | BNotint -> (match o2 with
                | BNotint -> true
                | _ -> false)
  | BNeg -> (match o2 with
             | BNeg -> true
             | _ -> false)
  | BAbsfloat -> (match o2 with
                  | BAbsfloat -> true
                  | _ -> false)

(** val bbinop_eqb : bbinop -> bbinop -> bool **)

let bbinop_eqb o1 o2 =
  match o1 with
  | BAdd -> (match o2 with
             | BAdd -> true
             | _ -> false)
  | BSub -> (match o2 with
             | BSub -> true
             | _ -> false)
  | BMul -> (match o2 with
             | BMul -> true
             | _ -> false)
  | BDiv -> (match o2 with
             | BDiv -> true
             | _ -> false)
  | BMod -> (match o2 with
             | BMod -> true
             | _ -> false)
  | BAnd -> (match o2 with
             | BAnd -> true
             | _ -> false)
  | BOr -> (match o2 with
            | BOr -> true
            | _ -> false)
  | BXor -> (match o2 with
             | BXor -> true
             | _ -> false)
  | BShl -> (match o2 with
             | BShl -> true
             | _ -> false)
  | BShr -> (match o2 with
             | BShr -> true
             | _ -> false)
  | BEq -> (match o2 with
            | BEq -> true
            | _ -> false)
  | BNe -> (match o2 with
            | BNe -> true
            | _ -> false)
  | BLt -> (match o2 with
            | BLt -> true
            | _ -> false)
  | BGt -> (match o2 with
            | BGt -> true
            | _ -> false)
  | BLe -> (match o2 with
            | BLe -> true
            | _ -> false)
  | BGe -> (match o2 with
            | BGe -> true
            | _ -> false)

type cil_expr =
| CEConstInt of Zarith_shim.z * btype
| CEConstLong of Zarith_shim.z * btype
| CEConstFloat32 of Zarith_shim.z * btype
| CEConstFloat64 of Zarith_shim.z * btype
| CEVar of Zarith_shim.z * btype
| CETemp of Zarith_shim.z * btype
| CEDeref of cil_expr * btype
| CEAddrof of cil_expr * btype
| CEUnop of bunop * cil_expr * btype
| CEBinop of bbinop * cil_expr * cil_expr * btype
| CECast of cil_expr * btype
| CEField of cil_expr * Zarith_shim.z * btype
| CESizeof of btype * btype
| CEAlignof of btype * btype
| CECond of cil_expr * cil_expr * cil_expr * btype
| CEBitfield of cil_expr * Zarith_shim.z * btype
| CESideEffectHazard of Zarith_shim.z * btype

type cil_lval =
| CLVar of Zarith_shim.z * btype
| CLDeref of cil_expr * btype
| CLField of cil_lval * Zarith_shim.z * btype
| CLBitfield of cil_lval * Zarith_shim.z * btype

(** val cil_typeof : cil_expr -> btype **)

let cil_typeof = function
| CEConstInt (_, ty) -> ty
| CEConstLong (_, ty) -> ty
| CEConstFloat32 (_, ty) -> ty
| CEConstFloat64 (_, ty) -> ty
| CEVar (_, ty) -> ty
| CETemp (_, ty) -> ty
| CEDeref (_, ty) -> ty
| CEAddrof (_, ty) -> ty
| CEUnop (_, _, ty) -> ty
| CEBinop (_, _, _, ty) -> ty
| CECast (_, ty) -> ty
| CEField (_, _, ty) -> ty
| CESizeof (_, ty) -> ty
| CEAlignof (_, ty) -> ty
| CECond (_, _, _, ty) -> ty
| CEBitfield (_, _, ty) -> ty
| CESideEffectHazard (_, ty) -> ty

(** val cil_lval_typeof : cil_lval -> btype **)

let cil_lval_typeof = function
| CLVar (_, ty) -> ty
| CLDeref (_, ty) -> ty
| CLField (_, _, ty) -> ty
| CLBitfield (_, _, ty) -> ty

(** val cil_lval_to_expr : cil_lval -> cil_expr **)

let rec cil_lval_to_expr = function
| CLVar (id, ty) -> CEVar (id, ty)
| CLDeref (e, ty) -> CEDeref (e, ty)
| CLField (b, fid, ty) -> CEField ((cil_lval_to_expr b), fid, ty)
| CLBitfield (b, fid, ty) -> CEBitfield ((cil_lval_to_expr b), fid, ty)

type cil_stmt =
| CSSkip
| CSAssign of cil_lval * cil_expr
| CSSetTemp of Zarith_shim.z * cil_expr
| CSCall of Zarith_shim.z option * cil_expr * cil_expr list
| CSVolatileLoad of Zarith_shim.z * cil_expr * btype
| CSVolatileStore of cil_expr * cil_expr * btype
| CSSeq of cil_stmt * cil_stmt
| CSIf of cil_expr * cil_stmt * cil_stmt
| CSLoop of cil_stmt * cil_stmt
| CSSwitch of cil_expr * (Zarith_shim.z option * cil_stmt) list
| CSBreak
| CSContinue
| CSReturn of cil_expr option
| CSAsm of Zarith_shim.z
| CSGoto of Zarith_shim.z
| CSGnuExt of Zarith_shim.z

type clight_expr =
| KEConstInt of Zarith_shim.z * btype
| KEConstLong of Zarith_shim.z * btype
| KEConstFloat32 of Zarith_shim.z * btype
| KEConstFloat64 of Zarith_shim.z * btype
| KEVar of Zarith_shim.z * btype
| KETemp of Zarith_shim.z * btype
| KEDeref of clight_expr * btype
| KEAddrof of clight_expr * btype
| KEUnop of bunop * clight_expr * btype
| KEBinop of bbinop * clight_expr * clight_expr * btype
| KECast of clight_expr * btype
| KEField of clight_expr * Zarith_shim.z * btype
| KESizeof of btype * btype
| KEAlignof of btype * btype

(** val clight_typeof : clight_expr -> btype **)

let clight_typeof = function
| KEConstInt (_, ty) -> ty
| KEConstLong (_, ty) -> ty
| KEConstFloat32 (_, ty) -> ty
| KEConstFloat64 (_, ty) -> ty
| KEVar (_, ty) -> ty
| KETemp (_, ty) -> ty
| KEDeref (_, ty) -> ty
| KEAddrof (_, ty) -> ty
| KEUnop (_, _, ty) -> ty
| KEBinop (_, _, _, ty) -> ty
| KECast (_, ty) -> ty
| KEField (_, _, ty) -> ty
| KESizeof (_, ty) -> ty
| KEAlignof (_, ty) -> ty

type clight_stmt =
| KSSkip
| KSAssign of clight_expr * clight_expr
| KSSet of Zarith_shim.z * clight_expr
| KSCall of Zarith_shim.z option * clight_expr * clight_expr list
| KSVolatileLoad of Zarith_shim.z * clight_expr * btype
| KSVolatileStore of clight_expr * clight_expr * btype
| KSSeq of clight_stmt * clight_stmt
| KSIf of clight_expr * clight_stmt * clight_stmt
| KSLoop of clight_stmt * clight_stmt
| KSSwitch of clight_expr * (Zarith_shim.z option * clight_stmt) list
| KSBreak
| KSContinue
| KSReturn of clight_expr option
| KSAsm of Zarith_shim.z
| KSGoto of Zarith_shim.z

type init_datum =
| IDInt8 of Zarith_shim.z
| IDInt16 of Zarith_shim.z
| IDInt32 of Zarith_shim.z
| IDInt64 of Zarith_shim.z
| IDFloat32 of Zarith_shim.z
| IDFloat64 of Zarith_shim.z
| IDSpace of Zarith_shim.z
| IDAddrof of Zarith_shim.z * Zarith_shim.z

(** val init_datum_eqb : init_datum -> init_datum -> bool **)

let init_datum_eqb d1 d2 =
  match d1 with
  | IDInt8 a -> (match d2 with
                 | IDInt8 b -> Zarith_shim.z_eqb a b
                 | _ -> false)
  | IDInt16 a ->
    (match d2 with
     | IDInt16 b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDInt32 a ->
    (match d2 with
     | IDInt32 b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDInt64 a ->
    (match d2 with
     | IDInt64 b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDFloat32 a ->
    (match d2 with
     | IDFloat32 b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDFloat64 a ->
    (match d2 with
     | IDFloat64 b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDSpace a ->
    (match d2 with
     | IDSpace b -> Zarith_shim.z_eqb a b
     | _ -> false)
  | IDAddrof (s1, o1) ->
    (match d2 with
     | IDAddrof (s2, o2) ->
       (&&) (Zarith_shim.z_eqb s1 s2) (Zarith_shim.z_eqb o1 o2)
     | _ -> false)

(** val init_list_eqb : init_datum list -> init_datum list -> bool **)

let rec init_list_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | d1 :: t1 ->
    (match l2 with
     | [] -> false
     | d2 :: t2 -> (&&) (init_datum_eqb d1 d2) (init_list_eqb t1 t2))

type global_var_desc =
| Mk_global_var_desc of Zarith_shim.z * btype * bool * bool * init_datum list

(** val gv_id : global_var_desc -> Zarith_shim.z **)

let gv_id = function
| Mk_global_var_desc (gv_id0, _, _, _, _) -> gv_id0

(** val gv_type : global_var_desc -> btype **)

let gv_type = function
| Mk_global_var_desc (_, gv_type0, _, _, _) -> gv_type0

(** val gv_readonly : global_var_desc -> bool **)

let gv_readonly = function
| Mk_global_var_desc (_, _, gv_readonly0, _, _) -> gv_readonly0

(** val gv_volatile : global_var_desc -> bool **)

let gv_volatile = function
| Mk_global_var_desc (_, _, _, gv_volatile0, _) -> gv_volatile0

(** val gv_init : global_var_desc -> init_datum list **)

let gv_init = function
| Mk_global_var_desc (_, _, _, _, gv_init0) -> gv_init0

type cil_function =
| Mk_cil_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list
   * (Zarith_shim.z * btype) list * cil_stmt

(** val cf_id : cil_function -> Zarith_shim.z **)

let cf_id = function
| Mk_cil_function (cf_id0, _, _, _, _) -> cf_id0

(** val cf_return : cil_function -> btype **)

let cf_return = function
| Mk_cil_function (_, cf_return0, _, _, _) -> cf_return0

(** val cf_params : cil_function -> (Zarith_shim.z * btype) list **)

let cf_params = function
| Mk_cil_function (_, _, cf_params0, _, _) -> cf_params0

(** val cf_vars : cil_function -> (Zarith_shim.z * btype) list **)

let cf_vars = function
| Mk_cil_function (_, _, _, cf_vars0, _) -> cf_vars0

(** val cf_body : cil_function -> cil_stmt **)

let cf_body = function
| Mk_cil_function (_, _, _, _, cf_body0) -> cf_body0

type clight_function =
| Mk_clight_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list
   * (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list * clight_stmt

(** val kf_id : clight_function -> Zarith_shim.z **)

let kf_id = function
| Mk_clight_function (kf_id0, _, _, _, _, _) -> kf_id0

(** val kf_return : clight_function -> btype **)

let kf_return = function
| Mk_clight_function (_, kf_return0, _, _, _, _) -> kf_return0

(** val kf_params : clight_function -> (Zarith_shim.z * btype) list **)

let kf_params = function
| Mk_clight_function (_, _, kf_params0, _, _, _) -> kf_params0

(** val kf_vars : clight_function -> (Zarith_shim.z * btype) list **)

let kf_vars = function
| Mk_clight_function (_, _, _, kf_vars0, _, _) -> kf_vars0

(** val kf_body : clight_function -> clight_stmt **)

let kf_body = function
| Mk_clight_function (_, _, _, _, _, kf_body0) -> kf_body0

type cil_program =
| Mk_cil_program of cil_machdep * comp_desc list * global_var_desc list
   * cil_function list * Zarith_shim.z

(** val cp_machdep : cil_program -> cil_machdep **)

let cp_machdep = function
| Mk_cil_program (cp_machdep0, _, _, _, _) -> cp_machdep0

(** val cp_composites : cil_program -> comp_desc list **)

let cp_composites = function
| Mk_cil_program (_, cp_composites0, _, _, _) -> cp_composites0

(** val cp_globals : cil_program -> global_var_desc list **)

let cp_globals = function
| Mk_cil_program (_, _, cp_globals0, _, _) -> cp_globals0

(** val cp_functions : cil_program -> cil_function list **)

let cp_functions = function
| Mk_cil_program (_, _, _, cp_functions0, _) -> cp_functions0

(** val cp_main : cil_program -> Zarith_shim.z **)

let cp_main = function
| Mk_cil_program (_, _, _, _, cp_main0) -> cp_main0

type clight_program =
| Mk_clight_program of compcert_target_cfg * comp_desc list
   * global_var_desc list * clight_function list * Zarith_shim.z

(** val kp_target : clight_program -> compcert_target_cfg **)

let kp_target = function
| Mk_clight_program (kp_target0, _, _, _, _) -> kp_target0

(** val kp_composites : clight_program -> comp_desc list **)

let kp_composites = function
| Mk_clight_program (_, kp_composites0, _, _, _) -> kp_composites0

(** val kp_globals : clight_program -> global_var_desc list **)

let kp_globals = function
| Mk_clight_program (_, _, kp_globals0, _, _) -> kp_globals0

(** val kp_functions : clight_program -> clight_function list **)

let kp_functions = function
| Mk_clight_program (_, _, _, kp_functions0, _) -> kp_functions0

(** val kp_main : clight_program -> Zarith_shim.z **)

let kp_main = function
| Mk_clight_program (_, _, _, _, kp_main0) -> kp_main0

(** val ptr64 : bool **)

let ptr64 =
  true

(** val big_endian : bool **)

let big_endian =
  false

(** val align_int64 : Zarith_shim.z **)

let align_int64 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val align_float64 : Zarith_shim.z **)

let align_float64 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type ident = Zarith_shim.z

(** val pos_of_z : Zarith_shim.z -> Zarith_shim.z **)

let pos_of_z z0 =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_one)
    (fun p -> p)
    (fun _ -> Zarith_shim.z_one)
    z0

(** val x86_64_linux_compcert_cfg : compcert_target_cfg **)

let x86_64_linux_compcert_cfg =
  Mk_compcert_target_cfg (ptr64, big_endian, true, align_int64, align_float64)

(** val x86_64_linux_cil_machdep : cil_machdep **)

let x86_64_linux_cil_machdep =
  Mk_cil_machdep ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), false, true, (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val aarch64_linux_compcert_cfg : compcert_target_cfg **)

let aarch64_linux_compcert_cfg =
  Mk_compcert_target_cfg (ptr64, big_endian, false, align_int64,
    align_float64)

(** val aarch64_linux_cil_machdep : cil_machdep **)

let aarch64_linux_cil_machdep =
  Mk_cil_machdep ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), false, false, (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val riscv64_linux_compcert_cfg : compcert_target_cfg **)

let riscv64_linux_compcert_cfg =
  Mk_compcert_target_cfg (ptr64, big_endian, false, align_int64,
    align_float64)

(** val riscv64_linux_cil_machdep : cil_machdep **)

let riscv64_linux_cil_machdep =
  Mk_cil_machdep ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), false, false, (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p Zarith_shim.z_one),
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)), (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))),
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)), (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val expected_ptr_size : compcert_target_cfg -> Zarith_shim.z **)

let expected_ptr_size cfg =
  if cc_ptr64 cfg
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))
  else (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

(** val check_machdep :
    cil_machdep -> compcert_target_cfg -> unit validation_result **)

let check_machdep md cfg =
  if negb (Zarith_shim.z_eqb (md_ptr_size md) (expected_ptr_size cfg))
  then VErr (MachdepMismatch Zarith_shim.z_one)
  else if negb (eqb (md_big_endian md) (cc_big_endian cfg))
       then VErr (MachdepMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
       else if negb (eqb (md_char_signed md) (cc_char_signed cfg))
            then VErr (MachdepMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
            else if negb
                      ((&&)
                        (Zarith_shim.z_eqb (md_sizeof_short md)
                          (Zarith_shim.z_2p Zarith_shim.z_one))
                        (Zarith_shim.z_eqb (md_alignof_short md)
                          (Zarith_shim.z_2p Zarith_shim.z_one)))
                 then VErr (MachdepMismatch (Zarith_shim.z_2p
                        (Zarith_shim.z_2p Zarith_shim.z_one)))
                 else if negb
                           ((&&)
                             (Zarith_shim.z_eqb (md_sizeof_int md)
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               Zarith_shim.z_one)))
                             (Zarith_shim.z_eqb (md_alignof_int md)
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               Zarith_shim.z_one))))
                      then VErr (MachdepMismatch (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p Zarith_shim.z_one)))
                      else if negb
                                ((&&)
                                  (Zarith_shim.z_eqb (md_sizeof_long md)
                                    (expected_ptr_size cfg))
                                  (Zarith_shim.z_eqb (md_alignof_long md)
                                    (expected_ptr_size cfg)))
                           then VErr (MachdepMismatch (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 Zarith_shim.z_one)))
                           else if negb
                                     ((&&)
                                       (Zarith_shim.z_eqb
                                         (md_sizeof_longlong md)
                                         (Zarith_shim.z_2p (Zarith_shim.z_2p
                                         (Zarith_shim.z_2p
                                         Zarith_shim.z_one))))
                                       (Zarith_shim.z_eqb
                                         (md_alignof_longlong md)
                                         (cc_align_int64 cfg)))
                                then VErr (MachdepMismatch (Zarith_shim.z_2p1
                                       (Zarith_shim.z_2p1 Zarith_shim.z_one)))
                                else if negb
                                          ((&&)
                                            (Zarith_shim.z_eqb
                                              (md_sizeof_float md)
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              Zarith_shim.z_one)))
                                            (Zarith_shim.z_eqb
                                              (md_alignof_float md)
                                              (Zarith_shim.z_2p
                                              (Zarith_shim.z_2p
                                              Zarith_shim.z_one))))
                                     then VErr (MachdepMismatch
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            (Zarith_shim.z_2p
                                            Zarith_shim.z_one))))
                                     else if negb
                                               ((&&)
                                                 (Zarith_shim.z_eqb
                                                   (md_sizeof_double md)
                                                   (Zarith_shim.z_2p
                                                   (Zarith_shim.z_2p
                                                   (Zarith_shim.z_2p
                                                   Zarith_shim.z_one))))
                                                 (Zarith_shim.z_eqb
                                                   (md_alignof_double md)
                                                   (cc_align_float64 cfg)))
                                          then VErr (MachdepMismatch
                                                 (Zarith_shim.z_2p1
                                                 (Zarith_shim.z_2p
                                                 (Zarith_shim.z_2p
                                                 Zarith_shim.z_one))))
                                          else if negb
                                                    (Zarith_shim.z_eqb
                                                      (md_alignof_ptr md)
                                                      (expected_ptr_size cfg))
                                               then VErr (MachdepMismatch
                                                      (Zarith_shim.z_2p
                                                      (Zarith_shim.z_2p1
                                                      (Zarith_shim.z_2p
                                                      Zarith_shim.z_one))))
                                               else VOk ()

(** val lookup_comp : comp_desc list -> Zarith_shim.z -> comp_desc option **)

let rec lookup_comp ce cid =
  match ce with
  | [] -> None
  | c :: tl ->
    if Zarith_shim.z_eqb (cd_id c) cid then Some c else lookup_comp tl cid

(** val cil_sizeof_type :
    cil_machdep -> comp_desc list -> btype -> Zarith_shim.z **)

let rec cil_sizeof_type md ce = function
| BTint (sz, _, _) ->
  (match sz with
   | BI16 -> md_sizeof_short md
   | BI32 -> md_sizeof_int md
   | _ -> Zarith_shim.z_one)
| BTlong (_, _) -> md_sizeof_longlong md
| BTfloat (fsz, _) ->
  (match fsz with
   | BF32 -> md_sizeof_float md
   | BF64 -> md_sizeof_double md)
| BTpointer (_, _) -> md_ptr_size md
| BTarray (elem, n0, _) ->
  Zarith_shim.z_mul (cil_sizeof_type md ce elem)
    (Zarith_shim.z_max Zarith_shim.z_zero n0)
| BTstruct (cid, _) ->
  (match lookup_comp ce cid with
   | Some c -> cd_sizeof c
   | None -> Zarith_shim.z_zero)
| BTunion (cid, _) ->
  (match lookup_comp ce cid with
   | Some c -> cd_sizeof c
   | None -> Zarith_shim.z_zero)
| _ -> Zarith_shim.z_one

(** val cil_alignof_type :
    cil_machdep -> comp_desc list -> btype -> Zarith_shim.z **)

let rec cil_alignof_type md ce = function
| BTint (sz, _, _) ->
  (match sz with
   | BI16 -> md_alignof_short md
   | BI32 -> md_alignof_int md
   | _ -> Zarith_shim.z_one)
| BTlong (_, _) -> md_alignof_longlong md
| BTfloat (fsz, _) ->
  (match fsz with
   | BF32 -> md_alignof_float md
   | BF64 -> md_alignof_double md)
| BTpointer (_, _) -> md_alignof_ptr md
| BTarray (elem, _, _) -> cil_alignof_type md ce elem
| BTstruct (cid, _) ->
  (match lookup_comp ce cid with
   | Some c -> cd_alignof c
   | None -> Zarith_shim.z_one)
| BTunion (cid, _) ->
  (match lookup_comp ce cid with
   | Some c -> cd_alignof c
   | None -> Zarith_shim.z_one)
| _ -> Zarith_shim.z_one

(** val check_fields_pair :
    field_desc list -> field_desc list -> unit validation_result **)

let rec check_fields_pair fs1 fs2 =
  match fs1 with
  | [] ->
    (match fs2 with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))
  | f1 :: t1 ->
    (match fs2 with
     | [] ->
       VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))
     | f2 :: t2 ->
       if (||) (fd_is_bitfield f1) (fd_is_bitfield f2)
       then VErr (BitfieldUnsupported (fd_id f1))
       else if negb
                 ((&&) (Zarith_shim.z_gtb (fd_id f1) Zarith_shim.z_zero)
                   (Zarith_shim.z_eqb (fd_id f1) (fd_id f2)))
            then VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))))
            else if negb (Zarith_shim.z_eqb (fd_offset f1) (fd_offset f2))
                 then VErr (MachdepMismatch (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p Zarith_shim.z_one)))))
                 else if negb (btype_eqb (fd_type f1) (fd_type f2))
                      then if btype_eqb (btype_strip_volatile (fd_type f1))
                                (btype_strip_volatile (fd_type f2))
                           then VErr (VolatileMismatch (fd_id f1))
                           else VErr (TypeOrSignednessMismatch (fd_id f1))
                      else check_fields_pair t1 t2)

(** val check_composite_pair :
    comp_desc -> comp_desc -> unit validation_result **)

let check_composite_pair c1 c2 =
  if (||) (cd_packed c1) (cd_packed c2)
  then VErr (BitfieldUnsupported (cd_id c1))
  else if negb
            ((&&) (Zarith_shim.z_gtb (cd_id c1) Zarith_shim.z_zero)
              (Zarith_shim.z_eqb (cd_id c1) (cd_id c2)))
       then VErr (MachdepMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
       else if negb (eqb (cd_is_struct c1) (cd_is_struct c2))
            then VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
            else if negb (Zarith_shim.z_eqb (cd_sizeof c1) (cd_sizeof c2))
                 then VErr (MachdepMismatch (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                 else if negb
                           (Zarith_shim.z_eqb (cd_alignof c1) (cd_alignof c2))
                      then VErr (MachdepMismatch (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                      else check_fields_pair (cd_fields c1) (cd_fields c2)

(** val has_comp_id : Zarith_shim.z -> comp_desc list -> bool **)

let rec has_comp_id cid = function
| [] -> false
| c :: tl -> (||) (Zarith_shim.z_eqb (cd_id c) cid) (has_comp_id cid tl)

(** val no_dup_comp_ids : comp_desc list -> bool **)

let rec no_dup_comp_ids = function
| [] -> true
| c :: tl -> (&&) (negb (has_comp_id (cd_id c) tl)) (no_dup_comp_ids tl)

(** val check_composite_env_list_pair :
    comp_desc list -> comp_desc list -> unit validation_result **)

let rec check_composite_env_list_pair ce1 ce2 =
  match ce1 with
  | [] ->
    (match ce2 with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (MachdepMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
  | c1 :: t1 ->
    (match ce2 with
     | [] ->
       VErr (MachdepMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
     | c2 :: t2 ->
       vbind __ __ (check_composite_pair c1 c2) (fun _ ->
         check_composite_env_list_pair t1 t2))

(** val check_composite_env_list :
    comp_desc list -> comp_desc list -> unit validation_result **)

let check_composite_env_list ce1 ce2 =
  if negb (no_dup_comp_ids ce1)
  then VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
  else check_composite_env_list_pair ce1 ce2

(** val sc_expr_reads_id : ident -> clight_expr -> bool **)

let rec sc_expr_reads_id id = function
| KETemp (k, _) -> Coq_Pos.eqb (pos_of_z k) id
| KEDeref (a, _) -> sc_expr_reads_id id a
| KEAddrof (a, _) -> sc_expr_reads_id id a
| KEUnop (_, a, _) -> sc_expr_reads_id id a
| KEBinop (_, a, b, _) -> (||) (sc_expr_reads_id id a) (sc_expr_reads_id id b)
| KECast (a, _) -> sc_expr_reads_id id a
| KEField (a, _, _) -> sc_expr_reads_id id a
| _ -> false

(** val sc_expr_list_reads_id : ident -> clight_expr list -> bool **)

let rec sc_expr_list_reads_id id = function
| [] -> false
| e :: tl -> (||) (sc_expr_reads_id id e) (sc_expr_list_reads_id id tl)

(** val sc_stmt_reads_id : ident -> clight_stmt -> bool **)

let rec sc_stmt_reads_id id = function
| KSAssign (l, r) -> (||) (sc_expr_reads_id id l) (sc_expr_reads_id id r)
| KSSet (_, e) -> sc_expr_reads_id id e
| KSCall (_, f, args) ->
  (||) (sc_expr_reads_id id f) (sc_expr_list_reads_id id args)
| KSVolatileLoad (_, a, _) -> sc_expr_reads_id id a
| KSVolatileStore (a, v, _) ->
  (||) (sc_expr_reads_id id a) (sc_expr_reads_id id v)
| KSSeq (a, b) -> (||) (sc_stmt_reads_id id a) (sc_stmt_reads_id id b)
| KSIf (c, t, f) ->
  (||) ((||) (sc_expr_reads_id id c) (sc_stmt_reads_id id t))
    (sc_stmt_reads_id id f)
| KSLoop (a, b) -> (||) (sc_stmt_reads_id id a) (sc_stmt_reads_id id b)
| KSSwitch (e, cs) ->
  (||) (sc_expr_reads_id id e)
    (let rec go = function
     | [] -> false
     | y :: tl -> let (_, b) = y in (||) (sc_stmt_reads_id id b) (go tl)
     in go cs)
| KSReturn e0 ->
  (match e0 with
   | Some e -> sc_expr_reads_id id e
   | None -> false)
| _ -> false

(** val is_bool_btype : btype -> bool **)

let is_bool_btype = function
| BTint (sz, sg, vol) ->
  (match sz with
   | BIBool ->
     (match sg with
      | BSigned -> false
      | BUnsigned -> if vol then false else true)
   | _ -> false)
| _ -> false

(** val is_i32s_btype : btype -> bool **)

let is_i32s_btype = function
| BTint (sz, sg, vol) ->
  (match sz with
   | BI32 ->
     (match sg with
      | BSigned -> if vol then false else true
      | BUnsigned -> false)
   | _ -> false)
| _ -> false

(** val rewrite_sc_pair_bool :
    clight_stmt -> clight_stmt -> (ident * clight_stmt) option **)

let rewrite_sc_pair_bool s1 s2 =
  match s1 with
  | KSIf (a, s_then, s_else) ->
    (match s_then with
     | KSSet (t1, rhs) ->
       (match rhs with
        | KEConstInt (z1, tz1) ->
          (match s_else with
           | KSSet (t2, rhs0) ->
             (match rhs0 with
              | KECast (b, tb) ->
                (match s2 with
                 | KSIf (cond, sf, st) ->
                   (match cond with
                    | KETemp (t3, tt3) ->
                      let tid = pos_of_z t1 in
                      if (&&)
                           ((&&)
                             ((&&)
                               ((&&)
                                 ((&&)
                                   ((&&)
                                     ((&&)
                                       ((&&)
                                         ((&&)
                                           ((&&)
                                             (Zarith_shim.z_gtb t1
                                               Zarith_shim.z_zero)
                                             (Zarith_shim.z_eqb t1 t2))
                                           (Zarith_shim.z_eqb t1 t3))
                                         (Zarith_shim.z_eqb z1
                                           Zarith_shim.z_one))
                                       (is_i32s_btype tz1))
                                     (is_bool_btype tb))
                                   (is_i32s_btype tt3))
                                 (negb (sc_expr_reads_id tid a)))
                               (negb (sc_expr_reads_id tid b)))
                             (negb (sc_stmt_reads_id tid sf)))
                           (negb (sc_stmt_reads_id tid st))
                      then Some (tid, (KSIf (a, sf, (KSIf (b, sf, st)))))
                      else None
                    | KEUnop (op, e, tun) ->
                      (match op with
                       | BNotbool ->
                         (match e with
                          | KETemp (t3, tt3) ->
                            let tid = pos_of_z t1 in
                            if (&&)
                                 ((&&)
                                   ((&&)
                                     ((&&)
                                       ((&&)
                                         ((&&)
                                           ((&&)
                                             ((&&)
                                               ((&&)
                                                 ((&&)
                                                   ((&&)
                                                     (Zarith_shim.z_gtb t1
                                                       Zarith_shim.z_zero)
                                                     (Zarith_shim.z_eqb t1 t2))
                                                   (Zarith_shim.z_eqb t1 t3))
                                                 (Zarith_shim.z_eqb z1
                                                   Zarith_shim.z_one))
                                               (is_i32s_btype tz1))
                                             (is_bool_btype tb))
                                           (is_i32s_btype tt3))
                                         (is_i32s_btype tun))
                                       (negb (sc_expr_reads_id tid a)))
                                     (negb (sc_expr_reads_id tid b)))
                                   (negb (sc_stmt_reads_id tid st)))
                                 (negb (sc_stmt_reads_id tid sf))
                            then Some (tid, (KSIf (a, st, (KSIf (b, st,
                                   sf)))))
                            else None
                          | _ -> None)
                       | _ -> None)
                    | _ -> None)
                 | _ -> None)
              | _ -> None)
           | _ -> None)
        | KECast (b, tb) ->
          (match s_else with
           | KSSet (t2, rhs0) ->
             (match rhs0 with
              | KEConstInt (z0, tz0) ->
                (match s2 with
                 | KSIf (cond, sf, st) ->
                   (match cond with
                    | KETemp (t3, tt3) ->
                      let tid = pos_of_z t1 in
                      if (&&)
                           ((&&)
                             ((&&)
                               ((&&)
                                 ((&&)
                                   ((&&)
                                     ((&&)
                                       ((&&)
                                         ((&&)
                                           ((&&)
                                             (Zarith_shim.z_gtb t1
                                               Zarith_shim.z_zero)
                                             (Zarith_shim.z_eqb t1 t2))
                                           (Zarith_shim.z_eqb t1 t3))
                                         (is_bool_btype tb))
                                       (Zarith_shim.z_eqb z0
                                         Zarith_shim.z_zero))
                                     (is_i32s_btype tz0))
                                   (is_i32s_btype tt3))
                                 (negb (sc_expr_reads_id tid a)))
                               (negb (sc_expr_reads_id tid b)))
                             (negb (sc_stmt_reads_id tid sf)))
                           (negb (sc_stmt_reads_id tid st))
                      then Some (tid, (KSIf (a, (KSIf (b, sf, st)), st)))
                      else None
                    | KEUnop (op, e, tun) ->
                      (match op with
                       | BNotbool ->
                         (match e with
                          | KETemp (t3, tt3) ->
                            let tid = pos_of_z t1 in
                            if (&&)
                                 ((&&)
                                   ((&&)
                                     ((&&)
                                       ((&&)
                                         ((&&)
                                           ((&&)
                                             ((&&)
                                               ((&&)
                                                 ((&&)
                                                   ((&&)
                                                     (Zarith_shim.z_gtb t1
                                                       Zarith_shim.z_zero)
                                                     (Zarith_shim.z_eqb t1 t2))
                                                   (Zarith_shim.z_eqb t1 t3))
                                                 (is_bool_btype tb))
                                               (Zarith_shim.z_eqb z0
                                                 Zarith_shim.z_zero))
                                             (is_i32s_btype tz0))
                                           (is_i32s_btype tt3))
                                         (is_i32s_btype tun))
                                       (negb (sc_expr_reads_id tid a)))
                                     (negb (sc_expr_reads_id tid b)))
                                   (negb (sc_stmt_reads_id tid st)))
                                 (negb (sc_stmt_reads_id tid sf))
                            then Some (tid, (KSIf (a, (KSIf (b, st, sf)),
                                   sf)))
                            else None
                          | _ -> None)
                       | _ -> None)
                    | _ -> None)
                 | _ -> None)
              | _ -> None)
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val subst_set_to_assign :
    Zarith_shim.z -> Zarith_shim.z -> btype -> clight_stmt -> clight_stmt
    option **)

let rec subst_set_to_assign t lv tlv = function
| KSSet (t1, e1) ->
  if (&&) ((&&) (Zarith_shim.z_eqb t1 t) (btype_eqb (clight_typeof e1) tlv))
       (negb (sc_expr_reads_id (pos_of_z t) e1))
  then Some (KSAssign ((KEVar (lv, tlv)), e1))
  else None
| KSIf (c, st, sf) ->
  if negb (sc_expr_reads_id (pos_of_z t) c)
  then (match subst_set_to_assign t lv tlv st with
        | Some st' ->
          (match subst_set_to_assign t lv tlv sf with
           | Some sf' -> Some (KSIf (c, st', sf'))
           | None -> None)
        | None -> None)
  else None
| _ -> None

(** val rewrite_assign_if :
    clight_stmt -> clight_stmt -> (ident * clight_stmt) option **)

let rewrite_assign_if s1 s2 =
  match s1 with
  | KSIf (_, _, _) ->
    (match s2 with
     | KSAssign (lhs, rhs) ->
       (match lhs with
        | KEVar (lv, tlv) ->
          (match rhs with
           | KETemp (t3, tt3) ->
             if (&&)
                  ((&&)
                    ((&&) (Zarith_shim.z_gtb t3 Zarith_shim.z_zero)
                      (Zarith_shim.z_gtb lv Zarith_shim.z_zero))
                    (negb (btype_volatile tlv)))
                  (btype_eqb tt3 tlv)
             then (match subst_set_to_assign t3 lv tlv s1 with
                   | Some merged -> Some ((pos_of_z t3), merged)
                   | None -> None)
             else None
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val rewrite_sc_pair :
    clight_stmt -> clight_stmt -> (ident * clight_stmt) option **)

let rewrite_sc_pair s1 s2 =
  match rewrite_sc_pair_bool s1 s2 with
  | Some r -> Some r
  | None -> rewrite_assign_if s1 s2

(** val ids_disjoint_stmt : ident list -> clight_stmt -> bool **)

let ids_disjoint_stmt ids s =
  forallb __ (fun id -> negb (sc_stmt_reads_id id s)) ids

(** val ids_disjoint_expr : ident list -> clight_expr -> bool **)

let ids_disjoint_expr ids e =
  forallb __ (fun id -> negb (sc_expr_reads_id id e)) ids

(** val norm_sc_aux : clight_stmt -> clight_stmt * ident list **)

let rec norm_sc_aux s = match s with
| KSSeq (a, b) ->
  let (a1, ea) = norm_sc_aux a in
  let (b1, eb) = norm_sc_aux b in
  let direct =
    match ea with
    | [] ->
      (match eb with
       | [] ->
         (match b with
          | KSSkip ->
            (match rewrite_sc_pair a b with
             | Some p -> let (t, merged) = p in Some (merged, (t :: []))
             | None -> None)
          | KSSeq (bh, bt) ->
            (match rewrite_sc_pair a bh with
             | Some p ->
               let (t, merged) = p in
               if negb (sc_stmt_reads_id t bt)
               then Some ((KSSeq (merged, bt)), (t :: []))
               else None
             | None -> None)
          | _ ->
            (match rewrite_sc_pair a b with
             | Some p -> let (t, merged) = p in Some (merged, (t :: []))
             | None -> None))
       | _ :: _ -> None)
    | _ :: _ -> None
  in
  (match direct with
   | Some res -> res
   | None ->
     if (&&) (ids_disjoint_stmt ea b1) (ids_disjoint_stmt eb a1)
     then ((KSSeq (a1, b1)), (app __ ea eb))
     else if ids_disjoint_stmt ea b
          then ((KSSeq (a1, b)), ea)
          else if ids_disjoint_stmt eb a
               then ((KSSeq (a, b1)), eb)
               else ((KSSeq (a, b)), []))
| KSIf (c, t, f) ->
  let (t1, et) = norm_sc_aux t in
  let (f1, ef) = norm_sc_aux f in
  if (&&)
       ((&&) ((&&) (ids_disjoint_expr et c) (ids_disjoint_stmt et f1))
         (ids_disjoint_expr ef c))
       (ids_disjoint_stmt ef t1)
  then ((KSIf (c, t1, f1)), (app __ et ef))
  else if (&&) (ids_disjoint_expr et c) (ids_disjoint_stmt et f)
       then ((KSIf (c, t1, f)), et)
       else if (&&) (ids_disjoint_expr ef c) (ids_disjoint_stmt ef t)
            then ((KSIf (c, t, f1)), ef)
            else ((KSIf (c, t, f)), [])
| KSLoop (b, inc) ->
  let (b1, eb) = norm_sc_aux b in
  let (inc1, einc) = norm_sc_aux inc in
  if (&&) (ids_disjoint_stmt eb inc1) (ids_disjoint_stmt einc b1)
  then ((KSLoop (b1, inc1)), (app __ eb einc))
  else if ids_disjoint_stmt eb inc
       then ((KSLoop (b1, inc)), eb)
       else if ids_disjoint_stmt einc b
            then ((KSLoop (b, inc1)), einc)
            else ((KSLoop (b, inc)), [])
| _ -> (s, [])

(** val norm_sc_pass : clight_stmt -> clight_stmt **)

let norm_sc_pass s =
  fst __ __ (norm_sc_aux s)

(** val norm_flip_neg_if_clight : clight_stmt -> clight_stmt **)

let rec norm_flip_neg_if_clight s = match s with
| KSSeq (a, b) ->
  KSSeq ((norm_flip_neg_if_clight a), (norm_flip_neg_if_clight b))
| KSIf (c, t, f) ->
  (match c with
   | KEUnop (op, e, ty) ->
     (match op with
      | BNotbool ->
        (match e with
         | KETemp (tid, tyt) ->
           (match ty with
            | BTint (sz, sg, vol) ->
              (match sz with
               | BI32 ->
                 (match sg with
                  | BSigned ->
                    if vol
                    then KSIf (c, (norm_flip_neg_if_clight t),
                           (norm_flip_neg_if_clight f))
                    else (match f with
                          | KSSkip ->
                            KSIf ((KETemp (tid, tyt)), KSSkip,
                              (norm_flip_neg_if_clight t))
                          | _ ->
                            KSIf (c, (norm_flip_neg_if_clight t),
                              (norm_flip_neg_if_clight f)))
                  | BUnsigned ->
                    KSIf (c, (norm_flip_neg_if_clight t),
                      (norm_flip_neg_if_clight f)))
               | _ ->
                 KSIf (c, (norm_flip_neg_if_clight t),
                   (norm_flip_neg_if_clight f)))
            | _ ->
              KSIf (c, (norm_flip_neg_if_clight t),
                (norm_flip_neg_if_clight f)))
         | _ ->
           KSIf (c, (norm_flip_neg_if_clight t), (norm_flip_neg_if_clight f)))
      | _ ->
        KSIf (c, (norm_flip_neg_if_clight t), (norm_flip_neg_if_clight f)))
   | _ -> KSIf (c, (norm_flip_neg_if_clight t), (norm_flip_neg_if_clight f)))
| KSLoop (b, inc) ->
  KSLoop ((norm_flip_neg_if_clight b), (norm_flip_neg_if_clight inc))
| KSSwitch (e, cs) ->
  KSSwitch (e,
    (let rec go = function
     | [] -> []
     | y :: tl ->
       let (k, b) = y in (k, (norm_flip_neg_if_clight b)) :: (go tl)
     in go cs))
| _ -> s

(** val norm_shortcircuit_clight : clight_stmt -> clight_stmt **)

let norm_shortcircuit_clight s =
  norm_flip_neg_if_clight
    (norm_sc_pass (norm_sc_pass (norm_sc_pass (norm_sc_pass s))))

(** val is_nonvol_scalar_btype : btype -> bool **)

let is_nonvol_scalar_btype = function
| BTint (_, _, vol) -> if vol then false else true
| BTlong (_, vol) -> if vol then false else true
| BTpointer (_, vol) -> if vol then false else true
| _ -> false

(** val rewrite_postinc_pair :
    clight_stmt -> clight_stmt -> clight_stmt option **)

let rewrite_postinc_pair s1 s2 =
  match s1 with
  | KSSet (t1, rhs0) ->
    (match rhs0 with
     | KEVar (x1, tx1) ->
       (match s2 with
        | KSAssign (lhs, rhs1) ->
          (match lhs with
           | KEVar (x2, tx2) ->
             (match rhs1 with
              | KEBinop (op, e1, rhs, rty) ->
                (match e1 with
                 | KETemp (t2, tt2) ->
                   if (&&)
                        ((&&)
                          ((&&)
                            ((&&)
                              ((&&)
                                ((&&)
                                  (Zarith_shim.z_gtb t1 Zarith_shim.z_zero)
                                  (Zarith_shim.z_eqb t1 t2))
                                (Zarith_shim.z_gtb x1 Zarith_shim.z_zero))
                              (Zarith_shim.z_eqb x1 x2))
                            (is_nonvol_scalar_btype tx1))
                          (btype_eqb tx1 tx2))
                        (btype_eqb tx1 tt2)
                   then Some (KSAssign ((KEVar (x2, tx2)), (KEBinop (op,
                          (KEVar (x1, tx1)), rhs, rty))))
                   else None
                 | _ -> None)
              | _ -> None)
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val norm_postinc_clight : clight_stmt -> clight_stmt **)

let rec norm_postinc_clight s = match s with
| KSSeq (s1, s2) ->
  (match s2 with
   | KSSeq (s2a, rest) ->
     (match rewrite_postinc_pair s1 s2a with
      | Some s2a' -> KSSeq (s1, (KSSeq (s2a', (norm_postinc_clight rest))))
      | None -> KSSeq ((norm_postinc_clight s1), (norm_postinc_clight s2)))
   | _ ->
     (match rewrite_postinc_pair s1 s2 with
      | Some s2' -> KSSeq (s1, s2')
      | None -> KSSeq ((norm_postinc_clight s1), (norm_postinc_clight s2))))
| KSIf (c, t, f) -> KSIf (c, (norm_postinc_clight t), (norm_postinc_clight f))
| KSLoop (b, inc) ->
  KSLoop ((norm_postinc_clight b), (norm_postinc_clight inc))
| _ -> s

(** val cil_seq_append : cil_stmt -> cil_stmt -> cil_stmt **)

let rec cil_seq_append s1 s2 =
  match s1 with
  | CSSkip -> s2
  | CSSeq (a, b) -> cil_seq_append a (cil_seq_append b s2)
  | _ -> (match s2 with
          | CSSkip -> s1
          | _ -> CSSeq (s1, s2))

(** val norm_reassoc_cil : cil_stmt -> cil_stmt **)

let rec norm_reassoc_cil s = match s with
| CSSkip -> CSSkip
| CSSeq (a, b) -> cil_seq_append (norm_reassoc_cil a) (norm_reassoc_cil b)
| CSIf (c, t, e) -> CSIf (c, (norm_reassoc_cil t), (norm_reassoc_cil e))
| CSLoop (b, inc) -> CSLoop ((norm_reassoc_cil b), (norm_reassoc_cil inc))
| CSSwitch (e, cs) ->
  CSSwitch (e,
    (let rec norm_cs = function
     | [] -> []
     | y :: tl -> let (k, b) = y in (k, (norm_reassoc_cil b)) :: (norm_cs tl)
     in norm_cs cs))
| _ -> s

(** val clight_seq_append : clight_stmt -> clight_stmt -> clight_stmt **)

let rec clight_seq_append s1 s2 =
  match s1 with
  | KSSkip -> s2
  | KSSeq (a, b) -> clight_seq_append a (clight_seq_append b s2)
  | KSReturn r -> KSReturn r
  | _ -> (match s2 with
          | KSSkip -> s1
          | _ -> KSSeq (s1, s2))

(** val norm_reassoc_clight : clight_stmt -> clight_stmt **)

let rec norm_reassoc_clight s = match s with
| KSSkip -> KSSkip
| KSSeq (a, b) ->
  clight_seq_append (norm_reassoc_clight a) (norm_reassoc_clight b)
| KSIf (c, t, e) -> KSIf (c, (norm_reassoc_clight t), (norm_reassoc_clight e))
| KSLoop (b, inc) ->
  KSLoop ((norm_reassoc_clight b), (norm_reassoc_clight inc))
| KSSwitch (e, cs) ->
  KSSwitch (e,
    (let rec norm_cs = function
     | [] -> []
     | y :: tl ->
       let (k, b) = y in (k, (norm_reassoc_clight b)) :: (norm_cs tl)
     in norm_cs cs))
| _ -> s

(** val drop_trailing_void_ret : cil_stmt -> cil_stmt **)

let rec drop_trailing_void_ret s = match s with
| CSSeq (a, b) ->
  (match drop_trailing_void_ret b with
   | CSSkip -> a
   | x -> CSSeq (a, x))
| CSReturn e -> (match e with
                 | Some _ -> s
                 | None -> CSSkip)
| _ -> s

(** val norm_strip_trailing_void_return : btype -> cil_stmt -> cil_stmt **)

let norm_strip_trailing_void_return ret_ty s =
  match ret_ty with
  | BTvoid -> drop_trailing_void_ret s
  | _ -> s

(** val retres_id_match : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let retres_id_match retres_id tid =
  match retres_id with
  | Some rid -> Zarith_shim.z_eqb tid rid
  | None -> true

(** val norm_inline_retres_cil :
    Zarith_shim.z option -> cil_stmt -> cil_stmt **)

let rec norm_inline_retres_cil retres_id s = match s with
| CSSeq (a, b) ->
  (match a with
   | CSSetTemp (t1, e) ->
     (match b with
      | CSSeq (s1, rest) ->
        (match s1 with
         | CSReturn e0 ->
           (match e0 with
            | Some c ->
              (match c with
               | CETemp (t2, ty2) ->
                 if (&&)
                      ((&&)
                        ((&&) (retres_id_match retres_id t1)
                          (Zarith_shim.z_eqb t1 t2))
                        (btype_eqb (cil_typeof e) ty2))
                      (negb (btype_volatile ty2))
                 then CSSeq ((CSReturn (Some e)),
                        (norm_inline_retres_cil retres_id rest))
                 else CSSeq ((CSSetTemp (t1, e)),
                        (norm_inline_retres_cil retres_id b))
               | _ ->
                 CSSeq ((norm_inline_retres_cil retres_id a),
                   (norm_inline_retres_cil retres_id b)))
            | None ->
              CSSeq ((norm_inline_retres_cil retres_id a),
                (norm_inline_retres_cil retres_id b)))
         | _ ->
           CSSeq ((norm_inline_retres_cil retres_id a),
             (norm_inline_retres_cil retres_id b)))
      | CSReturn e0 ->
        (match e0 with
         | Some c ->
           (match c with
            | CETemp (t2, ty2) ->
              if (&&)
                   ((&&)
                     ((&&) (retres_id_match retres_id t1)
                       (Zarith_shim.z_eqb t1 t2))
                     (btype_eqb (cil_typeof e) ty2))
                   (negb (btype_volatile ty2))
              then CSReturn (Some e)
              else CSSeq ((CSSetTemp (t1, e)), (CSReturn (Some (CETemp (t2,
                     ty2)))))
            | _ ->
              CSSeq ((norm_inline_retres_cil retres_id a),
                (norm_inline_retres_cil retres_id b)))
         | None ->
           CSSeq ((norm_inline_retres_cil retres_id a),
             (norm_inline_retres_cil retres_id b)))
      | _ ->
        CSSeq ((norm_inline_retres_cil retres_id a),
          (norm_inline_retres_cil retres_id b)))
   | _ ->
     CSSeq ((norm_inline_retres_cil retres_id a),
       (norm_inline_retres_cil retres_id b)))
| CSIf (c, t, e) ->
  CSIf (c, (norm_inline_retres_cil retres_id t),
    (norm_inline_retres_cil retres_id e))
| CSLoop (b, inc) ->
  CSLoop ((norm_inline_retres_cil retres_id b),
    (norm_inline_retres_cil retres_id inc))
| CSSwitch (e, cs) ->
  CSSwitch (e,
    (let rec norm_cs = function
     | [] -> []
     | y :: tl ->
       let (k, b) = y in
       (k, (norm_inline_retres_cil retres_id b)) :: (norm_cs tl)
     in norm_cs cs))
| _ -> s

(** val is_i32s_nonvol : btype -> bool **)

let is_i32s_nonvol ty =
  btype_eqb ty (BTint (BI32, BSigned, false))

(** val norm_flip_neg_break_clight : clight_stmt -> clight_stmt **)

let rec norm_flip_neg_break_clight s = match s with
| KSSeq (a, b) ->
  KSSeq ((norm_flip_neg_break_clight a), (norm_flip_neg_break_clight b))
| KSIf (c, t, e) ->
  (match c with
   | KEUnop (op, c0, ty) ->
     (match op with
      | BNotbool ->
        (match t with
         | KSBreak ->
           (match e with
            | KSSkip ->
              if is_i32s_nonvol ty
              then KSIf (c0, KSSkip, KSBreak)
              else KSIf ((KEUnop (BNotbool, c0, ty)), KSBreak, KSSkip)
            | _ ->
              KSIf (c, (norm_flip_neg_break_clight t),
                (norm_flip_neg_break_clight e)))
         | _ ->
           KSIf (c, (norm_flip_neg_break_clight t),
             (norm_flip_neg_break_clight e)))
      | _ ->
        KSIf (c, (norm_flip_neg_break_clight t),
          (norm_flip_neg_break_clight e)))
   | _ ->
     KSIf (c, (norm_flip_neg_break_clight t), (norm_flip_neg_break_clight e)))
| KSLoop (b, inc) ->
  KSLoop ((norm_flip_neg_break_clight b), (norm_flip_neg_break_clight inc))
| KSSwitch (e, cs) ->
  KSSwitch (e,
    (let rec norm_cs = function
     | [] -> []
     | y :: tl ->
       let (k, b) = y in (k, (norm_flip_neg_break_clight b)) :: (norm_cs tl)
     in norm_cs cs))
| _ -> s

(** val stmt_has_continue : clight_stmt -> bool **)

let rec stmt_has_continue = function
| KSSeq (a, b) -> (||) (stmt_has_continue a) (stmt_has_continue b)
| KSIf (_, t, e) -> (||) (stmt_has_continue t) (stmt_has_continue e)
| KSSwitch (_, cs) ->
  let rec any_cs = function
  | [] -> false
  | y :: tl -> let (_, b) = y in (||) (stmt_has_continue b) (any_cs tl)
  in any_cs cs
| KSContinue -> true
| _ -> false

(** val norm_loops_clight : clight_stmt -> clight_stmt **)

let rec norm_loops_clight s = match s with
| KSSeq (a, b) -> KSSeq ((norm_loops_clight a), (norm_loops_clight b))
| KSIf (c, t, e) -> KSIf (c, (norm_loops_clight t), (norm_loops_clight e))
| KSLoop (b, inc) ->
  let b' = norm_loops_clight b in
  let inc' = norm_loops_clight inc in
  (match inc' with
   | KSSkip -> KSLoop (b', KSSkip)
   | _ ->
     if negb ((||) (stmt_has_continue b') (stmt_has_continue inc'))
     then KSLoop ((KSSeq (b', inc')), KSSkip)
     else KSLoop (b', inc'))
| KSSwitch (e, cs) ->
  KSSwitch (e,
    (let rec norm_cs = function
     | [] -> []
     | y :: tl -> let (k, b) = y in (k, (norm_loops_clight b)) :: (norm_cs tl)
     in norm_cs cs))
| _ -> s

(** val norm_cil_body : btype -> cil_stmt -> cil_stmt **)

let norm_cil_body ret_ty s =
  norm_reassoc_cil
    (norm_strip_trailing_void_return ret_ty
      (norm_inline_retres_cil None (norm_reassoc_cil s)))

(** val norm_clight_body : clight_stmt -> clight_stmt **)

let norm_clight_body s =
  norm_postinc_clight
    (norm_reassoc_clight
      (norm_loops_clight
        (norm_reassoc_clight
          (norm_shortcircuit_clight
            (norm_reassoc_clight (norm_flip_neg_break_clight s))))))

type temp_map = (Zarith_shim.z * Zarith_shim.z) list

(** val tm_eqb : temp_map -> temp_map -> bool **)

let rec tm_eqb tm1 tm2 =
  match tm1 with
  | [] -> (match tm2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: tl1 ->
    let (c1, k1) = p in
    (match tm2 with
     | [] -> false
     | p0 :: tl2 ->
       let (c2, k2) = p0 in
       (&&) ((&&) (Zarith_shim.z_eqb c1 c2) (Zarith_shim.z_eqb k1 k2))
         (tm_eqb tl1 tl2))

(** val tm_lookup_cil : temp_map -> Zarith_shim.z -> Zarith_shim.z option **)

let rec tm_lookup_cil tm cid =
  match tm with
  | [] -> None
  | p :: tl ->
    let (c, k) = p in
    if Zarith_shim.z_eqb c cid then Some k else tm_lookup_cil tl cid

(** val tm_lookup_clight :
    temp_map -> Zarith_shim.z -> Zarith_shim.z option **)

let rec tm_lookup_clight tm kid =
  match tm with
  | [] -> None
  | p :: tl ->
    let (c, k) = p in
    if Zarith_shim.z_eqb k kid then Some c else tm_lookup_clight tl kid

(** val tm_match : temp_map -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let tm_match tm cid kid =
  match tm_lookup_cil tm cid with
  | Some k' ->
    (match tm_lookup_clight tm kid with
     | Some c' -> (&&) (Zarith_shim.z_eqb k' kid) (Zarith_shim.z_eqb c' cid)
     | None -> false)
  | None -> false

(** val tm_clight_free : temp_map -> Zarith_shim.z -> bool **)

let tm_clight_free tm kid =
  match tm_lookup_clight tm kid with
  | Some _ -> false
  | None -> true

(** val tm_bind :
    temp_map -> Zarith_shim.z -> Zarith_shim.z -> temp_map validation_result **)

let tm_bind tm cid kid =
  if negb
       ((&&) (Zarith_shim.z_gtb cid Zarith_shim.z_zero)
         (Zarith_shim.z_gtb kid Zarith_shim.z_zero))
  then VErr (ControlFlowMismatch Zarith_shim.z_one)
  else (match tm_lookup_cil tm cid with
        | Some k' ->
          (match tm_lookup_clight tm kid with
           | Some c' ->
             if (&&) (Zarith_shim.z_eqb k' kid) (Zarith_shim.z_eqb c' cid)
             then VOk tm
             else VErr (ControlFlowMismatch (Zarith_shim.z_2p
                    Zarith_shim.z_one))
           | None ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one)))
        | None ->
          (match tm_lookup_clight tm kid with
           | Some _ ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
           | None -> VOk ((cid, kid) :: tm)))

(** val expr_has_clight_temp : Zarith_shim.z -> clight_expr -> bool **)

let rec expr_has_clight_temp kid = function
| KETemp (t, _) ->
  (||) (Zarith_shim.z_eqb t kid) (Zarith_shim.z_leb t Zarith_shim.z_zero)
| KEDeref (a, _) -> expr_has_clight_temp kid a
| KEAddrof (a, _) -> expr_has_clight_temp kid a
| KEUnop (_, a, _) -> expr_has_clight_temp kid a
| KEBinop (_, a, b, _) ->
  (||) (expr_has_clight_temp kid a) (expr_has_clight_temp kid b)
| KECast (a, _) -> expr_has_clight_temp kid a
| KEField (a, _, _) -> expr_has_clight_temp kid a
| _ -> false

(** val inline_clight_temp :
    Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr **)

let rec inline_clight_temp kid sub0 e = match e with
| KETemp (t, ty) ->
  if (&&) (Zarith_shim.z_eqb t kid) (btype_eqb ty (clight_typeof sub0))
  then sub0
  else e
| KEDeref (a, ty) -> KEDeref ((inline_clight_temp kid sub0 a), ty)
| KEAddrof (a, ty) -> KEAddrof (a, ty)
| KEUnop (op, a, ty) -> KEUnop (op, (inline_clight_temp kid sub0 a), ty)
| KEBinop (op, a, b, ty) ->
  KEBinop (op, (inline_clight_temp kid sub0 a),
    (inline_clight_temp kid sub0 b), ty)
| KECast (a, ty) -> KECast ((inline_clight_temp kid sub0 a), ty)
| KEField (a, fid, ty) -> KEField ((inline_clight_temp kid sub0 a), fid, ty)
| _ -> e

(** val validate_type : btype -> btype -> unit validation_result **)

let validate_type t1 t2 =
  if btype_eqb t1 t2
  then VOk ()
  else if btype_eqb (btype_strip_volatile t1) (btype_strip_volatile t2)
       then VErr (VolatileMismatch Zarith_shim.z_one)
       else VErr (TypeOrSignednessMismatch Zarith_shim.z_one)

(** val validate_cast_type : btype -> btype -> unit validation_result **)

let validate_cast_type t1 t2 =
  if btype_eqb t1 t2
  then VOk ()
  else if btype_eqb (btype_strip_volatile t1) (btype_strip_volatile t2)
       then VErr (VolatileMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
       else VErr (ImplicitCastMismatch Zarith_shim.z_one)

(** val validate_expr :
    temp_map -> cil_expr -> clight_expr -> unit validation_result **)

let rec validate_expr tm ce ke =
  match ce with
  | CEConstInt (v1, t1) ->
    (match ke with
     | KEConstInt (v2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ ->
         if Zarith_shim.z_eqb v1 v2
         then VOk ()
         else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p
                Zarith_shim.z_one)))
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEConstLong (v1, t1) ->
    (match ke with
     | KEConstLong (v2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ ->
         if Zarith_shim.z_eqb v1 v2
         then VOk ()
         else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
                Zarith_shim.z_one)))
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEConstFloat32 (b1, t1) ->
    (match ke with
     | KEConstFloat32 (b2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ ->
         if Zarith_shim.z_eqb b1 b2
         then VOk ()
         else VErr (FloatLiteralMismatch Zarith_shim.z_one))
     | _ -> VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one)))
  | CEConstFloat64 (b1, t1) ->
    (match ke with
     | KEConstFloat64 (b2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ ->
         if Zarith_shim.z_eqb b1 b2
         then VOk ()
         else VErr (FloatLiteralMismatch (Zarith_shim.z_2p Zarith_shim.z_one)))
     | _ -> VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one)))
  | CEVar (id1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEVar (id2, t2) ->
       if negb
            ((&&) (Zarith_shim.z_gtb id1 Zarith_shim.z_zero)
              (Zarith_shim.z_eqb id1 id2))
       then VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))
       else validate_type t1 t2
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CETemp (cid, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KETemp (kid, t2) ->
       if negb (tm_match tm cid kid)
       then VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))
       else validate_type t1 t2
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEDeref (e1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEDeref (e2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ -> validate_expr tm e1 e2)
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEAddrof (e1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEAddrof (e2, t2) ->
       vbind __ __ (validate_type t1 t2) (fun _ -> validate_expr tm e1 e2)
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEUnop (op1, e1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEUnop (op2, e2, t2) ->
       if negb (bunop_eqb op1 op2)
       then VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))
       else vbind __ __ (validate_type t1 t2) (fun _ ->
              validate_expr tm e1 e2)
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEBinop (op1, a1, b1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEBinop (op2, a2, b2, t2) ->
       if negb (bbinop_eqb op1 op2)
       then VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))
       else vbind __ __ (validate_type t1 t2) (fun _ ->
              vbind __ __ (validate_expr tm a1 a2) (fun _ ->
                validate_expr tm b1 b2))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CECast (e1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (e2, t2) ->
       vbind __ __ (validate_cast_type t1 t2) (fun _ ->
         validate_expr tm e1 e2)
     | _ -> VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one)))
  | CEField (e1, f1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | KEField (e2, f2, t2) ->
       if negb
            ((&&) (Zarith_shim.z_gtb f1 Zarith_shim.z_zero)
              (Zarith_shim.z_eqb f1 f2))
       then VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))
       else vbind __ __ (validate_type t1 t2) (fun _ ->
              validate_expr tm e1 e2)
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CESizeof (a1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | KESizeof (a2, t2) ->
       vbind __ __ (validate_type a1 a2) (fun _ -> validate_type t1 t2)
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CEAlignof (a1, t1) ->
    (match ke with
     | KEConstFloat32 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KEConstFloat64 (_, _) ->
       VErr (FloatLiteralMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
     | KECast (_, _) ->
       VErr (ImplicitCastMismatch (Zarith_shim.z_2p Zarith_shim.z_one))
     | KEAlignof (a2, t2) ->
       vbind __ __ (validate_type a1 a2) (fun _ -> validate_type t1 t2)
     | _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CECond (_, _, _, _) ->
    VErr (ImplicitCastMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
  | CEBitfield (_, fid, _) -> VErr (BitfieldUnsupported fid)
  | CESideEffectHazard (c, _) -> VErr (EvalOrderSideEffectHazard c)

(** val validate_expr_list :
    temp_map -> cil_expr list -> clight_expr list -> unit validation_result **)

let rec validate_expr_list tm ces kes =
  match ces with
  | [] ->
    (match kes with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | c :: ct ->
    (match kes with
     | [] ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
     | k :: kt ->
       vbind __ __ (validate_expr tm c k) (fun _ ->
         validate_expr_list tm ct kt))

(** val validate_lval :
    temp_map -> cil_lval -> clight_expr -> unit validation_result **)

let validate_lval tm lv ke =
  match lv with
  | CLBitfield (_, fid, _) -> VErr (BitfieldUnsupported fid)
  | _ -> validate_expr tm (cil_lval_to_expr lv) ke

(** val validate_stmt_core :
    temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result **)

let rec validate_stmt_core tm cs ks =
  match cs with
  | CSSkip ->
    (match ks with
     | KSSkip -> VOk tm
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSAssign (lv, rhs) ->
    (match ks with
     | KSAssign (lhs', rhs') ->
       if (||) (btype_volatile (cil_lval_typeof lv))
            (btype_volatile (clight_typeof lhs'))
       then VErr (VolatileMismatch (Zarith_shim.z_2p1 Zarith_shim.z_one))
       else vbind __ __ (validate_lval tm lv lhs') (fun _ ->
              vbind __ __ (validate_expr tm rhs rhs') (fun _ -> VOk tm))
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))
     | KSSeq (s1, s2) ->
       (match s1 with
        | KSSet (kid, sub0) ->
          (match s2 with
           | KSAssign (lhs', rhs') ->
             if (||) (btype_volatile (cil_lval_typeof lv))
                  (btype_volatile (clight_typeof lhs'))
             then VErr (VolatileMismatch (Zarith_shim.z_2p1
                    Zarith_shim.z_one))
             else if negb
                       ((&&)
                         ((&&)
                           ((&&) (Zarith_shim.z_gtb kid Zarith_shim.z_zero)
                             (tm_clight_free tm kid))
                           (negb (expr_has_clight_temp kid sub0)))
                         (negb (expr_has_clight_temp kid lhs')))
                  then VErr (ControlFlowMismatch (Zarith_shim.z_2p1
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                  else vbind __ __ (validate_lval tm lv lhs') (fun _ ->
                         vbind __ __
                           (validate_expr tm rhs
                             (inline_clight_temp kid sub0 rhs'))
                           (fun _ -> VOk tm))
           | _ ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one)))))
        | _ ->
          VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one)))))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSSetTemp (cid, rhs) ->
    (match ks with
     | KSSet (kid, rhs') ->
       vbind __ __ (validate_expr tm rhs rhs') (fun _ -> tm_bind tm cid kid)
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSCall (ret1, fn1, args1) ->
    (match ks with
     | KSCall (ret2, fn2, args2) ->
       vbind __ __ (validate_expr tm fn1 fn2) (fun _ ->
         vbind __ __ (validate_expr_list tm args1 args2) (fun _ ->
           match ret1 with
           | Some cid ->
             (match ret2 with
              | Some kid -> tm_bind tm cid kid
              | None ->
                VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one))))
           | None ->
             (match ret2 with
              | Some _ ->
                VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one)))
              | None -> VOk tm)))
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSVolatileLoad (r1, a1, t1) ->
    (match ks with
     | KSVolatileLoad (r2, a2, t2) ->
       if negb (btype_eqb t1 t2)
       then VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              Zarith_shim.z_one)))
       else vbind __ __ (validate_expr tm a1 a2) (fun _ -> tm_bind tm r1 r2)
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one))))
  | CSVolatileStore (a1, v1, t1) ->
    (match ks with
     | KSAssign (_, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))
     | KSVolatileStore (a2, v2, t2) ->
       if negb (btype_eqb t1 t2)
       then VErr (VolatileMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one)))
       else vbind __ __ (validate_expr tm a1 a2) (fun _ ->
              vbind __ __ (validate_expr tm v1 v2) (fun _ -> VOk tm))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one))))
  | CSSeq (s1, s2) ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSSeq (k1, k2) ->
       vbind __ __ (validate_stmt_core tm s1 k1) (fun tm1 ->
         validate_stmt_core tm1 s2 k2)
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSIf (c1, t1, f1) ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSIf (c2, t2, f2) ->
       vbind __ __ (validate_expr tm c1 c2) (fun _ ->
         vbind __ __ (validate_stmt_core tm t1 t2) (fun tm1 ->
           vbind __ __ (validate_stmt_core tm f1 f2) (fun tm2 ->
             if tm_eqb tm1 tm2 then VOk tm1 else VOk tm)))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSLoop (b1, i1) ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSLoop (b2, i2) ->
       vbind __ __ (validate_stmt_core tm b1 b2) (fun _ ->
         vbind __ __ (validate_stmt_core tm i1 i2) (fun _ -> VOk tm))
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSSwitch (c1, cases1) ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSSwitch (c2, cases2) ->
       vbind __ __ (validate_expr tm c1 c2) (fun _ ->
         let rec val_cases l1 l2 =
           match l1 with
           | [] ->
             (match l2 with
              | [] -> VOk tm
              | _ :: _ ->
                VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))
           | y :: tl1 ->
             let (k1, b1) = y in
             (match l2 with
              | [] ->
                VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one))))
              | y0 :: tl2 ->
                let (k2, b2) = y0 in
                let key_ok =
                  match k1 with
                  | Some z1 ->
                    (match k2 with
                     | Some z2 -> Zarith_shim.z_eqb z1 z2
                     | None -> false)
                  | None -> (match k2 with
                             | Some _ -> false
                             | None -> true)
                in
                if negb key_ok
                then VErr (ControlFlowMismatch (Zarith_shim.z_2p1
                       (Zarith_shim.z_2p1 Zarith_shim.z_one)))
                else vbind __ __ (validate_stmt_core tm b1 b2) (fun _ ->
                       val_cases tl1 tl2))
         in val_cases cases1 cases2)
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSBreak ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSBreak -> VOk tm
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSContinue ->
    (match ks with
     | KSVolatileLoad (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSVolatileStore (_, _, _) ->
       VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
     | KSContinue -> VOk tm
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | KSGoto l -> VErr (ControlFlowMismatch l)
     | _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | CSReturn e ->
    (match e with
     | Some e1 ->
       (match ks with
        | KSVolatileLoad (_, _, _) ->
          VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            Zarith_shim.z_one)))
        | KSVolatileStore (_, _, _) ->
          VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            Zarith_shim.z_one)))
        | KSSeq (s1, s2) ->
          (match s1 with
           | KSSet (kid, sub0) ->
             (match s2 with
              | KSReturn e0 ->
                (match e0 with
                 | Some e2 ->
                   if negb
                        ((&&)
                          ((&&) (Zarith_shim.z_gtb kid Zarith_shim.z_zero)
                            (tm_clight_free tm kid))
                          (negb (expr_has_clight_temp kid sub0)))
                   then VErr (ControlFlowMismatch (Zarith_shim.z_2p1
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          Zarith_shim.z_one))))
                   else vbind __ __
                          (validate_expr tm e1
                            (inline_clight_temp kid sub0 e2))
                          (fun _ -> VOk tm)
                 | None ->
                   VErr (ControlFlowMismatch (Zarith_shim.z_2p
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))
              | _ ->
                VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))
           | _ ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one)))))
        | KSReturn e0 ->
          (match e0 with
           | Some e2 -> vbind __ __ (validate_expr tm e1 e2) (fun _ -> VOk tm)
           | None ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one)))))
        | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
        | KSGoto l -> VErr (ControlFlowMismatch l)
        | _ ->
          VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one)))))
     | None ->
       (match ks with
        | KSVolatileLoad (_, _, _) ->
          VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            Zarith_shim.z_one)))
        | KSVolatileStore (_, _, _) ->
          VErr (VolatileMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            Zarith_shim.z_one)))
        | KSReturn e0 ->
          (match e0 with
           | Some _ ->
             VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
               (Zarith_shim.z_2p Zarith_shim.z_one))))
           | None -> VOk tm)
        | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
        | KSGoto l -> VErr (ControlFlowMismatch l)
        | _ ->
          VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
  | CSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
  | CSGoto l ->
    (match ks with
     | KSAsm c -> VErr (UnsupportedAsmOrGnuExt c)
     | _ -> VErr (ControlFlowMismatch l))
  | CSGnuExt c ->
    (match ks with
     | KSAsm c0 -> VErr (UnsupportedAsmOrGnuExt c0)
     | _ -> VErr (UnsupportedAsmOrGnuExt c))

(** val validate_stmt :
    temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result **)

let validate_stmt tm cs ks =
  validate_stmt_core tm (norm_reassoc_cil cs) (norm_reassoc_clight ks)

(** val validate_var_list :
    (Zarith_shim.z * btype) list -> (Zarith_shim.z * btype) list -> unit
    validation_result **)

let rec validate_var_list vs1 vs2 =
  match vs1 with
  | [] ->
    (match vs2 with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one)))))
  | p :: tl1 ->
    let (id1, t1) = p in
    (match vs2 with
     | [] ->
       VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one))))
     | p0 :: tl2 ->
       let (id2, t2) = p0 in
       if negb
            ((&&) (Zarith_shim.z_gtb id1 Zarith_shim.z_zero)
              (Zarith_shim.z_eqb id1 id2))
       then VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
       else vbind __ __ (validate_type t1 t2) (fun _ ->
              validate_var_list tl1 tl2))

(** val validate_global :
    global_var_desc -> global_var_desc -> unit validation_result **)

let validate_global g1 g2 =
  if negb
       ((&&) (Zarith_shim.z_gtb (gv_id g1) Zarith_shim.z_zero)
         (Zarith_shim.z_eqb (gv_id g1) (gv_id g2)))
  then VErr (GlobalInitMismatch Zarith_shim.z_one)
  else if negb (eqb (gv_volatile g1) (gv_volatile g2))
       then VErr (VolatileMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))
       else if negb (eqb (gv_readonly g1) (gv_readonly g2))
            then VErr (GlobalInitMismatch (Zarith_shim.z_2p
                   Zarith_shim.z_one))
            else vbind __ __ (validate_type (gv_type g1) (gv_type g2))
                   (fun _ ->
                   if init_list_eqb (gv_init g1) (gv_init g2)
                   then VOk ()
                   else VErr (GlobalInitMismatch (Zarith_shim.z_2p1
                          Zarith_shim.z_one)))

(** val validate_globals :
    global_var_desc list -> global_var_desc list -> unit validation_result **)

let rec validate_globals gs1 gs2 =
  match gs1 with
  | [] ->
    (match gs2 with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (GlobalInitMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))
  | g1 :: tl1 ->
    (match gs2 with
     | [] ->
       VErr (GlobalInitMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))
     | g2 :: tl2 ->
       vbind __ __ (validate_global g1 g2) (fun _ -> validate_globals tl1 tl2))

(** val validate_function :
    cil_function -> clight_function -> unit validation_result **)

let validate_function cf kf =
  if negb
       ((&&) (Zarith_shim.z_gtb (cf_id cf) Zarith_shim.z_zero)
         (Zarith_shim.z_eqb (cf_id cf) (kf_id kf)))
  then VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p Zarith_shim.z_one))))
  else vbind __ __ (validate_type (cf_return cf) (kf_return kf)) (fun _ ->
         vbind __ __ (validate_var_list (cf_params cf) (kf_params kf))
           (fun _ ->
           vbind __ __ (validate_var_list (cf_vars cf) (kf_vars kf)) (fun _ ->
             vbind __ __
               (validate_stmt_core []
                 (norm_cil_body (cf_return cf) (cf_body cf))
                 (norm_clight_body (kf_body kf)))
               (fun _ -> VOk ()))))

(** val validate_functions :
    cil_function list -> clight_function list -> unit validation_result **)

let rec validate_functions fs1 fs2 =
  match fs1 with
  | [] ->
    (match fs2 with
     | [] -> VOk ()
     | _ :: _ ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
  | f1 :: tl1 ->
    (match fs2 with
     | [] ->
       VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one))))
     | f2 :: tl2 ->
       vbind __ __ (validate_function f1 f2) (fun _ ->
         validate_functions tl1 tl2))

(** val validate_program :
    cil_program -> clight_program -> unit validation_result **)

let validate_program cp kp =
  vbind __ __ (check_machdep (cp_machdep cp) (kp_target kp)) (fun _ ->
    vbind __ __
      (check_composite_env_list (cp_composites cp) (kp_composites kp))
      (fun _ ->
      vbind __ __ (validate_globals (cp_globals cp) (kp_globals kp)) (fun _ ->
        vbind __ __ (validate_functions (cp_functions cp) (kp_functions kp))
          (fun _ ->
          if (&&) (Zarith_shim.z_gtb (cp_main cp) Zarith_shim.z_zero)
               (Zarith_shim.z_eqb (cp_main cp) (kp_main kp))
          then VOk ()
          else VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))

type sym_sig =
| Mk_sym_sig of Zarith_shim.z * bool * btype * bool * bool

(** val ss_id : sym_sig -> Zarith_shim.z **)

let ss_id = function
| Mk_sym_sig (ss_id0, _, _, _, _) -> ss_id0

(** val ss_is_func : sym_sig -> bool **)

let ss_is_func = function
| Mk_sym_sig (_, ss_is_func0, _, _, _) -> ss_is_func0

(** val ss_type : sym_sig -> btype **)

let ss_type = function
| Mk_sym_sig (_, _, ss_type0, _, _) -> ss_type0

(** val ss_readonly : sym_sig -> bool **)

let ss_readonly = function
| Mk_sym_sig (_, _, _, ss_readonly0, _) -> ss_readonly0

(** val ss_volatile : sym_sig -> bool **)

let ss_volatile = function
| Mk_sym_sig (_, _, _, _, ss_volatile0) -> ss_volatile0

(** val sym_sig_eqb : sym_sig -> sym_sig -> bool **)

let sym_sig_eqb s1 s2 =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_eqb (ss_id s1) (ss_id s2))
          (eqb (ss_is_func s1) (ss_is_func s2)))
        (btype_eqb (ss_type s1) (ss_type s2)))
      (eqb (ss_readonly s1) (ss_readonly s2)))
    (eqb (ss_volatile s1) (ss_volatile s2))

type tu_unit =
| Mk_tu_unit of Zarith_shim.z * cil_program * clight_program * sym_sig list
   * sym_sig list

(** val tu_cil : tu_unit -> cil_program **)

let tu_cil = function
| Mk_tu_unit (_, tu_cil0, _, _, _) -> tu_cil0

(** val tu_clight : tu_unit -> clight_program **)

let tu_clight = function
| Mk_tu_unit (_, _, tu_clight0, _, _) -> tu_clight0

(** val tu_exports : tu_unit -> sym_sig list **)

let tu_exports = function
| Mk_tu_unit (_, _, _, tu_exports0, _) -> tu_exports0

(** val tu_imports : tu_unit -> sym_sig list **)

let tu_imports = function
| Mk_tu_unit (_, _, _, _, tu_imports0) -> tu_imports0

(** val lookup_sym : sym_sig list -> Zarith_shim.z -> sym_sig option **)

let rec lookup_sym ss sid =
  match ss with
  | [] -> None
  | s :: tl ->
    if Zarith_shim.z_eqb (ss_id s) sid then Some s else lookup_sym tl sid

(** val lookup_cil_func :
    cil_function list -> Zarith_shim.z -> cil_function option **)

let rec lookup_cil_func fs fid =
  match fs with
  | [] -> None
  | f :: tl ->
    if Zarith_shim.z_eqb (cf_id f) fid then Some f else lookup_cil_func tl fid

(** val lookup_cil_global :
    global_var_desc list -> Zarith_shim.z -> global_var_desc option **)

let rec lookup_cil_global gs gid =
  match gs with
  | [] -> None
  | g :: tl ->
    if Zarith_shim.z_eqb (gv_id g) gid
    then Some g
    else lookup_cil_global tl gid

(** val check_export_matches_tu :
    cil_program -> sym_sig -> unit validation_result **)

let check_export_matches_tu cp s =
  if negb (Zarith_shim.z_gtb (ss_id s) Zarith_shim.z_zero)
  then VErr (CrossTuInterfaceMismatch (ss_id s))
  else if ss_is_func s
       then (match lookup_cil_func (cp_functions cp) (ss_id s) with
             | Some cf ->
               let fn_ty = BTfunction ((map __ __ (snd __ __) (cf_params cf)),
                 (cf_return cf))
               in
               if (&&)
                    ((&&) (btype_eqb (ss_type s) fn_ty)
                      (negb (ss_readonly s)))
                    (negb (ss_volatile s))
               then VOk ()
               else VErr (CrossTuInterfaceMismatch (ss_id s))
             | None -> VErr (CrossTuInterfaceMismatch (ss_id s)))
       else (match lookup_cil_global (cp_globals cp) (ss_id s) with
             | Some g ->
               if (&&)
                    ((&&) (btype_eqb (ss_type s) (gv_type g))
                      (eqb (ss_readonly s) (gv_readonly g)))
                    (eqb (ss_volatile s) (gv_volatile g))
               then VOk ()
               else VErr (CrossTuInterfaceMismatch (ss_id s))
             | None -> VErr (CrossTuInterfaceMismatch (ss_id s)))

(** val check_exports_match_tu :
    cil_program -> sym_sig list -> unit validation_result **)

let rec check_exports_match_tu cp = function
| [] -> VOk ()
| s :: tl ->
  vbind __ __ (check_export_matches_tu cp s) (fun _ ->
    check_exports_match_tu cp tl)

(** val check_no_dup_exports : sym_sig list -> unit validation_result **)

let rec check_no_dup_exports = function
| [] -> VOk ()
| s :: tl ->
  if negb (Zarith_shim.z_gtb (ss_id s) Zarith_shim.z_zero)
  then VErr (DuplicateStrongSymbol (ss_id s))
  else (match lookup_sym tl (ss_id s) with
        | Some _ -> VErr (DuplicateStrongSymbol (ss_id s))
        | None -> check_no_dup_exports tl)

(** val check_composites_pair_compat :
    comp_desc list -> comp_desc list -> unit validation_result **)

let rec check_composites_pair_compat ce1 ce2 =
  match ce1 with
  | [] -> VOk ()
  | c1 :: tl ->
    (match lookup_comp ce2 (cd_id c1) with
     | Some c2 ->
       (match check_composite_pair c1 c2 with
        | VOk _ -> check_composites_pair_compat tl ce2
        | VErr _ -> VErr (CrossTuCompositeMismatch (cd_id c1)))
     | None -> check_composites_pair_compat tl ce2)

(** val check_composites_against_rest :
    comp_desc list -> tu_unit list -> unit validation_result **)

let rec check_composites_against_rest ce = function
| [] -> VOk ()
| u :: tl ->
  vbind __ __ (check_composites_pair_compat ce (cp_composites (tu_cil u)))
    (fun _ -> check_composites_against_rest ce tl)

(** val check_all_composites_compat :
    tu_unit list -> unit validation_result **)

let rec check_all_composites_compat = function
| [] -> VOk ()
| u :: tl ->
  vbind __ __ (check_composites_against_rest (cp_composites (tu_cil u)) tl)
    (fun _ -> check_all_composites_compat tl)

(** val check_all_tus_valid :
    cil_machdep -> compcert_target_cfg -> Zarith_shim.z -> tu_unit list ->
    unit validation_result **)

let rec check_all_tus_valid md0 cfg0 main0 = function
| [] -> VOk ()
| u :: tl ->
  if negb (cil_machdep_eqb (cp_machdep (tu_cil u)) md0)
  then VErr (MachdepMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         Zarith_shim.z_one))))))
  else if negb (compcert_target_cfg_eqb (kp_target (tu_clight u)) cfg0)
       then VErr (MachdepMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              Zarith_shim.z_one))))))
       else if negb (Zarith_shim.z_eqb (cp_main (tu_cil u)) main0)
            then VErr (ControlFlowMismatch (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   Zarith_shim.z_one)))))))
            else vbind __ __ (validate_program (tu_cil u) (tu_clight u))
                   (fun _ ->
                   vbind __ __
                     (check_exports_match_tu (tu_cil u) (tu_exports u))
                     (fun _ -> check_all_tus_valid md0 cfg0 main0 tl))

(** val check_import_resolved :
    sym_sig list -> sym_sig list -> sym_sig -> unit validation_result **)

let check_import_resolved all_exps whitelist imp =
  if negb (Zarith_shim.z_gtb (ss_id imp) Zarith_shim.z_zero)
  then VErr (UnresolvedExtern (ss_id imp))
  else (match lookup_sym all_exps (ss_id imp) with
        | Some exp ->
          if sym_sig_eqb imp exp
          then VOk ()
          else VErr (CrossTuInterfaceMismatch (ss_id imp))
        | None ->
          (match lookup_sym whitelist (ss_id imp) with
           | Some wl ->
             if sym_sig_eqb imp wl
             then VOk ()
             else VErr (CrossTuInterfaceMismatch (ss_id imp))
           | None -> VErr (UnresolvedExtern (ss_id imp))))

(** val check_imports_list :
    sym_sig list -> sym_sig list -> sym_sig list -> unit validation_result **)

let rec check_imports_list all_exps whitelist = function
| [] -> VOk ()
| imp :: tl ->
  vbind __ __ (check_import_resolved all_exps whitelist imp) (fun _ ->
    check_imports_list all_exps whitelist tl)

(** val check_all_imports_resolved :
    sym_sig list -> sym_sig list -> tu_unit list -> unit validation_result **)

let rec check_all_imports_resolved all_exps whitelist = function
| [] -> VOk ()
| u :: tl ->
  vbind __ __ (check_imports_list all_exps whitelist (tu_imports u)) (fun _ ->
    check_all_imports_resolved all_exps whitelist tl)

(** val validate_multi_tu :
    sym_sig list -> tu_unit list -> unit validation_result **)

let validate_multi_tu whitelist tus = match tus with
| [] ->
  VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| u0 :: _ ->
  let md0 = cp_machdep (tu_cil u0) in
  let cfg0 = kp_target (tu_clight u0) in
  let main0 = cp_main (tu_cil u0) in
  let all_exps = flat_map __ __ tu_exports tus in
  vbind __ __ (check_all_tus_valid md0 cfg0 main0 tus) (fun _ ->
    vbind __ __ (check_all_composites_compat tus) (fun _ ->
      vbind __ __ (check_no_dup_exports all_exps) (fun _ ->
        check_all_imports_resolved all_exps whitelist tus)))

(** val i8_min : Zarith_shim.z **)

let i8_min =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))

(** val i8_max : Zarith_shim.z **)

let i8_max =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val u8_max : Zarith_shim.z **)

let u8_max =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val i16_min : Zarith_shim.z **)

let i16_min =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))

(** val i16_max : Zarith_shim.z **)

let i16_max =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))

(** val u16_max : Zarith_shim.z **)

let u16_max =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))))))

(** val i32_min : Zarith_shim.z **)

let i32_min =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val i32_max : Zarith_shim.z **)

let i32_max =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))

(** val u32_max : Zarith_shim.z **)

let u32_max =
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

(** val i64_min : Zarith_shim.z **)

let i64_min =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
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
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val i64_max : Zarith_shim.z **)

let i64_max =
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
    (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val u64_max : Zarith_shim.z **)

let u64_max =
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

(** val btype_elem_size : btype -> Zarith_shim.z **)

let btype_elem_size = function
| BTint (sz, _, _) ->
  (match sz with
   | BI16 -> (Zarith_shim.z_2p Zarith_shim.z_one)
   | BI32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | _ -> Zarith_shim.z_one)
| BTlong (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BTfloat (fsz, _) ->
  (match fsz with
   | BF32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | BF64 ->
     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))
| BTpointer (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| _ -> Zarith_shim.z_zero

(** val btype_elem_align : btype -> Zarith_shim.z **)

let btype_elem_align =
  btype_elem_size

(** val int_bounds_of_btype :
    btype -> (((bool * bool) * Zarith_shim.z) * Zarith_shim.z) option **)

let int_bounds_of_btype = function
| BTint (sz, sg, vol) ->
  (match sz with
   | BI8 ->
     (match sg with
      | BSigned ->
        if vol then None else Some (((false, true), i8_min), i8_max)
      | BUnsigned ->
        if vol
        then None
        else Some (((false, false), Zarith_shim.z_zero), u8_max))
   | BI16 ->
     (match sg with
      | BSigned ->
        if vol then None else Some (((false, true), i16_min), i16_max)
      | BUnsigned ->
        if vol
        then None
        else Some (((false, false), Zarith_shim.z_zero), u16_max))
   | BI32 ->
     (match sg with
      | BSigned ->
        if vol then None else Some (((false, true), i32_min), i32_max)
      | BUnsigned ->
        if vol
        then None
        else Some (((false, false), Zarith_shim.z_zero), u32_max))
   | BIBool ->
     if vol
     then None
     else Some (((false, false), Zarith_shim.z_zero), Zarith_shim.z_one))
| BTlong (sg, vol) ->
  (match sg with
   | BSigned -> if vol then None else Some (((true, true), i64_min), i64_max)
   | BUnsigned ->
     if vol then None else Some (((true, false), Zarith_shim.z_zero), u64_max))
| _ -> None

type abs_val =
| AVBot
| AVInt of Zarith_shim.z * Zarith_shim.z
| AVUInt of Zarith_shim.z * Zarith_shim.z
| AVI64 of Zarith_shim.z * Zarith_shim.z
| AVU64 of Zarith_shim.z * Zarith_shim.z
| AVPtr of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVPtrBound of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVTop

type abs_env = (Zarith_shim.z * abs_val) list

(** val ae_get : abs_env -> Zarith_shim.z -> abs_val **)

let rec ae_get ae id =
  match ae with
  | [] -> AVTop
  | p :: tl ->
    let (k, v) = p in if Zarith_shim.z_eqb k id then v else ae_get tl id

(** val ae_set : abs_env -> Zarith_shim.z -> abs_val -> abs_env **)

let ae_set ae id v =
  (id, v) :: ae

(** val av_le : abs_val -> abs_val -> bool **)

let av_le v1 v2 =
  match v1 with
  | AVBot -> true
  | AVInt (l1, h1) ->
    (match v2 with
     | AVInt (l2, h2) ->
       (&&) ((&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 l1))
         (Zarith_shim.z_leb h1 h2)
     | AVTop -> true
     | _ -> false)
  | AVUInt (l1, h1) ->
    (match v2 with
     | AVUInt (l2, h2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
               (Zarith_shim.z_leb l1 h1))
             (Zarith_shim.z_leb h1 u32_max))
           (Zarith_shim.z_leb l2 l1))
         (Zarith_shim.z_leb h1 h2)
     | AVTop -> true
     | _ -> false)
  | AVI64 (l1, h1) ->
    (match v2 with
     | AVI64 (l2, h2) ->
       (&&) ((&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 l1))
         (Zarith_shim.z_leb h1 h2)
     | AVTop -> true
     | _ -> false)
  | AVU64 (l1, h1) ->
    (match v2 with
     | AVU64 (l2, h2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
               (Zarith_shim.z_leb l1 h1))
             (Zarith_shim.z_leb h1 u64_max))
           (Zarith_shim.z_leb l2 l1))
         (Zarith_shim.z_leb h1 h2)
     | AVTop -> true
     | _ -> false)
  | AVPtr (b1, l1, h1, s1) ->
    (match v2 with
     | AVPtr (b2, l2, h2, s2) ->
       (&&)
         ((&&)
           ((&&) ((&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb s1 s2))
             (Zarith_shim.z_leb l1 h1))
           (Zarith_shim.z_leb l2 l1))
         (Zarith_shim.z_leb h1 h2)
     | AVPtrBound (l2, h2, r2, a2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l2)
                 (Zarith_shim.z_leb l2 l1))
               (Zarith_shim.z_leb l1 h1))
             (Zarith_shim.z_leb h1 h2))
           (Zarith_shim.z_leb r2 (Zarith_shim.z_sub s1 h1)))
         (Zarith_shim.z_eqb a2 Zarith_shim.z_one)
     | AVTop -> true
     | _ -> false)
  | AVPtrBound (l1, h1, r1, a1) ->
    (match v2 with
     | AVPtrBound (l2, h2, r2, a2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&)
                 ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l2)
                   (Zarith_shim.z_leb l2 l1))
                 (Zarith_shim.z_leb l1 h1))
               (Zarith_shim.z_leb h1 h2))
             (Zarith_shim.z_leb r2 r1))
           (Zarith_shim.z_ltb Zarith_shim.z_zero a2))
         (Zarith_shim.z_eqb (Zarith_shim.z_fmod a1 a2) Zarith_shim.z_zero)
     | AVTop -> true
     | _ -> false)
  | AVTop -> (match v2 with
              | AVTop -> true
              | _ -> false)

(** val ae_le : abs_env -> abs_env -> bool **)

let rec ae_le ae1 = function
| [] -> true
| p :: tl -> let (k, v2) = p in (&&) (av_le (ae_get ae1 k) v2) (ae_le ae1 tl)

(** val av_is_i32_safe : abs_val -> bool **)

let av_is_i32_safe = function
| AVBot -> true
| AVInt (lo, hi) ->
  (&&) ((&&) (Zarith_shim.z_leb lo hi) (Zarith_shim.z_leb i32_min lo))
    (Zarith_shim.z_leb hi i32_max)
| _ -> false

(** val av_is_u32_safe : abs_val -> bool **)

let av_is_u32_safe = function
| AVBot -> true
| AVUInt (lo, hi) ->
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo) (Zarith_shim.z_leb lo hi))
    (Zarith_shim.z_leb hi u32_max)
| _ -> false

(** val av_is_i64_safe : abs_val -> bool **)

let av_is_i64_safe = function
| AVBot -> true
| AVI64 (lo, hi) ->
  (&&) ((&&) (Zarith_shim.z_leb lo hi) (Zarith_shim.z_leb i64_min lo))
    (Zarith_shim.z_leb hi i64_max)
| _ -> false

(** val av_is_u64_safe : abs_val -> bool **)

let av_is_u64_safe = function
| AVBot -> true
| AVU64 (lo, hi) ->
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo) (Zarith_shim.z_leb lo hi))
    (Zarith_shim.z_leb hi u64_max)
| _ -> false

(** val abs_eval_binop_itv :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> abs_val **)

let abs_eval_binop_itv op l1 h1 l2 h2 =
  match op with
  | BAdd -> AVInt ((Zarith_shim.z_add l1 l2), (Zarith_shim.z_add h1 h2))
  | BSub -> AVInt ((Zarith_shim.z_sub l1 h2), (Zarith_shim.z_sub h1 l2))
  | BMul ->
    let p1 = Zarith_shim.z_mul l1 l2 in
    let p2 = Zarith_shim.z_mul l1 h2 in
    let p3 = Zarith_shim.z_mul h1 l2 in
    let p4 = Zarith_shim.z_mul h1 h2 in
    AVInt
    ((Zarith_shim.z_min (Zarith_shim.z_min p1 p2) (Zarith_shim.z_min p3 p4)),
    (Zarith_shim.z_max (Zarith_shim.z_max p1 p2) (Zarith_shim.z_max p3 p4)))
  | BDiv ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVInt
           ((Zarith_shim.z_min (Zarith_shim.z_quot l1 l2)
              (Zarith_shim.z_quot l1 h2)),
           (Zarith_shim.z_max (Zarith_shim.z_quot h1 l2)
             (Zarith_shim.z_quot h1 h2)))
    else AVTop
  | BMod ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVInt ((Zarith_shim.z_opp (Zarith_shim.z_sub h2 Zarith_shim.z_one)),
           (Zarith_shim.z_sub h2 Zarith_shim.z_one))
    else AVTop
  | BAnd ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVInt (Zarith_shim.z_zero, (Zarith_shim.z_min h1 h2))
    else if Zarith_shim.z_leb Zarith_shim.z_zero l2
         then AVInt (Zarith_shim.z_zero, h2)
         else if Zarith_shim.z_leb Zarith_shim.z_zero l1
              then AVInt (Zarith_shim.z_zero, h1)
              else AVInt (i32_min, i32_max)
  | BOr ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVInt (Zarith_shim.z_zero,
           (Zarith_shim.z_min i32_max
             (Zarith_shim.z_add
               (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
                 Zarith_shim.z_one))
               Zarith_shim.z_one)))
    else AVInt (i32_min, i32_max)
  | BXor ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVInt (Zarith_shim.z_zero,
           (Zarith_shim.z_min i32_max
             (Zarith_shim.z_add
               (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
                 Zarith_shim.z_one))
               Zarith_shim.z_one)))
    else AVInt (i32_min, i32_max)
  | BShl ->
    if (&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
           (Zarith_shim.z_leb Zarith_shim.z_zero l2))
         (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    then AVInt ((Zarith_shim.z_shiftl l1 l2), (Zarith_shim.z_shiftl h1 h2))
    else AVTop
  | BShr ->
    if (&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
           (Zarith_shim.z_leb Zarith_shim.z_zero l2))
         (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))
    then AVInt ((Zarith_shim.z_shiftr l1 h2), (Zarith_shim.z_shiftr h1 l2))
    else AVTop
  | _ -> AVInt (Zarith_shim.z_zero, Zarith_shim.z_one)

(** val abs_eval_binop_u32 :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> abs_val **)

let abs_eval_binop_u32 op l1 h1 l2 h2 =
  match op with
  | BAdd ->
    if Zarith_shim.z_leb (Zarith_shim.z_add h1 h2) u32_max
    then AVUInt ((Zarith_shim.z_add l1 l2), (Zarith_shim.z_add h1 h2))
    else AVUInt (Zarith_shim.z_zero, u32_max)
  | BSub ->
    if Zarith_shim.z_leb h2 l1
    then AVUInt ((Zarith_shim.z_sub l1 h2), (Zarith_shim.z_sub h1 l2))
    else AVUInt (Zarith_shim.z_zero, u32_max)
  | BMul ->
    if Zarith_shim.z_leb (Zarith_shim.z_mul h1 h2) u32_max
    then AVUInt ((Zarith_shim.z_mul l1 l2), (Zarith_shim.z_mul h1 h2))
    else AVUInt (Zarith_shim.z_zero, u32_max)
  | BDiv ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVUInt ((Zarith_shim.z_fdiv l1 h2), (Zarith_shim.z_fdiv h1 l2))
    else AVUInt (Zarith_shim.z_zero, u32_max)
  | BMod ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVUInt (Zarith_shim.z_zero,
           (Zarith_shim.z_min h1 (Zarith_shim.z_sub h2 Zarith_shim.z_one)))
    else AVUInt (Zarith_shim.z_zero, u32_max)
  | BAnd -> AVUInt (Zarith_shim.z_zero, (Zarith_shim.z_min h1 h2))
  | BOr ->
    AVUInt (Zarith_shim.z_zero,
      (Zarith_shim.z_min u32_max
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
            Zarith_shim.z_one))
          Zarith_shim.z_one)))
  | BXor ->
    AVUInt (Zarith_shim.z_zero,
      (Zarith_shim.z_min u32_max
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
            Zarith_shim.z_one))
          Zarith_shim.z_one)))
  | BShl ->
    if Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))
    then if Zarith_shim.z_leb (Zarith_shim.z_shiftl h1 h2) u32_max
         then AVUInt ((Zarith_shim.z_shiftl l1 l2),
                (Zarith_shim.z_shiftl h1 h2))
         else AVUInt (Zarith_shim.z_zero, u32_max)
    else AVTop
  | BShr ->
    if Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))
    then AVUInt ((Zarith_shim.z_shiftr l1 h2), (Zarith_shim.z_shiftr h1 l2))
    else AVTop
  | _ -> AVInt (Zarith_shim.z_zero, Zarith_shim.z_one)

(** val abs_eval_binop_i64 :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> abs_val **)

let abs_eval_binop_i64 op l1 h1 l2 h2 =
  match op with
  | BAdd -> AVI64 ((Zarith_shim.z_add l1 l2), (Zarith_shim.z_add h1 h2))
  | BSub -> AVI64 ((Zarith_shim.z_sub l1 h2), (Zarith_shim.z_sub h1 l2))
  | BMul ->
    let p1 = Zarith_shim.z_mul l1 l2 in
    let p2 = Zarith_shim.z_mul l1 h2 in
    let p3 = Zarith_shim.z_mul h1 l2 in
    let p4 = Zarith_shim.z_mul h1 h2 in
    AVI64
    ((Zarith_shim.z_min (Zarith_shim.z_min p1 p2) (Zarith_shim.z_min p3 p4)),
    (Zarith_shim.z_max (Zarith_shim.z_max p1 p2) (Zarith_shim.z_max p3 p4)))
  | BDiv ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVI64
           ((Zarith_shim.z_min (Zarith_shim.z_quot l1 l2)
              (Zarith_shim.z_quot l1 h2)),
           (Zarith_shim.z_max (Zarith_shim.z_quot h1 l2)
             (Zarith_shim.z_quot h1 h2)))
    else AVTop
  | BMod ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVI64 ((Zarith_shim.z_opp (Zarith_shim.z_sub h2 Zarith_shim.z_one)),
           (Zarith_shim.z_sub h2 Zarith_shim.z_one))
    else AVTop
  | BAnd ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVI64 (Zarith_shim.z_zero, (Zarith_shim.z_min h1 h2))
    else if Zarith_shim.z_leb Zarith_shim.z_zero l2
         then AVI64 (Zarith_shim.z_zero, h2)
         else if Zarith_shim.z_leb Zarith_shim.z_zero l1
              then AVI64 (Zarith_shim.z_zero, h1)
              else AVI64 (i64_min, i64_max)
  | BOr ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVI64 (Zarith_shim.z_zero,
           (Zarith_shim.z_min i64_max
             (Zarith_shim.z_add
               (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
                 Zarith_shim.z_one))
               Zarith_shim.z_one)))
    else AVI64 (i64_min, i64_max)
  | BXor ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
         (Zarith_shim.z_leb Zarith_shim.z_zero l2)
    then AVI64 (Zarith_shim.z_zero,
           (Zarith_shim.z_min i64_max
             (Zarith_shim.z_add
               (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
                 Zarith_shim.z_one))
               Zarith_shim.z_one)))
    else AVI64 (i64_min, i64_max)
  | BShl ->
    if (&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
           (Zarith_shim.z_leb Zarith_shim.z_zero l2))
         (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           Zarith_shim.z_one))))))
    then AVI64 ((Zarith_shim.z_shiftl l1 l2), (Zarith_shim.z_shiftl h1 h2))
    else AVTop
  | BShr ->
    if (&&)
         ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
           (Zarith_shim.z_leb Zarith_shim.z_zero l2))
         (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))
    then AVI64 ((Zarith_shim.z_shiftr l1 h2), (Zarith_shim.z_shiftr h1 l2))
    else AVTop
  | _ -> AVInt (Zarith_shim.z_zero, Zarith_shim.z_one)

(** val abs_eval_binop_u64 :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> abs_val **)

let abs_eval_binop_u64 op l1 h1 l2 h2 =
  match op with
  | BAdd ->
    if Zarith_shim.z_leb (Zarith_shim.z_add h1 h2) u64_max
    then AVU64 ((Zarith_shim.z_add l1 l2), (Zarith_shim.z_add h1 h2))
    else AVU64 (Zarith_shim.z_zero, u64_max)
  | BSub ->
    if Zarith_shim.z_leb h2 l1
    then AVU64 ((Zarith_shim.z_sub l1 h2), (Zarith_shim.z_sub h1 l2))
    else AVU64 (Zarith_shim.z_zero, u64_max)
  | BMul ->
    if Zarith_shim.z_leb (Zarith_shim.z_mul h1 h2) u64_max
    then AVU64 ((Zarith_shim.z_mul l1 l2), (Zarith_shim.z_mul h1 h2))
    else AVU64 (Zarith_shim.z_zero, u64_max)
  | BDiv ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVU64 ((Zarith_shim.z_fdiv l1 h2), (Zarith_shim.z_fdiv h1 l2))
    else AVU64 (Zarith_shim.z_zero, u64_max)
  | BMod ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero l2
    then AVU64 (Zarith_shim.z_zero,
           (Zarith_shim.z_min h1 (Zarith_shim.z_sub h2 Zarith_shim.z_one)))
    else AVU64 (Zarith_shim.z_zero, u64_max)
  | BAnd -> AVU64 (Zarith_shim.z_zero, (Zarith_shim.z_min h1 h2))
  | BOr ->
    AVU64 (Zarith_shim.z_zero,
      (Zarith_shim.z_min u64_max
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
            Zarith_shim.z_one))
          Zarith_shim.z_one)))
  | BXor ->
    AVU64 (Zarith_shim.z_zero,
      (Zarith_shim.z_min u64_max
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_max h1 h2) (Zarith_shim.z_2p
            Zarith_shim.z_one))
          Zarith_shim.z_one)))
  | BShl ->
    if Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))
    then if Zarith_shim.z_leb (Zarith_shim.z_shiftl h1 h2) u64_max
         then AVU64 ((Zarith_shim.z_shiftl l1 l2),
                (Zarith_shim.z_shiftl h1 h2))
         else AVU64 (Zarith_shim.z_zero, u64_max)
    else AVTop
  | BShr ->
    if Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))
    then AVU64 ((Zarith_shim.z_shiftr l1 h2), (Zarith_shim.z_shiftr h1 l2))
    else AVTop
  | _ -> AVInt (Zarith_shim.z_zero, Zarith_shim.z_one)

(** val abs_eval_ptr_arith :
    bbinop -> Zarith_shim.z -> abs_val -> abs_val -> abs_val **)

let abs_eval_ptr_arith op esz vp vi =
  let idx_opt =
    match vi with
    | AVBot -> None
    | AVInt (l2, h2) ->
      if Zarith_shim.z_leb l2 h2 then Some (l2, h2) else None
    | AVUInt (l2, h2) ->
      if (&&)
           ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l2)
             (Zarith_shim.z_leb l2 h2))
           (Zarith_shim.z_leb h2 u32_max)
      then Some (l2, h2)
      else None
    | AVI64 (l2, h2) ->
      if Zarith_shim.z_leb l2 h2 then Some (l2, h2) else None
    | AVU64 (l2, h2) ->
      if (&&)
           ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l2)
             (Zarith_shim.z_leb l2 h2))
           (Zarith_shim.z_leb h2 u64_max)
      then Some (l2, h2)
      else None
    | _ -> None
  in
  (match vp with
   | AVBot -> AVBot
   | AVPtr (b, ol, oh, sz) ->
     (match vi with
      | AVBot -> AVBot
      | _ ->
        (match idx_opt with
         | Some p ->
           let (l2, h2) = p in
           if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero esz)
                (Zarith_shim.z_leb ol oh)
           then (match op with
                 | BAdd ->
                   AVPtr (b,
                     (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)),
                     (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)), sz)
                 | BSub ->
                   AVPtr (b,
                     (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)),
                     (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)), sz)
                 | _ -> AVTop)
           else AVTop
         | None -> AVTop))
   | AVPtrBound (ol, oh, rem, al) ->
     (match vi with
      | AVBot -> AVBot
      | _ ->
        (match idx_opt with
         | Some p ->
           let (l2, h2) = p in
           if (&&)
                ((&&)
                  ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero esz)
                    (Zarith_shim.z_leb Zarith_shim.z_zero ol))
                  (Zarith_shim.z_leb ol oh))
                (Zarith_shim.z_ltb Zarith_shim.z_zero al)
           then let al' =
                  if Zarith_shim.z_eqb (Zarith_shim.z_fmod esz al)
                       Zarith_shim.z_zero
                  then al
                  else Zarith_shim.z_one
                in
                (match op with
                 | BAdd ->
                   if (&&)
                        (Zarith_shim.z_leb Zarith_shim.z_zero
                          (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                        (Zarith_shim.z_leb (Zarith_shim.z_mul h2 esz) rem)
                   then AVPtrBound
                          ((Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)),
                          (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)),
                          (Zarith_shim.z_sub rem (Zarith_shim.z_mul h2 esz)),
                          al')
                   else AVTop
                 | BSub ->
                   if (&&)
                        (Zarith_shim.z_leb Zarith_shim.z_zero
                          (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                        (Zarith_shim.z_leb
                          (Zarith_shim.z_opp (Zarith_shim.z_mul l2 esz)) rem)
                   then AVPtrBound
                          ((Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)),
                          (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)),
                          (Zarith_shim.z_add rem (Zarith_shim.z_mul l2 esz)),
                          al')
                   else AVTop
                 | _ -> AVTop)
           else AVTop
         | None -> AVTop))
   | _ -> (match vi with
           | AVBot -> AVBot
           | _ -> AVTop))

(** val abs_eval_binop : bbinop -> abs_val -> abs_val -> abs_val **)

let abs_eval_binop op v1 v2 =
  match v1 with
  | AVBot -> AVBot
  | AVInt (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVInt (l2, h2) ->
       if (&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 h2)
       then abs_eval_binop_itv op l1 h1 l2 h2
       else AVTop
     | _ -> AVTop)
  | AVUInt (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVUInt (l2, h2) ->
       if (&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                    (Zarith_shim.z_leb l1 h1))
                  (Zarith_shim.z_leb h1 u32_max))
                (Zarith_shim.z_leb Zarith_shim.z_zero l2))
              (Zarith_shim.z_leb l2 h2))
            (Zarith_shim.z_leb h2 u32_max)
       then abs_eval_binop_u32 op l1 h1 l2 h2
       else AVTop
     | _ -> AVTop)
  | AVI64 (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVI64 (l2, h2) ->
       if (&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 h2)
       then abs_eval_binop_i64 op l1 h1 l2 h2
       else AVTop
     | _ -> AVTop)
  | AVU64 (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVU64 (l2, h2) ->
       if (&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                    (Zarith_shim.z_leb l1 h1))
                  (Zarith_shim.z_leb h1 u64_max))
                (Zarith_shim.z_leb Zarith_shim.z_zero l2))
              (Zarith_shim.z_leb l2 h2))
            (Zarith_shim.z_leb h2 u64_max)
       then abs_eval_binop_u64 op l1 h1 l2 h2
       else AVTop
     | _ -> AVTop)
  | AVTop -> (match v2 with
              | AVBot -> AVBot
              | _ -> AVTop)
  | _ ->
    (match v2 with
     | AVBot -> AVBot
     | _ -> abs_eval_ptr_arith op Zarith_shim.z_one v1 v2)

(** val abs_eval_cast : btype -> btype -> abs_val -> abs_val **)

let abs_eval_cast src_ty dst_ty v = match v with
| AVBot -> AVBot
| AVInt (_, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVUInt (_, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVI64 (_, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVU64 (_, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVPtr (_, _, _, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVPtrBound (_, _, _, _) ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)
| AVTop ->
  let rng_opt =
    match src_ty with
    | BTvoid -> None
    | BTint (_, sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVBot -> None
               | AVInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i32_min lo))
                      (Zarith_shim.z_leb hi i32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVUInt (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u32_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | BTlong (sg, vol) ->
      (match sg with
       | BSigned ->
         if vol
         then None
         else (match v with
               | AVI64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb lo hi)
                        (Zarith_shim.z_leb i64_min lo))
                      (Zarith_shim.z_leb hi i64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None)
       | BUnsigned ->
         if vol
         then None
         else (match v with
               | AVU64 (lo, hi) ->
                 if (&&)
                      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                        (Zarith_shim.z_leb lo hi))
                      (Zarith_shim.z_leb hi u64_max)
                 then Some (lo, hi)
                 else None
               | _ -> None))
    | _ -> None
  in
  (match rng_opt with
   | Some p ->
     let (lo, hi) = p in
     (match int_bounds_of_btype dst_ty with
      | Some p0 ->
        let (p1, dmax) = p0 in
        let (p2, dmin) = p1 in
        let (is64, is_sg) = p2 in
        (match dst_ty with
         | BTint (sz, _, vol) ->
           (match sz with
            | BIBool ->
              if vol
              then if (&&) (Zarith_shim.z_leb dmin lo)
                        (Zarith_shim.z_leb hi dmax)
                   then if is64
                        then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                        else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
                   else if negb is_sg
                        then if is64
                             then AVU64 (Zarith_shim.z_zero, dmax)
                             else AVUInt (Zarith_shim.z_zero, dmax)
                        else AVTop
              else if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                   then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                   else if (||) (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_ltb hi Zarith_shim.z_zero)
                        then AVUInt (Zarith_shim.z_one, Zarith_shim.z_one)
                        else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one)
            | _ ->
              if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
              then if is64
                   then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                   else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
              else if negb is_sg
                   then if is64
                        then AVU64 (Zarith_shim.z_zero, dmax)
                        else AVUInt (Zarith_shim.z_zero, dmax)
                   else AVTop)
         | _ ->
           if (&&) (Zarith_shim.z_leb dmin lo) (Zarith_shim.z_leb hi dmax)
           then if is64
                then if is_sg then AVI64 (lo, hi) else AVU64 (lo, hi)
                else if is_sg then AVInt (lo, hi) else AVUInt (lo, hi)
           else if negb is_sg
                then if is64
                     then AVU64 (Zarith_shim.z_zero, dmax)
                     else AVUInt (Zarith_shim.z_zero, dmax)
                else AVTop)
      | None -> AVTop)
   | None -> AVTop)

(** val abs_eval_expr : abs_env -> clight_expr -> abs_val **)

let rec abs_eval_expr ae = function
| KEConstInt (v, ty) ->
  (match ty with
   | BTint (sz, sg, vol) ->
     (match sz with
      | BI8 ->
        (match sg with
         | BSigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb i8_min v)
                     (Zarith_shim.z_leb v i8_max)
                then AVInt (v, v)
                else AVTop
         | BUnsigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                     (Zarith_shim.z_leb v u8_max)
                then AVUInt (v, v)
                else AVTop)
      | BI16 ->
        (match sg with
         | BSigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb i16_min v)
                     (Zarith_shim.z_leb v i16_max)
                then AVInt (v, v)
                else AVTop
         | BUnsigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                     (Zarith_shim.z_leb v u16_max)
                then AVUInt (v, v)
                else AVTop)
      | BI32 ->
        (match sg with
         | BSigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb i32_min v)
                     (Zarith_shim.z_leb v i32_max)
                then AVInt (v, v)
                else AVTop
         | BUnsigned ->
           if vol
           then AVTop
           else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                     (Zarith_shim.z_leb v u32_max)
                then AVUInt (v, v)
                else AVTop)
      | BIBool ->
        if vol
        then AVTop
        else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                  (Zarith_shim.z_leb v Zarith_shim.z_one)
             then AVUInt (v, v)
             else AVTop)
   | _ -> AVTop)
| KEConstLong (v, ty) ->
  (match ty with
   | BTlong (sg, vol) ->
     (match sg with
      | BSigned ->
        if vol
        then AVTop
        else if (&&) (Zarith_shim.z_leb i64_min v)
                  (Zarith_shim.z_leb v i64_max)
             then AVI64 (v, v)
             else AVTop
      | BUnsigned ->
        if vol
        then AVTop
        else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                  (Zarith_shim.z_leb v u64_max)
             then AVU64 (v, v)
             else AVTop)
   | _ -> AVTop)
| KETemp (tid, ty) ->
  (match ty with
   | BTint (_, _, vol) ->
     if vol
     then AVTop
     else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
          then ae_get ae tid
          else AVTop
   | BTlong (_, vol) ->
     if vol
     then AVTop
     else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
          then ae_get ae tid
          else AVTop
   | BTpointer (_, vol) ->
     if vol
     then AVTop
     else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
          then ae_get ae tid
          else AVTop
   | _ -> AVTop)
| KEUnop (op, a, ty) ->
  (match op with
   | BNotbool ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then AVTop
              else (match abs_eval_expr ae a with
                    | AVBot -> AVBot
                    | AVPtr (_, _, _, _) -> AVTop
                    | AVPtrBound (_, _, _, _) -> AVTop
                    | AVTop -> AVTop
                    | _ -> AVInt (Zarith_shim.z_zero, Zarith_shim.z_one))
            | BUnsigned -> AVTop)
         | _ -> AVTop)
      | _ -> AVTop)
   | BNotint ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then AVTop
              else (match abs_eval_expr ae a with
                    | AVBot -> AVBot
                    | AVInt (lo, hi) ->
                      if Zarith_shim.z_leb lo hi
                      then AVInt
                             ((Zarith_shim.z_sub (Zarith_shim.z_opp hi)
                                Zarith_shim.z_one),
                             (Zarith_shim.z_sub (Zarith_shim.z_opp lo)
                               Zarith_shim.z_one))
                      else AVTop
                    | _ -> AVTop)
            | BUnsigned ->
              if vol
              then AVTop
              else (match abs_eval_expr ae a with
                    | AVBot -> AVBot
                    | AVUInt (lo, hi) ->
                      if (&&)
                           ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                             (Zarith_shim.z_leb lo hi))
                           (Zarith_shim.z_leb hi u32_max)
                      then AVUInt ((Zarith_shim.z_sub u32_max hi),
                             (Zarith_shim.z_sub u32_max lo))
                      else AVTop
                    | _ -> AVTop))
         | _ -> AVTop)
      | BTlong (sg, vol) ->
        (match sg with
         | BSigned ->
           if vol
           then AVTop
           else (match abs_eval_expr ae a with
                 | AVBot -> AVBot
                 | AVI64 (lo, hi) ->
                   if Zarith_shim.z_leb lo hi
                   then AVI64
                          ((Zarith_shim.z_sub (Zarith_shim.z_opp hi)
                             Zarith_shim.z_one),
                          (Zarith_shim.z_sub (Zarith_shim.z_opp lo)
                            Zarith_shim.z_one))
                   else AVTop
                 | _ -> AVTop)
         | BUnsigned ->
           if vol
           then AVTop
           else (match abs_eval_expr ae a with
                 | AVBot -> AVBot
                 | AVU64 (lo, hi) ->
                   if (&&)
                        ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero lo)
                          (Zarith_shim.z_leb lo hi))
                        (Zarith_shim.z_leb hi u64_max)
                   then AVU64 ((Zarith_shim.z_sub u64_max hi),
                          (Zarith_shim.z_sub u64_max lo))
                   else AVTop
                 | _ -> AVTop))
      | _ -> AVTop)
   | BNeg ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then AVTop
              else (match abs_eval_expr ae a with
                    | AVBot -> AVBot
                    | AVInt (lo, hi) ->
                      if Zarith_shim.z_leb lo hi
                      then AVInt ((Zarith_shim.z_opp hi),
                             (Zarith_shim.z_opp lo))
                      else AVTop
                    | _ -> AVTop)
            | BUnsigned ->
              if vol
              then AVTop
              else (match abs_eval_expr ae a with
                    | AVBot -> AVBot
                    | AVUInt (lo, hi) ->
                      if (&&) (Zarith_shim.z_eqb lo Zarith_shim.z_zero)
                           (Zarith_shim.z_eqb hi Zarith_shim.z_zero)
                      then AVUInt (Zarith_shim.z_zero, Zarith_shim.z_zero)
                      else if (&&)
                                ((&&)
                                  (Zarith_shim.z_ltb Zarith_shim.z_zero lo)
                                  (Zarith_shim.z_leb lo hi))
                                (Zarith_shim.z_leb hi u32_max)
                           then AVUInt
                                  ((Zarith_shim.z_sub
                                     (Zarith_shim.z_add u32_max
                                       Zarith_shim.z_one)
                                     hi),
                                  (Zarith_shim.z_sub
                                    (Zarith_shim.z_add u32_max
                                      Zarith_shim.z_one)
                                    lo))
                           else AVUInt (Zarith_shim.z_zero, u32_max)
                    | _ -> AVTop))
         | _ -> AVTop)
      | BTlong (sg, vol) ->
        (match sg with
         | BSigned ->
           if vol
           then AVTop
           else (match abs_eval_expr ae a with
                 | AVBot -> AVBot
                 | AVI64 (lo, hi) ->
                   if Zarith_shim.z_leb lo hi
                   then AVI64 ((Zarith_shim.z_opp hi), (Zarith_shim.z_opp lo))
                   else AVTop
                 | _ -> AVTop)
         | BUnsigned ->
           if vol
           then AVTop
           else (match abs_eval_expr ae a with
                 | AVBot -> AVBot
                 | AVU64 (_, _) -> AVU64 (Zarith_shim.z_zero, u64_max)
                 | _ -> AVTop))
      | _ -> AVTop)
   | BAbsfloat -> AVTop)
| KEBinop (op, a, b, ty) ->
  (match ty with
   | BTint (sz, _, vol) ->
     (match sz with
      | BI32 ->
        if vol
        then AVTop
        else abs_eval_binop op (abs_eval_expr ae a) (abs_eval_expr ae b)
      | _ -> AVTop)
   | BTlong (_, vol) ->
     if vol
     then AVTop
     else abs_eval_binop op (abs_eval_expr ae a) (abs_eval_expr ae b)
   | BTpointer (et, vol) ->
     if vol
     then AVTop
     else let esz = btype_elem_size et in
          if Zarith_shim.z_ltb Zarith_shim.z_zero esz
          then abs_eval_ptr_arith op esz (abs_eval_expr ae a)
                 (abs_eval_expr ae b)
          else AVTop
   | _ -> AVTop)
| KECast (a, dst_ty) ->
  abs_eval_cast (clight_typeof a) dst_ty (abs_eval_expr ae a)
| _ -> AVTop

(** val abs_binop_ub_free_i32s :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let abs_binop_ub_free_i32s op l1 h1 l2 h2 =
  if negb
       ((&&)
         ((&&)
           ((&&)
             ((&&) ((&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 h2))
               (Zarith_shim.z_leb i32_min l1))
             (Zarith_shim.z_leb h1 i32_max))
           (Zarith_shim.z_leb i32_min l2))
         (Zarith_shim.z_leb h2 i32_max))
  then false
  else (match op with
        | BAdd ->
          (&&) (Zarith_shim.z_leb i32_min (Zarith_shim.z_add l1 l2))
            (Zarith_shim.z_leb (Zarith_shim.z_add h1 h2) i32_max)
        | BSub ->
          (&&) (Zarith_shim.z_leb i32_min (Zarith_shim.z_sub l1 h2))
            (Zarith_shim.z_leb (Zarith_shim.z_sub h1 l2) i32_max)
        | BMul -> av_is_i32_safe (abs_eval_binop_itv BMul l1 h1 l2 h2)
        | BDiv ->
          (&&)
            ((||) (Zarith_shim.z_ltb Zarith_shim.z_zero l2)
              (Zarith_shim.z_ltb h2 Zarith_shim.z_zero))
            (negb
              ((&&)
                ((&&) (Zarith_shim.z_leb l1 i32_min)
                  (Zarith_shim.z_leb (Zarith_shim.z_opp Zarith_shim.z_one) h2))
                (Zarith_shim.z_leb l2 (Zarith_shim.z_opp Zarith_shim.z_one))))
        | BMod ->
          (&&)
            ((||) (Zarith_shim.z_ltb Zarith_shim.z_zero l2)
              (Zarith_shim.z_ltb h2 Zarith_shim.z_zero))
            (negb
              ((&&)
                ((&&) (Zarith_shim.z_leb l1 i32_min)
                  (Zarith_shim.z_leb (Zarith_shim.z_opp Zarith_shim.z_one) h2))
                (Zarith_shim.z_leb l2 (Zarith_shim.z_opp Zarith_shim.z_one))))
        | BShl ->
          (&&)
            ((&&)
              ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                (Zarith_shim.z_leb Zarith_shim.z_zero l2))
              (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
            (Zarith_shim.z_leb (Zarith_shim.z_shiftl h1 h2) i32_max)
        | BShr ->
          (&&)
            ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
              (Zarith_shim.z_leb Zarith_shim.z_zero l2))
            (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one))))))
        | _ -> true)

(** val abs_binop_ub_free_u32 :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let abs_binop_ub_free_u32 op l1 h1 l2 h2 =
  if negb
       ((&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                 (Zarith_shim.z_leb l1 h1))
               (Zarith_shim.z_leb h1 u32_max))
             (Zarith_shim.z_leb Zarith_shim.z_zero l2))
           (Zarith_shim.z_leb l2 h2))
         (Zarith_shim.z_leb h2 u32_max))
  then false
  else (match op with
        | BDiv -> Zarith_shim.z_ltb Zarith_shim.z_zero l2
        | BMod -> Zarith_shim.z_ltb Zarith_shim.z_zero l2
        | BShl ->
          Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))
        | BShr ->
          Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))
        | _ -> true)

(** val abs_binop_ub_free_i64s :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let abs_binop_ub_free_i64s op l1 h1 l2 h2 =
  if negb
       ((&&)
         ((&&)
           ((&&)
             ((&&) ((&&) (Zarith_shim.z_leb l1 h1) (Zarith_shim.z_leb l2 h2))
               (Zarith_shim.z_leb i64_min l1))
             (Zarith_shim.z_leb h1 i64_max))
           (Zarith_shim.z_leb i64_min l2))
         (Zarith_shim.z_leb h2 i64_max))
  then false
  else (match op with
        | BAdd ->
          (&&) (Zarith_shim.z_leb i64_min (Zarith_shim.z_add l1 l2))
            (Zarith_shim.z_leb (Zarith_shim.z_add h1 h2) i64_max)
        | BSub ->
          (&&) (Zarith_shim.z_leb i64_min (Zarith_shim.z_sub l1 h2))
            (Zarith_shim.z_leb (Zarith_shim.z_sub h1 l2) i64_max)
        | BMul -> av_is_i64_safe (abs_eval_binop_i64 BMul l1 h1 l2 h2)
        | BDiv ->
          (&&)
            ((||) (Zarith_shim.z_ltb Zarith_shim.z_zero l2)
              (Zarith_shim.z_ltb h2 Zarith_shim.z_zero))
            (negb
              ((&&)
                ((&&) (Zarith_shim.z_leb l1 i64_min)
                  (Zarith_shim.z_leb (Zarith_shim.z_opp Zarith_shim.z_one) h2))
                (Zarith_shim.z_leb l2 (Zarith_shim.z_opp Zarith_shim.z_one))))
        | BMod ->
          (&&)
            ((||) (Zarith_shim.z_ltb Zarith_shim.z_zero l2)
              (Zarith_shim.z_ltb h2 Zarith_shim.z_zero))
            (negb
              ((&&)
                ((&&) (Zarith_shim.z_leb l1 i64_min)
                  (Zarith_shim.z_leb (Zarith_shim.z_opp Zarith_shim.z_one) h2))
                (Zarith_shim.z_leb l2 (Zarith_shim.z_opp Zarith_shim.z_one))))
        | BShl ->
          (&&)
            ((&&)
              ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                (Zarith_shim.z_leb Zarith_shim.z_zero l2))
              (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                Zarith_shim.z_one)))))))
            (Zarith_shim.z_leb (Zarith_shim.z_shiftl h1 h2) i64_max)
        | BShr ->
          (&&)
            ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
              (Zarith_shim.z_leb Zarith_shim.z_zero l2))
            (Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))
        | _ -> true)

(** val abs_binop_ub_free_u64 :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let abs_binop_ub_free_u64 op l1 h1 l2 h2 =
  if negb
       ((&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero l1)
                 (Zarith_shim.z_leb l1 h1))
               (Zarith_shim.z_leb h1 u64_max))
             (Zarith_shim.z_leb Zarith_shim.z_zero l2))
           (Zarith_shim.z_leb l2 h2))
         (Zarith_shim.z_leb h2 u64_max))
  then false
  else (match op with
        | BDiv -> Zarith_shim.z_ltb Zarith_shim.z_zero l2
        | BMod -> Zarith_shim.z_ltb Zarith_shim.z_zero l2
        | BShl ->
          Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
        | BShr ->
          Zarith_shim.z_ltb h2 (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
        | _ -> true)

(** val abs_binop_ub_free : bbinop -> abs_val -> abs_val -> bool **)

let abs_binop_ub_free op v1 v2 =
  match v1 with
  | AVBot -> true
  | AVInt (l1, h1) ->
    (match v2 with
     | AVBot -> true
     | AVInt (l2, h2) -> abs_binop_ub_free_i32s op l1 h1 l2 h2
     | _ -> false)
  | AVUInt (l1, h1) ->
    (match v2 with
     | AVBot -> true
     | AVUInt (l2, h2) -> abs_binop_ub_free_u32 op l1 h1 l2 h2
     | _ -> false)
  | AVI64 (l1, h1) ->
    (match v2 with
     | AVBot -> true
     | AVI64 (l2, h2) -> abs_binop_ub_free_i64s op l1 h1 l2 h2
     | _ -> false)
  | AVU64 (l1, h1) ->
    (match v2 with
     | AVBot -> true
     | AVU64 (l2, h2) -> abs_binop_ub_free_u64 op l1 h1 l2 h2
     | _ -> false)
  | AVPtr (_, ol, oh, sz) ->
    (match v2 with
     | AVBot -> true
     | AVInt (l2, h2) ->
       (match op with
        | BAdd ->
          (&&)
            ((&&) ((&&) (Zarith_shim.z_leb ol oh) (Zarith_shim.z_leb l2 h2))
              (Zarith_shim.z_leb Zarith_shim.z_zero (Zarith_shim.z_add ol l2)))
            (Zarith_shim.z_leb (Zarith_shim.z_add oh h2) sz)
        | BSub ->
          (&&)
            ((&&) ((&&) (Zarith_shim.z_leb ol oh) (Zarith_shim.z_leb l2 h2))
              (Zarith_shim.z_leb Zarith_shim.z_zero (Zarith_shim.z_sub ol h2)))
            (Zarith_shim.z_leb (Zarith_shim.z_sub oh l2) sz)
        | _ -> false)
     | _ -> false)
  | _ -> (match v2 with
          | AVBot -> true
          | _ -> false)

(** val abs_ptr_arith_ub_free :
    bbinop -> Zarith_shim.z -> abs_val -> abs_val -> bool **)

let abs_ptr_arith_ub_free op esz vp vi =
  if negb (Zarith_shim.z_ltb Zarith_shim.z_zero esz)
  then false
  else (match vp with
        | AVBot -> true
        | AVPtr (_, ol, oh, sz) ->
          (match vi with
           | AVBot -> true
           | AVInt (l2, h2) ->
             (&&) ((&&) (Zarith_shim.z_leb ol oh) (Zarith_shim.z_leb l2 h2))
               (match op with
                | BAdd ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)) sz)
                | BSub ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)) sz)
                | _ -> false)
           | AVUInt (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&) (Zarith_shim.z_leb ol oh)
                     (Zarith_shim.z_leb Zarith_shim.z_zero l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 u32_max))
               (match op with
                | BAdd ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)) sz)
                | BSub ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)) sz)
                | _ -> false)
           | AVI64 (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&) (Zarith_shim.z_leb ol oh)
                     (Zarith_shim.z_leb i64_min l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 i64_max))
               (match op with
                | BAdd ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)) sz)
                | BSub ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)) sz)
                | _ -> false)
           | AVU64 (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&) (Zarith_shim.z_leb ol oh)
                     (Zarith_shim.z_leb Zarith_shim.z_zero l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 u64_max))
               (match op with
                | BAdd ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz)) sz)
                | BSub ->
                  (&&)
                    (Zarith_shim.z_leb Zarith_shim.z_zero
                      (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz)) sz)
                | _ -> false)
           | _ -> false)
        | AVPtrBound (ol, oh, rem, al) ->
          (match vi with
           | AVBot -> true
           | AVInt (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero ol)
                     (Zarith_shim.z_leb ol oh))
                   (Zarith_shim.z_ltb Zarith_shim.z_zero al))
                 (Zarith_shim.z_leb l2 h2))
               (match op with
                | BAdd ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                      (Zarith_shim.z_leb (Zarith_shim.z_mul h2 esz) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz))
                      u64_max)
                | BSub ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                      (Zarith_shim.z_leb
                        (Zarith_shim.z_opp (Zarith_shim.z_mul l2 esz)) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz))
                      u64_max)
                | _ -> false)
           | AVUInt (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&)
                     ((&&)
                       ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero ol)
                         (Zarith_shim.z_leb ol oh))
                       (Zarith_shim.z_ltb Zarith_shim.z_zero al))
                     (Zarith_shim.z_leb Zarith_shim.z_zero l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 u32_max))
               (match op with
                | BAdd ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                      (Zarith_shim.z_leb (Zarith_shim.z_mul h2 esz) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz))
                      u64_max)
                | BSub ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                      (Zarith_shim.z_leb
                        (Zarith_shim.z_opp (Zarith_shim.z_mul l2 esz)) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz))
                      u64_max)
                | _ -> false)
           | AVI64 (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&)
                     ((&&)
                       ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero ol)
                         (Zarith_shim.z_leb ol oh))
                       (Zarith_shim.z_ltb Zarith_shim.z_zero al))
                     (Zarith_shim.z_leb i64_min l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 i64_max))
               (match op with
                | BAdd ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                      (Zarith_shim.z_leb (Zarith_shim.z_mul h2 esz) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz))
                      u64_max)
                | BSub ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                      (Zarith_shim.z_leb
                        (Zarith_shim.z_opp (Zarith_shim.z_mul l2 esz)) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz))
                      u64_max)
                | _ -> false)
           | AVU64 (l2, h2) ->
             (&&)
               ((&&)
                 ((&&)
                   ((&&)
                     ((&&)
                       ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero ol)
                         (Zarith_shim.z_leb ol oh))
                       (Zarith_shim.z_ltb Zarith_shim.z_zero al))
                     (Zarith_shim.z_leb Zarith_shim.z_zero l2))
                   (Zarith_shim.z_leb l2 h2))
                 (Zarith_shim.z_leb h2 u64_max))
               (match op with
                | BAdd ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_add ol (Zarith_shim.z_mul l2 esz)))
                      (Zarith_shim.z_leb (Zarith_shim.z_mul h2 esz) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_add oh (Zarith_shim.z_mul h2 esz))
                      u64_max)
                | BSub ->
                  (&&)
                    ((&&)
                      (Zarith_shim.z_leb Zarith_shim.z_zero
                        (Zarith_shim.z_sub ol (Zarith_shim.z_mul h2 esz)))
                      (Zarith_shim.z_leb
                        (Zarith_shim.z_opp (Zarith_shim.z_mul l2 esz)) rem))
                    (Zarith_shim.z_leb
                      (Zarith_shim.z_sub oh (Zarith_shim.z_mul l2 esz))
                      u64_max)
                | _ -> false)
           | _ -> false)
        | _ -> (match vi with
                | AVBot -> true
                | _ -> false))

(** val abs_ptr_deref_safe : abs_val -> Zarith_shim.z -> bool **)

let abs_ptr_deref_safe av elem_size =
  match av with
  | AVBot -> true
  | AVPtr (_, ol, oh, sz) ->
    (&&)
      ((&&)
        ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_size)
          (Zarith_shim.z_leb Zarith_shim.z_zero ol))
        (Zarith_shim.z_leb ol oh))
      (Zarith_shim.z_leb (Zarith_shim.z_add oh elem_size) sz)
  | AVPtrBound (ol, oh, rem, al) ->
    (&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_size)
              (Zarith_shim.z_leb Zarith_shim.z_zero ol))
            (Zarith_shim.z_leb ol oh))
          (Zarith_shim.z_leb elem_size rem))
        (Zarith_shim.z_ltb Zarith_shim.z_zero al))
      (Zarith_shim.z_eqb (Zarith_shim.z_fmod al elem_size) Zarith_shim.z_zero)
  | _ -> false

(** val is_cmp_binop : bbinop -> bool **)

let is_cmp_binop = function
| BEq -> true
| BNe -> true
| BLt -> true
| BGt -> true
| BLe -> true
| BGe -> true
| _ -> false

(** val abs_cast_ub_free : btype -> btype -> abs_val -> bool **)

let abs_cast_ub_free src_ty dst_ty v = match v with
| AVBot -> true
| _ ->
  (match abs_eval_cast src_ty dst_ty v with
   | AVPtr (_, _, _, _) -> false
   | AVPtrBound (_, _, _, _) -> false
   | AVTop -> false
   | _ -> true)

(** val abs_expr_ub_free : abs_env -> clight_expr -> bool **)

let rec abs_expr_ub_free ae = function
| KEConstInt (v, ty) ->
  (match ty with
   | BTint (sz, sg, vol) ->
     (match sz with
      | BI8 ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb i8_min v) (Zarith_shim.z_leb v i8_max)
         | BUnsigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                  (Zarith_shim.z_leb v u8_max))
      | BI16 ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb i16_min v)
                  (Zarith_shim.z_leb v i16_max)
         | BUnsigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                  (Zarith_shim.z_leb v u16_max))
      | BI32 ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb i32_min v)
                  (Zarith_shim.z_leb v i32_max)
         | BUnsigned ->
           if vol
           then false
           else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
                  (Zarith_shim.z_leb v u32_max))
      | BIBool ->
        if vol
        then false
        else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
               (Zarith_shim.z_leb v Zarith_shim.z_one))
   | _ -> false)
| KEConstLong (v, ty) ->
  (match ty with
   | BTlong (sg, vol) ->
     (match sg with
      | BSigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_leb i64_min v) (Zarith_shim.z_leb v i64_max)
      | BUnsigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_leb Zarith_shim.z_zero v)
               (Zarith_shim.z_leb v u64_max))
   | _ -> false)
| KETemp (tid, ty) ->
  (match ty with
   | BTint (_, sg, vol) ->
     (match sg with
      | BSigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_gtb tid Zarith_shim.z_zero)
               (av_is_i32_safe (ae_get ae tid))
      | BUnsigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_gtb tid Zarith_shim.z_zero)
               (av_is_u32_safe (ae_get ae tid)))
   | BTlong (sg, vol) ->
     (match sg with
      | BSigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_gtb tid Zarith_shim.z_zero)
               (av_is_i64_safe (ae_get ae tid))
      | BUnsigned ->
        if vol
        then false
        else (&&) (Zarith_shim.z_gtb tid Zarith_shim.z_zero)
               (av_is_u64_safe (ae_get ae tid)))
   | BTpointer (_, vol) ->
     if vol
     then false
     else (&&) (Zarith_shim.z_gtb tid Zarith_shim.z_zero)
            (match ae_get ae tid with
             | AVBot -> true
             | AVPtr (_, _, _, _) -> true
             | AVPtrBound (_, _, _, _) -> true
             | _ -> false)
   | _ -> false)
| KEUnop (op, a, ty) ->
  (match op with
   | BNotbool ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then false
              else (&&) (abs_expr_ub_free ae a)
                     (match clight_typeof a with
                      | BTint (_, sg0, vol0) ->
                        (match sg0 with
                         | BSigned ->
                           if vol0
                           then false
                           else av_is_i32_safe (abs_eval_expr ae a)
                         | BUnsigned ->
                           if vol0
                           then false
                           else av_is_u32_safe (abs_eval_expr ae a))
                      | BTlong (sg0, vol0) ->
                        (match sg0 with
                         | BSigned ->
                           if vol0
                           then false
                           else av_is_i64_safe (abs_eval_expr ae a)
                         | BUnsigned ->
                           if vol0
                           then false
                           else av_is_u64_safe (abs_eval_expr ae a))
                      | _ -> false)
            | BUnsigned -> false)
         | _ -> false)
      | _ -> false)
   | BNotint ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then false
              else (&&)
                     ((&&)
                       (btype_eqb (clight_typeof a) (BTint (BI32, BSigned,
                         false)))
                       (abs_expr_ub_free ae a))
                     (av_is_i32_safe (abs_eval_expr ae a))
            | BUnsigned ->
              if vol
              then false
              else (&&)
                     ((&&)
                       (btype_eqb (clight_typeof a) (BTint (BI32, BUnsigned,
                         false)))
                       (abs_expr_ub_free ae a))
                     (av_is_u32_safe (abs_eval_expr ae a)))
         | _ -> false)
      | BTlong (sg, vol) ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else (&&)
                  ((&&)
                    (btype_eqb (clight_typeof a) (BTlong (BSigned, false)))
                    (abs_expr_ub_free ae a))
                  (av_is_i64_safe (abs_eval_expr ae a))
         | BUnsigned ->
           if vol
           then false
           else (&&)
                  ((&&)
                    (btype_eqb (clight_typeof a) (BTlong (BUnsigned, false)))
                    (abs_expr_ub_free ae a))
                  (av_is_u64_safe (abs_eval_expr ae a)))
      | _ -> false)
   | BNeg ->
     (match ty with
      | BTint (sz, sg, vol) ->
        (match sz with
         | BI32 ->
           (match sg with
            | BSigned ->
              if vol
              then false
              else (&&)
                     ((&&)
                       (btype_eqb (clight_typeof a) (BTint (BI32, BSigned,
                         false)))
                       (abs_expr_ub_free ae a))
                     (match abs_eval_expr ae a with
                      | AVBot -> true
                      | AVInt (lo, hi) ->
                        (&&)
                          ((&&) (Zarith_shim.z_leb lo hi)
                            (Zarith_shim.z_ltb i32_min lo))
                          (Zarith_shim.z_leb hi i32_max)
                      | _ -> false)
            | BUnsigned ->
              if vol
              then false
              else (&&)
                     ((&&)
                       (btype_eqb (clight_typeof a) (BTint (BI32, BUnsigned,
                         false)))
                       (abs_expr_ub_free ae a))
                     (av_is_u32_safe (abs_eval_expr ae a)))
         | _ -> false)
      | BTlong (sg, vol) ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else (&&)
                  ((&&)
                    (btype_eqb (clight_typeof a) (BTlong (BSigned, false)))
                    (abs_expr_ub_free ae a))
                  (match abs_eval_expr ae a with
                   | AVBot -> true
                   | AVI64 (lo, hi) ->
                     (&&)
                       ((&&) (Zarith_shim.z_leb lo hi)
                         (Zarith_shim.z_ltb i64_min lo))
                       (Zarith_shim.z_leb hi i64_max)
                   | _ -> false)
         | BUnsigned ->
           if vol
           then false
           else (&&)
                  ((&&)
                    (btype_eqb (clight_typeof a) (BTlong (BUnsigned, false)))
                    (abs_expr_ub_free ae a))
                  (av_is_u64_safe (abs_eval_expr ae a)))
      | _ -> false)
   | BAbsfloat -> false)
| KEBinop (op, a, b, ty) ->
  (match ty with
   | BTint (sz, sg, vol) ->
     (match sz with
      | BI32 ->
        (match sg with
         | BSigned ->
           if vol
           then false
           else if is_cmp_binop op
                then (&&)
                       ((&&)
                         ((&&) (abs_expr_ub_free ae a)
                           (abs_expr_ub_free ae b))
                         (btype_eqb (clight_typeof a) (clight_typeof b)))
                       (match clight_typeof a with
                        | BTint (sz0, _, vol0) ->
                          (match sz0 with
                           | BI32 ->
                             if vol0
                             then false
                             else abs_binop_ub_free op (abs_eval_expr ae a)
                                    (abs_eval_expr ae b)
                           | _ -> false)
                        | BTlong (_, vol0) ->
                          if vol0
                          then false
                          else abs_binop_ub_free op (abs_eval_expr ae a)
                                 (abs_eval_expr ae b)
                        | _ -> false)
                else (&&)
                       ((&&)
                         ((&&)
                           ((&&)
                             (btype_eqb (clight_typeof a) (BTint (BI32,
                               BSigned, false)))
                             (btype_eqb (clight_typeof b) (BTint (BI32,
                               BSigned, false))))
                           (abs_expr_ub_free ae a))
                         (abs_expr_ub_free ae b))
                       (abs_binop_ub_free op (abs_eval_expr ae a)
                         (abs_eval_expr ae b))
         | BUnsigned ->
           if vol
           then false
           else (&&)
                  ((&&)
                    ((&&)
                      ((&&)
                        ((&&) (negb (is_cmp_binop op))
                          (btype_eqb (clight_typeof a) (BTint (BI32,
                            BUnsigned, false))))
                        (btype_eqb (clight_typeof b) (BTint (BI32, BUnsigned,
                          false))))
                      (abs_expr_ub_free ae a))
                    (abs_expr_ub_free ae b))
                  (abs_binop_ub_free op (abs_eval_expr ae a)
                    (abs_eval_expr ae b)))
      | _ -> false)
   | BTlong (sg, vol) ->
     if vol
     then false
     else (&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&) (negb (is_cmp_binop op))
                    (btype_eqb (clight_typeof a) (BTlong (sg, false))))
                  (btype_eqb (clight_typeof b) (BTlong (sg, false))))
                (abs_expr_ub_free ae a))
              (abs_expr_ub_free ae b))
            (abs_binop_ub_free op (abs_eval_expr ae a) (abs_eval_expr ae b))
   | BTpointer (et, vol) ->
     if vol
     then false
     else (&&)
            ((&&)
              ((&&)
                ((&&) (btype_eqb (clight_typeof a) (BTpointer (et, false)))
                  ((||)
                    ((||)
                      ((||)
                        (btype_eqb (clight_typeof b) (BTint (BI32, BSigned,
                          false)))
                        (btype_eqb (clight_typeof b) (BTint (BI32, BUnsigned,
                          false))))
                      (btype_eqb (clight_typeof b) (BTlong (BSigned, false))))
                    (btype_eqb (clight_typeof b) (BTlong (BUnsigned, false)))))
                (abs_expr_ub_free ae a))
              (abs_expr_ub_free ae b))
            (abs_ptr_arith_ub_free op (btype_elem_size et)
              (abs_eval_expr ae a) (abs_eval_expr ae b))
   | _ -> false)
| KECast (a, dst_ty) ->
  (&&) (abs_expr_ub_free ae a)
    (abs_cast_ub_free (clight_typeof a) dst_ty (abs_eval_expr ae a))
| _ -> false

(** val refine_lt_true : abs_val -> Zarith_shim.z -> abs_val **)

let refine_lt_true v bound =
  match v with
  | AVInt (lo, hi) ->
    let hi' = Zarith_shim.z_min hi (Zarith_shim.z_sub bound Zarith_shim.z_one)
    in
    if Zarith_shim.z_leb lo hi' then AVInt (lo, hi') else AVBot
  | AVUInt (lo, hi) ->
    let hi' = Zarith_shim.z_min hi (Zarith_shim.z_sub bound Zarith_shim.z_one)
    in
    if Zarith_shim.z_leb lo hi' then AVUInt (lo, hi') else AVBot
  | AVI64 (lo, hi) ->
    let hi' = Zarith_shim.z_min hi (Zarith_shim.z_sub bound Zarith_shim.z_one)
    in
    if Zarith_shim.z_leb lo hi' then AVI64 (lo, hi') else AVBot
  | AVU64 (lo, hi) ->
    let hi' = Zarith_shim.z_min hi (Zarith_shim.z_sub bound Zarith_shim.z_one)
    in
    if Zarith_shim.z_leb lo hi' then AVU64 (lo, hi') else AVBot
  | _ -> v

(** val refine_lt_false : abs_val -> Zarith_shim.z -> abs_val **)

let refine_lt_false v bound =
  match v with
  | AVInt (lo, hi) ->
    let lo' = Zarith_shim.z_max lo bound in
    if Zarith_shim.z_leb lo' hi then AVInt (lo', hi) else AVBot
  | AVUInt (lo, hi) ->
    let lo' = Zarith_shim.z_max lo bound in
    if Zarith_shim.z_leb lo' hi then AVUInt (lo', hi) else AVBot
  | AVI64 (lo, hi) ->
    let lo' = Zarith_shim.z_max lo bound in
    if Zarith_shim.z_leb lo' hi then AVI64 (lo', hi) else AVBot
  | AVU64 (lo, hi) ->
    let lo' = Zarith_shim.z_max lo bound in
    if Zarith_shim.z_leb lo' hi then AVU64 (lo', hi) else AVBot
  | _ -> v

(** val negate_cmp_op : bbinop -> bbinop **)

let negate_cmp_op op = match op with
| BEq -> BNe
| BNe -> BEq
| BLt -> BGe
| BGt -> BLe
| BLe -> BGt
| BGe -> BLt
| _ -> op

(** val flip_cmp_op : bbinop -> bbinop **)

let flip_cmp_op op = match op with
| BEq -> BEq
| BNe -> BNe
| BLt -> BGt
| BGt -> BLt
| BLe -> BGe
| BGe -> BLe
| _ -> op

(** val refine_itv_cmp :
    bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> (Zarith_shim.z * Zarith_shim.z) option **)

let refine_itv_cmp op l1 h1 l2 h2 =
  match op with
  | BEq ->
    let l1' = Zarith_shim.z_max l1 l2 in
    let h1' = Zarith_shim.z_min h1 h2 in
    if Zarith_shim.z_leb l1' h1' then Some (l1', h1') else None
  | BNe ->
    if Zarith_shim.z_eqb l2 h2
    then if (&&) (Zarith_shim.z_eqb l1 l2) (Zarith_shim.z_eqb h1 l2)
         then None
         else if Zarith_shim.z_eqb l1 l2
              then Some ((Zarith_shim.z_add l1 Zarith_shim.z_one), h1)
              else if Zarith_shim.z_eqb h1 l2
                   then Some (l1, (Zarith_shim.z_sub h1 Zarith_shim.z_one))
                   else Some (l1, h1)
    else Some (l1, h1)
  | BLt ->
    let h1' = Zarith_shim.z_min h1 (Zarith_shim.z_sub h2 Zarith_shim.z_one) in
    if Zarith_shim.z_leb l1 h1' then Some (l1, h1') else None
  | BGt ->
    let l1' = Zarith_shim.z_max l1 (Zarith_shim.z_add l2 Zarith_shim.z_one) in
    if Zarith_shim.z_leb l1' h1 then Some (l1', h1) else None
  | BLe ->
    let h1' = Zarith_shim.z_min h1 h2 in
    if Zarith_shim.z_leb l1 h1' then Some (l1, h1') else None
  | BGe ->
    let l1' = Zarith_shim.z_max l1 l2 in
    if Zarith_shim.z_leb l1' h1 then Some (l1', h1) else None
  | _ -> Some (l1, h1)

(** val refine_av_cmp : bbinop -> abs_val -> abs_val -> abs_val **)

let refine_av_cmp op v1 v2 =
  match v1 with
  | AVBot -> AVBot
  | AVInt (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVInt (l2, h2) ->
       (match refine_itv_cmp op l1 h1 l2 h2 with
        | Some p -> let (l', h') = p in AVInt (l', h')
        | None -> AVBot)
     | _ -> v1)
  | AVUInt (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVUInt (l2, h2) ->
       (match refine_itv_cmp op l1 h1 l2 h2 with
        | Some p -> let (l', h') = p in AVUInt (l', h')
        | None -> AVBot)
     | _ -> v1)
  | AVI64 (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVI64 (l2, h2) ->
       (match refine_itv_cmp op l1 h1 l2 h2 with
        | Some p -> let (l', h') = p in AVI64 (l', h')
        | None -> AVBot)
     | _ -> v1)
  | AVU64 (l1, h1) ->
    (match v2 with
     | AVBot -> AVBot
     | AVU64 (l2, h2) ->
       (match refine_itv_cmp op l1 h1 l2 h2 with
        | Some p -> let (l', h') = p in AVU64 (l', h')
        | None -> AVBot)
     | _ -> v1)
  | _ -> (match v2 with
          | AVBot -> AVBot
          | _ -> v1)

(** val refine_env_cmp :
    abs_env -> bbinop -> clight_expr -> clight_expr -> abs_env **)

let refine_env_cmp ae op lhs rhs =
  let v1 = abs_eval_expr ae lhs in
  let v2 = abs_eval_expr ae rhs in
  let ae1 =
    match lhs with
    | KETemp (tid, _) ->
      if Zarith_shim.z_gtb tid Zarith_shim.z_zero
      then ae_set ae tid (refine_av_cmp op v1 v2)
      else ae
    | _ -> ae
  in
  (match rhs with
   | KETemp (tid, _) ->
     if Zarith_shim.z_gtb tid Zarith_shim.z_zero
     then ae_set ae1 tid (refine_av_cmp (flip_cmp_op op) v2 v1)
     else ae1
   | _ -> ae1)

type mem_slot_inv =
| Mk_mem_slot of Zarith_shim.z * Zarith_shim.z * btype * abs_val

(** val ms_base : mem_slot_inv -> Zarith_shim.z **)

let ms_base = function
| Mk_mem_slot (ms_base0, _, _, _) -> ms_base0

(** val ms_off : mem_slot_inv -> Zarith_shim.z **)

let ms_off = function
| Mk_mem_slot (_, ms_off0, _, _) -> ms_off0

(** val ms_ty : mem_slot_inv -> btype **)

let ms_ty = function
| Mk_mem_slot (_, _, ms_ty0, _) -> ms_ty0

(** val ms_av : mem_slot_inv -> abs_val **)

let ms_av = function
| Mk_mem_slot (_, _, _, ms_av0) -> ms_av0

type callee_summary =
| Mk_callee_summary of Zarith_shim.z * abs_val list * abs_val option * bool

(** val cs_id : callee_summary -> Zarith_shim.z **)

let cs_id = function
| Mk_callee_summary (cs_id0, _, _, _) -> cs_id0

(** val cs_arg_reqs : callee_summary -> abs_val list **)

let cs_arg_reqs = function
| Mk_callee_summary (_, cs_arg_reqs0, _, _) -> cs_arg_reqs0

(** val cs_ret_av : callee_summary -> abs_val option **)

let cs_ret_av = function
| Mk_callee_summary (_, _, cs_ret_av0, _) -> cs_ret_av0

(** val cs_preserves_slots : callee_summary -> bool **)

let cs_preserves_slots = function
| Mk_callee_summary (_, _, _, cs_preserves_slots0) -> cs_preserves_slots0

(** val is_supported_mem_btype : btype -> bool **)

let is_supported_mem_btype = function
| BTint (_, _, vol) -> if vol then false else true
| BTlong (_, vol) -> if vol then false else true
| _ -> false

(** val av_of_loaded_btype : btype -> abs_val **)

let av_of_loaded_btype = function
| BTint (sz, sg, vol) ->
  (match sz with
   | BI8 ->
     (match sg with
      | BSigned -> if vol then AVTop else AVInt (i8_min, i8_max)
      | BUnsigned ->
        if vol then AVTop else AVUInt (Zarith_shim.z_zero, u8_max))
   | BI16 ->
     (match sg with
      | BSigned -> if vol then AVTop else AVInt (i16_min, i16_max)
      | BUnsigned ->
        if vol then AVTop else AVUInt (Zarith_shim.z_zero, u16_max))
   | BI32 ->
     (match sg with
      | BSigned -> if vol then AVTop else AVInt (i32_min, i32_max)
      | BUnsigned ->
        if vol then AVTop else AVUInt (Zarith_shim.z_zero, u32_max))
   | BIBool ->
     if vol then AVTop else AVUInt (Zarith_shim.z_zero, Zarith_shim.z_one))
| BTlong (sg, vol) ->
  (match sg with
   | BSigned -> if vol then AVTop else AVI64 (i64_min, i64_max)
   | BUnsigned -> if vol then AVTop else AVU64 (Zarith_shim.z_zero, u64_max))
| _ -> AVTop

(** val abs_ptr_aligned_ok :
    abs_val -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let abs_ptr_aligned_ok av elem_size elem_align =
  match av with
  | AVBot -> true
  | AVPtr (_, ol, oh, sz) ->
    (&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_size)
              (Zarith_shim.z_ltb Zarith_shim.z_zero elem_align))
            (Zarith_shim.z_leb Zarith_shim.z_zero ol))
          (Zarith_shim.z_leb ol oh))
        (Zarith_shim.z_leb (Zarith_shim.z_add oh elem_size) sz))
      ((||) (Zarith_shim.z_eqb elem_align Zarith_shim.z_one)
        ((&&) (Zarith_shim.z_eqb ol oh)
          (Zarith_shim.z_eqb (Zarith_shim.z_fmod ol elem_align)
            Zarith_shim.z_zero)))
  | AVPtrBound (ol, oh, rem, al) ->
    (&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&)
              ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero elem_size)
                (Zarith_shim.z_ltb Zarith_shim.z_zero elem_align))
              (Zarith_shim.z_leb Zarith_shim.z_zero ol))
            (Zarith_shim.z_leb ol oh))
          (Zarith_shim.z_leb elem_size rem))
        (Zarith_shim.z_ltb Zarith_shim.z_zero al))
      (Zarith_shim.z_eqb (Zarith_shim.z_fmod al elem_align)
        Zarith_shim.z_zero)
  | _ -> false

(** val abs_ptr_expr_aligned_ok :
    abs_env -> clight_expr -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let abs_ptr_expr_aligned_ok ae ptr elem_size elem_align =
  if abs_ptr_aligned_ok (abs_eval_expr ae ptr) elem_size elem_align
  then true
  else (match ptr with
        | KEBinop (op, base, _, ty) ->
          (match ty with
           | BTpointer (et, vol) ->
             if vol
             then false
             else (&&)
                    ((&&)
                      ((&&)
                        ((&&)
                          ((&&)
                            (match op with
                             | BAdd -> true
                             | BSub -> true
                             | _ -> false)
                            (Zarith_shim.z_ltb Zarith_shim.z_zero elem_size))
                          (Zarith_shim.z_ltb Zarith_shim.z_zero elem_align))
                        (Zarith_shim.z_eqb
                          (Zarith_shim.z_fmod (btype_elem_size et) elem_align)
                          Zarith_shim.z_zero))
                      (abs_ptr_deref_safe (abs_eval_expr ae ptr) elem_size))
                    (match abs_eval_expr ae base with
                     | AVBot -> true
                     | AVPtr (_, ol0, oh0, _) ->
                       (&&) (Zarith_shim.z_eqb ol0 oh0)
                         (Zarith_shim.z_eqb
                           (Zarith_shim.z_fmod ol0 elem_align)
                           Zarith_shim.z_zero)
                     | AVPtrBound (_, _, _, al0) ->
                       (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero al0)
                         (Zarith_shim.z_eqb
                           (Zarith_shim.z_fmod al0 elem_align)
                           Zarith_shim.z_zero)
                     | _ -> false)
           | _ -> false)
        | _ -> false)

(** val lookup_mem_slot :
    mem_slot_inv list -> Zarith_shim.z -> Zarith_shim.z -> btype -> abs_val
    option **)

let rec lookup_mem_slot slots bid off ty =
  match slots with
  | [] -> None
  | s :: tl ->
    if (&&)
         ((&&) (Zarith_shim.z_eqb (ms_base s) bid)
           (Zarith_shim.z_eqb (ms_off s) off))
         (btype_eqb (ms_ty s) ty)
    then Some (ms_av s)
    else lookup_mem_slot tl bid off ty

(** val abs_load_result_av :
    mem_slot_inv list -> abs_val -> btype -> abs_val **)

let abs_load_result_av slots ptr_av elem_ty =
  match ptr_av with
  | AVBot -> AVBot
  | AVPtr (bid, ol, oh, _) ->
    if Zarith_shim.z_eqb ol oh
    then (match lookup_mem_slot slots bid ol elem_ty with
          | Some sav -> sav
          | None -> av_of_loaded_btype elem_ty)
    else av_of_loaded_btype elem_ty
  | _ -> av_of_loaded_btype elem_ty

(** val slot_preserved_by_store :
    abs_val -> abs_val -> btype -> mem_slot_inv -> bool **)

let slot_preserved_by_store ptr_av rhs_av elem_ty s =
  let esz = btype_elem_size elem_ty in
  let ssz = btype_elem_size (ms_ty s) in
  (match ptr_av with
   | AVBot -> true
   | AVPtr (bid, ol, oh, _) ->
     if negb (Zarith_shim.z_eqb bid (ms_base s))
     then true
     else if (||) (Zarith_shim.z_leb (Zarith_shim.z_add oh esz) (ms_off s))
               (Zarith_shim.z_leb (Zarith_shim.z_add (ms_off s) ssz) ol)
          then true
          else (&&)
                 ((&&)
                   ((&&)
                     ((&&) (Zarith_shim.z_eqb ol oh)
                       (Zarith_shim.z_eqb ol (ms_off s)))
                     (btype_eqb elem_ty (ms_ty s)))
                   (av_le rhs_av (ms_av s)))
                 (av_le rhs_av (av_of_loaded_btype elem_ty))
   | _ -> false)

(** val slots_preserved_by_store :
    mem_slot_inv list -> abs_val -> abs_val -> btype -> bool **)

let slots_preserved_by_store slots ptr_av rhs_av elem_ty =
  forallb __ (slot_preserved_by_store ptr_av rhs_av elem_ty) slots

(** val lookup_callee_summary :
    callee_summary list -> Zarith_shim.z -> callee_summary option **)

let rec lookup_callee_summary callees cid =
  match callees with
  | [] -> None
  | c :: tl ->
    if Zarith_shim.z_eqb (cs_id c) cid
    then Some c
    else lookup_callee_summary tl cid

type cfg_instr =
| CISkip of Zarith_shim.z
| CISet of Zarith_shim.z * clight_expr * Zarith_shim.z
| CIBranchLt of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIBranchCmp of bbinop * clight_expr * clight_expr * Zarith_shim.z
   * Zarith_shim.z
| CIBranchBool of clight_expr * Zarith_shim.z * Zarith_shim.z
| CIBoundsCheck of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CILoad of Zarith_shim.z * clight_expr * btype * Zarith_shim.z
| CIStore of clight_expr * clight_expr * btype * Zarith_shim.z
| CIAlloc of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z
| CIExternPure of clight_expr list * Zarith_shim.z
| CICall of Zarith_shim.z option * Zarith_shim.z * clight_expr list
   * Zarith_shim.z
| CIReturn of clight_expr
| CIReturnVoid

type cfg_node =
| Mk_cfg_node of Zarith_shim.z * cfg_instr

(** val cn_pc : cfg_node -> Zarith_shim.z **)

let cn_pc = function
| Mk_cfg_node (cn_pc0, _) -> cn_pc0

(** val cn_instr : cfg_node -> cfg_instr **)

let cn_instr = function
| Mk_cfg_node (_, cn_instr0) -> cn_instr0

type cfg_func =
| Mk_cfg_func of Zarith_shim.z * abs_env * cfg_node list

(** val cg_entry : cfg_func -> Zarith_shim.z **)

let cg_entry = function
| Mk_cfg_func (cg_entry0, _, _) -> cg_entry0

(** val cg_entry_env : cfg_func -> abs_env **)

let cg_entry_env = function
| Mk_cfg_func (_, cg_entry_env0, _) -> cg_entry_env0

(** val cg_nodes : cfg_func -> cfg_node list **)

let cg_nodes = function
| Mk_cfg_func (_, _, cg_nodes0) -> cg_nodes0

type inv_map = (Zarith_shim.z * abs_env) list

(** val inv_lookup : inv_map -> Zarith_shim.z -> abs_env option **)

let rec inv_lookup m pc =
  match m with
  | [] -> None
  | p :: tl ->
    let (k, ae) = p in
    if Zarith_shim.z_eqb k pc then Some ae else inv_lookup tl pc

(** val check_edge :
    inv_map -> abs_env -> Zarith_shim.z -> unit validation_result **)

let check_edge inv post dst_pc =
  match inv_lookup inv dst_pc with
  | Some dst_ae ->
    if ae_le post dst_ae
    then VOk ()
    else VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           Zarith_shim.z_one)))))))))
  | None ->
    VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one)))))))))

(** val check_call_args :
    abs_env -> clight_expr list -> abs_val list -> bool **)

let rec check_call_args ae args reqs =
  match args with
  | [] -> (match reqs with
           | [] -> true
           | _ :: _ -> false)
  | a :: atl ->
    (match reqs with
     | [] -> false
     | r :: rtl ->
       (&&) ((&&) (abs_expr_ub_free ae a) (av_le (abs_eval_expr ae a) r))
         (check_call_args ae atl rtl))

(** val check_cfg_node_ext :
    mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node -> unit
    validation_result **)

let check_cfg_node_ext slots callees inv nd =
  match inv_lookup inv (cn_pc nd) with
  | Some ae ->
    (match cn_instr nd with
     | CISkip next -> check_edge inv ae next
     | CISet (dst, rhs, next) ->
       if (&&) (Zarith_shim.z_gtb dst Zarith_shim.z_zero)
            (abs_expr_ub_free ae rhs)
       then check_edge inv (ae_set ae dst (abs_eval_expr ae rhs)) next
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))
     | CIBranchLt (vid, bound, t_next, f_next) ->
       if (&&) (Zarith_shim.z_gtb vid Zarith_shim.z_zero)
            (av_is_i32_safe (ae_get ae vid))
       then let ae_t = ae_set ae vid (refine_lt_true (ae_get ae vid) bound) in
            let ae_f = ae_set ae vid (refine_lt_false (ae_get ae vid) bound)
            in
            vbind __ __ (check_edge inv ae_t t_next) (fun _ ->
              check_edge inv ae_f f_next)
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))
     | CIBranchCmp (op, lhs, rhs, t_next, f_next) ->
       if (&&)
            ((&&)
              ((&&) ((&&) (is_cmp_binop op) (abs_expr_ub_free ae lhs))
                (abs_expr_ub_free ae rhs))
              (btype_eqb (clight_typeof lhs) (clight_typeof rhs)))
            (match clight_typeof lhs with
             | BTint (sz, _, vol) ->
               (match sz with
                | BI32 ->
                  if vol
                  then false
                  else abs_binop_ub_free op (abs_eval_expr ae lhs)
                         (abs_eval_expr ae rhs)
                | _ -> false)
             | BTlong (_, vol) ->
               if vol
               then false
               else abs_binop_ub_free op (abs_eval_expr ae lhs)
                      (abs_eval_expr ae rhs)
             | _ -> false)
       then let ae_t = refine_env_cmp ae op lhs rhs in
            let ae_f = refine_env_cmp ae (negate_cmp_op op) lhs rhs in
            vbind __ __ (check_edge inv ae_t t_next) (fun _ ->
              check_edge inv ae_f f_next)
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIBranchBool (cond, t_next, f_next) ->
       if (&&) (abs_expr_ub_free ae cond)
            (match clight_typeof cond with
             | BTint (_, sg, vol) ->
               (match sg with
                | BSigned ->
                  if vol
                  then false
                  else av_is_i32_safe (abs_eval_expr ae cond)
                | BUnsigned ->
                  if vol
                  then false
                  else av_is_u32_safe (abs_eval_expr ae cond))
             | BTlong (sg, vol) ->
               (match sg with
                | BSigned ->
                  if vol
                  then false
                  else av_is_i64_safe (abs_eval_expr ae cond)
                | BUnsigned ->
                  if vol
                  then false
                  else av_is_u64_safe (abs_eval_expr ae cond))
             | _ -> false)
       then let ae_t =
              match cond with
              | KETemp (tid, ty) ->
                (match ty with
                 | BTint (_, sg, vol) ->
                   (match sg with
                    | BSigned ->
                      if vol
                      then ae
                      else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
                           then ae_set ae tid
                                  (refine_av_cmp BNe (ae_get ae tid) (AVInt
                                    (Zarith_shim.z_zero, Zarith_shim.z_zero)))
                           else ae
                    | BUnsigned ->
                      if vol
                      then ae
                      else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
                           then ae_set ae tid
                                  (refine_av_cmp BNe (ae_get ae tid) (AVUInt
                                    (Zarith_shim.z_zero, Zarith_shim.z_zero)))
                           else ae)
                 | _ -> ae)
              | _ -> ae
            in
            let ae_f =
              match cond with
              | KETemp (tid, ty) ->
                (match ty with
                 | BTint (_, sg, vol) ->
                   (match sg with
                    | BSigned ->
                      if vol
                      then ae
                      else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
                           then ae_set ae tid
                                  (refine_av_cmp BEq (ae_get ae tid) (AVInt
                                    (Zarith_shim.z_zero, Zarith_shim.z_zero)))
                           else ae
                    | BUnsigned ->
                      if vol
                      then ae
                      else if Zarith_shim.z_gtb tid Zarith_shim.z_zero
                           then ae_set ae tid
                                  (refine_av_cmp BEq (ae_get ae tid) (AVUInt
                                    (Zarith_shim.z_zero, Zarith_shim.z_zero)))
                           else ae)
                 | _ -> ae)
              | _ -> ae
            in
            vbind __ __ (check_edge inv ae_t t_next) (fun _ ->
              check_edge inv ae_f f_next)
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIBoundsCheck (pvar, esz, next) ->
       if (&&) (Zarith_shim.z_gtb pvar Zarith_shim.z_zero)
            (abs_ptr_deref_safe (ae_get ae pvar) esz)
       then check_edge inv ae next
       else VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CILoad (dst, ptr, elem_ty, next) ->
       if (&&)
            ((&&)
              ((&&)
                ((&&) (Zarith_shim.z_gtb dst Zarith_shim.z_zero)
                  (is_supported_mem_btype elem_ty))
                (abs_expr_ub_free ae ptr))
              (match clight_typeof ptr with
               | BTpointer (_, vol) -> if vol then false else true
               | _ -> false))
            (abs_ptr_expr_aligned_ok ae ptr (btype_elem_size elem_ty)
              (btype_elem_align elem_ty))
       then let res_av =
              abs_load_result_av slots (abs_eval_expr ae ptr) elem_ty
            in
            check_edge inv (ae_set ae dst res_av) next
       else VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIStore (ptr, rhs, elem_ty, next) ->
       if (&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&)
                    ((&&) (is_supported_mem_btype elem_ty)
                      (abs_expr_ub_free ae ptr))
                    (abs_expr_ub_free ae rhs))
                  (match clight_typeof ptr with
                   | BTpointer (_, vol) -> if vol then false else true
                   | _ -> false))
                (abs_ptr_expr_aligned_ok ae ptr (btype_elem_size elem_ty)
                  (btype_elem_align elem_ty)))
              (av_le (abs_eval_expr ae rhs) (av_of_loaded_btype elem_ty)))
            (slots_preserved_by_store slots (abs_eval_expr ae ptr)
              (abs_eval_expr ae rhs) elem_ty)
       then check_edge inv ae next
       else VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIAlloc (var_id, base_id, byte_size, align, next) ->
       if (&&)
            ((&&)
              ((&&) (Zarith_shim.z_gtb var_id Zarith_shim.z_zero)
                (Zarith_shim.z_ltb Zarith_shim.z_zero byte_size))
              (Zarith_shim.z_ltb Zarith_shim.z_zero align))
            (Zarith_shim.z_leb byte_size u64_max)
       then let av =
              if Zarith_shim.z_gtb base_id Zarith_shim.z_zero
              then AVPtr (base_id, Zarith_shim.z_zero, Zarith_shim.z_zero,
                     byte_size)
              else AVPtrBound (Zarith_shim.z_zero, Zarith_shim.z_zero,
                     byte_size, align)
            in
            check_edge inv (ae_set ae var_id av) next
       else VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIExternPure (args, next) ->
       if forallb __ (abs_expr_ub_free ae) args
       then check_edge inv ae next
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CICall (ret_dst, callee_id, args, next) ->
       (match lookup_callee_summary callees callee_id with
        | Some cs ->
          if (&&) (check_call_args ae args (cs_arg_reqs cs))
               ((||) (cs_preserves_slots cs)
                 (match slots with
                  | [] -> true
                  | _ :: _ -> false))
          then (match ret_dst with
                | Some d ->
                  (match cs_ret_av cs with
                   | Some rav ->
                     if Zarith_shim.z_gtb d Zarith_shim.z_zero
                     then check_edge inv (ae_set ae d rav) next
                     else VErr (ControlFlowMismatch (Zarith_shim.z_2p
                            (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                            (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                            (Zarith_shim.z_2p (Zarith_shim.z_2p
                            (Zarith_shim.z_2p (Zarith_shim.z_2p
                            Zarith_shim.z_one))))))))))
                   | None ->
                     VErr (ControlFlowMismatch (Zarith_shim.z_2p1
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))))
                | None -> check_edge inv ae next)
          else VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
        | None ->
          VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))
     | CIReturn expr ->
       if abs_expr_ub_free ae expr
       then VOk ()
       else VErr (TypeOrSignednessMismatch (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
     | CIReturnVoid -> VOk ())
  | None ->
    VErr (ControlFlowMismatch (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one)))))))))

(** val check_cfg_nodes_ext :
    mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node list ->
    unit validation_result **)

let rec check_cfg_nodes_ext slots callees inv = function
| [] -> VOk ()
| nd :: tl ->
  vbind __ __ (check_cfg_node_ext slots callees inv nd) (fun _ ->
    check_cfg_nodes_ext slots callees inv tl)

(** val check_cfg_fixpoint_ext :
    cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit
    validation_result **)

let check_cfg_fixpoint_ext f slots callees inv =
  vbind __ __ (check_edge inv (cg_entry_env f) (cg_entry f)) (fun _ ->
    check_cfg_nodes_ext slots callees inv (cg_nodes f))

(** val check_cfg_fixpoint : cfg_func -> inv_map -> unit validation_result **)

let check_cfg_fixpoint f inv =
  check_cfg_fixpoint_ext f [] [] inv

type cfg_module_entry =
| Mk_cfg_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func
   * mem_slot_inv list * inv_map * callee_summary

(** val cme_id : cfg_module_entry -> Zarith_shim.z **)

let cme_id = function
| Mk_cfg_mod_entry (cme_id0, _, _, _, _, _) -> cme_id0

(** val cme_params : cfg_module_entry -> Zarith_shim.z list **)

let cme_params = function
| Mk_cfg_mod_entry (_, cme_params0, _, _, _, _) -> cme_params0

(** val cme_func : cfg_module_entry -> cfg_func **)

let cme_func = function
| Mk_cfg_mod_entry (_, _, cme_func0, _, _, _) -> cme_func0

(** val cme_slots : cfg_module_entry -> mem_slot_inv list **)

let cme_slots = function
| Mk_cfg_mod_entry (_, _, _, cme_slots0, _, _) -> cme_slots0

(** val cme_inv : cfg_module_entry -> inv_map **)

let cme_inv = function
| Mk_cfg_mod_entry (_, _, _, _, cme_inv0, _) -> cme_inv0

(** val cme_summary : cfg_module_entry -> callee_summary **)

let cme_summary = function
| Mk_cfg_mod_entry (_, _, _, _, _, cme_summary0) -> cme_summary0

(** val check_param_reqs :
    abs_env -> Zarith_shim.z list -> abs_val list -> bool **)

let rec check_param_reqs entry_ae params reqs =
  match params with
  | [] -> (match reqs with
           | [] -> true
           | _ :: _ -> false)
  | pid :: ptl ->
    (match reqs with
     | [] -> false
     | req :: rtl ->
       (&&)
         ((&&) (Zarith_shim.z_gtb pid Zarith_shim.z_zero)
           (av_le req (ae_get entry_ae pid)))
         (check_param_reqs entry_ae ptl rtl))

(** val check_return_summary :
    inv_map -> abs_val option -> cfg_node list -> bool **)

let rec check_return_summary inv ret_av = function
| [] -> true
| nd :: tl ->
  let ok_nd =
    match cn_instr nd with
    | CIReturn expr ->
      (match inv_lookup inv (cn_pc nd) with
       | Some ae ->
         (match ret_av with
          | Some rav -> av_le (abs_eval_expr ae expr) rav
          | None -> false)
       | None -> false)
    | _ -> true
  in
  (&&) ok_nd (check_return_summary inv ret_av tl)

(** val cfg_is_slot_preserving :
    callee_summary list -> cfg_node list -> bool **)

let rec cfg_is_slot_preserving callees = function
| [] -> true
| nd :: tl ->
  let ok_nd =
    match cn_instr nd with
    | CIStore (_, _, _, _) -> false
    | CICall (_, cid, _, _) ->
      (match lookup_callee_summary callees cid with
       | Some cs -> cs_preserves_slots cs
       | None -> false)
    | _ -> true
  in
  (&&) ok_nd (cfg_is_slot_preserving callees tl)

(** val check_cfg_module_aux :
    callee_summary list -> cfg_module_entry list -> unit validation_result **)

let rec check_cfg_module_aux verified = function
| [] -> VOk ()
| e :: tl ->
  let cs = cme_summary e in
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_eqb (cs_id cs) (cme_id e))
           (check_param_reqs (cg_entry_env (cme_func e)) (cme_params e)
             (cs_arg_reqs cs)))
         (check_return_summary (cme_inv e) (cs_ret_av cs)
           (cg_nodes (cme_func e))))
       ((||) (negb (cs_preserves_slots cs))
         (cfg_is_slot_preserving verified (cg_nodes (cme_func e))))
  then vbind __ __
         (check_cfg_fixpoint_ext (cme_func e) (cme_slots e) verified
           (cme_inv e))
         (fun _ -> check_cfg_module_aux (cs :: verified) tl)
  else VErr (ControlFlowMismatch (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val check_cfg_module : cfg_module_entry list -> unit validation_result **)

let check_cfg_module entries =
  check_cfg_module_aux [] entries

(** val api_x86_64_cil_machdep : cil_machdep **)

let api_x86_64_cil_machdep =
  x86_64_linux_cil_machdep

(** val api_x86_64_compcert_cfg : compcert_target_cfg **)

let api_x86_64_compcert_cfg =
  x86_64_linux_compcert_cfg

(** val api_aarch64_cil_machdep : cil_machdep **)

let api_aarch64_cil_machdep =
  aarch64_linux_cil_machdep

(** val api_aarch64_compcert_cfg : compcert_target_cfg **)

let api_aarch64_compcert_cfg =
  aarch64_linux_compcert_cfg

(** val api_riscv64_cil_machdep : cil_machdep **)

let api_riscv64_cil_machdep =
  riscv64_linux_cil_machdep

(** val api_riscv64_compcert_cfg : compcert_target_cfg **)

let api_riscv64_compcert_cfg =
  riscv64_linux_compcert_cfg

(** val api_error_code : bridge_error -> Zarith_shim.z **)

let api_error_code =
  bridge_error_code

(** val api_error_detail : bridge_error -> Zarith_shim.z **)

let api_error_detail =
  bridge_error_detail

(** val api_check_machdep :
    cil_machdep -> compcert_target_cfg -> unit validation_result **)

let api_check_machdep =
  check_machdep

(** val api_check_composite_env :
    comp_desc list -> comp_desc list -> unit validation_result **)

let api_check_composite_env =
  check_composite_env_list

(** val api_cil_sizeof :
    cil_machdep -> comp_desc list -> btype -> Zarith_shim.z **)

let api_cil_sizeof =
  cil_sizeof_type

(** val api_cil_alignof :
    cil_machdep -> comp_desc list -> btype -> Zarith_shim.z **)

let api_cil_alignof =
  cil_alignof_type

(** val api_validate_type : btype -> btype -> unit validation_result **)

let api_validate_type =
  validate_type

(** val api_validate_lval :
    temp_map -> cil_lval -> clight_expr -> unit validation_result **)

let api_validate_lval =
  validate_lval

(** val api_validate_expr :
    temp_map -> cil_expr -> clight_expr -> unit validation_result **)

let api_validate_expr =
  validate_expr

(** val api_validate_stmt :
    temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result **)

let api_validate_stmt =
  validate_stmt

(** val api_validate_global :
    global_var_desc -> global_var_desc -> unit validation_result **)

let api_validate_global =
  validate_global

(** val api_validate_function :
    cil_function -> clight_function -> unit validation_result **)

let api_validate_function =
  validate_function

(** val api_validate_program :
    cil_program -> clight_program -> unit validation_result **)

let api_validate_program =
  validate_program

(** val api_validate_multi_tu :
    sym_sig list -> tu_unit list -> unit validation_result **)

let api_validate_multi_tu =
  validate_multi_tu

(** val api_norm_cil_body : btype -> cil_stmt -> cil_stmt **)

let api_norm_cil_body =
  norm_cil_body

(** val api_norm_clight_body : clight_stmt -> clight_stmt **)

let api_norm_clight_body =
  norm_clight_body

(** val api_abs_eval_expr : abs_env -> clight_expr -> abs_val **)

let api_abs_eval_expr =
  abs_eval_expr

(** val api_abs_expr_ub_free : abs_env -> clight_expr -> bool **)

let api_abs_expr_ub_free =
  abs_expr_ub_free

(** val api_check_cfg_fixpoint :
    cfg_func -> inv_map -> unit validation_result **)

let api_check_cfg_fixpoint =
  check_cfg_fixpoint

(** val api_check_cfg_fixpoint_ext :
    cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit
    validation_result **)

let api_check_cfg_fixpoint_ext =
  check_cfg_fixpoint_ext

(** val api_check_cfg_module :
    cfg_module_entry list -> unit validation_result **)

let api_check_cfg_module =
  check_cfg_module
