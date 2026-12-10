(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Numerors / IEEE754 error-bound decisions to
    Rocq-verified Numerors_core. *)

type fmt = F32 | F64

(** Numerors_core (#130): verified elementary absolute error bound (handles upper = 0). *)
val elementary_abs_bound : fmt -> Q.t -> Q.t -> Q.t

(** Numerors_core (#131): verified exactness check for mul/div by power-of-two
    requiring normal range and checking approximate (float) values. *)
val mul_is_exact : fmt -> (Q.t * Q.t) -> (Q.t * Q.t) -> (Q.t * Q.t) -> bool
val div_is_exact : fmt -> (Q.t * Q.t) -> (Q.t * Q.t) -> (Q.t * Q.t) -> bool

(** Numerors_core (#132): verified backward comparison reduction on approx values. *)
val backward_le :
  fmt ->
  l_exact:(Q.t * Q.t) -> l_abs:(Q.t * Q.t) ->
  r_exact:(Q.t * Q.t) -> r_abs:(Q.t * Q.t) ->
  ((Q.t * Q.t) * (Q.t * Q.t)) option

val backward_eq :
  fmt ->
  l_exact:(Q.t * Q.t) -> l_abs:(Q.t * Q.t) ->
  r_exact:(Q.t * Q.t) -> r_abs:(Q.t * Q.t) ->
  ((Q.t * Q.t) * (Q.t * Q.t)) option

(** Numerors_core (#133): verified integer-to-float cast error bounds. *)
val int_cast_bounds :
  fmt -> Z.t option -> Z.t option -> (Q.t * Q.t) * (Q.t * Q.t) * (Q.t * Q.t)

(** Numerors_core (#134): verified rational square-root interval avoiding +inf hang. *)
val sqrt_bounds : Q.t -> Q.t -> Q.t * Q.t

(** Numerors_core (#135): verified sqrt exact/absolute/relative bounds via sqrt_v. *)
val sqrt_v_bounds :
  fmt -> exact:Q.t * Q.t -> absolute:Q.t * Q.t ->
  ((Q.t * Q.t) * (Q.t * Q.t) * (Q.t * Q.t)) option

(** Numerors_core (#136): verified Frama_C_double_interval over approx bounds. *)
val double_interval_bounds :
  l_exact:(Q.t * Q.t) -> l_abs:(Q.t * Q.t) ->
  r_exact:(Q.t * Q.t) -> r_abs:(Q.t * Q.t) ->
  (Q.t * Q.t) option

(** Numerors_core (#137): verified constant rounding error bounds (no double rounding). *)
val constant_error_bounds : fmt -> Q.t -> (Q.t * Q.t) * (Q.t * Q.t)

(** Numerors_core (#138): verified double-to-single cast (abs, rel) error via cast_v. *)
val cast_double_to_single_bounds :
  exact:Q.t * Q.t -> absolute:Q.t * Q.t -> ((Q.t * Q.t) * (Q.t * Q.t)) option

(** Numerors_core (#139): verified Sterbenz linear exactness predicate. *)
val is_linear_exact : (Q.t * Q.t) -> (Q.t * Q.t) -> bool
