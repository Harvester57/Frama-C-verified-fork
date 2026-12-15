(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* Native definitions shadowed by the verified drop-in at the end of this
   file are kept for reference: silence the unused-value warning. *)
[@@@warning "-32"]

open Abstract_interp
open Lattice_bounds
open Bottom.Operators

module type Type = sig
  (* Binary abstract operations do not model precisely float/integer operations.
     It is the responsibility of the callers to have two operands of the same
     implicit type. The only exception is for [singleton_zero], which is the
     correct representation of [0.] *)
  type t = private
    | Bottom
    | Int of Int_val.t
    | Float of Fval.t

  val bottom: t
  val zero: t
  val one: t
  val top: t
  val inject_singleton: Z.t -> t
  val inject_int: Int_val.t -> t
  val inject_float: Fval.t -> t
  val inject_float_interval: float -> float -> t
end

(* This module ensures that small integer singletons (and especially zero) and
   the top value are shared in memory. This enables some optimizations where we
   check the physical identity instead of the equality. Outside this module,
   values of type t can only be created by calling [inject_] constructors. *)
module Type : Type = struct
  type t =
    | Bottom
    | Int of Int_val.t
    | Float of Fval.t

  let small_nums =
    Array.init 33 (fun i -> Int (Int_val.inject_singleton (Z.of_int i)))

  let bottom = Bottom
  let zero = small_nums.(0)
  let one = small_nums.(1)
  let top = Int Int_val.top

  let inject_singleton e =
    if Z.leq 0z e && Z.leq e 32z
    then small_nums.(Z.to_int e)
    else Int (Int_val.inject_singleton e)

  let inject_int i =
    try
      let e = Int_val.project_int i in
      if Z.leq Z.zero e && Z.leq e 32z
      then small_nums.(Z.to_int e)
      else Int i
    with Int_val.Not_Singleton ->
      if Int_val.(equal top i) then top else Int i

  let inject_float f =
    if Fval.(equal plus_zero f)
    then zero
    else Float f

  let inject_float_interval flow fup =
    let flow = Fval.F.of_float flow in
    let fup = Fval.F.of_float fup in
    (* make sure that zero float is also zero int *)
    if Fval.F.equal Fval.F.plus_zero flow && Fval.F.equal Fval.F.plus_zero fup
    then zero
    else Float (Fval.inject Fval.Double flow fup)
end

include Type

type widen_hint = Z.Set.t * Datatype.Float.Set.t

let hash = function
  | Bottom -> 311
  | Int i -> Int_val.hash i
  | Float f -> 3 + 17 * Fval.hash f

let compare e1 e2 =
  if e1==e2 then 0 else
    match e1, e2 with
    | Bottom, Bottom -> 0
    | Int i1, Int i2 -> Int_val.compare i1 i2
    | Float f1, Float f2 -> Fval.compare f1 f2
    | _, Bottom -> 1
    | Bottom, _ -> -1
    | _, Int _ -> 1
    | Int _, _ -> -1

let equal e1 e2 = compare e1 e2 = 0

let pretty fmt = function
  | Bottom -> Format.fprintf fmt "BottomMod"
  | Int i -> Int_val.pretty fmt i
  | Float f -> Fval.pretty fmt f


(* Verified conversion helpers for Cvalue_core_rocq (Layer 16 kernel_v11). *)
module CV_ival = struct
  module CV = Frama_c_verified_cores.Cvalue_core_rocq

  let sc () = Z.max Z.one (Z.of_int (Int_set.get_small_cardinal ()))

  let to_cv_fval (f : Fval.t) : CV.fval =
    match Fval.min_and_max f with
    | None, _ -> CV.FNaN
    | Some (b, e), nan -> CV.FItv (Fval.F.to_float b, Fval.F.to_float e, nan)

  let of_cv_fval (prec : Fval.kind) (cf : CV.fval) : Fval.t =
    match cf with
    | CV.FNaN -> Fval.nan
    | CV.FItv (b, e, nan) ->
      Fval.inject ~nan prec (Fval.F.of_float b) (Fval.F.of_float e)

  let to_cv ?(single = false) (v : t) : CV.ival =
    match v with
    | Bottom -> CV.ISet []
    | Int i ->
      (match Int_val.project_small_set i with
       | Some l -> CV.ISet l
       | None ->
         let min, max, rem, modu = Int_val.min_max_rem_modu i in
         CV.ITop { CV.min; max; rem; modu })
    | Float f ->
      let cf = to_cv_fval f in
      if single then CV.IFloat32 cf else CV.IFloat64 cf

  let of_cv ?(fkind = Fval.Double) (cv : CV.ival) : t =
    match cv with
    | CV.ISet [] -> bottom
    | CV.ISet [ x ] -> inject_singleton x
    | CV.ISet (hd :: tl) ->
      inject_int
        (List.fold_left
           (fun acc x -> Int_val.join acc (Int_val.inject_singleton x))
           (Int_val.inject_singleton hd) tl)
    | CV.ITop t ->
      inject_int
        (Int_val.make ~min:t.CV.min ~max:t.CV.max
           ~rem:t.CV.rem ~modu:t.CV.modu)
    | CV.IFloat32 fv -> inject_float (of_cv_fval Fval.Single fv)
    | CV.IFloat64 fv -> inject_float (of_cv_fval fkind fv)
end

let cardinal_zero_or_one = function
  | Bottom -> true
  | Int i -> Int_val.cardinal_zero_or_one i
  | Float f ->
    CV_ival.CV.api_ival_cardinal_zero_or_one
      (CV_ival.CV.IFloat64 (CV_ival.to_cv_fval f))

let is_singleton_int = function
  | Bottom -> false
  | Float _ -> false
  | Int i -> Int_val.is_singleton i

let is_bottom = (==) bottom
let is_zero = (==) zero
let is_one = (==) one

let minus_one = inject_int Int_val.minus_one
let zero_or_one = inject_int Int_val.zero_or_one
let float_zeros = inject_float Fval.zeros

let positive_integers = inject_int Int_val.positive_integers
let negative_integers = inject_int Int_val.negative_integers

let inject_int_or_bottom = function
  | `Bottom -> bottom
  | `Value i -> inject_int i

(*  let minus_zero = Float (Fval.minus_zero, Fval.minus_zero) *)

let project_float v =
  if is_zero v
  then Fval.plus_zero
  else
    match v with
    | Float f -> f
    | Bottom | Int _ -> assert false (* by hypothesis that it is a float *)

let is_float = function
  | Bottom | Float _ -> true
  | Int _ as i -> equal zero i

let is_int = function
  | Bottom | Int _ -> true
  | Float _ -> false

let contains_zero = function
  | Bottom -> false
  | Int i -> Int_val.contains_zero i
  | Float f -> Fval.contains_a_zero f

let contains_non_zero = function
  | Bottom -> false
  | Int i -> Int_val.contains_non_zero i
  | Float f -> Fval.contains_non_zero f


exception Not_Singleton_Int = Int_val.Not_Singleton

let project_int_val = function
  | Int i -> Some i
  | Bottom | Float _ -> None

let project_int = function
  | Int i -> Int_val.project_int i
  | Bottom | Float _ -> raise Not_Singleton_Int

let is_small_set = function
  | Bottom -> true
  | Int i -> Int_val.is_small_set i
  | Float _ -> false

let project_small_set = function
  | Bottom -> Some []
  | Int i -> Int_val.project_small_set i
  | Float _ -> None

let cardinal = function
  | Bottom -> Some Z.zero
  | Int i -> Int_val.cardinal i
  | Float f ->
    CV_ival.CV.api_ival_cardinal
      (CV_ival.CV.IFloat64 (CV_ival.to_cv_fval f))

let cardinal_estimate v ~size =
  match v with
  | Bottom -> Z.zero
  | Int i -> Int_val.cardinal_estimate ~size i
  | Float f ->
    if Fval.is_singleton f
    then Z.one
    else
      let bits_of_float =
        if Z.equal size 32z
        then Fval.bits_of_float32_list
        else if Z.equal size 64z
        then Fval.bits_of_float64_list
        else (fun _ -> [Z.zero, Z.pred (Z.two_power size)])
      in
      let bits_list = bits_of_float f in
      let count acc (min, max) = Z.add acc (Z.length min max) in
      List.fold_left count Z.zero bits_list

let cardinal_less_than v n =
  match v with
  | Bottom -> 0
  | Int i -> Int_val.cardinal_less_than i n
  | Float f -> if Fval.is_singleton f then 1 else raise Not_less_than

let cardinal_is_less_than v n =
  match cardinal v with
  | None -> false
  | Some c -> Z.leq c (Z.of_int n)

let inject_top min max rem modu =
  match min, max with
  | Some mn, Some mx when Z.gt mn mx -> bottom
  | _, _ -> inject_int (Int_val.make ~min ~max ~rem ~modu)

let inject_interval ~min ~max ~rem ~modu =
  match min, max with
  | Some mn, Some mx when Z.gt mn mx -> bottom
  | _, _ -> inject_int (Int_val.inject_interval ~min ~max ~rem ~modu)

let subdivide ~size = function
  | Bottom -> raise Can_not_subdiv
  | Float fval ->
    let fkind, cv_v = match Z.to_int size with
      | 32 -> Fval.Single, CV_ival.CV.IFloat32 (CV_ival.to_cv_fval fval)
      | 64 -> Fval.Double, CV_ival.CV.IFloat64 (CV_ival.to_cv_fval fval)
      | _ -> raise Can_not_subdiv (* see Value/Value#105 *)
    in
    (match CV_ival.CV.api_ival_subdivide (CV_ival.sc ()) cv_v with
     | None -> raise Can_not_subdiv
     | Some (a, b) -> CV_ival.of_cv ~fkind a, CV_ival.of_cv ~fkind b)
  | Int i ->
    let i1, i2 = Int_val.subdivide i in
    inject_int i1, inject_int i2

let inject_range min max = inject_top min max Z.zero Z.one

let top_float = inject_float Fval.top
let top_single_precision_float = inject_float Fval.top


let min_max_r_mod = function
  | Bottom -> raise Error_Bottom
  | Int i -> Int_val.min_max_rem_modu i
  | Float _ -> None, None, Z.zero, Z.one

let min_and_max = function
  | Bottom -> raise Error_Bottom
  | Int i -> Int_val.min_and_max i
  | Float _ -> None, None

let min_and_max_float t =
  match t with
  | Int _ when is_zero t -> Some (Fval.F.plus_zero, Fval.F.plus_zero), false
  | Float f -> Fval.min_and_max f
  | _ -> assert false

let has_greater_min_bound t1 t2 =
  if is_float t1 && is_float t2
  then Fval.has_greater_min_bound (project_float t1) (project_float t2)
  else
    let m1, _ = min_and_max t1 in
    let m2, _ = min_and_max t2 in
    match m1, m2 with
    | None, None -> 0
    | None, Some _ -> -1
    | Some _, None -> 1
    | Some m1, Some m2 -> Z.compare m1 m2

let has_smaller_max_bound t1 t2 =
  if is_float t1 && is_float t2
  then Fval.has_smaller_max_bound (project_float t1) (project_float t2)
  else
    let _, m1 = min_and_max t1 in
    let _, m2 = min_and_max t2 in
    match m1, m2 with
    | None, None -> 0
    | None, Some _ -> -1
    | Some _, None -> 1
    | Some m1, Some m2 -> Z.compare m2 m1

let widen ?size ?hint t1 t2 =
  if equal t1 t2 || cardinal_zero_or_one t1 || is_bottom t1 then t2
  else
    match t2 with
    | Bottom -> t2
    | Float _ when not (is_float t1) ->
      (* Verified drop-in (Cvalue_core, ival.ml:140): widening a non-zero
         integer against a float returns top instead of crashing. *)
      top
    | Float f2 ->
      let f1 = project_float t1 in
      let prec =
        match Option.bind Z.to_int_opt size with
        | Some 32 -> Float_sig.Single
        | Some 64 -> Float_sig.Double
        | Some 128 -> Float_sig.Long_Double
        | Some _ | None -> Float_sig.Single
      in
      let hint = Option.map snd hint in
      inject_float (Fval.widen ?hint prec f1 f2)
    | Int i2 ->
      let i1 = match t1 with
        | Bottom -> assert false
        | Int i1 -> i1
        | Float _ -> Int_val.top
      in
      let hint = Option.map fst hint in
      inject_int (Int_val.widen ?size ?hint i1 i2)

let meet v1 v2 =
  if v1 == v2 then v1 else
    let result =
      match v1, v2 with
      | Bottom, _ | _, Bottom -> bottom
      | Int i1, Int i2 -> inject_int_or_bottom (Int_val.meet i1 i2)
      | Float f1, Float f2 -> begin
          match Fval.meet f1 f2 with
          | `Value f -> inject_float f
          | `Bottom -> bottom
        end
      | (Float f as ff), (Int _ as o)
      | (Int _ as o), (Float f as ff) ->
        if equal o top then ff
        else if contains_zero o && Fval.contains_plus_zero f then zero
        else bottom
    in
    (*      Format.printf "meet: %a /\\ %a -> %a@\n"
            pretty v1 pretty v2 pretty result;*)
    result

(* Verified exact concretization intersection (fixes #444: Bottom/Bottom,
   distinct Float NaN allocations, and {-0.0} vs {+0.0}). *)
let intersects v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> false
  | Int i1, Int i2 -> Int_val.intersects i1 i2
  | Float _, _ | _, Float _ ->
    CV_ival.CV.api_ival_intersects_v2 (CV_ival.to_cv v1) (CV_ival.to_cv v2)

(* Verified narrowing incl. ill-typed Float /\ non-zero Int -> top (Trap #9). *)
let narrow v1 v2 =
  if v1 == v2 then v1 else
    match v1, v2 with
    | Bottom, _ | _, Bottom -> bottom
    | Float _, Float _ -> meet v1 v2 (* meet is exact *)
    | Int i1, Int i2 -> inject_int_or_bottom (Int_val.narrow i1 i2)
    | Float _, Int _ | Int _, Float _ ->
      CV_ival.of_cv
        (CV_ival.CV.api_ival_narrow_full
           (CV_ival.sc ()) (CV_ival.to_cv v1) (CV_ival.to_cv v2))

let link v1 v2 = match v1, v2 with
  | Int i1, Int i2 -> inject_int (Int_val.link i1 i2)
  | _ -> bottom

let join v1 v2 =
  if v1 == v2 then v1 else
    match v1, v2 with
    | Bottom, t | t, Bottom -> t
    | Int i1, Int i2 -> inject_int (Int_val.join i1 i2)
    | Float f1, Float f2 -> inject_float (Fval.join f1 f2)
    | Float f as ff, other | other, (Float f as ff) ->
      if is_zero other
      then inject_float (Fval.join Fval.plus_zero f)
      else if is_bottom other then ff
      else top

let complement_int_under ~size ~signed = function
  | Bottom | Float _ -> `Bottom
  | Int i -> Int_val.complement_under ~size ~signed i >>-: inject_int

let fold_int f v acc =
  match v with
  | Bottom -> acc
  | Float _ -> raise Error_Top
  | Int i -> Int_val.fold_int f i acc

let fold_int_decrease f v acc =
  match v with
  | Bottom -> acc
  | Float _ -> raise Error_Top
  | Int i -> Int_val.fold_int ~increasing:false f i acc

let fold_enum f v acc =
  match v with
  | Bottom -> acc
  | Float fl when Fval.is_singleton fl -> f v acc
  | Float _ -> raise Error_Top
  | Int _ -> fold_int (fun x acc -> f (inject_singleton x) acc) v acc

let to_int_seq = function
  | Bottom -> Seq.empty
  | Float _ -> raise Error_Top
  | Int i -> Int_val.to_seq i

let is_included t1 t2 =
  (t1 == t2) ||
  match t1, t2 with
  | Bottom, _ -> true
  | _, Bottom -> false
  | Int i1, Int i2 -> Int_val.is_included i1 i2
  | Float f1, Float f2 -> Fval.is_included f1 f2
  | Float _, _ -> equal t2 top
  | Int i, Float f -> Int_val.is_zero i && Fval.contains_plus_zero f

let add_singleton_int i = function
  | Bottom -> bottom
  | Float _ -> assert false
  | Int itv -> inject_int (Int_val.add_singleton i itv)

let add_int v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Float _, _ | _, Float _ -> top
  | Int i1, Int i2 -> inject_int (Int_val.add i1 i2)

let add_int_under v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Float _, _ | _, Float _ -> assert false
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.add_under i1 i2)

let neg_int = function
  | Bottom -> bottom
  | Float _ -> top
  | Int i -> inject_int (Int_val.neg i)

let abs_int = function
  | Bottom -> bottom
  | Float _ -> assert false
  | Int i -> inject_int (Int_val.abs i)

let sub_int v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Float _, _ | _, Float _ -> top
  | Int _, Int _ ->
    CV_ival.of_cv
      (CV_ival.CV.api_iv_sub_int_v2
         (CV_ival.sc ()) (CV_ival.to_cv v1) (CV_ival.to_cv v2))
let sub_int_under v1 v2 = add_int_under v1 (neg_int v2)

let min_int = function
  | Bottom -> raise Error_Bottom
  | Int i -> fst (Int_val.min_and_max i)
  | Float _ -> None

let max_int = function
  | Bottom -> raise Error_Bottom
  | Int i -> snd (Int_val.min_and_max i)
  | Float _ -> None


(* TODO: rename this function to scale_int *)
let scale f v =
  if Z.is_zero f
  then zero
  else
    match v with
    | Bottom -> bottom
    | Float _ -> top
    | Int i -> inject_int (Int_val.scale f i)

let scale_div ~pos f = function
  | Bottom -> bottom
  | Int i -> inject_int (Int_val.scale_div ~pos f i)
  | Float _ -> top

let scale_div_under ~pos f = function
  | Bottom -> bottom
  | Int i -> inject_int_or_bottom (Int_val.scale_div_under ~pos f i)
  | Float _ -> bottom

let div v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.div i1 i2)
  | Float _, _ | _, Float _ -> top

(* [scale_rem ~pos:false f v] is an over-approximation of the set of
   elements [x mod f] for [x] in [v].

   [scale_rem ~pos:true f v] is an over-approximation of the set of
   elements [x e_rem f] for [x] in [v].
*)
let scale_rem ~pos f v =
  if Z.is_zero f then bottom
  else
    match v with
    | Bottom -> bottom
    | Int i -> inject_int (Int_val.scale_rem ~pos f i)
    | Float _ -> top

let c_rem v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Float _, _ | _, Float _ -> top
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.c_rem i1 i2)

let create_all_values ~signed ~size =
  inject_int (Int_val.create_all_values ~signed ~size)

let big_int_64 = 64z
let big_int_32 = 32z

let cast_int_to_int ~size ~signed = function
  | Bottom -> bottom
  | Int i -> inject_int (Int_val.cast_int_to_int ~size ~signed i)
  | Float _ -> create_all_values ~size:(Z.to_int size) ~signed

let reinterpret_float_as_int ~signed ~size f =
  if Z.equal size big_int_64 then
    CV_ival.of_cv
      (CV_ival.CV.api_ival_reinterpret_as_int_v2
         (CV_ival.sc ()) signed size
         (CV_ival.CV.IFloat64 (CV_ival.to_cv_fval f)))
  else if Z.equal size big_int_32 then
    CV_ival.of_cv
      (CV_ival.CV.api_ival_reinterpret_as_int_v2
         (CV_ival.sc ()) signed size
         (CV_ival.CV.IFloat32 (CV_ival.to_cv_fval f)))
  else top

let reinterpret_as_int ~size ~signed i =
  match i with
  | Bottom -> bottom
  | Int _ ->
    (* On integers, cast and reinterpretation are the same operation *)
    cast_int_to_int ~signed ~size i
  | Float f -> reinterpret_float_as_int ~signed ~size f

let cast_float_to_float fkind v =
  match v with
  | Bottom -> bottom
  | Float f ->
    begin match fkind with
      | Fval.Real | Fval.Long_Double | Fval.Double -> v
      | Fval.Single ->
        inject_float (Fval.forward_cast ~dst:Fval.Single f)
    end
  | Int _ when is_zero v -> zero
  | Int _ -> top_float


(* TODO rename to mul_int *)
let mul v1 v2 =
  if is_one v1 then v2
  else if is_zero v2 || is_zero v1 then zero
  else if is_one v2 then v1
  else
    match v1, v2 with
    | Bottom, _ | _, Bottom -> bottom
    | Float _, _ | _, Float _ -> top
    | Int i1, Int i2 -> inject_int (Int_val.mul i1 i2)

let shift_right v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.shift_right i1 i2)
  | _, _ -> top

let shift_left v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> bottom
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.shift_left i1 i2)
  | _, _ -> top


let interp_boolean ~contains_zero ~contains_non_zero =
  match contains_zero, contains_non_zero with
  | true, true -> zero_or_one
  | true, false -> zero
  | false, true -> one
  | false, false -> bottom


module Infty = struct
  let lt0 = function
    | None -> true
    | Some a -> Z.lt a Z.zero

  let div a b = match a with
    | None -> None
    | Some a -> match b with
      | None -> Some Z.zero
      | Some b -> Some (Z.ediv a b)

  let neg = function
    | Some a -> Some (Z.neg a)
    | None -> None
end

let backward_mult_pos_left min_right max_right result =
  let min_res, max_res = min_and_max result in
  let min_left =
    Infty.div min_res (if Infty.lt0 min_res then Some min_right else max_right)
  and max_left =
    Infty.div max_res (if Infty.lt0 max_res then max_right else Some min_right)
  in
  inject_range min_left max_left

let backward_mult_neg_left min_right max_right result =
  backward_mult_pos_left (Z.neg max_right) (Infty.neg min_right) (neg_int result)

let backward_mult_int_left ~right ~result =
  match min_and_max right with
  | None, None -> `Value None
  | Some a, Some b when a > b -> `Bottom

  | Some a, Some b when a = Z.zero && b = Z.zero ->
    if contains_zero result then `Value None else `Bottom

  | Some a, max when a > Z.zero ->
    `Value (Some (backward_mult_pos_left a max result))

  | Some a, max when a >= Z.zero ->
    if contains_zero result
    then `Value None
    else `Value (Some (backward_mult_pos_left Z.one max result))

  | min, Some b when b < Z.zero ->
    `Value (Some (backward_mult_neg_left min b result))

  | min, Some b when b = Z.zero ->
    if contains_zero result
    then `Value None
    else `Value (Some (backward_mult_neg_left min Z.minus_one result))

  | min, max ->
    if contains_zero result
    then `Value None
    else
      `Value (Some (join
                      (backward_mult_pos_left Z.one max result)
                      (backward_mult_neg_left min Z.minus_one result)))

(* Verified drop-in (Frama-C-Verification, dropin-integration/kernel_patch):
   the reduction is computed by Ival_core.backward_mult_int_left (extracted
   from ival-verified/). [right] and [result] are abstracted by their integer
   bounds, as the native function does through [min_and_max]. *)
let backward_mult_int_left ~right ~result =
  let module V = Frama_c_verified_cores.Ival_core_rocq in
  let itv_of v =
    let min, max = min_and_max v in
    { V.min; max; rem = Z.zero; modu = Z.one }
  in
  match min_and_max right with
  | None, None -> `Value None
  | _ ->
    match V.backward_mult_int_left (itv_of right) (itv_of result) with
    | V.Bottom -> `Bottom
    | V.Value None -> `Value None
    | V.Value (Some v) ->
      `Value (Some (inject_interval ~min:v.V.min ~max:v.V.max
                      ~rem:v.V.rem ~modu:v.V.modu))

let diff_if_one value rem =
  match value, rem with
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.diff_if_one i1 i2)
  | _, _ -> value

let diff value rem =
  diff_if_one value rem

(* This function is an iterator, but it needs [diff_if_one] just above. *)
let fold_int_bounds f v acc =
  match v with
  | Bottom -> acc
  | Float _ -> f v acc
  | Int _ ->
    if cardinal_zero_or_one v then f v acc
    else
      (* apply [f] to [b] and reduce [v] if [b] is finite,
         or return [v] and [acc] unchanged *)
      let on_bound b v acc = match b with
        | None -> v, acc
        | Some b ->
          let b = inject_singleton b in
          diff_if_one v b, f b acc
      in
      let min, max = min_and_max v in
      (* [v] has cardinal at least 2, so [min] and [max] are distinct *)
      let v, acc = on_bound min v acc in
      let v, acc = on_bound max v acc in
      (* but if the cardinal was 2, then this [v] may be bottom *)
      if equal v bottom then acc else f v acc


let backward_comp_int_left op v1 v2 =
  match v1, v2 with
  | Int i1, Int i2 -> inject_int_or_bottom (Int_val.backward_comp_left op i1 i2)
  | _, _ -> v1 (* No reduction *)

let backward_comp_float_left_true op fkind f1 f2  =
  let f1 = project_float f1 in
  let f2 = project_float f2 in
  begin match Fval.backward_comp_left_true op fkind f1 f2 with
    | `Value f -> inject_float f
    | `Bottom -> bottom
  end

let backward_comp_float_left_false op fkind f1 f2  =
  let f1 = project_float f1 in
  let f2 = project_float f2 in
  begin match Fval.backward_comp_left_false op fkind f1 f2 with
    | `Value f -> inject_float f
    | `Bottom -> bottom
  end



let extract_bits ~start ~stop ~size v =
  match v with
  | Bottom -> bottom
  | Int i -> inject_int (Int_val.extract_bits ~start ~stop i)
  | Float f ->
    if Z.equal size big_int_64 then
      CV_ival.of_cv
        (CV_ival.CV.api_ival_extract_bits_v2
           (CV_ival.sc ()) start stop size
           (CV_ival.CV.IFloat64 (CV_ival.to_cv_fval f)))
    else if Z.equal size big_int_32 then
      CV_ival.of_cv
        (CV_ival.CV.api_ival_extract_bits_v2
           (CV_ival.sc ()) start stop size
           (CV_ival.CV.IFloat32 (CV_ival.to_cv_fval f)))
    else (* long double *)
      top

let all_values ~size v =
  if Z.lt big_int_64 size then false
  (* values of this size cannot be enumerated anyway in C.
     They may occur while initializing large blocks of arrays.
  *)
  else
    match v with
    | Bottom | Float _ -> false
    | Int i -> Int_val.all_values ~size i

let forward_comp_int op v1 v2 =
  match v1, v2 with
  | Bottom, _ | _, Bottom -> raise Error_Bottom
  | Float _, _ | _, Float _ -> Unknown
  | Int i1, Int i2 -> Int_val.forward_comp op i1 i2

let rehash = function
  | Bottom -> bottom
  | Int i -> inject_int i
  | Float f -> inject_float f

include (
  Datatype.Make_with_collections
    (struct
      type ival = t
      type t = ival
      let name = "ival"
      open Structural_descr
      let structural_descr =
        t_sum
          [| [| Int_val.packed_descr |];
             [| Fval.packed_descr |] |]
      let reprs = [ top ; bottom ]
      let equal = equal
      let compare = compare
      let hash = hash
      let pretty = pretty
      let rehash = rehash
      let mem_project = Datatype.never_any_project
      let copy = Datatype.undefined
    end):
    Datatype.S_with_collections with type t := t)

let scale_or_top factor v = match factor with
  | `Top -> top
  | `Value f -> scale f v

let cast_float_to_int_non_nan ~signed ~size (min, max) =
  let all = create_all_values ~size ~signed in
  let min_all = Option.get (min_int all) in
  let max_all = Option.get (max_int all) in
  let range l u = inject_range (Some l) (Some u) in
  let convert f =
    match Floating_point.truncate_to_integer f with
    | Integer i when Z.lt i min_all -> Floating_point.Underflow
    | Integer i when Z.gt i max_all -> Floating_point.Overflow
    | truncated -> truncated
  in
  let min_int = convert (Fval.F.to_float min) in
  let max_int = convert (Fval.F.to_float max) in
  match min_int, max_int with
  (* no overflow nor underflow *)
  | Integer min_int, Integer max_int -> range min_int max_int
  (* one underflow *)
  | Underflow, Integer max_int -> range min_all max_int
  (* one overflow *)
  | Integer min_int, Overflow -> range min_int max_all
  (* one underflow and one overflow *)
  | Underflow, Overflow -> range min_all max_all
  (* completely out of range *)
  | Underflow, Underflow | Overflow, Overflow -> bottom
  (* impossible if min-max are correct *)
  | Overflow, Underflow | Overflow, Integer _ | Integer _, Underflow ->
    assert false

let cast_float_to_int ~signed ~size iv =
  if equal top iv then top
  else
    let f = project_float iv in
    CV_ival.of_cv
      (CV_ival.CV.iv_cast_float_to_int
         (CV_ival.sc ()) signed (Z.of_int size)
         (CV_ival.CV.IFloat64 (CV_ival.to_cv_fval f)))


(* These are the bounds of the range of integers that can be represented
   exactly as 64 bits double values *)
let double_min_exact_integer = Z.neg (Z.two_power_of_int 53)
let double_max_exact_integer = Z.two_power_of_int 53

(* same with 32 bits single values *)
let single_min_exact_integer = Z.neg (Z.two_power_of_int 24)
let single_max_exact_integer = Z.two_power_of_int 24

(* Same values expressed as double *)
let double_min_exact_integer_d = -. (2. ** 53.)
let double_max_exact_integer_d =     2. ** 53.
let single_min_exact_integer_d = -. (2. ** 24.)
let single_max_exact_integer_d =     2. ** 24.


(* finds all floating-point values [f] such that casting [f] to an integer
   type returns [i]. *)
let cast_float_to_int_inverse ~single_precision i =
  if is_bottom i then raise Error_Bottom;
  let prec = if single_precision then CV_ival.CV.Single else CV_ival.CV.Double in
  let fkind = if single_precision then Fval.Single else Fval.Double in
  let fallback () =
    if single_precision then top_single_precision_float else top_float
  in
  let exact_min, exact_max =
    if single_precision
    then single_min_exact_integer, single_max_exact_integer
    else double_min_exact_integer, double_max_exact_integer
  in
  match min_and_max i with
  | Some mn, Some mx when Z.lt exact_min mn && Z.lt mx exact_max ->
    (match CV_ival.CV.iv_cast_float_to_int_inverse prec (CV_ival.to_cv i) with
     | Some cv -> CV_ival.of_cv ~fkind cv
     | None -> fallback ())
  | _ -> fallback ()


let cast_int_to_float_inverse_not_nan ~single_precision (min, max) =
  (* We restrict ourselves to (min,max) \in [exact_min, exact_max]. Outside of
     this range, the conversion int -> float is not exact, and the operation
     is more involved. *)
  let exact_min, exact_max =
    if single_precision
    then single_min_exact_integer_d, single_max_exact_integer_d
    else double_min_exact_integer_d, double_max_exact_integer_d
  in
  (* We find the integer range included in [f] *)
  let min = Fval.F.to_float min in
  let max = Fval.F.to_float max in
  if exact_min < min && max < exact_max then
    (* Round to integers in the proper direction: discard the non-floating-point
       values on each extremity. *)
    let min = ceil min in
    let max = floor max in
    let conv f = try  Some (Z.of_float f) with Z.Overflow -> None in
    let r = inject_range (conv min) (conv max) in
    (* Kernel.result "Cast I->F inv:  %a -> %a@." pretty f pretty r; *)
    r
  else top (* Approximate *)

let cast_int_to_float_inverse ~single_precision f =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  let sc = Z.max Z.one (Z.of_int (Int_set.get_small_cardinal ())) in
  let prec = if single_precision then CV.Single else CV.Double in
  let exact_min, exact_max =
    if single_precision
    then single_min_exact_integer_d, single_max_exact_integer_d
    else double_min_exact_integer_d, double_max_exact_integer_d
  in
  let run_cv cv_f =
    match CV.iv_cast_int_to_float_inverse sc prec cv_f with
    | None -> bottom
    | Some (CV.ISet []) -> bottom
    | Some (CV.ISet [ x ]) -> inject_singleton x
    | Some (CV.ISet (hd :: tl)) ->
      inject_int
        (List.fold_left
           (fun acc x -> Int_val.join acc (Int_val.inject_singleton x))
           (Int_val.inject_singleton hd) tl)
    | Some (CV.ITop t) ->
      inject_interval ~min:t.CV.min ~max:t.CV.max ~rem:t.CV.rem ~modu:t.CV.modu
    | Some (CV.IFloat32 _ | CV.IFloat64 _) -> top
  in
  match f with
  | Float fv ->
    (match Fval.min_and_max fv with
     | None, _ ->
       run_cv (if single_precision then CV.IFloat32 CV.FNaN else CV.IFloat64 CV.FNaN)
     | Some (b, e), nan ->
       let fb = Fval.F.to_float b and fe = Fval.F.to_float e in
       if exact_min < fb && fe < exact_max then
         let cfv = CV.FItv (fb, fe, nan) in
         run_cv (if single_precision then CV.IFloat32 cfv else CV.IFloat64 cfv)
       else top)
  | Int i when Int_val.is_zero i ->
    let z0 = CV.FItv (0.0, 0.0, false) in
    run_cv (if single_precision then CV.IFloat32 z0 else CV.IFloat64 z0)
  | Int _ -> run_cv (CV.ISet [ Z.one ])
  | Bottom -> bottom

let of_int i = inject_singleton (Z.of_int i)
let of_int64 i = inject_singleton (Z.of_int64 i)


(* This function always succeeds without alarms for C integers, because they
   always fit within a float32. *)
let cast_int_to_float fkind v =
  match fkind, v with
  | (Fval.Single | Fval.Double), Int i ->
    let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
    let prec = if fkind = Fval.Single then CV.Single else CV.Double in
    let ci =
      match Int_val.project_small_set i with
      | Some l -> CV.ISet l
      | None ->
        let min, max, rem, modu = Int_val.min_max_rem_modu i in
        CV.ITop { CV.min; max; rem; modu }
    in
    (match CV.iv_cast_int_to_float prec ci with
     | CV.IFloat32 CV.FNaN | CV.IFloat64 CV.FNaN -> inject_float Fval.nan
     | CV.IFloat32 (CV.FItv (b, e, nan)) | CV.IFloat64 (CV.FItv (b, e, nan)) ->
       inject_float (Fval.inject ~nan fkind (Fval.F.of_float b) (Fval.F.of_float e))
     | _ ->
       let min, max = min_and_max v in
       inject_float (Fval.cast_int_to_float fkind min max))
  | _ ->
    let min, max = min_and_max v in
    inject_float (Fval.cast_int_to_float fkind min max)

let reinterpret_as_float kind i =
  match i with
  | Bottom -> bottom
  | Float _ -> i
  | Int _ when is_zero i || is_bottom i -> i
  | Int _ ->
    let run prec fkind bits =
      let i_s = cast_int_to_int ~size:(Z.of_int bits) ~signed:true i in
      let neg_part = narrow i_s (inject_range None (Some Z.minus_one)) in
      let pos_part = narrow i_s (inject_range (Some Z.zero) None) in
      let eval part =
        if is_bottom part then bottom
        else
          CV_ival.of_cv ~fkind
            (CV_ival.CV.iv_reinterpret_as_float prec (CV_ival.to_cv part))
      in
      join (eval neg_part) (eval pos_part)
    in
    match kind with
    | Cil_types.(FFloat | FFloat32) -> run CV_ival.CV.Single Fval.Single 32
    | Cil_types.(FDouble | FFloat64) -> run CV_ival.CV.Double Fval.Double 64
    | Cil_types.FLongDouble ->
      (* currently always imprecise *)
      top_float

let bitwise_int f_int v1 v2 =
  match v1, v2 with
  | Int i1, Int i2 -> inject_int (f_int i1 i2)
  | _, _ -> top

let bitwise_or = bitwise_int Int_val.bitwise_or
let bitwise_and = bitwise_int Int_val.bitwise_and
let bitwise_xor = bitwise_int Int_val.bitwise_xor

let bitwise_signed_not = function
  | Bottom -> bottom
  | Float _ -> top
  | Int i -> inject_int (Int_val.bitwise_signed_not i)

let bitwise_unsigned_not ~size = function
  | Bottom -> bottom
  | Float _ -> top
  | Int i -> inject_int (Int_val.bitwise_unsigned_not ~size i)

let bitwise_not ~size ~signed v =
  if signed then
    bitwise_signed_not v
  else
    bitwise_unsigned_not ~size v
