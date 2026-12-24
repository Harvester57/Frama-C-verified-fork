(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Abstract_interp

(* Represents the interval between [min] and [max], congruent to [rem] modulo
   [modulo]. A value of [None] for [min] (resp. [max]) represents -infinity
   (resp. +infinity). [modulo] is > 0, and [0 <= rem < modulo]. *)
type itv = { min: Z.t option;
             max: Z.t option;
             rem: Z.t;
             modu: Z.t; }

(* ------------------------------------------------------------------------ *)
(* Verified drop-in (Frama-C-Verification, dropin-integration/              *)
(* kernel_v11_patch). All lattice, interval arithmetic, cardinality,        *)
(* subdivision, and bit/sign reduction operations below delegate directly   *)
(* to Ival_core_rocq (extracted from ival-verified/, zero Admitted, zero    *)
(* axioms beyond the Rocq stdlib). Internal helpers call the verified       *)
(* operations directly rather than shadowed native definitions.             *)
(* ------------------------------------------------------------------------ *)

module Verified = Frama_c_verified_cores.Ival_core_rocq

let to_v t = { Verified.min = t.min; max = t.max; rem = t.rem; modu = t.modu }
let of_v (v : Verified.itv) =
  { min = v.Verified.min; max = v.Verified.max; rem = v.Verified.rem;
    modu = v.Verified.modu }
let of_v_bottom = function
  | Verified.Bottom -> `Bottom
  | Verified.Value v -> `Value (of_v v)

let top = of_v Verified.top

(* ------------------------------ Datatype ---------------------------------- *)

let bound_compare x y =
  match x, y with
  | None, None -> 0
  | None, Some _ -> 1
  | Some _, None -> -1
  | Some x, Some y -> Z.compare x y

let compare t1 t2 =
  let r1 = bound_compare t1.min t2.min in
  if r1 <> 0 then r1
  else
    let r2 = bound_compare t1.max t2.max in
    if r2 <> 0 then r2
    else
      let r3 = Z.compare t1.rem t2.rem in
      if r3 <> 0 then r3
      else Z.compare t1.modu t2.modu

let equal t1 t2 = compare t1 t2 = 0

let hash_v_option = function
  | None -> 97
  | Some v -> Z.hash v

let hash t =
  hash_v_option t.min + 5501 * (hash_v_option t.max) +
  59 * (Z.hash t.rem) + 13031 * (Z.hash t.modu)

let pretty fmt t =
  let print_bound fmt = function
    | None -> Format.fprintf fmt "--"
    | Some v -> Z.pretty fmt v
  in
  Format.fprintf fmt "[%a..%a]%t"
    print_bound t.min
    print_bound t.max
    (fun fmt ->
       if Z.is_zero t.rem && Z.is_one t.modu then Format.fprintf fmt ""
       else Format.fprintf fmt ",%a%%%a" Z.pretty t.rem Z.pretty t.modu)

include Datatype.Make_with_collections
    (struct
      type t = itv
      let name = "int_interval"
      open Structural_descr
      let structural_descr =
        let s_int = Descr.str Z.datatype_descr in
        t_record [| pack (t_option s_int);
                    pack (t_option s_int);
                    Z.packed_descr;
                    Z.packed_descr |]
      let reprs = [ top ]
      let equal = equal
      let compare = compare
      let hash = hash
      let pretty = pretty
      let rehash = Datatype.identity
      let mem_project = Datatype.never_any_project
      let copy = Datatype.undefined
    end)

(* ------------------------------ Building ---------------------------------- *)

let fail min max r modu =
  let bound fmt = function
    | None -> Format.fprintf fmt "--"
    | Some(x) -> Z.pretty fmt x
  in
  Kernel.fatal "Ival: broken interval, min=%a max=%a r=%a modu=%a"
    bound min bound max Z.pretty r Z.pretty modu

(* Sanity check via verified well-formedness reflection (wf_bool). *)
let check ~min ~max ~rem ~modu =
  if not (Verified.wf_bool { Verified.min; max; rem; modu }) then
    let bound fmt = function
      | None -> Format.fprintf fmt "--"
      | Some x -> Z.pretty fmt x
    in
    Kernel.fatal "Ival: broken interval, min=%a max=%a r=%a modu=%a"
      bound min bound max Z.pretty rem Z.pretty modu

let unwrap_or_fail min max rem modu = function
  | Verified.Value v -> of_v v
  | Verified.Bottom -> fail min max rem modu

(* Fast verified constructor: callers check congruence via [check] when needed;
   [Verified.make_or_bottom] enforces [min <= max] in O(1). *)
let make ~min ~max ~rem ~modu =
  unwrap_or_fail min max rem modu (Verified.make_or_bottom min max rem modu)

let inject_singleton e = of_v (Verified.inject_singleton e)

let inject_range min max = of_v (Verified.inject_range min max)

(* ---------------------------------- Utils --------------------------------- *)

let min_and_max t = t.min, t.max

let min_max_rem_modu t = t.min, t.max, t.rem, t.modu

let mem i t = Verified.mem i (to_v t)

let cardinal t = Verified.cardinal (to_v t)

(* --------------------------------- Lattice -------------------------------- *)

let is_included t1 t2 = Verified.is_included (to_v t1) (to_v t2)

let join t1 t2 = of_v (Verified.join (to_v t1) (to_v t2))

(* Verified gap-checked under-approximation of union (fixes #442). *)
let link t1 t2 = of_v (Verified.link (to_v t1) (to_v t2))

let narrow t1 t2 = of_v_bottom (Verified.narrow (to_v t1) (to_v t2))

let meet = narrow

type widen_hint = Z.Set.t

(* The thresholds are computed exactly as the native [widen] does; the
   widening itself is Ival_core's. *)
let widen ?(size=Z.zero) ?(hint = Z.Set.empty) t1 t2 =
  if equal t1 t2 then t2
  else
    let thresholds =
      if Z.gt size 128z then Z.Set.empty
      else if Z.is_zero size then hint
      else
        let ssize = size in
        Z.Set.(union hint
                 (of_list Z.[ neg (two_power (pred ssize));
                              pred (two_power (pred ssize));
                              pred (two_power ssize); ]))
    in
    of_v (Verified.widen (Z.Set.elements thresholds) (to_v t1) (to_v t2))

let intersects v1 v2 = Verified.intersects (to_v v1) (to_v v2)

let cardinal_less_than t n =
  let c = match cardinal t with
    | None -> raise Not_less_than
    | Some c -> c
  in
  if Z.leq c (Z.of_int n)
  then Z.to_int c (* This is smaller than the original [n] *)
  else raise Not_less_than

let cardinal_zero_or_one t = Verified.cardinal_zero_or_one (to_v t)

let diff_if_one v rem = of_v_bottom (Verified.diff_if_one (to_v v) (to_v rem))
let diff = diff_if_one

let complement_under ~min ~max t =
  of_v_bottom (Verified.complement_under min max (to_v t))

(** execute [f] on [inf], [inf + step], ... *)
let fold_aux f ~inf ~sup ~step acc =
  let open Z in
  let nb_loop = ediv (sub sup inf) step in
  let rec fold_incr ~counter ~inf acc =
    if equal counter 1000z then
      feedback_approximation "enumerating %a integers" pretty nb_loop;
    if leq inf sup then begin
      fold_incr ~counter:(succ counter) ~inf:(add step inf) (f inf acc)
    end else acc
  in
  let rec fold_decr ~counter ~sup acc =
    if equal counter 1000z then
      feedback_approximation "enumerating %a integers" pretty nb_loop;
    if leq inf sup then begin
      fold_decr ~counter:(succ counter) ~sup:(add step sup) (f sup acc)
    end else acc
  in
  if leq zero step
  then fold_incr ~counter:zero ~inf acc
  else fold_decr ~counter:zero ~sup acc

let fold_int ?(increasing=true) f t acc =
  match t.min, t.max with
  | None, _ | _, None -> raise Error_Top
  | Some inf, Some sup ->
    let step = if increasing then t.modu else Z.neg t.modu in
    fold_aux f ~inf ~sup ~step acc

let fold_enum f v acc =
  fold_int (fun x acc -> f (inject_singleton x) acc) v acc

let to_seq ?(increasing=true) t =
  let start, is_before_last =
    match t.min, t.max with
    | Some l, Some u -> if increasing then l, Z.geq u else u, Z.leq l
    | Some l, None when increasing -> l, fun _ -> true (* Infinite sequence *)
    | None, Some u when not increasing -> u, fun _ -> true (* Infinite sequence *)
    | _ -> raise Error_Top
  in
  let next = if increasing then Z.add else Z.sub in
  let rec aux i () =
    if is_before_last i
    then Seq.Cons (i, aux (next i t.modu))
    else Seq.Nil
  in
  aux start


(* ------------------------------ Arithmetics ------------------------------- *)

let add_singleton_int i t = of_v (Verified.add_singleton_int i (to_v t))

let add t1 t2 = of_v (Verified.add (to_v t1) (to_v t2))

let add_under t1 t2 = of_v_bottom (Verified.add_under (to_v t1) (to_v t2))

let neg t = of_v (Verified.neg (to_v t))

let abs t = of_v (Verified.abs (to_v t))

let scale f t = of_v (Verified.scale f (to_v t))

let scale_div ~pos f v =
  assert (not (Z.is_zero f));
  of_v (Verified.scale_div pos f (to_v v))

let scale_div_under ~pos f v =
  assert (not (Z.is_zero f));
  of_v_bottom (Verified.scale_div_under pos f (to_v v))

let scale_rem ~pos f t =
  assert (not (Z.is_zero f));
  of_v (Verified.scale_rem pos f (to_v t))

let c_rem t1 t2 = of_v_bottom (Verified.c_rem (to_v t1) (to_v t2))

let mul t1 t2 = of_v (Verified.mul (to_v t1) (to_v t2))

let div t1 t2 = of_v_bottom (Verified.div (to_v t1) (to_v t2))
let ediv t1 t2 = of_v_bottom (Verified.ediv (to_v t1) (to_v t2))


(* ----------------------------------- Misc --------------------------------- *)

let cast ~size ~signed t = of_v (Verified.cast size signed (to_v t))

(* Verified subdivision: raises Can_not_subdiv on singletons & unbounded
   intervals instead of producing inverted [min > max] intervals (fixes #442). *)
let subdivide t =
  match Verified.subdivide (to_v t) with
  | None -> raise Can_not_subdiv
  | Some (a, b) -> of_v a, of_v b

(* Verified sign reduction: eliminates inverted all_positives/all_negatives
   guards and bound-expansion defects (fixes #442). *)
let reduce_sign t b = of_v_bottom (Verified.reduce_sign (to_v t) b)

let reduce_bit i t b =
  of_v_bottom (Verified.reduce_bit (Z.of_int i) (to_v t) b)
