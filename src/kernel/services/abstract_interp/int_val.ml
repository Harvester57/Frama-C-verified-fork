(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Abstract_interp

let small_cardinal = Int_set.get_small_cardinal

type widen_hint = Z.Set.t

(* --------------------------------- Datatype ------------------------------- *)

type int_val =
  | Set of Int_set.t
  | Itv of Int_interval.t

let hash = function
  | Set s -> Int_set.hash s
  | Itv i -> Int_interval.hash i

let compare e1 e2 =
  match e1, e2 with
  | Set s1, Set s2 -> Int_set.compare s1 s2
  | Itv i1, Itv i2 -> Int_interval.compare i1 i2
  | _, Set _ -> 1
  | Set _, _ -> -1

let equal e1 e2 = compare e1 e2 = 0

let pretty fmt = function
  | Itv i -> Int_interval.pretty fmt i
  | Set s -> Int_set.pretty fmt s

include Datatype.Make_with_collections
    (struct
      type t = int_val
      let name = "int_val"
      open Structural_descr
      let structural_descr =
        t_sum
          [| [| Int_set.packed_descr |];
             [| Int_interval.packed_descr |] |]
      let reprs = [ Itv Int_interval.top ]
      let equal = equal
      let compare = compare
      let hash = hash
      let pretty = pretty
      let rehash x = x
      let mem_project = Datatype.never_any_project
      let copy = Datatype.undefined
    end)

(* ------------------------------- Constructors ----------------------------  *)

let zero = Set Int_set.zero
let one = Set Int_set.one
let minus_one = Set Int_set.minus_one
let zero_or_one = Set Int_set.zero_or_one

let positive_integers = Itv (Int_interval.inject_range (Some Z.zero) None)
let negative_integers = Itv (Int_interval.inject_range None (Some Z.zero))

(* Computes [min], [max], [rem] and [modu] from an integer set. *)
let make_top_from_set s =
  let min = Int_set.min s in
  let rem, modu =
    if Int_set.cardinal s = 1
    then Z.zero, min
    else
      let modu =
        Int_set.fold (fun x acc -> Z.gcd (Z.sub x min) acc) s Z.zero
      in
      Z.erem min modu, modu
  in
  let max = Some (Int_set.max s) in
  let min = Some min in
  min, max, rem, modu

let fold_int ?(increasing=true) f v acc =
  match v with
  | Itv i -> Int_interval.fold_int ~increasing f i acc
  | Set s -> Int_set.fold ~increasing f s acc

let to_seq ?(increasing=true) = function
  | Itv i -> Int_interval.to_seq ~increasing i
  | Set s -> Int_set.to_seq ~increasing s

(* -------------------------------- Accessors ------------------------------- *)

let min_int = function
  | Itv i -> fst (Int_interval.min_and_max i)
  | Set s -> Some (Int_set.min s)

let max_int = function
  | Itv i -> snd (Int_interval.min_and_max i)
  | Set s -> Some (Int_set.max s)

let min_and_max = function
  | Set s -> Some (Int_set.min s), Some (Int_set.max s)
  | Itv i -> Int_interval.min_and_max i

let min_max_rem_modu = function
  | Set s -> make_top_from_set s
  | Itv i -> Int_interval.min_max_rem_modu i

exception Not_Singleton
let project_int = function
  | Set s ->
    if Int_set.cardinal s = 1 then Int_set.min s else raise Not_Singleton
  | Itv _ -> raise Not_Singleton

let is_small_set = function
  | Set _ -> true
  | Itv _ -> false

(* ----------------------------- Cardinality -------------------------------- *)

let is_singleton = function
  | Itv _ -> false
  | Set s -> Int_set.cardinal s = 1

let cardinal_estimate ~size = function
  | Set s -> Z.of_int (Int_set.cardinal s)
  | Itv i -> Option.value ~default:(Z.two_power size) (Int_interval.cardinal i)

(* ------------------------------------------------------------------------ *)
(* Verified drop-in (Frama-C-Verification, dropin-integration/              *)
(* kernel_v11_patch). All lattice, interval/set arithmetic, shift,          *)
(* cardinality, subdivision, extraction, complement, comparison, cast, and  *)
(* precise MSB-to-LSB bitwise operations below delegate directly to         *)
(* Cvalue_core_rocq (extracted from cvalue-verified/), dynamically          *)
(* respecting Int_set.get_small_cardinal () (-eva-ilevel).                  *)
(* ------------------------------------------------------------------------ *)

module CV = Frama_c_verified_cores.Cvalue_core_rocq

let cv_z8 = Z.of_int 8
let cv_sc () =
  let n = small_cardinal () in
  if n = 8 then cv_z8 else Z.max Z.one (Z.of_int n)

let mk_singleton x = Set (Int_set.inject_singleton x)

let to_cv = function
  | Set s -> CV.ISet (Int_set.to_list s)
  | Itv i ->
    let min, max, rem, modu = Int_interval.min_max_rem_modu i in
    CV.ITop { CV.min; max; rem; modu }

let of_cv_or_bottom = function
  | CV.ISet [] -> `Bottom
  | CV.ISet [ x ] -> `Value (mk_singleton x)
  | CV.ISet l -> `Value (Set (Int_set.inject_list l))
  | CV.ITop t ->
    `Value (Itv (Int_interval.make ~min:t.CV.min ~max:t.CV.max
                   ~rem:t.CV.rem ~modu:t.CV.modu))
  | CV.IFloat32 _ | CV.IFloat64 _ -> `Value (Itv Int_interval.top)

let of_cv_val iv =
  match of_cv_or_bottom iv with
  | `Value v -> v
  | `Bottom -> Itv Int_interval.top

let crel_of : Cil_types.relation -> CV.crel = function
  | Cil_types.Rlt -> CV.CLt
  | Cil_types.Rle -> CV.CLe
  | Cil_types.Rgt -> CV.CGt
  | Cil_types.Rge -> CV.CGe
  | Cil_types.Req -> CV.CEq
  | Cil_types.Rneq -> CV.CNe

let ctruth_of = function
  | CV.CTTrue -> True
  | CV.CTFalse -> False
  | CV.CTUnknown -> Unknown

let top = of_cv_val CV.iv_top

let inject_singleton e =
  of_cv_val (CV.iv_inject_singleton (cv_sc ()) e)

let inject_range min max =
  match of_cv_or_bottom (CV.iv_inject_range (cv_sc ()) min max) with
  | `Value v -> v
  | `Bottom -> assert false

let inject_interval ~min ~max ~rem ~modu =
  assert (Z.geq rem Z.zero && Z.geq modu Z.one && Z.lt rem modu);
  match of_cv_or_bottom (CV.iv_inject_interval (cv_sc ()) min max rem modu) with
  | `Value v -> v
  | `Bottom -> assert false

let make ~min ~max ~rem ~modu =
  Int_interval.check ~min ~max ~rem ~modu;
  match of_cv_or_bottom (CV.iv_inject_interval (cv_sc ()) min max rem modu) with
  | `Value v -> v
  | `Bottom -> assert false

let is_zero x = CV.iv_is_zero (to_cv x)
let contains_zero x = CV.iv_contains_zero (to_cv x)
let contains_non_zero x = CV.iv_contains_non_zero (to_cv x)
let project_small_set x = CV.iv_project_small_set (to_cv x)
let cardinal x = CV.api_iv_cardinal (to_cv x)
let cardinal_zero_or_one x = CV.iv_cardinal_zero_or_one (to_cv x)

let cardinal_less_than v n =
  match cardinal v with
  | None -> raise Not_less_than
  | Some c ->
    if Z.leq c (Z.of_int n)
    then Z.to_int c
    else raise Not_less_than

let cardinal_is_less_than v n =
  match cardinal v with
  | None -> false
  | Some c -> Z.leq c (Z.of_int n)

let is_included t1 t2 =
  t1 == t2 || CV.iv_is_included (to_cv t1) (to_cv t2)

let of_cv_opt_top = function
  | Some v -> of_cv_val v
  | None -> top

let share_if_equal orig res =
  if equal res orig then orig else res

let share_if_equal_ob orig = function
  | `Value res when equal res orig -> `Value orig
  | other -> other

(* Full congruence-preserving join across all Set/Itv combinations (Trap #6). *)
let join t1 t2 =
  share_if_equal t1
    (of_cv_opt_top (CV.api_iv_join_v2 (cv_sc ()) (to_cv t1) (to_cv t2)))

let narrow t1 t2 =
  share_if_equal_ob t1
    (of_cv_or_bottom (CV.iv_narrow (cv_sc ()) (to_cv t1) (to_cv t2)))
let meet = narrow

let intersects v1 v2 =
  match v1, v2 with
  | Itv _, Itv _ -> not (meet v1 v2 = `Bottom)
  | Set s1, Set s2 -> Int_set.intersects s1 s2
  | Set s, Itv itv | Itv itv, Set s ->
    Int_set.exists (fun i -> Int_interval.mem i itv) s

(* Diff / diff_if_one with Itv -> Set demotion when card = sc + 1 (Trap #7). *)
let diff_if_one value rem =
  of_cv_or_bottom (CV.api_iv_diff_if_one (cv_sc ()) (to_cv value) (to_cv rem))

let diff value rem =
  diff_if_one value rem

let widen ?size ?hint t1 t2 =
  let hints = match hint with None -> [] | Some s -> Z.Set.elements s in
  share_if_equal t2
    (of_cv_opt_top (CV.api_iv_widen_full (cv_sc ()) size hints (to_cv t1) (to_cv t2)))

let link v1 v2 =
  of_cv_val (CV.api_iv_link (cv_sc ()) (to_cv v1) (to_cv v2))

let complement_under ~size ~signed v =
  of_cv_or_bottom
    (CV.api_iv_complement_under (cv_sc ()) (Z.of_int size) signed (to_cv v))

let add_singleton i v =
  of_cv_val (CV.api_iv_add_singleton (cv_sc ()) i (to_cv v))

let add v1 v2 =
  of_cv_val (CV.api_iv_add_int_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let add_under v1 v2 =
  of_cv_or_bottom (CV.api_iv_add_under (cv_sc ()) (to_cv v1) (to_cv v2))

let neg v =
  of_cv_val (CV.api_iv_neg (cv_sc ()) (to_cv v))

let abs v =
  of_cv_val (CV.api_iv_abs (cv_sc ()) (to_cv v))

let scale f v =
  of_cv_val (CV.api_iv_scale (cv_sc ()) f (to_cv v))

let scale_div ~pos f v =
  assert (not (Z.is_zero f));
  of_cv_val (CV.api_iv_scale_div (cv_sc ()) pos f (to_cv v))

let scale_div_under ~pos f v =
  assert (not (Z.is_zero f));
  of_cv_or_bottom (CV.api_iv_scale_div_under (cv_sc ()) pos f (to_cv v))

let scale_rem ~pos f v =
  assert (not (Z.is_zero f));
  of_cv_val (CV.api_iv_scale_rem (cv_sc ()) pos f (to_cv v))

let mul v1 v2 =
  of_cv_val (CV.api_iv_mul_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let div v1 v2 =
  of_cv_or_bottom (CV.api_iv_div_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let c_rem v1 v2 =
  of_cv_or_bottom (CV.api_iv_c_rem_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let shift_left v1 v2 =
  of_cv_or_bottom (CV.api_iv_shift_left_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let shift_right v1 v2 =
  of_cv_or_bottom (CV.api_iv_shift_right_v2 (cv_sc ()) (to_cv v1) (to_cv v2))

let forward_comp op i1 i2 =
  ctruth_of (CV.iv_forward_comp_int (crel_of op) (to_cv i1) (to_cv i2))

(* Full backward comparison including Rneq small-set demotion (Trap #7). *)
let backward_comp_left op l r =
  of_cv_or_bottom
    (CV.api_iv_backward_comp_int_left_full
       (cv_sc ()) (crel_of op) (to_cv l) (to_cv r))

let create_all_values ~signed ~size =
  of_cv_val (CV.api_iv_create_all_values (cv_sc ()) signed (Z.of_int size))

let cast_int_to_int ~size ~signed value =
  (* Preserve physical sharing expected by Cvalue.V.to_int (cvalue.ml:427, Trap #13). *)
  share_if_equal value
    (of_cv_val (CV.iv_cast_int_to_int (cv_sc ()) size signed (to_cv value)))

let all_values ~size = function
  | Itv i ->
    let min, max, _, modu = Int_interval.min_max_rem_modu i in
    begin match min, max with
      | None, _ | _, None -> Z.is_one modu
      | Some mn, Some mx ->
        Z.is_one modu && Z.leq (Z.two_power size) (Z.length mn mx)
    end
  | Set s as v ->
    Z.leq (Z.two_power size) (Z.of_int (Int_set.cardinal s)) &&
    let siz = Z.to_int size in
    equal
      (cast_int_to_int ~size ~signed:false v)
      (create_all_values ~size:siz ~signed:false)

let subdivide v =
  match CV.api_iv_subdivide (cv_sc ()) (to_cv v) with
  | None -> raise Can_not_subdiv
  | Some (v1, v2) -> of_cv_val v1, of_cv_val v2

let extract_bits ~start ~stop = function
  | Set s -> Set (Int_set.map (Z.extract_bits ~start ~stop) s)
  | Itv _ as d ->
    try
      let dived = scale_div ~pos:true (Z.two_power start) d in
      let factor = Z.two_power (Z.length start stop) in
      scale_rem ~pos:true factor dived
    with Z.Overflow -> top

(* Verified precise MSB-to-LSB bitwise operations (Trap #8). *)
let bitwise_and v1 v2 =
  of_cv_val (CV.api_iv_bitwise_and_precise (cv_sc ()) (to_cv v1) (to_cv v2))

let bitwise_or v1 v2 =
  of_cv_val (CV.api_iv_bitwise_or_precise (cv_sc ()) (to_cv v1) (to_cv v2))

let bitwise_xor v1 v2 =
  of_cv_val (CV.api_iv_bitwise_xor_precise (cv_sc ()) (to_cv v1) (to_cv v2))

let bitwise_signed_not v =
  of_cv_val (CV.iv_bitwise_not (cv_sc ()) Z.zero true (to_cv v))

let bitwise_unsigned_not ~size v =
  of_cv_val (CV.iv_bitwise_not (cv_sc ()) (Z.of_int size) false (to_cv v))

let fold_enum f v acc = fold_int (fun x acc -> f (mk_singleton x) acc) v acc
