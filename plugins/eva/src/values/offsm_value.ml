(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Eval
open Cvalue
open Abstract_interp

module Bw = Frama_c_verified_eva_v10_cores.Bitwise_offsm_rocq

let store_redundant = false

(** Auxiliary functions *)

let default size =
  let default_v = V_Or_Uninitialized.initialized V.singleton_zero in
  V_Offsetmap.create_isotropic ~size default_v

(* This function creates a dummy validity, sufficient to read [size]
   bits starting from [start] *)
let enough_validity ~start ~size =
  Base.Known (0z, Z.add start (Z.pred size))

(* copy [size] bits from [start] in [o]. If [o] has size [size_o],
   [size+start <= size_o] must hold. *)
let basic_copy ?(start=Z.zero) ~size o =
  let validity = enough_validity ~start ~size in
  let offsets = Ival.inject_singleton start in
  match V_Offsetmap.copy_slice ~validity ~offsets ~size o with
  | `Bottom -> assert false
  | `Value r -> r

(* paste [src] of size [size_src] starting at [start] in [r]. If [r] has size
   [size_r], [size+start <= size_r] must hold. *)
let basic_paste ?(start=Z.zero) ~src ~size_src dst =
  let size = size_src in
  let validity = enough_validity ~start ~size in
  let exact = true in
  let offsets = Ival.inject_singleton start in
  let from = src in
  match V_Offsetmap.paste_slice ~validity ~exact ~from ~size ~offsets dst with
  | `Bottom -> assert false
  | `Value r -> r

(* Reads [size] bits starting at [start] in [o], as a single value *)
let basic_find ?(start=Z.zero) ~size o =
  let validity = enough_validity ~start ~size in
  let offsets = Ival.inject_singleton start in
  let v = V_Offsetmap.find ~validity ~offsets ~size o in
  let v = V_Or_Uninitialized.inject_or_bottom v in
  V_Or_Uninitialized.map (fun v -> V.reinterpret_as_int ~signed:false ~size v) v

(* Paste [v] of size [size] at position [start] in [o] *)
let basic_add ?(start=Z.zero) ~size v o =
  let validity = enough_validity ~start ~size in
  let offsets = Ival.inject_singleton start in
  let v = V_Or_Uninitialized.initialized v in
  match V_Offsetmap.update ~validity ~exact:true ~offsets ~size v o with
  | `Value m -> m
  | `Bottom -> assert false

let inject ~size v =
  V_Offsetmap.create ~size ~size_v:size (V_Or_Uninitialized.initialized v)


(** Verified BitwiseOffsm_core marshaling helpers *)

let vou_to_bw (v : V_Or_Uninitialized.t) : Bw.v_or_uninit =
  let vou_flags =
    { Bw.v_init = V_Or_Uninitialized.is_initialized v;
      Bw.v_esc = not (V_Or_Uninitialized.is_noesc v) }
  in
  let vv = V_Or_Uninitialized.get_v v in
  let vou_val =
    if V.is_bottom vv then Bw.VBot
    else if V.is_zero vv then Bw.VZero
    else
      try
        let i = V.project_ival vv in
        if Ival.is_bottom i then Bw.VBot
        else if Ival.is_float i && not (Ival.is_int i) then Bw.VTop
        else
          let mn, mx, r, m = Ival.min_max_r_mod i in
          let singleton =
            match mn, mx with
            | Some a, Some b -> Z.equal a b
            | _ -> false
          in
          let r, m =
            if singleton || Z.sign m <= 0 || Z.sign r < 0 || Z.compare r m >= 0
            then Z.zero, Z.one
            else r, m
          in
          Bw.mk_v_int mn mx r m
      with V.Not_based_on_null | Abstract_interp.Error_Bottom -> Bw.VTop
  in
  { Bw.vou_flags; Bw.vou_val }

let vou_of_bw (bv : Bw.v_or_uninit) : V_Or_Uninitialized.t =
  let v =
    match bv.Bw.vou_val with
    | Bw.VBot -> V.bottom
    | Bw.VZero -> V.singleton_zero
    | Bw.VTop -> V.top
    | Bw.VInt (lo, hi, rem, modu) ->
      let iv =
        match lo, hi with
        | Some a, Some b when Z.equal a b -> Ival.inject_singleton a
        | _ ->
          let m = if Z.sign modu <= 0 then Z.one else modu in
          let r = Z.erem rem m in
          Ival.inject_interval ~min:lo ~max:hi ~rem:r ~modu:m
      in
      V.inject_ival iv
  in
  V_Or_Uninitialized.make
    ~initialized:bv.Bw.vou_flags.Bw.v_init
    ~escaping:bv.Bw.vou_flags.Bw.v_esc
    v

let adjust_non_isotropic_vou (bv : Bw.v_or_uninit) (iso : bool) : Bw.v_or_uninit =
  if iso then { bv with Bw.vou_val = Bw.VInt (Some Z.zero, Some Z.one, Z.zero, Z.one) }
  else bv

let bw_vou_for_non_isotropic (bv : Bw.v_or_uninit) : Bw.v_or_uninit =
  adjust_non_isotropic_vou bv (Bw.vou_is_isotropic bv)

let bw_vou_for_slice (v : V_Or_Uninitialized.t) : Bw.v_or_uninit =
  let bv = vou_to_bw v in
  if V_Or_Uninitialized.is_isotropic v then bv
  else bw_vou_for_non_isotropic bv


(** Reading a given bit *)

let decode_bit = function
  | Bw.BitZero -> `Zero
  | Bw.BitOne -> `One
  | Bw.BitZeroOne -> `ZeroOne

(* BitwiseOffsm_core (#36): route read_bit through verified api_ov_read_bit so
   uninitialized, escaping, and bottom bits soundly yield `ZeroOne rather than
   collapsing to `Zero. *)
let read_bit o bit =
  let v = basic_find ~start:bit ~size:Z.one o in
  let bw_o = Bw.api_ov_inject Z.one (vou_to_bw v) in
  decode_bit (Bw.api_ov_read_bit (Machine.little_endian ()) bw_o Z.zero)

(** Decompose the range [b..e] (inclusive) of [o] into ranges of consecutive
    equal bits. *)
let explode_range o (b, e) =
  (* result. only [b..e] will be modified *)
  let r = ref o in
  let bit i = read_bit o (Z.of_int i) in
  (* value + start of the constant interval *)
  let vstart = ref (bit b, b)  in
  (* Write the current value between [snd !vstart] and [i] inclusive *)
  let write_current i =
    let v, start = !vstart in
    let start = Z.of_int start in
    let size = Z.length start i in
    match v with
    | `Zero ->
      r := basic_add ~start ~size V.singleton_zero !r
    | `One ->
      let v = V.inject_int (Z.pred (Z.two_power size)) in
      r := basic_add ~start ~size v !r
    | `ZeroOne -> () (* keep the underlying value unchanged *)
  in
  for i = b+1 to e do
    let v = bit i in
    if v <> fst !vstart then begin (* previous interval finished, write it *)
      write_current (Z.of_int (i-1));
      vstart :=  (v, i);
    end
  done;
  write_current (Z.of_int e);
  !r

(** Decompose an offsetmap into ranges of consecutive equal bits. Non-constant
    subparts are left unchanged. *)
let explode o =
  let r = ref o in
  let aux (e, b) _ =
    r := explode_range !r (Z.to_int e, Z.to_int b)
  in
  V_Offsetmap.iter aux o;
  List.rev (V_Offsetmap.fold (fun r v acc -> (r, v) :: acc) !r [])

(** Subpart of an offsetmap (as understood by advanced iterators) *)
type offsm_range = V_Or_Uninitialized.t * Z.t * Rel.t

module V_OffsetmapSentinel = struct
  include Cvalue.V_Offsetmap
  let sentinel = Cvalue.V_Offsetmap.empty
end
module ExplodeRes = struct
  type t = (Int_Intervals_sig.itv  * offsm_range) list
  let sentinel = []
end

(* Cached version of {!explode} *)
module CacheExplode =
  Binary_cache.Arity_One(V_OffsetmapSentinel)(ExplodeRes)
let explode = CacheExplode.merge explode


(** Read the contents of a value with repetition (i.e. a range of
    an offsetmap) as a single value. *)
let extract size vv =
  let d = default size in
  let o = V_Offsetmap.add ~exact:true (Z.zero, Z.pred size) vv d in
  basic_find ~size o


(** Offsetmap operations on ranges *)

let equal_offsm_range (v1, s1, r1: offsm_range) (v2, s2, r2: offsm_range) =
  V_Or_Uninitialized.equal v1 v2 && Z.equal s1 s2 && Rel.equal r1 r2

(** Offsetmap as decomposed into a list of ranges *)
type offsm_as_list = ((Z.t * Z.t) * offsm_range) list

let restrict_range (lo, hi) (v, s, r) new_lo new_hi =
  let sl =
    Bw.mk_norm_slice lo hi (Rel.add_abs Z.zero r) s (bw_vou_for_slice v)
  in
  let sl' = Bw.slice_restrict sl new_lo new_hi in
  let rem' = Rel.sub_abs sl'.Bw.sl_rem Z.zero in
  ((sl'.Bw.sl_lo, sl'.Bw.sl_hi), (v, sl'.Bw.sl_modu, rem'))

let offsm_range_to_bw ((lo, hi), (v, s, r)) =
  Bw.mk_norm_slice lo hi (Rel.add_abs Z.zero r) s (bw_vou_for_slice v)

let offsm_list_to_bw (l : offsm_as_list) : Bw.offsetmap =
  List.map offsm_range_to_bw l

let rec merge_list (f: _ -> offsm_range -> offsm_range -> offsm_range) (l1: offsm_as_list) (l2: offsm_as_list) : offsm_as_list option =
  match l1, l2 with
  | [], [] -> Some []
  | [], _ :: _ | _ :: _, [] -> None
  | ((e1, b1 as i1), vv1) :: q1,
    ((e2, b2 as i2), vv2) :: q2 ->
    if not (Z.equal e1 e2) then None
    else if Z.equal b1 b2 then
      Option.map (fun tl -> (i1, f i1 vv1 vv2) :: tl) (merge_list f q1 q2)
    else if Z.lt b1 b2 then
      (* vv1 is shorter, split vv2 in two and normalize the shifted remainder
         modulo s2 via BitwiseOffsm_core (#35). *)
      let vv2' = restrict_range i2 vv2 (Z.succ b1) b2 in
      Option.map
        (fun tl -> (i1, f i1 vv1 vv2) :: tl)
        (merge_list f q1 (vv2' :: q2))
    else
      (* Reverse case: vv2 is shorter, split vv1 via verified slice_restrict. *)
      let vv1' = restrict_range i1 vv1 (Z.succ b2) b1 in
      Option.map
        (fun tl -> (i2, f i2 vv1 vv2) :: tl)
        (merge_list f (vv1' :: q1) q2)

let checked_aligned_size (bw1 : Bw.offsetmap) (bw2 : Bw.offsetmap) : Z.t option =
  Option.map (fun dom -> Bw.om_size dom) (Bw.ov_map2 (fun s1 _s2 -> s1) bw1 bw2)

let map2 f o1 o2 =
  let l1 = explode o1 in
  let l2 = explode o2 in
  let bw1 = offsm_list_to_bw l1 in
  let bw2 = offsm_list_to_bw l2 in
  (* BitwiseOffsm_core (#39): guard domain/width compatibility via verified
     Bw.ov_map2 so mismatched widths return None (-> Top) instead of raising
     Assert_failure. *)
  match checked_aligned_size bw1 bw2 with
  | None -> None
  | Some expected_size ->
    match merge_list f l1 l2 with
    | None -> None
    | Some l' ->
      let merged_size =
        match List.rev l' with
        | [] -> Z.zero
        | ((_, last_hi), _) :: _ -> Z.succ last_hi
      in
      if not (Z.equal merged_size expected_size) then None
      else
        let aux acc (i, vv) = V_Offsetmap.add ~exact:true i vv acc in
        Some (List.fold_left aux o1 l')


(** Bitwise, pointwise operations *)

(* This function detects if the [size] first bits of [(v, _size_v, off)] are
   all set to zero.
   TODO: currently, we make no attempt to return a precise answer when
   [v] is not zero, but its restriction to [size] bits with [off] offset
   would be. *)
let is_zero =
  let zero = V_Or_Uninitialized.initialized V.singleton_zero in
  (fun _size (v, _size_v, _off) -> V_Or_Uninitialized.equal zero v)

(* This function detects if the [size] first bits of [(v, _size_v, off)] are
   all set to one.
   TODO: currently, we make no attempt to return a precise answer when
   [off] is not [zero]. Also, we could improve the function by not creating
   V_Or_Uninitialized values, and instead directly reasoning on Ival. *)
let is_all_ones size (v, _size_v, off) =
  Rel.is_zero off &&
  let n = Z.pred (Z.two_power size) in
  let one = V_Or_Uninitialized.initialized (V.inject_int n) in
  V_Or_Uninitialized.equal one v

let lift f length (vv1: offsm_range) (vv2: offsm_range): offsm_range =
  let v1 = extract length vv1 in
  let v2 = extract length vv2 in
  (V_Or_Uninitialized.map2 f v1 v2, length, Rel.zero)

let same_concr (v1, _, _ as vv1: offsm_range) (vv2: offsm_range) =
  equal_offsm_range vv1 vv2 && V_Or_Uninitialized.cardinal_zero_or_one v1

let aux_or (b, e) (vv1: offsm_range) (vv2: offsm_range) =
  let size = Z.length b e in
  if is_zero size vv1 || is_all_ones size vv2 || same_concr vv1 vv2 then vv2
  else if is_zero size vv2 || is_all_ones size vv1 then vv1
  else
    lift V.bitwise_or size vv1 vv2

let aux_and (b, e) (vv1: offsm_range) (vv2: offsm_range) =
  let size = Z.length b e in
  if is_zero size vv1 || is_all_ones size vv2 || same_concr vv1 vv2 then vv1
  else if is_zero size vv2 || is_all_ones size vv1 then vv2
  else
    (*TODO: this ~signed may be dangerous if for some reason we get two values
      of inverse sign. extract_bits generate always positive integers, which
      is good. The good solution would be have V.bitwise_and to accept both
      signs simultaneously. *)
    lift V.bitwise_and size vv1 vv2

(* O is neutral for xor, and  v ^ v = 0 *)
let aux_xor (b, e) (vv1: offsm_range) (vv2: offsm_range) =
  let size = Z.length b e in
  if is_zero size vv1 then vv2
  else if is_zero size vv2 then vv1
  else if same_concr vv1 vv2 then
    (V_Or_Uninitialized.initialized V.singleton_zero, Z.one, Rel.zero)
  else lift V.bitwise_xor size vv1 vv2

let bitwise_or = map2 aux_or
let bitwise_and = map2 aux_and
let bitwise_xor = map2 aux_xor

module V_OffsetmapOptSentinel = struct
  type t = Cvalue.V_Offsetmap.t option
  let sentinel = None
end

module CacheOr =
  Binary_cache.Arity_Two
    (V_OffsetmapSentinel)(V_OffsetmapSentinel)(V_OffsetmapOptSentinel)
module CacheAnd =
  Binary_cache.Arity_Two
    (V_OffsetmapSentinel)(V_OffsetmapSentinel)(V_OffsetmapOptSentinel)
module CacheXor =
  Binary_cache.Arity_Two
    (V_OffsetmapSentinel)(V_OffsetmapSentinel)(V_OffsetmapOptSentinel)

let bitwise_or  = CacheOr.merge  bitwise_or
let bitwise_and = CacheAnd.merge bitwise_and
let bitwise_xor = CacheXor.merge bitwise_xor


(** Shifts *)

type shift_direction = Left | Right

(* The value of the sign bit, routed through BitwiseOffsm_core.ov_sign_bit. *)
let sign_bit size offsm =
  let le = Machine.little_endian () in
  let sb_pos = if le then Z.pred size else Z.zero in
  let sign_v = basic_find ~start:sb_pos ~size:Z.one offsm in
  let bw_sb = Bw.api_ov_inject Z.one (vou_to_bw sign_v) in
  Bw.ov_sign_bit le Z.one bw_sb

(* Creates an offsetmap of size [size] filled with the sign bit of [offsm].
   BitwiseOffsm_core (#37): routes through verified Bw.ov_sign_bit and
   Bw.ov_signed_default so indeterminate/uninitialized/bottom sign bits yield
   sound V_Or_Uninitialized.top instead of synthesizing initialized BOTVALUE. *)
let decode_signed_default ~size = function
  | [] -> default size
  | s :: _ ->
    let vou = vou_of_bw s.Bw.sl_val in
    if V_Or_Uninitialized.is_isotropic vou then
      V_Offsetmap.create_isotropic ~size vou
    else
      V_Offsetmap.create ~size ~size_v:s.Bw.sl_modu vou

let signed_default ~size ~size_offsm offsm =
  let le = Machine.little_endian () in
  let sb_vou = sign_bit size_offsm offsm in
  decode_signed_default ~size
    (Bw.ov_signed_default le size Z.one (Bw.api_ov_inject Z.one sb_vou))

let shift ~size ~signed offsm shift_direction n =
  let result =
    if signed && shift_direction = Right
    then signed_default ~size ~size_offsm:size offsm
    else default size
  in
  if Z.lt n Z.zero || Z.geq n size
  then result (* Undefined behavior: we don't care about the result. *)
  else
    let size_copy = Z.sub size n in
    let little_endian = Machine.little_endian () in
    let start_copy, start_paste =
      if (shift_direction = Left) = little_endian
      then Z.zero, n
      else n, Z.zero
    in
    let data = basic_copy ~start:start_copy ~size:size_copy offsm in
    basic_paste ~start:start_paste ~src:data ~size_src:size_copy result

(** Casts *)

let cast ~old_size ~new_size ~signed offsm =
  let little_endian = Machine.little_endian () in
  if Z.equal old_size new_size then offsm
  else if Z.lt new_size old_size then (* Truncation *)
    let start = if little_endian then Z.zero else Z.sub old_size new_size in
    basic_copy ~start ~size:new_size offsm
  else (* Extension *)
    let result =
      if signed
      then signed_default ~size:new_size ~size_offsm:old_size offsm
      else default new_size
    in
    let start = if little_endian then Z.zero else Z.sub new_size old_size in
    basic_paste ~start ~src:offsm ~size_src:old_size result


(** Binary not *)

let bnot o =
  let aux itv (v, s, rel) o =
    let v' = V_Or_Uninitialized.map V.bitwise_signed_not v in
    V_Offsetmap.add ~exact:true itv (v', s, rel) o
  in
  V_Offsetmap.fold aux o o


(** Datatype *)

type offsm_or_top = O of V_Offsetmap.t | Top

module Datatype_Offsm_or_top = Datatype.Make_with_collections(struct
    type t = offsm_or_top
    let name = "Eval_offsm.offsm_or_top"
    let rehash = Datatype.identity
    let structural_descr =
      Structural_descr.t_sum [| [| V_Offsetmap.packed_descr |] |]
    let reprs = [Top; O (List.hd V_Offsetmap.reprs)]
    let compare o1 o2 = match o1, o2 with
      | Top, Top -> 0
      | O o1, O o2 -> V_Offsetmap.compare o1 o2
      | O _, Top -> -1
      | Top, O _ -> 1
    let equal = Datatype.from_compare
    let hash = function
      | Top -> 7895
      | O o -> V_Offsetmap.hash o
    let copy = Datatype.undefined
    let pretty fmt = function
      | Top -> Format.pp_print_string fmt "TopO"
      | O o -> Format.fprintf fmt "O @[%a@]" V_Offsetmap.pretty o
    let mem_project = Datatype.never_any_project
  end)


module Offsm
  : Abstract_value.Leaf with type t = offsm_or_top and type context = unit
= struct
  include Datatype_Offsm_or_top

  type context = unit
  let context = Abstract_context.Leaf (module Unit_context)

  let pretty_typ typ fmt = function
    | Top as o -> pretty fmt o
    | O o ->
      Format.fprintf fmt "O @[%a@]"
        (V_Offsetmap.pretty_generic ?typ ()) o

  let top = Top

  let is_included o1 o2 = match o1, o2 with
    | _, Top -> true
    | O o1, O o2 -> V_Offsetmap.is_included o1 o2
    | Top, O _ -> false

  let join o1 o2 = match o1, o2 with
    | Top, _ | _, Top -> Top
    | O o1, O o2 -> O (V_Offsetmap.join o1 o2)

  let narrow o1 o2 = match o1, o2 with
    | Top, o | o, Top -> `Value o
    | O o1, O o2 ->
      V_Offsetmap.narrow_reinterpret o1 o2 >>-: (fun o -> O o)

  (* Simple values cannot be injected because we do not known their type
     (hence size in bits *)
  let zero = Top
  let top_int = Top

  let inject_int typ i =
    try
      let size = Z.of_int (Cil.bitsSizeOf typ) in
      O (inject ~size (V.inject_int i))
    with Cil.SizeOfError _ -> Top

  let assume_non_zero v = `Unknown v
  let assume_bounded _ _ v = `Unknown v
  let assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v
  let assume_aligned _ v = `Unknown v
  let assume_comparable _ v1 v2 = `Unknown (v1, v2)

  let constant _context e _c =
    if store_redundant then
      match Eva_ast.fold_to_integer e with
      | Some i -> inject_int e.typ i
      | None -> Top
    else Top

  let resolve_functions _ = `Top, true (* TODO: extract value *)
  let replace_base substitution = function
    | Top -> Top
    | O offsm ->
      let f v = snd (Cvalue.V_Or_Uninitialized.replace_base substitution v) in
      O (Cvalue.V_Offsetmap.map_on_values f offsm)

  let forward_unop _context _typ op o =
    let o' = match o, op with
      | Top, _ | _, (Eva_ast.Neg | LNot) -> Top
      | O o, BNot -> O (bnot o)
    in
    `Value o'

  let forward_binop _context _typ op o1 o2 =
    let o' =
      match o1, o2, op with
      | O _o1, O _o2, (Eva_ast.Shiftlt | Shiftrt) ->
        (* It is inconvenient to handle shift here, because we need a
           constant for o2 *)
        Top
      | O o1, O o2, BAnd ->
        Option.fold ~none:Top ~some:(fun o -> O o) (bitwise_and o1 o2)
      | O o1, O o2, BOr ->
        Option.fold ~none:Top ~some:(fun o -> O o) (bitwise_or o1 o2)
      | O o1, O o2, BXor ->
        Option.fold ~none:Top ~some:(fun o -> O o) (bitwise_xor o1 o2)
      | _ -> Top
    in
    `Value o'

  let backward_binop _context ~input_type:_ ~resulting_type:_
      _op ~left:_ ~right:_ ~result:_ =
    `Value (None, None)

  let backward_unop _context ~typ_arg:_ _unop ~arg:_ ~res:_ = `Value None

  let backward_cast _context ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ =
    `Value None

  let rewrap_integer _context _range o = o

  let forward_cast _context ~src_type ~dst_type o =
    let open Eval_typ in
    match o, src_type, dst_type with
    | O o, (TSInt src | TSPtr src), (TSInt dst | TSPtr dst) ->
      let old_size = Z.of_int src.i_bits in
      let new_size = Z.of_int dst.i_bits in
      let signed = src.i_signed in
      `Value (O (cast ~old_size ~new_size ~signed o))
    | _ -> `Value Top

  let key = Structure.Key_Value.create_key "offsetmap_value"
end

(* -------------------------------------------------------------------------- *)
(*          Reduced product between Cvalues and Offsetmaps values             *)
(* -------------------------------------------------------------------------- *)

let size typ = Z.of_int (Cil.bitsSizeOf typ)

(* Extract an offsetmap from a pair, by converting the value when needed. *)
let to_offsm typ v = function
  | Top -> inject ~size:(size typ) v
  | O o -> o

(* Refine the cvalue according to the contents of the offsetmap. *)
let strengthen_v typ v offsm : Cvalue.V.t or_bottom =
  let size = size typ in
  (* TODO: this should be done by the transfer function itself... *)
  let v = Cvalue_forward.reinterpret typ v in
  let v_o = V_Or_Uninitialized.get_v (basic_find ~size offsm) in
  let v_o = Cvalue_forward.reinterpret typ v_o in
  let v = V.narrow v v_o in
  if V.is_bottom v then `Bottom else `Value v

let () = Abstractions.Hooks.register @@ fun (module Abstraction) ->
  let module Val = Abstraction.Val in
  match Val.get Main_values.CVal.key, Val.get Offsm.key with
  | None, _ | _, None -> (module Abstraction)
  | Some get_cvalue, Some get_offsm ->
    let module Value = struct
      include Abstraction.Val

      let set_cvalue = set Main_values.CVal.key
      let set_offsm = set Offsm.key

      let to_offsm typ t = to_offsm typ (get_cvalue t) (get_offsm t)

      (* Ensure that the offsetmap component is not empty. *)
      let strengthen_offsm typ t = set_offsm (O (to_offsm typ t)) t

      (* Refine the cvalue component according to the offsetmap component. *)
      let strengthen_v typ t =
        match get_offsm t with
        | Top -> `Value t
        | O o ->
          let* v = strengthen_v typ (get_cvalue t) o in
          `Value (set_cvalue v t)

      let forward_unop context typ op t =
        match op with
        | Eva_ast.BNot ->
          let t = strengthen_offsm typ t in
          let* t = forward_unop context typ op t in
          strengthen_v typ t
        | _ -> forward_unop context typ op t

      let forward_binop context typ op l r =
        match op with
        | Eva_ast.BAnd | BOr | BXor ->
          let l = strengthen_offsm typ l
          and r = strengthen_offsm typ r in
          let* t = forward_binop context typ op l r in
          strengthen_v typ t
        | Shiftlt | Shiftrt ->
          let* p = forward_binop context typ op l r in
          begin
            try
              let i = get_cvalue r |> V.project_ival |> Ival.project_int in
              let size = size typ in
              let signed = Bit_utils.is_signed_int_enum_pointer typ in
              let dir = if op = Shiftlt then Left else Right in
              let offsm = shift ~size ~signed (to_offsm typ l) dir i in
              `Value (set_offsm (O offsm) p)
            with V.Not_based_on_null | Ival.Not_Singleton_Int -> `Value p
          end
        | _ -> forward_binop context typ op l r
    end in
    (module struct
      include Abstraction
      module Val = Value
    end)
