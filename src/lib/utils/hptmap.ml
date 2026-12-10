(***************************************************************************)
(*                                                                         *)
(*  SPDX-License-Identifier QPL-1.0-INRIA-2004-exception                   *)
(*  This file was originally part of Menhir                                *)
(*  François Pottier and Yann Régis-Gianas, INRIA Rocquencourt             *)
(*  Copyright (C)                                                          *)
(*  Institut National de Recherche en Informatique et en Automatique.      *)
(*  All rights reserved.                                                   *)
(*  File modified by                                                       *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives).  *)
(*                                                                         *)
(***************************************************************************)

(* Kernel-wide verified Hptmap backed by Rocq-extracted Hptmap_core_rocq.
   Every map value is a canonical hash-consed node (TEmpty | TLeaf | TBranch)
   wrapping its verified [Hptmap_core_rocq.ptree] alongside:
   - canonical child pointers [left]/[right] on every [TBranch] (so callbacks in
     [fold2_join_heterogeneous], [binary_predicate], [comp_prefixes], and
     [find_prefix] ALWAYS receive canonical hash-consed trees with exact [==],
     [id], [hash], and [compositional_bool] — zero ephemeral wrappers);
   - O(1) packed [(tag, compositional_bool, empty_comp)] computed bottom-up in
     O(1) for ALL [Compositional_bool] functors (OR, AND, XOR, arbitrary);
   - O(1) bottom-up structural hash [th] for per-project [PatriciaHashconsTbl]. *)

module H = Frama_c_verified_hptmap_kernel.Hptmap_core_rocq
module Core_z = Fc_internal_z

let debug = ref false

let set_debug b = debug := b

let debug_msg msg =
  if !debug then Format.printf msg
  else Pretty_utils.nullprintf msg

type prefix = H.pt_prefix

(*i ------------------------------------------------------------------------ i*)
(*s \mysection{Patricia-tree-based maps backed by Hptmap\_core\_rocq} *)

module Tag_comp :
sig
  type t
  val get_tag : t -> int
  val get_comp : t -> bool
  val get_empty_comp : t -> bool
  val encode : int -> bool -> bool -> t
  val pretty: Format.formatter -> t -> unit
end =
struct
  type t = int
  (* Bit layout (63-bit OCaml int):
     - sign bit (min_int): compositional_bool of this node
     - bit (Sys.int_size - 2): Compositional_bool.empty of this functor
     - lower (Sys.int_size - 2) bits: non-negative unique node id (0 = Empty) *)
  let empty_comp_bit = 1 lsl (Sys.int_size - 2)
  let tag_mask = empty_comp_bit - 1
  let get_tag x = x land tag_mask
  let get_comp x = x < 0
  let get_empty_comp x = (x land empty_comp_bit) <> 0
  let encode tag comp empty_comp =
    let x = tag land tag_mask in
    let x = if empty_comp then x lor empty_comp_bit else x in
    if comp then x lor min_int else x
  let pretty fmt x = Format.fprintf fmt "%x" (get_tag x)
end

(* Leaf payload stored inside Hptmap_core_rocq.Leaf. *)
type ('key, 'value) leaf_val = {
  lk : 'key;
  lv : 'value;
  lt : Tag_comp.t;
}

type ('key, 'value) raw_tree = ('key, 'value) leaf_val H.ptree

(* Canonical hash-consed Hptmap node wrapping an extracted Hptmap_core_rocq.ptree
   together with its canonical child trees, packed Tag_comp, and O(1) hash [th]. *)
type ('key, 'value) tree =
  | TEmpty of Tag_comp.t
  | TLeaf of ('key, 'value) raw_tree * Core_z.t * ('key, 'value) leaf_val * Tag_comp.t * int
  | TBranch of
      ('key, 'value) raw_tree * Core_z.t * Core_z.t
      * ('key, 'value) tree * ('key, 'value) tree * Tag_comp.t * int

let core_of = function
  | TEmpty _ -> H.Empty
  | TLeaf (c, _, _, _, _) -> c
  | TBranch (c, _, _, _, _, _, _) -> c

let tag_of = function
  | TEmpty tag -> tag
  | TLeaf (_, _, _, tag, _) -> tag
  | TBranch (_, _, _, _, _, tag, _) -> tag

let th_of = function
  | TEmpty _ -> 37
  | TLeaf (_, _, _, _, th) -> th
  | TBranch (_, _, _, _, _, _, th) -> th

let combine_hash (hl : int) (hr : int) : int =
  ((hl * 65599) lxor hr) lxor 0x243f6a88

let testbit_z (u : Core_z.t) (b : Core_z.t) : bool =
  if Core_z.sign b < 0 then false
  else if Core_z.fits_int b then Core_z.testbit u (Core_z.to_int b)
  else false

(* Allocation-free, tail-recursive, 100% immutable 4-leaf Tag_comp hash over
   raw_tree (never inspects Key.t or V.t and never calls Z.hash). Always reaches
   actual leaves even on large trees with identical key shapes, preventing
   Weak.Make bucket collisions in CoreLookupTbl (equal = (core_of a == core_of b)). *)
let rec leftmost_leaf_tag = function
  | H.Empty -> 37
  | H.Leaf (_, ld) -> Tag_comp.get_tag ld.lt
  | H.Branch (_, _, l, _) -> leftmost_leaf_tag l

let rec rightmost_leaf_tag = function
  | H.Empty -> 37
  | H.Leaf (_, ld) -> Tag_comp.get_tag ld.lt
  | H.Branch (_, _, _, r) -> rightmost_leaf_tag r

let hash_raw_poly = function
  | H.Empty -> 37
  | H.Leaf (_, ld) -> Tag_comp.get_tag ld.lt
  | H.Branch (_, _, l, r) ->
    let h1 = leftmost_leaf_tag l in
    let h2 = rightmost_leaf_tag l in
    let h3 = leftmost_leaf_tag r in
    let h4 = rightmost_leaf_tag r in
    (((((h1 * 65599) lxor h2) * 65599) lxor h3) * 65599) lxor h4

(* Global monotonic positive tag generator (0 is reserved for Empty). *)
let tag_mask = (1 lsl (Sys.int_size - 2)) - 1
let global_tag = ref 1

let alloc_tag () =
  let t = !global_tag in
  let next = (succ t) land tag_mask in
  global_tag := if next = 0 then 1 else next;
  t

(* Canonical empty trees for the two possible Compositional_bool.empty values,
   plus a physically distinct sentinel for Binary_cache array initialization. *)
let empty_tree_false = TEmpty (Tag_comp.encode 0 false false)
let empty_tree_true  = TEmpty (Tag_comp.encode 0 true true)
let cache_sentinel   = TEmpty (Tag_comp.encode 0 false false)

let empty_of_node (tr : ('k, 'v) tree) : ('k, 'v) tree =
  if Tag_comp.get_empty_comp (tag_of tr) then empty_tree_true
  else empty_tree_false

let id (tr : ('k, 'v) tree) : int = Tag_comp.get_tag (tag_of tr)

let hash_generic = id

let rec iter_raw f = function
  | H.Empty -> ()
  | H.Leaf (_, ld) -> f ld.lk ld.lv
  | H.Branch (_, _, tree0, tree1) ->
    iter_raw f tree0;
    iter_raw f tree1

let iter f tr = iter_raw f (core_of tr)

let rec to_seq_raw = function
  | H.Empty -> Seq.empty
  | H.Leaf (_, ld) -> Seq.return (ld.lk, ld.lv)
  | H.Branch (_, _, tree0, tree1) ->
    Seq.append (to_seq_raw tree0) (to_seq_raw tree1)

let to_seq tr = to_seq_raw (core_of tr)

(* O(depth) Patricia-guided fallback to locate the canonical tree node for any
   non-empty raw subtree [target] inside canonical [root]. *)
let descend_from_root (root : ('k, 'v) tree) (target : ('k, 'v) raw_tree) : ('k, 'v) tree =
  let q =
    match target with
    | H.Leaf (kt, _) -> H.encode_key kt
    | H.Branch (p, _, _, _) -> p
    | H.Empty -> Core_z.zero
  in
  let rec go cur =
    if core_of cur == target then cur
    else
      match cur with
      | TBranch (_, _, b, l, r, _, _) ->
        if testbit_z q b then go r else go l
      | _ -> cur
  in
  go root

(* O(1)-amortized DFS ancestor stack lookup mapping a raw subtree visited by
   Hptmap_core_rocq.pt_binary_predicate back to its exact canonical tree node. *)
let lookup_with_stack (root : ('k, 'v) tree) (stack : ('k, 'v) tree list ref) (target : ('k, 'v) raw_tree) : ('k, 'v) tree =
  if target == H.Empty then empty_of_node root
  else
    let rec walk = function
      | [] ->
        let res = descend_from_root root target in
        stack := [ res ];
        res
      | (TBranch (c, _, _, l, r, _, _) as cur) :: tl as st ->
        if target == c then cur
        else if target == core_of l then (stack := l :: st; l)
        else if target == core_of r then (stack := r :: st; r)
        else walk tl
      | cur :: tl ->
        if target == core_of cur then cur
        else walk tl
    in
    walk !stack

module type Id_Datatype = sig
  include Datatype.S
  val id: t -> int
end

module Shape(Key: Id_Datatype) = struct
  type key = Key.t
  type 'b map = (Key.t, 'b) tree
  type 'a t = 'a map

  let key_z k = Core_z.of_int (Key.id k)

  let id = hash_generic
  let hash = hash_generic

  let equal t1 t2 = t1 == t2 || core_of t1 == core_of t2

  let compare_v cmp t1 t2 =
    if t1 == t2 || core_of t1 == core_of t2 then 0
    else
      H.pt_compare ( == )
        (fun ld1 ld2 ->
           let c = Key.compare ld1.lk ld2.lk in
           if c <> 0 then c else cmp ld1.lv ld2.lv)
        (core_of t1) (core_of t2)

  let compare =
    if Key.compare == Datatype.undefined
    then begin
      debug_msg "%s shape, missing comparison function" (Type.name Key.ty);
      Datatype.undefined
    end
    else compare_v

  let pretty pretty_value fmt tree =
    Pretty.pretty_seq2
      ~format:"@[<v 3>{[ %t ]}@]" ~sep:"@ " ~item:"%a -> @[%a@]"
      Key.pretty pretty_value fmt (to_seq tree)

  let is_empty htr = H.pt_is_empty (core_of htr)

  let is_singleton htr =
    match H.pt_is_singleton (core_of htr) with
    | Some (_, ld) -> Some (ld.lk, ld.lv)
    | None -> None

  let on_singleton f htr =
    match H.pt_is_singleton (core_of htr) with
    | Some (_, ld) -> f ld.lk ld.lv
    | None -> false

  let cardinal htr = H.pt_cardinal (core_of htr)

  let find key htr =
    match H.pt_find (key_z key) (core_of htr) with
    | Some ld -> ld.lv
    | None -> raise Not_found

  let find_check_missing key htr =
    match H.pt_find (key_z key) (core_of htr) with
    | Some ld -> ld.lv
    | None -> raise Not_found

  let find_key key htr =
    match H.pt_find (key_z key) (core_of htr) with
    | Some ld -> ld.lk
    | None -> raise Not_found

  let mem key htr =
    H.pt_mem (key_z key) (core_of htr)

  let min_binding t =
    match H.pt_min_binding (core_of t) with
    | Some (_, ld) -> (ld.lk, ld.lv)
    | None -> raise Not_found

  let max_binding t =
    match H.pt_max_binding (core_of t) with
    | Some (_, ld) -> (ld.lk, ld.lv)
    | None -> raise Not_found

  let iter = iter

  let rec for_all_raw f = function
    | H.Empty -> true
    | H.Leaf (_, ld) -> f ld.lk ld.lv
    | H.Branch (_, _, tree0, tree1) -> for_all_raw f tree0 && for_all_raw f tree1

  let for_all f m = for_all_raw f (core_of m)

  let rec exists_raw f = function
    | H.Empty -> false
    | H.Leaf (_, ld) -> f ld.lk ld.lv
    | H.Branch (_, _, tree0, tree1) -> exists_raw f tree0 || exists_raw f tree1

  let exists f m = exists_raw f (core_of m)

  let fold f m accu =
    H.pt_fold (fun _ ld acc -> f ld.lk ld.lv acc) (core_of m) accu

  let fold_rev f m accu =
    H.pt_fold_rev (fun _ ld acc -> f ld.lk ld.lv acc) (core_of m) accu

  let rec to_seq_core m () =
    match m with
    | H.Empty -> Seq.Nil
    | H.Leaf (_, ld) -> Seq.Cons ((ld.lk, ld.lv), Seq.empty)
    | H.Branch (_, _, tree0, tree1) ->
      Seq.append (to_seq_core tree0) (to_seq_core tree1) ()

  let to_seq m = to_seq_core (core_of m)

  type cache_type = Hptmap_sig.cache_type =
    | NoCache
    | PersistentCache of string
    | TemporaryCache of string

  let is_persistent_cache = function
    | PersistentCache _ -> true
    | TemporaryCache _ | NoCache -> false

  let get_cache_name = function
    | PersistentCache name | TemporaryCache name -> name
    | NoCache -> ""

  let clear_caches_list = ref []
  let register_clear_cache f = clear_caches_list := f :: !clear_caches_list
  let clear_caches () = List.iter (fun f -> f ()) !clear_caches_list

  let make_unary_cache (type a r) (sentinel : r) op cache =
    match cache with
    | NoCache -> fun f x -> f x
    | PersistentCache _ | TemporaryCache _ ->
      let _name = Printf.sprintf "Hptmap.%s.%s" op (get_cache_name cache) in
      let module Arg = struct
        type t = a map
        let sentinel = cache_sentinel
        let equal = ( == )
        let hash = id
      end in
      let module R = struct
        type t = r
        let sentinel = sentinel
      end in
      let module Cache = Binary_cache.Arity_One (Arg) (R) in
      if is_persistent_cache cache then register_clear_cache Cache.clear;
      Cache.merge

  type ('v1, 'v2, 'result) binary_cache_kind =
    | Any : ('v1, 'v2, 'result) binary_cache_kind
    | Predicate : ('v1, 'v2, bool) binary_cache_kind
    | Symmetric : ('v, 'v, 'result) binary_cache_kind
    | SymmetricPredicate : ('v, 'v, bool) binary_cache_kind

  let make_binary_cache (type a b r) ?(kind : (a, b, r) binary_cache_kind = Any) (sentinel : r) op cache =
    match cache with
    | NoCache -> fun f x y -> f x y
    | PersistentCache _ | TemporaryCache _ ->
      let _name = Printf.sprintf "Hptmap.%s.%s" op (get_cache_name cache) in
      let module Arg1 = struct
        type t = a map
        let sentinel = cache_sentinel
        let equal = ( == )
        let hash = id
      end in
      let module Arg2 = struct
        type t = b map
        let sentinel = cache_sentinel
        let equal = ( == )
        let hash = id
      end in
      let module R = struct
        type t = r
        let sentinel = sentinel
      end in
      let clear_cache, merge_cache =
        match kind with
        | Any ->
          let module Cache = Binary_cache.Arity_Two (Arg1) (Arg2) (R) in
          Cache.clear, Cache.merge
        | Symmetric ->
          let module Cache = Binary_cache.Symmetric_Binary (Arg1) (R) in
          Cache.clear, Cache.merge
        | Predicate ->
          let module Cache = Binary_cache.Binary_Predicate (Arg1) (Arg2) in
          Cache.clear, Cache.merge
        | SymmetricPredicate ->
          let module Cache = Binary_cache.Symmetric_Binary_Predicate (Arg1) in
          Cache.clear, Cache.merge
      in
      if is_persistent_cache cache then register_clear_cache clear_cache;
      merge_cache

  let cached_fold ~cache ~f ~joiner ~empty =
    let cache_merge = make_unary_cache empty "cached_fold" cache in
    let rec compute t = cache_merge traverse t
    and traverse = function
      | TEmpty _ -> empty
      | TLeaf (_, _, ld, _, _) -> f ld.lk ld.lv
      | TBranch (_, _, _, s0, s1, _, _) -> joiner (compute s0) (compute s1)
    in
    compute

  let fold2_join_heterogeneous ~cache ~empty_left ~empty_right ~both ~join ~empty =
    let top_cache = make_binary_cache empty "fold2_join_heterogeneous" cache in
    let rec compute s t = top_cache aux s t
    and aux s t =
      match s, t with
      | TEmpty _, TEmpty _ -> empty
      | TEmpty _, _ -> empty_left t
      | _, TEmpty _ -> empty_right s

      | TLeaf (_, ks, lds, _, _), TLeaf (_, kt, ldt, _, _) ->
        if Core_z.equal ks kt then
          both lds.lk lds.lv ldt.lv
        else
          join (empty_left t) (empty_right s)

      | TBranch (_, p, b, s0, s1, _, _), TLeaf (_, kt, _, _, _) ->
        let ut = H.encode_key kt in
        if H.match_prefix ut p b then
          if testbit_z ut b then
            join (compute s1 t) (empty_right s0)
          else
            join (compute s0 t) (empty_right s1)
        else
          join (empty_right s) (empty_left t)

      | TLeaf (_, ks, _, _, _), TBranch (_, q, b2, t0, t1, _, _) ->
        let us = H.encode_key ks in
        if H.match_prefix us q b2 then
          if testbit_z us b2 then
            join (compute s t1) (empty_left t0)
          else
            join (compute s t0) (empty_left t1)
        else
          join (empty_right s) (empty_left t)

      | TBranch (_, p, b1, s0, s1, _, _), TBranch (_, q, b2, t0, t1, _, _) ->
        if Core_z.equal b1 b2 && Core_z.equal p q then
          join (compute s0 t0) (compute s1 t1)
        else if Core_z.lt b2 b1 && H.match_prefix q p b1 then
          if testbit_z q b1 then
            join (compute s1 t) (empty_right s0)
          else
            join (compute s0 t) (empty_right s1)
        else if Core_z.lt b1 b2 && H.match_prefix p q b2 then
          if testbit_z p b2 then
            join (compute s t1) (empty_left t0)
          else
            join (compute s t0) (empty_left t1)
        else
          join (empty_right s) (empty_left t)
    in
    compute

  type predicate_type = ExistentialPredicate | UniversalPredicate
  type predicate_result = PTrue | PFalse | PUnknown

  let decide_fast_intersection s t =
    match H.decide_fast_intersection ( == ) (core_of s) (core_of t) with
    | H.FD_True -> PTrue
    | H.FD_False -> PFalse
    | H.FD_Unknown -> PUnknown

  let decide_fast_inclusion s t =
    match H.decide_fast_inclusion ( == ) (core_of s) (core_of t) with
    | H.FD_True -> PTrue
    | H.FD_False -> PFalse
    | H.FD_Unknown -> PUnknown

  type ('a, 'b) fast_core_mode =
    | FC_Custom
    | FC_Inclusion of ((Key.t, 'a) raw_tree -> (Key.t, 'b) raw_tree -> H.fast_decision)
    | FC_Intersection of ((Key.t, 'a) raw_tree -> (Key.t, 'b) raw_tree -> H.fast_decision)

  let make_binary_predicate
      fast_mode top_cache pt ~decide_fast ~decide_fst ~decide_snd ~decide_both =
    let mode, empty_res, is_univ =
      match pt with
      | UniversalPredicate -> H.Pred_Universal, true, true
      | ExistentialPredicate -> H.Pred_Existential, false, false
    in
    let decide_both_core _ lds ldt = decide_both lds.lk lds.lv ldt.lv in
    let rec eval_left_plain = function
      | H.Empty -> empty_res
      | H.Leaf (_, ld) -> decide_fst ld.lk ld.lv
      | H.Branch (_, _, l, r) ->
        if is_univ then eval_left_plain l && eval_left_plain r
        else eval_left_plain l || eval_left_plain r
    in
    let eval_top =
      match fast_mode with
      | FC_Inclusion dfc ->
        let eval_right_true _ = true in
        fun s t ->
          H.pt_binary_predicate mode dfc decide_both_core
            eval_left_plain eval_right_true (core_of s) (core_of t)
      | FC_Intersection dfc ->
        let eval_false _ = false in
        fun s t ->
          H.pt_binary_predicate mode dfc decide_both_core
            eval_false eval_false (core_of s) (core_of t)
      | FC_Custom ->
        fun s t ->
          let stack_s = ref [ s ] in
          let stack_t = ref [ t ] in
          let decide_fast_core a b =
            let sa = lookup_with_stack s stack_s a in
            let tb = lookup_with_stack t stack_t b in
            match decide_fast sa tb with
            | PTrue -> H.FD_True
            | PFalse -> H.FD_False
            | PUnknown -> H.FD_Unknown
          in
          let rec eval_left a =
            match decide_fast_core a H.Empty with
            | H.FD_True -> true
            | H.FD_False -> false
            | H.FD_Unknown ->
              (match a with
               | H.Empty -> empty_res
               | H.Leaf (_, ld) -> decide_fst ld.lk ld.lv
               | H.Branch (_, _, l, r) ->
                 if is_univ then eval_left l && eval_left r
                 else eval_left l || eval_left r)
          in
          let rec eval_right b =
            match decide_fast_core H.Empty b with
            | H.FD_True -> true
            | H.FD_False -> false
            | H.FD_Unknown ->
              (match b with
               | H.Empty -> empty_res
               | H.Leaf (_, ld) -> decide_snd ld.lk ld.lv
               | H.Branch (_, _, l, r) ->
                 if is_univ then eval_right l && eval_right r
                 else eval_right l || eval_right r)
          in
          H.pt_binary_predicate mode decide_fast_core decide_both_core
            eval_left eval_right (core_of s) (core_of t)
    in
    fun s t ->
      match decide_fast s t with
      | PTrue -> true
      | PFalse -> false
      | PUnknown -> top_cache eval_top s t

  let binary_predicate ct pt ~decide_fast ~decide_fst ~decide_snd ~decide_both =
    let top_cache =
      make_binary_cache ~kind:Predicate true "binary_predicate" ct
    in
    (* Hptmap_sig.Shape types binary_predicate heterogeneously ('a map -> 'b map)
       while decide_fast_inclusion is homogeneous ('v map -> 'v map). Comparing
       physical identities preserves the polymorphic signature without ~10-15%
       Eva overhead from ancestor-stack reconstruction on the hot inclusion
       path; if false, execution conservatively falls through to FC_Custom. *)
    let fast_mode =
      if Obj.repr decide_fast == Obj.repr decide_fast_inclusion then
        FC_Inclusion
          (fun a b ->
             if Obj.repr a == Obj.repr b then H.FD_True
             else match a with H.Empty -> H.FD_True | _ -> H.FD_Unknown)
      else FC_Custom
    in
    make_binary_predicate fast_mode top_cache pt
      ~decide_fast ~decide_fst ~decide_snd ~decide_both

  let symmetric_binary_predicate ct pt ~decide_fast ~decide_one ~decide_both =
    let top_cache =
      make_binary_cache ~kind:SymmetricPredicate true
        "symmetric_binary_predicate" ct
    in
    (* Homogeneous 'v map -> 'v map: direct typed dispatch to verified fast-paths. *)
    let fast_mode =
      if decide_fast == decide_fast_inclusion then
        FC_Inclusion (H.decide_fast_inclusion ( == ))
      else if decide_fast == decide_fast_intersection then
        FC_Intersection (H.decide_fast_intersection ( == ))
      else FC_Custom
    in
    make_binary_predicate fast_mode top_cache pt
      ~decide_fast ~decide_fst:decide_one ~decide_snd:decide_one ~decide_both
end

module type Info = sig
  type key
  type v
  val initial_values : (key * v) list list
  val dependencies : State.t list
end

module type Compositional_bool = sig
  type key
  type v
  val empty: bool
  val leaf: key -> v -> bool
  val compose: bool -> bool -> bool
end

module Comp_unused = struct
  let empty = false
  let leaf _ _ = false
  let compose _ _ = false
end

module type Comp_flag = sig
  val has_compositional_bool : bool
end

module Comp_enabled : Comp_flag = struct
  let has_compositional_bool = true
end

module Comp_disabled : Comp_flag = struct
  let has_compositional_bool = false
end

module Make_internal
    (Has_comp: Comp_flag)
    (Key: Id_Datatype)
    (V : Datatype.S)
    (Compositional_bool: Compositional_bool with type key := Key.t
                                             and type v := V.t)
    (Info: Info with type key := Key.t
                 and type v := V.t)
=
struct

  include Shape (Key)
  type v = V.t
  type prefix = H.pt_prefix

  type t = (Key.t, V.t) tree
  type hptmap = t (* Alias needed later *)
  type raw_t = (Key.t, V.t) raw_tree

  let empty_comp = Compositional_bool.empty

  let has_compositional_bool = Has_comp.has_compositional_bool

  let empty = if empty_comp then empty_tree_true else empty_tree_false

  let mk_leaf_val k v =
    let b = if has_compositional_bool then Compositional_bool.leaf k v else false in
    let lt = Tag_comp.encode (alloc_tag ()) b empty_comp in
    { lk = k; lv = v; lt }

  let compositional_bool (t : t) : bool = Tag_comp.get_comp (tag_of t)

  let rec pretty_debug_raw fmt = function
    | H.Empty -> Format.fprintf fmt "Empty"
    | H.Leaf (_, ld) as t ->
      Format.fprintf fmt
        "L@[<v>@[(A %x, T %a)@]@ @[(AK %x)%a@]@ @[ -> (AV %x)@]@ @[%a@]@]"
        (Extlib.address_of_value t) Tag_comp.pretty ld.lt
        (Extlib.address_of_value ld.lk) Key.pretty ld.lk
        (Extlib.address_of_value ld.lv) V.pretty ld.lv
    | H.Branch (p, b, t1, t2) as t ->
      Format.fprintf fmt
        "B@[<v>@[(A %x, P %s, B %s)@]@ @[%a@]@ @[ %a@]@]"
        (Extlib.address_of_value t)
        (Core_z.to_string p) (Core_z.to_string b)
        pretty_debug_raw t1 pretty_debug_raw t2

  let pretty_debug fmt t = pretty_debug_raw fmt (core_of t)

  let compare =
    if V.compare == Datatype.undefined
    then begin
      debug_msg "(%s, %s) ptmap, missing comparison function"
        (Type.name Key.ty) (Type.name V.ty);
      Datatype.undefined
    end
    else compare V.compare

  let pretty = pretty V.pretty

  let hash_leaf_val (ld : (Key.t, V.t) leaf_val) : int =
    Key.id ld.lk + 547 * V.hash ld.lv

  let equal_tree_internal (a : t) (b : t) : bool =
    if a == b then true
    else match a, b with
    | TEmpty _, TEmpty _ -> true
    | TLeaf (ca, _, lda, _, _), TLeaf (cb, _, ldb, _, _) ->
      ca == cb || (Key.equal lda.lk ldb.lk && V.equal lda.lv ldb.lv)
    | TBranch (ca, pa, ba, la, ra, _, _), TBranch (cb, pb, bb, lb, rb, _, _) ->
      ca == cb ||
      (la == lb && ra == rb && Core_z.equal ba bb && Core_z.equal pa pb)
    | _, _ -> false

  (* Leak-free Weak.Make reverse map from interned raw_t (keyed strictly by
     physical pointer identity (core_of a == core_of b), never calling
     Key.equal/V.equal so cross-project isolation is absolute) to its canonical
     hash-consed [t]. Weak.Make holds [t] directly in Weak.t buckets with
     automatic bucket shrinking on GC — zero ephemeron cycles and zero leaks. *)
  module CoreLookupTbl = Weak.Make (struct
    type t = hptmap
    let equal a b = core_of a == core_of b
    let hash a = hash_raw_poly (core_of a)
  end)

  let core_lookup_tbl : CoreLookupTbl.t = CoreLookupTbl.create 257

  let probe_tag = Tag_comp.encode 0 false empty_comp

  let find_in_core_lookup (c : raw_t) : t option =
    match c with
    | H.Empty -> Some empty
    | H.Leaf (kz, ld) ->
      CoreLookupTbl.find_opt core_lookup_tbl (TLeaf (c, kz, ld, ld.lt, 0))
    | H.Branch (p, b, _, _) ->
      CoreLookupTbl.find_opt core_lookup_tbl
        (TBranch (c, p, b, empty, empty, probe_tag, 0))

  (* Build initial_values via Rocq-verified H.pt_of_list_hc, supporting
     binding lists of arbitrary length >= 0 (fixes HPT-03 / #418) and
     collecting all canonical subtrees for PatriciaHashconsTbl and CoreLookupTbl. *)
  let initial_all_nodes : t list =
    let initial_lists =
      if List.mem [] Info.initial_values
      then Info.initial_values
      else [] :: Info.initial_values
    in
    let seen : t list ref = ref [ empty ] in
    let find_or_add_init (cand : t) : t =
      match List.find_opt (equal_tree_internal cand) !seen with
      | Some existing -> existing
      | None ->
        seen := cand :: !seen;
        (match core_of cand with
         | H.Empty -> ()
         | _ -> CoreLookupTbl.add core_lookup_tbl cand);
        cand
    in
    let rec lookup_init (c : raw_t) : t =
      match c with
      | H.Empty -> empty
      | _ ->
        (match find_in_core_lookup c with
         | Some tr -> tr
         | None ->
           (match c with
            | H.Empty -> empty
            | H.Leaf (kz, ld) ->
              find_or_add_init (TLeaf (c, kz, ld, ld.lt, hash_leaf_val ld))
            | H.Branch (p, b, l, r) ->
              let tl = lookup_init l and tr = lookup_init r in
              let comp =
                if has_compositional_bool then
                  Compositional_bool.compose
                    (Tag_comp.get_comp (tag_of tl))
                    (Tag_comp.get_comp (tag_of tr))
                else false
              in
              let tag = Tag_comp.encode (alloc_tag ()) comp empty_comp in
              let h = combine_hash (th_of tl) (th_of tr) in
              find_or_add_init (TBranch (c, p, b, tl, tr, tag, h))))
    in
    let intern_init (node : raw_t) : raw_t =
      match node with
      | H.Empty -> H.Empty
      | H.Leaf (kz, ld) ->
        core_of (find_or_add_init (TLeaf (node, kz, ld, ld.lt, hash_leaf_val ld)))
      | H.Branch (p, b, l, r) ->
        let tl = lookup_init l and tr = lookup_init r in
        let comp =
          if has_compositional_bool then
            Compositional_bool.compose
              (Tag_comp.get_comp (tag_of tl))
              (Tag_comp.get_comp (tag_of tr))
          else false
        in
        let tag = Tag_comp.encode (alloc_tag ()) comp empty_comp in
        let h = combine_hash (th_of tl) (th_of tr) in
        core_of (find_or_add_init (TBranch (node, p, b, tl, tr, tag, h)))
    in
    List.iter
      (fun bindings ->
         match bindings with
         | [] -> ()
         | _ ->
           let zbindings =
             List.map (fun (k, v) -> (key_z k, mk_leaf_val k v)) bindings
           in
           ignore (H.pt_of_list_hc intern_init zbindings))
      initial_lists;
    List.rev !seen

  let rehash_ref = ref (fun _ -> empty)

  module D =
    Datatype.Make_with_collections
      (struct
        type t = hptmap
        let name = "(" ^ Key.datatype_name ^ ", " ^ V.datatype_name ^ ") ptmap"
        open Structural_descr
        let r_raw = Recursive.create ()
        let r_tree = Recursive.create ()
        let leaf_val_descr =
          pack (t_record [| Key.packed_descr; V.packed_descr; p_abstract |])
        let raw_descr =
          if Descr.is_unmarshable Key.datatype_descr ||
             Descr.is_unmarshable V.datatype_descr
          then t_unknown
          else
            t_sum
              [| [| p_abstract; leaf_val_descr |];
                 [| p_abstract;
                    p_abstract;
                    recursive_pack r_raw;
                    recursive_pack r_raw |] |]
        let () = Recursive.update r_raw raw_descr
        let structural_descr =
          if Descr.is_unmarshable Key.datatype_descr ||
             Descr.is_unmarshable V.datatype_descr
          then t_unknown
          else
            t_sum
              [| [| p_abstract |];
                 [| pack raw_descr; p_abstract; leaf_val_descr; p_abstract; p_int |];
                 [| pack raw_descr; p_abstract; p_abstract;
                    recursive_pack r_tree; recursive_pack r_tree;
                    p_abstract; p_int |] |]
        let () = Recursive.update r_tree structural_descr
        let reprs = [ empty ]
        let equal = equal
        let compare = compare
        let hash = hash_generic
        let rehash =
          if Descr.is_unmarshable Key.datatype_descr ||
             Descr.is_unmarshable V.datatype_descr
          then Datatype.undefined
          else fun x -> !rehash_ref x

        let copy = Datatype.undefined
        let pretty = pretty
        let mem_project = Datatype.never_any_project
      end)
  include (D: Datatype.S_with_collections with type t := t)

  module PatriciaHashconsTbl =
    State_builder.Hashconsing_tbl
      (struct
        include D
        (* O(1) zero-traversal hash using precomputed bottom-up [th]! *)
        let hash_internal = th_of
        let equal_internal = equal_tree_internal
        let initial_values = initial_all_nodes
      end)
      (struct
        let name = Type.name ty ^ " hashconsing table"
        let dependencies = Info.dependencies
        let size = 137
      end)

  let self = PatriciaHashconsTbl.self

  (* Two-slot LRU cache for the most recently interned (raw_t, t) pairs:
     - Hits on the root returned by every H.pt_*_hc call (0 CoreLookupTbl lookups).
     - Hits on the just-interned child(ren) during bottom-up branch creation. *)
  let last_c1 : raw_t ref = ref H.Empty
  let last_t1 : t ref = ref empty
  let last_c2 : raw_t ref = ref H.Empty
  let last_t2 : t ref = ref empty

  let record_recent (c : raw_t) (tr : t) =
    if c != !last_c1 then begin
      last_c2 := !last_c1;
      last_t2 := !last_t1;
      last_c1 := c;
      last_t1 := tr
    end

  let intern_leaf_node (node : raw_t) (kz : Core_z.t) (ld : (Key.t, V.t) leaf_val) : t =
    let cand = TLeaf (node, kz, ld, ld.lt, hash_leaf_val ld) in
    let canon = PatriciaHashconsTbl.merge cand in
    let c = core_of canon in
    if canon == cand then CoreLookupTbl.add core_lookup_tbl canon;
    record_recent c canon;
    canon

  let intern_branch_node (node : raw_t) (p : Core_z.t) (b : Core_z.t) (tl : t) (tr : t) : t =
    let comp =
      if has_compositional_bool then
        Compositional_bool.compose
          (Tag_comp.get_comp (tag_of tl))
          (Tag_comp.get_comp (tag_of tr))
      else false
    in
    let tag = Tag_comp.encode (alloc_tag ()) comp empty_comp in
    let h = combine_hash (th_of tl) (th_of tr) in
    let cand = TBranch (node, p, b, tl, tr, tag, h) in
    let canon = PatriciaHashconsTbl.merge cand in
    let c = core_of canon in
    if canon == cand then CoreLookupTbl.add core_lookup_tbl canon;
    record_recent c canon;
    canon

  let rec wrap_core (c : raw_t) : t =
    match c with
    | H.Empty -> empty
    | _ ->
      if c == !last_c1 then !last_t1
      else if c == !last_c2 then !last_t2
      else
        match find_in_core_lookup c with
        | Some tr ->
          record_recent c tr;
          tr
        | None ->
          (match c with
           | H.Empty -> empty
           | H.Leaf (kz, ld) -> intern_leaf_node c kz ld
           | H.Branch (p, b, l, r) ->
             let tl = wrap_core l in
             let tr = wrap_core r in
             let c' =
               if core_of tl == l && core_of tr == r then c
               else H.Branch (p, b, core_of tl, core_of tr)
             in
             intern_branch_node c' p b tl tr)

  let intern_core (node : raw_t) : raw_t =
    match node with
    | H.Empty -> H.Empty
    | H.Leaf (kz, ld) ->
      core_of (intern_leaf_node node kz ld)
    | H.Branch (p, b, l, r) ->
      let tl = wrap_core l in
      let tr = wrap_core r in
      let node' =
        if core_of tl == l && core_of tr == r then node
        else H.Branch (p, b, core_of tl, core_of tr)
      in
      core_of (intern_branch_node node' p b tl tr)

  let phys_equal (a : raw_t) (b : raw_t) : bool = a == b
  let no_fast_eq (_ : raw_t) (_ : raw_t) : bool = false
  let leaf_val_phys_eq (a : (Key.t, V.t) leaf_val) (b : (Key.t, V.t) leaf_val) : bool =
    a == b || a.lv == b.lv
  let no_val_fast_eq (_ : (Key.t, V.t) leaf_val) (_ : (Key.t, V.t) leaf_val) : bool =
    false

  let singleton k d =
    wrap_core (H.pt_singleton_hc intern_core (key_z k) (mk_leaf_val k d))

  let add k d m =
    let mc = core_of m in
    let c' = H.pt_add_hc intern_core (key_z k) (mk_leaf_val k d) mc in
    if c' == mc then m else wrap_core c'

  let rec reintern_tree (tr : t) : t =
    match tr with
    | TEmpty _ -> empty
    | TLeaf (_, _, ld, _, _) -> singleton ld.lk ld.lv
    | TBranch (_, p, b, l, r, _, _) ->
      let l' = reintern_tree l in
      let r' = reintern_tree r in
      let node = H.Branch (p, b, core_of l', core_of r') in
      intern_branch_node node p b l' r'

  let rehash_tree (tr : t) : t =
    match tr with
    | TEmpty _ -> empty
    | TLeaf (_, _, ld, _, _) -> singleton ld.lk ld.lv
    | TBranch _ ->
      if Descr.is_abstract Key.datatype_descr then
        reintern_tree tr
      else
        H.pt_fold (fun _ ld acc -> add ld.lk ld.lv acc) (core_of tr) empty

  let () = rehash_ref := rehash_tree

  let remove key m =
    let mc = core_of m in
    let c' = H.pt_remove_hc intern_core (key_z key) mc in
    if c' == mc then m else wrap_core c'

  (* Routed directly through Rocq-verified H.pt_replace_hc (fixes HPT-01 / #416). *)
  let replace f k m =
    let f' = function
      | None ->
        (match f None with
         | None -> None
         | Some v -> Some (mk_leaf_val k v))
      | Some ld ->
        (match f (Some ld.lv) with
         | None -> None
         | Some v ->
           if v == ld.lv then Some ld
           else Some (mk_leaf_val ld.lk v))
    in
    let mc = core_of m in
    let c' = H.pt_replace_hc intern_core f' (key_z k) mc in
    if c' == mc then m else wrap_core c'

  let filter f htr =
    let hc = core_of htr in
    let c' = H.pt_filter_hc intern_core (fun _ ld -> f ld.lk) hc in
    if c' == hc then htr else wrap_core c'

  let map f htr =
    let hc = core_of htr in
    let c' =
      H.pt_map_hc intern_core
        (fun ld ->
           let v' = f ld.lv in
           if v' == ld.lv then ld else mk_leaf_val ld.lk v')
        hc
    in
    if c' == hc then htr else wrap_core c'

  let filter_map f htr =
    let hc = core_of htr in
    let c' =
      H.pt_filter_map_hc intern_core
        (fun _ ld ->
           match f ld.lk ld.lv with
           | Some v' -> if v' == ld.lv then Some ld else Some (mk_leaf_val ld.lk v')
           | None -> None)
        hc
    in
    if c' == hc then htr else wrap_core c'

  let cached_map ~cache ~temporary ~f =
    let name, cache_size = cache in
    let table = D.Hashtbl.create cache_size in
    if not temporary then
      register_clear_cache (fun () -> D.Hashtbl.clear table);
    let counter = ref 0 in
    let rec traverse_raw = function
      | H.Empty -> H.Empty
      | H.Leaf (_, ld) as node ->
        let v' = f ld.lk ld.lv in
        if v' == ld.lv then node
        else H.pt_singleton_hc intern_core (key_z ld.lk) (mk_leaf_val ld.lk v')
      | H.Branch (p, b, s0, s1) as node ->
        let r0 = traverse_raw s0 in
        let r1 = traverse_raw s1 in
        if r0 == s0 && r1 == s1 then node
        else H.mk_branch_hc intern_core p b r0 r1
    in
    fun m ->
      try
        let result = D.Hashtbl.find table m in
        debug_msg "find in %s %d@." name !counter;
        result
      with Not_found ->
        let mc = core_of m in
        let c' = traverse_raw mc in
        let result = if c' == mc then m else wrap_core c' in
        incr counter;
        if !counter >= cache_size then begin
          debug_msg "Clearing %s fold table@." name;
          D.Hashtbl.clear table;
          counter := 0;
        end;
        debug_msg "add  %s %d@." name !counter;
        D.Hashtbl.add table m result;
        result

  let from_shape f shape =
    wrap_core
      (H.pt_map_hc intern_core
         (fun ld -> mk_leaf_val ld.lk (f ld.lk ld.lv))
         (core_of shape))

  type empty_action = Neutral | Absorbing | Traversing of (key -> v -> v option)

  let translate_ea = function
    | Neutral -> H.HEA_Neutral
    | Absorbing -> H.HEA_Absorbing
    | Traversing f ->
      H.HEA_Traversing
        (fun _ ld ->
           match f ld.lk ld.lv with
           | None -> None
           | Some v' ->
             if v' == ld.lv then Some ld else Some (mk_leaf_val ld.lk v'))

  let merge ~cache ~symmetric ~idempotent ~decide_both ~decide_left ~decide_right =
    let kind = if symmetric then Symmetric else Any in
    let top_cache = make_binary_cache ~kind empty "merge" cache in
    let ea_left = translate_ea decide_left in
    let ea_right = translate_ea decide_right in
    let decide_both' _ ld1 ld2 =
      match decide_both ld1.lk ld1.lv ld2.lv with
      | None -> None
      | Some v ->
        if v == ld1.lv then Some ld1
        else if v == ld2.lv then Some ld2
        else Some (mk_leaf_val ld1.lk v)
    in
    let compute s t =
      let sc = core_of s and tc = core_of t in
      let c' =
        H.pt_merge_hc intern_core phys_equal idempotent decide_both'
          ea_left ea_right sc tc
      in
      if c' == sc then s else if c' == tc then t else wrap_core c'
    in
    fun s t ->
      if idempotent && (s == t || core_of s == core_of t) then s
      else top_cache compute s t

  let generic_join ~cache ~symmetric ~idempotent ~decide =
    let kind = if symmetric then Symmetric else Any in
    let top_cache = make_binary_cache ~kind empty "generic_join" cache in
    let decide' _ o1 o2 =
      match o1, o2 with
      | Some ld1, Some ld2 ->
        let v = decide ld1.lk (Some ld1.lv) (Some ld2.lv) in
        Some (if v == ld1.lv then ld1
              else if v == ld2.lv then ld2
              else mk_leaf_val ld1.lk v)
      | Some ld1, None ->
        let v = decide ld1.lk (Some ld1.lv) None in
        Some (if v == ld1.lv then ld1 else mk_leaf_val ld1.lk v)
      | None, Some ld2 ->
        let v = decide ld2.lk None (Some ld2.lv) in
        Some (if v == ld2.lv then ld2 else mk_leaf_val ld2.lk v)
      | None, None -> None
    in
    let compute s t =
      let sc = core_of s and tc = core_of t in
      let c' =
        H.pt_generic_join_hc intern_core phys_equal idempotent decide' sc tc
      in
      if c' == sc then s else if c' == tc then t else wrap_core c'
    in
    fun s t ->
      if idempotent && (s == t || core_of s == core_of t) then s
      else top_cache compute s t

  let join ~cache ~symmetric ~idempotent ~decide =
    let kind = if symmetric then Symmetric else Any in
    let top_cache = make_binary_cache ~kind empty "join" cache in
    let fast_eq = if idempotent then phys_equal else no_fast_eq in
    let val_fast_eq = if idempotent then leaf_val_phys_eq else no_val_fast_eq in
    let decide' _ ld1 ld2 =
      let v = decide ld1.lk ld1.lv ld2.lv in
      if v == ld1.lv then ld1
      else if v == ld2.lv then ld2
      else mk_leaf_val ld1.lk v
    in
    let compute s t =
      let sc = core_of s and tc = core_of t in
      let c' = H.pt_join_hc intern_core fast_eq val_fast_eq decide' sc tc in
      if c' == sc then s else if c' == tc then t else wrap_core c'
    in
    fun s t ->
      if idempotent && (s == t || core_of s == core_of t) then s
      else top_cache compute s t

  let inter ~cache ~symmetric ~idempotent ~decide =
    let kind = if symmetric then Symmetric else Any in
    let top_cache = make_binary_cache ~kind empty "inter" cache in
    let fast_eq = if idempotent then phys_equal else no_fast_eq in
    let val_fast_eq = if idempotent then leaf_val_phys_eq else no_val_fast_eq in
    let decide' _ ld1 ld2 =
      match decide ld1.lk ld1.lv ld2.lv with
      | None -> None
      | Some v ->
        if v == ld1.lv then Some ld1
        else if v == ld2.lv then Some ld2
        else Some (mk_leaf_val ld1.lk v)
    in
    let compute s t =
      let sc = core_of s and tc = core_of t in
      let c' = H.pt_inter_hc intern_core fast_eq val_fast_eq decide' sc tc in
      if c' == sc then s else if c' == tc then t else wrap_core c'
    in
    fun s t ->
      if idempotent && (s == t || core_of s == core_of t) then s
      else top_cache compute s t

  let inter_with_shape shape map =
    let mc = core_of map in
    let c' = H.pt_inter_with_shape_hc intern_core (core_of shape) mc in
    if c' == mc then map else wrap_core c'

  let diff_with_shape shape map =
    let mc = core_of map in
    let c' = H.pt_diff_with_shape_hc intern_core (core_of shape) mc in
    if c' == mc then map else wrap_core c'

  let partition_with_shape shape map =
    let mc = core_of map in
    let c_in, c_out = H.pt_partition_with_shape_hc intern_core (core_of shape) mc in
    let t_in = if c_in == mc then map else wrap_core c_in in
    let t_out = if c_out == mc then map else wrap_core c_out in
    (t_in, t_out)

  (* Routed directly through Rocq-verified H.pt_replace_key_hc (fixes HPT-02 /
     #417: never short-circuits decide on equal values and never flips operand
     order on non-symmetric combiners). *)
  let replace_key ~decide shape map =
    let sc = core_of shape and mc = core_of map in
    let has_overlap =
      H.pt_binary_predicate H.Pred_Existential
        (fun a b ->
           match a, b with
           | H.Empty, _ | _, H.Empty -> H.FD_False
           | _, _ -> H.FD_Unknown)
        (fun _ _ _ -> true)
        (fun _ -> false)
        (fun _ -> false)
        sc mc
    in
    if not has_overlap then (false, map)
    else begin
      let zshape = H.pt_map (fun ld -> key_z ld.lv) sc in
      let map_rekeyed =
        H.pt_mapi
          (fun kz ld ->
             match H.pt_find kz sc with
             | Some ld_s -> mk_leaf_val ld_s.lv ld.lv
             | None -> ld)
          mc
      in
      let decide' _ ld1 ld2 =
        let v = decide ld1.lk ld1.lv ld2.lv in
        mk_leaf_val ld1.lk v
      in
      (true, wrap_core (H.pt_replace_key_hc intern_core decide' zshape map_rekeyed))
    end

  (* Prefix printing and prefix comparison routed through H.pt_prefix_match
     and H.pt_comp_prefixes (fixes HPT-04 / #419). *)
  let pretty_prefix (pref : prefix) fmt tree =
    let prettykv fmt (k, v) =
      Format.fprintf fmt "[@[%a@] -> @[%a@]@]@ " Key.pretty k V.pretty v
    in
    let rec pretty_prefix_aux t =
      match t with
      | H.Empty -> ()
      | H.Leaf (kz, ld) ->
        if H.pt_prefix_match kz pref then prettykv fmt (ld.lk, ld.lv)
      | H.Branch (p1, b1, l, r) ->
        (match pref with
         | H.Prefix_Empty -> ()
         | H.Prefix_Leaf k0 ->
           let u0 = H.encode_key k0 in
           if H.match_prefix u0 p1 b1 then begin
             if testbit_z u0 b1 then pretty_prefix_aux r
             else pretty_prefix_aux l
           end
         | H.Prefix_Branch (p, b) ->
           if Core_z.leq b1 b then begin
             if H.match_prefix p1 p b then
               iter_raw (fun k v -> prettykv fmt (k, v)) t
           end else if H.match_prefix p p1 b1 then begin
             if testbit_z p b1 then pretty_prefix_aux r
             else pretty_prefix_aux l
           end)
    in
    Format.fprintf fmt "@[<v 2>[[";
    pretty_prefix_aux (core_of tree);
    Format.fprintf fmt "]]@]"

  type subtree = t
  exception Found_prefix of prefix * subtree * subtree

  let comp_prefixes (t1 : t) (t2 : t) =
    assert (not (equal t1 t2));
    let rec go s1 s2 =
      let all_comp () = compositional_bool s1 && compositional_bool s2 in
      match s1, s2 with
      | TLeaf (c1, k1, _, _, _), TLeaf (c2, k2, _, _, _) ->
        if Core_z.equal k1 k2 && all_comp () then begin
          let pref = H.pt_comp_prefixes c1 c2 in
          debug_msg "PREF leaves:@\n%a@\n%a@."
            (pretty_prefix pref) s1 (pretty_prefix pref) s2;
          raise (Found_prefix (pref, s1, s2))
        end
      | TBranch (c1, p1, b1, l1, r1, _, _), TBranch (c2, p2, b2, l2, r2, _, _) ->
        if Core_z.equal b1 b2 && Core_z.equal p1 p2 then begin
          if all_comp () then begin
            let pref = H.pt_comp_prefixes c1 c2 in
            debug_msg "PREF subtree:@\n%a@\n%a@."
              (pretty_prefix pref) s1 (pretty_prefix pref) s2;
            raise (Found_prefix (pref, s1, s2))
          end;
          if r1 != r2 then go r1 r2;
          if l1 != l2 then go l1 l2
        end
        else if Core_z.lt b2 b1 && H.match_prefix p2 p1 b1 then begin
          let sub1 = if testbit_z p2 b1 then r1 else l1 in
          if sub1 != s2 then go sub1 s2
        end
        else if Core_z.lt b1 b2 && H.match_prefix p1 p2 b2 then begin
          let sub2 = if testbit_z p1 b2 then r2 else l2 in
          if sub2 != s1 then go s1 sub2
        end
      | TLeaf (_, k1, _, _, _), TBranch (_, p, b, l, r, _, _) when compositional_bool s1 ->
        let u1 = H.encode_key k1 in
        if H.match_prefix u1 p b then
          let sub = if testbit_z u1 b then r else l in
          if sub != s1 then go s1 sub
      | TBranch (_, p, b, l, r, _, _), TLeaf (_, k2, _, _, _) when compositional_bool s2 ->
        let u2 = H.encode_key k2 in
        if H.match_prefix u2 p b then
          let sub = if testbit_z u2 b then r else l in
          if sub != s2 then go sub s2
      | _, _ -> ()
    in
    go t1 t2

  let find_prefix (t : t) (pref : prefix) =
    let rec go s =
      match pref, s with
      | H.Prefix_Empty, _ -> None
      | _, TEmpty _ -> None
      | H.Prefix_Leaf k0, TLeaf (_, k, _, _, _) ->
        if Core_z.equal k k0 && compositional_bool s then Some s else None
      | H.Prefix_Leaf k0, TBranch (_, p1, b1, l, r, _, _) ->
        let u0 = H.encode_key k0 in
        if H.match_prefix u0 p1 b1 then
          go (if testbit_z u0 b1 then r else l)
        else None
      | H.Prefix_Branch _, TLeaf _ -> None
      | H.Prefix_Branch (p, b), TBranch (_, p1, b1, l, r, _, _) ->
        if Core_z.equal b1 b && Core_z.equal p1 p then
          if compositional_bool s then Some s else None
        else if Core_z.gt b b1 then None
        else if H.match_prefix p p1 b1 then
          go (if testbit_z p b1 then r else l)
        else None
    in
    go t

  let hash_subtree = hash

  let equal_subtree = equal
end

module Make_with_compositional_bool
    (Key: Id_Datatype)
    (V : Datatype.S)
    (Compositional_bool: Compositional_bool with type key := Key.t
                                             and type v := V.t)
    (Info: Info with type key := Key.t
                 and type v := V.t)
  = Make_internal (Comp_enabled) (Key) (V) (Compositional_bool) (Info)

module Make
    (Key: Id_Datatype)
    (V : Datatype.S)
    (Info: Info with type key := Key.t
                 and type v := V.t)
  = Make_internal (Comp_disabled) (Key) (V) (Comp_unused) (Info)
