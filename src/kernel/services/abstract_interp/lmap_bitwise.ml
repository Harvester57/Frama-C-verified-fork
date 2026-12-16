(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lattice_bounds

exception Bitwise_cannot_copy

module type Location_map_bitwise = sig

  type v

  type map

  type lmap = Top | Map of map | Bottom

  include Datatype.S with type t = lmap
  include Lattice_type.Bottom_Bounded_Join_Semi_Lattice with type t := t
  include Lattice_type.With_Top with type t := t

  module LOffset :
    Offsetmap_bitwise_sig.S
    with type v = v
     and type intervals = Int_Intervals.t

  val is_empty : t -> bool
  val is_bottom : t -> bool
  val empty : t
  val empty_map: map

  val pretty_generic_printer:
    ?pretty_v: v Pretty_utils.formatter ->
    ?skip_v: (v -> bool) ->
    sep:string ->
    unit ->
    t Pretty_utils.formatter

  val pretty_debug: t Pretty_utils.formatter

  val add_binding : exact:bool -> t -> Memory_zone.t -> v -> t
  val add_binding_loc: exact:bool -> t -> Locations.t -> v -> t
  val add_base: Base.t -> LOffset.t -> t -> t
  val remove_base: Base.t -> t -> t

  val find : t -> Memory_zone.t -> v or_bottom
  val filter_base : (Base.t -> bool) -> t -> t

  val map: (v -> v) -> t -> t

  val fold : (Memory_zone.t -> v -> 'a -> 'a) -> map -> 'a -> 'a
  val fold_base : (Base.t -> LOffset.t -> 'a -> 'a) -> map -> 'a -> 'a
  val fold_fuse_same : (Memory_zone.t -> v -> 'a -> 'a) -> map -> 'a -> 'a

  val fold_join_zone:
    both:(Int_Intervals.t -> LOffset.t -> 'a) ->
    conv:(Base.t -> 'a -> 'b) ->
    empty_map:(Memory_zone.t -> 'b) ->
    join:('b -> 'b -> 'b) ->
    empty:'b ->
    Memory_zone.t -> map -> 'b

  val map2:
    cache:Hptmap_sig.cache_type -> symmetric:bool -> idempotent:bool
    -> empty_neutral:bool -> (LOffset.t -> LOffset.t -> LOffset.map2_decide) ->
    (v -> v -> v) -> map -> map -> map

  val shape: map -> LOffset.t Hptmap.Shape(Base.Base).t

  val clear_caches: unit -> unit
end

module type With_default = sig
  include Lattice_type.Join_Semi_Lattice
  include Lattice_type.With_Top with type t := t
  val default: t
  val default_is_bottom : bool
end


module Make_bitwise (V: With_default): Location_map_bitwise with type v = V.t =
struct

  exception Invalid_base

  module LOffset = struct

    include Offsetmap.Make_bitwise(V)
    let copy = Datatype.undefined

    let default_or_bottom b =
      let open Bottom.Operators in
      let+ size = size_from_validity (Base.validity b) in
      create ~size V.default

    let default b =
      match default_or_bottom b with
      | `Bottom -> raise Invalid_base
      | `Value result -> result

  end

  module LBase = struct

    module Hptmap_Info = struct
      let initial_values = []
      let dependencies = [ Ast.self ]
    end

    include Hptmap.Make (Base.Base) (LOffset) (Hptmap_Info)
    let () = Ast.add_monotonic_state self

    (* We override [add] so that the map is canonical: no key should be
       bound to its default value. *)
    let add b offsm m =
      let is_default =
        if Base.is_null b then LOffset.(equal (default Base.null)) offsm
        else LOffset.is_same_value offsm V.default
      in
      if is_default
      then remove b m
      else add b offsm m

    let find b m =
      try `Value (find b m) with Not_found -> LOffset.default_or_bottom b

  end


  type v    = V.t
  type map  = LBase.t
  type lmap = Top | Map of map | Bottom

  let empty_map = LBase.empty
  let empty = Map LBase.empty
  let bottom = Bottom

  let hash = function
    | Top -> 0
    | Bottom -> 17
    | Map x -> LBase.hash x

  let equal a b = match a,b with
    | Top,Top -> true
    | Map m1, Map m2 -> LBase.equal m1 m2
    | Bottom, Bottom -> true
    | (Top | Bottom | Map _),  _ -> false

  let compare_defined compare_lbase m1 m2 =
    match m1, m2 with
    | Bottom, Bottom | Top, Top -> 0
    | Map m1, Map m2 -> compare_lbase m1 m2
    | Bottom, (Top | Map _) | Map _, Top -> -1
    | Top, (Bottom | Map _) | Map _, Bottom -> 1

  let compare =
    if LBase.compare == Datatype.undefined
    then Datatype.undefined
    else compare_defined LBase.compare

  let pretty_generic_printer ?pretty_v ?skip_v ~sep () fmt m =
    match m with
    | Top -> Format.fprintf fmt "@[%sTOP@]" sep
    | Bottom -> Format.fprintf fmt "@[%sUNREACHABLE@]" sep
    | Map m ->
      let pp_one fmt (base, offs) =
        Format.fprintf fmt "@[%a@[<v>%a@]@]"
          Base.pretty base
          (LOffset.pretty_generic
             ?typ:(Base.typeof base) ?pretty_v ?skip_v ~sep ()) offs
      in
      Pretty_utils.pp_iter ~pre:"@[<v>" ~sep:"@ " ~suf:"@]"
        (fun f -> LBase.iter (fun base offset -> f (base, offset)))
        pp_one fmt m

  let pretty = pretty_generic_printer ~sep:"FROM" ()

  let pretty_debug fmt m =
    match m with
    | Top | Bottom -> pretty fmt m
    | Map m -> LBase.pretty_debug fmt m

  include Datatype.Make
      (struct
        type t = lmap
        let reprs = Top :: List.map (fun b -> Map b) LBase.reprs
        let structural_descr =
          Structural_descr.t_sum [| [| LBase.packed_descr |] |]
        let name = LOffset.datatype_name ^ " lmap_bitwise"
        let hash = hash
        let equal = equal
        let compare = compare
        let pretty = pretty
        let rehash = Datatype.identity
        let copy = Datatype.undefined
        let mem_project = Datatype.never_any_project
      end)


  module MC = Frama_c_verified_cores.Model_core_rocq

  let lmb_lat_ops : V.t MC.lat_ops = {
    MC.lo_join = V.join;
    lo_is_included = V.is_included;
    lo_eqb = V.equal;
    lo_top = V.top;
    lo_bottom = V.default;
    lo_default = V.default;
    lo_default_is_bottom = V.default_is_bottom;
  }

  let to_lm = function
    | Bottom -> MC.LMBottom
    | Top -> MC.LMTop
    | Map m -> MC.LMMap m

  let of_lm = function
    | MC.LMBottom -> Bottom
    | MC.LMTop -> Top
    | MC.LMMap m -> Map m

  let to_bo (b : Base.t) (o : LOffset.t) : V.t MC.bit_offsetmap =
    match LOffset.single_interval_value o with
    | Some v ->
      (match LOffset.size_from_validity (Base.validity b) with
       | `Value sz when Z.gt sz Z.zero -> [ ((Z.zero, Z.pred sz), v) ]
       | _ -> [])
    | None ->
      List.rev
        (LOffset.fold
           (fun itvs v acc ->
              Int_Intervals.fold (fun itv a -> (itv, v) :: a) itvs acc)
           o [])

  let of_bo (b : Base.t) (bo : V.t MC.bit_offsetmap) : LOffset.t =
    match bo with
    | [] -> LOffset.empty
    | [ ((lo, hi), v) ] when Z.is_zero lo ->
      LOffset.create ~size:(Z.succ hi) v
    | _ ->
      let size =
        match LOffset.size_from_validity (Base.validity b) with
        | `Value sz -> sz
        | `Bottom ->
          List.fold_left (fun acc ((_, hi), _) -> Z.max acc (Z.succ hi)) Z.zero bo
      in
      let validity = Base.validity b in
      let init = LOffset.create ~size V.default in
      List.fold_left
        (fun acc ((lo, hi), v) ->
           match
             LOffset.add_binding_intervals ~validity ~exact:true
               (Int_Intervals.inject_bounds lo hi) v acc
           with
           | `Value m -> m
           | `Bottom -> acc)
        init bo

  let itvs_to_mc (itvs : Int_Intervals.t) : MC.int_intervals =
    if Int_Intervals.is_top itvs then MC.IItvTop
    else if Int_Intervals.(equal bottom itvs) then MC.IItvBot
    else MC.IItvList (Int_Intervals.project_set itvs)

  let default_bo (b : Base.t) : V.t MC.bit_offsetmap =
    let sz =
      match LOffset.size_from_validity (Base.validity b) with
      | `Value s -> s
      | `Bottom -> Z.zero
    in
    MC.api_bo_create sz V.default

  let is_empty x = MC.api_lmb_top_bot_is_empty LBase.is_empty (to_lm x)
  let is_bottom x = MC.api_lmb_top_bot_is_bottom (to_lm x)

  let fold f m acc =
    let on_offset base itvs = f (Memory_zone.inject base itvs) in
    let on_base base = LOffset.fold (on_offset base) in
    LBase.fold on_base m acc

  let fold_base f m acc = LBase.fold f m acc

  let fold_fuse_same f m acc =
    let on_offset base itvs = f (Memory_zone.inject base itvs) in
    let f' base = LOffset.fold_fuse_same (on_offset base) in
    fold_base f' m acc

  let fold_join_zone ~both ~conv ~empty_map ~join ~empty =
    let cache = Hptmap_sig.PersistentCache "Lmap_bitwise.fold_on_zone" in
    let empty_left _ = empty (* zone over which to fold is empty *) in
    let empty_right z = empty_map z in
    let both b itvs map_b = conv b (both itvs map_b) in
    Memory_zone.fold2_join_heterogeneous
      ~cache ~empty_left ~empty_right ~both ~join ~empty

  let map f m =
    of_lm
      (MC.api_lmb_top_bot_map
         (fun m -> LBase.map (fun om -> LOffset.map f om) m)
         (to_lm m))

  let map2 ~cache ~symmetric ~idempotent ~empty_neutral fv f =
    let aux = LOffset.map2 cache fv f in
    let decide b om1 om2 = match om1, om2 with
      | None, None -> assert false (* decide is never called in this case *)
      | Some m1, None -> aux m1 (LOffset.default b)
      | None, Some m2 -> aux (LOffset.default b) m2
      | Some m1, Some m2 -> aux m1 m2
    in
    if empty_neutral
    then LBase.join ~symmetric ~idempotent ~cache ~decide:(fun _ m1 m2 -> aux m1 m2)
    else LBase.generic_join ~symmetric ~idempotent ~cache ~decide

  let filter_base f m =
    of_lm
      (MC.api_lmb_top_bot_filter_base
         (fun m ->
            let add_if k v acc = if f k then LBase.add k v acc else acc in
            LBase.fold add_if m LBase.empty)
         (to_lm m))

  let add_base_offset add v base offset m =
    let open Bottom.Operators in
    let validity = Base.validity base in
    let result =
      let* offsm = LBase.find base m in
      let+ new_offsm = add ~validity offset v offsm in
      LBase.add base new_offsm m
    in Bottom.value ~bottom:m result

  let add_binding ~exact m (loc:Memory_zone.t) v  =
    let aux_base base itvs acc =
      let validity = Base.validity base in
      match Base.valid_range validity with
      | Base.Invalid_range | Base.Valid_range None -> acc
      | Base.Valid_range (Some (vlo, vhi)) ->
        if LBase.mem base acc then
          match LBase.find base acc with
          | `Bottom -> acc
          | `Value om ->
            match LOffset.add_binding_intervals ~validity ~exact itvs v om with
            | `Bottom -> LBase.remove base acc
            | `Value om' -> LBase.add base om' acc
        else
          let exact_eff = exact && not (Base.is_weak_validity validity) in
          let restricted =
            Int_Intervals.narrow itvs (Int_Intervals.inject_bounds vlo vhi)
          in
          let cur_bo =
            match LOffset.size_from_validity validity with
            | `Bottom -> None
            | `Value sz -> Some (MC.api_bo_create sz V.default)
          in
          match
            MC.api_lmb_add_binding_base_step lmb_lat_ops exact_eff
              (itvs_to_mc restricted) v cur_bo
          with
          | None -> LBase.remove base acc
          | Some bo' -> LBase.add base (of_bo base bo') acc
    in
    match loc, m with
    | Memory_zone.Top (Base.SetLattice.Top, _), _ | _, Top -> Top
    | _, Bottom -> Bottom
    | _, Map m -> Map (Memory_zone.fold_topset_ok aux_base loc m)

  let add_binding_loc ~exact m (loc: Locations.t) v =
    (* Verified drop-in (Model_core, issue #15): compute exactness via
       Model_core_rocq.api_lmb_loc_exact so multi-base or imprecise locations
       perform weak updates. *)
    let module MC = Frama_c_verified_cores.Model_core_rocq in
    let exact =
      if not exact then false
      else
        let ival_to_mc iv =
          if Ival.is_bottom iv then MC.IBot
          else
            try
              let mn, mx, r, m = Ival.min_max_r_mod iv in
              if Z.sign m <= 0 then MC.IRange (mn, mx, Z.zero, Z.one)
              else MC.IRange (mn, mx, r, m)
            with Abstract_interp.Error_Bottom -> MC.IBot
        in
        let bid_map = Hashtbl.create 7 in
        let addr_mc =
          match loc.addr with
          | Addresses.Bits.Top (Base.SetLattice.Top, _) -> MC.ABTop (MC.BSTop, Z.zero)
          | Addresses.Bits.Top (Base.SetLattice.Set bs, _) ->
            let ids = Base.Hptset.fold (fun b acc ->
              let id = Z.of_int (Base.id b) in
              Hashtbl.replace bid_map id b; id :: acc) bs []
            in
            MC.ABTop (MC.BSFin (List.sort_uniq Z.compare ids), Z.zero)
          | Addresses.Bits.Map _ ->
            let entries =
              Addresses.Bits.fold_topset_ok (fun b iv acc ->
                let id = Z.of_int (Base.id b) in
                Hashtbl.replace bid_map id b;
                (id, ival_to_mc iv) :: acc) loc.addr []
            in
            MC.ABMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries)
        in
        let size_mc = match loc.size with `Top -> MC.STop | `Value z -> MC.SValue z in
        let val_to_mc = function
          | Base.Invalid -> MC.VInvalid
          | Base.Empty -> MC.VEmpty
          | Base.Known (a, b) -> MC.VKnown (a, b)
          | Base.Unknown (a, k, b) ->
            MC.VUnknown (a, (match k with None -> Z.minus_one | Some m -> m), b)
          | Base.Variable vv -> MC.VVariable (vv.Base.weak, vv.Base.min_alloc, vv.Base.max_alloc)
        in
        let env id =
          match Hashtbl.find_opt bid_map id with
          | None -> { MC.bi_kind = MC.BKGlobal; bi_validity = MC.VInvalid; bi_read_only = false }
          | Some b -> { MC.bi_kind = MC.BKGlobal; bi_validity = val_to_mc (Base.validity b);
                        bi_read_only = Base.is_read_only b }
        in
        MC.api_lmb_loc_exact env { MC.loc_addr = addr_mc; loc_size = size_mc }
    in
    let size = loc.size in
    let add ~validity = LOffset.add_binding_ival ~validity ~exact ~size in
    let aux_base_offset = add_base_offset add v in
    match loc.addr, m with
    | Addresses.Bits.Top (Base.SetLattice.Top, _), _ | _, Top -> Top
    | _, Bottom -> Bottom
    | _, Map m ->
      Map (Addresses.Bits.fold_topset_ok aux_base_offset loc.addr m)

  let add_base b offsm m =
    of_lm (MC.api_lmb_top_bot_add_base (LBase.add b offsm) (to_lm m))

  let remove_base b m =
    of_lm (MC.api_lmb_top_bot_remove_base (LBase.remove b) (to_lm m))

  let find m loc =
    match loc, m with
    | Memory_zone.Top _, _ | _, Top -> `Value V.top
    | _, Bottom -> `Bottom
    | Memory_zone.Map _, Map m ->
      let treat_offset base itvs acc =
        match Base.validity base with
        | Base.Invalid -> acc
        | validity ->
          let cur_bo =
            match LBase.find base m with
            | `Bottom -> None
            | `Value om -> Some (to_bo base om)
          in
          let itvs_mc =
            if Int_Intervals.is_top itvs then
              match Base.valid_range validity with
              | Base.Invalid_range | Base.Valid_range None -> MC.IItvBot
              | Base.Valid_range (Some (lo, hi)) -> MC.IItvList [ (lo, hi) ]
            else itvs_to_mc itvs
          in
          MC.api_lmb_find_base_step lmb_lat_ops itvs_mc cur_bo acc
      in
      match Memory_zone.fold_i treat_offset loc None with
      | None -> `Bottom
      | Some v -> `Value v


  let top = Top

  (* Verified per-base join preserving Trap #15 canonicality (bo_canon drops
     bases that revert to V.default when not V.default_is_bottom). *)
  let join_on_map =
    let cache = Hptmap_sig.PersistentCache "lmap_bitwise.join" in
    let symmetric = true and idempotent = true in
    let decide_both b v1 v2 =
      if LOffset.is_single_interval v1 && LOffset.is_single_interval v2 then
        let def = if V.default_is_bottom then [] else default_bo b in
        match
          MC.api_lmb_join_base_step lmb_lat_ops def
            (Some (to_bo b v1)) (Some (to_bo b v2))
        with
        | None -> None
        | Some bo -> Some (of_bo b bo)
      else
        let om = LOffset.join v1 v2 in
        if (not V.default_is_bottom) && LOffset.is_same_value om V.default
        then None
        else Some om
    in
    if V.default_is_bottom then
      LBase.merge ~cache ~symmetric ~idempotent
        ~decide_both
        ~decide_left:LBase.Neutral
        ~decide_right:LBase.Neutral
    else
      let decide_one b v =
        match
          MC.api_lmb_join_base_step lmb_lat_ops (default_bo b)
            (Some (to_bo b v)) None
        with
        | None -> None
        | Some bo -> Some (of_bo b bo)
      in
      LBase.merge ~cache ~symmetric ~idempotent
        ~decide_both
        ~decide_left:(LBase.Traversing decide_one)
        ~decide_right:(LBase.Traversing decide_one)

  let join m1 m2 =
    of_lm (MC.api_lmb_top_bot_join join_on_map (to_lm m1) (to_lm m2))

  let is_included_map =
    let name = Format.asprintf "Lmap_bitwise(%s).is_included" V.datatype_name in
    let decide_fst b offs1 =
      MC.api_lmb_is_included_base_step lmb_lat_ops (default_bo b)
        (Some (to_bo b offs1)) None
    in
    let decide_snd b offs2 =
      MC.api_lmb_is_included_base_step lmb_lat_ops (default_bo b)
        None (Some (to_bo b offs2))
    in
    let decide_both b offs1 offs2 =
      MC.api_lmb_is_included_base_step lmb_lat_ops []
        (Some (to_bo b offs1)) (Some (to_bo b offs2))
    in
    (* Verified drop-in (Model_core, issue #13): decide_fast_inclusion assumes
       unbound left bases are bottom; when not V.default_is_bottom, empty left
       subtrees hold V.default and must be checked against right bindings. *)
    let decide_fast =
      if V.default_is_bottom then LBase.decide_fast_inclusion
      else (fun t1 t2 -> if t1 == t2 then LBase.PTrue else LBase.PUnknown)
    in
    LBase.binary_predicate (Hptmap_sig.PersistentCache name) LBase.UniversalPredicate
      ~decide_fast
      ~decide_fst ~decide_snd ~decide_both

  let is_included m1 m2 =
    MC.api_lmb_top_bot_is_included is_included_map (to_lm m1) (to_lm m2)


  let shape x = x
  let clear_caches () = LBase.clear_caches () ; LOffset.clear_caches ()

end
