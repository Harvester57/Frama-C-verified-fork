(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Eval
open Offsm_value

module Bw = Frama_c_verified_eva_v10_cores.Bitwise_offsm_rocq

let store_redundant = false
(** If [true], the offsetmap domain stores information that can probably be
    re-synthesized from the value domain. Otherwise, we try to avoid such
    redundancies. Setting this variable to [true] is helpful to find
    unsoundnesses in the domain through testing, because many more expressions
    end up being handled. *)

module Default_offsetmap = struct
  open Cvalue

  let is_top m = V_Offsetmap.is_same_value m V_Or_Uninitialized.top

  let default_offsetmap b =
    match b with
    | Base.Var _ | Base.CLogic_Var _ | Base.Allocated _
    | Base.Null | Base.Absolute _ ->
      let validity = Base.validity b in
      match V_Offsetmap.size_from_validity validity with
      | `Bottom -> `Bottom
      | `Value size ->
        `Value (V_Offsetmap.create_isotropic ~size V_Or_Uninitialized.top)

  let default_contents = Lmap.Top V_Or_Uninitialized.top

  let name = "Eval_Offsm.Default_offsetmap"
end

(** This domain ignores initialization and danglingness alarms entirely.
    During pretty-printing, we skip them altogether.
    (In fact, it should be possible to prove inductively that everything
    is initialized except Top, because no computation introduces initialized
    bits, and nothing is initially uninitialized. *)
module V_Or_Uninitialized = struct
  include Cvalue.V_Or_Uninitialized

  let pretty_typ typ fmt v =
    let v = get_v v in
    if Cvalue.V.is_bottom v then Format.pp_print_string fmt "INDET"
    else pretty_typ typ fmt (initialized v)

  let pretty fmt v = pretty_typ None fmt v
end

module V_Offsetmap = struct
  include Cvalue.V_Offsetmap

  let pretty_generic ?typ ?pretty_v ?skip_v ?sep () fmt t =
    let pretty_v = Option.value ~default:V_Or_Uninitialized.pretty_typ pretty_v in
    pretty_generic ?typ ~pretty_v ?skip_v ?sep () fmt t
end

module Memory = struct
  include
    Lmap.Make_LOffset(V_Or_Uninitialized)(V_Offsetmap)(Default_offsetmap)

  let name = "bitwise"

  let widen kf stmt s1 s2 =
    let priority, hint = Widen.getWidenHints kf stmt in
    widen ~priority ~hint s1 s2

  let narrow x _y = `Value x
end


module D : Abstract_domain.Leaf
  with type state = Memory.t
   and type value = offsm_or_top
   and type location = Precise_locs.precise_location
= struct
  type value = offsm_or_top
  type state = Memory.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Abstract_value.Leaf (module Offsm_value.Offsm)
  let location_dependencies = Main_locations.ploc

  include (Memory: sig
             include Datatype.S_with_collections with type t = state
             include Abstract_domain.Lattice with type state := state
           end)

  include Domain_builder.Complete (Memory)

  let empty _ = Memory.empty_map

  let enter_scope _kind _vars state = state (* default is Top, nothing to do *)
  let leave_scope _kf vars state =
    Memory.remove_variables vars state

  let update _valuation st = `Value st (* TODO? *)

  let ival_in_of_ival (i : Ival.t) : Bw.ival_in =
    if Ival.is_bottom i then Bw.IBot
    else if Ival.is_float i && not (Ival.is_int i) then
      Bw.IRange (None, None, Z.zero, Z.one)
    else
      try
        let mn, mx, r, m = Ival.min_max_r_mod i in
        let singleton =
          match mn, mx with
          | Some a, Some b -> Z.equal a b
          | _ -> false
        in
        if singleton || Z.sign m <= 0 || Z.sign r < 0 || Z.compare r m >= 0 then
          Bw.IRange (mn, mx, Z.zero, Z.one)
        else
          Bw.IRange (mn, mx, r, m)
      with Abstract_interp.Error_Bottom -> Bw.IBot

  let base_info_of_base (b : Base.t) : Bw.base_info =
    let bi_kind =
      match b with
      | Base.Null -> Bw.BKNull
      | Base.Var (vi, _) ->
        if vi.Cil_types.vglob then Bw.BKGlobal
        else if vi.Cil_types.vformal then Bw.BKFormal
        else Bw.BKLocal
      | Base.CLogic_Var _ -> Bw.BKLogic
      | Base.Allocated _ -> Bw.BKAllocated
      | Base.Absolute _ -> Bw.BKAbsolute
    in
    let bi_validity =
      match Base.validity b with
      | Base.Invalid -> Bw.VInvalid
      | Base.Empty -> Bw.VEmpty
      | Base.Known (a, e) -> Bw.VKnown (a, e)
      | Base.Unknown (a, k, e) ->
        Bw.VUnknown (a, Option.value ~default:Z.minus_one k, e)
      | Base.Variable v ->
        Bw.VVariable (v.Base.weak, v.Base.min_alloc, v.Base.max_alloc)
    in
    { Bw.bi_kind; Bw.bi_validity; Bw.bi_read_only = Base.is_read_only b }

  let store_via_bw (loc : Locations.t) (state : state) (o_opt : V_Offsetmap.t option) : state =
    let bid_of_base b =
      if Base.is_null b then Z.zero else Z.of_int (Base.id b)
    in
    let base_table =
      let add_base acc b = (bid_of_base b, b) :: acc in
      let from_state =
        match state with
        | Memory.Bottom | Memory.Top -> []
        | Memory.Map m -> Memory.fold (fun b _ acc -> add_base acc b) m []
      in
      match loc.Locations.addr with
      | Addresses.Bits.Top (Base.SetLattice.Top, _) -> from_state
      | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
        Base.Hptset.fold (fun b acc -> add_base acc b) s from_state
      | Addresses.Bits.Map _ ->
        Addresses.Bits.fold_topset_ok
          (fun b _ acc -> add_base acc b) loc.Locations.addr from_state
    in
    let env : Bw.model_env = fun z ->
      match List.find_opt (fun (k, _) -> Z.equal k z) base_table with
      | Some (_, b) -> base_info_of_base b
      | None ->
        { Bw.bi_kind = Bw.BKGlobal;
          Bw.bi_validity = Bw.VInvalid;
          Bw.bi_read_only = false }
    in
    let bw_loc_addr =
      match loc.Locations.addr with
      | Addresses.Bits.Top (Base.SetLattice.Top, _) ->
        Bw.ABTop (Bw.BSTop, Z.zero)
      | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
        let ids =
          Base.Hptset.fold (fun b acc -> bid_of_base b :: acc) s []
          |> List.sort_uniq Z.compare
        in
        Bw.ABTop (Bw.BSFin ids, Z.zero)
      | Addresses.Bits.Map _ ->
        let entries =
          Addresses.Bits.fold_topset_ok
            (fun b iv acc -> (bid_of_base b, ival_in_of_ival iv) :: acc)
            loc.Locations.addr []
          |> List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2)
        in
        Bw.ABMap entries
    in
    let bw_loc_size =
      match loc.Locations.size with
      | `Top -> Bw.STop
      | `Value sz -> Bw.SValue sz
    in
    let bw_loc = { Bw.loc_addr = bw_loc_addr; Bw.loc_size = bw_loc_size } in
    let bw_offsm_shape (om : V_Offsetmap.t) : Bw.offsetmap =
      let sz = V_Offsetmap.fold (fun (_, hi) _ _ -> Z.succ hi) om Z.zero in
      if Z.leq sz Z.zero then []
      else
        [ { Bw.sl_lo = Z.zero;
            sl_hi = Z.pred sz;
            sl_rem = Z.zero;
            sl_modu = Z.one;
            sl_val = Bw.vou_top } ]
    in
    let bw_st =
      match state with
      | Memory.Bottom -> Bw.api_bw_bottom
      | Memory.Top -> Bw.api_bw_top
      | Memory.Map m ->
        let pt =
          Memory.fold
            (fun b om acc -> Bw.pt_add (bid_of_base b) (bw_offsm_shape om) acc)
            m Bw.pt_empty
        in
        Bw.BWMap pt
    in
    let bw_v =
      match o_opt with
      | None -> Bw.Top
      | Some o -> Bw.O (bw_offsm_shape o)
    in
    match Bw.api_bw_store env (Machine.little_endian ()) true bw_loc bw_v bw_st with
    | Bw.BWBottom -> Memory.bottom
    | Bw.BWTop -> Memory.top
    | Bw.BWMap pt' ->
      let rec rebuild pt acc = function
        | [] -> acc
        | (b, om) :: rest ->
          let acc' =
            match Bw.pt_find (bid_of_base b) pt with
            | None -> acc
            | Some _ -> Memory.add_base b om acc
          in
          rebuild pt acc' rest
      in
      let entries =
        match state with
        | Memory.Bottom | Memory.Top -> []
        | Memory.Map m -> Memory.fold (fun b om acc -> (b, om) :: acc) m []
      in
      rebuild pt' Memory.empty_map entries

  let kill loc state =
    match loc.Locations.size with
    | `Top when not (Addresses.Bits.is_bottom loc.Locations.addr) ->
      store_via_bw loc state None
    | `Value sz
      when Z.leq sz Z.zero && not (Addresses.Bits.is_bottom loc.Locations.addr) ->
      store_via_bw loc state None
    | _ ->
      Memory.add_binding ~exact:true state loc V_Or_Uninitialized.top

  let store loc state v =
    let state' =
      match v with
      | Top -> kill loc state
      | O o ->
        if not store_redundant && V_Offsetmap.is_single_interval o then
          kill loc state
        else
          match loc.Locations.size with
          | `Top ->
            (* BitwiseOffsm_core (#40): route Top-size stores through verified
               Bw.api_bw_store to soundly topify affected bases instead of
               raising Assert_failure. *)
            store_via_bw loc state (Some o)
          | `Value size ->
            if Z.leq size Z.zero then
              store_via_bw loc state (Some o)
            else
              Memory.paste_offsetmap
                ~from:o ~dst_addr:loc.addr ~size ~exact:true state
    in
    match state' with
    | Memory.Bottom -> `Bottom
    | _ -> `Value state'

  let generic_assign lv value state =
    let loc = Precise_locs.imprecise_location lv.lloc in
    let v = Eval.value_assigned value in
    let v = match v with
      | `Value v -> v
      (* Copy of fully indeterminate bits. We could store an uninitialized
         bottom, or something like that. Since this would be redundant
         with the legacy domain, we just drop the value. *)
      | `Bottom -> Top
    in
    store loc state v

  let assign ~pos:_ lv _e assignment _valuation state =
    generic_assign lv assignment state

  let assume ~pos:_ _ _ _ state = `Value state

  let finalize_call ~pos:_ _call _recursion ~pre:_ ~post = `Value post

  let start_recursive_call recursion state =
    let vars = List.map fst recursion.substitution @ recursion.withdrawal in
    Memory.remove_variables vars state

  let start_call ~pos:_ _call recursion valuation state =
    update valuation state >>-: fun state ->
    let start_recursive_call r = start_recursive_call r state in
    Option.fold ~some:start_recursive_call ~none:state recursion

  let extract_expr ~oracle:_ _context _state _exp =
    `Value (Offsm_value.Offsm.top, None), Alarmset.all

  (* Basic 'find' on a location *)
  let find_loc state loc =
    let size = Z_or_top.project loc.Locations.size in
    let o = Memory.copy_offsetmap loc.Locations.addr size state in
    o >>-: fun o ->
    if Default_offsetmap.is_top o ||
       (not store_redundant && V_Offsetmap.is_single_interval o)
    then Offsm_value.Offsm.top
    else O o

  let extract_lval ~oracle:_ _context state lv locs =
    let o =
      if Main_locations.PLoc.is_volatile locs ||
         not (Ast_types.C.is_scalar lv.Eva_ast.typ)
      then
        `Value (Top, None)
      else
        try
          let aux_loc loc o =
            let o' = find_loc state loc in
            Bottom.join Offsm_value.Offsm.join o o'
          in
          Precise_locs.fold aux_loc locs `Bottom >>-: fun v ->
          v, None
        with Abstract_interp.Error_Top -> `Value (Top, None)
    in
    o, Alarmset.all

  (* Memexec *)
  let relate _bases _state = Base.SetLattice.empty

  let filter = Memory.filter_by_shape
  let project = filter

  let overwrite bases ~on:state ~by =
    let state =
      Memory.filter_base (fun b -> not (Base.Hptset.mem b bases)) state
    in
    match by with
    | Memory.Bottom | Memory.Top as state -> state
    | Memory.Map outputs -> Memory.fold Memory.add_base outputs state

  let reuse bases ~current_input ~previous_output =
    overwrite bases ~on:current_input ~by:previous_output

  (* Initial state *)
  let initialize_variable_using_type _ _ state = state
  let initialize_variable _ _ ~initialized:_ _ state = state

  (* Logic *)
  let logic_assign _assign location state =
    let loc = Precise_locs.imprecise_location location in
    kill loc state
end

let registered =
  let name = "bitwise"
  and descr =
    "Infers bitwise information to interpret more precisely bitwise operators."
  in
  Abstractions.Domain.register ~name ~descr ~priority:6 (module D)
