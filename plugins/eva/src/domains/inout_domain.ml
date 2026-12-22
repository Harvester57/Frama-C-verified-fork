(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)


type inout = {
  (* over-approximation of the memory locations written by the function *)
  over_outputs: Memory_zone.t;
  (* over-approximation of the memory locations read by the function *)
  over_inputs: Memory_zone.t;
  (* under-approximation of the memory locations written by the function *)
  under_outputs: Memory_zone.t;
  (* over-approximation of the memory locations parts read by the function
     that are parts of its inputs (i.e. that the function has not written
     previously) *)
  operational_inputs: Memory_zone.t;
}


(* Lattice structure for the abstract state above *)
module LatticeInout = struct

  (* Name of the domain *)
  let name = "inout"

  (* Frama-C "datatype" for type [inout] *)
  include Datatype.Make_with_collections(struct
      include Datatype.Serializable_undefined

      type t = inout
      let name = "Eva.Inout_domain.LatticeInout"

      let reprs = [ {
          over_outputs = List.hd Memory_zone.reprs;
          over_inputs = List.hd Memory_zone.reprs;
          under_outputs = List.hd Memory_zone.reprs;
          operational_inputs = List.hd Memory_zone.reprs;
        } ]

      let structural_descr =
        Structural_descr.t_record [|
          Memory_zone.packed_descr;
          Memory_zone.packed_descr;
          Memory_zone.packed_descr;
          Memory_zone.packed_descr;
        |]

      let compare m1 m2 =
        let c = Memory_zone.compare m1.over_outputs m2.over_outputs in
        if c <> 0 then c
        else
          let c = Memory_zone.compare m1.over_inputs m2.over_inputs in
          if c <> 0 then c
          else
            let c = Memory_zone.compare m1.under_outputs m2.under_outputs in
            if c <> 0 then c
            else Memory_zone.compare m1.operational_inputs m2.operational_inputs

      let equal = Datatype.from_compare

      let pretty fmt c =
        Format.fprintf fmt
          "@[<v 2>Over outputs:@ @[<hov>%a@]@]@.\
           @[<v 2>Over inputs:@ @[<hov>%a@]@]@.\
           @[<v 2>Sure outputs:@ @[<hov>%a@]@]@.\
           @[<v 2>Operational inputs:@ @[<hov>%a@]@]"
          Memory_zone.pretty c.over_outputs
          Memory_zone.pretty c.over_inputs
          Memory_zone.pretty c.under_outputs
          Memory_zone.pretty c.operational_inputs

      let hash m =
        Hashtbl.hash (Memory_zone.hash m.over_outputs,
                      Memory_zone.hash m.over_inputs,
                      Memory_zone.hash m.under_outputs,
                      Memory_zone.hash m.operational_inputs)

      let copy c = c

    end)

  (* Initial abstract at the beginning of the computation: nothing written
     or read so far. *)
  let empty = {
    over_outputs = Memory_zone.bottom;
    over_inputs = Memory_zone.bottom;
    under_outputs = Memory_zone.bottom;
    operational_inputs = Memory_zone.bottom;
  }

  (* Top state: everything read or written, nothing written in a sure way *)
  let top = {
    over_outputs = Memory_zone.top;
    over_inputs = Memory_zone.top;
    under_outputs = Memory_zone.bottom;
    operational_inputs = Memory_zone.top;
  }

  (* Join: over-approximation are joined, under-approximation are met. *)
  let join c1 c2 = {
    over_outputs = Memory_zone.join c1.over_outputs c2.over_outputs;
    over_inputs = Memory_zone.join c1.over_inputs c2.over_inputs;
    under_outputs = Memory_zone.meet c1.under_outputs c2.under_outputs;
    operational_inputs = Memory_zone.join c1.operational_inputs c2.operational_inputs;
  }

  (* The memory locations are finite, so the ascending chain property is
     already verified. We simply use a join. *)
  let widen _ _ c1 c2 = join c1 c2

  let narrow c1 c2 =
    `Value
      { over_outputs = Memory_zone.narrow c1.over_outputs c2.over_outputs;
        over_inputs = Memory_zone.narrow c1.over_inputs c2.over_inputs;
        under_outputs = Memory_zone.link c1.under_outputs c2.under_outputs;
        operational_inputs =
          Memory_zone.narrow c1.operational_inputs c2.operational_inputs; }

  (* Inclusion testing: pointwise for over-approximations, counter-pointwise
     for under-approximations *)
  let is_included c1 c2 =
    Memory_zone.is_included c1.over_outputs c2.over_outputs &&
    Memory_zone.is_included c1.over_inputs c2.over_inputs &&
    Memory_zone.is_included c2.under_outputs c1.under_outputs &&
    Memory_zone.is_included c1.operational_inputs c2.operational_inputs

end

module Transfer = struct
  module IS = Frama_c_verified_eva_v10_cores.Inout_sign_core_rocq

  let add_itv_pair (lo, hi) acc = IS.insert_itv lo hi acc

  let enc_finite_intervals (itvs : Int_Intervals.t) : IS.int_intervals =
    IS.itv_of_list (Int_Intervals.fold add_itv_pair itvs [])

  let enc_intervals (itvs : Int_Intervals.t) : IS.int_intervals =
    if Int_Intervals.is_top itvs then IS.IItvTop
    else enc_finite_intervals itvs

  let dec_intervals = function
    | IS.IItvBot -> Int_Intervals.bottom
    | IS.IItvTop -> Int_Intervals.top
    | IS.IItvList pairs ->
      List.fold_left
        (fun acc (lo, hi) ->
           Int_Intervals.join acc (Int_Intervals.inject_bounds lo hi))
        Int_Intervals.bottom pairs

  let encode_zone id_to_base (z : Memory_zone.t) : IS.zone =
    match z with
    | Memory_zone.Top (Base.SetLattice.Top, _) -> IS.ZTop (IS.BSTop, Z.zero)
    | Memory_zone.Top (Base.SetLattice.Set s, _) ->
      Base.Hptset.iter (fun b -> Hashtbl.replace id_to_base (Base.id b) b) s;
      let ids =
        Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s []
        |> List.sort_uniq Z.compare
      in
      IS.ZTop (IS.BSFin ids, Z.zero)
    | Memory_zone.Map _ ->
      let entries =
        Memory_zone.fold_i
          (fun b itvs acc ->
             Hashtbl.replace id_to_base (Base.id b) b;
             match enc_intervals itvs with
             | IS.IItvBot -> acc
             | enc -> (Z.of_int (Base.id b), enc) :: acc)
          z []
        |> List.sort (fun (a, _) (b, _) -> Z.compare a b)
      in
      IS.ZMap entries

  let decode_zone id_to_base = function
    | IS.ZTop (IS.BSTop, _) -> Memory_zone.top
    | IS.ZTop (IS.BSFin ids, _) ->
      List.fold_left
        (fun acc bid ->
           match Hashtbl.find_opt id_to_base (Z.to_int bid) with
           | None -> acc
           | Some b ->
             Memory_zone.join acc (Memory_zone.inject b Int_Intervals.top))
        Memory_zone.bottom ids
    | IS.ZMap entries ->
      List.fold_left
        (fun acc (bid, itv) ->
           match Hashtbl.find_opt id_to_base (Z.to_int bid) with
           | None -> acc
           | Some b ->
             Memory_zone.join acc (Memory_zone.inject b (dec_intervals itv)))
        Memory_zone.bottom entries

  let encode_io id_to_base (c : inout) : IS.inout =
    IS.api_io
      (encode_zone id_to_base c.over_outputs)
      (encode_zone id_to_base c.over_inputs)
      (encode_zone id_to_base c.under_outputs)
      (encode_zone id_to_base c.operational_inputs)

  let decode_io id_to_base (c : IS.inout) : inout =
    let oo, (oi, (uo, opi)) = IS.api_io_view c in
    {
      over_outputs = decode_zone id_to_base oo;
      over_inputs = decode_zone id_to_base oi;
      under_outputs = decode_zone id_to_base uo;
      operational_inputs = decode_zone id_to_base opi;
    }

  (* Approximations of two consecutive statements [s1; s2], respectively
     abstracted as [c1] and [c2], routed live through verified
     InoutSign_core api_catenate. *)
  let catenate c1 c2 =
    let id_to_base = Hashtbl.create 16 in
    let r1 = encode_io id_to_base c1 in
    let r2 = encode_io id_to_base c2 in
    decode_io id_to_base (IS.api_catenate r1 r2)

  (* Effects of a conditional [if (e)]. [to_z] converts the lvalues present
     in [e] into locations. Nothing is written, the memory locations
     present in [e] are read. *)
  let effects_assume to_z e =
    let inputs = Eva_ast.PreciseDepsOf.zone_of_exp to_z e in
    {
      over_outputs = Memory_zone.bottom;
      over_inputs = inputs;
      under_outputs = Memory_zone.bottom;
      operational_inputs = inputs;
    }

  (* Assumption transfer routed live through verified InoutSign_core
     api_io_assume. *)
  let assume_zone inputs state =
    let id_to_base = Hashtbl.create 16 in
    let r_in = encode_zone id_to_base inputs in
    let r_st = encode_io id_to_base state in
    decode_io id_to_base (IS.api_io_assume r_in r_st)

  (* InoutSign_core (#116): entry state resets global initializer effects
     through verified api_io_entry_state so global initializers are not
     recorded as sure outputs or inputs of the entry point. *)
  let entry_state inits =
    let id_to_base = Hashtbl.create 16 in
    let r_inits = List.map (encode_io id_to_base) inits in
    decode_io id_to_base (IS.api_io_entry_state r_inits)

  (* InoutSign_core (#114): collect live read zones of call arguments and
     indirect function pointer expressions at a call site, using the
     unsubstituted caller expressions so recursive calls match [valuation]. *)
  let call_reads_zone to_z ~pos call recursion =
    let stmt = Position.Local.stmt pos in
    match stmt.Cil_types.skind with
    | Cil_types.Instr (Cil_types.Call (_, callee, cil_args, _)) ->
      let callee_zone =
        match callee with
        | Cil_types.Var _ -> Memory_zone.bottom
        | Cil_types.Mem fexp ->
          Eva_ast.PreciseDepsOf.zone_of_exp to_z (Eva_ast.translate_exp fexp)
      in
      List.fold_left
        (fun acc e ->
           Memory_zone.join acc
             (Eva_ast.PreciseDepsOf.zone_of_exp to_z (Eva_ast.translate_exp e)))
        callee_zone cil_args
    | Cil_types.Instr (Cil_types.Local_init (_, Cil_types.ConsInit (_, cil_args, _), _)) ->
      List.fold_left
        (fun acc e ->
           Memory_zone.join acc
             (Eva_ast.PreciseDepsOf.zone_of_exp to_z (Eva_ast.translate_exp e)))
        Memory_zone.bottom cil_args
    | _ ->
      let unsubst_exp e =
        match recursion with
        | None -> e
        | Some r ->
          let tbl = Cil_datatype.Varinfo.Hashtbl.create 9 in
          List.iter
            (fun (orig, copy) -> Cil_datatype.Varinfo.Hashtbl.add tbl copy orig)
            r.Eval.substitution;
          let rewrite_varinfo ~visitor:_ vi =
            match Cil_datatype.Varinfo.Hashtbl.find_opt tbl vi with
            | None -> vi
            | Some vi' -> vi'
          in
          Eva_ast.Rewrite.visit_exp
            { Eva_ast.Rewrite.default with rewrite_varinfo } e
      in
      let z1 =
        List.fold_left
          (fun acc arg ->
             Memory_zone.join acc
               (Eva_ast.PreciseDepsOf.zone_of_exp to_z
                  (unsubst_exp arg.Eval.concrete)))
          Memory_zone.bottom call.Eval.arguments
      in
      List.fold_left
        (fun acc (e, _) ->
           Memory_zone.join acc
             (Eva_ast.PreciseDepsOf.zone_of_exp to_z (unsubst_exp e)))
        z1 call.Eval.rest

  (* InoutSign_core (#114, #115): finalize a call with live call-argument and
     function-pointer read zones plus reverted recursion substitution through
     verified api_io_finalize_call. *)
  let finalize_call ~call_reads recursion ~pre ~post =
    let id_to_base = Hashtbl.create 16 in
    let sub =
      match recursion with
      | None -> []
      | Some r ->
        List.map
          (fun (copy_vi, orig_vi) ->
             let b_copy = Base.of_varinfo copy_vi in
             let b_orig = Base.of_varinfo orig_vi in
             Hashtbl.replace id_to_base (Base.id b_copy) b_copy;
             Hashtbl.replace id_to_base (Base.id b_orig) b_orig;
             (Z.of_int (Base.id b_copy), Z.of_int (Base.id b_orig)))
          r.Eval.substitution
    in
    let r_args = encode_zone id_to_base call_reads in
    let r_pre = encode_io id_to_base pre in
    let r_post = encode_io id_to_base post in
    decode_io id_to_base (IS.api_io_finalize_call r_args sub r_pre r_post)

  let decode_inout_under_outputs outputs res_st =
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    if res_st.EG.io_under_out <> [] then outputs else Memory_zone.bottom

  (* Effects of an assignment [lv = e]. [to_z] converts the lvalues present
     in [lv] and [e] into locations. *)
  let effects_assign to_z lv e =
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    let inputs_e = Eva_ast.PreciseDepsOf.zone_of_exp to_z e in
    let inputs_lv =
      Eva_ast.PreciseDepsOf.indirect_zone_of_lval to_z lv.Eval.lval
    in
    let inputs = Memory_zone.join inputs_e inputs_lv in
    let outputs =
      Precise_locs.enumerate_valid_bits Locations.Write lv.Eval.lloc
    in
    let exact_outputs = Precise_locs.cardinal_zero_or_one lv.Eval.lloc in
    (* EvaGap_core (#436): exclude volatile targets from under_outputs via
       verified api_inout_assign. *)
    let base_is_volatile = function
      | Base.Var (vi, _) | Base.Allocated (vi, _, _) ->
        Ast_types.C.is_volatile vi.Cil_types.vtype
      | Base.Absolute { volatile; _ } -> volatile
      | _ -> false
    in
    let is_vol =
      Ast_types.C.is_volatile lv.Eval.lval.Eva_ast.typ
      || (match Memory_zone.get_bases outputs with
          | Base.SetLattice.Top -> true
          | Base.SetLattice.Set bases ->
            Base.Hptset.exists base_is_volatile bases)
    in
    let loc_id =
      match Memory_zone.get_bases outputs with
      | Base.SetLattice.Set bases ->
        (match Base.Hptset.elements bases with
         | b :: _ -> Z.of_int (Base.id b)
         | [] -> Z.zero)
      | Base.SetLattice.Top -> Z.zero
    in
    let empty_st =
      { EG.io_over_out = []; io_over_in = [];
        io_under_out = []; io_op_in = [] }
    in
    let under_outputs =
      decode_inout_under_outputs outputs
        (EG.api_inout_assign exact_outputs is_vol loc_id empty_st)
    in
    {
      over_outputs = outputs;
      over_inputs = inputs;
      under_outputs;
      operational_inputs = inputs;
    }

  (* Removes a list of variables from a state. Used to model exiting a
     scope. *)
  let remove_variables vars state =
    let bases =
      List.fold_left
        (fun acc v -> Base.Set.add (Base.of_varinfo v) acc)
        Base.Set.empty vars
    in
    let rm = Memory_zone.filter_base (fun b -> not (Base.Set.mem b bases)) in {
      over_outputs = rm state.over_outputs;
      over_inputs = rm state.over_inputs;
      under_outputs = rm state.under_outputs;
      operational_inputs = rm state.operational_inputs;
    }

end

module Domain = struct

  type state = inout
  type value = Cvalue.V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  include (LatticeInout: sig
             include Datatype.S_with_collections with type t = state
             include Abstract_domain.Lattice with type state := state
           end)

  include Domain_builder.Complete (LatticeInout)

  let enter_scope _kind _vars state = state
  let leave_scope _kf vars state = Transfer.remove_variables vars state

  let to_z valuation lv =
    match valuation.Abstract_domain.find_loc lv with
    | `Value loc -> loc.Eval.loc
    | `Top -> Precise_locs.loc_top (* should not occur *)

  module Call_reads =
    State_builder.Hashtbl
      (Position.Local.Hashtbl)
      (Memory_zone)
      (struct
        let name = "Eva.Inout_domain.Call_reads"
        let size = 17
        let dependencies = [ Self.state ]
      end)

  let assign ~pos lv e _v valuation state =
    let to_z = to_z valuation in
    let effects = Transfer.effects_assign to_z lv e in
    match pos with
    | Position.GlobalInit _ ->
      `Value (Transfer.entry_state [state; effects])
    | Position.Local _ | Position.RootCall _ ->
      `Value (Transfer.catenate state effects)

  let assume ~pos e _pos valuation state =
    let to_z = to_z valuation in
    match pos with
    | Position.GlobalInit _ ->
      let effects = Transfer.effects_assume to_z e in
      `Value (Transfer.entry_state [state; effects])
    | Position.Local _ | Position.RootCall _ ->
      let inputs = Eva_ast.PreciseDepsOf.zone_of_exp to_z e in
      `Value (Transfer.assume_zone inputs state)

  let start_call ~pos call recursion valuation _state =
    let to_z = to_z valuation in
    let reads = Transfer.call_reads_zone to_z ~pos call recursion in
    Call_reads.replace pos reads;
    `Value LatticeInout.empty

  let finalize_call ~pos _call recursion ~pre ~post =
    let call_reads =
      try Call_reads.find pos
      with Not_found -> Memory_zone.bottom
    in
    `Value (Transfer.finalize_call ~call_reads recursion ~pre ~post)

  let update _valuation state = `Value state

  (* Memexec *)
  let relate _bases _state = Base.SetLattice.empty

  (* Initial state. Initializers are singletons, so we store nothing. *)
  let empty () = LatticeInout.empty
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state  = state

  (* TODO *)
  let logic_assign _assign _location _state = top

  let top_query = `Value (Cvalue.V.top, None), Alarmset.all

  let extract_expr ~oracle:_ _context _state _expr = top_query
  let extract_lval ~oracle:_ _context _state _lv _locs = top_query

  let overwrite bases ~on:state ~by =
    (* EvaGap_core (#436): propagate over_inputs and operational_inputs from
       [by] via verified api_inout_overwrite instead of dropping them. *)
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    let zone = Memory_zone.of_bases bases in
    let zone_ids z =
      match Memory_zone.get_bases z with
      | Base.SetLattice.Top -> []
      | Base.SetLattice.Set s ->
        Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s []
        |> List.sort_uniq Z.compare
    in
    let full_under_ids =
      match Memory_zone.get_bases state.under_outputs with
      | Base.SetLattice.Top -> []
      | Base.SetLattice.Set s ->
        Base.Hptset.fold
          (fun b acc ->
             let bz = Memory_zone.inject b Int_Intervals.top in
             if Memory_zone.is_included bz state.under_outputs
             then Z.of_int (Base.id b) :: acc
             else acc)
          s []
        |> List.sort_uniq Z.compare
    in
    let st_core =
      { EG.io_over_out = zone_ids state.over_outputs;
        io_over_in = zone_ids state.over_inputs;
        io_under_out = full_under_ids;
        io_op_in = zone_ids state.operational_inputs }
    in
    let out_ids = zone_ids (Memory_zone.join zone by.over_outputs) in
    let in_ids = zone_ids (Memory_zone.join by.over_inputs by.operational_inputs) in
    let res = EG.api_inout_overwrite out_ids in_ids st_core in
    let keep_bases ids z =
      if Memory_zone.is_top z then z
      else
        let id_set =
          List.fold_left (fun s z_id -> Z.Set.add z_id s) Z.Set.empty ids
        in
        Memory_zone.filter_base (fun b -> Z.Set.mem (Z.of_int (Base.id b)) id_set) z
    in
    let over_outputs =
      Memory_zone.join state.over_outputs (Memory_zone.join zone by.over_outputs)
    in
    let over_inputs = Memory_zone.join state.over_inputs by.over_inputs in
    let operational_inputs =
      let new_op =
        if Memory_zone.is_top by.operational_inputs then by.operational_inputs
        else
          let diffed = Memory_zone.diff by.operational_inputs state.under_outputs in
          keep_bases res.EG.io_op_in diffed
      in
      Memory_zone.join state.operational_inputs new_op
    in
    { over_outputs; over_inputs; under_outputs = state.under_outputs; operational_inputs }
end

include Domain

let registered =
  let name = "inout"
  and descr = "Infers the inputs and outputs of each function." in
  Abstractions.Domain.register ~name ~descr ~experimental:true (module Domain)
