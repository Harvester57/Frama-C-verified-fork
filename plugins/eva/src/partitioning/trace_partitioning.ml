(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Partition

module Make
    (Abstract: Engine_abstractions_sig.S)
    (Kf : sig val kf: kernel_function end) =
struct
  module Partition_parameters = Partitioning_parameters.Make (Kf)

  open Kf
  open Partition_parameters

  module Domain = Abstract.Dom

  module Index = Partitioning_index.Make (Domain)
  module Flow = Partition.MakeFlow (Abstract)

  type state = Domain.t

  type store = {
    flow_actions_v : action list; (* partitioning actions to be applied *)
    rationing: bool; (* Is there a slevel rationing in above actions? *)
    store_stmt : stmt option;
    store_is_loop_head : bool;
    mutable store_index : Index.t; (* Index of all states stored: used to quickly remove
                                      new states that have already been propagated. *)
    mutable store_partition : state partition; (* partition of states *)
    mutable incoming_states : int; (* number of incoming states. *)
  }

  type flow = Flow.t

  type tank = {
    mutable tank_states : state partition;
  }

  type widening_state = {
    mutable widened_state : state option;
    mutable previous_state : state;
    mutable widening_counter : int;
    mutable widening_iter : int;
    mutable widening_steps : int; (* count the number of successive widenings *)
  }

  type widening = {
    widening_stmt : stmt;
    mutable widening_partition : widening_state partition;
  }

  (* Constructors *)

  let empty_store (v : Eva_automata.vertex) : store =
    let flow_actions_v, rationing = flow_actions_v v in
    {
      flow_actions_v;
      rationing;
      store_stmt = Eva_automata.Vertex.stmt v;
      store_is_loop_head = Eva_automata.Vertex.is_loop_head v;
      store_index = Index.empty ();
      store_partition = Partition.empty;
      incoming_states = 0;
    }

  let empty_flow : flow = Flow.empty

  let empty_tank () : tank =
    { tank_states = Partition.empty }

  let empty_widening (vertex : Eva_automata.vertex) : widening =
    let stmt = Eva_automata.Vertex.stmt vertex in
    {
      widening_stmt = Option.value ~default:Cil.invalidStmt stmt;
      widening_partition = Partition.empty;
    }

  let initial_tank (states : state list) : tank =
    let flow = Flow.initial states in
    (* Split the initial partition according to the global split settings *)
    let states = List.fold_left Flow.transfer_keys flow universal_splits in
    { tank_states = Flow.to_partition states }


  (* Pretty printing *)

  let pretty_store (fmt : Format.formatter) (s : store) : unit =
    Partition.iter (fun _key state -> Domain.pretty fmt state) s.store_partition

  let pretty_flow (fmt : Format.formatter) (flow : flow) =
    Flow.iter (fun _ -> Domain.pretty fmt) flow


  (* Accessors *)

  let expanded (s : store) : (key * state) list =
    Partition.to_list s.store_partition

  let smashed (s : store) : state Lattice_bounds.or_bottom =
    match expanded s with
    | [] -> `Bottom
    | (_k, v1) :: l ->
      let f acc (_k, v) = Domain.join acc v in
      `Value (List.fold_left f v1 l)

  let contents (flow : flow) : (key * state) list =
    Flow.to_list flow

  let is_empty_store (s : store) : bool =
    Partition.is_empty s.store_partition

  let is_empty_flow (flow : flow) : bool =
    Flow.is_empty flow

  let is_empty_tank (t : tank) : bool =
    Partition.is_empty t.tank_states

  let store_size (s : store) : int =
    Partition.size s.store_partition

  let flow_size (flow : flow) : int =
    Flow.size flow

  let tank_size (t : tank) : int =
    Partition.size t.tank_states


  (* Partition transfer functions *)

  let add_disjunction_keys stmt key states =
    let add_key =
      if List.compare_length_with states 1 <= 0 then
        fun _ s -> key, s
      else
        fun rank s ->
          let branch = Disjunction_case { stmt; rank } in
          Partition.Key.add_branch ~history_size branch key, s
    in
    List.mapi add_key states

  let enter_loop (flow : flow) (loop : Eva_automata.loop) : flow =
    Flow.transfer_keys flow (Enter_loop (unroll loop, loop))

  let leave_loop (flow : flow) (_loop : Eva_automata.loop) : flow =
    Flow.transfer_keys flow Leave_loop

  let next_loop_iteration (flow : flow) (_loop : stmt) : flow =
    Flow.transfer_keys flow Incr_loop

  let call_return ~caller kind stmt result =
    let policy = call_return_policy in
    let callee_history =
      List.compare_length_with result 1 >= 1 &&
      (policy.callee_history || kind = `Spec || kind = `Builtin)
    in
    let policy = { policy with callee_history } in
    let combine = Partition.Key.combine ~policy ~stmt in
    List.map (fun (k, s) -> combine ~caller ~callee:k, s) result


  (* Reset state (for hierarchical convergence) *)

  let reset_store_clear_flags (s : store) : bool * bool =
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    let part_sz = Z.of_int (Partition.size s.store_partition) in
    let p_after, i_after = EG.api_glue_fix_68 true part_sz part_sz in
    Z.equal p_after Z.zero, Z.equal i_after Z.zero

  let reset_store (s : store) : unit =
    (* Partitioning_core (#68) upgraded via EvaGap_core api_glue_fix_68:
       clear both store_partition and store_index in lockstep on hierarchical
       reset so re-entered inner states are never suppressed by stale entries. *)
    let clear_part, clear_idx = reset_store_clear_flags s in
    if clear_part then s.store_partition <- Partition.empty;
    if clear_idx then s.store_index <- Index.empty ()

  let reset_tank (t : tank) : unit =
    t.tank_states <- Partition.empty

  let reset_widening (w : widening) : unit =
    w.widening_partition <- Partition.empty

  let reset_widening_counter (w : widening) : unit =
    let reset w =
      let d = max 1 widening_delay in
      let p = max 1 widening_period in
      let next_counter = max w.widening_counter (widening_period - 1) in
      let next_iter =
        if w.widening_iter < d then
          min w.widening_iter (d - p)
        else
          let rem = (w.widening_iter - d) mod p in
          w.widening_iter - rem
      in
      { w with widening_counter = next_counter; widening_iter = next_iter }
    in
    w.widening_partition <- Partition.map reset w.widening_partition


  (* Operators *)

  let drain (t : tank) : flow =
    let flow = Flow.of_partition t.tank_states in
    t.tank_states <- Partition.empty;
    flow

  let fill ~(into : tank) (flow : flow) : unit =
    let new_states = Flow.to_partition flow in
    let join _key dest src = match dest, src with
      | Some dest, Some src -> Some (Domain.join dest src)
      | Some v, None | None, Some v -> Some v
      | None, None -> None
    in
    into.tank_states <- Partition.merge join into.tank_states new_states

  let transfer = Flow.transfer

  let output_slevel : int -> unit =
    let slevel_display_step = Parameters.ShowSlevel.get () in
    let max_displayed = ref 0 in
    fun x ->
      if x >= !max_displayed + slevel_display_step
      then
        let rounded = x / slevel_display_step * slevel_display_step in
        Self.feedback ~mkey:Log_key.partition ~once:true ~current:true
          "Trace partitioning superposing up to %d states"
          rounded;
        max_displayed := rounded

  let partitioning_feedback dest flow stmt =
    output_slevel dest.incoming_states;
    (* Debug information. *)
    Self.debug ~dkey:Log_key.debug_iterator ~current:true
      "reached statement %d with %d incoming states, %d to propagate"
      stmt.sid dest.incoming_states (flow_size flow)

  (* Engine drop-in (#48): before the transfer of a statement that closes a
     tainted control scope in some incoming state, the incoming states of
     the statement are joined into one. *)
  let taint_assumes =
    lazy
      (List.filter_map
         (fun (Engine_taint_hooks.Probe (key, assumes)) ->
            Option.map (fun get state -> assumes (get state)) (Domain.get key))
         (Engine_taint_hooks.assume_probes ()))

  let merge_at_closed_taint_scope dest flow_states =
    match dest.store_stmt, Lazy.force taint_assumes with
    | Some stmt, (_ :: _ as probes) when not (Flow.is_empty flow_states) ->
      let sets =
        List.concat_map
          (fun (_, s) -> List.concat_map (fun assumes -> assumes s) probes)
          (Flow.to_list flow_states)
      in
      if Engine_taint_hooks.must_merge stmt sets then
        Flow.join_all flow_states
      else flow_states
    | _ -> flow_states

  let join sources v dest =
    (* Execute edge actions *)
    let several_sources = List.compare_length_with sources 1 > 0 in
    let apply_edge_actions (ek, flow) =
      let flow_actions = flow_actions_e ~several_sources ek v in
      List.fold_left Flow.transfer_keys flow flow_actions
    in
    let sources_states = List.map apply_edge_actions sources in
    (* Merge incoming flows *)
    let flow_states = Flow.flatten sources_states in
    (* Execute vertex actions *)
    let flow_states =
      List.fold_left Flow.transfer_keys flow_states dest.flow_actions_v
    in
    let flow_states = merge_at_closed_taint_scope dest flow_states in
    (* Add the propagated state to the store *)
    let add_state key s =
      dest.store_partition <- Partition.replace key s dest.store_partition;
    in
    if not dest.rationing then begin
      Flow.iter add_state flow_states;
      flow_states
    end else begin
      (* Handle ration stamps *)
      dest.incoming_states <- dest.incoming_states + Flow.size flow_states;
      (* Add states to the store but filter out already propagated states *)
      let update key current_state =
        (* Inclusion test *)
        let state =
          try
            let previous_state = Partition.find key dest.store_partition in
            if Domain.is_included current_state previous_state then
              (* The current state is included in the previous; stop *)
              None
            else begin
              (* Propagate the join of the two states *)
              if dest.store_is_loop_head then
                Self.feedback ~mkey:Log_key.partition ~once:true ~current:true
                  "starting to merge loop iterations";
              Some (Domain.join previous_state current_state)
            end
          with
          (* There is no previous state, propagate normally *)
            Not_found -> Some current_state
        in
        Option.iter (add_state key) state;
        (* Filter out already propagated states. *)
        Option.filter (fun s -> Index.add s dest.store_index) state
      in
      let flow = Flow.join_duplicate_keys flow_states in
      let flow = Flow.filter_map update flow in
      Option.iter (partitioning_feedback dest flow) dest.store_stmt;
      flow
    end

  let widen (w : widening) (flow : flow) : flow =
    let stmt = w.widening_stmt in
    (* Apply widening to each leaf *)
    let widen_one key curr =
      try
        (* Search for an already existing widening state *)
        let w = Partition.find key w.widening_partition in
        let previous_state = w.previous_state in
        (* Update the widening state *)
        w.previous_state <- curr;
        w.widening_counter <- w.widening_counter - 1;
        w.widening_iter <- w.widening_iter + 1;
        (* Propagated state decreases, stop propagating *)
        if Domain.is_included curr previous_state then
          None
          (* Widening is delayed: delegate schedule check to Partitioning_core *)
        else if not
            (Eva_ext_partitioning.should_widen
               ~delay:(max 1 widening_delay) ~period:widening_period ~step:w.widening_iter)
        then
          Some curr
          (* Apply widening *)
        else begin
          Self.feedback ~once:true ~current:true ~mkey:Log_key.widening
            "applying a widening at this point";
          (* We join the previous widening state with the previous iteration
             state so as to allow the intermediate(s) iteration(s) (between
             two widenings) to stabilize at least a part of the state. *)
          let prev = match w.widened_state with
            | Some v -> Domain.join previous_state v
            | None -> previous_state
          in
          let next = Domain.widen kf stmt prev (Domain.join prev curr) in
          w.previous_state <- next;
          w.widened_state <- Some next;
          w.widening_counter <- widening_period - 1;
          w.widening_steps <- w.widening_steps + 1;
          Statistics.(grow max_widenings) stmt w.widening_steps;
          Some next
        end
      with Not_found ->
        (* The key is not in the widening state; add the state if slevel is
           exceeded. *)
        if Key.exceed_rationing key then begin
          let ws =
            { widened_state = None;
              previous_state = curr;
              widening_counter = widening_delay - 1;
              widening_iter = 0;
              widening_steps = 0
            }
          in
          w.widening_partition <- Partition.replace key ws w.widening_partition
        end;
        Some curr
    in
    let flow = Flow.join_duplicate_keys flow in
    Flow.filter_map widen_one flow
end
