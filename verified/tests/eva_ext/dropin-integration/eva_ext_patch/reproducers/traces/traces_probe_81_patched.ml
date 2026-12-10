open Frama_c_kernel

let rec cur_node_and_graph = function
  | Eva__Traces_domain.Base (c, g) -> (c, g)
  | Eva__Traces_domain.OpenLoop (_, _, _, c, g, _) -> (c, g)
  | Eva__Traces_domain.UnrollLoop (_, l) -> cur_node_and_graph l

let () =
  Boot.Main.extend (fun () ->
    let module TD = Eva__Traces_domain in
    let module D = TD.D in
    Eva__Analysis.compute ();
    let kf, _ = Globals.entry_point () in
    let ret = Kernel_function.find_return kf in
    let back_joins = ref 0 in
    let eps_ok = ref 0 in
    let eps_fail = ref 0 in
    (match D.Store.get_state (Eva__Domain_store.Before ret) with
     | `Value st ->
       let (_, g) = cur_node_and_graph (TD.current st) in
       TD.Graph.iter (fun src edges ->
         List.iter (fun e ->
           match e.TD.edge_trans with
           | TD.Msg "join" when TD.Node.compare src e.TD.edge_dst > 0 ->
             incr back_joins;
             (* Call live patched Graph.epsilon_path -> Eva_ext_traces.epsilon_path
                -> Traces_core_rocq.api_graph_epsilon_path on the live graph g. *)
             if TD.Graph.epsilon_path src e.TD.edge_dst g then incr eps_ok
             else incr eps_fail
           | _ -> ()
         ) edges
       ) g
     | _ -> ());
    Printf.printf "PROBE_81 BACK_JOINS=%d EPS_OK=%d EPS_FAIL=%d\n%!"
      !back_joins !eps_ok !eps_fail)
