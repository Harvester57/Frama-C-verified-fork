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
    (match D.Store.get_state (Eva__Domain_store.Before ret) with
     | `Value st ->
       let (_, g) = cur_node_and_graph (TD.current st) in
       TD.Graph.iter (fun src edges ->
         List.iter (fun e ->
           match e.TD.edge_trans with
           | TD.Msg "join" when TD.Node.compare src e.TD.edge_dst > 0 ->
             incr back_joins;
             Format.printf "PROBE_81_BACK_EDGE %a -> %a@."
               TD.Node.pretty src TD.Node.pretty e.TD.edge_dst
           | _ -> ()
         ) edges
       ) g
     | _ -> ());
    Printf.printf "PROBE_81_NATIVE BACK_JOINS=%d\n%!" !back_joins)
