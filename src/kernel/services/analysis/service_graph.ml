(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

let inter_services_ref = ref false
let frama_c_display b = inter_services_ref := b

type 'a vertex = { node: 'a; mutable is_root: bool; mutable root: 'a vertex }
type edge = Inter_services | Inter_functions | Both

module type S = sig
  type node
  type graph
  module Service_graph: sig
    include Graph.Sig.I with type V.t = node vertex and type E.label = edge
    module Datatype: Datatype.S with type t = t
  end
  val vertex: node -> node vertex
  val compute: graph -> Datatype.String.Set.t -> Service_graph.t
  val output_graph: out_channel -> Service_graph.t -> unit
  val entry_point: unit -> Service_graph.V.t option
  module TP: Graph.Graphviz.GraphWithDotAttrs
    with type t = Service_graph.t
     and type V.t = node vertex
     and type E.t = Service_graph.E.t
end

module Make
    (G: sig
       type t
       module V: sig
         include Graph.Sig.COMPARABLE
         val id: t -> int
         val name: t -> string
         val attributes: t -> Graph.Graphviz.DotAttributes.vertex list
         val entry_point: unit -> t option
       end
       val iter_vertex : (V.t -> unit) -> t -> unit
       val iter_succ : (V.t -> unit) -> t -> V.t -> unit
       val iter_pred : (V.t -> unit) -> t -> V.t -> unit
       val fold_pred : (V.t -> 'a -> 'a) -> t -> V.t -> 'a -> 'a
       val datatype_name: string
     end) =
struct

  type graph = G.t
  type node = G.V.t

  module Vertex = struct
    type t = node vertex
    let id v = (G.V.id v.node)
    let compare v1 v2 = Datatype.Int.compare (id v1) (id v2)
    let equal v1 v2 = (id v1) = (id v2)
    let hash = id
  end

  module HVertex = Hashtbl.Make(G.V)

  module Edge = struct
    type t = edge
    let default = Inter_functions
    let compare : t -> t -> _ = Extlib.compare_basic
  end

  module Service_graph = struct
    module M = Graph.Imperative.Digraph.ConcreteLabeled(Vertex)(Edge)
    include M
    module Datatype =
      Datatype.Make
        (struct
          (* [JS 2010/09/27] TODO: do better? *)
          include Datatype.Serializable_undefined
          type t = M.t
          let name = G.datatype_name ^ " Service_graph.Service_graph.t"
          let reprs = [ M.create () ]
          let mem_project = Datatype.never_any_project
        end)
    let add_labeled_edge g src l dst =
      if mem_edge g src dst then begin
        remove_edge g src dst;
        add_edge_e g (E.create src Both dst)
      end else
        add_edge_e g (E.create src l dst)
  end

  type incoming_service =
    | Fresh_if_unchanged
    | Unknown_cycle
    | To_be_confirmed of node vertex
    | Final of node vertex

  type service = Maybe_fresh of node vertex | In_service of node vertex

  module Vertices = struct
    let vertices : (node vertex * service) HVertex.t = HVertex.create 7
    let find = HVertex.find vertices
    let add = HVertex.add vertices
    let replace = HVertex.replace vertices
    let clear () = HVertex.clear vertices
  end
  let vertex n =
    try fst (Vertices.find n)
    with Not_found ->
      Kernel.fatal "[service_graph] node %s not found" (G.V.name n)

  let edge_invariant src dst = function
    | Inter_functions ->
      if not (Vertex.equal src.root dst.root || dst.is_root) then
        Kernel.failure
          "Correctness bug when computing services.\n\
           PLEASE REPORT AS MAJOR BUG on \
           https://git.frama-c.com/pub/frama-c/issues \
           with the following info.\n\
           Src:%s in %s (is_root:%b) Dst:%s in %s (is_root:%b)"
          (G.V.name src.node)
          (G.V.name src.root.node)
          src.is_root
          (G.V.name dst.node)
          (G.V.name dst.root.node)
          dst.is_root
    | Inter_services | Both ->
      if not (src.is_root && dst.is_root) then
        Kernel.failure
          "Correctness bug when computing services.\n\
           PLEASE REPORT AS MAJOR BUG on \
           https://git.frama-c.com/pub/frama-c/issues \
           with the following info.\n\
           Src root:%s in %s (is_root:%b) Dst:%s in %s (is_root:%b) [2d case]"
          (G.V.name src.node)
          (G.V.name src.root.node)
          src.is_root
          (G.V.name dst.node)
          (G.V.name dst.root.node)
          dst.is_root

  let check_invariant callg =
    Service_graph.iter_edges_e
      (fun e ->
         edge_invariant (Service_graph.E.src e) (Service_graph.E.dst e) (Service_graph.E.label e))
      callg

  let mem initial_roots node =
    Datatype.String.Set.mem (G.V.name node) initial_roots

  (* [merge_service] is not symmetric *)
  exception Cannot_merge
  let merge_service s1 s2 = match s1, s2 with
    | Fresh_if_unchanged, In_service v2 -> Final v2
    | Unknown_cycle, In_service v2 -> To_be_confirmed v2
    | (Fresh_if_unchanged | Unknown_cycle), Maybe_fresh v2 -> To_be_confirmed v2
    | (To_be_confirmed v1 | Final v1), In_service v2 when Vertex.equal v1 v2 ->
      s1
    | (To_be_confirmed v1 | Final v1), Maybe_fresh v2 when Vertex.equal v1 v2 ->
      To_be_confirmed v2
    | (To_be_confirmed v1 | Final v1), (Maybe_fresh v2 | In_service v2) ->
      assert (not (Vertex.equal v1 v2));
      raise Cannot_merge

  let entry_point_ref = ref None

  let make_vertex g callg initial_roots node =
    let mk incoming_s =
      let v = match incoming_s with
        | Fresh_if_unchanged | Unknown_cycle ->
          let rec v = { node = node; is_root = true; root = v } in v
        | To_be_confirmed root | Final root ->
          { node = node; is_root = false; root = root }
      in
      (match G.V.entry_point () with
       | Some e when G.V.equal node e -> entry_point_ref := Some v
       | None | Some _ -> ());
      let s = match incoming_s with
        | Fresh_if_unchanged | Unknown_cycle | Final _ -> In_service v.root
        | To_be_confirmed root -> Maybe_fresh root
      in
      Vertices.add node (v, s);
      Service_graph.add_vertex callg v
    in
    if mem initial_roots node then
      mk Fresh_if_unchanged
    else
      try
        let service =
          G.fold_pred
            (fun node' acc ->
               try
                 let _, s' = Vertices.find node' in
                 merge_service acc s'
               with Not_found ->
               (* cycle *)
               match acc with
               | Fresh_if_unchanged | Unknown_cycle -> Unknown_cycle
               | To_be_confirmed v | Final v -> To_be_confirmed v)
            g
            node
            Fresh_if_unchanged
        in
        (* if Fresh_if_unchanged at this point,
           either node without predecessor or dominator cycle detected *)
        mk service
      with Cannot_merge ->
        mk Fresh_if_unchanged

  let update_vertex g node =
    try
      let v, s = Vertices.find node in
      match s with
      | In_service root -> assert (Vertex.equal v.root root)
      | Maybe_fresh root ->
        assert (Vertex.equal v.root root);
        try
          G.iter_pred
            (fun node' ->
               try
                 let v', _ = Vertices.find node' in
                 if not (Vertex.equal root v'.root) then raise Exit
               with Not_found ->
                 assert false)
            g
            node
        (* old status is confirmed: nothing to do *)
        with Exit ->
          (* update *)
          v.is_root <- true;
          v.root <- v;
          Vertices.replace node (v, In_service v);
    with Not_found ->
      assert false

  let add_edges g callg =
    let find node =
      try fst (Vertices.find node) with Not_found -> assert false
    in
    (* the original graph may contain several edges from [caller] to [callee]
       (one per callsite). We must visit them only once. Hence the table
       [visited].*)
    let visited = HVertex.create 7 in
    G.iter_vertex
      (fun node ->
         let v = find node in
         HVertex.reset visited;
         G.iter_succ
           (fun node' ->
              let succ = find node' in
              if not (HVertex.mem visited succ.node) then begin
                HVertex.add visited succ.node ();
                Service_graph.add_labeled_edge callg v Inter_functions succ;
                let src_root = v.root in
                let dst_root = succ.root in
                if not (Vertex.equal src_root dst_root) then begin
                  Service_graph.add_labeled_edge
                    callg
                    src_root
                    Inter_services
                    dst_root
                    (* JS: no need of a 'service_to_function' edge since
                       it is not possible to have an edge starting from a
                       no-root vertex and going to another service.

                       no need of a 'function_to_service' edge too since the only
                       possible edges between two services go to a root. *)
                end
              end)
           g
           node)
      g

  let compute g initial_roots =
    let module Ksa = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq in
    entry_point_ref := None;
    Vertices.clear ();
    let module Go = Graph.Topological.Make(G) in
    let callg = Service_graph.create () in
    let order_nodes = ref [] in
    Go.iter
      (fun node ->
         make_vertex g callg initial_roots node;
         order_nodes := node :: !order_nodes)
      g;
    let order_nodes = List.rev !order_nodes in
    let id_to_vertex = Hashtbl.create 17 in
    let init_tbl = Hashtbl.create 17 in
    List.iter
      (fun node ->
         let v, _s = Vertices.find node in
         let nid = G.V.id node in
         Hashtbl.replace id_to_vertex nid v;
         Hashtbl.replace init_tbl nid
           { Ksa.sg_is_root = v.is_root;
             Ksa.sg_root = Z.of_int (G.V.id v.root.node) })
      order_nodes;
    let edges = ref [] in
    G.iter_vertex
      (fun u ->
         G.iter_succ
           (fun v ->
              edges := (Z.of_int (G.V.id u), Z.of_int (G.V.id v)) :: !edges)
           g u)
      g;
    let order_ids = List.map (fun n -> Z.of_int (G.V.id n)) order_nodes in
    let init_fn z =
      let nid = Z.to_int z in
      match Hashtbl.find_opt init_tbl nid with
      | Some st -> st
      | None -> { Ksa.sg_is_root = false; Ksa.sg_root = z }
    in
    let final_st =
      Ksa.service_graph_compute_verified !edges order_ids init_fn
    in
    List.iter
      (fun node ->
         let v, _ = Vertices.find node in
         let st = final_st (Z.of_int (G.V.id node)) in
         let root_v = Hashtbl.find id_to_vertex (Z.to_int st.Ksa.sg_root) in
         v.is_root <- st.Ksa.sg_is_root;
         v.root <- root_v;
         Vertices.replace node (v, In_service root_v))
      order_nodes;
    ignore update_vertex;
    add_edges g callg;
    check_invariant callg;
    callg

  let entry_point () = !entry_point_ref

  (* *********************************************************************** *)
  (* Pretty-print *)
  (* *********************************************************************** *)

  module TP = struct

    include Service_graph
    let root_id v = G.V.id v.root.node

    let graph_attributes _ = [ `Ratio (`Float 0.5) ]

    let vertex_name s =
      Format.sprintf "\"UV %s (%d)\"" (G.V.name s.node) (G.V.id s.node)

    let vertex_attributes s =
      let attr =
        `Label (G.V.name s.node)
        :: `Color (Extlib.number_to_color (G.V.id s.root.node))
        :: G.V.attributes s.node
      in
      if s.is_root then `Shape `Diamond :: attr else attr

    let default_vertex_attributes _ = []

    let edge_attributes e =
      let color e =
        let sr = root_id (Service_graph.E.src e) in
        [ `Color (Extlib.number_to_color sr) ]
      in
      if !inter_services_ref then
        color e
      else
        match Service_graph.E.label e with
        | Inter_services -> [ `Style `Invis ]
        | Inter_functions | Both -> color e

    let default_edge_attributes _ = []

    let get_subgraph v =
      let id = root_id v in
      let cs = string_of_int id in
      Some
        { Graph.Graphviz.DotAttributes.sg_name = cs;
          sg_parent = None;
          sg_attributes =
            [ `Label ("S " ^ cs);
              `Color (Extlib.number_to_color id);
              `Style `Bold ] }

  end

  include Graph.Graphviz.Dot(TP)

end (* functor Service *)
