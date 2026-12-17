(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** traces domain *)

(** This domain build an over-approximation of all the traces that leads to a statement.
    These sets of traces is represented using CFGs.
*)

module OCamlGraph = Graph
module Typ = Cil_datatype.Typ
module Lval = Cil_datatype.Lval
module ExpStructEq = Cil_datatype.ExpStructEq
module Varinfo = Cil_datatype.Varinfo
module Stmt = Cil_datatype.Stmt
module Location = Fileloc

open Cil_types
open Lattice_bounds

module Node : sig
  include Datatype.S_with_collections
  val id: t -> int
  val start: t
  val dumb: t
  val next: unit -> t
end = struct
  include Datatype.Int
  let id x = x
  let start = 0
  let dumb = (- 1)
  module Counter =
    State_builder.Counter
      (struct let name = "Value.Traces_domain.Node.Counter" end)
  let next () = Counter.next ()
end

(** Can't use Graph.t it needs an impossible recursive module *)
module GraphShape = Hptmap.Shape(Node)

type node = Node.t

type transition =
  | Assign of kinstr * lval * typ * exp
  | Assume of stmt * exp * bool
  | EnterScope of kernel_function * varinfo list
  | LeaveScope of kernel_function * varinfo list
  (** For call of functions without definition *)
  | CallDeclared of kernel_function * exp list * lval option
  | Loop of stmt * node * edge list GraphShape.t (** node is starting node *)
  | Msg of string

and edge = {
  edge_trans : transition;
  edge_dst : node;
}

module rec Edge : sig
  include Datatype.S_with_collections with type t = edge
  val succ : t -> node
  val change_next : node -> t -> t

  val has_transition : transition -> edge -> bool

  val pretty_list : t list Pretty_utils.formatter
end = struct
  module T = struct
    type t = edge
    let name = "Value.Traces_domain.Edge"

    include Datatype.Serializable_undefined

    let reprs = [ {
        edge_trans = Msg "msg";
        edge_dst = Node.start;
      }]

    let structural_descr = Structural_descr.t_abstract

    let compare (e1: t) (e2 : t) =
      let c = Node.compare e1.edge_dst e2.edge_dst in
      if c <> 0 then c else
        Transition.compare e1.edge_trans e2.edge_trans

    let equal = Datatype.from_compare

    let pretty fmt e =
      Format.fprintf fmt "@[<hv 2>%a @[-> %a@]@]"
        Transition.pretty e.edge_trans Node.pretty e.edge_dst

    let hash e =
      Hashtbl.seeded_hash (Node.hash e.edge_dst) (Transition.hash e.edge_trans)
  end

  include Datatype.Make_with_collections(T)

  let has_transition t e = Transition.equal t e.edge_trans

  let pretty_list fmt l = Pretty_utils.pp_list ~sep:";@ " pretty fmt l

  let succ e = e.edge_dst
  let change_next n e = { e with edge_dst = n }
end
and Transition : sig
  type t = transition

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int

  val pretty : t Pretty_utils.formatter
end = struct
  type t = transition

  let compare (t1: t) (t2: t) = match t1, t2 with
    | Assign (_, loc1, typ1, exp1), Assign (_, loc2, typ2, exp2) ->
      let c = Lval.compare loc1 loc2 in
      if c <> 0 then c else
        let c = Typ.compare typ1 typ2 in
        if c <> 0 then c else
          ExpStructEq.compare exp1 exp2
    | Assume (_, e1, b1), Assume (_, e2, b2) ->
      let c = ExpStructEq.compare e1 e2 in
      if c <> 0 then c else
        Stdlib.compare b1 b2
    | EnterScope (_, vs1), EnterScope (_, vs2) ->
      List.compare Varinfo.compare vs1 vs2
    | LeaveScope (_, vs1), LeaveScope (_, vs2) ->
      List.compare Varinfo.compare vs1 vs2
    | CallDeclared (kf1, es1, lv1), CallDeclared (kf2, es2, lv2) ->
      let c = Kernel_function.compare kf1 kf2 in
      if c <> 0 then c else
        let c = List.compare ExpStructEq.compare es1 es2 in
        if c <> 0 then c else
          Option.compare Lval.compare lv1 lv2
    | Msg s1, Msg s2 ->
      String.compare s1 s2
    | Loop (stmt1, s1, g1), Loop (stmt2, s2, g2) ->
      let c = Stmt.compare stmt1 stmt2 in
      if c <> 0 then c else
        let c = Node.compare s1 s2 in
        if c <> 0 then c else
          GraphShape.compare (List.compare Edge.compare) g1 g2
    | Assign _, _ -> -1
    | _ , Assign _ -> 1
    | Assume _, _ -> -1
    | _ , Assume _ -> 1
    | EnterScope _, _ -> -1
    | _ , EnterScope _ -> 1
    | LeaveScope _, _ -> -1
    | _ , LeaveScope _ -> 1
    | CallDeclared _, _ -> -1
    | _ , CallDeclared _ -> 1
    | Msg _, _ -> -1
    | _, Msg _ -> 1

  let equal t1 t2 = (compare t1 t2 = 0)

  let pretty fmt = function
    | Assign (_, loc, _typ, exp) ->
      Format.fprintf fmt "Assign:@ %a = %a"
        Lval.pretty loc ExpStructEq.pretty exp
    | Assume (_, e, b) ->
      Format.fprintf fmt "Assume:@ %a %b" ExpStructEq.pretty e b
    | EnterScope (_, vs) ->
      Format.fprintf fmt "EnterScope:@ %a"
        (Pretty_utils.pp_list ~sep:"@ " Varinfo.pretty) vs
    | LeaveScope (_, vs) ->
      Format.fprintf fmt "LeaveScope:@ %a"
        (Pretty_utils.pp_list ~sep:"@ " Varinfo.pretty) vs
    | CallDeclared(kf1, exp1, lval1) ->
      Format.fprintf fmt "CallDeclared:@ %a%s(%a)"
        (Pretty_utils.pp_opt ~pre:"" ~suf:" =@ " Lval.pretty) lval1
        (Kernel_function.get_name kf1)
        (Pretty_utils.pp_list ~sep:",@ " ExpStructEq.pretty) exp1
    | Msg s -> Format.fprintf fmt "%s" s
    | Loop(stmt, s, g) ->
      Format.fprintf fmt "@[Loop(%a) %a@] %a"
        Stmt.pretty_sid stmt
        Node.pretty s
        (GraphShape.pretty (Edge.pretty_list)) g

  let hash = function
    | Assume (_, e, b) ->
      Hashtbl.seeded_hash (Hashtbl.hash b) (ExpStructEq.hash e)
    | Assign (_, lv, t, e) ->
      Hashtbl.seeded_hash (ExpStructEq.hash e)
        (Hashtbl.seeded_hash (Typ.hash t)
           (Hashtbl.seeded_hash 2 (Lval.hash lv)))
    | EnterScope (_, vs) ->
      List.fold_left
        (fun acc e -> Hashtbl.seeded_hash acc (Varinfo.hash e)) 3 vs
    | LeaveScope (_, vs) ->
      List.fold_left
        (fun acc e -> Hashtbl.seeded_hash acc (Varinfo.hash e)) 5 vs
    | CallDeclared (kf, es, lv) ->
      let x = Kernel_function.hash kf in
      let x = Hashtbl.seeded_hash x (Option.hash Lval.hash lv) in
      List.fold_left
        (fun acc e -> Hashtbl.seeded_hash acc (ExpStructEq.hash e)) x es
    | Msg s -> Hashtbl.seeded_hash 7 s
    | Loop (stmt, s, g) ->
      Hashtbl.seeded_hash (Stmt.hash stmt)
        (Hashtbl.seeded_hash (GraphShape.hash g)
           (Hashtbl.seeded_hash 11 (Node.hash s)))
end

module EdgeList = struct
  include Datatype.List_with_collections (Edge)
  let pretty = Edge.pretty_list
end

module Graph = struct

  module Hptmap_Info = struct
    let initial_values = []
    let dependencies = [ Ast.self ]
  end
  include Hptmap.Make (Node) (EdgeList) (Hptmap_Info)

  let is_included =
    let cache = Hptmap_sig.NoCache in
    let decide_fast = decide_fast_inclusion in
    let decide_fst _n _v1 = false in
    let decide_snd _n _v2 = true in
    let rec decide_both k l1 l2 =
      match l1, l2 with
      | [], _ -> true
      | _, [] -> false
      | h1 :: t1, h2 :: t2 ->
        let c = Edge.compare h1 h2 in
        if c = 0 then decide_both k t1 t2
        else if c < 0 then false
        else decide_both k l1 t2
    in
    binary_predicate cache UniversalPredicate
      ~decide_fast ~decide_fst ~decide_snd ~decide_both

  let join =
    let cache = Hptmap_sig.NoCache in
    let rec merge_edge k l1 l2 =
      match l1, l2 with
      | [], l2 -> l2
      | l1, [] -> l1
      | h1 :: t1, h2 :: t2 ->
        let c = Edge.compare h1 h2 in
        if c = 0 then h1 :: merge_edge k t1 t2
        else if c < 0 then h1 :: merge_edge k t1 l2
        else h2 :: merge_edge k l1 t2
    in
    join ~cache ~symmetric:true ~idempotent:true ~decide:merge_edge

  let diff =
    let cache = Hptmap_sig.NoCache in
    let decide_left = Neutral in
    let decide_right = Absorbing in
    let rec diff_list k l1 l2 =
      match l1, l2 with
      | [], _ -> []
      | l1, [] -> l1
      | h1 :: t1, h2 :: t2 ->
        let c = Edge.compare h1 h2 in
        if c = 0 then diff_list k t1 t2
        else if c < 0 then h1 :: diff_list k t1 l2
        else diff_list k l1 t2
    in
    let decide_both k l1 l2 = match diff_list k l1 l2 with [] -> None | l -> Some l in
    merge ~cache ~symmetric:false ~idempotent:false
      ~decide_both ~decide_left ~decide_right

  let succs (n : Node.t) g = try find n g with Not_found -> []

  (* Traces_core (#81): cycle-safe epsilon path without forward-only Node.compare filter. *)
  let epsilon_path current stop g =
    if Node.equal current stop then true
    else
      let eps_edges =
        fold
          (fun src l acc ->
             List.fold_left
               (fun acc e ->
                  match e.edge_trans with
                  | Msg _ -> (Node.id src, Node.id e.edge_dst) :: acc
                  | _ -> acc)
               acc l)
          g []
      in
      Eva_ext_traces.epsilon_path
        ~current:(Node.id current) ~stop:(Node.id stop) ~eps_edges
end

let create_edge all_edges_ever_created current e =
  let m = Graph.singleton current [e] in
  let old = !all_edges_ever_created in
  let new_ = Graph.join old m in
  (* if not (Graph.equal old new_) then *)
  (*   Format.printf "@[<hv>@[create_edge: %a ->@]@ %a@]@." *)
  (*     Node.pretty current Edge.pretty e; *)
  all_edges_ever_created := new_;
  m

let join_path ~all_edges_ever_created g c1 c2 =
  if Graph.epsilon_path c1 c2 g then (c2, g)
  else if Graph.epsilon_path c2 c1 g then (c1, g)
  else
    let t_join = Msg "join" in
    let is_join e = Transition.equal e.edge_trans t_join in
    let e =
      let succs1 = Graph.succs c1 !all_edges_ever_created in
      let succs2 = Graph.succs c2 !all_edges_ever_created in
      let succs1 = List.filter is_join succs1 in
      let find s1 = List.exists (Edge.equal s1) succs2 in
      begin match List.find find succs1 with
        | exception Not_found ->
          { edge_dst = Node.next () ; edge_trans = t_join }
        | m ->
          { edge_dst = Edge.succ m ; edge_trans = t_join }
      end
    in
    let m1 = create_edge all_edges_ever_created c1 e in
    let m2 = create_edge all_edges_ever_created c2 e in
    let g = Graph.join (Graph.join m1 g) m2 in
    (e.edge_dst, g)

(* A loop .*)
type loops =
  | Base of Node.t * Graph.t (* current last *)
  | OpenLoop of Cil_types.stmt * Node.t (* start node *) * Graph.t (* last iteration *) * Node.t (* current *) * Graph.t * loops
  | UnrollLoop of Cil_types.stmt * loops

module Loops = struct
  type t = loops

  let packed_descr =
    let open Structural_descr in
    let r = Recursive.create () in
    let base = [| Node.packed_descr; Graph.packed_descr |] in
    let open_loop =
      [| Stmt.packed_descr;
         Node.packed_descr;
         Graph.packed_descr;
         Node.packed_descr;
         Graph.packed_descr;
         recursive_pack r |]
    in
    let unroll_loop = [| Stmt.packed_descr; recursive_pack r |] in
    let loops = t_sum [| base; open_loop; unroll_loop |] in
    Recursive.update r loops;
    pack loops

  let rec is_included l1 l2 = match l1, l2 with
    | Base _, (OpenLoop _ | UnrollLoop _)
    | (OpenLoop _ | UnrollLoop _), Base _ ->
      (* not in the same number of loops *)
      false
    | Base (c1,g1), Base (c2,g2) ->
      (* Traces_core (#72) upgraded via EvaGap_core api_glue_fix_72:
         check outgoing-edge inclusion across all branches and epsilon path. *)
      let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
      let graph_edges g =
        Graph.fold
          (fun src edges acc ->
             let sid = Z.of_int (Node.id src) in
             List.fold_left
               (fun acc e -> (sid, Z.of_int (Node.id e.edge_dst)) :: acc)
               acc edges)
          g []
      in
      EG.api_glue_fix_72 (graph_edges g1) (graph_edges g2)
      && Graph.is_included g1 g2
      && Graph.epsilon_path c1 c2 g2
    | (OpenLoop(stmt1,_,_,_,_,_) | UnrollLoop(stmt1,_)),
      (OpenLoop(stmt2,_,_,_,_,_) | UnrollLoop(stmt2,_)) when not (Stmt.equal stmt1 stmt2) ->
      (* not same loop *)
      false
    | OpenLoop(_,s1,_,_,_,_), OpenLoop(_,s2,_,_,_,_) when not (Node.equal s1 s2) ->
      (* not entered in the loop at the same time, take arbitrarily one of them *)
      false
    | OpenLoop(_,_,last1,c1,g1,l1), OpenLoop(_,_,last2,c2,g2,l2) ->
      let g2' = Graph.join last2 g2 in
      is_included l1 l2 &&
      Graph.is_included last1 last2 &&
      Graph.is_included g1 g2' &&
      Graph.epsilon_path c1 c2 g2'
    | UnrollLoop(_,l1), UnrollLoop(_,l2) ->
      is_included l1 l2
    | OpenLoop(_,_,_,_,_,_), UnrollLoop(_,_) ->
      false
    | UnrollLoop(_,l1), OpenLoop(_,s2,_,c2,g2,l2) ->
      (* Traces_core (#74) upgraded via EvaGap_core api_glue_fix_74:
         UnrollLoop <= OpenLoop requires epsilon path s2 -> c2. *)
      let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
      EG.api_glue_fix_74 (Graph.epsilon_path s2 c2 g2) (is_included l1 l2)

  let rec diff l1 l2 = match l1, l2 with
    | Base _, (OpenLoop _ | UnrollLoop _) | (OpenLoop _ | UnrollLoop _), Base _ ->
      (* not in the same number of loops *)
      `Bottom
    | Base (c1,g1), Base (_,g2) ->
      let g = Graph.diff g1 g2 in
      `Value (Base (c1, g))
    | (OpenLoop(stmt1,_,_,_,_,_) | UnrollLoop(stmt1,_)),
      (OpenLoop(stmt2,_,_,_,_,_) | UnrollLoop(stmt2,_)) when not (Stmt.equal stmt1 stmt2) ->
      (* not same loop *)
      `Bottom
    | OpenLoop(stmt1,s1,last1,c1,g1,l1), OpenLoop(_,s2,_,_,_,l2) when not (Node.equal s1 s2) ->
      (* not entered in the loop at the same time, take arbitrarily one of them *)
      begin match diff l1 l2 with
        | `Bottom -> `Bottom
        | `Value(l) -> `Value(OpenLoop(stmt1,s1,last1,c1,g1,l))
      end
    | OpenLoop(stmt,s,last1,c1,g1,l1), OpenLoop(_,_,last2,_,g2,l2) ->
      begin match diff l1 l2 with
        | `Bottom -> `Bottom
        | `Value(l) ->
          let last = Graph.diff last1 last2 in
          let g = Graph.diff g1 g2 in
          `Value(OpenLoop(stmt,s,last,c1,g,l))
      end
    | UnrollLoop(stmt,l1), UnrollLoop(_,l2) ->
      begin match diff l1 l2 with
        | `Bottom -> `Bottom
        | `Value l -> `Value (UnrollLoop(stmt,l))
      end
    | (OpenLoop(stmt,s,last,c,g,l1), UnrollLoop(_,l2)) ->
      begin match diff l1 l2 with
        | `Bottom -> `Bottom
        | `Value l -> `Value (OpenLoop(stmt,s,last,c,g,l))
      end
    | (UnrollLoop(stmt,l2), OpenLoop(_,_,_,_,_,l1)) ->
      begin match diff l1 l2 with
        | `Bottom -> `Bottom
        | `Value l -> `Value (UnrollLoop(stmt,l))
      end

  let rec compare l1 l2 = match l1, l2 with
    | Base (c1,g1), Base (c2,g2) ->
      let c = Node.compare c1 c2 in
      if c <> 0 then c else
        Graph.compare g1 g2
    | OpenLoop(stmt1,s1, last1, c1, g1, l1), OpenLoop(stmt2,s2, last2, c2, g2, l2) ->
      let c = Stmt.compare stmt1 stmt2 in
      if c <> 0 then c else
        let c = Node.compare s1 s2 in
        if c <> 0 then c else
          let c = Graph.compare last1 last2 in
          if c <> 0 then c else
            let c = Node.compare c1 c2 in
            if c <> 0 then c else
              let c = Graph.compare g1 g2 in
              if c <> 0 then c else
                compare l1 l2
    | UnrollLoop(stmt1,l1), UnrollLoop(stmt2,l2) ->
      let c = Stmt.compare stmt1 stmt2 in
      if c <> 0 then c else
        compare l1 l2
    | Base _, _ -> -1
    | _, Base _ -> 1
    | OpenLoop _, _ -> -1
    | _, OpenLoop _ -> 1

  let rec pretty fmt = function
    | Base (c,g) ->
      Format.fprintf fmt "@[<hv>%a @[at %a@]@]"
        Graph.pretty g Node.pretty c
    | OpenLoop(stmt,s,last,c,g,l) ->
      Format.fprintf fmt "@[<hv 1>@[loop(%a) %a@]@ @[<hv 1>@[last:@]@ %a@]@  @[<hv 1>@[c:@]@ %a@]@ @[at %a@]@]@ %a"
        Stmt.pretty_sid stmt
        Node.pretty s Graph.pretty last Graph.pretty g Node.pretty c pretty l
    | UnrollLoop(stmt,l) ->
      Format.fprintf fmt "@[<hv>@[unroll(%a)@]@ %a"
        Stmt.pretty_sid stmt
        pretty l

  let rec hash = function
    | Base (c,g) ->
      Hashtbl.seeded_hash (Hashtbl.seeded_hash 1 (Graph.hash g)) (Node.hash c)
    | OpenLoop(stmt,s,last,c,g,l) ->
      Hashtbl.seeded_hash 2
        (Stmt.hash stmt, Node.hash s, Graph.hash last, Node.hash c,
         Graph.hash g, hash l)
    | UnrollLoop(stmt,l) ->
      Hashtbl.seeded_hash 2
        (Stmt.hash stmt, hash l)
end

let join_loops_has_bridge_via_core open_e bridge_pair =
  let merged =
    Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_glue_fix_74_join
      open_e [] [ bridge_pair ]
  in
  List.exists
    (fun (a, b) -> Z.equal a (fst bridge_pair) && Z.equal b (snd bridge_pair))
    merged

let rec join_loops ~all_edges_ever_created l1 l2 =
  match l1, l2 with
  | Base _, (OpenLoop _ | UnrollLoop _) | (OpenLoop _ | UnrollLoop _), Base _ ->
    (* not in the same number of loops *)
    `Top
  | Base (c1,g1), Base (c2,g2) ->
    let g = Graph.join g1 g2 in
    let (n,g) = join_path ~all_edges_ever_created g c1 c2 in
    `Value( Base (n, g))
  | (OpenLoop(stmt1,_,_,_,_,_) | UnrollLoop(stmt1,_)),
    (OpenLoop(stmt2,_,_,_,_,_) | UnrollLoop(stmt2,_)) when not (Stmt.equal stmt1 stmt2) ->
    (* not same loop *)
    `Top
  | OpenLoop(stmt1,s1,last1,c1,g1,l1), OpenLoop(_,s2,_,_,_,l2) when not (Node.equal s1 s2) ->
    (* not entered in the loop at the same time, take arbitrarily one of them *)
    begin match join_loops ~all_edges_ever_created l1 l2 with
      | `Top -> `Top
      | `Value(l) -> `Value(OpenLoop(stmt1,s1,last1,c1,g1,l))
    end
  | OpenLoop(stmt,s,last1,c1,g1,l1), OpenLoop(_,_,last2,c2,g2,l2) ->
    begin match join_loops ~all_edges_ever_created l1 l2 with
      | `Top -> `Top
      | `Value(l) ->
        let last = Graph.join last1 last2 in
        let g = Graph.join g1 g2 in
        let (n,g) = join_path ~all_edges_ever_created g c1 c2 in
        `Value(OpenLoop(stmt,s,last,n,g,l))
    end
  | UnrollLoop(stmt,l1), UnrollLoop(_,l2) ->
    begin match join_loops ~all_edges_ever_created l1 l2 with
      | `Top -> `Top
      | `Value l -> `Value (UnrollLoop(stmt,l))
    end
  | (OpenLoop(stmt,s,last,c,g,l1), UnrollLoop(_,l2))
  | (UnrollLoop(_,l2), OpenLoop(stmt,s,last,c,g,l1)) ->
    (* Traces_core (#74) upgraded via EvaGap_core api_glue_fix_74_join:
       preserve unrolled entry by joining path s -> c into OpenLoop. *)
    begin match join_loops ~all_edges_ever_created l1 l2 with
      | `Top -> `Top
      | `Value l ->
        let open_e =
          Graph.fold
            (fun src edges acc ->
               let sid = Z.of_int (Node.id src) in
               List.fold_left
                 (fun acc e -> (sid, Z.of_int (Node.id e.edge_dst)) :: acc)
                 acc edges)
            g []
        in
        let bridge_pair = (Z.of_int (Node.id s), Z.of_int (Node.id c)) in
        if join_loops_has_bridge_via_core open_e bridge_pair
        then
          let (c', g') = join_path ~all_edges_ever_created g s c in
          `Value (OpenLoop(stmt,s,last,c',g',l))
        else `Value (OpenLoop(stmt,s,last,c,g,l))
    end

module VarinfoList = Datatype.List (Varinfo)
module GraphRef = Datatype.Ref (Graph)
module LoopStartTable = Stmt.Hashtbl.Make (Datatype.Pair (Node) (Graph))

type state = { start : Node.t; current : loops;
               call_declared_function: bool;
               globals : VarinfoList.t;
               main_formals : VarinfoList.t;
               (** kind of memoization of the edges *)
               all_edges_ever_created : GraphRef.t;
               all_loop_start : LoopStartTable.t;
             }

let start s = s.start
let current s = s.current
let globals s = s.globals
let entry_formals s = s.main_formals

(* Lattice structure for the abstract state above *)
module Traces = struct

  let name = "traces"

  (** impossible for normal values start must be bigger than current *)
  let new_empty () = { start = Node.start; current = Base (Node.start, Graph.empty);
                       call_declared_function = false;
                       globals = []; main_formals = [];
                       all_edges_ever_created = ref Graph.empty;
                       all_loop_start = Stmt.Hashtbl.create 10;
                     }
  let empty = new_empty ()
  let top = { (new_empty ()) with current = Base (Node.dumb, Graph.empty); }

  (* Frama-C "datatype" for type [inout] *)
  include Datatype.Make_with_collections(struct
      include Datatype.Serializable_undefined

      type t = state
      let name = "Eva.Traces_domain.Traces"

      let reprs = [empty]

      let structural_descr =
        let start = Node.packed_descr in
        let current = Loops.packed_descr in
        let call_declared_function = Datatype.Bool.packed_descr in
        let globals = VarinfoList.packed_descr in
        let main_formals = VarinfoList.packed_descr in
        let all_edges_ever_created = GraphRef.packed_descr in
        let all_loop_start = LoopStartTable.packed_descr in
        Structural_descr.t_record [|
          start;
          current;
          call_declared_function;
          globals;
          main_formals;
          all_edges_ever_created;
          all_loop_start;
        |]

      let compare m1 m2 =
        let c = Node.compare m1.start m2.start in
        if c <> 0 then c else
          let c = Loops.compare m1.current m2.current in
          if c <> 0 then c else
            let c = Datatype.Bool.compare m1.call_declared_function m2.call_declared_function in
            if c <> 0 then c else
              0

      let equal = Datatype.from_compare

      let pretty fmt m =
        if m == top then Format.fprintf fmt "TOP"
        else
          Format.fprintf fmt "@[<hv>@[@[start: %a;@]@ @[globals = %a;@]@ @[main_formals = %a;@]@]@ %a@]"
            Node.pretty m.start
            (Pretty_utils.pp_list ~sep:",@ " Varinfo.pretty) m.globals
            (Pretty_utils.pp_list ~sep:",@ " Varinfo.pretty) m.main_formals
            Loops.pretty m.current

      let hash m =
        Hashtbl.seeded_hash (Node.hash m.start) (Loops.hash m.current)

      let copy c = c

    end)

  let view m =
    if m == top then `Top
    else `Other m

  let map_base f state =
    let rec aux = function
      | Base (c, g) ->
        let c, g = f (c, g) in Base (c, g)
      | OpenLoop (stmt, s, last, c, g, l) ->
        let c, g = f (c, g) in OpenLoop(stmt, s, last, c, g, l)
      | UnrollLoop (stmt, l) -> UnrollLoop (stmt, aux l)
    in { state with current = aux state.current }

  let move_to c g = map_base (fun _ -> c, g)
  let replace_to c = map_base (fun (_, g) -> c, g)

  let get_current state =
    let rec aux = function
      | Base (c,g) -> (c,g)
      | OpenLoop(_,_,_,c,g,_) -> (c,g)
      | UnrollLoop(_,l) ->
        aux l in
    aux state.current

  let add_trans_aux state t =
    let add_edge (current, graph) =
      let e =
        (* try to reuse an edge from the pool *)
        let succs = Graph.succs current !(state.all_edges_ever_created) in
        try List.find (Edge.has_transition t) succs
        with Not_found ->
          (* create a new edge *)
          { edge_trans = t; edge_dst = Node.next () }
      in
      let n = e.edge_dst in
      let m = create_edge state.all_edges_ever_created current e in
      let graph = Graph.join m graph in
      (n, graph)
    in
    map_base add_edge state

  let add_trans c t =
    if c == top then c
    else if c.call_declared_function then c (* forget intermediary state *)
    else
      let c = if c == empty then new_empty () else c in
      add_trans_aux c t

  let seed_copy_edges_via_core s_id cur_id =
    Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_glue_fix_78 s_id cur_id []

  let copy_edges s old_current_node g state =
    let cache = Node.Hashtbl.create 10 in
    (* Traces_core (#78) upgraded via EvaGap_core api_glue_fix_78:
       seed copied-node map with (s, current_node) before DFS so empty-body
       loop exit at old_current_node = s never raises Not_found. *)
    let cur_node = fst (get_current state) in
    let s_id = Z.of_int (Node.id s) in
    let cur_id = Z.of_int (Node.id cur_node) in
    List.iter
      (fun (src_id, dst_id) ->
         if Z.equal src_id s_id && Z.equal dst_id cur_id then
           Node.Hashtbl.add cache s cur_node)
      (seed_copy_edges_via_core s_id cur_id);
    let rec aux old_current_node state =
      let current_node = (fst (get_current state)) in
      let succs = Graph.succs old_current_node g in
      let fold state e =
        let next_old = Edge.succ e in
        let state = match Node.Hashtbl.find cache next_old with
          | exception Not_found ->
            let state = add_trans state e.edge_trans in
            Node.Hashtbl.add cache next_old (fst (get_current state));
            let state = aux next_old state in
            replace_to current_node state
          | next ->
            let (_,g) = get_current state in
            let e = Edge.change_next next e in
            let m = create_edge state.all_edges_ever_created current_node e in
            let g = Graph.join m g in
            move_to next g state
        in
        replace_to current_node state
      in
      List.fold_left fold state succs
    in
    let state = aux s state in
    match Node.Hashtbl.find_opt cache old_current_node with
    | Some c -> replace_to c state
    | None -> state

  let is_included c1 c2 =
    (* Traces_core (#73) upgraded via EvaGap_core api_glue_fix_73:
       Top absorbs every state in is_included. *)
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    let l_top = c1 == top || (match view c1 with `Top -> true | _ -> false) in
    let r_top = c2 == top || (match view c2 with `Top -> true | _ -> false) in
    let body_incl =
      if r_top || l_top then false
      else
        let r =
          c1.start = c2.start &&
          Loops.is_included c1.current c2.current in
        if not r && compare c1 c2 = 0 then
          Printf.printf "bad is_included@.";
        r
    in
    EG.api_glue_fix_73 l_top r_top body_incl

  let not_same_origin c1 c2 =
    c1.start != c2.start ||
    c1.globals != c2.globals ||
    c1.main_formals != c2.main_formals ||
    c1.all_edges_ever_created != c2.all_edges_ever_created

  let join_origins_compatible_via_core o1 o2 nxt =
    let _, bridges =
      Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_glue_fix_75 o1 o2 nxt
    in
    bridges = []

  let join c1 c2 =
    if c1 == top || c2 == top then
      top
    else if c1.call_declared_function <> c2.call_declared_function then
      (* Traces_core (#76, #77): mismatched call_declared_function joins to Top. *)
      top
    else
      match view c1, view c2 with
      | `Top, _ -> c1
      | _, `Top -> c2
      | `Other c1, `Other c2 when is_included c1 c2 -> c2
      | `Other c1, `Other c2 when is_included c2 c1 -> c1
      | `Other c1, `Other c2 ->
        if not_same_origin c1 c2 then
          (* Traces_core (#75) upgraded via EvaGap_core api_glue_fix_75:
             merge distinct all_edges_ever_created refs when origins match,
             or widen distinct origins to Top instead of assert false. *)
          let o1 = Z.of_int (Node.id c1.start) in
          let o2 = Z.of_int (Node.id c2.start) in
          let nxt = Z.succ (Z.max o1 o2) in
          if join_origins_compatible_via_core o1 o2 nxt then begin
            let merged_edges =
              ref (Graph.join !(c1.all_edges_ever_created) !(c2.all_edges_ever_created))
            in
            match join_loops ~all_edges_ever_created:merged_edges c1.current c2.current with
            | `Top -> top
            | `Value current ->
              { c1 with current; all_edges_ever_created = merged_edges }
          end
          else top
        else
          let all_edges_ever_created = c1.all_edges_ever_created in
          match join_loops ~all_edges_ever_created c1.current c2.current with
          | `Top -> top
          | `Value(current) -> {c1 with current}

  let add_loop stmt state =
    let (n,g) = get_current state in
    let succs = Graph.succs n g in
    let rec find_same_loop = function
      | [] ->
        Stmt.Hashtbl.memo state.all_loop_start stmt (fun _ -> Node.next (),Graph.empty)
      | edge :: tl ->
        match edge.edge_trans with
        | Loop (stmt',s,last) when Stmt.equal stmt' stmt ->
          s, last
        | _ -> find_same_loop tl
    in
    let s,last = find_same_loop succs in
    let current = OpenLoop(stmt,s,last,s,Graph.empty,state.current) in
    { state with current }

  let rec graph_loop_depth g =
    Graph.fold
      (fun _ edges acc ->
         List.fold_left
           (fun acc e ->
              match e.edge_trans with
              | Loop (_, _, g') ->
                let d = 1 + graph_loop_depth (Graph.from_shape (fun _ v -> v) g') in
                max acc d
              | _ -> acc)
           acc edges)
      g 0

  let rec loops_loop_depth = function
    | Base (_, g) -> graph_loop_depth g
    | OpenLoop (_, _, last, _, g, l) ->
      max (1 + max (graph_loop_depth last) (graph_loop_depth g)) (1 + loops_loop_depth l)
    | UnrollLoop (_, l) -> 1 + loops_loop_depth l

  let rec loop_stack_depth = function
    | Base _ -> 0
    | OpenLoop (_, _, _, _, _, l) | UnrollLoop (_, l) -> 1 + loop_stack_depth l

  let loop_op_returns_top_via_core is_top op_code depth =
    fst
      (Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_glue_fix_79
         is_top op_code depth)

  let widen _ stmt' c1 c2 =
    if false then
      begin
        if Loops.compare c1.current c2.current = 0
        then
          Format.printf "@[<hv 2>@[widen %a: same loops, states are%s equal @]@]@."
            Stmt.pretty_sid stmt' (if compare c1 c2 = 0 then "" else " not")
        else
          let c1' = Loops.diff c1.current c2.current in
          let c2' = Loops.diff c2.current c1.current in
          if (Bottom.compare Loops.compare) c1' c2' = 0 then
            Format.printf "@[<hv 2>@[widen %a diff equal:@]@ @[<hv 1>@[c1:@]@ %a@]@ @[<hv 1>@[c2:@]@ %a@]@]@."
              Stmt.pretty_sid stmt'
              Loops.pretty c1.current
              Loops.pretty c2.current

          else
            Format.printf "@[<hv 2>@[widen %a diff different:@]@ @[<hv 1>@[c1':@]@ %a@]@ @[<hv 1>@[c2':@]@ %a@]@]@."
              Stmt.pretty_sid stmt'
              (Bottom.pretty Loops.pretty) c1'
              (Bottom.pretty Loops.pretty) c2'
      end;
    if false then
      begin
        if Loops.compare c1.current c2.current = 0
        then
          Format.printf "@[<hv 2>@[widen %a: same loops, states are%s equal @]@]@."
            Stmt.pretty_sid stmt' (if compare c1 c2 = 0 then "" else " not")
        else
          Format.printf "@[<hv 2>@[widen %a@]@]@." Stmt.pretty_sid stmt'
      end;
    let c2_is_top = c2 == top || (match view c2 with `Top -> true | _ -> false) in
    let depth = Z.of_int (loop_stack_depth c2.current) in
    let res_top =
      loop_op_returns_top_via_core (c2_is_top || Z.equal depth Z.zero) Z.zero depth
    in
    if c2_is_top then top
    else if c2.call_declared_function then c2
    else if Parameters.TracesUnifyLoop.get ()
            && Eva_ext_traces.unify_loop_exceeds_bound ~depth:(loops_loop_depth c2.current)
    then top
    else if not (Parameters.TracesUnrollLoop.get ())
    then c2
    else if res_top then top
    else begin
      match c2.current with
      | Base _ ->
        (* Traces_core (#79) upgraded via EvaGap_core api_glue_fix_79. *)
        top
      | OpenLoop(stmt,_,_,_,_,_) ->
        if not (Stmt.equal stmt' stmt) then top
        else c2
      | UnrollLoop(stmt,l) ->
        if not (Stmt.equal stmt' stmt) then top
        else add_loop stmt' {c2 with current = l}
    end

  let narrow _c1 c2 = `Value c2
end


module GraphDot = OCamlGraph.Graphviz.Dot(struct
    module V = struct type t = {node : Node.t; loops : Node.t list} end
    module E = struct
      open V
      type t =
        | Usual of Node.t * Edge.t * Node.t list
        | Head of Node.t * Node.t list * Node.t * Node.t list
        | Back of Node.t * Node.t list * Node.t
      let src = function
        | Usual (src,_,loops) -> {node=src;loops}
        | Head (src,loops,_,_) -> {node=src;loops}
        | Back (_,loops,src) -> {node=src;loops}
      let dst = function
        | Usual (_,edge,loops) -> {node=Edge.succ edge;loops}
        | Head (_,_,s,loops) -> {node=s;loops}
        | Back (dst,loops,_) -> {node=dst;loops}
    end
    open V
    open E
    type t = Graph.t
    let iter_vertex f g =
      let rec iter_edge k (l: Node.t list) e = match e.edge_trans with
        | Loop(_,_,g) -> iter_vertex (k::l) g
        | _ -> ()
      and iter_vertex l g =
        GraphShape.iter (fun k e -> f {node=k;loops=l}; List.iter (iter_edge k l) e) g
      in
      iter_vertex [] g
    let iter_edges_e f g =
      let rec iter_edge k l e =
        f (Usual(k,e,l));
        match e.edge_trans with
        | Loop(_,s,g) ->
          let l' = (k::l) in
          f (Head(k,l,s,l'));
          iter_vertex (Some s) l' g
        | _ -> ()
      and iter_vertex back l g =
        GraphShape.iter (fun k e ->
            match e, back with
            | [], Some back -> f (Back(back,l,k))
            | e, _ -> List.iter (iter_edge k l) e) g
      in
      iter_vertex None [] g

    let graph_attributes _ = []
    let default_vertex_attributes :
      t -> OCamlGraph.Graphviz.DotAttributes.vertex list = fun _ -> []
    let subgraph_name loops =
      Format.asprintf "S%a"
        (fun fmt -> List.iter (fun s -> Format.fprintf fmt "L%a" Node.pretty s))
        loops
    let vertex_name v = Format.asprintf "n%a%s" Node.pretty v.node
        (subgraph_name v.loops)
    let vertex_attributes :
      V.t -> OCamlGraph.Graphviz.DotAttributes.vertex list =
      fun n -> [`Label (Format.asprintf "%a" Node.pretty n.node)]
    let get_subgraph v =
      match v.loops with
      | [] -> None
      | _::l -> Some
                  {OCamlGraph.Graphviz.DotAttributes.sg_name = subgraph_name v.loops;
                   sg_attributes = [];
                   sg_parent = if l = [] then None else Some (subgraph_name l); }
    let default_edge_attributes :
      t -> OCamlGraph.Graphviz.DotAttributes.edge list = fun _ -> []
    let edge_attributes : E.t -> OCamlGraph.Graphviz.DotAttributes.edge list =
      function
      | Usual(_,{edge_trans = Loop _},_) -> [`Label (Format.asprintf "leave_loop")]
      | Usual(_,e,_) ->
        [`Label (Format.asprintf "@[<h>%a@]"
                   (Pretty_utils.pp_escaped Transition.pretty) e.edge_trans)]
      | Head _ -> []
      | Back(_,_,_) -> [`Constraint false]
  end)

(** adds n -> [] for leaves *)
let rec complete_graph (graph:Graph.t) =
  Graph.fold (fun k l graph ->
      let graph, l =
        List.fold_left_map (fun graph e ->
            let m = Graph.singleton (Edge.succ e) [] in
            let e = match e.edge_trans with
              | Assign (_, _,_,_)
              | Assume (_, _,_)
              | EnterScope _
              | LeaveScope _
              | CallDeclared (_,_,_)
              | Msg _ -> e
              | Loop (stmt,s,g) ->
                let n = e.edge_dst in
                let g = complete_graph g in
                { edge_dst = n; edge_trans = Loop(stmt,s,g) }
            in
            Graph.join graph m, e)
          graph l
      in
      Graph.join graph (Graph.singleton k l)
    ) graph Graph.empty


let dummy_loc = Self.gen_loc

let subst_in_full var_mapping =
  let visit = Visitor_behavior.copy (Project.current ()) in
  visit, object
    inherit Cil.genericCilVisitor (visit)
    method! vvrbl vi =
      match Varinfo.Map.find vi var_mapping with
      | exception Not_found -> Cil.DoChildren
      | v -> Cil.ChangeTo v
    method! vlogic_var_use lv =
      match lv.Cil_types.lv_origin with
      | None -> Cil.DoChildren
      | Some vi ->
        match Varinfo.Map.find vi var_mapping with
        | exception Not_found -> Cil.DoChildren
        | v -> Cil.ChangeTo (Cil.cvar_to_lvar v)
  end

let subst_in var_mapping = (snd (subst_in_full var_mapping))

let sanitize_name s =
  String.map
    (fun c ->
       if
         ('0' <= c && c <= '9') ||
         ('a' <= c && c <= 'z') ||
         ('A' <= c && c <= 'Z')
       then c else '_') s

let subst_in_exp var_map exp = Cil.visitCilExpr (subst_in var_map) exp
let subst_in_lval var_map exp = Cil.visitCilLval (subst_in var_map) exp
let subst_in_varinfo var_map v =
  match Varinfo.Map.find v var_map with
  | exception Not_found -> v
  | v -> v

let fresh_varinfo var_map v =
  let v' = Cil.copyVarinfo v (sanitize_name v.Cil_types.vname) in
  v'.Cil_types.vdefined <- false;
  Varinfo.Map.add v v' var_map

let valid_sid = true

let rec stmts_of_cfg cfg current var_map locals return_exp acc =
  match Graph.find current cfg with
  | exception Not_found ->
    begin match return_exp with
      | None -> List.rev acc
      | Some (var,exp) ->
        let exp = subst_in_exp var_map exp in
        let return_stmt = Cil.mkStmtOneInstr ~valid_sid (Cil_types.Set(Cil.var var,exp,dummy_loc)) in
        List.rev (return_stmt::acc)
    end
  | [] -> assert false
  | [a] -> begin
      let n = a.edge_dst in
      match a.edge_trans with

      | Assign (_, lval,_typ,exp) ->
        let exp = subst_in_exp var_map exp in
        let lval = subst_in_lval var_map lval in
        let stmt = Cil.mkStmtOneInstr ~valid_sid (Cil_types.Set(lval,exp,dummy_loc)) in
        stmts_of_cfg cfg n var_map locals return_exp (stmt::acc)

      | Assume (_, exp,b) ->
        let exp = subst_in_exp var_map exp in
        let predicate = Logic_utils.expr_to_predicate exp in
        let predicate = if b then predicate else Logic_const.pnot predicate in
        let predicate = Logic_const.toplevel_predicate predicate in
        let code_node = Cil_types.AAssert([],predicate) in
        let code_annot = Logic_const.new_code_annotation code_node in
        let stmt_kind = Cil_types.Code_annot(code_annot,exp.eloc) in
        let stmt = Cil.mkStmtOneInstr ~valid_sid stmt_kind in
        stmts_of_cfg cfg n var_map locals return_exp (stmt::acc)

      | EnterScope (_, vs) ->
        (* all our variables are assigned, not defined *)
        let var_map = List.fold_left fresh_varinfo var_map vs in
        let vs = List.map (subst_in_varinfo var_map) vs in
        List.iter (fun v -> v.vformal <- false) vs;
        locals := vs @ !locals;
        let block = { Cil_types.battrs = [];
                      bscoping = true;
                      blocals = vs;
                      bstatics = [];
                      bstmts = stmts_of_cfg cfg n var_map locals return_exp [] } in
        let stmt = Cil.mkStmt ~valid_sid (Cil_types.Block(block)) in
        List.rev (stmt::acc)

      | LeaveScope _ -> stmts_of_cfg cfg n var_map locals return_exp acc

      | CallDeclared (kf,exps,lval) ->
        let exps = List.map (subst_in_exp var_map) exps in
        let lval = Option.map (subst_in_lval var_map) lval in
        let call = Var (subst_in_varinfo var_map (Kernel_function.get_vi kf)) in
        let stmt = Cil.mkStmtOneInstr ~valid_sid (Cil_types.Call(lval,call,exps,dummy_loc)) in
        stmts_of_cfg cfg n var_map locals return_exp (stmt::acc)

      | Msg _ -> stmts_of_cfg cfg n var_map locals return_exp acc
      | Loop (_,s,g) ->
        let g = Graph.from_shape (fun _ v -> v) g in
        let is_while =
          match Graph.succs s g, Graph.succs n cfg with
          | [{ edge_dst = n1'; edge_trans = Assume(_,exp1,b1) }],
            [{ edge_dst = n2'; edge_trans = Assume(_,exp2,b2) }]
            when ExpStructEq.equal exp1 exp2 && b1 != b2 ->
            Some (exp1, n1', b1, n2')
          | _ -> None in
        match is_while with
        | None -> Self.not_yet_implemented "Traces_domain: Loop without condition"
        | Some(exp,nloop,bloop,n2) ->
          let exp = subst_in_exp var_map exp in
          let exp = if bloop then exp else Cil.new_exp ~loc:dummy_loc (UnOp(LNot,exp,Cil_const.intType)) in
          let body = stmts_of_cfg g nloop var_map locals None [] in
          let acc = (List.rev (Cil.mkLoop ~guard:exp ~body ())) @ acc in
          stmts_of_cfg cfg n2 var_map locals return_exp acc
    end
  | l ->
    let is_if = match l with
      | [] | [_] -> assert false (* absurd *)
      | [{ edge_dst = n1'; edge_trans = Assume(_,exp1,b1) } ;
         { edge_dst = n2'; edge_trans = Assume(_,exp2,b2) }]
        when ExpStructEq.equal exp1 exp2 && b1 != b2 ->
        if b1 then Some (exp1, n1', n2') else Some (exp1,n2',n1')
      | _ -> None in
    let stmt =
      match is_if with
      | None -> Self.not_yet_implemented "Traces_domain: switch at node(%a)" Node.pretty current
      | Some(exp,n1,n2) ->
        let exp = subst_in_exp var_map exp in
        let block1 = Cil.mkBlock (stmts_of_cfg cfg n1 var_map locals return_exp []) in
        let block2 = Cil.mkBlock (stmts_of_cfg cfg n2 var_map locals return_exp []) in
        Cil.mkStmt ~valid_sid (Cil_types.If(exp,block1,block2,dummy_loc)) in
    List.rev (stmt::acc)

let project_of_cfg vreturn s =
  let main = Kernel_function.get_vi (fst (Globals.entry_point ())) in

  let visit project =
    let visitor =
      object (self)
        inherit Visitor.frama_c_copy project
        method! vglob_aux global =
          match global with
          | Cil_types.GFun(fundec,_) when Varinfo.equal fundec.svar main ->
            Cil.DoChildren
          | Cil_types.GFun _ -> Cil.ChangeTo([])
          | _ -> Cil.JustCopy
        method! vfunc fundec =
          if Varinfo.equal (Visitor_behavior.Get_orig.varinfo self#behavior fundec.Cil_types.svar) main then begin
            (* copy of the fundec structure has already been done *)
            fundec.slocals <- [];
            let var_map = Varinfo.Map.empty in
            let return_stmt, return_equal, blocals = match vreturn with
              | None -> Cil.mkStmt ~valid_sid (Cil_types.Return(None,dummy_loc)), None, []
              | Some exp ->
                let var = Cil.makeVarinfo false false "__traces_domain_return" (Cil.typeOf exp) in
                Cil.mkStmt ~valid_sid (Cil_types.Return(Some (Cil.evar var),dummy_loc)),
                Some (var,exp), [var]
            in
            let locals = ref [] in
            let graph = match s.current with | Base (_,g) -> g | _ ->
              Self.fatal "Traces.project_of_cfg used with open loops" in
            let stmts = stmts_of_cfg graph s.start var_map locals return_equal [] in
            let sbody = Cil.mkBlock (stmts@[return_stmt])  in
            sbody.Cil_types.blocals <- blocals;
            fundec.sbody <- sbody;
            fundec.slocals <- blocals @ !locals @ fundec.slocals;
            Cil.setMaxId fundec;
            let fundec = {fundec with sbody} in
            Cil.ChangeDoChildrenPost(fundec,(fun x -> x))
          end
          else
            Cil.JustCopy
      end
    in
    visitor
  in

  let _project = File.create_project_from_visitor "Eva.Traces_domain" visit in
  ()
(* let selection = *)
(*   State_selection.diff *)
(*     State_selection.full *)
(*     (State_selection.list_union *)
(*        (List.map State_selection.with_dependencies *)
(*           [Cil_builtins.Builtin_functions.self; *)
(*            Ast.self; *)
(*            Frama_c_File.files_pre_register_state])) *)
(* in *)
(* let project = Project.create_by_copy ~selection ~last:true "Eva.Traces_domain" in *)
(* let fundecls = *)
(*   let l = ref [] in *)
(*   Globals.Functions.iter (fun kf -> *)
(*       if not (Kernel_function.is_definition kf) then *)
(*         l := (kf.Cil_types.spec, Kernel_function.get_vi kf)::!l *)
(*     ); *)
(*   !l in *)
(* Project.on project (fun () -> *)

(*     let var_map = Varinfo.Map.empty in *)
(*     let var_map = List.fold_left fresh_varinfo var_map s.globals in *)
(*     let var_map = List.fold_left fresh_varinfo var_map s.main_formals in *)
(*     let fundecls, var_map = List.fold_left (fun (fundecls,var_map) (funspec,v) -> *)
(*         let fundecl = Cil_types.GFunDecl(funspec,v,dummy_loc) in *)
(*         let behavior,visitor = subst_in_full var_map in *)
(*         let fundecl = Cil.visitCilGlobal visitor fundecl in *)
(*         let v' = Cil.get_varinfo behavior v in *)
(*         (fundecl @ fundecls), Varinfo.Map.add v v' var_map *)
(*         (\* (fundecl :: fundecls, var_map) *\) *)
(*       ) ([],var_map) fundecls in *)
(*     let globals = [] in *)
(*     (\** main function *\) *)
(*     let var_map = fresh_varinfo var_map main in *)
(*     let main = subst_in_varinfo var_map main in *)
(*     let fundec = Cil.emptyFunctionFromVI main in *)
(*     fundec.Cil_types.sformals <- List.map (subst_in_varinfo var_map) s.main_formals; *)
(*     let stmts = Cil.mkBlock (stmts_of_cfg s.graph s.start var_map vreturn []) in *)
(*     fundec.Cil_types.sbody <- stmts; *)
(*     let globals = Cil_types.GFun(fundec,dummy_loc) :: globals in *)
(*     (\* declared functions *\) *)
(*     let globals = fundecls @ globals in *)
(*     (\* globals *\) *)
(*     let globals = (List.map (fun v -> Cil_types.GVarDecl(subst_in_varinfo var_map v,dummy_loc)) s.globals) @ globals in *)
(*     let file = { Cil_types.fileName = "Traces_domain"; *)
(*                  globals; *)
(*                  globinit = None; *)
(*                  globinitcalled = false; } in *)
(*     Globals.set_entry_point (main.Cil_types.vname) false; *)
(*     Format.printf "@[<2>@[file1:@] %a@]@." Printer.pp_file file; *)
(*     (\* let file = Cil.visitCilFileCopy (new Cil.genericCilVisitor (Cil.refresh_visit project)) file in *\) *)
(*     Format.printf "@[<2>@[file2:@] %a@]@." Printer.pp_file file; *)
(*     Ast.set_file file; *)
(*     Format.printf "@[<2>@[file3:@] %a@]@." Printer.pp_file file; *)
(*   ) () *)


module D = struct
  type nonrec state = state
  type value = Cvalue.V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  include (Traces: sig
             include Datatype.S_with_collections with type t = state
             include Abstract_domain.Lattice with type state := state
           end)

  include Domain_builder.Complete (Traces)

  let assign ~pos lv e _v _valuation state =
    let cil_lval = Eva_ast.to_cil_lval lv.Eval.lval in
    let cil_exp = Eva_ast.to_cil_exp e in
    let trans = Assign (Position.kinstr pos, cil_lval, lv.lval.typ, cil_exp) in
    `Value (Traces.add_trans state trans)

  let assume ~pos e positive _valuation state =
    let cil_exp = Eva_ast.to_cil_exp e in
    let trans = Assume (Position.stmt pos |> Option.get, cil_exp, positive) in
    `Value (Traces.add_trans state trans)

  let arg_temp_table : Cil_types.varinfo Varinfo.Hashtbl.t =
    Varinfo.Hashtbl.create 16

  let arg_temp_for formal =
    Varinfo.Hashtbl.memo arg_temp_table formal (fun v ->
      Cil.makeVarinfo false false ("__traces_arg_" ^ v.Cil_types.vname) v.Cil_types.vtype)

  let recursive_temp_plan_via_core formal_ids fresh_base =
    Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_glue_fix_77 formal_ids fresh_base

  let start_call ~pos call recursion _valuation state =
    let kf = call.Eval.kf in
    if state.call_declared_function then
      `Value state
    else if Kernel_function.is_definition kf then
      let msg = Format.asprintf "start_call: %s (%b)" (Kernel_function.get_name call.Eval.kf)
          (Kernel_function.is_definition call.Eval.kf) in
      let state = Traces.add_trans state (Msg msg) in
      let formals = List.map (fun arg -> arg.Eval.formal) call.Eval.arguments in
      if Option.is_some recursion then
        (* Traces_core (#77) upgraded via EvaGap_core api_glue_fix_77:
           plan disjoint per-formal temporary IDs and evaluate actuals into
           memoized temps BEFORE EnterScope of callee formals. *)
        let formal_ids =
          List.map (fun arg -> Z.of_int arg.Eval.formal.Cil_types.vid) call.Eval.arguments
        in
        let fresh_base =
          Z.of_int
            (1 + List.fold_left (fun acc arg -> max acc arg.Eval.formal.Cil_types.vid) 0 call.Eval.arguments)
        in
        let temp_plan = recursive_temp_plan_via_core formal_ids fresh_base in
        let pairs =
          List.filter_map
            (fun (fid, _tid) ->
               match
                 List.find_opt
                   (fun arg -> Z.equal (Z.of_int arg.Eval.formal.Cil_types.vid) fid)
                   call.Eval.arguments
               with
               | Some arg -> Some (arg_temp_for arg.Eval.formal, arg)
               | None -> None)
            temp_plan
        in
        let tmps = List.map fst pairs in
        let state = Traces.add_trans state (EnterScope (kf, tmps)) in
        let state = List.fold_left (fun state (tmp, arg) ->
            Traces.add_trans state
              (Assign (Position.Local.kinstr pos, Cil.var tmp,
                       tmp.Cil_types.vtype,
                       Eva_ast.to_cil_exp arg.Eval.concrete)))
            state pairs in
        let state = Traces.add_trans state (EnterScope (kf, formals)) in
        let state = List.fold_left (fun state (tmp, arg) ->
            Traces.add_trans state
              (Assign (Position.Local.kinstr pos, Cil.var arg.Eval.formal,
                       arg.Eval.formal.Cil_types.vtype,
                       Cil.evar tmp)))
            state pairs in
        `Value state
      else
        let state = Traces.add_trans state (EnterScope (kf, formals)) in
        let state = List.fold_left (fun state arg ->
            Traces.add_trans state
              (Assign (Position.Local.kinstr pos, Cil.var arg.Eval.formal,
                       arg.Eval.formal.Cil_types.vtype,
                       Eva_ast.to_cil_exp arg.Eval.concrete)))
            state call.Eval.arguments in
        `Value state
    else
      (* enter the scope of the dumb result variable *)
      let var = call.Eval.return in
      let state = match var with
        | Some var -> Traces.add_trans state (EnterScope (kf, [var]))
        | None -> state in
      let exps =
        List.map
          (fun arg -> Eva_ast.to_cil_exp arg.Eval.concrete)
          call.Eval.arguments
      in
      let state = Traces.add_trans state
          (CallDeclared (call.Eval.kf, exps, Option.map Cil.var var))
      in `Value {state with call_declared_function = true}

  let finalize_call ~pos:_ call _recursion ~pre ~post =
    if post.call_declared_function
    then `Value {post with call_declared_function = pre.call_declared_function}
    else
      let msg = Format.asprintf "finalize_call: %s" (Kernel_function.get_name call.Eval.kf) in
      let state = Traces.add_trans post (Msg msg) in
      `Value state

  let update _valuation state = `Value state

  (* Memexec *)
  (* This domains infers no relation between variables. *)
  let relate _bases _state = Base.SetLattice.bottom

  let empty () = Traces.empty
  let initialize_variable lv _ ~initialized:_ _ state =
    Traces.add_trans state (Msg(Format.asprintf "initialize variable: %a" Eva_ast.pp_lval lv ))
  let initialize_variable_using_type var_kind varinfo state =
    let kind_str =
      match var_kind with
      | Abstract_domain.Global   -> "global"
      | Abstract_domain.Local _  -> "local"
      | Abstract_domain.Formal _ -> "formal"
      | Abstract_domain.Result _ -> "result"
    in
    let msg =
      Format.asprintf "initialize@ %s variable@ using@ type@ %a"
        kind_str Varinfo.pretty varinfo
    in
    Traces.add_trans state (Msg msg)

  (* TODO *)
  let logic_assign _assign _location state =
    Traces.add_trans state (Msg "logic assign")

  let top_query = `Value (Cvalue.V.top, None), Alarmset.all

  let extract_expr ~oracle:_ _context _state _expr = top_query
  let extract_lval ~oracle:_ _context _state _lv _locs = top_query

  let rec has_open_loop_stmt stmt = function
    | Base _ -> false
    | OpenLoop (s, _, _, _, _, l) | UnrollLoop (s, l) ->
      Stmt.equal stmt s || has_open_loop_stmt stmt l

  let enter_loop stmt state =
    let is_top = state == Traces.top || (match Traces.view state with `Top -> true | _ -> false) in
    let depth = Z.of_int (Traces.loop_stack_depth state.current) in
    let res_top = Traces.loop_op_returns_top_via_core is_top Z.one depth in
    if res_top then Traces.top
    else if state.call_declared_function then state
    else if Parameters.TracesUnifyLoop.get ()
            && Eva_ext_traces.unify_loop_exceeds_bound
                 ~depth:(if has_open_loop_stmt stmt state.current then 5
                         else Traces.loops_loop_depth state.current)
    then Traces.top
    else
      let state = Traces.add_trans state (Msg "enter_loop") in
      let state = if not (Parameters.TracesUnrollLoop.get ())
        then Traces.add_loop stmt state
        else { state with current = UnrollLoop(stmt,state.current) } in
      state

  let incr_loop_counter _ state =
    let is_top = state == Traces.top || (match Traces.view state with `Top -> true | _ -> false) in
    let depth = Z.of_int (Traces.loop_stack_depth state.current) in
    let res_top =
      Traces.loop_op_returns_top_via_core (is_top || Z.equal depth Z.zero) (Z.of_int 2) depth
    in
    if is_top then Traces.top
    else if state.call_declared_function then state
    else if res_top then Traces.top
    else if Parameters.TracesUnifyLoop.get ()
            && Eva_ext_traces.unify_loop_exceeds_bound ~depth:(Traces.loops_loop_depth state.current)
    then Traces.top
    else
      match state.current with
      | Base _ ->
        (* Traces_core (#79) upgraded via EvaGap_core api_glue_fix_79. *)
        Traces.top
      | UnrollLoop(_,_) -> state
      | OpenLoop(stmt,s,last,_,g,l) ->
        let last = Graph.join last g in
        let last = if Parameters.TracesUnifyLoop.get () then
            match Stmt.Hashtbl.find_opt state.all_loop_start stmt with
            | Some (s', old_last) when Node.equal s s' ->
              let last = Graph.join last old_last in
              Stmt.Hashtbl.replace state.all_loop_start stmt (s,last);
              last
            | _ -> last
          else last
        in
        let current = OpenLoop(stmt,s,last,s,Graph.empty,l) in
        let state = { state with current } in
        state

  let leave_loop stmt' state =
    let is_top = state == Traces.top || (match Traces.view state with `Top -> true | _ -> false) in
    let depth = Z.of_int (Traces.loop_stack_depth state.current) in
    let res_top = Traces.loop_op_returns_top_via_core is_top (Z.of_int 3) depth in
    if is_top then Traces.top
    else if state.call_declared_function then state
    else if res_top then Traces.top
    else
      match state.current with
      | Base _ ->
        (* Traces_core (#79) upgraded via EvaGap_core api_glue_fix_79. *)
        Traces.top
      | UnrollLoop(stmt,l) ->
        if not (Stmt.equal stmt stmt') then Traces.top
        else { state with current = l }
      | OpenLoop(stmt,s,last,old_current_node,g,current) ->
        if not (Stmt.equal stmt stmt') then Traces.top
        else
          let state = { state with current } in
          let last = if Parameters.TracesUnifyLoop.get () then
              match Stmt.Hashtbl.find_opt state.all_loop_start stmt with
              | Some (s', old_last) when Node.equal s s' ->
                let last = Graph.join last old_last in
                Stmt.Hashtbl.replace state.all_loop_start stmt (s,last);
                last
              | _ -> last
            else last
          in
          let state = if Graph.is_empty last then state
            else Traces.add_trans state (Loop(stmt,s,last)) in
          let state = Traces.copy_edges s old_current_node g state in
          Traces.add_trans state (Msg "leave_loop")


  let enter_scope kind vars state =
    match kind with
    | Abstract_domain.Global ->
      { state with globals = vars @ state.globals }
    | Abstract_domain.Formal kf ->
      if Kernel_function.equal kf (fst (Globals.entry_point ()))
      then { state with main_formals = vars @ state.main_formals }
      else state
    | Abstract_domain.(Local kf | Result kf) ->
      Traces.add_trans state (EnterScope (kf, vars))

  let leave_scope kf vars state =
    Traces.add_trans state (LeaveScope (kf, vars))

  let overwrite _bases ~on: state ~by:_ = state

  let output_dot (filename : Filepath.t) state =
    let out = open_out (Filepath.to_string_abs filename) in
    Self.feedback ~mkey:log_category "@[Output dot produced to %a.@]"
      Filepath.pretty filename;
    GraphDot.output_graph out (complete_graph (snd (Traces.get_current state)));
    close_out out

  let post_analysis state =
    let return_stmt = Kernel_function.find_return (fst (Globals.entry_point ())) in
    let return_exp = match return_stmt.Cil_types.skind with
      | Cil_types.Return (oexp,_) -> oexp
      | _ -> assert false in
    let header fmt = Format.fprintf fmt "Trace domains:" in
    let body = Bottom.pretty Traces.pretty in
    Self.printf ~mkey:log_category ~header " @[%a@]" body state;
    let want =
      Parameters.TracesProject.get () ||
      not (Parameters.TracesDot.is_default ())
    in
    let is_bottom, is_top, has_open_loop =
      match state with
      | `Bottom -> true, false, false
      | `Value st ->
        let top = st == Traces.top || (match Traces.view st with `Top -> true | _ -> false) in
        let open_loop = match st.current with Base _ -> false | _ -> true in
        false, top, open_loop
    in
    if Eva_ext_traces.post_analysis_should_emit ~want ~is_bottom ~is_top ~has_open_loop then
      match state with
      | `Value state ->
        if not (Parameters.TracesDot.is_default ())
        then output_dot (Parameters.TracesDot.get ()) state;
        if Parameters.TracesProject.get ()
        then project_of_cfg return_exp state
      | `Bottom -> ()
    else if want then begin
      if is_bottom then
        Self.warning "The trace is Bottom; skipping code/dot generation"
      else if is_top then
        Self.warning "The trace is TOP; skipping code/dot generation"
      else
        Self.warning "The trace has open loops; skipping code/dot generation"
    end
end

let registered =
  let name = "traces"
  and descr =
    "Builds an over-approximation of all the traces that lead to a statement."
  in
  Abstractions.Domain.register ~name ~descr ~experimental:true (module D)
