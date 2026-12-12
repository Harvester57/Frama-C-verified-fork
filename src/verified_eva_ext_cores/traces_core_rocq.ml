
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _ :: l' -> Stdlib.succ (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
  (** val leb : int -> int -> bool **)

  let rec leb n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n

  (** val ltb : int -> int -> bool **)

  let ltb n m =
    leb (Stdlib.succ n) m

  (** val max : int -> int -> int **)

  let rec max n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> n)
        (fun m' -> Stdlib.succ (max n' m'))
        m)
      n
 end

module Pos =
 struct
  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont r p q)
        (fun q -> compare_cont 1 p q)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont (-1) p q)
        (fun q -> compare_cont r p q)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x
 end

module Z =
 struct
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

type node = Zarith_shim.z

(** val node_start : node **)

let node_start =
  Zarith_shim.z_zero

(** val node_dumb : node **)

let node_dumb =
  Zarith_shim.z_opp Zarith_shim.z_one

(** val msg_join : Zarith_shim.z **)

let msg_join =
  Zarith_shim.z_zero

(** val msg_enter_loop : Zarith_shim.z **)

let msg_enter_loop =
  Zarith_shim.z_one

(** val msg_leave_loop : Zarith_shim.z **)

let msg_leave_loop =
  (Zarith_shim.z_2p Zarith_shim.z_one)

(** val msg_start_call : Zarith_shim.z **)

let msg_start_call =
  (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val msg_finalize_call : Zarith_shim.z **)

let msg_finalize_call =
  (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))

(** val msg_init_var : Zarith_shim.z **)

let msg_init_var =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))

(** val msg_init_var_type : Zarith_shim.z **)

let msg_init_var_type =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val msg_logic_assign : Zarith_shim.z **)

let msg_logic_assign =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val msg_builtin : Zarith_shim.z **)

let msg_builtin =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val msg_spec : Zarith_shim.z **)

let msg_spec =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type trace_event =
| EvAssign of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| EvAssume of Zarith_shim.z * Zarith_shim.z * bool
| EvEnterScope of Zarith_shim.z * Zarith_shim.z list
| EvLeaveScope of Zarith_shim.z * Zarith_shim.z list
| EvCallDeclared of Zarith_shim.z * Zarith_shim.z list * Zarith_shim.z option
| EvMsg of Zarith_shim.z

type concrete_trace = trace_event list

(** val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec zlist_eqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x1 :: r1 ->
    (match l2 with
     | [] -> false
     | x2 :: r2 -> (&&) (Zarith_shim.z_eqb x1 x2) (zlist_eqb r1 r2))

(** val zopt_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let zopt_eqb o1 o2 =
  match o1 with
  | Some x1 ->
    (match o2 with
     | Some x2 -> Zarith_shim.z_eqb x1 x2
     | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val trace_event_eqb : trace_event -> trace_event -> bool **)

let trace_event_eqb e1 e2 =
  match e1 with
  | EvAssign (ki1, lv1, ty1, ex1) ->
    (match e2 with
     | EvAssign (ki2, lv2, ty2, ex2) ->
       (&&)
         ((&&) ((&&) (Zarith_shim.z_eqb ki1 ki2) (Zarith_shim.z_eqb lv1 lv2))
           (Zarith_shim.z_eqb ty1 ty2))
         (Zarith_shim.z_eqb ex1 ex2)
     | _ -> false)
  | EvAssume (s1, ex1, b1) ->
    (match e2 with
     | EvAssume (s2, ex2, b2) ->
       (&&) ((&&) (Zarith_shim.z_eqb s1 s2) (Zarith_shim.z_eqb ex1 ex2))
         (eqb b1 b2)
     | _ -> false)
  | EvEnterScope (kf1, vs1) ->
    (match e2 with
     | EvEnterScope (kf2, vs2) ->
       (&&) (Zarith_shim.z_eqb kf1 kf2) (zlist_eqb vs1 vs2)
     | _ -> false)
  | EvLeaveScope (kf1, vs1) ->
    (match e2 with
     | EvLeaveScope (kf2, vs2) ->
       (&&) (Zarith_shim.z_eqb kf1 kf2) (zlist_eqb vs1 vs2)
     | _ -> false)
  | EvCallDeclared (kf1, args1, r1) ->
    (match e2 with
     | EvCallDeclared (kf2, args2, r2) ->
       (&&) ((&&) (Zarith_shim.z_eqb kf1 kf2) (zlist_eqb args1 args2))
         (zopt_eqb r1 r2)
     | _ -> false)
  | EvMsg m1 ->
    (match e2 with
     | EvMsg m2 -> Zarith_shim.z_eqb m1 m2
     | _ -> false)

type transition =
| TrEvent of trace_event
| TrEps
| TrLoop of Zarith_shim.z * node * ((node * transition) * node) list

type graph_edge = (node * transition) * node

type graph = graph_edge list

(** val transition_eqb : transition -> transition -> bool **)

let rec transition_eqb t1 t2 =
  match t1 with
  | TrEvent e1 ->
    (match t2 with
     | TrEvent e2 -> trace_event_eqb e1 e2
     | _ -> false)
  | TrEps -> (match t2 with
              | TrEps -> true
              | _ -> false)
  | TrLoop (sid1, s1, b1) ->
    (match t2 with
     | TrLoop (sid2, s2, b2) ->
       (&&) ((&&) (Zarith_shim.z_eqb sid1 sid2) (Zarith_shim.z_eqb s1 s2))
         (let rec edges_eqb l1 l2 =
            match l1 with
            | [] -> (match l2 with
                     | [] -> true
                     | _ :: _ -> false)
            | p :: r1 ->
              let (p0, v1) = p in
              let (u1, tr1) = p0 in
              (match l2 with
               | [] -> false
               | p1 :: r2 ->
                 let (p2, v2) = p1 in
                 let (u2, tr2) = p2 in
                 (&&)
                   ((&&)
                     ((&&) (Zarith_shim.z_eqb u1 u2) (transition_eqb tr1 tr2))
                     (Zarith_shim.z_eqb v1 v2))
                   (edges_eqb r1 r2))
          in edges_eqb b1 b2)
     | _ -> false)

(** val edge_eqb : graph_edge -> graph_edge -> bool **)

let edge_eqb e1 e2 =
  let (p, v1) = e1 in
  let (u1, tr1) = p in
  let (p0, v2) = e2 in
  let (u2, tr2) = p0 in
  (&&) ((&&) (Zarith_shim.z_eqb u1 u2) (transition_eqb tr1 tr2))
    (Zarith_shim.z_eqb v1 v2)

(** val edge_mem : graph_edge -> graph -> bool **)

let rec edge_mem e = function
| [] -> false
| e' :: rest -> (||) (edge_eqb e e') (edge_mem e rest)

type loops =
| LBase of node * graph
| LOpenLoop of Zarith_shim.z * node * graph * node * graph * loops
| LUnrollLoop of Zarith_shim.z * loops

type scope_kind =
| SkGlobal
| SkFormal of Zarith_shim.z * bool
| SkLocal of Zarith_shim.z
| SkResult of Zarith_shim.z

type trace_record = { tr_start : node; tr_current : loops; tr_next_id : 
                      node; tr_call_declared : bool;
                      tr_globals : Zarith_shim.z list;
                      tr_main_formals : Zarith_shim.z list }

type trace_state =
| TsBottom
| TsGraph of trace_record
| TsTop

(** val graph_eqb : graph -> graph -> bool **)

let rec graph_eqb g1 g2 =
  match g1 with
  | [] -> (match g2 with
           | [] -> true
           | _ :: _ -> false)
  | e1 :: r1 ->
    (match g2 with
     | [] -> false
     | e2 :: r2 -> (&&) (edge_eqb e1 e2) (graph_eqb r1 r2))

(** val loops_eqb : loops -> loops -> bool **)

let rec loops_eqb l1 l2 =
  match l1 with
  | LBase (c1, g1) ->
    (match l2 with
     | LBase (c2, g2) -> (&&) (Zarith_shim.z_eqb c1 c2) (graph_eqb g1 g2)
     | _ -> false)
  | LOpenLoop (sid1, s1, last1, c1, g1, o1) ->
    (match l2 with
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_eqb sid1 sid2) (Zarith_shim.z_eqb s1 s2))
               (graph_eqb last1 last2))
             (Zarith_shim.z_eqb c1 c2))
           (graph_eqb g1 g2))
         (loops_eqb o1 o2)
     | _ -> false)
  | LUnrollLoop (sid1, o1) ->
    (match l2 with
     | LUnrollLoop (sid2, o2) ->
       (&&) (Zarith_shim.z_eqb sid1 sid2) (loops_eqb o1 o2)
     | _ -> false)

(** val trace_record_eqb : trace_record -> trace_record -> bool **)

let trace_record_eqb r1 r2 =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_eqb r1.tr_start r2.tr_start)
            (loops_eqb r1.tr_current r2.tr_current))
          (Zarith_shim.z_eqb r1.tr_next_id r2.tr_next_id))
        (eqb r1.tr_call_declared r2.tr_call_declared))
      (zlist_eqb r1.tr_globals r2.tr_globals))
    (zlist_eqb r1.tr_main_formals r2.tr_main_formals)

(** val trace_state_eqb : trace_state -> trace_state -> bool **)

let trace_state_eqb s1 s2 =
  match s1 with
  | TsBottom -> (match s2 with
                 | TsBottom -> true
                 | _ -> false)
  | TsGraph r1 ->
    (match s2 with
     | TsGraph r2 -> trace_record_eqb r1 r2
     | _ -> false)
  | TsTop -> (match s2 with
              | TsTop -> true
              | _ -> false)

(** val graph_empty : graph **)

let graph_empty =
  []

(** val graph_singleton : node -> transition -> node -> graph **)

let graph_singleton u tr v =
  ((u, tr), v) :: []

(** val graph_is_empty : graph -> bool **)

let graph_is_empty = function
| [] -> true
| _ :: _ -> false

(** val graph_add_edge : node -> transition -> node -> graph -> graph **)

let graph_add_edge u tr v g =
  let e = ((u, tr), v) in if edge_mem e g then g else e :: g

(** val graph_join : graph -> graph -> graph **)

let rec graph_join g1 g2 =
  match g1 with
  | [] -> g2
  | g :: rest ->
    let (p, v) = g in
    let (u, tr) = p in graph_add_edge u tr v (graph_join rest g2)

(** val graph_diff : graph -> graph -> graph **)

let graph_diff g1 g2 =
  filter (fun e -> negb (edge_mem e g2)) g1

(** val graph_is_included : graph -> graph -> bool **)

let graph_is_included g1 g2 =
  forallb (fun e -> edge_mem e g2) g1

(** val graph_succs : node -> graph -> graph_edge list **)

let graph_succs u g =
  filter (fun e -> Zarith_shim.z_eqb (fst (fst e)) u) g

(** val graph_max_node : graph -> node **)

let rec graph_max_node = function
| [] -> Zarith_shim.z_zero
| g0 :: rest ->
  let (p, v) = g0 in
  let (u, _) = p in
  Zarith_shim.z_max u (Zarith_shim.z_max v (graph_max_node rest))

(** val graph_shift : Zarith_shim.z -> graph -> graph **)

let rec graph_shift off = function
| [] -> []
| g0 :: rest ->
  let (p, v) = g0 in
  let (u, tr) = p in
  (((Zarith_shim.z_add u off), tr),
  (Zarith_shim.z_add v off)) :: (graph_shift off rest)

(** val node_mem : node -> node list -> bool **)

let rec node_mem x = function
| [] -> false
| y :: rest -> (||) (Zarith_shim.z_eqb x y) (node_mem x rest)

(** val eps_step_frontier : graph -> node list -> node list **)

let eps_step_frontier g frontier =
  fold_right (fun e acc ->
    let (y, v) = e in
    let (u, y0) = y in
    (match y0 with
     | TrEps ->
       if (&&) (node_mem u frontier) (negb (node_mem v acc))
       then v :: acc
       else acc
     | _ -> acc))
    frontier g

(** val eps_closure_iter : int -> graph -> node list -> node list **)

let rec eps_closure_iter fuel g reached =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> reached)
    (fun fuel' ->
    let next = eps_step_frontier g reached in eps_closure_iter fuel' g next)
    fuel

(** val graph_epsilon_path : node -> node -> graph -> bool **)

let graph_epsilon_path u v g =
  node_mem v (eps_closure_iter (length g) g (u :: []))

(** val all_step_frontier : graph -> node list -> node list **)

let all_step_frontier g frontier =
  fold_right (fun e acc ->
    let (y, v) = e in
    let (u, _) = y in
    if (&&) (node_mem u frontier) (negb (node_mem v acc))
    then v :: acc
    else acc) frontier g

(** val all_closure_iter : int -> graph -> node list -> node list **)

let rec all_closure_iter fuel g reached =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> reached)
    (fun fuel' ->
    let next = all_step_frontier g reached in all_closure_iter fuel' g next)
    fuel

(** val graph_reachable_nodes : node -> graph -> node list **)

let graph_reachable_nodes start g =
  all_closure_iter (length g) g (start :: [])

(** val graph_prune : node -> graph -> graph **)

let graph_prune start g =
  let reach = graph_reachable_nodes start g in
  filter (fun e -> node_mem (fst (fst e)) reach) g

(** val join_path : node -> graph -> node -> node -> (node * graph) * node **)

let join_path nxt g c1 c2 =
  if graph_epsilon_path c1 c2 g
  then ((c2, g), nxt)
  else if graph_epsilon_path c2 c1 g
       then ((c1, g), nxt)
       else let n =
              Zarith_shim.z_max nxt
                (Zarith_shim.z_max
                  (Zarith_shim.z_add (graph_max_node g) Zarith_shim.z_one)
                  (Zarith_shim.z_max (Zarith_shim.z_add c1 Zarith_shim.z_one)
                    (Zarith_shim.z_add c2 Zarith_shim.z_one)))
            in
            let g1 = graph_add_edge c1 TrEps n g in
            let g2 = graph_add_edge c2 TrEps n g1 in
            ((n, g2), (Zarith_shim.z_add n Zarith_shim.z_one))

(** val loops_is_included : loops -> loops -> bool **)

let rec loops_is_included l1 l2 =
  match l1 with
  | LBase (c1, g1) ->
    (match l2 with
     | LBase (c2, g2) ->
       (&&) (graph_is_included g1 g2) (graph_epsilon_path c1 c2 g2)
     | _ -> false)
  | LOpenLoop (sid1, s1, last1, c1, g1, o1) ->
    (match l2 with
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       (&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_eqb sid1 sid2) (Zarith_shim.z_eqb s1 s2))
               (loops_is_included o1 o2))
             (graph_is_included last1 last2))
           (graph_is_included g1 g2))
         (graph_epsilon_path c1 c2 g2)
     | _ -> false)
  | LUnrollLoop (sid1, o1) ->
    (match l2 with
     | LBase (_, _) -> false
     | LOpenLoop (sid2, s2, _, c2, g2, o2) ->
       (&&) ((&&) (Zarith_shim.z_eqb sid1 sid2) (loops_is_included o1 o2))
         (graph_epsilon_path s2 c2 g2)
     | LUnrollLoop (sid2, o2) ->
       (&&) (Zarith_shim.z_eqb sid1 sid2) (loops_is_included o1 o2))

(** val loops_join : node -> loops -> loops -> (loops * node) option **)

let rec loops_join nxt l1 l2 =
  match l1 with
  | LBase (c1, g1) ->
    (match l2 with
     | LBase (c2, g2) ->
       let g = graph_join g1 g2 in
       let (p, nxt') = join_path nxt g c1 c2 in
       let (n, g') = p in Some ((LBase (n, g')), nxt')
     | _ -> None)
  | LOpenLoop (sid1, s1, last1, c1, g1, o1) ->
    (match l2 with
     | LBase (_, _) -> None
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in
               if Zarith_shim.z_eqb s1 s2
               then let last' = graph_join last1 last2 in
                    let g = graph_join g1 g2 in
                    let (p0, nxt2) = join_path nxt1 g c1 c2 in
                    let (c', g') = p0 in
                    Some ((LOpenLoop (sid1, s1, last', c', g', o')), nxt2)
               else let last_u = graph_join last1 last2 in
                    let g_u = graph_join g1 g2 in
                    let m =
                      Zarith_shim.z_max nxt1
                        (Zarith_shim.z_max
                          (Zarith_shim.z_add (graph_max_node last_u)
                            Zarith_shim.z_one)
                          (Zarith_shim.z_max
                            (Zarith_shim.z_add (graph_max_node g_u)
                              Zarith_shim.z_one)
                            (Zarith_shim.z_max
                              (Zarith_shim.z_add (Zarith_shim.z_max s1 s2)
                                Zarith_shim.z_one)
                              (Zarith_shim.z_add (Zarith_shim.z_max c1 c2)
                                Zarith_shim.z_one))))
                    in
                    let c_new = Zarith_shim.z_add m Zarith_shim.z_one in
                    let last' =
                      graph_add_edge m TrEps s1
                        (graph_add_edge s1 TrEps m
                          (graph_add_edge m TrEps s2
                            (graph_add_edge s2 TrEps m last_u)))
                    in
                    let g' =
                      graph_add_edge m TrEps s1
                        (graph_add_edge c1 TrEps c_new
                          (graph_add_edge m TrEps s2
                            (graph_add_edge c2 TrEps c_new g_u)))
                    in
                    Some ((LOpenLoop (sid1, m, last', c_new, g', o')),
                    (Zarith_shim.z_add m (Zarith_shim.z_2p Zarith_shim.z_one)))
             | None -> None)
     | LUnrollLoop (sid2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in
               let (p0, nxt2) = join_path nxt1 g1 c1 s1 in
               let (c', g') = p0 in
               Some ((LOpenLoop (sid1, s1, last1, c', g', o')), nxt2)
             | None -> None))
  | LUnrollLoop (sid1, o1) ->
    (match l2 with
     | LBase (_, _) -> None
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in
               let (p0, nxt2) = join_path nxt1 g2 s2 c2 in
               let (c', g') = p0 in
               Some ((LOpenLoop (sid2, s2, last2, c', g', o')), nxt2)
             | None -> None)
     | LUnrollLoop (sid2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in Some ((LUnrollLoop (sid1, o')), nxt1)
             | None -> None))

(** val loops_map_base :
    ((node * graph) -> (node * graph) * node) -> loops -> loops * node **)

let rec loops_map_base f = function
| LBase (c, g) ->
  let (p, nxt) = f (c, g) in let (c', g') = p in ((LBase (c', g')), nxt)
| LOpenLoop (sid, s, last, c, g, outer) ->
  let (p, nxt) = f (c, g) in
  let (c', g') = p in ((LOpenLoop (sid, s, last, c', g', outer)), nxt)
| LUnrollLoop (sid, outer) ->
  let (outer', nxt) = loops_map_base f outer in
  ((LUnrollLoop (sid, outer')), nxt)

(** val loops_get_current : loops -> node * graph **)

let rec loops_get_current = function
| LBase (c, g) -> (c, g)
| LOpenLoop (_, _, _, c, g, _) -> (c, g)
| LUnrollLoop (_, outer) -> loops_get_current outer

(** val loops_add_trans : node -> transition -> loops -> loops * node **)

let loops_add_trans nxt t ls =
  loops_map_base (fun pat ->
    let (c, g) = pat in
    let n =
      Zarith_shim.z_max nxt
        (Zarith_shim.z_max
          (Zarith_shim.z_add (graph_max_node g) Zarith_shim.z_one)
          (Zarith_shim.z_add c Zarith_shim.z_one))
    in
    ((n, (graph_add_edge c t n g)), (Zarith_shim.z_add n Zarith_shim.z_one)))
    ls

(** val loops_append_subgraph :
    node -> node -> node -> graph -> loops -> loops * node **)

let loops_append_subgraph nxt s_sub c_sub sub ls =
  if (&&) (graph_is_empty sub) (Zarith_shim.z_eqb s_sub c_sub)
  then (ls, nxt)
  else loops_map_base (fun pat ->
         let (c, g) = pat in
         let off =
           Zarith_shim.z_add
             (Zarith_shim.z_sub
               (Zarith_shim.z_max nxt
                 (Zarith_shim.z_max
                   (Zarith_shim.z_add (graph_max_node g) Zarith_shim.z_one)
                   (Zarith_shim.z_add c Zarith_shim.z_one)))
               (Zarith_shim.z_min Zarith_shim.z_zero
                 (Zarith_shim.z_min s_sub c_sub)))
             Zarith_shim.z_one
         in
         let shifted = graph_shift off sub in
         let g1 = graph_join g shifted in
         let g2 = graph_add_edge c TrEps (Zarith_shim.z_add s_sub off) g1 in
         let nxt' =
           Zarith_shim.z_max
             (Zarith_shim.z_add (graph_max_node g2) Zarith_shim.z_one)
             (Zarith_shim.z_add (Zarith_shim.z_add c_sub off)
               Zarith_shim.z_one)
         in
         (((Zarith_shim.z_add c_sub off), g2), nxt')) ls

(** val list_splits : 'a1 list -> ('a1 list * 'a1 list) list **)

let rec list_splits = function
| [] -> ([], []) :: []
| x :: xs ->
  ([],
    (x :: xs)) :: (map (fun pat -> let (l1, l2) = pat in ((x :: l1), l2))
                    (list_splits xs))

(** val trace_accept_graph :
    int -> graph -> node -> node -> concrete_trace -> bool **)

let rec trace_accept_graph fuel g u v tr =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ ->
    match tr with
    | [] -> Zarith_shim.z_eqb u v
    | _ :: _ -> false)
    (fun fuel' ->
    let base = match tr with
               | [] -> Zarith_shim.z_eqb u v
               | _ :: _ -> false in
    if base
    then true
    else existsb (fun e ->
           let (y, dst) = e in
           let (src, y0) = y in
           (match y0 with
            | TrEvent ev ->
              (match tr with
               | [] -> false
               | ev' :: rest ->
                 (&&)
                   ((&&) (Zarith_shim.z_eqb src u) (trace_event_eqb ev ev'))
                   (trace_accept_graph fuel' g dst v rest))
            | TrEps ->
              (&&) (Zarith_shim.z_eqb src u)
                (trace_accept_graph fuel' g dst v tr)
            | TrLoop (_, s, body) ->
              (&&) (Zarith_shim.z_eqb src u)
                (existsb (fun pat ->
                  let (tr1, tr2) = pat in
                  (&&) (trace_accept_graph fuel' body s s tr1)
                    (trace_accept_graph fuel' g dst v tr2))
                  (list_splits tr))))
           g)
    fuel

(** val trace_accept_loops :
    int -> node -> loops -> concrete_trace -> bool **)

let rec trace_accept_loops fuel start ls tr =
  match ls with
  | LBase (c, g) -> trace_accept_graph fuel g start c tr
  | LOpenLoop (_, s, last, c, g, outer) ->
    existsb (fun pat ->
      let (tr_out, tr_in) = pat in
      (&&) (trace_accept_loops fuel start outer tr_out)
        (existsb (fun pat0 ->
          let (tr_loop, tr_cur) = pat0 in
          (&&) (trace_accept_graph fuel last s s tr_loop)
            (trace_accept_graph fuel g s c tr_cur))
          (list_splits tr_in)))
      (list_splits tr)
  | LUnrollLoop (_, outer) -> trace_accept_loops fuel start outer tr

(** val trace_accept_state : int -> trace_state -> concrete_trace -> bool **)

let trace_accept_state fuel st tr =
  match st with
  | TsBottom -> false
  | TsGraph r -> trace_accept_loops fuel r.tr_start r.tr_current tr
  | TsTop -> true

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type base_set0 = base_set

(** val traces_bottom : trace_state **)

let traces_bottom =
  TsBottom

(** val traces_top : trace_state **)

let traces_top =
  TsTop

(** val traces_empty : trace_state **)

let traces_empty =
  TsGraph { tr_start = node_start; tr_current = (LBase (node_start,
    graph_empty)); tr_next_id = Zarith_shim.z_one; tr_call_declared = false;
    tr_globals = []; tr_main_formals = [] }

(** val is_declared_call : trace_state -> bool **)

let is_declared_call = function
| TsGraph r -> r.tr_call_declared
| _ -> false

(** val traces_is_included : trace_state -> trace_state -> bool **)

let traces_is_included s1 s2 =
  match s1 with
  | TsBottom -> true
  | TsGraph r1 ->
    (match s2 with
     | TsBottom -> false
     | TsGraph r2 ->
       (&&) (Zarith_shim.z_eqb r1.tr_start r2.tr_start)
         (loops_is_included r1.tr_current r2.tr_current)
     | TsTop -> true)
  | TsTop -> (match s2 with
              | TsTop -> true
              | _ -> false)

(** val traces_join : trace_state -> trace_state -> trace_state **)

let traces_join s1 s2 =
  match s1 with
  | TsBottom -> s2
  | TsGraph r1 ->
    (match s2 with
     | TsBottom -> s1
     | TsGraph r2 ->
       if traces_is_included s1 s2
       then s2
       else if traces_is_included s2 s1
            then s1
            else if negb (Zarith_shim.z_eqb r1.tr_start r2.tr_start)
                 then TsTop
                 else if negb (eqb r1.tr_call_declared r2.tr_call_declared)
                      then TsTop
                      else let nxt =
                             Zarith_shim.z_max r1.tr_next_id r2.tr_next_id
                           in
                           (match loops_join nxt r1.tr_current r2.tr_current with
                            | Some p ->
                              let (l', nxt') = p in
                              TsGraph { tr_start = r1.tr_start; tr_current =
                              l'; tr_next_id = nxt'; tr_call_declared =
                              r1.tr_call_declared; tr_globals = r1.tr_globals;
                              tr_main_formals = r1.tr_main_formals }
                            | None -> TsTop)
     | TsTop -> TsTop)
  | TsTop -> (match s2 with
              | TsBottom -> s1
              | _ -> TsTop)

(** val add_loop_to_record :
    Zarith_shim.z -> trace_record -> loops -> trace_record **)

let add_loop_to_record sid r base_loops =
  let s = Zarith_shim.z_max r.tr_next_id Zarith_shim.z_one in
  let l' = LOpenLoop (sid, s, graph_empty, s, graph_empty, base_loops) in
  { tr_start = r.tr_start; tr_current = l'; tr_next_id =
  (Zarith_shim.z_add s Zarith_shim.z_one); tr_call_declared =
  r.tr_call_declared; tr_globals = r.tr_globals; tr_main_formals =
  r.tr_main_formals }

(** val traces_widen :
    bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let traces_widen unroll_mode sid s1 s2 =
  let s = traces_join s1 s2 in
  if negb unroll_mode
  then s
  else (match s with
        | TsGraph r ->
          (match r.tr_current with
           | LBase (_, _) -> TsTop
           | LOpenLoop (sid', _, _, _, _, _) ->
             if Zarith_shim.z_eqb sid sid' then TsGraph r else TsTop
           | LUnrollLoop (sid', outer) ->
             if Zarith_shim.z_eqb sid sid'
             then TsGraph (add_loop_to_record sid r outer)
             else TsTop)
        | x -> x)

(** val traces_narrow : trace_state -> trace_state -> trace_state **)

let traces_narrow s1 s2 =
  match s1 with
  | TsBottom -> TsBottom
  | TsGraph _ ->
    (match s2 with
     | TsBottom -> TsBottom
     | TsGraph _ -> if traces_is_included s2 s1 then s2 else s1
     | TsTop -> s1)
  | TsTop -> (match s2 with
              | TsBottom -> TsBottom
              | _ -> s2)

(** val traces_add_trans : transition -> trace_state -> trace_state **)

let traces_add_trans t = function
| TsGraph r ->
  if r.tr_call_declared
  then TsGraph r
  else let (l', nxt') = loops_add_trans r.tr_next_id t r.tr_current in
       TsGraph { tr_start = r.tr_start; tr_current = l'; tr_next_id = nxt';
       tr_call_declared = false; tr_globals = r.tr_globals; tr_main_formals =
       r.tr_main_formals }
| x -> x

(** val traces_add_event : trace_event -> trace_state -> trace_state **)

let traces_add_event ev s =
  traces_add_trans (TrEvent ev) s

(** val traces_assign :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    trace_state -> trace_state **)

let traces_assign ki lv ty e s =
  traces_add_event (EvAssign (ki, lv, ty, e)) s

(** val traces_assume :
    Zarith_shim.z -> Zarith_shim.z -> bool -> trace_state -> trace_state **)

let traces_assume sid e pos s =
  traces_add_event (EvAssume (sid, e, pos)) s

(** val traces_enter_scope :
    scope_kind -> Zarith_shim.z list -> trace_state -> trace_state **)

let traces_enter_scope kind vars = function
| TsGraph r ->
  (match kind with
   | SkGlobal ->
     TsGraph { tr_start = r.tr_start; tr_current = r.tr_current; tr_next_id =
       r.tr_next_id; tr_call_declared = r.tr_call_declared; tr_globals =
       (app vars r.tr_globals); tr_main_formals = r.tr_main_formals }
   | SkFormal (_, is_main) ->
     if is_main
     then TsGraph { tr_start = r.tr_start; tr_current = r.tr_current;
            tr_next_id = r.tr_next_id; tr_call_declared = r.tr_call_declared;
            tr_globals = r.tr_globals; tr_main_formals =
            (app vars r.tr_main_formals) }
     else TsGraph r
   | SkLocal kf -> traces_add_event (EvEnterScope (kf, vars)) (TsGraph r)
   | SkResult kf -> traces_add_event (EvEnterScope (kf, vars)) (TsGraph r))
| x -> x

(** val traces_leave_scope :
    Zarith_shim.z -> Zarith_shim.z list -> trace_state -> trace_state **)

let traces_leave_scope kf vars s =
  traces_add_event (EvLeaveScope (kf, vars)) s

(** val traces_logic_assign : trace_state -> trace_state **)

let traces_logic_assign s =
  traces_add_event (EvMsg msg_logic_assign) s

(** val traces_init_var : trace_state -> trace_state **)

let traces_init_var s =
  traces_add_event (EvMsg msg_init_var) s

(** val traces_init_var_type : trace_state -> trace_state **)

let traces_init_var_type s =
  traces_add_event (EvMsg msg_init_var_type) s

(** val traces_builtin : trace_state -> trace_state **)

let traces_builtin s =
  traces_add_event (EvMsg msg_builtin) s

(** val traces_spec : trace_state -> trace_state **)

let traces_spec s =
  traces_add_event (EvMsg msg_spec) s

type call_arg = (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z

(** val fold_arg_assigns :
    Zarith_shim.z -> call_arg list -> trace_state -> trace_state **)

let rec fold_arg_assigns ki args s =
  match args with
  | [] -> s
  | c :: rest ->
    let (p, ex) = c in
    let (f, ty) = p in fold_arg_assigns ki rest (traces_assign ki f ty ex s)

(** val set_call_declared : bool -> trace_state -> trace_state **)

let set_call_declared flag = function
| TsGraph r ->
  TsGraph { tr_start = r.tr_start; tr_current = r.tr_current; tr_next_id =
    r.tr_next_id; tr_call_declared = flag; tr_globals = r.tr_globals;
    tr_main_formals = r.tr_main_formals }
| x -> x

(** val traces_start_call :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let traces_start_call is_def kf ki args ret _ s =
  if is_def
  then let s1 = traces_add_event (EvMsg msg_start_call) s in
       let formals =
         map (fun pat -> let (y, _) = pat in let (f, _) = y in f) args
       in
       let s2 = traces_add_event (EvEnterScope (kf, formals)) s1 in
       fold_arg_assigns ki args s2
  else let s1 =
         match ret with
         | Some v -> traces_add_event (EvEnterScope (kf, (v :: []))) s
         | None -> s
       in
       let exps = map (fun pat -> let (_, ex) = pat in ex) args in
       let s2 = traces_add_event (EvCallDeclared (kf, exps, ret)) s1 in
       set_call_declared true s2

(** val traces_finalize_call :
    Zarith_shim.z -> bool -> trace_state -> trace_state -> trace_state **)

let traces_finalize_call _ _ _ = function
| TsGraph r ->
  if r.tr_call_declared
  then set_call_declared false (TsGraph r)
  else traces_add_event (EvMsg msg_finalize_call) (TsGraph r)
| x -> x

(** val traces_enter_loop :
    bool -> Zarith_shim.z -> trace_state -> trace_state **)

let traces_enter_loop unroll_mode sid s =
  match traces_add_event (EvMsg msg_enter_loop) s with
  | TsGraph r ->
    if unroll_mode
    then TsGraph { tr_start = r.tr_start; tr_current = (LUnrollLoop (sid,
           r.tr_current)); tr_next_id = r.tr_next_id; tr_call_declared =
           r.tr_call_declared; tr_globals = r.tr_globals; tr_main_formals =
           r.tr_main_formals }
    else TsGraph (add_loop_to_record sid r r.tr_current)
  | x -> x

(** val traces_incr_loop_counter :
    Zarith_shim.z -> trace_state -> trace_state **)

let traces_incr_loop_counter sid = function
| TsGraph r ->
  (match r.tr_current with
   | LBase (_, _) -> TsTop
   | LOpenLoop (sid', s_node, last, c, g, outer) ->
     if negb (Zarith_shim.z_eqb sid sid')
     then TsTop
     else let g_closed = graph_add_edge c TrEps s_node g in
          let last' = graph_join last g_closed in
          let l' = LOpenLoop (sid', s_node, last', s_node, graph_empty, outer)
          in
          TsGraph { tr_start = r.tr_start; tr_current = l'; tr_next_id =
          r.tr_next_id; tr_call_declared = r.tr_call_declared; tr_globals =
          r.tr_globals; tr_main_formals = r.tr_main_formals }
   | LUnrollLoop (_, _) -> TsGraph r)
| x -> x

(** val traces_leave_loop : Zarith_shim.z -> trace_state -> trace_state **)

let traces_leave_loop sid = function
| TsGraph r ->
  (match r.tr_current with
   | LBase (_, _) -> TsTop
   | LOpenLoop (sid', s_node, last, c, g, outer) ->
     if negb (Zarith_shim.z_eqb sid sid')
     then TsTop
     else let (l1, nxt1) =
            if graph_is_empty last
            then (outer, r.tr_next_id)
            else loops_add_trans r.tr_next_id (TrLoop (sid', s_node, last))
                   outer
          in
          let (l2, nxt2) = loops_append_subgraph nxt1 s_node c g l1 in
          let closed = TsGraph { tr_start = r.tr_start; tr_current = l2;
            tr_next_id = nxt2; tr_call_declared = r.tr_call_declared;
            tr_globals = r.tr_globals; tr_main_formals = r.tr_main_formals }
          in
          traces_add_event (EvMsg msg_leave_loop) closed
   | LUnrollLoop (sid', outer) ->
     if negb (Zarith_shim.z_eqb sid sid')
     then TsTop
     else let popped = TsGraph { tr_start = r.tr_start; tr_current = outer;
            tr_next_id = r.tr_next_id; tr_call_declared = r.tr_call_declared;
            tr_globals = r.tr_globals; tr_main_formals = r.tr_main_formals }
          in
          traces_add_event (EvMsg msg_leave_loop) popped)
| x -> x

(** val traces_relate : base_set0 -> trace_state -> base_set0 **)

let traces_relate _ _ =
  BSFin []

(** val traces_filter : base_set0 -> trace_state -> trace_state **)

let traces_filter _ s =
  s

(** val traces_reuse :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let traces_reuse _ current_input previous_output =
  match current_input with
  | TsGraph _ ->
    (match previous_output with
     | TsGraph _ -> previous_output
     | x -> x)
  | x -> x

(** val traces_overwrite :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let traces_overwrite _ on_state _ =
  on_state

(** val graph_epsilon_path_upstream_aux :
    int -> node -> node -> graph -> bool **)

let rec graph_epsilon_path_upstream_aux fuel u v g =
  if Zarith_shim.z_eqb u v
  then true
  else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> false)
          (fun fuel' ->
          if Zarith_shim.z_leb u v
          then existsb (fun e ->
                 let (y, dst) = e in
                 let (src, y0) = y in
                 (match y0 with
                  | TrEvent ev ->
                    (match ev with
                     | EvMsg _ ->
                       (&&) (Zarith_shim.z_eqb src u)
                         (graph_epsilon_path_upstream_aux fuel' dst v g)
                     | _ -> false)
                  | TrEps ->
                    (&&) (Zarith_shim.z_eqb src u)
                      (graph_epsilon_path_upstream_aux fuel' dst v g)
                  | TrLoop (_, _, _) -> false))
                 g
          else false)
          fuel)

(** val graph_epsilon_path_upstream : node -> node -> graph -> bool **)

let graph_epsilon_path_upstream u v g =
  graph_epsilon_path_upstream_aux (Stdlib.succ (length g)) u v g

(** val loops_is_included_upstream : loops -> loops -> bool **)

let rec loops_is_included_upstream l1 l2 =
  match l1 with
  | LBase (c1, _) ->
    (match l2 with
     | LBase (c2, g2) -> graph_epsilon_path_upstream c1 c2 g2
     | _ -> false)
  | LOpenLoop (sid1, s1, last1, c1, g1, o1) ->
    (match l2 with
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       let g2' = graph_join last2 g2 in
       (&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&) (Zarith_shim.z_eqb sid1 sid2) (Zarith_shim.z_eqb s1 s2))
               (loops_is_included_upstream o1 o2))
             (graph_is_included last1 last2))
           (graph_is_included g1 g2'))
         (graph_epsilon_path_upstream c1 c2 g2')
     | _ -> false)
  | LUnrollLoop (sid1, o1) ->
    (match l2 with
     | LBase (_, _) -> false
     | LOpenLoop (sid2, _, _, _, _, o2) ->
       (&&) (Zarith_shim.z_eqb sid1 sid2) (loops_is_included_upstream o1 o2)
     | LUnrollLoop (sid2, o2) ->
       (&&) (Zarith_shim.z_eqb sid1 sid2) (loops_is_included_upstream o1 o2))

(** val traces_top_sentinel_loops : loops **)

let traces_top_sentinel_loops =
  LBase (node_dumb, graph_empty)

(** val loops_of_state_upstream : trace_state -> node * loops **)

let loops_of_state_upstream = function
| TsBottom -> (node_dumb, traces_top_sentinel_loops)
| TsGraph r -> (r.tr_start, r.tr_current)
| TsTop -> (node_start, traces_top_sentinel_loops)

(** val traces_is_included_upstream : trace_state -> trace_state -> bool **)

let traces_is_included_upstream s1 s2 =
  match s1 with
  | TsBottom -> true
  | _ ->
    (match s2 with
     | TsBottom -> false
     | _ ->
       let (st1, l1) = loops_of_state_upstream s1 in
       let (st2, l2) = loops_of_state_upstream s2 in
       (&&) (Zarith_shim.z_eqb st1 st2) (loops_is_included_upstream l1 l2))

(** val loops_join_upstream :
    node -> loops -> loops -> (loops * node) option **)

let rec loops_join_upstream nxt l1 l2 =
  match l1 with
  | LBase (c1, g1) ->
    (match l2 with
     | LBase (c2, g2) ->
       let g = graph_join g1 g2 in
       let (p, nxt') = join_path nxt g c1 c2 in
       let (n, g') = p in Some ((LBase (n, g')), nxt')
     | _ -> None)
  | LOpenLoop (sid1, s1, last1, c1, g1, o1) ->
    (match l2 with
     | LBase (_, _) -> None
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else if negb (Zarith_shim.z_eqb s1 s2)
            then (match loops_join_upstream nxt o1 o2 with
                  | Some p ->
                    let (o', nxt1) = p in
                    Some ((LOpenLoop (sid1, s1, last1, c1, g1, o')), nxt1)
                  | None -> None)
            else (match loops_join_upstream nxt o1 o2 with
                  | Some p ->
                    let (o', nxt1) = p in
                    let last' = graph_join last1 last2 in
                    let g = graph_join g1 g2 in
                    let (p0, nxt2) = join_path nxt1 g c1 c2 in
                    let (c', g') = p0 in
                    Some ((LOpenLoop (sid1, s1, last', c', g', o')), nxt2)
                  | None -> None)
     | LUnrollLoop (sid2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join_upstream nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in
               Some ((LOpenLoop (sid1, s1, last1, c1, g1, o')), nxt1)
             | None -> None))
  | LUnrollLoop (sid1, o1) ->
    (match l2 with
     | LBase (_, _) -> None
     | LOpenLoop (sid2, s2, last2, c2, g2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join_upstream nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in
               Some ((LOpenLoop (sid2, s2, last2, c2, g2, o')), nxt1)
             | None -> None)
     | LUnrollLoop (sid2, o2) ->
       if negb (Zarith_shim.z_eqb sid1 sid2)
       then None
       else (match loops_join_upstream nxt o1 o2 with
             | Some p ->
               let (o', nxt1) = p in Some ((LUnrollLoop (sid1, o')), nxt1)
             | None -> None))

(** val traces_join_upstream :
    trace_state -> trace_state -> trace_state option **)

let traces_join_upstream s1 s2 =
  match s1 with
  | TsBottom -> Some s2
  | TsGraph r1 ->
    (match s2 with
     | TsBottom -> Some s1
     | TsGraph r2 ->
       if negb (eqb r1.tr_call_declared r2.tr_call_declared)
       then None
       else if traces_is_included_upstream s1 s2
            then Some s2
            else if traces_is_included_upstream s2 s1
                 then Some s1
                 else if (||)
                           ((||)
                             (negb
                               (Zarith_shim.z_eqb r1.tr_start r2.tr_start))
                             (negb (zlist_eqb r1.tr_globals r2.tr_globals)))
                           (negb
                             (zlist_eqb r1.tr_main_formals r2.tr_main_formals))
                      then None
                      else let nxt =
                             Zarith_shim.z_max r1.tr_next_id r2.tr_next_id
                           in
                           (match loops_join_upstream nxt r1.tr_current
                                    r2.tr_current with
                            | Some p ->
                              let (l', nxt') = p in
                              Some (TsGraph { tr_start = r1.tr_start;
                              tr_current = l'; tr_next_id = nxt';
                              tr_call_declared = r1.tr_call_declared;
                              tr_globals = r1.tr_globals; tr_main_formals =
                              r1.tr_main_formals })
                            | None -> Some TsTop)
     | TsTop -> Some TsTop)
  | TsTop -> (match s2 with
              | TsBottom -> Some s1
              | _ -> Some TsTop)

(** val traces_widen_upstream :
    bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state option **)

let traces_widen_upstream unroll_mode sid _ s2 =
  if negb unroll_mode
  then Some s2
  else (match s2 with
        | TsBottom -> Some TsBottom
        | TsGraph r ->
          (match r.tr_current with
           | LBase (_, _) -> None
           | LOpenLoop (sid', _, _, _, _, _) ->
             if Zarith_shim.z_eqb sid sid' then Some (TsGraph r) else None
           | LUnrollLoop (sid', outer) ->
             if Zarith_shim.z_eqb sid sid'
             then Some (TsGraph (add_loop_to_record sid r outer))
             else None)
        | TsTop -> None)

(** val traces_narrow_upstream : trace_state -> trace_state -> trace_state **)

let traces_narrow_upstream _ s2 =
  s2

(** val traces_incr_loop_counter_upstream :
    trace_state -> trace_state option **)

let traces_incr_loop_counter_upstream = function
| TsBottom -> Some TsBottom
| TsGraph r ->
  (match r.tr_current with
   | LBase (_, _) -> None
   | LOpenLoop (sid', s_node, last, _, g, outer) ->
     let last' = graph_join last g in
     let l' = LOpenLoop (sid', s_node, last', s_node, graph_empty, outer) in
     Some (TsGraph { tr_start = r.tr_start; tr_current = l'; tr_next_id =
     r.tr_next_id; tr_call_declared = r.tr_call_declared; tr_globals =
     r.tr_globals; tr_main_formals = r.tr_main_formals })
   | LUnrollLoop (_, _) -> Some (TsGraph r))
| TsTop -> None

(** val has_edge_to : node -> graph -> bool **)

let has_edge_to target g =
  existsb (fun e -> Zarith_shim.z_eqb (snd e) target) g

(** val traces_leave_loop_upstream :
    Zarith_shim.z -> trace_state -> trace_state option **)

let traces_leave_loop_upstream sid = function
| TsBottom -> Some TsBottom
| TsGraph r ->
  (match r.tr_current with
   | LBase (_, _) -> None
   | LOpenLoop (sid', s_node, last, c, g, outer) ->
     if negb (Zarith_shim.z_eqb sid sid')
     then None
     else if (&&) (Zarith_shim.z_eqb c s_node) (negb (has_edge_to s_node g))
          then None
          else let (l1, nxt1) =
                 if graph_is_empty last
                 then (outer, r.tr_next_id)
                 else loops_add_trans r.tr_next_id (TrLoop (sid', s_node,
                        last)) outer
               in
               let (l2, nxt2) = loops_append_subgraph nxt1 s_node c g l1 in
               let closed = TsGraph { tr_start = r.tr_start; tr_current = l2;
                 tr_next_id = nxt2; tr_call_declared = r.tr_call_declared;
                 tr_globals = r.tr_globals; tr_main_formals =
                 r.tr_main_formals }
               in
               Some (traces_add_event (EvMsg msg_leave_loop) closed)
   | LUnrollLoop (_, outer) ->
     Some (TsGraph { tr_start = r.tr_start; tr_current = outer; tr_next_id =
       r.tr_next_id; tr_call_declared = r.tr_call_declared; tr_globals =
       r.tr_globals; tr_main_formals = r.tr_main_formals }))
| TsTop -> None

(** val traces_enter_loop_upstream :
    bool -> Zarith_shim.z -> trace_state -> trace_state **)

let traces_enter_loop_upstream unroll_mode sid s = match s with
| TsBottom -> TsBottom
| TsGraph _ -> traces_enter_loop unroll_mode sid s
| TsTop ->
  let r_sent = { tr_start = node_start; tr_current =
    traces_top_sentinel_loops; tr_next_id = Zarith_shim.z_one;
    tr_call_declared = false; tr_globals = []; tr_main_formals = [] }
  in
  if unroll_mode
  then TsGraph { tr_start = node_start; tr_current = (LUnrollLoop (sid,
         traces_top_sentinel_loops)); tr_next_id = Zarith_shim.z_one;
         tr_call_declared = false; tr_globals = []; tr_main_formals = [] }
  else TsGraph (add_loop_to_record sid r_sent traces_top_sentinel_loops)

(** val traces_reuse_upstream :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let traces_reuse_upstream _ _ prev_out =
  prev_out

(** val transition_loop_depth : transition -> int **)

let rec transition_loop_depth = function
| TrLoop (_, _, body) ->
  Stdlib.succ
    (let rec graph_depth = function
     | [] -> 0
     | p :: rest ->
       let (p0, _) = p in
       let (_, tr) = p0 in
       Nat.max (transition_loop_depth tr) (graph_depth rest)
     in graph_depth body)
| _ -> 0

(** val graph_loop_depth : graph -> int **)

let rec graph_loop_depth = function
| [] -> 0
| g0 :: rest ->
  let (p, _) = g0 in
  let (_, tr) = p in
  Nat.max (transition_loop_depth tr) (graph_loop_depth rest)

(** val loops_loop_depth : loops -> int **)

let rec loops_loop_depth = function
| LBase (_, g) -> graph_loop_depth g
| LOpenLoop (_, _, last, _, g, outer) ->
  Nat.max (Nat.max (graph_loop_depth last) (graph_loop_depth g))
    (loops_loop_depth outer)
| LUnrollLoop (_, outer) -> loops_loop_depth outer

(** val state_loop_depth : trace_state -> int **)

let state_loop_depth = function
| TsGraph r -> loops_loop_depth r.tr_current
| _ -> 0

(** val traces_widen_bounded :
    int -> bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let traces_widen_bounded max_depth unroll_mode sid s1 s2 =
  let s = traces_widen unroll_mode sid s1 s2 in
  if Nat.ltb max_depth (state_loop_depth s) then TsTop else s

(** val traces_widen_unify_upstream :
    Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let traces_widen_unify_upstream sid _ s2 = match s2 with
| TsGraph r ->
  (match r.tr_current with
   | LOpenLoop (sid', s_node, last, c, g, outer) ->
     if Zarith_shim.z_eqb sid sid'
     then let nested =
            graph_add_edge s_node (TrLoop (sid', s_node, last))
              (Zarith_shim.z_add s_node Zarith_shim.z_one) last
          in
          TsGraph { tr_start = r.tr_start; tr_current = (LOpenLoop (sid',
          s_node, nested, c, g, outer)); tr_next_id = r.tr_next_id;
          tr_call_declared = r.tr_call_declared; tr_globals = r.tr_globals;
          tr_main_formals = r.tr_main_formals }
     else s2
   | _ -> s2)
| _ -> s2

(** val traces_start_call_safe :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let traces_start_call_safe is_def kf ki args ret use_spec_fallback s =
  if (&&) is_def (negb use_spec_fallback)
  then let s1 = traces_add_event (EvMsg msg_start_call) s in
       let s2 = fold_arg_assigns ki args s1 in
       let formals =
         map (fun pat -> let (y, _) = pat in let (f, _) = y in f) args
       in
       traces_add_event (EvEnterScope (kf, formals)) s2
  else traces_start_call false kf ki args ret true s

(** val traces_start_call_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let traces_start_call_upstream is_def kf ki args ret _ s =
  traces_start_call is_def kf ki args ret false s

type post_analysis_result =
| PaOk of graph
| PaSkipped
| PaFatalCrash

(** val traces_post_analysis : bool -> trace_state -> post_analysis_result **)

let traces_post_analysis want_export s =
  if negb want_export
  then PaSkipped
  else (match s with
        | TsGraph r ->
          (match r.tr_current with
           | LBase (_, g) -> PaOk g
           | _ -> PaSkipped)
        | _ -> PaSkipped)

(** val traces_post_analysis_upstream :
    bool -> trace_state -> post_analysis_result **)

let traces_post_analysis_upstream want_export s =
  if negb want_export
  then PaSkipped
  else (match s with
        | TsGraph r ->
          (match r.tr_current with
           | LBase (_, g) -> PaOk g
           | _ -> PaFatalCrash)
        | _ -> PaFatalCrash)

(** val traces_assume_opt :
    Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state ->
    trace_state **)

let traces_assume_opt osid e pos s =
  match osid with
  | Some sid -> traces_assume sid e pos s
  | None -> traces_assume (Zarith_shim.z_opp Zarith_shim.z_one) e pos s

(** val traces_assume_upstream :
    Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state ->
    trace_state option **)

let traces_assume_upstream osid e pos s =
  match osid with
  | Some sid -> Some (traces_assume sid e pos s)
  | None -> None

(** val traces_overwrite_join :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let traces_overwrite_join _ =
  traces_join

(** val traces_overwrite_upstream :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let traces_overwrite_upstream _ on_state _ =
  on_state

(** val api_node_start : node **)

let api_node_start =
  node_start

(** val api_node_dumb : node **)

let api_node_dumb =
  node_dumb

(** val api_msg_join : Zarith_shim.z **)

let api_msg_join =
  msg_join

(** val api_msg_enter_loop : Zarith_shim.z **)

let api_msg_enter_loop =
  msg_enter_loop

(** val api_msg_leave_loop : Zarith_shim.z **)

let api_msg_leave_loop =
  msg_leave_loop

(** val api_msg_start_call : Zarith_shim.z **)

let api_msg_start_call =
  msg_start_call

(** val api_msg_finalize_call : Zarith_shim.z **)

let api_msg_finalize_call =
  msg_finalize_call

(** val api_msg_init_var : Zarith_shim.z **)

let api_msg_init_var =
  msg_init_var

(** val api_msg_init_var_type : Zarith_shim.z **)

let api_msg_init_var_type =
  msg_init_var_type

(** val api_msg_logic_assign : Zarith_shim.z **)

let api_msg_logic_assign =
  msg_logic_assign

(** val api_msg_builtin : Zarith_shim.z **)

let api_msg_builtin =
  msg_builtin

(** val api_msg_spec : Zarith_shim.z **)

let api_msg_spec =
  msg_spec

(** val api_ev_assign :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    trace_event **)

let api_ev_assign ki lv ty e =
  EvAssign (ki, lv, ty, e)

(** val api_ev_assume :
    Zarith_shim.z -> Zarith_shim.z -> bool -> trace_event **)

let api_ev_assume sid e pos =
  EvAssume (sid, e, pos)

(** val api_ev_enter_scope :
    Zarith_shim.z -> Zarith_shim.z list -> trace_event **)

let api_ev_enter_scope kf vars =
  EvEnterScope (kf, vars)

(** val api_ev_leave_scope :
    Zarith_shim.z -> Zarith_shim.z list -> trace_event **)

let api_ev_leave_scope kf vars =
  EvLeaveScope (kf, vars)

(** val api_ev_call_declared :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option -> trace_event **)

let api_ev_call_declared kf args ret =
  EvCallDeclared (kf, args, ret)

(** val api_ev_msg : Zarith_shim.z -> trace_event **)

let api_ev_msg m =
  EvMsg m

(** val api_sk_global : scope_kind **)

let api_sk_global =
  SkGlobal

(** val api_sk_formal : Zarith_shim.z -> bool -> scope_kind **)

let api_sk_formal kf is_main =
  SkFormal (kf, is_main)

(** val api_sk_local : Zarith_shim.z -> scope_kind **)

let api_sk_local kf =
  SkLocal kf

(** val api_sk_result : Zarith_shim.z -> scope_kind **)

let api_sk_result kf =
  SkResult kf

(** val api_tr_event : trace_event -> transition **)

let api_tr_event ev =
  TrEvent ev

(** val api_tr_eps : transition **)

let api_tr_eps =
  TrEps

(** val api_tr_loop : Zarith_shim.z -> node -> graph -> transition **)

let api_tr_loop sid s body =
  TrLoop (sid, s, body)

(** val api_lbase : node -> graph -> loops **)

let api_lbase c g =
  LBase (c, g)

(** val api_lopen_loop :
    Zarith_shim.z -> node -> graph -> node -> graph -> loops -> loops **)

let api_lopen_loop sid s last c g outer =
  LOpenLoop (sid, s, last, c, g, outer)

(** val api_lunroll_loop : Zarith_shim.z -> loops -> loops **)

let api_lunroll_loop sid outer =
  LUnrollLoop (sid, outer)

(** val api_mk_graph_state :
    node -> loops -> node -> bool -> Zarith_shim.z list -> Zarith_shim.z list
    -> trace_state **)

let api_mk_graph_state start ls nxt call_decl globs formals =
  TsGraph { tr_start = start; tr_current = ls; tr_next_id = nxt;
    tr_call_declared = call_decl; tr_globals = globs; tr_main_formals =
    formals }

(** val api_event_eqb : trace_event -> trace_event -> bool **)

let api_event_eqb =
  trace_event_eqb

(** val api_transition_eqb : transition -> transition -> bool **)

let api_transition_eqb =
  transition_eqb

(** val api_edge_eqb : graph_edge -> graph_edge -> bool **)

let api_edge_eqb =
  edge_eqb

(** val api_loops_eqb : loops -> loops -> bool **)

let api_loops_eqb =
  loops_eqb

(** val api_state_eqb : trace_state -> trace_state -> bool **)

let api_state_eqb =
  trace_state_eqb

(** val api_is_bottom : trace_state -> bool **)

let api_is_bottom = function
| TsBottom -> true
| _ -> false

(** val api_is_top : trace_state -> bool **)

let api_is_top = function
| TsTop -> true
| _ -> false

(** val api_is_declared_call : trace_state -> bool **)

let api_is_declared_call =
  is_declared_call

(** val api_state_start : trace_state -> node option **)

let api_state_start = function
| TsGraph r -> Some r.tr_start
| _ -> None

(** val api_state_loops : trace_state -> loops option **)

let api_state_loops = function
| TsGraph r -> Some r.tr_current
| _ -> None

(** val api_state_globals : trace_state -> Zarith_shim.z list **)

let api_state_globals = function
| TsGraph r -> r.tr_globals
| _ -> []

(** val api_state_main_formals : trace_state -> Zarith_shim.z list **)

let api_state_main_formals = function
| TsGraph r -> r.tr_main_formals
| _ -> []

(** val api_loops_current_node : loops -> node **)

let api_loops_current_node ls =
  fst (loops_get_current ls)

(** val api_loops_current_graph : loops -> graph **)

let api_loops_current_graph ls =
  snd (loops_get_current ls)

(** val api_graph_empty : graph **)

let api_graph_empty =
  graph_empty

(** val api_graph_singleton : node -> transition -> node -> graph **)

let api_graph_singleton =
  graph_singleton

(** val api_graph_add_edge : node -> transition -> node -> graph -> graph **)

let api_graph_add_edge =
  graph_add_edge

(** val api_graph_join : graph -> graph -> graph **)

let api_graph_join =
  graph_join

(** val api_graph_diff : graph -> graph -> graph **)

let api_graph_diff =
  graph_diff

(** val api_graph_is_included : graph -> graph -> bool **)

let api_graph_is_included =
  graph_is_included

(** val api_graph_succs : node -> graph -> graph_edge list **)

let api_graph_succs =
  graph_succs

(** val api_graph_is_empty : graph -> bool **)

let api_graph_is_empty =
  graph_is_empty

(** val api_graph_max_node : graph -> node **)

let api_graph_max_node =
  graph_max_node

(** val api_graph_shift : Zarith_shim.z -> graph -> graph **)

let api_graph_shift =
  graph_shift

(** val api_graph_epsilon_path : node -> node -> graph -> bool **)

let api_graph_epsilon_path =
  graph_epsilon_path

(** val api_graph_reachable_nodes : node -> graph -> node list **)

let api_graph_reachable_nodes =
  graph_reachable_nodes

(** val api_graph_prune : node -> graph -> graph **)

let api_graph_prune =
  graph_prune

(** val api_join_path :
    node -> graph -> node -> node -> (node * graph) * node **)

let api_join_path =
  join_path

(** val api_accepts_graph :
    int -> graph -> node -> node -> concrete_trace -> bool **)

let api_accepts_graph =
  trace_accept_graph

(** val api_accepts_loops : int -> node -> loops -> concrete_trace -> bool **)

let api_accepts_loops =
  trace_accept_loops

(** val api_accepts_trace : int -> trace_state -> concrete_trace -> bool **)

let api_accepts_trace =
  trace_accept_state

(** val api_bottom : trace_state **)

let api_bottom =
  traces_bottom

(** val api_top : trace_state **)

let api_top =
  traces_top

(** val api_empty : trace_state **)

let api_empty =
  traces_empty

(** val api_is_included : trace_state -> trace_state -> bool **)

let api_is_included =
  traces_is_included

(** val api_join : trace_state -> trace_state -> trace_state **)

let api_join =
  traces_join

(** val api_widen :
    bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let api_widen =
  traces_widen

(** val api_narrow : trace_state -> trace_state -> trace_state **)

let api_narrow =
  traces_narrow

(** val api_add_event : trace_event -> trace_state -> trace_state **)

let api_add_event =
  traces_add_event

(** val api_assign :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    trace_state -> trace_state **)

let api_assign =
  traces_assign

(** val api_assume :
    Zarith_shim.z -> Zarith_shim.z -> bool -> trace_state -> trace_state **)

let api_assume =
  traces_assume

(** val api_enter_scope :
    scope_kind -> Zarith_shim.z list -> trace_state -> trace_state **)

let api_enter_scope =
  traces_enter_scope

(** val api_leave_scope :
    Zarith_shim.z -> Zarith_shim.z list -> trace_state -> trace_state **)

let api_leave_scope =
  traces_leave_scope

(** val api_logic_assign : trace_state -> trace_state **)

let api_logic_assign =
  traces_logic_assign

(** val api_init_var : trace_state -> trace_state **)

let api_init_var =
  traces_init_var

(** val api_init_var_type : trace_state -> trace_state **)

let api_init_var_type =
  traces_init_var_type

(** val api_builtin : trace_state -> trace_state **)

let api_builtin =
  traces_builtin

(** val api_spec : trace_state -> trace_state **)

let api_spec =
  traces_spec

(** val api_start_call :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let api_start_call =
  traces_start_call

(** val api_finalize_call :
    Zarith_shim.z -> bool -> trace_state -> trace_state -> trace_state **)

let api_finalize_call =
  traces_finalize_call

(** val api_enter_loop :
    bool -> Zarith_shim.z -> trace_state -> trace_state **)

let api_enter_loop =
  traces_enter_loop

(** val api_incr_loop_counter :
    Zarith_shim.z -> trace_state -> trace_state **)

let api_incr_loop_counter =
  traces_incr_loop_counter

(** val api_leave_loop : Zarith_shim.z -> trace_state -> trace_state **)

let api_leave_loop =
  traces_leave_loop

(** val api_bs_bottom : base_set0 **)

let api_bs_bottom =
  BSFin []

(** val api_bs_fin : Zarith_shim.z list -> base_set0 **)

let api_bs_fin bs =
  BSFin bs

(** val api_bs_top : base_set0 **)

let api_bs_top =
  BSTop

(** val api_relate : base_set0 -> trace_state -> base_set0 **)

let api_relate =
  traces_relate

(** val api_filter : base_set0 -> trace_state -> trace_state **)

let api_filter =
  traces_filter

(** val api_reuse : base_set0 -> trace_state -> trace_state -> trace_state **)

let api_reuse =
  traces_reuse

(** val api_overwrite :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let api_overwrite =
  traces_overwrite

(** val api_graph_epsilon_path_upstream : node -> node -> graph -> bool **)

let api_graph_epsilon_path_upstream =
  graph_epsilon_path_upstream

(** val api_loops_is_included_upstream : loops -> loops -> bool **)

let api_loops_is_included_upstream =
  loops_is_included_upstream

(** val api_is_included_upstream : trace_state -> trace_state -> bool **)

let api_is_included_upstream =
  traces_is_included_upstream

(** val api_loops_join_upstream :
    node -> loops -> loops -> (loops * node) option **)

let api_loops_join_upstream =
  loops_join_upstream

(** val api_join_upstream :
    trace_state -> trace_state -> trace_state option **)

let api_join_upstream =
  traces_join_upstream

(** val api_widen_upstream :
    bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state option **)

let api_widen_upstream =
  traces_widen_upstream

(** val api_narrow_upstream : trace_state -> trace_state -> trace_state **)

let api_narrow_upstream =
  traces_narrow_upstream

(** val api_incr_loop_counter_upstream : trace_state -> trace_state option **)

let api_incr_loop_counter_upstream =
  traces_incr_loop_counter_upstream

(** val api_leave_loop_upstream :
    Zarith_shim.z -> trace_state -> trace_state option **)

let api_leave_loop_upstream =
  traces_leave_loop_upstream

(** val api_enter_loop_upstream :
    bool -> Zarith_shim.z -> trace_state -> trace_state **)

let api_enter_loop_upstream =
  traces_enter_loop_upstream

(** val api_reuse_upstream :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let api_reuse_upstream =
  traces_reuse_upstream

(** val api_state_loop_depth : trace_state -> int **)

let api_state_loop_depth =
  state_loop_depth

(** val api_widen_bounded :
    int -> bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let api_widen_bounded =
  traces_widen_bounded

(** val api_widen_unify_upstream :
    Zarith_shim.z -> trace_state -> trace_state -> trace_state **)

let api_widen_unify_upstream =
  traces_widen_unify_upstream

(** val api_start_call_safe :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let api_start_call_safe =
  traces_start_call_safe

(** val api_start_call_upstream :
    bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
    option -> bool -> trace_state -> trace_state **)

let api_start_call_upstream =
  traces_start_call_upstream

(** val api_post_analysis : bool -> trace_state -> post_analysis_result **)

let api_post_analysis =
  traces_post_analysis

(** val api_post_analysis_upstream :
    bool -> trace_state -> post_analysis_result **)

let api_post_analysis_upstream =
  traces_post_analysis_upstream

(** val api_assume_opt :
    Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state ->
    trace_state **)

let api_assume_opt =
  traces_assume_opt

(** val api_assume_upstream :
    Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state ->
    trace_state option **)

let api_assume_upstream =
  traces_assume_upstream

(** val api_overwrite_join :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let api_overwrite_join =
  traces_overwrite_join

(** val api_overwrite_upstream :
    base_set0 -> trace_state -> trace_state -> trace_state **)

let api_overwrite_upstream =
  traces_overwrite_upstream
