(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Traces domain *)
open Cil_types

module Node : Datatype.S

module GraphShape : sig type 'value t end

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

module Edge : Datatype.S with type t = edge

module Graph : sig
  include Hptmap_sig.S with type key = Node.t
                        and type v = edge list
                        and type 'a map = 'a GraphShape.t

  val join : t -> t -> t
  val epsilon_path : Node.t -> Node.t -> t -> bool
end

(** stack of open loops *)
type loops =
  | Base of Node.t * Graph.t (* current last *)
  | OpenLoop of Cil_types.stmt * Node.t * Graph.t * Node.t * Graph.t * loops
  (** [OpenLoop(stmt, starting_node, last_iteration, current_node, g, loop)] *)
  | UnrollLoop of Cil_types.stmt * loops

module Loops : sig
  type t = loops
end

type state

val start: state -> Node.t
val current: state -> loops
val globals: state -> Cil_types.varinfo list
val entry_formals: state -> Cil_types.varinfo list

module D: Abstract_domain.Leaf
  with type value = Cvalue.V.t
   and type location = Precise_locs.precise_location
   and type state = state

val registered: Abstractions.Domain.registered
