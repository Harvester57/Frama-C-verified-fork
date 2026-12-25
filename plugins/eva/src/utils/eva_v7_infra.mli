(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge from Frama-C Eva infrastructure to the Rocq-verified
    [Eva_infra_core_rocq] core (#140..#153). *)

val invert_relation_binop : Eva_ast_types.binop -> Eva_ast_types.binop

val should_invert_condition :
  Eva_ast_types.binop -> Cil_types.typ -> Cil_types.typ -> bool

val range_inclusion : b1:int -> s1:bool -> b2:int -> s2:bool -> bool

val wto_priority : is_loop_head:bool -> has_stmt:bool -> int

val is_back_edge : src_idx:int list -> dst_key:int -> dst_idx:int list -> bool

val wto_index_diff : int list -> int list -> int list * int list

val loop_stmt_sid :
  is_loop_head:bool -> loop_sid:int -> start_of:int option -> int option

val const_fold_land_lor_choice :
  Eva_ast_types.binop -> Z.t option -> Z.t option ->
  [ `Zero | `One | `Keep ]

val int_to_f32_single : Z.t -> float

val field_belongs_to_typ : Cil_types.fieldinfo -> Cil_types.typ -> bool

val strip_lval_qualifiers : Cil_types.typ -> Cil_types.typ

val need_cast_scalar : Cil_types.typ -> Cil_types.typ -> bool

val need_cast_ptr : Cil_types.typ -> Cil_types.typ -> bool

val need_cast_int_ptr : Cil_types.typ -> Cil_types.typ -> bool

val ik_attrs_range_bits :
  base_bits:int -> signed:bool -> Z.t option -> int

val range_lower_bound : i_bits:int -> i_signed:bool -> Z.t

val range_upper_bound : i_bits:int -> i_signed:bool -> Z.t

val refine_fun_ptr_is_fun : Cil_types.typ -> int -> bool

val dynamic_bases_is_empty_on_top : bool -> int list -> int list

val export_split_is_cases : bool -> bool

val import_split_is_cases : bool -> bool

val backward_is_aggregate : Cil_types.typ -> bool

val preserve_reachable_status : bool -> bool

val consolidated_is_top : [ `Bottom | `Top | `Value ] -> bool

val results_req_is_empty :
  [ `Cvalue of bool | `Point of [ `Bottom | `Top | `Value ] * int ] -> bool

val results_by_callstack_on_cvalue : bool -> 'a list

val results_eval_is_bottom :
  [ `Bottom | `Top | `Consolidated of bool | `ByCallstack of bool list ] -> bool

val results_filter_callees :
  int -> (Kernel_function.t * int option) list -> Kernel_function.t list

val red_is_red_query :
  entry_sid:int ->
  query_ki:[ `KGlobal | `KStmt of int ] ->
  prop_id:int ->
  entries:([ `KGlobal | `KStmt of int ] * int) list ->
  bool

val preserve_clobbered_bases :
  Base.SetLattice.t -> Base.SetLattice.t -> Base.SetLattice.t

val inconsistent_builtin_is_fun : Cil_types.typ -> int -> bool -> bool

val dispatch_extra_args_trim :
  expected:int -> variadic:bool -> int -> int -> int option

val frama_c_assert_verdict :
  is_scalar:bool ->
  [ `Bottom | `Zero | `MayZero of bool | `NonZero ] ->
  [ `True | `Unknown | `FalseBottom | `TypeError ]
