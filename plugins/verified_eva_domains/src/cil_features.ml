(* In-process OCaml CIL + CFG + Bourdoncle WTO feature extractor.
   Reads Frama-C's native Cil_types.file, Kernel_function, Loop, and
   Wto_statement APIs directly with zero external parser or JVM overhead.
   Sits strictly outside the verification TCB (read-only over the CIL AST). *)

open Frama_c_kernel
open Cil_types

type cond_shape =
  | Cond_equality
  | Cond_range
  | Cond_ptr_null
  | Cond_other

let cond_shape_to_string = function
  | Cond_equality -> "equality"
  | Cond_range -> "range"
  | Cond_ptr_null -> "ptr_null"
  | Cond_other -> "other"

let cond_shape_to_int = function
  | Cond_equality -> 1
  | Cond_range -> 2
  | Cond_ptr_null -> 3
  | Cond_other -> 0

type loop_features = {
  lp_sid : int;
  lp_line : int;
  lp_nesting_depth : int;
  lp_is_natural : bool;
  lp_static_bound_detectable : bool;
  lp_estimated_bound : int;
  lp_inner_branch_count : int;
  lp_array_or_ptr_writes : int;
  lp_loop_carried_deps : int;
  lp_wraparound_risk : bool;
  lp_stmt_count : int;
  lp_has_call : bool;
  lp_is_in_switch : bool;
  lp_has_bitop : bool;
}

type branch_features = {
  br_sid : int;
  br_line : int;
  br_is_switch : bool;
  br_cond_shape : cond_shape;
  br_post_merge_derefs : int;
  br_dist_to_loop_head : int;
  br_enclosing_loop_depth : int;
  br_cond_has_bitwise : bool;
  br_cond_has_signed : bool;
}

type func_features = {
  fn_name : string;
  fn_kf_id : int;
  fn_file : string;
  fn_line : int;
  fn_is_entry_point : bool;
  fn_callees : string list;
  fn_callers : string list;
  fn_stmt_count : int;
  fn_cyclomatic_complexity : int;
  fn_loop_count : int;
  fn_max_loop_nesting_depth : int;
  fn_array_subscripts_1d : int;
  fn_array_subscripts_multid : int;
  fn_struct_union_copies : int;
  fn_ptr_arith_count : int;
  fn_ptr_deref_count : int;
  fn_ptr_density : float;
  fn_affine_iv_candidates : int;
  fn_bitwise_op_count : int;
  fn_bitwise_density : float;
  fn_float_op_count : int;
  fn_global_read_count : int;
  fn_global_write_count : int;
  fn_callgraph_fan_in : int;
  fn_callgraph_fan_out : int;
  fn_is_recursive : bool;
  fn_has_indirect_call : bool;
  fn_scalar_eq_assign_count : int;
  fn_relational_cond_count : int;
  fn_signed_int_op_count : int;
  fn_const_bounded_loops : int;
  fn_max_loop_stmt_count : int;
  fn_max_loop_inner_branches : int;
  fn_unbounded_loop_count : int;
  fn_branch_count : int;
  fn_post_merge_deref_branches : int;
  fn_callgraph_depth_from_entry : int;
  fn_callgraph_transitive_callees : int;
  fn_estimated_cost_score : float;
  fn_loops : loop_features list;
  fn_branches : branch_features list;
}

type file_features = {
  ff_entry_point : string;
  ff_functions : func_features list;
}

(* Canonical 32-element function feature vector (schema v2.0) shared verbatim
   with realworld-benchmark/train_heuristics.py and domain_heuristics.py.
   Indices 0..23 are preserved verbatim from schema v1.0; indices 24..31 are
   appended in fixed canonical order. *)
let function_feature_names : string array =
  [|
    "stmt_count";
    "cyclomatic_complexity";
    "loop_count";
    "max_loop_nesting_depth";
    "array_subscripts_1d";
    "array_subscripts_multid";
    "struct_union_copies";
    "ptr_arith_count";
    "ptr_deref_count";
    "ptr_density";
    "affine_iv_candidates";
    "bitwise_op_count";
    "bitwise_density";
    "float_op_count";
    "global_read_count";
    "global_write_count";
    "callgraph_fan_in";
    "callgraph_fan_out";
    "is_recursive";
    "has_indirect_call";
    "scalar_eq_assign_count";
    "relational_cond_count";
    "signed_int_op_count";
    "const_bounded_loops";
    "max_loop_stmt_count";
    "max_loop_inner_branches";
    "unbounded_loop_count";
    "branch_count";
    "post_merge_deref_branches";
    "callgraph_depth_from_entry";
    "callgraph_transitive_callees";
    "estimated_cost_score";
  |]

let feature_vector_of_func (f : func_features) : float array =
  [|
    float_of_int f.fn_stmt_count;
    float_of_int f.fn_cyclomatic_complexity;
    float_of_int f.fn_loop_count;
    float_of_int f.fn_max_loop_nesting_depth;
    float_of_int f.fn_array_subscripts_1d;
    float_of_int f.fn_array_subscripts_multid;
    float_of_int f.fn_struct_union_copies;
    float_of_int f.fn_ptr_arith_count;
    float_of_int f.fn_ptr_deref_count;
    f.fn_ptr_density;
    float_of_int f.fn_affine_iv_candidates;
    float_of_int f.fn_bitwise_op_count;
    f.fn_bitwise_density;
    float_of_int f.fn_float_op_count;
    float_of_int f.fn_global_read_count;
    float_of_int f.fn_global_write_count;
    float_of_int f.fn_callgraph_fan_in;
    float_of_int f.fn_callgraph_fan_out;
    (if f.fn_is_recursive then 1.0 else 0.0);
    (if f.fn_has_indirect_call then 1.0 else 0.0);
    float_of_int f.fn_scalar_eq_assign_count;
    float_of_int f.fn_relational_cond_count;
    float_of_int f.fn_signed_int_op_count;
    float_of_int f.fn_const_bounded_loops;
    float_of_int f.fn_max_loop_stmt_count;
    float_of_int f.fn_max_loop_inner_branches;
    float_of_int f.fn_unbounded_loop_count;
    float_of_int f.fn_branch_count;
    float_of_int f.fn_post_merge_deref_branches;
    float_of_int f.fn_callgraph_depth_from_entry;
    float_of_int f.fn_callgraph_transitive_callees;
    f.fn_estimated_cost_score;
  |]

(* --- Helpers on CIL types & expressions ---------------------------------- *)

let file_of_loc (loc : Fileloc.t) : string =
  if Fileloc.is_empty loc then ""
  else Format.asprintf "%a" Filepath.pretty (Fileloc.path loc)

let line_of_loc (loc : Fileloc.t) : int =
  if Fileloc.is_empty loc then 0 else Fileloc.line loc

let rec strip_casts (e : exp) : exp =
  match e.enode with
  | CastE (_, inner) -> strip_casts inner
  | _ -> e

let is_signed_int_typ (t : typ) : bool =
  match Ast_types.C.unroll_node t with
  | TInt ik | TEnum { ekind = ik; _ } -> Cil.isSigned ik
  | _ -> false

let is_unsigned_int_typ (t : typ) : bool =
  match Ast_types.C.unroll_node t with
  | TInt ik | TEnum { ekind = ik; _ } -> not (Cil.isSigned ik)
  | _ -> false

let rec offset_index_depth (off : offset) : int =
  match off with
  | NoOffset -> 0
  | Field (_, next) -> offset_index_depth next
  | Index (_, next) -> 1 + offset_index_depth next

let rec type_array_dim (t : typ) : int =
  match Ast_types.C.unroll_node t with
  | TArray (elem, _) -> 1 + type_array_dim elem
  | _ -> 0

let lval_is_multid_index ((host, off) : lval) : bool =
  let d = offset_index_depth off in
  if d >= 2 then true
  else if d = 1 then
    let host_t =
      match host with
      | Var vi -> vi.vtype
      | Mem e -> (
          match Ast_types.C.unroll_node (Cil.typeOf e) with
          | TPtr elem -> elem
          | _ -> Cil.typeOf e)
    in
    type_array_dim host_t >= 2
  else false

let lval_has_index ((_, off) : lval) : bool = offset_index_depth off >= 1

let lval_is_ptr_or_array ((host, off) : lval) : bool =
  match host with
  | Mem _ -> true
  | Var _ -> lval_has_index (host, off)

let const_int_of_exp (e : exp) : int option =
  match Cil.constFoldToInt ~machdep:true e with
  | Some z ->
    if Z.fits_int z then Some (Z.to_int z) else None
  | None -> None

let simple_var_of_exp (e : exp) : varinfo option =
  match (strip_casts e).enode with
  | Lval (Var vi, NoOffset) -> Some vi
  | _ -> None

let is_null_const (e : exp) : bool =
  match const_int_of_exp (strip_casts e) with
  | Some 0 -> true
  | _ -> false

let classify_cond_shape (e : exp) : cond_shape =
  let e = strip_casts e in
  match e.enode with
  | BinOp ((Eq | Ne), e1, e2, _) ->
    let t1 = Cil.typeOf (strip_casts e1) in
    let t2 = Cil.typeOf (strip_casts e2) in
    if (Ast_types.C.is_ptr t1 && is_null_const e2)
       || (Ast_types.C.is_ptr t2 && is_null_const e1)
    then Cond_ptr_null
    else Cond_equality
  | BinOp ((Lt | Gt | Le | Ge), _, _, _) -> Cond_range
  | UnOp (LNot, inner, _) ->
    let t = Cil.typeOf (strip_casts inner) in
    if Ast_types.C.is_ptr t then Cond_ptr_null else Cond_equality
  | Lval _ ->
    if Ast_types.C.is_ptr (Cil.typeOf e) then Cond_ptr_null else Cond_other
  | _ -> Cond_other

let is_relational_var_cond (e : exp) : bool =
  match (strip_casts e).enode with
  | BinOp ((Lt | Gt | Le | Ge | Eq | Ne), e1, e2, _) -> (
      match simple_var_of_exp e1, simple_var_of_exp e2 with
      | Some v1, Some v2 -> v1.vid <> v2.vid
      | _ -> false)
  | _ -> false

let is_scalar_eq_rhs (lhs_vi : varinfo) (rhs : exp) : bool =
  let r = strip_casts rhs in
  match r.enode with
  | Lval (Var vi, NoOffset) -> vi.vid <> lhs_vi.vid
  | BinOp ((PlusA | MinusA), e1, e2, _) -> (
      match simple_var_of_exp e1, const_int_of_exp e2 with
      | Some vi, Some _ when vi.vid <> lhs_vi.vid -> true
      | _ -> (
          match const_int_of_exp e1, simple_var_of_exp e2 with
          | Some _, Some vi when vi.vid <> lhs_vi.vid -> true
          | _ -> false))
  | _ -> false

(* Checks if assignment lhs = rhs is an affine self-update x = x +/- c (c <> 0). *)
let is_affine_self_step (lhs : lval) (rhs : exp) : (varinfo * int) option =
  match lhs with
  | Var vi, NoOffset when Ast_types.C.is_integral vi.vtype -> (
      let r = strip_casts rhs in
      match r.enode with
      | BinOp (PlusA, e1, e2, _) -> (
          match simple_var_of_exp e1, const_int_of_exp e2 with
          | Some v, Some c when v.vid = vi.vid && c <> 0 -> Some (vi, c)
          | _ -> (
              match const_int_of_exp e1, simple_var_of_exp e2 with
              | Some c, Some v when v.vid = vi.vid && c <> 0 -> Some (vi, c)
              | _ -> None))
      | BinOp (MinusA, e1, e2, _) -> (
          match simple_var_of_exp e1, const_int_of_exp e2 with
          | Some v, Some c when v.vid = vi.vid && c <> 0 -> Some (vi, -c)
          | _ -> None)
      | _ -> None)
  | _ -> None

(* --- Expression & statement scanners ------------------------------------- *)

type fn_counters = {
  mutable c_arr_1d : int;
  mutable c_arr_md : int;
  mutable c_struct_copies : int;
  mutable c_ptr_arith : int;
  mutable c_ptr_deref : int;
  mutable c_bitwise : int;
  mutable c_total_ops : int;
  mutable c_float_ops : int;
  mutable c_glob_reads : int;
  mutable c_glob_writes : int;
  mutable c_indirect_call : bool;
  mutable c_scalar_eq : int;
  mutable c_rel_cond : int;
  mutable c_signed_ops : int;
  c_addr_taken : (string, unit) Hashtbl.t;
}

let make_counters () =
  {
    c_arr_1d = 0;
    c_arr_md = 0;
    c_struct_copies = 0;
    c_ptr_arith = 0;
    c_ptr_deref = 0;
    c_bitwise = 0;
    c_total_ops = 0;
    c_float_ops = 0;
    c_glob_reads = 0;
    c_glob_writes = 0;
    c_indirect_call = false;
    c_scalar_eq = 0;
    c_rel_cond = 0;
    c_signed_ops = 0;
    c_addr_taken = Hashtbl.create 8;
  }

let rec scan_offset (ct : fn_counters) (off : offset) : unit =
  match off with
  | NoOffset -> ()
  | Field (_, next) -> scan_offset ct next
  | Index (idx_e, next) ->
    scan_exp ct idx_e;
    scan_offset ct next

and scan_lval ~(is_write : bool) (ct : fn_counters) ((host, off) as lv : lval) : unit =
  (match host with
   | Var vi ->
     if vi.vglob then (
       if is_write then ct.c_glob_writes <- ct.c_glob_writes + 1
       else ct.c_glob_reads <- ct.c_glob_reads + 1)
   | Mem e ->
     ct.c_ptr_deref <- ct.c_ptr_deref + 1;
     scan_exp ct e);
  if lval_is_multid_index lv then ct.c_arr_md <- ct.c_arr_md + 1
  else if lval_has_index lv then ct.c_arr_1d <- ct.c_arr_1d + 1;
  scan_offset ct off

and scan_exp (ct : fn_counters) (e : exp) : unit =
  if Ast_types.C.is_float (Cil.typeOf e) then (
    match e.enode with
    | BinOp _ | UnOp _ | CastE _ -> ct.c_float_ops <- ct.c_float_ops + 1
    | _ -> ());
  match e.enode with
  | Const _ | SizeOf _ | AlignOf _ -> ()
  | SizeOfE inner | AlignOfE (inner, _) -> scan_exp ct inner
  | Lval lv -> scan_lval ~is_write:false ct lv
  | AddrOf lv | StartOf lv ->
    (* Address-of does not dereference host Var, but index expressions and Mem hosts count. *)
    (match fst lv with
     | Var vi ->
       if Ast_types.C.is_fun vi.vtype then
         Hashtbl.replace ct.c_addr_taken vi.vname ()
     | Mem inner -> scan_exp ct inner);
    scan_offset ct (snd lv)
  | CastE (_, inner) -> scan_exp ct inner
  | UnOp (op, inner, t) ->
    ct.c_total_ops <- ct.c_total_ops + 1;
    (match op with
     | BNot -> ct.c_bitwise <- ct.c_bitwise + 1
     | Neg -> if is_signed_int_typ t then ct.c_signed_ops <- ct.c_signed_ops + 1
     | LNot -> ());
    scan_exp ct inner
  | BinOp (op, e1, e2, t) ->
    ct.c_total_ops <- ct.c_total_ops + 1;
    (match op with
     | PlusPI | MinusPI | MinusPP -> ct.c_ptr_arith <- ct.c_ptr_arith + 1
     | BAnd | BXor | BOr | Shiftlt | Shiftrt ->
       ct.c_bitwise <- ct.c_bitwise + 1
     | PlusA | MinusA | Mult | Div | Mod | Lt | Gt | Le | Ge | Eq | Ne ->
       if is_signed_int_typ t || is_signed_int_typ (Cil.typeOf e1) then
         ct.c_signed_ops <- ct.c_signed_ops + 1
     | LAnd | LOr -> ());
    if is_relational_var_cond e then ct.c_rel_cond <- ct.c_rel_cond + 1;
    scan_exp ct e1;
    scan_exp ct e2

let rec scan_init (ct : fn_counters) (init : init) : unit =
  match init with
  | SingleInit e -> scan_exp ct e
  | CompoundInit (_, items) ->
    List.iter (fun (_, sub) -> scan_init ct sub) items

let scan_instr (ct : fn_counters) (callees : (string, unit) Hashtbl.t) (ins : instr) : unit =
  match ins with
  | Set (lv, rhs, _) ->
    if Ast_types.C.is_struct_or_union (Cil.typeOfLval lv) then
      ct.c_struct_copies <- ct.c_struct_copies + 1;
    (match lv with
     | Var vi, NoOffset when Ast_types.C.is_integral vi.vtype ->
       if is_scalar_eq_rhs vi rhs then
         ct.c_scalar_eq <- ct.c_scalar_eq + 1
     | _ -> ());
    scan_lval ~is_write:true ct lv;
    scan_exp ct rhs
  | Call (ret_opt, fhost, args, _) ->
    Option.iter (scan_lval ~is_write:true ct) ret_opt;
    (match fhost with
     | Var vi -> Hashtbl.replace callees vi.vname ()
     | Mem fptr ->
       ct.c_indirect_call <- true;
       scan_exp ct fptr);
    List.iter (scan_exp ct) args
  | Local_init (vi, AssignInit init, _) ->
    if vi.vglob then ct.c_glob_writes <- ct.c_glob_writes + 1;
    scan_init ct init
  | Local_init (_, ConsInit (fvi, args, _), _) ->
    Hashtbl.replace callees fvi.vname ();
    List.iter (scan_exp ct) args
  | Asm (_, _, _, _) | Skip _ | Code_annot _ -> ()

(* --- Expression & statement bitwise / signed / switch / kind helpers ----- *)

let rec exp_has_bitop (e : exp) : bool =
  match e.enode with
  | Const _ | SizeOf _ | AlignOf _ -> false
  | SizeOfE inner | AlignOfE (inner, _) | CastE (_, inner) -> exp_has_bitop inner
  | UnOp (BNot, _, _) -> true
  | UnOp (_, inner, _) -> exp_has_bitop inner
  | BinOp ((BAnd | BXor | BOr | Shiftlt | Shiftrt), _, _, _) -> true
  | BinOp (_, e1, e2, _) -> exp_has_bitop e1 || exp_has_bitop e2
  | Lval lv -> lval_has_bitop lv
  | AddrOf (host, off) | StartOf (host, off) ->
    let h = match host with Var _ -> false | Mem inner -> exp_has_bitop inner in
    h || offset_has_bitop off

and offset_has_bitop (off : offset) : bool =
  match off with
  | NoOffset -> false
  | Field (_, next) -> offset_has_bitop next
  | Index (idx, next) -> exp_has_bitop idx || offset_has_bitop next

and lval_has_bitop ((host, off) : lval) : bool =
  let h = match host with Var _ -> false | Mem inner -> exp_has_bitop inner in
  h || offset_has_bitop off

let rec init_has_bitop (init : init) : bool =
  match init with
  | SingleInit e -> exp_has_bitop e
  | CompoundInit (_, items) -> List.exists (fun (_, sub) -> init_has_bitop sub) items

let stmt_has_bitop (s : stmt) : bool =
  match s.skind with
  | Instr (Set (lv, rhs, _)) -> lval_has_bitop lv || exp_has_bitop rhs
  | Instr (Call (ret_opt, fhost, args, _)) ->
    let r = match ret_opt with None -> false | Some lv -> lval_has_bitop lv in
    let f = match fhost with Var _ -> false | Mem e -> exp_has_bitop e in
    r || f || List.exists exp_has_bitop args
  | Instr (Local_init (_, AssignInit init, _)) -> init_has_bitop init
  | Instr (Local_init (_, ConsInit (_, args, _), _)) -> List.exists exp_has_bitop args
  | If (e, _, _, _) | Switch (e, _, _, _) | Return (Some e, _) -> exp_has_bitop e
  | _ -> false

let rec exp_has_signed (e : exp) : bool =
  match e.enode with
  | Const _ | SizeOf _ | AlignOf _ -> false
  | SizeOfE inner | AlignOfE (inner, _) -> exp_has_signed inner
  | CastE (t, inner) -> is_signed_int_typ t || exp_has_signed inner
  | Lval lv -> is_signed_int_typ (Cil.typeOfLval lv)
  | AddrOf _ | StartOf _ -> false
  | UnOp (_, inner, t) -> is_signed_int_typ t || exp_has_signed inner
  | BinOp (_, e1, e2, t) ->
    is_signed_int_typ t
    || is_signed_int_typ (Cil.typeOf e1)
    || is_signed_int_typ (Cil.typeOf e2)
    || exp_has_signed e1
    || exp_has_signed e2

let collect_switch_body_sids (fundec : fundec) : (int, unit) Hashtbl.t =
  let tbl = Hashtbl.create 16 in
  let rec walk_block ~in_switch (b : block) : unit =
    List.iter (walk_stmt ~in_switch) b.bstmts
  and walk_stmt ~in_switch (s : stmt) : unit =
    if in_switch then Hashtbl.replace tbl s.sid ();
    match s.skind with
    | Switch (_, body, _, _) -> walk_block ~in_switch:true body
    | Block b -> walk_block ~in_switch b
    | If (_, tb, eb, _) ->
      walk_block ~in_switch tb;
      walk_block ~in_switch eb
    | Loop (_, body, _, _, _) -> walk_block ~in_switch body
    | TryCatch (b, catches, _) ->
      walk_block ~in_switch b;
      List.iter (fun (_, cb) -> walk_block ~in_switch cb) catches
    | TryFinally (b1, b2, _) ->
      walk_block ~in_switch b1;
      walk_block ~in_switch b2
    | TryExcept (b1, _, b2, _) ->
      walk_block ~in_switch b1;
      walk_block ~in_switch b2
    | UnspecifiedSequence seq ->
      List.iter (fun (st, _, _, _, _) -> walk_stmt ~in_switch st) seq
    | _ -> ()
  in
  walk_block ~in_switch:false fundec.sbody;
  tbl

(* --- Statement-level deref counting for post-merge branch heuristic ------ *)

let rec count_exp_derefs (e : exp) : int =
  match e.enode with
  | Const _ | SizeOf _ | AlignOf _ -> 0
  | SizeOfE inner | AlignOfE (inner, _) | CastE (_, inner) | UnOp (_, inner, _) ->
    count_exp_derefs inner
  | BinOp (_, e1, e2, _) -> count_exp_derefs e1 + count_exp_derefs e2
  | Lval lv -> count_lval_derefs lv
  | AddrOf (host, off) | StartOf (host, off) ->
    let h = match host with Var _ -> 0 | Mem inner -> count_exp_derefs inner in
    h + count_offset_derefs off

and count_offset_derefs (off : offset) : int =
  match off with
  | NoOffset -> 0
  | Field (_, next) -> count_offset_derefs next
  | Index (idx, next) -> 1 + count_exp_derefs idx + count_offset_derefs next

and count_lval_derefs ((host, off) : lval) : int =
  let h =
    match host with
    | Var _ -> 0
    | Mem inner -> 1 + count_exp_derefs inner
  in
  h + count_offset_derefs off

let count_stmt_derefs (s : stmt) : int =
  match s.skind with
  | Instr (Set (lv, rhs, _)) -> count_lval_derefs lv + count_exp_derefs rhs
  | Instr (Call (ret_opt, fhost, args, _)) ->
    let r = match ret_opt with None -> 0 | Some lv -> count_lval_derefs lv in
    let f = match fhost with Var _ -> 0 | Mem e -> 1 + count_exp_derefs e in
    r + f + List.fold_left (fun acc a -> acc + count_exp_derefs a) 0 args
  | Instr (Local_init (_, AssignInit (SingleInit e), _)) -> count_exp_derefs e
  | Instr (Local_init (_, ConsInit (_, args, _), _)) ->
    List.fold_left (fun acc a -> acc + count_exp_derefs a) 0 args
  | Return (Some e, _) | If (e, _, _, _) | Switch (e, _, _, _) -> count_exp_derefs e
  | _ -> 0

(* Collect all statement IDs nested inside a CIL block (used to exclude
   in-branch arm statements when counting strictly post-merge dereferences). *)
let collect_block_sids (tbl : (int, unit) Hashtbl.t) (blk : block) : unit =
  let rec walk_blk b = List.iter walk_stmt b.bstmts
  and walk_stmt s =
    Hashtbl.replace tbl s.sid ();
    match s.skind with
    | Block b -> walk_blk b
    | If (_, tb, eb, _) ->
      walk_blk tb;
      walk_blk eb
    | Switch (_, body, _, _) -> walk_blk body
    | Loop (_, body, _, _, _) -> walk_blk body
    | TryCatch (b, catches, _) ->
      walk_blk b;
      List.iter (fun (_, cb) -> walk_blk cb) catches
    | TryFinally (b1, b2, _) ->
      walk_blk b1;
      walk_blk b2
    | TryExcept (b1, _, b2, _) ->
      walk_blk b1;
      walk_blk b2
    | UnspecifiedSequence seq ->
      List.iter (fun (st, _, _, _, _) -> walk_stmt st) seq
    | _ -> ()
  in
  walk_blk blk

type ipdom_info = {
  ip_sid_to_idx : (int, int) Hashtbl.t;
  ip_idx_to_stmt : stmt array;
  ip_ipdom : int array;
  ip_exit_idx : int;
}

(* Cooper-Harvey-Kennedy iterative immediate post-dominators over the function
   CFG with a virtual EXIT sink connected from every statement with succs = []. *)
let compute_ipdom (stmts : stmt list) : ipdom_info =
  let idx_to_stmt = Array.of_list stmts in
  let n = Array.length idx_to_stmt in
  let exit_idx = n in
  let sid_to_idx = Hashtbl.create (n * 2 + 1) in
  Array.iteri (fun i s -> Hashtbl.replace sid_to_idx s.sid i) idx_to_stmt;
  let rev_succs : int list array = Array.make (n + 1) [] in
  let fwd_succs : int list array = Array.make (n + 1) [] in
  for i = 0 to n - 1 do
    let s = idx_to_stmt.(i) in
    let f_list =
      List.filter_map (fun succ -> Hashtbl.find_opt sid_to_idx succ.sid) s.succs
    in
    if f_list = [] then (
      fwd_succs.(i) <- [ exit_idx ];
      rev_succs.(exit_idx) <- i :: rev_succs.(exit_idx)
    ) else (
      fwd_succs.(i) <- f_list;
      List.iter (fun v -> rev_succs.(v) <- i :: rev_succs.(v)) f_list)
  done;

  (* Iterative DFS from exit_idx over rev_succs to build reverse postorder. *)
  let visited = Array.make (n + 1) false in
  let postorder = ref [] in
  let stack = Stack.create () in
  Stack.push (exit_idx, false) stack;
  while not (Stack.is_empty stack) do
    let (u, expanded) = Stack.pop stack in
    if expanded then postorder := u :: !postorder
    else if not visited.(u) then (
      visited.(u) <- true;
      Stack.push (u, true) stack;
      List.iter (fun v ->
        if not visited.(v) then Stack.push (v, false) stack
      ) rev_succs.(u))
  done;
  let rpo_order = !postorder in
  let rpo_rank = Array.make (n + 1) (-1) in
  List.iteri (fun rank u -> rpo_rank.(u) <- rank) rpo_order;

  let ipdom = Array.make (n + 1) (-1) in
  ipdom.(exit_idx) <- exit_idx;

  let intersect a b =
    let f1 = ref a in
    let f2 = ref b in
    let steps = ref 0 in
    let limit = n + 4 in
    while !f1 <> !f2 && !steps < limit do
      incr steps;
      while rpo_rank.(!f1) > rpo_rank.(!f2) && !steps < limit do
        incr steps;
        let next = ipdom.(!f1) in
        if next < 0 || next = !f1 then steps := limit else f1 := next
      done;
      while rpo_rank.(!f2) > rpo_rank.(!f1) && !steps < limit do
        incr steps;
        let next = ipdom.(!f2) in
        if next < 0 || next = !f2 then steps := limit else f2 := next
      done
    done;
    if !f1 = !f2 then !f1 else exit_idx
  in

  let changed = ref true in
  let pass = ref 0 in
  while !changed && !pass < 64 do
    changed := false;
    incr pass;
    List.iter (fun u ->
      if u <> exit_idx then (
        let new_idom =
          List.fold_left (fun acc v ->
            if ipdom.(v) < 0 then acc
            else if acc < 0 then v
            else intersect acc v
          ) (-1) fwd_succs.(u)
        in
        if new_idom >= 0 && new_idom <> ipdom.(u) then (
          ipdom.(u) <- new_idom;
          changed := true))
    ) rpo_order
  done;
  {
    ip_sid_to_idx = sid_to_idx;
    ip_idx_to_stmt = idx_to_stmt;
    ip_ipdom = ipdom;
    ip_exit_idx = exit_idx;
  }

(* Checks whether CFG node [start] can reach [target_sid] without passing
   through [avoid_sid]. Bounded to avoid work on giant functions. *)
let can_reach_without ~(avoid_sid : int) ~(target_sid : int) (start : stmt) : bool =
  if start.sid = target_sid then true
  else if start.sid = avoid_sid then false
  else
    let seen = Hashtbl.create 32 in
    let q = Queue.create () in
    Hashtbl.add seen start.sid ();
    Queue.push start q;
    let found = ref false in
    let visits = ref 0 in
    while (not (Queue.is_empty q)) && (not !found) && !visits < 256 do
      let s = Queue.pop q in
      incr visits;
      List.iter (fun succ ->
        if succ.sid = target_sid then found := true
        else if succ.sid <> avoid_sid && not (Hashtbl.mem seen succ.sid) then (
          Hashtbl.add seen succ.sid ();
          Queue.push succ q)
      ) s.succs
    done;
    !found

(* Count dereferences strictly in the post-merge region of a branch statement:
   locates the immediate post-dominator [merge_stmt] of [br_stmt], verifies
   [merge_stmt] is outside the branch arms and reachable from at least two
   distinct outgoing CFG successors of [br_stmt], and counts dereferences
   within 3 forward hops starting at [merge_stmt] (never re-entering the arms). *)
let count_post_merge_derefs (ip : ipdom_info) (br_stmt : stmt) : int =
  if List.length br_stmt.succs < 2 then 0
  else
    match Hashtbl.find_opt ip.ip_sid_to_idx br_stmt.sid with
    | None -> 0
    | Some br_idx ->
      let m_idx = ip.ip_ipdom.(br_idx) in
      if m_idx < 0 || m_idx = ip.ip_exit_idx then 0
      else
        let merge_stmt = ip.ip_idx_to_stmt.(m_idx) in
        let arm_sids = Hashtbl.create 32 in
        (match br_stmt.skind with
         | If (_, tb, eb, _) ->
           collect_block_sids arm_sids tb;
           collect_block_sids arm_sids eb
         | Switch (_, body, _, _) ->
           collect_block_sids arm_sids body
         | _ -> ());
        if Hashtbl.mem arm_sids merge_stmt.sid then 0
        else
          let distinct_succs =
            List.sort_uniq (fun a b -> Int.compare a.sid b.sid) br_stmt.succs
          in
          let arms_reaching_merge =
            List.fold_left (fun acc succ ->
              if can_reach_without ~avoid_sid:br_stmt.sid ~target_sid:merge_stmt.sid succ
              then acc + 1
              else acc
            ) 0 distinct_succs
          in
          if arms_reaching_merge < 2 then 0
          else
            let visited = Hashtbl.create 16 in
            let q = Queue.create () in
            Hashtbl.add visited merge_stmt.sid ();
            Queue.push (merge_stmt, 0) q;
            let total = ref 0 in
            while not (Queue.is_empty q) do
              let (s, d) = Queue.pop q in
              total := !total + count_stmt_derefs s;
              if d < 3 then
                List.iter (fun succ ->
                  if succ.sid <> br_stmt.sid
                     && not (Hashtbl.mem arm_sids succ.sid)
                     && not (Hashtbl.mem visited succ.sid)
                  then (
                    Hashtbl.add visited succ.sid ();
                    Queue.push (succ, d + 1) q)
                ) s.succs
            done;
            !total

(* --- Variable read/write collection for loop-carried dependencies -------- *)

let rec collect_exp_reads (tbl : (int, unit) Hashtbl.t) (e : exp) : unit =
  match e.enode with
  | Const _ | SizeOf _ | AlignOf _ -> ()
  | SizeOfE inner | AlignOfE (inner, _) | CastE (_, inner) | UnOp (_, inner, _) ->
    collect_exp_reads tbl inner
  | BinOp (_, e1, e2, _) ->
    collect_exp_reads tbl e1;
    collect_exp_reads tbl e2
  | Lval (host, off) ->
    (match host with
     | Var vi -> Hashtbl.replace tbl vi.vid ()
     | Mem inner -> collect_exp_reads tbl inner);
    collect_offset_reads tbl off
  | AddrOf (host, off) | StartOf (host, off) ->
    (match host with
     | Var _ -> ()
     | Mem inner -> collect_exp_reads tbl inner);
    collect_offset_reads tbl off

and collect_offset_reads (tbl : (int, unit) Hashtbl.t) (off : offset) : unit =
  match off with
  | NoOffset -> ()
  | Field (_, next) -> collect_offset_reads tbl next
  | Index (idx, next) ->
    collect_exp_reads tbl idx;
    collect_offset_reads tbl next

let collect_stmt_rw
    (reads : (int, unit) Hashtbl.t)
    (writes : (int, unit) Hashtbl.t)
    (s : stmt) : unit =
  match s.skind with
  | Instr (Set ((host, off), rhs, _)) ->
    (match host with
     | Var vi -> Hashtbl.replace writes vi.vid ()
     | Mem inner -> collect_exp_reads reads inner);
    collect_offset_reads reads off;
    collect_exp_reads reads rhs
  | Instr (Call (ret_opt, fhost, args, _)) ->
    Option.iter (fun (h, o) ->
      (match h with Var vi -> Hashtbl.replace writes vi.vid () | Mem e -> collect_exp_reads reads e);
      collect_offset_reads reads o) ret_opt;
    (match fhost with Var _ -> () | Mem e -> collect_exp_reads reads e);
    List.iter (collect_exp_reads reads) args
  | Instr (Local_init (vi, AssignInit (SingleInit e), _)) ->
    Hashtbl.replace writes vi.vid ();
    collect_exp_reads reads e
  | Instr (Local_init (vi, ConsInit (_, args, _), _)) ->
    Hashtbl.replace writes vi.vid ();
    List.iter (collect_exp_reads reads) args
  | If (e, _, _, _) | Switch (e, _, _, _) | Return (Some e, _) ->
    collect_exp_reads reads e
  | _ -> ()

(* --- WTO loop extraction & static bound estimation ----------------------- *)

module IntMap = Map.Make (Int)

type const_env = int IntMap.t

let join_const_env (e1 : const_env) (e2 : const_env) : const_env =
  IntMap.merge
    (fun _ a b ->
      match a, b with
      | Some c1, Some c2 when c1 = c2 -> Some c1
      | _ -> None)
    e1 e2

let transfer_const_env (env : const_env) (s : stmt) : const_env =
  let trackable (vi : varinfo) : bool =
    (not vi.vaddrof) && (not vi.vglob) && Ast_types.C.is_integral vi.vtype
  in
  match s.skind with
  | Instr (Set ((Var vi, NoOffset), rhs, _)) ->
    if trackable vi then
      match const_int_of_exp rhs with
      | Some c -> IntMap.add vi.vid c env
      | None -> IntMap.remove vi.vid env
    else IntMap.remove vi.vid env
  | Instr (Set ((Var vi, _), _, _)) -> IntMap.remove vi.vid env
  | Instr (Local_init (vi, AssignInit (SingleInit rhs), _)) ->
    if trackable vi then
      match const_int_of_exp rhs with
      | Some c -> IntMap.add vi.vid c env
      | None -> IntMap.remove vi.vid env
    else IntMap.remove vi.vid env
  | Instr (Local_init (vi, _, _)) -> IntMap.remove vi.vid env
  | Instr (Call (Some (Var vi, _), _, _, _)) -> IntMap.remove vi.vid env
  | _ -> env

(* Forward must-constant propagation over the function CFG.
   Unvisited statements have state None (bottom); visited statements have
   Some env where presence [vid -> c] means [vid] is definitely constant [c]
   along EVERY path from function entry (never address-taken, never global,
   no conflicting branch assignment or reassignment). *)
let compute_reaching_const_outs
    (kf : kernel_function)
    (fundec : fundec) : (int, const_env) Hashtbl.t =
  let stmts = fundec.sallstmts in
  let n = List.length stmts in
  let out_tbl : (int, const_env) Hashtbl.t = Hashtbl.create (n * 2 + 1) in
  if n = 0 then out_tbl
  else
    let entry_opt =
      try Some (Kernel_function.find_first_stmt kf)
      with _ -> (match fundec.sbody.bstmts with s :: _ -> Some s | [] -> None)
    in
    match entry_opt with
    | None -> out_tbl
    | Some entry_stmt ->
      let in_tbl : (int, const_env) Hashtbl.t = Hashtbl.create (n * 2 + 1) in
      let q : stmt Queue.t = Queue.create () in
      let in_q : (int, bool) Hashtbl.t = Hashtbl.create (n * 2 + 1) in
      Hashtbl.replace in_tbl entry_stmt.sid IntMap.empty;
      Queue.push entry_stmt q;
      Hashtbl.replace in_q entry_stmt.sid true;
      let steps = ref 0 in
      let max_steps = (n * 8) + 64 in
      let aborted = ref false in
      while (not (Queue.is_empty q)) && not !aborted do
        incr steps;
        if !steps > max_steps then aborted := true
        else
          let s = Queue.pop q in
          Hashtbl.replace in_q s.sid false;
          match Hashtbl.find_opt in_tbl s.sid with
          | None -> ()
          | Some in_env ->
            let new_out = transfer_const_env in_env s in
            let changed =
              match Hashtbl.find_opt out_tbl s.sid with
              | None -> true
              | Some prev -> not (IntMap.equal Int.equal prev new_out)
            in
            if changed then (
              Hashtbl.replace out_tbl s.sid new_out;
              List.iter (fun succ ->
                let succ_updated =
                  match Hashtbl.find_opt in_tbl succ.sid with
                  | None ->
                    Hashtbl.replace in_tbl succ.sid new_out;
                    true
                  | Some prev_in ->
                    let joined = join_const_env prev_in new_out in
                    if IntMap.equal Int.equal prev_in joined then false
                    else (
                      Hashtbl.replace in_tbl succ.sid joined;
                      true)
                in
                if succ_updated
                   && not (Option.value ~default:false (Hashtbl.find_opt in_q succ.sid))
                then (
                  Hashtbl.replace in_q succ.sid true;
                  Queue.push succ q)
              ) s.succs)
      done;
      if !aborted then Hashtbl.clear out_tbl;
      out_tbl

(* Compute variables with a unique dominating constant value entering [head]
   across ALL non-loop entry predecessors of the loop. *)
let collect_loop_init_consts
    (out_consts : (int, const_env) Hashtbl.t)
    (head : stmt)
    (body_sid_set : (int, unit) Hashtbl.t) : (int, int) Hashtbl.t =
  let entry_preds =
    List.filter (fun p -> not (Hashtbl.mem body_sid_set p.sid)) head.preds
  in
  let joined_opt =
    List.fold_left (fun acc p ->
      match Hashtbl.find_opt out_consts p.sid with
      | None -> acc
      | Some env ->
        match acc with
        | None -> Some env
        | Some prev -> Some (join_const_env prev env)
    ) None entry_preds
  in
  let tbl = Hashtbl.create 8 in
  (match joined_opt with
   | None -> ()
   | Some env -> IntMap.iter (fun vid c -> Hashtbl.replace tbl vid c) env);
  tbl

let extract_exit_bound_from_cond
    (affine_steps : (int, varinfo * int) Hashtbl.t)
    (init_consts : (int, int) Hashtbl.t)
    (cond : exp) : int option =
  match (strip_casts cond).enode with
  | BinOp ((Lt | Le | Gt | Ge | Ne), e1, e2, _) -> (
      let try_pair v_exp c_exp =
        match simple_var_of_exp v_exp, const_int_of_exp c_exp with
        | Some vi, Some limit -> (
            match Hashtbl.find_opt affine_steps vi.vid, Hashtbl.find_opt init_consts vi.vid with
            | Some (_, step), Some start when step <> 0 ->
              let span = abs (limit - start) in
              let step_abs = abs step in
              let iters = (span + step_abs) / step_abs in
              if iters >= 0 && iters <= 100000 then Some iters else None
            | _ -> None)
        | _ -> None
      in
      match try_pair e1 e2 with
      | Some _ as r -> r
      | None -> try_pair e2 e1)
  | _ -> None

let analyze_wto_component
    (kf : kernel_function)
    (out_consts : (int, const_env) Hashtbl.t)
    (switch_body_sids : (int, unit) Hashtbl.t)
    (depth : int)
    (head : stmt)
    (body_wto : stmt Wto.partition)
    (fn_affine_set : (int, unit) Hashtbl.t) : loop_features =
  let body_stmts = head :: Wto.flatten body_wto in
  let body_sid_set = Hashtbl.create (List.length body_stmts * 2 + 1) in
  List.iter (fun s -> Hashtbl.replace body_sid_set s.sid ()) body_stmts;
  let init_consts = collect_loop_init_consts out_consts head body_sid_set in

  let reads = Hashtbl.create 16 in
  let writes = Hashtbl.create 16 in
  let affine_steps = Hashtbl.create 8 in
  let inner_branches = ref 0 in
  let arr_ptr_writes = ref 0 in
  let has_call = ref false in
  let has_bitop = ref false in
  let unsigned_dec_risk = ref false in
  let signed_nonconst_arith = ref false in
  let exit_conds = ref [] in

  List.iter (fun s ->
    collect_stmt_rw reads writes s;
    if (not !has_bitop) && stmt_has_bitop s then has_bitop := true;
    match s.skind with
    | If (cond, _, _, _) ->
      let exits_loop =
        List.exists (fun succ -> not (Hashtbl.mem body_sid_set succ.sid)) s.succs
      in
      if exits_loop then exit_conds := cond :: !exit_conds
      else incr inner_branches
    | Switch _ -> incr inner_branches
    | Instr (Set (lv, rhs, _)) ->
      if lval_is_ptr_or_array lv then incr arr_ptr_writes;
      (match is_affine_self_step lv rhs with
       | Some (vi, step) ->
         Hashtbl.replace affine_steps vi.vid (vi, step);
         Hashtbl.replace fn_affine_set vi.vid ();
         if step < 0 && is_unsigned_int_typ vi.vtype then
           unsigned_dec_risk := true
       | None ->
         if is_signed_int_typ (Cil.typeOfLval lv) then (
           match (strip_casts rhs).enode with
           | BinOp ((PlusA | MinusA | Mult | Shiftlt), _, _, _) ->
             signed_nonconst_arith := true
           | _ -> ()))
    | Instr (Call _) | Instr (Local_init (_, ConsInit _, _)) ->
      has_call := true
    | _ -> ()
  ) body_stmts;

  let loop_carried = ref 0 in
  Hashtbl.iter (fun vid () ->
    if Hashtbl.mem reads vid then incr loop_carried
  ) writes;

  let est_bound_opt =
    List.fold_left (fun acc cond ->
      match acc with
      | Some _ -> acc
      | None -> extract_exit_bound_from_cond affine_steps init_consts cond
    ) None !exit_conds
  in
  let static_bound = Option.is_some est_bound_opt && not !has_call in
  let estimated_bound = Option.value ~default:(-1) est_bound_opt in
  let wrap_risk =
    !unsigned_dec_risk || (!signed_nonconst_arith && not static_bound)
  in
  let is_nat =
    try Loop.is_natural kf head with _ -> false
  in
  let is_in_switch = Hashtbl.mem switch_body_sids head.sid in
  {
    lp_sid = head.sid;
    lp_line = line_of_loc (Cil_datatype.Stmt.loc head);
    lp_nesting_depth = depth;
    lp_is_natural = is_nat;
    lp_static_bound_detectable = static_bound;
    lp_estimated_bound = estimated_bound;
    lp_inner_branch_count = !inner_branches;
    lp_array_or_ptr_writes = !arr_ptr_writes;
    lp_loop_carried_deps = !loop_carried;
    lp_wraparound_risk = wrap_risk;
    lp_stmt_count = List.length body_stmts;
    lp_has_call = !has_call;
    lp_is_in_switch = is_in_switch;
    lp_has_bitop = !has_bitop;
  }

(* Computes shortest CFG distance from [start] backwards to [target_sid],
   bounded by 64 hops. *)
let dist_to_enclosing_head (start : stmt) (head_sid : int) : int =
  if start.sid = head_sid then 0
  else
    let visited = Hashtbl.create 32 in
    let q = Queue.create () in
    Hashtbl.add visited start.sid ();
    Queue.push (start, 0) q;
    let found = ref (-1) in
    while not (Queue.is_empty q) && !found < 0 do
      let (s, d) = Queue.pop q in
      if d < 64 then
        List.iter (fun pred ->
          if pred.sid = head_sid then found := d + 1
          else if not (Hashtbl.mem visited pred.sid) then (
            Hashtbl.add visited pred.sid ();
            Queue.push (pred, d + 1) q)
        ) s.preds
    done;
    !found

(* --- Tarjan SCC over file callgraph for exact recursion detection -------- *)

let compute_recursive_functions
    (all_names : string list)
    (callee_map : (string, string list) Hashtbl.t) : (string, bool) Hashtbl.t =
  let index_counter = ref 0 in
  let indices = Hashtbl.create 64 in
  let lowlink = Hashtbl.create 64 in
  let on_stack = Hashtbl.create 64 in
  let stack = ref [] in
  let is_rec = Hashtbl.create 64 in

  let rec strongconnect v =
    let idx = !index_counter in
    incr index_counter;
    Hashtbl.replace indices v idx;
    Hashtbl.replace lowlink v idx;
    stack := v :: !stack;
    Hashtbl.replace on_stack v true;

    let succs = Option.value ~default:[] (Hashtbl.find_opt callee_map v) in
    List.iter (fun w ->
      if Hashtbl.mem callee_map w then (
        if not (Hashtbl.mem indices w) then (
          strongconnect w;
          let lv = Hashtbl.find lowlink v in
          let lw = Hashtbl.find lowlink w in
          if lw < lv then Hashtbl.replace lowlink v lw
        ) else if Option.value ~default:false (Hashtbl.find_opt on_stack w) then (
          let lv = Hashtbl.find lowlink v in
          let iw = Hashtbl.find indices w in
          if iw < lv then Hashtbl.replace lowlink v iw
        ))
    ) succs;

    if Hashtbl.find lowlink v = Hashtbl.find indices v then (
      let rec pop_scc acc =
        match !stack with
        | [] -> acc
        | w :: rest ->
          stack := rest;
          Hashtbl.replace on_stack w false;
          if String.equal w v then w :: acc
          else pop_scc (w :: acc)
      in
      let scc = pop_scc [] in
      match scc with
      | [ single ] ->
        let self_loop = List.mem single succs in
        Hashtbl.replace is_rec single self_loop
      | many ->
        List.iter (fun n -> Hashtbl.replace is_rec n true) many
    )
  in
  List.iter (fun n ->
    if not (Hashtbl.mem indices n) then strongconnect n
  ) all_names;
  is_rec

(* --- Callgraph BFS depth from entry & transitive defined callees --------- *)

let compute_callgraph_depths
    (entry_opt : string option)
    (all_names : string list)
    (callee_map : (string, string list) Hashtbl.t)
    (addr_taken_map : (string, string list) Hashtbl.t)
    (indirect_map : (string, bool) Hashtbl.t)
    (vaddrof_map : (string, bool) Hashtbl.t) : (string, int) Hashtbl.t =
  let depth_map = Hashtbl.create (List.length all_names * 2 + 1) in
  match entry_opt with
  | None ->
    (* Missing or undefined entry point (e.g. library/single-fn analysis):
       assign depth 0 so reachable-only gates do not falsely disable functions. *)
    List.iter (fun n -> Hashtbl.replace depth_map n 0) all_names;
    depth_map
  | Some entry_name ->
    let q = Queue.create () in
    Hashtbl.replace depth_map entry_name 0;
    Queue.push (entry_name, 0) q;
    let first_indirect_depth = ref None in
    let enqueue_if_new target d =
      if Hashtbl.mem callee_map target && not (Hashtbl.mem depth_map target) then (
        Hashtbl.replace depth_map target d;
        Queue.push (target, d) q)
    in
    let drain_queue () =
      while not (Queue.is_empty q) do
        let (u, d) = Queue.pop q in
        if Option.value ~default:false (Hashtbl.find_opt indirect_map u) then (
          match !first_indirect_depth with
          | None -> first_indirect_depth := Some d
          | Some prev -> if d < prev then first_indirect_depth := Some d);
        let succs = Option.value ~default:[] (Hashtbl.find_opt callee_map u) in
        List.iter (fun v -> enqueue_if_new v (d + 1)) succs;
        let addr_succs = Option.value ~default:[] (Hashtbl.find_opt addr_taken_map u) in
        List.iter (fun v -> enqueue_if_new v (d + 1)) addr_succs
      done
    in
    drain_queue ();
    (* If any reachable function performs an indirect call, any defined
       address-taken function (e.g. dispatch-table callback) is potentially
       reachable through that call. *)
    (match !first_indirect_depth with
     | None -> ()
     | Some ind_d ->
       List.iter (fun n ->
         if Option.value ~default:false (Hashtbl.find_opt vaddrof_map n) then
           enqueue_if_new n (ind_d + 1)
       ) all_names;
       drain_queue ());
    List.iter (fun n ->
      if not (Hashtbl.mem depth_map n) then Hashtbl.replace depth_map n (-1)
    ) all_names;
    depth_map

let compute_transitive_callees
    (all_names : string list)
    (callee_map : (string, string list) Hashtbl.t) : (string, int) Hashtbl.t =
  let trans_map = Hashtbl.create (List.length all_names * 2 + 1) in
  List.iter (fun root ->
    let visited = Hashtbl.create 32 in
    let q = Queue.create () in
    Hashtbl.replace visited root ();
    let count = ref 0 in
    let push_succs u =
      let succs = Option.value ~default:[] (Hashtbl.find_opt callee_map u) in
      List.iter (fun v ->
        if Hashtbl.mem callee_map v && not (Hashtbl.mem visited v) then (
          Hashtbl.replace visited v ();
          incr count;
          Queue.push v q)
      ) succs
    in
    push_succs root;
    while not (Queue.is_empty q) do
      let u = Queue.pop q in
      push_succs u
    done;
    Hashtbl.replace trans_map root !count
  ) all_names;
  trans_map

(* --- Main file-level extraction ------------------------------------------ *)

let extract_file (_file : Cil_types.file) : file_features =
  let (entry_name, entry_kf_defined) =
    try
      let (ekf, _) = Globals.entry_point () in
      (Kernel_function.get_name ekf, Kernel_function.is_definition ekf)
    with _ ->
      (Kernel.MainFunction.get (), false)
  in

  (* First pass: gather all defined kernel_functions in deterministic name order. *)
  let defined_kfs = ref [] in
  Globals.Functions.iter (fun kf ->
    if Kernel_function.is_definition kf then
      defined_kfs := kf :: !defined_kfs
  );
  let kfs =
    List.sort
      (fun a b -> String.compare (Kernel_function.get_name a) (Kernel_function.get_name b))
      !defined_kfs
  in

  (* Pass 1: extract per-function local AST/CFG/WTO metrics and direct callees. *)
  let callee_map : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let caller_map : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let fan_in_map : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let addr_taken_map : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let indirect_map : (string, bool) Hashtbl.t = Hashtbl.create 64 in
  let vaddrof_map : (string, bool) Hashtbl.t = Hashtbl.create 64 in

  let raw_results =
    List.map (fun kf ->
      let name = Kernel_function.get_name kf in
      let kf_id = Kernel_function.get_id kf in
      let kf_vi = Kernel_function.get_vi kf in
      Hashtbl.replace vaddrof_map name kf_vi.vaddrof;
      let fundec = Kernel_function.get_definition kf in
      let fn_loc = Kernel_function.get_location kf in
      let ct = make_counters () in
      let callees_tbl = Hashtbl.create 16 in

      let stmts = fundec.sallstmts in
      let stmt_count = List.length stmts in
      let cfg_edges =
        List.fold_left (fun acc s -> acc + List.length s.succs) 0 stmts
      in
      let cyclomatic = max 1 (cfg_edges - stmt_count + 2) in

      List.iter (fun s ->
        match s.skind with
        | Instr ins -> scan_instr ct callees_tbl ins
        | If (cond, _, _, _) -> scan_exp ct cond
        | Switch (cond, _, _, _) -> scan_exp ct cond
        | Return (Some e, _) -> scan_exp ct e
        | _ -> ()
      ) stmts;

      let out_consts = compute_reaching_const_outs kf fundec in
      let ipdom_info = compute_ipdom stmts in
      let switch_body_sids = collect_switch_body_sids fundec in
      let fn_affine_set = Hashtbl.create 8 in
      let loops_acc = ref [] in
      let max_depth = ref 0 in
      let wto =
        try Wto_statement.wto_of_kf kf with _ -> []
      in
      let rec walk_wto depth part =
        List.iter (function
          | Wto.Node _ -> ()
          | Wto.Component (head, sub) ->
            let d = depth + 1 in
            if d > !max_depth then max_depth := d;
            let lf =
              analyze_wto_component kf out_consts switch_body_sids d head sub fn_affine_set
            in
            loops_acc := lf :: !loops_acc;
            walk_wto d sub
        ) part
      in
      walk_wto 0 wto;
      let loops =
        List.sort (fun a b -> Int.compare a.lp_sid b.lp_sid) !loops_acc
      in

      let branches_acc = ref [] in
      List.iter (fun s ->
        match s.skind with
        | If (cond, _, _, _) ->
          let wto_idx =
            try Wto_statement.wto_index_of_stmt s with _ -> []
          in
          let enc_depth = List.length wto_idx in
          let dist =
            match wto_idx with
            | [] -> -1
            | head :: _ -> dist_to_enclosing_head s head.sid
          in
          let bf = {
            br_sid = s.sid;
            br_line = line_of_loc (Cil_datatype.Stmt.loc s);
            br_is_switch = false;
            br_cond_shape = classify_cond_shape cond;
            br_post_merge_derefs = count_post_merge_derefs ipdom_info s;
            br_dist_to_loop_head = dist;
            br_enclosing_loop_depth = enc_depth;
            br_cond_has_bitwise = exp_has_bitop cond;
            br_cond_has_signed = exp_has_signed cond;
          } in
          branches_acc := bf :: !branches_acc
        | Switch (cond, _, _, _) ->
          let wto_idx =
            try Wto_statement.wto_index_of_stmt s with _ -> []
          in
          let enc_depth = List.length wto_idx in
          let dist =
            match wto_idx with
            | [] -> -1
            | head :: _ -> dist_to_enclosing_head s head.sid
          in
          let bf = {
            br_sid = s.sid;
            br_line = line_of_loc (Cil_datatype.Stmt.loc s);
            br_is_switch = true;
            br_cond_shape = classify_cond_shape cond;
            br_post_merge_derefs = count_post_merge_derefs ipdom_info s;
            br_dist_to_loop_head = dist;
            br_enclosing_loop_depth = enc_depth;
            br_cond_has_bitwise = exp_has_bitop cond;
            br_cond_has_signed = exp_has_signed cond;
          } in
          branches_acc := bf :: !branches_acc
        | _ -> ()
      ) stmts;
      let branches =
        List.sort (fun a b -> Int.compare a.br_sid b.br_sid) !branches_acc
      in

      let callees =
        Hashtbl.fold (fun k () acc -> k :: acc) callees_tbl []
        |> List.sort String.compare
      in
      let addr_taken =
        Hashtbl.fold (fun k () acc -> k :: acc) ct.c_addr_taken []
        |> List.sort String.compare
      in
      Hashtbl.replace callee_map name callees;
      Hashtbl.replace addr_taken_map name addr_taken;
      Hashtbl.replace indirect_map name ct.c_indirect_call;
      List.iter (fun callee ->
        let prev = Option.value ~default:0 (Hashtbl.find_opt fan_in_map callee) in
        Hashtbl.replace fan_in_map callee (prev + 1);
        let prev_callers = Option.value ~default:[] (Hashtbl.find_opt caller_map callee) in
        Hashtbl.replace caller_map callee (name :: prev_callers)
      ) callees;

      let ptr_density =
        float_of_int (ct.c_ptr_arith + ct.c_ptr_deref)
        /. float_of_int (max 1 stmt_count)
      in
      let bitwise_density =
        float_of_int ct.c_bitwise /. float_of_int (max 1 ct.c_total_ops)
      in
      let const_bounded =
        List.fold_left
          (fun acc lp -> if lp.lp_static_bound_detectable then acc + 1 else acc)
          0 loops
      in
      let max_loop_stmt_count =
        List.fold_left (fun acc lp -> max acc lp.lp_stmt_count) 0 loops
      in
      let max_loop_inner_branches =
        List.fold_left (fun acc lp -> max acc lp.lp_inner_branch_count) 0 loops
      in
      let unbounded_loop_count =
        List.fold_left
          (fun acc lp ->
            if lp.lp_is_natural && not lp.lp_static_bound_detectable then acc + 1
            else acc)
          0 loops
      in
      let branch_count = List.length branches in
      let post_merge_deref_branches =
        List.fold_left
          (fun acc br -> if br.br_post_merge_derefs >= 2 then acc + 1 else acc)
          0 branches
      in
      ( name,
        kf_id,
        file_of_loc fn_loc,
        line_of_loc fn_loc,
        callees,
        stmt_count,
        cyclomatic,
        !max_depth,
        ct,
        Hashtbl.length fn_affine_set,
        ptr_density,
        bitwise_density,
        const_bounded,
        max_loop_stmt_count,
        max_loop_inner_branches,
        unbounded_loop_count,
        branch_count,
        post_merge_deref_branches,
        loops,
        branches )
    ) kfs
  in

  let all_names =
    List.map
      (fun (n, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) -> n)
      raw_results
  in
  let rec_map = compute_recursive_functions all_names callee_map in
  let entry_opt =
    if entry_kf_defined && Hashtbl.mem callee_map entry_name then Some entry_name
    else if Hashtbl.mem callee_map entry_name then Some entry_name
    else None
  in
  let depth_map =
    compute_callgraph_depths
      entry_opt all_names callee_map addr_taken_map indirect_map vaddrof_map
  in
  let trans_callees_map = compute_transitive_callees all_names callee_map in

  let functions =
    List.map
      (fun ( name,
             kf_id,
             fn_file,
             fn_line,
             callees,
             stmt_count,
             cyclomatic,
             max_depth,
             ct,
             affine_ivs,
             ptr_density,
             bitwise_density,
             const_bounded,
             max_loop_stmt_count,
             max_loop_inner_branches,
             unbounded_loop_count,
             branch_count,
             post_merge_deref_branches,
             loops,
             branches ) ->
        let callers =
          Option.value ~default:[] (Hashtbl.find_opt caller_map name)
          |> List.sort_uniq String.compare
        in
        let fan_in = Option.value ~default:0 (Hashtbl.find_opt fan_in_map name) in
        let is_rec = Option.value ~default:false (Hashtbl.find_opt rec_map name) in
        let cg_depth = Option.value ~default:0 (Hashtbl.find_opt depth_map name) in
        let cg_trans = Option.value ~default:0 (Hashtbl.find_opt trans_callees_map name) in
        let loop_count = List.length loops in
        let est_cost =
          (float_of_int stmt_count *. (1.0 +. (0.5 *. float_of_int max_depth)))
          +. (10.0 *. float_of_int loop_count)
          +. (2.0 *. float_of_int cyclomatic)
        in
        {
          fn_name = name;
          fn_kf_id = kf_id;
          fn_file;
          fn_line;
          fn_is_entry_point = String.equal name entry_name;
          fn_callees = callees;
          fn_callers = callers;
          fn_stmt_count = stmt_count;
          fn_cyclomatic_complexity = cyclomatic;
          fn_loop_count = loop_count;
          fn_max_loop_nesting_depth = max_depth;
          fn_array_subscripts_1d = ct.c_arr_1d;
          fn_array_subscripts_multid = ct.c_arr_md;
          fn_struct_union_copies = ct.c_struct_copies;
          fn_ptr_arith_count = ct.c_ptr_arith;
          fn_ptr_deref_count = ct.c_ptr_deref;
          fn_ptr_density = ptr_density;
          fn_affine_iv_candidates = affine_ivs;
          fn_bitwise_op_count = ct.c_bitwise;
          fn_bitwise_density = bitwise_density;
          fn_float_op_count = ct.c_float_ops;
          fn_global_read_count = ct.c_glob_reads;
          fn_global_write_count = ct.c_glob_writes;
          fn_callgraph_fan_in = fan_in;
          fn_callgraph_fan_out = List.length callees;
          fn_is_recursive = is_rec;
          fn_has_indirect_call = ct.c_indirect_call;
          fn_scalar_eq_assign_count = ct.c_scalar_eq;
          fn_relational_cond_count = ct.c_rel_cond;
          fn_signed_int_op_count = ct.c_signed_ops;
          fn_const_bounded_loops = const_bounded;
          fn_max_loop_stmt_count = max_loop_stmt_count;
          fn_max_loop_inner_branches = max_loop_inner_branches;
          fn_unbounded_loop_count = unbounded_loop_count;
          fn_branch_count = branch_count;
          fn_post_merge_deref_branches = post_merge_deref_branches;
          fn_callgraph_depth_from_entry = cg_depth;
          fn_callgraph_transitive_callees = cg_trans;
          fn_estimated_cost_score = est_cost;
          fn_loops = loops;
          fn_branches = branches;
        })
      raw_results
  in
  { ff_entry_point = entry_name; ff_functions = functions }

(* --- Deterministic dependency-free JSON serializer ----------------------- *)

let json_escape (buf : Buffer.t) (s : string) : unit =
  Buffer.add_char buf '"';
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c when Char.code c < 0x20 ->
      Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  ) s;
  Buffer.add_char buf '"'

let json_float (buf : Buffer.t) (x : float) : unit =
  if not (Float.is_finite x) then Buffer.add_string buf "0.0"
  else
    let s = Printf.sprintf "%.6f" x in
    (* Trim trailing zeros while preserving at least one decimal digit. *)
    let len = String.length s in
    let rec trim i =
      if i > 1 && s.[i] = '0' && s.[i - 1] <> '.' then trim (i - 1)
      else i + 1
    in
    Buffer.add_substring buf s 0 (trim (len - 1))

let json_bool (buf : Buffer.t) (b : bool) : unit =
  Buffer.add_string buf (if b then "true" else "false")

let json_str_list (buf : Buffer.t) (xs : string list) : unit =
  Buffer.add_char buf '[';
  List.iteri (fun i s ->
    if i > 0 then Buffer.add_string buf ", ";
    json_escape buf s
  ) xs;
  Buffer.add_char buf ']'

let json_loop (buf : Buffer.t) (lp : loop_features) : unit =
  Buffer.add_string buf "{";
  Buffer.add_string buf "\"sid\": "; Buffer.add_string buf (string_of_int lp.lp_sid);
  Buffer.add_string buf ", \"line\": "; Buffer.add_string buf (string_of_int lp.lp_line);
  Buffer.add_string buf ", \"nesting_depth\": "; Buffer.add_string buf (string_of_int lp.lp_nesting_depth);
  Buffer.add_string buf ", \"is_natural\": "; json_bool buf lp.lp_is_natural;
  Buffer.add_string buf ", \"static_bound_detectable\": "; json_bool buf lp.lp_static_bound_detectable;
  Buffer.add_string buf ", \"estimated_bound\": "; Buffer.add_string buf (string_of_int lp.lp_estimated_bound);
  Buffer.add_string buf ", \"inner_branch_count\": "; Buffer.add_string buf (string_of_int lp.lp_inner_branch_count);
  Buffer.add_string buf ", \"array_or_ptr_writes\": "; Buffer.add_string buf (string_of_int lp.lp_array_or_ptr_writes);
  Buffer.add_string buf ", \"loop_carried_deps\": "; Buffer.add_string buf (string_of_int lp.lp_loop_carried_deps);
  Buffer.add_string buf ", \"wraparound_risk\": "; json_bool buf lp.lp_wraparound_risk;
  Buffer.add_string buf ", \"stmt_count\": "; Buffer.add_string buf (string_of_int lp.lp_stmt_count);
  Buffer.add_string buf ", \"has_call\": "; json_bool buf lp.lp_has_call;
  Buffer.add_string buf ", \"is_in_switch\": "; json_bool buf lp.lp_is_in_switch;
  Buffer.add_string buf ", \"has_bitop\": "; json_bool buf lp.lp_has_bitop;
  Buffer.add_char buf '}'

let json_branch (buf : Buffer.t) (br : branch_features) : unit =
  Buffer.add_string buf "{";
  Buffer.add_string buf "\"sid\": "; Buffer.add_string buf (string_of_int br.br_sid);
  Buffer.add_string buf ", \"line\": "; Buffer.add_string buf (string_of_int br.br_line);
  Buffer.add_string buf ", \"is_switch\": "; json_bool buf br.br_is_switch;
  Buffer.add_string buf ", \"cond_shape\": "; json_escape buf (cond_shape_to_string br.br_cond_shape);
  Buffer.add_string buf ", \"cond_shape_code\": "; Buffer.add_string buf (string_of_int (cond_shape_to_int br.br_cond_shape));
  Buffer.add_string buf ", \"post_merge_derefs\": "; Buffer.add_string buf (string_of_int br.br_post_merge_derefs);
  Buffer.add_string buf ", \"dist_to_loop_head\": "; Buffer.add_string buf (string_of_int br.br_dist_to_loop_head);
  Buffer.add_string buf ", \"enclosing_loop_depth\": "; Buffer.add_string buf (string_of_int br.br_enclosing_loop_depth);
  Buffer.add_string buf ", \"cond_has_bitwise\": "; json_bool buf br.br_cond_has_bitwise;
  Buffer.add_string buf ", \"cond_has_signed\": "; json_bool buf br.br_cond_has_signed;
  Buffer.add_char buf '}'

let json_func (buf : Buffer.t) (f : func_features) : unit =
  let vec = feature_vector_of_func f in
  Buffer.add_string buf "    {\n";
  Buffer.add_string buf "      \"name\": "; json_escape buf f.fn_name; Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"kf_id\": "; Buffer.add_string buf (string_of_int f.fn_kf_id); Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"file\": "; json_escape buf f.fn_file; Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"line\": "; Buffer.add_string buf (string_of_int f.fn_line); Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"is_entry_point\": "; json_bool buf f.fn_is_entry_point; Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"callees\": "; json_str_list buf f.fn_callees; Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"callers\": "; json_str_list buf f.fn_callers; Buffer.add_string buf ",\n";
  Buffer.add_string buf "      \"features\": {";
  Array.iteri (fun i fname ->
    if i > 0 then Buffer.add_string buf ", ";
    json_escape buf fname;
    Buffer.add_string buf ": ";
    json_float buf vec.(i)
  ) function_feature_names;
  Buffer.add_string buf "},\n";
  Buffer.add_string buf "      \"feature_vector\": [";
  Array.iteri (fun i v ->
    if i > 0 then Buffer.add_string buf ", ";
    json_float buf v
  ) vec;
  Buffer.add_string buf "],\n";
  Buffer.add_string buf "      \"loops\": [";
  List.iteri (fun i lp ->
    if i > 0 then Buffer.add_string buf ", ";
    json_loop buf lp
  ) f.fn_loops;
  Buffer.add_string buf "],\n";
  Buffer.add_string buf "      \"branches\": [";
  List.iteri (fun i br ->
    if i > 0 then Buffer.add_string buf ", ";
    json_branch buf br
  ) f.fn_branches;
  Buffer.add_string buf "]\n";
  Buffer.add_string buf "    }"

let to_json_string ~(extract_ms : float) (ff : file_features) : string =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "{\n";
  Buffer.add_string buf "  \"schema_version\": \"2.0\",\n";
  Buffer.add_string buf "  \"kind\": \"cil_native_features\",\n";
  Buffer.add_string buf "  \"entry_point\": "; json_escape buf ff.ff_entry_point; Buffer.add_string buf ",\n";
  Buffer.add_string buf "  \"extract_ms\": "; json_float buf extract_ms; Buffer.add_string buf ",\n";
  Buffer.add_string buf "  \"feature_names\": [";
  Array.iteri (fun i n ->
    if i > 0 then Buffer.add_string buf ", ";
    json_escape buf n
  ) function_feature_names;
  Buffer.add_string buf "],\n";
  Buffer.add_string buf "  \"functions\": [\n";
  List.iteri (fun i f ->
    if i > 0 then Buffer.add_string buf ",\n";
    json_func buf f
  ) ff.ff_functions;
  Buffer.add_string buf "\n  ]\n}\n";
  Buffer.contents buf

let write_json_file ~(path : string) ~(extract_ms : float) (ff : file_features) : unit =
  let content = to_json_string ~extract_ms ff in
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
    output_string oc content)
