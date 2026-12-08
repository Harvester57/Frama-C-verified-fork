(* verified-sign: an Eva abstract domain whose value lattice, forward and
   backward transfer functions, and whole memory abstraction (store, find,
   join, inclusion, meet, scopes, recursion, Mem_exec) are the extracted
   InoutSign_core (../../../inout-sign-verified/rocq/extracted/).

   This file is unverified glue. It mirrors the structure of Frama-C's
   native [Sign_domain] over [Simple_memory] (Frama-C 34.0~beta,
   src/plugins/eva/domains/{sign_domain,simple_memory}.ml, LGPL-2.1, CEA), but
   every decision about abstract values and states is delegated to the
   extracted core. See ../../TCB_AUDIT.md, section "verified-sign". *)

open Frama_c_kernel
open Eva
module C = Inout_sign_core_rocq
module G = Dropin_glue
module Eval_typ = Eva__Eval_typ
module Alarmset = Eva__Alarmset

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

(* ------------------------------------------------------------------------ *)
(* Values                                                                   *)
(* ------------------------------------------------------------------------ *)

let sign_compare (a : C.sign) (b : C.sign) =
  Stdlib.compare (a.C.s_pos, a.C.s_zero, a.C.s_neg) (b.C.s_pos, b.C.s_zero, b.C.s_neg)

let sign_hash (a : C.sign) =
  (if a.C.s_pos then 4 else 0) + (if a.C.s_zero then 2 else 0)
  + if a.C.s_neg then 1 else 0

let sign_pretty fmt (a : C.sign) =
  if C.sign_eqb a C.s_top then Format.pp_print_string fmt "TopSign"
  else if C.sign_eqb a C.s_empty then Format.pp_print_string fmt "BottomSign"
  else
    Format.fprintf fmt "%s%s%s"
      (if a.C.s_neg then "<0" else "")
      (if a.C.s_zero then "0" else "")
      (if a.C.s_pos then ">0" else "")

let irange_of_range (r : Eval_typ.integer_range) : C.irange =
  { C.ir_bits = Z.of_int r.Eval_typ.i_bits; ir_signed = r.Eval_typ.i_signed }

let scalar_of_typ (t : Eval_typ.scalar_typ) : C.scalar_typ =
  match t with
  | Eval_typ.TSInt r -> C.TSInt (irange_of_range r)
  | _ -> C.TSOther

let irange_of_ctyp (t : Cil_types.typ) : C.irange option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    Some { C.ir_bits = Z.of_int (Cil.bitsSizeOfInt ik); ir_signed = Cil.isSigned ik }
  | _ -> None

let binop_of (op : Eva_ast.binop) : C.binop =
  match op with
  | Eva_ast.PlusA -> C.BPlusA
  | Eva_ast.MinusA -> C.BMinusA
  | Eva_ast.Mult -> C.BMult
  | Eva_ast.Div -> C.BDiv
  | Eva_ast.Mod -> C.BMod
  | Eva_ast.Shiftlt -> C.BShiftlt
  | Eva_ast.Shiftrt -> C.BShiftrt
  | Eva_ast.Lt -> C.BLt
  | Eva_ast.Gt -> C.BGt
  | Eva_ast.Le -> C.BLe
  | Eva_ast.Ge -> C.BGe
  | Eva_ast.Eq -> C.BEq
  | Eva_ast.Ne -> C.BNe
  | Eva_ast.BAnd -> C.BBAnd
  | Eva_ast.BXor -> C.BBXor
  | Eva_ast.BOr -> C.BBOr
  | Eva_ast.LAnd -> C.BLAnd
  | Eva_ast.LOr -> C.BLOr
  | _ -> C.BOther

let opt_to_bottom = function None -> `Bottom | Some v -> `Value v

module Value = struct
  include Datatype.Make (struct
      include Datatype.Serializable_undefined
      type t = C.sign
      let name = "Verified_sign.Value"
      let reprs = [ C.s_top ]
      let compare = sign_compare
      let equal = C.sign_eqb
      let hash = sign_hash
      let pretty = sign_pretty
    end)

  let pretty_typ _ = pretty
  type context = unit
  let context = Abstract_context.Leaf (module Unit_context)

  let top = C.s_top
  let is_included a b = (fast_path && a == b) || C.s_is_included a b
  let join a b = if fast_path && a == b then a else C.s_join a b
  let narrow a b = opt_to_bottom (C.s_narrow a b)
  let zero = C.s_zerov
  let top_int = C.s_top
  let inject_int _typ i = C.inject_int i

  let constant _context _expr = function
    | Eva_ast.CInt64 (i, _, _) -> C.inject_int i
    | _ -> C.s_top

  let resolve_functions _ = `Top, true
  let replace_base _substitution t = t

  let assume_non_zero v =
    match C.assume_non_zero v with
    | C.STFalse -> `False
    | C.STUnknown s -> `Unknown s
    | C.STTrue -> `True

  (* The core models no reduction for these properties; like the native
     domain, the adapter answers Unknown with the value unchanged. *)
  let assume_bounded _ _ v = `Unknown v
  let assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v
  let assume_aligned _ v = `Unknown v
  let assume_comparable _ v1 v2 = `Unknown (v1, v2)

  let forward_unop _context typ (op : Eva_ast.unop) v =
    match op with
    | Eva_ast.Neg -> `Value (C.neg_unop v)
    | Eva_ast.BNot -> `Value (C.bitwise_not (irange_of_ctyp typ) v)
    | Eva_ast.LNot -> `Value (C.logical_not v)

  let forward_binop _context _typ op v1 v2 =
    opt_to_bottom (C.forward_binop (binop_of op) v1 v2)

  let rewrap_integer _context range v = C.rewrap_integer (irange_of_range range) v

  let forward_cast _context ~src_type ~dst_type v =
    `Value (C.forward_cast (scalar_of_typ src_type) (scalar_of_typ dst_type) v)

  let backward_binop _ctx ~input_type:_ ~resulting_type:_ op ~left ~right ~result =
    opt_to_bottom (C.backward_binop (binop_of op) left right result)

  let backward_unop _context ~typ_arg:_ _op ~arg:_ ~res:_ = `Value None
  let backward_cast _context ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ = `Value None

  let key = Eva__Structure.Key_Value.create_key "verified_sign_values"
end

(* ------------------------------------------------------------------------ *)
(* Memory: the extracted Simple_memory model                                *)
(* ------------------------------------------------------------------------ *)

let vops = C.sign_vops

type state = C.sign C.state

(* The core's state is a balanced search tree whose shape is not canonical;
   its bindings, enumerated by the core in increasing base order, are. *)
let canon (s : state) = C.sm_bindings s

let rec compare_bindings l1 l2 =
  match l1, l2 with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | (k1, v1) :: t1, (k2, v2) :: t2 ->
    let c = Z.compare k1 k2 in
    if c <> 0 then c
    else
      let c = sign_compare v1 v2 in
      if c <> 0 then c else compare_bindings t1 t2

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = state
      let name = "Verified_sign.State"
      let reprs = [ C.sm_top ]
      let compare a b = compare_bindings (canon a) (canon b)
      let equal a b = compare a b = 0
      let hash s =
        List.fold_left (fun acc (k, v) -> (acc * 31) + (Z.hash k * 7) + sign_hash v)
          17 (canon s)
      let pretty fmt s =
        Format.fprintf fmt "@[<v>%a@]"
          (Format.pp_print_list (fun fmt (k, v) ->
               Format.fprintf fmt "%a -> %a" G.pretty_zid k sign_pretty v))
          (canon s)
    end)
  let name = "verified-sign"
  let top = C.sm_top
end

(* Per-call environment: the variable information the core needs for the
   bases of one location ([covers_base]). Only plain variables with a known
   validity are described, as in the native Simple_memory. *)
let env_of_bits (a : Addresses.Bits.t) : C.env =
  List.filter_map
    (fun b ->
       match b with
       | Base.Var (vi, Base.Known (_, max)) ->
         let t = vi.Cil_types.vtype in
         Some
           ( G.zid b,
             { C.vi_size = Z.succ max;
               vi_typ = G.typ_id t;
               vi_tracked = Ast_types.C.is_integral t;
               vi_volatile = Ast_types.C.is_volatile t } )
       | _ -> None)
    (G.bases_of_bits a)

let addr_of_view = function
  | G.View_top_all -> C.ATopAll
  | G.View_top_bases l -> C.ATopBases l
  | G.View_map m -> C.AMap m

let sloc_of (loc : Precise_locs.precise_location) =
  let l = Precise_locs.imprecise_location loc in
  ( env_of_bits l.Locations.addr,
    { C.sl_addr = addr_of_view (G.view_of_bits l.Locations.addr);
      sl_size = G.size_of_int_base l.Locations.size } )

let mem_find loc typ st =
  let env, sl = sloc_of loc in
  C.sm_find_loc vops env sl (G.typ_id typ) st

let mem_add loc typ v st =
  let env, sl = sloc_of loc in
  C.sm_add vops env sl (G.typ_id typ) v st

let mem_remove loc st =
  let _, sl = sloc_of loc in
  C.sm_remove_loc_fixed sl st

let mem_remove_variables vars st = C.sm_remove_variables (G.zids_of_varinfos vars) st

(* [recursion.substitution] is the varinfo form of [base_substitution]
   (Eval.recursion documents them as the same substitution). *)
let subst_of (r : Eval.recursion) : (Z.t * Z.t) list =
  List.map (fun (v, v') -> (G.zid_of_varinfo v, G.zid_of_varinfo v')) r.Eval.substitution

let warn_collision what =
  Eva__Self.warning ~once:true
    "verified-sign: %s: base substitution collision, state dropped to top" what

(* ------------------------------------------------------------------------ *)
(* The domain                                                               *)
(* ------------------------------------------------------------------------ *)

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type nonrec state = state
  type value = Value.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Abstract_value.Leaf (module Value)
  let location_dependencies = Main_locations.ploc

  let top = C.sm_top
  let is_included a b = (fast_path && a == b) || C.sm_is_included vops a b
  let join a b = if fast_path && a == b then a else C.sm_join vops a b
  (* The value lattice is finite: join is a widening. *)
  let widen _kf _stmt a b = join a b
  let narrow a b = opt_to_bottom (C.sm_narrow vops a b)

  let extract_lval ~oracle:_ _context state lv loc =
    `Value (mem_find loc lv.Eva_ast.typ state, None), Alarmset.all

  let extract_expr ~oracle:_ _context _state _expr =
    `Value (Value.top, None), Alarmset.all

  let backward_location state lval loc _value =
    `Value (loc, mem_find loc lval.Eva_ast.typ state)

  let bind_loc loc typ v state =
    match v with
    | `Value v -> mem_add loc typ v state
    | `Bottom -> mem_remove loc state

  let assume_exp valuation expr record state =
    match (expr : Eva_ast.exp).node with
    | Eva_ast.Lval lv -> begin
        match valuation.Abstract_domain.find_loc lv with
        | `Top -> state
        | `Value { Eval.loc; _ } ->
          if Precise_locs.cardinal_zero_or_one loc
          then bind_loc loc lv.Eva_ast.typ record.Eval.value.Eval.v state
          else state
      end
    | _ -> state

  let assume_valuation valuation state =
    valuation.Abstract_domain.fold (assume_exp valuation) state

  let assign ~pos:_ lv _expr value valuation state =
    let state = assume_valuation valuation state in
    let value = Eval.value_assigned value in
    `Value (bind_loc lv.Eval.lloc lv.Eval.lval.Eva_ast.typ value state)

  let update valuation state = `Value (assume_valuation valuation state)
  let assume ~pos:_ _expr _pos = update

  let start_recursive_call (recursion : Eval.recursion) state =
    match
      C.sm_start_recursive_call
        (G.zids_of_varinfos recursion.Eval.withdrawal)
        (subst_of recursion)
        state
    with
    | Some s -> s
    | None -> warn_collision "start_recursive_call"; C.sm_top

  let start_call ~pos:_ (call : (Precise_locs.precise_location, Value.t) Eval.call)
      recursion _valuation state =
    let state = Option.fold ~some:(fun r -> start_recursive_call r state) ~none:state recursion in
    let bind_argument state (argument : (Precise_locs.precise_location, Value.t) Eval.argument) =
      let formal = argument.Eval.formal in
      let loc = Main_locations.PLoc.eval_varinfo formal in
      bind_loc loc formal.Cil_types.vtype (Eval.value_assigned argument.Eval.avalue) state
    in
    `Value (List.fold_left bind_argument state call.Eval.arguments)

  let finalize_call ~pos:_ _call recursion ~pre ~post =
    match recursion with
    | None -> `Value post
    | Some (r : Eval.recursion) ->
      (* Eva hands finalize_call the reverted record (Recursion.revert in
         transfer_stmt.ml: copy -> original), while the core's
         sm_finalize_recursive_call reverts the start-call substitution
         itself: give it back the original -> copy direction. *)
      let start_subst = List.map (fun (a, b) -> (b, a)) (subst_of r) in
      (match
         C.sm_finalize_recursive_call
           (G.zids_of_hptset r.Eval.base_withdrawal)
           start_subst
           pre post
       with
       | Some s -> `Value s
       | None -> warn_collision "finalize_recursive_call"; `Value C.sm_top)

  let show_expr valuation state fmt expr =
    match (expr : Eva_ast.exp).node with
    | Eva_ast.Lval lval -> begin
        match valuation.Abstract_domain.find_loc lval with
        | `Top -> ()
        | `Value { Eval.loc; _ } -> Value.pretty fmt (mem_find loc lval.Eva_ast.typ state)
      end
    | _ -> ()

  let enter_scope _kind _vars state = state
  let leave_scope _kf vars state = mem_remove_variables vars state
  let logic_assign _assign location state = mem_remove location state

  let empty () = C.sm_top
  let initialize_variable _lval _location ~initialized:_ _value state = state
  let initialize_variable_using_type _kind _varinfo state = state

  let relate _bases _state = Base.SetLattice.empty
  let filter bases state = C.sm_inter_with_shape (G.zids_of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by = C.sm_overwrite (G.zids_of_hptset bases) on by
  let reuse bases ~current_input ~previous_output =
    C.sm_reuse (G.zids_of_hptset bases) current_input previous_output
end

let registered =
  Eva.Domain.register ~name:"verified-sign"
    ~descr:"Sign domain whose lattice, transfer functions and memory are the \
            extracted, Rocq-verified InoutSign_core."
    ~priority:4 (module Domain)
