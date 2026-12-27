(* verified-sign: thin Eva domain adapter backed by InoutSign_core + SignCexp
   (../../../inout-sign-verified/rocq/extracted/) and shared Dropin_bridge
   weak hash-consing over HptmapVerified canonical Patricia trees.
   See ../../TCB_AUDIT.md, section "verified-sign". *)

open Frama_c_kernel
open Eva
module C = Inout_sign_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Eval_typ = Eva__Eval_typ
module Alarmset = Eva__Alarmset

(* Values: 8-element canonical sign pool *)
let sign_pool : C.sign array =
  Array.init 8 (fun i -> { C.s_pos = (i land 4) <> 0; s_zero = (i land 2) <> 0; s_neg = (i land 1) <> 0 })
let intern_sign (a : C.sign) = sign_pool.(C.api_sc_sign_code a)
let sign_top = intern_sign C.s_top and sign_zero = intern_sign C.s_zerov
let opt_sign_to_bottom = function None -> `Bottom | Some v -> `Value (intern_sign v)
let truth_of_core = function C.STFalse -> `False | C.STUnknown s -> `Unknown (intern_sign s) | C.STTrue -> `True
let backward_of_core = function None -> `Bottom | Some (l, r) -> `Value (Option.map intern_sign l, Option.map intern_sign r)

let sign_pretty fmt (a : C.sign) = match a.C.s_pos, a.C.s_zero, a.C.s_neg with
  | true, true, true -> Format.pp_print_string fmt "TopSign"
  | false, false, false -> Format.pp_print_string fmt "BottomSign"
  | pos, zero, neg -> Format.fprintf fmt "%s%s%s" (if neg then "<0" else "") (if zero then "0" else "") (if pos then ">0" else "")

let irange_of_range (r : Eval_typ.integer_range) = { C.ir_bits = Z.of_int r.Eval_typ.i_bits; ir_signed = r.Eval_typ.i_signed }
let scalar_of_typ = function Eval_typ.TSInt r -> C.TSInt (irange_of_range r) | _ -> C.TSOther
let irange_of_ctyp t = Option.map (fun (bits, signed, _) -> { C.ir_bits = bits; ir_signed = signed }) (B.classify_int_typ t)

let binop_of = function
  | Eva_ast.PlusA -> C.BPlusA | Eva_ast.MinusA -> C.BMinusA | Eva_ast.Mult -> C.BMult
  | Eva_ast.Div -> C.BDiv | Eva_ast.Mod -> C.BMod | Eva_ast.Shiftlt -> C.BShiftlt | Eva_ast.Shiftrt -> C.BShiftrt
  | Eva_ast.Lt -> C.BLt | Eva_ast.Gt -> C.BGt | Eva_ast.Le -> C.BLe | Eva_ast.Ge -> C.BGe
  | Eva_ast.Eq -> C.BEq | Eva_ast.Ne -> C.BNe | Eva_ast.BAnd -> C.BBAnd | Eva_ast.BXor -> C.BBXor | Eva_ast.BOr -> C.BBOr
  | Eva_ast.LAnd -> C.BLAnd | Eva_ast.LOr -> C.BLOr | _ -> C.BOther
let unop_of = function Eva_ast.Neg -> C.UNeg | Eva_ast.BNot -> C.UBNot | Eva_ast.LNot -> C.ULNot

module Value = struct
  include Datatype.Make (struct
    include Datatype.Serializable_undefined
    type t = C.sign
    let name = "Verified_sign.Value" and reprs = [ sign_top ]
    let compare a b = C.api_sc_sign_cmp a b and equal a b = a == b || C.sign_eqb a b
    let hash a = C.api_sc_sign_code a and copy = Datatype.identity and rehash = intern_sign and pretty = sign_pretty
  end)
  let pretty_typ _ = pretty
  type context = unit
  let context = Abstract_context.Leaf (module Unit_context) and top = sign_top and zero = sign_zero and top_int = sign_top
  let is_included a b = a == b || C.s_is_included a b and join a b = intern_sign (C.s_join a b) and narrow a b = opt_sign_to_bottom (C.s_narrow a b)
  let inject_int _typ i = intern_sign (C.inject_int i)
  let constant _ _ c = intern_sign (C.api_sc_constant (match c with Eva_ast.CInt64 (i, _, _) -> Some i | _ -> None))
  let resolve_functions _ = `Top, true and replace_base _ t = t and assume_non_zero v = truth_of_core (C.assume_non_zero v)
  let assume_bounded _ _ v = `Unknown v and assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v and assume_aligned _ v = `Unknown v and assume_comparable _ v1 v2 = `Unknown (v1, v2)
  let forward_unop _ typ op v = B.to_value (intern_sign (C.api_sc_forward_unop (irange_of_ctyp typ) (unop_of op) v))
  let forward_binop _ _ op v1 v2 = opt_sign_to_bottom (C.forward_binop (binop_of op) v1 v2)
  let rewrap_integer _ range v = intern_sign (C.rewrap_integer (irange_of_range range) v)
  let forward_cast _ ~src_type ~dst_type v = B.to_value (intern_sign (C.forward_cast (scalar_of_typ src_type) (scalar_of_typ dst_type) v))
  let backward_binop _ ~input_type:_ ~resulting_type:_ op ~left ~right ~result = backward_of_core (C.backward_binop (binop_of op) left right result)
  let backward_unop _ ~typ_arg:_ _ ~arg:_ ~res:_ = `Value None and backward_cast _ ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ = `Value None
  let key = Eva__Structure.Key_Value.create_key "verified_sign_values"
end

(* Weak hash-consing via Dropin_bridge *)
type state = C.sign C.state
module Pt = B.Make_ptree_hc_family (struct
  type 'a t = 'a C.ptree
  let empty = C.Empty and is_empty = function C.Empty -> true | _ -> false
  let leaf k v = C.Leaf (k, v) and branch p m l r = C.Branch (p, m, l, r)
  let case n ~on_empty ~on_leaf ~on_branch = match n with
    | C.Empty -> on_empty () | C.Leaf (k, v) -> on_leaf k v | C.Branch (p, m, l, r) -> on_branch p m l r
end)

let sign_leaf_hash (v : C.sign) = (if v.C.s_pos then 4 else 0) lor (if v.C.s_zero then 2 else 0) lor (if v.C.s_neg then 1 else 0)
module Tree_hc = Pt.Make (struct type t = C.sign let eq = ( == ) and hash = sign_leaf_hash and intern_val = intern_sign and size = 8192 end)
module Pset_hc = B.Make_pset_cache (struct
  type pset = C.pset let name = "Verified_sign.Pset_hc" and empty = C.api_ps_empty and add b s = C.api_ps_add b s and base_id = G.zid and initial_size = 1024
end)

module State = B.Make_domain_state (struct
  type t = state
  let datatype_name = "Verified_sign.State" and domain_name = "verified-sign" and top = C.api_sm_top and reprs = [ C.api_sm_top ]
  let equal a b = a == b and compare a b = if a == b then 0 else Int.compare (Tree_hc.tag_of a) (Tree_hc.tag_of b)
  let hash = Tree_hc.tag_of and copy = Datatype.identity and rehash = Tree_hc.rehash_tree
  let pretty fmt s = Format.fprintf fmt "@[<v>%a@]"
    (Format.pp_print_list (fun f (k, v) -> Format.fprintf f "%a -> %a" G.pretty_zid k sign_pretty v)) (C.api_sm_bindings s)
end)

let env_of_bits a = List.filter_map (function
  | Base.Var (vi, Base.Known (_, max)) as b ->
    let t = vi.Cil_types.vtype in
    Some (G.zid b, { C.vi_size = Z.succ max; vi_typ = G.typ_id t; vi_tracked = Ast_types.C.is_integral t; vi_volatile = Ast_types.C.is_volatile t })
  | _ -> None) (G.bases_of_bits a)

let sloc_of loc =
  let l = Precise_locs.imprecise_location loc in
  let sl_addr = match G.view_of_bits l.Locations.addr with G.View_top_all -> C.ATopAll | G.View_top_bases ls -> C.ATopBases ls | G.View_map m -> C.AMap m in
  (env_of_bits l.Locations.addr, { C.sl_addr; sl_size = G.size_of_int_base l.Locations.size })

let loc_entry loc typ v =
  let env, sl = sloc_of loc in
  { C.sc_le_env = env; sc_le_loc = sl; sc_le_typ = G.typ_id typ; sc_le_val = Option.map intern_sign (B.bottom_to_opt v) }

let mem_find loc typ st = let env, sl = sloc_of loc in intern_sign (C.api_sc_find_hc env sl (G.typ_id typ) st)

let valuation_entries valuation =
  List.rev (valuation.Abstract_domain.fold (fun (expr : Eva_ast.exp) record acc -> match expr.node with
    | Eva_ast.Lval lv -> (match valuation.Abstract_domain.find_loc lv with
        | `Value { Eval.loc; _ } when Precise_locs.cardinal_zero_or_one loc -> loc_entry loc lv.Eva_ast.typ record.Eval.value.Eval.v :: acc | _ -> acc)
    | _ -> acc) [])

let warn_collision what = Eva__Self.warning ~once:true "verified-sign: %s: base substitution collision, state dropped to top" what
module Caches = B.Make_domain_caches_narrow (struct type t = state and narrow_res = state option let name = "Verified_sign" and equal a b = a == b and hash = Tree_hc.tag_of end)
let is_top_right _ b = b == C.Empty

module Domain = struct
  include State
  include Domain_builder.Complete (State)
  type nonrec state = state and value = Value.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Abstract_value.Leaf (module Value) and location_dependencies = Main_locations.ploc and top = C.api_sm_top
  let is_included a b = Caches.Inc.merge_reflexive_or is_top_right true (C.api_sm_is_included_hc Tree_hc.phys_eq ( == )) a b
  let join a b = Caches.Join.merge_idempotent_with Fun.id (C.api_sm_join_hc Tree_hc.intern Tree_hc.phys_eq ( == )) a b
  let widen _kf _stmt a b = Caches.Widen.merge (C.api_sm_widen_hc Tree_hc.intern Tree_hc.phys_eq ( == )) a b
  let narrow a b = B.opt_to_bottom (Caches.Narrow.merge_idempotent_with Option.some (C.api_sm_narrow_hc Tree_hc.intern Tree_hc.phys_eq ( == )) a b)
  let extract_lval ~oracle:_ _ state lv loc = `Value (mem_find loc lv.Eva_ast.typ state, None), Alarmset.all
  let extract_expr ~oracle:_ _ _ _ = `Value (Value.top, None), Alarmset.all
  let backward_location state lval loc _ = `Value (loc, mem_find loc lval.Eva_ast.typ state)
  let update valuation state = B.to_value (C.api_sc_bind_entries_hc Tree_hc.intern (valuation_entries valuation) state)
  let assume ~pos:_ _ _ = update

  let assign ~pos:_ lv _ value valuation state =
    let env, sl = sloc_of lv.Eval.lloc and ov = Option.map intern_sign (B.bottom_to_opt (Eval.value_assigned value)) in
    B.to_value (C.api_sc_assign_hc Tree_hc.intern (valuation_entries valuation) env sl (G.typ_id lv.Eval.lval.Eva_ast.typ) ov state)

  let start_call ~pos:_ (call : (location, value) Eval.call) recursion _valuation state =
    let rec_opt = Option.map (fun (r : Eval.recursion) -> (G.zids_of_varinfos r.Eval.withdrawal, B.recursion_subst_zids r)) recursion in
    let args = List.map (fun (a : (location, value) Eval.argument) ->
      loc_entry (Main_locations.PLoc.eval_varinfo a.Eval.formal) a.Eval.formal.Cil_types.vtype (Eval.value_assigned a.Eval.avalue)) call.Eval.arguments in
    let st', collided = C.api_sc_start_call_hc Tree_hc.intern rec_opt args state in
    if collided then warn_collision "start_recursive_call"; B.to_value st'

  let finalize_call ~pos:_ _ recursion ~pre ~post =
    let rec_opt = Option.map (fun (r : Eval.recursion) -> (Pset_hc.of_hptset r.Eval.base_withdrawal, B.recursion_subst_zids r)) recursion in
    let st', collided = C.api_sc_finalize_call_hc Tree_hc.intern Tree_hc.phys_eq rec_opt pre post in
    if collided then warn_collision "finalize_recursive_call"; B.to_value st'

  let show_expr valuation state fmt (expr : Eva_ast.exp) = match expr.node with
    | Eva_ast.Lval lv -> (match valuation.Abstract_domain.find_loc lv with `Top -> () | `Value { Eval.loc; _ } -> Value.pretty fmt (mem_find loc lv.Eva_ast.typ state))
    | _ -> ()

  let enter_scope _ _ state = state and leave_scope _ vars state = C.api_sm_remove_variables_hc Tree_hc.intern (G.zids_of_varinfos vars) state
  let logic_assign _ location state = C.api_sm_remove_hc Tree_hc.intern (snd (sloc_of location)) state
  let empty () = C.api_sm_top and initialize_variable = B.default_init_var and initialize_variable_using_type = B.default_init_var_type
  let relate _ _ = Base.SetLattice.empty
  let filter bases state = C.api_sm_filter_shape_hc Tree_hc.intern (Pset_hc.of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by = C.api_sm_overwrite_shape_hc Tree_hc.intern Tree_hc.phys_eq (Pset_hc.of_hptset bases) on by
  let reuse bases ~current_input ~previous_output = C.api_sm_reuse_shape_hc Tree_hc.intern Tree_hc.phys_eq (Pset_hc.of_hptset bases) current_input previous_output
end

let registered =
  Eva.Domain.register ~name:"verified-sign"
    ~descr:"Sign domain whose lattice, transfer functions and memory are the \
            extracted, Rocq-verified InoutSign_core on HptmapVerified."
    ~priority:4 (module Domain)
