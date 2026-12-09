(* verified-sign: an Eva abstract domain whose value lattice, forward and
   backward transfer functions, and whole memory abstraction (store, find,
   join, inclusion, meet, scopes, recursion, Mem_exec) are the extracted
   InoutSign_core (../../../inout-sign-verified/rocq/extracted/), backed by
   HptmapVerified canonical Patricia trees with weak hash-consing and O(1)
   Rocq-verified fast_eq subtree short-circuiting.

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

let phys_eq (a : 'a) (b : 'a) : bool = a == b

(* ------------------------------------------------------------------------ *)
(* Values: 8-element canonical sign pool                                    *)
(* ------------------------------------------------------------------------ *)

let sign_hash (a : C.sign) =
  (if a.C.s_pos then 4 else 0) + (if a.C.s_zero then 2 else 0)
  + if a.C.s_neg then 1 else 0

let sign_pool : C.sign array =
  Array.init 8 (fun i ->
    { C.s_pos = (i land 4) <> 0; s_zero = (i land 2) <> 0; s_neg = (i land 1) <> 0 })

let intern_sign (a : C.sign) : C.sign = sign_pool.(sign_hash a)
let sign_top = intern_sign C.s_top
let sign_zero = intern_sign C.s_zerov

let sign_compare (a : C.sign) (b : C.sign) =
  if a == b then 0 else Int.compare (sign_hash a) (sign_hash b)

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

let opt_sign_to_bottom = function None -> `Bottom | Some v -> `Value (intern_sign v)

module Value = struct
  include Datatype.Make (struct
      include Datatype.Serializable_undefined
      type t = C.sign
      let name = "Verified_sign.Value"
      let reprs = [ sign_top ]
      let compare = sign_compare
      let equal a b = a == b || C.sign_eqb a b
      let hash = sign_hash
      let pretty = sign_pretty
    end)

  let pretty_typ _ = pretty
  type context = unit
  let context = Abstract_context.Leaf (module Unit_context)

  let top = sign_top
  let is_included a b = a == b || C.s_is_included a b
  let join a b = if a == b then a else intern_sign (C.s_join a b)
  let narrow a b = opt_sign_to_bottom (C.s_narrow a b)
  let zero = sign_zero
  let top_int = sign_top
  let inject_int _typ i = intern_sign (C.inject_int i)

  let constant _context _expr = function
    | Eva_ast.CInt64 (i, _, _) -> intern_sign (C.inject_int i)
    | _ -> sign_top

  let resolve_functions _ = `Top, true
  let replace_base _substitution t = t

  let assume_non_zero v =
    match C.assume_non_zero v with
    | C.STFalse -> `False
    | C.STUnknown s -> `Unknown (intern_sign s)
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
    | Eva_ast.Neg -> `Value (intern_sign (C.neg_unop v))
    | Eva_ast.BNot -> `Value (intern_sign (C.bitwise_not (irange_of_ctyp typ) v))
    | Eva_ast.LNot -> `Value (intern_sign (C.logical_not v))

  let forward_binop _context _typ op v1 v2 =
    opt_sign_to_bottom (C.forward_binop (binop_of op) v1 v2)

  let rewrap_integer _context range v = intern_sign (C.rewrap_integer (irange_of_range range) v)

  let forward_cast _context ~src_type ~dst_type v =
    `Value (intern_sign (C.forward_cast (scalar_of_typ src_type) (scalar_of_typ dst_type) v))

  let backward_binop _ctx ~input_type:_ ~resulting_type:_ op ~left ~right ~result =
    match C.backward_binop (binop_of op) left right result with
    | None -> `Bottom
    | Some (l, r) -> `Value (Option.map intern_sign l, Option.map intern_sign r)

  let backward_unop _context ~typ_arg:_ _op ~arg:_ ~res:_ = `Value None
  let backward_cast _context ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ = `Value None

  let key = Eva__Structure.Key_Value.create_key "verified_sign_values"
end

(* ------------------------------------------------------------------------ *)
(* Weak hash-consing for Patricia tree nodes and memoized pset shapes       *)
(* ------------------------------------------------------------------------ *)

type state = C.sign C.state

let mix_hash h x = (h * 65599) lxor x

(* Allocation-free O(1) bounded leaf-sampling hash (at most 64 steps even on
   huge trees): avoids bucket collisions when many sign states share identical
   variable-address shapes (p, b) while differing only in 3-bit leaf signs. *)
let rec sample_sign_hash budget acc = function
  | C.Empty -> acc
  | C.Leaf (_, v) -> (acc * 33) + sign_hash v + 1
  | C.Branch (p, b, l, r) ->
    if budget <= 1 then mix_hash (mix_hash acc (Z.hash p)) (Z.hash b)
    else
      let half = budget lsr 1 in
      let acc1 = sample_sign_hash half acc l in
      sample_sign_hash (budget - half) acc1 r

let node_tree_hash = function
  | C.Empty -> 0x13579bdf
  | C.Leaf (k, v) -> mix_hash (mix_hash 1 (Z.hash k)) (sign_hash v)
  | C.Branch (p, b, l, r) ->
    mix_hash (mix_hash (mix_hash 2 (Z.hash p)) (Z.hash b))
      (sample_sign_hash 32 (sample_sign_hash 32 17 l) r)

module Weak_tree = Weak.Make (struct
  type t = C.sign C.ptree

  let equal a b =
    if a == b then true
    else
      match a, b with
      | C.Empty, C.Empty -> true
      | C.Leaf (k1, v1), C.Leaf (k2, v2) ->
        v1 == v2 && Z.equal k1 k2
      | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) ->
        l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2
      | _, _ -> false

  let hash = node_tree_hash
end)

module Tree_tag_map = Ephemeron.K1.Make (struct
  type t = C.sign C.ptree
  let equal a b = a == b
  let hash = node_tree_hash
end)

let tree_tbl = Weak_tree.create 8192
let tree_tags : int Tree_tag_map.t = Tree_tag_map.create 8192
let next_tree_tag = ref 1

let intern_tree (node : C.sign C.ptree) : C.sign C.ptree =
  match node with
  | C.Empty -> C.Empty
  | C.Leaf (k, v) ->
    let v' = intern_sign v in
    let probe = if v' == v then node else C.Leaf (k, v') in
    Weak_tree.merge tree_tbl probe
  | C.Branch _ ->
    Weak_tree.merge tree_tbl node

let tree_tag (node : C.sign C.ptree) : int =
  match node with
  | C.Empty -> 0
  | _ ->
    match Tree_tag_map.find_opt tree_tags node with
    | Some id -> id
    | None ->
      let c = intern_tree node in
      match Tree_tag_map.find_opt tree_tags c with
      | Some id -> id
      | None ->
        let id = !next_tree_tag in
        incr next_tree_tag;
        Tree_tag_map.replace tree_tags c id;
        id

module Pset_cache = Ephemeron.K1.Make (struct
  type t = Base.Hptset.t
  let equal = Base.Hptset.equal
  let hash = Base.Hptset.hash
end)

let pset_cache : C.pset Pset_cache.t = Pset_cache.create 1024

let pset_of_hptset (bases : Base.Hptset.t) : C.pset =
  if Base.Hptset.is_empty bases then C.api_ps_empty
  else
    match Pset_cache.find_opt pset_cache bases with
    | Some ps -> ps
    | None ->
      let ps =
        Base.Hptset.fold (fun b acc -> C.api_ps_add (G.zid b) acc) bases C.api_ps_empty
      in
      Pset_cache.replace pset_cache bases ps;
      ps

(* ------------------------------------------------------------------------ *)
(* Memory: the extracted Simple_memory model on HptmapVerified              *)
(* ------------------------------------------------------------------------ *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = state
      let name = "Verified_sign.State"
      let reprs = [ C.api_sm_top ]
      let equal a b = a == b
      let compare a b =
        if a == b then 0 else Int.compare (tree_tag a) (tree_tag b)
      let hash s = tree_tag s
      let pretty fmt s =
        Format.fprintf fmt "@[<v>%a@]"
          (Format.pp_print_list (fun fmt (k, v) ->
               Format.fprintf fmt "%a -> %a" G.pretty_zid k sign_pretty v))
          (C.api_sm_bindings s)
    end)
  let name = "verified-sign"
  let top = C.api_sm_top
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
  if st == C.Empty then sign_top
  else
    let env, sl = sloc_of loc in
    intern_sign (C.api_sm_find env sl (G.typ_id typ) st)

let mem_add loc typ v st =
  let v = intern_sign v in
  if st == C.Empty && v == sign_top then C.Empty
  else
    let env, sl = sloc_of loc in
    C.api_sm_add_hc intern_tree env sl (G.typ_id typ) v st

let mem_remove loc st =
  if st == C.Empty then C.Empty
  else
    let _, sl = sloc_of loc in
    C.api_sm_remove_hc intern_tree sl st

let mem_remove_variables vars st =
  if st == C.Empty || vars = [] then st
  else C.api_sm_remove_variables_hc intern_tree (G.zids_of_varinfos vars) st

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

  let top = C.api_sm_top
  let is_included a b =
    if a == b || b == C.Empty then true
    else C.api_sm_is_included_hc phys_eq phys_eq a b
  let join a b =
    if a == b then a
    else C.api_sm_join_hc intern_tree phys_eq phys_eq a b
  (* The value lattice is finite: join is a widening. *)
  let widen _kf _stmt a b =
    if a == b then a
    else C.api_sm_widen_hc intern_tree phys_eq phys_eq a b
  let narrow a b =
    if a == b then `Value a
    else opt_to_bottom (C.api_sm_narrow_hc intern_tree phys_eq phys_eq a b)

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
    if state == C.Empty then C.Empty
    else
      match
        C.api_sm_start_recursive_call_hc intern_tree
          (G.zids_of_varinfos recursion.Eval.withdrawal)
          (subst_of recursion)
          state
      with
      | Some s -> s
      | None -> warn_collision "start_recursive_call"; C.api_sm_top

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
         C.api_sm_finalize_recursive_call_shape_hc intern_tree phys_eq
           (pset_of_hptset r.Eval.base_withdrawal)
           start_subst
           pre post
       with
       | Some s -> `Value s
       | None -> warn_collision "finalize_recursive_call"; `Value C.api_sm_top)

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

  let empty () = C.api_sm_top
  let initialize_variable _lval _location ~initialized:_ _value state = state
  let initialize_variable_using_type _kind _varinfo state = state

  let relate _bases _state = Base.SetLattice.empty
  let filter bases state =
    if state == C.Empty then C.Empty
    else C.api_sm_filter_shape_hc intern_tree (pset_of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by =
    if on == C.Empty then by
    else C.api_sm_overwrite_shape_hc intern_tree phys_eq (pset_of_hptset bases) on by
  let reuse bases ~current_input ~previous_output =
    if current_input == C.Empty then previous_output
    else C.api_sm_reuse_shape_hc intern_tree phys_eq (pset_of_hptset bases) current_input previous_output
end

let registered =
  Eva.Domain.register ~name:"verified-sign"
    ~descr:"Sign domain whose lattice, transfer functions and memory are the \
            extracted, Rocq-verified InoutSign_core on HptmapVerified."
    ~priority:4 (module Domain)
