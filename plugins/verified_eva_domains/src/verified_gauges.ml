(* verified-gauges: thin Eva domain adapter delegating lattice, loop-stack
   nesting/non-natural re-entry guards, Base.Variable rejection, state
   canonicalization, C-expression translation (fits_in_type / pointer guards),
   assignment transfer, and backward loop-counter reduction to the extracted,
   Rocq-verified Gauges_core (../../../gauges-verified/rocq/extracted/).
   Shared Ival/base marshaling and structural helpers live in Dropin_bridge.
   See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Gauges_core_rocq
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Self = Eva__Self

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

let itv_of_ival (i : Ival.t) : C.itv option =
  Stdlib.Option.map
    (fun (b : B.int_bounds) ->
       { C.min = b.B.ib_min; max = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu })
    (B.ival_to_bounds i)

let gval_of_v (v : Cvalue.V.t) : C.gval option =
  try
    let b, i = Cvalue.V.find_lonely_key v in
    let is_weak = match Base.validity b with Base.Variable _ -> true | _ -> false in
    Stdlib.Option.bind (itv_of_ival i) (C.api_gauges_gv_make_checked is_weak (B.bijective_bid b))
  with Not_found -> None

let v_of_gval (g : C.gval) : Cvalue.V.t =
  let i = C.api_gv_itv g in
  let iv = B.bounds_to_ival { B.ib_min = i.C.min; ib_max = i.C.max; ib_rem = i.C.rem; ib_modu = i.C.modu } in
  let b_id = C.api_gv_base g in
  if Z.equal b_id C.base_null0 then Cvalue.V.inject_ival iv
  else Stdlib.Option.fold ~none:Cvalue.V.top ~some:(fun b -> Cvalue.V.inject b iv) (B.base_of_bijective_bid b_id)

let tracked_variable (vi : Cil_types.varinfo) : bool =
  Ast_types.C.is_integral_or_pointer vi.Cil_types.vtype
  && not vi.Cil_types.vglob && not vi.Cil_types.vaddrof
  && not (Ast_types.C.is_volatile vi.Cil_types.vtype)

let loc_to_base (loc : Locations.t) (typ : Cil_types.typ) : Base.t option =
  try
    let b, o = Addresses.Bits.find_lonely_binding loc.Locations.addr in
    match b, loc.Locations.size with
    | Base.Var (vi, Base.Known (_, max)), `Value size
      when tracked_variable vi && Cil_datatype.Typ.equal typ vi.Cil_types.vtype
        && Ival.is_zero o && Z.equal size (Z.succ max) -> Some b
    | _ -> None
  with Not_found -> None

let gtyp_of_typ (typ : Cil_types.typ) : C.gtyp =
  match Eval_typ.classify_as_scalar typ with
  | Some (Eval_typ.TSInt ir) -> C.api_typ_int (Z.of_int ir.Eval_typ.i_bits) ir.Eval_typ.i_signed
  | Some (Eval_typ.TSPtr _) -> C.api_typ_ptr
  | Some (Eval_typ.TSFloat _) | None -> C.api_typ_other

let current_config () : C.gconfig =
  C.api_config_make (Kernel.SignedOverflow.get ()) (Kernel.UnsignedOverflow.get ())
    (Z.of_int (Eval_typ.pointer_range ()).Eval_typ.i_bits)

let oracle_of valuation (e : Eva_ast.exp) : C.gval option =
  match valuation.Abstract_domain.find e with
  | `Value { Eval.value = { Eval.initialized = true; escaping = false; v = `Value cv }; _ } -> gval_of_v cv
  | _ -> None

let lval_base valuation (lv : Eva_ast.lval) : Base.t option =
  match valuation.Abstract_domain.find_loc lv with
  | `Value r -> loc_to_base (Precise_locs.imprecise_location r.Eval.loc) lv.Eva_ast.typ
  | `Top -> None

let rec cexp_of_exp valuation (e : Eva_ast.exp) : C.gauge_cexp =
  let ty = gtyp_of_typ e.Eva_ast.typ and o = oracle_of valuation e in
  match e.Eva_ast.node with
  | Eva_ast.CastE (_, e1) -> C.GCCast (ty, o, cexp_of_exp valuation e1)
  | Eva_ast.Lval lv ->
    Stdlib.Option.fold ~none:(C.GCLeaf (ty, o)) ~some:(fun b -> C.GCVar (ty, o, B.bijective_bid b))
      (lval_base valuation lv)
  | Eva_ast.UnOp (Eva_ast.Neg, e1, _) -> C.GCNeg (o, cexp_of_exp valuation e1)
  | Eva_ast.BinOp (op, e1, e2, _) ->
    let bin gop = C.GCBin (ty, o, gop, cexp_of_exp valuation e1, cexp_of_exp valuation e2) in
    (match op with
     | Eva_ast.PlusA -> bin C.GCPlusA | Eva_ast.MinusA -> bin C.GCMinusA | Eva_ast.Mult -> bin C.GCMult
     | Eva_ast.PlusPI -> bin (C.GCPlusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
     | Eva_ast.MinusPI -> bin (C.GCMinusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
     | _ -> C.GCLeaf (ty, o))
  | _ -> C.GCLeaf (ty, o)

(* Explicit structural Datatype over C.gstate_ext *)

let cmp_gval (a : C.gval) (b : C.gval) =
  B.cmp2 (Z.compare a.C.gv_base b.C.gv_base) (fun () ->
      let x = a.C.gv_itv and y = b.C.gv_itv in
      B.cmp_bounds (x.C.min, x.C.max, x.C.rem, x.C.modu) (y.C.min, y.C.max, y.C.rem, y.C.modu))

let cmp_gb (a : C.gbounds) (b : C.gbounds) =
  B.cmp2 (B.cmp_z_opt a.C.gb_lo b.C.gb_lo) (fun () -> B.cmp_z_opt a.C.gb_hi b.C.gb_hi)

let cmp_iter a b =
  match a, b with
  | C.PreciseIteration n1, C.PreciseIteration n2 -> Z.compare n1 n2
  | C.PreciseIteration _, C.MultipleIterations _ -> -1 | C.MultipleIterations _, C.PreciseIteration _ -> 1
  | C.MultipleIterations (nb1, cs1), C.MultipleIterations (nb2, cs2) ->
    B.cmp2 (cmp_gb nb1 nb2) (fun () -> B.cmp_list (B.cmp_kv cmp_gb) cs1 cs2)

let cmp_state a b =
  match a, b with
  | C.GSTop, C.GSTop -> 0 | C.GSTop, C.GSVal _ -> 1 | C.GSVal _, C.GSTop -> -1
  | C.GSVal x, C.GSVal y ->
    B.cmp2 (B.cmp_list (B.cmp_kv cmp_gval) (C.api_state_values x) (C.api_state_values y))
      (fun () -> B.cmp_list (B.cmp_kv cmp_iter) (C.api_state_loops x) (C.api_state_loops y))

let hash_gb (b : C.gbounds) = B.mix (B.hash_z_opt b.C.gb_lo) (B.hash_z_opt b.C.gb_hi)

let hash_gval (v : C.gval) =
  let i = v.C.gv_itv in
  B.mix (Z.hash v.C.gv_base) (B.hash_bounds (i.C.min, i.C.max, i.C.rem, i.C.modu))

let hash_iter = function
  | C.PreciseIteration n -> B.mix 1 (Z.hash n)
  | C.MultipleIterations (nb, cs) ->
    B.mix3 2 (hash_gb nb) (B.hash_list (fun (k, b) -> B.mix (Z.hash k) (hash_gb b)) 17 cs)

let hash_state = function
  | C.GSTop -> 0
  | C.GSVal s ->
    B.mix
      (B.hash_list (fun (k, v) -> B.mix (Z.hash k) (hash_gval v)) 13 (C.api_state_values s))
      (B.hash_list (fun (k, ii) -> B.mix (Z.hash k) (hash_iter ii)) 29 (C.api_state_loops s))

let pp_z_opt fmt = function None -> Format.pp_print_string fmt "--" | Some z -> Format.pp_print_string fmt (Z.to_string z)

let pp_state fmt = function
  | C.GSTop -> Format.pp_print_string fmt "TOP"
  | C.GSVal s ->
    let sep f () = Format.fprintf f ";@ " in
    Format.fprintf fmt "@[<hov>values={%a}; loops=[%a]@]"
      (Format.pp_print_list ~pp_sep:sep
         (fun f (b, v) -> Format.fprintf f "%a=%a" B.pretty_bijective_bid b Cvalue.V.pretty (v_of_gval v)))
      (C.api_state_values s)
      (Format.pp_print_list ~pp_sep:sep
         (fun f (lid, ii) ->
            match ii with
            | C.PreciseIteration n -> Format.fprintf f "L%s:precise(%s)" (Z.to_string lid) (Z.to_string n)
            | C.MultipleIterations (nb, cs) ->
              Format.fprintf f "L%s:multi([%a..%a],%d)" (Z.to_string lid) pp_z_opt nb.C.gb_lo pp_z_opt nb.C.gb_hi (List.length cs)))
      (C.api_state_loops s)

(* State & Eva Domain *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.gstate_ext
      let name = "Verified_gauges.State"
      let reprs = [ C.api_gauges_ext_top; C.api_gauges_ext_empty ]
      let compare = cmp_state
      let equal a b = cmp_state a b = 0
      let hash = hash_state
      let pretty = pp_state
      let mem_project = Datatype.never_any_project
      let copy x = x
    end)
  let name = "verified-gauges"
  let top = C.api_gauges_ext_top
end

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type state = t
  type value = Cvalue.V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  let empty () = C.api_gauges_ext_empty
  let is_included a b = (fast_path && a == b) || C.api_gauges_is_included_checked a b
  let join a b = if fast_path && a == b then a else C.api_gauges_join_checked a b
  let widen _kf (stmt : Cil_types.stmt) a b = C.api_gauges_widen_checked (Z.of_int stmt.Cil_types.sid) a b
  let narrow a b = `Value (C.api_gauges_narrow_checked a b)

  let enter_loop (stmt : Cil_types.stmt) state =
    let s', dup = C.api_gauges_enter_loop_checked (Z.of_int stmt.Cil_types.sid) state in
    if dup then
      Self.warning ~once:true ~current:true
        "verified-gauges: duplicate loop id %d on non-natural re-entry; falling back to top"
        stmt.Cil_types.sid;
    s'

  let incr_loop_counter _stmt = C.api_gauges_inc_checked
  let leave_loop (stmt : Cil_types.stmt) = C.api_gauges_leave_loop_checked (Z.of_int stmt.Cil_types.sid)

  let kill_base_list bases state =
    let ids = List.filter_map (fun b -> if Base.is_null b then None else Some (B.bijective_bid b)) bases in
    if ids = [] then state else C.api_gauges_kill_bases_checked ids state

  let kill_ploc ploc state =
    try
      let ids = B.non_null_bijective_bids (Precise_locs.imprecise_location ploc) in
      if ids = [] then state else C.api_gauges_kill_bases_checked ids state
    with Abstract_interp.Error_Top -> C.api_gauges_top_preserve_loops state

  let dest_of_ploc ploc typ =
    let loc = Precise_locs.imprecise_location ploc in
    match loc_to_base loc typ with
    | Some b -> C.api_dest_var (B.bijective_bid b)
    | None -> try C.api_dest_bases (B.non_null_bijective_bids loc) with Abstract_interp.Error_Top -> C.api_dest_top

  let extract_expr ~oracle:_ _ctx _state _exp = `Value (Cvalue.V.top, None), Alarmset.all

  let extract_lval ~oracle:_ _ctx state (lv : Eva_ast.lval) ploc =
    let v =
      match loc_to_base (Precise_locs.imprecise_location ploc) lv.Eva_ast.typ with
      | Some b -> Stdlib.Option.fold ~none:Cvalue.V.top ~some:v_of_gval (C.api_gauges_eval_var_checked state (B.bijective_bid b))
      | None -> Cvalue.V.top
    in
    `Value (v, None), Alarmset.all

  let update valuation state =
    let aux (expr : Eva_ast.exp) (r : _ Eval.record_val) acc =
      match acc, r.Eval.reductness, expr.Eva_ast.node, r.Eval.value with
      | `Value cur, (Eval.Created | Eval.Reduced), Eva_ast.Lval lv,
        { Eval.initialized = true; escaping = false; v = `Value cv } ->
        (match lval_base valuation lv, gval_of_v cv with
         | Some b, Some gv ->
           Stdlib.Option.fold ~none:`Bottom ~some:(fun s -> `Value s) (C.api_gauges_assume_checked cur (B.bijective_bid b) gv)
         | _ -> `Value cur)
      | _ -> acc
    in
    valuation.Abstract_domain.fold aux (`Value state)

  let assume ~pos:_ _exp _positive = update

  let assign ~pos:_ (lv : _ Eval.left_value) e _assigned valuation state =
    match update valuation state with
    | `Bottom -> `Bottom
    | `Value s ->
      `Value (C.api_gauges_assign_cexp (current_config ()) s (dest_of_ploc lv.Eval.lloc lv.Eval.lval.Eva_ast.typ) (cexp_of_exp valuation e))

  let start_call ~pos:_ (call : _ Eval.call) _recursion _valuation _state =
    let bind_arg (a : _ Eval.argument) =
      if not (tracked_variable a.Eval.formal) then None
      else
        let v =
          match a.Eval.avalue with
          | Eval.Assign cv | Eval.Copy (_, { Eval.initialized = true; escaping = false; v = `Value cv }) -> gval_of_v cv
          | Eval.Copy _ -> None
        in
        Some (B.bijective_bid (Base.of_varinfo a.Eval.formal), v)
    in
    `Value (C.api_gauges_start_call_checked (List.filter_map bind_arg call.Eval.arguments))

  let finalize_call ~pos:_ _call _recursion ~pre ~post:_ = `Value pre
  let enter_scope _kind _vars state = state
  let leave_scope _kf vars state = kill_base_list (List.map Base.of_varinfo vars) state
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state
  let logic_assign _assigns loc state = kill_ploc loc state
  let relate _bases _state = Base.SetLattice.empty
  let overwrite bases ~on ~by:_ = kill_base_list (Base.Hptset.elements bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-gauges"
    ~descr:"Gauges domain whose lattice, loop-stack guards, expression translation, \
            overflow/cast checks, assignment transfer, and backward reduction are the \
            extracted, Rocq-verified Gauges_core."
    ~priority:8 (module Domain)
