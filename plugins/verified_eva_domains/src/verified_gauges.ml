(* verified-gauges: thin Eva domain adapter delegating lattice, loop-stack
   nesting/non-natural re-entry guards, Base.Variable rejection, C-expression
   translation (fits_in_type / pointer guards), assignment transfer, and
   backward loop-counter reduction to the extracted, Rocq-verified Gauges_core
   (../../../gauges-verified/rocq/extracted/), backed by HptmapVerified
   Patricia trees with weak hash-consing (Weak.Make + Ephemeron.K1).
   Shared Ival/base marshaling and helpers live in Dropin_bridge.
   See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Gauges_core_rocq
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Self = Eva__Self

(* Weak hash-consing for HptmapVerified Patricia tree nodes: allocation-free
   O(1) bounded leaf-sampling hash (avoids bucket collisions when many states
   share identical variable-key prefixes), O(1) Branch equality via ( == ),
   and lazy Ephemeron.K1 tags allocated only when State.equal/compare/hash
   asks for a tag. *)
module Make_ptree_hc (V : sig
    type t
    val equal : t -> t -> bool
    val hash : t -> int
  end) =
struct
  let rec sample_hash budget acc = function
    | C.Empty -> acc
    | C.Leaf (k, v) -> B.mix3 acc (Z.hash k) (V.hash v)
    | C.Branch (p, m, l, r) ->
      if budget <= 1 then B.mix3 acc (Z.hash p) (Z.hash m)
      else
        let half = budget lsr 1 in
        sample_hash (budget - half) (sample_hash half acc l) r

  let node_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, v) -> B.mix3 1 (Z.hash k) (V.hash v)
    | C.Branch (p, m, l, r) ->
      B.mix (B.mix3 2 (Z.hash p) (Z.hash m)) (sample_hash 4 (sample_hash 4 17 l) r)

  let node_equal a b =
    a == b || match a, b with
    | C.Empty, C.Empty -> true
    | C.Leaf (k1, v1), C.Leaf (k2, v2) -> Z.equal k1 k2 && (v1 == v2 || V.equal v1 v2)
    | C.Branch (p1, m1, l1, r1), C.Branch (p2, m2, l2, r2) ->
      l1 == l2 && r1 == r2 && Z.equal m1 m2 && Z.equal p1 p2
    | _ -> false

  module Tbl = Weak.Make (struct type t = V.t C.ptree let equal = node_equal let hash = node_hash end)
  module Tags = Ephemeron.K1.Make (struct type t = V.t C.ptree let equal = ( == ) let hash = node_hash end)
  let tbl = Tbl.create 8192
  let tags : int Tags.t = Tags.create 8192
  let next_id = ref 1
  let intern = function C.Empty -> C.Empty | t -> Tbl.merge tbl t
  let rec intern_rec = function
    | C.Empty -> C.Empty
    | C.Leaf _ as t -> Tbl.merge tbl t
    | C.Branch (p, m, l, r) as t ->
      match Tbl.find_opt tbl t with
      | Some t' -> t'
      | None ->
        let l' = intern_rec l and r' = intern_rec r in
        Tbl.merge tbl (if l' == l && r' == r then t else C.Branch (p, m, l', r'))
  let tag_of = function
    | C.Empty -> 0
    | t ->
      match Tags.find_opt tags t with
      | Some id -> id
      | None ->
        let t' = intern_rec t in
        match Tags.find_opt tags t' with
        | Some id -> id
        | None -> let id = !next_id in incr next_id; Tags.replace tags t' id; id
end

let hash_gb (b : C.gbounds) = B.mix (B.hash_z_opt b.C.gb_lo) (B.hash_z_opt b.C.gb_hi)

let hash_gval (v : C.gval) =
  let i = v.C.gv_itv in
  B.mix3 (Z.hash v.C.gv_base) (B.hash_z_opt i.C.min) (B.hash_z_opt i.C.max)

module Mv_hc = Make_ptree_hc (struct
    type t = C.gval
    let equal a b = a == b || C.api_gv_eqb a b
    let hash = hash_gval
  end)

module Mc_hc = Make_ptree_hc (struct
    type t = C.gbounds
    let equal a b = a == b || C.api_gb_equal a b
    let hash = hash_gb
  end)

module Pset_hc = Make_ptree_hc (struct
    type t = unit
    let equal _ _ = true
    let hash _ = 0
  end)

(* Unconditional verified ( == ) hooks proved sound in Rocq (wf_gauges_hc_hooks). *)
let hooks : C.gauges_hc_hooks =
  C.api_mk_gauges_hc_hooks Mv_hc.intern ( == ) ( == ) Mc_hc.intern ( == ) ( == )

module PsetMemo = B.Make_project_ephemeron_cache (struct
    type key = Base.Hptset.t type value = C.pset
    let name = "Verified_gauges.PsetMemo"
    let equal = Base.Hptset.equal let hash = Base.Hptset.hash let initial_size = 1024
  end)

let pset_of_hptset (bases : Base.Hptset.t) : C.pset =
  if Base.Hptset.is_empty bases then C.api_ps_empty
  else PsetMemo.memo (fun bs ->
    let ids = Base.Hptset.fold (fun b acc -> if Base.is_null b then acc else B.bijective_bid b :: acc) bs [] in
    C.api_ps_of_list_hc Pset_hc.intern ids) bases

let intern_state = function
  | C.GSTop -> C.GSTop
  | C.GSVal s ->
    let gs_mv = Mv_hc.intern_rec s.C.gs_mv in
    let gs_loops = List.map (fun (lid, ii) ->
        match ii with
        | C.PreciseIteration _ -> (lid, ii)
        | C.MultipleIterations (nb, cs) -> (lid, C.MultipleIterations (nb, Mc_hc.intern_rec cs))) s.C.gs_loops
    in
    C.GSVal { C.gs_mv; gs_loops }

let itv_of_ival (i : Ival.t) : C.itv option =
  Stdlib.Option.map
    (fun (b : B.int_bounds) ->
       { C.min = b.B.ib_min; max = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu })
    (B.ival_to_bounds i)

let lonely_base_itv (v : Cvalue.V.t) : (Base.t * C.itv) option =
  match Cvalue.V.find_lonely_key v with
  | b, i -> Stdlib.Option.map (fun itv -> (b, itv)) (itv_of_ival i)
  | exception Not_found -> None

let make_gval_checked (b : Base.t) (itv : C.itv) : C.gval option =
  let is_weak = match Base.validity b with Base.Variable _ -> true | _ -> false in
  C.api_gauges_gv_make_checked is_weak (B.bijective_bid b) itv

let gval_of_v (v : Cvalue.V.t) : C.gval option =
  Stdlib.Option.bind (lonely_base_itv v) (fun (b, itv) -> make_gval_checked b itv)

(* Representation conversion of an extracted interval into an [Ival.t]. *)
let ival_of_itv (i : C.itv) : Ival.t =
  B.bounds_to_ival { B.ib_min = i.C.min; ib_max = i.C.max; ib_rem = i.C.rem; ib_modu = i.C.modu }

let v_of_gval (g : C.gval) : Cvalue.V.t =
  let iv = ival_of_itv (C.api_gv_itv g) in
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

(* O(1 + loop_depth) Datatype ops via canonical Patricia-tree tags *)

let cmp_gb (a : C.gbounds) (b : C.gbounds) =
  if a == b then 0
  else B.cmp2 (B.cmp_z_opt a.C.gb_lo b.C.gb_lo) (fun () -> B.cmp_z_opt a.C.gb_hi b.C.gb_hi)

let cmp_iter a b =
  if a == b then 0
  else match a, b with
    | C.PreciseIteration n1, C.PreciseIteration n2 -> Z.compare n1 n2
    | C.PreciseIteration _, C.MultipleIterations _ -> -1 | C.MultipleIterations _, C.PreciseIteration _ -> 1
    | C.MultipleIterations (nb1, cs1), C.MultipleIterations (nb2, cs2) ->
      B.cmp2 (cmp_gb nb1 nb2) (fun () -> Int.compare (Mc_hc.tag_of cs1) (Mc_hc.tag_of cs2))

let equal_iter a b =
  a == b || match a, b with
  | C.PreciseIteration n1, C.PreciseIteration n2 -> Z.equal n1 n2
  | C.MultipleIterations (nb1, cs1), C.MultipleIterations (nb2, cs2) ->
    (nb1 == nb2 || C.api_gb_equal nb1 nb2) && Mc_hc.tag_of cs1 = Mc_hc.tag_of cs2
  | _ -> false

let rec list_equal eq l1 l2 =
  l1 == l2 || match l1, l2 with
  | [], [] -> true
  | x1 :: t1, x2 :: t2 -> eq x1 x2 && list_equal eq t1 t2
  | _ -> false

let equal_state a b =
  a == b || match a, b with
  | C.GSTop, C.GSTop -> true
  | C.GSVal x, C.GSVal y ->
    Mv_hc.tag_of x.C.gs_mv = Mv_hc.tag_of y.C.gs_mv
    && list_equal (fun (k1, i1) (k2, i2) -> Z.equal k1 k2 && equal_iter i1 i2) x.C.gs_loops y.C.gs_loops
  | _ -> false

let cmp_state a b =
  if a == b then 0
  else match a, b with
    | C.GSTop, C.GSTop -> 0 | C.GSTop, C.GSVal _ -> 1 | C.GSVal _, C.GSTop -> -1
    | C.GSVal x, C.GSVal y ->
      B.cmp2 (Int.compare (Mv_hc.tag_of x.C.gs_mv) (Mv_hc.tag_of y.C.gs_mv))
        (fun () -> B.cmp_list (B.cmp_kv cmp_iter) x.C.gs_loops y.C.gs_loops)

let hash_iter = function
  | C.PreciseIteration n -> B.mix 1 (Z.hash n)
  | C.MultipleIterations (nb, cs) -> B.mix3 2 (hash_gb nb) (Mc_hc.tag_of cs)

let hash_state = function
  | C.GSTop -> 0
  | C.GSVal s ->
    B.mix (Mv_hc.tag_of s.C.gs_mv)
      (B.hash_list (fun (k, ii) -> B.mix (Z.hash k) (hash_iter ii)) 29 s.C.gs_loops)

let pp_z_opt fmt = function None -> Format.pp_print_string fmt "--" | Some z -> Format.pp_print_string fmt (Z.to_string z)

let state_loops_of (s : C.gstate) : (C.loop_id * C.iter_info) list =
  C.api_state_loops s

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
              Format.fprintf f "L%s:multi([%a..%a],%d)" (Z.to_string lid) pp_z_opt nb.C.gb_lo pp_z_opt nb.C.gb_hi (C.api_mc_cardinal cs)))
      (state_loops_of s)

(* State & Eva Domain *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.gstate_ext
      let name = "Verified_gauges.State"
      let reprs = [ C.api_gauges_ext_top; C.api_gauges_ext_empty ]
      let compare = cmp_state
      let equal = equal_state
      let hash = hash_state
      let pretty = pp_state
      let mem_project = Datatype.never_any_project
      let copy x = x
      let rehash = intern_state
    end)
  let name = "verified-gauges"
  let top = C.api_gauges_ext_top
end

module Caches = B.Make_domain_caches (struct
  type t = C.gstate_ext let name = "Verified_gauges" let equal = equal_state let hash = hash_state
end)

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type state = t and value = Cvalue.V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  let empty () = C.api_gauges_ext_empty
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_gauges_is_included_checked_hc hooks) a b
  (* The equal-state shortcut is the core's: [api_gauges_join_checked_hc_fast] returns its
     first argument when the caller's equality test holds. *)
  let join a b = Caches.Join.merge_idempotent_with Fun.id (C.api_gauges_join_checked_hc_fast hooks ( == )) a b
  let widen _kf (stmt : Cil_types.stmt) a b =
    C.api_gauges_widen_checked_hc_fast hooks ( == ) (Z.of_int stmt.Cil_types.sid) a b
  let narrow a b = B.to_value (Caches.Narrow.merge_idempotent_with Fun.id C.api_gauges_narrow_checked a b)

  let enter_loop (stmt : Cil_types.stmt) state =
    let s', dup = C.api_gauges_enter_loop_checked (Z.of_int stmt.Cil_types.sid) state in
    if dup then
      Self.warning ~once:true ~current:true
        "verified-gauges: duplicate loop id %d on non-natural re-entry; falling back to top"
        stmt.Cil_types.sid;
    s'

  let incr_loop_counter _stmt = C.api_gauges_inc_checked_hc hooks
  let leave_loop (stmt : Cil_types.stmt) = C.api_gauges_leave_loop_checked_hc hooks (Z.of_int stmt.Cil_types.sid)

  (* [gauges_kill_bases_checked_hc] answers [GSTop] on [GSTop], drops the null base
     (bijective id 0 = [base_null]) and returns the state unchanged on an empty list. *)
  let kill_base_list bases state =
    C.api_gauges_kill_bases_checked_hc hooks (List.map B.bijective_bid bases) state

  (* A location whose bases cannot be enumerated forgets every value but keeps the
     loop stack: [gauges_top_preserve_loops], which answers [GSTop] on [GSTop]. *)
  let kill_ploc ploc state =
    try
      C.api_gauges_kill_bases_checked_hc hooks
        (B.non_null_bijective_bids (Precise_locs.imprecise_location ploc)) state
    with Abstract_interp.Error_Top -> C.api_gauges_top_preserve_loops state

  let dest_of_ploc ploc typ =
    let loc = Precise_locs.imprecise_location ploc in
    match loc_to_base loc typ with
    | Some b -> C.api_dest_var (B.bijective_bid b)
    | None -> try C.api_dest_bases (B.non_null_bijective_bids loc) with Abstract_interp.Error_Top -> C.api_dest_top

  let extract_expr ~oracle:_ _ctx _state _exp = `Value (Cvalue.V.top, None), Alarmset.all

  (* [None] from the core means no information: [Cvalue.V.top]. *)
  let v_of_gval_opt (o : C.gval option) : Cvalue.V.t =
    Stdlib.Option.fold ~none:Cvalue.V.top ~some:v_of_gval o

  (* [api_gauges_eval_opt_var] answers [None] for a location that is not a tracked
     variable and on [GSTop]. *)
  let extract_lval ~oracle:_ _ctx state (lv : Eva_ast.lval) ploc =
    let b = Stdlib.Option.map B.bijective_bid
        (loc_to_base (Precise_locs.imprecise_location ploc) lv.Eva_ast.typ) in
    B.to_value (v_of_gval_opt (C.api_gauges_eval_opt_var state b), None), Alarmset.all

  (* The facts of a valuation, in the order of its fold: the initialized,
     non-escaping values that Eva created or reduced for a tracked variable. *)
  let valuation_facts valuation : (Z.t * C.gval) list =
    let aux (expr : Eva_ast.exp) (r : _ Eval.record_val) acc =
      match r.Eval.reductness, expr.Eva_ast.node, r.Eval.value with
      | (Eval.Created | Eval.Reduced), Eva_ast.Lval lv,
        { Eval.initialized = true; escaping = false; v = `Value cv } ->
        (match lval_base valuation lv, gval_of_v cv with
         | Some b, Some gv -> (B.bijective_bid b, gv) :: acc
         | _ -> acc)
      | _ -> acc
    in
    List.rev (valuation.Abstract_domain.fold aux [])

  (* Hash-consing of an extracted state: the same state, its maps shared. *)
  let intern_result ~prev s = if s == prev then prev else intern_state s

  (* [api_gauges_assume_list] assumes the facts in order and answers [None] (bottom)
     as soon as one contradicts the state; [GSTop] stays [GSTop]. *)
  let update valuation state =
    B.opt_to_bottom
      (Stdlib.Option.map (intern_result ~prev:state)
         (C.api_gauges_assume_list state (valuation_facts valuation)))

  let assume ~pos:_ _exp _positive = update

  (* [api_gauges_assign_cexp_after_assume_hc] assumes the valuation's facts, then assigns;
     [gauges_assign_cexp_hc] answers [GSTop] on [GSTop]. *)
  let assign ~pos:_ (lv : _ Eval.left_value) e _assigned valuation state =
    B.opt_to_bottom
      (C.api_gauges_assign_cexp_after_assume_hc hooks (current_config ()) state (valuation_facts valuation)
         (dest_of_ploc lv.Eval.lloc lv.Eval.lval.Eva_ast.typ) (cexp_of_exp valuation e))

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
    B.to_value (C.api_gauges_start_call_checked_hc hooks (List.filter_map bind_arg call.Eval.arguments))

  let finalize_call ~pos:_ _call _recursion ~pre ~post:_ = `Value pre
  let enter_scope _kind _vars state = state
  let leave_scope _kf vars state = kill_base_list (List.map Base.of_varinfo vars) state
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state
  let logic_assign _assigns loc state = kill_ploc loc state
  let relate _bases _state = Base.SetLattice.empty
  (* [gauges_kill_pset_checked_hc] answers [GSTop] on [GSTop] and returns the state
     unchanged on an empty set. *)
  let overwrite bases ~on ~by:_ =
    C.api_gauges_kill_pset_checked_hc hooks (pset_of_hptset bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-gauges"
    ~descr:"Gauges domain whose lattice, loop-stack guards, expression translation, \
            overflow/cast checks, assignment transfer, and backward reduction are the \
            extracted, Rocq-verified Gauges_core."
    ~priority:8 (module Domain)
