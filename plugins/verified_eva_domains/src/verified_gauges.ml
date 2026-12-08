(* verified-gauges: an Eva abstract domain whose lattice (join, widen, narrow,
   inclusion), loop lifecycle (enter_loop, incr_loop_counter, leave_loop),
   invalidation (kill_bases), expression translation with overflow/cast guards,
   assignment transfer, backward loop-counter reduction (assume), variable
   evaluation, and call argument binding are the extracted Gauges_core
   (../../../gauges-verified/rocq/extracted/).

   This file is unverified glue. It mirrors the Frama-C plumbing of the native
   gauges domain (Frama-C 35.0~~dev, plugins/eva/src/domains/gauges/gauges_domain.ml,
   LGPL-2.1, CEA): tracked-variable selection, valuation reads, location-to-base
   checks, and Eva domain registration. It converts Frama-C expressions, values,
   types, and bases to Gauges_core's types and back, and makes no abstract
   lattice or transfer decision itself. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Gauges_core_rocq
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Self = Eva__Self

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

(* ------------------------------------------------------------------------ *)
(* Bases: bijective interning (NULL = 0, every other base >= 1)             *)
(* ------------------------------------------------------------------------ *)

let bid_tbl : int Base.Hashtbl.t = Base.Hashtbl.create 257
let bid_rev : (int, Base.t) Hashtbl.t = Hashtbl.create 257
let bid_counter = ref 0

let bid (b : Base.t) : Z.t =
  if Base.is_null b then C.base_null0
  else
    match Base.Hashtbl.find_opt bid_tbl b with
    | Some i -> Z.of_int i
    | None ->
      incr bid_counter;
      Base.Hashtbl.replace bid_tbl b !bid_counter;
      Hashtbl.replace bid_rev !bid_counter b;
      Z.of_int !bid_counter

let base_of_bid (z : Z.t) : Base.t option =
  if Z.equal z C.base_null0 then Some Base.null
  else if Z.fits_int z then Hashtbl.find_opt bid_rev (Z.to_int z)
  else None

let pretty_bid fmt (z : Z.t) =
  match base_of_bid z with
  | Some b -> Base.pretty fmt b
  | None -> Format.fprintf fmt "#%s" (Z.to_string z)

(* ------------------------------------------------------------------------ *)
(* Conversions: Ival / Cvalue.V <-> Gauges_core itv / gval                  *)
(* ------------------------------------------------------------------------ *)

let itv_of_ival (i : Ival.t) : C.itv option =
  if Ival.is_bottom i || (Ival.is_float i && not (Ival.is_zero i)) then None
  else
    try
      let mn, mx, r, m = Ival.min_max_r_mod i in
      let singleton =
        match mn, mx with
        | Some a, Some b -> Z.equal a b
        | _ -> false
      in
      (* Frama-C's Ival.min_max_r_mod returns modu=0 on singletons;
         IvalSpec.wf requires modu > 0, so emit rem=0, modu=1. *)
      if singleton || Z.sign m <= 0 then
        Some { C.min = mn; max = mx; rem = Z.zero; modu = Z.one }
      else
        Some { C.min = mn; max = mx; rem = r; modu = m }
    with _ -> None

let gval_of_v (v : Cvalue.V.t) : C.gval option =
  try
    let b, i = Cvalue.V.find_lonely_key v in
    (* Reject variable-validity bases (weak/malloc) as native sanitize_v does. *)
    match Base.validity b with
    | Base.Variable _ -> None
    | _ ->
      (match itv_of_ival i with
       | Some itv -> Some (C.api_gv_make (bid b) itv)
       | None -> None)
  with Not_found -> None

let ival_of_itv (i : C.itv) : Ival.t =
  try
    Ival.inject_interval ~min:i.C.min ~max:i.C.max ~rem:i.C.rem ~modu:i.C.modu
  with _ ->
    Ival.inject_range i.C.min i.C.max

let v_of_gval (g : C.gval) : Cvalue.V.t =
  let i = ival_of_itv (C.api_gv_itv g) in
  let b_id = C.api_gv_base g in
  if Z.equal b_id C.base_null0 then Cvalue.V.inject_ival i
  else
    match base_of_bid b_id with
    | Some b -> Cvalue.V.inject b i
    | None -> Cvalue.V.top

(* ------------------------------------------------------------------------ *)
(* Tracked variables, types, config, and expression translation             *)
(* ------------------------------------------------------------------------ *)

(* Shipped IntraproceduralNonReferenced mode: local, non-address-taken,
   non-volatile integral or pointer variables. *)
let tracked_variable (vi : Cil_types.varinfo) : bool =
  Ast_types.C.is_integral_or_pointer vi.Cil_types.vtype
  && not vi.Cil_types.vglob
  && not vi.Cil_types.vaddrof
  && not (Ast_types.C.is_volatile vi.Cil_types.vtype)

let loc_to_base (loc : Locations.t) (typ : Cil_types.typ) : Base.t option =
  try
    let b, o = Addresses.Bits.find_lonely_binding loc.Locations.addr in
    match b with
    | Base.Var (vi, Base.Known (_, max)) ->
      let full_size =
        match loc.Locations.size with
        | `Value size -> Z.equal size (Z.succ max)
        | `Top -> false
      in
      if tracked_variable vi
      && Cil_datatype.Typ.equal typ vi.Cil_types.vtype
      && Ival.is_zero o
      && full_size
      then Some b
      else None
    | _ -> None
  with Not_found -> None

let gtyp_of_typ (typ : Cil_types.typ) : C.gtyp =
  match Eval_typ.classify_as_scalar typ with
  | Some (Eval_typ.TSInt ir) -> C.api_typ_int (Z.of_int ir.Eval_typ.i_bits) ir.Eval_typ.i_signed
  | Some (Eval_typ.TSPtr _) -> C.api_typ_ptr
  | Some (Eval_typ.TSFloat _) | None -> C.api_typ_other

let current_config () : C.gconfig =
  C.api_config_make
    (Kernel.SignedOverflow.get ())
    (Kernel.UnsignedOverflow.get ())
    (Z.of_int (Eval_typ.pointer_range ()).Eval_typ.i_bits)

let oracle_of_valuation valuation (e : Eva_ast.exp) : C.gval option =
  match valuation.Abstract_domain.find e with
  | `Value r ->
    let v = r.Eval.value in
    (match v.Eval.initialized, v.Eval.escaping, v.Eval.v with
     | true, false, `Value cv -> gval_of_v cv
     | _ -> None)
  | `Top -> None

let lval_base_of_valuation valuation (lv : Eva_ast.lval) : Base.t option =
  match valuation.Abstract_domain.find_loc lv with
  | `Value r ->
    loc_to_base (Precise_locs.imprecise_location r.Eval.loc) lv.Eva_ast.typ
  | `Top -> None

let rec gexp_of_exp valuation (e : Eva_ast.exp) : C.gexp =
  let ty = gtyp_of_typ e.Eva_ast.typ in
  let o = oracle_of_valuation valuation e in
  let leaf () = C.api_exp_leaf ty o in
  match e.Eva_ast.node with
  | Eva_ast.Const _ | Eva_ast.AddrOf _ | Eva_ast.StartOf _ | Eva_ast.SizeOfArray _ ->
    leaf ()
  | Eva_ast.CastE (_, e1) ->
    C.api_exp_cast ty o (gexp_of_exp valuation e1)
  | Eva_ast.Lval lv ->
    (match lval_base_of_valuation valuation lv with
     | Some b -> C.api_exp_var ty o (bid b)
     | None -> leaf ())
  | Eva_ast.UnOp (Eva_ast.Neg, e1, _) ->
    (* gexp_wf requires the type tag on GENeg to equal gexp_typ e1. *)
    C.api_exp_neg (gtyp_of_typ e1.Eva_ast.typ) o (gexp_of_exp valuation e1)
  | Eva_ast.UnOp ((Eva_ast.BNot | Eva_ast.LNot), _, _) ->
    leaf ()
  | Eva_ast.BinOp (op, e1, e2, _) ->
    let bin gop =
      C.api_exp_bin ty o gop (gexp_of_exp valuation e1) (gexp_of_exp valuation e2)
    in
    let ptr_size () =
      try Some (Z.of_int (Cil.bytesSizeOf (Ast_types.C.direct_pointed e1.Eva_ast.typ)))
      with Cil.SizeOfError _ -> None
    in
    (match op with
     | Eva_ast.PlusA -> bin C.GPlusA
     | Eva_ast.MinusA -> bin C.GMinusA
     | Eva_ast.Mult -> bin C.GMult
     | Eva_ast.PlusPI ->
       (match ptr_size () with Some s -> bin (C.GPlusPI s) | None -> leaf ())
     | Eva_ast.MinusPI ->
       (match ptr_size () with Some s -> bin (C.GMinusPI s) | None -> leaf ())
     | _ -> leaf ())

(* ------------------------------------------------------------------------ *)
(* Canonicalization & explicit structural Datatype (no polymorphic compare) *)
(* ------------------------------------------------------------------------ *)

(* GTop is a true absorbing top element for lattice/loop fallbacks (whereas
   upstream uses empty as top and asserts/raises MessyJoin on mismatched loop
   stacks). *)
type gstate_t =
  | GTop
  | GS of C.gstate

module Ztbl = Hashtbl.Make (struct
    type t = Z.t
    let equal = Z.equal
    let hash = Z.hash
  end)

(* Keep first binding per key (matching GaugesTypes.am_find semantics) and sort
   by Z.compare so states stay compact and canonical. Do NOT drop zero
   coefficients: Gauges_core distinguishes Some gb_zero from None. *)
let canon_amap (l : (Z.t * 'a) list) : (Z.t * 'a) list =
  let seen = Ztbl.create (max 8 (List.length l)) in
  let firsts =
    List.filter
      (fun (k, _) ->
         if Ztbl.mem seen k then false
         else (Ztbl.replace seen k (); true))
      l
  in
  List.stable_sort (fun (a, _) (b, _) -> Z.compare a b) firsts

let canon_gstate (s : C.gstate) : C.gstate =
  let canon_iter = function
    | C.PreciseIteration n -> C.PreciseIteration n
    | C.MultipleIterations (nb, cs) -> C.MultipleIterations (nb, canon_amap cs)
  in
  let mv = canon_amap (C.api_state_values s) in
  let loops = List.map (fun (lid, ii) -> (lid, canon_iter ii)) (C.api_state_loops s) in
  C.api_state_make mv loops

let wrap_gs (s : C.gstate) : gstate_t = GS (canon_gstate s)

let cmp_z_opt a b =
  match a, b with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> Z.compare x y

let cmp_itv (a : C.itv) (b : C.itv) =
  let c = cmp_z_opt a.C.min b.C.min in
  if c <> 0 then c
  else
    let c = cmp_z_opt a.C.max b.C.max in
    if c <> 0 then c
    else
      let c = Z.compare a.C.rem b.C.rem in
      if c <> 0 then c else Z.compare a.C.modu b.C.modu

let cmp_gval (a : C.gval) (b : C.gval) =
  let c = Z.compare a.C.gv_base b.C.gv_base in
  if c <> 0 then c else cmp_itv a.C.gv_itv b.C.gv_itv

let cmp_gbounds (a : C.gbounds) (b : C.gbounds) =
  let c = cmp_z_opt a.C.gb_lo b.C.gb_lo in
  if c <> 0 then c else cmp_z_opt a.C.gb_hi b.C.gb_hi

let rec cmp_list cmp a b =
  match a, b with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: xs, y :: ys ->
    let c = cmp x y in
    if c <> 0 then c else cmp_list cmp xs ys

let cmp_kv cmp_v (k1, v1) (k2, v2) =
  let c = Z.compare k1 k2 in
  if c <> 0 then c else cmp_v v1 v2

let cmp_iter_info a b =
  match a, b with
  | C.PreciseIteration n1, C.PreciseIteration n2 -> Z.compare n1 n2
  | C.PreciseIteration _, C.MultipleIterations _ -> -1
  | C.MultipleIterations _, C.PreciseIteration _ -> 1
  | C.MultipleIterations (nb1, cs1), C.MultipleIterations (nb2, cs2) ->
    let c = cmp_gbounds nb1 nb2 in
    if c <> 0 then c else cmp_list (cmp_kv cmp_gbounds) cs1 cs2

let cmp_state a b =
  match a, b with
  | GTop, GTop -> 0
  | GTop, GS _ -> 1
  | GS _, GTop -> -1
  | GS x, GS y ->
    let c = cmp_list (cmp_kv cmp_gval) (C.api_state_values x) (C.api_state_values y) in
    if c <> 0 then c
    else cmp_list (cmp_kv cmp_iter_info) (C.api_state_loops x) (C.api_state_loops y)

let hash_z_opt = function None -> 0 | Some z -> 31 + Z.hash z

let hash_itv (i : C.itv) =
  Hashtbl.hash (hash_z_opt i.C.min, hash_z_opt i.C.max, Z.hash i.C.rem, Z.hash i.C.modu)

let hash_gval (v : C.gval) =
  Hashtbl.hash (Z.hash v.C.gv_base, hash_itv v.C.gv_itv)

let hash_gbounds (b : C.gbounds) =
  Hashtbl.hash (hash_z_opt b.C.gb_lo, hash_z_opt b.C.gb_hi)

let hash_iter_info = function
  | C.PreciseIteration n -> Hashtbl.hash (1, Z.hash n)
  | C.MultipleIterations (nb, cs) ->
    let h_cs =
      List.fold_left (fun acc (k, b) -> Hashtbl.hash (acc, Z.hash k, hash_gbounds b)) 17 cs
    in
    Hashtbl.hash (2, hash_gbounds nb, h_cs)

let hash_state = function
  | GTop -> 0
  | GS s ->
    let h_mv =
      List.fold_left
        (fun acc (k, v) -> Hashtbl.hash (acc, Z.hash k, hash_gval v))
        13 (C.api_state_values s)
    in
    let h_lp =
      List.fold_left
        (fun acc (k, ii) -> Hashtbl.hash (acc, Z.hash k, hash_iter_info ii))
        29 (C.api_state_loops s)
    in
    Hashtbl.hash (h_mv, h_lp)

let pp_z_opt fmt = function
  | None -> Format.pp_print_string fmt "--"
  | Some z -> Format.pp_print_string fmt (Z.to_string z)

let pp_gbounds fmt (b : C.gbounds) =
  Format.fprintf fmt "[%a..%a]" pp_z_opt b.C.gb_lo pp_z_opt b.C.gb_hi

let pp_gstate fmt = function
  | GTop -> Format.pp_print_string fmt "TOP"
  | GS s ->
    let mv = C.api_state_values s in
    let loops = C.api_state_loops s in
    Format.fprintf fmt "@[<hov>values={%a}; loops=[%a]@]"
      (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ")
         (fun f (b, v) -> Format.fprintf f "%a=%a" pretty_bid b Cvalue.V.pretty (v_of_gval v)))
      mv
      (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ")
         (fun f (lid, ii) ->
            match ii with
            | C.PreciseIteration n ->
              Format.fprintf f "L%s:precise(%s)" (Z.to_string lid) (Z.to_string n)
            | C.MultipleIterations (nb, cs) ->
              Format.fprintf f "L%s:multi(%a,%d)" (Z.to_string lid) pp_gbounds nb (List.length cs)))
      loops

(* ------------------------------------------------------------------------ *)
(* State & Eva Domain                                                       *)
(* ------------------------------------------------------------------------ *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = gstate_t
      let name = "Verified_gauges.State"
      let reprs = [ GTop; GS C.api_empty ]
      let compare = cmp_state
      let equal a b = cmp_state a b = 0
      let hash = hash_state
      let pretty = pp_gstate
      let mem_project = Datatype.never_any_project
      let copy x = x
    end)

  let name = "verified-gauges"
  let top = GTop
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

  let empty () = GS C.api_empty

  let is_included a b =
    (fast_path && a == b)
    || match a, b with
       | _, GTop -> true
       | GTop, GS _ -> false
       | GS x, GS y -> C.api_is_included x y

  let join a b =
    if fast_path && a == b then a
    else
      match a, b with
      | GTop, _ | _, GTop -> GTop
      | GS x, GS y ->
        (match C.api_join x y with
         | Some j -> wrap_gs j
         | None -> GTop)

  let widen _kf (stmt : Cil_types.stmt) a b =
    match a, b with
    | GTop, _ | _, GTop -> GTop
    | GS x, GS y ->
      (match C.api_widen (Z.of_int stmt.Cil_types.sid) x y with
       | Some w -> wrap_gs w
       | None -> GTop)

  let narrow a b =
    match a, b with
    | GTop, y -> `Value y
    | x, GTop -> `Value x
    | GS x, GS y -> `Value (wrap_gs (C.api_narrow x y))

  let enter_loop (stmt : Cil_types.stmt) state =
    match state with
    | GTop -> GTop
    | GS s ->
      let lid = Z.of_int stmt.Cil_types.sid in
      (* Preserve GaugesLattice NoDup precondition on non-natural re-entry. *)
      if List.exists (fun (k, _) -> Z.equal k lid) (C.api_state_loops s) then (
        Self.warning ~once:true ~current:true
          "verified-gauges: duplicate loop id %d on non-natural re-entry; \
           falling back to top"
          stmt.Cil_types.sid;
        GTop
      ) else
        wrap_gs (C.api_enter_loop lid s)

  let incr_loop_counter _stmt state =
    match state with
    | GTop -> GTop
    | GS s ->
      (match C.api_inc s with
       | Some s' -> wrap_gs s'
       | None -> GTop)

  let leave_loop (stmt : Cil_types.stmt) state =
    match state with
    | GTop -> GTop
    | GS s ->
      (match C.api_leave_loop (Z.of_int stmt.Cil_types.sid) s with
       | Some s' -> wrap_gs s'
       | None -> GTop)

  let kill_base_list (bases : Base.t list) (state : gstate_t) : gstate_t =
    match state with
    | GTop -> GTop
    | GS s ->
      let ids =
        List.filter_map
          (fun b -> if Base.is_null b then None else Some (bid b))
          bases
      in
      if ids = [] then state else wrap_gs (C.api_kill_bases ids s)

  let kill_ploc (ploc : Precise_locs.precise_location) (state : gstate_t) : gstate_t =
    match state with
    | GTop -> GTop
    | GS s ->
      let loc = Precise_locs.imprecise_location ploc in
      try
        let bases =
          Addresses.Bits.fold_topset_ok
            (fun b _ acc -> if Base.is_null b then acc else bid b :: acc)
            loc.Locations.addr []
        in
        if bases = [] then state else wrap_gs (C.api_kill_bases bases s)
      with Abstract_interp.Error_Top ->
        (* Preserve loop stack while clearing all variable bindings. *)
        wrap_gs (C.api_top s)

  let dest_of_ploc (ploc : Precise_locs.precise_location) (typ : Cil_types.typ) : C.gdest =
    let loc = Precise_locs.imprecise_location ploc in
    match loc_to_base loc typ with
    | Some b -> C.api_dest_var (bid b)
    | None ->
      (try
         let ids =
           Addresses.Bits.fold_topset_ok
             (fun b _ acc -> if Base.is_null b then acc else bid b :: acc)
             loc.Locations.addr []
         in
         C.api_dest_bases ids
       with Abstract_interp.Error_Top -> C.api_dest_top)

  let extract_expr ~oracle:_ _context _state _exp =
    `Value (Cvalue.V.top, None), Alarmset.all

  let extract_lval ~oracle:_ _context state (lv : Eva_ast.lval) ploc =
    let v =
      match state with
      | GTop -> Cvalue.V.top
      | GS s ->
        (match loc_to_base (Precise_locs.imprecise_location ploc) lv.Eva_ast.typ with
         | None -> Cvalue.V.top
         | Some b ->
           (match C.api_eval_var s (bid b) with
            | Some gv -> v_of_gval gv
            | None -> Cvalue.V.top))
    in
    `Value (v, None), Alarmset.all

  let update valuation state =
    match state with
    | GTop -> `Value GTop
    | GS s ->
      let aux (expr : Eva_ast.exp) (r : _ Eval.record_val) acc =
        match acc with
        | `Bottom -> `Bottom
        | `Value cur ->
          let red = r.Eval.reductness in
          if red = Eval.Created || red = Eval.Reduced then
            match expr.Eva_ast.node with
            | Eva_ast.Lval lv ->
              let v = r.Eval.value in
              (match v.Eval.initialized, v.Eval.escaping, v.Eval.v with
               | true, false, `Value cv ->
                 (match lval_base_of_valuation valuation lv, gval_of_v cv with
                  | Some b, Some gv ->
                    (match C.api_assume cur (bid b) gv with
                     | Some cur' -> `Value cur'
                     | None -> `Bottom)
                  | _ -> `Value cur)
               | _ -> `Value cur)
            | _ -> `Value cur
          else `Value cur
      in
      match valuation.Abstract_domain.fold aux (`Value s) with
      | `Bottom -> `Bottom
      | `Value s' -> `Value (wrap_gs s')

  let assume ~pos:_ _exp _positive = update

  let assign ~pos:_ (lv : _ Eval.left_value) (e : Eva_ast.exp) _assigned valuation state =
    match update valuation state with
    | `Bottom -> `Bottom
    | `Value GTop -> `Value GTop
    | `Value (GS s) ->
      let dest = dest_of_ploc lv.Eval.lloc lv.Eval.lval.Eva_ast.typ in
      let ge = gexp_of_exp valuation e in
      `Value (wrap_gs (C.api_assign (current_config ()) s dest ge))

  let start_call ~pos:_ (call : _ Eval.call) _recursion _valuation _state =
    let bind_arg (a : _ Eval.argument) =
      let vi = a.Eval.formal in
      if tracked_variable vi then
        let v =
          match a.Eval.avalue with
          | Eval.Assign cv -> gval_of_v cv
          | Eval.Copy (_, { Eval.initialized = true; escaping = false; v = `Value cv }) ->
            gval_of_v cv
          | Eval.Copy _ -> None
        in
        Some (bid (Base.of_varinfo vi), v)
      else None
    in
    let bindings = List.filter_map bind_arg call.Eval.arguments in
    `Value (wrap_gs (C.api_start_call bindings))

  let finalize_call ~pos:_ _call _recursion ~pre ~post:_ = `Value pre

  let enter_scope _kind _vars state = state

  let leave_scope _kf vars state =
    kill_base_list (List.map Base.of_varinfo vars) state

  let initialize_variable _lval _location ~initialized:_ _value state = state
  let initialize_variable_using_type _kind _varinfo state = state

  let logic_assign _assigns location state = kill_ploc location state

  (* Mem_exec hooks (sound in IntraproceduralNonReferenced mode: callees start
     from formal arguments only and finalize_call restores pre). *)
  let relate _bases _state = Base.SetLattice.empty

  let overwrite bases ~on ~by:_ =
    kill_base_list (Base.Hptset.elements bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-gauges"
    ~descr:"Gauges domain whose lattice, loop lifecycle, expression translation, \
            overflow/cast guards, assignment transfer, and backward loop-counter \
            reduction are the extracted, Rocq-verified Gauges_core."
    ~priority:8 (module Domain)
