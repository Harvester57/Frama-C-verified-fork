(* verified-taint: thin Eva domain adapter backed by HptmapVerified-based
   Taint_core + TaintCexp (../../../taint-verified/rocq/extracted/taint_core_rocq.ml)
   with weak hash-consed Patricia trees and O(1) (==) subtree sharing.
   See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Taint_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Self = Eva__Self
module Eval_terms = Eva__Eval_terms

let auto_taint () = Parameters.TaintAuto.get ()
let ignore_singletons () = not (Parameters.TaintSingletons.get ())
let secure_flow_analysis () = Parameters.SecureFlow.get ()

let wkey = Self.register_warn_category "verified-taint" ~help:"warnings related to verified-taint"
let wkey_sf_direct = Self.register_warn_category "verified-secure-flow:direct" ~help:"direct interference under -eva-secure-flow"
let wkey_sf_indirect = Self.register_warn_category "verified-secure-flow:indirect" ~help:"indirect interference under -eva-secure-flow"
let wkey_sf_assume = Self.register_warn_category "verified-secure-flow:condition" ~help:"condition interference under -eva-secure-flow"
let warn_fallback what = Self.warning ~wkey ~once:true "verified-taint: %s" what
let default_ns, private_ns, public_ns, auto_ns = "default", "private", "public", "auto"
module Ns_intern = B.Make_project_interner (Datatype.String.Hashtbl) (struct let name = "Verified_taint.Ns" let size = 17 end)
module Ns_names = B.Make_project_int_tbl (struct type t = string let name = "Verified_taint.Ns_names" let repr = "" let size = 17 end)
let ns_of_string = function
  | "default" -> Z.zero | "private" -> Z.one | "public" -> Z.of_int 2
  | s -> let i = Ns_intern.intern_int s + 2 in if not (Ns_names.mem i) then Ns_names.replace i s; Z.of_int i
let string_of_ns z =
  if Z.equal z Z.zero then default_ns else if Z.equal z Z.one then private_ns
  else if Z.equal z (Z.of_int 2) then public_ns
  else if Z.fits_int z then Option.value ~default:(Z.to_string z) (Ns_names.find_opt (Z.to_int z))
  else Z.to_string z

(* Zero-allocation weak hash-consing over Taint_core's HptmapVerified Patricia trees *)
let rec pt_sample_hash hv b acc = function
  | C.Empty -> acc | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (hv v)
  | C.Branch (p, m, l, r) -> if b <= 1 then B.mix_pt (B.mix_pt acc (Z.hash p)) (Z.hash m) else let h = b lsr 1 in pt_sample_hash hv (b - h) (pt_sample_hash hv h acc l) r
let pt_node_hash hv = function
  | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix_pt (B.mix_pt 1 (Z.hash k)) (hv v)
  | C.Branch (p, b, l, r) -> B.mix_pt (B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash b)) (pt_sample_hash hv 4 (pt_sample_hash hv 4 17 l) r)
let pt_node_equal veq a b = a == b || match a, b with
  | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> veq v1 v2 && Z.equal k1 k2
  | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2 | _ -> false
let rec pt_intern_rec rv merge = function
  | C.Empty -> C.Empty | C.Leaf (k, v) as n -> let v' = rv v in merge (if v' == v then n else C.Leaf (k, v'))
  | C.Branch (p, b, l, r) as n -> let l' = pt_intern_rec rv merge l and r' = pt_intern_rec rv merge r in merge (if l' == l && r' == r then n else C.Branch (p, b, l', r'))

let equal_itvs a b = a == b || match a, b with
  | C.IItvBot, C.IItvBot | C.IItvTop, C.IItvTop -> true
  | C.IItvList l1, C.IItvList l2 -> List.equal (fun (a1, b1) (a2, b2) -> Z.equal a1 a2 && Z.equal b1 b2) l1 l2 | _ -> false
let hash_itvs = function C.IItvBot -> 1 | C.IItvTop -> 2 | C.IItvList l -> B.hash_list (fun (a, b) -> B.mix2 (Z.hash a) (Z.hash b)) 7 l
module Itv_hc = B.Make_weak_val (struct type t = C.int_intervals let equal = equal_itvs let hash = hash_itvs let initial_size = 2048 end)
module Tz_hc = B.Make_ptree_hc_fast (struct
  type node = C.int_intervals C.ptree type value = C.int_intervals
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal ( == ) let hash_node = pt_node_hash hash_itvs let intern_rec_with = pt_intern_rec let initial_size = 8192
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Itv_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)
module Ss_hc = B.Make_ptree_hc_fast (struct
  type node = C.stmt_set type value = unit
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal (fun () () -> true) let hash_node = pt_node_hash (fun () -> 1)
  let intern_leaf_val n = n let intern_rec_with = pt_intern_rec let initial_size = 1024
end)

let equal_tzone a b = a == b || match a, b with
  | C.TZMap m1, C.TZMap m2 -> m1 == m2 | C.TZTop (C.BSTop, o1), C.TZTop (C.BSTop, o2) -> Z.equal o1 o2
  | C.TZTop (C.BSFin l1, o1), C.TZTop (C.BSFin l2, o2) -> Z.equal o1 o2 && List.equal Z.equal l1 l2 | _ -> false
let hash_tzone = function
  | C.TZMap m -> B.mix2 13 (Tz_hc.node_hash m) | C.TZTop (C.BSTop, o) -> B.mix2 3 (Z.hash o)
  | C.TZTop (C.BSFin l, o) -> B.mix2 (B.hash_list Z.hash 5 l) (Z.hash o)
let equal_single (a : C.single_taint_state) (b : C.single_taint_state) =
  a == b || (a.C.ts_tainted_call = b.C.ts_tainted_call && a.C.ts_assumes == b.C.ts_assumes
             && equal_tzone a.C.ts_data b.C.ts_data && equal_tzone a.C.ts_control b.C.ts_control)
let hash_single (t : C.single_taint_state) =
  B.mix4 (hash_tzone t.C.ts_data) (hash_tzone t.C.ts_control) (Ss_hc.node_hash t.C.ts_assumes) (B.hash_bool t.C.ts_tainted_call)
module Single_hc = B.Make_weak_val (struct type t = C.single_taint_state let equal = equal_single let hash = hash_single let initial_size = 4096 end)
module Mt_hc = B.Make_ptree_hc_fast (struct
  type node = C.single_taint_state C.ptree type value = C.single_taint_state
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal ( == ) let hash_node = pt_node_hash hash_single let intern_rec_with = pt_intern_rec let initial_size = 4096
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Single_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)
let hc : C.taint_hc_hooks = {
  C.thc_intern_tz = Tz_hc.intern; thc_fast_eq_tz = Tz_hc.phys_eq; thc_val_eq_itv = equal_itvs;
  thc_intern_ss = Ss_hc.intern; thc_fast_eq_ss = Ss_hc.phys_eq;
  thc_intern_mt = Mt_hc.intern; thc_fast_eq_mt = Mt_hc.phys_eq; thc_val_eq_ts = equal_single;
}

(* Zones, model_env, postdominance, and O(1) State datatype *)

let add_itv acc (lo, hi) = C.insert_itv lo hi acc

let itvs_of (i : Int_Intervals.t) : C.int_intervals =
  if Int_Intervals.is_top i then C.IItvTop
  else match Int_Intervals.project_set i with
    | [] -> C.IItvBot
    | l -> C.IItvList (List.fold_left add_itv [] l)

module ZoneMemo = B.Make_project_ephemeron_cache (struct
  type key = Memory_zone.t type value = C.tzone option
  let name = "Verified_taint.ZoneMemo" let equal = Memory_zone.equal let hash = Memory_zone.hash let initial_size = 2048
end)

let tz_add_entry id s acc = C.api_tz_add_hc hc id s acc

let zone_of_mz = ZoneMemo.memo (function
  | Memory_zone.Top (Base.SetLattice.Top, _) -> Some C.api_z_top
  | Memory_zone.Top (Base.SetLattice.Set _, _) -> None
  | Memory_zone.Map _ as z ->
    try Some (Memory_zone.fold_i (fun b itvs acc ->
      let id = G.zid b in
      if Z.lt id Z.zero then raise Exit else match itvs_of itvs with C.IItvBot -> acc | s -> tz_add_entry id s acc) z C.api_z_bottom)
    with Exit | Abstract_interp.Error_Top -> None)

let over z = Option.value ~default:C.api_z_top (zone_of_mz z)
let under z = Option.value ~default:C.api_z_bottom (zone_of_mz z)

let mz_of_tzone_opt = function
  | None -> Memory_zone.top
  | Some m ->
    List.fold_left (fun acc (id, s) ->
      match G.base_of_zid id with
      | None -> acc
      | Some b ->
        let itvs = match s with
          | C.IItvBot -> Int_Intervals.bottom | C.IItvTop -> Int_Intervals.top | C.IItvList l -> Int_Intervals.inject l
        in Memory_zone.join acc (Memory_zone.inject b itvs)) Memory_zone.bottom m

let mz_of_tzone (z : C.tzone) : Memory_zone.t =
  mz_of_tzone_opt (C.api_tz_to_list z)

let model_env : C.model_env = fun id ->
  match G.base_of_zid id with
  | None -> { C.bi_kind = C.BKAbsolute; bi_validity = C.VInvalid; bi_read_only = false }
  | Some b ->
    let bi_kind = match B.classify_base_kind b with
      | B.BKNull -> C.BKNull | B.BKGlobal -> C.BKGlobal | B.BKFormal -> C.BKFormal
      | B.BKLocal -> C.BKLocal | B.BKLogic -> C.BKLogic | B.BKAllocated -> C.BKAllocated | B.BKAbsolute -> C.BKAbsolute
    and bi_validity = match B.classify_base_validity (Base.validity b) with
      | B.BVInvalid -> C.VInvalid | B.BVEmpty -> C.VEmpty | B.BVKnown (lo, hi) -> C.VKnown (lo, hi)
      | B.BVUnknown (lo, k, hi) -> C.VUnknown (lo, Option.value ~default:(Z.pred lo) k, hi)
      | B.BVVariable (w, mn, mx) -> C.VVariable (w, mn, mx)
    in { C.bi_kind; bi_validity; bi_read_only = false }

let sid (s : Cil_types.stmt) : Z.t = Z.of_int s.Cil_types.sid
let postdom cur s =
  try
    let c, _ = Kernel_function.find_from_sid (Z.to_int cur)
    and t, _ = Kernel_function.find_from_sid (Z.to_int s) in
    Dominators.postdominates c t
  with Not_found -> false

type state = C.multi_taint_state
let equal_state a b =
  a == b || match a, b with C.MTTop, C.MTTop -> true | C.MTMap m1, C.MTMap m2 -> m1 == m2 | _ -> false
let cmp_state a b =
  if equal_state a b then 0
  else match a, b with
    | C.MTTop, _ -> -1 | _, C.MTTop -> 1
    | C.MTMap m1, C.MTMap m2 -> Int.compare (Mt_hc.tag_of m1) (Mt_hc.tag_of m2)
let hash_state = function C.MTTop -> 0 | C.MTMap m -> 1 + Mt_hc.tag_of m

let pretty_single fmt (t : C.single_taint_state) =
  Format.fprintf fmt "@[<v>Locations (data): %a@,Locations (control): %a@,Assume statements: %a@,Tainted call: %b@]"
    Memory_zone.pretty (mz_of_tzone t.C.ts_data) Memory_zone.pretty (mz_of_tzone t.C.ts_control)
    (Format.pp_print_list ~pp_sep:Format.pp_print_space (fun f z -> Format.pp_print_string f (Z.to_string z)))
    (C.api_ss_elements t.C.ts_assumes) t.C.ts_tainted_call

(* Representation conversion of an extracted base set into Eva's. *)
let base_set_of_core (bs : C.base_set) : Base.SetLattice.t =
  match bs with C.BSTop -> Base.SetLattice.top | C.BSFin l -> B.base_set_of_zids l

let pretty_mt_bindings fmt = function
  | None -> Format.pp_print_string fmt "TOP (everything tainted)"
  | Some m -> Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list (fun f (ns, t) -> Format.fprintf f "%s:@;<1 2>%a" (string_of_ns ns) pretty_single t)) m

let pretty_state fmt (s : state) =
  pretty_mt_bindings fmt (C.api_mt_bindings s)

let rehash_tzone = function C.TZMap m -> C.TZMap (Tz_hc.intern_rec ~rehash_val:Itv_hc.intern m) | z -> z
let rehash_single (t : C.single_taint_state) =
  Single_hc.intern { t with C.ts_data = rehash_tzone t.C.ts_data; ts_control = rehash_tzone t.C.ts_control; ts_assumes = Ss_hc.intern_rec t.C.ts_assumes }
let rehash_state = function C.MTTop -> C.MTTop | C.MTMap m -> C.MTMap (Mt_hc.intern_rec ~rehash_val:rehash_single m)

module State = struct
  include Datatype.Make_with_collections (struct
    include Datatype.Serializable_undefined
    type t = state
    let name = "Verified_taint.State"
    let reprs = [ C.api_mt_empty ]
    let compare = cmp_state let equal = equal_state let hash = hash_state let pretty = pretty_state
    let copy = Datatype.identity let rehash = rehash_state
  end)
  let name = "verified-taint"
  let top = C.api_mt_top
end

(* Eva valuation / auto-taint / callee-zone / recursion plumbing *)

let loc_of_lval valuation lv = valuation.Abstract_domain.find_loc_def lv
let bottom_loc = Precise_locs.make_precise_loc Precise_locs.bottom_addr_bits ~size:(Z_or_top.of_int 0)

let lval_info to_loc (lval : Eva_ast.lval) : C.lval_info * Memory_zone.t =
  let zone, indirect, is_singleton =
    match lval.Eva_ast.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset -> Locations.zone_of_varinfo vi, Memory_zone.bottom, true
    | _ ->
      let ploc = to_loc lval in
      let deps = Eva_ast.PreciseDepsOf.deps_of_lval to_loc Locations.Write lval in
      deps.Deps.data, deps.Deps.indirect, Precise_locs.cardinal_zero_or_one ploc
  in
  let lv_data, lv_is_singleton = match zone_of_mz zone with Some z -> z, is_singleton | None -> C.api_z_top, false in
  { C.lv_data; lv_indirect = over indirect; lv_is_singleton }, zone

let deps_of_exp valuation to_loc (exp : Eva_ast.exp) : C.deps =
  let to_loc =
    if not (ignore_singletons ()) then to_loc
    else fun lv ->
      match valuation.Abstract_domain.find (Eva_ast.Build.lval lv) with
      | `Value { Eval.value = { Eval.v = `Bottom; _ }; _ } -> bottom_loc
      | `Value { Eval.value = { Eval.v = `Value v; _ }; _ } when Cvalue.V.cardinal_zero_or_one v -> bottom_loc
      | _ -> to_loc lv
  in
  let d = Eva_ast.PreciseDepsOf.deps_of_exp to_loc exp in
  { C.deps_data = over d.Deps.data; deps_indirect = over d.Deps.indirect }

let filter_public_zone =
  Memory_zone.filter_base (fun base ->
    match Base.typeof base with None -> false | Some typ -> Ast_types.C.has_qualifier public_ns typ)

let auto_taint_arg_fns = [ "fgets"; "gets"; "fread"; "fread_unlocked"; "fgets_unlocked"; "getline"; "read" ]
let auto_taint_var_fns = [ "fscanf", 1; "scanf", 0 ]
let auto_taint_res_fns = [ "getchar"; "getc" ]

let auto_buffer_target (arg : (Precise_locs.precise_location, Cvalue.V.t) Eval.argument) : C.auto_target =
  match Eval.value_assigned arg.Eval.avalue with
  | `Bottom -> C.AutoNone
  | `Value value ->
    match Addresses.Bits.of_bytes value with
    | Addresses.Bits.Top _ -> C.AutoTop
    | bits -> C.AutoBases (List.map G.zid (G.bases_of_bits bits))

let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l
let rec take n = function x :: r when n > 0 -> x :: take (n - 1) r | _ -> []

let join_auto_buffer_arg (acc : C.auto_target)
    (arg : (Precise_locs.precise_location, Cvalue.V.t) Eval.argument) : C.auto_target =
  C.api_join_auto_target acc (auto_buffer_target arg)

let auto_taint_target (call : (Precise_locs.precise_location, Cvalue.V.t) Eval.call) : C.auto_target =
  let vi = Kernel_function.get_vi call.Eval.kf in
  let nm = vi.Cil_types.vorig_name in
  let var_pos =
    if Ast_attributes.contains "fc_stdlib_generated" vi.Cil_types.vattr then List.assoc_opt nm auto_taint_var_fns else None
  in
  match var_pos with
  | Some pos ->
    (match drop pos call.Eval.arguments with
     | { Eval.concrete = { Eva_ast.node = Eva_ast.StartOf { Eva_ast.node = (Eva_ast.Var svi, Eva_ast.NoOffset); _ }; _ }; _ } :: rest
       when Ast_info.is_string_literal svi ->
       (match Globals.Vars.get_string_literal svi with
        | Cil_types.Str s ->
          let n = List.length (String.split_on_char '%' s) - 1 in
          List.fold_left join_auto_buffer_arg C.AutoNone (take n rest)
        | Cil_types.Wstr _ -> C.AutoNone)
     | _ -> C.AutoNone)
  | None when List.mem nm auto_taint_arg_fns ->
    (match List.find_opt (fun (a : (Precise_locs.precise_location, Cvalue.V.t) Eval.argument) ->
       match a.Eval.formal.Cil_types.vtype.Cil_types.tnode with Cil_types.TPtr _ | Cil_types.TArray _ -> true | _ -> false)
       call.Eval.arguments with Some arg -> auto_buffer_target arg | None -> C.AutoNone)
  | None when List.mem nm auto_taint_res_fns ->
    (match call.Eval.return with Some rvi -> C.AutoBases [ G.zid_of_varinfo rvi ] | None -> C.AutoNone)
  | None -> C.AutoNone

let callee_zone valuation (stmt : Cil_types.stmt) : C.tzone =
  let rec ez (e : Eva_ast.exp) = match e.Eva_ast.node with
    | Eva_ast.Lval { Eva_ast.node = (Eva_ast.Var vi, Eva_ast.NoOffset); _ } -> over (Locations.zone_of_varinfo vi)
    | Eva_ast.CastE (_, e1) -> ez e1
    | _ -> over (Eva_ast.PreciseDepsOf.zone_of_exp (loc_of_lval valuation) e)
  in
  match stmt.Cil_types.skind with
  | Cil_types.Instr (Cil_types.Call (_, Cil_types.Mem e, _, _)) -> ez (Eva_ast.translate_exp e)
  | _ -> C.api_z_bottom

let is_recursive kf =
  match Eva__Current_callstack.get () with
  | None -> true | Some cs -> List.length (List.filter (Kernel_function.equal kf) (Callstack.to_kf_list cs)) > 1
let subst_of (r : Eval.recursion) = List.map (fun (a, b) -> (G.zid_of_varinfo a, G.zid_of_varinfo b)) r.Eval.substitution
let pending_lhs_indirect : C.tzone option ref = ref None

(* The domain *)

module Caches = B.Make_domain_caches (struct
  type t = state let name = "Verified_taint" let equal = equal_state let hash = hash_state
end)

module Domain = struct
  include State
  include Domain_builder.Complete (State)
  type nonrec state = state and value = Cvalue.V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval and location_dependencies = Main_locations.ploc and top = C.api_mt_top
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_mt_is_included_hc hc) a b
  (* No equal-state shortcut: on two equal maps [mt_join_map_hc] and
     [mt_narrow_map_hc] answer the first through [thc_fast_eq_mt], and [MTTop]
     absorbs; [mt_widen_hc] is [mt_join_hc]. *)
  let join a b = Caches.Join.merge_idempotent_with Fun.id (C.api_mt_join_hc hc) a b
  let widen _kf _stmt a b = Caches.Widen.merge (C.api_mt_widen_hc hc) a b
  let narrow a b = B.to_value (Caches.Narrow.merge_idempotent_with Fun.id (C.api_mt_narrow_hc hc) a b)
  let top_query = `Value (Cvalue.V.top, None), Alarmset.all
  let extract_expr ~oracle:_ _ _ _ = top_query
  let extract_lval ~oracle:_ _ _ _ _ = top_query
  let update _ state = `Value state
  let empty () = C.api_mt_empty
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state

  (* assign, assume and logic_assign pass their case as an option; None keeps the state. *)
  let assign ~pos (lv : location Eval.left_value) exp _v valuation state =
    let case = match Position.stmt pos with
      | None -> None
      | Some stmt ->
        let to_loc = loc_of_lval valuation in
        let info, lv_zone = lval_info to_loc lv.Eval.lval in
        let deps = deps_of_exp valuation to_loc exp and st_id = sid stmt in
        if secure_flow_analysis () then begin
          let pub_mz = filter_public_zone lv_zone in
          let d_int, c_int = C.api_mt_assign_interference_hc hc postdom st_id (over pub_mz) info deps state in
          let warn w k = Self.warning ~wkey:w ~loc:(Position.loc pos) ~once:true
              "@[<hv 2>%s non-interference violation on@ @[<hov>{%a}@]" k Memory_zone.pretty pub_mz in
          if d_int then warn wkey_sf_direct "direct";
          if c_int then warn wkey_sf_indirect "indirect"
        end;
        Some ((st_id, info), deps) in
    B.to_value (C.api_mt_assign_hc_opt hc postdom case state)

  let assume ~pos exp _b valuation state =
    let case = match Position.stmt pos with
      | None -> None
      | Some stmt ->
        let exp_mz = Eva_ast.PreciseDepsOf.zone_of_exp (loc_of_lval valuation) exp in
        let exp_zone = over exp_mz and st_id = sid stmt in
        if secure_flow_analysis () && C.api_mt_assume_interference_hc hc postdom st_id exp_zone state then
          Self.warning ~wkey:wkey_sf_assume ~loc:(Position.loc pos) ~once:true
            "@[<hv 2>non-interference violation on condition involving@ @[<hov>{%a}@]" Memory_zone.pretty exp_mz;
        Some (st_id, exp_zone) in
    B.to_value (C.api_mt_assume_hc_opt hc postdom case state)

  let start_call ~pos (call : (location, value) Eval.call) (recursion : Eval.recursion option) valuation state =
    let stmt = Position.Local.stmt pos and to_loc = loc_of_lval valuation in
    let args = List.map (fun (a : (location, value) Eval.argument) ->
      over (Locations.zone_of_varinfo a.Eval.formal), deps_of_exp valuation to_loc a.Eval.concrete) call.Eval.arguments in
    let fz = callee_zone valuation stmt in
    match recursion with
    | None -> B.to_value (C.api_mt_start_call_hc hc postdom (sid stmt) fz args state)
    | Some r -> B.to_value (C.api_mt_start_recursive_call_hc hc postdom (sid stmt) fz (subst_of r) args state)

  let finalize_call ~pos:_ call (recursion : Eval.recursion option) ~pre ~post =
    let s = match recursion with
      | None -> C.api_mt_finalize_call_hc hc pre post
      | Some r -> C.api_mt_finalize_recursive_call_hc hc (subst_of r) (G.zids_of_hptset r.Eval.base_withdrawal) pre post
    in
    B.to_value (if auto_taint () then C.api_mt_apply_auto_taint_hc hc model_env (ns_of_string auto_ns) (auto_taint_target call) s else s)

  let show_ns_taint fmt exp_zone (ns, ts) =
    Format.fprintf fmt "%s@.%B" (string_of_ns ns) (C.api_ts_intersects ts exp_zone)

  let show_mt_bindings fmt exp_zone = function
    | None -> Format.fprintf fmt "top@."
    | Some m -> List.iter (show_ns_taint fmt exp_zone) m

  let show_expr valuation state fmt exp =
    let exp_zone = over (Eva_ast.PreciseDepsOf.zone_of_exp (loc_of_lval valuation) exp) in
    show_mt_bindings fmt exp_zone (C.api_mt_bindings state)

  let logic_assign assign location state =
    let case = match assign with
      | None | Some ((Eval.Frees _ | Eval.Allocates _), _) -> None
      | Some (Eval.Assigns (_, deps), pre) ->
        let lhs_ind = match !pending_lhs_indirect with
          | Some z -> z
          | None -> warn_fallback "logic_assign without the cvalue pre-state: assigned-address dependencies taken as top"; C.api_z_top
        in
        let items = List.map (fun (d : location Eval.logic_dependency) ->
          match d.Eval.location with
          | Eval.Address _ -> C.LDAddress
          | Eval.Location loc ->
            let z = over (Precise_locs.enumerate_valid_bits Locations.Read loc) in
            if d.Eval.direct then C.LDDirect z else C.LDIndirect z) deps in
        let dst = over (Precise_locs.enumerate_valid_bits Locations.Write location) in
        Some (((items, Some lhs_ind), dst), pre) in
    C.api_mt_logic_assign_deps_hc_opt hc case state

  let enter_scope _kind vars state =
    let sf = secure_flow_analysis () in
    let zones = if not sf then [] else List.filter_map (fun vi ->
      if Ast_types.C.has_qualifier private_ns vi.Cil_types.vtype then Some (over (Locations.zone_of_varinfo vi)) else None) vars in
    C.api_mt_enter_scope_hc hc sf zones state

  let leave_scope kf vars state = C.api_mt_leave_scope_hc hc (is_recursive kf) (G.zids_of_varinfos vars) state
  let relate bases state = base_set_of_core (C.api_mt_relate (G.zids_of_hptset bases) state)
  let filter bases state = C.api_mt_filter_hc hc (G.zids_of_hptset bases) state
  let project = filter
  let reuse bases ~current_input ~previous_output = C.api_mt_reuse_hc hc (G.zids_of_hptset bases) current_input previous_output
  let overwrite bases ~on ~by = reuse bases ~current_input:on ~previous_output:by
end

let registered =
  Eva.Domain.register ~name:"verified-taint"
    ~descr:"Taint analysis whose state, lattice, transfer functions, ACSL \
            taint operations and Mem_exec operations are the extracted, \
            Rocq-verified Taint_core."
    ~priority:6 (module Domain)

(* Engine drop-in overlay (#48): the sids of the active tainted assume
   statements of each namespace, queried by the patched trace partitioning. *)
let all_assumes_ints s =
  List.map (List.map Z.to_int) (C.api_mt_all_assumes s)

let () = Eva__Engine_taint_hooks.register_assume_probe Domain.key all_assumes_ints

(* ACSL: \tainted*, security_status, and "taint"/"taints" extensions *)

let term_taint_namespaces (term : Cil_types.term) =
  if term.Cil_types.term_name = [] then [ default_ns ] else term.Cil_types.term_name

let eval_tlval_zone cvalue_env term =
  try Some (Eval_terms.eval_tlval_as_zone_under_over ~alarm_mode:Eval_terms.Fail Locations.Read cvalue_env term)
  with Eval_terms.LogicEvalError _ -> None

let eval_term_zone cvalue_env term =
  match eval_tlval_zone cvalue_env term with
  | Some _ as x -> x
  | None ->
    try
      let r = Eval_terms.eval_term ~alarm_mode:Eval_terms.Fail cvalue_env term in
      match Cil_datatype.Logic_label.Map.bindings r.Eval_terms.ldeps with
      | [ Cil_types.BuiltinLabel Cil_types.Here, z ] -> Some (Memory_zone.bottom, z) | _ -> None
    with Eval_terms.LogicEvalError _ -> None

let rec lower_taint_pred cvalue_env (p : Cil_types.predicate) : C.taint_pred =
  let leaf pos nss kind arg =
    match eval_term_zone cvalue_env arg with
    | None -> C.TPUnknown | Some (u_mz, o_mz) -> C.TPLeaf (pos, List.map ns_of_string nss, kind, over o_mz, under u_mz)
  in
  match p.Cil_types.pred_content with
  | Cil_types.Ptrue -> C.TPTrue | Cil_types.Pfalse -> C.TPFalse
  | Cil_types.Pand (p1, p2) -> C.TPAnd (lower_taint_pred cvalue_env p1, lower_taint_pred cvalue_env p2)
  | Cil_types.Por (p1, p2) -> C.TPOr (lower_taint_pred cvalue_env p1, lower_taint_pred cvalue_env p2)
  | Cil_types.Pnot p1 -> C.TPNot (lower_taint_pred cvalue_env p1)
  | Cil_types.Papp ({ Cil_types.l_var_info = { Cil_types.lv_name; _ }; _ }, _, [ arg ]) ->
    (match lv_name with
     | "\\tainted_directly" -> leaf true (term_taint_namespaces arg) C.ATDirect arg
     | "\\tainted_indirectly" -> leaf true (term_taint_namespaces arg) C.ATIndirect arg
     | "\\tainted" -> leaf true (term_taint_namespaces arg) C.ATBoth arg | _ -> C.TPUnknown)
  | Cil_types.Prel ((Cil_types.Req | Cil_types.Rneq as op), { Cil_types.term_node = Cil_types.Tapp (f, _, [ arg ]); _ }, t)
  | Cil_types.Prel ((Cil_types.Req | Cil_types.Rneq as op), t, { Cil_types.term_node = Cil_types.Tapp (f, _, [ arg ]); _ }) ->
    if not (String.equal "security_status" f.Cil_types.l_var_info.Cil_types.lv_name) then C.TPUnknown
    else
      (match t.Cil_types.term_node with
       | Cil_types.TLval (Cil_types.TVar { Cil_types.lv_name; _ }, Cil_types.TNoOffset) when String.equal lv_name private_ns ->
         leaf (op = Cil_types.Req) [ private_ns ] C.ATBoth arg
       | Cil_types.TLval (Cil_types.TVar { Cil_types.lv_name; _ }, Cil_types.TNoOffset) when String.equal lv_name public_ns ->
         leaf (op = Cil_types.Rneq) [ private_ns ] C.ATBoth arg
       | _ -> C.TPUnknown)
  | _ -> C.TPUnknown

let acsl_taint_direct ns z state =
  C.api_mt_acsl_taint_hc hc ns C.ATDirect z state

let interpret_taint_extension cvalue_env state terms =
  let taint_term state term =
    match eval_tlval_zone cvalue_env term with
    | None ->
      Self.warning ~wkey ~current:true ~once:true "Cannot evaluate term %a in taint annotation; ignoring." Printer.pp_term term; state
    | Some (under_mz, over_mz) ->
      if not (Memory_zone.equal under_mz over_mz) then
        Self.warning ~wkey ~current:true ~once:true
          "Cannot precisely evaluate term %a in taint annotation; over-approximating."
          Printer.pp_term term;
      (* Engine drop-in overlay (#34): Mem_exec must know the bases written. *)
      Eva__Engine_taint_hooks.record_logic_written (Memory_zone.get_bases over_mz);
      let ns = List.map ns_of_string (term_taint_namespaces term) in
      acsl_taint_direct ns (over over_mz) state
  in
  List.fold_left taint_term state terms

let lhs_indirect_zone cvalue_pre (it : Cil_types.identified_term) : C.tzone =
  let term = it.Cil_types.it_content in
  if Logic_utils.is_result term then C.api_z_bottom
  else try
    let deps = Eval_terms.tlval_deps (Eval_terms.env_assigns ~pre:cvalue_pre) term in
    over (Cil_datatype.Logic_label.Map.fold (fun _ z acc -> Memory_zone.join z acc) deps Memory_zone.bottom)
  with Eval_terms.LogicEvalError _ -> C.api_z_top

let decode_taint_truth = function
  | C.TTrue -> Alarmset.True
  | C.TFalse -> Alarmset.False
  | C.TUnknown -> Alarmset.Unknown

let eval_taint_pred cvalue_env taint predicate =
  decode_taint_truth (C.api_eval_taint_pred_hc hc taint (lower_taint_pred cvalue_env predicate))

let reduce_taint_pred cvalue_env taint predicate positive =
  C.api_reduce_taint_pred_hc hc positive (lower_taint_pred cvalue_env predicate) taint

let interpret_taint_logic (module Abstract : Eva__Abstractions.S) : (module Eva__Abstractions.S) =
  match Abstract.Dom.get Eva__Cvalue_domain.State.key, Abstract.Dom.get Domain.key with
  | None, _ | _, None -> (module Abstract)
  | Some get_cvalue_state, Some get_taint_state ->
    let module Dom = struct
      include Abstract.Dom
      let get_states env state =
        let get_cv s = fst (get_cvalue_state s) in
        Eval_terms.make_env { env with Abstract_domain.states = fun l -> get_cv (env.Abstract_domain.states l) } (get_cv state),
        get_taint_state state

      let evaluate_predicate env state predicate =
        match Abstract.Dom.evaluate_predicate env state predicate with
        | Alarmset.Unknown ->
          let cvalue_env, taint = get_states env state in
          eval_taint_pred cvalue_env taint predicate
        | x -> x

      let reduce_by_predicate env state predicate positive =
        match Abstract.Dom.reduce_by_predicate env state predicate positive with
        | `Bottom -> `Bottom
        | `Value state ->
          let cvalue_env, taint = get_states env state in
          `Value (Abstract.Dom.set Domain.key (reduce_taint_pred cvalue_env taint predicate positive) state)

      let interpret_acsl_extension (extension : Cil_types.acsl_extension) env state =
        let state = Abstract.Dom.interpret_acsl_extension extension env state in
        if String.equal extension.Cil_types.ext_name "taint" || String.equal extension.Cil_types.ext_name "taints" then
          match extension.Cil_types.ext_kind with
          | Cil_types.Ext_terms terms ->
            let cvalue_env, taint = get_states env state in
            Abstract.Dom.set Domain.key (interpret_taint_extension cvalue_env taint terms) state
          | _ -> Self.warning ~wkey ~current:true ~once:true "Invalid taint annotation %a; ignoring." Printer.pp_extended extension; state
        else state

      let logic_assign assign location state =
        let prev = !pending_lhs_indirect in
        (match assign with
         | Some (Eval.Assigns (term, _), pre) -> pending_lhs_indirect := Some (lhs_indirect_zone (fst (get_cvalue_state pre)) term)
         | _ -> pending_lhs_indirect := None);
        Fun.protect ~finally:(fun () -> pending_lhs_indirect := prev) (fun () -> Abstract.Dom.logic_assign assign location state)
    end in
    (module struct module Ctx = Abstract.Ctx module Val = Abstract.Val module Loc = Abstract.Loc module Dom = Dom end)

let () = Eva__Abstractions.Hooks.register interpret_taint_logic
