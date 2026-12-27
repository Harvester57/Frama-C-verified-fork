(* verified-symbolic-locs: thin Eva domain adapter backed by HptmapVerified-based
   SymbolicLocs_core + SymLocsCexp (../../../symbolic-locs-verified/rocq/extracted/)
   with weak hash-consed Patricia trees via Dropin_bridge.
   Eliminates defects #57-#61. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Symbolic_locs_core_rocq
module B = Dropin_bridge
module V = Cvalue.V
module Alarmset = Eva__Alarmset
module Deps = Eva__Eva_ast_deps.PreciseDepsOf

let debug = Sys.getenv_opt "SYMLOCS_DBG" = Some "1"
let ( let* ) = Stdlib.Option.bind
let sc () = Z.of_int (Int_set.get_small_cardinal ())

(* Weak hash-consing over SymbolicLocs_core Patricia trees via Dropin_bridge *)
module Pt = B.Make_ptree_hc_family (struct
  type 'a t = 'a C.ptree
  let empty = C.Empty and is_empty = function C.Empty -> true | _ -> false
  let leaf k v = C.Leaf (k, v) and branch p m l r = C.Branch (p, m, l, r)
  let case n ~on_empty ~on_leaf ~on_branch = match n with
    | C.Empty -> on_empty () | C.Leaf (k, v) -> on_leaf k v | C.Branch (p, m, l, r) -> on_branch p m l r
end)

let bkt_val_eq (a : (C.sym_expr * C.cval) list) b = a == b || C.bkt_eqb (fun x y -> C.aval_eqb x y) a b
let bkt_zone_eq (a : (C.sym_expr * C.zone) list) b = a == b || C.bkt_eqb (fun x y -> C.zone_eqb x y) a b
let bkt_bmap_eq (a : C.sym_expr list) b = a == b || C.klist_eqb a b
let hash_fval = function C.FNaN -> 7 | C.FItv (lo, hi, n) -> B.hash_fval_floats lo hi n
let hash_ival = function
  | C.ISet l -> B.hash_list Z.hash 11 l | C.IFloat32 f -> B.mix 12 (hash_fval f)
  | C.IFloat64 f -> B.mix 13 (hash_fval f) | C.ITop i -> B.hash_bounds (i.C.min, i.C.max, i.C.rem, i.C.modu)
let hash_bset = function C.BSTop -> 1 | C.BSFin l -> B.hash_list Z.hash 3 l
let hash_cval = function C.CVTop (bs, o) -> B.mix3 17 (hash_bset bs) (Z.hash o) | C.CVMap m -> B.hash_list (fun (b, iv) -> B.mix (Z.hash b) (hash_ival iv)) 19 m
let hash_itvs = function C.IItvBot -> 1 | C.IItvTop -> 2 | C.IItvList l -> B.hash_z_pairs 3 l
let hash_zone = function C.ZTop (bs, o) -> B.mix3 23 (hash_bset bs) (Z.hash o) | C.ZMap m -> B.hash_list (fun (b, ivs) -> B.mix (Z.hash b) (hash_itvs ivs)) 29 m
let hash_sym_expr k = Z.to_int (C.sym_expr_hash k)
let hash_val_bkt l = B.hash_list (fun (k, v) -> B.mix_pt (hash_sym_expr k) (hash_cval v)) 17 l
let hash_zone_bkt l = B.hash_list (fun (k, z) -> B.mix_pt (hash_sym_expr k) (hash_zone z)) 19 l
let hash_bkt l = B.hash_list hash_sym_expr 23 l

module Val_hc = Pt.Make_weak (struct type t = (C.sym_expr * C.cval) list let eq = bkt_val_eq and hash = hash_val_bkt and val_size = 4096 and size = 8192 end)
module Zone_hc = Pt.Make_weak (struct type t = (C.sym_expr * C.zone) list let eq = bkt_zone_eq and hash = hash_zone_bkt and val_size = 4096 and size = 8192 end)
module Bmap_hc = Pt.Make_weak (struct type t = C.sym_expr list let eq = bkt_bmap_eq and hash = hash_bkt and val_size = 4096 and size = 8192 end)

let hc : C.sl_hc_hooks = {
  C.slhc_intern_val = Val_hc.intern; slhc_fast_eq_val = Val_hc.phys_eq; slhc_val_eq_val = bkt_val_eq;
  slhc_intern_zone = Zone_hc.intern; slhc_fast_eq_zone = Zone_hc.phys_eq; slhc_val_eq_zone = bkt_zone_eq;
  slhc_intern_bmap = Bmap_hc.intern; slhc_fast_eq_bmap = Bmap_hc.phys_eq; slhc_val_eq_bmap = bkt_bmap_eq;
}

(* Pure Eva AST -> SymLocsCexp raw syntax marshaling *)

let raw_typ_of_typ t = match B.classify_int_typ t, B.fkind_is_double_opt t, B.pointee_typ_opt t with
  | Some (bits, signed, is_bool), _, _ -> C.SRTInt (bits, signed, is_bool)
  | None, Some dbl, _ -> C.SRTFloat dbl | None, None, Some t' -> C.SRTPtr (B.typ_bytes_size_opt t') | None, None, None -> C.SRTOther

let raw_binop_of op (e1 : Eva_ast.exp) = match op with
  | Eva_ast.PlusA -> C.SRBPlusA | Eva_ast.MinusA -> C.SRBMinusA | Eva_ast.Mult -> C.SRBMult
  | Eva_ast.Div -> C.SRBDiv | Eva_ast.Mod -> C.SRBMod | Eva_ast.BAnd -> C.SRBBAnd | Eva_ast.BOr -> C.SRBBOr | Eva_ast.BXor -> C.SRBBXor
  | Eva_ast.Lt -> C.SRBLt | Eva_ast.Gt -> C.SRBGt | Eva_ast.Le -> C.SRBLe | Eva_ast.Ge -> C.SRBGe
  | Eva_ast.Eq -> C.SRBEq | Eva_ast.Ne -> C.SRBNe
  | Eva_ast.PlusPI -> C.SRBPlusPI (B.ptr_elem_bytes e1.Eva_ast.typ) | Eva_ast.MinusPI -> C.SRBMinusPI (B.ptr_elem_bytes e1.Eva_ast.typ) | _ -> C.SRBOther

let rec raw_of_exp tag_lv (e : Eva_ast.exp) = match e.Eva_ast.node with
  | Eva_ast.Const (Eva_ast.CInt64 (z, Cil_types.IBool, _)) -> C.SCEConstInt (z, Z.one, false)
  | Eva_ast.Const (Eva_ast.CInt64 (z, ik, _)) -> C.SCEConstInt (z, Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)
  | Eva_ast.Const (Eva_ast.CReal (f, (Cil_types.FDouble | Cil_types.FFloat64), _)) -> C.SCEConstFloat (B.f64_bits_of_float_u f, true, true)
  | Eva_ast.Const (Eva_ast.CReal (f, (Cil_types.FFloat | Cil_types.FFloat32), _)) -> C.SCEConstFloat (B.f32_bits_of_float f, false, B.single_exact f)
  | Eva_ast.Const (Eva_ast.CEnum (_, e1)) -> raw_of_exp tag_lv e1
  | Eva_ast.Const _ | Eva_ast.SizeOfArray _ -> C.SCEOther
  | Eva_ast.Lval lv -> C.SCELval (tag_lv (Some e) lv, raw_of_lval tag_lv lv)
  | Eva_ast.UnOp (op, e1, t) ->
    C.SCEUnOp ((match op with Eva_ast.Neg -> C.SRUNeg | Eva_ast.BNot -> C.SRUBNot | Eva_ast.LNot -> C.SRULNot), raw_of_exp tag_lv e1, raw_typ_of_typ t)
  | Eva_ast.BinOp (op, e1, e2, t) -> C.SCEBinOp (raw_binop_of op e1, raw_of_exp tag_lv e1, raw_of_exp tag_lv e2, raw_typ_of_typ t)
  | Eva_ast.CastE (t, e1) -> C.SCECast (raw_typ_of_typ t, raw_of_exp tag_lv e1)
  | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> C.SCEAddrOf (raw_of_lval tag_lv lv)
and raw_of_offset tag_lv typ = function
  | Eva_ast.NoOffset -> C.SCONoOffset
  | Eva_ast.Field (f, rest) -> C.SCOField (f.Cil_types.fbitfield <> None, Option.map fst (B.field_bits_offset_opt f), raw_of_offset tag_lv f.Cil_types.ftype rest)
  | Eva_ast.Index (i, rest) -> match B.array_elem_typ_opt typ with
    | Some elt -> C.SCOIndex (raw_of_exp tag_lv i, B.typ_bytes_size_opt elt, raw_of_offset tag_lv elt rest)
    | None -> C.SCOIndex (C.SCEOther, None, C.SCONoOffset)
and raw_of_lval tag_lv (lv : Eva_ast.lval) =
  let host, off = lv.Eva_ast.node and rty = raw_typ_of_typ lv.Eva_ast.typ and lvol = Ast_types.C.is_volatile lv.Eva_ast.typ in
  match host with
  | Eva_ast.Var vi -> C.SCLVar (B.bijective_bid_vi vi, rty, lvol || Ast_types.C.is_volatile vi.Cil_types.vtype, raw_of_offset tag_lv vi.Cil_types.vtype off)
  | Eva_ast.Mem e -> match B.pointee_typ_opt e.Eva_ast.typ with
    | Some pt -> C.SCLMem (raw_of_exp tag_lv e, true, rty, lvol, raw_of_offset tag_lv pt off) | None -> C.SCLMem (C.SCEOther, false, rty, lvol, C.SCONoOffset)
let no_tag _ _ = Z.zero

(* Cvalue.V & Memory_zone <-> SymbolicLocs_core *)

let ival_of fk ~null iv =
  if Ival.is_bottom iv then Some (C.ISet [])
  else if B.is_pure_float_ival iv then
    if not null then None else let* dbl = fk in let* fb = B.ival_to_fval_bits iv in
    match fb with
    | B.FBNaN -> Some (if dbl then C.IFloat64 C.FNaN else C.IFloat32 C.FNaN)
    | B.FBItv (lo_b, hi_b, nan) ->
      let lo = B.bits_to_float lo_b and hi = B.bits_to_float hi_b in
      if dbl || (B.single_exact lo && B.single_exact hi) then Some (if dbl then C.IFloat64 (C.FItv (lo, hi, nan)) else C.IFloat32 (C.FItv (lo, hi, nan))) else None
  else match Ival.project_small_set iv with
    | Some l -> let l = B.sort_dedup_z l in if Z.leq (Z.of_int (List.length l)) (sc ()) then Some (C.ISet l) else None
    | None -> let* b = B.ival_to_bounds iv in Some (C.ITop { C.min = b.B.ib_min; max = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu })

let fval_back k = function
  | C.FNaN -> Some (Ival.inject_float Fval.nan)
  | C.FItv (lo, hi, nan) ->
    if Float.is_nan lo || Float.is_nan hi then None
    else let flo = Fval.F.of_float lo and fhi = Fval.F.of_float hi and ok = k <> Fval.Single || (B.single_exact lo && B.single_exact hi) in
      if Fval.F.compare flo fhi > 0 || not ok then None else Some (Ival.inject_float (Fval.inject ~nan k flo fhi))

let ival_back = function
  | C.ISet l -> Some (List.fold_left (fun acc z -> Ival.join acc (Ival.inject_singleton z)) Ival.bottom l)
  | C.ITop { C.min; max; rem; modu } -> if Z.gt modu Z.zero && Z.leq Z.zero rem && Z.lt rem modu then Some (Ival.inject_interval ~min ~max ~rem ~modu) else None
  | C.IFloat64 fv -> fval_back Fval.Double fv | C.IFloat32 fv -> fval_back Fval.Single fv

let v_back = function C.CVTop _ -> None
  | C.CVMap m -> List.fold_left (fun acc (b, iv) ->
      let* acc = acc in let* base = B.base_of_bijective_bid b in let* ival = ival_back iv in
      Some (if Ival.is_bottom ival then acc else V.add base ival acc)) (Some V.bottom) m

let cval_of_v fk v =
  let raw = match v with
    | V.Top (Base.SetLattice.Top, _) -> Some (C.CVTop (C.BSTop, Z.zero))
    | V.Top (Base.SetLattice.Set s, _) -> Some (C.CVTop (C.BSFin (B.sort_dedup_z (List.filter (fun z -> Z.gt z Z.zero) (B.bijective_bids_of_hptset s))), Z.zero))
    | V.Map _ ->
      let* entries = V.fold_topset_ok (fun b iv acc ->
        let* acc = acc in let* civ = ival_of fk ~null:(Base.is_null b) iv in
        match civ with C.ISet [] -> Some acc | _ -> Some ((B.bijective_bid b, civ) :: acc)) v (Some []) in
      Some (C.CVMap (B.sort_assoc_z entries))
  in let* cv = raw in match cv with
  | C.CVTop _ -> Some cv | C.CVMap _ -> match v_back cv with Some v' when V.equal v v' -> Some cv | _ -> None

module ZoneMemo = B.Make_zone_cache (struct type value = C.zone let name = "Verified_symbolic_locs.ZoneMemo" and initial_size = 2048 end)
let zone_of_mz_uncached z =
  match B.zone_to_core ~base_id:B.bijective_bid ~base_of_id:B.base_of_bijective_bid z with
  | B.CZTop B.CBSTop -> C.api_zone_top
  | B.CZTop (B.CBSFin ids) -> C.api_zone_of_bit_entries (List.map (fun b -> (b, None)) ids)
  | B.CZMap entries -> C.api_zone_of_bit_entries (List.map (fun (b, br) -> (b, match br with B.CBRTop -> None | B.CBRList rs -> Some rs)) entries)
let zone_of_mz = ZoneMemo.memo zone_of_mz_uncached

let rec pp_sym fmt = function
  | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
  | C.EConstFloat (b, d) -> Format.fprintf fmt "0x%s%s" (Z.format "%x" b) (if d then "" else "f")
  | C.ELVar (v, _, _) -> B.pretty_bijective_bid fmt v | C.ELMem (p, _, _) -> Format.fprintf fmt "*(%a)" pp_sym p
  | C.EAddrOf lv -> Format.fprintf fmt "&%a" pp_sym lv | C.EUnOp (_, e1, _) -> Format.fprintf fmt "unop(%a)" pp_sym e1
  | C.EBinOp (_, e1, e2, _) -> Format.fprintf fmt "(%a op %a)" pp_sym e1 pp_sym e2 | C.ECast (_, e1) -> Format.fprintf fmt "(cast)%a" pp_sym e1

let equal_state (a : C.sl_state) (b : C.sl_state) = a == b || (a.C.sl_values == b.C.sl_values && a.C.sl_zones == b.C.sl_zones)
let compare_state a b = if equal_state a b then 0 else B.cmp2 (Int.compare (Val_hc.tag_of a.C.sl_values) (Val_hc.tag_of b.C.sl_values)) (fun () -> Int.compare (Zone_hc.tag_of a.C.sl_zones) (Zone_hc.tag_of b.C.sl_zones))
let hash_state s = B.mix_pt (Val_hc.tag_of s.C.sl_values) (Zone_hc.tag_of s.C.sl_zones)
let rehash_state (s : C.sl_state) =
  { C.sl_values = Val_hc.rehash_tree s.C.sl_values; sl_zones = Zone_hc.rehash_tree s.C.sl_zones;
    sl_deps = Bmap_hc.rehash_tree s.C.sl_deps; sl_syn = Bmap_hc.rehash_tree s.C.sl_syn }

module State = B.Make_domain_state (struct
  type t = C.sl_state
  let datatype_name = "Verified_symbolic_locs.State" and domain_name = "verified-symbolic-locs" and top = C.api_top and reprs = [ C.api_top ]
  let compare = compare_state and equal = equal_state and hash = hash_state and copy = Datatype.identity and rehash = rehash_state
  let pretty fmt s = Format.fprintf fmt "@[<v>%a@]"
    (Format.pp_print_list (fun f (k, cv) ->
       let pp_v f cv = match v_back cv with Some v -> V.pretty f v | None -> Format.pp_print_string f "<top>" in
       Format.fprintf f "%a -> %a" pp_sym k pp_v cv)) (C.api_values_sorted s)
end)

(* Eva valuation entries & Domain *)

let lower_cexp_tagged tag_lv e = C.api_lower_cexp_tagged (raw_of_exp tag_lv e)
let decode_tag_lookup tags id matched = if matched then Hashtbl.find_opt tags (Z.to_int id) else None
let lookup_tag_match tags s (s', id) = decode_tag_lookup tags id (C.api_sym_expr_eqb s s')

let is_interesting_sym_entry get_locs valuation tags recs k =
  let lookup s = List.find_map (lookup_tag_match tags s) recs in
  let imprecise_loc s = match lookup s with Some (_, lv) -> not (Precise_locs.cardinal_zero_or_one (get_locs lv)) | None -> false in
  let imprecise_val s = match lookup s with
    | Some (Some e1, _) -> (match valuation.Abstract_domain.find e1 with
        | `Top -> true | `Value r1 -> match r1.Eval.value.Eval.v with `Bottom -> false | `Value v1 -> not (V.cardinal_zero_or_one v1))
    | _ -> false in
  C.api_interesting_exp imprecise_loc imprecise_val k

let build_val_entry get_locs e k cv = C.api_entry k cv (zone_of_mz (Deps.zone_of_exp get_locs e))

let entries (valuation : (V.t, Precise_locs.precise_location, 'o) Abstract_domain.valuation) : C.val_entry list =
  let get_locs lv = valuation.Abstract_domain.find_loc_def lv in
  List.rev (valuation.Abstract_domain.fold (fun e (r : (V.t, 'o) Eval.record_val) acc ->
    match r.Eval.reductness, r.Eval.value.Eval.v, r.Eval.value.Eval.initialized, r.Eval.value.Eval.escaping with
    | (Eval.Created | Eval.Reduced), `Value v, true, false ->
      let tags : (int, Eva_ast.exp option * Eva_ast.lval) Hashtbl.t = Hashtbl.create 8 and next_id = ref 0 in
      let tag_lv eo lv = incr next_id; Hashtbl.replace tags !next_id (eo, lv); Z.of_int !next_id in
      (match lower_cexp_tagged tag_lv e with
       | Some (k, recs) when is_interesting_sym_entry get_locs valuation tags recs k ->
         (match cval_of_v (B.fkind_is_double_opt e.Eva_ast.typ) v with Some cv -> build_val_entry get_locs e k cv :: acc | None -> acc)
       | _ -> acc)
    | _ -> acc) [])

let rec_bases (r : Eval.recursion) =
  List.concat_map (fun (v, v') -> [ B.bijective_bid_vi v; B.bijective_bid_vi v' ]) r.Eval.substitution
  @ B.bijective_bids_of_vis r.Eval.withdrawal @ B.bijective_bids_of_hptset r.Eval.base_withdrawal
let query_result = function Some v -> `Value (v, None), Alarmset.none | None -> B.top_cval_query

module Caches = B.Make_domain_caches (struct type t = C.sl_state let name = "Verified_symbolic_locs" and equal = equal_state and hash = hash_state end)
let cached_sc = ref (-1)
let ensure_sc_caches () = let cur = Int_set.get_small_cardinal () in if cur <> !cached_sc then (cached_sc := cur; Caches.clear_join_widen ())

module Domain = struct
  include State
  include Domain_builder.Complete (State)
  type nonrec state = State.t and value = V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval and location_dependencies = Main_locations.ploc
  let top = C.api_top and empty () = C.api_empty
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_is_included_hc hc) a b
  let join a b = ensure_sc_caches (); Caches.Join.merge_idempotent_with Fun.id (C.api_join_hc_fast hc equal_state (sc ())) a b
  let widen _kf _stmt a b = ensure_sc_caches (); Caches.Widen.merge (C.api_widen_hc_fast hc equal_state (sc ()) []) a b
  let narrow a b = B.to_value (C.api_narrow a b)
  let initialize_variable = B.default_init_var and initialize_variable_using_type = B.default_init_var_type
  let relate _ _ = Base.SetLattice.empty and project _ _ = C.api_top
  let query_key k_opt state = query_result (Stdlib.Option.bind (C.api_extract_opt k_opt state) v_back)
  let extract_expr ~oracle:_ _ state expr = query_key (if state.C.sl_values == C.Empty then None else C.api_lower_cexp (raw_of_exp no_tag expr)) state
  let extract_lval ~oracle:_ _ state lv _ = query_key (if state.C.sl_values == C.Empty then None else C.api_lower_clval (raw_of_lval no_tag lv)) state
  let update valuation state = B.to_value (C.api_update_hc hc (entries valuation) state)
  let assume ~pos:_ _ _ valuation state = B.to_value (C.api_assume_hc hc (entries valuation) state)

  let assign ~pos:_ (lv : location Eval.left_value) _expr (v : (location, value) Eval.assigned) valuation state =
    let ents = entries valuation and get_locs lv = valuation.Abstract_domain.find_loc_def lv in
    let loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let z_lv = zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc) in
    let volatile = valuation.Abstract_domain.is_volatile (`Lval lv.Eval.lval)
    and scalar = Ast_types.C.is_scalar lv.Eval.lval.Eva_ast.typ and exact = Locations.cardinal_zero_or_one loc in
    let k_opt = C.api_lower_clval (raw_of_lval no_tag lv.Eval.lval) in
    let z_ind = if k_opt = None then C.api_zone_bottom else zone_of_mz (Deps.indirect_zone_of_lval get_locs lv.Eval.lval) in
    let ov = Stdlib.Option.bind k_opt (fun k -> Stdlib.Option.bind (B.assigned_clean_cvalue v) (cval_of_v (C.api_expr_fkind k))) in
    let res = C.api_assign_lval_hc hc ents k_opt z_lv z_ind ov exact volatile scalar state in
    if debug then Format.eprintf "DBG assign state=%a@." State.pretty res; B.to_value res

  let start_call ~pos:_ _ recursion valuation state = B.to_value (C.api_start_call_hc hc (entries valuation) (Option.map rec_bases recursion) state)
  let finalize_call ~pos:_ _ recursion ~pre:_ ~post = B.to_value (C.api_finalize_call_hc hc (Option.map rec_bases recursion) post)
  let enter_scope _ vars state = C.api_enter_scope_hc hc (B.bijective_bids_of_vis vars) state
  let leave_scope _ vars state = C.api_leave_scope_hc hc (B.bijective_bids_of_vis vars) state

  let logic_assign assigns location state =
    let loc = Precise_locs.imprecise_location location in
    let is_free = match assigns with Some (Eval.Frees _, _) -> true | _ -> false in
    (* Fail closed when is_free and addr is Top: free_bases = None -> core returns sl_top. *)
    let free_bases = if not is_free then None else match loc.Locations.addr with
      | Addresses.Bits.Top _ -> None | Addresses.Bits.Map _ -> Some (Addresses.Bits.fold_bases (fun b acc -> B.bijective_bid b :: acc) loc.Locations.addr []) in
    let z = if is_free then C.api_zone_bottom else zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc) in
    C.api_logic_assign_dispatch_hc hc is_free free_bases z state

  let filter bases state = C.api_filter_hc hc (B.bijective_bids_of_hptset bases) state
  let reuse bases ~current_input ~previous_output = C.api_reuse_hc hc (B.bijective_bids_of_hptset bases) current_input previous_output
  let overwrite bases ~on ~by:_ = C.api_overwrite_hc hc (B.bijective_bids_of_hptset bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-symbolic-locs"
    ~descr:"Symbolic locations domain whose state, lattice, invalidation, \
            transfer functions and Mem_exec hooks are the extracted, \
            Rocq-verified SymbolicLocs_core on HptmapVerified."
    ~priority:9 (module Domain)
