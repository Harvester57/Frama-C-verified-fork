(* verified-bitwise: thin Eva abstract value + domain adapter backed by
   BitwiseOffsm_core + BitwiseCexp (../../../bitwise-offsm-verified/rocq/extracted/)
   and shared Dropin_bridge marshaling + weak hash-consed HptmapVerified trees.
   Eliminates defects #35-#41 and #17. See ./NOTES.md. *)

open Frama_c_kernel
open Lattice_bounds
open Eva
module C = Bitwise_offsm_rocq
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Abstractions = Eva__Abstractions
module Structure = Eva__Structure
open Bottom.Operators

let store_redundant = false
let le () = Machine.little_endian ()

(* Model environment & Cvalue / Ival / Fval / Location marshaling *)

let model_env : C.model_env =
  B.make_model_env ~base_of_id:B.base_of_bijective_bid
    ~default:{ C.bi_kind = C.BKGlobal; bi_validity = C.VInvalid; bi_read_only = false }
    ~build:(fun k v b ->
      let bi_kind = match k with
        | B.BKNull -> C.BKNull | B.BKGlobal -> C.BKGlobal | B.BKFormal -> C.BKFormal
        | B.BKLocal -> C.BKLocal | B.BKLogic -> C.BKLogic | B.BKAllocated -> C.BKAllocated | B.BKAbsolute -> C.BKAbsolute
      and bi_validity = match v with
        | B.BVInvalid -> C.VInvalid | B.BVEmpty -> C.VEmpty | B.BVKnown (a, e) -> C.VKnown (a, e)
        | B.BVUnknown (a, k, e) -> C.VUnknown (a, Option.value ~default:Z.minus_one k, e) | B.BVVariable (w, mn, mx) -> C.VVariable (w, mn, mx)
      in { C.bi_kind; bi_validity; bi_read_only = Base.is_read_only b })

let ival_in_of_ival i = match B.ival_to_bounds i with
  | None -> if Ival.is_bottom i then C.IBot else C.IRange (None, None, Z.zero, Z.one)
  | Some b -> C.IRange (b.B.ib_min, b.B.ib_max, b.B.ib_rem, b.B.ib_modu)

let fval_itv_to_core is_f32 fb fe nan =
  if is_f32 then C.FItv (C.flt32_of_bits (B.f32_bits_of_float fb), C.flt32_of_bits (B.f32_bits_of_float fe), nan)
  else C.FItv (C.flt64_of_bits (B.f64_bits_of_float_u fb), C.flt64_of_bits (B.f64_bits_of_float_u fe), nan)

let fval_to_core is_f32 fv = match Fval.min_and_max fv with
  | None, _ -> C.FNaN | Some (b, e), nan -> fval_itv_to_core is_f32 (Fval.F.to_float b) (Fval.F.to_float e) nan

let fval_top_core is_f32 = fval_itv_to_core is_f32 neg_infinity infinity true

(* Fail closed on NaN / inverted endpoints / Fval.inject exception via Dropin_bridge. *)
let fval_itv_of_core is_f32 b e nan =
  let fb, fe =
    if is_f32 then B.float_of_f32_bits (C.flt32_to_bits b), B.float_of_f32_bits (C.flt32_to_bits e)
    else B.float_of_f64_bits_u (C.flt64_to_bits b), B.float_of_f64_bits_u (C.flt64_to_bits e)
  in B.fval_of_floats_checked ~is_f32 ~nan fb fe

let fval_of_core is_f32 = function
  | C.FNaN -> Fval.nan | C.FItv (b, e, nan) -> fval_itv_of_core is_f32 b e nan

let ival_to_core ?(is_f32 = false) i =
  if Ival.is_bottom i then C.ISet []
  else if B.is_pure_float_ival i then
    (* Fail closed on float projection failure: widen to float top, never integer top. *)
    try let fv = Ival.project_float i in if is_f32 then C.IFloat32 (fval_to_core true fv) else C.IFloat64 (fval_to_core false fv)
    with _ -> if is_f32 then C.IFloat32 (fval_top_core true) else C.IFloat64 (fval_top_core false)
  else match Ival.project_small_set i with
    | Some l -> C.ISet (B.sort_dedup_z l)
    | None -> match B.ival_to_bounds i with
      | Some b -> C.ITop { C.min = b.B.ib_min; max = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu } | None -> C.ITop C.top

let ival_of_core = function
  | C.ISet [] -> Ival.bottom | C.ISet [ x ] -> Ival.inject_singleton x
  | C.ISet l -> List.fold_left (fun acc x -> Ival.join acc (Ival.inject_singleton x)) Ival.bottom l
  | C.IFloat32 fv -> Ival.inject_float (fval_of_core true fv) | C.IFloat64 fv -> Ival.inject_float (fval_of_core false fv)
  | C.ITop t -> B.ival_of_bounds_norm ~min:t.C.min ~max:t.C.max ~rem:t.C.rem ~modu:t.C.modu

let cval_to_core ?(is_f32 = false) = function
  | Cvalue.V.Top (Base.SetLattice.Top, _) -> C.CVTop (C.BSTop, Z.zero)
  | Cvalue.V.Top (Base.SetLattice.Set s, _) -> C.CVTop (C.BSFin (B.sort_dedup_z (B.bijective_bids_of_hptset s)), Z.zero)
  | Cvalue.V.Map _ as v ->
    C.CVMap (B.sort_assoc_z (Cvalue.V.fold_topset_ok (fun b i acc ->
      if Ival.is_bottom i then acc else (B.bijective_bid b, ival_to_core ~is_f32 i) :: acc) v []))

(* Fail closed on unknown base id in CVTop(BSFin) or CVMap -> Cvalue.V.top. *)
let cval_of_core = function
  | C.CVTop (C.BSTop, _) -> Cvalue.V.top | C.CVTop (C.BSFin bs, _) -> B.cval_top_of_bijective_bids bs
  | C.CVMap entries ->
    List.fold_left (fun acc (z, iv) ->
      if Cvalue.V.equal acc Cvalue.V.top then Cvalue.V.top
      else let i = ival_of_core iv in
        if Ival.is_bottom i then acc
        else match B.base_of_bijective_bid z with Some b -> Cvalue.V.join acc (Cvalue.V.inject b i) | None -> Cvalue.V.top)
      Cvalue.V.bottom entries

let scalar_type_of_eval_typ = function
  | Eval_typ.TSInt ik -> Some (C.STInt (Z.of_int ik.Eval_typ.i_bits, ik.Eval_typ.i_signed))
  | Eval_typ.TSPtr ik -> Some (C.STPtr (Z.of_int ik.Eval_typ.i_bits))
  | Eval_typ.TSFloat Cil_types.FFloat -> Some (C.STFloat false) | Eval_typ.TSFloat Cil_types.FDouble -> Some (C.STFloat true) | Eval_typ.TSFloat _ -> None
let scalar_type_of_typ typ = Stdlib.Option.bind (Eval_typ.classify_as_scalar typ) scalar_type_of_eval_typ
let is_bool_eval_typ = function Eval_typ.TSInt ik -> ik.Eval_typ.i_bits = 1 && not ik.Eval_typ.i_signed | _ -> false
let is_f32_scalar = function C.STFloat false -> true | _ -> false

let location_of_fc (loc : Locations.t) : C.location =
  let loc_addr = match loc.Locations.addr with
    | Addresses.Bits.Top (Base.SetLattice.Top, _) -> C.ABTop (C.BSTop, Z.zero)
    | Addresses.Bits.Top (Base.SetLattice.Set s, _) -> C.ABTop (C.BSFin (B.sort_dedup_z (B.bijective_bids_of_hptset s)), Z.zero)
    | Addresses.Bits.Map _ -> C.ABMap (B.sort_assoc_z (Addresses.Bits.fold_topset_ok (fun b i acc -> (B.bijective_bid b, ival_in_of_ival i) :: acc) loc.Locations.addr []))
  and loc_size = match loc.Locations.size with `Top -> C.STop | `Value z -> C.SValue z in
  { C.loc_addr; loc_size }

(* Weak hash-consing via Dropin_bridge *)
module Pt = B.Make_ptree_hc_family (struct
  type 'a t = 'a C.ptree
  let empty = C.Empty and is_empty = function C.Empty -> true | _ -> false
  let leaf k v = C.Leaf (k, v) and branch p m l r = C.Branch (p, m, l, r)
  let case n ~on_empty ~on_leaf ~on_branch = match n with
    | C.Empty -> on_empty () | C.Leaf (k, v) -> on_leaf k v | C.Branch (p, m, l, r) -> on_branch p m l r
end)

let equal_offsm a b = a == b || C.bw_cmp_offsm a b = 0 and hash_offsm o = Z.to_int (C.bw_hash_offsm o)
module Tree_hc = Pt.Make_weak (struct type t = C.offsetmap let eq = equal_offsm and hash = hash_offsm and val_size = 4096 and size = 8192 end)
let intern_offsm = function [] -> [] | o -> Tree_hc.Val_hc.intern o
let intern_offsm_or_top = function C.Top -> C.Top | C.O o -> C.O (intern_offsm o)

module Pset_hc = B.Make_pset_cache (struct
  type pset = C.pset let name = "Verified_bitwise.Pset_hc" and empty = C.ps_empty and add k s = C.ps_add k s and base_id = B.bijective_bid and initial_size = 1024
end)

let pretty_offsm fmt (o : C.offsetmap) =
  let pp_vou f v = match v.C.vou_val with
    | C.VBot -> Format.pp_print_string f "INDET" | C.VZero -> Format.pp_print_string f "0" | C.VTop -> Format.pp_print_string f "[--..--]"
    | C.VInt (mn, mx, r, m) ->
      let opt = function None -> "--" | Some z -> Z.to_string z in
      if Z.equal m Z.one then Format.fprintf f "[%s..%s]" (opt mn) (opt mx) else Format.fprintf f "[%s..%s],%s%%%s" (opt mn) (opt mx) (Z.to_string r) (Z.to_string m) in
  Format.fprintf fmt "@[<hov 2>{%a}@]" (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ")
    (fun f s -> Format.fprintf f "[%s..%s] -> %a" (Z.to_string s.C.sl_lo) (Z.to_string s.C.sl_hi) pp_vou s.C.sl_val)) o

let pretty_offsm_or_top fmt = function C.Top -> Format.pp_print_string fmt "TopO" | C.O o -> Format.fprintf fmt "O %a" pretty_offsm o
let equal_state a b = a == b || match a, b with C.BWBottom, C.BWBottom | C.BWTop, C.BWTop -> true | C.BWMap ma, C.BWMap mb -> ma == mb | _ -> false
let compare_state a b = if equal_state a b then 0 else match a, b with
  | C.BWBottom, _ -> -1 | _, C.BWBottom -> 1 | C.BWTop, _ -> 1 | _, C.BWTop -> -1 | C.BWMap ma, C.BWMap mb -> Int.compare (Tree_hc.tag_of ma) (Tree_hc.tag_of mb)
let hash_state = function C.BWBottom -> 11 | C.BWTop -> 23 | C.BWMap m -> 37 + Tree_hc.tag_of m * 65599
let pretty_bw_map fmt m = Format.fprintf fmt "@[<v>%a@]"
  (Format.pp_print_list ~pp_sep:Format.pp_print_cut (fun f (k, o) -> Format.fprintf f "%a -> %a" B.pretty_bijective_bid k pretty_offsm o)) (C.pt_to_list m)
let pretty_state fmt = function C.BWBottom -> Format.pp_print_string fmt "BOTTOM" | C.BWTop -> Format.pp_print_string fmt "TOP"
  | C.BWMap C.Empty -> Format.pp_print_string fmt "EMPTY" | C.BWMap m -> pretty_bw_map fmt m

let ov_phys_eq a b = a == b || match a, b with C.O x, C.O y -> x == y | _ -> false
let ov_or_bottom = function C.Bottom -> `Bottom | C.Value v -> `Value (intern_offsm_or_top v)
let state_or_bottom = function C.BWBottom -> `Bottom | st -> `Value st

module Verified_Offsm : Abstract_value.Leaf with type t = C.offsm_or_top and type context = unit = struct
  include Datatype.Make_with_collections (struct
    type t = C.offsm_or_top
    let name = "Verified_bitwise.offsm_or_top" and rehash = intern_offsm_or_top and structural_descr = Structural_descr.t_abstract
    let reprs = [ C.Top; C.O [] ] and compare a b = C.bw_cmp_offsm_or_top a b and equal a b = a == b || C.bw_cmp_offsm_or_top a b = 0
    let hash v = Z.to_int (C.bw_hash_offsm_or_top v) and copy = Datatype.identity and pretty = pretty_offsm_or_top and mem_project = Datatype.never_any_project
  end)
  type context = unit
  let context = Abstract_context.Leaf (module Unit_context) and key = Structure.Key_Value.create_key "verified_bitwise_offsm"
  let pretty_typ _ fmt v = pretty fmt v and top = C.api_ov_top and zero = C.Top and top_int = C.Top
  let is_included a b = a == b || match a, b with _, C.Top -> true | C.O x, C.O y when x == y -> true | _ -> C.api_ov_is_included a b
  let join a b = intern_offsm_or_top (C.api_ov_join_fast ov_phys_eq a b)
  let narrow a b = ov_or_bottom (C.api_ov_narrow_fast ov_phys_eq (le ()) a b)
  let inject_int typ i = Stdlib.Option.fold ~none:C.api_ov_top ~some:(fun bits -> intern_offsm_or_top (C.bw_cexp_inject_int bits i)) (B.typ_bits_size_opt typ)
  let assume_non_zero v = `Unknown v and assume_bounded _ _ v = `Unknown v and assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v and assume_aligned _ v = `Unknown v and assume_comparable _ v1 v2 = `Unknown (v1, v2)
  let resolve_functions _ = `Top, true and replace_base _ v = v and rewrap_integer _ _ o = o
  let backward_binop _ ~input_type:_ ~resulting_type:_ _ ~left:_ ~right:_ ~result:_ = `Value (None, None)
  let backward_unop _ ~typ_arg:_ _ ~arg:_ ~res:_ = `Value None and backward_cast _ ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ = `Value None
  let constant _ e _ = if store_redundant then (match Eva_ast.fold_to_integer e with Some i -> inject_int e.Eva_ast.typ i | None -> C.Top) else C.Top
  let forward_unop _ _ op o = B.to_value (match op with Eva_ast.BNot -> intern_offsm_or_top (C.api_ov_forward_unop C.BwBNot o) | _ -> C.api_ov_top)
  let forward_binop _ _ op o1 o2 = B.to_value (match op with
    | Eva_ast.BAnd -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBAnd o1 o2)
    | Eva_ast.BOr -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBOr o1 o2)
    | Eva_ast.BXor -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBXor o1 o2) | _ -> C.api_ov_top)
  let forward_cast _ ~src_type ~dst_type o =
    B.to_value (intern_offsm_or_top (C.bw_cexp_forward_cast (le ()) (scalar_type_of_eval_typ src_type) (scalar_type_of_eval_typ dst_type) (is_bool_eval_typ dst_type) o))
end

(* Reduced product hook: CVal <-> Verified_Offsm *)

let narrow_cval_from_core orig cv =
  let narrowed = Cvalue.V.narrow orig (cval_of_core cv) in if Cvalue.V.is_bottom narrowed then `Bottom else `Value narrowed
let reduced_unop_plan st v offsm =
  let is_flt, f32, f64 = B.singleton_float_bits v in
  C.bw_cexp_reduced_unop_plan (le ()) st C.BwBNot (cval_to_core ~is_f32:(is_f32_scalar st) v) is_flt f32 f64 offsm
let reduced_binop_prep st bop lv rv lo ro =
  let is_f32 = is_f32_scalar st and _, lf32, lf64 = B.singleton_float_bits lv and _, rf32, rf64 = B.singleton_float_bits rv in
  let lcv = cval_to_core ~is_f32 lv and rcv = cval_to_core ~is_f32 rv in
  let lo', ro' = C.bw_cexp_reduced_binop_prep st bop lcv rcv lf32 lf64 rf32 rf64 lo ro in lcv, rcv, lo', ro'
let reduced_binop_finish st bop lcv rcv cv_res lo ro = C.bw_cexp_reduced_binop_finish (le ()) st bop lcv rcv cv_res lo ro
let reduced_rewrap_plan range orig offsm = C.bw_cexp_rewrap_integer (le ()) (Z.of_int range.Eval_typ.i_bits) range.Eval_typ.i_signed (cval_to_core orig) offsm
let reduced_cast_plan ~src_type ~dst_type cv_in_v cv_res_v o_in o_res =
  let src_t = scalar_type_of_eval_typ src_type and dst_t = scalar_type_of_eval_typ dst_type in
  C.bw_cexp_reduced_cast_finish (le ()) src_t dst_t (is_bool_eval_typ dst_type)
    (cval_to_core ~is_f32:(Option.fold ~none:false ~some:is_f32_scalar src_t) cv_in_v)
    (cval_to_core ~is_f32:(Option.fold ~none:false ~some:is_f32_scalar dst_t) cv_res_v) o_in o_res

let () =
  Abstractions.Hooks.register @@ fun (module Abstraction) ->
  let module Val = Abstraction.Val in
  match Val.get Main_values.CVal.key, Val.get Verified_Offsm.key with
  | None, _ | _, None -> (module Abstraction)
  | Some get_cvalue, Some get_offsm ->
    let module Value = struct
      include Abstraction.Val
      let set_cvalue = set Main_values.CVal.key and set_offsm = set Verified_Offsm.key
      let forward_unop context typ op t = match op, scalar_type_of_typ typ with
        | Eva_ast.BNot, Some st ->
          (match reduced_unop_plan st (get_cvalue t) (get_offsm t) with
           | C.UnopUseCore p' -> `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue (cval_of_core p'.C.pv_cval) t))
           | C.UnopNarrowNative (o1, p') ->
             let* res = forward_unop context typ op (set_offsm (intern_offsm_or_top o1) t) in
             let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
             `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res)))
        | _ -> forward_unop context typ op t
      let forward_binop context typ op l r =
        let bw_op = match op with
          | Eva_ast.BAnd -> Some C.BwBAnd | Eva_ast.BOr -> Some C.BwBOr | Eva_ast.BXor -> Some C.BwBXor
          | Eva_ast.Shiftlt -> Some C.BwShiftlt | Eva_ast.Shiftrt -> Some C.BwShiftrt | _ -> None in
        match bw_op, scalar_type_of_typ typ with
        | Some bop, Some st ->
          let lcv, rcv, lo, ro = reduced_binop_prep st bop (get_cvalue l) (get_cvalue r) (get_offsm l) (get_offsm r) in
          let* res = forward_binop context typ op (set_offsm (intern_offsm_or_top lo) l) (set_offsm (intern_offsm_or_top ro) r) in
          (match reduced_binop_finish st bop lcv rcv (cval_to_core ~is_f32:(is_f32_scalar st) (get_cvalue res)) lo ro with
           | C.BinopKeepNativeCval o' -> `Value (set_offsm (intern_offsm_or_top o') res)
           | C.BinopNarrowCval p' ->
             let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
             `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res)))
        | _ -> forward_binop context typ op l r
      let rewrap_integer context range t =
        let res = rewrap_integer context range t in let orig = get_cvalue res in
        match reduced_rewrap_plan range orig (get_offsm res) with
        | None -> res | Some cv' -> match narrow_cval_from_core orig cv' with `Value v' -> set_cvalue v' res | `Bottom -> res
      let forward_cast context ~src_type ~dst_type t =
        let* res = forward_cast context ~src_type ~dst_type t in
        match reduced_cast_plan ~src_type ~dst_type (get_cvalue t) (get_cvalue res) (get_offsm t) (get_offsm res) with
        | C.CastKeepNative -> `Value res
        | C.CastStrengthenOnly cv' -> let* v' = narrow_cval_from_core (get_cvalue res) cv' in `Value (set_cvalue v' res)
        | C.CastNarrowBoth p' ->
          let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
          `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res))
    end in
    (module struct include Abstraction module Val = Value end)

(* Verified bitwise memory domain *)

module Caches = B.Make_domain_caches (struct type t = C.bw_state let name = "Verified_bitwise" and equal = equal_state and hash = hash_state end)
module Memory = struct
  include B.Make_domain_state (struct
    type t = C.bw_state
    let datatype_name = "Verified_bitwise.state" and domain_name = "verified-bitwise" and top = C.api_bw_top
    let reprs = [ C.api_bw_empty; C.api_bw_top; C.api_bw_bottom ]
    let compare = compare_state and equal = equal_state and hash = hash_state and copy = Datatype.identity and pretty = pretty_state
    let rehash = function C.BWMap m -> C.BWMap (Tree_hc.intern_rec ~rehash_val:intern_offsm m) | s -> s
  end)
  let is_included a b = Caches.Inc.merge (C.bw_is_included_hc Tree_hc.phys_eq ( == ) model_env) a b
  let join a b = Caches.Join.merge (C.bw_join_hc Tree_hc.intern Tree_hc.phys_eq ( == ) model_env) a b
  let widen _kf _stmt a b = Caches.Widen.merge (C.bw_widen_hc Tree_hc.intern Tree_hc.phys_eq ( == ) model_env) a b
  let narrow a _b = `Value a
end

module Domain :
  Abstract_domain.Leaf with type state = C.bw_state and type value = C.offsm_or_top and type location = Precise_locs.precise_location
= struct
  type value = C.offsm_or_top and state = C.bw_state and location = Precise_locs.precise_location and origin
  let value_dependencies = Abstract_value.Leaf (module Verified_Offsm) and location_dependencies = Main_locations.ploc
  include (Memory : sig include Datatype.S_with_collections with type t = state include Abstract_domain.Lattice with type state := state end)
  include Domain_builder.Complete (Memory)

  let empty () = C.api_bw_empty and update _valuation st = `Value st and assume ~pos:_ _ _ _ state = `Value state
  let finalize_call ~pos:_ _call _recursion ~pre:_ ~post = `Value post and show_expr _ _ _ _ = ()
  let extract_expr ~oracle:_ _ _ _ = `Value (C.Top, None), Alarmset.all and relate _ _ = Base.SetLattice.empty
  let initialize_variable = B.default_init_var and initialize_variable_using_type = B.default_init_var_type
  let enter_scope _kind vars state = C.bw_enter_scope_hc Tree_hc.intern (B.bijective_bids_of_vis vars) state
  let leave_scope _kf vars state = C.bw_leave_scope_hc Tree_hc.intern (B.bijective_bids_of_vis vars) state

  let store_loc loc state v = state_or_bottom (C.bw_cexp_store_loc_hc Tree_hc.intern model_env (le ()) store_redundant (location_of_fc loc) v state)
  let assign ~pos:_ lv _e assignment _valuation state =
    store_loc (Precise_locs.imprecise_location lv.Eval.lloc) state (match Eval.value_assigned assignment with `Value v -> v | `Bottom -> C.Top)
  let start_call ~pos:_ call _recursion _valuation state =
    List.fold_left (fun acc arg ->
      let* st = acc in let vi = arg.Eval.formal in
      let loc = Locations.make (Addresses.Bits.inject (Base.of_varinfo vi) Ival.zero) (Bit_utils.sizeof vi.Cil_types.vtype) in
      store_loc loc st (match Eval.value_assigned arg.Eval.avalue with `Value v -> v | `Bottom -> C.Top)) (`Value state) call.Eval.arguments

  let extract_lval ~oracle:_ _context state lv locs =
    let vol = Main_locations.PLoc.is_volatile locs || Ast_types.C.is_volatile lv.Eva_ast.typ and scalar = Ast_types.C.is_scalar lv.Eva_ast.typ in
    let loc_list =
      if (not store_redundant && C.bw_cexp_is_empty_or_top state) || vol || not scalar then []
      else List.rev (Precise_locs.fold (fun l acc -> location_of_fc l :: acc) locs [])
    in B.opt_to_bottom (Stdlib.Option.map (fun v -> intern_offsm_or_top v, None) (C.bw_cexp_extract_lval_fold model_env (le ()) store_redundant vol scalar state loc_list)), Alarmset.all

  let filter bases state = C.bw_filter_shape_hc Tree_hc.intern (Pset_hc.of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by = C.bw_cexp_overwrite_hc Tree_hc.intern Tree_hc.phys_eq (Pset_hc.of_hptset bases) on by
  let reuse bases ~current_input ~previous_output = overwrite bases ~on:current_input ~by:previous_output
  let logic_assign _assign location state = C.bw_kill_hc Tree_hc.intern model_env (le ()) (location_of_fc (Precise_locs.imprecise_location location)) state
end

let registered =
  Eva.Domain.register ~name:"verified-bitwise"
    ~descr:"Rocq-verified bitwise offsetmap domain (BitwiseOffsm_core)." ~priority:6 (module Domain)
