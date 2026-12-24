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

(* ------------------------------------------------------------------------ *)
(* Model environment & Cvalue / Ival / Fval / Location marshaling           *)
(* ------------------------------------------------------------------------ *)

let model_env : C.model_env = fun z ->
  match B.base_of_bijective_bid z with
  | None -> { C.bi_kind = C.BKGlobal; bi_validity = C.VInvalid; bi_read_only = false }
  | Some b ->
    let bi_kind =
      match B.classify_base_kind b with
      | B.BKNull -> C.BKNull | B.BKGlobal -> C.BKGlobal | B.BKFormal -> C.BKFormal
      | B.BKLocal -> C.BKLocal | B.BKLogic -> C.BKLogic
      | B.BKAllocated -> C.BKAllocated | B.BKAbsolute -> C.BKAbsolute
    and bi_validity =
      match B.classify_base_validity (Base.validity b) with
      | B.BVInvalid -> C.VInvalid | B.BVEmpty -> C.VEmpty
      | B.BVKnown (a, e) -> C.VKnown (a, e)
      | B.BVUnknown (a, k, e) -> C.VUnknown (a, Option.value ~default:Z.minus_one k, e)
      | B.BVVariable (w, mn, mx) -> C.VVariable (w, mn, mx)
    in
    { C.bi_kind; bi_validity; bi_read_only = Base.is_read_only b }

let ival_in_of_ival (i : Ival.t) : C.ival_in =
  match B.ival_to_bounds i with
  | None -> if Ival.is_bottom i then C.IBot else C.IRange (None, None, Z.zero, Z.one)
  | Some b -> C.IRange (b.B.ib_min, b.B.ib_max, b.B.ib_rem, b.B.ib_modu)

let fval_itv_to_core (is_f32 : bool) (fb : float) (fe : float) (nan : bool) : C.fval =
  if is_f32 then
    C.FItv (C.flt32_of_bits (B.f32_bits_of_float fb),
            C.flt32_of_bits (B.f32_bits_of_float fe), nan)
  else
    C.FItv (C.flt64_of_bits (B.f64_bits_of_float_u fb),
            C.flt64_of_bits (B.f64_bits_of_float_u fe), nan)

let fval_to_core (is_f32 : bool) (fv : Fval.t) : C.fval =
  match Fval.min_and_max fv with
  | None, _ -> C.FNaN
  | Some (b, e), nan ->
    fval_itv_to_core is_f32 (Fval.F.to_float b) (Fval.F.to_float e) nan

let fval_itv_of_core (is_f32 : bool) (b : C.flt) (e : C.flt) (nan : bool) : Fval.t =
  let prec = if is_f32 then Fval.Single else Fval.Double in
  let fb, fe =
    if is_f32 then
      B.float_of_f32_bits (C.flt32_to_bits b), B.float_of_f32_bits (C.flt32_to_bits e)
    else
      B.float_of_f64_bits_u (C.flt64_to_bits b), B.float_of_f64_bits_u (C.flt64_to_bits e)
  in
  Fval.inject ~nan prec (Fval.F.of_float fb) (Fval.F.of_float fe)

let fval_of_core (is_f32 : bool) (cf : C.fval) : Fval.t =
  match cf with
  | C.FNaN -> Fval.nan
  | C.FItv (b, e, nan) -> fval_itv_of_core is_f32 b e nan

let ival_to_core ?(is_f32 = false) (i : Ival.t) : C.ival =
  if Ival.is_bottom i then C.ISet []
  else if B.is_pure_float_ival i then
    try
      let fv = Ival.project_float i in
      if is_f32 then C.IFloat32 (fval_to_core true fv) else C.IFloat64 (fval_to_core false fv)
    with _ -> C.ITop C.top
  else
    match Ival.project_small_set i with
    | Some l -> C.ISet (B.sort_dedup_z l)
    | None ->
      match B.ival_to_bounds i with
      | Some b -> C.ITop { C.min = b.B.ib_min; max = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu }
      | None -> C.ITop C.top

let ival_of_core : C.ival -> Ival.t = function
  | C.ISet [] -> Ival.bottom
  | C.ISet [ x ] -> Ival.inject_singleton x
  | C.ISet l -> List.fold_left (fun acc x -> Ival.join acc (Ival.inject_singleton x)) Ival.bottom l
  | C.IFloat32 fv -> Ival.inject_float (fval_of_core true fv)
  | C.IFloat64 fv -> Ival.inject_float (fval_of_core false fv)
  | C.ITop t ->
    let m = if Z.sign t.C.modu <= 0 then Z.one else t.C.modu in
    B.bounds_to_ival { B.ib_min = t.C.min; ib_max = t.C.max; ib_rem = Z.erem t.C.rem m; ib_modu = m }

let cval_to_core ?(is_f32 = false) (v : Cvalue.V.t) : C.cval =
  match v with
  | Cvalue.V.Top (Base.SetLattice.Top, _) -> C.CVTop (C.BSTop, Z.zero)
  | Cvalue.V.Top (Base.SetLattice.Set s, _) ->
    C.CVTop (C.BSFin (B.sort_dedup_z (B.bijective_bids_of_hptset s)), Z.zero)
  | Cvalue.V.Map _ ->
    let entries =
      Cvalue.V.fold_topset_ok
        (fun b i acc ->
           if Ival.is_bottom i then acc else (B.bijective_bid b, ival_to_core ~is_f32 i) :: acc)
        v []
    in
    C.CVMap (B.sort_assoc_z entries)

let cval_of_core : C.cval -> Cvalue.V.t = function
  | C.CVTop (C.BSTop, _) -> Cvalue.V.top
  | C.CVTop (C.BSFin bs, _) ->
    let s =
      List.fold_left
        (fun acc z -> match B.base_of_bijective_bid z with Some b -> Base.Hptset.add b acc | None -> acc)
        Base.Hptset.empty bs
    in
    if Base.Hptset.is_empty s then Cvalue.V.top else Cvalue.V.inject_top_origin Origin.unknown s
  | C.CVMap entries ->
    List.fold_left
      (fun acc (z, iv) ->
         let i = ival_of_core iv in
         if Ival.is_bottom i then acc
         else match B.base_of_bijective_bid z with
           | Some b -> Cvalue.V.join acc (Cvalue.V.inject b i)
           | None -> Cvalue.V.top)
      Cvalue.V.bottom entries

let scalar_type_of_eval_typ : Eval_typ.scalar_typ -> C.scalar_type option = function
  | Eval_typ.TSInt ik -> Some (C.STInt (Z.of_int ik.Eval_typ.i_bits, ik.Eval_typ.i_signed))
  | Eval_typ.TSPtr ik -> Some (C.STPtr (Z.of_int ik.Eval_typ.i_bits))
  | Eval_typ.TSFloat Cil_types.FFloat -> Some (C.STFloat false)
  | Eval_typ.TSFloat Cil_types.FDouble -> Some (C.STFloat true)
  | Eval_typ.TSFloat _ -> None

let scalar_type_of_typ (typ : Cil_types.typ) : C.scalar_type option =
  Stdlib.Option.bind (Eval_typ.classify_as_scalar typ) scalar_type_of_eval_typ

let is_bool_eval_typ = function
  | Eval_typ.TSInt ik -> ik.Eval_typ.i_bits = 1 && not ik.Eval_typ.i_signed
  | _ -> false

let is_f32_scalar = function C.STFloat false -> true | _ -> false

let location_of_fc (loc : Locations.t) : C.location =
  let loc_addr =
    match loc.Locations.addr with
    | Addresses.Bits.Top (Base.SetLattice.Top, _) -> C.ABTop (C.BSTop, Z.zero)
    | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
      C.ABTop (C.BSFin (B.sort_dedup_z (B.bijective_bids_of_hptset s)), Z.zero)
    | Addresses.Bits.Map _ ->
      let entries =
        Addresses.Bits.fold_topset_ok
          (fun b i acc -> (B.bijective_bid b, ival_in_of_ival i) :: acc) loc.Locations.addr []
      in
      C.ABMap (B.sort_assoc_z entries)
  and loc_size = match loc.Locations.size with `Top -> C.STop | `Value z -> C.SValue z in
  { C.loc_addr; loc_size }

let singleton_float_bits (v : Cvalue.V.t) : bool * Z.t option * Z.t option =
  try
    let iv = Cvalue.V.project_ival v in
    if not (B.is_pure_float_ival iv) then (false, None, None)
    else
      match Fval.min_and_max (Ival.project_float iv) with
      | Some (b, e), false when Fval.F.equal b e ->
        let f = Fval.F.to_float b in
        (true, Some (B.f32_bits_of_float f), Some (B.f64_bits_of_float_u f))
      | _ -> (true, None, None)
  with _ -> (false, None, None)

(* Weak hash-consing via Dropin_bridge.Make_ptree_hc & BitwiseCexp hashes *)
let equal_offsm a b = a == b || C.bw_cmp_offsm a b = 0
let hash_offsm o = Z.to_int (C.bw_hash_offsm o)
module Offsm_hc = B.Make_weak_val (struct
  type t = C.offsetmap let equal = equal_offsm let hash = hash_offsm let initial_size = 4096
end)
let intern_offsm = function [] -> [] | o -> Offsm_hc.intern o
let intern_offsm_or_top = function C.Top -> C.Top | C.O o -> C.O (intern_offsm o)

let rec pt_sample_hash b acc = function
  | C.Empty -> acc | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (hash_offsm v)
  | C.Branch (p, m, l, r) -> if b <= 1 then B.mix_pt (B.mix_pt acc (Z.hash p)) (Z.hash m) else let h = b lsr 1 in pt_sample_hash (b - h) (pt_sample_hash h acc l) r
let pt_node_hash = function
  | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix_pt (B.mix_pt 1 (Z.hash k)) (hash_offsm v)
  | C.Branch (p, b, l, r) -> B.mix_pt (B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash b)) (pt_sample_hash 4 (pt_sample_hash 4 17 l) r)
let pt_node_equal a b = a == b || match a, b with
  | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> v1 == v2 && Z.equal k1 k2
  | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2 | _ -> false
let rec pt_intern_rec rv merge = function
  | C.Empty -> C.Empty | C.Leaf (k, v) as n -> let v' = rv v in merge (if v' == v then n else C.Leaf (k, v'))
  | C.Branch (p, b, l, r) as n -> let l' = pt_intern_rec rv merge l and r' = pt_intern_rec rv merge r in merge (if l' == l && r' == r then n else C.Branch (p, b, l', r'))

module Tree_hc = B.Make_ptree_hc_fast (struct
  type node = C.offsetmap C.ptree type value = C.offsetmap
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal let hash_node = pt_node_hash let intern_rec_with = pt_intern_rec let initial_size = 8192
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = intern_offsm v in if v' == v then n else C.Leaf (k, v') | n -> n
end)
module Pset_hc = B.Make_pset_cache (struct
  type pset = C.pset let name = "Verified_bitwise.Pset_hc" let empty = C.ps_empty let add k s = C.ps_add k s let base_id = B.bijective_bid let initial_size = 1024
end)

let pretty_offsm fmt (o : C.offsetmap) =
  let pp_vou f v = match v.C.vou_val with
    | C.VBot -> Format.pp_print_string f "INDET" | C.VZero -> Format.pp_print_string f "0"
    | C.VTop -> Format.pp_print_string f "[--..--]"
    | C.VInt (mn, mx, r, m) ->
      let opt = function None -> "--" | Some z -> Z.to_string z in
      if Z.equal m Z.one then Format.fprintf f "[%s..%s]" (opt mn) (opt mx)
      else Format.fprintf f "[%s..%s],%s%%%s" (opt mn) (opt mx) (Z.to_string r) (Z.to_string m) in
  Format.fprintf fmt "@[<hov 2>{%a}@]"
    (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ")
       (fun f s -> Format.fprintf f "[%s..%s] -> %a" (Z.to_string s.C.sl_lo) (Z.to_string s.C.sl_hi) pp_vou s.C.sl_val)) o

let pretty_offsm_or_top fmt = function C.Top -> Format.pp_print_string fmt "TopO" | C.O o -> Format.fprintf fmt "O %a" pretty_offsm o
let equal_state a b =
  a == b || match a, b with C.BWBottom, C.BWBottom | C.BWTop, C.BWTop -> true | C.BWMap ma, C.BWMap mb -> ma == mb | _ -> false
let compare_state a b =
  if equal_state a b then 0 else match a, b with
    | C.BWBottom, _ -> -1 | _, C.BWBottom -> 1 | C.BWTop, _ -> 1 | _, C.BWTop -> -1
    | C.BWMap ma, C.BWMap mb -> Int.compare (Tree_hc.tag_of ma) (Tree_hc.tag_of mb)
let hash_state = function C.BWBottom -> 11 | C.BWTop -> 23 | C.BWMap m -> 37 + Tree_hc.tag_of m * 65599
let pretty_bw_map fmt m =
  Format.fprintf fmt "@[<v>%a@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_cut
       (fun f (k, o) -> Format.fprintf f "%a -> %a" B.pretty_bijective_bid k pretty_offsm o))
    (C.pt_to_list m)
let pretty_state fmt = function
  | C.BWBottom -> Format.pp_print_string fmt "BOTTOM" | C.BWTop -> Format.pp_print_string fmt "TOP"
  | C.BWMap C.Empty -> Format.pp_print_string fmt "EMPTY"
  | C.BWMap m -> pretty_bw_map fmt m

(* Physical equality of two values, the test of the core's equal-value shortcut. *)
let ov_phys_eq (a : C.offsm_or_top) (b : C.offsm_or_top) =
  a == b || match a, b with C.O x, C.O y -> x == y | _ -> false

(* Eva's answer for an extracted [or_bottom] value, hash-consed. *)
let ov_or_bottom r =
  match r with C.Bottom -> `Bottom | C.Value v -> `Value (intern_offsm_or_top v)

(* Eva's answer for an extracted state: [BWBottom] is bottom. *)
let state_or_bottom (st : C.bw_state) = match st with C.BWBottom -> `Bottom | st -> `Value st

(* Verified bitwise abstract value (Abstract_value.Leaf) *)
module Verified_Offsm : Abstract_value.Leaf with type t = C.offsm_or_top and type context = unit = struct
  include Datatype.Make_with_collections (struct
    type t = C.offsm_or_top
    let name = "Verified_bitwise.offsm_or_top"
    let rehash = intern_offsm_or_top let structural_descr = Structural_descr.t_abstract
    let reprs = [ C.Top; C.O [] ]
    let compare a b = C.bw_cmp_offsm_or_top a b
    let equal a b = a == b || C.bw_cmp_offsm_or_top a b = 0
    let hash v = Z.to_int (C.bw_hash_offsm_or_top v)
    let copy = Datatype.identity let pretty = pretty_offsm_or_top let mem_project = Datatype.never_any_project
  end)
  type context = unit
  let context = Abstract_context.Leaf (module Unit_context)
  let key = Structure.Key_Value.create_key "verified_bitwise_offsm"
  let pretty_typ _ fmt v = pretty fmt v
  let top = C.api_ov_top let zero = C.Top let top_int = C.Top
  let is_included a b = a == b || match a, b with _, C.Top -> true | C.O x, C.O y when x == y -> true | _ -> C.api_ov_is_included a b
  (* The equal-value shortcut is the core's ([api_ov_join_fast], [api_ov_narrow_fast]);
     [ov_join] and [ov_narrow] decide [Top]. *)
  let join a b = intern_offsm_or_top (C.api_ov_join_fast ov_phys_eq a b)
  let narrow a b = ov_or_bottom (C.api_ov_narrow_fast ov_phys_eq (le ()) a b)
  (* A type of unknown size gives the core's top value. *)
  let inject_int typ i =
    try intern_offsm_or_top (C.bw_cexp_inject_int (Z.of_int (Cil.bitsSizeOf typ)) i)
    with Cil.SizeOfError _ -> C.api_ov_top
  let assume_non_zero v = `Unknown v let assume_bounded _ _ v = `Unknown v let assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v let assume_aligned _ v = `Unknown v let assume_comparable _ v1 v2 = `Unknown (v1, v2)
  let resolve_functions _ = `Top, true let replace_base _ v = v let rewrap_integer _ _ o = o
  let backward_binop _ ~input_type:_ ~resulting_type:_ _ ~left:_ ~right:_ ~result:_ = `Value (None, None)
  let backward_unop _ ~typ_arg:_ _ ~arg:_ ~res:_ = `Value None
  let backward_cast _ ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ = `Value None
  let constant _ e _ = if store_redundant then (match Eva_ast.fold_to_integer e with Some i -> inject_int e.Eva_ast.typ i | None -> C.Top) else C.Top
  (* Operators other than the bitwise ones give the core's top value. *)
  let forward_unop _ _ op o =
    B.to_value (match op with Eva_ast.BNot -> intern_offsm_or_top (C.api_ov_forward_unop C.BwBNot o) | _ -> C.api_ov_top)
  let forward_binop _ _ op o1 o2 = B.to_value (match op with
    | Eva_ast.BAnd -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBAnd o1 o2)
    | Eva_ast.BOr -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBOr o1 o2)
    | Eva_ast.BXor -> intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBXor o1 o2) | _ -> C.api_ov_top)
  let forward_cast _ ~src_type ~dst_type o =
    B.to_value (intern_offsm_or_top (C.bw_cexp_forward_cast (le ()) (scalar_type_of_eval_typ src_type)
              (scalar_type_of_eval_typ dst_type) (is_bool_eval_typ dst_type) o))
end

(* ------------------------------------------------------------------------ *)
(* Reduced product hook: CVal <-> Verified_Offsm (delegated to BitwiseCexp) *)
(* ------------------------------------------------------------------------ *)

let narrow_cval_from_core (orig : Cvalue.V.t) (cv : C.cval) =
  let narrowed = Cvalue.V.narrow orig (cval_of_core cv) in
  if Cvalue.V.is_bottom narrowed then `Bottom else `Value narrowed

let reduced_unop_plan st v offsm =
  let is_flt, f32, f64 = singleton_float_bits v in
  let cv = cval_to_core ~is_f32:(is_f32_scalar st) v in
  C.bw_cexp_reduced_unop_plan (le ()) st C.BwBNot cv is_flt f32 f64 offsm

let reduced_binop_prep st bop lv rv lo ro =
  let is_f32 = is_f32_scalar st in
  let _, lf32, lf64 = singleton_float_bits lv and _, rf32, rf64 = singleton_float_bits rv in
  let lcv = cval_to_core ~is_f32 lv and rcv = cval_to_core ~is_f32 rv in
  let lo', ro' =
    C.bw_cexp_reduced_binop_prep st bop lcv rcv lf32 lf64 rf32 rf64 lo ro
  in
  lcv, rcv, lo', ro'

let reduced_binop_finish st bop lcv rcv cv_res lo ro =
  C.bw_cexp_reduced_binop_finish (le ()) st bop lcv rcv cv_res lo ro

let reduced_rewrap_plan range orig offsm =
  C.bw_cexp_rewrap_integer (le ()) (Z.of_int range.Eval_typ.i_bits)
    range.Eval_typ.i_signed (cval_to_core orig) offsm

let reduced_cast_plan ~src_type ~dst_type cv_in_v cv_res_v o_in o_res =
  let src_t = scalar_type_of_eval_typ src_type and dst_t = scalar_type_of_eval_typ dst_type in
  let is_f32_src = Option.fold ~none:false ~some:is_f32_scalar src_t
  and is_f32_dst = Option.fold ~none:false ~some:is_f32_scalar dst_t in
  let cv_in = cval_to_core ~is_f32:is_f32_src cv_in_v
  and cv_res = cval_to_core ~is_f32:is_f32_dst cv_res_v in
  C.bw_cexp_reduced_cast_finish (le ()) src_t dst_t (is_bool_eval_typ dst_type)
    cv_in cv_res o_in o_res

let () =
  Abstractions.Hooks.register @@ fun (module Abstraction) ->
  let module Val = Abstraction.Val in
  match Val.get Main_values.CVal.key, Val.get Verified_Offsm.key with
  | None, _ | _, None -> (module Abstraction)
  | Some get_cvalue, Some get_offsm ->
    let module Value = struct
      include Abstraction.Val
      let set_cvalue = set Main_values.CVal.key
      let set_offsm = set Verified_Offsm.key

      let forward_unop context typ op t =
        match op, scalar_type_of_typ typ with
        | Eva_ast.BNot, Some st ->
          (match reduced_unop_plan st (get_cvalue t) (get_offsm t) with
           | C.UnopUseCore p' ->
             `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue (cval_of_core p'.C.pv_cval) t))
           | C.UnopNarrowNative (o1, p') ->
             let* res = forward_unop context typ op (set_offsm (intern_offsm_or_top o1) t) in
             let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
             `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res)))
        | _ -> forward_unop context typ op t

      let forward_binop context typ op l r =
        let bw_op = match op with
          | Eva_ast.BAnd -> Some C.BwBAnd | Eva_ast.BOr -> Some C.BwBOr
          | Eva_ast.BXor -> Some C.BwBXor | Eva_ast.Shiftlt -> Some C.BwShiftlt
          | Eva_ast.Shiftrt -> Some C.BwShiftrt | _ -> None
        in
        match bw_op, scalar_type_of_typ typ with
        | Some bop, Some st ->
          let is_f32 = is_f32_scalar st in
          let lcv, rcv, lo, ro =
            reduced_binop_prep st bop (get_cvalue l) (get_cvalue r) (get_offsm l) (get_offsm r)
          in
          let* res = forward_binop context typ op
              (set_offsm (intern_offsm_or_top lo) l) (set_offsm (intern_offsm_or_top ro) r) in
          let cv_res = cval_to_core ~is_f32 (get_cvalue res) in
          (match reduced_binop_finish st bop lcv rcv cv_res lo ro with
           | C.BinopKeepNativeCval o' -> `Value (set_offsm (intern_offsm_or_top o') res)
           | C.BinopNarrowCval p' ->
             let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
             `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res)))
        | _ -> forward_binop context typ op l r

      let rewrap_integer context range t =
        let res = rewrap_integer context range t in
        let orig = get_cvalue res in
        match reduced_rewrap_plan range orig (get_offsm res) with
        | None -> res
        | Some cv' ->
          match narrow_cval_from_core orig cv' with `Value v' -> set_cvalue v' res | `Bottom -> res

      let forward_cast context ~src_type ~dst_type t =
        let* res = forward_cast context ~src_type ~dst_type t in
        match reduced_cast_plan ~src_type ~dst_type (get_cvalue t) (get_cvalue res) (get_offsm t) (get_offsm res) with
        | C.CastKeepNative -> `Value res
        | C.CastStrengthenOnly cv' ->
          let* v' = narrow_cval_from_core (get_cvalue res) cv' in `Value (set_cvalue v' res)
        | C.CastNarrowBoth p' ->
          let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
          `Value (set_offsm (intern_offsm_or_top p'.C.pv_offsm) (set_cvalue v' res))
    end in
    (module struct include Abstraction module Val = Value end)

(* ------------------------------------------------------------------------ *)
(* Verified bitwise memory domain (Abstract_domain.Leaf)                    *)
(* ------------------------------------------------------------------------ *)

module Caches = B.Make_domain_caches (struct
  type t = C.bw_state let name = "Verified_bitwise" let equal = equal_state let hash = hash_state
end)

module Memory = struct
  include Datatype.Make_with_collections (struct
    type t = C.bw_state
    let name = "Verified_bitwise.state"
    let rehash = function C.BWMap m -> C.BWMap (Tree_hc.intern_rec ~rehash_val:intern_offsm m) | s -> s
    let structural_descr = Structural_descr.t_abstract
    let reprs = [ C.api_bw_empty; C.api_bw_top; C.api_bw_bottom ]
    let compare = compare_state and equal = equal_state and hash = hash_state
    let copy = Datatype.identity and pretty = pretty_state and mem_project = Datatype.never_any_project
  end)
  let name = "verified-bitwise" and top = C.api_bw_top
  let is_included a b = Caches.Inc.merge (C.bw_is_included_hc Tree_hc.phys_eq ( == ) model_env) a b
  (* No equal-state shortcut: [bw_combine_hc] answers the first map when [fast_eq]
     holds, and [BWBottom] / [BWTop] are decided by [bw_join_hc] / [bw_widen_hc]. *)
  let join a b = Caches.Join.merge (C.bw_join_hc Tree_hc.intern Tree_hc.phys_eq ( == ) model_env) a b
  let widen _kf _stmt a b = Caches.Widen.merge (C.bw_widen_hc Tree_hc.intern Tree_hc.phys_eq ( == ) model_env) a b
  let narrow a _b = `Value a
end

module Domain :
  Abstract_domain.Leaf
    with type state = C.bw_state and type value = C.offsm_or_top
     and type location = Precise_locs.precise_location
= struct
  type value = C.offsm_or_top
  type state = C.bw_state
  type location = Precise_locs.precise_location
  type origin
  let value_dependencies = Abstract_value.Leaf (module Verified_Offsm)
  let location_dependencies = Main_locations.ploc
  include (Memory : sig
    include Datatype.S_with_collections with type t = state
    include Abstract_domain.Lattice with type state := state
  end)
  include Domain_builder.Complete (Memory)

  let empty () = C.api_bw_empty
  let update _valuation st = `Value st
  let assume ~pos:_ _ _ _ state = `Value state
  let finalize_call ~pos:_ _call _recursion ~pre:_ ~post = `Value post
  let show_expr _valuation _state _fmt _expr = ()
  let extract_expr ~oracle:_ _context _state _expr = `Value (C.Top, None), Alarmset.all
  let relate _bases _state = Base.SetLattice.empty
  let initialize_variable_using_type _ _ state = state
  let initialize_variable _ _ ~initialized:_ _ state = state

  (* [bw_remove_variables_hc] returns [BWBottom] and [BWTop] unchanged, and removing
     from the empty map gives the empty map. *)
  let enter_scope _kind vars state =
    C.bw_enter_scope_hc Tree_hc.intern (B.bijective_bids_of_vis vars) state

  let leave_scope _kf vars state =
    C.bw_leave_scope_hc Tree_hc.intern (B.bijective_bids_of_vis vars) state

  let store_loc (loc : Locations.t) (state : state) (v : value) =
    state_or_bottom (C.bw_cexp_store_loc_hc Tree_hc.intern model_env (le ()) store_redundant
                       (location_of_fc loc) v state)

  let assign ~pos:_ lv _e assignment _valuation state =
    let v = match Eval.value_assigned assignment with `Value v -> v | `Bottom -> C.Top in
    store_loc (Precise_locs.imprecise_location lv.Eval.lloc) state v

  let start_call ~pos:_ call _recursion _valuation state =
    List.fold_left (fun acc arg ->
      let* st = acc in
      let vi = arg.Eval.formal in
      let loc = Locations.make (Addresses.Bits.inject (Base.of_varinfo vi) Ival.zero)
          (Bit_utils.sizeof vi.Cil_types.vtype) in
      let v = match Eval.value_assigned arg.Eval.avalue with `Value v -> v | `Bottom -> C.Top in
      store_loc loc st v) (`Value state) call.Eval.arguments

  let extract_lval ~oracle:_ _context state lv locs =
    let vol = Main_locations.PLoc.is_volatile locs || Ast_types.C.is_volatile lv.Eva_ast.typ in
    let scalar = Ast_types.C.is_scalar lv.Eva_ast.typ in
    let loc_list =
      if (not store_redundant && C.bw_cexp_is_empty_or_top state) || vol || not scalar then []
      else List.rev (Precise_locs.fold (fun l acc -> location_of_fc l :: acc) locs [])
    in
    B.opt_to_bottom (Stdlib.Option.map (fun v -> intern_offsm_or_top v, None)
                       (C.bw_cexp_extract_lval_fold model_env (le ()) store_redundant vol scalar state loc_list)),
    Alarmset.all

  (* [bw_filter_shape_hc] returns [BWBottom] and [BWTop] unchanged. *)
  let filter bases state = C.bw_filter_shape_hc Tree_hc.intern (Pset_hc.of_hptset bases) state

  let project = filter

  let overwrite bases ~on ~by =
    C.bw_cexp_overwrite_hc Tree_hc.intern Tree_hc.phys_eq (Pset_hc.of_hptset bases) on by

  let reuse bases ~current_input ~previous_output =
    overwrite bases ~on:current_input ~by:previous_output

  (* [bw_kill_hc] returns [BWBottom] and [BWTop] unchanged. *)
  let logic_assign _assign location state =
    C.bw_kill_hc Tree_hc.intern model_env (le ()) (location_of_fc (Precise_locs.imprecise_location location)) state
end

let registered =
  Eva.Domain.register ~name:"verified-bitwise"
    ~descr:"Rocq-verified bitwise offsetmap domain (BitwiseOffsm_core)." ~priority:6 (module Domain)
