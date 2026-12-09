(* verified-octagon: thin Eva domain adapter delegating relational diamond/
   octagon state, lattice, saturation, bit-level vdeps/modified tracking,
   C-expression rewriting & overflow/downcast/pointer-scaling guards (#10),
   self-indirect assignment invalidation (#9), Ne evaluation, and recursive
   copy-base reversion (#32) to the extracted, Rocq-verified Octagons_core
   (../../../octagons-verified/rocq/extracted/). Shared Ival/Fval/Zone
   marshaling and structural helpers live in Dropin_bridge. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Octagons_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Parameters = Eva__Parameters
module Self = Eva__Self
module PreciseDepsOf = Eva__Eva_ast_deps.PreciseDepsOf

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"
let saturate_octagons = true
let infer_intervals = true
let intraprocedural () = not (Parameters.OctagonCall.get ())

(* Variables: deterministic bijective interning into C.var_id (Z.t) *)

type ovar = OVar of Cil_types.varinfo | OInt of Cil_types.varinfo | OStartOf of Cil_types.varinfo | OLval of Eva_ast.lval

let lval_id_tbl : int Eva_ast.Lval.Hashtbl.t = Eva_ast.Lval.Hashtbl.create 257
let lval_counter = ref 0
let var_rev : (int, ovar) Hashtbl.t = Hashtbl.create 257

let vid (v : ovar) : C.var_id =
  let id =
    match v with
    | OVar vi -> 4 * vi.Cil_types.vid
    | OInt vi -> 4 * vi.Cil_types.vid + 1
    | OStartOf vi -> 4 * vi.Cil_types.vid + 2
    | OLval lv ->
      (match Eva_ast.Lval.Hashtbl.find_opt lval_id_tbl lv with
       | Some k -> 4 * k + 3
       | None -> incr lval_counter; Eva_ast.Lval.Hashtbl.replace lval_id_tbl lv !lval_counter; 4 * !lval_counter + 3)
  in
  if not (Hashtbl.mem var_rev id) then Hashtbl.replace var_rev id v;
  Z.of_int id

let var_of_vid z = if Z.fits_int z then Hashtbl.find_opt var_rev (Z.to_int z) else None
let make_lval_var (lv : Eva_ast.lval) = match lv.Eva_ast.node with Eva_ast.Var vi, Eva_ast.NoOffset -> OVar vi | _ -> OLval lv
let typ_kind t = match Ast_types.C.unroll_node t with Cil_types.TFloat _ -> C.VKFloat | _ -> C.VKInt
let var_kind = function OVar vi -> typ_kind vi.Cil_types.vtype | OInt _ | OStartOf _ -> C.VKInt | OLval lv -> typ_kind lv.Eva_ast.typ
let var_lval = function OVar vi -> Some (Eva_ast.Build.var vi) | OLval lv -> Some lv | OInt _ | OStartOf _ -> None

let pp_vid fmt z =
  match var_of_vid z with
  | Some (OVar vi | OStartOf vi) -> Printer.pp_varinfo fmt vi
  | Some (OInt vi) -> Format.fprintf fmt "(integer)%a" Printer.pp_varinfo vi
  | Some (OLval lv) -> Eva_ast.Lval.pretty fmt lv
  | None -> Format.fprintf fmt "#v%s" (Z.to_string z)

(* Marshaling via Dropin_bridge: Ival <-> C.oct_val and Memory_zone -> C.oct_mzone *)

let oct_val_of_ival (kind : C.var_kind) (iv : Ival.t) : C.oct_val option =
  if Ival.is_bottom iv then None
  else match kind with
    | C.VKInt ->
      (match B.ival_to_bounds iv with
       | None -> Some (C.api_ov_top C.VKInt)
       | Some b ->
         match b.B.ib_min, b.B.ib_max with
         | Some a, Some c when Z.equal a c -> Some (C.api_ov_singleton_int a)
         | _ -> match C.make_or_bottom b.B.ib_min b.B.ib_max b.B.ib_rem b.B.ib_modu with C.Value t -> Some (C.OVInt t) | C.Bottom -> None)
    | C.VKFloat ->
      (match B.ival_to_fval_bits iv with
       | None -> None | Some B.FBNaN -> Some (C.OVFloat C.FNaN)
       | Some (B.FBItv (lo, hi, nan)) -> Some (C.OVFloat (C.FItv (B.bits_to_float lo, B.bits_to_float hi, nan))))

let ival_of_oct_val = function
  | C.OVInt t -> B.bounds_to_ival { B.ib_min = t.C.min; ib_max = t.C.max; ib_rem = t.C.rem; ib_modu = t.C.modu }
  | C.OVFloat C.FNaN -> Ival.inject_float Fval.nan
  | C.OVFloat (C.FItv (lo, hi, nan)) -> Ival.inject_float (B.bits_to_fval (B.FBItv (B.float_to_bits lo, B.float_to_bits hi, nan)))

let mzone_of (z : Memory_zone.t) : C.oct_mzone =
  match B.zone_to_core z with
  | B.CZTop B.CBSTop -> C.OMZTop
  | B.CZTop (B.CBSFin ids) -> C.OMZMap (List.map (fun k -> (k, None)) ids)
  | B.CZMap entries ->
    let br_of = function B.CBRTop -> None | B.CBRList rs -> Some (List.fold_left (fun l (lo, hi) -> C.bit_list_insert lo hi l) [] rs) in
    C.OMZMap (List.map (fun (k, br) -> (k, br_of br)) entries)

let mzone_bases = function C.OMZTop -> Base.SetLattice.top | C.OMZMap l -> B.base_set_of_zids (List.map fst l)

let vdep_of_ovar ~eval_loc (v : ovar) : C.oct_vdep =
  let data, indirect =
    match v with
    | OVar vi | OInt vi -> Locations.zone_of_varinfo vi, Memory_zone.bottom
    | OStartOf _ -> Memory_zone.bottom, Memory_zone.bottom
    | OLval lv -> let d = PreciseDepsOf.deps_of_lval eval_loc Locations.Read lv in d.Deps.data, d.Deps.indirect
  in
  { C.vd_var = vid v; vd_data = mzone_of data; vd_indirect = mzone_of indirect }

(* Explicit structural Datatype over C.oct_ext_state *)

let cmp_ov a b =
  match a, b with
  | C.OVInt x, C.OVInt y -> B.cmp_bounds (x.C.min, x.C.max, x.C.rem, x.C.modu) (y.C.min, y.C.max, y.C.rem, y.C.modu)
  | C.OVInt _, C.OVFloat _ -> -1 | C.OVFloat _, C.OVInt _ -> 1
  | C.OVFloat C.FNaN, C.OVFloat C.FNaN -> 0
  | C.OVFloat C.FNaN, C.OVFloat (C.FItv _) -> -1 | C.OVFloat (C.FItv _), C.OVFloat C.FNaN -> 1
  | C.OVFloat (C.FItv (l1, h1, n1)), C.OVFloat (C.FItv (l2, h2, n2)) ->
    B.cmp3 (B.cmp_float64 l1 l2) (fun () -> B.cmp_float64 h1 h2) (fun () -> B.cmp_bool n1 n2)

let cmp_mzone a b =
  match a, b with
  | C.OMZTop, C.OMZTop -> 0 | C.OMZTop, C.OMZMap _ -> -1 | C.OMZMap _, C.OMZTop -> 1
  | C.OMZMap m1, C.OMZMap m2 -> B.cmp_list (B.cmp_kv (B.cmp_opt (B.cmp_list (B.cmp_kv Z.compare)))) m1 m2

let cmp_vdep (a : C.oct_vdep) (b : C.oct_vdep) =
  B.cmp3 (Z.compare a.C.vd_var b.C.vd_var) (fun () -> cmp_mzone a.C.vd_data b.C.vd_data) (fun () -> cmp_mzone a.C.vd_indirect b.C.vd_indirect)

let cmp_state (a : C.oct_ext_state) (b : C.oct_ext_state) =
  let cmp_oe (x : C.oct_entry) (y : C.oct_entry) =
    B.cmp4 (Z.compare x.C.oe_pair.C.vp_fst y.C.oe_pair.C.vp_fst) (fun () -> Z.compare x.C.oe_pair.C.vp_snd y.C.oe_pair.C.vp_snd)
      (fun () -> cmp_ov x.C.oe_diamond.C.d_add y.C.oe_diamond.C.d_add) (fun () -> cmp_ov x.C.oe_diamond.C.d_sub y.C.oe_diamond.C.d_sub)
  in
  let cmp_ie (x : C.itv_entry) (y : C.itv_entry) = B.cmp2 (Z.compare x.C.ie_var y.C.ie_var) (fun () -> cmp_ov x.C.ie_val y.C.ie_val) in
  B.cmp4 (B.cmp_list cmp_oe a.C.oes_core.C.os_octs b.C.oes_core.C.os_octs)
    (fun () -> B.cmp_list cmp_ie a.C.oes_core.C.os_itvs b.C.oes_core.C.os_itvs)
    (fun () -> cmp_mzone a.C.oes_modified b.C.oes_modified)
    (fun () -> B.cmp_list cmp_vdep a.C.oes_vdeps b.C.oes_vdeps)

let hash_ov = function
  | C.OVInt i -> B.hash_bounds (i.C.min, i.C.max, i.C.rem, i.C.modu)
  | C.OVFloat C.FNaN -> 7
  | C.OVFloat (C.FItv (l, h, n)) -> B.mix3 (Int64.hash (Int64.bits_of_float l)) (Int64.hash (Int64.bits_of_float h)) (B.hash_bool n)

let hash_mzone = function
  | C.OMZTop -> 1
  | C.OMZMap m -> B.hash_list (fun (k, br) -> B.mix (Z.hash k) (B.hash_opt (B.hash_list (fun (x, y) -> B.mix (Z.hash x) (Z.hash y)) 3) br)) 2 m

let hash_state (s : C.oct_ext_state) =
  let h1 = B.hash_list (fun (oe : C.oct_entry) ->
      B.mix4 (Z.hash oe.C.oe_pair.C.vp_fst) (Z.hash oe.C.oe_pair.C.vp_snd) (hash_ov oe.C.oe_diamond.C.d_add) (hash_ov oe.C.oe_diamond.C.d_sub)) 11 s.C.oes_core.C.os_octs in
  let h2 = B.hash_list (fun (ie : C.itv_entry) -> B.mix (Z.hash ie.C.ie_var) (hash_ov ie.C.ie_val)) 13 s.C.oes_core.C.os_itvs in
  let h3 = B.hash_list (fun (d : C.oct_vdep) -> B.mix3 (Z.hash d.C.vd_var) (hash_mzone d.C.vd_data) (hash_mzone d.C.vd_indirect)) 17 s.C.oes_vdeps in
  B.mix4 h1 h2 (hash_mzone s.C.oes_modified) h3

let pp_state fmt (s : C.oct_ext_state) =
  match s.C.oes_core.C.os_octs with
  | [] -> Format.pp_print_string fmt "TOP"
  | octs ->
    Format.fprintf fmt "@[<v>{%a}@]"
      (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ") (fun f (oe : C.oct_entry) ->
           let x = oe.C.oe_pair.C.vp_fst and y = oe.C.oe_pair.C.vp_snd and d = oe.C.oe_diamond in
           if not (C.api_ov_is_top d.C.d_add) then Format.fprintf f "%a + %a in %a" pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_add);
           if not (C.api_ov_is_top d.C.d_sub) then Format.fprintf f "%a - %a in %a" pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_sub)))
      octs

(* Thin Eva_ast -> C.oct_cexp projection *)

let ctyp_of_typ (typ : Cil_types.typ) : C.oct_ctyp =
  let flags r = if r.Eval_typ.i_signed then Kernel.SignedOverflow.get (), Kernel.SignedDowncast.get () else Kernel.UnsignedOverflow.get (), Kernel.UnsignedDowncast.get () in
  match Eval_typ.classify_as_scalar typ with
  | None -> C.OTOther | Some (Eval_typ.TSFloat _) -> C.OTFloat
  | Some (Eval_typ.TSInt r) -> let ov, dc = flags r in C.OTInt (Eval_typ.range_lower_bound r, Eval_typ.range_upper_bound r, ov, dc)
  | Some (Eval_typ.TSPtr r) -> let ov, dc = flags r in C.OTPtr (Eval_typ.range_lower_bound r, Eval_typ.range_upper_bound r, ov, dc)

let project_ov kind = function
  | `Top -> None
  | `Value cv -> try oct_val_of_ival kind (Cvalue.V.project_ival cv) with Cvalue.V.Not_based_on_null -> None

let rec offset_to_coeff eval base_type = function
  | Eva_ast.NoOffset -> Some (C.api_ov_singleton_int Z.zero)
  | Eva_ast.Field (fi, sub) ->
    Stdlib.Option.bind (offset_to_coeff eval fi.Cil_types.ftype sub) (fun sc ->
        try Some (C.api_ov_add (C.api_ov_singleton_int (Z.of_int (fst (Cil.fieldBitsOffset fi) / 8))) sc) with Cil.SizeOfError _ -> None)
  | Eva_ast.Index (exp, sub) ->
    let elt = Ast_types.C.direct_array_element base_type in
    match project_ov C.VKInt (eval exp), offset_to_coeff eval elt sub with
    | Some idx, Some sc -> (try Some (C.api_ov_add (C.api_ov_scale_int (Z.of_int (Cil.bytesSizeOf elt)) idx) sc) with Cil.SizeOfError _ -> None)
    | _ -> None

let mk_var eval (e : Eva_ast.exp) =
  let is_single = match eval e with `Value v -> Cvalue.V.cardinal_zero_or_one v | `Top -> false in
  match e.Eva_ast.node with
  | Eva_ast.Lval lv when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ && not is_single -> Some (make_lval_var lv, C.api_ov_singleton_int Z.zero)
  | Eva_ast.CastE (typ, { Eva_ast.node = Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ }; _ })
    when Ast_types.C.is_integral typ && Ast_types.C.is_float vi.Cil_types.vtype && not is_single -> Some (OInt vi, C.api_ov_singleton_int Z.zero)
  | Eva_ast.StartOf { Eva_ast.node = Eva_ast.Var vi, off; _ } | Eva_ast.AddrOf { Eva_ast.node = Eva_ast.Var vi, off; _ } ->
    Stdlib.Option.map (fun c -> (OStartOf vi, c)) (offset_to_coeff eval vi.Cil_types.vtype off)
  | _ -> None

let proj_cexp ?eval_deps eval (root : Eva_ast.exp) : C.oct_cexp * C.oct_vdep list =
  let deps = ref [] in
  let rec go (e : Eva_ast.exp) : C.oct_cexp =
    let ty = ctyp_of_typ e.Eva_ast.typ in
    let ov = project_ov (C.oct_ctyp_kind ty) (eval e) in
    match mk_var eval e with
    | Some (v, coeff) -> Stdlib.Option.iter (fun f -> deps := C.vdeps_add (f v) !deps) eval_deps; C.OLval (vid v, coeff, ov, ty)
    | None ->
      match e.Eva_ast.node with
      | Eva_ast.UnOp (Eva_ast.Neg, e1, _) -> C.OUnop (C.OUNeg, go e1, ov, ty)
      | Eva_ast.CastE (_, e1) -> C.OCast (ty, go e1, ov)
      | Eva_ast.BinOp (op, e1, e2, _) ->
        let bop =
          match op with
          | Eva_ast.PlusA -> Some C.OBPlusA | Eva_ast.MinusA -> Some C.OBMinusA
          | Eva_ast.PlusPI -> Some (C.OBPlusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.MinusPI -> Some (C.OBMinusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.MinusPP -> Some (C.OBMinusPP (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.Lt -> Some (C.OBCmp C.RLt) | Eva_ast.Gt -> Some (C.OBCmp C.RGt)
          | Eva_ast.Le -> Some (C.OBCmp C.RLe) | Eva_ast.Ge -> Some (C.OBCmp C.RGe)
          | Eva_ast.Eq -> Some (C.OBCmp C.REq) | Eva_ast.Ne -> Some (C.OBCmp C.RNe)
          | _ -> None
        in
        Stdlib.Option.fold ~none:(C.OConst (ov, ty)) ~some:(fun b -> C.OBinop (b, go e1, go e2, ov, ty)) bop
      | _ -> C.OConst (ov, ty)
  in
  let ce = go root in ce, !deps

(* State & Eva Domain *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.oct_ext_state
      let name = "Verified_octagon.State"
      let reprs = [ C.api_oct_ext_top; C.api_oct_ext_empty ]
      let compare = cmp_state
      let equal a b = cmp_state a b = 0
      let hash = hash_state
      let pretty = pp_state
      let mem_project = Datatype.never_any_project
      let copy x = x
    end)
  let name = "verified-octagon"
  let top = C.api_oct_ext_top
  let empty () = C.api_oct_ext_empty
  let is_included a b = (fast_path && a == b) || C.api_oct_ext_is_included a b
  let join a b = if fast_path && a == b then a else C.api_oct_ext_join infer_intervals a b
  let widen _kf _stmt a b = C.api_oct_ext_widen infer_intervals [] a b
  let narrow a b = match C.api_oct_ext_narrow a b with C.OBot -> `Bottom | C.OVal s -> `Value s
end

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type state = t and value = Cvalue.V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc
  let top_value = `Value (Cvalue.V.top, None), Alarmset.all

  let eval_of_oracle oracle e = match fst (oracle e) with `Value (Cvalue.V.Top _) | `Bottom -> `Top | `Value cv -> `Value cv

  let eval_of_valuation valuation =
    let ev e = match valuation.Abstract_domain.find e with `Value { Eval.value = { Eval.v = `Value (Cvalue.V.Top _); _ }; _ } -> `Top | `Value { Eval.value = { Eval.v = `Value cv; _ }; _ } -> `Value cv | _ -> `Top in
    ev, fun v -> vdep_of_ovar ~eval_loc:valuation.Abstract_domain.find_loc_def v

  let extract_expr ~oracle _ctx state expr =
    let ce, _ = proj_cexp (eval_of_oracle oracle) expr in
    match C.api_oct_eval_cexp state.C.oes_core ce with
    | None -> top_value | Some C.OBot -> `Bottom, Alarmset.all
    | Some (C.OVal ov) ->
      let iv = ival_of_oct_val ov in
      if Ival.equal iv Ival.top then top_value
      else if Ival.is_bottom iv then `Bottom, Alarmset.all
      else
        let alarms = match expr.Eva_ast.node with Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA), _, _, typ) -> B.overflow_alarms typ expr iv | _ -> Alarmset.all in
        `Value (Cvalue.V.inject_ival iv, None), alarms

  let extract_lval ~oracle:_ _ctx _state _lval _loc = top_value

  let reduce_further state (expr : Eva_ast.exp) (value : Cvalue.V.t) =
    match expr.Eva_ast.node with
    | Eva_ast.Lval lv when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ ->
      (try
         let v = make_lval_var lv in let k = var_kind v in
         match oct_val_of_ival k (Cvalue.V.project_ival value) with
         | None -> []
         | Some x_ov ->
           List.fold_left (fun acc (y_id, (d : C.diamond)) ->
               match Stdlib.Option.bind (var_of_vid y_id) var_lval with
               | None -> acc
               | Some y_lv ->
                 let y1 = if C.api_ov_is_top d.C.d_add then C.api_ov_top k else C.api_ov_sub d.C.d_add x_ov in
                 let y2 = if C.api_ov_is_top d.C.d_sub then C.api_ov_top k else C.api_ov_sub x_ov d.C.d_sub in
                 match C.api_ov_narrow y1 y2 with
                 | C.OBot -> (Eva_ast.Build.lval y_lv, Cvalue.V.bottom) :: acc
                 | C.OVal y_ov when not (C.api_ov_is_top y_ov) -> (Eva_ast.Build.lval y_lv, Cvalue.V.inject_ival (ival_of_oct_val y_ov)) :: acc
                 | C.OVal _ -> acc) [] (C.api_oct_related_diamonds (vid v) state.C.oes_core)
       with Cvalue.V.Not_based_on_null -> [])
    | _ -> []

  let kill z state = C.api_oct_ext_kill_mzone (mzone_of z) state
  let kill_varinfos vis state =
    if vis = [] then state
    else C.api_oct_ext_kill_varinfos (List.map (fun vi -> G.zid (Base.of_varinfo vi)) vis) (mzone_of (B.zone_of_varinfos vis)) state

  let update valuation state =
    let eval_exp, eval_deps = eval_of_valuation valuation in
    let aux (expr : Eva_ast.exp) (r : _ Eval.record_val) acc =
      match acc, r.Eval.reductness, r.Eval.value with
      | `Value st, (Eval.Created | Eval.Reduced), { Eval.v = `Value cv; initialized = true; escaping = false } ->
        (try
           let iv = Cvalue.V.project_ival cv in
           let ce, deps = proj_cexp ~eval_deps eval_exp expr in
           let st_res =
             match oct_val_of_ival (C.oct_ctyp_kind (C.oct_cexp_typ ce)) iv with
             | None -> `Value st
             | Some ov ->
               List.fold_left (fun a (c : C.oct_constraint) ->
                   match a with `Bottom -> `Bottom | `Value s ->
                   match C.api_oct_ext_add_rel saturate_octagons infer_intervals (C.vdeps_find c.C.oc_x deps) (C.vdeps_find c.C.oc_y deps) c.C.oc_x c.C.oc_y c.C.oc_op c.C.oc_val s
                   with C.OBot -> `Bottom | C.OVal s' -> `Value s') (`Value st) (C.api_oct_make_octagons ce ov)
           in
           match st_res, expr.Eva_ast.node with
           | `Value s', Eva_ast.Lval lv when Ast_types.C.is_integral lv.Eva_ast.typ ->
             let v = make_lval_var lv in
             Stdlib.Option.fold ~none:(`Value s') ~some:(fun ov -> `Value (C.api_oct_ext_set_interval infer_intervals (eval_deps v) ov s')) (oct_val_of_ival (var_kind v) iv)
           | res, _ -> res
         with Cvalue.V.Not_based_on_null -> `Value st)
      | _ -> acc
    in
    valuation.Abstract_domain.fold aux (`Value state)

  let assume ~pos:_ _exp _bool = update

  let assign_variable lvalue expr assigned valuation state =
    let eval_exp, eval_deps = eval_of_valuation valuation in
    let v = make_lval_var lvalue in let lv_dep = eval_deps v in
    let lhs_ov =
      match assigned with
      | Eval.Assign cv | Eval.Copy (_, { Eval.v = `Value cv; initialized = true; escaping = false }) ->
        (try oct_val_of_ival (var_kind v) (Cvalue.V.project_ival cv) with Cvalue.V.Not_based_on_null -> None)
      | _ -> None
    in
    let lhs_ce, _ = proj_cexp eval_exp (Eva_ast.Build.lval lvalue) in
    let rhs_ce, rhs_deps = proj_cexp ~eval_deps eval_exp expr in
    match C.api_oct_assign_cexp saturate_octagons infer_intervals (vid v) lv_dep.C.vd_data lv_dep.C.vd_indirect lhs_ov lhs_ce rhs_ce rhs_deps state with
    | C.OBot -> `Bottom | C.OVal s' -> `Value s'

  let assign ~pos (lv : _ Eval.left_value) expr assigned valuation state =
    if Eva__Position.is_local pos && Ast_types.C.is_integral_or_pointer lv.Eval.lval.Eva_ast.typ
       && not (valuation.Abstract_domain.is_volatile (`Lval lv.Eval.lval)) && not (valuation.Abstract_domain.is_volatile (`Expr expr))
    then assign_variable lv.Eval.lval expr assigned valuation state
    else `Value (kill (B.write_zone_of_ploc lv.Eval.lloc) state)

  let start_call ~pos:_ (call : _ Eval.call) recursion valuation state =
    if intraprocedural () then `Value (State.empty ())
    else
      let state = { state with C.oes_modified = C.api_omz_bottom } in
      match recursion with
      | Some r -> `Value (kill_varinfos (List.map fst r.Eval.substitution @ r.Eval.withdrawal) state)
      | None ->
        List.fold_left (fun acc (a : _ Eval.argument) ->
            match acc with `Bottom -> `Bottom | `Value st ->
            if Ast_types.C.is_integral_or_pointer a.Eval.formal.Cil_types.vtype && not (valuation.Abstract_domain.is_volatile (`Expr a.Eval.concrete))
            then assign_variable (Eva_ast.Build.var a.Eval.formal) a.Eval.concrete a.Eval.avalue valuation st
            else `Value st) (`Value state) call.Eval.arguments

  let finalize_call ~pos:_ _call recursion ~pre ~post =
    let subst = match recursion with None -> [] | Some r -> List.map (fun (c, o) -> (mzone_of (Locations.zone_of_varinfo c), mzone_of (Locations.zone_of_varinfo o))) r.Eval.substitution in
    `Value (C.api_oct_finalize_recursive (intraprocedural ()) subst pre post)

  let logic_assign _assigns loc state = kill (B.write_zone_of_ploc loc) state
  let enter_scope _kind _vis state = state
  let leave_scope _kf vis state = kill_varinfos vis state
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state

  let relate bases state =
    if intraprocedural () then Base.SetLattice.empty
    else
      let vbs v = Stdlib.Option.fold ~none:Base.SetLattice.empty ~some:(fun d -> mzone_bases (C.vdep_all_zone d)) (C.vdeps_find v state.C.oes_vdeps) in
      Base.Hptset.fold (fun b acc ->
          List.fold_left (fun acc (d : C.oct_vdep) ->
              match mzone_bases (C.vdep_all_zone d) with
              | Base.SetLattice.Set s when not (Base.Hptset.mem b s) -> acc
              | _ -> List.fold_left (fun a rv -> Base.SetLattice.join a (vbs rv)) acc (C.api_rel_find d.C.vd_var state.C.oes_core))
            acc state.C.oes_vdeps) bases Base.SetLattice.empty

  let filter bases state =
    if intraprocedural () then state
    else List.fold_left (fun s (d : C.oct_vdep) ->
        match mzone_bases (C.vdep_all_zone d) with Base.SetLattice.Set s' when Base.Hptset.subset s' bases -> s | _ -> C.api_oct_ext_remove_var d.C.vd_var s)
        state state.C.oes_vdeps

  let reuse _bases ~current_input ~previous_output =
    if intraprocedural () then previous_output
    else
      let cur = C.api_oct_ext_kill_mzone previous_output.C.oes_modified current_input in
      let core = List.fold_left (fun c (ie : C.itv_entry) -> C.api_oct_set_interval ie.C.ie_var ie.C.ie_val c) cur.C.oes_core previous_output.C.oes_core.C.os_itvs in
      let core = List.fold_left (fun c (oe : C.oct_entry) ->
          match C.api_oct_add_diamond saturate_octagons oe.C.oe_pair.C.vp_fst oe.C.oe_pair.C.vp_snd oe.C.oe_diamond c with
          | C.OVal c' -> c'
          | C.OBot -> Self.warning ~current:true ~once:true "verified-octagon: memexec reuse produced bottom; dropping conflicting relation"; c)
          core previous_output.C.oes_core.C.os_octs in
      { C.oes_core = core; oes_modified = cur.C.oes_modified; oes_vdeps = C.vdeps_restrict (C.active_vars_in_core core) (C.vdeps_union previous_output.C.oes_vdeps cur.C.oes_vdeps) }

  let overwrite bases ~on ~by:_ = C.api_oct_ext_kill_varinfos (G.zids_of_hptset bases) (mzone_of (Memory_zone.of_bases bases)) on
end

let registered =
  Eva.Domain.register ~name:"verified-octagon"
    ~descr:"Octagon domain whose diamond/octagon state, lattice, saturation, \
            C-expression rewriting, overflow/pointer-scaling guards, self-indirect \
            invalidation, comparison evaluation, and recursive call reversion are \
            the extracted, Rocq-verified Octagons_core."
    ~priority:8 (module Domain)
