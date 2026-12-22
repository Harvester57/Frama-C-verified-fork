(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module ET = Frama_c_verified_eva_v7_cores.Eval_transfer_core_rocq
module SE = Frama_c_verified_eva_v7_cores.Subdivided_eval_rocq
module ME = Frama_c_verified_eva_v7_cores.Memexec_core_rocq

(* -------------------------------------------------------------------------- *)
(* #113: Safe finite float bound when Z.to_float overflows to +-inf           *)
(* -------------------------------------------------------------------------- *)

let et_range_contains_zero bound_kind int_bound =
  let target_itv = match bound_kind with
    | Alarms.Upper_bound -> ET.inject_range None (Some int_bound)
    | Alarms.Lower_bound -> ET.inject_range (Some int_bound) None
  in
  ET.mem Z.zero target_itv

let non_finite_float_bound (fkind : Cil_types.fkind)
    (bound_kind : Alarms.bound_kind) (int_bound : Z.t) (fbound : float) : float =
  let max_fin = match fkind with
    | Cil_types.FFloat | Cil_types.FFloat32 ->
      Int32.float_of_bits 0x7f7fffffl
    | Cil_types.FDouble | Cil_types.FFloat64 | Cil_types.FLongDouble ->
      Float.max_float
  in
  let has_zero = et_range_contains_zero bound_kind int_bound in
  match bound_kind with
  | Alarms.Upper_bound ->
    if fbound > 0.0 && has_zero then max_fin
    else -. max_fin
  | Alarms.Lower_bound ->
    if fbound < 0.0 && has_zero then -. max_fin
    else max_fin

(* -------------------------------------------------------------------------- *)
(* Subdivided_eval_rocq marshaling & verified operations                      *)
(* -------------------------------------------------------------------------- *)

let id_se_cval (cv : SE.cval) : SE.cval = cv

let se_cval_of_int_range lo hi : SE.cval =
  id_se_cval (SE.api_cv_range lo hi)

let se_cval_of_f32_range lo hi has_nan : SE.cval =
  id_se_cval (SE.api_cv_f32_range lo hi has_nan)

let se_cval_of_f64_range lo hi has_nan : SE.cval =
  id_se_cval (SE.api_cv_f64_range lo hi has_nan)

let se_ival_of_ival ?(is_f32=false) (iv : Ival.t) : SE.ival =
  if Ival.is_bottom iv then SE.ISet []
  else if Ival.is_int iv then
    match Ival.project_small_set iv with
    | Some zs -> SE.ISet (List.sort_uniq Z.compare zs)
    | None ->
      let min, max, rem, modu = Ival.min_max_r_mod iv in
      SE.ITop { SE.min; max; rem; modu }
  else
    match Ival.min_and_max_float iv with
    | None, _ ->
      if is_f32 then SE.IFloat32 SE.FNaN else SE.IFloat64 SE.FNaN
    | Some (lo, hi), has_nan ->
      let fv = SE.FItv (Fval.F.to_float lo, Fval.F.to_float hi, has_nan) in
      if is_f32 then SE.IFloat32 fv else SE.IFloat64 fv

let fval_of_se_fval ~is_f32 = function
  | SE.FNaN -> Fval.nan
  | SE.FItv (lo, hi, has_nan) ->
    let kind = if is_f32 then Fval.Single else Fval.Double in
    Fval.inject ~nan:has_nan kind (Fval.F.of_float lo) (Fval.F.of_float hi)

let ival_of_se_ival = function
  | SE.ISet [] -> Ival.bottom
  | SE.ISet zs ->
    List.fold_left
      (fun acc z -> Ival.join acc (Ival.inject_singleton z))
      Ival.bottom zs
  | SE.ITop t ->
    Ival.inject_interval ~min:t.SE.min ~max:t.SE.max ~rem:t.SE.rem ~modu:t.SE.modu
  | SE.IFloat32 fv -> Ival.inject_float (fval_of_se_fval ~is_f32:true fv)
  | SE.IFloat64 fv -> Ival.inject_float (fval_of_se_fval ~is_f32:false fv)

let se_cval_of_cval ?(is_float=false) ?(is_f32=false) (v : Cvalue.V.t) : SE.cval =
  match v with
  | Cvalue.V.Top _ -> SE.CVTop (SE.BSTop, Z.zero)
  | Cvalue.V.Map m ->
    if Cvalue.V.is_bottom v then SE.CVMap []
    else
      try
        let iv = Cvalue.V.project_ival v in
        if is_float && Ival.is_zero iv then
          if is_f32 then se_cval_of_f32_range 0.0 0.0 false
          else se_cval_of_f64_range 0.0 0.0 false
        else if Ival.is_int iv then
          match Ival.project_small_set iv with
          | Some zs -> SE.CVMap [ (Z.zero, SE.ISet (List.sort_uniq Z.compare zs)) ]
          | None ->
            let mn, mx, rem, modu = Ival.min_max_r_mod iv in
            (match mn, mx with
             | Some lo, Some hi when Z.equal rem Z.zero && Z.equal modu Z.one ->
               se_cval_of_int_range lo hi
             | _ -> SE.CVMap [ (Z.zero, SE.ITop { SE.min = mn; max = mx; rem; modu }) ])
        else
          match Ival.min_and_max_float iv with
          | None, _ ->
            SE.CVMap [ (Z.zero, if is_f32 then SE.IFloat32 SE.FNaN else SE.IFloat64 SE.FNaN) ]
          | Some (lo, hi), has_nan ->
            let flo = Fval.F.to_float lo and fhi = Fval.F.to_float hi in
            if is_f32 then se_cval_of_f32_range flo fhi has_nan
            else se_cval_of_f64_range flo fhi has_nan
      with Cvalue.V.Not_based_on_null ->
        let entries =
          Cvalue.V.M.fold
            (fun b iv acc ->
               let bid = if Base.is_null b then Z.zero else Z.of_int (Base.id b) in
               (bid, se_ival_of_ival ~is_f32 iv) :: acc)
            m []
        in
        SE.CVMap entries

let cval_of_se_null_cval (cv : SE.cval) : Cvalue.V.t =
  match cv with
  | SE.CVTop _ -> Cvalue.V.top
  | SE.CVMap [] -> Cvalue.V.bottom
  | SE.CVMap ((_, iv) :: _) -> Cvalue.V.inject_ival (ival_of_se_ival iv)

let cval_of_se_with_bases (base_tbl : (int, Base.t) Hashtbl.t) (cv : SE.cval) : Cvalue.V.t =
  match cv with
  | SE.CVTop _ -> Cvalue.V.top
  | SE.CVMap entries ->
    List.fold_left
      (fun acc (bid, iv) ->
         let b =
           if Z.equal bid Z.zero then Base.null
           else
             match Hashtbl.find_opt base_tbl (Z.to_int bid) with
             | Some b -> b
             | None -> Base.null
         in
         Cvalue.V.join acc (Cvalue.V.inject b (ival_of_se_ival iv)))
      Cvalue.V.bottom entries

let se_cval_is_bottom (cv : SE.cval) : bool =
  Bool.equal true (SE.api_cv_is_bottom cv)

let subdiv_can_subdivide (v : Cvalue.V.t) : bool =
  SE.api_can_subdivide_cval (se_cval_of_cval v)

let subdiv_is_enumerable (v : Cvalue.V.t) : bool =
  SE.api_is_enumerable_cval (se_cval_of_cval v)

let subdiv_scale_budget (subdivnb : int) (nb : int) : int =
  SE.api_scale_budget subdivnb nb

let subdiv_int_bounds (v : Cvalue.V.t) : Z.t option * Z.t option =
  let cv = se_cval_of_cval v in
  SE.api_cv_int_min cv, SE.api_cv_int_max cv

let decode_split_int_set = function
  | Some (s1, s2) ->
    Some (ival_of_se_ival (SE.ISet s1), ival_of_se_ival (SE.ISet s2))
  | None -> None

let subdiv_split_int_set (zs : Z.t list) : (Ival.t * Ival.t) option =
  decode_split_int_set (SE.api_split_int_set zs)

let decode_split_itv = function
  | Some (t1, t2) ->
    Some (ival_of_se_ival (SE.ITop t1), ival_of_se_ival (SE.ITop t2))
  | None -> None

let subdiv_split_itv mn mx rem modu : (Ival.t * Ival.t) option =
  let t = { SE.min = mn; max = mx; rem; modu } in
  decode_split_itv (SE.api_split_itv t)

let decode_split_fval ~is_f32 = function
  | Some (f1, f2) ->
    Some (Ival.inject_float (fval_of_se_fval ~is_f32 f1),
          Ival.inject_float (fval_of_se_fval ~is_f32 f2))
  | None -> None

let subdiv_split_fval32 (fv : SE.fval) : (Ival.t * Ival.t) option =
  decode_split_fval ~is_f32:true (SE.api_split_fval32 fv)

let subdiv_split_fval64 (fv : SE.fval) : (Ival.t * Ival.t) option =
  decode_split_fval ~is_f32:false (SE.api_split_fval64 fv)

let decode_split_ival = function
  | Some (iv1, iv2) -> Some (ival_of_se_ival iv1, ival_of_se_ival iv2)
  | None -> None

let subdiv_split_ival (iv : SE.ival) : (Ival.t * Ival.t) option =
  decode_split_ival (SE.api_split_ival iv)

let decode_split_cval = function
  | Some (c1, c2) -> Some (cval_of_se_null_cval c1, cval_of_se_null_cval c2)
  | None -> None

let subdiv_split_cval (cv : SE.cval) : (Cvalue.V.t * Cvalue.V.t) option =
  decode_split_cval (SE.api_split_cval cv)

let decode_split_env_list = function
  | Some rows -> Some (List.map (List.map cval_of_se_null_cval) rows)
  | None -> None

let subdiv_split_env_list (sizes_and_vals : (Z.t * Cvalue.V.t) list) :
    Cvalue.V.t list list option =
  let cvs =
    List.map
      (fun (sz, v) -> se_cval_of_cval ~is_f32:(Z.equal sz (Z.of_int 32)) v)
      sizes_and_vals
  in
  decode_split_env_list (SE.api_split_env_list cvs)

let subdiv_split_one (size : Z.t) (cvalue : Cvalue.V.t) :
    (Cvalue.V.t * Cvalue.V.t) option =
  try
    let iv = Cvalue.V.project_ival cvalue in
    if Ival.is_bottom iv then None
    else if Ival.is_int iv then
      match Ival.project_small_set iv with
      | Some zs ->
        Option.map
          (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
          (subdiv_split_int_set (List.sort_uniq Z.compare zs))
      | None ->
        let mn, mx, rem, modu = Ival.min_max_r_mod iv in
        (match mn, mx with
         | Some lo, Some hi when Z.equal rem Z.zero && Z.equal modu Z.one ->
           if Z.lt lo Z.zero then
             (try
                let a, b = Ival.subdivide ~size iv in
                Some (Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
              with Abstract_interp.Can_not_subdiv -> None)
           else
             subdiv_split_cval (se_cval_of_int_range lo hi)
         | Some _, Some _ ->
           Option.map
             (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             (subdiv_split_itv mn mx rem modu)
         | _ ->
           Option.map
             (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             (subdiv_split_ival (SE.ITop { SE.min = mn; max = mx; rem; modu })))
    else
      match Ival.min_and_max_float iv with
      | None, _ -> None
      | Some (lo, hi), has_nan ->
        let fv = SE.FItv (Fval.F.to_float lo, Fval.F.to_float hi, has_nan) in
        if Z.equal size (Z.of_int 32) then
          let crosses_zero =
            Fval.F.compare lo (Fval.F.of_float (-0.0)) <= 0
            && Fval.F.compare (Fval.F.of_float 0.0) hi <= 0
          in
          let exact_f32 =
            has_nan
            || not (Fval.F.is_finite lo)
            || not (Fval.F.is_finite hi)
            || crosses_zero
            || Fval.F.equal
                 (Fval.F.of_float (Fval.F.next_float Fval.Single (Fval.F.to_float lo)))
                 hi
          in
          if exact_f32 then
            Option.map
              (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
              (subdiv_split_fval32 fv)
          else
            (try
               let a, b = Ival.subdivide ~size iv in
               Some (Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             with Abstract_interp.Can_not_subdiv -> None)
        else
          Option.map
            (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
            (subdiv_split_fval64 fv)
  with Cvalue.V.Not_based_on_null -> None

let subdiv_enumerate_ival (upto : int) (iv : Ival.t) : Ival.t list =
  List.map ival_of_se_ival (SE.api_enumerate_ival upto (se_ival_of_ival iv))

let subdiv_enumerate_cval (upto : int) (v : Cvalue.V.t) : Cvalue.V.t list =
  let base_tbl = Hashtbl.create 8 in
  (match v with
   | Cvalue.V.Map m ->
     Cvalue.V.M.iter (fun b _ -> Hashtbl.replace base_tbl (Base.id b) b) m
   | Cvalue.V.Top _ -> ());
  List.map (cval_of_se_with_bases base_tbl)
    (SE.api_enumerate_cval upto (se_cval_of_cval v))

let subdiv_cv_contains_zero (v : Cvalue.V.t) : bool =
  SE.api_cv_contains_zero (se_cval_of_cval v)

let subdiv_cv_contains_non_zero (v : Cvalue.V.t) : bool =
  SE.api_cv_contains_non_zero (se_cval_of_cval v)

let subdiv_cond_may_hold (positive : bool) (v : Cvalue.V.t) : bool =
  SE.api_cond_may_hold_cval positive (se_cval_of_cval v)

let decode_reduced_se_cval (cv : SE.cval) : Cvalue.V.t option =
  if se_cval_is_bottom cv then None
  else Some (cval_of_se_null_cval cv)

let subdiv_reduce_by_enumeration (upto : int) (cond_ok : Cvalue.V.t -> bool)
    (v : Cvalue.V.t) : Cvalue.V.t option =
  let cv = se_cval_of_cval v in
  let pred sub_cv = cond_ok (cval_of_se_null_cval sub_cv) in
  decode_reduced_se_cval (SE.api_reduce_by_enumeration upto pred cv)

(* #42: filter_subdividable_lvals routed through Subdivided_eval_rocq.api_select_nonlinear_vars *)
let filter_subdividable_lvals
    (cands : (int * bool * bool * Cvalue.V.t) list) : int list =
  let tbl = Hashtbl.create (List.length cands + 1) in
  let occs =
    List.fold_left
      (fun acc (id, is_vol, is_sing, v) ->
         let zid = Z.of_int id in
         Hashtbl.replace tbl id (se_cval_of_cval v);
         let occ = { SE.lo_id = zid; lo_volatile = is_vol; lo_singleton_loc = is_sing } in
         (* Each candidate from gather_non_linear appeared >= 2 times in subexpr. *)
         occ :: occ :: acc)
      [] cands
  in
  let lookup zid = Hashtbl.find_opt tbl (Z.to_int zid) in
  List.map Z.to_int (SE.api_select_nonlinear_vars occs lookup)

let filter_influential_lvals
    (cands : (int * bool * bool * Cvalue.V.t) list) : int list =
  let tbl = Hashtbl.create (List.length cands + 1) in
  let occs =
    List.map
      (fun (id, is_vol, is_sing, v) ->
         Hashtbl.replace tbl id (se_cval_of_cval v);
         { SE.lo_id = Z.of_int id; lo_volatile = is_vol; lo_singleton_loc = is_sing })
      cands
  in
  let lookup zid = Hashtbl.find_opt tbl (Z.to_int zid) in
  List.map Z.to_int (SE.api_select_influential_vars occs lookup)

let se_alarms_is_empty (a : SE.alarmset) : bool =
  match a with
  | SE.ASJust [] -> true
  | _ -> false

let se_mk_disjunct_alarm (idx : int) (has_al : bool) : SE.alarmset =
  let st = if has_al then SE.STUnknown else SE.STTrue in
  SE.al1 SE.AKInitialization (Z.of_int idx) st

let decode_flattened_disjunct (d : SE.subdiv_disjunct) :
    Cvalue.V.t list * Cvalue.V.t * bool =
  let hyps = List.map cval_of_se_null_cval (SE.api_disjunct_hyps d) in
  let v = cval_of_se_null_cval (SE.api_disjunct_val d) in
  let has_alarms = not (se_alarms_is_empty (SE.api_disjunct_alarms d)) in
  hyps, v, has_alarms

let subdiv_flatten_disjuncts (var_kinds : (bool * bool) list)
    (ds : (Cvalue.V.t list * Cvalue.V.t * bool) list) :
    Cvalue.V.t list * Cvalue.V.t * bool =
  let n = List.length var_kinds in
  let se_ds =
    List.mapi
      (fun idx (hyps, v, has_al) ->
         let sd_alarms =
           if has_al then se_mk_disjunct_alarm idx has_al else SE.as_none
         in
         let enc_hyps =
           List.map2
             (fun (is_float, is_f32) h -> se_cval_of_cval ~is_float ~is_f32 h)
             var_kinds hyps
         in
         { SE.sd_hyps = enc_hyps;
           sd_val = se_cval_of_cval v;
           sd_alarms })
      ds
  in
  decode_flattened_disjunct (SE.api_flatten_disjuncts n se_ds)

(* Mini-expr translation for Subdivided_eval_rocq.api_subdiv_eval_mini & api_reduce_enum_mini *)
let mini_type_of_cil (t : Cil_types.typ) : SE.mini_type option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt ik | Cil_types.TEnum { ekind = ik } ->
    let bits = Cil.bitsSizeOfInt ik in
    let signed = Cil.isSigned ik in
    (match bits, signed with
     | 8, true -> Some SE.MI8
     | 8, false -> Some SE.MU8
     | 16, true -> Some SE.MI16
     | 16, false -> Some SE.MU16
     | 32, true -> Some SE.MI32
     | 32, false -> Some SE.MU32
     | 64, true -> Some SE.MI64
     | 64, false -> Some SE.MU64
     | _ -> None)
  | _ -> None

let mini_binop_of_eva = function
  | Eva_ast_types.PlusA -> Some SE.MBadd
  | Eva_ast_types.MinusA -> Some SE.MBsub
  | Eva_ast_types.Mult -> Some SE.MBmul
  | Eva_ast_types.Div -> Some SE.MBdiv
  | Eva_ast_types.Mod -> Some SE.MBmod
  | Eva_ast_types.BAnd -> Some SE.MBand
  | Eva_ast_types.BOr -> Some SE.MBor
  | Eva_ast_types.BXor -> Some SE.MBxor
  | Eva_ast_types.Shiftlt -> Some SE.MBshl
  | Eva_ast_types.Shiftrt -> Some SE.MBshr
  | Eva_ast_types.Eq -> Some SE.MBeq
  | Eva_ast_types.Ne -> Some SE.MBne
  | Eva_ast_types.Lt -> Some SE.MBlt
  | Eva_ast_types.Gt -> Some SE.MBgt
  | Eva_ast_types.Le -> Some SE.MBle
  | Eva_ast_types.Ge -> Some SE.MBge
  | _ -> None

let rec mini_expr_of_eva (e : Eva_ast.exp) : SE.mini_expr option =
  match mini_type_of_cil e.Eva_ast.typ with
  | None -> None
  | Some mty ->
    match e.Eva_ast.node with
    | Eva_ast_types.Const (Eva_ast_types.CInt64 (z, _, _)) ->
      Some (SE.MEint (z, mty))
    | Eva_ast_types.Lval { Eva_ast.node = (Eva_ast_types.Var vi, Eva_ast_types.NoOffset); typ } ->
      if Ast_types.C.is_volatile typ || vi.Cil_types.vid <= 0 then None
      else Some (SE.MEtemp (Z.of_int vi.Cil_types.vid, mty))
    | Eva_ast_types.UnOp (Eva_ast_types.Neg, e1, _) ->
      Option.map (fun m1 -> SE.MEunop (SE.MUneg, m1, mty)) (mini_expr_of_eva e1)
    | Eva_ast_types.UnOp (Eva_ast_types.BNot, e1, _) ->
      Option.map (fun m1 -> SE.MEunop (SE.MUnotint, m1, mty)) (mini_expr_of_eva e1)
    | Eva_ast_types.UnOp (Eva_ast_types.LNot, e1, _) ->
      Option.map (fun m1 -> SE.MEunop (SE.MUnotbool, m1, mty)) (mini_expr_of_eva e1)
    | Eva_ast_types.BinOp (op, e1, e2, _) ->
      (match mini_binop_of_eva op, mini_expr_of_eva e1, mini_expr_of_eva e2 with
       | Some mop, Some m1, Some m2 -> Some (SE.MEbinop (mop, m1, m2, mty))
       | _ -> None)
    | Eva_ast_types.CastE (_, e1) ->
      Option.map (fun m1 -> SE.MEcast (m1, mty)) (mini_expr_of_eva e1)
    | _ -> None

let se_mini_temp_ids (me : SE.mini_expr) : int list =
  List.map (fun occ -> Z.to_int occ.SE.lo_id) (SE.api_mini_temp_occs me)

let decode_mini_eval_result (cv, alarms) : Cvalue.V.t option =
  if not (se_alarms_is_empty alarms) then None
  else if se_cval_is_bottom cv then Some Cvalue.V.bottom
  else Some (cval_of_se_null_cval cv)

let subdiv_eval_mini_core (subdivnb : int) (me : SE.mini_expr)
    (bindings : (int * bool * Cvalue.V.t) list) : Cvalue.V.t option =
  let se_binds =
    List.map (fun (id, sg, v) -> (Z.of_int id, (sg, se_cval_of_cval v))) bindings
  in
  let st = SE.api_make_state se_binds in
  let capped = min subdivnb 8 in
  decode_mini_eval_result
    (SE.api_subdiv_eval_mini SE.api_empty_actx Z.zero capped me st)

let subdiv_eval_mini_exp ~subdivnb (e : Eva_ast.exp)
    (lookup_var : int -> (bool * Cvalue.V.t) option) : Cvalue.V.t option =
  match mini_expr_of_eva e with
  | None -> None
  | Some me ->
    let ids = se_mini_temp_ids me in
    if ids = [] then None
    else
      let rec collect acc = function
        | [] -> Some acc
        | id :: rest ->
          if List.exists (fun (k, _, _) -> k = id) acc then collect acc rest
          else
            match lookup_var id with
            | Some (sg, v) when Cvalue.V.is_arithmetic v ->
              collect ((id, sg, v) :: acc) rest
            | _ -> None
      in
      match collect [] ids with
      | Some bindings -> subdiv_eval_mini_core subdivnb me bindings
      | None -> None

let se_read_temp_by_id st id =
  SE.read_temp_cval st (Z.of_int id)

let decode_mini_reduce_state ids st =
  match st with
  | SE.ASBottom -> None
  | SE.ASState _ ->
    Some
      (List.filter_map
         (fun id ->
            match se_read_temp_by_id st id with
            | Some cv -> Some (id, cval_of_se_null_cval cv)
            | None -> None)
         ids)

let subdiv_reduce_enum_mini_core (upto : int) (positive : bool)
    (me : SE.mini_expr) (ids : int list)
    (bindings : (int * bool * Cvalue.V.t) list) : (int * Cvalue.V.t) list option =
  let se_binds =
    List.map (fun (id, sg, v) -> (Z.of_int id, (sg, se_cval_of_cval v))) bindings
  in
  let st = SE.api_make_state se_binds in
  decode_mini_reduce_state ids
    (SE.api_reduce_enum_mini SE.api_empty_actx Z.zero (min upto 16) positive me st)

let subdiv_reduce_enum_mini_exp ~upto ~positive (e : Eva_ast.exp)
    (lookup_var : int -> (bool * Cvalue.V.t) option) :
    (int * Cvalue.V.t) list option =
  match mini_expr_of_eva e with
  | None -> None
  | Some me ->
    let ids = se_mini_temp_ids me in
    if ids = [] then None
    else
      let rec collect acc = function
        | [] -> Some acc
        | id :: rest ->
          if List.exists (fun (k, _, _) -> k = id) acc then collect acc rest
          else
            match lookup_var id with
            | Some (sg, v) when Cvalue.V.is_arithmetic v ->
              collect ((id, sg, v) :: acc) rest
            | _ -> None
      in
      match collect [] ids with
      | Some bindings -> subdiv_reduce_enum_mini_core upto positive me ids bindings
      | None -> None

(* -------------------------------------------------------------------------- *)
(* Eval_transfer_core_rocq verified operations                                *)
(* -------------------------------------------------------------------------- *)

let et_ikind_of_cil (t : Cil_types.typ) : ET.ikind option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt ik | Cil_types.TEnum { ekind = ik } ->
    Some { ET.ik_size = Z.of_int (Cil.bitsSizeOfInt ik);
           ET.ik_signed = Cil.isSigned ik }
  | _ -> None

let et_binop_of_eva = function
  | Eva_ast_types.PlusA -> Some ET.BAdd
  | Eva_ast_types.MinusA -> Some ET.BSub
  | Eva_ast_types.Mult -> Some ET.BMul
  | Eva_ast_types.Div -> Some ET.BDiv
  | Eva_ast_types.Mod -> Some ET.BMod
  | Eva_ast_types.Lt -> Some (ET.BCmp ET.Lt)
  | Eva_ast_types.Le -> Some (ET.BCmp ET.Le)
  | Eva_ast_types.Gt -> Some (ET.BCmp ET.Gt)
  | Eva_ast_types.Ge -> Some (ET.BCmp ET.Ge)
  | Eva_ast_types.Eq -> Some (ET.BCmp ET.Eq)
  | Eva_ast_types.Ne -> Some (ET.BCmp ET.Ne)
  | _ -> None

let rec et_expr_of_eva (e : Eva_ast.exp) : (ET.expr * int list) option =
  match et_ikind_of_cil e.Eva_ast.typ with
  | None -> None
  | Some ik ->
    match e.Eva_ast.node with
    | Eva_ast_types.Const (Eva_ast_types.CInt64 (z, _, _)) ->
      Some (ET.EConst (z, ik), [])
    | Eva_ast_types.Lval { Eva_ast.node = (Eva_ast_types.Var vi, Eva_ast_types.NoOffset); typ } ->
      if Ast_types.C.is_volatile typ then None
      else Some (ET.EVar (Z.of_int vi.Cil_types.vid, Z.zero, ik), [ vi.Cil_types.vid ])
    | Eva_ast_types.UnOp (Eva_ast_types.Neg, e1, _) ->
      Option.map (fun (x1, vs) -> ET.EUnop (ET.UNeg, x1, ik), vs) (et_expr_of_eva e1)
    | Eva_ast_types.UnOp (Eva_ast_types.BNot, e1, _) ->
      Option.map (fun (x1, vs) -> ET.EUnop (ET.UBNot, x1, ik), vs) (et_expr_of_eva e1)
    | Eva_ast_types.UnOp (Eva_ast_types.LNot, e1, _) ->
      Option.map (fun (x1, vs) -> ET.EUnop (ET.ULNot, x1, ik), vs) (et_expr_of_eva e1)
    | Eva_ast_types.BinOp (op, e1, e2, _) ->
      (match et_binop_of_eva op, et_expr_of_eva e1, et_expr_of_eva e2 with
       | Some bop, Some (x1, vs1), Some (x2, vs2) ->
         Some (ET.EBinop (bop, x1, x2, ik), vs1 @ vs2)
       | _ -> None)
    | Eva_ast_types.CastE (_, e1) ->
      Option.map (fun (x1, vs) -> ET.ECast (ik, x1), vs) (et_expr_of_eva e1)
    | _ -> None

let wrap_acell (c : ET.acell) : ET.acell = c

let et_make_env (vars : (int * int * bool) list) : ET.venv =
  ET.et_env (List.map (fun (id, cells, vol) -> ((Z.of_int id, Z.of_int cells), vol)) vars)

let et_observe_acell (c : ET.acell) : (Z.t option * Z.t option) * bool =
  let obs = ET.et_obs_cell c in
  (obs.ET.co_lo, obs.ET.co_hi), obs.ET.co_uninit

let et_make_cell_const (z : Z.t) : ET.acell =
  wrap_acell (ET.et_cell_const z)

let et_make_cell_range (lo : Z.t) (hi : Z.t) : ET.acell =
  wrap_acell (ET.et_cell_range lo hi)

let et_cell_of_bounds (lo : Z.t) (hi : Z.t) : ET.acell =
  if Z.equal lo hi then et_make_cell_const lo
  else et_make_cell_range lo hi

let et_make_state (cells : (int * int * ET.acell) list) : ET.amem =
  ET.et_state (List.map (fun (b, o, c) -> ((Z.of_int b, Z.of_int o), c)) cells)

let et_state_is_bottom (st : ET.state_obs) : bool =
  Bool.equal true (ET.et_is_bottom st)

let et_read_cell_bounds (amem : ET.amem) (id : int) : (Z.t option * Z.t option) * bool =
  let obs = ET.et_cell amem (Z.of_int id) Z.zero in
  (obs.ET.co_lo, obs.ET.co_hi), obs.ET.co_uninit

let et_mem_has_value (amem : ET.amem) (id : int) (z : Z.t) : bool =
  ET.et_mem_member amem (Z.of_int id) Z.zero z

let et_code_of_alarm (a : Alarms.t) : Z.t =
  let et_a = match a with
    | Alarms.Division_by_zero _ -> ET.AEva ET.AKDivisionByZero
    | Alarms.Overflow _ -> ET.AEva ET.AKSignedOverflow
    | Alarms.Invalid_shift _ -> ET.AEva ET.AKShift
    | Alarms.Index_out_of_bound _ -> ET.AEva ET.AKIndexOutOfBound
    | Alarms.Memory_access _ -> ET.AEva ET.AKMemoryAccess
    | Alarms.Uninitialized _ -> ET.AEva ET.AKInitialization
    | Alarms.Dangling _ -> ET.AEva ET.AKDangling
    | Alarms.Float_to_int _ -> ET.AEva ET.AKFloatToInt
    | Alarms.Is_nan_or_infinite _ | Alarms.Is_nan _ -> ET.AEva ET.AKIsNanOrInfinite
    | Alarms.Pointer_comparison _ | Alarms.Differing_blocks _ -> ET.AEva ET.AKPointerComparison
    | Alarms.Overlap _ | Alarms.Not_separated _ -> ET.AOverlap
    | _ -> ET.AEva ET.AKMemoryAccess
  in
  ET.et_alarm_code et_a

let et_reductness_is_reduced (r : ET.reductness) : bool =
  Z.equal (ET.reductness_code r) Z.one

let et_wrap_case_value ~bits ~signed (z : Z.t) : Z.t =
  ET.et_case_conv { ET.ik_size = Z.of_int bits; ET.ik_signed = signed } z

let et_eval_and_record (venv : ET.venv) (amem : ET.amem) (e : ET.expr) :
    (bool * Z.t option * Z.t option * bool) * bool =
  let obs = ET.et_eval venv amem e in
  let has_zero = ET.et_eval_member venv amem e Z.zero in
  let val_t = ET.et_valuation venv amem e in
  let rec_opt = ET.et_record val_t e in
  let has_rec = Option.is_some rec_opt in
  (obs.ET.eo_bottom, obs.ET.eo_lo, obs.ET.eo_hi, obs.ET.eo_alarms = []),
  (has_zero || has_rec)

let decode_et_assume_state ids alarms val_opt st_obs =
  if alarms <> [] then `Keep
  else if et_state_is_bottom st_obs || Option.is_none val_opt then `Bottom
  else
    match st_obs with
    | ET.SOBottom -> `Bottom
    | ET.SOState amem' ->
      let bounds =
        List.filter_map
          (fun id ->
             let (lo, hi), uninit = et_read_cell_bounds amem' id in
             if uninit then None
             else
               match lo, hi with
               | Some a, Some b -> Some (id, Ival.inject_range (Some a) (Some b))
               | _ -> None)
          ids
      in
      `Reduced bounds

let et_assume_core (venv : ET.venv) (amem : ET.amem) (e : ET.expr)
    (positive : bool) (ids : int list) =
  let st_obs = ET.et_assume venv amem e positive in
  let alarms = ET.et_assume_alarms venv amem e positive in
  let val_opt = ET.et_reduce_valuation venv amem e positive in
  decode_et_assume_state ids alarms val_opt st_obs

let et_reduce_condition (e : Eva_ast.exp) (positive : bool)
    (lookup_bounds : int -> (Z.t * Z.t) option) :
    [ `Bottom | `Keep | `Reduced of (int * Ival.t) list ] =
  match et_expr_of_eva e with
  | None -> `Keep
  | Some (et_e, raw_ids) ->
    let ids = List.sort_uniq Int.compare raw_ids in
    if ids = [] then `Keep
    else
      let rec collect env_acc cell_acc = function
        | [] -> Some (env_acc, cell_acc)
        | id :: rest ->
          match lookup_bounds id with
          | Some (lo, hi) ->
            let cell = et_cell_of_bounds lo hi in
            let _, uninit = et_observe_acell cell in
            if uninit then None
            else
              collect ((id, 1, false) :: env_acc)
                ((id, 0, cell) :: cell_acc)
                rest
          | None -> None
      in
      match collect [] [] ids with
      | None -> `Keep
      | Some (env_list, cell_list) ->
        let venv = et_make_env env_list in
        let amem = et_make_state cell_list in
        let (is_bot, _, _, no_al), has_info = et_eval_and_record venv amem et_e in
        if is_bot && no_al then `Bottom
        else if not has_info then `Keep
        else et_assume_core venv amem et_e positive ids

let decode_et_assign_state dst_id alarms st_obs exec_obs =
  if alarms <> [] then `Keep
  else if et_state_is_bottom st_obs || et_state_is_bottom exec_obs then `Bottom
  else
    match st_obs with
    | ET.SOBottom -> `Bottom
    | ET.SOState amem' ->
      let (lo, hi), uninit = et_read_cell_bounds amem' dst_id in
      if uninit then `Keep
      else
        match lo, hi with
        | Some a, Some b -> `Value (Ival.inject_range (Some a) (Some b))
        | _ -> `Keep

let et_assign_core (venv : ET.venv) (amem : ET.amem) (lv : ET.lval)
    (e : ET.expr) (copy : bool) (dst_id : int) =
  let st_obs = ET.et_assign venv amem lv e copy in
  let alarms = ET.et_assign_alarms venv amem lv e copy in
  let exec_obs = ET.et_exec venv amem (ET.SAssign (lv, e, copy)) in
  decode_et_assign_state dst_id alarms st_obs exec_obs

let et_verify_scalar_assign (lval : Eva_ast.lval) (rhs : Eva_ast.exp)
    ~(do_copy : bool) (lookup_bounds : int -> (Z.t * Z.t) option) :
    [ `Bottom | `Keep | `Value of Ival.t ] =
  match lval.Eva_ast.node, et_ikind_of_cil lval.Eva_ast.typ, et_expr_of_eva rhs with
  | (Eva_ast_types.Var dst_vi, Eva_ast_types.NoOffset), Some dst_ik, Some (et_e, rhs_ids)
    when not (Ast_types.C.is_volatile lval.Eva_ast.typ) ->
    let dst_id = dst_vi.Cil_types.vid in
    let all_ids = List.sort_uniq Int.compare (dst_id :: rhs_ids) in
    let rec collect env_acc cell_acc = function
      | [] -> Some (env_acc, cell_acc)
      | id :: rest ->
        match lookup_bounds id with
        | Some (lo, hi) ->
          collect ((id, 1, false) :: env_acc)
            ((id, 0, et_cell_of_bounds lo hi) :: cell_acc)
            rest
        | None when id = dst_id ->
          collect ((id, 1, false) :: env_acc) cell_acc rest
        | None -> None
    in
    (match collect [] [] all_ids with
     | None -> `Keep
     | Some (env_list, cell_list) ->
       let venv = et_make_env env_list in
       let amem = et_make_state cell_list in
       let et_lv = { ET.lv_host = ET.HVar (Z.of_int dst_id);
                     lv_off = Z.zero;
                     lv_kind = dst_ik;
                     lv_bf = None } in
       et_assign_core venv amem et_lv et_e do_copy dst_id)
  | _ -> `Keep

let decode_et_copy_struct_overlap ~overlap_code alarms st_obs =
  if List.exists (Z.equal overlap_code) alarms then `Overlap
  else if et_state_is_bottom st_obs then `Unknown
  else `NoOverlap

let et_check_struct_copy_overlap ~overlap_alarm ~dst_id ~src_id ~doff ~soff ~n_bytes ~max_cells =
  let ids =
    if dst_id = src_id then [ (dst_id, max_cells, false) ]
    else [ (dst_id, max_cells, false); (src_id, max_cells, false) ]
  in
  let venv = et_make_env ids in
  let amem = et_make_state [ (dst_id, 0, et_make_cell_const doff) ] in
  let dst_h = ET.HVar (Z.of_int dst_id) in
  let src_h = ET.HVar (Z.of_int src_id) in
  let overlap_code = et_code_of_alarm overlap_alarm in
  let alarms = ET.et_copy_struct_alarms venv amem dst_h src_h doff soff n_bytes in
  let st_obs = ET.et_copy_struct venv amem dst_h src_h doff soff n_bytes in
  decode_et_copy_struct_overlap ~overlap_code alarms st_obs

let decode_et_switch_states states_obs def_obs =
  let live_cases = List.map (fun s -> not (et_state_is_bottom s)) states_obs in
  let live_default = not (et_state_is_bottom def_obs) in
  live_cases, live_default

let et_check_switch_core (venv : ET.venv) (amem : ET.amem) (e : ET.expr)
    (cases : Z.t list) =
  let case_obs = ET.et_switch_cases venv amem e cases in
  let def_obs = ET.et_switch_default venv amem e cases in
  decode_et_switch_states case_obs def_obs

let et_check_switch (sw_exp : Eva_ast.exp) (case_vals : Z.t list)
    (lookup_bounds : int -> (Z.t * Z.t) option) :
    (bool list * bool) option =
  match et_expr_of_eva sw_exp, et_ikind_of_cil sw_exp.Eva_ast.typ with
  | Some (et_e, raw_ids), Some ik ->
    let ids = List.sort_uniq Int.compare raw_ids in
    if ids = [] || case_vals = [] then None
    else
      let rec collect env_acc cell_acc = function
        | [] -> Some (env_acc, cell_acc)
        | id :: rest ->
          match lookup_bounds id with
          | Some (lo, hi) ->
            collect ((id, 1, false) :: env_acc)
              ((id, 0, et_cell_of_bounds lo hi) :: cell_acc)
              rest
          | None -> None
      in
      (match collect [] [] ids with
       | None -> None
       | Some (env_list, cell_list) ->
         let venv = et_make_env env_list in
         let amem = et_make_state cell_list in
         let wrapped_cases =
           List.map
             (et_wrap_case_value
                ~bits:(Z.to_int ik.ET.ik_size) ~signed:ik.ET.ik_signed)
             case_vals
         in
         Some (et_check_switch_core venv amem et_e wrapped_cases))
  | _ -> None

(* #112: can_reduce_formal routed through Eval_transfer_core.et_havoc_callee + et_call *)
let decode_can_reduce_formal formal_id st_obs =
  match st_obs with
  | ET.SOBottom -> false
  | ET.SOState amem' ->
    let (_bounds, uninit) = et_read_cell_bounds amem' formal_id in
    (not uninit) && et_mem_has_value amem' formal_id (Z.of_int formal_id)

let can_reduce_formal_core ~formal_id ~written_ids ~actual_id ~ret_id =
  let venv =
    et_make_env
      [ (formal_id, 1, false); (actual_id, 1, false); (ret_id, 1, false) ]
  in
  let amem =
    et_make_state
      [ (actual_id, 0, et_make_cell_const (Z.of_int formal_id)) ]
  in
  let written_pairs = List.map (fun wid -> (Z.of_int wid, Z.zero)) written_ids in
  let callee =
    ET.et_havoc_callee
      [ Z.of_int formal_id ]
      (Z.of_int ret_id)
      written_pairs
      (et_make_cell_const (Z.of_int ret_id))
  in
  let arg_e = ET.EVar (Z.of_int actual_id, Z.zero, ET.k_int) in
  let st_obs = ET.et_call venv amem callee [ arg_e ] None in
  decode_can_reduce_formal formal_id st_obs

let can_reduce_formal ~formal_id ~written_ids : bool =
  let max_id = List.fold_left max formal_id written_ids in
  let actual_id = max_id + 1 in
  let ret_id = max_id + 2 in
  can_reduce_formal_core ~formal_id ~written_ids ~actual_id ~ret_id

(* Reductness check helper exposing ET.reductness_code *)
let et_is_reductness_reduced (r : Eval.reductness) : bool =
  let et_r = match r with
    | Eval.Unreduced -> ET.Unreduced
    | Eval.Reduced -> ET.Reduced
    | Eval.Created -> ET.Created
    | Eval.Dull -> ET.Dull
  in
  et_reductness_is_reduced et_r

(* -------------------------------------------------------------------------- *)
(* MemExec_core hooks                                                         *)
(* -------------------------------------------------------------------------- *)

(* fix informed by a verified model (MemExec_core, #32): map recursive copy
   bases back to their original bases in the octagons modified zone. *)
let revert_recursive_modified_zone (recursion : Eval.recursion option)
    (modified : Memory_zone.t) : Memory_zone.t =
  match recursion with
  | None -> modified
  | Some r ->
    (* Note: Transfer_stmt already applied Recursion.revert before finalize_call,
       so r.Eval.substitution maps (copy -> orig). *)
    match modified with
    | Memory_zone.Top _ ->
      if r.Eval.substitution = [] then Memory_zone.bottom else modified
    | Memory_zone.Map _ ->
      let copy_to_orig = Hashtbl.create (List.length r.Eval.substitution + 8) in
      List.iter
        (fun (copy, orig) ->
           let bc = Base.of_varinfo copy and bo = Base.of_varinfo orig in
           Hashtbl.replace copy_to_orig (Base.id bc) bo)
        (List.rev r.Eval.substitution);
      Memory_zone.fold_topset_ok
        (fun b itvs acc ->
           let b' =
             match Hashtbl.find_opt copy_to_orig (Base.id b) with
             | Some dst -> dst
             | None -> b
           in
           Memory_zone.join acc (Memory_zone.inject b' itvs))
        modified Memory_zone.bottom

(* Mem_exec: uncertain output base filtering via Memexec_core.api_diff_base_full_zone *)
let memexec_filter_uncertain_bases (output_bases : Base.Hptset.t)
    (under_outputs : Memory_zone.t) : Base.Hptset.t =
  let base_ids =
    Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) output_bases []
    |> List.sort Z.compare
  in
  let id_to_base = Hashtbl.create (List.length base_ids + 1) in
  Base.Hptset.iter (fun b -> Hashtbl.replace id_to_base (Base.id b) b) output_bases;
  let validity_of z =
    match Hashtbl.find_opt id_to_base (Z.to_int z) with
    | None -> ME.BVVariable
    | Some b ->
      match Base.validity b with
      | Base.Empty -> ME.BVEmpty
      | Base.Known (lo, hi) -> ME.BVKnown (lo, hi)
      | Base.Unknown (lo, Some k, hi) -> ME.BVUnknown (lo, k, hi)
      | Base.Unknown (lo, None, hi) -> ME.BVUnknown (lo, Z.pred lo, hi)
      | Base.Variable _ | Base.Invalid -> ME.BVVariable
  in
  let zone =
    match under_outputs with
    | Memory_zone.Top _ -> ME.ZTop (ME.BSTop, Z.zero)
    | Memory_zone.Map _ ->
      let zmap =
        Memory_zone.fold_topset_ok
          (fun b itvs acc ->
             let bid = Z.of_int (Base.id b) in
             let enc_itvs =
               if Int_Intervals.is_top itvs then ME.IItvTop
               else if Int_Intervals.equal itvs Int_Intervals.bottom then ME.IItvBot
               else
                 let pairs =
                   List.rev (Int_Intervals.fold (fun (lo, hi) l -> (lo, hi) :: l) itvs [])
                 in
                 ME.IItvList pairs
             in
             (bid, enc_itvs) :: acc)
          under_outputs []
        |> List.sort (fun (a, _) (b, _) -> Z.compare a b)
      in
      ME.ZMap zmap
  in
  let kept = ME.api_diff_base_full_zone validity_of base_ids zone in
  List.fold_left
    (fun acc z ->
       match Hashtbl.find_opt id_to_base (Z.to_int z) with
       | Some b -> Base.Hptset.add b acc
       | None -> acc)
    Base.Hptset.empty kept

let decode_extended_output_bases c_bases logic_bases kept =
  let kept_set =
    List.fold_left
      (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
      Datatype.Int.Set.empty kept
  in
  Base.Hptset.filter
    (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set)
    (Base.Hptset.union c_bases logic_bases)

let memexec_extend_output_bases (c_bases : Base.Hptset.t)
    (logic_bases : Base.Hptset.t) : Base.Hptset.t =
  let c_ids = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) c_bases [] in
  let l_ids = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) logic_bases [] in
  let ts = {
    ME.ts_data = ME.ZMap [];
    ME.ts_ctrl = ME.ZMap [];
    ME.ts_tainted_call = false;
    ME.ts_acsl_written = l_ids;
  } in
  decode_extended_output_bases c_bases logic_bases
    (ME.taint_memexec_output_bases_fixed c_ids ts)
