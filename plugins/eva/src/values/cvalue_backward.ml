(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cvalue

let propagate_all_comparison typ =
  not (Ast_types.C.is_ptr typ) ||
  Parameters.UndefinedPointerComparisonPropagateAll.get ()

let backward_int_relation typ op v1 v2 =
  let v1' = V.backward_comp_int_left op v1 v2 in
  let op' = Logic_utils.symmetric_relation op in
  let v2' = V.backward_comp_int_left op' v2 v1 in
  if propagate_all_comparison typ
  && not (Cvalue_forward.are_comparable op v1 v2)
  then begin
    if not (Cvalue.V.equal v1 v1' || Cvalue.V.is_bottom v1') then
      Self.result
        ~current:true ~once:true
        ~mkey:Log_key.pointer_comparison
        "not reducing %a to %a because of UPCPA" V.pretty v1 V.pretty v1';
    if not (Cvalue.V.equal v2 v2' || Cvalue.V.is_bottom v2') then
      Self.result
        ~current:true ~once:true
        ~mkey:Log_key.pointer_comparison
        "not reducing %a to %a because of UPCPA" V.pretty v2 V.pretty v2';
    None
  end
  else Some (v1', v2')

let backward_float_relation fkind ~positive op v1 v2 =
  let backward_comp =
    if positive
    then V.backward_comp_float_left_true
    else V.backward_comp_float_left_false
  in
  let v1' = backward_comp op fkind v1 v2 in
  let op' = Logic_utils.symmetric_relation op in
  let v2' = backward_comp op' fkind v2 v1 in
  Some (v1', v2')

let backward_relation typ ~positive op =
  match Ast_types.C.unroll_node typ with
  | TInt _ | TEnum _ | TPtr _ ->
    let op = if positive then op else Logic_utils.opposite_relation op in
    backward_int_relation typ op
  | TFloat fk ->
    backward_float_relation (Fval.kind fk) ~positive op
  | _ -> assert false (* should never occur anyway *)

(* res == v1 +/- v2 *)
let backward_add_int typ ~res_value ~v1 ~v2 pos =
  (* v1 == res -/+ v2 *)
  let factor = if pos then Z.minus_one else Z.one in
  let v1' = V.add_untyped ~factor res_value v2 in
  (* +/- v2 == res - v1 *)
  let v2' =
    if pos
    then V.add_untyped ~factor:Z.minus_one res_value v1
    else V.add_untyped ~factor:Z.minus_one v1 res_value
  in
  (* TODO: no need for reinterpret if no overflow. *)
  Some (Cvalue_forward.reinterpret typ v1',
        Cvalue_forward.reinterpret typ v2')

let backward_add_float fk ~res_value ~v1 ~v2 (pos: [`Add|`Sub]) =
  try
    let left = V.project_float v1 in
    let right = V.project_float v2 in
    let result = V.project_float res_value in
    let backward = if pos = `Add then Fval.backward_add else Fval.backward_sub in
    match backward fk ~left ~right ~result with
    | `Bottom -> Some (V.bottom, V.bottom)
    | `Value (v1,v2) -> Some (V.inject_float v1, V.inject_float v2)
  with V.Not_based_on_null ->
    None


(* Backward reduction for (v1 +/- size * v2 == res),
   where the non-null bases of v1 and v2 cannot interfere with each other,
   and where res is not a garbled-mix.
   Decompose each operand into its integer part and its address part.
   As address part cannot interfere, new integer parts are computed pointwise,
   and new addresses are computed from the integer part of the other side. *)
let unsafe_backward_add_ptr size ~res_value ~v1 ~v2 pos =
  let i1 = V.find Base.null v1 in
  (* Compute the reduced value for v2 = (+/- (res - v1)) / size. *)
  let i2' =
    if pos
    then V.sub_untyped_pointwise res_value v1
    else V.sub_untyped_pointwise v1 res_value
  in
  let i2' = Ival.scale_div ~pos:false size i2' in
  let p2' =
    (* If the operation is v1 + v2, the offset v2 may be a precise pointer.
       Otherwise, we would be multiplying an address by a constant, which makes
       no sense for pointer arithmetics. *)
    if (Z.equal size Z.one && pos)
    || (Z.equal size Z.minus_one && not pos)
    then
      let factor = Z.minus_one in
      if pos
      then V.add_untyped ~factor res_value (Cvalue.V.inject_ival i1)
      else V.add_untyped ~factor (Cvalue.V.inject_ival i1) res_value
    else
      (* Otherwise, the offset may be a garbled mix, if v1 can be an integer. *)
    if V.is_imprecise v2 && not (Ival.is_bottom i1)
    then v2
    else V.bottom
  in
  let v2' = V.add Base.null i2' p2' in
  let v2 = Cvalue.V.narrow v2 v2' in
  (* Compute the reduced value for v1 = res +/- size * v2. *)
  let i2 = V.find Base.null v2 in
  let factor = if pos then size else Z.neg size in
  let i1' = V.sub_untyped_pointwise ~factor res_value v2 in
  let factor = if pos then Z.neg size else size in
  let p1' = V.add_untyped ~factor res_value (Cvalue.V.inject_ival i2) in
  let v1 = V.add Base.null i1' p1' in
  v1, v2


(* v1 +/- v2 == res *)
let backward_add_ptr typ ~res_value ~v1 ~v2 pos =
  (* Remove non-null bases from v1 and v2 which don't appear in the result nor
     the other operand. *)
  let reduced = ref false in
  let remove_lonely_bases ~other:v' v =
    let test base =
      let b =
        Base.is_null base || V.may_reach base v' || V.may_reach base res_value
      in
      if not b then reduced := true;
      b
    in
    try V.filter_base test v
    with Abstract_interp.Error_Top -> v
  in
  let v1 = remove_lonely_bases ~other:v2 v1
  and v2 = remove_lonely_bases ~other:v1 v2 in
  let default = if !reduced then Some (v1, v2) else None in
  (* If the result is imprecise, or the size is zero or top, no more reduction
     is possible. *)
  match Bit_utils.osizeof_pointed typ with
  | `Top -> default
  | `Value size when Z.is_zero size || V.is_imprecise res_value -> default
  | `Value size ->
    match v1, v2 with
    | V.Map _, V.Map _ ->
      Some (unsafe_backward_add_ptr size ~res_value ~v1 ~v2 pos)
    | (V.Top _ as t), V.Map m
    | V.Map m, (V.Top _ as t) ->
      (* If the garbled mix contains some non-null base of the map,
         no further reduction. *)
      let intersects =
        V.M.fold
          (fun b _ acc -> acc || (not (Base.is_null b) && V.may_reach b t))
          m false
      in
      if intersects
      then default
      else Some (unsafe_backward_add_ptr size ~res_value ~v1 ~v2 pos)
    | V.Top _, V.Top _ -> default

let convert default = function
  | `Bottom -> V.bottom
  | `Value None -> default
  | `Value (Some v) -> v

(* does [v] fits in the integer type corresponding to [ik]? *)
let fits_in_ikind ik v =
  let size = Cil.bitsSizeOfInt ik in
  let signed = Cil.isSigned ik in
  let all_values = V.create_all_values ~size ~signed in
  V.is_included v all_values

(* Sound only when no wraparound can occur: either overflow alarms are enabled
   for [ik], or the unbounded product [V.mul v1 v2] fits in [ik]. *)
let backward_mult ik v1 v2 res_value =
  let signed = Cil.isSigned ik in
  let no_overflow =
    (signed && Kernel.SignedOverflow.get ())
    || (not signed && Kernel.UnsignedOverflow.get ())
    || fits_in_ikind ik (V.mul v1 v2)
  in
  if not no_overflow then
    None
  else
    match V.project_ival res_value with
    | exception V.Not_based_on_null -> None
    | ires when not (Ival.is_int ires) -> None
    | _ ->
      let v1' = V.backward_mult_int_left ~right:v2 ~result:res_value
      and v2' = V.backward_mult_int_left ~right:v1 ~result:res_value in
      match v1', v2' with
      | `Value None, `Value None -> None
      | _, _ ->
        Some (convert v1 v1', convert v2 v2')

let backward_shiftlt ~typ ~v1 ~v2 ~res =
  try
    let i1 = V.project_ival v1 in
    let i2 = V.project_ival v2 in
    let ires = V.project_ival res in
    if not (Ival.is_int i1 && Ival.is_int i2 && Ival.is_int ires) then None
    else
      let size = Cil.bitsSizeOf typ in
      let signed = Bit_utils.is_signed_int_enum_pointer typ in
      let no_ovf =
        (signed && Kernel.SignedOverflow.get ())
        || (not signed && Kernel.UnsignedOverflow.get ())
      in
      let max_shift = Z.of_int (size - 1) in
      let valid_s =
        Ival.narrow i2 (Ival.inject_range (Some Z.zero) (Some max_shift))
      in
      if Ival.is_bottom valid_s then Some (V.bottom, V.bottom)
      else
        let acc1, acc2 =
          Ival.fold_int
            (fun s (a1, a2) ->
               let s_int = Z.to_int s in
               let pow2s = Z.shift_left Z.one s_int in
               let ires_s =
                 Ival.narrow ires
                   (Ival.inject_interval ~min:None ~max:None ~rem:Z.zero ~modu:pow2s)
               in
               if Ival.is_bottom ires_s then a1, a2
               else
                 let i1_s =
                   if no_ovf then
                     Ival.narrow i1 (Ival.scale_div ~pos:true pow2s ires_s)
                   else if Ival.is_singleton_int ires_s then
                     let y = Ival.project_int ires_s in
                     let modu = Z.shift_left Z.one (size - s_int) in
                     let rem = Z.erem (Z.divexact y pow2s) modu in
                     Ival.narrow i1
                       (Ival.inject_interval ~min:None ~max:None ~rem ~modu)
                   else
                     match not signed, Ival.min_and_max i1 with
                     | true, (Some _, Some hi1)
                       when Z.lt hi1 (Z.shift_left Z.one (size - s_int)) ->
                       Ival.narrow i1 (Ival.scale_div ~pos:true pow2s ires_s)
                     | _ -> i1
                 in
                 if Ival.is_bottom i1_s then a1, a2
                 else Ival.join a1 i1_s, Ival.join a2 (Ival.inject_singleton s))
            valid_s (Ival.bottom, Ival.bottom)
        in
        Some (V.inject_ival acc1, V.inject_ival acc2)
  with V.Not_based_on_null -> None

let backward_band ~v1 ~v2 ~res typ =
  let size = Cil.bitsSizeOf typ in
  let signed = Bit_utils.is_signed_int_enum_pointer typ in
  (* Reduction of a when a & b = res. *)
  let backward_band_aux a b =
    (* For each bit, if a & _ = 1 then a = 1. [a1] is [a] with all such bits at 1
       (for the others, res = 0 and this bitwise_or has no effect on a). *)
    let a1 = V.bitwise_or res a in
    (* For each bit, if a & 1 = 0 then a = 0. [a2] is [a] with all such bits at 0
       (for the others, not (xor res b) = 1 and this bitwise_and has no effect
       on a). *)
    let a2 =
      V.bitwise_and a (V.bitwise_not ~size ~signed (V.bitwise_xor res b))
    in
    V.narrow a1 a2
  in
  backward_band_aux v1 v2, backward_band_aux v2 v1

let backward_bor ~v1 ~v2 ~res =
  (* Reduction of a when a | b = res. *)
  let backward_bor_aux a b =
    (* For each bit, if a | _ = 0 then a = 0. [a1] is [a] with all such bits at 0
       (for the others, res = 1 and this bitwise_and has no effect on a). *)
    let a1 = V.bitwise_and res a in
    (* For each bit, if a | 0 = 1 then a = 1. [a2] is [a] with all such bits at 1
       (for the others, xor res b = 0 and this bitwise_or has no effect on a). *)
    let a2 = V.bitwise_or (V.bitwise_xor res b) a in
    V.narrow a1 a2
  in
  backward_bor_aux v1 v2, backward_bor_aux v2 v1

let backward_land ~v1 ~v2 ~res =
  if V.is_zero res then
    match V.contains_zero v1, V.contains_zero v2 with
    | true, true -> None
    | false, false -> Some (V.bottom, V.bottom)
    | true, false -> Some (V.singleton_zero, v2)
    | false, true -> Some (v1, V.singleton_zero)
  else if V.contains_zero res then
    None
  else
    let v1' = V.(diff v1 singleton_zero)
    and v2' = V.(diff v2 singleton_zero) in
    if V.equal v1 v1' && V.equal v2 v2' then None else Some (v1', v2')

let backward_lor ~v1 ~v2 ~res =
  if V.is_zero res then
    if V.is_zero v1 && V.is_zero v2
    then None
    else Some (V.singleton_zero, V.singleton_zero)
  else if V.contains_zero res then
    None
  else
    match V.is_zero v1, V.is_zero v2 with
    | false, false -> None
    | true, true -> Some (V.bottom, V.bottom)
    | true, false -> Some (v1, V.diff v2 V.singleton_zero)
    | false, true -> Some (V.diff v1 V.singleton_zero, v2)

let has_float_null v =
  match v with
  | V.Top _ -> false
  | V.Map _ ->
    let null_iv, _ = V.split Base.null v in
    not (Ival.is_bottom null_iv)
    && not (Ival.is_int null_iv)
    && Ival.is_float null_iv

let ival_to_cv_bwd ~fprec (iv : Ival.t) =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  if Ival.is_bottom iv then CV.api_iv_bottom
  else if Ival.is_int iv then
    match Ival.project_small_set iv with
    | Some zs -> CV.ISet (List.sort_uniq Z.compare zs)
    | None ->
      let min, max, rem, modu = Ival.min_max_r_mod iv in
      CV.ITop { CV.min; max; rem; modu }
  else
    let fv =
      match Ival.min_and_max_float iv with
      | None, _ -> CV.FNaN
      | Some (lo, hi), has_nan ->
        CV.FItv (Fval.F.to_float lo, Fval.F.to_float hi, has_nan)
    in
    match fprec with
    | CV.Single -> CV.IFloat32 fv
    | CV.Double | CV.Long_Double | CV.Real -> CV.IFloat64 fv

let ival_of_cv_bwd iv =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  match iv with
  | CV.ISet [] -> Ival.bottom
  | CV.ISet zs ->
    List.fold_left
      (fun acc z -> Ival.join acc (Ival.inject_singleton z))
      Ival.bottom zs
  | CV.ITop t ->
    Ival.inject_interval ~min:t.CV.min ~max:t.CV.max ~rem:t.CV.rem ~modu:t.CV.modu
  | CV.IFloat32 fv | CV.IFloat64 fv ->
    let fval =
      match fv with
      | CV.FNaN -> Fval.nan
      | CV.FItv (lo, hi, has_nan) ->
        Fval.inject ~nan:has_nan Fval.Real (Fval.F.of_float lo) (Fval.F.of_float hi)
    in
    Ival.inject_float fval

let register_base_bwd table b =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  if Base.is_null b then (CV.base_null, table)
  else
    match List.find_opt (fun (b', _) -> Base.equal b b') table with
    | Some (_, id) -> (id, table)
    | None ->
      let id = Z.of_int (List.length table + 1) in
      (id, (b, id) :: table)

let cval_of_fc_bwd ~fprec table v =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  match v with
  | V.Top (Base.SetLattice.Top, _) -> (CV.CVTop (CV.BSTop, Z.zero), table)
  | V.Top (Base.SetLattice.Set s, _) ->
    let ids, table =
      Base.Hptset.fold
        (fun b (acc, tbl) ->
           let id, tbl = register_base_bwd tbl b in
           if Z.gt id Z.zero then (id :: acc, tbl) else (acc, tbl))
        s ([], table)
    in
    (CV.CVTop (CV.BSFin (List.sort_uniq Z.compare ids), Z.zero), table)
  | V.Map m ->
    let entries, table =
      V.M.fold
        (fun b iv (acc, tbl) ->
           if Ival.is_bottom iv then (acc, tbl)
           else
             let id, tbl = register_base_bwd tbl b in
             ((id, ival_to_cv_bwd ~fprec iv) :: acc, tbl))
        m ([], table)
    in
    let sorted = List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) entries in
    (CV.CVMap sorted, table)

let cval_to_fc_bwd table cv =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  let base_of_id id =
    if Z.equal id CV.base_null then Some Base.null
    else
      match List.find_opt (fun (_, id') -> Z.equal id id') table with
      | Some (b, _) -> Some b
      | None -> None
  in
  match cv with
  | CV.CVTop (CV.BSTop, _) -> V.top
  | CV.CVTop (CV.BSFin [], _) -> V.top_int
  | CV.CVTop (CV.BSFin ids, _) ->
    let acc =
      List.fold_left
        (fun acc id ->
           match base_of_id id with
           | Some b -> V.join acc (V.inject b Ival.zero)
           | None -> V.top)
        V.bottom ids
    in
    V.topify Origin.Arith acc
  | CV.CVMap entries ->
    List.fold_left
      (fun acc (id, iv) ->
         match base_of_id id with
         | Some b -> V.join acc (V.inject b (ival_of_cv_bwd iv))
         | None -> V.top)
      V.bottom entries

let binop_to_cv_bwd =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  function
  | Eva_ast.PlusA -> Some CV.BPlusA
  | MinusA -> Some CV.BMinusA
  | Mult -> Some CV.BMult
  | Div -> Some CV.BDiv
  | Mod -> Some CV.BMod
  | Shiftlt -> Some CV.BShiftlt
  | Shiftrt -> Some CV.BShiftrt
  | BAnd -> Some CV.BBAnd
  | BOr -> Some CV.BBOr
  | BXor -> Some CV.BBXor
  | Lt -> Some CV.BLt
  | Gt -> Some CV.BGt
  | Le -> Some CV.BLe
  | Ge -> Some CV.BGe
  | Eq -> Some CV.BEq
  | Ne -> Some CV.BNe
  | PlusPI | MinusPI | MinusPP | LAnd | LOr -> None

let ctype_of_typ_bwd t =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  match Ast_types.C.unroll_node t with
  | TInt ik | TEnum { ekind = ik; _ } ->
    CV.CTInt { CV.ik_size = Z.of_int (Cil.bitsSizeOfInt ik);
               ik_signed = Cil.isSigned ik }
  | TFloat (FFloat | FFloat32) -> CV.CTFloat CV.Single
  | TFloat (FDouble | FFloat64 | FLongDouble) -> CV.CTFloat CV.Double
  | TPtr _ ->
    let ik = Machine.uintptr_kind () in
    CV.CTPtr (Z.of_int (Cil.bitsSizeOfInt ik))
  | _ ->
    CV.CTInt { CV.ik_size = Z.of_int 32; ik_signed = true }

(* Cvalue_core (cvalue_backward.ml:351): delegate backward float addition and
   subtraction (Single), type-punned Ival.Float, and disjoint-from-{0;1}
   backward_binop cases to verified api_backward_binop. Returns [None] on
   contradiction/bottom and [Some (v1', v2')] on reduced operands. *)
let backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value =
  let module CV = Frama_c_verified_cores.Cvalue_core_rocq in
  match binop_to_cv_bwd binop with
  | None -> assert false
  | Some cv_op ->
    let cv_ty =
      match binop with
      | Eva_ast.Eq | Ne | Le | Lt | Ge | Gt -> ctype_of_typ_bwd typ_e1
      | _ -> ctype_of_typ_bwd typ_res
    in
    let fprec = match cv_ty with CV.CTFloat p -> p | _ -> CV.Double in
    let cv1, tbl = cval_of_fc_bwd ~fprec [] v1 in
    let cv2, tbl = cval_of_fc_bwd ~fprec tbl v2 in
    let cvr, tbl = cval_of_fc_bwd ~fprec tbl res_value in
    match CV.api_backward_binop cv_op cv_ty cv1 cv2 cvr with
    | None -> None
    | Some (r1, r2) -> Some (cval_to_fc_bwd tbl r1, cval_to_fc_bwd tbl r2)

let or_bottom_pair = function
  | None -> Some (V.bottom, V.bottom)
  | Some pair -> Some pair

let is_float_only_null v =
  match V.project_ival v with
  | exception V.Not_based_on_null -> false
  | iv -> not (Ival.is_bottom iv) && Ival.is_float iv

let backward_binop ~typ_res ~res_value ~typ_e1 v1 binop v2 =
  let typ = Ast_types.C.unroll typ_res in
  match binop, typ.tnode with
  | Eva_ast.PlusA, TInt _ ->
    if has_float_null res_value || has_float_null v1 || has_float_null v2 then
      or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    else
      backward_add_int typ ~res_value ~v1 ~v2 true
  | MinusA, TInt _ ->
    if has_float_null res_value || has_float_null v1 || has_float_null v2 then
      or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    else
      backward_add_int typ ~res_value ~v1 ~v2 false

  | PlusA, TFloat fk ->
    begin match Fval.kind fk with
    | Fval.Single
      when is_float_only_null v1 && is_float_only_null v2 && is_float_only_null res_value ->
      or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    | k -> backward_add_float k ~res_value ~v1 ~v2 `Add
    end
  | MinusA, TFloat fk ->
    begin match Fval.kind fk with
    | Fval.Single
      when is_float_only_null v1 && is_float_only_null v2 && is_float_only_null res_value ->
      or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    | k -> backward_add_float k ~res_value ~v1 ~v2 `Sub
    end

  | PlusPI, TPtr _ -> backward_add_ptr typ ~res_value ~v1 ~v2 true
  | MinusPI, TPtr _ -> backward_add_ptr typ ~res_value ~v1 ~v2 false

  | MinusPP, TInt _ ->
    let forward_binop = Cvalue_forward.forward_binop_int ~typ:typ_e1 in
    let v1 = forward_binop v2 PlusPI res_value
    and v2 = forward_binop v1 MinusPI res_value in
    Some (v1, v2)

  (* comparison operators *)
  | (Eq | Ne | Le | Lt | Ge | Gt), _ -> begin
      let rel = Eva_ast.conv_relation binop in
      match V.is_included V.singleton_zero res_value,
            V.is_included V.singleton_one  res_value with
      | true, true  ->
        (* comparison evaluates to {0;1}, cannot reduce *)
        None
      | false, true ->
        (* comparison relation holds *)
        backward_relation (Ast_types.C.unroll typ_e1) ~positive:true rel v1 v2
      | true, false ->
        (* comparison relation does not hold *)
        backward_relation (Ast_types.C.unroll typ_e1) ~positive:false rel v1 v2
      | false, false ->
        or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    end

  | (Shiftrt | Shiftlt), TFloat _ -> None
  | Shiftlt, TInt _ -> backward_shiftlt ~typ ~v1 ~v2 ~res:res_value
  | Shiftrt, _
  | Shiftlt, _ -> None

  | Mod, TInt _ ->
    if has_float_null res_value || has_float_null v1 || has_float_null v2 then
      or_bottom_pair (backward_binop_via_core ~typ_e1 ~typ_res v1 binop v2 res_value)
    else
      (* the following equality only holds when v1 does not change sign, which
         is why we split its range: v1 == (v1 / v2) * v2 + res *)
      let v1' v1 res =
        V.add_untyped ~factor:Z.one res (V.mul (V.div v1 v2) v2)
      in
      let v1_pos =  V.backward_comp_int_left Rge v1 V.singleton_zero in
      let res_pos = V.backward_comp_int_left Rge res_value V.singleton_zero in
      let v1'_pos = v1' v1_pos res_pos in
      let v1_neg =  V.backward_comp_int_left Rle v1 V.singleton_zero in
      let res_neg = V.backward_comp_int_left Rle res_value V.singleton_zero in
      let v1'_neg = v1' v1_neg res_neg in
      let v1' = V.join v1'_pos v1'_neg in
      (* v2 *)
      let v2' =
        if V.intersects v1 res_value then
          (* v1 % v2 == v1 => always true for v2 farthest from 0 than v1 *)
          v2
        else
          (* v2 = (v1 - res) / (v1 / v2) *)
          V.div
            (V.add_untyped ~factor:Z.minus_one v1 res_value)
            (V.div  v1 v2)
      in
      Some (v1', v2')

  | Mult, TInt ik -> backward_mult ik v1 v2 res_value

  | BAnd, TInt _ -> Some (backward_band ~v1 ~v2 ~res:res_value typ)

  | BOr, TInt _ -> Some (backward_bor ~v1 ~v2 ~res:res_value)

  | LAnd, TInt _ -> backward_land ~v1 ~v2 ~res:res_value
  | LOr, TInt _ -> backward_lor ~v1 ~v2 ~res:res_value

  | _, _ -> None

let backward_unop ~typ_arg op ~arg:_ ~res =
  match op with
  | Eva_ast.LNot -> None (* handled by the generic mechanism *)
  | BNot -> None (* No real idea of what should be done *)
  | Neg ->
    try
      let v = V.project_ival res in
      if Ast_types.C.is_integral typ_arg then
        let v = V.inject_ival (Ival.neg_int v) in
        Some (Cvalue_forward.reinterpret typ_arg v)
      else begin
        assert (Ast_types.C.is_float typ_arg);
        let f = Ival.project_float v in
        Some (V.inject_ival (Ival.inject_float (Fval.neg f)))
      end
    with V.Not_based_on_null -> None

(* ikind of an (unrolled) integer type *)
let ikind t =
  match t.tnode with
  | TInt ik | TEnum {ekind = ik} -> ik
  | TPtr _ -> Machine.uintptr_kind ()
  | _ -> assert false

let downcast_enabled ~ik_src ~ik_dst =
  if Cil.isSigned ik_dst
  then
    Kernel.SignedDowncast.get () ||
    (* In this case, -eva-warn-signed-converted-downcast behaves exactly
       as -warn-signed-downcast *)
    (Cil.isSigned ik_src && Parameters.WarnSignedConvertedDowncast.get ())
  else Kernel.UnsignedDowncast.get ()

(* see .mli *)
let backward_cast ~src_typ ~dst_typ ~src_val ~dst_val =
  (*  Kernel.result "%a %a %a %a" Printer.pp_typ src_typ Printer.pp_typ dst_typ
      V.pretty src_val V.pretty dst_val; *)
  match dst_typ.tnode, src_typ.tnode with
  | (TInt _  | TEnum _ | TPtr _), (TInt _  | TEnum _ | TPtr _) ->
    let ik_dst = ikind dst_typ in
    let ik_src = ikind src_typ in
    if Cil.intTypeIncluded ik_src ik_dst (*the cast is statically the identity*)
    || downcast_enabled ~ik_src ~ik_dst (* the cast may not be the identity, but
                                           the alarms on downcasts ensure that [src_val] must fit in [dst_typ] *)
    || fits_in_ikind ik_dst src_val (* the cast is dynamically the identity*)
    then
      (* in each case, the cast to [dst_typ] is the identity on [src_val]*)
      Some dst_val
    else None

  | TFloat fk_dst, TFloat fk_src -> begin
      let dst = Fval.kind fk_dst in
      let src = Fval.kind fk_src in
      match V.project_float dst_val with
      | exception V.Not_based_on_null -> None
      | dst_fval ->
        match Fval.backward_cast ~src ~dst dst_fval with
        | `Bottom -> Some V.bottom
        | `Value fval -> Some (V.inject_float fval)
    end

  | TInt _, TFloat fkind ->
    let single_precision = fkind = FFloat in
    V.cast_float_to_int_inverse ~single_precision dst_val

  | TFloat fkind, TInt _ ->
    let single_precision = fkind = FFloat in
    V.cast_int_to_float_inverse ~single_precision dst_val

  | _ -> None
