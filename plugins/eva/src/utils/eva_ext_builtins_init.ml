(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module BM = Frama_c_verified_eva_ext_cores.Builtins_mem_core_rocq
module IS = Frama_c_verified_eva_ext_cores.Init_scoping_core_rocq

(* -------------------------------------------------------------------------- *)
(* Shared conversions for BuiltinsMem_core                                    *)
(* -------------------------------------------------------------------------- *)

let ival_in_of_ival (iv : Ival.t) : BM.ival_in =
  if Ival.is_bottom iv then BM.IBot
  else
    try
      let lo, hi, rem, modu = Ival.min_max_r_mod iv in
      let modu = if Z.gt modu Z.zero then modu else Z.one in
      let rem = Z.erem rem modu in
      BM.IRange (lo, hi, rem, modu)
    with Abstract_interp.Error_Top ->
      BM.IRange (None, None, Z.zero, Z.one)

let ival_of_ival_in = function
  | BM.IBot -> Ival.bottom
  | BM.IRange (lo, hi, rem, modu) ->
    let modu = if Z.gt modu Z.zero then modu else Z.one in
    let rem = Z.erem rem modu in
    Ival.inject_interval ~min:lo ~max:hi ~rem ~modu

let id_of_base b =
  if Base.is_null b then BM.base_null0
  else Z.of_int (Base.id b)

let addr_bytes_of_v (v : Cvalue.V.t) : BM.addr_bytes * (Z.t, Base.t) Hashtbl.t =
  let tbl = Hashtbl.create 8 in
  Hashtbl.replace tbl BM.base_null0 Base.null;
  match v with
  | Cvalue.V.Top (Base.SetLattice.Top, _) ->
    BM.ABTop (BM.BSTop, Z.zero), tbl
  | Cvalue.V.Top (Base.SetLattice.Set s, _) ->
    let ids =
      Base.Hptset.fold
        (fun b acc ->
           let bid = id_of_base b in
           Hashtbl.replace tbl bid b;
           bid :: acc)
        s []
    in
    BM.ABTop (BM.BSFin ids, Z.zero), tbl
  | Cvalue.V.Map m ->
    let pairs =
      Cvalue.V.M.fold
        (fun b iv acc ->
           let bid = id_of_base b in
           Hashtbl.replace tbl bid b;
           (bid, ival_in_of_ival iv) :: acc)
        m []
    in
    BM.ABMap pairs, tbl

let v_of_addr_bytes tbl = function
  | BM.ABTop (BM.BSTop, _) -> Cvalue.V.top
  | BM.ABTop (BM.BSFin ids, _) ->
    let s =
      List.fold_left
        (fun acc bid ->
           match Hashtbl.find_opt tbl bid with
           | Some b -> Base.Hptset.add b acc
           | None -> acc)
        Base.Hptset.empty ids
    in
    Cvalue.V.inject_top_origin Origin.unknown s
  | BM.ABMap pairs ->
    List.fold_left
      (fun acc (bid, iv_in) ->
         match Hashtbl.find_opt tbl bid with
         | Some b -> Cvalue.V.join acc (Cvalue.V.inject b (ival_of_ival_in iv_in))
         | None -> acc)
      Cvalue.V.bottom pairs

(* -------------------------------------------------------------------------- *)
(* BuiltinsMem_core hooks (#50 - #54, #56)                                    *)
(* -------------------------------------------------------------------------- *)

let is_base_aligned ptr align_val =
  let ab_ptr, tbl = addr_bytes_of_v ptr in
  let ab_align, _ = addr_bytes_of_v align_val in
  let alignof bid =
    match Hashtbl.find_opt tbl bid with
    | Some b -> Z.of_int (Base.alignof b)
    | None -> Z.one
  in
  let res = BM.api_builtin_is_base_aligned alignof ab_ptr ab_align in
  let res_tbl = Hashtbl.create 2 in
  Hashtbl.replace res_tbl BM.base_null0 Base.null;
  v_of_addr_bytes res_tbl res

let read_exact_char ~offset ~from =
  let off_in = ival_in_of_ival offset in
  let from_in = ival_in_of_ival from in
  let off_res, len_res = BM.api_read_exact_char off_in from_in in
  let offset' = Ival.narrow offset (ival_of_ival_in off_res) in
  let length' = ival_of_ival_in len_res in
  offset', length'

let return_pointer_join_null ~zero ~has_null cvalue =
  let null_iv_bits =
    try Ival.scale (Z.of_int 8) (Cvalue.V.find Base.null cvalue)
    with Not_found -> Ival.bottom
  in
  let sr =
    { BM.sr_null = has_null;
      sr_offset = ival_in_of_ival null_iv_bits;
      sr_length = BM.IBot;
      sr_alarm = false }
  in
  let res = BM.api_return_pointer zero [ BM.base_null0, sr ] in
  let tbl = Hashtbl.create 2 in
  Hashtbl.replace tbl BM.base_null0 Base.null;
  let null_v = v_of_addr_bytes tbl res in
  Cvalue.V.join cvalue null_v

let return_top ~length str =
  let ab, tbl = addr_bytes_of_v str in
  let res = BM.api_return_top length ab in
  v_of_addr_bytes tbl res

let vla_free_is_strong ~is_dyn arg =
  let ab, tbl = addr_bytes_of_v arg in
  let dyn_list =
    Hashtbl.fold
      (fun bid b acc ->
         if is_dyn b then
           let meta =
             { BM.am_region = BM.AR_VLA;
               am_weak = Base.is_weak b;
               am_min_alloc = Z.zero;
               am_max_alloc = Z.zero;
               am_stack_id = Z.zero }
           in
           (bid, meta) :: acc
         else acc)
      tbl []
  in
  let default_env _ =
    { BM.bi_kind = BM.BKGlobal;
      bi_validity = BM.VInvalid;
      bi_read_only = false }
  in
  let he =
    { BM.he_base = default_env;
      he_dyn = dyn_list;
      he_next_base = Z.of_int 1000000;
      he_weakest_malloc = None;
      he_weakest_vla = None;
      he_weakest_alloca = None;
      he_max_byte_size = Bit_utils.max_byte_size ();
      he_mlevel = Z.zero;
      he_alloc_returns_null = false;
      he_alignof = (fun _ -> Z.one) }
  in
  let rf = BM.api_resolve_bases_to_free he ab in
  let card = try Z.to_int rf.BM.rf_card with Z.Overflow -> 2 in
  card, Z.leq rf.BM.rf_card Z.one

let zero_to_max_bytes max_byte_size =
  ival_of_ival_in (BM.api_zero_to_max_bytes max_byte_size)

let decode_alloc_size_ok = function
  | BM.FT_True -> Alarmset.True
  | BM.FT_False -> Alarmset.False
  | BM.FT_Unknown -> Alarmset.Unknown

let alloc_size_ok max_byte_size intended_size =
  let ab, _ = addr_bytes_of_v intended_size in
  decode_alloc_size_ok (BM.api_alloc_size_ok max_byte_size ab)

(* -------------------------------------------------------------------------- *)
(* InitScoping_core hooks (#62 - #67)                                         *)
(* -------------------------------------------------------------------------- *)

let rec c_type_of_cil_typ ?(depth = 0) (typ : Cil_types.typ) : IS.c_type =
  if depth > 16 then IS.CTScalar (Z.one, false)
  else
    let is_const = Ast_types.C.has_qualifier "const" typ in
    let is_vol = Ast_types.C.has_qualifier "volatile" typ in
    let wrap inner =
      if is_const || is_vol then IS.CTQual (is_const, is_vol, inner) else inner
    in
    let t = Ast_types.C.unroll typ in
    let byte_sz t' =
      try Z.of_int (max 1 (Cil.bytesSizeOf t'))
      with Cil.SizeOfError _ -> Z.one
    in
    match t.Cil_types.tnode with
    | Cil_types.TInt ik ->
      wrap (IS.CTScalar (byte_sz t, Cil.isSigned ik))
    | Cil_types.TEnum ei ->
      wrap (IS.CTScalar (byte_sz t, Cil.isSigned ei.Cil_types.ekind))
    | Cil_types.TFloat _ ->
      wrap (IS.CTFloat (byte_sz t))
    | Cil_types.TPtr _ ->
      wrap IS.CTVoidPtr
    | Cil_types.TArray (elem, len_opt) ->
      let count =
        match len_opt with
        | Some e ->
          (match Cil.constFoldToInt e with
           | Some z when Z.gt z Z.zero -> Z.min z (Z.of_int 64)
           | _ -> Z.one)
        | None -> Z.one
      in
      wrap (IS.CTArray (c_type_of_cil_typ ~depth:(depth + 1) elem, count))
    | Cil_types.TComp ci ->
      let total = byte_sz t in
      let fields = Option.value ~default:[] ci.Cil_types.cfields in
      if ci.Cil_types.cstruct then
        let rec build_fields off = function
          | [] -> IS.CFNil
          | fi :: tl ->
            let fsz = byte_sz fi.Cil_types.ftype in
            let ft = c_type_of_cil_typ ~depth:(depth + 1) fi.Cil_types.ftype in
            IS.CFCons (off, fsz, Z.zero, false, ft, build_fields (Z.add off fsz) tl)
        in
        wrap (IS.CTStruct (total, build_fields Z.zero fields))
      else
        let rec build_members = function
          | [] -> IS.CMNil
          | fi :: tl ->
            let fsz = byte_sz fi.Cil_types.ftype in
            let ft = c_type_of_cil_typ ~depth:(depth + 1) fi.Cil_types.ftype in
            IS.CMCons (fsz, ft, build_members tl)
        in
        wrap (IS.CTUnion (total, build_members fields))
    | _ -> wrap (IS.CTScalar (Z.one, false))

let rec cil_type_contains_union ?(depth = 0) (typ : Cil_types.typ) =
  if depth > 16 then false
  else
    match (Ast_types.C.unroll typ).Cil_types.tnode with
    | Cil_types.TComp ci when not ci.Cil_types.cstruct -> true
    | Cil_types.TComp ci ->
      let fields = Option.value ~default:[] ci.Cil_types.cfields in
      List.exists (fun fi -> cil_type_contains_union ~depth:(depth + 1) fi.Cil_types.ftype) fields
    | Cil_types.TArray (elem, _) -> cil_type_contains_union ~depth:(depth + 1) elem
    | _ -> false

let type_has_volatile_union typ =
  if not (cil_type_contains_union typ) then false
  else
    let ct = c_type_of_cil_typ typ in
    IS.c_type_has_volatile ct

let union_const_init_allowed typ =
  let ct = c_type_of_cil_typ typ in
  let sz =
    try Z.of_int (max 1 (Cil.bytesSizeOf typ))
    with Cil.SizeOfError _ -> Z.one
  in
  let gd =
    { IS.gd_base = Z.one;
      gd_size = sz;
      gd_type = ct;
      gd_readonly = Ast_types.C.has_qualifier "const" typ;
      gd_volatile = Ast_types.C.has_qualifier "volatile" typ;
      gd_extern = false;
      gd_fc_mutable = false;
      gd_init = Some (IS.CIInt (Z.of_int 42, sz));
      gd_has_explicit_init = true }
  in
  let st = IS.api_lib_entry_global IS.api_default_cfg gd IS.api_empty_state in
  not (IS.api_cell_is_top_byte (IS.api_read_raw st Z.one Z.zero))

let lib_entry_strinit_is_mutable ~typ ~fc_mutable =
  let ct = c_type_of_cil_typ typ in
  let sz =
    try Z.of_int (max 1 (Cil.bytesSizeOf typ))
    with Cil.SizeOfError _ -> Z.one
  in
  let gd =
    { IS.gd_base = Z.one;
      gd_size = sz;
      gd_type = ct;
      gd_readonly = Ast_types.C.has_qualifier "const" typ;
      gd_volatile = Ast_types.C.has_qualifier "volatile" typ;
      gd_extern = false;
      gd_fc_mutable = fc_mutable;
      gd_init = Some (IS.CIString ([ Z.of_int 97 ], sz));
      gd_has_explicit_init = true }
  in
  let st = IS.api_lib_entry_global IS.api_default_cfg gd IS.api_empty_state in
  IS.api_cell_is_top_byte (IS.api_read_raw st Z.one Z.zero)

let decode_lib_entry_fval kind allows_nan allows_inf =
  if allows_nan && allows_inf then Fval.top
  else if allows_inf then
    Fval.inject ~nan:false kind (Fval.F.of_float neg_infinity) (Fval.F.of_float infinity)
  else
    Fval.top_finite kind

let lib_entry_float kind special_float_str =
  let mode =
    match special_float_str with
    | "none" -> IS.SFAll
    | "nan" -> IS.SFNoNan
    | _ -> IS.SFFinite
  in
  let fv =
    match kind with
    | Float_sig.Single -> IS.api_lib_entry_float32 mode
    | Float_sig.Double | Float_sig.Long_Double | Float_sig.Real ->
      IS.api_lib_entry_float64 mode
  in
  let allows_nan = IS.api_float64_allows_nan fv in
  let allows_inf = IS.api_float64_allows_inf fv in
  decode_lib_entry_fval kind allows_nan allows_inf

let base_set_mem_via_core bs bid =
  IS.bs_mem_b bid bs

let collect_bases_in_set tbl bs' =
  let result =
    Hashtbl.fold
      (fun bid b acc ->
         if base_set_mem_via_core bs' bid then Base.Hptset.add b acc else acc)
      tbl Base.Hptset.empty
  in
  Base.SetLattice.inject result

let subst_clob_ids_via_core subst_pairs clob_ids =
  IS.subst_base_set subst_pairs (IS.api_bs_of_list clob_ids)

let revert_clob_bases substitution clob =
  match clob with
  | Base.SetLattice.Top -> Base.SetLattice.top
  | Base.SetLattice.Set s ->
    if Base.Hptset.is_empty s || substitution = [] then clob
    else
      let tbl = Hashtbl.create 16 in
      let subst_pairs =
        List.map
          (fun (src_vi, dst_vi) ->
             let src_b = Base.of_varinfo src_vi in
             let dst_b = Base.of_varinfo dst_vi in
             let src_id = Z.of_int (Base.id src_b) in
             let dst_id = Z.of_int (Base.id dst_b) in
             Hashtbl.replace tbl src_id src_b;
             Hashtbl.replace tbl dst_id dst_b;
             src_id, dst_id)
          substitution
      in
      let clob_ids =
        Base.Hptset.fold
          (fun b acc ->
             let bid = Z.of_int (Base.id b) in
             Hashtbl.replace tbl bid b;
             bid :: acc)
          s []
      in
      collect_bases_in_set tbl (subst_clob_ids_via_core subst_pairs clob_ids)

let init_clob_global_step b (ids, st) =
  let bid = Z.of_int (Base.id b) in
  let gd =
    { IS.gd_base = bid;
      gd_size = Z.one;
      gd_type = IS.CTScalar (Z.one, false);
      gd_readonly = Base.is_read_only b;
      gd_volatile = false;
      gd_extern = false;
      gd_fc_mutable = false;
      gd_init = None;
      gd_has_explicit_init = false }
  in
  bid :: ids, IS.api_init_global IS.api_default_cfg gd st

let memset_clob_state_via_core dst_ids st0 =
  let locals, st_loc = IS.api_enter_block IS.api_default_cfg [ Z.one ] st0 in
  let local_ids = List.map fst locals in
  let cell = IS.api_cell_garbled (IS.api_bs_of_list local_ids) in
  IS.api_memset_bytes (IS.api_bs_of_list dst_ids) Z.zero Z.one cell true st_loc

let is_base_clobbered_via_core st1 b =
  IS.api_is_clobbered st1 (Z.of_int (Base.id b))

let memset_clobbered dst v =
  if not (Cvalue.V.contains_addresses_of_any_locals v) then
    Base.SetLattice.bottom
  else
    match Addresses.Bits.get_bases dst with
    | Base.SetLattice.Top -> Base.SetLattice.top
    | Base.SetLattice.Set dst_bases ->
      if Base.Hptset.is_empty dst_bases then Base.SetLattice.bottom
      else
        let dst_ids, st0 =
          Base.Hptset.fold init_clob_global_step dst_bases ([], IS.api_empty_state)
        in
        let st1 = memset_clob_state_via_core dst_ids st0 in
        let clob =
          Base.Hptset.fold
            (fun b acc ->
               if is_base_clobbered_via_core st1 b then
                 Base.Hptset.add b acc
               else acc)
            dst_bases Base.Hptset.empty
        in
        Base.SetLattice.inject clob
