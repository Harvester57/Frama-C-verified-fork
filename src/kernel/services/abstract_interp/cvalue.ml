(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Abstract_interp
open Cil_types

module CardinalEstimate = struct
  (* We store the estimation as the log10 of the actual number. This is
     necessary because the number of states gets huge.
     None denotes a cardinal of 0. *)
  type t = float option

  let zero = None
  let one = Some 0.0
  let of_integer x = Some(log10 (Z.to_float x))
  let infinite = Some(infinity)
  let mul a b = match (a,b) with
    | None, _ | _, None -> None
    | Some(a), Some(b) -> Some(a +. b);;
  let power a b = match a with
    | None -> None
    | a when Z.is_one b -> a
    | Some(a) -> Some( a *. (Z.to_float b))

  let pretty fmt a = match a with
    | None -> Format.fprintf fmt "0"
    | Some(a) ->
      let value = 10.0 ** a in
      if value < 10000.0
      then Format.fprintf fmt "%.0f" value
      else if (classify_float value) = FP_infinite
      then Format.fprintf fmt "10^%.2f" a
      else Format.fprintf fmt "10^%.2f (%.3g)" a value

  let pretty_long_log10 fmt a = match a with
    | None -> Format.fprintf fmt "-inf"
    | Some(a) -> Format.fprintf fmt "%.0f" a

end


module V = struct

  include Addresses.Bytes

  (* Verified Cvalue_core_rocq bridge (Layer 16 kernel_v11). *)
  module CV_v = struct
    module CV = Frama_c_verified_cores.Cvalue_core_rocq

    let z8 = Z.of_int 8
    let sc () =
      let n = Int_set.get_small_cardinal () in
      if n = 8 then z8 else Z.max Z.one (Z.of_int n)

    let empty_cv_map = CV.CVMap []
    let top_witness = CV.CVTop (CV.BSTop, Z.one)
    let nonnull_witness = CV.CVMap [ (Z.one, CV.ISet [ Z.zero ]) ]
    let multi_witness =
      CV.CVMap [ (Z.one, CV.ISet []); (Z.of_int 2, CV.ISet []) ]

    let to_cv_fval (f : Fval.t) : CV.fval =
      match Fval.min_and_max f with
      | None, _ -> CV.FNaN
      | Some (b, e), nan -> CV.FItv (Fval.F.to_float b, Fval.F.to_float e, nan)

    let of_cv_fval (prec : Fval.kind) (cf : CV.fval) : Fval.t =
      match cf with
      | CV.FNaN -> Fval.nan
      | CV.FItv (b, e, nan) ->
        Fval.inject ~nan prec (Fval.F.of_float b) (Fval.F.of_float e)

    let to_cv_ival ?(single = false) (iv : Ival.t) : CV.ival =
      if Ival.is_bottom iv then CV.ISet []
      else
        match Ival.project_int_val iv with
        | Some i ->
          (match Int_val.project_small_set i with
           | Some l -> CV.ISet l
           | None ->
             let min, max, rem, modu = Int_val.min_max_rem_modu i in
             CV.ITop { CV.min; max; rem; modu })
        | None ->
          let cf = to_cv_fval (Ival.project_float iv) in
          if single then CV.IFloat32 cf else CV.IFloat64 cf

    let of_cv_ival ?(fkind = Fval.Double) (cv : CV.ival) : Ival.t =
      match cv with
      | CV.ISet [] -> Ival.bottom
      | CV.ISet [ x ] -> Ival.inject_singleton x
      | CV.ISet (hd :: tl) ->
        List.fold_left
          (fun acc x -> Ival.join acc (Ival.inject_singleton x))
          (Ival.inject_singleton hd) tl
      | CV.ITop t ->
        Ival.inject_interval ~min:t.CV.min ~max:t.CV.max
          ~rem:t.CV.rem ~modu:t.CV.modu
      | CV.IFloat32 fv -> Ival.inject_float (of_cv_fval Fval.Single fv)
      | CV.IFloat64 fv -> Ival.inject_float (of_cv_fval fkind fv)

    let crel_of : Cil_types.relation -> CV.crel = function
      | Cil_types.Rlt -> CV.CLt
      | Cil_types.Rle -> CV.CLe
      | Cil_types.Rgt -> CV.CGt
      | Cil_types.Rge -> CV.CGe
      | Cil_types.Req -> CV.CEq
      | Cil_types.Rneq -> CV.CNe

    let ctruth_of_cv = function
      | CV.CTTrue -> True
      | CV.CTFalse -> False
      | CV.CTUnknown -> Unknown

    let ctruth_to_cv = function
      | True -> CV.CTTrue
      | False -> CV.CTFalse
      | Unknown -> CV.CTUnknown

    let record_base (bases : (Z.t * Base.t) list ref) (id : Z.t) (b : Base.t) =
      if not (Base.is_null b) then
        bases := (id, b) :: !bases

    let lookup_base (bases : (Z.t * Base.t) list) (id : Z.t) : Base.t =
      if Z.is_zero id then Base.null
      else
        let rec find = function
          | [] -> Base.null
          | (k, b) :: tl -> if Z.equal k id then b else find tl
        in
        find bases

    let to_cv_ro ?(single = false) (v : t) : CV.cval =
      match v with
      | Top (Base.SetLattice.Top, _) -> top_witness
      | Top (Base.SetLattice.Set bs, _) ->
        let ids =
          Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) bs []
        in
        CV.CVTop (CV.BSFin (List.sort_uniq Z.compare ids), Z.one)
      | Map m ->
        if equal bottom v then empty_cv_map
        else
          try
            let k, iv = find_lonely_key v in
            CV.CVMap [ (Z.of_int (Base.id k), to_cv_ival ~single iv) ]
          with Not_found ->
            let entries =
              M.fold
                (fun b iv acc ->
                   (Z.of_int (Base.id b), to_cv_ival ~single iv) :: acc)
                m []
            in
            (match entries with
             | [] | [ _ ] -> CV.CVMap entries
             | _ ->
               CV.CVMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries))

    (* O(1) structural projection for predicates that only inspect top/empty/
       single-null-key vs multi-or-pointer-key (is_isotropic, is_bottom,
       is_arithmetic, contains_non_zero). *)
    let to_cv_shape (v : t) : CV.cval =
      match v with
      | Top _ -> top_witness
      | Map _ ->
        if equal bottom v then empty_cv_map
        else
          try
            let k, iv = find_lonely_key v in
            if Base.is_null k then CV.CVMap [ (Z.zero, to_cv_ival iv) ]
            else nonnull_witness
          with Not_found ->
            multi_witness

    let to_cv_track ?(single = false) (bases : (Z.t * Base.t) list ref)
        (orig_tag : Z.t) (v : t) : CV.cval * Origin.t option =
      match v with
      | Top (Base.SetLattice.Top, o) ->
        CV.CVTop (CV.BSTop, orig_tag), Some o
      | Top (Base.SetLattice.Set bs, o) ->
        let ids =
          Base.Hptset.fold
            (fun b acc ->
               let id = Z.of_int (Base.id b) in
               record_base bases id b;
               id :: acc)
            bs []
        in
        CV.CVTop (CV.BSFin (List.sort_uniq Z.compare ids), orig_tag), Some o
      | Map m ->
        if equal bottom v then CV.CVMap [], None
        else
          try
            let k, iv = find_lonely_key v in
            let id = Z.of_int (Base.id k) in
            record_base bases id k;
            CV.CVMap [ (id, to_cv_ival ~single iv) ], None
          with Not_found ->
            let entries =
              M.fold
                (fun b iv acc ->
                   let id = Z.of_int (Base.id b) in
                   record_base bases id b;
                   (id, to_cv_ival ~single iv) :: acc)
                m []
            in
            (match entries with
             | [] | [ _ ] -> CV.CVMap entries, None
             | _ ->
               CV.CVMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries), None)

    let resolve_origin ~(fallback : Origin.kind) ~orig1 ~orig2 (o_tag : Z.t) : Origin.t =
      if Z.equal o_tag Z.one then
        match orig1 with Some o -> o | None -> Origin.current fallback
      else if Z.equal o_tag (Z.of_int 2) then
        match orig2 with Some o -> o | None -> Origin.current fallback
      else
        match orig1, orig2 with
        | Some o1, Some o2 -> Origin.join o1 o2
        | Some o, None | None, Some o -> o
        | None, None -> Origin.current fallback

    let of_cv ~bases ~fallback ~orig1 ~orig2 (cv : CV.cval) : t =
      match cv with
      | CV.CVMap [] -> bottom
      | CV.CVMap [ (id, iv) ] ->
        if Z.is_zero id then inject_ival (of_cv_ival iv)
        else
          let iv' = of_cv_ival iv in
          if Ival.is_bottom iv' then bottom
          else inject (lookup_base bases id) iv'
      | CV.CVMap entries ->
        List.fold_left
          (fun acc (id, iv) ->
             let b = lookup_base bases id in
             let iv' = of_cv_ival iv in
             if Ival.is_bottom iv' then acc else add b iv' acc)
          bottom entries
      | CV.CVTop (bs_cv, o_tag) ->
        let orig = resolve_origin ~fallback ~orig1 ~orig2 o_tag in
        match bs_cv with
        | CV.BSTop -> top_with_origin orig
        | CV.BSFin ids ->
          let s =
            List.fold_left
              (fun acc id -> Base.Hptset.add (lookup_base bases id) acc)
              Base.Hptset.empty ids
          in
          inject_top_origin orig s

    let of_cv_arith (cv : CV.cval) : t =
      of_cv ~bases:[] ~fallback:Origin.Arith ~orig1:None ~orig2:None cv

    let share_if_equal (orig : t) (res : t) : t =
      if equal res orig then orig else res

    let finish_sub_pointwise (disjoint : bool) (res_cv : CV.ival) : Ival.t =
      if disjoint then Ival.bottom else of_cv_ival res_cv
  end

  exception Not_based_on_null

  let project_ival m =
    try
      let k, v = find_lonely_key m in
      if not (Base.is_null k)
      then raise Not_based_on_null
      else v
    with Not_found -> raise Not_based_on_null

  let is_arithmetic m =
    CV_v.CV.api_cv_is_arithmetic (CV_v.to_cv_shape m)

  let project_ival_bottom m =
    if is_bottom m then Ival.bottom else project_ival m

  let project_float v =
    Ival.project_float (project_ival v)

  let is_imprecise v =
    match v with
    | Top _ -> true
    | _ -> false

  let is_topint v = equal top_int v

  let is_bottom v =
    CV_v.CV.api_cv_is_bottom (CV_v.to_cv_shape v)

  let is_isotropic v =
    is_topint v || CV_v.CV.api_cv_is_isotropic (CV_v.to_cv_shape v)

  let has_weak_base = function
    | Top _ -> false
    | Map _ as v -> exists (fun b _ -> Base.is_weak b) v

  let cardinal_zero_or_one v =
    match v with
    | Top _ -> CV_v.CV.api_cv_cardinal_zero_or_one_v2 CV_v.top_witness
    | Map _ ->
      if equal bottom v then
        CV_v.CV.api_cv_cardinal_zero_or_one_v2 CV_v.empty_cv_map
      else
        try
          let _, iv = find_lonely_key v in
          CV_v.CV.api_cv_cardinal_zero_or_one_v2
            (CV_v.CV.CVMap [ (Z.zero, CV_v.to_cv_ival iv) ])
        with Not_found ->
          (* Either a single weak base or >= 2 bases: cardinality > 1. *)
          CV_v.CV.api_cv_cardinal_zero_or_one_v2 CV_v.multi_witness

  let intersects v1 v2 =
    CV_v.CV.api_cv_intersects_v2 (CV_v.to_cv_ro v1) (CV_v.to_cv_ro v2)

  let diff_if_one v1 v2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one v1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) v2 in
    let c2 = if has_weak_base v2 then CV_v.multi_witness else c2 in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_diff_if_one (CV_v.sc ()) c1 c2)

  let contains_zero loc =
    let bases = ref [] in
    let cv, _ = CV_v.to_cv_track bases Z.one loc in
    let base_table = !bases in
    let base_is_valid_zero_offset bid iv_cv =
      let b = CV_v.lookup_base base_table bid in
      let offset = CV_v.of_cv_ival iv_cv in
      let bits_offset = Ival.scale (Bit_utils.sizeofchar ()) offset in
      Base.(is_valid_offset Any_pointer b bits_offset)
    in
    CV_v.CV.api_cv_contains_zero_v2 base_is_valid_zero_offset cv

  let contains_non_zero v =
    CV_v.CV.api_cv_contains_non_zero (CV_v.to_cv_shape v)

  let of_char c = inject_ival (Ival.of_int (Char.code c))

  let of_int64 i = inject_ival (Ival.of_int64 i)

  let inject_int (v:Z.t) =
    CV_v.of_cv_arith (CV_v.CV.api_cv_inject_int v)

  let inject_float f =
    CV_v.of_cv_arith (CV_v.CV.api_cv_inject_float64 (CV_v.to_cv_fval f))

  let interp_boolean ~contains_zero ~contains_non_zero =
    match contains_zero, contains_non_zero with
    | true, true -> CV_v.of_cv_arith (CV_v.CV.cv_of_ctruth (CV_v.sc ()) CV_v.CV.CTUnknown)
    | true, false -> CV_v.of_cv_arith (CV_v.CV.cv_of_ctruth (CV_v.sc ()) CV_v.CV.CTFalse)
    | false, true -> CV_v.of_cv_arith (CV_v.CV.cv_of_ctruth (CV_v.sc ()) CV_v.CV.CTTrue)
    | false, false -> CV_v.of_cv_arith CV_v.CV.api_cv_bottom

  (* Pretty-printing *)

  (* Pretty the partial address [b(base)+i(offsets)] in a basic way,
     by printing [i] as an [Ival.t] *)
  let pretty_base_offsets_default fmt b i =
    if Ival.equal Ival.zero i then
      Format.fprintf fmt "@[%a@]" Base.pretty_addr b
    else
      Format.fprintf fmt "@[%a +@ %a@]" Base.pretty_addr b Ival.pretty i

  let is_zero_index = function
    | Index (i, NoOffset) -> Cil.isZero i
    | _ -> false

  (* Pretty the partial address [b(base)+i(offsets)], supposing it has type
     [typ]. Whenever possible, we print real addresses instead of bytes
     offsets. *)
  let pretty_base_offsets_typ typ fmt b i =
    let typ_match = match Option.map Ast_types.C.unroll_node typ with
      | Some (TPtr typ_pointed) ->
        if Ast_types.C.is_void typ_pointed then None else Some typ_pointed
      | _ -> None
    in
    try
      let v_base = Base.to_varinfo b in
      let typ_base = v_base.vtype in
      (* Manually pretty a cast to [typ_pointed *] *)
      let pretty_cast fmt ok =
        if not ok then
          match typ with
          | None -> Format.fprintf fmt "(? *)"
          | Some typ -> Format.fprintf fmt "(%a)" Printer.pp_typ typ
      in
      (* Find an offset in [typ_base] at byte [ioffset] such that the offset
         is of type [typ_match]. If no such offset exists, find an offset
         that does not have the proper type. *)
      let conv_offset ioffset =
        let ioffsbits = Z.mul ioffset (Bit_utils.sizeofchar ()) in
        let find_match om =
          fst (Bit_utils.find_offset typ_base ~offset:ioffsbits om)
        in
        try
          match typ_match with
          | None -> raise Bit_utils.NoMatchingOffset
          | Some typ -> find_match Bit_utils.(MatchType typ), true
        with Bit_utils.NoMatchingOffset ->
          (* Backup solution: no type to match, or no offset with the proper
             type. Find a matching offset with potentially the wrong type *)
          find_match Bit_utils.MatchFirst, false
      in
      match Ival.project_small_set i with
      | Some [o] ->
        (* One single offset. Use a short notation, and an even shorter one
           if we represent [&b] *)
        let o, ok = conv_offset o in
        if o = NoOffset || (Base.is_string_literal b && is_zero_index o) then
          Format.fprintf fmt "@[%a%a@]" pretty_cast ok Base.pretty_addr b
        else
          Format.fprintf fmt "@[%a%a%a@]"
            pretty_cast ok Base.pretty_addr b Printer.pp_offset o
      | Some a -> (* Multiple offsets. We use a set notation *)
        (* Catch NoOffset, which we would be printed as '{, [1], [2]}. Instead,
           we find a slightly deeper offset. We should never be in a different
           case from array/comp, as the other types cannot have multiple
           offsets. *)
        let conv_offset' o =
          let o, ok = conv_offset o in
          if o = NoOffset then
            let o' = match Ast_types.C.unroll_node typ_base with
              | TArray _ -> Index (Cil.(zero ~loc:Cil_builtins.builtinLoc), NoOffset)
              | TComp ci -> Field (List.hd (Option.get ci.cfields), NoOffset)
              | _ -> raise Bit_utils.NoMatchingOffset
            in o', ok
          else o, ok
        in
        let arr_off, ok =
          List.fold_right
            (fun o (l, ok)-> let o', ok' = conv_offset' o in o' :: l, ok && ok')
            a ([], true)
        in
        Format.fprintf fmt "@[%a%a{%a}@]"
          pretty_cast ok
          Base.pretty_addr b
          (Pretty_utils.pp_iter
             ~sep:",@ " List.iter Printer.pp_offset) arr_off
      | None ->
        (* Too many offsets. Currently, we use the basic notation. *)
        pretty_base_offsets_default fmt b i
    with
    (* Strange looking base, or no offset found. Use default printing *)
    | Base.Not_a_C_variable | Bit_utils.NoMatchingOffset ->
      pretty_base_offsets_default fmt b i

  (* Pretty-print a map of bases, using auxiliary function pp_base *)
  let pretty_pointers fmt pp_base m =
    Pretty_utils.pp_iter
      ~pre:"@[<hov 3>{{ " ~suf:" }}@]" ~sep:" ;@ "
      (fun pp map -> M.iter (fun k v -> pp (k, v)) map)
      (fun fmt (k, v) -> pp_base fmt k v)
      fmt m

  let pretty_enumitem_set enuminfo fmt l =
    let assoc ei = Cil.constFoldToInt ei.eival |> Option.map (fun i -> i, ei) in
    let lookup_map =
      List.to_seq enuminfo.eitems |> Seq.filter_map assoc |> Z.Map.of_seq
    in
    let pretty_item fmt i =
      match Z.Map.find_opt i lookup_map with
      | Some ei -> Printer.pp_varname fmt ei.eiorig_name
      | None -> Format.fprintf fmt "%a" Z.pretty i
    in
    Pretty_utils.pp_iter ~pre:"@[<hov 1>{" ~suf:"}@]" ~sep:";@ "
      List.iter pretty_item fmt l

  let pretty_typ typ fmt v =
    let pretty_org fmt org =
      if not (Origin.is_unknown org) then
        Format.fprintf fmt "@ @[(origin: %a)@]" Origin.pretty org
    in
    match v with
    | Top (Base.SetLattice.Top, a) ->
      Format.fprintf fmt "{{ ANYTHING%a }}"
        pretty_org a
    | Top (Base.SetLattice.Set t, a) ->
      let t = Base.SetLattice.(inject (O.remove Base.null t)) in
      Format.fprintf fmt "{{ garbled mix of &%a%a }}"
        Base.SetLattice.pretty t pretty_org a
    | Map m ->
      try
        let ival = project_ival v in
        match Ival.project_small_set ival, Option.map Ast_types.C.unroll_node typ with
        | Some list, Some (TEnum ei) -> pretty_enumitem_set ei fmt list
        | _ -> Ival.pretty fmt ival
      with
      | Not_based_on_null ->
        try
          pretty_pointers fmt (pretty_base_offsets_typ typ) m
        with Cil.SizeOfError _ ->
          (* Standard printing as a set of (base+ival) *)
          pretty_pointers fmt pretty_base_offsets_default m

  let pretty fmt v = match v with
    | Top _ -> pretty_typ None fmt v
    | Map m ->
      try
        Ival.pretty fmt (project_ival v)
      with
      | Not_based_on_null -> pretty_pointers fmt pretty_base_offsets_default m


  (** Comparisons *)

  open Lattice_bounds.Bottom.Operators

  let backward_mult_int_left ~right ~result =
    try
      let right = project_ival right in
      let result = project_ival result in
      Ival.backward_mult_int_left ~right ~result >>-: Option.map inject_ival
    with Not_based_on_null -> `Value None

  let backward_comp_int_left op l r =
    let bases = ref [] in
    let cl, orig1 = CV_v.to_cv_track bases Z.one l in
    let cr, orig2 = CV_v.to_cv_track bases (Z.of_int 2) r in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_backward_comp_int_left_v2
         (CV_v.sc ()) (has_weak_base l) (has_weak_base r)
         (CV_v.crel_of op) cl cr)

  let backward_comp_float_left_true op fkind l r =
    try
      let vl = project_ival l in
      let vr = project_ival r in
      inject_ival (Ival.backward_comp_float_left_true op fkind vl vr)
    with Not_based_on_null -> l

  let backward_comp_float_left_false op fkind l r =
    try
      let vl = project_ival l in
      let vr = project_ival r in
      inject_ival (Ival.backward_comp_float_left_false op fkind vl vr)
    with Not_based_on_null -> l

  let inject_comp_result t =
    CV_v.of_cv_arith (CV_v.CV.cv_of_ctruth (CV_v.sc ()) (CV_v.ctruth_to_cv t))

  let forward_comp_int ~signed op v1 v2 =
    CV_v.ctruth_of_cv
      (CV_v.CV.api_cv_forward_comp_int_v2
         signed (has_weak_base v1) (has_weak_base v2)
         (CV_v.crel_of op) (CV_v.to_cv_ro v1) (CV_v.to_cv_ro v2))


  (** Casts and reinterpretation *)

  let reinterpret_as_float fkind v =
    try
      let i = project_ival v in
      let i = Ival.reinterpret_as_float fkind i in
      inject_ival i
    with Not_based_on_null -> topify Origin.Arith v

  let cast_float_to_float fkind v =
    try
      let i = project_ival v in
      let i = Ival.cast_float_to_float fkind i in
      inject_ival i
    with Not_based_on_null -> topify Origin.Arith v

  let cast_int_to_int ~size ~signed v =
    let ptr_size = Z.of_int (Bit_utils.sizeofpointer ()) in
    let v_for_cast =
      match v with
      | Top _ -> v
      | Map _ ->
        let iv_null, ptrs = split Base.null v in
        if not (Ival.is_int iv_null) then
          join (inject_ival (Ival.cast_int_to_int ~size ~signed iv_null)) ptrs
        else v
    in
    let bases = ref [] in
    let c, orig1 = CV_v.to_cv_track bases Z.one v_for_cast in
    let res =
      CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2:None
        (CV_v.CV.api_cv_cast_int_to_int_v2
           (CV_v.sc ()) Z.zero ptr_size size signed c)
    in
    (* Preserve physical equality when unchanged (Trap #13). *)
    CV_v.share_if_equal v res

  let reinterpret_as_int ~signed ~size v =
    let ptr_size = Z.of_int (Bit_utils.sizeofpointer ()) in
    let single = Z.equal size 32z in
    let bases = ref [] in
    let c, orig1 = CV_v.to_cv_track ~single bases Z.one v in
    let res =
      CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2:None
        (CV_v.CV.api_cv_reinterpret_as_int_v2
           (CV_v.sc ()) Z.zero ptr_size size signed c)
    in
    CV_v.share_if_equal v res

  let cast_float_to_int ~signed ~size v =
    try
      let v1 = project_ival v in
      let r = Ival.cast_float_to_int ~signed ~size v1 in
      inject_ival r
    with Not_based_on_null -> topify Origin.Arith v

  let cast_float_to_int_inverse ~single_precision i =
    try
      let v1 = project_ival i in
      let r = Ival.cast_float_to_int_inverse ~single_precision v1 in
      Some (inject_ival r)
    with Not_based_on_null -> None

  let cast_int_to_float kind v =
    try
      let i = project_ival v in
      let r = Ival.cast_int_to_float kind i in
      inject_ival r
    with Not_based_on_null -> topify Origin.Arith v

  let cast_int_to_float_inverse ~single_precision vf =
    try
      let ivf = project_ival vf in
      let i = Ival.cast_int_to_float_inverse ~single_precision ivf in
      Some (inject_ival i)
    with Not_based_on_null -> None

  (** Binary functions *)

  let arithmetic_function f e1 e2 =
    try
      let v1 = project_ival e1 in
      let v2 = project_ival e2 in
      inject_ival (f v1 v2)
    with Not_based_on_null  ->
      if is_bottom e1 || is_bottom e2
      then bottom
      else topify Origin.Arith (join e1 e2)

  (* Compute the pointwise difference between two Locations_Bytes.t. *)
  let sub_untyped_pointwise ?(factor = Z.one) e1 e2 =
    let sc = CV_v.sc () in
    let c1 = CV_v.to_cv_ro e1 in
    let c2 =
      if Z.equal factor Z.one then CV_v.to_cv_ro e2
      else
        match CV_v.to_cv_ro e2 with
        | CV_v.CV.CVMap entries ->
          CV_v.CV.CVMap
            (List.map
               (fun (b, iv) ->
                  let scaled =
                    match iv with
                    | CV_v.CV.ISet _ | CV_v.CV.ITop _ ->
                      CV_v.CV.api_iv_scale sc factor iv
                    | CV_v.CV.IFloat32 _ | CV_v.CV.IFloat64 _ ->
                      CV_v.CV.iv_top
                  in
                  (b, scaled))
               entries)
        | CV_v.CV.CVTop _ as top_c2 -> top_c2
    in
    let top_map_disjoint top_c map_c =
      match top_c, map_c with
      | CV_v.CV.CVTop (CV_v.CV.BSFin ids, o), CV_v.CV.CVMap _ ->
        let ids_with_null = List.sort_uniq Z.compare (Z.zero :: ids) in
        not (CV_v.CV.api_cv_intersects_v2
               (CV_v.CV.CVTop (CV_v.CV.BSFin ids_with_null, o)) map_c)
      | _ -> false
    in
    let disjoint = top_map_disjoint c1 c2 || top_map_disjoint c2 c1 in
    CV_v.finish_sub_pointwise disjoint
      (CV_v.CV.api_cv_sub_untyped_pointwise_v2 sc c1 c2)

  let add_untyped ~origin ~factor e1 e2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one e1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) e2 in
    CV_v.of_cv ~bases:!bases ~fallback:origin ~orig1 ~orig2
      (CV_v.CV.api_cv_add_untyped_v2 (CV_v.sc ()) Z.zero factor c1 c2)

  let add_untyped_under ~factor e1 e2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one e1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) e2 in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_add_untyped_under (CV_v.sc ()) factor c1 c2)

  let div e1 e2 =
    arithmetic_function Ival.div e1 e2

  let c_rem e1 e2 =
    arithmetic_function Ival.c_rem e1 e2

  let mul e1 e2 =
    arithmetic_function Ival.mul e1 e2

  let shift_left e1 e2 =
    arithmetic_function Ival.shift_left e1 e2

  let bitwise_xor v1 v2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one v1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) v2 in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_bitwise_xor_v2 (CV_v.sc ()) Z.zero c1 c2)

  let bitwise_or v1 v2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one v1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) v2 in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_bitwise_or_v2 (CV_v.sc ()) Z.zero c1 c2)

  let bitwise_and v1 v2 =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one v1 in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) v2 in
    CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
      (CV_v.CV.api_cv_bitwise_and_v2 (CV_v.sc ()) Z.zero c1 c2)

  let shift_right e1 e2 =
    arithmetic_function Ival.shift_right e1 e2

  let bitwise_signed_not v =
    try
      let i = project_ival v in
      inject_ival (Ival.bitwise_signed_not i)
    with Not_based_on_null -> topify Origin.Arith v
  let bitwise_not ~size ~signed v =
    try
      let i = project_ival v in
      inject_ival (Ival.bitwise_not ~size ~signed i)
    with Not_based_on_null -> topify Origin.Arith v

  let extract_bits ~topify:origin ~start ~stop ~size v =
    (* Endianness reversal is already handled by Offsetmap.extract_bits before
       calling V.extract_bits, so pass le=true to api_cv_extract_bits_v2. *)
    let ptr_size =
      Z.of_int (Cil.bitsSizeOfInt (Machine.uintptr_kind ()))
    in
    let single = Z.equal size 32z in
    let bases = ref [] in
    let cv1, orig1 = CV_v.to_cv_track ~single bases Z.one v in
    let inform, res_cv =
      CV_v.CV.api_cv_extract_bits_v2
        (CV_v.sc ()) Z.zero true start stop size ptr_size cv1
    in
    inform, CV_v.of_cv ~bases:!bases ~fallback:origin ~orig1 ~orig2:None res_cv

  let shift_bits ~topify:origin ~offset ~size v =
    let bases = ref [] in
    let c, orig1 = CV_v.to_cv_track bases Z.one v in
    CV_v.of_cv ~bases:!bases ~fallback:origin ~orig1 ~orig2:None
      (CV_v.CV.api_cv_shift_bits_v2 (CV_v.sc ()) Z.zero offset size c)

  let merge_distinct_bits ~topify:origin ~conflate_bottom value acc =
    let bases = ref [] in
    let c1, orig1 = CV_v.to_cv_track bases Z.one value in
    let c2, orig2 = CV_v.to_cv_track bases (Z.of_int 2) acc in
    CV_v.of_cv ~bases:!bases ~fallback:origin ~orig1 ~orig2
      (CV_v.CV.api_cv_merge_distinct_bits_v2
         (CV_v.sc ()) Z.zero conflate_bottom c1 c2)

  (* neutral value for foo_endian_merge_bits *)
  let merge_neutral_element =
    CV_v.of_cv_arith CV_v.CV.api_cv_merge_neutral_element

  let all_values ~size v =
    if Z.is_zero size then true
    else
      try
        let i = project_ival v in
        Ival.all_values ~size i
      with Not_based_on_null ->
        false

  let anisotropic_cast ~size v =
    if is_isotropic v then v
    else
      let bases = ref [] in
      let c, orig1 = CV_v.to_cv_track bases Z.one v in
      CV_v.of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2:None
        (CV_v.CV.api_cv_anisotropic_cast_v2 (CV_v.sc ()) size c)

  let create_all_values ~signed ~size =
    inject_ival (Ival.create_all_values ~signed ~size)

  let cardinal_estimate lb ~size = match lb with
    | Top _ -> Z.two_power size (* TODO: this could be very slow when [size]
                                     is big *)
    | Map m ->
      let card =
        M.fold (fun _ v card ->
            Z.add card (Ival.cardinal_estimate v ~size)
          ) m Z.zero
      in
      Z.min card (Z.two_power size)

  let add_untyped ~factor v1 v2 =
    add_untyped ~origin:Origin.Arith ~factor v1 v2

end

module V_Or_Uninitialized = struct

  (* Note: constructor order 0..3 MUST NEVER be reordered (Trap #12):
     caml_obj_tag indexes om_flags_tbl directly for zero-allocation dispatch
     to Offsetmap_core_rocq.vou_flags_*. *)
  type t =
    | C_uninit_esc of V.t
    | C_uninit_noesc of V.t
    | C_init_esc of V.t
    | C_init_noesc of V.t

  module OM_vou = Frama_c_verified_cores.Offsetmap_core_rocq

  external get_flags : t -> int = "caml_obj_tag" [@@noalloc]

  let om_flags_tbl = [|
    { OM_vou.v_init = false; v_esc = true };  (* tag 0: C_uninit_esc *)
    { OM_vou.v_init = false; v_esc = false }; (* tag 1: C_uninit_noesc *)
    { OM_vou.v_init = true;  v_esc = true };  (* tag 2: C_init_esc *)
    { OM_vou.v_init = true;  v_esc = false }; (* tag 3: C_init_noesc *)
  |]

  let flags_to_om (t : t) : OM_vou.v_flags =
    Array.unsafe_get om_flags_tbl (get_flags t)

  let of_om_flags (fl : OM_vou.v_flags) (v : V.t) : t =
    match fl.OM_vou.v_init, fl.OM_vou.v_esc with
    | false, true -> C_uninit_esc v
    | false, false -> C_uninit_noesc v
    | true, true -> C_init_esc v
    | true, false -> C_init_noesc v

  let make ~initialized ~escaping v =
    of_om_flags (OM_vou.vou_flags_make initialized escaping) v

  let is_initialized v = OM_vou.vou_flags_is_initialized (flags_to_om v)
  let is_noesc v = OM_vou.vou_flags_is_noesc (flags_to_om v)

  let get_v = function
    | C_uninit_esc  v
    | C_uninit_noesc v
    | C_init_esc v
    | C_init_noesc v -> v

  (* Verified pointer-carrying Model_core_rocq bridge (w2 ptr_model_v23). *)
  module MC_v = struct
    module MC = Frama_c_verified_cores.Model_core_rocq
    module BS = Hptmap.Shape (Base.Base)

    let is_null_key (k : Base.t) (_ : Ival.t) : bool = Base.is_null k

    let sign_bit64 = 0x8000_0000_0000_0000L
    let impl_bit64 = 0x0010_0000_0000_0000L
    let frac_mask64 = 0x000F_FFFF_FFFF_FFFFL

    let float_to_mc (f : float) : MC.binary_float =
      let bits = Int64.bits_of_float f in
      let sign = Int64.logand bits sign_bit64 <> 0L in
      let exp_bits =
        Int64.to_int (Int64.logand (Int64.shift_right_logical bits 52) 0x7FFL)
      in
      let frac = Int64.logand bits frac_mask64 in
      if exp_bits = 0x7FF then
        if frac = 0L then MC.B754_infinity sign else MC.B754_nan
      else if exp_bits = 0 then
        if frac = 0L then MC.B754_zero sign
        else MC.B754_finite (sign, Z.of_int64 frac, Z.of_int (-1074))
      else
        MC.B754_finite
          (sign, Z.of_int64 (Int64.logor frac impl_bit64), Z.of_int (exp_bits - 1075))

    let rec norm_subnormal m e =
      if Int64.compare m impl_bit64 < 0 && e > -1074 then
        norm_subnormal (Int64.shift_left m 1) (e - 1)
      else (m, e)

    let mc_to_float (bf : MC.binary_float) : float =
      match bf with
      | MC.B754_zero false -> 0.0
      | MC.B754_zero true -> -0.0
      | MC.B754_infinity false -> infinity
      | MC.B754_infinity true -> neg_infinity
      | MC.B754_nan -> Float.nan
      | MC.B754_finite (sign, mant, exp) ->
        let sbit = if sign then sign_bit64 else 0L in
        let m, e = norm_subnormal (Z.to_int64 mant) (Z.to_int exp) in
        if Int64.compare m impl_bit64 < 0 then
          Int64.float_of_bits (Int64.logor sbit m)
        else
          let exp_bits = Int64.shift_left (Int64.of_int (e + 1075)) 52 in
          let frac = Int64.logand m frac_mask64 in
          Int64.float_of_bits (Int64.logor sbit (Int64.logor exp_bits frac))

    let to_mc_fval (f : Fval.t) : MC.fval =
      match Fval.min_and_max f with
      | None, _ -> MC.FNaN
      | Some (b, e), nan ->
        MC.FItv (float_to_mc (Fval.F.to_float b),
                 float_to_mc (Fval.F.to_float e),
                 nan)

    (* Fval.t stores no precision (float_interval.ml:1258-1260); binary32 values
       are exact in binary64, so IFloat64 <-> Fval.Double is lossless. *)
    let of_mc_fval (cf : MC.fval) : Fval.t =
      match cf with
      | MC.FNaN -> Fval.nan
      | MC.FItv (b, e, nan) ->
        Fval.inject ~nan Fval.Double
          (Fval.F.of_float (mc_to_float b))
          (Fval.F.of_float (mc_to_float e))

    let to_mc_ival (iv : Ival.t) : MC.ival =
      if Ival.is_bottom iv then MC.ISet []
      else
        match Ival.project_int_val iv with
        | Some i ->
          (match Int_val.project_small_set i with
           | Some l -> MC.ISet l
           | None ->
             let min, max, rem, modu = Int_val.min_max_rem_modu i in
             MC.ITop { MC.min; max; rem; modu })
        | None -> MC.IFloat64 (to_mc_fval (Ival.project_float iv))

    let of_mc_ival (iv : MC.ival) : Ival.t =
      match iv with
      | MC.ISet [] -> Ival.bottom
      | MC.ISet [ x ] -> Ival.inject_singleton x
      | MC.ISet (hd :: tl) ->
        List.fold_left
          (fun acc x -> Ival.join acc (Ival.inject_singleton x))
          (Ival.inject_singleton hd) tl
      | MC.ITop t ->
        Ival.inject_interval ~min:t.MC.min ~max:t.MC.max
          ~rem:t.MC.rem ~modu:t.MC.modu
      | MC.IFloat32 fv | MC.IFloat64 fv -> Ival.inject_float (of_mc_fval fv)

    let flags_to_mc (t : t) : MC.v_flags =
      let fl = flags_to_om t in
      { MC.v_init = fl.OM_vou.v_init; v_esc = fl.OM_vou.v_esc }

    let record_base (bases : (Z.t * Base.t) list ref) (id : Z.t) (b : Base.t) =
      if not (Base.is_null b) then bases := (id, b) :: !bases

    let lookup_base (bases : (Z.t * Base.t) list) (id : Z.t) : Base.t =
      if Z.is_zero id then Base.null
      else
        let rec find = function
          | [] -> Base.null
          | (k, b) :: tl -> if Z.equal k id then b else find tl
        in
        find bases

    let make_lookup (bases : (Z.t * Base.t) list) : Z.t -> Base.t =
      let len = List.length bases in
      if len <= 16 then lookup_base bases
      else
        let tbl = Hashtbl.create len in
        List.iter (fun (id, b) -> Hashtbl.replace tbl (Z.to_int id) b) bases;
        fun id ->
          if Z.is_zero id then Base.null
          else match Hashtbl.find_opt tbl (Z.to_int id) with
            | Some b -> b
            | None -> Base.null

    let base_id_z (b : Base.t) : Z.t =
      if Base.is_null b then Z.zero else Z.of_int (Base.id b)

    let to_cv_ro (v : V.t) : MC.cval =
      match v with
      | V.Top (Base.SetLattice.Top, _) -> MC.CVTop (MC.BSTop, Z.one)
      | V.Top (Base.SetLattice.Set bs, _) ->
        let ids =
          Base.Hptset.fold
            (fun b acc -> if Base.is_null b then acc else base_id_z b :: acc)
            bs []
        in
        MC.CVTop (MC.BSFin (List.sort_uniq Z.compare ids), Z.one)
      | V.Map m ->
        let sh = V.M.shape m in
        if BS.is_empty sh then MC.CVMap []
        else
          match BS.is_singleton sh with
          | Some (k, iv) ->
            MC.CVMap [ (base_id_z k, to_mc_ival iv) ]
          | None ->
            let entries =
              V.M.fold
                (fun b iv acc -> (base_id_z b, to_mc_ival iv) :: acc)
                m []
            in
            (match entries with
             | [] | [ _ ] -> MC.CVMap entries
             | _ ->
               MC.CVMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries))

    let to_cvou_ro (t : t) : MC.cval_or_uninit =
      { MC.cvou_flags = flags_to_mc t; cvou_val = to_cv_ro (get_v t) }

    let to_cv_track (bases : (Z.t * Base.t) list ref) (orig_tag : Z.t) (v : V.t)
      : MC.cval * Origin.t option =
      match v with
      | V.Top (Base.SetLattice.Top, o) ->
        MC.CVTop (MC.BSTop, orig_tag), Some o
      | V.Top (Base.SetLattice.Set bs, o) ->
        let ids =
          Base.Hptset.fold
            (fun b acc ->
               if Base.is_null b then acc
               else
                 let id = base_id_z b in
                 record_base bases id b;
                 id :: acc)
            bs []
        in
        MC.CVTop (MC.BSFin (List.sort_uniq Z.compare ids), orig_tag), Some o
      | V.Map m ->
        let sh = V.M.shape m in
        if BS.is_empty sh then MC.CVMap [], None
        else
          match BS.is_singleton sh with
          | Some (k, iv) ->
            let id = base_id_z k in
            record_base bases id k;
            MC.CVMap [ (id, to_mc_ival iv) ], None
          | None ->
            let entries =
              V.M.fold
                (fun b iv acc ->
                   let id = base_id_z b in
                   record_base bases id b;
                   (id, to_mc_ival iv) :: acc)
                m []
            in
            (match entries with
             | [] | [ _ ] -> MC.CVMap entries, None
             | _ ->
               MC.CVMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries), None)

    let to_cvou_track (bases : (Z.t * Base.t) list ref) (orig_tag : Z.t) (t : t)
      : MC.cval_or_uninit * Origin.t option =
      let cv, orig = to_cv_track bases orig_tag (get_v t) in
      { MC.cvou_flags = flags_to_mc t; cvou_val = cv }, orig

    let resolve_origin ~(fallback_orig : Origin.t) ~orig1 ~orig2 (o_tag : Z.t) : Origin.t =
      if Z.equal o_tag Z.one then
        match orig1 with Some o -> o | None -> fallback_orig
      else if Z.equal o_tag (Z.of_int 2) then
        match orig2 with Some o -> o | None -> fallback_orig
      else
        match orig1, orig2 with
        | Some o1, Some o2 -> Origin.join o1 o2
        | Some o, None | None, Some o -> o
        | None, None -> fallback_orig

    let of_cv_raw ~bases ~fallback_orig ~orig1 ~orig2 (cv : MC.cval) : V.t =
      match cv with
      | MC.CVMap [] -> V.bottom
      | MC.CVMap [ (id, iv) ] ->
        if Z.is_zero id then V.inject_ival (of_mc_ival iv)
        else
          let iv' = of_mc_ival iv in
          if Ival.is_bottom iv' then V.bottom
          else V.inject (lookup_base bases id) iv'
      | MC.CVMap entries ->
        let lookup = make_lookup bases in
        List.fold_left
          (fun acc (id, iv) ->
             let b = lookup id in
             let iv' = of_mc_ival iv in
             if Ival.is_bottom iv' then acc else V.add b iv' acc)
          V.bottom entries
      | MC.CVTop (bs_cv, o_tag) ->
        let orig = resolve_origin ~fallback_orig ~orig1 ~orig2 o_tag in
        match bs_cv with
        | MC.BSTop -> V.top_with_origin orig
        | MC.BSFin ids ->
          let lookup = make_lookup bases in
          let s =
            List.fold_left
              (fun acc id -> Base.Hptset.add (lookup id) acc)
              Base.Hptset.empty ids
          in
          V.inject_top_origin orig s

    let of_cv ~bases ~fallback ~orig1 ~orig2 (cv : MC.cval) : V.t =
      of_cv_raw ~bases ~fallback_orig:(Origin.current fallback) ~orig1 ~orig2 cv

    let of_cvou (cvou : MC.cval_or_uninit) : t =
      let fl = cvou.MC.cvou_flags in
      let v =
        of_cv_raw ~bases:[] ~fallback_orig:Origin.unknown ~orig1:None ~orig2:None
          cvou.MC.cvou_val
      in
      match fl.MC.v_init, fl.MC.v_esc with
      | false, true -> C_uninit_esc v
      | false, false -> C_uninit_noesc v
      | true, true -> C_init_esc v
      | true, false -> C_init_noesc v

    let join_mc t1 t2 fl =
      let bases = ref [] in
      let c1, orig1 = to_cvou_track bases Z.one t1 in
      let c2, orig2 = to_cvou_track bases (Z.of_int 2) t2 in
      let res = MC.pmv_join_v2 (V.CV_v.sc ()) c1 c2 in
      let v_res =
        of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
          res.MC.cvou_val
      in
      of_om_flags fl v_res

    let narrow_mc t1 t2 fl =
      let bases = ref [] in
      let c1, orig1 = to_cvou_track bases Z.one t1 in
      let c2, orig2 = to_cvou_track bases (Z.of_int 2) t2 in
      let res = MC.pmv_narrow_v2 (V.CV_v.sc ()) c1 c2 in
      let v_res =
        of_cv ~bases:!bases ~fallback:Origin.Arith ~orig1 ~orig2
          res.MC.cvou_val
      in
      of_om_flags fl v_res

    let unspecify_mc ~exact is_local t v =
      let bases = ref [] in
      let c, orig1 = to_cvou_track bases Z.one t in
      let base_tbl = !bases in
      let lookup = make_lookup base_tbl in
      let is_esc_id bid = not (Z.is_zero bid) && is_local (lookup bid) in
      let rem = MC.cv_has_escaping_base is_esc_id c.MC.cvou_val in
      let nv =
        if rem && exact then
          let res = MC.pmv_unspecify_escaping_locals is_esc_id c in
          of_cv ~bases:base_tbl ~fallback:Origin.Arith ~orig1 ~orig2:None
            res.MC.cvou_val
        else v
      in
      rem, nv
  end

  let is_indeterminate v = OM_vou.vou_flags_is_indeterminate (flags_to_om v)

  let create : int -> V.t -> t = fun flags v ->
    match flags with
    | 0 -> C_uninit_esc v
    | 1 -> C_uninit_noesc v
    | 2 -> C_init_esc v
    | 3 -> C_init_noesc v
    | _ -> assert false

  type widen_hint = V.widen_hint
  let widen ?size ?hint t1 t2 =
    of_om_flags
      (OM_vou.vou_flags_widen (flags_to_om t1) (flags_to_om t2))
      (V.widen ?size ?hint (get_v t1) (get_v t2))

  let equal t1 t2 =
    (get_flags t1) = (get_flags t2) &&
    V.equal (get_v t1) (get_v t2)

  let join t1 t2 =
    let fl = OM_vou.vou_flags_join (flags_to_om t1) (flags_to_om t2) in
    let v1 = get_v t1 and v2 = get_v t2 in
    if v1 == v2 then of_om_flags fl v1
    else
      match v1, v2 with
      | V.Map m1, V.Map m2 ->
        let s1 = V.M.shape m1 and s2 = V.M.shape m2 in
        if MC_v.BS.is_empty s1 then of_om_flags fl v2
        else if MC_v.BS.is_empty s2 then of_om_flags fl v1
        else if MC_v.BS.on_singleton MC_v.is_null_key s1 &&
                MC_v.BS.on_singleton MC_v.is_null_key s2 then
          let iv1 = V.M.find Base.null m1 and iv2 = V.M.find Base.null m2 in
          let iv = Ival.join iv1 iv2 in
          if iv == iv1 then of_om_flags fl v1
          else if iv == iv2 then of_om_flags fl v2
          else of_om_flags fl (V.inject_ival iv)
        else MC_v.join_mc t1 t2 fl
      | _ -> MC_v.join_mc t1 t2 fl

  let narrow t1 t2 =
    let fl = OM_vou.vou_flags_narrow (flags_to_om t1) (flags_to_om t2) in
    let v1 = get_v t1 and v2 = get_v t2 in
    if v1 == v2 then of_om_flags fl v1
    else
      match v1, v2 with
      | V.Map m1, V.Map m2 ->
        let s1 = V.M.shape m1 and s2 = V.M.shape m2 in
        if MC_v.BS.is_empty s1 then of_om_flags fl v1
        else if MC_v.BS.is_empty s2 then of_om_flags fl v2
        else if MC_v.BS.on_singleton MC_v.is_null_key s1 &&
                MC_v.BS.on_singleton MC_v.is_null_key s2 then
          let iv1 = V.M.find Base.null m1 and iv2 = V.M.find Base.null m2 in
          let iv = Ival.narrow iv1 iv2 in
          if Ival.is_bottom iv then of_om_flags fl V.bottom
          else if iv == iv1 then of_om_flags fl v1
          else if iv == iv2 then of_om_flags fl v2
          else of_om_flags fl (V.inject_ival iv)
        else MC_v.narrow_mc t1 t2 fl
      | _ -> MC_v.narrow_mc t1 t2 fl

  let link t1 t2 =
    of_om_flags
      (OM_vou.vou_flags_link (flags_to_om t1) (flags_to_om t2))
      (V.link (get_v t1) (get_v t2))

  let meet t1 t2 =
    create
      ((get_flags t1) lor (get_flags t2))
      (V.meet (get_v t1) (get_v t2))

  let map f v = create (get_flags v) (f (get_v v))
  let map2 f v1 v2 =
    of_om_flags
      (OM_vou.vou_flags_join (flags_to_om v1) (flags_to_om v2))
      (f (get_v v1) (get_v v2))

  let bottom = MC_v.of_cvou MC_v.MC.pmv_cvou_bottom
  let top = MC_v.of_cvou MC_v.MC.pmv_cvou_top
  let top_opt = Some top

  let is_bottom t =
    OM_vou.vou_flags_is_bottom (flags_to_om t) (V.is_bottom (get_v t))

  let uninitialized = MC_v.of_cvou MC_v.MC.pmv_cvou_uninitialized
  let initialized v = of_om_flags { OM_vou.v_init = true; v_esc = false } v

  let inject_or_bottom = function
    | `Bottom -> bottom
    | `Value v -> v

  let is_included t1 t2 =
    (t1 == t2) ||
    (OM_vou.vou_flags_is_included (flags_to_om t1) (flags_to_om t2) &&
     let v1 = get_v t1 and v2 = get_v t2 in
     (v1 == v2) ||
     (match v1, v2 with
      | V.Map m1, V.Map m2 ->
        let s1 = V.M.shape m1 and s2 = V.M.shape m2 in
        if MC_v.BS.is_empty s1 then true
        else if MC_v.BS.is_empty s2 then false
        else if MC_v.BS.on_singleton MC_v.is_null_key s1 &&
                MC_v.BS.on_singleton MC_v.is_null_key s2 then
          Ival.is_included (V.M.find Base.null m1) (V.M.find Base.null m2)
        else
          MC_v.MC.pmv_is_included_v2 (MC_v.to_cvou_ro t1) (MC_v.to_cvou_ro t2)
      | _ ->
        MC_v.MC.pmv_is_included_v2 (MC_v.to_cvou_ro t1) (MC_v.to_cvou_ro t2)))

  let pretty_aux pp fmt t =
    let no_escaping_adr = is_noesc t in
    let initialized = is_initialized t in
    let v = get_v t in
    match V.(equal bottom v), initialized, no_escaping_adr with
    | false, false, false ->
      Format.fprintf fmt "%a or UNINITIALIZED or ESCAPINGADDR" pp v
    | true, false, false ->
      Format.pp_print_string fmt "UNINITIALIZED or ESCAPINGADDR"
    | false, false, true ->
      Format.fprintf fmt "%a or UNINITIALIZED" pp v
    | true, false, true ->
      Format.pp_print_string fmt "UNINITIALIZED"
    | false, true, false ->
      Format.fprintf fmt "%a or ESCAPINGADDR" pp v
    | true, true, false ->
      Format.pp_print_string fmt "ESCAPINGADDR"
    | false, true, true ->
      pp fmt v
    | true, true, true ->
      Format.pp_print_string fmt "BOTVALUE"

  let pretty fmt v = pretty_aux V.pretty fmt v
  let pretty_typ typ fmt v =
    pretty_aux (fun fmt v -> V.pretty_typ typ fmt v) fmt v

  let cardinal_zero_or_one t =
    let v = get_v t in
    OM_vou.vou_flags_cardinal_zero_or_one
      (flags_to_om t) (V.is_bottom v) (V.cardinal_zero_or_one v)

  let hash t = (get_flags t) * 4513 + (V.hash (get_v t))

  include
    (Datatype.Make
       (struct
         type uninitialized = t
         type t = uninitialized (* =     | C_uninit_esc of V.t
                                   | C_uninit_noesc of V.t
                                   | C_init_esc of V.t
                                   | C_init_noesc of V.t *)
         let name = "Cvalue.V_Or_Uninitialized"
         let structural_descr =
           let v = V.packed_descr in
           Structural_descr.t_sum [| [| v |]; [| v |]; [| v |]; [| v |] |]
         let reprs =
           List.fold_left
             (fun acc v ->
                List.fold_left
                  (fun acc v ->
                     List.fold_left
                       (fun acc v -> C_uninit_noesc v :: acc)
                       (C_uninit_esc v :: acc)
                       V.reprs)
                  (C_init_noesc v :: acc)
                  V.reprs)
             (List.map (fun v -> C_init_esc v) V.reprs)
             V.reprs
         let hash = hash
         let equal = equal
         let compare = Datatype.undefined
         let copy = Datatype.undefined
         let rehash = Datatype.identity
         let pretty = pretty
         let mem_project = Datatype.never_any_project
       end)
     : Datatype.S with type t := t)

  let is_isotropic t = V.is_isotropic (get_v t)

  let extract_bits ~topify ~start ~stop ~size t =
    let inform_extract_pointer_bits, v =
      V.extract_bits ~topify ~start ~stop ~size (get_v t)
    in
    inform_extract_pointer_bits,
    of_om_flags (OM_vou.vou_flags_extract_bits (flags_to_om t)) v

  let shift_bits ~topify ~offset ~size t =
    of_om_flags
      (OM_vou.vou_flags_shift_bits (flags_to_om t))
      (V.shift_bits ~topify ~offset ~size (get_v t))

  let merge_distinct_bits ~topify ~conflate_bottom value t =
    of_om_flags
      (OM_vou.vou_flags_merge_distinct_bits (flags_to_om value) (flags_to_om t))
      (V.merge_distinct_bits ~topify ~conflate_bottom (get_v value) (get_v t))

  let topify_with_origin o t =
    create
      (get_flags t)
      (V.topify_with_origin o (get_v t))

  let anisotropic_cast ~size t =
    of_om_flags
      (OM_vou.vou_flags_anisotropic_cast (flags_to_om t))
      (V.anisotropic_cast ~size (get_v t))

  let singleton_zero = MC_v.of_cvou MC_v.MC.pmv_cvou_zero
  let merge_neutral_element = singleton_zero

  let apply_unspecify_flags removed t v v' (fl', use_filtered) =
    if removed then
      true, of_om_flags fl' (if use_filtered then v' else v)
    else false, t

  let unspecify_escaping_locals ~exact is_local t =
    let v = get_v t in
    let removed, v' =
      match v with
      | V.Top (Base.SetLattice.Top, _) -> true, v
      | V.Map m ->
        let sh = V.M.shape m in
        if MC_v.BS.is_empty sh || MC_v.BS.on_singleton MC_v.is_null_key sh then
          false, v
        else MC_v.unspecify_mc ~exact is_local t v
      | V.Top (Base.SetLattice.Set _, _) ->
        MC_v.unspecify_mc ~exact is_local t v
    in
    apply_unspecify_flags removed t v v'
      (OM_vou.vou_flags_unspecify_escaping_locals exact removed (flags_to_om t))

  let replace_base substitution t =
    let modified, v = V.replace_base substitution (get_v t) in
    modified, if modified then create (get_flags t) v else t

  let reduce_by_initializedness pos v =
    let fl = OM_vou.vou_flags_reduce_by_initializedness pos (flags_to_om v) in
    of_om_flags fl (if pos then get_v v else V.bottom)

  let reduce_by_danglingness pos v =
    let fl = OM_vou.vou_flags_reduce_by_danglingness pos (flags_to_om v) in
    of_om_flags fl (if pos then V.bottom else get_v v)

  let remove_indeterminateness = function
    | C_init_noesc _ as v -> v
    | C_uninit_noesc v | C_uninit_esc v | C_init_esc v -> C_init_noesc v

  let cardinal_estimate v ~size =
    let vcard v = V.cardinal_estimate v ~size in
    match v with
    | C_init_noesc(v) -> vcard v
    | C_uninit_noesc(v) | C_init_esc(v) -> Z.succ (vcard v)
    | C_uninit_esc(v) -> Z.add 2z (vcard v)

end

module V_Offsetmap = struct
  module Params = struct
    let approximation_feedback = true
  end

  include Offsetmap.Make (V_Or_Uninitialized) (Params)

  (* Note: it may be surprising that an offsetmap of top_ival repeated
     on 32 bits gives a state space of size 3^32. Indeed each bit
     belongs to {-1,0,1}. *)
  let cardinal_estimate offsetmap =
    let f (start,stop) (value, size, _) accu =
      let cardinal = V_Or_Uninitialized.cardinal_estimate value ~size in
      (* There are some bottom values bound to offsetmaps, for
         instance before the minimum of absolute valid range, that
         have a cardinal of zero; we ignore them. *)
      let cardinal =
        if Z.is_zero cardinal then Z.one else cardinal
      in
      let cardinalf = CardinalEstimate.of_integer cardinal in
      let repeat = Z.ediv (Z.length start stop) size in
      (* If a value is "cut", we still count it as if it were whole. *)
      let repeat = Z.(max repeat one) in
      let cardinalf_repeated = CardinalEstimate.power cardinalf repeat in
      CardinalEstimate.mul accu cardinalf_repeated
    in
    fold f offsetmap CardinalEstimate.one

  exception NarrowReturnsBottom
  module OffsetmapNarrow = Make_Narrow(struct
      let top = V_Or_Uninitialized.top
      (* Special definition of narrow that catches newly-introduced bottom *)
      let narrow x y =
        let r = V_Or_Uninitialized.narrow x y in
        if V_Or_Uninitialized.is_bottom r then raise NarrowReturnsBottom;
        r
    end)
  let narrow x y =
    try `Value (OffsetmapNarrow.narrow x y)
    with NarrowReturnsBottom -> `Bottom
  let narrow_reinterpret x y =
    try `Value (OffsetmapNarrow.narrow_reinterpret x y)
    with NarrowReturnsBottom -> `Bottom

  (* By default, skip bottom values. *)
  let pretty_generic ?typ ?pretty_v ?(skip_v=V_Or_Uninitialized.is_bottom) =
    pretty_generic ?typ ?pretty_v ~skip_v
end

module Default_offsetmap = struct

  module StringOffsetmaps =
    State_builder.Int_hashtbl
      (V_Offsetmap)
      (struct
        let name = "Cvalue.Default_offsetmap.StringOffsetmaps"
        let dependencies = [ Ast.self ]
        let size = 17
      end)
  let () = Ast.add_monotonic_state StringOffsetmaps.self

  let default_offsetmap base =
    let module MC = Frama_c_verified_cores.Model_core_rocq in
    let val_to_mc = function
      | Base.Invalid -> MC.VInvalid
      | Base.Empty -> MC.VEmpty
      | Base.Known (a, b) -> MC.VKnown (a, b)
      | Base.Unknown (a, k, b) ->
        MC.VUnknown (a, (match k with None -> Z.minus_one | Some m -> m), b)
      | Base.Variable vv ->
        MC.VVariable (vv.Base.weak, vv.Base.min_alloc, vv.Base.max_allocable)
    in
    let kind, validity =
      match base with
      | Base.Allocated (_, _, validity) -> MC.BKAllocated, validity
      | Base.Var (_, validity) -> MC.BKLocal, validity
      | Base.CLogic_Var (_, _, validity) -> MC.BKLogic, validity
      | Base.Null -> MC.BKNull, Base.validity base
      | Base.Absolute _ -> MC.BKAbsolute, Base.validity base
    in
    let bi = {
      MC.bi_kind = kind;
      bi_validity = val_to_mc validity;
      bi_read_only = Base.is_read_only base;
    } in
    let decode_default_offsetmap = function
      | MC.Bottom -> `Bottom
      | MC.Value [] -> `Value V_Offsetmap.empty
      | MC.Value (sl :: _) ->
        let size = Z.succ (Z.sub sl.MC.sl_hi sl.MC.sl_lo) in
        let fl = sl.MC.sl_val.MC.vou_flags in
        let v =
          V_Or_Uninitialized.make ~initialized:fl.MC.v_init ~escaping:fl.MC.v_esc V.bottom
        in
        `Value (V_Offsetmap.create_isotropic ~size v)
    in
    decode_default_offsetmap (MC.default_offsetmap bi)

  let default_contents = Lmap.Bottom
  (* this works because, currently:
     - during the analysis, we merge maps with the same variables (all locals
       are explicitly present)
     - after the analysis, for synthetic results, we merge maps with different
       sets of locals, but is is ok to have missing ones considered as being
       bound to Bottom.
     - for dynamic allocation, the default value is indeed Bottom
  *)

  let name = "Cvalue.Default_offsetmap"

end

module Model = struct

  include
    Lmap.Make_LOffset(V_Or_Uninitialized)(V_Offsetmap)(Default_offsetmap)

  include Make_Narrow(V_Or_Uninitialized)

  let find_indeterminate ?(conflate_bottom=true) state loc =
    find ~conflate_bottom state loc |> V_Or_Uninitialized.inject_or_bottom

  let find ?(conflate_bottom=true) state loc =
    let v = find_indeterminate ~conflate_bottom state loc in
    V_Or_Uninitialized.get_v v

  let add_binding ~exact mem loc v =
    if V_Or_Uninitialized.is_bottom v
    then bottom
    else add_binding ~exact mem loc v

  let add_indeterminate_binding ~exact mem loc v =
    add_binding ~exact mem loc v

  let reduce_previous_binding state l v =
    assert (Locations.cardinal_zero_or_one l);
    let v = V_Or_Uninitialized.initialized v in
    add_binding ~exact:true state l v

  let reduce_indeterminate_binding state l v =
    assert (Locations.cardinal_zero_or_one l);
    add_binding ~exact:true state l v

  (* Overwrites the definition of add_binding coming from Lmap, with a
     signature change. *)
  let add_binding ~exact acc loc value =
    add_binding ~exact acc loc (V_Or_Uninitialized.initialized value)

  let uninitialize_blocks_locals blocks state =
    List.fold_left
      (fun acc block -> remove_variables block.blocals acc) state blocks

  let cardinal_estimate state =
    match state with
    | Bottom -> CardinalEstimate.zero
    | Top -> CardinalEstimate.infinite
    | Map(m) ->
      let count = ref (CardinalEstimate.one) in
      let f _ offsetmap =
        let offsetmap_card = V_Offsetmap.cardinal_estimate offsetmap in
        count := CardinalEstimate.mul !count offsetmap_card
      in
      iter f m;
      !count
end
