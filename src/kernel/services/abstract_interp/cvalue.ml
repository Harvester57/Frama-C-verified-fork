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

  exception Not_based_on_null

  let project_ival m =
    try
      let k, v = find_lonely_key m in
      if not (Base.is_null k)
      then raise Not_based_on_null
      else v
    with Not_found -> raise Not_based_on_null

  let is_arithmetic m =
    try let base, _ = find_lonely_key m in Base.is_null base
    with Not_found -> false

  let project_ival_bottom m =
    if is_bottom m then Ival.bottom else project_ival m

  let project_float v =
    Ival.project_float (project_ival v)

  let is_imprecise v =
    match v with
    | Top _ -> true
    | _ -> false

  let is_topint v = equal top_int v

  let is_bottom v = equal bottom v

  let is_isotropic v =
    match v with
    | Top _ -> true
    | Map _ -> is_topint v || is_bottom v || is_zero v

  let contains_zero loc =
    let offset_contains_zero base offset =
      if Base.is_null base
      then Ival.contains_zero offset
      else
        let bits_offset = Ival.scale (Bit_utils.sizeofchar()) offset in
        not Base.(is_valid_offset Any_pointer base bits_offset)
    in
    Addresses.Bytes.exists offset_contains_zero loc

  let contains_non_zero v =
    not ((equal v bottom) || (is_zero v))

  let of_char c = inject_ival (Ival.of_int (Char.code c))

  let of_int64 i = inject_ival (Ival.of_int64 i)

  let inject_int (v:Z.t) =
    inject_ival (Ival.inject_singleton v)

  let inject_float f =
    inject_ival (Ival.inject_float f)

  let interp_boolean ~contains_zero ~contains_non_zero =
    match contains_zero, contains_non_zero with
    | true, true -> zero_or_one
    | true, false -> singleton_zero
    | false, true -> singleton_one
    | false, false -> bottom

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

  let backward_rel_int_left op l r =
    match l with
    | Top _  -> l
    | Map m1 ->
      try
        let k,v2 = find_lonely_key r in
        let v1 = find_or_bottom k m1 in
        let v1' = Ival.backward_comp_int_left op v1 v2 in
        let r = add k v1' l in
        if (not (Base.equal k Base.null)) && (op = Rge || op = Rgt)
        then diff_if_one r singleton_zero
        else r
      with Not_found -> l

  (* More aggressive reduction by relational pointer operators. This version
     assumes that \pointer_comparable alarms have been emitted, and that
     we want to reduce by them. For example, &a < &b reduces to bottom,
     which might be problematic if &a and &b have been cast to uintptr_t *)
  let _backward_rel_int_left op l r =
    let debug = false in
    (* Pointwise operation on the base [b], bound to [il] in [l] *)
    let aux_base b il acc =
      let ir = find b r in
      if Ival.is_bottom ir then acc
      else
        let il' = Ival.backward_comp_int_left op il ir in
        if not (Ival.is_bottom il')
        then add b il' acc
        else acc
    in
    if true then
      fold_topset_ok aux_base l bottom
    else (* Complicated version that accepts comparisons 0 < &p *)
      try
        let il, pl = split Base.null l in
        let ir, pr = split Base.null r in
        let zl = Ival.contains_zero il in
        let zr = Ival.contains_zero ir in
        let il' = Ival.backward_comp_int_left op il ir in
        let pl' = fold_topset_ok aux_base pl bottom in
        (* i1' and p1' are pointwise application of the comparison operator,
           and will be in the result in all cases. *)
        if debug then Kernel.result "%a %a %a %a %a -> %a %a"
            Ival.pretty il pretty pl Printer.pp_relation op Ival.pretty ir pretty pr
            Ival.pretty il' pretty pl';
        match op, zl, zr with
        | (Rle | Rlt), false, _ (*  il       + pl <~ (ir + ?0) + pr *)
        | (Rge | Rgt), _, false (* (il + ?0) + pl >~  ir       + pr *) ->
          add Base.null il' pl'
        | (Rle | Rlt), true, _ -> (* 0 + il + pl <~ ir + pr *)
          if is_bottom pr then
            add Base.null il' pl'
          else
            (* also keep the NULL pointer, that compares less than pr *)
            add Base.null (Ival.join Ival.zero il') pl'
        | (Rge | Rgt), _, true -> (* il + pl >~ 0 + pr *)
          (* keep all of pl, as they are all greater than 0; this includes pl'*)
          add Base.null il' pl
        | _ -> assert false
      with Error_Top -> l

  let backward_comp_int_left op l r =
    match op with
    | Rneq -> diff_if_one l r
    | Req -> narrow l r
    | Rle | Rlt | Rge | Rgt -> backward_rel_int_left op l r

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

  let inject_comp_result = function
    | True -> singleton_one
    | False -> singleton_zero
    | Unknown -> zero_or_one

  let forward_rel_int ~signed op e1 e2 =
    try
      let k1,v1 = find_lonely_key e1 in
      let k2,v2 = find_lonely_key e2 in
      if Base.equal k1 k2 then
        Ival.forward_comp_int op v1 v2
      else begin
        if signed then
          Unknown
        else begin
          (* k1 -> v1, k2 -> v2, k1 <> k2 *)
          let e1_zero = equal e1 singleton_zero in
          let e2_zero = equal e2 singleton_zero in
          if (e1_zero && (op = Rle || op = Rlt))
          || (e2_zero && (op = Rge || op = Rgt))
          then True (* if e1/e2 is NULL, then e2/e1 is a pointer *)
          else
          if (e2_zero && (op = Rle || op = Rlt))
          || (e1_zero && (op = Rge || op = Rgt))
          then False
          else Unknown
        end
      end
    with Not_found -> Unknown

  let forward_eq_int e1 e2 =
    if (equal e1 e2) && (cardinal_zero_or_one e1)
    then True
    else if intersects e1 e2
    then Unknown
    else False

  let forward_comp_int ~signed op v1 v2 =
    match op with
    | Req -> forward_eq_int v1 v2
    | Rneq -> inv_truth (forward_eq_int v1 v2)
    | Rle | Rge | Rlt | Rgt -> forward_rel_int ~signed op v1 v2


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

  (* Auxiliary functions for cast and reinterpration to an integer type.
     [on_null] is the function to apply on the numerical part. *)
  let to_int on_null ~size ~signed v =
    let integer_part, pointer_part = split Base.null v in
    let integer_part'= on_null ~size ~signed integer_part in
    (* no_garble indicates that we do _not_ create a (new) garbled mix *)
    let no_garble =
      Z.geq size (Z.of_int (Bit_utils.sizeofpointer ())) ||
      is_bottom pointer_part || is_imprecise pointer_part
    in
    if no_garble && integer_part' == integer_part then
      v (* both pointer and integer part are unchanged *)
    else
      let v = join (inject_ival integer_part') pointer_part in
      if no_garble then v else topify Origin.Arith v

  let cast_int_to_int ~size ~signed v =
    to_int Ival.cast_int_to_int ~size ~signed v

  let reinterpret_as_int ~signed ~size v =
    to_int Ival.reinterpret_as_int ~size ~signed v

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
  let sub_untyped_pointwise = sub_pointwise

  (* compute [e1+factor*e2] using C semantic for +, i.e.
     [ptr+v] is [add_untyped sizeof_in_octets( *ptr) ptr v]. This function
     handles simultaneously PlusA, MinusA, PlusPI, MinusPI and sometimes
     MinusPP, by setting [factor] accordingly. This is more precise than
     having multiple functions, as computations such as
     [(int)&t[1] - (int)&t[2]] would not be treated precisely otherwise. *)
  let add_untyped ~origin ~factor e1 e2 =
    try
      if Z.(equal factor minus_one)
      then
        (* Either e1 and e2 have the same base, and it's a subtraction
           of pointers, or e2 is really an integer *)
        let b1, o1 = Addresses.Bytes.find_lonely_key e1 in
        let b2, o2 = Addresses.Bytes.find_lonely_key e2 in
        if Base.compare b1 b2 <> 0 then raise Not_found;
        inject_ival (Ival.sub_int o1 o2)
      else begin
        if not Z.(equal factor one) then
          raise Not_found (* cannot multiply a pointer *);
        try
          Addresses.Bytes.shift (project_ival_bottom e2) e1
        with Not_based_on_null  ->
        try (* On the off chance that someone writes [i+(int)&p]... *)
          Addresses.Bytes.shift (project_ival_bottom e1) e2
        with Not_based_on_null ->
          topify origin (join e1 e2)
      end
    with Not_found ->
    (* we end up here if the only way left to make this
       addition is to convert e2 to an integer *)
    try
      let right = Ival.scale factor (project_ival_bottom e2)
      in Addresses.Bytes.shift right e1
    with Not_based_on_null  -> (* from [project_ival] *)
      topify origin (join e1 e2)

  (* Under-approximating variant of add_untyped. Takes two
     under-approximation, and returns an under-approximation.*)
  let add_untyped_under ~factor e1 e2 =
    if Z.(equal factor minus_one)
    then
      (* Note: we could do a "link" for each pair of matching bases in
         e1 and e2, so this is an underapproximation in the most
         common case. *)
      try
        let b1, o1 = Addresses.Bytes.find_lonely_key e1 in
        let b2, o2 = Addresses.Bytes.find_lonely_key e2 in
        if Base.compare b1 b2 <> 0 then bottom
        else inject_ival (Ival.sub_int_under o1 o2)
      with Not_found -> bottom
    else if Z.(equal factor one)
    then
      try Addresses.Bytes.shift_under (project_ival_bottom e2) e1
      with Not_based_on_null -> bottom
    else
      try
        let right = Ival.scale factor (project_ival_bottom e2) in
        Addresses.Bytes.shift_under right e1
      with Not_based_on_null -> bottom
  ;;

  let div e1 e2 =
    arithmetic_function Ival.div e1 e2

  let c_rem e1 e2 =
    arithmetic_function Ival.c_rem e1 e2

  let mul e1 e2 =
    arithmetic_function Ival.mul e1 e2

  let shift_left e1 e2 =
    arithmetic_function Ival.shift_left e1 e2

  let bitwise_xor v1 v2 =
    arithmetic_function Ival.bitwise_xor v1 v2

  let bitwise_or v1 v2 =
    if equal singleton_zero v1 then v2
    else if equal singleton_zero v2 then v1
    else if equal v1 v2 && cardinal_zero_or_one v1 then v1
    else
      arithmetic_function Ival.bitwise_or v1 v2

  let bitwise_and v1 v2 =
    if equal v1 v2 && cardinal_zero_or_one v1 then v1
    else
      let f i1 i2 = Ival.bitwise_and i1 i2 in
      arithmetic_function f v1 v2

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
    try
      let i = project_ival_bottom v in
      false, inject_ival (Ival.extract_bits ~start ~stop ~size i)
    with Not_based_on_null ->
      if is_imprecise v
      then false, v
      else
        (* Keep precision if we are reading all the bits of an address *)
        let ptr_size =
          Z.of_int (Cil.bitsSizeOfInt (Machine.uintptr_kind ()))
        in
        if Z.equal start Z.zero &&
           Z.equal (Z.succ stop) ptr_size &&
           Z.equal size ptr_size
        then false, v
        else true, topify origin v

  (* Computes [e * 2^factor]. Auxiliary function for foo_endian_merge_bits *)
  let shift_left_by_integer ~topify:origin factor v =
    try
      let i = project_ival_bottom v in
      inject_ival (Ival.scale (Z.two_power factor) i)
    with
    | Not_based_on_null  ->
      if Z.is_zero factor
      then v
      else topify origin v
    | Z.Overflow -> top_int

  let restrict_topint_to_size value size =
    if is_topint value
    then inject_ival (Ival.create_all_values ~signed:false ~size)
    else value

  let shift_bits ~topify ~offset ~size v =
    let v = restrict_topint_to_size v (Z.to_int size) in
    shift_left_by_integer ~topify offset v

  let merge_distinct_bits ~topify:origin ~conflate_bottom value acc =
    if is_bottom acc || is_bottom value
    then
      if conflate_bottom
      then bottom
      else topify origin (join acc value)
    else
      add_untyped ~origin ~factor:Z.one value acc

  (* neutral value for foo_endian_merge_bits *)
  let merge_neutral_element = singleton_zero

  let all_values ~size v =
    if Z.is_zero size then true
    else
      try
        let i = project_ival v in
        Ival.all_values ~size i
      with Not_based_on_null ->
        false

  let anisotropic_cast ~size v =
    if all_values ~size v then top_int else v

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

  (* Note: there is a "cartesian product" of the escape and init flags
     in the constructors, instead of having a tuple or two sum types,
     for performance reasons: this avoids an indirection. *)
  type t =
    | C_uninit_esc of V.t
    | C_uninit_noesc of V.t
    | C_init_esc of V.t
    | C_init_noesc of V.t

  let make ~initialized ~escaping v =
    match initialized, escaping with
    | true, false  -> C_init_noesc v
    | true, true   -> C_init_esc v
    | false, false -> C_uninit_noesc v
    | false, true  -> C_uninit_esc v

  let mask_init = 2
  let mask_noesc = 1

  external get_flags : t -> int = "caml_obj_tag" [@@noalloc]

  let is_initialized v = (get_flags v land mask_init) <> 0
  let is_noesc v = (get_flags v land mask_noesc) <> 0

  let get_v = function
    | C_uninit_esc  v
    | C_uninit_noesc v
    | C_init_esc v
    | C_init_noesc v -> v

  let is_indeterminate = function
    | C_init_noesc _ -> false
    | _ -> true

  let create : int -> V.t -> t = fun flags v ->
    match flags with
    | 0 -> C_uninit_esc v
    | 1 -> C_uninit_noesc v
    | 2 -> C_init_esc v
    | 3 -> C_init_noesc v
    | _ -> assert false

  (* let (==>) = (fun x y -> (not x) || y) *)

  type widen_hint = V.widen_hint
  let widen ?size ?hint t1 t2 =
    (* Verified drop-in (Offsetmap_core, issue #6): widen initialization and
       escaping flags via Offsetmap_core_rocq.vou_widen so t1's flags are
       never dropped. *)
    let module OM = Frama_c_verified_cores.Offsetmap_core_rocq in
    let flags_of t =
      let f = get_flags t in
      { OM.v_init = (f land 2) <> 0; v_esc = (f land 1) = 0 }
    in
    let w = OM.vou_widen
        { OM.vou_flags = flags_of t1; vou_val = OM.VZero }
        { OM.vou_flags = flags_of t2; vou_val = OM.VZero }
    in
    let fl =
      (if w.OM.vou_flags.OM.v_init then 2 else 0)
      lor (if w.OM.vou_flags.OM.v_esc then 0 else 1)
    in
    create fl (V.widen ?size ?hint (get_v t1) (get_v t2))

  let equal t1 t2 =
    (get_flags t1) = (get_flags t2) &&
    V.equal (get_v t1) (get_v t2)

  let join t1 t2 =
    create
      ((get_flags t1) land (get_flags t2))
      (V.join (get_v t1) (get_v t2))

  let narrow t1 t2 =
    create
      ((get_flags t1) lor (get_flags t2))
      (V.narrow (get_v t1) (get_v t2))

  let link t1 t2 =
    create
      ((get_flags t1) land (get_flags t2))
      (V.link (get_v t1) (get_v t2))

  let meet t1 t2 =
    create
      ((get_flags t1) lor (get_flags t2))
      (V.meet (get_v t1) (get_v t2))

  let map f v = create (get_flags v) (f (get_v v))
  let map2 f v1 v2 =
    create ((get_flags v1) land (get_flags v2)) (f (get_v v1) (get_v v2))

  let bottom = C_init_noesc V.bottom
  let top = C_uninit_esc V.top
  let top_opt = Some top

  let is_bottom = equal bottom

  let uninitialized = C_uninit_noesc V.bottom
  let initialized v = C_init_noesc v

  let inject_or_bottom = function
    | `Bottom -> bottom
    | `Value v -> v

  let is_included t1 t2 =
    (*    (t2.initialized ==> t1.initialized) &&
          (t2.no_escaping_adr ==> t1.no_escaping_adr) &&
          V.is_included t1.v t2.v
    *)
    let flags1 = get_flags t1 in
    let flags2 = get_flags t2 in
    (lnot flags2) lor flags1 = -1 &&
    V.is_included (get_v t1) (get_v t2)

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
    match t with
      C_init_noesc v -> V.cardinal_zero_or_one v
    | C_init_esc v | C_uninit_noesc v -> V.is_bottom v
    | C_uninit_esc _ -> false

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
    create (get_flags t) v

  let shift_bits ~topify ~offset ~size t =
    create
      (get_flags t)
      (V.shift_bits ~topify ~offset ~size (get_v t))

  let merge_distinct_bits ~topify ~conflate_bottom value t =
    create
      ((get_flags t) land (get_flags value))
      (V.merge_distinct_bits ~topify ~conflate_bottom (get_v value) (get_v t))

  let topify_with_origin o t =
    create
      (get_flags t)
      (V.topify_with_origin o (get_v t))

  let anisotropic_cast ~size t =
    create
      (get_flags t)
      (V.anisotropic_cast ~size (get_v t))

  let singleton_zero = C_init_noesc (V.singleton_zero)
  let merge_neutral_element = singleton_zero

  let unspecify_escaping_locals ~exact is_local t =
    let flags = get_flags t in
    let v = get_v t in
    let removed, v' = V.remove_escaping_locals is_local v in
    let t' =
      if removed then
        let flags = flags land mask_init (* add escaping flag *) in
        (* perform a strong escaping if [exact] holds. Otherwise, [v']
           is included in [v] by definition, so we just add the flag to [v]. *)
        if exact then create flags v' else create flags v
      else t (* no update needed *)
    in
    removed, t'

  let replace_base substitution t =
    let modified, v = V.replace_base substitution (get_v t) in
    modified, if modified then create (get_flags t) v else t

  let reduce_by_initializedness pos v =
    if pos then
      meet v (C_init_esc V.top)
    else
      meet v (C_uninit_noesc V.bottom)

  let reduce_by_danglingness pos v =
    if pos then
      narrow v (C_init_esc V.bottom)
    else
      narrow v (C_uninit_noesc V.top)

  let remove_indeterminateness = function
    | C_init_noesc _ as v -> v
    | (C_uninit_noesc v | C_uninit_esc v | C_init_esc v) -> C_init_noesc v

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
    let aux validity v =
      match V_Offsetmap.size_from_validity validity with
      | `Bottom -> `Bottom
      | `Value size -> `Value (V_Offsetmap.create_isotropic ~size v)
    in
    match base with
    | Base.Allocated (_, _, validity) ->
      aux validity V_Or_Uninitialized.bottom
    | Base.Var (_, validity) | Base.CLogic_Var (_, _, validity) ->
      aux validity V_Or_Uninitialized.uninitialized
    | Base.Null | Base.Absolute _ ->
      aux (Base.validity base) V_Or_Uninitialized.bottom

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
