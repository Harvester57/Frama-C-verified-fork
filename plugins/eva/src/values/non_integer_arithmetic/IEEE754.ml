(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Eva_ast
open Field



include IEEE754_sig
type 'f format = 'f Typed_float.format

module Make (Model : Modeling) = struct

  include Model

  type context = Context.t

  type 'f representation =
    { exact    : exact
    ; absolute : absolute
    ; relative : relative
    ; format   : 'f format
    }

  (* When computing backward operations, the Eva engine provides an abstract
     value representing the result of the operation. For logical expressions,
     the only provided value is the integer 0, meaning in C that the
     expression is false. However, the abstraction built here only handles
     floating point. Thus, to be able to handle backward operations on
     logical expressions, the constructor False is provided to represent
     the integer 0 in case it encodes that a logical expression is false. *)
  type value =
    | Top   : value
    | False : value
    | Repr  : 'f representation -> value

  let pretty fmt = function
    | False -> Format.fprintf fmt "{ 0 }"
    | Top -> Format.pp_print_string fmt Utf8_logic.top
    | Repr r ->
      Format.fprintf fmt "@[<v0>" ;
      Format.fprintf fmt "Real     : @[<h>%a@]@ " Exact.pretty    r.exact    ;
      Format.fprintf fmt "Absolute : @[<h>%a@]@ " Absolute.pretty r.absolute ;
      Format.fprintf fmt "Relative : @[<h>%a@]@ " Relative.pretty r.relative ;
      Format.fprintf fmt "Format : %a" Typed_float.pretty_format r.format ;
      Format.fprintf fmt "@]"

  let hash = function
    | False -> 0
    | Top -> 1
    | Repr r ->
      let format   = Hashtbl.hash  r.format   in
      let exact    = Exact.hash    r.exact    in
      let absolute = Absolute.hash r.absolute in
      let relative = Relative.hash r.relative in
      2 + Hashtbl.hash (format, exact, absolute, relative)

  let copy = function
    | False -> False
    | Top -> Top
    | Repr r ->
      let exact    = Exact.copy    r.exact    in
      let absolute = Absolute.copy r.absolute in
      let relative = Relative.copy r.relative in
      let format   = r.format in
      Repr { exact ; absolute ; relative ; format }

  let compare l r =
    match l, r with
    | False, False | Top, Top -> 0
    | False, _ | _, Top -> -1
    | _, False | Top, _ ->  1
    | Repr l, Repr r ->
      let conclude_they_are_equal = 0 in
      let ( let= ) c f = if c = 0 then f `Eq else c in
      let= `Eq = Typed_float.compare_format l.format r.format in
      let= `Eq = Exact.compare    l.exact    r.exact    in
      let= `Eq = Absolute.compare l.absolute r.absolute in
      let= `Eq = Relative.compare l.relative r.relative in
      conclude_they_are_equal

  let structural_descr =
    let open Structural_descr in
    let exact    = Exact.packed_descr    in
    let absolute = Absolute.packed_descr in
    let relative = Relative.packed_descr in
    let format = t_sum [| [||] ; [||] |] |> pack in
    let repr = t_record [| exact ; absolute ; relative ; format |] in
    t_sum [| [||] ; [||] ; [| pack repr |] |]

  module Type = struct
    type t = value
    let name = name
    let reprs = [ False ; Top ]
    let rehash = Datatype.identity
    let mem_project = Datatype.never_any_project
    let structural_descr = structural_descr
    let pretty = pretty
    let hash = hash
    let copy = copy
    let compare = compare
    let equal = Datatype.from_compare
  end

  include Datatype.Make (Type)
  let context = Abstract_context.Leaf (module Context)
  let key : t Abstract_value.key =
    let key_name = Format.sprintf "IEEE754(%s)" name in
    Structure.Key_Value.create_key key_name

  let resolve context computation =
    let context = Abstract_value.(context.from_domains) in
    Computation.resolve context computation

  let map  = Computation.map
  let lift = Computation.return

  let exact    repr = map (fun r -> r.exact   ) repr
  let absolute repr = map (fun r -> r.absolute) repr
  let relative repr = map (fun r -> r.relative) repr
  let format   repr = map (fun r -> r.format  ) repr
  let approx   repr = Exact.(exact repr + absolute repr)

  let format_of_fkind = function
    | Cil_types.FFloat      -> Format Single
    | Cil_types.FFloat32    -> Format Float32
    | Cil_types.FFloat64    -> Format Float64
    | Cil_types.FDouble     -> Format Double
    | Cil_types.FLongDouble ->
      Kernel.warning ~wkey:Kernel.wkey_long_double
        "%s does not support the long double format.\
         It will instead use the double format."
        name ;
      Format Double



  let reduce_absolute exact absolute relative =
    let open Computation.Operators in
    if do_reduce_absolute_with_relative () then
      if not Relative.(equal relative zero) then
        let+ computed = recompute_absolute ~exact ~relative in
        let reduced = Absolute.narrow absolute computed in
        Eval.Bottom.non_bottom reduced
      else Computation.return Absolute.zero
    else Computation.return absolute

  let reduce_relative exact absolute relative =
    let open Computation.Operators in
    if do_reduce_relative_with_absolute () then
      if not Absolute.(equal absolute zero) then
        let+ computed = recompute_relative ~exact ~absolute in
        let reduced = Relative.narrow relative computed in
        Eval.Bottom.non_bottom reduced
      else Computation.return Relative.zero
    else Computation.return relative

  let make exact absolute' relative' format =
    let open Computation.Operators in
    if not Exact.(equal exact top) then
      let* absolute = reduce_absolute exact absolute' relative' in
      let+ relative = reduce_relative exact absolute' relative' in
      Repr { exact ; absolute ; relative ; format }
    else Computation.return Top



  (* Returns the unit in the last place of the given format if the input
     interval [ lower ; upper ] contains normalized numbers.
     Returns zero otherwise. *)
  let machine_epsilon format lower upper =
    let epsilon = Typed_float.unit_in_the_last_place_of ~format in
    let epsilon = Scalar.of_float (Typed_float.to_float epsilon) in
    let in_pos_range = Scalar.(epsilon <= upper) in
    let in_neg_range = Scalar.(lower <= neg epsilon) in
    if in_pos_range || in_neg_range then epsilon else Scalar.zero

  (* Returns the smallest denormalized number in the given format if the input
     interval [ lower ; upper ] contains denormalized numbers.
     Returns zero otherwise. *)
  let machine_delta format lower upper =
    let epsilon = Typed_float.unit_in_the_last_place_of ~format in
    let epsilon = Scalar.of_float (Typed_float.to_float epsilon) in
    let delta = Typed_float.smallest_denormal_float_of ~format in
    let delta = Scalar.of_float (Typed_float.to_float delta) in
    let in_neg_range = Scalar.(lower <= neg epsilon && neg epsilon <= upper) in
    let in_pos_range = Scalar.(lower <= epsilon && epsilon <= upper) in
    if in_pos_range || in_neg_range then delta else Scalar.zero

  let abs_exact_bounds approx =
    let { lower ; upper } = Exact.bounds approx in
    let lower' = Scalar.abs lower in
    let upper' = Scalar.abs upper in
    if Scalar.(lower <= zero && zero <= upper)
    then Scalar.{ lower = zero ; upper = max lower' upper' }
    else Scalar.{ lower = min lower' upper' ; upper = max lower' upper' }

  (* Returns upper bounds of the elementary rounding errors introduced by a
     correctly rounded expression in a given format based on its absolute
     floating point bounds.

     Denote r = [l ; u] the lower (resp upper) bound of the absolute value
     of the given floating point computation. Denote ε either the unit in the
     last place if r contains normalized numbers or zero otherwise. Denote δ
     either the smallest denormalized if r contains denormalized numbers or
     zero otherwise.

     The absolute elementary rounding error bound is max (2 ^ ⌊log₂ u⌋ × ε, δ)
     The relative elementary rounding error bound is max (λ × ε, δ / l) where
     λ is equal to (2 ^ ⌊log₂ l⌋) / l if l and u share the same exponent and
     one otherwise. *)
  let nc_fmt_of_format : type f. f format -> Eva_ext_numerors.fmt = function
    | Single | Float32 -> Eva_ext_numerors.F32
    | Double | Float64 -> Eva_ext_numerors.F64

  let q_bounds b =
    Model.to_q b.lower, Model.to_q b.upper

  let elementary expr format approx =
    let open Computation.Operators in
    let max_float = Typed_float.largest_finite_float_of ~format in
    let max_float = Typed_float.to_float max_float |> Scalar.of_float in
    let { lower ; upper } = abs_exact_bounds approx in
    if Scalar.(upper <= max_float) then
      (* Numerors_core (#130): compute elementary absolute bound via verified
         core, avoiding Scalar.log2 0 crash when upper = 0. *)
      let fm = nc_fmt_of_format format in
      let abs_q =
        Eva_ext_numerors.elementary_abs_bound fm (Model.to_q lower) (Model.to_q upper)
      in
      let absolute = Model.of_q abs_q in
      let* absolute = new_absolute_elementary_error expr absolute in
      if Scalar.(zero < lower) then
        let machine_epsilon = machine_epsilon format lower upper in
        let machine_delta = machine_delta format lower upper in
        let same_exponent = Scalar.log2 lower = Scalar.log2 upper in
        let significant n = Scalar.(pow2 (log2 n).lower / n) in
        let ufp = if same_exponent then significant lower else Scalar.one in
        let epsilon = Scalar.(ufp * machine_epsilon) in
        let delta = Scalar.(if machine_delta = zero then zero else one) in
        (* Numerors_core (#131): subnormal results (lower < 2^-1022) have
           nonzero abs_q / lower relative bound; do not collapse relative to 0
           which would otherwise zero out absolute in reduce_absolute. *)
        let subnormal_rel =
          let lq = Model.to_q lower in
          if Q.gt abs_q Q.zero && Q.gt lq Q.zero
          then Model.of_q (Q.div abs_q lq)
          else Scalar.zero
        in
        let relative = Scalar.max (Scalar.max epsilon delta) subnormal_rel in
        let+ relative = new_relative_elementary_error expr relative in
        absolute, relative
      else Computation.return (absolute, Relative.top)
    else Computation.return (Absolute.top, Relative.top)

  let elementary expr format approx =
    let open Computation.Operators in
    let elementary = elementary expr format approx in
    let absolute = let+ elementary in fst elementary in
    let relative = let+ elementary in snd elementary in
    absolute, relative

  let add_elementary expr exact approx absolute relative format =
    let open Computation.Operators in
    let e_absolute, e_relative = elementary expr format approx in
    let* absolute = Absolute.(absolute + e_absolute) in
    let* relative = Relative.(relative * (lift one + e_relative) - lift one) in
    make exact absolute relative format

  let no_elementary exact absolute relative format =
    let open Computation.Operators in
    let* absolute and* relative = Relative.(relative - lift one) in
    make exact absolute relative format



  let contains_pos_inf r =
    let upper = Exact.upper r in
    Scalar.(upper = pos_inf)

  let contains_neg_inf r =
    let lower = Exact.lower r in
    Scalar.(lower = neg_inf)

  let contains_an_inf r =
    contains_pos_inf r || contains_neg_inf r

  let contains_zero r =
    let { lower ; upper } = Exact.bounds r in
    Scalar.(lower <= zero && zero <= upper)

  [@@@warning "-32"]
  let is_zero r =
    let { lower ; upper } = Exact.bounds r in
    Scalar.(lower = zero && upper = zero)

  let is_power_of_two r =
    let { lower ; upper } = Exact.bounds r in
    let is_power_of_two f = Scalar.(pow2 (log2 (abs f)).lower = abs f) in
    Scalar.(lower = upper && (lower = zero || is_power_of_two lower))

  module NaN = struct

    let ( + ) l r =
      let open Computation.Operators in
      let+ l = exact l and+ r = exact r in
      (contains_pos_inf l && contains_neg_inf r) ||
      (contains_neg_inf l && contains_pos_inf r)

    let ( - ) l r =
      let open Computation.Operators in
      let+ l = exact l and+ r = exact r in
      (contains_pos_inf l && contains_pos_inf r) ||
      (contains_neg_inf l && contains_neg_inf r)

    let ( * ) l r =
      let open Computation.Operators in
      let+ l = exact l and+ r = exact r in
      (contains_an_inf l && contains_zero r) ||
      (contains_zero l && contains_an_inf r)

    let ( / ) l r =
      let open Computation.Operators in
      let+ l = exact l and+ r = exact r in
      (contains_an_inf l && contains_an_inf r) ||
      (contains_zero l && contains_zero r)

  end



  type 'f element = 'f representation computation
  type unary = Unary : 'f element -> unary

  let ( let@ ) computation step =
    let open Computation.Operators in
    let* value = computation in
    match value with
    | Top -> lift Top
    | False -> lift Top
    | Repr r -> step (Unary (lift r))

  let neg computation =
    let open Computation.Operators in
    let@ Unary  x = computation in
    let* exact    = Exact.neg    (exact    x) in
    let* absolute = Absolute.neg (absolute x) in
    let* relative = relative x and* format = format x in
    make exact absolute relative format

  let sqrt computation =
    let open Computation.Operators in
    let@ Unary x = computation in
    let* lower = Exact.(exact x |> map lower) in
    if Scalar.(lower >= zero) then
      let* format  = format x in
      let* result  = Exact.sqrt (exact x) in
      let* expr    = let+ x = exact x in Sqrt x in
      let* approx  = Exact.sqrt (approx x) in
      let relative = Relative.(sqrt (lift one + relative x)) in
      if do_reduce_absolute_with_relative () then
        let* relative' = Relative.(relative - lift one) in
        let absolute = recompute_absolute ~exact:result ~relative:relative' in
        add_elementary expr result approx absolute relative format
      else
        (* Numerors_core (#135): compute verified sqrt bounds via NC.sqrt_v
           (scales propagated absolute error by sqrt(x), not x). *)
        let* ex_b = map Exact.bounds (exact x) in
        let* ab_b = map Absolute.bounds (absolute x) in
        match
          Eva_ext_numerors.sqrt_v_bounds (nc_fmt_of_format format)
            ~exact:(q_bounds ex_b) ~absolute:(q_bounds ab_b)
        with
        | Some (_ex_q, (alo, ahi), (rlo, rhi)) ->
          let abs_v = Absolute.between (Model.of_q alo) (Model.of_q ahi) in
          let* rel_v = relative in
          let nc_rel = Relative.between (Model.of_q rlo) (Model.of_q rhi) in
          let rel_v =
            match Relative.narrow rel_v nc_rel with
            | `Value r -> r
            | `Bottom -> nc_rel
          in
          make result abs_v rel_v format
        | None ->
          let imprecise = Absolute.(absolute x / exact x) in
          let imprecise = Absolute.(sqrt (lift one + imprecise) - lift one) in
          let absolute = Absolute.(lift result * imprecise) in
          add_elementary expr result approx absolute relative format
    else Computation.return Top



  type binary = Binary : 'f binary_elements -> binary
  and 'f binary_elements = 'f format * 'f element * 'f element

  let ( let@ ) (left, right) step =
    let open Computation.Operators in
    let* left and* right in
    match left, right with
    | Top, _ | _, Top -> lift Top
    | False, _ | _, False -> lift Top
    | Repr left, Repr right ->
      match Typed_float.same_format left.format right.format with
      | Yes format -> step (Binary (format, lift left, lift right))
      | No -> lift Top

  let a_x_plus_b_y_over_x_plus_y ~a ~x ~b ~y result =
    if contains_zero result then Relative.(lift top)
    else a_x_plus_b_y_over_x_plus_y ~a ~x ~b ~y

  type order = LT | EQ | GT

  let compare_scalar l r =
    let c = Scalar.compare l r in
    if c = 0 then EQ else if c > 0 then GT else LT

  let rec sterbenz_lemma x y =
    match Scalar.(compare_scalar x zero, compare_scalar y zero) with
    | EQ, _ | _, EQ -> true
    | LT, GT | GT, LT -> false
    | LT, LT -> sterbenz_lemma (Scalar.neg x) (Scalar.neg y)
    | GT, GT when Scalar.(x = y) ->  true
    | GT, GT when Scalar.(x <= y) -> sterbenz_lemma y x
    | GT, GT -> Scalar.(y / two <= x && x <= two * y)

  let is_linear_exact l r =
    let open Computation.Operators in
    let* l = Exact.(map bounds l) in
    let+ r = Exact.(map bounds r) in
    (* Numerors_core (#139): verified Sterbenz condition rejecting zero endpoints. *)
    Eva_ext_numerors.is_linear_exact (q_bounds l) (q_bounds r)

  let is_addition_exact l r =
    is_linear_exact (approx l) (Exact.neg (approx r))

  let is_subtraction_exact l r =
    is_linear_exact (approx l) (approx r)

  let ( + ) l r =
    let open Computation.Operators in
    let@ Binary (format, l, r) = l, r in
    let* result_is_nan = NaN.(l + r) in
    if not result_is_nan then
      let* result = Exact.(exact l + exact r) in
      let* a = Relative.(lift one + relative l) and* x = exact l in
      let* b = Relative.(lift one + relative r) and* y = exact r in
      let relative = a_x_plus_b_y_over_x_plus_y ~a ~x ~b ~y result in
      let absolute = Absolute.(absolute l + absolute r) in
      let* exactly_computed = is_addition_exact l r in
      if not exactly_computed then
        let* expr = let+ l = exact l and+ r = exact r in Add (l, r) in
        let* approx = Exact.(approx l + approx r) in
        add_elementary expr result approx absolute relative format
      else no_elementary result absolute relative format
    else Computation.return Top

  let ( - ) l r =
    let open Computation.Operators in
    let@ Binary (format, l, r) = l, r in
    let* result_is_nan = NaN.(l - r) in
    if not result_is_nan then
      let* result = Exact.(exact l - exact r) in
      let* a = Relative.(lift one + relative l) in
      let* b = Relative.(lift one + relative r) in
      let* x = exact l and* y = Exact.neg (exact r) in
      let relative = a_x_plus_b_y_over_x_plus_y ~a ~x ~b ~y result in
      let absolute = Absolute.(absolute l - absolute r) in
      let* exactly_computed = is_subtraction_exact l r in
      if not exactly_computed then
        let* expr = let+ l = exact l and+ r = exact r in Sub (l, r) in
        let* approx = Exact.(approx l - approx r) in
        add_elementary expr result approx absolute relative format
      else no_elementary result absolute relative format
    else Computation.return Top

  let ( * ) l r =
    let open Computation.Operators in
    let@ Binary (format, l, r) = l, r in
    let* result_is_nan = NaN.(l * r) in
    if not result_is_nan then
      let* result = Exact.(exact l * exact r) in
      let from_l = Absolute.(exact l * absolute r) in
      let from_r = Absolute.(exact r * absolute l) in
      let from_errors = Absolute.(absolute l * absolute r) in
      let absolute = Absolute.(from_l + from_r + from_errors) in
      let relative = Relative.((lift one + relative l) * (lift one + relative r)) in
      let* approx_l = Exact.(map bounds (approx l)) in
      let* approx_r = Exact.(map bounds (approx r)) in
      let* approx_res = Exact.(approx l * approx r) in
      let approx_res_b = Exact.bounds approx_res in
      (* Numerors_core (#131): require approx power-of-two AND normal range. *)
      let is_exact =
        Eva_ext_numerors.mul_is_exact
          (nc_fmt_of_format format)
          (q_bounds approx_l) (q_bounds approx_r) (q_bounds approx_res_b)
      in
      if not is_exact then
        let* expr = let+ l = exact l and+ r = exact r in Mul (l, r) in
        add_elementary expr result approx_res absolute relative format
      else no_elementary result absolute relative format
    else Computation.return Top

  let ( / ) l r =
    let open Computation.Operators in
    let@ Binary (format, l, r) = l, r in
    let* result_is_nan = NaN.(l / r) in
    if not result_is_nan then
      let* result = Exact.(exact l / exact r) in
      let denominator = Absolute.(exact r + absolute r) in
      let compute exact relative = recompute_absolute ~exact ~relative in
      let compute e r = let* e and* r in compute e r in
      let reduced () = compute (exact l) (relative r) in
      let direct  () = Absolute.(exact l * absolute r / exact r) in
      let do_reduce () = do_reduce_absolute_with_relative () in
      let from_divisor = if do_reduce () then reduced () else direct () in
      let numerator = Absolute.(absolute l - from_divisor) in
      let absolute = Absolute.(numerator / denominator) in
      let shifted_relative x = Relative.(lift one + relative x) in
      let relative = Relative.(shifted_relative l / shifted_relative r) in
      let* approx_l = Exact.(map bounds (approx l)) in
      let* approx_r = Exact.(map bounds (approx r)) in
      let* approx_res = Exact.(approx l / approx r) in
      let approx_res_b = Exact.bounds approx_res in
      (* Numerors_core (#131): require approx power-of-two AND normal range. *)
      let is_exact =
        Eva_ext_numerors.div_is_exact
          (nc_fmt_of_format format)
          (q_bounds approx_l) (q_bounds approx_r) (q_bounds approx_res_b)
      in
      if not is_exact then
        let* expr = let+ l = exact l and+ r = exact r in Div (l, r) in
        add_elementary expr result approx_res absolute relative format
      else no_elementary result absolute relative format
    else Computation.return Top



  let top  = Top
  let zero = False
  let top_int = top
  let inject_int _ _ = top

  let zero_float format =
    let exact    = Exact.zero    in
    let absolute = Absolute.zero in
    let relative = Relative.zero in
    Repr { exact ; absolute ; relative ; format }

  let assume_non_zero v = `Unknown v
  let assume_bounded _ _ v = `Unknown v
  let assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v
  let assume_aligned _ v = `Unknown v
  let assume_comparable _ l r = `Unknown (l, r)
  let rewrap_integer _ _ _ = top
  let resolve_functions _ = `Top, true
  let replace_base _ v = v
  let pretty_typ _ = pretty



  let is_included l r =
    match l, r with
    | (Top | False | Repr _), Top | False, False -> true
    | Top, (False | Repr _) | Repr _, False | False, Repr _ -> false
    | Repr l, Repr r ->
      match Typed_float.same_format l.format r.format with
      | No -> false
      | Yes _ ->
        Exact.is_included    l.exact    r.exact    &&
        Absolute.is_included l.absolute r.absolute &&
        Relative.is_included l.relative r.relative

  let join l r =
    match l, r with
    | (False | Repr _ | Top), Top | Top, (False | Repr _) -> Top
    | False, Repr _ | Repr _, False -> Top
    | False, False -> False
    | Repr l, Repr r ->
      match Typed_float.same_format l.format r.format with
      | No -> Top
      | Yes format ->
        let exact = Exact.join    l.exact    r.exact    in
        let abs   = Absolute.join l.absolute r.absolute in
        let rel   = Relative.join l.relative r.relative in
        Repr { exact ; absolute = abs ; relative = rel ; format }

  let narrow l r =
    let open Eval.Bottom.Operators in
    match l, r with
    | Top, result | result, Top -> `Value result
    | False, False -> `Value False
    | False, Repr _ | Repr _, False ->
      (* Trying to compute the narrow between False and a valid representation.
         In the abstraction lattice view, it should be Bottom, as False is a
         boolean, not a floating point number. But in C, both the boolean
         false and the floating point number 0.0 share the same exact bitfield
         representation and are thus strictly equal. The abstraction would be
         technically incorrect with respect to the C semantic, even if it
         would make no sens on the abstraction side. Good luck with that. *)
      Self.fatal
        "Trying to compute the narrow between False and a valid \
         floating-point representation, which are not compatible."
    | Repr l, Repr r ->
      match Typed_float.same_format l.format r.format with
      | No -> `Bottom
      | Yes format ->
        let* exact = Exact.narrow    l.exact    r.exact    in
        let* abs   = Absolute.narrow l.absolute r.absolute in
        let+ rel   = Relative.narrow l.relative r.relative in
        Repr { exact ; absolute = abs ; relative = rel ; format }



  let represents (type f) ~exact ~(in_format : f format) =
    let approx = Scalar.represents ~scalar:exact ~in_format in
    if Scalar.(approx = exact) then
      let exact = Exact.singleton exact in
      Repr { exact ; absolute = Absolute.zero ; relative = Relative.zero ; format = in_format }
    else
      match in_format with
      | Single | Float32 ->
        (* Numerors_core (#137): avoid binary64 double-rounding on binary32 literals. *)
        let (alo, ahi), (rlo, rhi) =
          Eva_ext_numerors.constant_error_bounds Eva_ext_numerors.F32 (Model.to_q exact)
        in
        let exact = Exact.singleton exact in
        let absolute = Absolute.between (Model.of_q alo) (Model.of_q ahi) in
        let relative = Relative.between (Model.of_q rlo) (Model.of_q rhi) in
        Repr { exact ; absolute ; relative ; format = in_format }
      | Double | Float64 ->
        let absolute = Scalar.(approx - exact) in
        let relative = Scalar.(if exact = zero then zero else absolute / exact) in
        let exact = Exact.singleton exact in
        let absolute = Absolute.singleton absolute in
        let relative = Relative.singleton relative in
        Repr { exact ; absolute ; relative ; format = in_format }

  let numerors_literal_bytes_valid bytes =
    Z.equal
      (Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_numerors_classify_str_bytes bytes)
      Z.zero

  let numerors_guard_literal lit =
    Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_numerors_rational_of_string_guard lit

  let constant _ _ = function
    | CInt64 _ | CTopInt _ | CChr _ | CEnum _ -> Top
    | CReal (f, fkind, None) ->
      let Format format = format_of_fkind fkind in
      let exact = Scalar.of_float f |> Exact.singleton in
      let absolute = Absolute.zero in
      let relative = Relative.zero in
      Self.debug ~level:2
        "No exact representation for constant %f. \
         Assuming its floating point representation \
         is exact in format %a."
        f Typed_float.pretty_format format ;
      Repr { exact ; absolute ; relative ; format }
    | CReal (_, fkind, Some str) ->
      (* EvaGap_core (#439): validate literal string through verified
         api_numerors_classify_str_bytes and api_numerors_rational_of_string_guard. *)
      let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
      let Format format = format_of_fkind fkind in
      let trimmed = String.trim str in
      let bytes =
        List.init (String.length trimmed) (fun i -> Z.of_int (Char.code trimmed.[i]))
      in
      if not (numerors_literal_bytes_valid bytes) then
        Top
      else
        let lit =
          try
            let q = Rational.of_string trimmed in
            match Q.classify q with
            | Q.UNDEF -> EG.NLNaN
            | Q.INF -> EG.NLInf false
            | Q.MINF -> EG.NLInf true
            | Q.ZERO | Q.NZERO ->
              let neg = Stdlib.(<) (Q.sign q) 0 in
              let aq = Q.abs q in
              let num = Q.num aq and den = Q.den aq in
              if Z.equal den Z.one then
                EG.NLFinite (neg, num, false, Z.zero)
              else if Z.equal (Z.logand den (Z.pred den)) Z.zero then
                let exp2 = Z.trailing_zeros den in
                EG.NLFinite (neg, num, true, Z.of_int (Stdlib.(~-) exp2))
              else
                (* General decimal rational: check if den = 10^k *)
                let rec pow10_exp d k =
                  if Z.equal d Z.one then Some k
                  else
                    let q10, r10 = Z.ediv_rem d (Z.of_int 10) in
                    if Z.equal r10 Z.zero then pow10_exp q10 (Stdlib.(+) k 1) else None
                in
                match pow10_exp den 0 with
                | Some k -> EG.NLFinite (neg, num, false, Z.of_int (Stdlib.(~-) k))
                | None ->
                  (* Non-dyadic/non-decimal rational (e.g. reduced fraction from
                     scaled decimal): multiply num/den by powers of 2/5 to get
                     exact base-10 exponent if denominator has only 2,5 factors. *)
                  let rec factor p d k =
                    let q', r' = Z.ediv_rem d p in
                    if Z.equal r' Z.zero then factor p q' (Stdlib.(+) k 1) else d, k
                  in
                  let d1, c2 = factor (Z.of_int 2) den 0 in
                  let d2, c5 = factor (Z.of_int 5) d1 0 in
                  if Z.equal d2 Z.one then
                    let k = Stdlib.max c2 c5 in
                    let scale =
                      Z.mul
                        (Z.pow (Z.of_int 2) (Stdlib.(-) k c2))
                        (Z.pow (Z.of_int 5) (Stdlib.(-) k c5))
                    in
                    EG.NLFinite (neg, Z.mul num scale, false, Z.of_int (Stdlib.(~-) k))
                  else EG.NLInvalid
          with Failure _ | Invalid_argument _ -> EG.NLInvalid
        in
        match numerors_guard_literal lit with
        | Some (lo, _) ->
          let exact = Model.of_q (Q.make lo.EG.qnum lo.EG.qden) in
          represents ~exact ~in_format:format
        | None -> Top

  let forward_unop context _ unop value =
    match unop with
    | Neg -> `Value (lift value |> neg |> resolve context)
    | BNot | LNot -> `Value top

  let forward_binop context _ binop l r =
    match binop with
    | PlusA  -> `Value (lift l + lift r |> resolve context)
    | MinusA -> `Value (lift l - lift r |> resolve context)
    | Mult   -> `Value (lift l * lift r |> resolve context)
    | Div    -> `Value (lift l / lift r |> resolve context)
    | PlusPI | MinusPI | MinusPP -> `Value top
    | Mod | Shiftlt | Shiftrt -> `Value top
    | Lt | Gt | Le | Ge | Eq | Ne -> `Value top
    | BAnd | BXor | BOr | LAnd | LOr -> `Value top

  let is_an_exact_constant_in_format ~format r =
    let exact = Exact.bounds r.exact in
    let abs = Absolute.bounds r.absolute in
    let rel = Relative.bounds r.relative in
    let limit = Typed_float.largest_finite_float_of ~format in
    let limit = Typed_float.to_float limit |> Scalar.of_float in
    let is_const b = Scalar.(b.lower = b.upper) in
    let in_format b = Scalar.(neg limit <= b.lower && b.upper <= limit) in
    (* Numerors_core (#138): only exact when accumulated abs and rel errors are 0. *)
    let zero_err =
      Q.equal (Model.to_q abs.lower) Q.zero
      && Q.equal (Model.to_q abs.upper) Q.zero
      && Q.equal (Model.to_q rel.lower) Q.zero
      && Q.equal (Model.to_q rel.upper) Q.zero
    in
    if is_const exact && in_format exact && zero_err
    then Some (exact.lower)
    else None

  let perform_imprecise_cast ~dest r =
    let open Computation.Operators in
    let ex_b = Exact.bounds r.exact in
    let ab_b = Absolute.bounds r.absolute in
    let expr = Cast r.exact and r = lift r in
    let* exact = exact r and* approx = approx r in
    let relative = Relative.(relative r + lift one) in
    let absolute = absolute r in
    match
      Eva_ext_numerors.cast_double_to_single_bounds
        ~exact:(q_bounds ex_b) ~absolute:(q_bounds ab_b)
    with
    | Some ((alo, ahi), (rlo, rhi)) ->
      let abs_v = Absolute.between (Model.of_q alo) (Model.of_q ahi) in
      let rel_v = Relative.between (Model.of_q rlo) (Model.of_q rhi) in
      make exact abs_v rel_v dest
    | None ->
      add_elementary expr exact approx absolute relative dest

  let forward_cast context ~src_type ~dst_type value =
    let open Eval_typ in
    match value, src_type, dst_type with
    | Top, TSFloat _, TSFloat _ -> `Value Top
    | False, _, TSFloat destination ->
      let Format format = format_of_fkind destination in
      `Value (zero_float format)
    | _, (TSInt _ | TSPtr _), (TSInt _ | TSFloat _ | TSPtr _) -> `Value Top
    | _, TSFloat _, (TSInt _ | TSPtr _) -> `Value Top
    | Repr r, TSFloat _, TSFloat destination ->
      let Format dest = format_of_fkind destination in
      let default = Repr { r with format = dest } in
      match r.format, dest with
      | (Single | Float32), (Single | Float32 | Double | Float64) ->
        `Value default
      | (Double | Float64), (Double | Float64) -> `Value default
      | (Double | Float64), (Single | Float32) ->
        match is_an_exact_constant_in_format ~format:Single r with
        | None -> `Value (perform_imprecise_cast ~dest r |> resolve context)
        | Some r -> `Value (represents ~exact:r ~in_format:Single)



  type backward = Backward : 'a representation * 'b representation -> backward

  let ( let$ ) (Backward (left, right)) f =
    match Typed_float.same_format left.format right.format with
    | Yes format -> f (Format format)
    | No -> `Bottom

  let backward_binop context ~input_type:_ ~resulting_type:_ op ~left ~right ~result =
    let rebuild_exact r (lo, hi) =
      let ex = Exact.between (Model.of_q lo) (Model.of_q hi) in
      make ex r.absolute r.relative r.format |> resolve context
    in
    match op, left, right, result with
    | Ne, Repr l, Repr r, False ->
      (* Numerors_core (#132): backward == compares approx (float) values, not reals. *)
      let$ Format format = Backward (l, r) in
      let fm = nc_fmt_of_format format in
      (match Eva_ext_numerors.backward_eq fm
               ~l_exact:(q_bounds (Exact.bounds l.exact))
               ~l_abs:(q_bounds (Absolute.bounds l.absolute))
               ~r_exact:(q_bounds (Exact.bounds r.exact))
               ~r_abs:(q_bounds (Absolute.bounds r.absolute))
       with
       | None -> `Bottom
       | Some (l_ex, r_ex) ->
         `Value (Some (rebuild_exact l l_ex), Some (rebuild_exact r r_ex)))
    | Ne, _, _, False -> `Value (None, None)
    | (Ge | Gt), Repr l, Repr r, False ->
      (* Numerors_core (#132): backward <= compares approx (float) values, not reals. *)
      let$ Format format = Backward (l, r) in
      let fm = nc_fmt_of_format format in
      (match Eva_ext_numerors.backward_le fm
               ~l_exact:(q_bounds (Exact.bounds l.exact))
               ~l_abs:(q_bounds (Absolute.bounds l.absolute))
               ~r_exact:(q_bounds (Exact.bounds r.exact))
               ~r_abs:(q_bounds (Absolute.bounds r.absolute))
       with
       | None -> `Bottom
       | Some (l_ex, r_ex) ->
         `Value (Some (rebuild_exact l l_ex), Some (rebuild_exact r r_ex)))
    | (Le | Lt), Repr l, Repr r, False ->
      let$ Format format = Backward (l, r) in
      let fm = nc_fmt_of_format format in
      (match Eva_ext_numerors.backward_le fm
               ~l_exact:(q_bounds (Exact.bounds r.exact))
               ~l_abs:(q_bounds (Absolute.bounds r.absolute))
               ~r_exact:(q_bounds (Exact.bounds l.exact))
               ~r_abs:(q_bounds (Absolute.bounds l.absolute))
       with
       | None -> `Bottom
       | Some (r_ex, l_ex) ->
         `Value (Some (rebuild_exact l l_ex), Some (rebuild_exact r r_ex)))
    | _, _, _, _ -> `Value (None, None)

  let backward_cast _ ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ =
    `Value None

  let backward_unop _ ~typ_arg:_ _ ~arg:_ ~res:_ =
    `Value None



  let make exact absolute relative format =
    Repr { exact ; absolute ; relative ; format }

  let exact = function
    | Top    -> Exact.top
    | False  -> Exact.zero
    | Repr r -> r.exact

  let absolute = function
    | Top    -> Absolute.top
    | False  -> Absolute.zero
    | Repr r -> r.absolute

  let relative = function
    | Top    -> Relative.top
    | False  -> Relative.zero
    | Repr r -> r.relative

  let format = function
    | Top | False -> `Top
    | Repr r -> `Value (Format r.format)

end
