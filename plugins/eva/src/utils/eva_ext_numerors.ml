(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module NC = Frama_c_verified_eva_ext_cores.Numerors_core_rocq

type fmt = F32 | F64

let nc_fmt = function
  | F32 -> NC.F32
  | F64 -> NC.F64

let nc_q_of_q (q : Q.t) : NC.q option =
  match Q.classify q with
  | Q.INF | Q.MINF | Q.UNDEF -> None
  | Q.ZERO | Q.NZERO ->
    Some { NC.qnum = Q.num q; NC.qden = Q.den q }

let q_of_nc_q (q : NC.q) : Q.t =
  Q.make q.NC.qnum q.NC.qden

let nc_itv_of_bounds (lo, hi) : NC.itv =
  { NC.lo = nc_q_of_q lo; NC.hi = nc_q_of_q hi }

let bounds_of_nc_itv (iv : NC.itv) : Q.t * Q.t =
  let lo =
    match iv.NC.lo with
    | None -> Q.minus_inf
    | Some q -> q_of_nc_q q
  in
  let hi =
    match iv.NC.hi with
    | None -> Q.inf
    | Some q -> q_of_nc_q q
  in
  lo, hi

let nc_repr fm exact abs =
  let ex = nc_itv_of_bounds exact in
  let ab = nc_itv_of_bounds abs in
  NC.VRepr
    { NC.exact = ex;
      absolute = ab;
      relative = NC.api_itv_top;
      format = nc_fmt fm }

let elementary_abs_bound fm lo hi =
  let iv = nc_itv_of_bounds (lo, hi) in
  let res = NC.api_elementary_abs (nc_fmt fm) iv in
  snd (bounds_of_nc_itv res)

let mul_is_exact fm l_approx r_approx res_approx =
  let la = nc_itv_of_bounds l_approx in
  let ra = nc_itv_of_bounds r_approx in
  let resa = nc_itv_of_bounds res_approx in
  let fm' = nc_fmt fm in
  let is_zero_itv iv =
    match NC.api_itv_abs_bounds iv with
    | Some (_, u) -> Z.equal u.NC.qnum Z.zero
    | None -> false
  in
  if is_zero_itv la || is_zero_itv ra then true
  else
    let pow2_factor =
      Option.is_some (NC.api_pow2_of la) || Option.is_some (NC.api_pow2_of ra)
    in
    pow2_factor && NC.normal_range fm' resa

let div_is_exact fm l_approx r_approx res_approx =
  let la = nc_itv_of_bounds l_approx in
  let ra = nc_itv_of_bounds r_approx in
  let resa = nc_itv_of_bounds res_approx in
  let fm' = nc_fmt fm in
  let is_zero_itv iv =
    match NC.api_itv_abs_bounds iv with
    | Some (_, u) -> Z.equal u.NC.qnum Z.zero
    | None -> false
  in
  if is_zero_itv la then true
  else
    Option.is_some (NC.api_pow2_of ra) && NC.normal_range fm' resa

let backward_le fm ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr fm l_exact l_abs in
  let rv = nc_repr fm r_exact r_abs in
  match NC.backward_le_v lv rv with
  | Some (NC.VRepr l', NC.VRepr r') ->
    Some (bounds_of_nc_itv l'.NC.exact, bounds_of_nc_itv r'.NC.exact)
  | Some _ -> Some (l_exact, r_exact)
  | None -> None

let backward_eq fm ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr fm l_exact l_abs in
  let rv = nc_repr fm r_exact r_abs in
  match NC.backward_eq_v lv rv with
  | Some (NC.VRepr l', NC.VRepr r') ->
    Some (bounds_of_nc_itv l'.NC.exact, bounds_of_nc_itv r'.NC.exact)
  | Some _ -> Some (l_exact, r_exact)
  | None -> None

let int_cast_bounds fm lo hi =
  let iv = { NC.min = lo; NC.max = hi; NC.rem = Z.zero; NC.modu = Z.one } in
  match NC.int_cast_v (nc_fmt fm) iv with
  | NC.VRepr r ->
    bounds_of_nc_itv r.NC.exact,
    bounds_of_nc_itv r.NC.absolute,
    bounds_of_nc_itv r.NC.relative
  | NC.VFalse -> (Q.zero, Q.zero), (Q.zero, Q.zero), (Q.zero, Q.zero)
  | NC.VTop -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)

let sqrt_bounds lo hi =
  let iv = nc_itv_of_bounds (lo, hi) in
  bounds_of_nc_itv (NC.api_itv_sqrt iv)

let sqrt_v_bounds fm ~exact ~absolute =
  let v = nc_repr fm exact absolute in
  match NC.sqrt_v v with
  | NC.VRepr r ->
    Some
      (bounds_of_nc_itv r.NC.exact,
       bounds_of_nc_itv r.NC.absolute,
       bounds_of_nc_itv r.NC.relative)
  | NC.VFalse | NC.VTop -> None

let double_interval_bounds ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr F64 l_exact l_abs in
  let rv = nc_repr F64 r_exact r_abs in
  match NC.double_interval_v lv rv with
  | NC.VRepr r -> Some (bounds_of_nc_itv r.NC.exact)
  | NC.VFalse -> Some (Q.zero, Q.zero)
  | NC.VTop -> None

let constant_error_bounds fm q =
  match nc_q_of_q q with
  | None -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)
  | Some nq ->
    match NC.constant_v (nc_fmt fm) nq with
    | NC.VRepr r ->
      bounds_of_nc_itv r.NC.absolute, bounds_of_nc_itv r.NC.relative
    | NC.VFalse -> (Q.zero, Q.zero), (Q.zero, Q.zero)
    | NC.VTop -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)

let cast_double_to_single_bounds ~exact ~absolute =
  let v = nc_repr F64 exact absolute in
  match NC.cast_v NC.F32 v with
  | NC.VRepr r ->
    Some (bounds_of_nc_itv r.NC.absolute, bounds_of_nc_itv r.NC.relative)
  | NC.VFalse -> Some ((Q.zero, Q.zero), (Q.zero, Q.zero))
  | NC.VTop -> None

let is_linear_exact l r =
  NC.api_linear_exact (nc_itv_of_bounds l) (nc_itv_of_bounds r)
