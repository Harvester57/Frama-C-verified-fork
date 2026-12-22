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

let decode_abs_bounds_is_zero = function
  | Some (_, u) -> Z.equal u.NC.qnum Z.zero
  | None -> false

let mul_is_exact fm l_approx r_approx res_approx =
  let la = nc_itv_of_bounds l_approx in
  let ra = nc_itv_of_bounds r_approx in
  let resa = nc_itv_of_bounds res_approx in
  let fm' = nc_fmt fm in
  decode_abs_bounds_is_zero (NC.api_itv_abs_bounds la)
  || decode_abs_bounds_is_zero (NC.api_itv_abs_bounds ra)
  || ((Option.is_some (NC.api_pow2_of la) || Option.is_some (NC.api_pow2_of ra))
      && NC.normal_range fm' resa)

let div_is_exact fm l_approx r_approx res_approx =
  let la = nc_itv_of_bounds l_approx in
  let ra = nc_itv_of_bounds r_approx in
  let resa = nc_itv_of_bounds res_approx in
  let fm' = nc_fmt fm in
  decode_abs_bounds_is_zero (NC.api_itv_abs_bounds la)
  || (Option.is_some (NC.api_pow2_of ra) && NC.normal_range fm' resa)

let decode_backward_pair l_exact r_exact = function
  | Some (NC.VRepr l', NC.VRepr r') ->
    Some (bounds_of_nc_itv l'.NC.exact, bounds_of_nc_itv r'.NC.exact)
  | Some _ -> Some (l_exact, r_exact)
  | None -> None

let backward_le fm ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr fm l_exact l_abs in
  let rv = nc_repr fm r_exact r_abs in
  decode_backward_pair l_exact r_exact (NC.backward_le_v lv rv)

let backward_eq fm ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr fm l_exact l_abs in
  let rv = nc_repr fm r_exact r_abs in
  decode_backward_pair l_exact r_exact (NC.backward_eq_v lv rv)

let decode_int_cast_v = function
  | NC.VRepr r ->
    bounds_of_nc_itv r.NC.exact,
    bounds_of_nc_itv r.NC.absolute,
    bounds_of_nc_itv r.NC.relative
  | NC.VFalse -> (Q.zero, Q.zero), (Q.zero, Q.zero), (Q.zero, Q.zero)
  | NC.VTop -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)

let int_cast_bounds fm lo hi =
  let iv = { NC.min = lo; NC.max = hi; NC.rem = Z.zero; NC.modu = Z.one } in
  decode_int_cast_v (NC.int_cast_v (nc_fmt fm) iv)

let sqrt_bounds lo hi =
  let iv = nc_itv_of_bounds (lo, hi) in
  bounds_of_nc_itv (NC.api_itv_sqrt iv)

let decode_sqrt_v = function
  | NC.VRepr r ->
    Some
      (bounds_of_nc_itv r.NC.exact,
       bounds_of_nc_itv r.NC.absolute,
       bounds_of_nc_itv r.NC.relative)
  | NC.VFalse | NC.VTop -> None

let sqrt_v_bounds fm ~exact ~absolute =
  let v = nc_repr fm exact absolute in
  decode_sqrt_v (NC.sqrt_v v)

let decode_double_interval_v = function
  | NC.VRepr r -> Some (bounds_of_nc_itv r.NC.exact)
  | NC.VFalse -> Some (Q.zero, Q.zero)
  | NC.VTop -> None

let double_interval_bounds ~l_exact ~l_abs ~r_exact ~r_abs =
  let lv = nc_repr F64 l_exact l_abs in
  let rv = nc_repr F64 r_exact r_abs in
  decode_double_interval_v (NC.double_interval_v lv rv)

let decode_constant_v = function
  | NC.VRepr r ->
    bounds_of_nc_itv r.NC.absolute, bounds_of_nc_itv r.NC.relative
  | NC.VFalse -> (Q.zero, Q.zero), (Q.zero, Q.zero)
  | NC.VTop -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)

let constant_error_bounds_q fm nq =
  decode_constant_v (NC.constant_v (nc_fmt fm) nq)

let constant_error_bounds fm q =
  match nc_q_of_q q with
  | None -> (Q.minus_inf, Q.inf), (Q.minus_inf, Q.inf)
  | Some nq -> constant_error_bounds_q fm nq

let decode_cast_v = function
  | NC.VRepr r ->
    Some (bounds_of_nc_itv r.NC.absolute, bounds_of_nc_itv r.NC.relative)
  | NC.VFalse -> Some ((Q.zero, Q.zero), (Q.zero, Q.zero))
  | NC.VTop -> None

let cast_double_to_single_bounds ~exact ~absolute =
  let v = nc_repr F64 exact absolute in
  decode_cast_v (NC.cast_v NC.F32 v)

let is_linear_exact l r =
  NC.api_linear_exact (nc_itv_of_bounds l) (nc_itv_of_bounds r)
