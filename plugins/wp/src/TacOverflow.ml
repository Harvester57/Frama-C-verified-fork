(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang
open Tactical

(* Verified drop-in (WpVc_core): validate integer overflow split bounds via
   Wp_vc_core_rocq.api_tac_overflow. *)
let overflow_split_ok_via_core lo hi v =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let vid = max 0 (F.QED.id v) in
  let lv = WV.LVar vid in
  let wrap_t = WV.LWrap (lo, hi, lv) in
  let sq = { WV.hyps = WV.SNil; WV.goal = WV.FCmp (WV.REq, wrap_t, WV.LVar (vid + 1)) } in
  Option.is_some (WV.api_tac_overflow lo hi lv sq)

class overflow =
  object
    inherit Tactical.make
        ~id:"Wp.overflow"
        ~title:"Overflow"
        ~descr:"Split integer overflow into in and out of range."
        ~params:[]

    method select _feedback selection =
      let e = Tactical.selected selection in
      let open Qed.Logic in
      match F.repr e with
      | Fun(f,[v]) ->
        let open Lang.F in
        let open Lang.N in
        let lo, hi = Ctypes.bounds @@ Cint.to_cint f in
        if Stdlib.not (overflow_split_ok_via_core lo hi v) then Not_applicable else
        let min, max = e_zint lo, e_zint hi in

        let lower = v < min and upper = max < v in
        let in_range = not (lower ||: upper) in

        let length = (max - min) + e_one in
        let r = (v - min) mod length in
        let lower_value = min + ((r + length) mod length) in
        let upper_value = min + r in

        let replace_with v = fun u -> if u == e then v else raise Not_found in

        Applicable(fun (hs,g) -> [
              "In-Range",
              Conditions.subst (replace_with v) (hs , in_range ==> g) ;
              "Lower",
              Conditions.subst (replace_with lower_value) (hs , lower ==> g) ;
              "Upper",
              Conditions.subst (replace_with upper_value) (hs , upper ==> g)
            ])
      | _ -> Not_applicable

  end

let overflow = Tactical.export (new overflow)
