(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang
open Tactical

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
        let min_z, max_z = Ctypes.bounds @@ Cint.to_cint f in
        let min, max = e_zint min_z, e_zint max_z in

        let lower = v < min and upper = max < v in
        let in_range = not (lower ||: upper) in

        let length = (max - min) + e_one in
        let overflow = min + ((v - min) mod length) in

        let replace_with v = fun u -> if u == e then v else raise Not_found in

        (* Verified drop-in (WpVc_core, issue #229): query Wp_vc_core_rocq.api_tac_overflow
           to decide whether the Lower branch rewrites LWrap; keeping to_cint(v)
           unrewritten on Lower avoids C99 truncated-mod out-of-range unsoundness. *)
        let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
        let probe_seq : WV.sequent =
          { WV.hyps = WV.SNil;
            WV.goal = WV.FCmp (WV.REq, WV.LWrap (min_z, max_z, WV.LVar 0), WV.LCst Z.zero) }
        in
        let rewrite_lower =
          match WV.api_tac_overflow min_z max_z (WV.LVar 0) probe_seq with
          | Some [ _; s_lo; _ ] ->
            begin match s_lo.WV.goal with
            | WV.FCmp (WV.REq, WV.LWrap _, _) -> false
            | _ -> true
            end
          | _ -> false
        in

        Applicable(fun (hs,g) -> [
              "In-Range",
              Conditions.subst (replace_with v) (hs , in_range ==> g) ;
              "Lower",
              (if rewrite_lower
               then Conditions.subst (replace_with overflow) (hs , lower ==> g)
               else (hs , lower ==> g)) ;
              "Upper",
              Conditions.subst (replace_with overflow) (hs , upper ==> g)
            ])
      | _ -> Not_applicable

  end

let overflow = Tactical.export (new overflow)
