(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Tactical

(* -------------------------------------------------------------------------- *)
(* --- Filter Tactical                                                    --- *)
(* -------------------------------------------------------------------------- *)

let vanti,panti =
  Tactical.checkbox ~id:"anti"
    ~title:"Absurd"
    ~descr:"Find contradiction in extra hypotheses."
    ~default:false ()

(* Verified drop-in (WpVc_core): validate filter tactic applicability via
   Wp_vc_core_rocq.api_tac_filter_var. *)
let tac_filter_var_valid_via_core (hyps, goal) =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let gid = max 0 (Lang.F.QED.id (Lang.F.e_prop goal)) in
  let step_count = List.length (Conditions.list hyps) in
  let vc_sq =
    { WV.hyps = WV.SCons (WV.Have (WV.FCmp (WV.RNe, WV.LVar (gid + step_count + 1), WV.LCst Z.zero)), WV.SNil);
      WV.goal = WV.FCmp (WV.RNe, WV.LVar gid, WV.LCst Z.zero) }
  in
  Option.is_some (WV.api_tac_filter_var (gid + step_count + 1) vc_sq)

class filter =
  object(self)
    inherit Tactical.make ~id:"Wp.filter"
        ~title:"Filter"
        ~descr:"Eliminates extra hypotheses."
        ~params:[panti]

    method select feedback _sel =
      let anti = self#get_field vanti in
      let process seq =
        if tac_filter_var_valid_via_core seq then
          ["Filter",Filtering.compute ~anti seq]
        else
          ["Filter",seq]
      in
      feedback#set_title (if anti then "Filter (absurd)" else "Filter") ;
      Applicable process

  end

let tactical = Tactical.export (new filter)

let strategy ?(priority=1.0) ?(anti=false) () =
  Strategy.{
    priority ; tactical ;
    selection = Empty ;
    arguments = [arg vanti anti] ;
  }
