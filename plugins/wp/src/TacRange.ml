(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang
open Lang.F
open Tactical

(* -------------------------------------------------------------------------- *)
(* --- Range Tactical                                                     --- *)
(* -------------------------------------------------------------------------- *)

(* Verified drop-in (WpVc_core): generate finite integer range case splits
   (Lower, Value k, Upper) directly via Wp_vc_core_rocq.api_tac_range. *)
let range_cases_via_core e a b =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let vid = max 0 (F.QED.id e) in
  let sq = { WV.hyps = WV.SNil; WV.goal = WV.FFalse } in
  let decode_sub sub =
    match sub.WV.hyps with
    | WV.SCons (WV.Have (WV.FCmp (WV.RLt, WV.LVar _, WV.LCst z)), _) ->
      Printf.sprintf "Lower %s" (Z.to_string z) , p_lt e (e_zint z)
    | WV.SCons (WV.Have (WV.FCmp (WV.RLt, WV.LCst z, WV.LVar _)), _) ->
      Printf.sprintf "Upper %s" (Z.to_string z) , p_lt (e_zint z) e
    | WV.SCons (WV.Have (WV.FCmp (WV.REq, WV.LVar _, WV.LCst z)), _) ->
      Printf.sprintf "Value %s" (Z.to_string z) , p_equal e (e_zint z)
    | _ -> "Case" , p_true
  in
  match WV.api_tac_range (WV.LVar vid) (Z.of_int a) (Z.of_int b) sq with
  | Some subs -> Some (List.map decode_sub subs)
  | None -> None

let tac_range_covers_via_core e a b =
  let probe = match F.repr e with Qed.Logic.Kint k -> k | _ -> Z.of_int a in
  Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_tac_range_covers
    probe (Z.of_int a) (Z.of_int b)

let vmin,pmin = Tactical.spinner ~id:"inf"
    ~title:"Inf" ~descr:"Range lower bound (inclusive)." ()
let vmax,pmax = Tactical.spinner ~id:"sup"
    ~title:"Sup" ~descr:"Range upper bound (inclusive)." ()

class range =
  object(self)
    inherit Tactical.make ~id:"Wp.range"
        ~title:"Range"
        ~descr:"Enumerate a range of values for an integer term."
        ~params:[pmin;pmax]

    method select feedback (s : Tactical.selection) =
      let at = Tactical.at s in
      let e = Tactical.selected s in
      if F.is_int e then
        begin
          let a = self#get_field vmin in
          let b = self#get_field vmax in
          if not (tac_range_covers_via_core e a b) then
            ( feedback#set_error "Empty Range (shall have Inf <= Sup)" ;
              Not_configured )
          else
            match range_cases_via_core e a b with
            | Some cases ->
              feedback#set_title "Range (%d-%d)" a b ;
              feedback#set_descr "Enumerate lower, range %d-%d and upper." a b ;
              Applicable (Tactical.insert ?at cases)
            | None -> Not_applicable
        end
      else
        Not_applicable

  end

let tactical = Tactical.export (new range)
let strategy ?(priority=1.0) selection ~vmin:a ~vmax:b =
  Strategy.{
    priority ; tactical ; selection ;
    arguments = [ arg vmin a ; arg vmax b ] ;
  }
