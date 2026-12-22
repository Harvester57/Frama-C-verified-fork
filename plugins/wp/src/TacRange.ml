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

let rec range pool e a b =
  if a <= b then
    let descr = Printf.sprintf "Value %d" b in
    let cond = p_equal e (e_int b) in
    range ((descr,cond)::pool) e a (pred b)
  else pool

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
  let decode = function
    | Some subs -> Some (List.map decode_sub subs)
    | None -> None
  in
  decode (WV.api_tac_range (WV.LVar vid) (Z.of_int a) (Z.of_int b) sq)

let enum ?at e a b sequent =
  let cases =
    match range_cases_via_core e a b with
    | Some cs -> cs
    | None ->
      let lower = Printf.sprintf "Lower %d" a , p_lt e (e_int a) in
      let upper = Printf.sprintf "Upper %d" b , p_lt (e_int b) e in
      lower :: range [upper] e a b
  in
  Tactical.insert ?at cases sequent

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
          if not (a <= b) then
            ( feedback#set_error "Empty Range (shall have Inf <= Sup)" ;
              Not_configured )
          else
            ( feedback#set_title "Range (%d-%d)" a b ;
              feedback#set_descr "Enumerate lower, range %d-%d and upper." a b ;
              Applicable(enum ?at e a b) )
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
