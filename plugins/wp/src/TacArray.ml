(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang
open Tactical

(* -------------------------------------------------------------------------- *)
(* --- Array Tactical                                                     --- *)
(* -------------------------------------------------------------------------- *)

(* Detects a[i->e][j] pattern *)
let access_update_pattern e =
  let open Qed.Logic in
  match F.repr e with
  | Aget(u,j) ->
    begin match F.repr u with
      | Aset(a,i,e) -> Some(a,i,e,j)
      | _ -> None
    end
  | _ -> None

(* Verified drop-in (WpBackend_core): validate array access-update case split
   via Wp_backend_core_rocq.api_tac_array. *)
let array_split_ok_via_core a i v j =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let aid = max 0 (F.QED.id a) in
  let iid = max 0 (F.QED.id i) in
  let vid = max 0 (F.QED.id v) in
  let jid = max 0 (F.QED.id j) in
  let t = WB.TGet (WB.ASet (WB.AVar aid, WB.TVar iid, WB.TVar vid), WB.TVar jid) in
  let sq = (WB.SNil, WB.FEq (t, WB.TVar (jid + 1))) in
  Option.is_some (WB.api_tac_array 0 t sq)

class array =
  object
    inherit Tactical.make ~id:"Wp.array"
        ~title:"Array"
        ~descr:"Decompose access-update patterns"
        ~params:[]

    method select feedback (s : Tactical.selection) =
      let e = Tactical.selected s in
      match access_update_pattern e with
      | None -> Not_applicable
      | Some(a,i,v,j) ->
        ignore feedback ;
        if not (array_split_ok_via_core a i v j) then Not_applicable else
        let at = Tactical.at s in
        let cases = [
          "Same Indices" , F.p_equal i j , e , v ;
          "Diff Indices" , F.p_neq i j , e , F.e_get a j ;
        ] in
        Applicable (Tactical.rewrite ?at cases)

  end

let tactical = Tactical.export (new array)
let strategy = Strategy.make tactical ~arguments:[]
