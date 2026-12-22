(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang
open Conditions
open Tactical

(* -------------------------------------------------------------------------- *)
(* --- Choice Tactical                                                    --- *)
(* -------------------------------------------------------------------------- *)

(* Verified drop-in (WpBackend_core): validate disjunction choice and goal
   absurdity steps via Wp_backend_core_rocq.{api_tac_choice,api_tac_absurd_goal}. *)
let choice_valid_via_core ~is_left p q =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let pid = max 0 (F.QED.id (F.e_prop p)) in
  let qid = max 0 (F.QED.id q) in
  let fp = WB.FPred (pid, WB.TCst Z.zero) in
  let fq = WB.FPred (qid, WB.TCst Z.zero) in
  let sq = (WB.SNil, WB.FOr (fp, fq)) in
  Option.is_some (WB.api_tac_choice is_left sq)

let absurd_goal_valid_via_core goal =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let gid = max 0 (F.QED.id (F.e_prop goal)) in
  let sq = (WB.SNil, WB.FPred (gid, WB.TCst Z.zero)) in
  Option.is_some (WB.api_tac_absurd_goal sq)

class choice =
  object
    inherit Tactical.make
        ~id:"Wp.choice"
        ~title:"Choice"
        ~descr:"Select one alternative to be proved."
        ~params:[]

    method select _feedback (s : Tactical.selection) =
      match s with
      | Inside(Goal p,q) ->
        begin
          match F.e_expr p with
          | Qed.Logic.Or qs when List.memq q qs ->
            let is_left = match qs with x :: _ -> x == q | [] -> true in
            if not (choice_valid_via_core ~is_left p q) then Not_applicable
            else Applicable (fun (hs,_) -> ["Choice",(hs,F.p_bool q)])
          | _ -> Not_applicable
        end
      | Empty | Compose _ | Clause _ | Inside(Step _,_) | Multi _ ->
        Not_applicable
  end

class absurd =
  object
    inherit Tactical.make
        ~id:"Wp.absurd"
        ~title:"Absurd"
        ~descr:"Contradict the selected clause."
        ~params:[]

    method select _feedback (s : Tactical.selection) =
      match s with
      | Empty | Compose _ | Inside _ | Multi _
        -> Not_applicable
      | Clause(Goal g) ->
        if not (absurd_goal_valid_via_core g) then Not_applicable else
        let absurd (seq,goal) =
          let goal = F.p_not goal in
          let step = Conditions.step ~descr:"Absurd" (When goal) in
          let hyps = Conditions.list seq in
          let hyps = Conditions.sequence (hyps @ [step]) in
          [ "Absurd", (hyps , F.p_false) ]
        in Applicable absurd
      | Clause(Step s) ->
        begin
          match s.condition with
          | Have p | When p | Core p | Init p | Type p ->
            let absurd seq =
              let emp = Conditions.(step (Have F.p_true)) in
              let seq = Conditions.replace ~at:s.id emp seq in
              [ "Absurd" , (fst seq , F.p_not p) ]
            in Applicable absurd
          | Branch _ | Either _ | State _ | Probe _ ->
            Not_applicable
        end
  end

class contrapose =
  object
    inherit Tactical.make
        ~id:"Wp.contrapose"
        ~title:"Contrapose"
        ~descr:"Swap hypothesis with conclusion."
        ~params:[]

    method select _feedback (s : Tactical.selection) =
      match s with
      | Empty | Compose _ | Inside _ | Clause(Goal _) | Multi _
        -> Not_applicable
      | Clause(Step s) ->
        begin
          match s.condition with
          | Have p | When p | Core p | Init p | Type p ->
            let contrapose (hs,goal) =
              let descr = "Contrapose the goal." in
              let goal = F.p_not goal in
              let goal = Conditions.(step ~descr (Have goal)) in
              let hs = Conditions.replace ~at:s.id goal (hs , F.p_false) in
              [ "Contrapose" , (fst hs , F.p_not p) ]
            in Applicable contrapose
          | Branch _ | Either _ | State _ | Probe _ ->
            Not_applicable
        end

  end

module Choice =
struct
  let tactical = Tactical.export (new choice)
  let strategy = Strategy.make tactical ~arguments:[]
end

module Absurd =
struct
  let tactical = Tactical.export (new absurd)
  let strategy = Strategy.make tactical ~arguments:[]
end

module Contrapose =
struct
  let tactical = Tactical.export (new contrapose)
  let strategy = Strategy.make tactical ~arguments:[]
end
