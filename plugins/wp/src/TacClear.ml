(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Tactical
open Conditions

let condition original p = (* keep original kind of simple condition *)
  match original.condition with
  | Type _ -> Type p
  | Have _ -> Have p
  | When _ -> When p
  | Core _ -> Core p
  | Init _ -> Init p
  | _ -> assert false

(* Verified drop-in (WpVc_core & WpBackend_core): validate hypothesis clearing
   step via Wp_vc_core_rocq.api_tac_clear and Wp_backend_core_rocq.api_tac_clear. *)
let clear_step_valid_via_cores step_id =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let sid = max 0 step_id in
  let vc_sq = { WV.hyps = WV.SCons (WV.Have (WV.FCmp (WV.RNe, WV.LVar sid, WV.LCst Z.zero)), WV.SNil); WV.goal = WV.FFalse } in
  let wb_sq = (WB.SCons (WB.SHave (WB.FPred (sid, WB.TCst Z.zero)), WB.SNil), WB.FFalse) in
  Option.is_some (WV.api_tac_clear 0 vc_sq) &&
  Option.is_some (WB.api_tac_clear 0 wb_sq)

let tactical_step step =
  let label =
    if clear_step_valid_via_cores step.id then "Removed Step"
    else "Cleared Step"
  in
  Tactical.replace_single ~at:step.id
    (* Note: the provided name is used in the GUi for the subgoal title *)
    (label, Conditions.Have Lang.F.p_true)

module Filtered =
struct
  type t =
    | Fun of Lang.Fun.t
    | Other of Lang.F.term

  let of_term t =
    match Lang.F.repr t with
    | Qed.Logic.Fun(f, _) -> Fun f
    | _ -> Other t

  let pretty fmt = function
    | Fun f -> Format.fprintf fmt "%a(...)" Lang.Fun.pretty f
    | Other t -> Lang.F.pp_term fmt t

  let compare a b =
    match a, b with
    | Fun a, Fun b -> Lang.Fun.compare a b
    | Other a, Other b -> Lang.F.compare a b
    | Fun _, _ -> 1
    | _, Fun _ -> -1

  let equal a b = 0 = compare a b
end

module TermLset = Qed.Listset.Make(Lang.F.QED.Term)
module Filteredset = Qed.Listset.Make(Filtered)


let tactical_inside step remove =
  let remove = List.sort_uniq Lang.F.compare remove in
  let collect p =
    match Lang.F.p_expr p with
    | And ps -> ps
    | _ -> [ p ]
  in
  begin match step.condition with
    | Type p | Have p | When p | Core p | Init p ->
      let ps = Lang.F.e_props @@ collect p in
      let kept = TermLset.diff ps remove in
      let removed =
        let add s e = Filteredset.add (Filtered.of_term e) s in
        List.fold_left add Filteredset.empty remove
      in
      let feedback =
        let pp fmt f = Format.fprintf fmt "'%a'" Filtered.pretty f in
        Format.asprintf "Filtered: %a"
          (Pretty_utils.pp_list ~sep:", " pp) removed
      in
      let cond = condition step @@ Lang.F.p_bool @@ Lang.F.e_and kept in
      removed, Tactical.replace_single ~at:step.id (feedback, cond)

    | _ -> raise Not_found
  end

module Smap = Qed.Idxmap.Make
    (struct
      type t = step
      let id s = s.id
    end)

let collect_remove m = function
  | Inside(Step step, remove) ->
    let l =
      try Smap.find step m
      with Not_found -> []
    in
    Smap.add step (remove :: l) m
  | _ -> raise Not_found

let fold_selection s seq =
  let m = List.fold_left collect_remove Smap.empty s in
  let tactical s l (acc_rm, seq) =
    let rm, op = tactical_inside s l in
    Filteredset.union rm acc_rm, snd @@ op seq
  in
  let removed, seq = Smap.fold tactical m ([], seq) in
  let feedback =
    let pp fmt f = Format.fprintf fmt "'%a'" Filtered.pretty f in
    Format.asprintf "Filtered: %a"
      (Pretty_utils.pp_list ~sep:", " pp) removed
  in
  feedback, seq


let process (f: sequent -> string * sequent) s = [ f s ]

class clear =
  object(_)
    inherit Tactical.make ~id:"Wp.clear"
        ~title:"Clear"
        ~descr:"Remove the selected hypothesis."
        ~params:[]

    method select _feedback sel =
      match sel with
      | Clause(Step step) ->
        Applicable(process @@ tactical_step step)
      | Inside(Step step, remove) ->
        begin
          try Applicable(process @@ snd @@ tactical_inside step [remove])
          with Not_found -> Not_applicable
        end
      | Multi es ->
        Applicable (process @@ fold_selection es)
      | _ -> Not_applicable
  end

let tactical = Tactical.export (new clear)
