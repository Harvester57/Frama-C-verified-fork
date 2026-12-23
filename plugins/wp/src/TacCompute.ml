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
(* --- Compute Term                                                       --- *)
(* -------------------------------------------------------------------------- *)

exception Split of F.term * F.term * F.term
exception Unfold of F.term * Lang.lfun * F.term

let head e =
  if F.lc_closed e && not @@ F.is_primitive e then
    match F.repr e with
    | If(c,a,b) -> raise (Split(c,a,b))
    | Fun(f,es) -> raise (Unfold(e,f,TacUnfold.unfold f es))
    | _ -> ()

(* Verified drop-in (WpVc_core, issue #231): delegate Split(c,a,b) ITE
   case-split guard and branch rewrite construction directly to
   Wp_vc_core_rocq.api_tac_compute_ite. *)
let decode_compute_ite_cases id_c id_a id_b e c a b =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let resolve_slot = function
    | WV.LVar idx when idx = id_c -> c
    | WV.LVar idx when idx = id_a -> a
    | WV.LVar idx when idx = id_b -> b
    | _ -> e
  in
  let decode_branch sub =
    match sub.WV.hyps, sub.WV.goal with
    | WV.SCons (WV.Have (WV.FCmp (WV.RNe, cond_t, _)), _),
      WV.FCmp (WV.REq, repl_t, _) ->
      Some ("If-Then", F.p_bool (resolve_slot cond_t), e, resolve_slot repl_t)
    | WV.SCons (WV.Have (WV.FCmp (WV.REq, cond_t, _)), _),
      WV.FCmp (WV.REq, repl_t, _) ->
      Some ("If-Else", F.p_not (F.p_bool (resolve_slot cond_t)), e, resolve_slot repl_t)
    | _ -> None
  in
  function
  | Some subs -> List.filter_map decode_branch subs
  | None -> []

let compute_ite_split_cases e c a b =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let id_c = 0 in
  let id_a = if F.equal a c then id_c else 1 in
  let id_b =
    if F.equal b c then id_c
    else if F.equal b a then id_a
    else id_a + 1
  in
  let id_g = max id_a id_b + 1 in
  let mk_lt idx t = if F.lc_closed t then WV.LVar idx else WV.LBnd idx in
  let tc = mk_lt id_c c in
  let ta = mk_lt id_a a in
  let tb = mk_lt id_b b in
  let sq =
    { WV.hyps = WV.SNil;
      WV.goal = WV.FCmp (WV.REq, WV.LIte (tc, ta, tb), WV.LVar id_g) }
  in
  decode_compute_ite_cases id_c id_a id_b e c a b
    (WV.api_tac_compute_ite tc ta tb sq)

let process (fd : Tactical.feedback) ?at e =
  try
    let q = Queue.create () in
    let m = ref F.Tset.empty in
    let lookup e =
      head e ;
      m := F.Tset.add e !m ;
      F.lc_iter (fun e -> Queue.push e q) e
    in
    lookup e ;
    while not @@ Queue.is_empty q do
      let e = Queue.pop q in
      if not @@ F.Tset.mem e !m then lookup e ;
    done ;
    Not_applicable
  with
  | Split(c,a,b) ->
    (match compute_ite_split_cases e c a b with
     | [] -> Not_applicable
     | cases ->
       fd#set_title "Compute (split)" ;
       fd#set_descr "Split on if-then-else condition." ;
       Applicable (Tactical.rewrite ?at cases))
  | Unfold(e,f,d) ->
    fd#set_title "Compute (def)" ;
    fd#set_descr "Unfold definition of '%s'." (Lang.Fun.fullname f) ;
    Applicable (Tactical.rewrite ?at ["Definition",F.p_true,e,d])

class compute : Tactical.tactical =
  object
    inherit Tactical.make ~id:"Wp.compute"
        ~title:"Compute"
        ~descr:"Unfold definitions and split on conditions."
        ~params:[]
    method select feedback (s : Tactical.selection) =
      process feedback ?at:(Tactical.at s) (Tactical.selected s)
  end

let tactical = Tactical.export (new compute)
let strategy = Strategy.make tactical ~arguments:[]

(* -------------------------------------------------------------------------- *)
