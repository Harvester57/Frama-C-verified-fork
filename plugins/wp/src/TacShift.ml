(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lang

(* Verified drop-in (WpBackend_core): compute shift multiplier
   via Wp_backend_core_rocq.api_tac_shift. *)
let shift_factor_via_backend ~is_lsl a n =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let vid = max 0 (F.QED.id a) in
  let target =
    if is_lsl then WB.TLsl (WB.TVar vid, WB.TCst (Z.of_int n))
    else WB.TLsr (WB.TVar vid, WB.TCst (Z.of_int n))
  in
  let sq = (WB.SNil, WB.FEq (target, WB.TVar (vid + 1))) in
  match WB.api_tac_shift target sq with
  | Some [ (_, WB.FEq (WB.TMul (_, WB.TCst factor), _)) ]
  | Some [ _; (_, WB.FEq (WB.TQuot (_, WB.TCst factor), _)) ] ->
    Some (F.e_zint factor)
  | _ -> None

let rewrite_shift ~is_lsl e a factor =
  let rewrite descr u v = Tactical.rewrite [ descr , F.p_true , u , v ] in
  if is_lsl then
    (* from selection e='a<<n', rewrites the sequent 'Hs |- G' into:
       - Hs[e := a*2^n] |- G[e := a*2^n)] *)
    let b = F.e_mul a factor in
    rewrite "shift" e b
  else
    (* from selection e='a>>n', rewrites the sequent 'Hs |- G' into:
       - Hs |- 0<=a
       - Hs[e := a/2^n] |- G[e := a/2^n] *)
    let b = F.e_div a factor in
    (fun seq -> ("positive" , (fst seq , F.p_leq F.e_zero a)) ::
                rewrite "shift" e b seq)

let select_is_lsl f =
  if E.(Cint.f_lsl @= f) then true else
  if E.(Cint.f_lsr @= f) then false else
    raise Not_found

let select_int n =
  match F.repr n with
  | Qed.Logic.Kint n ->
    (try Z.to_int n with Z.Overflow -> raise Not_found)
  | _ -> raise Not_found

class shift =
  object
    inherit Tactical.make
        ~id:"Wp.shift"
        ~title:"Logical Shift"
        ~descr:"Transform logical shifts into divisions and multiplications."
        ~params:[]

    method select feedback selection =
      let e = Tactical.selected selection in
      let open Qed.Logic in
      match F.repr e with
      | Fun( f , [a;n] ) ->
        begin
          let is_lsl = select_is_lsl f in
          let n = select_int n in
          if n > 64 then feedback#set_error "Too large shift (64 max.)" ;
          if n < 0 then feedback#set_error "Negative shift (0 min.)" ;
          match shift_factor_via_backend ~is_lsl a n with
          | Some factor -> Tactical.Applicable (rewrite_shift ~is_lsl e a factor)
          | None -> Tactical.Not_applicable
        end
      | _ -> Tactical.Not_applicable

  end

let tactical = Tactical.export (new shift)
let strategy = Strategy.make tactical ~arguments:[]

(* -------------------------------------------------------------------------- *)
(* --- Auto Shift                                                         --- *)
(* -------------------------------------------------------------------------- *)

let is_shift e =
  try
    let open Qed.Logic in
    match F.repr e with
    | Fun( f , [_;n] ) ->
      let _ignore = select_is_lsl f in
      let _ = select_int n in
      true
    | _ -> false
  with Not_found -> false

let rec scan m f e =
  if not (F.Tset.mem e !m) then
    begin
      m := F.Tset.add e !m ;
      if is_shift e then f e else
      if F.lc_closed e then
        F.lc_iter (scan m f) e
    end

class autoshift =
  object

    method id = "wp:bitshift"
    method title = "Auto Bit-Shift"
    method descr = "Decompose logical shifts from current goal."

    method search push (seq : Conditions.sequent) =
      let goal = snd seq in
      let apply e =
        let selection = Tactical.(Inside(Goal goal,e)) in
        push (strategy ~priority:0.5 selection)
      in
      scan (ref F.Tset.empty) apply (F.e_prop goal)

  end

let () = Strategy.register (new autoshift)
