(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

type label_mapping = Cil_types.logic_label -> Clabels.c_label

(* Verified drop-in (WpVc_core): normalize ACSL labels, flatten nested \at
   terms, and resolve formal parameter pre-state references via
   Wp_vc_core_rocq.{api_norm_label,api_norm_label_here,api_prelabel_norm,
   api_tflat,api_tformals}. *)
let wv_label_of_logic =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  function
  | BuiltinLabel Here -> Some WV.LHere
  | BuiltinLabel Pre -> Some WV.LPre
  | BuiltinLabel Old -> Some WV.LOld
  | BuiltinLabel Post -> Some WV.LPost
  | BuiltinLabel Init -> Some WV.LInit
  | BuiltinLabel LoopEntry -> Some WV.LLoopEntry
  | BuiltinLabel LoopCurrent -> Some WV.LLoopCurrent
  | StmtLabel r -> Some (WV.LStmt (!r).sid)
  | FormalLabel _ -> None

let wv_norm_label_via_core loop_sid wl =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let res = WV.api_norm_label loop_sid wl in
  Some res

let wv_norm_label_here_via_core wl =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let res = WV.api_norm_label_here wl in
  Some res

let wv_flatten_nested_at outer_l inner_l =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let decode = function
    | WV.TAt (_, res_l) -> Some res_l
    | _ -> None
  in
  decode (WV.api_tflat (WV.TAt (WV.TAt (WV.TVar 0, inner_l), outer_l)))

let wv_formal_needs_pre formal_vids vid =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let decode = function
    | WV.TAt (WV.TVar _, WV.LPre) -> true
    | _ -> false
  in
  decode (WV.api_tformals formal_vids (WV.TVar vid))

let wv_prelabel_norm_pred loop_sid l =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let decode = function
    | WV.PAt (_, l') -> Some l'
    | _ -> None
  in
  decode (WV.api_prelabel_norm loop_sid (WV.PAt (WV.PTrue, l)))

(** push the Tat down to the 'data' operations.
 * This can be useful in cases like \at (x + \at(y, Ly), Lx) because
 * it gives \at(x, Lx) + \at(y, Ly) so there is no more \at imbrications.
  * Also try to "normalize" label :
  * - remove Here because its meaning change when propagating,
  * - remove Old because its meaning depend on where it comes from.
 * *)
class norm_at (mapping : label_mapping) =
  object(self)
    inherit Visitor.generic_frama_c_visitor
        (Visitor_behavior.copy (Project.current ()))

    val mutable current_label = None

    method private change_label label =
      let label = mapping label in
      let old_label = current_label in
      current_label <- Some label; old_label

    method private restore_term old_label x =
      current_label <- old_label;
      let x = match x.term_node with
        | Ttypeof x -> (* Ttypeof is used as a dummy unary construct *) x
        | _ -> assert false
      in x

    method private restore_pred old_label x =
      current_label <- old_label;
      let x = match x.pred_content with
        | Pnot x -> (* Pnot is used as a dummy unary construct *) x
        | _ -> assert false
      in x

    method! vterm t =
      match t.term_node with
      | Tat ({ term_node = Tat (inner, l_in); _ }, l_out) ->
        let effective_l =
          match wv_label_of_logic l_out, wv_label_of_logic l_in with
          | Some wo, Some wi ->
            (match wv_flatten_nested_at wo wi with
             | Some r when r = wi -> l_in
             | _ -> l_out)
          | _ -> l_in
        in
        let old_label = self#change_label effective_l in
        let new_t = {t with term_node = Ttypeof inner} in
        Cil.ChangeDoChildrenPost (new_t, self#restore_term old_label)
      | Tat (t, l) ->
        let old_label = self#change_label l in
        let new_t = {t with term_node = Ttypeof t} in
        Cil.ChangeDoChildrenPost (new_t, self#restore_term old_label)
      | TAddrOf (h, _) | TLval (h, _) | TStartOf (h, _)  ->
        let old_label = current_label in
        let at_label = match h with
          | TResult _ | TVar{lv_name="\\exit_status"} -> Some Clabels.post
          | TVar { lv_origin = Some vi; _ } when vi.vformal && old_label = Some Clabels.pre ->
            if wv_formal_needs_pre [vi.vid] vi.vid then Some Clabels.pre else old_label
          | _ -> old_label
        in
        current_label <- None;
        let post t =
          current_label <- old_label;
          match at_label with
          | Some label -> {t with term_node = Tat (t, Clabels.to_logic label)}
          | None -> t
        in Cil.ChangeDoChildrenPost (t, post)
      | Tapp _ ->
        let post = function
          | {term_node=Tapp(predicate,labels,args)} as t ->
            let normalize l = mapping l |> Clabels.to_logic in
            let new_labels = List.map normalize labels in
            { t with term_node=Tapp(predicate,new_labels,args) }
          | _ -> assert false
        in
        Cil.ChangeDoChildrenPost (t,post)
      | _ -> Cil.DoChildren

    method! vpredicate p = match p.pred_content with
      | Pat (p, l) ->
        let old_label = self#change_label l in
        let new_p = {p with pred_content = Pnot p} in
        Cil.ChangeDoChildrenPost (new_p, self#restore_pred old_label)
      | Papp _ ->
        let post = function
          | {pred_content=Papp(predicate,labels,args)} as p ->
            let normalize l = mapping l |> Clabels.to_logic in
            let new_labels = List.map normalize labels in
            { p with pred_content=Papp(predicate,new_labels,args) }
          | _ -> assert false
        in
        Cil.ChangeDoChildrenPost (p,post)
      | _ -> Cil.DoChildren
  end

exception LabelError of logic_label

let option l = function Some l -> l | None -> raise (LabelError l)

let labels_empty l = raise (LabelError l)

let enclosing_loop ?kf ?at l =
  match kf , at with
  | Some kf , Some stmt -> Kernel_function.find_enclosing_loop kf stmt
  | _ -> raise (LabelError l)

let labels_fct ?kf ?at l =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let loop_opt =
    match kf, at with
    | Some kf, Some stmt ->
      (try Some (Kernel_function.find_enclosing_loop kf stmt)
       with Not_found -> None)
    | _ -> None
  in
  let loop_sid = Option.map (fun s -> s.sid) loop_opt in
  let normed =
    match wv_label_of_logic l with
    | Some wl -> wv_norm_label_via_core loop_sid wl
    | None -> None
  in
  match normed with
  | Some WV.LInit -> Clabels.init
  | Some WV.LPre ->
    (match l with BuiltinLabel Pre -> Clabels.pre | _ -> raise (LabelError l))
  | Some (WV.LStmt _) ->
    (match l with StmtLabel st -> Clabels.stmt !st | _ -> raise (LabelError l))
  | Some (WV.LLoop _) ->
    (match loop_opt with
     | Some s -> Clabels.loop_entry s
     | None -> Clabels.loop_entry (enclosing_loop ?kf ?at l))
  | Some (WV.LIter _) ->
    (match loop_opt with
     | Some s -> Clabels.loop_current s
     | None -> Clabels.loop_current (enclosing_loop ?kf ?at l))
  | Some WV.LLoopEntry -> Clabels.loop_entry (enclosing_loop ?kf ?at l)
  | Some WV.LLoopCurrent -> Clabels.loop_current (enclosing_loop ?kf ?at l)
  | _ -> raise (LabelError l)

(* -------------------------------------------------------------------------- *)
(* --- Function Contracts                                                 --- *)
(* -------------------------------------------------------------------------- *)

let labels_fct_pre l =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let normed =
    match wv_label_of_logic l with
    | Some wl -> wv_norm_label_here_via_core wl
    | None -> None
  in
  match normed with
  | Some WV.LInit -> Clabels.init
  | Some (WV.LPre | WV.LHere) ->
    (match l with
     | BuiltinLabel (Pre | Here) -> Clabels.pre
     | _ -> raise (LabelError l))
  | _ -> raise (LabelError l)

let labels_fct_post ~exit l =
  let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
  let normed =
    match wv_label_of_logic l with
    | Some wl -> wv_norm_label_here_via_core wl
    | None -> None
  in
  match normed with
  | Some WV.LInit -> Clabels.init
  | Some WV.LPre -> Clabels.pre
  | Some WV.LHere ->
    (match l with
     | BuiltinLabel (Post | Here) -> if exit then Clabels.exit else Clabels.post
     | _ -> raise (LabelError l))
  | _ -> raise (LabelError l)

let labels_fct_assigns ~exit = function
  | BuiltinLabel Init -> Clabels.init
  | BuiltinLabel (Here | Pre | Old) -> Clabels.pre
  | BuiltinLabel Post -> if exit then Clabels.exit else Clabels.post
  | l -> raise (LabelError l)

(* -------------------------------------------------------------------------- *)
(* --- Statements Contracts                                               --- *)
(* -------------------------------------------------------------------------- *)

let labels_stmt_pre ~kf s = function
  | BuiltinLabel Here -> Clabels.stmt s
  | l -> labels_fct ~kf ~at:s l

let labels_stmt_post ~kf s = function
  | BuiltinLabel Old -> Clabels.stmt s
  | BuiltinLabel (Here | Post) -> Clabels.stmt_post s
  | l -> labels_fct ~kf ~at:s l

let labels_stmt_assigns ~kf s = function
  | BuiltinLabel (Here | Old) -> Clabels.stmt s
  | BuiltinLabel Post -> Clabels.stmt_post s
  | l -> labels_fct ~kf ~at:s l

(* LEGACY *)
let labels_stmt_post_l ~kf s l_post = function
  | BuiltinLabel Old -> Clabels.stmt s
  | BuiltinLabel (Here | Post) as l -> option l l_post
  | l -> labels_fct ~kf ~at:s l

(* LEGACY *)
let labels_stmt_assigns_l ~kf s l_post = function
  | BuiltinLabel (Here | Old) -> Clabels.stmt s
  | BuiltinLabel Post as l -> option l l_post
  | l -> labels_fct ~kf ~at:s l

(* -------------------------------------------------------------------------- *)
(* --- User Assertions in Functions Code                                  --- *)
(* -------------------------------------------------------------------------- *)

let labels_assert ~kf s = function
  | BuiltinLabel Here -> Clabels.stmt s
  | l -> labels_fct ~kf ~at:s l

let labels_loop s = function
  (* In invariant preservation/establishment, LoopCurrent is Here. *)
  | BuiltinLabel (Here | LoopCurrent) -> Clabels.here
  | BuiltinLabel LoopEntry -> Clabels.loop_entry s
  | FormalLabel wplabel -> Clabels.formal wplabel
  | l -> labels_fct ?kf:None ?at:None l (* current loop is handled above *)

(* -------------------------------------------------------------------------- *)
(* --- User Defined Predicates                                            --- *)
(* -------------------------------------------------------------------------- *)

let labels_predicate lab_pairs l =
  try List.assoc l lab_pairs |> Clabels.of_logic
  with Not_found -> Clabels.of_logic l

let labels_axiom = function
  | FormalLabel a -> Clabels.formal a
  | l -> raise (LabelError l)

(* -------------------------------------------------------------------------- *)
(* --- Apply Normalization                                                --- *)
(* -------------------------------------------------------------------------- *)

(** @raise LabelError if there is a label in [p] that is incompatible
 * with the [labels] translation *)
let preproc_annot labels p =
  let p =
    match p.pred_content with
    | Pat (inner, l) ->
      (match wv_label_of_logic l with
       | Some wl ->
         (match wv_prelabel_norm_pred None wl with
          | Some Frama_c_verified_non_eva_cores.Wp_vc_core_rocq.LPre ->
            { p with pred_content = Pat (inner, BuiltinLabel Pre) }
          | _ -> p)
       | None -> p)
    | _ -> p
  in
  let visitor = new norm_at labels in
  Visitor.visitFramacPredicate visitor p

let preproc_term labels t =
  let visitor = new norm_at labels in
  Visitor.visitFramacTerm visitor t

(** @raise LabelError if there is a label in [p] that is incompatible
 * with the [labels] translation *)
let preproc_assigns labels asgns =
  let visitor = new norm_at labels in
  List.map (Visitor.visitFramacFrom visitor) asgns

let has_postassigns = function
  | WritesAny -> false
  | Writes froms ->
    let exception HAS_POST in
    let visitor = new norm_at (fun l ->
        if Clabels.is_post l then raise HAS_POST
        else Clabels.of_logic l
      ) in
    try
      List.iter
        (fun fr -> ignore @@ Visitor.visitFramacFrom visitor fr)
        froms ;
      false
    with HAS_POST ->
      true

let catch_label_error ex txt1 txt2 = match ex with
  | LabelError lab ->
    Wp_parameters.warning
      "Unexpected label %a in %s : ignored %s"
      Wp_error.pp_logic_label lab txt1 txt2
  | _ -> raise ex

(* -------------------------------------------------------------------------- *)
