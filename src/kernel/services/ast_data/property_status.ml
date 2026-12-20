(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(**************************************************************************)
(** {3 Datatypes} *)
(**************************************************************************)

module Caml_hashtbl = Hashtbl
open Emitter

module Emitted = struct
  type t = True | False_if_reachable | False_and_reachable | Dont_know
end
type emitted_status = Emitted.t =
    True | False_if_reachable | False_and_reachable | Dont_know

module Emitted_status =
  Datatype.Make_with_collections
    (struct
      type t = emitted_status
      include Datatype.Serializable_undefined
      let name = "Property_status.emitted_status"
      let reprs = [ True; False_if_reachable; False_and_reachable; Dont_know ]
      let mem_project = Datatype.never_any_project
      let pretty fmt s =
        Format.fprintf fmt "%s"
          (match s with
           | True -> "VALID"
           | False_if_reachable | False_and_reachable -> "**NOT** VALID"
           | Dont_know -> "unknown")
      let compare (s1:t) s2 = Stdlib.compare s1 s2
      let equal (s1:t) s2 = s1 = s2
      let hash (s:t) = Caml_hashtbl.hash s
    end)

type emitter_with_properties =
  { emitter: Usable_emitter.t;
    mutable properties: Property.t list;
    logical_consequence: bool }

module Emitter_with_properties =
  Datatype.Make_with_collections
    (struct
      type t = emitter_with_properties
      let name = "Property_status.emitter"
      let rehash = Datatype.identity
      let structural_descr = Structural_descr.t_abstract
      let reprs =
        List.fold_left
          (fun acc e ->
             { emitter = e;
               properties = Property.reprs;
               logical_consequence = false }
             :: acc)
          []
          Usable_emitter.reprs

      let equal x y = Usable_emitter.equal x.emitter y.emitter
      let compare x y = Usable_emitter.compare x.emitter y.emitter
      let hash x = Usable_emitter.hash x.emitter

      let copy = Datatype.undefined
      let pretty fmt e = Usable_emitter.pretty fmt e.emitter
      let mem_project = Datatype.never_any_project
    end)

type inconsistent =
  { valid: emitter_with_properties list;
    invalid: emitter_with_properties list }

module Local = struct
  type t =
    | Never_tried
    | Best of emitted_status * emitter_with_properties list
    | Inconsistent of inconsistent
end

type status = Local.t =
  | Never_tried
  | Best of emitted_status * emitter_with_properties list
  | Inconsistent of inconsistent

module L = Datatype.Make
    (struct
      type t = status
      include Datatype.Serializable_undefined
      let name = "Property_status.t"
      let reprs =
        let l = Emitter_with_properties.reprs in
        [ Never_tried; Best(True, l); Inconsistent { valid = l; invalid = l } ]
      let mem_project = Datatype.never_any_project
      let pretty fmt s =
        let pp_emitters = List.pretty_text Emitter_with_properties.pretty in
        match s with
        | Never_tried -> Format.fprintf fmt "no verification attempted"
        | Best(Dont_know as s, l) ->
          Format.fprintf fmt "@[%a@ @[(tried by %a)@]@]"
            Emitted_status.pretty s
            pp_emitters l
        | Best(True | False_if_reachable | False_and_reachable as s, l) ->
          Format.fprintf fmt "@[%a according to %a%s@]"
            Emitted_status.pretty s
            pp_emitters l
            (match l with
             | [] -> assert false
             | { properties = [] } :: _ -> ""
             | { properties = _ :: _ } :: _ -> " (under hypotheses)")
        | Inconsistent i ->
          Format.fprintf fmt "@[<hv 2>inconsistent status:@ \
                              @[%a according to %a@]@ \
                              @[but %a according to %a@]"
            Emitted_status.pretty True pp_emitters i.valid
            Emitted_status.pretty False_if_reachable pp_emitters i.invalid
    end)
include L

(**************************************************************************)
(** {3 Projectified tables} *)
(**************************************************************************)

let register_as_kernel_logical_consequence_ref =
  Extlib.mk_fun "register_as_kernel_logical_consequence_ref"

(* property -> emitter -> emitted_status *)

module Status =
  Emitter.Make_table
    (Property.Hashtbl)
    (struct
      include Emitter_with_properties
      let local_clear p h =
        Hashtbl.clear h;
        !register_as_kernel_logical_consequence_ref p
      let usable_get e = e.emitter
      let get e = Emitter.Usable_emitter.get e.emitter
    end)
    (Emitted_status)
    (struct
      let name = "Property_status.Status"
      let dependencies = [ Ast.self ]
      let kinds = [ Emitter.Property_status ]
      let size = 97
    end)

let self = Status.self
let () = Ast.add_monotonic_state self

let iter_on_statuses f ip =
  try
    let h = Status.find ip in
    Emitter_with_properties.Hashtbl.iter f h
  with Not_found -> ()

let fold_on_statuses f ip acc =
  try
    let h = Status.find ip in
    Emitter_with_properties.Hashtbl.fold f h acc
  with Not_found -> acc

let iter f = Status.iter (fun p _ -> f p)
let fold f = Status.fold (fun p _ -> f p)
let iter_sorted ~cmp f = Status.iter_sorted ~cmp (fun p _ -> f p)
let fold_sorted ~cmp f = Status.fold_sorted ~cmp (fun p _ -> f p)

(* ok to be computed once right now since there is no parameter dependency *)
let usable_kernel_emitter = Emitter.get Emitter.kernel

(* property --> properties and emitters which use it as hypothesis *)
module Hypotheses =
  State_builder.Hashtbl
    (Property.Hashtbl)
    (Datatype.Ref
       (Datatype.List(Datatype.Pair(Property)(Emitter_with_properties))))
    (struct
      let name = "Property_status.Hypotheses"
      let dependencies = [ self ]
      let size = 97
    end)

let () =
  Status.add_hook_on_remove
    (fun e ppt _ ->
       (* remove the properties from the hypotheses table *)
       let remove h =
         try
           let l = Hypotheses.find h in
           l := List.filter (fun (ppt', _) -> not (Property.equal ppt ppt')) !l
         with Not_found ->
           ()
       in
       List.iter remove e.properties)


module Valid_cycles : sig
  val add: Emitter.t -> Property.Set.t -> unit
  val _mem: Usable_emitter.t -> Property.t list -> bool
  val self: State.t
end = struct

  module S =
    State_builder.Hashtbl
      (Datatype.String.Hashtbl) (* name of the emitter *)
      (Property.Set)
      (struct
        let size = 7
        let dependencies = [ self ]
        let name = "Property_status.Valid_cycles"
      end)

  let self = S.self
  let () = Ast.add_monotonic_state self

  let _mem e path =
    try
      let all_cycles = S.find_all (Usable_emitter.get_name e) in
      List.exists
        (fun set -> List.for_all (fun p -> Property.Set.mem p set) path)
        all_cycles
    with Not_found ->
      false

  let add e path = S.add (Emitter.get_name e) path

end

let legal_dependency_cycle = Valid_cycles.add

(* Those are the states that go together with the statuses themselves. In
   particular, they must not be cleared unless {!self} is. *)
let linked_to_self =
  State_selection.(of_list [Hypotheses.self; Valid_cycles.self])

(**************************************************************************)
(** {3 Unconsolidated property status} *)
(**************************************************************************)

exception Inconsistent_emitted_status of emitted_status * emitted_status

(* @return [true] if the strongest is the first parameter. [false] otherwise.
   In case of equality, return [false].
   @raise Inconsistent_emitted_status if the check fails *)
let check_strongest_emitted x y = match x, y with
  | True, (False_if_reachable | False_and_reachable)
  | (False_if_reachable | False_and_reachable), True ->
    raise (Inconsistent_emitted_status (x, y))
  | Dont_know, (True | False_if_reachable | False_and_reachable | Dont_know)
  | True, True
  | False_if_reachable, (False_and_reachable | False_if_reachable)
  | False_and_reachable, False_and_reachable
    -> false
  | (True | False_if_reachable | False_and_reachable), Dont_know
  | False_and_reachable, False_if_reachable
    -> true

(* [strengthen emitter emitted_status status] gets [status] and updates it
   according to [emitted_status] (which was emitted by [emitter]): that returns
   the strongest status between them, or an inconsistency if any. *)
let strengthen emitter emitted_status status =
  match status, emitted_status with
  | Never_tried, (True | False_if_reachable | False_and_reachable | Dont_know)
    ->
    (* was not tried, but now we have tried :) *)
    Best(emitted_status, [ emitter ])
  | Best(s, l), s2 when s = s2 ->
    (* status are equal: update the emitters *)
    Best(s, emitter :: l)
  | Best(s, l), s2 (* when s <> emitted_status *) ->
    (try
       let first = check_strongest_emitted s s2 in
       if first then
         (* the old one is the strongest, keep it *)
         status
       else
         (* the new one is the strongest, replace the old one *)
         Best(emitted_status, [ emitter ])
     with Inconsistent_emitted_status _ ->
       (* inconsistency detected *)
       (match s with
        | True ->
          assert (emitted_status = False_if_reachable
                  || emitted_status = False_and_reachable);
          (* the old one is valid, but the new one is invalid *)
          Inconsistent { valid = l; invalid = [ emitter ] }
        | False_if_reachable | False_and_reachable ->
          assert (emitted_status = True);
          (* the old one is invalid, but the new one is valid *)
          Inconsistent { valid = [ emitter ]; invalid = l }
        | Dont_know -> assert false))
  | Inconsistent i, True ->
    (* was already inconsistent and the new one is valid: update the valid
       field *)
    Inconsistent { i with valid = emitter :: i.valid }
  | Inconsistent i, (False_if_reachable | False_and_reachable) ->
    (* was already inconsistent and the new one is invalid: update the invalid
       field *)
    Inconsistent { i with invalid = emitter :: i.invalid }
  | Inconsistent _, Dont_know ->
    (* was already inconsistent, but the new one gets no new info: ignore it *)
    status

exception Unmergeable

(* @return [true] if one must keep the status of the first parameter.
   [false] otherwise. In case of equality, return [false].
   @raise Unmergeable *)
let merge_distinct_emitted x y = match x, y with
  | False_and_reachable, (True | Dont_know | False_if_reachable)
  | Dont_know, (True | False_if_reachable) -> true
  | (True | False_if_reachable | Dont_know), False_and_reachable
  | (False_if_reachable | True | Dont_know), Dont_know
  | False_if_reachable, False_if_reachable
  | False_and_reachable, False_and_reachable
  | True, True -> false
  | False_if_reachable, True | True, False_if_reachable ->
    raise Unmergeable

type property_kind =
  | Admitted (* Admitted property with a [Considered_valid] status. *)
  | Unverifiable (* Postconditions and assigns of functions without code. *)
  | Consequence of Property.identified_property list (* Logical consequence. *)
  | Tautology (* Always valid. *)
  | Ignored (* Property with no logical status. *)
  | Verifiable

let is_admitted_code_annot = function
  | Cil_types.AAssert (_, tp)
  | Cil_types.AInvariant (_, _, tp) -> tp.tp_kind = Admit
  | _ -> false

let rec is_admitted = function
  | Property.IPPredicate ip -> ip.ip_pred.ip_content.tp_kind = Admit
  | IPLemma lemma -> lemma.il_pred.tp_kind = Admit
  | IPCodeAnnot ca -> is_admitted_code_annot ca.ica_ca.annot_content
  | IPPropertyInstance instance -> is_admitted instance.ii_ip
  | _ -> false

let is_verifiable = function
  | Property.IPPredicate {ip_kind = PKEnsures _ | PKTerminates; ip_kf = kf }
  | IPAssigns {ias_kf = kf}
  | IPFrom {if_kf = kf}
  | IPAllocation {ial_kf = kf} -> Kernel_function.has_definition kf
  | _ -> true

let property_kind = function
  | Property.IPAxiomatic {iax_props} -> Consequence iax_props
  | IPBehavior {ib_kf; ib_kinstr; ib_active; ib_bhv} ->
    (* logical consequence of its postconditions *)
    let active = Datatype.String.Set.elements ib_active in
    let post =
      Property.ip_post_cond_of_behavior ib_kf ib_kinstr ~active ib_bhv
    in
    Consequence post
  | IPReachable {ir_kf; ir_kinstr; ir_program_point} ->
    begin
      match ir_kf, ir_kinstr, ir_program_point with
      | None, Kglobal, Before -> Tautology
      | None, Kglobal, After -> assert false
      | None, Kstmt _, _ ->
        Kernel.fatal "reachability of a stmt without function"
      | Some kf, Kglobal, Before when Kernel_function.is_main kf -> Tautology
      | _ -> Verifiable
    end
  | p ->
    if Property.has_status p then
      if is_admitted p then Admitted else
      if is_verifiable p then Verifiable else Unverifiable
    else Ignored

module Register_hook = Hook.Build (struct type t = Property.t end)

let register_property_add_hook = Register_hook.extend

module Status_hook = Hook.Build
    (struct type t = emitter_with_properties * Property.t * emitted_status end)

(* Statuses are automatically removed by Emitter.Make_table when a correctness
   parameter of its emitter changes, in which case update hooks must be applied:
   the property is not necessarily removed but its status changes. *)
let () = Status.add_hook_on_remove (fun e ip s -> Status_hook.apply (e, ip, s))

let register_status_update_hook f =
  Status_hook.extend
    (fun (emitter, property, status) -> f emitter property status)

let rec register ppt =
  Kernel.debug ~dkey:Kernel.dkey_prop_status_reg
    "REGISTERING %a in %a"
    Property.pretty ppt
    Project.pretty (Project.current ());
  if Status.mem ppt then
    Kernel.fatal "trying to register twice property @[<hov 2>'%a'@].@\n\
                  That is forbidden (kernel invariant broken)."
      Property.pretty ppt;
  let h = Emitter_with_properties.Hashtbl.create 7 in
  Status.add ppt h;
  Register_hook.apply ppt;
  register_as_kernel_logical_consequence ppt

and register_as_kernel_logical_consequence ppt =
  match property_kind ppt with
  | Consequence ips -> logical_consequence Emitter.kernel ppt ips
  | Tautology -> emit_valid ppt
  | Admitted | Unverifiable | Ignored | Verifiable -> ()

and unsafe_emit_and_get e ~hyps ~auto ppt ?(distinct=false) s =
  Kernel.feedback ~dkey:Kernel.dkey_prop_status_emit
    "@[%a emits status@ %a for property@ %a@ under %d hypothesis@]"
    Emitter.pretty e
    Emitted_status.pretty s
    Property.pretty ppt
    (List.length hyps);
  try
    let by_emitter = Status.find ppt in
    let emitter =
      { emitter = Emitter.get e;
        properties = hyps;
        logical_consequence = auto }
    in
    let emit s =
      (* first remove from the hypotheses table, each binding [(previous
         hypothesis of e, ppt)]. These hypotheses are stored together with the
         associated emitter as a key of [by_emitter]. Since there is no way to
         get a key [k'] of an hashtable which is equal to [k] for the
         hashtable equality, we have to iterate over the [by_emitter] table to
         find it. Hopefully the number of emitters by property is low. *)
      (try
         Emitter_with_properties.Hashtbl.iter
           (fun e' _ ->
              if Usable_emitter.equal (Emitter.get e) e'.emitter then begin
                (* the status [Dont_know] is unused by the call below *)
                Status.apply_hooks_on_remove e' ppt Dont_know;
                raise Exit
              end)
           by_emitter
       with Exit ->
         ());
      (* then, clear the dependencies (but not the related internal states,
         see MR #496) *)
      let selection = State_selection.only_dependencies Status.self in
      let selection = State_selection.diff selection linked_to_self in
      Project.clear ~selection ();
      (* finally, replace the old emitter by the new one *)
      let add e s =
        Emitter_with_properties.Hashtbl.replace by_emitter e s;
        List.iter
          (function
            | Property.IPOther _ -> ()
            | h ->
              let pair = ppt, e in
              try
                let l = Hypotheses.find h in
                l := pair :: !l
              with Not_found ->
                Hypotheses.add h (ref [ pair ]))
          e.properties
      in
      (match s with
       | True -> add emitter s
       | Dont_know ->
         add emitter s
       | False_and_reachable ->
         (match hyps with
          | [] -> add emitter s
          | _ :: _ -> Kernel.fatal "Emitter %a proves invalidity of %a under \
                                    hypotheses: unsound!" Emitter.pretty e Property.pretty ppt)
       | False_if_reachable ->
         (match ppt with
          | Property.IPReachable _ ->
            Kernel.fatal "Emitter %a proves %a by using itself: unsound!"
              Emitter.pretty e Property.pretty ppt
          | _ -> ());
         (match hyps with
          | [] ->
            let reach_ppt = Property.ip_reachable_ppt ppt in
            if property_kind reach_ppt = Tautology then emit_valid reach_ppt;
            add { emitter with properties = [ reach_ppt ] } s
          | _ :: _ -> Kernel.fatal "Emitter %a proves invalidity of %a under \
                                    hypotheses: unsound!" Emitter.pretty e Property.pretty ppt));
      Status_hook.apply (emitter, ppt, s);
      s
    in
    (try
       if auto then
         (* registering again a logical consequence because dependencies change,
            thus erase the previous (now erroneous) calculus *)
         emit s
       else
         let old_s = Emitter_with_properties.Hashtbl.find by_emitter emitter in
         try
           let first =
             if distinct then merge_distinct_emitted s old_s
             else check_strongest_emitted s old_s
           in if first then emit s else old_s
         with
         | Unmergeable -> emit Dont_know
         | Inconsistent_emitted_status _ -> emit False_if_reachable
     with Not_found ->
       emit s)
  with Not_found ->
  (* assume that all ACSL properties are registered, except non-ACSL and
     conjunctions ones (but conjunctions are automatically computed and so
     already registered) *)
  match ppt with
  | Property.IPOther _ | Property.IPReachable _
  | Property.IPPropertyInstance _ ->
    register ppt;
    unsafe_emit_and_get e ~hyps ~auto ppt ~distinct s
  | Property.IPPredicate _ | Property.IPCodeAnnot _ | Property.IPComplete _
  | Property.IPDisjoint _ | Property.IPAssigns _ | Property.IPFrom _
  | Property.IPAllocation _ | Property.IPDecrease _ | Property.IPBehavior _
  | Property.IPAxiomatic _ | Property.IPModule _ | Property.IPLemma _
  | Property.IPTypeInvariant _ | Property.IPGlobalInvariant _
  | Property.IPExtended _ ->
    Kernel.fatal "unregistered property %a" Property.pretty ppt

and logical_consequence e ppt hyps =
  ignore (unsafe_emit_and_get e ~hyps ~auto:true ppt Dont_know)

and emit_valid ppt =
  ignore (unsafe_emit_and_get Emitter.kernel ~hyps:[] ~auto:true ppt True)

let () =
  register_as_kernel_logical_consequence_ref :=
    register_as_kernel_logical_consequence

let emit_and_get e ~hyps ppt ?distinct s =
  match property_kind ppt with
  | Admitted | Consequence _ | Ignored ->
    Kernel.fatal
      "Only the kernel should set the status of property %a (%a, %a)"
      Property.pretty ppt Emitter.pretty e Emitted_status.pretty s
  | Verifiable | Tautology | Unverifiable ->
    unsafe_emit_and_get e ~hyps ~auto:false ppt ?distinct s

let emit e ~hyps ppt ?distinct s = ignore (emit_and_get e ~hyps ppt ?distinct s)

(* remove each status that used [hyp] as hypothesis *)
let remove_when_used_as_hypothesis hyp =
  try
    let l = Hypotheses.find hyp in
    let remove (ppt, e) =
      if e.logical_consequence then
        (* only remove [hyp] from hypotheses without killing the status *)
        e.properties <- List.filter (fun ppt' -> ppt' != hyp) e.properties
      else
        let by_emitter = try Status.find ppt with Not_found -> assert false in
        Emitter_with_properties.Hashtbl.remove by_emitter e
    in
    List.iter remove !l
  with Not_found ->
    ()

(* remove each hypothesis of [ppt] from the hypotheses table *)
let remove_hyps_from_hypotheses ppt =
  try
    let by_emitter = Status.find ppt in
    Emitter_with_properties.Hashtbl.iter
      (fun e s -> Status.apply_hooks_on_remove e ppt s)
      by_emitter
  with Not_found ->
    ()

module Remove_hook = Hook.Build(struct type t = Property.t end)

let register_property_remove_hook = Remove_hook.extend

let remove ppt =
  Kernel.debug ~dkey:Kernel.dkey_prop_status_reg "REMOVING %a in %a"
    Property.pretty ppt
    Project.pretty (Project.current ());
  remove_when_used_as_hypothesis ppt;
  remove_hyps_from_hypotheses ppt;
  Status.remove ppt;
  Remove_hook.apply ppt

let merge ~old l =
  let dkey = Kernel.dkey_prop_status_merge in
  let property_id fmt p =
    Format.fprintf fmt "%a(%d)" Property.pretty p (Property.hash p)
  in
  Kernel.feedback ~dkey
    "MERGING ###%a###@\nWITH ###%a###"
    (Pretty_utils.pp_list ~sep:"\n###" property_id) old
    (Pretty_utils.pp_list ~sep:"\n###" property_id) l;
  let old_h = Property.Hashtbl.create 17 in
  List.iter
    (fun p ->
       if not (Status.mem p) then
         Kernel.fatal "Unknown property %a" property_id p;
       Property.Hashtbl.add old_h p ())
    old;
  List.iter
    (fun p ->
       if Property.Hashtbl.mem old_h p then begin
         (* [p] belongs to both lists *)
         Kernel.feedback ~dkey "UNCHANGED %a" Property.pretty p;
         Property.Hashtbl.remove old_h p;
         (* if [p] was a logical consequence, its dependencies may change *)
         register_as_kernel_logical_consequence p
       end else begin
         (* [p] belongs only to the new list *)
         Kernel.feedback ~dkey "ADD %a" Property.pretty p;
         register p
       end)
    l;
  (* remove the properties which are not in the new list *)
  Property.Hashtbl.iter
    (fun p () ->
       Kernel.feedback ~dkey "REMOVE BY MERGE %a" Property.pretty p;
       remove p)
    old_h

let conjunction s1 s2 = match s1, s2 with
  (* order does matter *)
  | False_and_reachable, _ | _, False_and_reachable -> False_and_reachable
  | False_if_reachable, _ | _, False_if_reachable -> False_if_reachable
  | Dont_know, _ | _, Dont_know -> Dont_know
  | True, True -> True

let is_not_verifiable_but_valid ppt status =
  match property_kind ppt with
  | Admitted -> true
  | Unverifiable -> status = Never_tried
  | Verifiable | Consequence _ | Tautology | Ignored -> false

let rec compute_automatic_status _e properties =
  let local_get p =
    let status = get_status p in
    let emitted_status = match status with
      | Never_tried | Inconsistent _ -> Dont_know
      | Best(s, _) -> s
    in
    if is_not_verifiable_but_valid p status then True else emitted_status
  in
  List.fold_left (fun s p -> conjunction s (local_get p)) True properties

and get_status ?(must_register=true) ppt =
  try
    let by_emitter = Status.find ppt in
    Emitter_with_properties.Hashtbl.fold
      (fun e s acc ->
         let s, tried =
           if e.logical_consequence && Emitted_status.equal s Dont_know then
             let ppts =
               List.filter
                 (function Property.IPReachable _ -> false | _ -> true)
                 e.properties
             in
             let new_s = compute_automatic_status e ppts in
             match new_s with
             | True | False_if_reachable | False_and_reachable ->
               (* the status is now known: register it *)
               Emitter_with_properties.Hashtbl.replace by_emitter e new_s;
               new_s, true
             | Dont_know ->
               (* no change *)
               new_s,
               (* there is a status for this logical consequence iff
                  there is a status for one of its hypotheses *)
               List.exists (fun p -> get_status p <> Never_tried) ppts
           else
             s, true
         in
         if tried then strengthen e s acc else acc)
      by_emitter
      Never_tried
  with Not_found ->
  (* assume that all ACSL properties are registered, except non-ACSL ones *)
  match ppt with
  | Property.IPOther _ | Property.IPReachable _
  | Property.IPPropertyInstance _ ->
    if must_register then register ppt;
    Never_tried
  | Property.IPBehavior _
  | Property.IPExtended _
  | Property.IPPredicate _ | Property.IPCodeAnnot _ | Property.IPComplete _
  | Property.IPDisjoint _ | Property.IPAssigns _ | Property.IPFrom _
  | Property.IPDecrease _ | Property.IPAllocation _
  | Property.IPAxiomatic _ | Property.IPModule _ | Property.IPLemma _
  | Property.IPTypeInvariant _ | Property.IPGlobalInvariant _ ->
    Kernel.fatal "trying to get status of unregistered property `%a'.\n\
                  That is forbidden (kernel invariant broken)."
      Property.pretty ppt

(* local alias: too much local definitions of get implies name clashes *)
let get ppt = get_status ppt

let automatically_computed ppt =
  match property_kind ppt with
  | Admitted | Unverifiable | Ignored | Consequence _ | Tautology -> true
  | Verifiable -> false

(**************************************************************************)
(** {3 Consolidated property status} *)
(**************************************************************************)

module Consolidation = struct

  module KS = Frama_c_verified_v4_cores.Kernel_spec_core_rocq

  type pending =
    Property.Set.t Usable_emitter.Map.t Usable_emitter.Map.t

  type consolidated_status =
    | Never_tried
    | Considered_valid
    | Valid of Usable_emitter.Set.t
    | Valid_under_hyp of pending
    | Unknown of pending
    | Invalid of Emitter.Usable_emitter.Set.t
    | Invalid_under_hyp of pending
    | Invalid_but_dead of pending
    | Valid_but_dead of pending
    | Unknown_but_dead of pending
    | Inconsistent of string

  module D = Datatype.Make
      (struct
        type t = consolidated_status
        include Datatype.Serializable_undefined
        let name = "Property_status.consolidated_status"
        let reprs =
          [ Never_tried;
            Considered_valid;
            Valid Usable_emitter.Set.empty;
            Valid_under_hyp Usable_emitter.Map.empty;
            Unknown Usable_emitter.Map.empty;
            Invalid Usable_emitter.Set.empty;
            Invalid_under_hyp Usable_emitter.Map.empty;
            Invalid_but_dead Usable_emitter.Map.empty;
            Valid_but_dead Usable_emitter.Map.empty;
            Unknown_but_dead Usable_emitter.Map.empty;
            Inconsistent "" ]

        let mem_project = Datatype.never_any_project
        let pretty fmt s =
          let pp_emitters = List.pretty Usable_emitter.pretty in
          match s with
          | Never_tried -> Format.fprintf fmt "no verification attempted"
          | Considered_valid ->
            Format.fprintf fmt
              "unverifiable but considered %a; requires external review"
              Emitted_status.pretty Emitted.True
          | Valid set | Invalid set ->
            Format.fprintf fmt "@[%a according to %a@]"
              Emitted_status.pretty
              (match s with
               | Valid _ -> Emitted.True
               | Invalid _ -> Emitted.False_and_reachable
               | _ -> assert false)
              pp_emitters (Usable_emitter.Set.elements set)
          | Valid_under_hyp map | Invalid_under_hyp map ->
            let l = Usable_emitter.Map.fold (fun e _ acc -> e :: acc) map [] in
            Format.fprintf fmt "@[%a@ @[(%a according to %a, but properties \
                                remain to be verified)@]@]"
              Emitted_status.pretty Emitted.Dont_know
              Emitted_status.pretty
              (match s with
               | Valid_under_hyp _ -> Emitted.True
               | Invalid_under_hyp _ -> Emitted.False_and_reachable
               | _ -> assert false)
              pp_emitters l
          | Unknown map ->
            let l = Usable_emitter.Map.fold (fun e _ acc -> e :: acc) map [] in
            Format.fprintf fmt "@[%a@ @[(tried by %a)@]@]"
              Emitted_status.pretty Emitted.Dont_know
              pp_emitters l
          | Valid_but_dead map
          | Invalid_but_dead map
          | Unknown_but_dead map ->
            let l = Usable_emitter.Map.fold (fun e _ acc -> e :: acc) map [] in
            Format.fprintf fmt "@[%a according to %a, but dead anyway@]"
              Emitted_status.pretty
              (match s with
               | Valid_but_dead _ -> Emitted.True
               | Invalid_but_dead _ -> Emitted.False_and_reachable
               | Unknown_but_dead _ -> Emitted.Dont_know
               | _ -> assert false)
              pp_emitters l
          | Inconsistent msg ->
            Format.fprintf fmt "inconsistency detected:\n%s.\n\
                                Check your axiomatics and implicit hypotheses."
              msg
      end)
  include D

  module Consolidated_status =
    State_builder.Hashtbl
      (Property.Hashtbl)
      (D)
      (struct
        let name = "Property_status.Consolidated_status"
        let dependencies = [ Status.self ]
        let size = 97
      end)

  let merge_property e ppt map =
    try
      let set = Usable_emitter.Map.find e map in
      Usable_emitter.Map.add e (Property.Set.add ppt set) map
    with Not_found ->
      Usable_emitter.Map.add e (Property.Set.singleton ppt) map

  let merge_properties e set map =
    try
      let set2 = Usable_emitter.Map.find e map in
      Usable_emitter.Map.add e (Property.Set.union set set2) map
    with Not_found ->
      assert (not (Property.Set.is_empty set));
      Usable_emitter.Map.add e set map

  let flatten_map init map =
    Usable_emitter.Map.fold
      (fun _ -> Usable_emitter.Map.fold merge_properties)
      map
      init

  let flatten_set init h set =
    Usable_emitter.Set.fold (fun e map -> merge_property e h map) set init

  let ks_cstatus_of_consolidated = function
    | Never_tried -> KS.CNeverTried
    | Considered_valid -> KS.CConsideredValid
    | Valid _ -> KS.CValid
    | Valid_under_hyp _ -> KS.CValidUnderHyp
    | Unknown _ -> KS.CUnknown
    | Invalid _ -> KS.CInvalid
    | Invalid_under_hyp _ -> KS.CInvalidUnderHyp
    | Invalid_but_dead _ -> KS.CInvalidButDead
    | Valid_but_dead _ -> KS.CValidButDead
    | Unknown_but_dead _ -> KS.CUnknownButDead
    | Inconsistent _ -> KS.CInconsistent

  let ks_hstat_of_reduced = function
    | Valid _ -> KS.HValid
    | Invalid _ -> KS.HInvalid
    | Valid_but_dead _ -> KS.HDead
    | Unknown _ -> KS.HUnknown
    | _ -> assert false

  let singleton_pending ppt =
    let singleton_map v =
      Usable_emitter.Map.singleton usable_kernel_emitter v
    in
    singleton_map (singleton_map (Property.Set.singleton ppt))

  let decode_hstat ppt s = function
    | KS.HValid -> Valid Emitter.Usable_emitter.Set.empty
    | KS.HInvalid -> s
    | KS.HDead ->
      (match s with
       | Invalid_but_dead m | Valid_but_dead m | Unknown_but_dead m ->
         Valid_but_dead m
       | _ -> Unknown (singleton_pending ppt))
    | KS.HUnknown ->
      (match s with
       | Invalid_under_hyp m | Valid_under_hyp m | Unknown m -> Unknown m
       | _ -> Unknown (singleton_pending ppt))

  let reduce_hypothesis_status ppt s =
    decode_hstat ppt s (KS.api_reduce (ks_cstatus_of_consolidated s))

  (* s1 = consolidated status of previous hypotheses;
     s2 = consolidated status of hypothesis h;
     e is the emitter of s2 for property h
     issues are the issues already computed
     compute:
     - consolidated status of (h1 /\ h2)
     - where are the issues and who finds them *)
  let hypotheses_conjunction ?(allow_dead=false) issues h s1 s2 = match s1, s2 with
    (* order of patterns does matter *)
    | _, Never_tried
    | Considered_valid, _ | _, Considered_valid
    | Valid_under_hyp _, _ | _, Valid_under_hyp _
    | Inconsistent _, _ | _, Inconsistent _
    | Invalid_under_hyp _, _ | _, Invalid_under_hyp _
    | Invalid_but_dead _, _ | _, Invalid_but_dead _
    | Unknown_but_dead _, _ | _, Unknown_but_dead _ ->
      (* handle at callsite *)
      assert false
    | _ ->
      let h1 =
        match s1 with
        | Never_tried -> KS.HValid
        | _ -> ks_hstat_of_reduced s1
      in
      let h2 = ks_hstat_of_reduced s2 in
      let conj = if allow_dead then KS.hconj_up h1 h2 else KS.hconj_v h1 h2 in
      match conj with
      | KS.HValid ->
        Valid Usable_emitter.Set.empty, issues
      | KS.HInvalid ->
        let issues' =
          match s1, s2 with
          | Invalid _, Invalid set2 -> flatten_set issues h set2
          | _, Invalid set2 -> flatten_set Usable_emitter.Map.empty h set2
          | Invalid _, _ -> issues
          | _ -> assert false
        in
        Invalid Usable_emitter.Set.empty, issues'
      | KS.HUnknown | KS.HDead ->
        let issues' =
          match s2 with
          | Unknown m | Valid_but_dead m -> flatten_map issues m
          | _ -> issues
        in
        Unknown Usable_emitter.Map.empty, issues'

  (* compute the best status [s] and add the emitter [e] if it computes [s] *)
  let choose_best_emitter old_status e (status, issues) =
    match old_status, status with
    | _, Never_tried
    | Considered_valid, _ | _, Considered_valid
    | Valid_under_hyp _, _ | _, Valid_under_hyp _
    | Invalid_under_hyp _, _ | _, Invalid_under_hyp _
    | Valid_but_dead _, _ | _, Valid_but_dead _
    | Unknown_but_dead _, _ | _, Unknown_but_dead _
    | Inconsistent _, _ | _, Inconsistent _
    | Invalid _, _ (* the current best status cannot be invalid, but
                      invalid_but_dead instead *)
    | _, Invalid_but_dead _ (* the last computed status cannot be
                               invalid_but_dead, but invalid instead *)
      ->
      Kernel.fatal "@[[Property_status] invariant of consolidation broken:@ \
                    either status %a or %a not allowed when choosing the best emitter@]"
        pretty old_status
        pretty status

    (* first status encountered: keep it *)
    | Never_tried, Valid _ -> Valid (Usable_emitter.Set.singleton e)
    | Never_tried, Invalid _ ->
      Invalid_but_dead (Usable_emitter.Map.singleton e issues)
    | Never_tried, Unknown _ -> Unknown (Usable_emitter.Map.singleton e issues)

    (* the old computed status remains the best one *)
    | (Valid _ | Invalid_but_dead _), Unknown _ ->
      old_status

    (* [e] is the best *)
    | Unknown _, Valid _ -> Valid (Usable_emitter.Set.singleton e)
    | Unknown _, Invalid _ ->
      Invalid_but_dead (Usable_emitter.Map.singleton e issues)

    (* [e] is as good as the previous best emitter *)
    | Valid set, Valid _ -> Valid (Usable_emitter.Set.add e set)
    | Invalid_but_dead m, Invalid _ ->
      Invalid_but_dead (Usable_emitter.Map.add e issues m)
    | Unknown m, Unknown _ -> Unknown (Usable_emitter.Map.add e issues m)

    (* Inconsistency! *)
    | Invalid_but_dead m, Valid _ ->
      assert (Usable_emitter.Map.is_empty issues);
      Inconsistent
        (let l = Usable_emitter.Map.fold (fun e _ acc -> e :: acc) m [] in
         Format.asprintf
           "@[Valid for: %a (at least).@\n\
            Invalid for: %a.@]"
           Usable_emitter.pretty e
           (List.pretty_text Usable_emitter.pretty) l)
    | Valid set, Invalid _ ->
      Inconsistent
        (let l = Usable_emitter.Set.elements set in
         Format.asprintf
           "@[Valid for: %a.@\n\
            Invalid for: %a (at least).@]"
           ((List.pretty_text Usable_emitter.pretty)) l
           Usable_emitter.pretty
           e)

  let mk_issue e ppt =
    Usable_emitter.Map.singleton e (Property.Set.singleton ppt)

  let issues_without_emitter issues =
    Usable_emitter.Map.fold
      (fun _ -> Usable_emitter.Map.fold Usable_emitter.Map.add)
      issues
      Usable_emitter.Map.empty

  let local_hyp_issues emitters ppt issues =
    let m = issues_without_emitter issues in
    List.fold_left
      (fun acc ep ->
         let e = ep.emitter in
         Usable_emitter.Map.add e (merge_property e ppt m) acc)
      Usable_emitter.Map.empty
      emitters

  let ks_emitted_of_status = function
    | Emitted.True -> KS.ETrue
    | Emitted.Dont_know -> KS.EDontKnow
    | Emitted.False_if_reachable -> KS.EFalseIfReach
    | Emitted.False_and_reachable -> KS.EFalseAndReach

  let ks_merge_status hyps_status local_status =
    let ks_em_of status idx =
      { KS.em_emitter = Z.of_int idx; em_status = status; em_hyps = [] }
    in
    let ks_l, res =
      match hyps_status, local_status with
      | Valid set, Local.Inconsistent i ->
        let mk_ks_em status idx ep =
          let em = ks_em_of status idx in
          let hs =
            if Usable_emitter.Set.mem ep.emitter set then KS.HValid else KS.HUnknown
          in
          (em, hs)
        in
        let v_pairs = List.mapi (fun idx ep -> mk_ks_em KS.ETrue (idx + 1) ep) i.valid in
        let offset = List.length i.valid + 1 in
        let i_pairs =
          List.mapi (fun idx ep -> mk_ks_em KS.EFalseAndReach (offset + idx) ep) i.invalid
        in
        KS.LInconsistent (List.map fst v_pairs, List.map fst i_pairs),
        v_pairs @ i_pairs
      | _ ->
        let ks_l =
          match local_status with
          | Local.Never_tried -> KS.LNeverTried
          | Best (st, _) ->
            let kst = ks_emitted_of_status st in
            KS.LBest (kst, [ ks_em_of kst 1 ])
          | Local.Inconsistent _ ->
            KS.LInconsistent ([ ks_em_of KS.ETrue 1 ], [ ks_em_of KS.EFalseAndReach 2 ])
        in
        let base_em = ks_em_of KS.EDontKnow 1 in
        let alt_em = ks_em_of KS.EDontKnow 2 in
        let res =
          match hyps_status with
          | Valid _ -> [ (base_em, KS.HValid) ]
          | Invalid_but_dead _ -> [ (base_em, KS.HInvalid) ]
          | Unknown _ -> [ (base_em, KS.HUnknown) ]
          | Inconsistent _ -> [ (base_em, KS.HValid); (alt_em, KS.HInvalid) ]
          | _ -> [ (base_em, KS.HUnknown) ]
        in
        ks_l, res
    in
    KS.api_merge res ks_l

  let merge_hypotheses_and_local_status ppt hyps_status local_status =
    match hyps_status, local_status with

    (* impossible cases: handle at callsite *)
    | Never_tried, _
    | Considered_valid, _
    | Valid_under_hyp _, _
    | Invalid_under_hyp _, _
    | Valid_but_dead _, _
    | Unknown_but_dead _, _
    | Invalid _, _
    | _, Local.Never_tried ->
      Kernel.fatal "@[[Property_status] invariant of consolidation broken:@ \
                    either status %a or %a not allowed when merging status@]"
        pretty hyps_status
        L.pretty local_status

    | _ ->
      match ks_merge_status hyps_status local_status with
      | KS.CValid ->
        (match hyps_status, local_status with
         | Valid set, Local.Inconsistent i ->
           let emitters =
             List.fold_left
               (fun acc ep ->
                  if Usable_emitter.Set.mem ep.emitter set then
                    Usable_emitter.Set.add ep.emitter acc
                  else acc)
               Usable_emitter.Set.empty i.valid
           in
           Valid emitters
         | _ -> hyps_status)
      | KS.CInvalid ->
        (match hyps_status, local_status with
         | Valid set, Local.Inconsistent i ->
           let emitters =
             List.fold_left
               (fun acc ep ->
                  if Usable_emitter.Set.mem ep.emitter set then
                    Usable_emitter.Set.add ep.emitter acc
                  else acc)
               Usable_emitter.Set.empty i.invalid
           in
           Invalid emitters
         | Valid set, _ -> Invalid set
         | _ -> assert false)
      | KS.CValidButDead ->
        (match hyps_status with Invalid_but_dead m -> Valid_but_dead m | _ -> assert false)
      | KS.CInvalidButDead ->
        (match hyps_status with Invalid_but_dead m -> Invalid_but_dead m | _ -> assert false)
      | KS.CUnknownButDead ->
        (match hyps_status with Invalid_but_dead m -> Unknown_but_dead m | _ -> assert false)
      | KS.CValidUnderHyp ->
        (match hyps_status with Unknown m -> Valid_under_hyp m | _ -> assert false)
      | KS.CInvalidUnderHyp ->
        (match hyps_status with Unknown m -> Invalid_under_hyp m | _ -> assert false)
      | KS.CUnknown ->
        (match hyps_status, local_status with
         | Valid set, Best (Emitted.Dont_know, _) ->
           let mk e = mk_issue e ppt in
           let map =
             Usable_emitter.Set.fold
               (fun e -> Usable_emitter.Map.add e (mk e))
               set
               Usable_emitter.Map.empty
           in
           Unknown map
         | Valid _, Local.Inconsistent _ ->
           Inconsistent (Format.asprintf "%a" L.pretty local_status)
         | Unknown m, Best (Emitted.Dont_know, emitters) ->
           Unknown (local_hyp_issues emitters ppt m)
         | Unknown m, _ -> Unknown m
         | _ -> assert false)
      | KS.CInconsistent ->
        (match hyps_status with
         | Inconsistent _ -> hyps_status
         | _ -> Inconsistent (Format.asprintf "%a" L.pretty local_status))
      | KS.CNeverTried | KS.CConsideredValid -> assert false

  let consolidate_reachable ppt =
    match ppt with
    | Property.IPReachable _ -> ()
    | _ ->
      let reach_ppt = Property.ip_reachable_ppt ppt in
      match get_status ~must_register:false reach_ppt with
      | Best(False_and_reachable, _) ->
        (* someone proves unreachability of [ppt] *)
        (try
           let by_emitter = Status.find ppt in
           (* someone emits a status for [ppt]: add (reachable ppt) to
              hypotheses of [ppt] if that is not already the case *)
           Emitter_with_properties.Hashtbl.iter
             (fun e _ ->
                if List.for_all
                    (fun p -> not (Property.equal p reach_ppt))
                    e.properties
                then
                  e.properties <- reach_ppt :: e.properties)
             by_emitter
         with Not_found ->
           (* no-one emits a status for [ppt]: add an unknown status *)
           ())
      | Local.Never_tried
      | Local.Best((True | Dont_know), _)
      | Local.Inconsistent _ ->
        ()
      | Local.Best(False_if_reachable, _) ->
        assert false

  let ks_kind_of_property ppt =
    match property_kind ppt with
    | Admitted -> KS.KAdmitted
    | Unverifiable -> KS.KUnverifiable
    | Verifiable | Consequence _ | Tautology | Ignored -> KS.KNormal

  let ks_consolidate_small ppt =
    let ids = Property.Hashtbl.create 17 in
    let next_id = ref 1 in
    let id_of p =
      match Property.Hashtbl.find_opt ids p with
      | Some i -> i
      | None ->
        let i = !next_id in
        incr next_id;
        Property.Hashtbl.add ids p i;
        i
    in
    let dedup_props ps =
      let tbl = Property.Hashtbl.create (max 4 (List.length ps)) in
      List.filter
        (fun h ->
           if Property.Hashtbl.mem tbl h then false
           else (Property.Hashtbl.add tbl h (); true))
        ps
    in
    let seen = Property.Hashtbl.create 17 in
    let entries = ref [] in
    let rec visit p =
      if not (Property.Hashtbl.mem seen p) then begin
        Property.Hashtbl.add seen p ();
        consolidate_reachable p;
        let pid = Z.of_int (id_of p) in
        let pkind = ks_kind_of_property p in
        let local_s = get p in
        let mk_em status idx ep =
          let hyps = dedup_props ep.properties in
          { KS.em_emitter = Z.of_int (idx + 1);
            em_status = status;
            em_hyps = List.map (fun h -> Z.of_int (id_of h)) hyps }
        in
        let ems, children =
          match local_s with
          | Local.Never_tried -> [], []
          | Best (st, l) ->
            let kst = ks_emitted_of_status st in
            List.mapi (mk_em kst) l, List.concat_map (fun ep -> dedup_props ep.properties) l
          | Local.Inconsistent { valid; invalid } ->
            let v_ems = List.mapi (mk_em KS.ETrue) valid in
            let off = List.length valid in
            let i_ems =
              List.mapi (fun idx ep -> mk_em KS.EFalseAndReach (off + idx) ep) invalid
            in
            v_ems @ i_ems,
            List.concat_map (fun ep -> dedup_props ep.properties) (valid @ invalid)
        in
        entries := { KS.pe_id = pid; pe_kind = pkind; pe_ems = ems } :: !entries;
        List.iter visit children
      end
    in
    visit ppt;
    KS.api_consolidate (List.rev !entries) (Z.of_int (id_of ppt))

  let consolidate ppt compute_deps_status =
    let dkey = Kernel.dkey_prop_status_merge in
    consolidate_reachable ppt;
    let local_status = get ppt in
    if is_not_verifiable_but_valid ppt local_status then
      Considered_valid
    else
      match local_status with
      | Local.Never_tried -> Never_tried
      | Best(_, l) as local ->
        let status = compute_deps_status l in
        Kernel.feedback ~dkey "status of hypotheses of %a: %a"
          Property.pretty ppt
          pretty status;
        let s = merge_hypotheses_and_local_status ppt status local in
        Kernel.feedback ~dkey "consolidated status of %a: %a"
          Property.pretty ppt
          pretty s;
        s
      | Local.Inconsistent { valid = valid; invalid = invalid } as local ->
        let hyps_status = compute_deps_status (valid @ invalid) in
        merge_hypotheses_and_local_status ppt hyps_status local

  type emitter =
    | Not_yet
    | Single of Usable_emitter.t
    | Several

  let rec memo_consolidated local_memo on_stack e path ppt =
    match Consolidated_status.find_opt ppt with
    | Some s -> s, false
    | None ->
      if Property.Hashtbl.mem on_stack ppt then
        Unknown (singleton_pending ppt), true
      else match Property.Hashtbl.find_opt local_memo ppt with
      | Some s -> s, true
      | None ->
        Property.Hashtbl.add on_stack ppt ();
        let has_cycle = ref false in
        let s =
          try
            consolidate ppt (fun l ->
              let st, cyc = consolidated_emitters local_memo on_stack ppt e (ppt :: path) l in
              if cyc then has_cycle := true;
              st)
          with exn ->
            Property.Hashtbl.remove on_stack ppt;
            raise exn
        in
        Property.Hashtbl.remove on_stack ppt;
        if not !has_cycle then Consolidated_status.add ppt s
        else Property.Hashtbl.replace local_memo ppt s;
        s, !has_cycle

  and consolidated_emitters local_memo on_stack ppt current_e path l =
    let dkey = Kernel.dkey_prop_status_merge in
    (* [l] is the list of the best emitters of the local status of [ppt].
       As they emit the same local status, we only choose the best one according
       to the status of their hypotheses. *)
    let any_cycle = ref false in
    let status =
      List.fold_left
        (fun current_status e ->
           let current_e = match current_e with
             | Not_yet -> Single e.emitter
             | Single e' as x when Usable_emitter.equal e.emitter e' -> x
             | Single _ | Several -> Several
           in
           let is_call_precond_proxy =
             match ppt with
             | Property.IPPredicate { ip_kind = PKRequires _; _ } ->
               String.equal (Usable_emitter.get_name e.emitter) "Call Preconditions"
             | _ -> false
           in
           let (s, issues) =
             (* compute the status of conjunction of hypotheses of [e],
                with related issues *)
             List.fold_left
               (fun (status, issues) h ->
                  let s, cyc = memo_consolidated local_memo on_stack current_e path h in
                  if cyc then any_cycle := true;
                  let s = reduce_hypothesis_status h s in
                  Kernel.feedback ~dkey "status of hypothesis %a (for %a): %a"
                    Property.pretty h
                    Property.pretty ppt
                    pretty s;
                  let allow_dead =
                    is_call_precond_proxy &&
                    (match h with Property.IPPropertyInstance _ -> true | _ -> false)
                  in
                  hypotheses_conjunction ~allow_dead issues h status s)
               (Never_tried, Usable_emitter.Map.empty)
               e.properties
           in
           let hyps_status = match s with
             | Never_tried ->
               (* if no hypothesis, status of hypotheses must be valid *)
               Valid (Usable_emitter.Set.singleton usable_kernel_emitter)
             | Valid _ | Invalid _  | Unknown _ -> s
             | Considered_valid | Inconsistent _
             | Valid_under_hyp _ | Invalid_under_hyp _
             | Valid_but_dead _ | Invalid_but_dead _ | Unknown_but_dead _ ->
               Kernel.fatal "@[[Property_status] invariant of consolidation \
                             broken:@ status %a not allowed when simplifying hypothesis status@]"
                 pretty s

           in
           let cur =
             choose_best_emitter current_status e.emitter (hyps_status, issues)
           in
           Kernel.feedback ~dkey "status of hypotheses for emitter `%a': %a"
             Usable_emitter.pretty e.emitter pretty s;
           Kernel.feedback ~dkey "current best status: %a" pretty cur;
           cur)
        Never_tried
        l
    in
    let final_status =
      match status with
      | Never_tried ->
        (* if no hypothesis, status of hypotheses must be valid *)
        Valid (Usable_emitter.Set.singleton usable_kernel_emitter)
      | _ -> status
    in
    final_status, !any_cycle

  let get ppt =
    let local_memo = Property.Hashtbl.create 17 in
    let on_stack = Property.Hashtbl.create 17 in
    let s, cyc = memo_consolidated local_memo on_stack Not_yet [] ppt in
    if not cyc then s
    else
      match ks_consolidate_small ppt with
      | KS.CValidUnderHyp ->
        (match s with
         | Valid_under_hyp _ -> s
         | _ -> Valid_under_hyp (singleton_pending ppt))
      | KS.CUnknown ->
        (match s with
         | Unknown _ -> s
         | _ -> Unknown (singleton_pending ppt))
      | KS.CInvalidUnderHyp ->
        (match s with
         | Invalid_under_hyp _ -> s
         | _ -> Invalid_under_hyp (singleton_pending ppt))
      | _ -> s

  let get_conjunction ppts =
    let tmp =
      Property.(
        ip_other "$Feedback.tmp$" (OLGlob Kernel.gen_loc))
    in
    logical_consequence Emitter.kernel tmp ppts;
    let s = get tmp in
    remove tmp ;
    Consolidated_status.remove tmp ;
    s

end

module Feedback = struct

  type t =
    | Never_tried
    | Considered_valid
    | Valid
    | Valid_under_hyp
    | Unknown
    | Invalid
    | Invalid_under_hyp
    | Invalid_but_dead
    | Valid_but_dead
    | Unknown_but_dead
    | Inconsistent

  let from_consolidation = function
    | Consolidation.Never_tried -> Never_tried
    | Consolidation.Considered_valid -> Considered_valid
    | Consolidation.Valid _ -> Valid
    | Consolidation.Valid_under_hyp _ -> Valid_under_hyp
    | Consolidation.Unknown _ -> Unknown
    | Consolidation.Invalid _ -> Invalid
    | Consolidation.Invalid_under_hyp _ -> Invalid_under_hyp
    | Consolidation.Invalid_but_dead _ -> Invalid_but_dead
    | Consolidation.Valid_but_dead _ -> Valid_but_dead
    | Consolidation.Unknown_but_dead _ -> Unknown_but_dead
    | Consolidation.Inconsistent _ -> Inconsistent

  let pretty fmt = function
    | Never_tried -> Format.fprintf fmt "Never_tried"
    | Considered_valid -> Format.fprintf fmt "Considered_valid"
    | Valid -> Format.fprintf fmt "Valid"
    | Valid_under_hyp -> Format.fprintf fmt "Valid_under_hyp"
    | Unknown -> Format.fprintf fmt "Unknown"
    | Invalid -> Format.fprintf fmt "Invalid"
    | Invalid_under_hyp -> Format.fprintf fmt "Invalid_under_hyp"
    | Invalid_but_dead -> Format.fprintf fmt "Invalid_but_dead"
    | Valid_but_dead -> Format.fprintf fmt "Valid_but_dead"
    | Unknown_but_dead -> Format.fprintf fmt "Unknown_but_dead"
    | Inconsistent -> Format.fprintf fmt "Inconsistent"

  let get p = from_consolidation (Consolidation.get p)
  let get_conjunction l = from_consolidation (Consolidation.get_conjunction l)

end

(**************************************************************************)
(** {3 Consolidation graph} *)
(**************************************************************************)

module Consolidation_graph = struct

  type v =
    | Property of Property.t
    | Emitter of string
    | Tuning_parameter of string
    (*    | Correctness_parameter of string*)

  module Vertex = struct

    type t = v

    let compare v1 v2 = match v1, v2 with
      | Property p1, Property p2 -> Property.compare p1 p2
      | Emitter s1, Emitter s2 -> String.compare s1 s2
      | Tuning_parameter s1, Tuning_parameter s2
        (*      | Correctness_parameter s1, Correctness_parameter s2*) ->
        String.compare s1 s2
      | Property _, _
      | Emitter _, (Tuning_parameter _ (*| Correctness_parameter _*))
        (*      | Tuning_parameter _, Correctness_parameter _*) -> 1
      | _, _ -> -1

    let equal v1 v2 = compare v1 v2 = 0

    let hash = function
      | Property p -> Caml_hashtbl.hash (0, Property.hash p)
      | Emitter s -> Caml_hashtbl.hash (1, s)
      | Tuning_parameter s -> Caml_hashtbl.hash (2, s)
      (*      | Correctness_parameter s -> Caml_hashtbl.hash (3, s)*)

  end

  module Edge = struct

    include Datatype.Option_with_collections(Emitted_status)

    let default = None

  end

  module G = Graph.Persistent.Digraph.ConcreteLabeled(Vertex)(Edge)

  module Graph_by_property =
    State_builder.Hashtbl
      (Property.Hashtbl)
      (Datatype.Pair
         (Datatype.Make
            (struct
              type t = G.t
              let name = "Property_status.Graph_by_property"
              let reprs = [ G.empty ]
              include Datatype.Serializable_undefined
            end))
         (Datatype.Bool) (* is the graph truncated? *))
      (struct
        let name = "Consolidation graph"
        let size = 97
        let dependencies = [ Consolidation.Consolidated_status.self ]
      end)

  type t = G.t

  let get_parameter_string ~tuning e s =
    Format.asprintf
      "%t"
      (fun fmt -> Usable_emitter.pretty_parameter fmt ~tuning e s)

  let already_done = Property.Hashtbl.create 17

  let rec get ppt =
    let dkey = Kernel.dkey_prop_status_graph in
    let compute ppt =
      Kernel.debug ~dkey "BUILDING GRAPH of %a" Property.pretty ppt;
      (* [JS 2011/07/21] Only the better proof is added on the graph. For
         instance, if the consolidated status is valid thanks to WP, it does
         not show the dont_know proof tried by Value. *)
      if Property.Hashtbl.mem already_done ppt then
        G.empty, true
      else begin
        Kernel.debug ~dkey "MARK %a" Property.pretty ppt;
        Property.Hashtbl.add already_done ppt ();
        let v_ppt = Property ppt in
        (* adding the property *)
        let g = G.add_vertex G.empty v_ppt in
        match get_status ppt with
        | Never_tried -> g, false
        | Best(s, emitters) ->
          get_emitters g v_ppt s emitters
        | Inconsistent i ->
          let g, truncated1 = get_emitters g v_ppt True i.valid in
          let g, truncated2 =
            get_emitters g v_ppt False_and_reachable i.invalid
          in
          g, truncated1 || truncated2
      end
    in
    let change (_, truncated as data) =
      if truncated then compute ppt else data
    in
    Graph_by_property.memo ~change compute ppt

  and get_emitters g v_ppt s l =
    assert (l <> []);
    List.fold_left
      (fun (g, b) e ->
         let emitter = e.emitter in
         let v_e = Emitter (Usable_emitter.get_unique_name emitter) in
         (* adding the emitter with its computed status *)
         let g = G.add_edge_e g (v_ppt, Some s, v_e) in
         Kernel.debug ~dkey:Kernel.dkey_prop_status_graph "%a --> %a (%a)"
           Property.pretty (match v_ppt with Property p -> p | _ -> assert false)
           Usable_emitter.pretty emitter
           Emitted_status.pretty s;
         let g =
           (* adding the tuning parameters *)
           Datatype.String.Set.fold
             (fun p g ->
                let s = get_parameter_string ~tuning:true emitter p in
                G.add_edge g v_e (Tuning_parameter s))
             (distinct_tuning_parameters emitter)
             g
         in
         (* let g =
            (* adding the correctness parameters *)
            Datatype.String.Set.fold
            (fun p g ->
            let s = get_parameter_string ~tuning:false emitter p in
            G.add_edge g v_e (Correctness_parameter s); g)
            (distinct_correctness_parameters emitter)
            g
            in*)
         (* adding the hypotheses *)
         let g, truncated =
           List.fold_left
             (fun (g, b) h ->
                let g', truncated = get h in
                let union = G.fold_edges_e (fun e g -> G.add_edge_e g e) g g' in
                G.add_edge union v_ppt (Property h), b || truncated)
             (g, false)
             e.properties
         in
         g, b || truncated)
      (g, false)
      l

  let get ppt =
    Kernel.debug ~dkey:Kernel.dkey_prop_status_graph
      "GET %a" Property.pretty ppt;
    let g, truncated = get ppt in
    if truncated then Graph_by_property.replace ppt (g, false);
    Property.Hashtbl.clear already_done;
    g

  let dump graph formatter =
    let module Dot = Graph.Graphviz.Dot
        (struct

          include G

          let emitted_status_color = function
            | True -> 0x00ff00 (* green *)
            | False_if_reachable | False_and_reachable -> 0xff0000 (* red *)
            | Dont_know -> 0xffa500 (* orange *)

          let status_color p s =
            if is_not_verifiable_but_valid p s then
              0x00ff00 (* green *)
            else match s with
              | Never_tried -> 0x0011ff (* dark blue, only for border *)
              | Best(s, _) -> emitted_status_color s
              | Inconsistent _ -> 0x808080 (* gray *)

          let graph_attributes _ = []

          let vertex_name v =
            let s = match v with
              | Property p -> Property.Names.get_prop_name_id p
              | Emitter s | Tuning_parameter s (*| Correctness_parameter s*)
                -> s
            in
            Format.asprintf "\"%s\"" s

          let label v =
            let s = match v with
              | Property p -> Format.asprintf "%a" Property.pretty p
              | Emitter s | Tuning_parameter s (*| Correctness_parameter s*)
                -> s
            in
            `Label (String.escaped s)

          let vertex_attributes = function
            | Property p as v ->
              let s = get_status p in
              let color = status_color p s in
              let style = match s with
                | Never_tried -> [`Style `Bold; `Width 0.8 ]
                | _ -> [`Style `Filled]
              in
              style @ [ label v; `Color color; `Shape `Box ]
            | Emitter _ as v ->
              [ label v; `Shape `Diamond; `Color 0xb0c4de; `Style `Filled ]
            | Tuning_parameter _ as v ->
              [ label v; (*`Style `Dotted;*) `Color 0xb0c4de;  ]
          (*| Correctness_parameter _ (*as v*) -> assert false (*[ label v; `Color 0xb0c4de ]*)*)

          let edge_attributes e = match E.label e with
            | None -> []
            | Some s ->
              let c = emitted_status_color s in
              [ `Color c; `Fontcolor c; `Style `Bold ]

          let default_vertex_attributes _ = []
          let default_edge_attributes _ = []
          let get_subgraph _ = None
        end)
    in
    try
      Kernel.Unicode.without_unicode (Dot.fprint_graph formatter) graph;
    with Sys_error _ as exn ->
      Kernel.error
        "issue when generating consolidation graph: %s"
        (Printexc.to_string exn)

end
