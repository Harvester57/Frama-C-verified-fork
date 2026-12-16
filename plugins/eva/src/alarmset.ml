(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

module M = Alarms.Map

type alarm = Alarms.t
type status = Abstract_interp.truth = True | False | Unknown
type s = status M.t
type t = Just of s | AllBut of s

type 'a if_consistent = [ `Value of 'a | `Inconsistent ]

let string_of_predicate_status = function
  | Unknown -> "unknown"
  | True -> "valid"
  | False -> "invalid"

let pretty_status fmt v =
  Format.fprintf fmt "%s" (string_of_predicate_status v)

module EC = Frama_c_verified_eva_v7_cores.Engine_core_rocq

let ec_status_of = function
  | True -> EC.STTrue
  | False -> EC.STFalse
  | Unknown -> EC.STUnknown

let status_of_ec = function
  | EC.STTrue -> True
  | EC.STFalse -> False
  | EC.STUnknown -> Unknown

let if_consistent_status_of_ec = function
  | Some s -> `Value (status_of_ec s)
  | None -> `Inconsistent

module Status = struct
  include Datatype.Make_with_collections
      (struct
        type t = status
        include Datatype.Serializable_undefined
        let name = "Alarmset.status"
        let reprs = [ True; False; False; Unknown ]
        let mem_project = Datatype.never_any_project
        let pretty = pretty_status
        let compare (s1:t) (s2:t) = Stdlib.compare s1 s2
        let equal (s1:t) (s2:t) = s1 = s2
        let hash (s:t) = Hashtbl.hash s
      end)

  let join x y = match x, y with
    | True, True -> True
    | False, False -> False
    | True, False | False, True
    | Unknown, _ | _, Unknown -> Unknown

  let inter x y =
    if_consistent_status_of_ec
      (EC.api_as_status_narrow (ec_status_of x) (ec_status_of y))
end

let bindings_of = function Just m | AllBut m -> M.bindings m

let encode_one t =
  let rec go i acc_k acc_e = function
    | [] -> Array.of_list (List.rev acc_k), List.rev acc_e
    | (a, s) :: tl ->
      go (i + 1) (a :: acc_k) ((Z.of_int i, ec_status_of s) :: acc_e) tl
  in
  let keys, entries = go 0 [] [] (bindings_of t) in
  let core =
    match t with
    | Just _ -> EC.ASJust entries
    | AllBut _ -> EC.ASAllBut entries
  in
  keys, core

let decode_with_keys (keys : alarm array) = function
  | EC.ASJust entries ->
    let m =
      List.fold_left
        (fun acc (idx, st) -> M.add keys.(Z.to_int idx) (status_of_ec st) acc)
        M.empty entries
    in
    Just m
  | EC.ASAllBut entries ->
    let m =
      List.fold_left
        (fun acc (idx, st) -> M.add keys.(Z.to_int idx) (status_of_ec st) acc)
        M.empty entries
    in
    AllBut m

let decode_opt_with_keys keys = function
  | Some as_res -> `Value (decode_with_keys keys as_res)
  | None -> `Inconsistent

let encode_with_alarm a t =
  let rec go i a_idx acc_k acc_e = function
    | [] ->
      begin match a_idx with
        | Some idx -> idx, Array.of_list (List.rev acc_k), List.rev acc_e
        | None ->
          Z.of_int i, Array.of_list (List.rev (a :: acc_k)), List.rev acc_e
      end
    | ((k, s) :: tl) as rest ->
      begin match a_idx with
        | Some _ ->
          go (i + 1) a_idx (k :: acc_k)
            ((Z.of_int i, ec_status_of s) :: acc_e) tl
        | None ->
          let c = Alarms.compare a k in
          if c < 0 then
            go (i + 1) (Some (Z.of_int i)) (a :: acc_k) acc_e rest
          else if c = 0 then
            go (i + 1) (Some (Z.of_int i)) (k :: acc_k)
              ((Z.of_int i, ec_status_of s) :: acc_e) tl
          else
            go (i + 1) None (k :: acc_k)
              ((Z.of_int i, ec_status_of s) :: acc_e) tl
      end
  in
  let idx, keys, entries = go 0 None [] [] (bindings_of t) in
  let core =
    match t with
    | Just _ -> EC.ASJust entries
    | AllBut _ -> EC.ASAllBut entries
  in
  idx, keys, core

let encode_pair s1 s2 =
  let rec go i acc_k acc1 acc2 l1 l2 =
    match l1, l2 with
    | [], [] ->
      Array.of_list (List.rev acc_k), List.rev acc1, List.rev acc2
    | (k1, v1) :: t1, [] ->
      go (i + 1) (k1 :: acc_k) ((Z.of_int i, ec_status_of v1) :: acc1) acc2 t1 []
    | [], (k2, v2) :: t2 ->
      go (i + 1) (k2 :: acc_k) acc1 ((Z.of_int i, ec_status_of v2) :: acc2) [] t2
    | (k1, v1) :: t1, (k2, v2) :: t2 ->
      let c = Alarms.compare k1 k2 in
      if c < 0 then
        go (i + 1) (k1 :: acc_k) ((Z.of_int i, ec_status_of v1) :: acc1) acc2 t1 l2
      else if c > 0 then
        go (i + 1) (k2 :: acc_k) acc1 ((Z.of_int i, ec_status_of v2) :: acc2) l1 t2
      else
        let z = Z.of_int i in
        go (i + 1) (k1 :: acc_k)
          ((z, ec_status_of v1) :: acc1)
          ((z, ec_status_of v2) :: acc2)
          t1 t2
  in
  let keys, e1, e2 = go 0 [] [] [] (bindings_of s1) (bindings_of s2) in
  let c1 = match s1 with Just _ -> EC.ASJust e1 | AllBut _ -> EC.ASAllBut e1 in
  let c2 = match s2 with Just _ -> EC.ASJust e2 | AllBut _ -> EC.ASAllBut e2 in
  keys, c1, c2

module D = Alarms.Map.Make (Status)

let pretty fmt = function
  | Just m   -> Format.fprintf fmt "Just %a" D.pretty m
  | AllBut m -> Format.fprintf fmt "AllBut %a" D.pretty m

let none = decode_with_keys [||] EC.api_as_none
let all = decode_with_keys [||] EC.api_as_all

let equal a b = match a, b with
  | Just m, Just n
  | AllBut m, AllBut n -> M.equal Status.equal m n
  | _, _ -> false

let is_empty t =
  let _, core = encode_one t in
  EC.api_as_is_empty core

let only_true t =
  let _, core = encode_one t in
  EC.api_as_only_true core

let singleton ?(status=Unknown) a =
  decode_with_keys [| a |] (EC.api_as_singleton (ec_status_of status) Z.zero)

let set alarm status t =
  let idx, keys, core = encode_with_alarm alarm t in
  decode_with_keys keys (EC.api_as_set idx (ec_status_of status) core)

let find alarm t =
  let idx, _, core = encode_with_alarm alarm t in
  status_of_ec (EC.api_as_find idx core)

let union s1 s2 =
  let keys, c1, c2 = encode_pair s1 s2 in
  decode_with_keys keys (EC.api_as_union c1 c2)

let inter s1 s2 =
  let keys, c1, c2 = encode_pair s1 s2 in
  decode_opt_with_keys keys (EC.api_as_inter c1 c2)

let combine s1 s2 =
  let keys, c1, c2 = encode_pair s1 s2 in
  decode_with_keys keys (EC.api_as_combine c1 c2)

let iter f = function
  | Just m -> M.iter f m
  | AllBut _ -> assert false

let fold f acc = function
  | Just m -> M.fold f m acc
  | AllBut _ -> assert false

let exists test ~default = function
  | Just m -> M.exists test m || default True
  | AllBut m -> M.exists test m || default Unknown

let for_all test ~default = function
  | Just m -> M.for_all test m && default True
  | AllBut m -> M.for_all test m && default Unknown


(* --------------------------------------------------------------------------
                                 Alarms
     ------------------------------------------------------------------------ *)

let emitter = Eva_utils.emitter

(* Printer that shows additional information about temporaries *)
let local_printer: Printer.extensible_printer Lazy.t =
  let open Cil_types in lazy object (self)
    inherit Printer.extensible_printer () as super

    (* Temporary variables for which we want to print more information *)
    val mutable temporaries = Cil_datatype.Varinfo.Set.empty

    method! code_annotation fmt ca =
      temporaries <- Cil_datatype.Varinfo.Set.empty;
      match ca.annot_content with
      | AAssert (_, p) ->
        (* ignore the ACSL name *)
        let p = p.tp_statement.pred_content in
        Format.fprintf fmt "@[<v>@[assert@ %a;@]" self#predicate_node p;
        (* print temporary variables information *)
        if not (Cil_datatype.Varinfo.Set.is_empty temporaries) then begin
          Format.fprintf fmt "@ @[(%t)@]" self#pp_temporaries
        end;
        Format.fprintf fmt "@]";
      | _ -> assert false

    method private pp_temporaries fmt =
      let pp_var fmt vi =
        Format.fprintf fmt "%s from@ @[%s@]" vi.vname (Option.get vi.vdescr)
      in
      Pretty_utils.pp_iter Cil_datatype.Varinfo.Set.iter
        ~pre:"" ~suf:"" ~sep:",@ " pp_var fmt temporaries

    method! logic_var fmt lvi =
      (match lvi.lv_origin with
       | None | Some { vdescr = None }-> ()
       | Some ({ vdescr = Some _ } as vi) ->
         temporaries <- Cil_datatype.Varinfo.Set.add vi temporaries
      );
      super#logic_var fmt lvi
  end

let pr_annot fmt a = (Lazy.force local_printer)#code_annotation fmt a

(* Default behaviour: print one alarm per kinstr. *)
module Alarm_key = Datatype.Pair_with_collections (Cil_datatype.Kinstr) (Alarms)

module Alarm_cache =
  State_builder.Hashtbl (Alarm_key.Hashtbl) (Datatype.Unit)
    (struct
      let name = "Value_messages.Alarm_cache"
      let dependencies = [Self.state]
      let size = 35
    end)

(* Has the given alarm already been emitted by the current analysis?
   For now, alarms emitted at Kglobal are bound to the first statement of the
   main function by the kernel, so we also need to check this case. *)
let already_emitted stmt alarm =
  Alarm_cache.mem (Kstmt stmt, alarm)
  || Kernel_function.is_first_stmt (fst (Globals.entry_point ())) stmt
     && Alarm_cache.mem (Kglobal, alarm)

let loc = function
  | Cil_types.Kglobal -> (* can occur in case of obscure bugs (already happened)
                            with wacky initializers. Module Initial_state of
                            value analysis correctly positions the loc *)
    Current_loc.get ()
  | Cil_types.Kstmt s -> Cil_datatype.Stmt.loc s

let report_alarm ~pos annot msg =
  Self.warning ~wkey:Log_key.warn_alarm ~pos ~stacktrace:true
    "@[%s.@ @[<hov 2>%a@]@]"
    msg pr_annot annot

let string_fkind fk = Format.asprintf "%a" Printer.pp_fkind fk

(** Emitting alarms *)

let register_alarm ~pos alarm status str =
  let ki = Position.kinstr pos in
  let status = match status with
    | True -> Property_status.True
    | False ->
      (* We cannot soundly emit a red status on an alarm, because we may have
         emitted a green status earlier on. Thus we store the information
         for logging purposes, and emit an Unknown status. *)
      Red_statuses.add_red_alarm ki alarm;
      Property_status.Dont_know
    | Unknown -> Property_status.Dont_know
  in
  let annot, _is_new =
    Alarms.register ~loc:(loc ki) ~status emitter ki alarm
  in
  (* Report each alarm only once per analysis. The boolean [is_new] returned
     by {{Alarms.register}} is inadequate, as an alarm emitted by another
     plugin or by a previous run of Eva would be considered as not new. *)
  Alarm_cache.memo (fun (_ki,_alarm) -> report_alarm ~pos annot str) (ki, alarm)

let emit_alarm ~pos alarm (status:status) =
  let register_alarm = register_alarm ~pos alarm status in
  match alarm with
  | Alarms.Pointer_comparison (_, _) -> register_alarm "pointer comparison"

  | Alarms.Division_by_zero _ -> register_alarm "division by zero"

  | Alarms.Overflow (kind, _, _, _) ->
    let str = match kind with
      | Alarms.Signed -> "signed overflow"
      | Alarms.Unsigned -> "unsigned overflow"
      | Alarms.Signed_downcast -> "signed downcast"
      | Alarms.Unsigned_downcast -> "unsigned downcast"
      | Alarms.Pointer_downcast -> "pointer downcast"
    in
    register_alarm str

  | Alarms.Float_to_int _ ->
    register_alarm "overflow in conversion from floating-point to integer"

  | Alarms.Invalid_shift (_, Some _) ->
    register_alarm "invalid RHS operand for shift"

  | Alarms.Invalid_shift (lhs_exp, None) ->
    register_alarm (Eva_v7_glue_engine.lhs_shift_alarm_message pos lhs_exp)

  | Alarms.Memory_access (_, access_kind) ->
    let access = match access_kind with
      | Alarms.For_reading -> "read"
      | Alarms.For_writing -> "write"
    in
    register_alarm (Format.sprintf "out of bounds %s" access)

  | Alarms.Index_out_of_bound _ ->
    register_alarm "accessing out of bounds index"

  | Alarms.Unaligned_pointer _ ->
    register_alarm "unaligned pointer creation"

  | Alarms.Invalid_pointer _ ->
    register_alarm "invalid pointer creation"

  | Alarms.Differing_blocks _ ->
    register_alarm "pointer subtraction"

  | Alarms.Is_nan_or_infinite (_, fkind) ->
    let sfkind = string_fkind fkind in
    register_alarm (Format.sprintf "non-finite %s value" sfkind)

  | Alarms.Is_nan (_, fkind) ->
    let sfkind = string_fkind fkind in
    register_alarm (Format.sprintf "NaN %s value" sfkind)

  | Alarms.Uninitialized _ ->
    register_alarm "accessing uninitialized left-value"

  | Alarms.Dangling _ ->
    register_alarm "accessing left-value that contains escaping addresses"

  | Alarms.Not_separated _ ->
    register_alarm "undefined multiple accesses in expression"

  | Alarms.Overlap _ ->
    register_alarm "partially overlapping lvalue assignment"

  | Alarms.Function_pointer _ ->
    register_alarm  "pointer to function with incompatible type"

  | Alarms.Invalid_bool _ ->
    register_alarm "trap representation of a _Bool lvalue"

let height_alarm = let open Eva_utils in function
    | Alarms.Division_by_zero e
    | Alarms.Index_out_of_bound (e,_)
    | Alarms.Unaligned_pointer (e,_)
    | Alarms.Invalid_pointer e
    | Alarms.Invalid_shift (e,_)
    | Alarms.Overflow (_,e,_,_)
    | Alarms.Float_to_int (e,_,_)
    | Alarms.Function_pointer (e, _)
    | Alarms.Pointer_comparison (None,e) -> height_expr e + 2
    | Alarms.Memory_access (lv,_)
    | Alarms.Dangling lv
    | Alarms.Invalid_bool lv -> height_lval lv + 1
    | Alarms.Uninitialized lv -> height_lval lv
    | Alarms.Pointer_comparison (Some e1, e2) ->
      max (height_expr e1) (height_expr e2) + 2
    | Alarms.Differing_blocks (e1, e2) ->
      max (height_expr e1) (height_expr e2) + 1
    | Alarms.Not_separated (lv1,lv2)
    | Alarms.Overlap (lv1,lv2) -> max (height_lval lv1) (height_lval lv2) + 1
    | Alarms.Is_nan_or_infinite (e, fkind)
    | Alarms.Is_nan (e, fkind) ->
      let trivial = match Cil.(typeOf e).tnode with
        | TFloat fk -> fk = fkind
        | _ -> false
      in
      if trivial then height_expr e else height_expr e + 1

let cmp a1 a2 =
  Datatype.Int.compare (height_alarm (fst a1)) (height_alarm (fst a2))

let remove_redundant_alarms map =
  let filter alarm status =
    match alarm with
    | Alarms.Invalid_pointer expr ->
      let lval = Mem expr, NoOffset in
      let implies alarm s =
        status = s &&
        match alarm with
        | Alarms.Memory_access (lv, _access_kind) ->
          Cil_datatype.LvalStructEq.equal lv lval
        | _ -> false
      in
      not (M.exists implies map)
    | _ -> true
  in
  M.filter filter map

let emit_alarms ~pos map =
  let map = remove_redundant_alarms map in
  let list = M.bindings map in
  let sorted_list = List.sort cmp list in
  List.iter (fun (alarm, status) -> emit_alarm ~pos alarm status) sorted_list;
  if Alarm_cache.length () >= Parameters.StopAtNthAlarm.get ()
  then Self.abort "Stopping at nth alarm"

let emit ~pos t =
  if not (only_true t) then
    match t with
    | Just map -> emit_alarms ~pos map
    (* TODO: use GADT to avoid this assert false ? *)
    | AllBut _ ->
      Self.abort ~current:true ~once:true
        "All alarms may arise: \
         abstract state too imprecise to continue the analysis."
