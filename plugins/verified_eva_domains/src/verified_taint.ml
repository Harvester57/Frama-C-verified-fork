(* verified-taint: an Eva abstract domain whose state is the multi-namespace
   taint state of the extracted Taint_core
   (../../../taint-verified/rocq/extracted/taint_core_rocq.ml), and whose
   lattice (join, widen, narrow, inclusion), transfer functions (assign,
   assume, start_call, finalize_call), scoping (enter_scope, leave_scope),
   ACSL taint/untaint and \tainted queries, logic_assign (assigns \from
   clauses), automatic tainting (-eva-taint-auto) and Mem_exec operations
   (relate, filter, reuse) are computed by the core's [api_*] operations.

   This file is unverified glue. It mirrors the Frama-C plumbing of the native
   [Taint_domain] (Frama-C 34.0~beta, src/plugins/eva/domains/taint_domain.ml,
   LGPL-2.1, CEA): how zones are read from the valuation, singleton handling,
   option handling (-eva-taint-auto, -eva-taint-singletons,
   -eva-secure-flow) and the ACSL hook. Every decision about the abstract state
   is delegated to the core. The places where Eva needs something the core
   does not model, and the sound fallback chosen, are listed in ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Taint_core_rocq
module G = Dropin_glue
module Alarmset = Eva__Alarmset
module Self = Eva__Self
module Eval_terms = Eva__Eval_terms

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

let auto_taint () = Parameters.TaintAuto.get ()
let ignore_singletons () = not (Parameters.TaintSingletons.get ())
let secure_flow_analysis () = Parameters.SecureFlow.get ()

let wkey =
  Self.register_warn_category "verified-taint"
    ~help:"warnings related to the verified-taint domain"

let warn_fallback what =
  Self.warning ~wkey ~once:true "verified-taint: %s" what

(* ------------------------------------------------------------------------ *)
(* Taint namespaces: strings interned to the core's non-negative integers.  *)
(* The core hard-wires default = 0, private = 1, public = 2.                *)
(* ------------------------------------------------------------------------ *)

let default_taint_namespace = "default"
let private_taint_namespace = "private"
let public_taint_namespace = "public"
let auto_taint_namespace = "auto"

let ns_table : (string, int) Hashtbl.t = Hashtbl.create 17
let ns_names : (int, string) Hashtbl.t = Hashtbl.create 17
let ns_counter = ref 2

let () =
  List.iter
    (fun (s, i) -> Hashtbl.replace ns_table s i; Hashtbl.replace ns_names i s)
    [ default_taint_namespace, 0; private_taint_namespace, 1;
      public_taint_namespace, 2 ]

let ns_of_string (s : string) : Z.t =
  match Hashtbl.find_opt ns_table s with
  | Some i -> Z.of_int i
  | None ->
    incr ns_counter;
    Hashtbl.replace ns_table s !ns_counter;
    Hashtbl.replace ns_names !ns_counter s;
    Z.of_int !ns_counter

let string_of_ns (z : Z.t) : string =
  match Hashtbl.find_opt ns_names (Z.to_int z) with
  | Some s -> s
  | None -> Z.to_string z

let ns_private = ns_of_string private_taint_namespace

(* ------------------------------------------------------------------------ *)
(* Zones: Frama-C [Memory_zone.t] to the core's [zone].                     *)
(* ------------------------------------------------------------------------ *)

(* Bit intervals of one base, rebuilt with the core's own [insert_itv], which
   produces the sorted, non-adjacent list required by [wf_itvs]. *)
let itvs_of (i : Int_Intervals.t) : C.int_intervals =
  if Int_Intervals.is_top i then C.IItvTop
  else
    match Int_Intervals.project_set i with
    | [] -> C.IItvBot
    | l -> C.IItvList (List.fold_left (fun acc (lo, hi) -> C.insert_itv lo hi acc) [] l)

(* [None] when the zone cannot be represented exactly: a garbled zone over a
   finite set of bases, or a base with a negative identifier (the core drops
   them). Callers choose top or bottom depending on the direction they need. *)
let zone_of_mz (z : Memory_zone.t) : C.zone option =
  match z with
  | Memory_zone.Top (Base.SetLattice.Top, _) -> Some C.api_z_top
  | Memory_zone.Top (Base.SetLattice.Set _, _) -> None
  | Memory_zone.Map _ ->
    (try
       Some
         (Memory_zone.fold_i
            (fun b itvs acc ->
               let id = G.zid b in
               if Z.lt id Z.zero then raise Exit
               else
                 match itvs_of itvs with
                 | C.IItvBot -> acc
                 | s -> C.api_z_add id s acc)
            z C.api_z_bottom)
     with Exit | Abstract_interp.Error_Top -> None)

(* Over-approximation: used for zones that are added to the state or tested
   for intersection. *)
let over (z : Memory_zone.t) : C.zone =
  match zone_of_mz z with Some z -> z | None -> C.api_z_top

(* Under-approximation: used for zones that are removed from the state. *)
let under (z : Memory_zone.t) : C.zone =
  match zone_of_mz z with Some z -> z | None -> C.api_z_bottom

(* Back to Frama-C zones, for printing only. *)
let mz_of_zone (z : C.zone) : Memory_zone.t =
  match z with
  | C.ZTop _ -> Memory_zone.top
  | C.ZMap m ->
    List.fold_left
      (fun acc (id, s) ->
         match G.base_of_zid id with
         | None -> acc
         | Some b ->
           let itvs =
             match s with
             | C.IItvBot -> Int_Intervals.bottom
             | C.IItvTop -> Int_Intervals.top
             | C.IItvList l -> Int_Intervals.inject l
           in
           Memory_zone.join acc (Memory_zone.inject b itvs))
      Memory_zone.bottom m

let pretty_zone fmt z = Memory_zone.pretty fmt (mz_of_zone z)

let ids_of_hptset (s : Base.Hptset.t) : Z.t list = G.zids_of_hptset s
let ids_of_varinfos (l : Cil_types.varinfo list) : Z.t list = G.zids_of_varinfos l

(* ------------------------------------------------------------------------ *)
(* Model environment: the base kinds and validities the core reads.         *)
(* ------------------------------------------------------------------------ *)

let validity_of (v : Base.validity) : C.base_validity =
  match v with
  | Base.Invalid -> C.VInvalid
  | Base.Empty -> C.VEmpty
  | Base.Known (lo, hi) -> C.VKnown (lo, hi)
  | Base.Unknown (lo, k, hi) ->
    C.VUnknown (lo, (match k with Some k -> k | None -> Z.pred lo), hi)
  | Base.Variable v ->
    C.VVariable (v.Base.weak, v.Base.min_alloc, v.Base.max_alloc)

let base_info_of (b : Base.t) : C.base_info =
  let kind =
    match b with
    | Base.Null -> C.BKNull
    | Base.Var (vi, _) ->
      if vi.Cil_types.vglob then C.BKGlobal
      else if vi.Cil_types.vformal then C.BKFormal
      else C.BKLocal
    | Base.CLogic_Var _ -> C.BKLogic
    | Base.Allocated _ -> C.BKAllocated
    | Base.Absolute _ -> C.BKAbsolute
  in
  { C.bi_kind = kind; bi_validity = validity_of (Base.validity b); bi_read_only = false }

(* An unknown identifier is described as invalid, for which the core's
   [z_of_bases] returns the whole base (top intervals): the sound side. *)
let model_env : C.model_env = fun id ->
  match G.base_of_zid id with
  | Some b -> base_info_of b
  | None -> { C.bi_kind = C.BKAbsolute; bi_validity = C.VInvalid; bi_read_only = false }

(* ------------------------------------------------------------------------ *)
(* Statements and postdominance                                             *)
(* ------------------------------------------------------------------------ *)

let sid (s : Cil_types.stmt) : Z.t = Z.of_int s.Cil_types.sid

(* [postdom cur s] = "cur postdominates s", the test of native
   [filter_active_tainted_assumes]. An unknown statement keeps the assume
   (false), which is the sound side. *)
let postdom (cur : Z.t) (s : Z.t) : bool =
  try
    let cur, _ = Kernel_function.find_from_sid (Z.to_int cur) in
    let s, _ = Kernel_function.find_from_sid (Z.to_int s) in
    Dominators.postdominates cur s
  with Not_found -> false

(* ------------------------------------------------------------------------ *)
(* State datatype                                                           *)
(* ------------------------------------------------------------------------ *)

type state = C.multi_taint_state

let sort_uniq_z l = List.sort_uniq Z.compare l

let canon_itvs = function
  | C.IItvList l -> C.IItvList (List.sort_uniq Stdlib.compare l)
  | s -> s

let canon_bs = function
  | C.BSTop -> C.BSTop
  | C.BSFin l -> C.BSFin (sort_uniq_z l)

let canon_zone = function
  | C.ZTop (bs, o) -> C.ZTop (canon_bs bs, o)
  | C.ZMap m ->
    C.ZMap
      (List.sort (fun (a, _) (b, _) -> Z.compare a b)
         (List.map (fun (b, s) -> (b, canon_itvs s)) m))

let canon_single (t : C.single_taint_state) : C.single_taint_state =
  { C.ts_data = canon_zone t.C.ts_data;
    ts_control = canon_zone t.C.ts_control;
    ts_assumes = sort_uniq_z t.C.ts_assumes;
    ts_tainted_call = t.C.ts_tainted_call }

let canon (s : state) : state =
  match s with
  | C.MTTop -> C.MTTop
  | C.MTMap m ->
    C.MTMap
      (List.sort (fun (a, _) (b, _) -> Z.compare a b)
         (List.map (fun (ns, t) -> (ns, canon_single t)) m))

let ( <?> ) c f = if c <> 0 then c else f ()

let rec cmp_list cmp l1 l2 =
  match l1, l2 with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: t1, y :: t2 -> cmp x y <?> fun () -> cmp_list cmp t1 t2

let cmp_pair c1 c2 (a1, b1) (a2, b2) = c1 a1 a2 <?> fun () -> c2 b1 b2

let cmp_itvs a b =
  match a, b with
  | C.IItvBot, C.IItvBot | C.IItvTop, C.IItvTop -> 0
  | C.IItvBot, _ -> -1
  | _, C.IItvBot -> 1
  | C.IItvTop, _ -> -1
  | _, C.IItvTop -> 1
  | C.IItvList l1, C.IItvList l2 -> cmp_list (cmp_pair Z.compare Z.compare) l1 l2

let cmp_bs a b =
  match a, b with
  | C.BSTop, C.BSTop -> 0
  | C.BSTop, _ -> -1
  | _, C.BSTop -> 1
  | C.BSFin l1, C.BSFin l2 -> cmp_list Z.compare l1 l2

let cmp_zone a b =
  match a, b with
  | C.ZTop (s1, o1), C.ZTop (s2, o2) -> cmp_bs s1 s2 <?> fun () -> Z.compare o1 o2
  | C.ZTop _, _ -> -1
  | _, C.ZTop _ -> 1
  | C.ZMap m1, C.ZMap m2 -> cmp_list (cmp_pair Z.compare cmp_itvs) m1 m2

let cmp_single (a : C.single_taint_state) (b : C.single_taint_state) =
  cmp_zone a.C.ts_data b.C.ts_data
  <?> (fun () -> cmp_zone a.C.ts_control b.C.ts_control)
  <?> (fun () -> cmp_list Z.compare a.C.ts_assumes b.C.ts_assumes)
  <?> fun () -> Bool.compare a.C.ts_tainted_call b.C.ts_tainted_call

let cmp_state (a : state) (b : state) =
  match canon a, canon b with
  | C.MTTop, C.MTTop -> 0
  | C.MTTop, _ -> -1
  | _, C.MTTop -> 1
  | C.MTMap m1, C.MTMap m2 -> cmp_list (cmp_pair Z.compare cmp_single) m1 m2

(* Structural hash of the canonical form: equal states (cmp_state = 0) have
   identical canonical forms, hence equal hashes. *)
let hash_z = Z.hash
let hash_list h l = List.fold_left (fun acc x -> (acc * 31) + h x) 7 l
let hash_itvs = function
  | C.IItvBot -> 1
  | C.IItvTop -> 2
  | C.IItvList l -> hash_list (fun (a, b) -> (hash_z a * 17) + hash_z b) l
let hash_zone = function
  | C.ZTop (C.BSTop, _) -> 3
  | C.ZTop (C.BSFin l, _) -> 5 + hash_list hash_z l
  | C.ZMap m -> hash_list (fun (b, s) -> (hash_z b * 13) + hash_itvs s) m
let hash_single (t : C.single_taint_state) =
  (hash_zone t.C.ts_data * 7) + (hash_zone t.C.ts_control * 11)
  + hash_list hash_z t.C.ts_assumes + if t.C.ts_tainted_call then 1 else 0
let hash_state (s : state) =
  match canon s with
  | C.MTTop -> 0
  | C.MTMap m -> hash_list (fun (ns, t) -> (hash_z ns * 19) + hash_single t) m

let pretty_single fmt (t : C.single_taint_state) =
  Format.fprintf fmt
    "@[<v>@[<hv 2>Locations (data):@ @[<hov>%a@]@]@,\
     @[<hv 2>Locations (control):@ @[<hov>%a@]@]@,\
     @[<hv 2>Assume statements:@ @[<hov>%a@]@]@,\
     @[<hv 2>Tainted call:@ %b@]@]"
    pretty_zone t.C.ts_data pretty_zone t.C.ts_control
    (Format.pp_print_list ~pp_sep:Format.pp_print_space
       (fun fmt z -> Format.pp_print_string fmt (Z.to_string z)))
    t.C.ts_assumes t.C.ts_tainted_call

let pretty_state fmt (s : state) =
  match canon s with
  | C.MTTop -> Format.pp_print_string fmt "TOP (everything tainted)"
  | C.MTMap m ->
    Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list (fun fmt (ns, t) ->
           Format.fprintf fmt "%s:@;<1 2>%a" (string_of_ns ns) pretty_single t))
      m

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = state
      let name = "Verified_taint.State"
      let reprs = [ C.api_mt_empty ]
      let compare = cmp_state
      let equal a b = cmp_state a b = 0
      let hash = hash_state
      let pretty = pretty_state
    end)
  let name = "verified-taint"
  let top = C.api_mt_top
end

(* Read-only access to the per-namespace single states of the core's map. *)
let find_single (ns : Z.t) (s : state) : C.single_taint_state option =
  match s with
  | C.MTTop -> Some C.api_ts_top
  | C.MTMap m -> List.assoc_opt ns m

(* ------------------------------------------------------------------------ *)
(* Frama-C plumbing mirrored from native TransferSingleTaint                *)
(* ------------------------------------------------------------------------ *)

let loc_of_lval valuation lv = valuation.Abstract_domain.find_loc_def lv

(* Native [lval_deps]: the written zone, the indirect zone and whether the
   location is a singleton. When the written zone cannot be represented
   exactly it is over-approximated and the write is made weak. *)
let lval_info to_loc (lval : Eva_ast.lval) : C.lval_info * Memory_zone.t =
  let zone, indirect, is_singleton =
    match lval.Eva_ast.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset ->
      Locations.zone_of_varinfo vi, Memory_zone.bottom, true
    | _ ->
      let ploc = to_loc lval in
      let is_singleton = Precise_locs.cardinal_zero_or_one ploc in
      let deps = Eva_ast.PreciseDepsOf.deps_of_lval to_loc Locations.Write lval in
      deps.Deps.data, deps.Deps.indirect, is_singleton
  in
  let lv_data, is_singleton =
    match zone_of_mz zone with
    | Some z -> z, is_singleton
    | None -> C.api_z_top, false
  in
  { C.lv_data; lv_indirect = over indirect; lv_is_singleton = is_singleton }, zone

let bottom_loc =
  let size = Z_or_top.of_int 0 in
  Precise_locs.make_precise_loc Precise_locs.bottom_addr_bits ~size

let dont_taint_singleton valuation to_loc lval =
  let lv_exp = Eva_ast.Build.lval lval in
  match valuation.Abstract_domain.find lv_exp with
  | `Top -> to_loc lval
  | `Value r ->
    match r.Eval.value.Eval.v with
    | `Bottom -> bottom_loc
    | `Value v -> if Cvalue.V.cardinal_zero_or_one v then bottom_loc else to_loc lval

let deps_of_exp valuation to_loc (exp : Eva_ast.exp) : C.deps =
  let to_loc =
    if ignore_singletons () then dont_taint_singleton valuation to_loc else to_loc
  in
  let d = Eva_ast.PreciseDepsOf.deps_of_exp to_loc exp in
  { C.deps_data = over d.Deps.data; deps_indirect = over d.Deps.indirect }

(* ------------------------------------------------------------------------ *)
(* Secure-flow warnings (diagnostics only; they do not change the state).   *)
(* ------------------------------------------------------------------------ *)

let wkey_secure_flow_direct =
  Self.register_warn_category "verified-secure-flow:direct"
    ~help:"direct interference found by verified-taint under -eva-secure-flow"

let wkey_secure_flow_indirect =
  Self.register_warn_category "verified-secure-flow:indirect"
    ~help:"indirect interference found by verified-taint under -eva-secure-flow"

let wkey_secure_flow_assume =
  Self.register_warn_category "verified-secure-flow:condition"
    ~help:"interference on conditions found by verified-taint under -eva-secure-flow"

let filter_public_zone =
  let base_is_public base =
    match Base.typeof base with
    | None -> false
    | Some typ -> Ast_types.C.has_qualifier public_taint_namespace typ
  in
  Memory_zone.filter_base base_is_public

(* The booleans are the core's own answers on the private namespace state. *)
let warn_assign_interference ~pos ~stmt (lv : C.lval_info) deps lv_zone state =
  if secure_flow_analysis () then
    match find_single ns_private state with
    | None -> ()
    | Some ts ->
      let st1 = C.api_ts_filter_assumes postdom stmt ts in
      let et = C.api_ts_eval_deps st1 deps in
      let data_tainted = et.C.et_data in
      let ctrl_tainted =
        C.api_ts_is_in_tainted_scope st1
        || C.api_ts_intersects st1 lv.C.lv_indirect
        || et.C.et_ctrl
      in
      if data_tainted || ctrl_tainted then
        let zone = filter_public_zone lv_zone in
        if not (Memory_zone.is_bottom zone) then
          let loc = Position.loc pos in
          let warn wkey kind =
            Self.warning ~wkey ~loc ~once:true
              "@[<hv 2>%s non-interference violation on@ @[<hov>{%a}@]"
              kind Memory_zone.pretty zone
          in
          if data_tainted then warn wkey_secure_flow_direct "direct";
          if ctrl_tainted then warn wkey_secure_flow_indirect "indirect"

let warn_assume_interference ~pos ~stmt exp_zone exp_mz state =
  if secure_flow_analysis () then
    match find_single ns_private state with
    | None -> ()
    | Some ts ->
      let st1 = C.api_ts_filter_assumes postdom stmt ts in
      if C.api_ts_intersects st1 exp_zone then
        Self.warning ~wkey:wkey_secure_flow_assume ~loc:(Position.loc pos) ~once:true
          "@[<hv 2>non-interference violation on condition involving@ @[<hov>{%a}@]"
          Memory_zone.pretty exp_mz

(* ------------------------------------------------------------------------ *)
(* Automatic tainting (-eva-taint-auto), mirroring native function lists     *)
(* ------------------------------------------------------------------------ *)

let auto_taint_arg_functions =
  [ "fgets"; "gets"; "fread"; "fread_unlocked"; "fgets_unlocked"; "getline"; "read" ]
let auto_taint_variadic_functions = [ "fscanf", 1; "scanf", 0 ]
let auto_taint_res_functions = [ "getchar"; "getc" ]

let is_auto_taint_variadic kf =
  let vi = Kernel_function.get_vi kf in
  if not (Ast_attributes.contains "fc_stdlib_generated" vi.Cil_types.vattr) then None
  else List.assoc_opt vi.Cil_types.vorig_name auto_taint_variadic_functions

let is_auto_taint_arg kf =
  List.mem (Kernel_function.get_vi kf).Cil_types.vorig_name auto_taint_arg_functions

let is_auto_taint_res kf =
  List.mem (Kernel_function.get_vi kf).Cil_types.vorig_name auto_taint_res_functions

(* Fix of #47 lives in the core's [api_mt_auto_taint_buf], which taints the
   full valid extent of every pointed buffer base (and falls back to top on
   negative base IDs). Garbled pointer values taint [api_z_top]. *)
type auto_target =
  | AutoNone
  | AutoTop
  | AutoBases of Z.t list

let join_auto_target a b =
  match a, b with
  | AutoTop, _ | _, AutoTop -> AutoTop
  | AutoNone, x | x, AutoNone -> x
  | AutoBases l1, AutoBases l2 -> AutoBases (l1 @ l2)

let auto_buffer_target (arg : (Precise_locs.precise_location, Cvalue.V.t) Eval.argument) =
  match Eval.value_assigned arg.Eval.avalue with
  | `Bottom -> AutoNone
  | `Value value ->
    match Addresses.Bits.of_bytes value with
    | Addresses.Bits.Top _ -> AutoTop
    | bits -> AutoBases (List.map G.zid (G.bases_of_bits bits))

let get_formats_number s = List.length (String.split_on_char '%' s) - 1

let rec get_n_first l n =
  match l with
  | x :: r when n > 0 -> x :: get_n_first r (n - 1)
  | _ -> []

let rec drop n = function
  | _ :: l when n > 0 -> drop (n - 1) l
  | l -> l

let rec find_tainted_argument = function
  | [] -> None
  | (arg : (Precise_locs.precise_location, Cvalue.V.t) Eval.argument) :: rest ->
    match arg.Eval.formal.Cil_types.vtype.Cil_types.tnode with
    | Cil_types.TPtr _ | Cil_types.TArray _ -> Some arg
    | _ -> find_tainted_argument rest

(* Target bases (or top) to taint in namespace "auto" after [call]. *)
let auto_taint_target (call : (Precise_locs.precise_location, Cvalue.V.t) Eval.call) =
  match is_auto_taint_variadic call.Eval.kf with
  | Some pos ->
    begin
      match drop pos call.Eval.arguments with
      | { Eval.concrete =
            { Eva_ast.node =
                Eva_ast.StartOf { Eva_ast.node = (Eva_ast.Var vi, Eva_ast.NoOffset); _ };
              _ };
          _ } :: rest
        when Ast_info.is_string_literal vi ->
        begin
          match Globals.Vars.get_string_literal vi with
          | Cil_types.Str s ->
            let targets = List.map auto_buffer_target rest in
            List.fold_left join_auto_target AutoNone
              (get_n_first targets (get_formats_number s))
          | Cil_types.Wstr _ -> AutoNone
        end
      | _ -> AutoNone
    end
  | None ->
    if is_auto_taint_arg call.Eval.kf then
      match find_tainted_argument call.Eval.arguments with
      | Some arg -> auto_buffer_target arg
      | None -> AutoNone
    else if is_auto_taint_res call.Eval.kf then
      match call.Eval.return with
      | Some vi -> AutoBases [ G.zid_of_varinfo vi ]
      | None -> AutoNone
    else AutoNone

let apply_auto_taint call s =
  let ns = ns_of_string auto_taint_namespace in
  match auto_taint_target call with
  | AutoNone -> s
  | AutoTop -> C.api_mt_acsl_taint [ ns ] C.ATDirect C.api_z_top s
  | AutoBases [] -> s
  | AutoBases bases -> C.api_mt_auto_taint_buf model_env ns bases s

(* ------------------------------------------------------------------------ *)
(* Callee function-pointer zone (#44)                                       *)
(* ------------------------------------------------------------------------ *)

(* Zone read to determine which function is called: bottom for a direct
   call, the dependencies of the pointer expression for an indirect one.
   Plain variables are read directly (as native [lval_deps] does), other
   lvalues through the valuation, whose default for an unevaluated lvalue is
   the top location (sound). *)
let callee_zone valuation (stmt : Cil_types.stmt) : C.zone =
  let to_loc = loc_of_lval valuation in
  let rec exp_zone (e : Eva_ast.exp) =
    match e.Eva_ast.node with
    | Eva_ast.Lval { Eva_ast.node = (Eva_ast.Var vi, Eva_ast.NoOffset); _ } ->
      over (Locations.zone_of_varinfo vi)
    | Eva_ast.CastE (_, e) -> exp_zone e
    | _ -> over (Eva_ast.PreciseDepsOf.zone_of_exp to_loc e)
  in
  match stmt.Cil_types.skind with
  | Cil_types.Instr (Cil_types.Call (_, fhost, _, _)) ->
    begin
      (* 34.0: the callee is an lhost, [Var f] (direct) or [Mem e]. *)
      match fhost with
      | Cil_types.Var _ -> C.api_z_bottom
      | Cil_types.Mem e -> exp_zone (Eva_ast.translate_exp e)
    end
  | _ -> C.api_z_bottom

(* ------------------------------------------------------------------------ *)
(* Recursion                                                                *)
(* ------------------------------------------------------------------------ *)

(* Whether [kf] occurs more than once in the current callstack (an enclosing
   frame of the same function is live). Unknown callstack: true (keeps the
   state, the sound choice of the core's [mt_leave_scope]). *)
let is_recursive kf =
  match Eva__Current_callstack.get () with
  | None -> true
  | Some cs ->
    let n =
      List.length (List.filter (Kernel_function.equal kf) (Callstack.to_kf_list cs))
    in
    n > 1

let subst_of (r : Eval.recursion) =
  List.map (fun (a, b) -> (G.zid_of_varinfo a, G.zid_of_varinfo b)) r.Eval.substitution

(* ------------------------------------------------------------------------ *)
(* Side channel for logic_assign: the indirect zone of the assigned term,   *)
(* computed by the ACSL hook from the cvalue pre-state (see below).         *)
(* ------------------------------------------------------------------------ *)

let pending_lhs_indirect : C.zone option ref = ref None

(* ------------------------------------------------------------------------ *)
(* The domain                                                               *)
(* ------------------------------------------------------------------------ *)

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type nonrec state = state
  type value = Cvalue.V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  (* Lattice *)
  let top = C.api_mt_top
  let is_included a b = (fast_path && a == b) || C.api_mt_is_included a b
  let join a b = if fast_path && a == b then a else C.api_mt_join a b
  let widen _kf _stmt a b = C.api_mt_widen a b
  let narrow a b = `Value (C.api_mt_narrow a b)

  (* Queries: like native, the domain infers no value. *)
  let top_query = `Value (Cvalue.V.top, None), Alarmset.all
  let extract_expr ~oracle:_ _context _state _expr = top_query
  let extract_lval ~oracle:_ _context _state _lv _locs = top_query

  (* Transfer *)
  let update _valuation state = `Value state

  let assign ~pos (lv : location Eval.left_value) exp _v valuation state =
    match Position.stmt pos with
    | None -> `Value state
    | Some stmt ->
      let to_loc = loc_of_lval valuation in
      let info, lv_zone = lval_info to_loc lv.Eval.lval in
      let deps = deps_of_exp valuation to_loc exp in
      let stmt = sid stmt in
      warn_assign_interference ~pos ~stmt info deps lv_zone state;
      `Value (C.api_mt_assign postdom stmt info deps state)

  let assume ~pos exp _b valuation state =
    match Position.stmt pos with
    | None -> `Value state
    | Some stmt ->
      let to_loc = loc_of_lval valuation in
      let exp_mz = Eva_ast.PreciseDepsOf.zone_of_exp to_loc exp in
      let exp_zone = over exp_mz in
      let stmt = sid stmt in
      warn_assume_interference ~pos ~stmt exp_zone exp_mz state;
      `Value (C.api_mt_assume postdom stmt exp_zone state)

  let start_call ~pos (call : (location, value) Eval.call)
      (recursion : Eval.recursion option) valuation state =
    let stmt = Position.Local.stmt pos in
    let to_loc = loc_of_lval valuation in
    let args =
      List.map
        (fun (a : (location, value) Eval.argument) ->
           over (Locations.zone_of_varinfo a.Eval.formal),
           deps_of_exp valuation to_loc a.Eval.concrete)
        call.Eval.arguments
    in
    let fz = callee_zone valuation stmt in
    match recursion with
    | None -> `Value (C.api_mt_start_call postdom (sid stmt) fz args state)
    | Some r ->
      `Value (C.api_mt_start_recursive_call postdom (sid stmt) fz (subst_of r) args state)

  let finalize_call ~pos:_ call (recursion : Eval.recursion option) ~pre ~post =
    let s =
      match recursion with
      | None -> C.api_mt_finalize_call pre post
      | Some r ->
        let withdrawal = ids_of_hptset r.Eval.base_withdrawal in
        C.api_mt_finalize_recursive_call (subst_of r) withdrawal pre post
    in
    `Value (if auto_taint () then apply_auto_taint call s else s)

  let show_expr valuation state fmt exp =
    let to_loc = loc_of_lval valuation in
    let exp_zone = over (Eva_ast.PreciseDepsOf.zone_of_exp to_loc exp) in
    match canon state with
    | C.MTTop -> Format.fprintf fmt "top@."
    | C.MTMap m ->
      List.iter
        (fun (ns, ts) ->
           Format.fprintf fmt "%s@.%B" (string_of_ns ns) (C.api_ts_intersects ts exp_zone))
        m

  (* Logic *)
  let logic_assign assign location state =
    match assign with
    | None -> state
    | Some ((Eval.Frees _ | Eval.Allocates _), _) -> state
    | Some (Eval.Assigns (_, deps), pre) ->
      let lhs_indirect =
        match !pending_lhs_indirect with
        | Some z -> z
        | None ->
          warn_fallback
            "logic_assign without the cvalue pre-state: assigned-address \
             dependencies taken as top";
          C.api_z_top
      in
      let from_zones, lhs_indirect =
        List.fold_left
          (fun (froms, ind) (d : location Eval.logic_dependency) ->
             match d.Eval.location with
             | Eval.Address _ -> froms, ind
             | Eval.Location loc ->
               let z = over (Precise_locs.enumerate_valid_bits Locations.Read loc) in
               (* An "indirect" \from dependency only influences the assigned
                  value through control or addresses: it is passed to the core
                  as an indirect dependency, so it can only control-taint. *)
               if d.Eval.direct then z :: froms, ind else froms, C.api_z_join ind z)
          ([], lhs_indirect) deps
      in
      let dst = over (Precise_locs.enumerate_valid_bits Locations.Write location) in
      C.api_mt_logic_assign (List.rev from_zones) lhs_indirect dst pre state

  (* Scoping *)
  let enter_scope _kind vars state =
    let is_private vi =
      Ast_types.C.has_qualifier private_taint_namespace vi.Cil_types.vtype
    in
    let zones =
      if secure_flow_analysis ()
      then List.map (fun vi -> over (Locations.zone_of_varinfo vi))
          (List.filter is_private vars)
      else []
    in
    C.api_mt_enter_scope (secure_flow_analysis ()) zones state

  let leave_scope kf vars state =
    C.api_mt_leave_scope (is_recursive kf) (ids_of_varinfos vars) state

  let empty () = C.api_mt_empty
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state

  (* Mem_exec *)
  let relate bases state =
    match C.api_mt_relate (ids_of_hptset bases) state with
    | C.BSTop -> Base.SetLattice.top
    | C.BSFin l ->
      let rec to_bases acc = function
        | [] -> Base.SetLattice.inject acc
        | id :: r ->
          match G.base_of_zid id with
          | Some b -> to_bases (Base.Hptset.add b acc) r
          | None -> Base.SetLattice.top
      in
      to_bases Base.Hptset.empty l

  let filter bases state = C.api_mt_filter (ids_of_hptset bases) state
  let project = filter
  let reuse bases ~current_input ~previous_output =
    C.api_mt_reuse (ids_of_hptset bases) current_input previous_output
  let overwrite bases ~on ~by = reuse bases ~current_input:on ~previous_output:by
end

let registered =
  Eva.Domain.register ~name:"verified-taint"
    ~descr:"Taint analysis whose state, lattice, transfer functions, ACSL \
            taint operations and Mem_exec operations are the extracted, \
            Rocq-verified Taint_core."
    ~priority:6 (module Domain)

(* Engine drop-in overlay (#48): the sids of the active tainted assume
   statements of each namespace, queried by the patched trace partitioning. *)
let () =
  Eva__Engine_taint_hooks.register_assume_probe Domain.key (function
    | C.MTTop -> []
    | C.MTMap m -> List.map (fun (_, t) -> List.map Z.to_int t.C.ts_assumes) m)

(* ------------------------------------------------------------------------ *)
(* ACSL: \tainted, \tainted_directly, \tainted_indirectly, security_status, *)
(* and the "taint" / "taints" extensions. The builtins and extensions are   *)
(* registered by the native Taint_domain at load time; this hook interprets *)
(* them on the verified state.                                              *)
(* ------------------------------------------------------------------------ *)

type taint_predicate = {
  namespaces : string list;
  name : string;
  arg : Cil_types.term;
  positive : bool;
}

let term_taint_namespaces (term : Cil_types.term) =
  if term.Cil_types.term_name = [] then [ default_taint_namespace ]
  else term.Cil_types.term_name

let is_tainted_name = function
  | "\\tainted" | "\\tainted_directly" | "\\tainted_indirectly" -> true
  | _ -> false

let is_security_status = String.equal "security_status"

let find_security_status ~positive (term : Cil_types.term) =
  match term.Cil_types.term_node with
  | Cil_types.TLval (Cil_types.TVar { Cil_types.lv_name; _ }, Cil_types.TNoOffset)
    when String.equal lv_name private_taint_namespace -> Some positive
  | Cil_types.TLval (Cil_types.TVar { Cil_types.lv_name; _ }, Cil_types.TNoOffset)
    when String.equal lv_name public_taint_namespace -> Some (not positive)
  | _ -> None

let find_tainted_predicate ?(positive = true) (p : Cil_types.predicate) =
  match p.Cil_types.pred_content with
  | Cil_types.Papp ({ Cil_types.l_var_info = { Cil_types.lv_name; _ }; _ }, _, [ arg ])
    when is_tainted_name lv_name ->
    Some { namespaces = term_taint_namespaces arg; name = lv_name; arg; positive }
  | Cil_types.Prel ((Cil_types.Req | Cil_types.Rneq as op),
                    { Cil_types.term_node = Cil_types.Tapp (f, _, [ arg ]); _ }, t)
  | Cil_types.Prel ((Cil_types.Req | Cil_types.Rneq as op), t,
                    { Cil_types.term_node = Cil_types.Tapp (f, _, [ arg ]); _ }) ->
    if is_security_status f.Cil_types.l_var_info.Cil_types.lv_name then
      match find_security_status ~positive t with
      | None -> None
      | Some status ->
        let positive = if op = Cil_types.Rneq then not status else status in
        Some { namespaces = [ private_taint_namespace ]; name = "\\tainted"; arg; positive }
    else None
  | _ -> None

let kind_of_name = function
  | "\\tainted_directly" -> C.ATDirect
  | "\\tainted_indirectly" -> C.ATIndirect
  | _ -> C.ATBoth

let eval_tlval_zone cvalue_env term =
  try
    Some (Eval_terms.eval_tlval_as_zone_under_over ~alarm_mode:Eval_terms.Fail
            Locations.Read cvalue_env term)
  with Eval_terms.LogicEvalError _ -> None

let eval_term_deps cvalue_env term =
  try
    let result = Eval_terms.eval_term ~alarm_mode:Eval_terms.Fail cvalue_env term in
    match Cil_datatype.Logic_label.Map.bindings result.Eval_terms.ldeps with
    | [ Cil_types.BuiltinLabel Cil_types.Here, zone ] -> Some (Memory_zone.bottom, zone)
    | _ -> None
  with Eval_terms.LogicEvalError _ -> None

let eval_term_zone cvalue_env term =
  match eval_tlval_zone cvalue_env term with
  | Some _ as x -> x
  | None -> eval_term_deps cvalue_env term

(* Reduction by a taint predicate: positive = ACSL taint over the
   over-approximated zone, negative = ACSL untaint over the under-approximated
   zone, both computed by the core. *)
let reduce_by_taint_predicate cvalue_env state tp =
  match eval_term_zone cvalue_env tp.arg with
  | None -> state
  | Some (under_mz, over_mz) ->
    let ns = List.map ns_of_string tp.namespaces in
    let kind = kind_of_name tp.name in
    if tp.positive then C.api_mt_acsl_taint ns kind (over over_mz) state
    else C.api_mt_acsl_untaint ns kind (under under_mz) state

let rec taint_reduce_by_predicate cvalue_env state (p : Cil_types.predicate) positive =
  match positive, p.Cil_types.pred_content with
  | true, Cil_types.Pand (p1, p2) | false, Cil_types.Por (p1, p2) ->
    let state = taint_reduce_by_predicate cvalue_env state p1 positive in
    taint_reduce_by_predicate cvalue_env state p2 positive
  | true, Cil_types.Por (p1, p2) | false, Cil_types.Pand (p1, p2) ->
    let s1 = taint_reduce_by_predicate cvalue_env state p1 positive in
    let s2 = taint_reduce_by_predicate cvalue_env state p2 positive in
    C.api_mt_join s1 s2
  | _, Cil_types.Pnot p -> taint_reduce_by_predicate cvalue_env state p (not positive)
  | _ ->
    match find_tainted_predicate ~positive p with
    | Some tp -> reduce_by_taint_predicate cvalue_env state tp
    | None -> state

(* \tainted queries use the core's [mt_taint_names_by_kind], which separates
   data (direct) and control (indirect) namespaces. *)
let evaluate_taint_predicate cvalue_env state tp : Alarmset.status =
  let truth : Alarmset.status =
    match eval_term_zone cvalue_env tp.arg with
    | None -> Alarmset.Unknown
    | Some (_, over_mz) ->
      match C.api_mt_taint_names_by_kind state (over over_mz) with
      | C.OTTop -> Alarmset.Unknown
      | C.OTValue k ->
        let names =
          match tp.name with
          | "\\tainted_directly" -> k.C.direct_taint_names
          | "\\tainted_indirectly" -> k.C.indirect_taint_names
          | _ -> k.C.direct_taint_names @ k.C.indirect_taint_names
        in
        let wanted = List.map ns_of_string tp.namespaces in
        if List.exists (fun n -> List.exists (Z.equal n) names) wanted
        then Alarmset.Unknown
        else Alarmset.False
  in
  if tp.positive then truth else Abstract_interp.inv_truth truth

let taint_evaluate_predicate cvalue_env state (p : Cil_types.predicate) =
  let rec evaluate (p : Cil_types.predicate) : Alarmset.status =
    match p.Cil_types.pred_content with
    | Cil_types.Ptrue -> Alarmset.True
    | Cil_types.Pfalse -> Alarmset.False
    | Cil_types.Pand (p1, p2) ->
      (match evaluate p1, evaluate p2 with
       | Alarmset.True, Alarmset.True -> Alarmset.True
       | Alarmset.False, _ | _, Alarmset.False -> Alarmset.False
       | _ -> Alarmset.Unknown)
    | Cil_types.Por (p1, p2) ->
      (match evaluate p1, evaluate p2 with
       | Alarmset.True, _ | _, Alarmset.True -> Alarmset.True
       | Alarmset.False, Alarmset.False -> Alarmset.False
       | _ -> Alarmset.Unknown)
    | Cil_types.Pnot p -> Abstract_interp.inv_truth (evaluate p)
    | _ ->
      match find_tainted_predicate p with
      | Some tp -> evaluate_taint_predicate cvalue_env state tp
      | None -> Alarmset.Unknown
  in
  evaluate p

let interpret_taint_extension cvalue_env state terms =
  let taint_term state term =
    match eval_tlval_zone cvalue_env term with
    | None ->
      Self.warning ~wkey ~current:true ~once:true
        "Cannot evaluate term %a in taint annotation; ignoring." Printer.pp_term term;
      state
    | Some (under_mz, over_mz) ->
      if not (Memory_zone.equal under_mz over_mz) then
        Self.warning ~wkey ~current:true ~once:true
          "Cannot precisely evaluate term %a in taint annotation; over-approximating."
          Printer.pp_term term;
      (* Engine drop-in overlay (#34): Mem_exec must know the bases written. *)
      Eva__Engine_taint_hooks.record_logic_written (Memory_zone.get_bases over_mz);
      let ns = List.map ns_of_string (term_taint_namespaces term) in
      C.api_mt_acsl_taint ns C.ATDirect (over over_mz) state
  in
  List.fold_left taint_term state terms

(* Indirect zone of an assigned term (#45 LHS index/pointer): the locations
   read to compute its address, evaluated by Eva's logic evaluator on the
   cvalue pre-state. Evaluation failure: top. *)
let lhs_indirect_zone cvalue_pre (it : Cil_types.identified_term) : C.zone =
  let term = it.Cil_types.it_content in
  if Logic_utils.is_result term then C.api_z_bottom
  else
    try
      let env = Eval_terms.env_assigns ~pre:cvalue_pre in
      let deps = Eval_terms.tlval_deps env term in
      over
        (Cil_datatype.Logic_label.Map.fold
           (fun _ z acc -> Memory_zone.join z acc) deps Memory_zone.bottom)
    with Eval_terms.LogicEvalError _ -> C.api_z_top

let interpret_taint_logic
    (module Abstract : Eva__Abstractions.S) : (module Eva__Abstractions.S) =
  match Abstract.Dom.get Eva__Cvalue_domain.State.key, Abstract.Dom.get Domain.key with
  | None, _ | _, None -> (module Abstract)
  | Some get_cvalue_state, Some get_taint_state ->
    let module Dom = struct
      include Abstract.Dom

      let get_states env state =
        let taint = get_taint_state state in
        let get_cvalue state = fst (get_cvalue_state state) in
        let states label = get_cvalue (env.Abstract_domain.states label) in
        let cvalue_env = { env with Abstract_domain.states } in
        Eval_terms.make_env cvalue_env (get_cvalue state), taint

      let evaluate_predicate env state predicate =
        match Abstract.Dom.evaluate_predicate env state predicate with
        | Alarmset.Unknown ->
          let cvalue_env, taint = get_states env state in
          taint_evaluate_predicate cvalue_env taint predicate
        | x -> x

      let reduce_by_predicate env state predicate positive =
        match Abstract.Dom.reduce_by_predicate env state predicate positive with
        | `Bottom -> `Bottom
        | `Value state ->
          let cvalue_env, taint = get_states env state in
          let taint = taint_reduce_by_predicate cvalue_env taint predicate positive in
          `Value (Abstract.Dom.set Domain.key taint state)

      let interpret_acsl_extension (extension : Cil_types.acsl_extension) env state =
        let state = Abstract.Dom.interpret_acsl_extension extension env state in
        if String.equal extension.Cil_types.ext_name "taint"
        || String.equal extension.Cil_types.ext_name "taints"
        then
          match extension.Cil_types.ext_kind with
          | Cil_types.Ext_terms terms ->
            let cvalue_env, taint = get_states env state in
            let taint = interpret_taint_extension cvalue_env taint terms in
            Abstract.Dom.set Domain.key taint state
          | _ ->
            Self.warning ~wkey ~current:true ~once:true
              "Invalid taint annotation %a; ignoring." Printer.pp_extended extension;
            state
        else state

      let logic_assign assign location state =
        (match assign with
         | Some (Eval.Assigns (term, _), pre) ->
           let cvalue_pre = fst (get_cvalue_state pre) in
           pending_lhs_indirect := Some (lhs_indirect_zone cvalue_pre term)
         | _ -> pending_lhs_indirect := None);
        Fun.protect
          ~finally:(fun () -> pending_lhs_indirect := None)
          (fun () -> Abstract.Dom.logic_assign assign location state)
    end
    in
    (module struct
      module Ctx = Abstract.Ctx
      module Val = Abstract.Val
      module Loc = Abstract.Loc
      module Dom = Dom
    end)

let () = Eva__Abstractions.Hooks.register interpret_taint_logic
