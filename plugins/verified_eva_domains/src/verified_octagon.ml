(* verified-octagon: an Eva abstract domain whose relational diamond/octagon
   state, lattice (join, widen, narrow, inclusion), transitive saturation,
   invalidation (forget_var, kill_zones), forward arithmetic/comparison
   evaluation (including Ne), backward assumption/reduction, and assignment
   transfers are the extracted Octagons_core
   (../../../octagons-verified/rocq/extracted/).

   This file is unverified glue. It mirrors the Frama-C plumbing of the native
   octagon domain (Frama-C 35.0~~dev, plugins/eva/src/domains/octagons.ml,
   LGPL-2.1, CEA): expression rewriting into +/- (X +/- Y - c), overflow/cast
   guards, bit-level memory dependency tracking, and Eva domain registration.
   It fixes all three catalogued upstream octagons.ml defects:
     1. bug_octagon_self_indirect_sub_delta: checks data/indirect intersection
        before api_oct_assign_self_shift (forgetting via api_oct_assign_unknown).
     2. bug_octagon_minuspp_unscaled: scales MinusPP element differences by
        bytesSizeOf(direct_pointed e1.typ) before recording byte-offset octagons.
     3. bug_octagon_eval_ne_missing: evaluates Ne comparisons through the
        verified core (api_oct_eval_cmp / api_ov_narrow).
   See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Octagons_core_rocq
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Parameters = Eva__Parameters
module Self = Eva__Self
module PreciseDepsOf = Eva__Eva_ast_deps.PreciseDepsOf

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"
let saturate_octagons = true
let infer_intervals = true
let intraprocedural () = not (Parameters.OctagonCall.get ())

(* ------------------------------------------------------------------------ *)
(* Variables: deterministic bijective interning into C.var_id (Z.t)         *)
(* ------------------------------------------------------------------------ *)

type ovar =
  | OVar of Cil_types.varinfo
  | OInt of Cil_types.varinfo
  | OStartOf of Cil_types.varinfo
  | OLval of Eva_ast.lval

let lval_id_tbl : int Eva_ast.Lval.Hashtbl.t = Eva_ast.Lval.Hashtbl.create 257
let lval_counter = ref 0
let var_rev : (int, ovar) Hashtbl.t = Hashtbl.create 257

let vid_int (v : ovar) : int =
  let id =
    match v with
    | OVar vi -> 4 * vi.Cil_types.vid
    | OInt vi -> 4 * vi.Cil_types.vid + 1
    | OStartOf vi -> 4 * vi.Cil_types.vid + 2
    | OLval lv ->
      (match Eva_ast.Lval.Hashtbl.find_opt lval_id_tbl lv with
       | Some k -> 4 * k + 3
       | None ->
         incr lval_counter;
         Eva_ast.Lval.Hashtbl.replace lval_id_tbl lv !lval_counter;
         4 * !lval_counter + 3)
  in
  if not (Hashtbl.mem var_rev id) then Hashtbl.replace var_rev id v;
  id

let vid (v : ovar) : C.var_id = Z.of_int (vid_int v)

let var_of_vid (z : C.var_id) : ovar option =
  if Z.fits_int z then Hashtbl.find_opt var_rev (Z.to_int z) else None

let make_lval_var (lv : Eva_ast.lval) : ovar =
  match lv.Eva_ast.node with
  | Eva_ast.Var vi, Eva_ast.NoOffset -> OVar vi
  | _ -> OLval lv

let typ_kind_opt (t : Cil_types.typ) : C.var_kind option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt _ | Cil_types.TEnum _ | Cil_types.TPtr _ -> Some C.VKInt
  | Cil_types.TFloat _ -> Some C.VKFloat
  | _ -> None

let typ_kind (t : Cil_types.typ) : C.var_kind =
  match typ_kind_opt t with
  | Some k -> k
  | None -> C.VKInt

let var_kind (v : ovar) : C.var_kind =
  match v with
  | OVar vi -> typ_kind vi.Cil_types.vtype
  | OInt _ | OStartOf _ -> C.VKInt
  | OLval lv -> typ_kind lv.Eva_ast.typ

let var_lval (v : ovar) : Eva_ast.lval option =
  match v with
  | OVar vi -> Some (Eva_ast.Build.var vi)
  | OLval lv -> Some lv
  | OInt _ | OStartOf _ -> None

let pp_ovar fmt = function
  | OVar vi | OStartOf vi -> Printer.pp_varinfo fmt vi
  | OInt vi -> Format.fprintf fmt "(integer)%a" Printer.pp_varinfo vi
  | OLval lv -> Eva_ast.Lval.pretty fmt lv

let pp_vid fmt (z : C.var_id) =
  match var_of_vid z with
  | Some v -> pp_ovar fmt v
  | None -> Format.fprintf fmt "#v%s" (Z.to_string z)

(* ------------------------------------------------------------------------ *)
(* Base-id interning for C.zone_id (used in core os_deps)                   *)
(* ------------------------------------------------------------------------ *)

let zid (b : Base.t) : C.zone_id = Dropin_glue.zid b

let zone_ids_of_mzone (z : Memory_zone.t) : C.zone_id list =
  try
    Memory_zone.fold_bases (fun b acc -> zid b :: acc) z []
  with Abstract_interp.Error_Top -> []

(* ------------------------------------------------------------------------ *)
(* Value conversions: Ival.t <-> C.oct_val                                  *)
(* ------------------------------------------------------------------------ *)

let oct_val_of_ival (kind : C.var_kind) (iv : Ival.t) : C.oct_val option =
  if Ival.is_bottom iv then None
  else
    match kind with
    | C.VKInt ->
      if Ival.is_float iv && not (Ival.is_zero iv) then Some (C.api_ov_top C.VKInt)
      else
        (try
           let mn, mx, r, m = Ival.min_max_r_mod iv in
           match mn, mx with
           | Some a, Some b when Z.equal a b -> Some (C.api_ov_singleton_int a)
           | _ ->
             if Z.sign m <= 0 then
               Some (C.api_ov_range_int mn mx)
             else
               (match C.make_or_bottom mn mx r m with
                | C.Value t -> Some (C.OVInt t)
                | C.Bottom -> None)
         with _ -> Some (C.api_ov_top C.VKInt))
    | C.VKFloat ->
      (try
         let fv = Ival.project_float iv in
         match Fval.min_and_max fv with
         | None, _ -> Some (C.OVFloat C.FNaN)
         | Some (lo, hi), nan ->
           Some (C.OVFloat (C.FItv (Fval.F.to_float lo, Fval.F.to_float hi, nan)))
       with _ -> Some (C.api_ov_top C.VKFloat))

let ival_of_oct_val (ov : C.oct_val) : Ival.t =
  match ov with
  | C.OVInt t ->
    (try
       Ival.inject_interval ~min:t.C.min ~max:t.C.max ~rem:t.C.rem ~modu:t.C.modu
     with _ ->
       Ival.inject_range t.C.min t.C.max)
  | C.OVFloat C.FNaN -> Ival.inject_float Fval.nan
  | C.OVFloat (C.FItv (lo, hi, nan)) ->
    (try
       Ival.inject_float
         (Fval.inject ~nan Fval.Double (Fval.F.of_float lo) (Fval.F.of_float hi))
     with _ -> Ival.top)

let ov_zero (kind : C.var_kind) : C.oct_val =
  match kind with
  | C.VKInt -> C.api_ov_singleton_int Z.zero
  | C.VKFloat -> C.api_ov_singleton_float 0.0

let ov_mul_int (scale : Z.t) (ov : C.oct_val) : C.oct_val =
  match ov with
  | C.OVInt t ->
    let iv = ival_of_oct_val (C.OVInt t) in
    let scaled = Ival.scale scale iv in
    (match oct_val_of_ival C.VKInt scaled with
     | Some s -> s
     | None -> C.api_ov_top C.VKInt)
  | C.OVFloat _ -> C.api_ov_top C.VKFloat

(* ------------------------------------------------------------------------ *)
(* Bit-level variable dependencies (sorted list of (var_id, Deps.t))        *)
(* ------------------------------------------------------------------------ *)

type vdep_entry = C.var_id * Deps.t

let deps_of_ovar ~eval_loc (v : ovar) : Deps.t =
  match v with
  | OVar vi | OInt vi ->
    { Deps.data = Locations.zone_of_varinfo vi; indirect = Memory_zone.bottom }
  | OStartOf _ ->
    { Deps.data = Memory_zone.bottom; indirect = Memory_zone.bottom }
  | OLval lv ->
    PreciseDepsOf.deps_of_lval eval_loc Locations.Read lv

let rec vdeps_find (k : C.var_id) (l : vdep_entry list) : Deps.t option =
  match l with
  | [] -> None
  | (k', d) :: tl ->
    let c = Z.compare k k' in
    if c = 0 then Some d
    else if c < 0 then None
    else vdeps_find k tl

let rec vdeps_add (k : C.var_id) (d : Deps.t) (l : vdep_entry list) : vdep_entry list =
  match l with
  | [] -> [ (k, d) ]
  | ((k', d') as hd) :: tl ->
    let c = Z.compare k k' in
    if c = 0 then (k, Deps.join d d') :: tl
    else if c < 0 then (k, d) :: l
    else hd :: vdeps_add k d tl

let rec vdeps_remove (k : C.var_id) (l : vdep_entry list) : vdep_entry list =
  match l with
  | [] -> []
  | ((k', _) as hd) :: tl ->
    let c = Z.compare k k' in
    if c = 0 then tl
    else if c < 0 then l
    else hd :: vdeps_remove k tl

(* Collect the sorted set of variable ids referenced by core.os_itvs / os_rels. *)
let active_vars_in_core (core : C.oct_state) : C.var_id list =
  let rec merge a b =
    match a, b with
    | [], x | x, [] -> x
    | x :: xs, y :: ys ->
      let c = Z.compare x y in
      if c = 0 then x :: merge xs ys
      else if c < 0 then x :: merge xs b
      else y :: merge a ys
  in
  let itv_vs = List.map (fun (e : C.itv_entry) -> e.C.ie_var) core.C.os_itvs in
  let rel_vs = List.map (fun (e : C.rel_entry) -> e.C.re_var) core.C.os_rels in
  merge itv_vs rel_vs

let rec vdeps_restrict (keep : C.var_id list) (l : vdep_entry list) : vdep_entry list =
  match keep, l with
  | [], _ | _, [] -> []
  | k :: ks, ((k', _) as hd) :: tl ->
    let c = Z.compare k k' in
    if c = 0 then hd :: vdeps_restrict ks tl
    else if c < 0 then vdeps_restrict ks l
    else vdeps_restrict keep tl

let rec vdeps_union (a : vdep_entry list) (b : vdep_entry list) : vdep_entry list =
  match a, b with
  | [], x | x, [] -> x
  | ((k1, d1) as h1) :: t1, ((k2, d2) as h2) :: t2 ->
    let c = Z.compare k1 k2 in
    if c = 0 then (k1, Deps.join d1 d2) :: vdeps_union t1 t2
    else if c < 0 then h1 :: vdeps_union t1 b
    else h2 :: vdeps_union a t2

(* Map-lattice inclusion: every variable tracked in s2 must be tracked in s1
   with included (smaller or equal) dependency zones. *)
let rec vdeps_is_included (d1 : vdep_entry list) (d2 : vdep_entry list) : bool =
  match d1, d2 with
  | _, [] -> true
  | [], _ :: _ -> false
  | (k1, v1) :: t1, (k2, v2) :: t2 ->
    let c = Z.compare k1 k2 in
    if c = 0 then Deps.is_included v1 v2 && vdeps_is_included t1 t2
    else if c < 0 then vdeps_is_included t1 d2
    else false

let deps_intersects_zone (d : Deps.t) (zone : Memory_zone.t) : bool =
  Memory_zone.intersects d.Deps.data zone
  || Memory_zone.intersects d.Deps.indirect zone

let deps_all_zone (d : Deps.t) : Memory_zone.t =
  Memory_zone.join d.Deps.data d.Deps.indirect

(* ------------------------------------------------------------------------ *)
(* Adapter state & explicit structural Datatype                             *)
(* ------------------------------------------------------------------------ *)

type ostate = {
  core : C.oct_state;
  modified : Memory_zone.t;
  vdeps : vdep_entry list;
}

let cmp_z_opt a b =
  match a, b with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> Z.compare x y

let cmp_itv (a : C.itv) (b : C.itv) =
  let c = cmp_z_opt a.C.min b.C.min in
  if c <> 0 then c
  else
    let c = cmp_z_opt a.C.max b.C.max in
    if c <> 0 then c
    else
      let c = Z.compare a.C.rem b.C.rem in
      if c <> 0 then c else Z.compare a.C.modu b.C.modu

let cmp_fval (a : C.fval) (b : C.fval) =
  match a, b with
  | C.FNaN, C.FNaN -> 0
  | C.FNaN, C.FItv _ -> -1
  | C.FItv _, C.FNaN -> 1
  | C.FItv (l1, h1, n1), C.FItv (l2, h2, n2) ->
    let c = Int64.compare (Int64.bits_of_float l1) (Int64.bits_of_float l2) in
    if c <> 0 then c
    else
      let c = Int64.compare (Int64.bits_of_float h1) (Int64.bits_of_float h2) in
      if c <> 0 then c else Bool.compare n1 n2

let cmp_oct_val a b =
  match a, b with
  | C.OVInt x, C.OVInt y -> cmp_itv x y
  | C.OVInt _, C.OVFloat _ -> -1
  | C.OVFloat _, C.OVInt _ -> 1
  | C.OVFloat x, C.OVFloat y -> cmp_fval x y

let cmp_diamond (a : C.diamond) (b : C.diamond) =
  let c = cmp_oct_val a.C.d_add b.C.d_add in
  if c <> 0 then c else cmp_oct_val a.C.d_sub b.C.d_sub

let cmp_pair (a : C.var_pair) (b : C.var_pair) =
  let c = Z.compare a.C.vp_fst b.C.vp_fst in
  if c <> 0 then c else Z.compare a.C.vp_snd b.C.vp_snd

let rec cmp_list cmp a b =
  match a, b with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: xs, y :: ys ->
    let c = cmp x y in
    if c <> 0 then c else cmp_list cmp xs ys

let cmp_oct_entry (a : C.oct_entry) (b : C.oct_entry) =
  let c = cmp_pair a.C.oe_pair b.C.oe_pair in
  if c <> 0 then c else cmp_diamond a.C.oe_diamond b.C.oe_diamond

let cmp_itv_entry (a : C.itv_entry) (b : C.itv_entry) =
  let c = Z.compare a.C.ie_var b.C.ie_var in
  if c <> 0 then c else cmp_oct_val a.C.ie_val b.C.ie_val

let cmp_vdep (k1, d1) (k2, d2) =
  let c = Z.compare k1 k2 in
  if c <> 0 then c else Deps.compare d1 d2

let cmp_ostate (a : ostate) (b : ostate) =
  let c = cmp_list cmp_oct_entry a.core.C.os_octs b.core.C.os_octs in
  if c <> 0 then c
  else
    let c = cmp_list cmp_itv_entry a.core.C.os_itvs b.core.C.os_itvs in
    if c <> 0 then c
    else
      let c = Memory_zone.compare a.modified b.modified in
      if c <> 0 then c else cmp_list cmp_vdep a.vdeps b.vdeps

let hash_z_opt = function None -> 0 | Some z -> 31 + Z.hash z

let hash_itv (i : C.itv) =
  Hashtbl.hash (hash_z_opt i.C.min, hash_z_opt i.C.max, Z.hash i.C.rem, Z.hash i.C.modu)

let hash_oct_val = function
  | C.OVInt i -> Hashtbl.hash (1, hash_itv i)
  | C.OVFloat C.FNaN -> 2
  | C.OVFloat (C.FItv (lo, hi, n)) ->
    Hashtbl.hash (3, Int64.bits_of_float lo, Int64.bits_of_float hi, n)

let hash_ostate (s : ostate) =
  let h_oct =
    List.fold_left
      (fun acc (e : C.oct_entry) ->
         Hashtbl.hash
           (acc, Z.hash e.C.oe_pair.C.vp_fst, Z.hash e.C.oe_pair.C.vp_snd,
            hash_oct_val e.C.oe_diamond.C.d_add, hash_oct_val e.C.oe_diamond.C.d_sub))
      11 s.core.C.os_octs
  in
  let h_itv =
    List.fold_left
      (fun acc (e : C.itv_entry) ->
         Hashtbl.hash (acc, Z.hash e.C.ie_var, hash_oct_val e.C.ie_val))
      23 s.core.C.os_itvs
  in
  let h_dep =
    List.fold_left
      (fun acc (k, d) -> Hashtbl.hash (acc, Z.hash k, Deps.hash d))
      37 s.vdeps
  in
  Hashtbl.hash (h_oct, h_itv, Memory_zone.hash s.modified, h_dep)

let pp_ostate fmt (s : ostate) =
  if s.core.C.os_octs = [] then Format.pp_print_string fmt "TOP"
  else
    Format.fprintf fmt "@[<v>{@[<v>%a@]}@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_cut
         (fun f (e : C.oct_entry) ->
            let x = e.C.oe_pair.C.vp_fst and y = e.C.oe_pair.C.vp_snd in
            let d = e.C.oe_diamond in
            if not (C.api_ov_is_top d.C.d_add) then
              Format.fprintf f "%a + %a in %a"
                pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_add);
            if not (C.api_ov_is_top d.C.d_add) && not (C.api_ov_is_top d.C.d_sub) then
              Format.fprintf f "@;";
            if not (C.api_ov_is_top d.C.d_sub) then
              Format.fprintf f "%a - %a in %a"
                pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_sub)))
      s.core.C.os_octs

(* Matches native Diamond.widen -> Ival.widen without extra hints. *)
let default_widen_hints : Z.t list = []

(* ------------------------------------------------------------------------ *)
(* State operations built on Octagons_core                                  *)
(* ------------------------------------------------------------------------ *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = ostate
      let name = "Verified_octagon.State"
      let reprs = [ { core = C.api_oct_top; modified = Memory_zone.top; vdeps = [] } ]
      let compare = cmp_ostate
      let equal a b = cmp_ostate a b = 0
      let hash = hash_ostate
      let pretty = pp_ostate
      let mem_project = Datatype.never_any_project
      let copy x = x
    end)

  let name = "verified-octagon"

  let top = { core = C.api_oct_top; modified = Memory_zone.top; vdeps = [] }

  let empty () = { core = C.api_oct_top; modified = Memory_zone.bottom; vdeps = [] }

  let is_included s1 s2 =
    (fast_path && s1 == s2)
    || (C.api_oct_is_included s1.core s2.core
        && Memory_zone.is_included s1.modified s2.modified
        && vdeps_is_included s1.vdeps s2.vdeps)

  let join s1 s2 =
    if fast_path && s1 == s2 then s1
    else
      let core = C.api_oct_join infer_intervals s1.core s2.core in
      let modified = Memory_zone.join s1.modified s2.modified in
      let keep = active_vars_in_core core in
      let vdeps = vdeps_restrict keep (vdeps_union s1.vdeps s2.vdeps) in
      { core; modified; vdeps }

  let widen _kf _stmt s1 s2 =
    let core = C.api_oct_widen infer_intervals default_widen_hints s1.core s2.core in
    let modified = Memory_zone.join s1.modified s2.modified in
    let keep = active_vars_in_core core in
    let vdeps = vdeps_restrict keep (vdeps_union s1.vdeps s2.vdeps) in
    { core; modified; vdeps }

  let narrow s1 s2 =
    match C.api_oct_narrow s1.core s2.core with
    | C.OBot -> `Bottom
    | C.OVal core ->
      let modified = Memory_zone.narrow s1.modified s2.modified in
      let keep = active_vars_in_core core in
      let vdeps = vdeps_restrict keep (vdeps_union s1.vdeps s2.vdeps) in
      `Value { core; modified; vdeps }

  let remove_var (v : C.var_id) (s : ostate) : ostate =
    let core = C.api_oct_forget_var v s.core in
    let vdeps = vdeps_remove v s.vdeps in
    { s with core; vdeps }

  let register_var_deps (eval_deps : ovar -> Deps.t) (v : ovar) (s : ostate) : ostate =
    let k = vid v in
    let d = eval_deps v in
    let zids = zone_ids_of_mzone (deps_all_zone d) in
    let core = C.api_oct_set_deps k zids s.core in
    let vdeps = vdeps_add k d s.vdeps in
    { s with core; vdeps }

  let set_interval (eval_deps : ovar -> Deps.t) (v : ovar) (ov : C.oct_val) (s : ostate) : ostate =
    if not infer_intervals || C.api_ov_is_top ov then s
    else
      let s = register_var_deps eval_deps v s in
      let core = C.api_oct_set_interval (vid v) ov s.core in
      { s with core }

  let is_redundant (core : C.oct_state) (x : C.var_id) (y : C.var_id) (op : C.operation) (v : C.oct_val) : bool =
    if not infer_intervals then false
    else
      match C.api_itv_find x core, C.api_itv_find y core with
      | Some ix, Some iy -> C.api_ov_is_included (C.api_ov_apply op ix iy) v
      | _ -> false

  let add_relation
      (eval_deps : (ovar -> Deps.t) option)
      (x : ovar) (y : ovar) (op : C.operation) (v : C.oct_val) (s : ostate)
    : ostate Lattice_bounds.or_bottom =
    let vx = vid x and vy = vid y in
    if Z.equal vx vy || C.api_ov_is_top v || is_redundant s.core vx vy op v then
      `Value s
    else
      let s =
        match eval_deps with
        | None -> s
        | Some f -> register_var_deps f y (register_var_deps f x s)
      in
      match C.api_oct_add saturate_octagons vx vy op v s.core with
      | C.OBot -> `Bottom
      | C.OVal core -> `Value { s with core }
end

(* ------------------------------------------------------------------------ *)
(* Expression rewriting into +/- (X +/- Y - coeff)                          *)
(* ------------------------------------------------------------------------ *)

type evaluator = Eva_ast.exp -> Cvalue.V.t Lattice_bounds.or_top
type environment = Eva_ast.exp -> (ovar * C.oct_val) option

type var_coeff = {
  vc_var : ovar;
  vc_sign : bool;
  vc_coeff : C.oct_val;
}

type rewritten_oct = {
  ro_sign : bool;
  ro_x : ovar;
  ro_y : ovar;
  ro_op : C.operation;
  ro_val : C.oct_val;
}

let overflow_alarm (range : Eval_typ.integer_range) =
  if range.Eval_typ.i_signed then Kernel.SignedOverflow.get ()
  else Kernel.UnsignedOverflow.get ()

let downcast_alarm (range : Eval_typ.integer_range) =
  if range.Eval_typ.i_signed then Kernel.SignedDowncast.get ()
  else Kernel.UnsignedDowncast.get ()

let range_oct_val (range : Eval_typ.integer_range) : C.oct_val =
  let lo = Eval_typ.range_lower_bound range in
  let hi = Eval_typ.range_upper_bound range in
  C.api_ov_range_int (Some lo) (Some hi)

let may_overflow ?(cast = false) (typ : Cil_types.typ) (ov : C.oct_val) : bool =
  match Eval_typ.classify_as_scalar typ with
  | None -> true
  | Some (Eval_typ.TSFloat _) -> false
  | Some (Eval_typ.TSInt range | Eval_typ.TSPtr range) ->
    let alarm = if cast then downcast_alarm range else overflow_alarm range in
    not (alarm || C.api_ov_is_included ov (range_oct_val range))

let project_oct_val (kind : C.var_kind) (x : Cvalue.V.t Lattice_bounds.or_top) : C.oct_val option =
  match x with
  | `Top -> None
  | `Value cv ->
    (try oct_val_of_ival kind (Cvalue.V.project_ival cv)
     with Cvalue.V.Not_based_on_null -> None)

let neg_vc (vc : var_coeff) : var_coeff =
  { vc with vc_sign = not vc.vc_sign; vc_coeff = C.api_ov_neg vc.vc_coeff }

let op_of_binop (op : Eva_ast.binop) : C.operation option =
  match op with
  | Eva_ast.PlusA | Eva_ast.PlusPI -> Some C.OpAdd
  | Eva_ast.MinusA | Eva_ast.MinusPI | Eva_ast.MinusPP -> Some C.OpSub
  | _ -> None

let apply_binop f (eval : evaluator) (typ : Cil_types.typ)
    (e1 : Eva_ast.exp) (op : C.operation) (e2 : Eva_ast.exp) =
  let kind = typ_kind e1.Eva_ast.typ in
  let v1 = eval e1 in
  let v2 = eval e2 in
  if Ast_types.C.is_ptr typ then f kind v1 v2
  else
    match project_oct_val kind v1, project_oct_val kind v2 with
    | Some ov1, Some ov2 ->
      let res = C.api_ov_apply op ov1 ov2 in
      if may_overflow typ res then [] else f kind v1 v2
    | _ -> []

let rec rewrite (eval : evaluator) (env : environment) (expr : Eva_ast.exp) : var_coeff list =
  match env expr with
  | Some (var, ov) -> [ { vc_var = var; vc_sign = true; vc_coeff = C.api_ov_neg ov } ]
  | None ->
    (match expr.Eva_ast.node with
     | Eva_ast.UnOp (Eva_ast.Neg, e, typ) ->
       let kind = typ_kind e.Eva_ast.typ in
       (match project_oct_val kind (eval e) with
        | Some ov ->
          if may_overflow typ (C.api_ov_neg ov) then []
          else List.map neg_vc (rewrite eval env e)
        | None -> [])
     | Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA | Eva_ast.PlusPI | Eva_ast.MinusPI as binop), e1, e2, typ) ->
       (match op_of_binop binop with
        | None -> []
        | Some op ->
          let rewrite_binop kind v1 v2 =
            let left_lin =
              match project_oct_val kind v2 with
              | None -> []
              | Some ov2 ->
                let ov2_opt =
                  if Ast_types.C.is_ptr typ then
                    try
                      let sc = Cil.bytesSizeOf (Ast_types.C.direct_pointed typ) in
                      Some (ov_mul_int (Z.of_int sc) ov2)
                    with Cil.SizeOfError _ -> None
                  else Some ov2
                in
                (match ov2_opt with
                 | None -> []
                 | Some ov2' ->
                   let inv_op = match op with C.OpAdd -> C.api_ov_sub | C.OpSub -> C.api_ov_add in
                   List.map
                     (fun vc -> { vc with vc_coeff = inv_op vc.vc_coeff ov2' })
                     (rewrite eval env e1))
            in
            let right_lin =
              (* Issue #10 (octagons.ml:375-382): for PlusPI/MinusPI, e2 is
                 scaled by sizeof(pointed typ), so linearizing e2 with unit
                 coefficient records the unsound byte equation p - i == 0. *)
              if Ast_types.C.is_ptr typ then []
              else
                match project_oct_val kind v1 with
                | None -> []
                | Some ov1 ->
                  List.map
                    (fun vc ->
                       let vc = match op with C.OpSub -> neg_vc vc | C.OpAdd -> vc in
                       { vc with vc_coeff = C.api_ov_sub vc.vc_coeff ov1 })
                    (rewrite eval env e2)
            in
            left_lin @ right_lin
          in
          apply_binop rewrite_binop eval typ e1 op e2)
     | Eva_ast.CastE (typ, e) ->
       if Ast_types.C.is_integral typ && Ast_types.C.is_integral e.Eva_ast.typ then
         (match project_oct_val C.VKInt (eval e) with
          | Some ov -> if may_overflow ~cast:true typ ov then [] else rewrite eval env e
          | None -> [])
       else if Ast_types.C.is_ptr typ && Ast_types.C.is_ptr e.Eva_ast.typ then
         rewrite eval env e
       else []
     | _ -> [])

let rewrite_binop (eval : evaluator) (env : environment)
    (e1 : Eva_ast.exp) (op : C.operation) (e2 : Eva_ast.exp) : rewritten_oct list =
  let vars1 = rewrite eval env e1 in
  let vars2 = rewrite eval env e2 in
  let vars2 = match op with C.OpSub -> List.map neg_vc vars2 | C.OpAdd -> vars2 in
  List.fold_left
    (fun acc v1 ->
       List.fold_left
         (fun acc v2 ->
            let id1 = vid v1.vc_var and id2 = vid v2.vc_var in
            if Z.equal id1 id2 then acc
            else
              let x, y, swap =
                if Z.lt id1 id2 then v1.vc_var, v2.vc_var, false
                else v2.vc_var, v1.vc_var, true
              in
              let ro_op = if v1.vc_sign = v2.vc_sign then C.OpAdd else C.OpSub in
              let ro_sign =
                match ro_op with
                | C.OpAdd -> v1.vc_sign
                | C.OpSub -> if swap then v2.vc_sign else v1.vc_sign
              in
              let sum = C.api_ov_add v1.vc_coeff v2.vc_coeff in
              let ro_val = if ro_sign then sum else C.api_ov_neg sum in
              { ro_sign; ro_x = x; ro_y = y; ro_op; ro_val } :: acc)
         acc vars2)
    [] vars1

let rel_op_of_binop (op : Eva_ast.binop) : C.oct_rel_op option =
  match op with
  | Eva_ast.Lt -> Some C.RLt
  | Eva_ast.Le -> Some C.RLe
  | Eva_ast.Gt -> Some C.RGt
  | Eva_ast.Ge -> Some C.RGe
  | Eva_ast.Eq -> Some C.REq
  | Eva_ast.Ne -> Some C.RNe
  | _ -> None

let comparison_range (op : C.oct_rel_op) : C.oct_val =
  match op with
  | C.RLt -> C.api_ov_range_int None (Some Z.minus_one)
  | C.RGt -> C.api_ov_range_int (Some Z.one) None
  | C.RLe -> C.api_ov_range_int None (Some Z.zero)
  | C.RGe -> C.api_ov_range_int (Some Z.zero) None
  | C.REq -> C.api_ov_singleton_int Z.zero
  | C.RNe -> C.api_ov_top C.VKInt

(* Rewrites [expr in ival] into relational constraints (x, y, op, val).
   Fixes bug_octagon_minuspp_unscaled: for MinusPP, scales element-count [ival]
   by bytesSizeOf(direct_pointed e1.typ) before creating byte-offset octagons. *)
let make_octagons (eval : evaluator) (env : environment)
    (expr : Eva_ast.exp) (ival : Ival.t) : (ovar * ovar * C.operation * C.oct_val) list =
  let from_binop e1 op e2 ov =
    let rewritings = rewrite_binop eval env e1 op e2 in
    List.map
      (fun r ->
         let ov' = if r.ro_sign then ov else C.api_ov_neg ov in
         let v = C.api_ov_add ov' r.ro_val in
         (r.ro_x, r.ro_y, r.ro_op, v))
      rewritings
  in
  match expr.Eva_ast.node with
  | Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA | Eva_ast.PlusPI | Eva_ast.MinusPI as binop), e1, e2, typ) ->
    (match op_of_binop binop with
     | None -> []
     | Some op ->
       let mk kind _ _ =
         match oct_val_of_ival kind ival with
         | Some ov -> from_binop e1 op e2 ov
         | None -> []
       in
       apply_binop mk eval typ e1 op e2)
  | Eva_ast.BinOp (Eva_ast.MinusPP, e1, e2, _typ) ->
    (* Issue: bug_octagon_minuspp_unscaled. Pointer variables in octagons track
       byte offsets; C pointer subtraction yields element differences, so we
       must multiply by sizeof(pointed e1). *)
    (try
       let elem_bytes = Cil.bytesSizeOf (Ast_types.C.direct_pointed e1.Eva_ast.typ) in
       let scaled_iv = Ival.scale (Z.of_int elem_bytes) ival in
       match oct_val_of_ival C.VKInt scaled_iv with
       | Some ov -> from_binop e1 C.OpSub e2 ov
       | None -> []
     with Cil.SizeOfError _ -> [])
  | Eva_ast.BinOp ((Eva_ast.Lt | Eva_ast.Gt | Eva_ast.Le | Eva_ast.Ge | Eva_ast.Eq | Eva_ast.Ne as binop), e1, e2, _typ) ->
    if not (Ast_types.C.is_integral_or_pointer e1.Eva_ast.typ)
    || (Ival.contains_zero ival && Ival.contains_non_zero ival)
    then []
    else
      let comp = if Ival.is_zero ival then Eva_ast.invert_relation binop else binop in
      (match rel_op_of_binop comp with
       | Some C.RNe -> []
       | Some rop -> from_binop e1 C.OpSub e2 (comparison_range rop)
       | None -> [])
  | _ -> []

let overflow_alarms (typ : Cil_types.typ) (expr : Eva_ast.exp) (ival : Ival.t) : Alarmset.t =
  match Eval_typ.classify_as_scalar typ with
  | Some (Eval_typ.TSInt range) ->
    let signed = range.Eval_typ.i_signed in
    let overflow = if signed then Alarms.Signed else Alarms.Unsigned in
    let max_bound = Eval_typ.range_upper_bound range in
    let min_bound = Eval_typ.range_lower_bound range in
    let ival_range = Ival.inject_range (Some min_bound) (Some max_bound) in
    let aux has_better bound bound_kind alarms =
      if Ival.is_bottom ival || has_better ival ival_range >= 0 then
        let cil_expr = Eva_ast.to_cil_exp expr in
        let alarm = Alarms.Overflow (overflow, cil_expr, bound, bound_kind) in
        Alarmset.set alarm Alarmset.True alarms
      else alarms
    in
    let alarms = aux Ival.has_greater_min_bound min_bound Alarms.Lower_bound Alarmset.all in
    aux Ival.has_smaller_max_bound max_bound Alarms.Upper_bound alarms
  | _ -> Alarmset.all

let evaluate_rewritten (core : C.oct_state) (r : rewritten_oct) : C.oct_val option =
  match C.api_make_pair (vid r.ro_x) (vid r.ro_y) with
  | None -> None
  | Some (pair, swap) ->
    (match C.api_oct_find pair core with
     | None -> None
     | Some d ->
       let d = C.api_diamond_swap swap d in
       let dv = match r.ro_op with C.OpAdd -> d.C.d_add | C.OpSub -> d.C.d_sub in
       if C.api_ov_is_top dv then None
       else Some (C.api_ov_sub dv r.ro_val))

let evaluate_through_octagons (eval : evaluator) (core : C.oct_state)
    (env : environment) (expr : Eva_ast.exp) : Ival.t * Alarmset.t =
  let eval_list kind octs =
    List.fold_left
      (fun acc r ->
         match acc with
         | C.OBot -> C.OBot
         | C.OVal cur ->
           (match evaluate_rewritten core r with
            | None -> C.OVal cur
            | Some ov ->
              let ov' = if r.ro_sign then ov else C.api_ov_neg ov in
              C.api_ov_narrow cur ov'))
      (C.OVal (C.api_ov_top kind)) octs
  in
  let default = Ival.top, Alarmset.all in
  match expr.Eva_ast.node with
  | Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA as binop), e1, e2, typ) ->
    let op = match binop with Eva_ast.PlusA -> C.OpAdd | _ -> C.OpSub in
    let kind = typ_kind e1.Eva_ast.typ in
    let octs = rewrite_binop eval env e1 op e2 in
    (match eval_list kind octs with
     | C.OBot -> Ival.bottom, Alarmset.all
     | C.OVal ov ->
       if C.api_ov_is_top ov then default
       else
         let ov2 =
           match project_oct_val kind (eval e1), project_oct_val kind (eval e2) with
           | Some v1, Some v2 -> C.api_ov_apply op v1 v2
           | _ -> C.api_ov_top kind
         in
         (match C.api_ov_narrow ov ov2 with
          | C.OBot -> Ival.bottom, Alarmset.all
          | C.OVal narrowed ->
            if may_overflow typ narrowed then default
            else
              let iv = ival_of_oct_val narrowed in
              iv, overflow_alarms typ expr iv))
  | Eva_ast.BinOp ((Eva_ast.Lt | Eva_ast.Gt | Eva_ast.Le | Eva_ast.Ge | Eva_ast.Eq | Eva_ast.Ne as binop), e1, e2, _typ)
    when Ast_types.C.is_integral_or_pointer e1.Eva_ast.typ ->
    (* Fixes bug_octagon_eval_ne_missing: handles Ne in addition to Lt/Gt/Le/Ge/Eq. *)
    (match rel_op_of_binop binop with
     | None -> default
     | Some rop ->
       let kind = typ_kind e1.Eva_ast.typ in
       (* Fast direct check via core api_oct_eval_cmp when e1 and e2 are bare variables. *)
       let direct =
         match env e1, env e2 with
         | Some (v1, c1), Some (v2, c2)
           when C.api_ov_is_included c1 (ov_zero kind)
             && C.api_ov_is_included (ov_zero kind) c1
             && C.api_ov_is_included c2 (ov_zero kind)
             && C.api_ov_is_included (ov_zero kind) c2 ->
           (match C.api_oct_eval_cmp rop (vid v1) (vid v2) kind core with
            | C.OTrue -> Some Ival.one
            | C.OFalse -> Some Ival.zero
            | C.OUnknown -> None)
         | _ -> None
       in
       (match direct with
        | Some iv -> iv, Alarmset.all
        | None ->
          let octs = rewrite_binop eval env e1 C.OpSub e2 in
          (match eval_list kind octs with
           | C.OBot -> Ival.bottom, Alarmset.all
           | C.OVal diff ->
             if C.api_ov_is_top diff then default
             else
               (match rop with
                | C.RNe ->
                  let z0 = C.api_ov_singleton_int Z.zero in
                  if C.api_ov_is_included diff z0 then Ival.zero, Alarmset.all
                  else
                    (match C.api_ov_narrow diff z0 with
                     | C.OBot -> Ival.one, Alarmset.all
                     | C.OVal _ -> default)
                | _ ->
                  let range = comparison_range rop in
                  if C.api_ov_is_included diff range then Ival.one, Alarmset.all
                  else
                    (match C.api_ov_narrow diff range with
                     | C.OBot -> Ival.zero, Alarmset.all
                     | C.OVal _ -> default)))))
  | _ -> default

let rec offset_to_coeff (eval : evaluator) (base_type : Cil_types.typ)
    (offset : Eva_ast.offset) : C.oct_val option =
  match offset with
  | Eva_ast.NoOffset -> Some (C.api_ov_singleton_int Z.zero)
  | Eva_ast.Field (fi, sub) ->
    (match offset_to_coeff eval fi.Cil_types.ftype sub with
     | None -> None
     | Some sub_c ->
       (try
          let byte_off = Z.of_int (fst (Cil.fieldBitsOffset fi) / 8) in
          Some (C.api_ov_add (C.api_ov_singleton_int byte_off) sub_c)
        with Cil.SizeOfError _ -> None))
  | Eva_ast.Index (exp, sub) ->
    let elem_type = Ast_types.C.direct_array_element base_type in
    (match project_oct_val C.VKInt (eval exp), offset_to_coeff eval elem_type sub with
     | Some idx, Some sub_c ->
       (try
          let elem_sz = Cil.bytesSizeOf elem_type in
          Some (C.api_ov_add (ov_mul_int (Z.of_int elem_sz) idx) sub_c)
        with Cil.SizeOfError _ -> None)
     | _ -> None)

let mk_variable_builder (eval : evaluator) : environment =
  let is_singleton = function
    | `Top -> false
    | `Value v -> Cvalue.V.cardinal_zero_or_one v
  in
  fun (exp : Eva_ast.exp) ->
    match exp.Eva_ast.node with
    | Eva_ast.Lval lv
      when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ
        && not (is_singleton (eval exp)) ->
      Some (make_lval_var lv, C.api_ov_singleton_int Z.zero)
    | Eva_ast.CastE (typ, { Eva_ast.node = Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ }; _ })
      when Ast_types.C.is_integral typ
        && Ast_types.C.is_float vi.Cil_types.vtype
        && not (is_singleton (eval exp)) ->
      Some (OInt vi, C.api_ov_singleton_int Z.zero)
    | Eva_ast.StartOf { Eva_ast.node = Eva_ast.Var vi, offset; _ }
    | Eva_ast.AddrOf { Eva_ast.node = Eva_ast.Var vi, offset; _ } ->
      (match offset_to_coeff eval vi.Cil_types.vtype offset with
       | Some coeff -> Some (OStartOf vi, coeff)
       | None -> None)
    | _ -> None

(* ------------------------------------------------------------------------ *)
(* Eva Domain                                                               *)
(* ------------------------------------------------------------------------ *)

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type state = t
  type value = Cvalue.V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  let top_value = `Value (Cvalue.V.top, None), Alarmset.all

  let evaluator_from_oracle oracle (expr : Eva_ast.exp) =
    match fst (oracle expr) with
    | `Bottom -> `Top
    | `Value (Cvalue.V.Top _) -> `Top
    | `Value cv -> `Value cv

  let evaluator_from_valuation valuation =
    let eval_exp (expr : Eva_ast.exp) =
      match valuation.Abstract_domain.find expr with
      | `Top -> `Top
      | `Value record ->
        (match record.Eval.value.Eval.v with
         | `Bottom -> `Top
         | `Value (Cvalue.V.Top _) -> `Top
         | `Value cv -> `Value cv)
    in
    let eval_loc (lv : Eva_ast.lval) = valuation.Abstract_domain.find_loc_def lv in
    let eval_deps v = deps_of_ovar ~eval_loc v in
    eval_exp, eval_deps

  let extract_expr ~oracle _context state expr =
    let eval = evaluator_from_oracle oracle in
    let env = mk_variable_builder eval in
    let ival, alarms = evaluate_through_octagons eval state.core env expr in
    if Ival.equal ival Ival.top then top_value
    else if Ival.is_bottom ival then `Bottom, Alarmset.all
    else `Value (Cvalue.V.inject_ival ival, None), alarms

  let extract_lval ~oracle:_ _context _state _lval _loc = top_value

  let reduce_further state (expr : Eva_ast.exp) (value : Cvalue.V.t) =
    match expr.Eva_ast.node with
    | Eva_ast.Lval lv when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ ->
      (try
         let x_iv = Cvalue.V.project_ival value in
         let v = make_lval_var lv in
         let kind = var_kind v in
         match oct_val_of_ival kind x_iv with
         | None -> []
         | Some x_ov ->
           let related = C.api_oct_related_diamonds (vid v) state.core in
           List.fold_left
             (fun acc (y_id, (d : C.diamond)) ->
                match var_of_vid y_id with
                | None -> acc
                | Some y_var ->
                  (match var_lval y_var with
                   | None -> acc
                   | Some y_lv ->
                     let y1 =
                       if C.api_ov_is_top d.C.d_add then C.api_ov_top kind
                       else C.api_ov_sub d.C.d_add x_ov
                     in
                     let y2 =
                       if C.api_ov_is_top d.C.d_sub then C.api_ov_top kind
                       else C.api_ov_sub x_ov d.C.d_sub
                     in
                     (match C.api_ov_narrow y1 y2 with
                      | C.OBot ->
                        let y_expr = Eva_ast.Build.lval y_lv in
                        (y_expr, Cvalue.V.bottom) :: acc
                      | C.OVal y_ov ->
                        if C.api_ov_is_top y_ov then acc
                        else
                          let y_expr = Eva_ast.Build.lval y_lv in
                          (y_expr, Cvalue.V.inject_ival (ival_of_oct_val y_ov)) :: acc)))
             [] related
       with Cvalue.V.Not_based_on_null -> [])
    | _ -> []

  let kill (zone : Memory_zone.t) (state : ostate) : ostate =
    if Memory_zone.equal zone Memory_zone.top then State.top
    else
      let modified = Memory_zone.join state.modified zone in
      let to_remove =
        List.filter_map
          (fun (v, d) -> if deps_intersects_zone d zone then Some v else None)
          state.vdeps
      in
      let state = List.fold_left (fun s v -> State.remove_var v s) state to_remove in
      { state with modified }

  let kill_varinfos (vis : Cil_types.varinfo list) (state : ostate) : ostate =
    if vis = [] then state
    else
      let base_ids = List.map (fun vi -> zid (Base.of_varinfo vi)) vis in
      let zone =
        List.fold_left
          (fun acc vi -> Memory_zone.join acc (Locations.zone_of_varinfo vi))
          Memory_zone.bottom vis
      in
      let core = C.api_oct_kill_zones base_ids state.core in
      let to_remove =
        List.filter_map
          (fun (v, d) -> if deps_intersects_zone d zone then Some v else None)
          state.vdeps
      in
      let state = { state with core } in
      List.fold_left (fun s v -> State.remove_var v s) state to_remove

  let infer_octagons valuation (expr : Eva_ast.exp) (ival : Ival.t) (state : ostate)
    : ostate Lattice_bounds.or_bottom =
    let eval_exp, eval_deps = evaluator_from_valuation valuation in
    let env = mk_variable_builder eval_exp in
    let octs = make_octagons eval_exp env expr ival in
    List.fold_left
      (fun acc (x, y, op, v) ->
         match acc with
         | `Bottom -> `Bottom
         | `Value st -> State.add_relation (Some eval_deps) x y op v st)
      (`Value state) octs

  let infer_interval eval_deps (expr : Eva_ast.exp) (ival : Ival.t) (state : ostate) : ostate =
    if not infer_intervals then state
    else
      match expr.Eva_ast.node with
      | Eva_ast.Lval lv when Ast_types.C.is_integral lv.Eva_ast.typ ->
        let v = make_lval_var lv in
        (match oct_val_of_ival (var_kind v) ival with
         | Some ov -> State.set_interval eval_deps v ov state
         | None -> state)
      | _ -> state

  let update valuation state =
    let _eval_exp, eval_deps = evaluator_from_valuation valuation in
    let aux (expr : Eva_ast.exp) (record : _ Eval.record_val) acc =
      match acc with
      | `Bottom -> `Bottom
      | `Value st ->
        let value = record.Eval.value in
        match record.Eval.reductness, value.Eval.v, value.Eval.initialized, value.Eval.escaping with
        | (Eval.Created | Eval.Reduced), `Value cv, true, false ->
          (try
             let ival = Cvalue.V.project_ival cv in
             match infer_octagons valuation expr ival st with
             | `Bottom -> `Bottom
             | `Value st' -> `Value (infer_interval eval_deps expr ival st')
           with Cvalue.V.Not_based_on_null -> `Value st)
        | _ -> `Value st
    in
    valuation.Abstract_domain.fold aux (`Value state)

  let assume ~pos:_ _exp _bool = update

  let assign_interval eval_deps (v : ovar) (assigned : _ Eval.assigned) (state : ostate) : ostate =
    if not infer_intervals then state
    else
      match assigned with
      | Eval.Assign cv
      | Eval.Copy (_, { Eval.v = `Value cv; initialized = true; escaping = false }) ->
        (try
           let ival = Cvalue.V.project_ival cv in
           match oct_val_of_ival (var_kind v) ival with
           | Some ov -> State.set_interval eval_deps v ov state
           | None -> state
         with Cvalue.V.Not_based_on_null -> state)
      | _ -> state

  (* Assigns [lvalue] to [expr].
     Fixes bug_octagon_self_indirect_sub_delta: checks whether [lvalue]'s data
     and indirect zones intersect BEFORE calling api_oct_assign_self_shift or
     recording any interval/relation for [lvalue]. *)
  let assign_variable (lvalue : Eva_ast.lval) (expr : Eva_ast.exp)
      assigned valuation (state : ostate) : ostate Lattice_bounds.or_bottom =
    let eval_exp, eval_deps = evaluator_from_valuation valuation in
    let variable = make_lval_var lvalue in
    let v_id = vid variable in
    let lvalue_deps = eval_deps variable in
    let modified = Memory_zone.join state.modified lvalue_deps.Deps.data in
    let state = { state with modified } in
    (* Remove all other variables whose data or indirect zone intersects data. *)
    let other_vars =
      List.filter_map
        (fun (k, d) ->
           if not (Z.equal k v_id) && deps_intersects_zone d lvalue_deps.Deps.data
           then Some k
           else None)
        state.vdeps
    in
    let state = List.fold_left (fun s k -> State.remove_var k s) state other_vars in
    (* Issue: bug_octagon_self_indirect_sub_delta. If writing to lvalue modifies
       its own indirect addressing (e.g. a[a[0]] = a[a[0]] + 1), lvalue after the
       write may denote a different cell: soundly forget variable via
       api_oct_assign_unknown and skip self-shift / interval / new relations. *)
    if Memory_zone.intersects lvalue_deps.Deps.data lvalue_deps.Deps.indirect then
      let core = C.api_oct_assign_unknown v_id state.core in
      let vdeps = vdeps_remove v_id state.vdeps in
      `Value { state with core; vdeps }
    else
      let env = mk_variable_builder eval_exp in
      let vars = rewrite eval_exp env expr in
      let self_opt =
        List.find_opt (fun vc -> Z.equal (vid vc.vc_var) v_id) vars
      in
      let state =
        match self_opt with
        | Some vc when not (C.api_ov_is_top vc.vc_coeff) ->
          let inverse = not vc.vc_sign in
          let core = C.api_oct_assign_self_shift v_id inverse vc.vc_coeff state.core in
          { state with core }
        | _ ->
          let core = C.api_oct_assign_unknown v_id state.core in
          let vdeps = vdeps_remove v_id state.vdeps in
          { state with core; vdeps }
      in
      let state = assign_interval eval_deps variable assigned state in
      let left_expr = Eva_ast.Build.lval lvalue in
      let octs = rewrite_binop eval_exp env left_expr C.OpSub expr in
      let is_modified var =
        let d = eval_deps var in
        deps_intersects_zone d lvalue_deps.Deps.data
      in
      let is_safe r =
        let rx = vid r.ro_x and ry = vid r.ro_y in
        (Z.equal rx v_id && not (is_modified r.ro_y))
        || (Z.equal ry v_id && not (is_modified r.ro_x))
      in
      List.fold_left
        (fun acc r ->
           match acc with
           | `Bottom -> `Bottom
           | `Value st ->
             if is_safe r then State.add_relation (Some eval_deps) r.ro_x r.ro_y r.ro_op r.ro_val st
             else `Value st)
        (`Value state) octs

  let assign ~pos (left_value : _ Eval.left_value) expr assigned valuation state =
    if Eva__Position.is_local pos
    && Ast_types.C.is_integral_or_pointer left_value.Eval.lval.Eva_ast.typ
    && not (valuation.Abstract_domain.is_volatile (`Lval left_value.Eval.lval))
    && not (valuation.Abstract_domain.is_volatile (`Expr expr))
    then assign_variable left_value.Eval.lval expr assigned valuation state
    else
      let written_loc = Precise_locs.imprecise_location left_value.Eval.lloc in
      let written_zone = Locations.enumerate_valid_bits Locations.Write written_loc in
      `Value (kill written_zone state)

  let start_call ~pos:_ (call : _ Eval.call) recursion valuation state =
    if intraprocedural () then `Value (State.empty ())
    else
      let state = { state with modified = Memory_zone.bottom } in
      match recursion with
      | Some rec_info ->
        let vis = List.map fst rec_info.Eval.substitution @ rec_info.Eval.withdrawal in
        `Value (kill_varinfos vis state)
      | None ->
        List.fold_left
          (fun acc (arg : _ Eval.argument) ->
             match acc with
             | `Bottom -> `Bottom
             | `Value st ->
               let lval = Eva_ast.Build.var arg.Eval.formal in
               if Ast_types.C.is_integral_or_pointer arg.Eval.formal.Cil_types.vtype
               && not (valuation.Abstract_domain.is_volatile (`Expr arg.Eval.concrete))
               then assign_variable lval arg.Eval.concrete arg.Eval.avalue valuation st
               else `Value st)
          (`Value state) call.Eval.arguments

  (* Revert recursive-call copy bases back to caller originals in [zone]
     (fixes #32: bug_octagons_recursive_finalize_modified).
     Note: Eva hands finalize_call the already-reverted substitution
     (copy_vi -> orig_vi) from Recursion.revert. *)
  let revert_recursion_zone (recursion : Eval.recursion option) (zone : Memory_zone.t)
    : Memory_zone.t =
    match recursion with
    | None -> zone
    | Some rec_info ->
      if Memory_zone.equal zone Memory_zone.top then Memory_zone.top
      else
        List.fold_left
          (fun acc (copy_vi, orig_vi) ->
             let copy_z = Locations.zone_of_varinfo copy_vi in
             if Memory_zone.intersects zone copy_z then
               Memory_zone.join acc (Locations.zone_of_varinfo orig_vi)
             else acc)
          zone rec_info.Eval.substitution

  let finalize_call ~pos:_ _call recursion ~pre ~post =
    let post_mod = revert_recursion_zone recursion post.modified in
    if intraprocedural () then `Value (kill post_mod pre)
    else
      let modified = Memory_zone.join post_mod pre.modified in
      `Value { post with modified }

  let logic_assign _logic_assign location state =
    let loc = Precise_locs.imprecise_location location in
    let zone = Locations.enumerate_valid_bits Locations.Write loc in
    kill zone state

  let enter_scope _kind _varinfos state = state

  let leave_scope _kf varinfos state = kill_varinfos varinfos state

  let initialize_variable _lval _location ~initialized:_ _value state = state
  let initialize_variable_using_type _kind _varinfo state = state

  (* Mem_exec hooks *)
  let relate bases state =
    if intraprocedural () then Base.SetLattice.empty
    else
      let var_bases v =
        match vdeps_find v state.vdeps with
        | Some d -> Memory_zone.get_bases (deps_all_zone d)
        | None -> Base.SetLattice.empty
      in
      let touches_base b d =
        match Memory_zone.get_bases (deps_all_zone d) with
        | Base.SetLattice.Top -> true
        | Base.SetLattice.Set s -> Base.Hptset.mem b s
      in
      Base.Hptset.fold
        (fun b acc ->
           List.fold_left
             (fun acc (v, d) ->
                if touches_base b d then
                  let rels = C.api_rel_find v state.core in
                  List.fold_left
                    (fun acc rv -> Base.SetLattice.join acc (var_bases rv))
                    acc rels
                else acc)
             acc state.vdeps)
        bases Base.SetLattice.empty

  let filter bases state =
    if intraprocedural () then state
    else
      let kept_var d =
        match Memory_zone.get_bases (deps_all_zone d) with
        | Base.SetLattice.Top -> false
        | Base.SetLattice.Set s -> Base.Hptset.subset s bases
      in
      let to_remove =
        List.filter_map
          (fun (v, d) -> if kept_var d then None else Some v)
          state.vdeps
      in
      List.fold_left (fun s v -> State.remove_var v s) state to_remove

  let reuse _bases ~current_input ~previous_output =
    if intraprocedural () then previous_output
    else
      let cur = kill previous_output.modified current_input in
      let core =
        List.fold_left
          (fun c (ie : C.itv_entry) -> C.api_oct_set_interval ie.C.ie_var ie.C.ie_val c)
          cur.core previous_output.core.C.os_itvs
      in
      let core =
        List.fold_left
          (fun c (oe : C.oct_entry) ->
             match C.api_oct_add_diamond saturate_octagons
                     oe.C.oe_pair.C.vp_fst oe.C.oe_pair.C.vp_snd oe.C.oe_diamond c
             with
             | C.OVal c' -> c'
             | C.OBot ->
               Self.warning ~current:true ~once:true
                 "verified-octagon: memexec reuse produced bottom; dropping conflicting relation";
               c)
          core previous_output.core.C.os_octs
      in
      let keep = active_vars_in_core core in
      let vdeps = vdeps_restrict keep (vdeps_union previous_output.vdeps cur.vdeps) in
      { core; modified = cur.modified; vdeps }

  let overwrite bases ~on ~by:_ =
    let base_ids = Dropin_glue.zids_of_hptset bases in
    let core = C.api_oct_kill_zones base_ids on.core in
    let to_remove =
      List.filter_map
        (fun (v, d) ->
           match Memory_zone.get_bases (deps_all_zone d) with
           | Base.SetLattice.Top -> Some v
           | Base.SetLattice.Set s ->
             if Base.Hptset.intersects s bases then Some v else None)
        on.vdeps
    in
    let state = { on with core } in
    List.fold_left (fun s v -> State.remove_var v s) state to_remove
end

let registered =
  Eva.Domain.register ~name:"verified-octagon"
    ~descr:"Octagon domain whose diamond/octagon state, lattice, saturation, \
            invalidation, comparison evaluation (including !=), and assignment \
            transfers are the extracted, Rocq-verified Octagons_core."
    ~priority:8 (module Domain)
