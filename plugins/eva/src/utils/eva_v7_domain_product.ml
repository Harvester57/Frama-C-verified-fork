(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module DP = Frama_c_verified_eva_v7_cores.Domain_product_core_rocq
module ME = Frama_c_verified_eva_v7_cores.Memexec_core_rocq

(* #104: Taint_domain.logic_assign None havoc routed through DomainProduct_core *)
let taint_havoc_should_taint (bases : Base.t list) : bool =
  let b_id = match bases with
    | b :: _ -> Z.of_int (Base.id b)
    | [] -> Z.zero
  in
  let st = { DP.t_all = false; DP.t_set = [] } in
  let st' = DP.api_taint_havoc_fixed b_id st in
  DP.taint_mem st' b_id

(* #105: -eva-domains-function cvalue guard routed through DomainProduct_core *)
let decode_domain_function_config entries = function
  | Some _ -> None
  | None ->
    List.find_map
      (fun (name, _, _, has_modes, absent_top) ->
         if has_modes && not absent_top then Some name else None)
      entries

let validate_domain_function_config ~main_id
    (entries : (string * int * bool * bool * bool) list) : string option =
  let regs =
    List.map
      (fun (_name, id, enabled, has_modes, absent_top) ->
         {
           DP.r_name = Z.of_int id;
           DP.r_enabled = enabled;
           DP.r_modes = if has_modes then Some [ (Z.of_int main_id, DP.mode_all) ] else None;
           DP.r_absent_top = absent_top;
         })
      entries
  in
  decode_domain_function_config entries (DP.api_cfg_fixed (Z.of_int main_id) regs)

(* Domain_mode operations routed through DomainProduct_core *)
let dp_mode_of ~read ~write ~call_read ~call_write : DP.mode =
  { DP.m_current = { DP.p_read = read; DP.p_write = write };
    DP.m_calls = { DP.p_read = call_read; DP.p_write = call_write } }

let tuple_of_dp_mode (m : DP.mode) : bool * bool * bool * bool =
  m.DP.m_current.DP.p_read,
  m.DP.m_current.DP.p_write,
  m.DP.m_calls.DP.p_read,
  m.DP.m_calls.DP.p_write

let decode_fmode_print kf_name mode_str = function
  | DP.FSBare -> kf_name
  | DP.FSMinus -> kf_name ^ "-"
  | DP.FSPlus _ -> kf_name ^ "+" ^ mode_str

let format_function_mode (kf_name : string) ~mode_str
    ~read ~write ~call_read ~call_write : string =
  let mode = dp_mode_of ~read ~write ~call_read ~call_write in
  decode_fmode_print kf_name mode_str (DP.api_fmode_print_fixed mode)

let mchar_of_char = function
  | 'r' -> DP.Mr
  | 'R' -> DP.MR
  | 'w' -> DP.Mw
  | 'W' -> DP.MW
  | _ -> DP.Mother

let string_of_mchar = function
  | DP.Mr -> "r"
  | DP.MR -> "R"
  | DP.Mw -> "w"
  | DP.MW -> "W"
  | DP.Mother -> ""

let mode_to_string ~read ~write ~call_read ~call_write : string =
  let m = dp_mode_of ~read ~write ~call_read ~call_write in
  String.concat "" (List.map string_of_mchar (DP.api_mode_to_chars m))

let decode_mode_opt = function
  | Some m -> Some (tuple_of_dp_mode m)
  | None -> None

let mode_of_string_opt (str : string) : (bool * bool * bool * bool) option =
  let cs = List.init (String.length str) (fun i -> mchar_of_char str.[i]) in
  decode_mode_opt (DP.api_mode_of_chars cs)

let fmode_parse_suffix (suffix : [ `Bare | `Minus | `Plus of string ]) :
    (bool * bool * bool * bool) option =
  let fs = match suffix with
    | `Bare -> DP.FSBare
    | `Minus -> DP.FSMinus
    | `Plus s ->
      DP.FSPlus (List.init (String.length s) (fun i -> mchar_of_char s.[i]))
  in
  decode_mode_opt (DP.api_fmode_parse fs)

let mode_join (r1, w1, cr1, cw1) (r2, w2, cr2, cw2) :
    bool * bool * bool * bool =
  let m1 = dp_mode_of ~read:r1 ~write:w1 ~call_read:cr1 ~call_write:cw1 in
  let m2 = dp_mode_of ~read:r2 ~write:w2 ~call_read:cr2 ~call_write:cw2 in
  tuple_of_dp_mode (DP.api_mode_join m1 m2)

let mode_narrow (r1, w1, cr1, cw1) (r2, w2, cr2, cw2) :
    bool * bool * bool * bool =
  let m1 = dp_mode_of ~read:r1 ~write:w1 ~call_read:cr1 ~call_write:cw1 in
  let m2 = dp_mode_of ~read:r2 ~write:w2 ~call_read:cr2 ~call_write:cw2 in
  tuple_of_dp_mode (DP.api_mode_narrow m1 m2)

let mode_lookup (entries : (int * (bool * bool * bool * bool)) list) (kf_id : int) :
    (bool * bool * bool * bool) option =
  let fm =
    List.map
      (fun (id, (read, write, call_read, call_write)) ->
         Z.of_int id, dp_mode_of ~read ~write ~call_read ~call_write)
      entries
  in
  decode_mode_opt (DP.api_mode_lookup fm (Z.of_int kf_id))

(* Domain_product predicate & status & interval merging via DomainProduct_core *)
let dp_status_of = function
  | Abstract_interp.True -> DP.STrue
  | Abstract_interp.False -> DP.SFalse
  | Abstract_interp.Unknown -> DP.SUnknown

let status_of_dp = function
  | DP.STrue -> Abstract_interp.True
  | DP.SFalse -> Abstract_interp.False
  | DP.SUnknown -> Abstract_interp.Unknown

let eval_pred_status (s1 : Abstract_interp.truth) (s2 : Abstract_interp.truth) :
    Abstract_interp.truth =
  status_of_dp (DP.api_eval_pred (dp_status_of s1) (dp_status_of s2))

let decode_dp_status_inter = function
  | Some s -> `Value (status_of_dp s)
  | None -> `Inconsistent

let dp_status_inter (s1 : Abstract_interp.truth) (s2 : Abstract_interp.truth) :
    [ `Value of Abstract_interp.truth | `Inconsistent ] =
  decode_dp_status_inter (DP.api_status_inter (dp_status_of s1) (dp_status_of s2))

let reductness_of_dp = function
  | DP.Unreduced -> `Unreduced
  | DP.Reduced -> `Reduced
  | DP.Created -> `Created

let decode_merge_ival (val_opt, st) =
  let v_res = match val_opt with
    | None -> `Bottom
    | Some (itv, (rl, rr)) ->
      let iv =
        Ival.inject_interval
          ~min:itv.DP.min ~max:itv.DP.max ~rem:itv.DP.rem ~modu:itv.DP.modu
      in
      `Value (iv, reductness_of_dp rl, reductness_of_dp rr)
  in
  v_res, status_of_dp st

let dp_itv_of_bounds (lo, hi) =
  match lo, hi with
  | Some a, Some b when Z.equal a b -> DP.api_ival_const a
  | _ -> DP.api_ival_range lo hi

let merge_int_intervals
    (b1 : (Z.t option * Z.t option) option) (st1 : Abstract_interp.truth)
    (b2 : (Z.t option * Z.t option) option) (st2 : Abstract_interp.truth) :
    [ `Bottom | `Value of Ival.t * [ `Unreduced | `Reduced | `Created ] * [ `Unreduced | `Reduced | `Created ] ] * Abstract_interp.truth =
  let i1 = Option.map dp_itv_of_bounds b1 in
  let i2 = Option.map dp_itv_of_bounds b2 in
  decode_merge_ival
    (DP.api_merge_ival (i1, dp_status_of st1) (i2, dp_status_of st2))

let decode_sign (s : DP.sign) : bool * bool * bool =
  s.DP.s_neg, s.DP.s_zero, s.DP.s_pos

let sign_of_int (z : Z.t) : bool * bool * bool =
  decode_sign (DP.api_sign_of_z z)

let reduce_cval_sign ~lo ~hi ~neg ~zero ~pos :
    (Z.t option * Z.t option) * (bool * bool * bool) =
  let itv = dp_itv_of_bounds (lo, hi) in
  let sg = { DP.s_neg = neg; s_zero = zero; s_pos = pos } in
  let itv', sg' = DP.api_reduce_cs (itv, sg) in
  (itv'.DP.min, itv'.DP.max), decode_sign sg'

(* #33: Taint_domain recursive call lifecycle via MemExec_core *)
let enc_intervals (itvs : Int_Intervals.t) : ME.int_intervals =
  if Int_Intervals.is_top itvs then ME.IItvTop
  else if Int_Intervals.equal itvs Int_Intervals.bottom then ME.IItvBot
  else
    ME.IItvList
      (List.rev (Int_Intervals.fold (fun (lo, hi) l -> (lo, hi) :: l) itvs []))

let dec_intervals = function
  | ME.IItvTop -> Int_Intervals.top
  | ME.IItvBot -> Int_Intervals.bottom
  | ME.IItvList pairs ->
    List.fold_left
      (fun acc (lo, hi) -> Int_Intervals.join acc (Int_Intervals.inject_bounds lo hi))
      Int_Intervals.bottom pairs

let encode_zone id_to_base (z : Memory_zone.t) : ME.zone =
  match z with
  | Memory_zone.Top (Base.SetLattice.Top, _) -> ME.ZTop (ME.BSTop, Z.zero)
  | Memory_zone.Top (Base.SetLattice.Set s, _) ->
    Base.Hptset.iter (fun b -> Hashtbl.replace id_to_base (Base.id b) b) s;
    let ids =
      Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s []
      |> List.sort Z.compare
    in
    ME.ZTop (ME.BSFin ids, Z.zero)
  | Memory_zone.Map _ ->
    let zmap =
      Memory_zone.fold_topset_ok
        (fun b itvs acc ->
           Hashtbl.replace id_to_base (Base.id b) b;
           (Z.of_int (Base.id b), enc_intervals itvs) :: acc)
        z []
      |> List.sort (fun (a, _) (b, _) -> Z.compare a b)
    in
    ME.ZMap zmap

let decode_zone id_to_base (fallback_top : Memory_zone.t) = function
  | ME.ZTop _ -> fallback_top
  | ME.ZMap entries ->
    List.fold_left
      (fun acc (bid, itv) ->
         match Hashtbl.find_opt id_to_base (Z.to_int bid) with
         | None -> acc
         | Some b -> Memory_zone.join acc (Memory_zone.inject b (dec_intervals itv)))
      Memory_zone.bottom entries

let register_rec_bases id_to_base ~subst ~withdrawal ~base_withdrawal =
  List.iter
    (fun (a, b) ->
       let ba = Base.of_varinfo a and bb = Base.of_varinfo b in
       Hashtbl.replace id_to_base (Base.id ba) ba;
       Hashtbl.replace id_to_base (Base.id bb) bb)
    subst;
  List.iter
    (fun vi ->
       let b = Base.of_varinfo vi in
       Hashtbl.replace id_to_base (Base.id b) b)
    withdrawal;
  Base.Hptset.iter (fun b -> Hashtbl.replace id_to_base (Base.id b) b) base_withdrawal

let rec_start_taint_zone ~depth ~subst ~withdrawal ~base_withdrawal (z : Memory_zone.t) : Memory_zone.t =
  let id_to_base = Hashtbl.create 16 in
  register_rec_bases id_to_base ~subst ~withdrawal ~base_withdrawal;
  let enc_z = encode_zone id_to_base z in
  let wd_ids =
    Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) base_withdrawal []
  in
  let ri_subst = {
    ME.rec_depth = Z.of_int depth;
    ME.rec_subst =
      List.map
        (fun (orig, copy) ->
           Z.of_int (Base.id (Base.of_varinfo copy)),
           Z.of_int (Base.id (Base.of_varinfo orig)))
        subst;
    ME.rec_withdrawal = [];
  } in
  let empty_ts = {
    ME.ts_data = ME.ZMap [];
    ME.ts_ctrl = ME.ZMap [];
    ME.ts_tainted_call = false;
    ME.ts_acsl_written = [];
  } in
  let z_ts = { empty_ts with ME.ts_data = enc_z } in
  let ts_subst = ME.api_rec_finalize_taint_fixed ri_subst empty_ts z_ts in
  let ri_wd = {
    ME.rec_depth = Z.of_int depth;
    ME.rec_subst = [];
    ME.rec_withdrawal = wd_ids;
  } in
  let ts_out = ME.api_rec_start_taint_fixed ri_wd ts_subst in
  decode_zone id_to_base z ts_out.ME.ts_data

let rec_finalize_taint_zone ~depth ~subst ~withdrawal ~base_withdrawal
    ~(pre : Memory_zone.t) ~(post : Memory_zone.t) : Memory_zone.t =
  let id_to_base = Hashtbl.create 16 in
  register_rec_bases id_to_base ~subst ~withdrawal ~base_withdrawal;
  let enc_pre = encode_zone id_to_base pre in
  let enc_post = encode_zone id_to_base post in
  let wd_ids =
    Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) base_withdrawal []
  in
  let ri = {
    ME.rec_depth = Z.of_int depth;
    ME.rec_subst =
      List.map
        (fun (copy, orig) ->
           Z.of_int (Base.id (Base.of_varinfo orig)),
           Z.of_int (Base.id (Base.of_varinfo copy)))
        subst;
    ME.rec_withdrawal = wd_ids;
  } in
  let mk_ts tz = {
    ME.ts_data = tz;
    ME.ts_ctrl = ME.ZMap [];
    ME.ts_tainted_call = false;
    ME.ts_acsl_written = [];
  } in
  let ts_out = ME.api_rec_finalize_taint_fixed ri (mk_ts enc_pre) (mk_ts enc_post) in
  decode_zone id_to_base (Memory_zone.join post pre) ts_out.ME.ts_data
