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

(* Domain_mode.Function_Mode.to_string via DomainProduct_core.api_fmode_print_fixed *)
let format_function_mode (kf_name : string) ~mode_str
    ~read ~write ~call_read ~call_write : string =
  let mode = {
    DP.m_current = { DP.p_read = read; DP.p_write = write };
    DP.m_calls = { DP.p_read = call_read; DP.p_write = call_write };
  } in
  match DP.api_fmode_print_fixed mode with
  | DP.FSBare -> kf_name
  | DP.FSMinus -> kf_name ^ "-"
  | DP.FSPlus _ -> kf_name ^ "+" ^ mode_str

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
  (* Substitute orig -> copy via ME.api_rec_finalize_taint_fixed (rev_sub = orig -> copy),
     then withdraw non-substituted caller locals via ME.api_rec_start_taint_fixed. *)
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
  (* Transfer_stmt already applied Recursion.revert before finalize_call, so
     subst maps (copy -> orig). Pass (orig, copy) as rec_subst so Rocq's
     taint_finalize_recursive_fixed applies rev_sub (copy -> orig) and
     restores withdrawal bases from pre. *)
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
