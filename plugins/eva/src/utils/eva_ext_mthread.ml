(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module MT = Frama_c_verified_eva_ext_cores.Mthread_core_rocq

(* Track thread IDs spawned more than once (self-replicated threads, #97). *)
let replicated_threads : (int, unit) Hashtbl.t = Hashtbl.create 16

let reset_replicated_threads () =
  Hashtbl.clear replicated_threads

let mark_thread_replicated tid =
  Hashtbl.replace replicated_threads tid ()

let is_thread_replicated tid =
  Hashtbl.mem replicated_threads tid

let can_thread_interfere ~src_tid ~dst_tid =
  let mult =
    if is_thread_replicated src_tid then MT.MReplicated else MT.MUnique
  in
  let ts =
    { MT.ts_running = MT.TTrue;
      ts_canceled = MT.TFalse;
      ts_mult = mult }
  in
  let tr = [ Z.of_int src_tid, ts ] in
  MT.api_can_thread_interfere (Z.of_int src_tid) (Z.of_int dst_tid) tr

let mt_zone_of_memory_zone z =
  match Memory_zone.get_bases z with
  | Base.SetLattice.Top -> MT.api_zone_top
  | Base.SetLattice.Set s ->
    Base.Hptset.fold
      (fun b acc -> MT.api_zone_join (MT.api_zone_base (Z.of_int (Base.id b))) acc)
      s MT.api_zone_bottom

let interference_accesses_included ~l_read ~l_write ~r_read ~r_write =
  let acc1 =
    { MT.acc_read = mt_zone_of_memory_zone l_read;
      acc_write = mt_zone_of_memory_zone l_write }
  in
  let acc2 =
    { MT.acc_read = mt_zone_of_memory_zone r_read;
      acc_write = mt_zone_of_memory_zone r_write }
  in
  let i1 = MT.api_interf_make (MT.MMap []) [] acc1 in
  let i2 = MT.api_interf_make (MT.MMap []) [] acc2 in
  MT.api_interf_is_included i1 i2
  && Memory_zone.is_included l_write r_write
  && Memory_zone.is_included l_read r_read

let mk_writer_tba base_ids tid =
  MT.api_tba_make (Z.of_int tid) [] base_ids

let zset_has_z shared bid =
  MT.zset_memb bid shared

let any_base_in_shared base_ids shared =
  List.exists (zset_has_z shared) base_ids

let has_shared_write_write_via_core tr tbas base_ids =
  any_base_in_shared base_ids (MT.api_compute_shared_bases tr tbas)

let is_shared_write_write ~zone ~writer_tids =
  match Memory_zone.get_bases zone with
  | Base.SetLattice.Top -> writer_tids <> []
  | Base.SetLattice.Set bases ->
    let base_ids =
      Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) bases []
    in
    if base_ids = [] || writer_tids = [] then false
    else
      let tr =
        List.map
          (fun tid ->
             let mult =
               if is_thread_replicated tid then MT.MReplicated else MT.MUnique
             in
             Z.of_int tid,
             { MT.ts_running = MT.TTrue;
               ts_canceled = MT.TFalse;
               ts_mult = mult })
          writer_tids
      in
      let tbas = List.map (mk_writer_tba base_ids) writer_tids in
      has_shared_write_write_via_core tr tbas base_ids

let keep_shared_base b =
  (* Mthread_core (#100) upgraded via EvaGap_core api_glue_fix_100:
     retain writable globals and escaped address-taken locals. *)
  let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
  let is_null = Base.is_null b in
  let is_fun = Base.is_function b in
  let is_ro = Base.is_read_only b in
  let is_local = Base.is_any_formal_or_local b in
  let addr_ok =
    if not is_local then true
    else
      match b with
      | Base.Var (vi, _) -> vi.Cil_types.vaddrof
      | _ -> false
  in
  EG.api_glue_fix_100 is_null is_fun is_ro is_local && addr_ok

let filter_ids_by_zset pre_ids kept =
  List.filter (fun id -> zset_has_z kept (Z.of_int id)) pre_ids

let cfg_context_pre_locks ~pre_ids ~post_ids =
  let pre_z = List.map Z.of_int pre_ids in
  let post_z = List.map Z.of_int post_ids in
  filter_ids_by_zset pre_ids (MT.api_cfg_locks_pre pre_z post_z)
