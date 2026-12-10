(* Direct OCaml API probe for Drop-In Layer v10 Sub-patch E
   (BitwiseOffsm_core native Eva issues #35, #36, #37, #39, #40 and their 5
   paired sound controls against live Eva__Offsm_value and Eva__Offsm_domain.D).

   Compiled via:
     ocamlfind ocamlopt -shared -package zarith,frama-c.kernel,frama-c-eva.core \
       -o offsm_v10_probe.cmxs offsm_v10_probe.ml
   Loaded via:
     frama-c -no-unicode -load-module offsm_v10_probe.cmxs
   Writes JSON to V10_OFFSM_PROBE_OUT (default: offsm_v10_probe.json). *)

open Frama_c_kernel
module OV = Eva__Offsm_value
module OD = Eva__Offsm_domain
module Ast_types = Eva__Eva_ast_types
module Ast_build = Eva__Eva_ast_builder
module Eva_eval = Eva__Eval
module Eva_pos = Eva__Position
module Abs_dom = Eva__Abstract_domain
module Alarmset = Eva__Alarmset
module Rel = Abstract_interp.Rel
module Vou = Cvalue.V_Or_Uninitialized
module Om = Cvalue.V_Offsetmap

let json_str s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | '\r' -> Buffer.add_string b "\\r"
    | '\t' -> Buffer.add_string b "\\t"
    | c -> Buffer.add_char b c
  ) s;
  Buffer.add_char b '"';
  Buffer.contents b

let json_obj fields =
  "{" ^ String.concat ", " (List.map (fun (k, v) -> json_str k ^ ": " ^ v) fields) ^ "}"

let json_list xs = "[" ^ String.concat ", " xs ^ "]"
let json_int = string_of_int
let json_bool b = if b then "true" else "false"

type probe_entry = {
  issue : int;
  id : string;
  failure_class : string;
  rocq_symbols : string list;
  defect_reproduced : bool;
  control_ok : bool;
  defect_detail : string;
  control_detail : string;
}

let rec mk_top_ctx : type c. c Eva__Abstract_context.dependencies -> c = function
  | Eva__Abstract_context.Leaf (module Ctx) -> Ctx.top
  | Eva__Abstract_context.Node (l, r) -> (mk_top_ctx l, mk_top_ctx r)

let offsm_exact_uint ~size (o : Om.t) : Z.t option =
  let validity = Base.Known (Z.zero, Z.pred size) in
  let offsets = Ival.inject_singleton Z.zero in
  match Om.find ~validity ~offsets ~size o with
  | `Bottom -> None
  | `Value vou ->
    if not (Vou.is_initialized vou) || not (Vou.is_noesc vou) then None
    else
      let v = Cvalue.V.reinterpret_as_int ~signed:false ~size (Vou.get_v vou) in
      try Some (Ival.project_int (Cvalue.V.project_ival v))
      with Cvalue.V.Not_based_on_null | Ival.Not_Singleton_Int -> None

let all_rems_valid (o : Om.t) : bool * string =
  let bad = ref [] in
  Om.iter
    (fun (lo, hi) (_v, size_v, rem) ->
       if not (Rel.check ~rem ~modu:size_v) then
         bad :=
           Printf.sprintf "[%s..%s](rem=%s,modu=%s)"
             (Z.to_string lo) (Z.to_string hi)
             (Z.to_string (Rel.add_abs Z.zero rem)) (Z.to_string size_v)
           :: !bad)
    o;
  (!bad = [], String.concat ";" (List.rev !bad))

let all_slices_equal_vou (target : Vou.t) (o : Om.t) : bool =
  let ok = ref true in
  Om.iter (fun _ (vv, _, _) -> if not (Vou.equal vv target) then ok := false) o;
  !ok

let has_botvalue_above (min_bit : Z.t) (o : Om.t) : bool =
  let found = ref false in
  Om.iter
    (fun (b, _e) (vv, _, _) ->
       if Z.geq b min_bit && Vou.is_initialized vv && Cvalue.V.is_bottom (Vou.get_v vv) then
         found := true)
    o;
  !found

let run_probes () : probe_entry list =
  let results = ref [] in
  let add issue id failure_class rocq_symbols defect_reproduced control_ok
      defect_detail control_detail =
    results :=
      { issue; id; failure_class; rocq_symbols;
        defect_reproduced; control_ok; defect_detail; control_detail }
      :: !results
  in
  let uint_typ = Cil_const.uintType in
  let ev_ctx : OV.Offsm.context Eva__Abstract_value.enriched =
    { Eva__Abstract_value.from_domains = mk_top_ctx OV.Offsm.context }
  in

  (* #35: offsm_value.ml merge_list negative Rel remainder on split slice *)
  begin
    let i1 = Ival.inject_singleton (Z.of_int 0xff) in
    let i2 = Ival.inject_range (Some Z.zero) (Some (Z.of_string "0xfffffffe")) in
    let o1 = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_ival i1)) ~size_v:(Z.of_int 32) in
    let o2 = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_ival i2)) ~size_v:(Z.of_int 32) in
    let defect_repro, defect_detail =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BOr (OV.O o1) (OV.O o2) with
      | `Value (OV.O res) ->
        let ok, bad_str = all_rems_valid res in
        (not ok, Printf.sprintf "rems_valid=%b; bad=[%s]" ok bad_str)
      | `Value OV.Top -> (true, "unexpected Top")
      | `Bottom -> (true, "unexpected Bottom")
    in
    (* Paired sound control: aligned 16-bit halves 0x0000ffff | 0xffff0000 = 0xffffffff *)
    let oa = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_int (Z.of_string "0x0000ffff"))) ~size_v:(Z.of_int 32) in
    let ob = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_int (Z.of_string "0xffff0000"))) ~size_v:(Z.of_int 32) in
    let ctrl_ok, ctrl_detail =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BOr (OV.O oa) (OV.O ob) with
      | `Value (OV.O res) ->
        let rems_ok, _ = all_rems_valid res in
        let got = offsm_exact_uint ~size:(Z.of_int 32) res in
        let exp = Z.of_string "0xffffffff" in
        let val_ok = Option.fold ~none:false ~some:(Z.equal exp) got in
        (rems_ok && val_ok,
         Printf.sprintf "rems_ok=%b; val=%s" rems_ok (Option.fold ~none:"none" ~some:Z.to_string got))
      | _ -> (false, "not O")
    in
    add 35 "offsm-35-merge-list-neg-rem" "soundness"
      ["Bitwise_offsm_rocq.mk_norm_slice"; "Bitwise_offsm_rocq.slice_restrict"]
      defect_repro ctrl_ok defect_detail ctrl_detail
  end;

  (* #36: offsm_value.ml read_bit mapping UNINITIALIZED/ESCAPINGADDR to Zero *)
  begin
    let vou_zero = Vou.initialized Cvalue.V.singleton_zero in
    let o_uninit = Om.create_isotropic ~size:(Z.of_int 8) Vou.uninitialized in
    let o_esc = Om.create_isotropic ~size:(Z.of_int 8) (Vou.make ~initialized:true ~escaping:true Cvalue.V.bottom) in
    let o_zero = Om.create_isotropic ~size:(Z.of_int 8) vou_zero in
    let uninit_collapsed =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BOr (OV.O o_uninit) (OV.O o_zero) with
      | `Value (OV.O res) -> all_slices_equal_vou vou_zero res
      | _ -> false
    in
    let esc_collapsed =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BOr (OV.O o_esc) (OV.O o_zero) with
      | `Value (OV.O res) -> all_slices_equal_vou vou_zero res
      | _ -> false
    in
    let defect_repro = uninit_collapsed || esc_collapsed in
    (* Paired sound control: initialized 0x00 | 0x00 stays initialized 0 *)
    let ctrl_ok, ctrl_detail =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BOr (OV.O o_zero) (OV.O o_zero) with
      | `Value (OV.O res) ->
        let ok = all_slices_equal_vou vou_zero res in
        (ok, Printf.sprintf "all_zero=%b" ok)
      | _ -> (false, "not O")
    in
    add 36 "offsm-36-read-bit-uninit-zero" "soundness"
      ["Bitwise_offsm_rocq.api_ov_inject"; "Bitwise_offsm_rocq.api_ov_read_bit"]
      defect_repro ctrl_ok
      (Printf.sprintf "uninit_to_zero=%b; esc_to_zero=%b" uninit_collapsed esc_collapsed)
      ctrl_detail
  end;

  (* #37: offsm_value.ml sign_bit/signed_default synthesizing BOTVALUE on uninit sign bit *)
  begin
    let o_uninit = Om.create_isotropic ~size:(Z.of_int 8) Vou.uninitialized in
    let o_cast = OV.cast ~old_size:(Z.of_int 8) ~new_size:(Z.of_int 16) ~signed:true o_uninit in
    let defect_repro = has_botvalue_above (Z.of_int 8) o_cast in
    (* Paired sound control: signed cast of initialized 8-bit 0xff (-1) -> 0xffff and 0x42 -> 0x0042 *)
    let o_neg1 = Om.create ~size:(Z.of_int 8) (Vou.initialized (Cvalue.V.inject_int (Z.of_int 0xff))) ~size_v:(Z.of_int 8) in
    let o_pos = Om.create ~size:(Z.of_int 8) (Vou.initialized (Cvalue.V.inject_int (Z.of_int 0x42))) ~size_v:(Z.of_int 8) in
    let c_neg1 = OV.cast ~old_size:(Z.of_int 8) ~new_size:(Z.of_int 16) ~signed:true o_neg1 in
    let c_pos = OV.cast ~old_size:(Z.of_int 8) ~new_size:(Z.of_int 16) ~signed:true o_pos in
    let v_neg1 = offsm_exact_uint ~size:(Z.of_int 16) c_neg1 in
    let v_pos = offsm_exact_uint ~size:(Z.of_int 16) c_pos in
    let ctrl_ok =
      (not (has_botvalue_above Z.zero c_neg1))
      && (not (has_botvalue_above Z.zero c_pos))
      && Option.fold ~none:false ~some:(Z.equal (Z.of_int 0xffff)) v_neg1
      && Option.fold ~none:false ~some:(Z.equal (Z.of_int 0x0042)) v_pos
    in
    add 37 "offsm-37-signed-cast-botvalue" "soundness"
      ["Bitwise_offsm_rocq.ov_sign_bit"; "Bitwise_offsm_rocq.ov_signed_default"]
      defect_repro ctrl_ok
      (Printf.sprintf "has_botvalue_upper=%b" defect_repro)
      (Printf.sprintf "neg1=%s; pos=%s"
         (Option.fold ~none:"none" ~some:Z.to_string v_neg1)
         (Option.fold ~none:"none" ~some:Z.to_string v_pos))
  end;

  (* #39: offsm_value.ml merge_list mismatched-width Assert_failure *)
  begin
    let o32 = Om.create_isotropic ~size:(Z.of_int 32) (Vou.initialized Cvalue.V.singleton_zero) in
    let o8 = Om.create_isotropic ~size:(Z.of_int 8) (Vou.initialized Cvalue.V.singleton_zero) in
    let check_mismatch op =
      try
        match OV.Offsm.forward_binop ev_ctx uint_typ op (OV.O o32) (OV.O o8) with
        | `Value OV.Top -> (false, "Top")
        | `Value (OV.O _) -> (true, "unexpected O")
        | `Bottom -> (true, "unexpected Bottom")
      with Assert_failure _ -> (true, "Assert_failure")
    in
    let d_or, s_or = check_mismatch Ast_types.BOr in
    let d_and, s_and = check_mismatch Ast_types.BAnd in
    let d_xor, s_xor = check_mismatch Ast_types.BXor in
    let defect_repro = d_or || d_and || d_xor in
    (* Paired sound control: matching-width 32-bit 0x00aa0055 ^ 0x000f000f = 0x00a5005a *)
    let oa = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_int (Z.of_string "0x00aa0055"))) ~size_v:(Z.of_int 32) in
    let ob = Om.create ~size:(Z.of_int 32) (Vou.initialized (Cvalue.V.inject_int (Z.of_string "0x000f000f"))) ~size_v:(Z.of_int 32) in
    let ctrl_ok, ctrl_detail =
      match OV.Offsm.forward_binop ev_ctx uint_typ Ast_types.BXor (OV.O oa) (OV.O ob) with
      | `Value (OV.O res) ->
        let got = offsm_exact_uint ~size:(Z.of_int 32) res in
        let exp = Z.of_string "0x00a5005a" in
        let ok = Option.fold ~none:false ~some:(Z.equal exp) got in
        (ok, Printf.sprintf "xor=%s" (Option.fold ~none:"none" ~some:Z.to_string got))
      | _ -> (false, "not O")
    in
    add 39 "offsm-39-merge-list-mismatch" "crash"
      ["Bitwise_offsm_rocq.ov_map2"; "Bitwise_offsm_rocq.om_size"]
      defect_repro ctrl_ok
      (Printf.sprintf "or=%s; and=%s; xor=%s" s_or s_and s_xor)
      ctrl_detail
  end;

  (* #40: offsm_domain.ml D.store Top-size Assert_failure *)
  begin
    let vi = Cil.makeGlobalVar "bw_d40" uint_typ in
    let vi_keep = Cil.makeGlobalVar "bw_d40_keep" uint_typ in
    let lval = Ast_build.translate_lval (Cil_types.Var vi, Cil_types.NoOffset) in
    let lval_keep = Ast_build.translate_lval (Cil_types.Var vi_keep, Cil_types.NoOffset) in
    let exp = Ast_build.Build.zero in
    let o_two_slices =
      let base = Om.create ~size:(Z.of_int 32) (Vou.initialized Cvalue.V.singleton_zero) ~size_v:(Z.of_int 32) in
      Om.add ~exact:true (Z.zero, Z.of_int 7) (Vou.initialized (Cvalue.V.inject_int Z.one), Z.of_int 8, Rel.zero) base
    in
    let mk_ploc v sz =
      Precise_locs.make_precise_loc
        (Precise_locs.inject_addr_bits (Addresses.Bits.inject (Base.of_varinfo v) Ival.zero))
        ~size:sz
    in
    let ploc_32 = mk_ploc vi (`Value (Z.of_int 32)) in
    let ploc_keep = mk_ploc vi_keep (`Value (Z.of_int 32)) in
    let ploc_top = mk_ploc vi `Top in
    let mk_val ploc : (OV.offsm_or_top, Precise_locs.precise_location, OD.D.origin) Abs_dom.valuation =
      { Abs_dom.find = (fun _ -> `Top);
        fold = (fun _ a -> a);
        find_loc = (fun _ -> `Top);
        find_loc_def = (fun _ -> ploc);
        is_volatile = (fun _ -> false) }
    in
    let lv_32 : Precise_locs.precise_location Eva_eval.left_value = { Eva_eval.lval = lval; lloc = ploc_32 } in
    let lv_keep : Precise_locs.precise_location Eva_eval.left_value = { Eva_eval.lval = lval_keep; lloc = ploc_keep } in
    let lv_top : Precise_locs.precise_location Eva_eval.left_value = { Eva_eval.lval = lval; lloc = ploc_top } in
    let pos = Eva_pos.global_init vi in
    let qctx : Abs_dom.evaluation_context = { Abs_dom.root = true; subdivision = 0; subdivided = false } in
    let oracle _ = (`Value OV.Top, Alarmset.all) in
    (* Paired sound control: concrete 32-bit store to vi and vi_keep succeeds and round-trips *)
    let st_pre_opt, ctrl_ok, ctrl_detail =
      match OD.D.assign ~pos lv_32 exp (Eva_eval.Assign (OV.O o_two_slices)) (mk_val ploc_32) (OD.D.empty ()) with
      | `Bottom -> (None, false, "assign vi bottom")
      | `Value st1 ->
        match OD.D.assign ~pos lv_keep exp (Eva_eval.Assign (OV.O o_two_slices)) (mk_val ploc_keep) st1 with
        | `Bottom -> (None, false, "assign vi_keep bottom")
        | `Value st2 ->
          let r_vi = fst (OD.D.extract_lval ~oracle qctx st2 lval ploc_32) in
          let ok =
            match r_vi with
            | `Value (OV.O o_r, _) -> Om.equal o_r o_two_slices
            | _ -> false
          in
          (Some st2, ok, Printf.sprintf "roundtrip_exact=%b" ok)
    in
    let st_pre = Option.value ~default:(OD.D.empty ()) st_pre_opt in
    let defect_repro, defect_detail =
      try
        match OD.D.assign ~pos lv_top exp (Eva_eval.Assign (OV.O o_two_slices)) (mk_val ploc_top) st_pre with
        | `Bottom -> (true, "unexpected Bottom")
        | `Value st_post ->
          let vi_killed =
            match fst (OD.D.extract_lval ~oracle qctx st_post lval ploc_32) with
            | `Value (OV.Top, _) -> true
            | _ -> false
          in
          let keep_preserved =
            match fst (OD.D.extract_lval ~oracle qctx st_post lval_keep ploc_keep) with
            | `Value (OV.O o_k, _) -> Om.equal o_k o_two_slices
            | _ -> false
          in
          let fixed = vi_killed && keep_preserved in
          (not fixed, Printf.sprintf "vi_killed=%b; keep_preserved=%b" vi_killed keep_preserved)
      with Assert_failure _ -> (true, "Assert_failure")
    in
    add 40 "offsm-40-domain-store-top-size" "crash"
      ["Bitwise_offsm_rocq.api_bw_store"]
      defect_repro ctrl_ok defect_detail ctrl_detail
  end;

  List.rev !results

let main () =
  let entries = run_probes () in
  let entry_json e =
    json_obj [
      ("issue", json_int e.issue);
      ("id", json_str e.id);
      ("failure_class", json_str e.failure_class);
      ("rocq_symbols", json_list (List.map json_str e.rocq_symbols));
      ("defect_reproduced", json_bool e.defect_reproduced);
      ("control_ok", json_bool e.control_ok);
      ("defect_detail", json_str e.defect_detail);
      ("control_detail", json_str e.control_detail);
    ]
  in
  let out =
    json_obj [
      ("probes", json_list (List.map entry_json entries));
    ]
  in
  let out_path =
    match Sys.getenv_opt "V10_OFFSM_PROBE_OUT" with
    | Some p when p <> "" -> p
    | _ -> "offsm_v10_probe.json"
  in
  let oc = open_out_bin out_path in
  output_string oc out;
  output_char oc '\n';
  close_out oc

let () = Frama_c_kernel.Boot.Main.extend main
