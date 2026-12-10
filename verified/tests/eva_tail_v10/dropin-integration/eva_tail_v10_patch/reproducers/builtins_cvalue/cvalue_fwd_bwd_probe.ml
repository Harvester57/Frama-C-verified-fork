(* Direct OCaml API probe for Drop-In Layer v10 Sub-patch D (Cvalue_core:
   Cvalue_forward.assume_pointer and Cvalue_backward.backward_binop).

   Compiled as a Frama-C .cmxs plugin against live frama-c.kernel and
   frama-c-eva.core and loaded via `frama-c -no-unicode -load-module`.
   Writes JSON to V10_CVALUE_PROBE_OUT. *)

module Ival = Frama_c_kernel.Ival
module Fval = Frama_c_kernel.Fval
module Base = Frama_c_kernel.Base
module Cvalue = Frama_c_kernel.Cvalue
module Cil = Frama_c_kernel.Cil
module Cil_types = Frama_c_kernel.Cil_types
module CFwd = Eva__Cvalue_forward
module CBwd = Eva__Cvalue_backward
module EA = Eva__Eva_ast

let json_str s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
       match c with
       | '"' -> Buffer.add_string b "\\\""
       | '\\' -> Buffer.add_string b "\\\\"
       | '\n' -> Buffer.add_string b "\\n"
       | '\r' -> Buffer.add_string b "\\r"
       | '\t' -> Buffer.add_string b "\\t"
       | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let json_obj fields =
  "{"
  ^ String.concat ", " (List.map (fun (k, v) -> json_str k ^ ": " ^ v) fields)
  ^ "}"

let json_list xs = "[" ^ String.concat ", " xs ^ "]"
let json_bool b = if b then "true" else "false"

let pp_v v = Format.asprintf "%a" Cvalue.V.pretty v

let pp_truth = function
  | `True -> "True"
  | `False -> "False"
  | `Unknown v -> "Unknown(" ^ pp_v v ^ ")"

let mk_typ tnode = Cil_types.{ tnode; tattr = [] }

type probe_entry = {
  issue : string;
  id : string;
  failure_class : string;
  rocq_symbols : string list;
  defect_reproduced : bool;
  control_ok : bool;
  defect_detail : string;
  control_detail : string;
}

let run_probes () : probe_entry list =
  let ty_i32 = mk_typ (Cil_types.TInt Cil_types.IInt) in
  let v_f1 =
    Cvalue.V.inject_float (Fval.inject_singleton (Fval.F.of_float 1.0))
  in
  let v_fneg0 =
    Cvalue.V.inject_float (Fval.inject_singleton (Fval.F.of_float (-0.0)))
  in
  let v_fpos0 = Cvalue.V.inject_float Fval.plus_zero in
  let v_fmix =
    Cvalue.V.inject_float
      (Fval.inject Fval.Double (Fval.F.of_float (-1.0)) (Fval.F.of_float 1.0))
  in
  let b_var = Base.of_varinfo (Cil.makeGlobalVar "v10_probe_var" ty_i32) in
  let v_ptr = Cvalue.V.inject b_var Ival.zero in
  let v_ptr_and_int = Cvalue.V.join v_ptr (Cvalue.V.inject_int (Z.of_int 5)) in

  (* Probe 1: Cvalue_forward.assume_pointer on non-zero floats {1.0} and {-0.0} *)
  let r_f1 = CFwd.assume_pointer v_f1 in
  let r_fneg0 = CFwd.assume_pointer v_fneg0 in
  let ap_defect_repro = (r_f1 <> `False) || (r_fneg0 <> `False) in

  let c_zero = CFwd.assume_pointer Cvalue.V.singleton_zero in
  let c_fpos0 = CFwd.assume_pointer v_fpos0 in
  let c_ptr = CFwd.assume_pointer v_ptr in
  let c_fmix = CFwd.assume_pointer v_fmix in
  let c_ptr_int = CFwd.assume_pointer v_ptr_and_int in
  let ap_ctrl_ok =
    c_zero = `True
    && c_fpos0 = `True
    && c_ptr = `True
    && (match c_fmix with
        | `Unknown u -> Cvalue.V.equal u Cvalue.V.singleton_zero
        | _ -> false)
    && (match c_ptr_int with
        | `Unknown u -> Cvalue.V.equal u v_ptr
        | _ -> false)
  in
  let e_assume_pointer =
    {
      issue = "cvalue-assume-pointer";
      id = "cvalue-assume-pointer-float";
      failure_class = "soundness_alarm_defect";
      rocq_symbols = [ "Cvalue_core_rocq.api_assume_pointer" ];
      defect_reproduced = ap_defect_repro;
      control_ok = ap_ctrl_ok;
      defect_detail =
        Printf.sprintf "assume_pointer({1.0})=%s; assume_pointer({-0.0})=%s"
          (pp_truth r_f1) (pp_truth r_fneg0);
      control_detail =
        Printf.sprintf "zero=%s; +0.0=%s; ptr=%s; [-1..1]=%s; ptr+5=%s"
          (pp_truth c_zero) (pp_truth c_fpos0) (pp_truth c_ptr)
          (pp_truth c_fmix) (pp_truth c_ptr_int);
    }
  in

  (* Probe 2: Cvalue_backward.backward_binop on type-punned Ival.Float res_value *)
  let v_0_10 =
    Cvalue.V.inject_ival (Ival.inject_range (Some Z.zero) (Some (Z.of_int 10)))
  in
  let v_1_5 =
    Cvalue.V.inject_ival (Ival.inject_range (Some Z.one) (Some (Z.of_int 5)))
  in
  let v_5_15 =
    Cvalue.V.inject_ival
      (Ival.inject_range (Some (Z.of_int 5)) (Some (Z.of_int 15)))
  in
  let bwd_ops =
    [
      ("Eq", EA.Eq);
      ("Ne", EA.Ne);
      ("Lt", EA.Lt);
      ("Le", EA.Le);
      ("PlusA", EA.PlusA);
      ("MinusA", EA.MinusA);
      ("Mod", EA.Mod);
    ]
  in
  let bwd_results =
    List.map
      (fun (name, op) ->
         try
           match
             CBwd.backward_binop ~typ_res:ty_i32 ~res_value:v_f1 ~typ_e1:ty_i32
               v_0_10 op v_1_5
           with
           | None -> (false, name ^ "=None")
           | Some (a, b) ->
             (false, Printf.sprintf "%s=Some(%s,%s)" name (pp_v a) (pp_v b))
         with exn ->
           (true, Printf.sprintf "%s=CRASH(%s)" name (Printexc.to_string exn)))
      bwd_ops
  in
  let bwd_defect_repro = List.exists fst bwd_results in

  (* Paired sound controls on normal integer res_value *)
  let expected_5_10 =
    Cvalue.V.inject_ival
      (Ival.inject_range (Some (Z.of_int 5)) (Some (Z.of_int 10)))
  in
  let expected_1_10 =
    Cvalue.V.inject_ival (Ival.inject_range (Some Z.one) (Some (Z.of_int 10)))
  in
  let ctrl_eq =
    CBwd.backward_binop ~typ_res:ty_i32 ~res_value:Cvalue.V.singleton_one
      ~typ_e1:ty_i32 v_0_10 EA.Eq v_5_15
  in
  let ctrl_lt =
    CBwd.backward_binop ~typ_res:ty_i32 ~res_value:Cvalue.V.singleton_zero
      ~typ_e1:ty_i32 v_0_10 EA.Lt v_1_5
  in
  let ctrl_add =
    CBwd.backward_binop ~typ_res:ty_i32
      ~res_value:(Cvalue.V.inject_int (Z.of_int 6))
      ~typ_e1:ty_i32 v_0_10 EA.PlusA v_1_5
  in
  let ctrl_eq_ok =
    match ctrl_eq with
    | Some (a, b) -> Cvalue.V.equal a expected_5_10 && Cvalue.V.equal b expected_5_10
    | None -> false
  in
  let ctrl_lt_ok =
    match ctrl_lt with
    | Some (a, b) -> Cvalue.V.equal a expected_1_10 && Cvalue.V.equal b v_1_5
    | None -> false
  in
  let ctrl_add_ok =
    let three = Cvalue.V.inject_int (Z.of_int 3) in
    match ctrl_add with
    | Some (a, b) ->
      Cvalue.V.is_included three a && Cvalue.V.is_included three b
    | None -> false
  in
  let bwd_ctrl_ok = ctrl_eq_ok && ctrl_lt_ok && ctrl_add_ok in
  let e_backward_binop =
    {
      issue = "cvalue-backward-binop";
      id = "cvalue-backward-binop-float";
      failure_class = "crash";
      rocq_symbols = [ "Cvalue_core_rocq.api_backward_binop" ];
      defect_reproduced = bwd_defect_repro;
      control_ok = bwd_ctrl_ok;
      defect_detail = String.concat "; " (List.map snd bwd_results);
      control_detail =
        Printf.sprintf "eq_ok=%b; lt_ok=%b; add_ok=%b"
          ctrl_eq_ok ctrl_lt_ok ctrl_add_ok;
    }
  in
  [ e_assume_pointer; e_backward_binop ]

let main () =
  let entries = run_probes () in
  let entry_json e =
    json_obj
      [
        ("issue", json_str e.issue);
        ("id", json_str e.id);
        ("failure_class", json_str e.failure_class);
        ("rocq_symbols", json_list (List.map json_str e.rocq_symbols));
        ("defect_reproduced", json_bool e.defect_reproduced);
        ("control_ok", json_bool e.control_ok);
        ("defect_detail", json_str e.defect_detail);
        ("control_detail", json_str e.control_detail);
      ]
  in
  let out = json_obj [ ("probes", json_list (List.map entry_json entries)) ] in
  let out_path =
    match Sys.getenv_opt "V10_CVALUE_PROBE_OUT" with
    | Some p when p <> "" -> p
    | _ -> "cvalue_fwd_bwd_probe.json"
  in
  let oc = open_out out_path in
  output_string oc out;
  output_char oc '\n';
  close_out oc

let () = Frama_c_kernel.Boot.Main.extend main
