(* Direct OCaml API probe for Drop-In v8a (WpQed_core internal Qed/WP issues
   #154, #155, #156, #159, #163, #179 and their 6 paired sound controls).

   Compiled as a Frama-C .cmxs plugin against live qed + frama-c-wp.core and
   loaded via `frama-c -load-module`. Writes JSON to WP_QED_PROBE_OUT. *)

module Lang = Wp.Lang
module F = Wp.Lang.F
module Cint = Wp.Cint
module Cfloat = Wp.Cfloat
module Ctypes = Wp.Ctypes
module MemAddr = Wp__MemAddr
module Factory = Wp.Factory
module WpContext = Wp.WpContext
module LogicBuiltins = Wp.LogicBuiltins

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
let term_str t = Format.asprintf "%a" F.pp_term t
let pred_str p = Format.asprintf "%a" F.pp_pred p
let term_eq a b = F.equal a b
let pred_eq a b = F.equal (F.e_prop a) (F.e_prop b)

type probe_entry = {
  issue : int;
  id : string;
  defect_reproduced : bool;
  control_ok : bool;
  defect_detail : string;
  control_detail : string;
}

let run_probes () : probe_entry list =
  let results = ref [] in
  let add issue id defect_reproduced control_ok defect_detail control_detail =
    results :=
      { issue; id; defect_reproduced; control_ok; defect_detail; control_detail }
      :: !results
  in

  (* #154: Qed Acst/Aset equality unsound rewrite *)
  Lang.local (fun () ->
    let m_var = Lang.freshvar ~basename:"m" (Lang.t_array Lang.t_int) in
    let acst0 = F.e_const Lang.t_int (F.e_int 0) in
    let eq_rw = F.e_eq (F.e_set (F.e_var m_var) (F.e_int 5) (F.e_int 0)) acst0 in
    let m_val = F.e_set acst0 (F.e_int 5) (F.e_int 1) in
    let eq_sub = F.QED.e_subst_var m_var m_val eq_rw in
    let defect_repro = term_eq eq_sub F.e_false in
    (* Sound control: Aset(Acst 0, 5, 1) = Acst 0 must remain false *)
    let ctrl_eq = F.e_eq (F.e_set acst0 (F.e_int 5) (F.e_int 1)) acst0 in
    let ctrl_ok = term_eq ctrl_eq F.e_false in
    add 154 "qed-154-acst-aset-eq" defect_repro ctrl_ok
      (Printf.sprintf "eq_sub=%s" (term_str eq_sub))
      (Printf.sprintf "ctrl_eq=%s" (term_str ctrl_eq))
  ) ();

  (* #155: Qed consequence on Or and Imply *)
  Lang.local (fun () ->
    let a = F.e_var (Lang.freshvar ~basename:"a" Lang.t_bool) in
    let b = F.e_var (Lang.freshvar ~basename:"b" Lang.t_bool) in
    let c = F.e_var (Lang.freshvar ~basename:"c" Lang.t_bool) in
    let r_or = F.QED.consequence a (F.e_or [F.e_not a; b]) in
    let r_imp = F.QED.consequence a (F.e_imply [F.e_not a; b] c) in
    let defect_repro = term_eq r_or F.e_false || term_eq r_imp F.e_false in
    (* Sound control: consequence a (a /\ b) = b *)
    let r_and = F.QED.consequence a (F.e_and [a; b]) in
    let ctrl_ok = term_eq r_and b in
    add 155 "qed-155-consequence-or-imply" defect_repro ctrl_ok
      (Printf.sprintf "r_or=%s; r_imp=%s" (term_str r_or) (term_str r_imp))
      (Printf.sprintf "r_and=%s" (term_str r_and))
  ) ();

  (* #156: Qed Acst substitution and alpha-capture *)
  Lang.local (fun () ->
    let x = Lang.freshvar ~basename:"x" Lang.t_int in
    let y = Lang.freshvar ~basename:"y" Lang.t_int in
    let acst_x = F.e_const Lang.t_int (F.e_var x) in
    let sub_42 = F.QED.e_subst_var x (F.e_int 42) acst_x in
    let expected = F.e_const Lang.t_int (F.e_int 42) in
    let q = F.QED.e_forall [x] (F.e_eq acst_x (F.e_const Lang.t_int (F.e_int 0))) in
    let closed_ok = F.QED.lc_closed q && not (F.Vars.mem x (F.vars q)) in
    let defect_repro = (not (term_eq sub_42 expected)) || (not closed_ok) in
    (* Sound control: substituting x in Acst(y) leaves Acst(y) unchanged *)
    let acst_y = F.e_const Lang.t_int (F.e_var y) in
    let sub_y = F.QED.e_subst_var x (F.e_int 42) acst_y in
    let ctrl_ok = term_eq sub_y acst_y in
    add 156 "qed-156-acst-subst-alpha" defect_repro ctrl_ok
      (Printf.sprintf "sub_42=%s; closed=%b" (term_str sub_42) closed_ok)
      (Printf.sprintf "sub_y=%s" (term_str sub_y))
  ) ();

  (* #159: Cint bit_test negative k rewrite *)
  Lang.local (fun () ->
    let x = Lang.freshvar ~basename:"x" Lang.t_int in
    let p_lsr = Cint.bit_test (Cint.l_lsr (F.e_var x) (F.e_int 1)) (F.e_int (-1)) in
    let p_sub = F.p_bool (F.QED.e_subst_var x (F.e_int 5) (F.e_prop p_lsr)) in
    let defect_repro = pred_eq p_sub F.p_true in
    (* Sound control: bit_test (lsr x 1) 1 at x=5 -> bit_test 5 2 = true *)
    let p_pos = Cint.bit_test (Cint.l_lsr (F.e_var x) (F.e_int 1)) (F.e_int 1) in
    let p_pos_sub = F.p_bool (F.QED.e_subst_var x (F.e_int 5) (F.e_prop p_pos)) in
    let ctrl_ok = pred_eq p_pos_sub F.p_true in
    add 159 "qed-159-bittest-neg-k" defect_repro ctrl_ok
      (Printf.sprintf "p_sub=%s" (pred_str p_sub))
      (Printf.sprintf "p_pos_sub=%s" (pred_str p_pos_sub))
  ) ();

  (* #163: Cfloat round_of_real unconditional rewrite *)
  Lang.local (fun () ->
    let fx = F.e_var (Lang.freshvar ~basename:"fx" (Cfloat.ftau Ctypes.Float32)) in
    let r = Cfloat.float_of_real Ctypes.Float32 (Cfloat.real_of_float Ctypes.Float32 fx) in
    let defect_repro = term_eq r fx in
    (* Sound control: concrete finite non-zero 1.5f still round-trips to 3/2 *)
    let c15 = Cfloat.code_lit Ctypes.Float32 1.5 (Some "1.5f") in
    let r15 = Cfloat.float_of_real Ctypes.Float32 (Cfloat.real_of_float Ctypes.Float32 c15) in
    let r15_real = Cfloat.real_of_float Ctypes.Float32 r15 in
    let ctrl_ok = term_eq r15_real (F.e_real (Q.of_float 1.5)) in
    add 163 "qed-163-round-of-real-uncond" defect_repro ctrl_ok
      (Printf.sprintf "r=%s; eq_fx=%b" (term_str r) defect_repro)
      (Printf.sprintf "r15=%s; real=%s; ok=%b" (term_str r15) (term_str r15_real) ctrl_ok)
  ) ();

  (* #179: MemAddr int_of_addr(addr_of_int(2^ptr_bits)) drops pointer-width truncation *)
  Lang.local (fun () ->
    let ptr_bits = try Ctypes.i_bits (Ctypes.c_ptr ()) with _ -> 64 in
    let big = F.e_zint (Z.shift_left Z.one ptr_bits) in
    let rt = MemAddr.int_of_addr (MemAddr.addr_of_int big) in
    let defect_repro = term_eq rt big in
    (* Sound control: small address 42 round-trips to 42 *)
    let small = F.e_int 42 in
    let rt_small = MemAddr.int_of_addr (MemAddr.addr_of_int small) in
    let ctrl_ok = term_eq rt_small small in
    add 179 "qed-179-int-of-addr-trunc" defect_repro ctrl_ok
      (Printf.sprintf "ptr_bits=%d; rt=%s; untrunc=%b" ptr_bits (term_str rt) defect_repro)
      (Printf.sprintf "rt_small=%s; eq42=%b" (term_str rt_small) ctrl_ok)
  ) ();

  List.rev !results

let main () =
  let drv = LogicBuiltins.new_driver ~id:"wp_full_v8_probe" () in
  let setup = { Factory.default with cint = Cint.Machine; cfloat = Cfloat.Float } in
  let model = Factory.instance setup drv in
  let entries =
    WpContext.on_context (model, WpContext.Global) run_probes ()
  in
  let entry_json e =
    json_obj [
      ("issue", json_int e.issue);
      ("id", json_str e.id);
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
    match Sys.getenv_opt "WP_QED_PROBE_OUT" with
    | Some p when p <> "" -> p
    | _ -> "wp_qed_api_probe.json"
  in
  let oc = open_out out_path in
  output_string oc out;
  output_char oc '\n';
  close_out oc

let () = Frama_c_kernel.Boot.Main.extend main
