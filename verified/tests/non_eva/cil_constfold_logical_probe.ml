(* Direct kernel API probe for Cil.constFoldBinOp LAnd/LOr folding (#210):
   verifies 0/1 normalization, no fallthrough on LAnd(cmp, 0), no UB erasure
   on LAnd(div, 0) / LOr(div, 1), and no redundant != 0 wrapping on boolean
   comparison expressions. *)

open Frama_c_kernel

let is_var name e =
  match e.Cil_types.enode with
  | Cil_types.Lval (Cil_types.Var v, Cil_types.NoOffset) -> v.Cil_types.vname = name
  | _ -> false

let is_int n e =
  match Cil.constFoldToInt e with
  | Some z -> Z.equal z (Z.of_int n)
  | None -> false

let is_eq_x1 e =
  match e.Cil_types.enode with
  | Cil_types.BinOp (Cil_types.Eq, a, b, _) -> is_var "x" a && is_int 1 b
  | _ -> false

let is_div_xy e =
  match e.Cil_types.enode with
  | Cil_types.BinOp (Cil_types.Div, a, b, _) -> is_var "x" a && is_var "y" b
  | _ -> false

let run_probe () =
  Ast.compute ();
  let loc = Fileloc.unknown in
  let vx = Cil.makeGlobalVar "x" Cil_const.intType in
  let vy = Cil.makeGlobalVar "y" Cil_const.intType in
  let ex = Cil.evar ~loc vx in
  let ey = Cil.evar ~loc vy in
  let e0 = Cil.kinteger ~loc Cil_types.IInt 0 in
  let e1 = Cil.kinteger ~loc Cil_types.IInt 1 in
  let e2 = Cil.kinteger ~loc Cil_types.IInt 2 in
  let e3 = Cil.kinteger ~loc Cil_types.IInt 3 in
  let eq_x1 = Cil.new_exp ~loc (Cil_types.BinOp (Cil_types.Eq, ex, e1, Cil_const.intType)) in
  let div_xy = Cil.new_exp ~loc (Cil_types.BinOp (Cil_types.Div, ex, ey, Cil_const.intType)) in
  let fold op a b = Cil.constFoldBinOp ~loc true op a b Cil_const.intType in

  let checks = [
    ("land_2_3", is_int 1 (fold Cil_types.LAnd e2 e3));
    ("land_x_1",
     match (fold Cil_types.LAnd ex e1).Cil_types.enode with
     | Cil_types.BinOp (Cil_types.Ne, a, b, _) -> is_var "x" a && Cil.isZero b
     | _ -> false);
    ("land_eq_0",
     match (fold Cil_types.LAnd eq_x1 e0).Cil_types.enode with
     | Cil_types.BinOp (Cil_types.LAnd, a, b, _) -> is_eq_x1 a && Cil.isZero b
     | _ -> false);
    ("land_eq_1", is_eq_x1 (fold Cil_types.LAnd eq_x1 e1));
    ("land_1_eq", is_eq_x1 (fold Cil_types.LAnd e1 eq_x1));
    ("lor_0_eq", is_eq_x1 (fold Cil_types.LOr e0 eq_x1));
    ("lor_eq_0", is_eq_x1 (fold Cil_types.LOr eq_x1 e0));
    ("land_div_0",
     match (fold Cil_types.LAnd div_xy e0).Cil_types.enode with
     | Cil_types.BinOp (Cil_types.LAnd, a, b, _) -> is_div_xy a && Cil.isZero b
     | _ -> false);
    ("lor_div_1",
     match (fold Cil_types.LOr div_xy e1).Cil_types.enode with
     | Cil_types.BinOp (Cil_types.LOr, a, b, _) -> is_div_xy a && is_int 1 b
     | _ -> false);
    ("land_0_div", Cil.isZero (fold Cil_types.LAnd e0 div_xy));
    ("lor_1_div", is_int 1 (fold Cil_types.LOr e1 div_xy));
  ] in
  let failed = List.filter_map (fun (k, ok) -> if ok then None else Some k) checks in
  let sound = failed = [] in
  let obs =
    if sound then Printf.sprintf "%d/%d_ok" (List.length checks) (List.length checks)
    else "failed:" ^ String.concat "," failed
  in
  let line =
    Printf.sprintf "{\"id\": \"ne210_constfold_land_zero_api\", \"observed\": \"%s\", \"sound\": %b}\n"
      (String.escaped obs) sound
  in
  match Sys.getenv_opt "NEPROBE_LAND_OUT" with
  | None -> print_string line
  | Some path ->
    let oc = open_out path in
    output_string oc line;
    close_out oc

let () = Boot.Main.extend run_probe
