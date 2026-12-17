(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module TC = Frama_c_verified_eva_ext_cores.Traces_core_rocq

let epsilon_path ~current ~stop ~eps_edges =
  let g =
    List.map (fun (u, v) -> (Z.of_int u, TC.TrEps), Z.of_int v) eps_edges
  in
  TC.api_graph_epsilon_path (Z.of_int current) (Z.of_int stop) g

let decode_widen_is_top = function
  | TC.TsTop -> true
  | _ -> false

let unify_loop_exceeds_bound ~depth =
  let rec nest_graph n =
    if n <= 0 then TC.api_graph_empty
    else [ (Z.zero, TC.TrLoop (Z.one, Z.zero, nest_graph (n - 1))), Z.one ]
  in
  let st =
    TC.api_mk_graph_state Z.zero
      (TC.api_lbase Z.zero (nest_graph depth))
      (Z.of_int 2) false [] []
  in
  decode_widen_is_top (TC.api_widen_bounded 4 false Z.one st st)

let decode_post_analysis_ok = function
  | TC.PaOk _ -> true
  | TC.PaSkipped | TC.PaFatalCrash -> false

let post_analysis_should_emit ~want ~is_bottom ~is_top ~has_open_loop =
  let st =
    if is_bottom then TC.api_bottom
    else if is_top then TC.api_top
    else if has_open_loop then
      TC.api_mk_graph_state Z.zero
        (TC.api_lopen_loop Z.one Z.zero TC.api_graph_empty Z.zero
           TC.api_graph_empty (TC.api_lbase Z.zero TC.api_graph_empty))
        Z.one false [] []
    else
      TC.api_empty
  in
  decode_post_analysis_ok (TC.api_post_analysis want st)
