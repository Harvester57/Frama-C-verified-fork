(* Forces linking and registration of all 8 verified Eva domain adapters
   when the built-in verified_eva_domains plugin is loaded by Frama-C. *)

let () =
  ignore Verified_sign.registered;
  ignore Verified_equality.registered;
  ignore Verified_taint.registered;
  ignore Verified_symbolic_locs.registered;
  ignore Verified_octagon.registered;
  ignore Verified_gauges.registered;
  ignore Verified_bitwise.registered;
  ignore Verified_multidim.registered;
  ignore Verified_heuristics.registered;
  ignore Verified_termination.registered
