module L = Wp.Lang
module F = Wp.Lang.F
module D = Wp.LogicBuiltins

let index _ = Qed.Logic.(Array(L.t_addr(),Int))
let hadd = function
  | [ m ; a ; v ] -> F.e_set m a (F.e_add (F.e_get m a) v)
  | _ -> assert false

let hget = function
  | [ m ; a ] -> F.e_get m a
  | _ -> assert false

let hadd e =
  Kernel.feedback "Called hadd hack" ;
  hadd e

let hget e =
  Kernel.feedback "Called hget hack" ;
  hget e

let () =
  begin
    D.hack_type "index" index ;
    D.hack_lfun "hadd" hadd ;
    D.hack_lfun "hget" hget ;
  end
