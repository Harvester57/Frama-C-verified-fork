(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Integer Arithmetics Model                                          --- *)
(* -------------------------------------------------------------------------- *)

open Qed
open Qed.Logic
open Lang
open Lang.F
open Lang.E
module FunMap = Map.Make(Lang.Fun)

(* -------------------------------------------------------------------------- *)
(* --- Kernel Interface                                                   --- *)
(* -------------------------------------------------------------------------- *)

let is_overflow_an_error iota =
  if Ctypes.signed iota
  then Kernel.SignedOverflow.get ()
  else Kernel.UnsignedOverflow.get ()

let is_downcast_an_error iota =
  if Ctypes.signed iota
  then Kernel.SignedDowncast.get ()
  else Kernel.UnsignedDowncast.get ()

(* -------------------------------------------------------------------------- *)
(* --- Library Cint                                                       --- *)
(* -------------------------------------------------------------------------- *)

let is_cint_map = ref FunMap.empty
let to_cint_map = ref FunMap.empty

let is_cint f = FunMap.find f !is_cint_map
let to_cint f = FunMap.find f !to_cint_map

let make_fun_int op i =
  Format.kasprintf Lang.extern_f "frama_c_wp.cint.Cint.%s_%a" op Ctypes.pp_int i

(* Signature int,int -> int over Z *)
let ac = {
  associative = true ;
  commutative = true ;
  idempotent = false ;
  invertible = false ;
  neutral = E_none ;
  absorbent = E_none ;
}

(* -------------------------------------------------------------------------- *)
(* --- Library Cbits                                                      --- *)
(* -------------------------------------------------------------------------- *)

let op_lxor = { ac with neutral = E_int 0 ; invertible = true }
let op_lor  = { ac with neutral = E_int 0 ; absorbent = E_int (-1); idempotent = true }
let op_land = { ac with neutral = E_int (-1); absorbent = E_int 0 ; idempotent = true }

let f_lnot = Lang.extern_f "frama_c_wp.cbits.Cbits.lnot"
let f_lor  = Lang.extern_f ~category:(Operator op_lor) "frama_c_wp.cbits.Cbits.lor"
let f_land = Lang.extern_f ~category:(Operator op_land) "frama_c_wp.cbits.Cbits.land"
let f_lxor = Lang.extern_f ~category:(Operator op_lxor) "frama_c_wp.cbits.Cbits.lxor"
let f_lsl = Lang.extern_f "frama_c_wp.cbits.Cbits.lsl"
let f_lsr = Lang.extern_f "frama_c_wp.cbits.Cbits.lsr"

let f_bitwised = [ f_lnot ; f_lor ; f_land ; f_lxor ; f_lsl ; f_lsr ]
let is_bitwised f = List.exists (fun lf -> lf @= f) f_bitwised
let p_bit_test = Lang.extern_f "frama_c_wp.cbits.Cbits.bit_test"

let bitk k e = e_prop @@ p_call !@p_bit_test [e ; k]
let bit_test e k = p_call !@p_bit_test [e ; k]
let bit_testk e k = p_call !@p_bit_test [e ; e_int k]

(* -------------------------------------------------------------------------- *)
(* --- Matching utilities for simplifications                             --- *)
(* -------------------------------------------------------------------------- *)

let is_leq a b = F.is_true (F.e_leq a b)

let match_integer t =
  match F.repr t with
  | Logic.Kint c -> c
  | _ -> raise Not_found

let match_to_cint t =
  match F.repr t with
  | Logic.Fun( conv , [a] ) -> (to_cint conv), a
  | _ -> raise Not_found

let match_mod t =
  match F.repr t with
  | Logic.Mod (e1, e2) -> e1, e2
  | _ -> raise Not_found

(* integration with qed should be improved! *)
module Sign =
struct
  open Sign_val

  let rec get e = match F.repr e with
    | Logic.Kint c -> inject_int c
    | Logic.Fun( f , [e] ) when f_lnot @= f -> bitwise_not @@ get e
    | Logic.Fun( f , es ) when f_land @= f -> fold bitwise_and neg es
    | Logic.Fun( f , es ) when f_lor @= f -> fold bitwise_or zero es
    | Logic.Fun( f , es ) when f_lxor @= f -> fold bitwise_xor zero es
    | Logic.Fun( f , [a ; b] ) when f_lsl @= f -> bitwise_lsl (get a) (get b)
    | Logic.Fun( f , [a ; b] ) when f_lsr @= f -> bitwise_lsr (get a) (get b)
    | Logic.Add es -> fold plus zero es
    | Logic.Mul es -> fold mul pos es
    | Logic.Div (e1, e2) -> cdiv (get e1) (get e2)
    | Logic.Mod (e1, e2) -> cmod (get e1) (get e2)
    | _ ->
      if      F.(decide @@ e_eq  e_zero e) then zero
      else if F.(decide @@ e_lt  e_zero e) then pos
      else if F.(decide @@ e_lt  e e_zero) then neg
      else if F.(decide @@ e_leq e_zero e) then pos_or_zero
      else if F.(decide @@ e_leq e e_zero) then neg_or_zero
      else if F.(decide @@ e_neq e_zero e) then non_zero
      else top
  and fold op neutral = function
    | [] -> neutral
    | [e] -> get e
    | x :: l -> List.fold_left (fun a t -> op a (get t)) (get x) l
end

(* Verified drop-in (WpQed_core): route strict sign predicates through
   Wp_qed_core_rocq.{sign_gt_zero,sign_lt_zero}. *)
let sign_val_of_term e =
  let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
  let se = Sign.get e in
  { W.sv_neg = se.Sign_val.neg;
    W.sv_zero = se.Sign_val.zero;
    W.sv_pos = se.Sign_val.pos }

let is_strictly_positive e =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.sign_gt_zero (sign_val_of_term e)

let is_strictly_negative e =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.sign_lt_zero (sign_val_of_term e)

let is_positive ~strict e =
  if strict then is_strictly_positive e
  else Sign_val.ge_zero @@ Sign.get e

let match_positive_or_null e =
  if not (is_positive ~strict:false e) then raise Not_found;
  e

let match_log2 x =
  (* undefined for 0 and negative values *)
  Z.of_int (try Z.log2 x with _ -> raise Not_found)

let match_power2, match_power2_minus1 =
  let is_power2 k = (* exists n such that k == 2**n? *)
    (Z.gt k Z.zero) &&
    (Z.equal k (Z.logand k (Z.neg k)))
  in let rec match_power2 e = match F.repr e with
      | Logic.Kint z
        when is_power2 z -> e_zint (match_log2 z)
      | Logic.Fun( f , [n;k] )
        when f_lsl @= f && is_positive ~strict:false k ->
        e_add k (match_power2 n)
      | _ -> raise Not_found
  in let match_power2_minus1 e = match F.repr e with
      | Logic.Kint z when is_power2 (Z.succ z) ->
        e_zint (match_log2 (Z.succ z))
      | _ -> match_power2 (e_add e_one e)
  in match_power2, match_power2_minus1

let match_fun op t =
  match F.repr t with
  | Logic.Fun( f , es ) when Fun.equal f op -> es
  | _ -> raise Not_found

let match_ufun uop t =
  match F.repr t with
  | Logic.Fun( f , e::[] ) when Fun.equal f uop -> e
  | _ -> raise Not_found

let match_positive_or_null_integer t =
  match F.repr t with
  | Logic.Kint c when Z.leq Z.zero c -> c
  | _ -> raise Not_found

let match_binop_arg1 match_f = function (* for binop *)
  | [e1;e2] -> (match_f e1),e2
  | _ -> raise Not_found

let match_binop_arg2 match_f = function (* for binop *)
  | [e1;e2] -> e1,(match_f  e2)
  | _ -> raise Not_found

let match_list_head match_f = function
  | [] -> raise Not_found
  | e::es -> (match_f e), es

let match_binop_one_arg1 binop e = match F.repr e with
  | Logic.Fun( f , [one; e2] ) when Fun.equal f binop && one == e_one -> e2
  | _ -> raise Not_found

let match_list_extraction match_f =
  let match_f_opt n = try Some (match_f n) with Not_found -> None in
  let rec aux rs = function
    | [] -> raise Not_found
    | e::es ->
      match match_f_opt e with
      | Some k -> k, e, List.rev_append rs es
      | None -> aux (e::rs) es
  in aux []

let match_integer_arg1 = match_binop_arg1 match_integer

let match_positive_or_null_arg2 = match_binop_arg2 match_positive_or_null
let match_positive_or_null_integer_arg2 =
  match_binop_arg2 match_positive_or_null_integer

let match_integer_extraction = match_list_head match_integer

let match_power2_extraction = match_list_extraction match_power2
let match_power2_minus1_extraction = match_list_extraction match_power2_minus1
let match_binop_one_extraction binop =
  match_list_extraction (match_binop_one_arg1 binop)


(* -------------------------------------------------------------------------- *)
(* --- Conversion Symbols                                                 --- *)
(* -------------------------------------------------------------------------- *)

(* rule A: to_a(to_b x) = to_b x when domain(b) is all included in domain(a) *)
(* rule B: to_a(to_b x) = to_a x when range(b) is a multiple of range(a)
                          AND a is not bool *)

(* to_iota(e) where e = to_iota'(e'), only ranges for iota *)
let simplify_range_comp f iota e conv e' =
  let iota' = to_cint conv in
  let size' = Ctypes.i_bits iota' in
  let size = Ctypes.i_bits iota in
  if size <= size'
  then e_fun f [e']
  (* rule B:
     iota' is multiple of iota -> keep iota(e') *)
  else
  if ((Ctypes.signed iota) || not (Ctypes.signed iota'))
  then e
  (* rule A:
     have iota > iota' check sign to apply rule.
     unsigned iota -> iota' must be unsigned
     signed iota -> iota' can have any sign *)
  else raise Not_found

let simplify_f_to_bounds iota e =
  (* min(ctypes)<=y<=max(ctypes) ==> to_ctypes(y)=y *)
  let lower,upper = Ctypes.bounds iota in
  if (F.decide (F.e_leq e (e_zint upper))) &&
     (F.decide (F.e_leq (e_zint lower) e))
  then e
  else raise Not_found

let f_to_int = Ctypes.i_memo (fun iota -> make_fun_int "to" iota)

(* Verified drop-in (WpRegionWhy3_core): cast constant integer values via
   Wp_region_why3_core_rocq.{api_to_sint,api_to_uint}. *)
let cast_cint_const iota value =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  let size = Z.of_int (Ctypes.i_bits iota) in
  if Ctypes.signed iota then F.e_zint (WR.api_to_sint size value)
  else F.e_zint (WR.api_to_uint size value)

let configure_to_int iota =

  let simplify_range f iota e =
    begin
      try match F.repr e with
        | Logic.Kint value ->
          cast_cint_const iota value
        | Logic.Fun( fland , es )
          when f_land @= fland &&
               not (Ctypes.signed iota) &&
               List.exists (is_positive ~strict:false) es ->
          (* to_uintN(a) == a & (2^N-1) when a >= 0 *)
          let m = F.e_zint (snd (Ctypes.bounds iota)) in
          e_fun !@f_land (m :: es)
        | Logic.Fun( flor , es ) when (f_lor @= flor)
                                   && not (Ctypes.signed iota) ->
          (* to_uintN(a|b) == (to_uintN(a) | to_uintN(b)) *)
          e_fun !@f_lor (List.map (fun e' -> e_fun f [e']) es)
        | Logic.Fun( flnot , [ e ] ) when (f_lnot @= flnot)
                                       && not (Ctypes.signed iota) ->
          begin
            match F.repr e with
            | Logic.Fun( f' , w ) when f' == f ->
              e_fun f [ e_fun !@f_lnot w ]
            | _ -> raise Not_found
          end
        | Logic.Fun( conv , [e'] ) -> (* unary op *)
          simplify_range_comp f iota e conv e'
        | _ -> raise Not_found
      with Not_found ->
        simplify_f_to_bounds iota e
    end
  in
  let simplify_conv f iota e =
    if iota = Ctypes.CBool then
      match F.is_equal e F.e_zero with
      | Yes -> F.e_zero
      | No -> F.e_one
      | Maybe -> raise Not_found
    else
      simplify_range f iota e
  in
  let simplify_leq f iota x y =
    let lower,upper = Ctypes.bounds iota in
    match F.repr y with
    | Logic.Fun( conv , [_] )
      when (Fun.equal conv f) &&
           (F.decide (F.e_leq x (e_zint lower))) ->
      (* x<=min(ctypes) ==> x<=to_ctypes(y) *)
      e_true
    | _ ->
      begin
        match F.repr x with
        | Logic.Fun( conv , [_] )
          when (Fun.equal conv f) &&
               (F.decide (F.e_leq (e_zint upper) y)) ->
          (* max(ctypes)<=y ==> to_ctypes(y)<=y *)
          e_true
        | _ -> raise Not_found
      end
  in
  let f = f_to_int iota in
  F.set_builtin_1 !@f (simplify_conv !@f iota) ;
  F.set_builtin_leq !@f (simplify_leq !@f iota) ;
  to_cint_map := FunMap.add !@f iota !to_cint_map


let simplify_p_is_bounds iota e =
  let bounds = Ctypes.bounds iota in
  (* min(ctypes)<=y<=max(ctypes) <==> is_ctypes(y) *)
  match F.is_true (F.e_and
                     [F.e_leq (e_zint (fst bounds)) e;
                      F.e_leq e (e_zint (snd bounds))]) with
  | Logic.Yes -> e_true
  | Logic.No  -> e_false
  | _  -> raise Not_found

(* is_<cint> : int -> prop *)
let p_is_int = Ctypes.i_memo (fun iota -> make_fun_int "is" iota)

let configure_is_int iota =
  let f = p_is_int iota in
  let simplify = function
    | [e] ->
      begin
        match F.repr e with
        | Logic.Kint k ->
          let vmin,vmax = Ctypes.bounds iota in
          F.e_bool (Z.leq vmin k && Z.leq k vmax)
        | Logic.Fun( flor , es ) when (f_lor @= flor)
                                   && not (Ctypes.signed iota) ->
          (* is_uintN(a|b) == is_uintN(a) && is_uintN(b) *)
          F.e_and (List.map (fun e' -> e_fun !@f [e']) es)
        | _ -> simplify_p_is_bounds iota e
      end
    | _ -> raise Not_found
  in
  F.set_builtin !@f simplify;
  is_cint_map := FunMap.add !@f iota !is_cint_map

let convert i a = e_fun !@(f_to_int i) [a]

(* -------------------------------------------------------------------------- *)

type model =
  | Natural (** Integer arithmetics with no upper-bound *)
  | Machine (** Integer/Module wrt Kernel options on RTE *)

let () =
  Context.register
    begin fun () ->
      Ctypes.i_iter configure_to_int;
      Ctypes.i_iter configure_is_int;
    end

let model = Context.create "Cint.model"
let current () = Context.get model
let configure m =
  let orig_model = Context.push model m in
  (fun () -> Context.pop model orig_model)

let to_integer a = a
let of_integer i a = convert i a
let of_real i a = convert i (Cmath.int_of_real a)

let range i a =
  match Context.get model with
  | Natural ->
    if Ctypes.signed i
    then F.p_true
    else F.p_leq F.e_zero a
  | Machine -> p_call !@(p_is_int i) [a]

let ensures warn i a =
  if warn i
  then a
  else e_fun !@(f_to_int i) [a]

let downcast = ensures is_downcast_an_error
let overflow = ensures is_overflow_an_error

(* -------------------------------------------------------------------------- *)
(* --- Arithmetics                                                        --- *)
(* -------------------------------------------------------------------------- *)

let binop f i x y  = overflow i (f x y)
let unop f i x = overflow i (f x)

(* C Code Semantics *)
let iopp = unop e_opp
let iadd = binop e_add
let isub = binop e_sub
let imul = binop e_mul
let idiv = binop e_div
let imod = binop e_mod

(* -------------------------------------------------------------------------- *)
(* --- Bits                                                               --- *)
(* -------------------------------------------------------------------------- *)

(* smp functions raise Not_found when simplification isn't possible *)

(* Verified drop-in (WpQed_core, issues #159 & #161): pure top-level helpers
   routing bit_test and constant shift rewrites directly through Wp_qed_core_rocq. *)
let eval_shift_lsl c1 c2 =
  match Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_smp_shift_lsl c1 c2 with
  | Some r -> r
  | None -> raise Not_found

let eval_shift_lsr c1 c2 =
  match Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_smp_shift_lsr c1 c2 with
  | Some r -> r
  | None -> raise Not_found

let cint_of_ctyp =
  let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
  function
  | Ctypes.CBool -> W.CBool
  | Ctypes.UInt8 -> W.UInt8
  | Ctypes.SInt8 -> W.SInt8
  | Ctypes.UInt16 -> W.UInt16
  | Ctypes.SInt16 -> W.SInt16
  | Ctypes.UInt32 -> W.UInt32
  | Ctypes.SInt32 -> W.SInt32
  | Ctypes.UInt64 -> W.UInt64
  | Ctypes.SInt64 -> W.SInt64
  | Ctypes.UInt128 -> W.UInt128
  | Ctypes.SInt128 -> W.SInt128

let tribool_of_logic =
  let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
  function
  | Logic.Yes -> W.TB_Yes
  | Logic.No -> W.TB_No
  | Logic.Maybe -> W.TB_Maybe

let apply_bitk_action k p e1 e2 es = function
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_Pow2Eq -> e_eq p k
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_ConstBool b -> F.e_bool b
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_LsrConst k' -> bitk (e_zint k') e1
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_LsrSym -> bitk (e_add k e2) e1
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_LslConst k' -> bitk (e_zint k') e1
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_LslSym -> bitk (e_sub k e2) e1
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_Land -> F.e_and (List.map (bitk k) es)
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_Lor -> F.e_or (List.map (bitk k) es)
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_Lxor -> F.e_neq (bitk k e1) (bitk k e2)
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_Lnot -> F.e_not (bitk k e1)
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_ToCintPass -> bitk k e1
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.BA_NoSimp -> raise Not_found

(* Verified drop-in (WpRegionWhy3_core): constant bitwise and shift folding
   via Wp_region_why3_core_rocq.{api_land,api_lor,api_lxor,api_lnot,api_lsl,
   api_lsr,api_bit_test}. *)
let eval_lnot_const c =
  e_zint (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_lnot c)

let eval_lsl_const a b =
  e_zint (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_lsl a b)

let eval_lsr_const a b =
  e_zint (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_lsr a b)

let fold_land_consts c1 c2 cs =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  e_zint (List.fold_left WR.api_land (WR.api_land c1 c2) cs)

let fold_lor_consts c1 c2 cs =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  e_zint (List.fold_left WR.api_lor (WR.api_lor c1 c2) cs)

let fold_lxor_consts c1 c2 cs =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  e_zint (List.fold_left WR.api_lxor (WR.api_lxor c1 c2) cs)

let smp2_fold f fold_consts =
  function
  | e1::e2::others -> begin match (F.repr e1), (F.repr e2) with
      | Logic.Kint c1, Logic.Kint c2 ->
        let rec split_kints acc = function
          | [] -> (List.rev acc, [])
          | (e::r) as l -> begin match F.repr e with
              | Logic.Kint c -> split_kints (c::acc) r
              | _ -> (List.rev acc, l)
            end
        in
        let more_cs, rest = split_kints [] others in
        let c12 = fold_consts c1 c2 more_cs in
        if rest = [] || F.is_absorbent f c12
        then c12
        else if F.is_neutral f c12
        then e_fun f rest
        else e_fun f (c12::rest)
      | _ -> raise Not_found
    end
  | _ -> raise Not_found

let decode_bitk_lsl_res e = function
  | Some (Some k') -> bitk (e_zint k') e
  | Some None -> F.e_false
  | None -> raise Not_found

let smp_bitk_positive = function
  | [ a ; k ] -> (* Verified drop-in (WpQed_core, issue #159): keep (Kint zp, Kint zk)
                    calling api_smp_bitk_power2 directly and route all remaining
                    bit_test rules through Wp_qed_core_rocq / Wp_region_why3_core_rocq. *)
    let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
    let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
    if is_strictly_negative k then raise Not_found ;
    let k_const =
      match F.repr k with
      | Logic.Kint zk -> Some zk
      | _ -> None
    in
    let k_nonneg =
      match k_const with
      | Some zk -> Z.leq Z.zero zk
      | None -> is_positive ~strict:false k
    in
    let pow2_opt = try Some (match_power2 a) with Not_found -> None in
    let pow2_const =
      match pow2_opt, k_const with
      | Some p, Some zk when k_nonneg ->
        begin match F.repr p with
        | Logic.Kint zp -> Some (zp, zk)
        | _ -> None
        end
      | _ -> None
    in
    begin match pow2_const with
    | Some (zp, zk) ->
      begin match W.api_smp_bitk_power2 zp zk with
      | Some b -> F.e_bool b
      | None -> raise Not_found
      end
    | None ->
      begin match F.repr a, k_const with
      | Logic.Kint za, Some zk when k_nonneg ->
        F.e_bool (WR.api_bit_test za zk)
      | Logic.Fun (f, [e; n]), Some zk when f_lsr @= f && k_nonneg ->
        begin match F.repr n with
        | Logic.Kint zn when Z.leq Z.zero zn ->
          (match W.api_smp_bitk_lsr zk zn with
           | Some k' -> bitk (e_zint k') e
           | None -> raise Not_found)
        | _ ->
          let n_nonneg = is_positive ~strict:false n in
          let act = W.api_smp_bitk_dispatch k_nonneg k_const (W.BH_Lsr (n_nonneg, None)) in
          apply_bitk_action k e_zero e n [] act
        end
      | Logic.Fun (f, [e; n]), Some zk when f_lsl @= f && k_nonneg ->
        begin match F.repr n with
        | Logic.Kint zn when Z.leq Z.zero zn ->
          decode_bitk_lsl_res e (W.api_smp_bitk_lsl zk zn)
        | _ ->
          let n_nonneg = is_positive ~strict:false n in
          let n_le_k =
            if n_nonneg then tribool_of_logic (is_leq n k) else W.TB_Maybe
          in
          let act = W.api_smp_bitk_dispatch k_nonneg k_const (W.BH_Lsl (n_nonneg, None, n_le_k)) in
          apply_bitk_action k e_zero e n [] act
        end
      | _ ->
        let p, e1, e2, es, head =
          match pow2_opt with
          | Some p -> (p, e_zero, e_zero, [], W.BH_Pow2)
          | None ->
            match F.repr a with
            | Logic.Kint za -> (e_zero, e_zero, e_zero, [], W.BH_Kint za)
            | Logic.Fun( f , [e; n] ) when f_lsr @= f ->
              let n_nonneg = is_positive ~strict:false n in
              let n_const = match F.repr n with Logic.Kint zn -> Some zn | _ -> None in
              (e_zero, e, n, [], W.BH_Lsr (n_nonneg, n_const))
            | Logic.Fun( f , [e; n] ) when f_lsl @= f ->
              let n_nonneg = is_positive ~strict:false n in
              let n_const = match F.repr n with Logic.Kint zn -> Some zn | _ -> None in
              let n_le_k =
                if n_nonneg && (n_const = None || k_const = None)
                then tribool_of_logic (is_leq n k)
                else W.TB_Maybe
              in
              (e_zero, e, n, [], W.BH_Lsl (n_nonneg, n_const, n_le_k))
            | Logic.Fun( f , es ) when f_land @= f ->
              (e_zero, e_zero, e_zero, es, W.BH_Land)
            | Logic.Fun( f , es ) when f_lor @= f ->
              (e_zero, e_zero, e_zero, es, W.BH_Lor)
            | Logic.Fun( f , [x; y] ) when f_lxor @= f ->
              (e_zero, x, y, [], W.BH_Lxor)
            | Logic.Fun( f , [x] ) when f_lnot @= f ->
              (e_zero, x, e_zero, [], W.BH_Lnot)
            | Logic.Fun( conv , [x] ) ->
              begin match FunMap.find_opt conv !to_cint_map with
              | Some iota ->
                let range = Ctypes.i_bits iota in
                let k_le_smax =
                  if k_nonneg && Ctypes.signed iota && range > 1
                  then tribool_of_logic (is_leq k (e_int (range - 2)))
                  else W.TB_Maybe
                in
                let range_le_k =
                  if k_nonneg && not (Ctypes.signed iota) && range > 1
                  then tribool_of_logic (is_leq (e_int range) k)
                  else W.TB_Maybe
                in
                (e_zero, x, e_zero, [], W.BH_ToCint (cint_of_ctyp iota, k_le_smax, range_le_k))
              | None -> (e_zero, e_zero, e_zero, [], W.BH_Other)
              end
            | _ -> (e_zero, e_zero, e_zero, [], W.BH_Other)
        in
        let act = W.api_smp_bitk_dispatch k_nonneg k_const head in
        apply_bitk_action k p e1 e2 es act
      end
    end
  | _ -> raise Not_found

let introduction_bit_test_positive es b =
  (* introduces bit_test(n,k) only when k>=0 *)
  let k,_,es = match_power2_extraction es in
  let es' = List.map (bitk k) es in
  if b == e_zero then e_not (e_and es')
  else
    try let k' = match_power2 b in e_and ( e_eq k k' :: es' )
    with Not_found ->
      let bs = match_fun !@f_land b in
      let k',_,bs = match_power2_extraction bs in
      let bs' = List.map (bitk k') bs in
      match F.is_true (F.e_eq k k') with
      | Logic.Yes -> e_eq (e_and es') (e_and bs')
      | Logic.No  -> e_and [e_not (e_and es'); e_not (e_and bs')]
      | Logic.Maybe -> raise Not_found

let smp_land es =
  let introduction_bit_test_positive_from_land es =
    if true then raise Not_found; (* [PB] true: until alt-ergo 0.95.2 trouble *)
    let k,e,es = match_power2_extraction es in
    let t = match es with
      | x::[] -> x
      | _ -> e_fun !@f_land es
    in e_if (bitk k t) e e_zero
  in
  try let r = smp2_fold !@f_land fold_land_consts es in
    try match F.repr r with
      | Logic.Fun( f , es ) when f_land @= f ->
        introduction_bit_test_positive_from_land es
      | _ -> r
    with Not_found -> r
  with Not_found -> introduction_bit_test_positive_from_land es

let smp_shift safe_shift =
  (* Verified drop-in (WpQed_core, issue #161): evaluate constant shifts via
     Wp_qed_core_rocq.api_smp_shift_{lsl,lsr} to prevent Z.Overflow crashes. *)
  function
  | [e1;e2] -> begin match (F.repr e1), (F.repr e2) with
      | _, Logic.Kint c2 when Z.is_zero c2 -> e1
      | Logic.Kint c1, Logic.Kint c2 when Z.leq Z.zero c2 ->
        (* undefined when c2 is negative *)
        e_zint (safe_shift c1 c2)
      | Logic.Kint c1, _ when Z.is_zero c1 && is_positive ~strict:false e2 ->
        (* undefined when c2 is negative *)
        e1
      | _ -> raise Not_found
    end
  | _ -> raise Not_found

let smp_lnot = function
  | [e] -> begin match F.repr e with
      | Logic.Fun( f , [e] ) when f_lnot @= f ->
        (* ~~e ~> e *)
        e
      | Logic.Kint c1 -> eval_lnot_const c1
      | _ -> raise Not_found
    end
  | _ -> raise Not_found

(* -------------------------------------------------------------------------- *)
(* --- Comparison with L-AND / L-OR / L-NOT                              --- *)
(* -------------------------------------------------------------------------- *)

let smp_leq_improved f a b =
  ignore (match_fun f b) ;
  (* It must be an improved of [is_positive ~strict:false f(args)] *)
  (* a <= 0 && 0 <= f(args) *)
  if F.decide (F.e_leq a F.e_zero) && is_positive ~strict:false b
  then e_true
  else raise Not_found

let smp_leq_with_land a b =
  let es = match_fun !@f_land a in
  let a1,_ = match_list_head match_positive_or_null_integer es in
  if F.decide (F.e_leq (e_zint a1) b)
  then e_true
  else raise Not_found
(* Disabled rule :
   with Not_found ->
    (* a <= 0 && 0 <= (x&y) ==> a <= (x & y) *)
    smp_leq_improved f_land a b
*)

let smp_eq_with_land a b =
  let es = match_fun !@f_land a in
  try
    try
      let b1 = match_integer b in
      try (* (b1&~a2)!=0 ==> (b1==(a2&e) <=> false) *)
        let a2,_ = match_integer_extraction es in
        if Z.is_zero (Z.logand b1 (Z.lognot a2))
        then raise Not_found ;
        e_false
      with Not_found when b == e_minus_one ->
        (* -1==(a1&a2) <=> (-1==a1 && -1==a2) *)
        F.e_and (List.map (e_eq b) es)
    with Not_found -> introduction_bit_test_positive es b
  with Not_found ->
  try
    (* k>=0 & b1>=0 ==> (b1 & ((1 << k) -1) == b1 % (1 << k)  <==> true) *)
    let b1,b2 = match_mod b in
    let k = match_power2 b2 in
    (* note: a positive or null k is required
       by match_power2, match_power2_minus1 *)
    let k',_,es = match_power2_minus1_extraction es in
    if not ((is_positive ~strict:false b1) &&
            (F.decide (F.e_eq k k')) &&
            (F.decide (F.e_eq b1 (e_fun !@f_land es))))
    then raise Not_found ;
    F.e_true
  with Not_found ->
    (* k in {8,16,32,64} ==>
          ( (b1 & ((1 << k) -1) == to_cint_unsigned_bits(k, b1)  <==> true ) *)
    let iota,b1 = match_to_cint b in
    if Ctypes.signed iota then raise Not_found ;
    let n = Ctypes.i_bits iota in
    if n = 1 then
      (* rejects [to_bool()] that is not a modulo *)
      raise Not_found ;
    let k',_,es = match_power2_minus1_extraction es in
    let k' = match_integer k' in
    let k = Z.of_int n in
    if not ((Z.equal k k') &&
            (F.decide (F.e_eq b1 (e_fun !@f_land es))))
    then raise Not_found ;
    F.e_true

let smp_eq_with_lor a b =
  let b1 = match_integer b in
  let es = match_fun !@f_lor a in
  try (* b1==(a2|e) <==> (b1^a2)==(~a2&e) *)
    let a2,es = match_integer_extraction es in
    let k1 = Z.logxor b1 a2 in
    let k2 = Z.lognot a2 in
    e_eq (e_zint k1) (e_fun !@f_land [e_zint k2 ; e_fun !@f_lor es])
  with Not_found when b == e_zero ->
    (* 0==(a1|a2) <=> (0==a1 && 0==a2) *)
    F.e_and (List.map (e_eq b) es)

let smp_eq_with_lxor a b = (* b1==(a2^e) <==> (b1^a2)==e *)
  let b1 = match_integer b in
  let es = match_fun !@f_lxor a in
  try (* b1==(a2^e) <==> (b1^a2)==e *)
    let a2,es = match_integer_extraction es in
    let k1 = Z.logxor b1 a2 in
    e_eq (e_zint k1) (e_fun !@f_lxor es)
  with Not_found when b == e_zero  ->
    (* 0==(a1^a2) <=> (a1==a2) *)
    (match es with
     | e1::e2::[] -> e_eq e1 e2
     | e1::((_::_) as e22) -> e_eq e1 (e_fun !@f_lxor e22)
     | _ -> raise Not_found)
     | Not_found when b == e_minus_one ->
       (* -1==(a1^a2) <=> (a1==~a2) *)
       (match es with
        | e1::e2::[] -> e_eq e1 (e_fun !@f_lnot [e2])
        | e1::((_::_) as e22) -> e_eq e1 (e_fun !@f_lnot [e_fun !@f_lxor e22])
        | _ -> raise Not_found)

let smp_eq_with_lnot a b =
  let e = match_ufun !@f_lnot a in
  try (* b1==~e <==> ~b1==e *)
    let b1 = match_integer b in
    e_eq (eval_lnot_const b1) e
  with Not_found ->(* ~b==~e <==> b==e *)
    let b = match_ufun !@f_lnot b in
    e_eq e b

(* -------------------------------------------------------------------------- *)
(* --- Comparison with LSL / LSR                                         --- *)
(* -------------------------------------------------------------------------- *)

let eval_pow2_lsl k =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  if Z.lt k Z.zero || Z.gt k (Z.of_int 1024) then raise Not_found
  else WR.api_lsl Z.one k

let two_power_k k =
  eval_pow2_lsl k

let two_power_k_minus1 k =
  Z.pred (eval_pow2_lsl k)

(* Verified drop-in (WpQed_core, issues #158 & #160): pure top-level helpers
   routing sign-guarded lsl equality and comparison checks through Wp_qed_core_rocq. *)

let smp_eq_with_lsl_cst_sign e a1 b1 =
  match Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_smp_eq_with_lsl_cst
          (sign_val_of_term e) a1 b1 with
  | Some res -> F.e_bool res
  | None -> raise Not_found

let apply_lsl_cmp_action cmp a b p q = function
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_ZeroL -> cmp e_zero b
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_ZeroR -> cmp a e_zero
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_CmpBase -> cmp a b
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_CmpShiftLR -> cmp p q
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_CmpShiftRL -> cmp q p
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_ConstBool res -> F.e_bool res
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_ShiftR d ->
    cmp a (e_fun !@f_lsl [b; e_zint d])
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_ShiftL d ->
    cmp (e_fun !@f_lsl [a; e_zint d]) b
  | Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.LCA_NoSimp -> raise Not_found

let smp_eq_with_lsl_cst a0 b0 =
  let b1 = match_integer b0 in
  let es = match_fun !@f_lsl a0 in
  try (* looks at the sd arg of a0 *)
    let e,a2= match_positive_or_null_integer_arg2 es in
    if not (Z.is_zero (Z.logand b1 (two_power_k_minus1 a2)))
    then
      (* a2>=0 && 0!=(b1 & ((2**a2)-1)) ==> ( (e<<a2)==b1 <==> false ) *)
      e_false
    else
      (* a2>=0 && 0==(b1 & ((2**a2)-1)) ==> ( (e<<a2)==b1 <==> e==(b1>>a2) ) *)
      e_eq e (eval_lsr_const b1 a2)
  with Not_found -> (* looks at the fistt arg of a0 *)
    let a1,e= match_integer_arg1 es in
    smp_eq_with_lsl_cst_sign e a1 b1

let smp_cmp_with_lsl cmp a0 b0 =
  let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
  let op =
    if cmp == e_eq then W.LslCmpEq
    else if cmp == e_leq then W.LslCmpLeq
    else raise Not_found
  in
  let a, b, p, q, inp =
    if a0 == e_zero then
      let b, q = match_fun !@f_lsl b0 |> match_positive_or_null_arg2 in
      (e_zero, b, e_zero, q, W.LCI_ZeroL (sign_val_of_term q))
    else if b0 == e_zero then
      let a, p = match_fun !@f_lsl a0 |> match_positive_or_null_arg2 in
      (a, e_zero, p, e_zero, W.LCI_ZeroR (sign_val_of_term p))
    else
      let a, p = match_fun !@f_lsl a0 |> match_positive_or_null_arg2 in
      let b, q = match_fun !@f_lsl b0 |> match_positive_or_null_arg2 in
      let p_const = match F.repr p with Logic.Kint zp -> Some zp | _ -> None in
      let q_const = match F.repr q with Logic.Kint zq -> Some zq | _ -> None in
      let inp =
        W.LCI_Both
          (op, a == b, p == q, sign_val_of_term a,
           sign_val_of_term p, sign_val_of_term q, p_const, q_const)
      in
      (a, b, p, q, inp)
  in
  match inp with
  | W.LCI_Both (W.LslCmpLeq, true, false, sa, _, _, Some zp, Some zq) ->
    (match W.api_smp_cmp_with_lsl sa zp zq with
     | Some res -> F.e_bool res
     | None ->
       let act = W.api_smp_cmp_with_lsl_dispatch inp in
       apply_lsl_cmp_action cmp a b p q act)
  | _ ->
    let act = W.api_smp_cmp_with_lsl_dispatch inp in
    apply_lsl_cmp_action cmp a b p q act

let smp_eq_with_lsl a b =
  try smp_eq_with_lsl_cst a b
  with Not_found -> smp_cmp_with_lsl e_eq a b

let smp_leq_with_lsl a b =
  try smp_cmp_with_lsl e_leq a b
  with Not_found ->
    (* a <= 0 && 0 <= (x << y) ==> a <= (x << y) *)
    smp_leq_improved !@f_lsl a b

let smp_eq_with_lsr a0 b0 =
  try
    let b1 = match_integer b0 in
    let e,a2 = match_fun !@f_lsr a0 |> match_positive_or_null_integer_arg2 in
    (* (e>>a2) == b1 <==> (e&~((2**a2)-1)) == (b1<<a2)
       That rule is similar to
       e/A2 == b2 <==> (e/A2)*A2 == b2*A2) with A2==2**a2
       So, A2>0 and (e/A2)*A2 == e&~((2**a2)-1)
    *)
    (* build (e&~((2**a2)-1)) == (b1<<a2) *)
    e_eq
      (eval_lsl_const b1 a2)
      (e_fun !@f_land [eval_lnot_const (two_power_k_minus1 a2);e])
  with Not_found ->
    (* This rule takes into account several cases.
       One of them is
       (a>>p) == (b>>(n+p)) <==> (a&~((2**p)-1)) == (b>>n)&~((2**p)-1)
       That rule is similar to
       (a/P) == (b/(N*P)) <==> (a/P)*P == ((b/N)/P)*P
       with P==2**p, N=2**n, q=p+n.
       So, (a/P)*P==a&~((2**p)-1), b/N==b>>n, ((b/N)/P)*P==(b>>n)&~((2**p)-1) *)
    let a,p = match_fun !@f_lsr a0 |> match_positive_or_null_integer_arg2 in
    let b,q = match_fun !@f_lsr b0 |> match_positive_or_null_integer_arg2 in
    let n = Z.min p q in
    let a = if Z.lt n p then e_fun !@f_lsr [a;e_zint (Z.sub p n)] else a in
    let b = if Z.lt n q then e_fun !@f_lsr [b;e_zint (Z.sub q n)] else b in
    let m = F.e_zint (Z.lognot (two_power_k_minus1 n)) in
    e_eq (e_fun !@f_land [a;m]) (e_fun !@f_land [b;m])

let smp_leq_with_lsr x y =
  try
    let a,p = match_fun !@f_lsr y |> match_positive_or_null_integer_arg2 in
    (* p >= 0 ==> ( x <= (a >> p) <==> x * 2**p <= a ) *)
    let k = two_power_k p in
    e_leq (e_mul (e_zint k) x) a
  with Not_found ->
  try
    let a,p = match_fun !@f_lsr x |> match_positive_or_null_integer_arg2 in
    (* p >= 0 ==> ( (a >> p) <= y <==> a < (y + 1) * 2**p ) *)
    let k = two_power_k p in
    e_lt a (e_mul (e_add y e_one) (e_zint k))
  with Not_found ->
    (* x <= y && 0 <= (a&b) ==> x <= (a >> b)*)
    smp_leq_improved !@f_lsr x y


(* TODO[LC]: Rewriting at export *)
let _export_eq_with_land a b =
  let es = match_fun !@f_land a in
  if b == e_zero then
    let k,_,es = match_binop_one_extraction !@f_lsl es in
    (* e1 & ... & en & (1 << k) = 0   <==> !bit_test(e1 & ... & en, k) *)
    e_not (bitk k (e_fun !@f_land es))
  else raise Not_found

(* ACSL Semantics *)
type l_builtin = {
  f: lfun ;
  eq: (term -> term -> term) option ;
  leq: (term -> term -> term) option ;
  smp: term list -> term ;
}

let () =
  Context.register
    begin fun () ->
      begin
        let mk_builtin n f ?eq ?leq smp = n, { f ; eq; leq; smp } in

        let bi_lbit = mk_builtin "f_bit" !@p_bit_test smp_bitk_positive in
        let bi_lnot = mk_builtin "f_lnot" !@f_lnot ~eq:smp_eq_with_lnot smp_lnot ~leq:(smp_leq_improved !@f_lnot) in
        let bi_lxor = mk_builtin "f_lxor" !@f_lxor ~eq:smp_eq_with_lxor ~leq:(smp_leq_improved !@f_lxor)
            (smp2_fold !@f_lxor fold_lxor_consts) in
        let bi_lor  = mk_builtin "f_lor" !@f_lor  ~eq:smp_eq_with_lor ~leq:(smp_leq_improved !@f_lor)
            (smp2_fold !@f_lor  fold_lor_consts) in
        let bi_land = mk_builtin "f_land" !@f_land ~eq:smp_eq_with_land ~leq:smp_leq_with_land
            smp_land in
        let bi_lsl  = mk_builtin "f_lsl" !@f_lsl ~eq:smp_eq_with_lsl ~leq:smp_leq_with_lsl
            (smp_shift eval_shift_lsl) in
        let bi_lsr  = mk_builtin "f_lsr" !@f_lsr ~eq:smp_eq_with_lsr ~leq:smp_leq_with_lsr
            (smp_shift eval_shift_lsr) in

        List.iter
          begin fun (_name, { f; eq; leq; smp }) ->
            F.set_builtin f smp ;
            Option.iter (F.set_builtin_eq f) eq ;
            Option.iter (F.set_builtin_leq f) leq ;
          end
          begin [
            bi_lbit; bi_lnot;
            bi_lxor; bi_lor; bi_land;
            bi_lsl; bi_lsr;
          ] end ;

      end
    end

(* ACSL Semantics *)
let l_not a   = e_fun !@f_lnot [a]
let l_xor a b = e_fun !@f_lxor [a;b]
let l_or  a b = e_fun !@f_lor  [a;b]
let l_and a b = e_fun !@f_land [a;b]
let l_lsl a b = e_fun !@f_lsl [a;b]
let l_lsr a b = e_fun !@f_lsr [a;b]

(* C Code Semantics *)

(* we need a (forced) conversion to properly encode
   the semantics of C in terms of the semantics in Z(ACSL).
   Typically, lnot(128) becomes (-129), which must be converted
   to obtain an unsigned. *)

let mask_unsigned i m =
  if Ctypes.signed i then m else convert i m

let bnot i x   = mask_unsigned i (l_not x)
let bxor i x y = mask_unsigned i (l_xor x y)

let bor _i  = l_or  (* no needs of range conversion *)
let band _i = l_and (* no needs of range conversion *)
let blsl i x y = overflow i (l_lsl x y) (* mult. by 2^y *)
let blsr _i = l_lsr (* div. by 2^y, never overflow *)

(** Simplifiers *)
let dkey = Wp_parameters.register_category "is-cint-simplifier"

let c_int_bounds_ival f  =
  let (umin,umax) = Ctypes.bounds f in
  Ival.inject_range (Some umin) (Some umax)

let max_reduce_quantifiers = 1000

module IntDomain = struct
  type t = Ival.t Tmap.t
  let is_top_ival = Ival.equal Ival.top

  let top = Tmap.empty

  [@@@ warning "-32"]
  let pretty fmt (k,v) =
    Format.fprintf fmt "%a: %a" Lang.F.pp_term k Ival.pretty v

  [@@@ warning "-32"]
  let pretty_tbl fmt dom =
    Tmap.iter (fun k v ->
        Format.fprintf fmt "%a,@, " pretty (k,v))
      dom

  let find t dom = Tmap.find t dom

  let get t dom = try find t dom with Not_found -> Ival.top

  let narrow t v dom =
    if Ival.is_bottom v then
      (Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,v);
       raise Lang.Contradiction)
    else if is_top_ival v then dom
    else Tmap.change (fun _ v -> function
        | None -> Some v
        | (Some old) as old' ->
          let v = Ival.narrow v old in
          if Ival.is_bottom v then
            (Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,v);
             raise Lang.Contradiction)
          else if Ival.equal v old then old'
          else Some v) t v dom

  let add_with_bot t v dom =
    if is_top_ival v then dom else Tmap.add t v dom

  let add t v dom =
    if Ival.is_bottom v then
      (Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,v);
       raise Lang.Contradiction);
    add_with_bot t v dom

  let remove t dom = Tmap.remove t dom

  let assume_cmp =
    let module Local = struct
      type t = Integer of Ival.t | Term of Ival.t option
    end in fun cmp_str cmp t1 t2 dom -> (* Requires an int type for [t1,t2] *)
      let encode t = match Lang.F.repr t with
        | Kint z -> Local.Integer (Ival.inject_singleton z)
        | _ -> Local.Term (try Some (Tmap.find t dom) with Not_found -> None)
      in
      let term_dom = function
        | Some v -> v
        | None -> Ival.top
      in
      match encode t1, encode t2 with
      | Local.Integer cst1, Local.Integer cst2 -> (* assume cmp cst1 cst2 *)
        if Abstract_interp.False = Ival.forward_comp_int cmp cst1 cst2
        then
          (Wp_parameters.debug ~dkey "* Assume FALSE: %a %s %a@."
             pretty (t1,cst1) cmp_str pretty (t2,cst2);
           raise Lang.Contradiction);
        dom
      | Local.Term None, Local.Term None ->
        dom (* nothing can be collected *)
      | Local.Term opt1, Local.Integer cst2 ->
        let v1 = term_dom opt1 in
        add t1 (Ival.backward_comp_int_left cmp v1 cst2) dom
      | Local.Integer cst1, Local.Term opt2 ->
        let v2 = term_dom opt2 in
        let cmp_sym = Logic_utils.symmetric_relation cmp in
        add t2 (Ival.backward_comp_int_left cmp_sym v2 cst1) dom
      | Local.Term opt1, Local.Term opt2 ->
        let v1 = term_dom opt1 in
        let v2 = term_dom opt2 in
        let cmp_sym = Logic_utils.symmetric_relation cmp in
        add t1 (Ival.backward_comp_int_left cmp v1 v2)
          (add t2 (Ival.backward_comp_int_left cmp_sym v2 v1) dom)

  let assume_literal t dom = match Lang.F.repr t with
    | Eq(a,b)  when is_int a && is_int b ->
      assume_cmp "==" Req a b dom
    | Leq(a,b) when is_int a && is_int b ->
      assume_cmp "<=" Rle a b dom
    | Lt(a,b)  when is_int a && is_int b ->
      assume_cmp "<" Rlt a b dom
    | Fun(g,[a]) -> begin try
          let ubound =
            c_int_bounds_ival (is_cint g) (* may raise Not_found *) in
          narrow a ubound dom
        with Not_found -> dom
      end
    | Not p -> begin match Lang.F.repr p with
        | Fun(g,[a]) -> begin try (* just checks for a contraction *)
              let ubound =
                c_int_bounds_ival (is_cint g) (* may raise Not_found *) in
              let v = Tmap.find a dom (* may raise Not_found *) in
              if Ival.is_included v ubound then
                (Wp_parameters.debug ~dkey "* Assume FALSE: %a -> %a@."
                   Lang.F.pp_term t pretty (a,v);
                 raise Lang.Contradiction);
              dom
            with Not_found -> dom
          end
        | _ -> dom
      end
    | _ -> dom
end

let is_cint_simplifier =
  let reduce_bound ~add_bonus quant v tv dom t : term =
    (* Returns [new_t] such that [c_bind quant (alpha,t)]
                          equals [c_bind quant v (alpha,new_t)]
       under the knowledge that  [(not t) ==> (var in dom)].
       Note: [~add_bonus] has not effect on the correctness.
         It is a parameter that can be used in order to get better results.
       Bonus: Add additional hypothesis when we could deduce better constraint
       on the variable *)
    let module Tool = struct
      exception Stop
      exception Empty
      exception Unknown of Z.t
      type t = { when_empty: unit -> term;
                 add_hyp: term list -> term -> term;
                 when_true: bool ref -> unit;
                 when_false: bool ref -> unit;
                 when_stop: unit -> term;
               }
    end in
    let tools = Tool.(match quant with
        | Forall -> { when_empty=(fun () -> e_true);
                      add_hyp =(fun hyps t -> e_imply hyps t);
                      when_true=(fun bonus -> bonus := add_bonus);
                      when_false=(fun _ -> raise Stop);
                      when_stop=(fun () -> e_false);
                    }
        | Exists  ->{ when_empty= (fun () -> e_false);
                      add_hyp =(fun hyps t -> e_and (t::hyps));
                      when_true=(fun _ -> raise Stop);
                      when_false=(fun bonus -> bonus := add_bonus);
                      when_stop=(fun () -> e_true);
                    }
        | _ -> assert false)
    in
    if Vars.mem v (vars t) then try
        let bonus_min = ref false in
        let bonus_max = ref false in
        let dom = if Ival.cardinal_is_less_than dom max_reduce_quantifiers then
            (* try to reduce the domain when [var] is still in [t] *)
            let red reduced i () =
              match repr (QED.e_subst_var v (e_zint i) t) with
              | True -> tools.Tool.when_true reduced
              | False -> tools.Tool.when_false reduced
              | _ -> raise (Tool.Unknown i) in
            let min_bound = try Ival.fold_int (red bonus_min) dom ();
                raise Tool.Empty with Tool.Unknown i -> i in
            let max_bound = try Ival.fold_int_decrease (red bonus_max) dom ();
                raise Tool.Empty with Tool.Unknown i -> i in
            let red_dom = Ival.inject_range (Some min_bound) (Some max_bound) in
            Ival.narrow dom red_dom
          else dom
        in begin match Ival.min_and_max dom with
          | None, None -> t (* Cannot be reduced *)
          | Some min, None -> (* May be reduced to [min ...] *)
            if !bonus_min then tools.Tool.add_hyp [e_leq (e_zint min) tv] t
            else t
          | None, Some max -> (* May be reduced to [... max] *)
            if !bonus_max then tools.Tool.add_hyp [e_leq tv (e_zint max)] t
            else t
          | Some min, Some max ->
            if Z.equal min max then (* Reduced to only one value: min *)
              QED.e_subst_var v (e_zint min) t
            else if Z.lt min max then
              let h = if !bonus_min then [e_leq (e_zint min) tv] else []
              in
              let h = if !bonus_max then (e_leq tv (e_zint max))::h else h
              in tools.Tool.add_hyp h t
            else assert false (* Abstract_interp.Error_Bottom raised *)
        end
      with
      | Tool.Stop  -> tools.Tool.when_stop ()
      | Tool.Empty -> tools.Tool.when_empty ()
      | Abstract_interp.Error_Bottom -> tools.Tool.when_empty ()
      | Abstract_interp.Error_Top -> t
    else (* [alpha] is no more in [t] *)
    if Ival.is_bottom dom then tools.Tool.when_empty () else t
  in
  let module Polarity = struct
    type t = Pos | Neg | Both
    let flip = function | Pos -> Neg | Neg -> Pos | Both -> Both
    let from_bool = function | false -> Neg | true -> Pos
  end
  in object (self)

    val mutable domain : IntDomain.t = IntDomain.top

    method name = "Remove redundant is_cint"
    method copy = {< domain = domain >}

    method target _ = ()
    method fixpoint = ()

    method assume p =
      Lang.iter_consequence_literals
        (fun p -> domain <- IntDomain.assume_literal p domain) (Lang.F.e_prop p)

    method private simplify ~is_goal p =
      let pool = Lang.get_pool () in

      let reduce op var_domain base =
        let dom =
          match Lang.F.repr base with
          | Kint z -> Ival.inject_singleton z
          | _ ->
            try Tmap.find base domain
            with Not_found -> Ival.top
        in
        var_domain := Ival.backward_comp_int_left op !var_domain dom
      in
      let rec reduce_on_neg var var_domain t =
        match Lang.F.repr t with (* NB. [var] has an int type *)
        | _ when not (is_prop t) -> ()
        | Leq(a,b) when Lang.F.equal a var && is_int b ->
          reduce Rle var_domain b
        | Leq(b,a) when Lang.F.equal a var && is_int b ->
          reduce Rge var_domain b
        | Lt(a,b) when Lang.F.equal a var && is_int b ->
          reduce Rlt var_domain b
        | Lt(b,a) when Lang.F.equal a var  && is_int b ->
          reduce Rgt var_domain b
        | And l -> List.iter (reduce_on_neg var var_domain) l
        | Not p -> reduce_on_pos var var_domain p
        | _ -> ()
      and reduce_on_pos var var_domain t =
        match Lang.F.repr t with
        | Neq _ | Leq _ | Lt _ -> reduce_on_neg var var_domain (e_not t)
        | Imply (l,p) -> List.iter (reduce_on_neg var var_domain) l;
          reduce_on_pos var var_domain p
        | Or l -> List.iter (reduce_on_pos var var_domain) l;
        | Not p -> reduce_on_neg var var_domain p
        | _ -> ()
      in
      (* [~term_pol] gives the polarity of the term [t] from the top level.
                     That informs about how should be considered the quantifiers
                     of [t]
      *)
      let rec walk ~term_pol t =
        let walk_flip_pol t = walk ~term_pol:(Polarity.flip term_pol) t
        and walk_same_pol t = walk ~term_pol t
        and walk_both_pol t = walk ~term_pol:Polarity.Both t
        in
        match repr t with
        | _ when not (is_prop t) -> t
        | Bind((Forall|Exists),_,_) ->
          let ctx,t = e_open ~pool ~lambda:false t in
          let ctx_with_dom =
            List.map (fun ((quant,var) as qv)  -> match tau_of_var var with
                | Int ->
                  let tvar = (e_var var) in
                  let var_domain = ref Ival.top in
                  if quant = Forall
                  then reduce_on_pos tvar var_domain t
                  else reduce_on_neg tvar var_domain t;
                  domain <- IntDomain.add_with_bot tvar !var_domain domain;
                  qv, Some (tvar, var_domain)
                | _ -> qv, None) ctx
          in
          let t = walk_same_pol t in
          let f_close t = function
            | (quant,var), None -> e_bind quant var t
            | (quant,var), Some (tvar,var_domain) ->
              domain <- IntDomain.remove tvar domain;
              (* Bonus: Add additional hypothesis in forall when we could
                 deduce a better constraint on the variable *)
              let add_bonus = match term_pol with
                | Polarity.Both -> false
                | _ -> (term_pol=Polarity.Pos) = (quant=Forall)
              in
              e_bind quant var
                (reduce_bound ~add_bonus quant var tvar !var_domain t)
          in
          List.fold_left f_close t ctx_with_dom
        | Fun(g,[a]) ->
          (* Here we simplifies the cints which are redoundant *)
          begin try
              let ubound = c_int_bounds_ival (is_cint g) in
              let dom = (Tmap.find a domain) in
              if Ival.is_included dom ubound
              then e_true
              else t
            with Not_found -> t
          end
        | Imply (l1,l2) -> e_imply (List.map walk_flip_pol l1)
                             (walk_same_pol l2)
        | Not p -> e_not (walk_flip_pol p)
        | And _ | Or _ -> Lang.F.QED.f_map walk_same_pol t
        | _ ->
          Lang.F.QED.f_map ~pool ~forall:false ~exists:false
            walk_both_pol t
      in
      let walk_pred ~term_pol p =
        Lang.F.p_bool (walk ~term_pol (Lang.F.e_prop p))
      in
      walk_pred ~term_pol:(Polarity.from_bool is_goal) p

    method equivalent_exp (e : term) = e

    method weaker_hyp p =
      Wp_parameters.debug ~dkey "Rewrite Hyp: %a@." Lang.F.pp_pred p;
      let r = self#simplify ~is_goal:false p in
      if not (r == p) then
        Wp_parameters.debug ~dkey "Hyp rewritten into: %a@." Lang.F.pp_pred r;
      r

    method stronger_goal p =
      Wp_parameters.debug ~dkey "Rewrite Goal: %a@." Lang.F.pp_pred p;
      let r = self#simplify ~is_goal:true p in
      if not (r == p) then
        Wp_parameters.debug ~dkey "Goal rewritten into: %a@." Lang.F.pp_pred r;
      r

    method equivalent_branch p = p

    method infer = []
  end

(** Mask Simplifier **)

let dkey = Wp_parameters.register_category "mask-simplifier"

module Masks = struct
  (* There is a contradiction when [m.unset & m.set != 0] *)
  type t = { unset: Z.t ; (* Mask of the bits set to 1 *)
             set:Z.t      (* Mask of the bits set to 1 *)
           }

  exception Bottom
  let is_bottom v =
    not (Z.is_zero (Z.logand v.unset v.set))

  let is_top v =
    Z.is_zero v.unset && Z.is_zero v.set

  let is_one_set mask v =
    if is_bottom v then false
    else not (Z.is_zero (Z.logand mask v.set))

  let is_one_unset mask v =
    if is_bottom v then false
    else not (Z.is_zero (Z.logand mask v.unset))

  let is_all_set mask v =
    if is_bottom v then false
    else Z.equal mask (Z.logand mask v.set)

  let is_all_unset mask v =
    if is_bottom v then false
    else Z.equal mask (Z.logand mask v.unset)

  let is_equal_no_bottom {unset=u1; set=s1} {unset=u2; set=s2} =
    Z.equal u1 u2 && Z.equal s1 s2

  [@@@ warning "-32"]
  let is_equal v1 v2 =
    is_equal_no_bottom v1 v2 || (is_bottom v1 && is_bottom v2)

  let mk ~set ~unset = { unset ; set }

  let mk_exn ~set ~unset =
    let v = mk ~set ~unset in
    if is_bottom v then raise Bottom else v

  let of_integer z = mk ~set:z ~unset:(Z.lognot z)

  (* N.B. there is not a unique bottom value *)
  let a_bottom = mk ~set:Z.minus_one ~unset:Z.minus_one

  let top = mk ~set:Z.zero ~unset:Z.zero

  [@@@ warning "-32"]
  let pretty_mask fmt m =
    if Z.leq Z.zero m then Z.pretty_hex fmt m
    else Format.fprintf fmt "~%a" Z.pretty_hex (Z.lognot m)

  [@@@ warning "-32"]
  let pretty fmt v =
    if is_bottom v then Format.fprintf fmt "BOTTOM"
    else if is_top v then Format.fprintf fmt "TOP"
    else Format.fprintf fmt "set:%a unset:%a"
        pretty_mask v.set pretty_mask v.unset

  let rewrite eval ctx e =
    try
      let v = eval ctx e in  (* may raise Bottom *)
      if Z.equal v.set (Z.lognot v.unset)
      then e_zint v.set (* all bits are specified *)
      else e
    with Bottom -> e

  (** Eval functions
      should raise Bottom and never return a bottom *)

  let eval_not eval_exn ctx e =
    let v = eval_exn ctx e in (* may raise Bottom *)
    mk ~set:v.unset ~unset:v.set (* cannot build a bottom *)

  let neutral_land = mk ~set:(Z.minus_one) ~unset:Z.zero
  let eval_land eval_exn ctx es =
    List.fold_left (fun {set;unset} x ->
        let v = eval_exn ctx x in (* may raise Bottom *)
        mk ~set:(Z.logand v.set set) (* cannot build a bottom *)
          ~unset:(Z.logor v.unset unset))
      neutral_land es

  let neutral_lor = mk ~set:Z.zero ~unset:(Z.minus_one)
  let eval_lor eval_exn ctx es =
    List.fold_left (fun {set;unset} x ->
        let v = eval_exn ctx x in (* may raise Bottom *)
        mk ~set:(Z.logor v.set set) (* cannot build a bottom *)
          ~unset:(Z.logand v.unset unset))
      neutral_lor es

  let neutral_lxor = neutral_lor
  let eval_lxor eval_exn ctx es =
    let land4 a b c d =
      Z.logand (Z.logand a b) (Z.logand c d)
    in
    List.fold_left (fun {set;unset} x ->
        let v = eval_exn ctx x in (* may raise Bottom *)
        let lnot_set = Z.lognot set
        and lnot_unset = Z.lognot unset
        and v_lnot_set = Z.lognot v.set
        and v_lnot_unset = Z.lognot v.unset
        in
        mk ~set:(Z.logor (* cannot build a bottom *)
                   (land4 lnot_set unset v.set v_lnot_unset)
                   (land4 lnot_unset set v.unset v_lnot_set))
          ~unset:(Z.logor
                    (land4 lnot_set unset v.unset v_lnot_set)
                    (land4 lnot_unset set v.set v_lnot_unset)))
      neutral_lxor es

  let eval_lsr eval_exn ctx x n =
    try
      let n = match_positive_or_null_integer n in
      let v = eval_exn ctx x in (* may raise Bottom *)
      mk ~set:(Z.shift_right_z v.set n) (* cannot build a bottom *)
        ~unset:(Z.shift_right_z v.unset n)
    with Not_found -> top

  let eval_lsl eval_exn ctx x n =
    try
      let n = match_positive_or_null_integer n in
      let v = eval_exn ctx x in (* may raise Bottom *)
      mk ~set:(Z.shift_left_z v.set n) (* cannot build a bottom *)
        ~unset:(Z.shift_left_z v.unset n)
    with Not_found -> top

  let eval_to_cint eval_exn ctx iota e =
    if iota = Ctypes.CBool then
      raise Not_found ;
    let v = eval_exn ctx e in (* may raise Bottom *)
    let min,max = Ctypes.bounds iota in
    if not (Ctypes.signed iota) then
      (* The highest bits are unset *)
      mk ~set:(Z.logand v.set max) (* cannot build a bottom *)
        ~unset:(Z.logor v.unset (Z.lognot max))
    else (* Unsigned int type.
              So , [min = Z.lognot max] *)
      let sign_bit_mask = Z.succ max in
      if is_one_unset sign_bit_mask v then
        (* The sign bit is set to 0.
             So, the highest bits are unset *)
        mk ~set:(Z.logand v.set max) (* cannot build a bottom *)
          ~unset:(Z.logor v.unset min)
      else if is_one_set sign_bit_mask v then
        (* The sign bit is set to 1.
             So, the highest bits are set *)
        mk ~set:(Z.logor v.set min) (* cannot build a bottom *)
          ~unset:(Z.logand v.unset max)
      else
        (* The sign is unknown.
           So, the highest bits are unknown. *)
        mk ~set:(Z.logand v.set max) (* cannot build a bottom *)
          ~unset:(Z.logand v.unset max)

  (** Narrow *)

  (* may raise Bottom *)
  let narrow_exn ?(unset=Z.zero) ?(set=Z.zero) v =
    mk_exn ~unset:(Z.logor unset v.unset)
      ~set:(Z.logor set v.set)

  (** Reduce
      may raise Bottom *)

  let reduce_land reduce_exn ctx v es =
    try
      let k,es = match_list_head match_integer es in
      (* N.B. requires v<>bottom *)
      let unset = Z.logand
          (Z.logor v.set v.unset)
          (Z.logxor v.set k)
      in
      reduce_exn ctx (e_fun !@f_land es) { v with unset }
    with Not_found ->
      if Z.is_zero v.set then ctx else
        List.fold_left (fun ctx t ->
            (* bit(&ei... ,kv) ==> bit(ei,kv) *)
            reduce_exn ctx t { top with set = v.set })
          ctx es

  let reduce_lor reduce_exn ctx v es =
    try
      let k,es = match_list_head match_integer es in
      (* N.B. requires v<>bottom *)
      let set = Z.logand
          (Z.logor v.set v.unset)
          (Z.logxor v.set k)
      in
      reduce_exn ctx (e_fun !@f_lor es) { v with set }
    with Not_found ->
      if Z.is_zero v.unset then ctx else
        List.fold_left (fun ctx t ->
            (* !bit(|ei... ,kv) ==>!bit(ei,kv) *)
            reduce_exn ctx t { top with unset = v.unset })
          ctx es

  let reduce_lnot reduce_exn ctx v e =
    reduce_exn ctx e (mk ~set:v.unset ~unset:v.set)

  let reduce_to_cint reduce_exn ctx v iota e =
    if iota = Ctypes.CBool then raise Not_found ;
    (* The lowest bits can be reduced *)
    let mask = if not (Ctypes.signed iota) then
        snd (Ctypes.bounds iota)
      else
        let min,max = (Ctypes.bounds iota) in
        Z.sub max min
    in
    reduce_exn ctx e (mk ~set:(Z.logand mask v.set)
                        ~unset:(Z.logand mask v.unset))

  let reduce_lsr reduce_exn ctx v e n =
    try (* yes, that uses the opposite shift *)
      let n = match_positive_or_null_integer n in
      reduce_exn ctx e (mk ~set:(Z.shift_left_z v.set   n)
                          ~unset:(Z.shift_left_z v.unset n))
    with Not_found -> ctx

  let reduce_lsl narrow_exn t reduce_exn ctx v e n =
    try (* yes, that uses the opposite shift *)
      let n = match_positive_or_null_integer n in
      (* the lowest bits of the left shift have to be set *)
      let ctx = narrow_exn ctx t { top with unset = two_power_k_minus1 n } in
      reduce_exn ctx e (mk ~set:(Z.shift_right_z v.set n)
                          ~unset:(Z.shift_right_z v.unset n))
    with Not_found -> ctx

end

module MasksDomain = struct

  (* - the domain values never contains a bottom
     - the key is never a Kint term *)
  type t = Masks.t Tmap.t

  [@@@ warning "-32"]
  let pretty fmt (key,v) =
    Format.fprintf fmt "%a:%a"
      Lang.F.pp_term key Masks.pretty v

  [@@@ warning "-32"]
  let pretty_table fmt dom =
    Tmap.iter (fun k v -> Format.fprintf fmt "%a@," pretty (k,v)) dom

  let find t dom = Tmap.find t dom

  let get dom t =
    let r =
      match F.repr t with
      | Kint k -> Masks.of_integer k
      | _ -> try find t dom with Not_found -> Masks.top
    in
    Wp_parameters.debug ~dkey "- Get %a@." pretty (t,r);
    r

  (* N.B. Catches the Masks.Bottom raised during evaluations *)
  let eval ~level (ctx:t) t =
    let eval get_exn ctx e = (* may raise Masks.Bottom *)
      match F.repr e with
      | Kint set -> Masks.mk ~set ~unset:(Z.lognot set)
      | Fun(f,es) when f_land @= f -> Masks.eval_land get_exn ctx es
      | Fun(f,es) when f_lor @= f  -> Masks.eval_lor  get_exn ctx es
      | Fun(f,es) when f_lxor @= f -> Masks.eval_lxor get_exn ctx es
      | Fun(f,[e;n]) when f_lsr @= f -> Masks.eval_lsr get_exn ctx e n
      | Fun(f,[e;n]) when f_lsl @= f -> Masks.eval_lsl get_exn ctx e n
      | Fun(f,[e]) when f_lnot @= f -> Masks.eval_not get_exn ctx e
      | Fun(f,[e]) ->
        (try
           let iota = to_cint f in (* may raise Not_found *)
           Masks.eval_to_cint get_exn ctx iota e
         with Not_found -> Masks.top)
      | _ -> Masks.top
    in
    let eval_narrow_exn eval_subterm_exn ctx t =
      let ({Masks.set;unset} as v) =
        eval eval_subterm_exn ctx t  (* may raises Masks.Bottom *)
      in try
        let v = get ctx t in
        Masks.narrow_exn ~unset ~set v (* may raises Masks.Bottom *)
      with Not_found -> v
    in
    let rec eval_rec_exn ctx t = eval_narrow_exn eval_rec_exn ctx t in
    let r = try
        match level with
        | 0 -> eval get ctx t (* from what is in the table for the sub-terms *)
        | 1 -> (* 0 + narrowing from from what is in the table for the term *)
          eval_narrow_exn get ctx t
        | _ -> (* 1 + recursive *)
          eval_rec_exn ctx t
      with Masks.Bottom -> Masks.a_bottom
    in
    Wp_parameters.debug ~dkey "* Eval ~level:%d %a@." level pretty (t,r);
    r

  (* [narrow_exn ctx t v] is the only one low level way to extend the [ctx]
     domain map and the key [t] is always an {i int} term.
     May raise Lang.Contradiction. *)
  let narrow_exn ctx t (v:Masks.t) =
    if Masks.is_top v then ctx
    else if Masks.is_bottom v then
      (Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,v);
       raise Lang.Contradiction)
    else match F.repr t with
      | Kint _ -> ctx
      | _ ->
        Tmap.change (fun _ v -> function
            | None ->
              Wp_parameters.debug ~dkey "* Assume %a@." pretty (t,v);
              Some v
            | (Some old) as old' ->
              let v = try
                  Masks.narrow_exn ~unset:v.unset ~set:v.set old
                with Masks.Bottom ->
                  Wp_parameters.debug ~dkey "* Assume FALSE: %a@."
                    pretty (t,Masks.a_bottom);
                  raise Lang.Contradiction
              in
              (* there is no bottom values in the map domains *)
              if Masks.is_equal_no_bottom v old then old' (* no narrowing *)
              else
                (Wp_parameters.debug ~dkey "* Assume %a@." pretty (t,v);
                 Some v)) t v ctx

  (* may raise Lang.Contradiction *)
  let rec reduce ctx t (v:Masks.t) =
    Wp_parameters.debug ~dkey "- Reduce %a@." pretty (t,v);
    let ctx =
      if Masks.is_top v then ctx (* no possible reduction *)
      else if Masks.is_bottom v then
        (Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,v);
         raise Lang.Contradiction)
      else match F.repr t with
        | Fun(f,es) when f_land @= f -> Masks.reduce_land reduce ctx v es
        | Fun(f,es) when f_lor @= f -> Masks.reduce_lor reduce ctx v es
        | Fun(f,[e]) when f_lnot @= f -> Masks.reduce_lnot reduce ctx v e
        | Fun(f,[e;n]) when f_lsr @= f -> Masks.reduce_lsr reduce ctx v e n
        | Fun(f,[e;n]) when f_lsl @= f -> Masks.reduce_lsl narrow_exn t reduce ctx v e n
        | Fun(f,[e]) -> begin
            try
              let iota = to_cint f in (* may raise Not_found *)
              Masks.reduce_to_cint reduce ctx v iota e
            with Not_found -> ctx
          end
        | _ -> ctx
    in
    let v =
      let {Masks.set;unset} =
        (* level 1 est unnecessary since the narrowing is done just after,
           level 2 may give better results *)
        eval ~level:0 ctx t
      in
      try Masks.narrow_exn ~unset ~set v (* may raise Masks.Bottom *)
      with Masks.Bottom ->
        Wp_parameters.debug ~dkey "* Assume FALSE: %a@." pretty (t,Masks.a_bottom);
        raise Lang.Contradiction
    in
    narrow_exn ctx t v

  (* @raises [Lang.Contradiction] when [h] introduces a contradiction *)
  let assume ctx h = (* [rtx = assume ctx h] such that [h |- ctx ==> rtx] *)
    Wp_parameters.debug ~dkey "Intro %a@." Lang.F.pp_term h;
    try
      match F.repr h with
      | Fun(f,[x]) ->
        let iota = is_cint f in (* may raise Not_found *)
        if iota = Ctypes.CBool then raise Not_found ;
        if not (Ctypes.signed iota) then
          (* The uppest bits are unset *)
          let mask = snd (Ctypes.bounds iota) in
          reduce ctx x { Masks.top with unset =Z.lognot mask }
        else ctx
      | Fun(f,[x;k]) when p_bit_test @= f ->
        let k = match_positive_or_null_integer k in (* may raise Not_found *)
        if Z.leq Z.zero k then
          reduce ctx x { Masks.top with set = two_power_k k }
        else ctx
      | Not x -> begin match F.repr x with
          | Fun(f,[x;k]) when p_bit_test @= f ->
            let k = match_positive_or_null_integer k in
            if Z.leq Z.zero k then
              reduce ctx x { Masks.top with unset = two_power_k k }
            else ctx
          | _ -> ctx
        end
      | Eq(a,b) when is_int a && is_int b ->
        (* b may give a better constraint because it could be a constant *)
        let ctx = reduce ctx a (eval ~level:2 ctx b) in
        reduce ctx b (get ctx a)
      | _ -> ctx
    with Not_found -> ctx

end

let mask_simplifier =

  (* [r = rewrite_cst ctx e] such that [ctx |- e = r] *)
  let rewrite_cst ~highest ctx e =
    match F.repr e with
    | Kint _ -> e
    | Fun(f,[x;k]) when highest && p_bit_test @= f -> (* rewrites [bit_test(x,k)] *)
      (try let k = match_positive_or_null_integer k in (* may raise Not_found *)
         let v = MasksDomain.eval ~level:1 ctx x in
         let mask = two_power_k k in (* may raise Not_found *)
         if Masks.is_one_set mask v then
           (* [ctx] gives that the bit [k] of [x] is set *)
           e_true
         else if Masks.is_one_unset mask v then
           (* [ctx] gives that the bit [k] of [x] is unset *)
           e_false
         else
           (* note: does not rewrite [e] when is_bottom v
              because the polarity is unknown *)
           e
       with _ -> e)
    | Eq (a, b) when highest && is_int a && is_int b ->
      (try
         let b = match_integer b in (* may raise Not_found *)
         match F.repr a with
         | Fun(f,es) when f_land @= f ->
           (* [k & t == b] specifies some bits of [t] *)
           let k,es =
             match_list_head match_integer es (* may raise Not_found *)
           in
           if not (Z.is_zero (Z.logand b (Z.lognot k)))
           then (* [b] and [k] are such that the equality is false *)
             e_false
           else
             let set = b (* the bits of [t] that have to be set *)
             and unset = (* the bits of [t] that have to be unset *)
               Z.logand k (Z.lognot b)
             and v = (* the current bits of [t] *)
               try MasksDomain.find (e_fun !@f_land es) ctx
               with Not_found ->
                 Masks.eval_land (fun _ctx i -> i) ctx
                   (List.map (MasksDomain.eval  ~level:1 ctx) es)
             in
             if Masks.is_one_unset set v then
               (* Some bits of [t] that has to be set is unset *)
               e_false
             else if Masks.is_one_set unset v then
               (* Some bits of [t] that has to be unset is set *)
               e_false
             else if Masks.is_all_set set v
                  && Masks.is_all_unset unset v
             then (* The bits of [t] that have to be set are set &&
                     those that have to be unset are unset *)
               e_true
             else
               (* note: does not rewrite [e] when is_bottom v
                  because the polarity is unknown *)
               e
         | _ -> e
       with _ -> e)
    | _ when is_int e -> Masks.rewrite (MasksDomain.eval ~level:1) ctx e
    | _ -> e
  in

  let nary_op e f rewrite es = (* requires [e==f es] *)
    (* reuse the previous term when there is no rewriting *)
    let modified = ref false in
    let xs = List.map (fun e ->
        let x = rewrite e in
        if not (x==e) then modified := true;
        x) es
    in if !modified then f xs else e
  in

  (* [r = rewrite ctx e] such that [ctx |- e = r] *)
  let rewrite ~highest ctx e =
    let x =
      match F.repr e with
      | Fun(f,es) when f_land @= f ->
        let reduce unset x = match F.repr x with
          | Kint v -> F.e_zint (Z.logand (Z.lognot unset) v)
          | _ -> x
        and collect ctx unset_mask x = try
            let m = MasksDomain.eval ~level:1 ctx x in
            Z.logor unset_mask m.Masks.unset
          with Not_found -> unset_mask
        in
        let unset_mask = List.fold_left (collect ctx) Z.zero es in
        if Z.is_zero unset_mask then e
        else if Z.equal unset_mask Z.minus_one then e_zero
        else nary_op e (e_fun !@f_land) (reduce unset_mask) es
      | _ -> e
    in
    let x = rewrite_cst ~highest ctx x in
    if x == e then raise Not_found (* to try substitutions in the subterms *)
    else x

  in
  object

    (** Must be 2^n-1 *)
    val mutable masks : MasksDomain.t = Tmap.empty

    method name = "Rewrite bitwise masks"
    method copy = {< masks = masks >}

    method target _ = ()
    method infer = []
    method fixpoint = ()

    method assume p =
      Lang.iter_consequence_literals
        (fun p -> masks <- MasksDomain.assume masks p) (F.e_prop p)

    method equivalent_exp e =
      if Tmap.is_empty masks then e else
        (Wp_parameters.debug ~dkey "Rewrite Exp: %a@." Lang.F.pp_term e;
         let r = Lang.e_subst (rewrite ~highest:true masks) e in
         if not (r==e) then
           Wp_parameters.debug ~dkey "Exp rewritten into: %a@."
             Lang.F.pp_term r;
         r)

    method weaker_hyp p =
      if Tmap.is_empty masks then p else
        (Wp_parameters.debug ~dkey "Rewrite Hyp: %a@." Lang.F.pp_pred p;
         (* Does not rewrite [hyp] as much as possible. Any way, contradiction
            may be found later when [hyp] will be assumed *)
         let r = Lang.p_subst (rewrite ~highest:false masks) p in
         if not (r==p) then
           Wp_parameters.debug ~dkey "Hyp rewritten into: %a@."
             Lang.F.pp_pred r;
         r)

    method equivalent_branch p =
      if Tmap.is_empty masks then p else
        (Wp_parameters.debug ~dkey "Rewrite Branch: %a@." Lang.F.pp_pred p;
         let r = Lang.p_subst (rewrite ~highest:true masks) p in
         if not (r==p) then
           Wp_parameters.debug ~dkey "Branch rewritten into: %a@."
             Lang.F.pp_pred r;
         r)

    method stronger_goal p =
      if Tmap.is_empty masks then p else
        (Wp_parameters.debug ~dkey "Rewrite Goal: %a@." Lang.F.pp_pred p;
         let r = Lang.p_subst (rewrite ~highest:true masks) p in
         if not (r==p) then
           Wp_parameters.debug ~dkey "Goal rewritten into: %a@."
             Lang.F.pp_pred r;
         r
        )

  end

(* -------------------------------------------------------------------------- *)
