(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Eval
open Eva_ast
open Fc_internal_apron

let debug = false

let abort exclog =
  let open Manager in
  Self.fatal
    "Apron manager error : %a in function %a.@.%s"
    print_exc exclog.exn print_funid exclog.funid exclog.msg

let is_relevant_varinfo varinfo =
  not (Ast_types.C.is_volatile varinfo.Cil_types.vtype)
  && (true || not varinfo.vglob)

let is_relevant_lval lval = match lval.node with
  | Var varinfo, NoOffset -> is_relevant_varinfo varinfo
  | _ -> false

let rec contains_relevant_lval expr = match expr.node with
  | Lval lval -> is_relevant_lval lval
  | UnOp (_, e, _) | CastE (_, e) -> contains_relevant_lval e
  | BinOp (_, e1, e2, _) ->
    contains_relevant_lval e1 || contains_relevant_lval e2
  | _ -> false

let is_relevant expr = match expr.node with
  | Lval _ -> true
  | UnOp (_, e, _) | CastE (_, e) -> contains_relevant_lval e
  | BinOp (_, e1, e2, _) ->
    contains_relevant_lval e1 && contains_relevant_lval e2
  | _ -> false


(** All conversion functions may fail with this exception. *)
exception Out_of_Scope of string

(* -------------------------------------------------------------------------- *)
(*                         Conversion of integers                             *)
(* -------------------------------------------------------------------------- *)

(* Apron Scalar to Apron integer. *)
let scalar_to_mpzf = function
  | Scalar.Mpqf rational ->
    let num, den = Mpqf.to_mpzf2 rational in
    if Mpzf.cmp_int den 1 = 0 then num
    else raise (Out_of_Scope "scalar_to_mpzf rational")
  | Scalar.Float _ | Scalar.Mpfrf _ ->
    raise (Out_of_Scope "scalar_to_mpzf non integer")

let scalar_to_int s =
  if Scalar.is_infty s <> 0
  then None
  else match s with
    | Scalar.Mpqf q ->
      (* TODO: extract to Integer directly, without intermediate smaller type *)
      let i = int_of_float (Mpqf.to_float q) in
      if Scalar.equal_int s i then Some i
      else raise (Out_of_Scope "scalar_to_int rational")
    | Scalar.Float _ | Scalar.Mpfrf _->
      raise (Out_of_Scope "scalar_to_int non_integer")


(* -------------------------------------------------------------------------- *)
(*                Translation of the AST from Cil to Apron                    *)
(* -------------------------------------------------------------------------- *)

(* Rounding mode used in the file. [Rnd] corresponds to rounding in all
   directions. Only useful for floating-point values. *)
let round = Texpr1.Rnd

type integer_range = Eval_typ.integer_range = { i_bits: int; i_signed: bool }


let bounds_of_typ range =
  let bitsize = range.i_bits in
  let size = Mpz.init () in
  Mpz.ui_pow_ui size 2 bitsize;
  let size = Mpzf.of_mpz size in
  if range.i_signed
  then
    let half = Mpz.init () in
    Mpz.ui_pow_ui half 2 (bitsize - 1);
    let half = Mpzf.of_mpz half in
    Mpzf.neg half, Mpzf.sub_int half 1, size
  else
    Mpzf.of_int 0, Mpzf.sub_int size 1, size

(* Mapping from the names of the Apron variables to their range *)
module VarRanges =
  State_builder.Hashtbl(Datatype.String.Hashtbl)(Eval_typ.DatatypeIntegerRange)
    (struct
      let name = "Value.Apron_domain.VarRanges"
      let dependencies = [Ast.self] (* through the varinfos names and ids *)
      let size = 32
    end)

(* is [expr] guaranteed to (statically) fit within [range] *)
let expr_fits_in_range (expr: Texpr1.expr) range =
  let open Texpr1 in
  match expr with
  | Var v ->
    let name = Var.to_string v in
    let range_v = VarRanges.find name in
    Eval_typ.range_inclusion range_v range
  | Cst _ | Unop (_,_,_,_) | Binop (_,_,_,_,_) ->
    false (* TODO? Unclear whether those cases would add expressivity. *)

(* Auxiliary function for {!coerce} below. It normalizes [expr] in an expression
   that is guaranteed to fit within the integer type [range], or returns
   an interval covering the entire range.
   Algorithm from Verasco.
   See section 6.5 of the paper 'A Formally-Verified C Static Analyzer'. *)
let reduce eval expr range =
  if expr_fits_in_range expr range then expr
  else
    let interval = eval expr in
    if Interval.is_bottom interval then expr
    else
      let inf, sup, size = bounds_of_typ range in
      let top () =
        let coeff = Coeff.i_of_mpqf (Mpqf.of_mpz inf) (Mpqf.of_mpz sup) in
        Texpr1.Cst coeff
      in
      (* top intervals have bounds [-1/0; 1/0], standing for [-infty, +infty].
         Since the denominator is not 1, the translation will fail later in
         [scalar_to_mpzf]. Thus we should catch this case here. *)
      if Interval.is_top interval then begin
        if debug then Self.result ~current:true ~once:true
            "imprecise expr %a" Texpr1.print_expr expr;
        top ()
      end
      else
        try
          let min = scalar_to_mpzf interval.Interval.inf
          and max = scalar_to_mpzf interval.Interval.sup in
          (* #122 (ApronGlue_core): width is max - min, not min - max. *)
          if Mpzf.cmp (Mpzf.sub max min) size >= 0
          then top () (* [expr] covers more than [size]. Give up *)
          else
            (* [factor*size] is the amount by which we must shift [expr] *)
            let factor = Mpzf.fdiv_q (Mpzf.sub min inf) size in
            let shift = Mpzf.mul factor size in
            if Mpzf.cmp (Mpzf.sub max shift) sup > 0
            then top () (* [expr] overlaps on two ranges of [size] size.
                           Give up. *)
            else if Mpzf.cmp_int factor 0 = 0
            then expr (* Optimization *)
            else
              let coeff = Coeff.s_of_mpqf (Mpqf.of_mpz shift) in
              let e_coeff = Texpr1.Cst coeff in
              Texpr1.Binop (Texpr1.Sub, expr, e_coeff, Texpr1.Int, round)
        with Out_of_memory | Out_of_Scope _ -> top ()

(* [coerce eval typ texpr] returns a normalized apron expression [e] such that
   its evaluation in the mathematical world and its evaluation with machine
   number are equivalent. [eval] is the mathematical evaluation function.
   If overflows are not allowed for the type [typ], then [texpr = e]. *)
let coerce ?(cast=false) eval typ texpr =
  match Ast_types.C.unroll typ with
  | { tnode = (TInt ikind | TEnum { ekind = ikind }); tattr } ->
    let signed = Cil.isSigned ikind in
    if
      not cast
      && ((signed && Kernel.SignedOverflow.get ())
          || ((not signed) && Kernel.UnsignedOverflow.get ()))
    then
      texpr
    else
      let range = Eval_typ.ik_attrs_range ikind tattr in
      reduce eval texpr range
  | _ -> raise (Out_of_Scope "coerce not integer")


let translate_typ typ =
  match Ast_types.C.unroll_node typ with
  | TInt _ | TEnum _ -> Texpr1.Int
  | _ -> raise (Out_of_Scope "translate_typ not int")

let translate_binop = function
  | PlusA  -> Texpr1.Add
  | MinusA -> Texpr1.Sub
  | Mult   -> Texpr1.Mul
  | Div    -> Texpr1.Div
  | Mod    -> Texpr1.Mod
  | _ -> raise (Out_of_Scope "translate_binop unhandled")

let translate_relation expr typ (op: Cil_types.relation) =
  match op with
  | Rle ->
    let expr = Texpr1.unop Texpr1.Neg expr typ round in
    Tcons1.make expr Tcons1.SUPEQ
  | Rlt ->
    let expr = Texpr1.unop Texpr1.Neg expr typ round in
    Tcons1.make expr Tcons1.SUP
  | Rge -> Tcons1.make expr Tcons1.SUPEQ
  | Rgt -> Tcons1.make expr Tcons1.SUP
  | Req -> Tcons1.make expr Tcons1.EQ
  | Rneq -> Tcons1.make expr Tcons1.DISEQ

let translate_varinfo varinfo =
  if not (is_relevant_varinfo varinfo)
  then raise (Out_of_Scope "translate_varinfo irrelevant")
  else
    match Ast_types.C.unroll_node varinfo.vtype with
    | TInt ik | TEnum {ekind=ik} ->
      let id = "_" ^ string_of_int varinfo.vid in
      let name = varinfo.vname ^ id in
      let var = Var.of_string name in
      if not (VarRanges.mem name) then
        VarRanges.replace name (Eval_typ.ik_range ik);
      var
    | _ -> raise (Out_of_Scope "translate_varinfo not integer")

let translate_lval lval = match lval.node with
  | Var varinfo, NoOffset -> translate_varinfo varinfo
  | _ -> raise (Out_of_Scope "translate_lval not Var")

let translate_constant = function
  | CInt64 (i, _, _) -> begin
      try Coeff.s_of_int (Z.to_int i) (* TODO: skip OCaml int type *)
      with Z.Overflow | Failure _ -> raise (Out_of_Scope "translate_constant big int")
    end
  | _ -> raise (Out_of_Scope "translate_constant not integer")

(* Translation of expressions from cil to apron. *)
let rec translate_expr eval oracle expr = match expr.node with
  | Const cst -> Texpr1.Cst (translate_constant cst)
  | Lval lval -> Texpr1.Var (translate_lval lval)
  | UnOp (Neg, e1, typ) ->
    let e1' = translate_expr_linearize eval oracle e1 in
    Texpr1.(Unop (Neg, e1', translate_typ typ, round))
  | UnOp ((BNot | LNot), _, _) ->
    raise (Out_of_Scope "translate_expr bitwise unop")
  | BinOp (op, e1, e2, typ) ->
    let e1' = translate_expr_linearize eval oracle e1 in
    let e2' = translate_expr_linearize eval oracle e2 in
    let need_coercion = op = Mod || op = Div in
    let e1' = if need_coercion then coerce eval e1.typ e1' else e1' in
    let e2' = if need_coercion then coerce eval e2.typ e2' else e2' in
    let op' = translate_binop op in
    Texpr1.(Binop (op', e1', e2', translate_typ typ, round))
  | CastE (typ, e)->
    (* #118 (ApronGlue_core): coerce operand to its own type before target cast. *)
    let inner = translate_expr_linearize eval oracle e in
    let inner =
      match Ast_types.C.unroll e.typ with
      | { tnode = (TInt ik | TEnum { ekind = ik }); tattr } ->
        let r = Eval_typ.ik_attrs_range ik tattr in
        if Eva_v7_apron_glue.cast_needs_operand_coerce
             ~warn_signed:(Kernel.SignedOverflow.get ())
             ~warn_unsigned:(Kernel.UnsignedOverflow.get ())
             ~src_bits:r.i_bits ~src_signed:r.i_signed
        then coerce eval e.typ inner
        else inner
      | _ -> inner
    in
    coerce ~cast:true eval typ inner
  | AddrOf _ | StartOf _ | SizeOfArray _ ->
    raise (Out_of_Scope "translate_expr addr")
(* Expressions that cannot be translated by [translate_expr] are replaced
   using an oracle. Of course, this oracle must be sound!. If the oracle
   cannot find a suitable replacement, it can re-raise the expression. *)
and translate_expr_linearize eval oracle expr =
  try translate_expr eval oracle expr
  with Out_of_Scope _ as e -> oracle expr e

(* Express a cil expression into an apron constraint. *)
let rec constraint_expr eval oracle env expr positive =
  match expr.node with
  | UnOp (LNot, e, _) -> constraint_expr eval oracle env e (not positive)
  | BinOp ((Le|Ne|Eq|Gt|Lt|Ge as binop), e1, e2, typ) ->
    let e1' = translate_expr_linearize eval oracle e1 in
    let e2' = translate_expr_linearize eval oracle e2 in
    let e1'' = coerce eval e1.typ e1' in
    let e2'' = coerce eval e2.typ e2' in
    let typ = translate_typ (Ast_types.C.unroll typ) in
    let e = Texpr1.Binop (Texpr1.Sub, e1'', e2'', typ, round) in
    let expr = Texpr1.of_expr env e in
    let binop = Eva_ast.conv_relation binop in
    let binop =
      if positive then binop else Logic_utils.opposite_relation binop
    in
    translate_relation expr typ binop
  | _ -> raise (Out_of_Scope "constraint_expr not handled")

(* Expresses the constraint [expr ∈ interval] as an Apron constraint. *)
let constraint_reduction env expr interval =
  let coeff = Texpr1.Cst (Coeff.Interval interval) in
  let expr = Texpr1.(Binop (Sub, expr, coeff, Int, round)) in
  let texpr = Texpr1.of_expr env expr in
  Tcons1.make texpr Tcons1.EQ


let truncate_interval typ interval =
  match Ast_types.C.unroll typ with
  | { tnode = (TInt ikind | TEnum { ekind = ikind }); tattr } ->
    let range = Eval_typ.ik_attrs_range ikind tattr in
    (* #120 (ApronGlue_core): clamp only when overflow is forbidden (UB). *)
    if Eva_v7_apron_glue.overflow_forbidden
         ~warn_signed:(Kernel.SignedOverflow.get ())
         ~warn_unsigned:(Kernel.UnsignedOverflow.get ())
         ~bits:range.i_bits ~signed:range.i_signed
    then
      let inf, sup, _size = bounds_of_typ range in
      let inf = Scalar.of_mpqf (Mpqf.of_mpz inf)
      and sup = Scalar.of_mpqf (Mpqf.of_mpz sup) in
      let min = interval.Interval.inf and max = interval.Interval.sup in
      let min = if Scalar.cmp min inf < 0 then inf else min
      and max = if Scalar.cmp max sup > 0 then sup else max in
      Interval.of_scalar min max
    else
      interval
  | _ -> interval

(* TODO: avoid OCaml int type during conversion *)
let interval_to_ival interval =
  let inf = scalar_to_int interval.Interval.inf
  and sup = scalar_to_int interval.Interval.sup in
  let inf = Option.map Z.of_int inf
  and sup = Option.map Z.of_int sup in
  Some (Ival.inject_range inf sup)

let int_to_scalar positive = function
  | None -> Scalar.of_infty positive
  | Some integer -> Scalar.of_mpqf (Mpqf.of_string (Z.to_string integer))

let ival_to_interval = function
  | None -> Interval.top
  | Some ival ->
    (* #121 (ApronGlue_core): guard Ival.bottom against Error_Bottom. *)
    if Eva_v7_apron_glue.ival_is_bottom_for_apron (Ival.is_bottom ival) then
      Interval.bottom
    else
      let min, max = Ival.min_and_max ival in
      let min = int_to_scalar (-1) min and max = int_to_scalar 1 max in
      Interval.of_scalar min max


(* -------------------------------------------------------------------------- *)
(*                          Abstract Domain Functor                           *)
(* -------------------------------------------------------------------------- *)

module type Input = sig
  type t
  val manager: t Manager.t
  val name: string
end

module Make (Man : Input) = struct

  type state = Man.t Abstract1.t
  type value = Main_values.Interval.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.ival
  let location_dependencies = Main_locations.ploc

  let man = Man.manager

  let empty_env = Environment.make [||] [||]

  let top = Abstract1.top man empty_env
  let make_top env = Abstract1.top man env

  module D = Datatype.Make_with_collections (
    struct
      include Datatype.Undefined
      type t = state
      let name = Man.name
      let reprs = [top]
      let structural_descr = Structural_descr.t_unknown

      (* Abstract1.is_eq raises an error when the environments of the two
         states are incompatible. *)
      let equal a b =
        Environment.equal (Abstract1.env a) (Abstract1.env b)
        && Abstract1.is_eq man a b

      let hash = Abstract1.hash man

      (* #122 (ApronGlue_core): reconcile environments and use total
         antisymmetric comparison via Apron_glue_core.api_apron_box_compare. *)
      let compare a b =
        if equal a b then 0
        else
          let env1 = Abstract1.env a and env2 = Abstract1.env b in
          let a', b' =
            if Environment.equal env1 env2 then a, b
            else
              let env = Environment.lce env1 env2 in
              Abstract1.change_environment man a env false,
              Abstract1.change_environment man b env false
          in
          let cmp = compare (hash a') (hash b') in
          if cmp <> 0 then cmp
          else
            let vars, _ = Environment.vars (Abstract1.env a') in
            let extract_bounds st =
              Array.to_list
                (Array.mapi
                   (fun i v ->
                      let itv = Abstract1.bound_variable man st v in
                      let lo = Option.map Z.of_int (scalar_to_int itv.Interval.inf) in
                      let hi = Option.map Z.of_int (scalar_to_int itv.Interval.sup) in
                      (i, (lo, hi)))
                   vars)
            in
            let bc =
              Eva_v7_apron_glue.compare_box_bounds
                (extract_bounds a') (extract_bounds b')
            in
            if bc <> 0 then bc
            else Stdlib.compare (Format.asprintf "%a" Abstract1.print a')
                   (Format.asprintf "%a" Abstract1.print b')

      let rehash = Datatype.identity
      let copy = Abstract1.copy man
      let pretty = Abstract1.print

      let mem_project = Datatype.never_any_project
    end )
  include D

  let reconcile s1 s2 =
    let env1 = Abstract1.env s1 and env2 = Abstract1.env s2 in
    if Environment.equal env1 env2 then s1, s2
    else
      let env = Environment.lce env1 env2 in
      Abstract1.change_environment man s1 env false,
      Abstract1.change_environment man s2 env false

  let is_included s1 s2 =
    let s1, s2 = reconcile s1 s2 in
    Abstract1.is_leq man s1 s2

  let join s1 s2 =
    let s1, s2 = reconcile s1 s2 in
    Abstract1.join man s1 s2

  let widen _kf _stmt s1 s2 =
    let s1, s2 = reconcile s1 s2 in
    Abstract1.widening man s1 s2

  let narrow s1 s2 =
    let s1, s2 = reconcile s1 s2 in
    let s = Abstract1.meet man s1 s2 in
    if Abstract1.is_bottom man s then `Bottom else `Value s

  include Domain_builder.Complete
      (struct
        include D
        let name = Man.name
        let top = top
      end)

  let make_eval state =
    let env = Abstract1.env state in
    fun e ->
      let texp = Texpr1.of_expr env e in
      Abstract1.bound_texpr man state texp

  (* Meet the state with all the constraints. *)
  let meet_with_constraints env state constraints =
    let array = Tcons1.array_make env (List.length constraints) in
    List.iteri (fun i c -> Tcons1.array_set array i c) constraints;
    let st = Abstract1.meet_tcons_array man state array in
    if Abstract1.is_bottom man st then `Bottom else `Value st

  let _constraint_to_typ env state vars =
    let aux (var_apron, vi) =
      match Eval_typ.classify_as_scalar vi.Cil_types.vtype with
      | Some (Eval_typ.TSInt range) ->
        let inf, sup, _size = bounds_of_typ range in
        let inf = Scalar.of_mpqf (Mpqf.of_mpz inf)
        and sup = Scalar.of_mpqf (Mpqf.of_mpz sup) in
        let interval = Interval.of_scalar inf sup in
        let e = Texpr1.Var var_apron in
        constraint_reduction env e interval
      | _ -> assert false (* variable has been translated, and have int type *)
    in
    let constraints = List.map aux vars in
    meet_with_constraints env state constraints

  (* Constraining a variable to the bounds of its type does not seem useful
     anymore. *)
  let constraint_to_typ _env state _vars = state

  let dummy_oracle _ exn = raise exn

  let compute state expr =
    let top = `Value (None, None), Alarmset.all in
    if not (is_relevant expr)
    then top
    else
      try
        let eval = make_eval state in
        let oracle = dummy_oracle in
        let typ = expr.typ in
        let exp = coerce eval typ (translate_expr_linearize eval oracle expr) in
        let interval = eval exp in
        let interval = truncate_interval typ interval in
        let value =
          if Interval.is_bottom interval
          then `Bottom
          else `Value (interval_to_ival interval, None)
        in
        (* TODO: remove alarms if computation does not overflow *)
        value, Alarmset.all
      with
      | Out_of_Scope _ -> top
      (* May happen when evaluating an expression in the GUI, while the states
         of Apron have not been saved. In this case, we evaluate in the top
         apron state, whose environment raises the Failure exception. *)
      | Z.Overflow | Failure _ -> top

  let extract_expr ~oracle:_ _context state expr =
    compute state expr

  let extract_lval ~oracle:_ _context state lval _loc =
    let expr = Eva_ast.Build.lval lval in
    compute state expr

  let maybe_bottom state =
    if Abstract1.is_bottom man state
    then `Bottom
    else `Value state

  let forget_varinfo_list ~remove vars state =
    let env = state.Abstract1.env in
    let filter acc varinfo =
      try
        let apron_var = translate_varinfo varinfo in
        if Environment.mem_var env apron_var
        then (apron_var, varinfo) :: acc
        else acc
      with Out_of_Scope _ -> acc
    in
    let ok_vars = List.fold_left filter [] vars in
    let vars = Array.of_list (List.map fst ok_vars) in
    let state = Abstract1.forget_array man state vars false in
    if remove
    then
      let env = Environment.remove (Abstract1.env state) vars in
      Abstract1.change_environment man state env false
    else
      constraint_to_typ env state ok_vars

  let kill_bases bases state =
    let var_of_base base acc =
      try (Base.to_varinfo base) :: acc
      with Base.Not_a_C_variable -> acc
    in
    let vars = Base.Hptset.fold var_of_base bases [] in
    forget_varinfo_list ~remove:false vars state

  let kill_location loc state =
    let aux_ploc loc state =
      let bases = Addresses.Bits.get_bases loc.Locations.addr in
      match bases with
      | Base.SetLattice.Set set -> kill_bases set state
      | Base.SetLattice.Top  -> make_top (Abstract1.env state)
    in
    Precise_locs.fold aux_ploc loc state

  let enter_scope vars state =
    let cur_env = Abstract1.env state in
    let existing_vars, _ = Environment.vars cur_env in
    let existing_ids =
      Array.to_list (Array.map (fun v -> Hashtbl.hash (Var.to_string v)) existing_vars)
    in
    let translate acc varinfo =
      try
        let v = translate_varinfo varinfo in
        (Hashtbl.hash (Var.to_string v), v) :: acc
      with Out_of_Scope _ -> acc
    in
    let pairs = List.fold_left translate [] vars in
    let keep_ids =
      Eva_v7_apron_glue.env_filter_new_vars
        ~existing:existing_ids ~candidates:(List.map fst pairs)
    in
    let seen = Hashtbl.create 8 in
    let fresh_vars =
      List.filter_map
        (fun (id, v) ->
           let name = Var.to_string v in
           if List.mem id keep_ids
              && not (Environment.mem_var cur_env v)
              && not (Hashtbl.mem seen name)
           then (Hashtbl.add seen name (); Some v)
           else None)
        pairs
    in
    if fresh_vars = [] then state
    else
      let env = Environment.add cur_env (Array.of_list fresh_vars) [||] in
      Abstract1.change_environment man state env false

  let leave_scope _kf vars state =
    forget_varinfo_list ~remove:true vars state

  (* make an oracle for the translation Cil->Apron, using the valuation.
     Translate integer expressions that have been evaluated (which should
     be all of them if the translation is called on a source expression!)
     into Apron intervals. *)
  let make_oracle valuation =
    fun exp exn ->
    if Ast_types.C.is_integral exp.typ then
      match valuation.Abstract_domain.find exp with
      | `Value { value = { v = `Value itv } } ->
        let interval = ival_to_interval itv in
        Texpr1.Cst (Coeff.Interval interval)
      | _ -> raise exn
    else raise exn

  let update valuation state =
    let eval = make_eval state in
    let oracle = make_oracle valuation in
    let env = Abstract1.env state in
    (* Makes a list of apron constraints from a valuation:
       for each value marked as Reduced for an expression, creates the
       apron constraint [expression = value]. *)
    let gather_constraints exp record acc =
      if record.reductness = Reduced
      then
        try
          let expr = translate_expr_linearize eval oracle exp in
          let expr = coerce eval exp.typ expr in
          (* When the value is top or bottom, no constraint is expressible. *)
          let cons = record.value.v >>- fun ival ->
            let interval = ival_to_interval ival in
            if Interval.is_top interval
            then `Bottom
            else `Value (constraint_reduction env expr interval)
          in
          Bottom.List.add cons acc
        with Out_of_Scope _ -> acc
      else acc
    in
    let constraints = valuation.Abstract_domain.fold gather_constraints [] in
    if constraints = []
    then `Value state
    else meet_with_constraints env state constraints

  let assign ~pos:_ lvalue expr _value valuation state =
    update valuation state >>- fun state ->
    try
      let state =
        try
          let eval = make_eval state in
          let oracle = make_oracle valuation in
          let var = translate_lval lvalue.lval in
          let expr = expr in
          let exp = translate_expr_linearize eval oracle expr in
          let exp = coerce eval lvalue.lval.typ exp in
          let exp = Texpr1.of_expr (Abstract1.env state) exp in
          (* TODO: currently, all variables are present in the environment
             at all times. Change to a dynamic environment, in which new
             variables are added here, and removed when the scope changes. *)
          Abstract1.assign_texpr man state var exp None
        with
        | Out_of_Scope _ -> kill_location lvalue.lloc state
      in
      maybe_bottom state
    with Manager.Error exclog -> abort exclog


  let assume ~pos:_ exp bool valuation state =
    update valuation state >>- fun state ->
    try
      let env = Abstract1.env state in
      let eval = make_eval state in
      let oracle = make_oracle valuation in
      let cons = constraint_expr eval oracle env exp bool in
      let array = Tcons1.array_make env 1 in
      Tcons1.array_set array 0 cons;
      let state = Abstract1.meet_tcons_array man state array in
      maybe_bottom state
    with
    | Out_of_Scope _ -> `Value state

  let start_call ~pos:_ call recursion valuation state =
    if recursion <> None
    then
      Self.abort ~current:true
        "The binding to APRON domains does not support recursive calls.";
    update valuation state >>- fun state ->
    let eval = make_eval state in
    let oracle = make_oracle valuation in
    let process_argument (vars, acc) arg =
      try
        let env = Abstract1.env state in
        let var = translate_varinfo arg.formal in
        let vars = var :: vars in
        let acc =
          try
            (* #119 (ApronGlue_core): coerce call argument to formal parameter type. *)
            let exp = translate_expr_linearize eval oracle arg.concrete in
            let exp =
              match Ast_types.C.unroll arg.formal.vtype with
              | { tnode = (TInt ik | TEnum { ekind = ik }); tattr } ->
                let r = Eval_typ.ik_attrs_range ik tattr in
                if Eva_v7_apron_glue.start_call_needs_coerce
                     ~warn_signed:(Kernel.SignedOverflow.get ())
                     ~warn_unsigned:(Kernel.UnsignedOverflow.get ())
                     ~formal_bits:r.i_bits ~formal_signed:r.i_signed
                then coerce eval arg.formal.vtype exp
                else exp
              | _ -> exp
            in
            let texp = Texpr1.of_expr env exp in
            (var, texp) :: acc
          with Out_of_Scope _ -> acc
        in
        vars, acc
      with
      | Out_of_Scope _ -> (vars, acc)
    in
    let vars, list = List.fold_left process_argument ([], []) call.arguments in
    let env = Abstract1.env state in
    let vars_array = Array.of_list vars in
    let env = Environment.add env vars_array [||] in
    let vars, texprs = List.split list in
    let vars_array = Array.of_list vars
    and texprs_array = Array.of_list texprs in
    let state = Abstract1.change_environment man state env false in
    let state =
      Abstract1.assign_texpr_array man state vars_array texprs_array None
    in
    if Abstract1.is_bottom man state
    then `Bottom
    else `Value state

  let finalize_call ~pos:_ _call _recursion ~pre:_ ~post = `Value post

  let logic_assign _assigns location state = kill_location location state

  let empty () = top

  let enter_scope _kind vars state = enter_scope vars state

  let initialize_variable _lval _loc ~initialized:_ _init_value state = state

  (* TODO: use constraint_to_type? *)
  let initialize_variable_using_type _kind _varinfo state = state

  let relate _ _ = Base.SetLattice.top

  let overwrite bases ~on:state ~by:_ = kill_bases bases state
end


module Apron_Octagon = struct
  type t = Oct.t
  let manager = Oct.manager_alloc ()
  let name = "apron-octagon"
end

module Apron_Box = struct
  type t = Box.t
  let manager = Box.manager_alloc ()
  let name = "apron-box"
end

module Apron_Polka_Loose = struct
  type t = Polka.loose Polka.t
  let manager = Polka.manager_alloc_loose ()
  let name = "apron-polka-loose"
end
module Apron_Polka_Strict = struct
  type t = Polka.strict Polka.t
  let manager = Polka.manager_alloc_strict ()
  let name = "apron-polka-strict"
end
module Apron_Polka_Equalities = struct
  type t = Polka.equalities Polka.t
  let manager = Polka.manager_alloc_equalities ()
  let name = "apron-polka-equality"
end

(** Apron manager allocation changes the rounding mode. *)
let () = Floating_point.set_rounding_mode Nearest_even

let make (module Man: Input) =
  let module Domain = Make (Man) in
  let name = Man.name in
  let descr =
    "Binding to the " ^ Man.name ^ " domain of the Apron library. " ^
    "See https://antoinemine.github.io/Apron/doc/ for more details."
  in
  Abstractions.Domain.register ~name ~descr ~experimental:true ~priority:3
    (module Domain)

let octagon = make (module Apron_Octagon)
let box = make (module Apron_Box)
let polka_loose = make (module Apron_Polka_Loose)
let polka_strict = make (module Apron_Polka_Strict)
let polka_equality = make (module Apron_Polka_Equalities)

(* When the value abstraction contains both a cvalue and an interval
   component (coming currently from an Apron domain), reduce them from each
   other. If the Cvalue is not a scalar do nothing, because we do not
   currently use Apron for pointer offsets. *)
let reduce_apron_itv cvalue ival =
  match ival with
  | None -> begin
      try cvalue, Some (Cvalue.V.project_ival cvalue)
      with Cvalue.V.Not_based_on_null -> cvalue, ival
    end
  | Some ival ->
    try
      let ival' = Cvalue.V.project_ival cvalue in
      if Ival.is_int ival'
      then
        let reduced_ival = Ival.narrow ival ival' in
        let bounds_of iv =
          if Ival.is_bottom iv then (Some Z.one, Some Z.zero, Z.zero, Z.one)
          else
            let lo, hi, rem, modu = Ival.min_max_r_mod iv in
            (lo, hi, rem, modu)
        in
        if Ival.is_bottom reduced_ival
           || Eva_v7_apron_glue.reduce_apron_itv_is_bottom (bounds_of ival') (bounds_of ival)
        then Cvalue.V.bottom, None
        else
          let cvalue = Cvalue.V.inject_ival reduced_ival in
          cvalue, Some reduced_ival
      else cvalue, Some ival
    with Cvalue.V.Not_based_on_null -> cvalue, Some ival

let () =
  Abstractions.Reducer.register
    Main_values.CVal.key Main_values.Interval.key reduce_apron_itv
