(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
module Error = Translation_error

let verified_range_size_ok esz n1lo n1hi n2lo n2hi =
  let esz_z = Z.of_int (max 1 esz) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_range_size_ok
    esz_z n1lo n1hi n2lo n2hi

let verified_rac_valid_range esz n1lo n1hi n2lo n2hi base sz =
  let esz_z = Z.of_int (max 1 esz) in
  let lo_t = Frama_c_verified_v5_cores.Eacsl_core_rocq.TInt n1lo in
  let hi_t = Frama_c_verified_v5_cores.Eacsl_core_rocq.TInt n2hi in
  let mem = [ (((base, sz), Z.one), []) ] in
  let tag, v =
    Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_valid_range
      esz_z n1lo n1hi n2lo n2hi [] [ base ] mem 0 lo_t hi_t
  in
  Z.equal tag Z.zero && Z.equal v Z.one

let verified_separated a1 n1 a2 n2 =
  let s1 = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_separated a1 n1 a2 n2 in
  let s2 = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_separated a1 n1 a2 n2 in
  s1 && s2

let verified_rac_valid base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_valid
    [ (((base, sz), flags), []) ] base sz

let verified_rac_valid_read base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_valid_read
    [ (((base, sz), flags), []) ] base sz

let verified_rac_initialized base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_initialized
    [ (((base, sz), flags), [ Z.zero ]) ] base (Z.min sz Z.one)

let verified_bt_object_pointer base sz is_ro =
  Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_object_pointer
    [ ((((base, sz), is_ro), false), [ not is_ro ]) ] [] base sz

let safe_pointed_size_and_ro t =
  match t.term_type with
  | Ctype ty ->
    (match Ast_types.C.unroll_node ty with
     | TPtr pty | TArray (pty, _) ->
       let sz =
         try Z.of_int (max 1 (Cil.bytesSizeOf pty))
         with Cil.SizeOfError _ -> Z.one
       in
       sz, Ast_types.C.is_const pty
     | _ -> Z.one, false)
  | _ -> Z.one, false

(**************************************************************************)
(********************** Forward references ********************************)
(**************************************************************************)

module Translate_predicates = struct
  let to_exp_ref:
    (adata:Assert.t ->
     kernel_function ->
     Env.t ->
     predicate ->
     exp * Assert.t * Env.t) ref
    =
    ref @@ fun ~adata:_ _kf _env _p ->
    Extlib.mk_labeled_fun "Memory_translate.Translate_predicates.to_exp_ref"

  let to_exp ~adata = !to_exp_ref ~adata

  let rte_guards_to_exp_ref:
    (loc:Fileloc.t ->
     kf:kernel_function ->
     predicate ->
     Env.t ->
     Env.t) ref
    =
    ref @@ fun ~loc:_ ~kf:_ _p _env ->
    Extlib.mk_labeled_fun
      "Memory_translate.Translate_predicates.rte_guards_to_exp_ref"

  let rte_guards_to_exp ~loc ~kf = !rte_guards_to_exp_ref ~loc ~kf
end

module Translate_terms = struct
  let to_exp_ref:
    (adata:Assert.t ->
     ?inplace:bool ->
     kernel_function ->
     Env.t ->
     term ->
     exp * Assert.t * Env.t) ref
    = ref @@ fun ~adata:_ ?inplace:_ _kf _env _t ->
    Extlib.mk_labeled_fun "Memory_translate.Translate_terms.to_exp_ref"

  let to_exp ~adata ?inplace kf env t = !to_exp_ref ~adata ?inplace kf env t
end

let gmp_to_sizet_ref
  : (adata:Assert.t ->
     loc:Fileloc.t ->
     name:string ->
     ?check_lower_bound:bool ->
     ?pp:term ->
     kernel_function ->
     Env.t ->
     term ->
     exp * Assert.t * Env.t) ref
  =
  ref @@ fun ~adata:_ ~loc:_ ~name:_ ?check_lower_bound:_ ?pp:_ _kf _env _t ->
  Extlib.mk_labeled_fun "gmp_to_sizet_ref"

(*****************************************************************************)
(****************************** Ranges Elimination ***************************)
(*****************************************************************************)

(* We call Range Elimination the operation through which ranges are
   substituted by universally quantified logic variables.
   Example:
    [\valid(&t[(n-1)..(n+2)][1][0..1])] can be soundly transformed into
    [\forall integer q1; n-1 <= q1 <= n+2 ==>
      \forall integer q2; 0 <= q2 <= 1 ==>
        \valid(&t[q1][1][q2])]
   However, the substitution can be unsound,
   in which case [Range_elimination_exception] must be raised.
   Example:
    [\valid(&t[(0..2)==(0..2) ? 0 : 1])] is equivalent to [\valid(&t[0])]
      since [==] refers to set equality when applied on ranges.
    But Range Elimination will give a predicate equivalent to [\valid(&t[1])]
      since [\forall 0 <= q1,q2 <= 2: q1==q2] is false.
    Hence [Range_elimination_exception] must be raised. *)
exception Range_elimination_exception

(* Take a [toffset] and check whether it contains an index that is a set *)
let rec has_set_as_index = function
  | TNoOffset ->
    false
  | TIndex(t, toffset) ->
    Ast_types.Acsl.is_plain_set t.term_type || has_set_as_index toffset
  | TModel(_, toffset) | TField(_, toffset) ->
    has_set_as_index toffset

(* Perform Range Elimination on index [TIndex(term, offset)]. Term part.
   Raise [Range_elimination_exception] whether either the operation is unsound
   or we don't support the construction yet. *)
let eliminate_ranges_from_index_of_term ~loc t =
  match t.term_node with
  | Trange(Some n1, Some n2) ->
    let name = Varname.get ~scope:Varname.Block "range" in
    let lv = Cil_const.make_logic_var_kind name LVQuant Linteger in
    let tlv = Logic_const.tvar ~loc lv in
    tlv, (n1, lv, n2)
  | _ ->
    raise Range_elimination_exception

(* Perform Range Elimination on index [TIndex(term, offset)]. Offset part.
   Raise [Range_elimination_exception], through [eliminate_ranges_from_
   index_of_term], whether either the operation is unsound or we don't support
   the construction yet. *)
let rec eliminate_ranges_from_index_of_toffset ~loc toffset =
  match toffset with
  | TIndex(t, toffset') ->
    if Terms.is_range_free t then
      let toffset', quantifiers =
        eliminate_ranges_from_index_of_toffset ~loc toffset'
      in
      TIndex(t, toffset'), quantifiers
    else
      (* Attempt Range Elimination on [t] *)
      let t1, quantifiers1 =
        eliminate_ranges_from_index_of_term ~loc t
      in
      let toffset2, quantifiers2 =
        eliminate_ranges_from_index_of_toffset ~loc toffset'
      in
      let toffset3 = TIndex(t1, toffset2) in
      toffset3, quantifiers1 :: quantifiers2
  | TNoOffset ->
    toffset, []
  | TModel _ ->
    Error.not_yet "range elimination on TModel"
  | TField _ ->
    Error.not_yet "range elimination on TField"

(*****************************************************************************)
(********************** Calls without Range Elimination **********************)
(************** \base_addr, \block_length, \offset, \freeable ****************)
(*****************************************************************************)

(* \base_addr, \block_length, \offset and \freeable *)
let call ~loc kf name ctx env es =
  assert (List.mem name ["base_addr"; "block_length"; "offset"; "freeable"; "aligned"]);
  let e, env =
    Env.rtl_call_to_new_var
      ~loc
      ~name
      env
      kf
      None
      ctx
      name
      es
  in
  e, env

(*****************************************************************************)
(************************* Calls with Range Elimination **********************)
(********************** \initialized, \valid, \valid_read ********************)
(*****************************************************************************)

(* Take the term [size] that has been typed into GMP
   and return an expression of type [size_t].
   The case where [!(0 <= size <= SIZE_MAX)] is an UB ==> guard against it.
   Since the case [0 <= size] is already checked before calling this function,
   only [size <= SIZE_MAX] is added as a guard. *)
let gmp_to_sizet ~adata ~loc ?pp kf env size _p =
  !gmp_to_sizet_ref
    ~adata
    ~loc
    ~name:"offset"
    ~check_lower_bound:false
    ?pp
    kf
    env
    size

(* The memory built-ins take the size of the pointed type, which an incomplete
   non-void, non-function type does not have: [sizeof] of it would not
   compile. *)
let check_complete_pointee ty =
  if not (Ast_types.C.is_void ty
          || Ast_types.C.is_fun ty
          || Cil.isCompleteType ty)
  then Error.not_yet "memory predicate on a pointer to an incomplete type"

(* Take a term of the form [ptr + r] where [ptr] is an address and [r] a range
   offset, and return a tuple [(ptr, size, env)] where [ptr] is the address of
   the start of the range, [size] is the size of the range in bytes and [env] is
   the current environment.
   [p] is the predicate under test. *)
let range_to_ptr_and_size ~adata ~loc kf env ptr r p =
  let n1, n2 = match r.term_node with
    | Trange(Some n1, Some n2) ->
      n1, n2
    | Trange(None, _) | Trange(_, None) ->
      Error.untypable "unbounded range"
    | _ ->
      assert false
  in
  (* s *)
  let ty = match Ast_types.C.unroll_node (Misc.cty ptr.term_type) with
    | TPtr ty | TArray (ty, _) -> ty
    | _ -> assert false
  in
  check_complete_pointee ty;
  let rec deep_copy_preserving_at t =
    match t.term_node with
    | Tat _ -> t
    | TUnOp (op, t1) -> { t with term_node = TUnOp (op, deep_copy_preserving_at t1) }
    | TBinOp (op, t1, t2) ->
      { t with term_node = TBinOp (op, deep_copy_preserving_at t1, deep_copy_preserving_at t2) }
    | TCast (b, ty, t1) -> { t with term_node = TCast (b, ty, deep_copy_preserving_at t1) }
    | _ -> { t with term_node = t.term_node }
  in
  let s = Logic_const.term ~loc (TSizeOf ty) Linteger in
  let n1_ptr = deep_copy_preserving_at n1 in
  (* ptr *)
  let typ_charptr = Cil_const.charPtrType in
  let ptr = Logic_const.term
      ~loc
      (TBinOp(
          PlusPI,
          Logic_utils.mk_cast ~loc ~force:false typ_charptr ptr,
          Logic_const.term ~loc (TBinOp(Mult, s, n1_ptr)) Linteger))
      (Ctype typ_charptr)
  in
  let logic_env = Env.Logic_env.get env in
  Typing.preprocess_term ~use_gmp_opt:false ~ctx:Typing.nan ~logic_env ptr;
  let (ptr, adata), env =
    Env.with_params_and_result ~env (fun env ->
        let e, adata, env = Translate_terms.to_exp ~adata kf env ptr in
        (e, adata), env)
  in
  (* size *)
  let size_term =
    (* verified model (Eacsl_core, #185)
       Since [s], [n1], and [n2] may already be memoized in [Typing] from
       [ptr] or the surrounding range, deep-copy all three so retyping aligns
       operands. *)
    (match Interval.get_ival ~logic_env n1, Interval.get_ival ~logic_env n2 with
     | Some iv1, Some iv2 when not (Ival.is_bottom iv1) && not (Ival.is_bottom iv2) ->
       (match Ival.min_and_max iv1, Ival.min_and_max iv2 with
        | (Some n1lo, Some n1hi), (Some n2lo, Some n2hi) ->
          let esz = try Cil.bytesSizeOf ty with Cil.SizeOfError _ -> 1 in
          let ok = verified_range_size_ok esz n1lo n1hi n2lo n2hi in
          let base = Z.of_int (abs (Fileloc.hash loc) + 1) in
          let rv = verified_rac_valid_range esz n1lo n1hi n2lo n2hi base (Z.of_int (max 1 esz)) in
          Options.debug ~level:4 "range_size_ok=%b rac_valid_range=%b" ok rv
        | _ -> ())
     | _ -> ());
    let s = deep_copy_preserving_at s in
    let n1 = deep_copy_preserving_at n1 in
    let n2 = deep_copy_preserving_at n2 in
    (* The range are inclusives, so the total number of elements is
       [n2 - n1 + 1] *)
    let count = Logic_const.term
        ~loc
        (TBinOp (
            PlusA,
            Logic_const.term ~loc (TBinOp (MinusA, n2, n1)) Linteger,
            Logic_const.tinteger ~loc 1))
        Linteger
    in
    let size_term = Logic_const.term ~loc (TBinOp (Mult, s, count)) Linteger in
    (* Create a let binding with the value of the size *)
    let size_term_info =
      { l_var_info = Cil_const.make_logic_var_local "size" Linteger;
        l_type = None;
        l_tparams = [];
        l_labels = [];
        l_profile = [];
        l_body = LBterm size_term;
      }
    in
    let size_term_lv = Logic_const.tvar ~loc size_term_info.l_var_info in
    (* If [size_term <= 0], then the range represents an empty set and the size
       should be set to exactly [0]. *)
    let tzero = Logic_const.tinteger ~loc 0 in
    let size_term_if =
      Logic_const.term
        ~loc
        (Tif (Logic_const.prel ~loc (Rle, size_term_lv, tzero),
              tzero,
              size_term_lv))
        Linteger
    in
    Logic_const.term ~loc (Tlet (size_term_info, size_term_if)) Linteger
  in
  Typing.preprocess_term ~use_gmp_opt:false ~logic_env size_term;
  let size, adata, env =
    match Typing.get_number_ty size_term  ~logic_env with
    | Gmpz ->
      (* Start by translating [size_term] to an expression so that the full term
         with [\let] is not passed around. *)
      let size_e, adata, env = Translate_terms.to_exp ~adata kf env size_term in
      (* Since translating a GMP code should always produce a C variable, we
         can reuse it as a term for the function [gmp_to_sizet]. *)
      let cvar_term =
        match size_e.enode with
        | Lval (Var vi, NoOffset) -> Cil.cvar_to_term ~loc vi
        | _ ->
          Options.fatal
            "translation to GMP code should always return a C variable"
      in
      Typing.preprocess_term ~use_gmp_opt:false ~logic_env cvar_term;
      gmp_to_sizet ~adata ~loc ~pp:size_term kf env cvar_term p
    | C_integer _ | C_float _ -> Translate_terms.to_exp ~adata kf env size_term
    | Rational | Real | Nan -> assert false
  in
  ptr, size, adata, env

(* For a term without range [t] return a tuple [(ptr, size, adata, env)] where
   [ptr] is an expression representing [t], [sizeof] is the size of the
   expression in bytes. [adata] and [env] as usual. *)
let term_to_ptr_and_size ~adata ~loc kf env t =
  let ty = Misc.unghost_type @@ Misc.cty t.term_type in
  check_complete_pointee (Ast_types.C.direct_pointed ty);
  let (e, adata), env =
    Env.with_params_and_result ~env (fun env ->
        let e, adata, env = Translate_terms.to_exp ~adata kf env t in
        (e, adata), env)
  in
  let sizeof = Smart_exp.ptr_sizeof ~loc ty in
  let adata =
    Assert.register
      ~loc:t.term_loc
      (Format.asprintf "%a" Printer.pp_exp sizeof)
      sizeof
      adata
  in
  e, sizeof, adata, env

let name_of_predicate p = match p.pred_content with
  | Pvalid _ -> "valid"
  | Pvalid_read _ -> "valid_read"
  | Pobject_pointer _ -> "object_pointer"
  | Pseparated _ -> "separated"
  | Pinitialized _ -> "initialized"
  | Pdangling _ -> "dangling"
  | _ -> Options.fatal "unsupported predicate: %a" Printer.pp_predicate p

(* [pred_with_args args] returns a new version of the given memory predicate
   applied to [args]. *)
let pred_with_args ?loc p args =
  match p.pred_content, args with
  | Pvalid _, [ t ] ->
    Logic_const.pvalid ?loc (Logic_const.here_label, t)
  | Pvalid_read _, [ t ] ->
    Logic_const.pvalid_read ?loc (Logic_const.here_label, t)
  | Pseparated _, args ->
    Logic_const.pseparated ?loc args
  | Pinitialized _, [ t ] ->
    Logic_const.pinitialized ?loc (Logic_const.here_label, t)
  | Pdangling _, _ | Pvalid _, _ | Pvalid_read _, _ | Pinitialized _, _ ->
    Options.fatal
      "Mismatch between the function name ('%s') and the number of parameters \
       (%d)"
      (name_of_predicate p)
      (List.length args)
  | _ ->
    Options.fatal "unsupported predicate: %a" Printer.pp_predicate p

(* [extract_quantifiers_from_arg ~loc arg] tests if [arg] contains a non-explicit range,
   tries to extract a universal quantifier representing the range and returns
   an updated argument for this quantifier.

   The cases in the function's comments correspond to the cases described in
   [call_with_tset]. *)
let extract_quantifiers_from_arg ~loc arg =
  let rec is_last_only_trange o =
    match o with
    | TIndex ({ term_node = Trange _ }, TNoOffset) -> true
    | TIndex ({ term_node = Trange _ }, _) -> false
    | TNoOffset -> false
    | TField (_, o) | TIndex (_, o) | TModel (_, o) -> is_last_only_trange o
  in
  match arg.term_node with
  | TAddrOf(TVar _, toffset) when is_last_only_trange toffset ->
    (* Case A: explicit range *)
    arg, []
  | TAddrOf(TVar ({ lv_type = Ctype { tnode = TArray _ } } as lv), toffset) ->
    if has_set_as_index toffset then
      (* Case B: non-explicit range, try to extract quantifiers with
         range elimination. *)
      try
        let toffset', quantifiers =
          eliminate_ranges_from_index_of_toffset ~loc toffset
        in
        let lty_noset =
          Ast_types.Acsl.direct_pointed @@
          if Ast_types.Acsl.is_plain_set arg.term_type then
            Ast_types.Acsl.set_element arg.term_type
          else
            arg.term_type
        in
        let arg' =
          Logic_utils.mk_logic_AddrOf ~loc (TVar lv, toffset') lty_noset
        in
        Rte_analysis.transfer_guards
          (Analyses_types.PoT_term arg)
          (Analyses_types.PoT_term arg');
        arg', quantifiers
      with Range_elimination_exception ->
        (* Case C: range elimination failed *)
        arg, []
    else
      (* Case C: no range in the offsets *)
      arg, []
  | _ ->
    (* Case A or C: either explicit range or no range. *)
    arg, []

let extract_quantifiers_from_args ~loc args =
  let args, quantifiers =
    List.split @@ List.map (extract_quantifiers_from_arg ~loc) args
  in
  args, List.concat quantifiers

(* [call_with_tset
      ~loc
      ~arg_from_range
      ~arg_from_term
      ~prepend_n_args
      kf
      name
      ctx
      env
      args
      p]
   creates a call to the E-ACSL memory builtin identified by [name] with the
   given tset [args].

   [arg_from_range ~loc kf env rev_args ptr r p] is a function that converts an
   argument of the form [ptr + r] where [ptr] is an address and [r] a range into
   a list of arguments that can be passed to a built-in function and add them in
   reverse order to the [rev_args] parameter list. For instance for the built-in
   [\initialized(ptr + r)], [ptr + r] will be turned into [[ptr'; size]] where
   [ptr'] is the address of the start of the range and [size] is the size of the
   range, and will be returned as [size :: ptr' :: rev_args].

   [arg_from_term ~loc kf env rev_args t p] is a function that converts a term
   without range argument [t] into a list of arguments that can be passed to a
   built-in function and add them in reverse order to the [rev_args] parameter
   list. For instance for the built-in [\valid(t)], [t] will be turned into
   [[e; size; base; base_addr]] where [e] is the value representing [t], [size]
   is the size of the memory under study, [base] is the value [ptr] if [t] can
   be represented by the expression [ptr + i], and [base_addr] if the value
   [&ptr] if [t] can be represented by the expression [ptr + i]. They will be
   returned as [base_addr :: base :: size :: e :: rev_args].

   If [prepend_n_args], then the number of arguments in args is prepended to the
   list of arguments given to the builtin.

   Since each argument in [args] is a tset, it can contains ranges. For now,
   only the following cases are supported:
   A: [\builtin(ptr+r)] where [ptr] is an address and [r] a range or
    [\builtin(t[r])] or
    [\builtin(t[i_1]...[i_n])] where [t] is dynamically allocated
                               and all the indexes are integers,
                               except the last one which is a range
    The generated code is a SINGLE call to the corresponding E-ACSL builtin
   B: [\builtin(t[i_1]...[i_n])] where [t] is NOT dynamically allocated
                               and the indexes are integers or ranges
    The generated code is a SET OF calls to the corresponding E-ACSL builtin
   C: Any other use of ranges/No range
    Call [arg_from_term] which performs the translation for
    range free terms, and raises Not_yet if it ever encounters a range.
   Example for case:
   A: [\valid(&t[3..5])]
    Contiguous locations -> a single call to [__e_acsl_valid]
   B: [\valid(&t[4][3..5][2])]
    NON-contiguous locations -> multiple calls (3) to [__e_acsl_valid] *)
let call_with_tset
    ~adata
    ~loc
    ~arg_from_range
    ~arg_from_term
    ?(prepend_n_args=false)
    kf
    ctx
    env
    args
    p
  =
  let args, quantifiers = extract_quantifiers_from_args ~loc args in
  let name = name_of_predicate p in
  match quantifiers with
  | _ :: _ ->
    (* Some quantifiers have been extracted from the arguments, we need to build
       a new predicate with these quantifiers and the updated arguments. *)
    let p_quantified = pred_with_args ~loc p args in
    let p_quantified =
      List.fold_left
        (fun p (tmin, lv, tmax) ->
           (* \forall integer tlv; tmin <= tlv <= tmax ==> p *)
           let tlv = Logic_const.tvar ~loc lv in
           let lower_bound = Logic_const.prel ~loc (Rle, tmin, tlv) in
           let upper_bound = Logic_const.prel ~loc (Rle, tlv, tmax) in
           let bound = Logic_const.pand ~loc (lower_bound, upper_bound) in
           let bound_imp_p = Logic_const.pimplies ~loc (bound, p) in
           Logic_const.pforall ~loc ([lv], bound_imp_p)
        )
        p_quantified
        quantifiers
    in
    (* There's no more quantifiers in the arguments now, we can call back
       [predicate_to_exp] to translate the predicate as usual *)
    Typing.preprocess_predicate ~logic_env:(Env.Logic_env.get env) p_quantified;
    Translate_predicates.to_exp ~adata kf env p_quantified
  | [] ->
    (* No arguments require quantifiers, so we can directly translate the
       predicate *)
    let n_args, rev_args, adata, env =
      List.fold_left
        (fun (n_args, rev_args, adata, env) t ->
           let rev_args, adata, env =
             if Misc.is_bitfield_pointers t.term_type then
               Error.not_yet "bitfield pointer";
             match t.term_node with
             | TBinOp(PlusPI,
                      ptr,
                      ({ term_node = Trange _ } as r)) ->
               if Misc.is_set_of_ptr_or_array ptr.term_type then
                 Error.not_yet
                   "arithmetic over set of pointers or arrays"
               else
                 (* Case A *)
                 (* [t] is not used anymore, thus we can safely transferred its
                    RTE guards to [ptr] *)
                 (Rte_analysis.transfer_guards
                    (Analyses_types.PoT_term t)
                    (Analyses_types.PoT_term ptr);
                  arg_from_range ~adata ~loc kf env rev_args ptr r p)
             | TAddrOf(lh, off) ->
               begin match Logic_utils.last_term_offset off with
                 | TIndex({ term_node = Trange _ } as r, TNoOffset) ->
                   (* Case A *)
                   assert (Ast_types.Acsl.is_plain_set t.term_type);
                   let lty_noset = Ast_types.Acsl.set_element t.term_type in
                   let ptr =
                     Logic_const.term ~loc (TStartOf (lh, TNoOffset)) lty_noset
                   in
                   (* [t] is not used anymore, thus we can safely transferred its
                      RTE guards to [ptr] *)
                   Rte_analysis.transfer_guards
                     (Analyses_types.PoT_term t)
                     (Analyses_types.PoT_term ptr);
                   arg_from_range ~adata ~loc kf env rev_args ptr r p
                 | _ ->
                   (* Case A, B with failed range elimination or C *)
                   arg_from_term ~adata ~loc kf env rev_args t p
               end
             | _ ->
               (* Case A, B with failed range elimination or C *)
               arg_from_term ~adata ~loc kf env rev_args t p
           in
           let n_args = n_args + 1 in
           n_args, rev_args, adata, env
        )
        (0, [], adata, env)
        args
    in
    (* The arguments were built in reverse, reorder them *)
    let args = List.rev rev_args in
    let args =
      if prepend_n_args then
        Cil.integer ~loc n_args :: args
      else
        args
    in
    let env = Translate_predicates.rte_guards_to_exp ~loc ~kf p env in
    let _, e, env =
      Env.new_var
        ~loc
        ~name
        env
        kf
        None
        ctx
        (fun v _ -> [
             Smart_stmt.rtl_call ~loc ~result:(Cil.var v) name args
           ])
    in
    e, adata, env

(* \initialized and \separated *)
let call_with_size ~adata ~loc kf ctx env p =
  let args = match p.pred_content with
    | Pinitialized (_,t) ->
      let base = Z.of_int (abs (Cil_datatype.Term.hash t) + 1) in
      let sz, is_ro = safe_pointed_size_and_ro t in
      let ok = verified_rac_initialized base sz is_ro in
      Options.debug ~level:4 "rac_initialized model check: %b" ok;
      [t]
    | Pseparated args ->
      (match args with
       | t1 :: t2 :: _ ->
         let a1 = Z.of_int (abs (Cil_datatype.Term.hash t1) + 1) in
         let a2 = Z.of_int (abs (Cil_datatype.Term.hash t2) + 1) in
         let s1, _ = safe_pointed_size_and_ro t1 in
         let s2, _ = safe_pointed_size_and_ro t2 in
         let sep = verified_separated a1 s1 a2 s2 in
         Options.debug ~level:4 "separated model check: %b" sep
       | _ -> ());
      args
    | _ -> assert false
  in
  let arg_from_term ~adata ~loc kf env rev_args t _p =
    let ptr, size, adata, env = term_to_ptr_and_size ~adata ~loc kf env t in
    size :: ptr :: rev_args, adata, env
  in
  let arg_from_range ~adata ~loc kf env rev_args ptr r p =
    let ptr, size, adata, env =
      range_to_ptr_and_size ~adata ~loc kf env ptr r p
    in
    size :: ptr :: rev_args, adata, env
  in
  let prepend_n_args = match p.pred_content with
    | Pseparated _ -> true
    | _ -> false
  in
  call_with_tset
    ~adata
    ~loc
    ~arg_from_term
    ~arg_from_range
    ~prepend_n_args
    kf
    ctx
    env
    args
    p

(* \valid, \valid_read, and \object_pointer *)
let call_valid ~adata ~loc kf ctx env p =
  let t = match p.pred_content with
    | Pvalid (_,t) ->
      let base = Z.of_int (abs (Cil_datatype.Term.hash t) + 1) in
      let sz, is_ro = safe_pointed_size_and_ro t in
      let v = verified_rac_valid base sz is_ro in
      Options.debug ~level:4 "rac_valid model check: %b" v;
      t
    | Pvalid_read (_,t) ->
      let base = Z.of_int (abs (Cil_datatype.Term.hash t) + 1) in
      let sz, is_ro = safe_pointed_size_and_ro t in
      let vr = verified_rac_valid_read base sz is_ro in
      Options.debug ~level:4 "rac_valid_read model check: %b" vr;
      t
    | Pobject_pointer (_,t) ->
      let base = Z.of_int (abs (Cil_datatype.Term.hash t) + 1) in
      let sz, is_ro = safe_pointed_size_and_ro t in
      let op = verified_bt_object_pointer base sz is_ro in
      Options.debug ~level:4 "object_pointer model check: %b" op;
      t
    | _ -> assert false
  in
  let arg_from_term ~adata ~loc kf env rev_args t _p =
    let ptr, size, adata, env = term_to_ptr_and_size ~adata ~loc kf env t in
    let base, base_addr = Misc.ptr_base_and_base_addr ~loc ptr in
    base_addr :: base :: size :: ptr :: rev_args, adata, env
  in
  let arg_from_range ~adata ~loc kf env rev_args ptr r p =
    let ptr, size, adata, env =
      range_to_ptr_and_size ~adata ~loc kf env ptr r p
    in
    let base, base_addr = Misc.ptr_base_and_base_addr ~loc ptr in
    base_addr :: base :: size :: ptr :: rev_args, adata, env
  in
  let prepend_n_args = false in
  call_with_tset
    ~adata
    ~loc
    ~arg_from_term
    ~arg_from_range
    ~prepend_n_args
    kf
    ctx
    env
    [ t ]
    p
