(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* Syntactic substitution of globals, defined with the attribute 'const', with
   respective initializers. *)

open Cil_types
open Cil_datatype

let replace_by_zero exp =
  match Ast_types.C.unroll_node (Cil.typeOf exp) with
  | TInt ikind | TEnum { ekind = ikind } ->
    Cil.ChangeTo (Cil.kinteger ~loc:exp.eloc ikind 0)
  | TFloat fkind ->
    Cil.ChangeTo (Cil.kfloat ~loc:exp.eloc fkind 0.)
  | _ ->
    Cil.SkipChildren

let rec is_volatile_deep t =
  let t = Ast_types.C.unroll t in
  Ast_types.C.is_volatile t
  || match t.tnode with
     | TArray (elt, _) -> is_volatile_deep elt
     | _ -> false

(* Verified const-global substitution eligibility via Cil_core_rocq.subst (#203, #204).
   A read of a global is eligible for substitution only when the object is const,
   non-volatile, and every array index along [offset] is a constant within the
   declared array dimension bounds. *)
let can_substitute_global_read (typ: typ) (offset: offset) : bool =
  let module CC = Frama_c_verified_non_eva_cores.Cil_core_rocq in
  let is_const = Ast_types.C.is_const typ in
  let is_vol = is_volatile_deep typ in
  let normalize_dim dim_len_opt idx_rexp =
    match dim_len_opt, idx_rexp with
    | Some n, CC.RConst iv when Z.gt n Z.zero ->
      if Z.leq n (Z.of_int 4096) then
        Z.to_int n, CC.RConst iv
      else
        let scaled =
          if Z.lt iv Z.zero then iv
          else if Z.lt iv n then Z.zero
          else Z.one
        in
        1, CC.RConst scaled
    | Some _, CC.RVar _ -> 1, idx_rexp
    | _, _ -> 0, idx_rexp
  in
  let rec collect_dims cur_typ cur_off =
    let cur_typ = Ast_types.C.unroll cur_typ in
    match cur_off with
    | NoOffset -> [ normalize_dim (Some Z.one) (CC.RConst Z.zero) ]
    | Index (idx_exp, rest_off) ->
      (match cur_typ.tnode with
       | TArray (elt_typ, len_opt) ->
         let dim_len_opt =
           match len_opt with
           | None -> None
           | Some e -> Cil.constFoldToInt e
         in
         let idx_rexp =
           match Cil.constFoldToInt idx_exp with
           | Some iv -> CC.RConst iv
           | None -> CC.RVar 0
         in
         normalize_dim dim_len_opt idx_rexp :: collect_dims elt_typ rest_off
       | _ -> [ (0, CC.RVar 0) ])
    | Field _ -> [ (0, CC.RVar 0) ]
  in
  let dims = collect_dims typ offset in
  let rec build idx gs_acc prev_expr = function
    | [] -> List.rev gs_acc, Option.value ~default:(CC.RVar 0) prev_expr
    | [ (len, idx_rexp) ] ->
      let gl : CC.cglobal =
        { cg_const = is_const; cg_volatile = is_vol;
          cg_init = List.init len (fun _ -> Z.zero) }
      in
      let expr =
        match prev_expr, idx_rexp with
        | None, _ -> CC.RRead (idx, idx_rexp)
        | Some pe, CC.RConst _ -> CC.RRead (idx, pe)
        | Some _, _ -> CC.RRead (idx, idx_rexp)
      in
      List.rev (gl :: gs_acc), expr
    | (len, idx_rexp) :: ((_, next_rexp) :: _ as rest) ->
      let next_val =
        match next_rexp with
        | CC.RConst v -> v
        | _ -> Z.zero
      in
      let gl : CC.cglobal =
        { cg_const = is_const; cg_volatile = is_vol;
          cg_init = List.init len (fun _ -> next_val) }
      in
      let expr =
        match prev_expr, idx_rexp with
        | None, _ -> CC.RRead (idx, idx_rexp)
        | Some pe, CC.RConst _ -> CC.RRead (idx, pe)
        | Some _, _ -> CC.RRead (idx, idx_rexp)
      in
      build (idx + 1) (gl :: gs_acc) (Some expr) rest
  in
  let gs, expr = build 0 [] None dims in
  match CC.subst gs expr with
  | CC.RConst _ -> true
  | _ -> false

class constGlobSubstVisitorClass : Cil.cilVisitor = object
  inherit Cil.nopCilVisitor

  val vi_to_init_opt = Varinfo.Hashtbl.create 7

  (* Visit globals and register only the association between globals with attribute
     'const' and respective initializers. *)
  method! vglob g =
    let rec is_arithmetic_type t =
      match t.tnode with
      | TArray (typ, _) -> is_arithmetic_type typ
      | TInt _ | TFloat _ | TEnum _ -> true
      | _ -> false
    in
    match g with
    | GVar (vi, _, _) ->
      (* Register in [vi_to_init_opt] the association between [vi] and its
         initializer [init_opt]. The latter is assumed to be an expression of
         literal constants only, as the lvals originally appearing in it have
         been substituted by the respective initializers in method [vexpr]. *)
      let register = function
        | GVar (vi, { init = init_opt }, _loc) as g ->
          Varinfo.Hashtbl.add vi_to_init_opt vi init_opt;
          g
        | _ ->
          (* Cannot happen as we treat only [GVar _] cases in the outer
             pattern matching. *)
          assert false
      in
      let typ = Ast_types.C.unroll_deep vi.vtype in
      if is_arithmetic_type typ && can_substitute_global_read typ NoOffset
      then Cil.ChangeDoChildrenPost ([g], List.map register)
      else Cil.DoChildren
    | GFun _ -> Cil.DoChildren
    | _ -> Cil.SkipChildren

  (* Visit expressions and replace lvals, with a registered varinfo in
     [vi_to_init_opt], with respective initializing constant expressions. *)
  method! vexpr e =
    let loc = e.eloc in
    match e.enode with
    | Lval (Var vi, (NoOffset | Index _ as offset)) ->
      (* Support for variables and array, on arithmetic types only. *)
      begin match Varinfo.Hashtbl.find vi_to_init_opt vi with
        | None ->
          let offset = Cil.constFoldOffset true offset in
          let typ = Ast_types.C.unroll_deep vi.vtype in
          if can_substitute_global_read typ offset then
            (* Since [vi] is a non-volatile const global and [offset] is
               constant and in bounds, replace with the implicit zero. *)
            replace_by_zero e
          else
            Cil.DoChildren
        | Some init ->
          let offset = Cil.constFoldOffset true offset in
          let typ = Ast_types.C.unroll_deep vi.vtype in
          if not (can_substitute_global_read typ offset) then
            Cil.DoChildren
          else
          let rec find_replace current_offset current_init current_newexp =
            match current_init with
            | SingleInit si ->
              if Cil_datatype.OffsetStructEq.equal offset current_offset
              then Cil.ChangeTo (Cil.new_exp ~loc si.enode)
              else current_newexp
            | CompoundInit (ct, initl) ->
              (* We are dealing with an array: recursively [find_replace] among
                 its initializers. *)
              Cil.foldLeftCompound
                ~implicit:true
                ~doinit:(fun coffset cinit _ acc ->
                    find_replace
                      (Cil.addOffset coffset current_offset)
                      cinit
                      acc)
                ~ct
                ~initl
                ~acc:current_newexp
          in
          (match init, offset with
           | CInit i,_ -> find_replace NoOffset i Cil.DoChildren
           | StrInit (Str s), Index (i,NoOffset) ->
             let l = Z.of_int (String.length s) in
             (match Cil.constFoldToInt i with
              | Some z when Z.leq Z.zero z && Z.lt z l ->
                let c = s.[Z.to_int z] in
                Cil.ChangeTo (Cil.new_exp ~loc (Const (CChr c)))
              | Some z when Z.equal z l ->
                Cil.ChangeTo (Cil.new_exp ~loc (Const (CChr '\000')))
              | Some _ | None -> Cil.DoChildren
             )
           | StrInit (Wstr l), Index(i,NoOffset) ->
             let len = Z.of_int (List.length l) in
             (match Cil.constFoldToInt i with
              | Some z when Z.leq Z.zero z && Z.lt z len ->
                let c = List.nth l (Z.to_int z) in
                Cil.ChangeTo
                  (Cil.kinteger64 ~loc ~kind:(Machine.wchar_kind()) (Z.of_int64 c))
              | Some z when Z.equal z len ->
                Cil.ChangeTo (Cil.kinteger64 ~loc ~kind:(Machine.wchar_kind()) Z.zero)
              | Some _ | None -> Cil.DoChildren)
           | StrInit _, _ -> Cil.DoChildren)
        | exception Not_found ->
          Cil.DoChildren
      end
    | _ ->
      Cil.DoChildren

  method! vtype _ = Cil.SkipChildren
  method! vspec _ = Cil.SkipChildren
  method! vcode_annot _ = Cil.SkipChildren
end

let constGlobSubstVisitor = new constGlobSubstVisitorClass
