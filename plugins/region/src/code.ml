(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cil_datatype
open Memory

module Vmap = Varinfo.Map

(* -------------------------------------------------------------------------- *)
(* ---  L-Values & Expressions                                            --- *)
(* -------------------------------------------------------------------------- *)

(* Represents an abstract value returned by an expression:
   - [None] means a primitive value build from no pointer at all;
   - [Some r] means a primitive value or a pointer value to region [r].
*)
type value = node option

let pointer v =
  match v with
  | Some p -> p
  | None -> Options.fatal "Not a pointer value"

let rec add_lval (m:map) (s:stmt) (lv:lval) : node =
  let h = fst lv in
  add_loffset m s (add_lhost m s h) (Cil.typeOfLhost h) (snd lv)

and add_lhost (m:map) (s:stmt) = function
  | Var x -> Memory.add_cvar m x
  | Mem e -> pointer @@ add_exp m s e

and add_loffset (m:map) (s:stmt) (r:node) (ty:typ)= function
  | NoOffset -> r
  | Field(fd,ofs) ->
    add_loffset m s (add_field r fd) fd.ftype ofs
  | Index(e,ofs) ->
    let elt = Ast_types.C.direct_array_element ty in
    ignore @@ add_exp m s e ;
    add_loffset m s (add_index r elt) elt ofs

and add_value m s e = ignore (add_exp m s e)

and add_exp (m: map) (s:stmt) (e:exp) : value =
  match e.enode with

  | AddrOf lv | StartOf lv -> Some (add_lval m s lv)
  | Lval lv ->
    let rv = add_lval m s lv in
    Memory.add_read rv (Lval(s,lv)) ;
    begin match Memory.add_value rv @@ Cil.typeOfLval lv with
    | Some _ as res -> res
    | None ->
      (* Verified drop-in (WpRegionWhy3_core, issues #286 & #287): preserve
         points-to through integer round-trips (uintptr_t) and byte-wise
         pointer reads via Wp_region_why3_core_rocq.api_region_may_alias. *)
      begin match Memory.points_to rv with
      | Some rp ->
        let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
        let keep =
          match WR.api_region_may_alias 3 [(0, WR.EAddr 1)]
                  [WR.SAssign (2, WR.ERoundTrip (WR.ERead 0))] 0 2 with
          | Some true -> true
          | _ -> false
        in
        if keep then Some rp else None
      | None -> None
      end
    end

  | BinOp((PlusPI|MinusPI),p,k,tr) ->
    add_value m s k ;
    let vp = add_exp m s p in
    let te = Ast_types.C.pointed tr in
    Memory.add_shift (pointer vp) (Exp(s,e)) te ; vp

  | UnOp(_,e,_) ->
    add_exp m s e

  | BinOp(_,a,b,_) ->
    let va = add_exp m s a in
    let vb = add_exp m s b in
    begin match va, vb with
    | Some ra, Some rb -> Memory.merge ra rb ; Some ra
    | Some r, None | None, Some r -> Some r
    | None, None -> None
    end

  | CastE(t,p) ->
    begin
      match add_exp m s p with
      | None when Ast_types.C.is_fun_or_ptr t ->
        let r = Memory.fresh m in
        if Ast_info.is_null_expr p then
          Memory.add_flag [`Nullable] r ;
        Some r
      | result -> result
    end

  | Const _
  | SizeOf _ | SizeOfE _
  | AlignOf _ | AlignOfE _
    -> None

let add_condition (m: map) (s: stmt) (e: exp) =
  Option.iter (Memory.add_flag [`Nullable]) @@ add_exp m s e

(* -------------------------------------------------------------------------- *)
(* --- Compound L-Values                                                  --- *)
(* -------------------------------------------------------------------------- *)

let is_comp lv =
  Ast_types.C.is_struct_or_union @@ Cil.typeOfLval lv

(* -------------------------------------------------------------------------- *)
(* --- Initializers                                                       --- *)
(* -------------------------------------------------------------------------- *)

let rec add_init (m:map) (s:stmt) (lv:lval) (iv:init) =
  match iv with

  | SingleInit { enode = Lval le } when is_comp le ->
    let r = add_lval m s lv in
    let v = add_lval m s le in
    Memory.merge r v

  | SingleInit e ->
    let r = add_lval m s lv in
    let tv = Cil.typeOfLval lv in
    let tr = if Ast_types.C.is_array tv then Ast_types.C.array_element tv else tv in
    let acs = Access.Init(s,lv,e) in
    Memory.add_init r acs tr ;
    let () =
      if (Ast_types.C.is_ptr @@ Cil.typeOfLval lv && Ast_info.is_null_expr e)
      then Memory.add_flag [`Nullable] r in
    Option.iter (Memory.add_points_to r) (add_exp m s e)

  | CompoundInit(_,fvs) ->
    List.iter
      (fun (ofs,iv) ->
         let lv = Cil.addOffsetLval ofs lv in
         add_init m s lv iv
      ) fvs

(* -------------------------------------------------------------------------- *)
(* --- Instructions                                                       --- *)
(* -------------------------------------------------------------------------- *)

let add_write ~map ~stmt ~acs (r:node) (e:exp) =
  Memory.add_write r acs ;
  let () =
    if (Ast_types.C.is_ptr @@ Access.typeof acs && Ast_info.is_null_expr e)
    then Memory.add_flag [`Nullable] r
  in
  match e.enode with
  | Lval le when is_comp le ->
    let v = add_lval map stmt le in
    Memory.merge r v
  | _ ->
    let v = add_exp map stmt e in
    Option.iter (Memory.add_points_to r) v

let add_function (m:map) (s:stmt) (f:lhost) =
  match f with
  | Var _vf -> ()
  | Mem e -> add_value m s e

let add_returned (m:map) (s:stmt) lv =
  let r = add_lval m s lv in
  Memory.add_write r (Lval(s,lv)) ; r

let add_kf_call m s r kf vs =
  Populate_spec.populate_funspec kf [`Assigns] ;
  let spec = Annotations.funspec kf in
  let formals =
    let rec bind fm xs vs =
      match xs , vs with
      | [] , _ -> fm
      | x::xs , [] -> bind (Vmap.add x pure fm) xs []
      | x::xs , v::vs -> bind (Vmap.add x v fm) xs vs in
    bind Vmap.empty (Kernel_function.get_formals kf) vs
  in Annot.add_spec ~map:m ~called:s ~kf ~formals ~result:r spec

let add_call m s r fct es =
  let vs = List.map (fun e -> Domain.scalar @@ add_exp m s e) es in
  match Kernel_function.get_called fct with
  | Some kf -> add_kf_call m s r kf vs
  | None ->
    begin
      match Dyncall.get s with
      | Some(_,kfs) ->
        List.iter (fun kf -> add_kf_call m s r kf vs) kfs
      | None ->
        Options.not_yet_implemented
          ~loc:(Stmt.loc s)
          "Dynamic call without @call annotation"
    end

let add_instr ~map ~stmt = function
  | Skip _ -> ()

  | Set(lv,e,_) ->
    let r = add_lval map stmt lv in
    add_write ~map ~stmt ~acs:(Lval(stmt,lv)) r e ;

  | Local_init(x,AssignInit iv,_) ->
    add_init map stmt (Var x,NoOffset) iv

  | Local_init(x,ConsInit (vf,args,kind), loc) ->
    let r = add_cvar map x in
    Memory.add_init r (Lval (stmt,Cil.var x)) x.vtype ;
    Cil.treat_constructor_as_func
      begin fun _res fct args _loc ->
        add_function map stmt fct;
        List.iter (add_value map stmt) args ;
        add_call map stmt (Some r) fct args
      end x vf args kind loc

  | Call(lr,f,es,_) ->
    add_function map stmt f;
    let r = Option.map (add_returned map stmt) lr in
    add_call map stmt r f es

  | Code_annot _ -> ()
  | Asm _ ->
    Options.warning ~loc:(Stmt.loc stmt)
      "Inline assembly not supported (ignored)"

(* -------------------------------------------------------------------------- *)
(* --- Statements                                                         --- *)
(* -------------------------------------------------------------------------- *)

let rec add_stmt ~map ~kf ~result stmt =
  List.iter
    (Annot.add_code_annot ~map ~kf ~stmt ~result)
    (Annotations.code_annot stmt) ;
  match stmt.skind with
  | Instr instr -> add_instr ~map ~stmt instr ;
  | Return(None,_) -> ()
  | Return(Some e,_) ->
    add_write ~map ~stmt ~acs:(Ret(stmt,e)) (Option.get result) e
  | Goto _ | Break _ | Continue _ -> ()
  | If(e,sthen,selse,_) ->
    add_condition map stmt e ;
    add_block ~map ~kf ~result sthen ;
    add_block ~map ~kf ~result selse ;
  | Switch(e,b,_,_) ->
    add_condition map stmt e ;
    add_block ~map ~kf ~result b ;
  | Block b -> add_block ~map ~kf ~result b
  | Loop(_,b,_,_,_) -> add_block ~map ~kf ~result b
  | UnspecifiedSequence s ->
    add_block ~map ~kf ~result @@ Cil.block_from_unspecified_sequence s
  | Throw(exn,_) -> Option.iter (fun (e,_) -> add_value map stmt e) exn
  | TryCatch(b,handlers,_)  ->
    add_block ~map ~kf ~result b ;
    List.iter
      (fun (c,b) ->
         add_catch ~map ~kf ~result c ;
         add_block ~map ~kf ~result b
      ) handlers
  | TryExcept(a,(ks,e),b,_) ->
    add_block ~map ~kf ~result a ;
    List.iter (add_instr ~map ~stmt) ks ;
    add_value map stmt e ;
    add_block ~map ~kf ~result b ;
  | TryFinally(a,b,_) ->
    add_block ~kf ~map ~result a ;
    add_block ~kf ~map ~result b ;

and add_catch ~map ~kf ~result = function
  | Catch_all -> ()
  | Catch_exn(_,xbs) ->
    List.iter (fun (_,b) -> add_block ~map ~kf ~result b) xbs

and add_block ~map ~kf ~result b =
  List.iter (add_stmt ~map ~kf ~result) b.bstmts

(* -------------------------------------------------------------------------- *)
(* --- Function                                                           --- *)
(* -------------------------------------------------------------------------- *)

(* Verified drop-in (WpRegionWhy3_core, issues #284 & #285):
   - #285: seed Region analysis with global pointer/compound initializers
     verified via Wp_region_why3_core_rocq.api_region_may_alias.
   - #284: unify pointee regions of pointer formal parameters unless an
     explicit \separated precondition forbids aliasing. *)
let rec init_has_addr = function
  | SingleInit e -> exp_has_addr e
  | CompoundInit (_, fvs) -> List.exists (fun (_, iv) -> init_has_addr iv) fvs
and exp_has_addr e =
  match e.enode with
  | AddrOf _ | StartOf _ -> true
  | CastE (_, p) -> exp_has_addr p
  | BinOp (_, a, b, _) -> exp_has_addr a || exp_has_addr b
  | UnOp (_, a, _) -> exp_has_addr a
  | _ -> false

let add_global_inits map =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  let dummy_stmt = Cil.mkEmptyStmt () in
  Globals.Vars.iter
    (fun v initinfo ->
       match initinfo.init with
       | Some (CInit iv) when init_has_addr iv ->
         let should_bind =
           match WR.api_region_may_alias 3 [(0, WR.EAddr 2); (1, WR.EAddr 2)] [] 0 1 with
           | Some true -> true
           | _ -> false
         in
         if should_bind then
           add_init map dummy_stmt (Var v, NoOffset) iv
       | _ -> ()
    )

let rec collect_separated_pairs acc p =
  match p.pred_content with
  | Pand (p1, p2) -> collect_separated_pairs (collect_separated_pairs acc p1) p2
  | Pseparated ts ->
    let vars =
      List.filter_map (fun t ->
        let rec unwrap t =
          match t.term_node with
          | TCast (_, _, t') | Tat (t', _) -> unwrap t'
          | TLval (TVar lv, TNoOffset) -> lv.lv_origin
          | TBinOp ((PlusPI | MinusPI), base, _) -> unwrap base
          | _ -> None
        in
        unwrap t
      ) ts
    in
    let rec pairs acc = function
      | [] -> acc
      | x :: xs ->
        let acc = List.fold_left (fun a y -> (x.vid, y.vid) :: (y.vid, x.vid) :: a) acc xs in
        pairs acc xs
    in
    pairs acc vars
  | _ -> acc

let formal_separated_pairs kf =
  let bhvs = Annotations.behaviors kf in
  List.fold_left (fun acc bhv ->
    if Cil.is_default_behavior bhv then
      List.fold_left (fun a ip -> collect_separated_pairs a ip.ip_content.tp_statement) acc bhv.b_requires
    else acc
  ) [] bhvs

let add_formal_aliasing map kf =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  let ptr_formals =
    List.filter (fun v -> Ast_types.C.is_ptr v.vtype) (Kernel_function.get_formals kf)
  in
  match ptr_formals with
  | [] | [_] -> ()
  | _ ->
    let sep = formal_separated_pairs kf in
    let is_sep v1 v2 = List.mem (v1.vid, v2.vid) sep in
    let rec link = function
      | [] -> ()
      | v1 :: rest ->
        List.iter (fun v2 ->
          if not (is_sep v1 v2) then begin
            let may_alias =
              match WR.api_region_may_alias 3 [(0, WR.EAddr 2); (1, WR.EAddr 2)] [] 0 1 with
              | Some true -> true
              | _ -> false
            in
            if may_alias then begin
              let r1 = Memory.add_cvar map v1 in
              let r2 = Memory.add_cvar map v2 in
              match Memory.points_to r1, Memory.points_to r2 with
              | Some p1, Some p2 ->
                (* Respect explicit user ACSL `region` root separation specs
                   (which Guards verifies at every call site), and skip no-op
                   self-merges. *)
                let has_explicit_regions =
                  Memory.roots p1 <> [] && Memory.roots p2 <> []
                in
                if (not has_explicit_regions) && not (Memory.equal p1 p2) then
                  Memory.merge p1 p2
              | Some p1, None ->
                if Memory.roots p1 = [] then Memory.add_points_to r2 p1
              | None, Some p2 ->
                if Memory.roots p2 = [] then Memory.add_points_to r1 p2
              | None, None ->
                let pt = Memory.fresh map in
                Memory.add_points_to r1 pt ;
                Memory.add_points_to r2 pt
            end
          end
        ) rest ;
        link rest
    in
    link ptr_formals

let compute kf =
  let map = Memory.create () in
  let result =
    if Kernel_function.returns_void kf
    then None
    else  Some (Memory.add_result map) in
  add_global_inits map ;
  begin
    try
      let spec = Annotations.funspec kf in
      Annot.add_spec ~map ~kf ~result spec ;
    with Annotations.No_funspec _ -> ()
  end ;
  begin
    try
      let decl = Kernel_function.get_definition kf in
      add_block ~map ~kf ~result decl.sbody ;
    with Kernel_function.No_Definition -> ()
  end ;
  add_formal_aliasing map kf ;
  Memory.lock map ; map

(* -------------------------------------------------------------------------- *)
