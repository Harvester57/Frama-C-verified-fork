(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Logic_ptree
open Cil_types
open Cil_datatype

(* -------------------------------------------------------------------------- *)
(* ---  Region Specifications                                             --- *)
(* -------------------------------------------------------------------------- *)

type path =
  | Alias of Fileloc.t * term_lval
  | Field of Fileloc.t * term_lval * fieldinfo * fieldinfo
  | Range of Fileloc.t * term * typ * term * term

type region = {
  named : string ;
  paths : path list ;
  flags : Attr.flags ;
}

(* -------------------------------------------------------------------------- *)
(* ---  Printers                                                          --- *)
(* -------------------------------------------------------------------------- *)

let pp_named fmt a = if a <> "" then Format.fprintf fmt "%s: " a

let pp_path fmt = function
  | Alias(_,lv) ->
    Printer.pp_term_lval fmt lv
  | Field(_,lv,f,g) ->
    let field lv f = Logic_const.addTermOffsetLval (TField(f,TNoOffset)) lv in
    Format.fprintf fmt "%a..%a"
      Printer.pp_term_lval (field lv f)
      Printer.pp_term_lval (field lv g)
  | Range(_,p,_,a,b) ->
    Format.fprintf fmt "%a[%a..%a]"
      Printer.pp_term p
      Printer.pp_term a
      Printer.pp_term b

let pp_region fmt r =
  match r.paths with
  | [] -> Format.pp_print_string fmt ""
  | p::ps ->
    begin
      Format.fprintf fmt "@[<hov 2>" ;
      pp_named fmt r.named ; pp_path fmt p ;
      List.iter (Format.fprintf fmt ",@ %a" pp_path) ps ;
      Attr.iter (Format.fprintf fmt ",@ \\%a" Attr.pp_attr) r.flags ;
      Format.fprintf fmt "@]" ;
    end

let pp_regions fmt = function
  | [] -> Format.pp_print_string fmt ""
  | r::rs ->
    begin
      Format.fprintf fmt "@[<hv 0>" ;
      pp_region fmt r ;
      List.iter (Format.fprintf fmt ",@ %a" pp_region) rs ;
      Format.fprintf fmt "@]" ;
    end

(* -------------------------------------------------------------------------- *)
(* ---  Parsing Environment                                               --- *)
(* -------------------------------------------------------------------------- *)

type env = {
  context: Logic_typing.typing_context ;
  mutable source: Fileloc.t ;
  mutable named: string ;
  mutable flags: Attr.flags ;
  mutable rpaths: path list ;
  mutable regions: region list ;
}

let error (env:env) ~loc msg = env.context.error loc msg

(* -------------------------------------------------------------------------- *)
(* ---  Syntactic Filter                                                  --- *)
(* -------------------------------------------------------------------------- *)

let lrange env (e: lexpr) =
  match e.lexpr_node with
  | PLrange(None,None) -> ()
  | _ -> error env ~loc:e.lexpr_loc "Range [..] expected"

let rec lpath env (e: lexpr) =
  let loc = e.lexpr_loc in
  match e.lexpr_node with
  | PLvar _ -> ()
  | PLdot( p , _ ) | PLarrow( p , _ )
  | PLunop( Ustar , p ) | PLunop( Uamp , p ) -> lpath env p
  | PLbinop( p , Badd , rg ) | PLarrget(p,rg) -> lpath env p ; lrange env rg
  | PLcast( _ , p ) -> lpath env p
  | _ ->
    error env ~loc "Unexpected l-value for region spec"

(* -------------------------------------------------------------------------- *)
(* ---  Parsers                                                           --- *)
(* -------------------------------------------------------------------------- *)

let parse_term env t =
  let open Logic_typing in
  let g = env.context in
  g.type_term g g.pre_state t

let parse_lval env p =
  let t = parse_term env p in
  match t.term_node with
  | TLval lv -> lv
  | _ -> error env ~loc:p.lexpr_loc "Expected l-value for region path"

let parse_integer env p =
  let v = parse_term env p in
  if not @@ Ast_types.Acsl.is_plain_integral v.term_type then
    error env ~loc:p.lexpr_loc "Expected integer term for object bounds" ; v

let parse_pointer env p =
  let loc = p.lexpr_loc in
  let a = parse_term env p in
  let te =
    match Ast_types.Acsl.unroll a.term_type with
    | Ctype { tnode = TPtr te } -> te
    | _ -> error env ~loc "Expected pointer l-value for region object"
  in te,a

let rec last_field = function
  | TNoOffset | TModel _ -> raise Not_found
  | TField(fd,TNoOffset) -> TNoOffset, fd
  | TField(f0,ofs) -> let ofs,fd = last_field ofs in TField(f0,ofs), fd
  | TIndex(k0,ofs) -> let ofs,fd = last_field ofs in TIndex(k0,ofs), fd

let parse_field env p =
  try
    let h,ofs = parse_lval env p in
    let ofs,fd = last_field ofs in
    if not fd.fcomp.cstruct then
      error env ~loc:p.lexpr_loc "Expected struct field for range path" ;
    (h,ofs),fd
  with Not_found ->
    error env ~loc:p.lexpr_loc "Expected field l-value for range path"

let garbage = Attr.flags [`Garbage]

let applies flags = function
  | Range _ -> true
  | Alias(_,(TVar { lv_origin = Some v },_)) ->
    flags = garbage && v.vformal && Ast_types.C.is_struct_or_union v.vtype
  | Alias _ | Field _ -> false

let flush source env =
  if env.flags <> Attr.empty &&
     not @@ List.exists (applies env.flags) env.rpaths
  then
    Options.warning ~loc:env.source "%a has no object to apply on"
      Attr.pretty env.flags ;
  if env.rpaths <> [] then
    begin
      env.regions <- {
        named = env.named ;
        flags = env.flags ;
        paths = List.rev env.rpaths ;
      } :: env.regions ;
      env.source <- source ;
      env.rpaths <- [] ;
      env.flags <- Attr.empty ;
    end

let rec parse_region (env:env) p =
  match p.lexpr_node with
  | PLvar "\\nullable"  -> env.flags <- Attr.add env.flags `Nullable
  | PLvar "\\allocated" -> env.flags <- Attr.add env.flags `Allocated
  | PLvar "\\garbage"   -> env.flags <- Attr.add env.flags `Garbage
  | PLvar "\\validread" -> env.flags <- Attr.add env.flags `Validread
  | PLnamed( name , p ) ->
    flush p.lexpr_loc env ;
    env.named <- name ;
    parse_region env p
  | PLrange(Some a,Some b) ->
    let l1,f = parse_field env a in
    let l2,g = parse_field env b in
    if not (Term_lval.equal l1 l2) then
      error env ~loc:p.lexpr_loc "Field range from different region paths" ;
    env.rpaths <- Field(p.lexpr_loc,l1,f,g) :: env.rpaths
  | PLarrget(p,{ lexpr_node = PLrange(Some a,Some b) })
  | PLunop(Ustar, {
        lexpr_node = PLbinop(p,Badd, {
            lexpr_node = PLrange(Some a,Some b)
          })}) ->
    let te,q = parse_pointer env p in
    let a = parse_integer env a in
    let b = parse_integer env b in
    env.rpaths <- Range(p.lexpr_loc,q,te,a,b) :: env.rpaths
  | PLunop(Ustar,p) ->
    let te,q = parse_pointer env p in
    let zero = Logic_const.tinteger ~loc:p.lexpr_loc 0 in
    env.rpaths <- Range(p.lexpr_loc,q,te,zero,zero) :: env.rpaths
  | _ ->
    let lv = lpath env p ; parse_lval env p in
    env.rpaths <- Alias(p.lexpr_loc,lv) :: env.rpaths

let parse_datamodel_case p =
  match p.decl_node with
  | LDextended e when e.ext_clause = "pinvariant" -> ()
  | LDextended e when e.ext_clause = "pframe" -> ()
  | LDextended e when e.ext_clause = "pwhen" -> ()
  | _ -> Options.error ~current:true
           "Unexpected declaration inside a pcase:@;@[%a@]"
           Logic_print.print_decl p

let parse_datamodel_component p =
  match p.decl_node with
  | LDextended e when e.ext_clause = "pinvariant" -> ()
  | LDextended e when e.ext_clause = "pframe" -> ()
  | LDextended e when e.ext_clause = "pmodel" -> ()
  | LDextended e when e.ext_clause = "pcase" ->
    begin
      match e.ext_content with
      | Ext_block (_,content) ->
        List.iter parse_datamodel_case content
      | _ -> Options.error ~current:true "Unexpected extension content."
    end
  | _ -> Options.error ~current:true
           "Unexpected declaration inside a datamodel:@;@[%a@]"
           Logic_print.print_decl p

(* -------------------------------------------------------------------------- *)
(* --- Spec Typechecking & Printing                                       --- *)
(* -------------------------------------------------------------------------- *)

let kspec = ref 0
let registry = Hashtbl.create 0

let of_extid id = try Hashtbl.find registry id with Not_found -> []
let of_extension = function
  | { ext_clause="region" ; ext_content = Ext_id k } -> of_extid k
  | _ -> []
let of_code_annot = function
  | { annot_content = AExtended(_,_,e) } -> of_extension e
  | _ -> []

let of_behavior bhv = List.concat_map of_extension bhv.b_extended

let typecheck typing_context loc = function
  | Ext_list ps ->
    let env = {
      source = loc ;
      named = "" ;
      flags = Attr.empty ;
      context = typing_context ;
      rpaths = [] ; regions = [] ;
    } in
    List.iter (parse_region env) ps ;
    let id = !kspec in incr kspec ;
    flush loc env ;
    Hashtbl.add registry id @@ List.rev env.regions ;
    Ext_id id
  | Ext_block (_,ps) ->
    List.iter parse_datamodel_component ps ;
    Ext_id 1
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let typecheck_fail clause _ _ _ =
  Options.error ~current:true "The clause %s should not be used at top-level."
    clause ;
  Ext_id 0

let typecheck_tmp _ _ _ =
  Ext_id 1

let printer _pp fmt = function
  | Ext_id k ->
    let rs  = try Hashtbl.find registry k with Not_found -> [] in
    pp_regions fmt rs
  | _ -> ()

let () =
  begin
    Acsl_extension.register ~plugin:"region" "region" Esyntax_list Ext_contract
      typecheck ~printer false ;
    Acsl_extension.register ~plugin:"region" "alias" Esyntax_list
      Ext_code_annot_stmt typecheck ~printer false ;
    Acsl_extension.register ~plugin: "region" "datamodel" Esyntax_block
      Ext_global typecheck false ~scope:["model", Esyntax_list];
    Acsl_extension.register ~plugin:"region" "pmodel" Esyntax_list Ext_global
      (typecheck_fail "pmodel") false ;
    Acsl_extension.register ~plugin:"region" "pwhen" Esyntax_list Ext_global
      (typecheck_fail "pwhen") false ;
    Acsl_extension.register ~plugin:"region" "pinvariant" Esyntax_list
      Ext_global (typecheck_fail "pinvariant") false ;
    Acsl_extension.register ~plugin:"region" "pframe" Esyntax_list Ext_global
      (typecheck_fail "pframe") false ;
    Acsl_extension.register ~plugin:"region" "pcase" Esyntax_block Ext_global
      (typecheck_fail "pcase") false ~scope:["model", Esyntax_list];
    Acsl_extension.register ~plugin:"region" "heap" Esyntax_list
      Ext_code_annot_stmt typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "call" Esyntax_list
      Ext_code_annot_stmt typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "consume" Esyntax_list
      Ext_code_annot_stmt typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "produce"
      Esyntax_list Ext_code_annot_stmt typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "frame" Esyntax_list
      Ext_code_annot_loop_and_stmt typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "consumes" Esyntax_list
      Ext_contract typecheck_tmp false ;
    Acsl_extension.register ~plugin:"region" "produces" Esyntax_list
      Ext_contract typecheck_tmp false ;
  end


(* -------------------------------------------------------------------------- *)
