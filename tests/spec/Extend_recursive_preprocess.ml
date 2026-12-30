open Logic_ptree
open Logic_const
open Cil_types

let rec ext_typing_block typing_context _loc decl =
  match decl.decl_node with
  | LDextended ext ->
    let clause, _, content = ext.ext_clause, ext.ext_plugin, ext.ext_content in
    let acsl_content = ext_typing_foo typing_context decl.decl_loc content in
    (clause,acsl_content)
  | _ -> typing_context.Logic_typing.error decl.decl_loc "Unexpected declaration."

and ext_typing_foo typing_context loc = function
  | Ext_list l ->
    begin
      let type_lexpr = function
        | { lexpr_node = PLapp("gl_foo_ok", [], [ _ ]) } -> ptrue
        | { lexpr_node = PLapp("gl_foo_ko", [], [ _ ]) } -> pfalse
        | _ -> assert false
      in
      Ext_preds (List.map type_lexpr l)
    end
  | Ext_block (s,decls) ->
    let block = List.map (ext_typing_block typing_context loc) decls in
    Ext_record (s,block)
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let preprocess_fooo_ptree_element = function
  | { lexpr_node = PLapp("must_replace", [], [ v ]) } as x ->
    { x with lexpr_node = PLapp("gl_foo" ^ "_ok", [], [ v ]) }
  | { lexpr_node = PLapp("must_not_replace", [], [ v ]) } as x ->
    { x with lexpr_node = PLapp("gl_foo" ^ "_ko", [], [ v ]) }
  | _ -> assert false

let rec preprocess_data decl =
  match decl.decl_node with
  | LDextended(e) when e.ext_clause = "gl_fooo" || e.ext_clause = "gl_foo" ->
    { decl with decl_node =
                  LDextended( { e with ext_content =
                                         preprocess_foo_ptree e.ext_content }) }
  | _ -> decl
and preprocess_foo_ptree = function
  | Ext_list l -> Ext_list (List.map preprocess_fooo_ptree_element l)
  | Ext_block (id,data) -> Ext_block (id ^ "_ok",List.map preprocess_data data)
  | x -> x

let ext_foo_visitor vis ext =
  let aux p = unnamed (Pand(p,p)) in
  match ext with
  | Ext_record _ ->
    if Visitor_behavior.is_copy vis#behavior then
      Cil.DoChildrenPost (fun ext ->
          match ext with
          | Ext_record(s, l) -> Ext_record(s ^ "_ok", l)
          | _ -> ext)
    else
      Cil.DoChildren
  | Ext_preds pred ->
    if Visitor_behavior.is_copy vis#behavior then
      Cil.ChangeTo (Ext_preds (List.map aux pred))
    else
      Cil.DoChildren
  | _ -> assert false


let rec ext_foo_printer_block prt fmt (clause,content) =
  match content with
  | Ext_record (id,_) ->
    Format.fprintf fmt "@[<v 2>@[\\test::%s %s {@]@\n%a}@]"
      clause id (ext_foo_printer prt) content
  | _ ->
    Format.fprintf fmt "@[<hov 2>\\test::%s %a;@]"
      clause (ext_foo_printer prt) content

and ext_foo_printer prt fmt ext =
  match ext with
  | Ext_preds ps ->
    Pretty_utils.pp_list ~pre:"@[data:" ~sep:",@ " prt#predicate fmt ps
  | Ext_record (_, content) ->
    Pretty_utils.pp_list ~pre:"@[<v 0>" ~suf:"@]@\n" ~sep:"@\n"
      (ext_foo_printer_block prt) fmt content
  | _ -> assert false

let () =
  Acsl_extension.register
    ~plugin:"test" "gl_foo" Esyntax_block Ext_global
    ~preprocessor:preprocess_foo_ptree ext_typing_foo
    ~visitor:ext_foo_visitor false ~printer:ext_foo_printer
    ~scope:["gl_fooo",Esyntax_list ; "gl_foo",Esyntax_block]

let run () =
  let old = Project.current () in
  let vis prj = new Visitor.frama_c_copy prj in
  let final_project =
    File.create_project_from_visitor ~reorder:true "Test" vis
  in
  Project.set_current final_project;
  File.pretty_ast ();
  Filecheck.check_ast "Test";
  Project.set_current old

let () = Boot.Main.extend run
