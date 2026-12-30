open Logic_ptree
open Logic_const

(* For each kind of extension:
   - behavior:        bhv
   - next loop:       nl
   - code annotation: ca
   - next statement:  ns
   - global:          gl
     replaces node "must_replace(x)" with "<kind>_ok(x)". The typing phase
     validates that we find the right "<kind>_ok" for each kind of extension:
   - if a must_replace is found, it fails,
   - if the wrong kind is found, a "\false" is generated
   - if everything is ok "\true" is generated
*)

let validate kind call =
  assert (not (String.equal "must_replace" call)) ;
  match String.split_on_char '_' call with
  | [ lkind ; lok ] -> String.equal kind lkind && String.equal lok "ok"
  | _ -> false

let ext_typing kind typing_context loc = function
  | Ext_list l ->
    begin
      let type_lexpr = function
        | { lexpr_node = PLapp(s, [], [ _ ]) } when validate kind s -> ptrue
        | _ -> pfalse
      in
      Cil_types.Ext_preds (List.map type_lexpr l)
    end
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let preprocess_foo_ptree_element kind = function
  | { lexpr_node = PLapp("must_replace", [], [ v ]) } as x ->
    { x with lexpr_node = PLapp(kind ^ "_ok", [], [ v ]) }
  | x -> x

let preprocess_foo_ptree kind = function
  | Ext_list l -> Ext_list (List.map (preprocess_foo_ptree_element kind) l)
  | x -> x

let register_gen registration syntax cat ?scope ?visitor ?printer ?short_printer ?is_same_ext kind =
  let registration ?preprocessor typer =
    registration
      (kind ^ "_foo") syntax cat ?scope
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext false
  in
  registration ~preprocessor:(preprocess_foo_ptree kind) (ext_typing kind)

let () =
  let open Acsl_extension in
  register_gen (register ~plugin:"test") Esyntax_list Ext_contract "bhv";
  register_gen (register ~plugin:"test") Esyntax_list Ext_code_annot_loop "nl";
  register_gen (register ~plugin:"test") Esyntax_list Ext_code_annot_stmt "ca";
  register_gen (register ~plugin:"test") Esyntax_list Ext_code_annot_next_stmt
    "ns";
  register_gen (register ~plugin:"test") Esyntax_list Ext_global "gl"
