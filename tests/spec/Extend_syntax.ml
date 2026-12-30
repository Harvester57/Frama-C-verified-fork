open Logic_ptree

let typer typing_context loc = function
  | Ext_block _ ->
    Cil_types.Ext_id 1
  | Ext_control _ ->
    Cil_types.Ext_record ("id", ["content", Ext_id 2])
  | Ext_function (_, _, _, Some _, _, _) ->
    Cil_types.Ext_id 4
  | Ext_function (_, _, _, None, _, _) ->
    Cil_types.Ext_id 5
  | Ext_default ->
    Cil_types.Ext_id 6
  | Ext_value _ ->
    Cil_types.Ext_id 7
  | Ext_behavior _ ->
    Cil_types.Ext_id 8
  | Ext_typedef _ ->
    Cil_types.Ext_id 9
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let typer2 typing_context loc = function
  | Ext_list _ ->
    Cil_types.Ext_id 2
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let preprocessor = function
  | Ext_block _-> Ext_list []
  | _ -> Kernel.error "Unexpected extension content."; Ext_default

let preprocess_print = function
  | Ext_block (s,decl_list) ->
    Format.printf "@[<2>@ gl_print@ %s@ {@\n%a@]@\n}"
      s (Pretty_utils.pp_list ~sep:"@\n" Logic_print.print_decl) decl_list;
    Ext_block (s,decl_list)
  | _ -> Kernel.error "Unexpected extension content."; Ext_default

let () =
  let open Acsl_extension in
  let scope = ["bar", Esyntax_list ; "foo", Esyntax_default ;
               "jazz", Esyntax_block ; "pmodel", Esyntax_list ;
               "invariant", Esyntax_list ; "admit", Esyntax_list ;
               "test_foo", Esyntax_behavior ; "test_bar", Esyntax_value ;
               "test_fun", Esyntax_function ; "test_pred", Esyntax_predicate ;
               "test_type", Esyntax_typedef] in
  register ~plugin:"test" "bhv_bar" Esyntax_list Ext_contract typer2 false;
  register
    ~plugin:"test" "nl_bar" Esyntax_list Ext_code_annot_loop typer2 false;
  register
    ~plugin:"test" "ca_bar" Esyntax_list Ext_code_annot_stmt typer2 false;
  register
    ~plugin:"test" "ns_bar" Esyntax_list Ext_code_annot_next_stmt typer2 false;
  register ~plugin:"test" "gl_bar" Esyntax_list Ext_global typer2 false;
  register ~plugin:"test" "gl_bar2" Esyntax_list Ext_global typer2 false;
  register ~plugin:"test" "gl_bar3" Esyntax_list Ext_global typer2 false;
  register ~plugin:"test" "gl_bar4" Esyntax_list Ext_global typer2 false;
  register ~plugin:"test" "gl_bar5" Esyntax_list Ext_global typer2 false;
  register
    ~plugin:"test" "bhv_foo" Esyntax_block Ext_contract typer false ~scope;
  register
    ~plugin:"test" "nl_foo" Esyntax_block Ext_code_annot_loop typer false ~scope;
  register
    ~plugin:"test" "ca_foo" Esyntax_block Ext_code_annot_stmt typer false ~scope;
  register
    ~plugin:"test" "ns_foo" Esyntax_block Ext_code_annot_next_stmt typer false
    ~scope;
  register
    ~plugin:"test" "gl_foo" Esyntax_block Ext_global typer false ~scope;
  register
    ~plugin:"test" "bhv_foo2" Esyntax_block Ext_contract ~preprocessor typer2
    false ~scope;
  register
    ~plugin:"test" "nl_foo2" Esyntax_block Ext_code_annot_loop ~preprocessor
    typer2 false ~scope;
  register
    ~plugin:"test" "ca_foo2" Esyntax_block Ext_code_annot_stmt ~preprocessor
    typer2 false ~scope;
  register
    ~plugin:"test" "ns_foo2" Esyntax_block Ext_code_annot_next_stmt
    ~preprocessor typer2 false ~scope;
  register
    ~plugin:"test" "gl_foo2" Esyntax_block Ext_global ~preprocessor typer2 false
    ~scope;
  register
    ~plugin:"test" "gl_print" Esyntax_block Ext_global typer false ~scope
    ~preprocessor:preprocess_print;
  register
    ~plugin:"test" "gl_control" Esyntax_control Ext_global typer false ~scope;
  register
    ~plugin:"test" "gl_fun" Esyntax_function Ext_global typer false;
  register
    ~plugin:"test" "gl_pred" Esyntax_predicate Ext_global typer false;
  register
    ~plugin:"test" "gl_typedef" Esyntax_typedef Ext_global typer false;
