open Logic_typing

module Plugin1 =
  Plugin.Register
    (struct
      let name = "MyPlugin1"
      let shortname = "myplugin1"
      let help = ""
    end)

module Plugin2 =
  Plugin.Register
    (struct
      let name = "MyPlugin2"
      let shortname = "myplugin2"
      let help = ""
    end)

let type_foo typing_context loc = function
  | Logic_ptree.Ext_list l ->
    let preds =
      List.map
        (typing_context.type_predicate
           typing_context typing_context.pre_state)
        l
    in
    Cil_types.Ext_preds preds
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let catch msg f x =
  try
    Kernel.feedback "Triggering %s :" msg;
    ignore(f x)
  with
  | Invalid_argument msg -> Kernel.warning "%s" msg
  | _ -> ()


let cover_errors () =
  catch "User Error" Logic_env.extension_from "foo";
  catch "Unsupported" (Logic_env.preprocess_extension ~plugin:"myplugin1") "bar"
[@@alert "-acsl_extension_from"]

let cover_warnings () =
  Acsl_extension.register ~plugin:"myplugin1" "foo" Esyntax_list Ext_contract
    type_foo false;
  Acsl_extension.register ~plugin:"myplugin1" "unfold" Esyntax_list
    Ext_contract type_foo false

let cover_scope () =
  let scope = ["f", Logic_ptree.Esyntax_default] in
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "elist" Esyntax_list Ext_global type_foo ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "edefault" Esyntax_default Ext_global type_foo
       ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "ebehavior" Esyntax_behavior Ext_global type_foo
       ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "evalue" Esyntax_value Ext_global type_foo ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "efun2" Esyntax_value Ext_global type_foo ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "epred2" Esyntax_value Ext_global type_foo ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "etypedef" Esyntax_typedef Ext_global type_foo
       ~scope)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "eblock1" Esyntax_block Ext_global type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "econt2" Esyntax_control Ext_global type_foo)
    false

let cover_unauthorised () =
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "edef" Esyntax_default Ext_contract type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "ebeha" Esyntax_behavior Ext_code_annot_stmt
       type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "evalu" Esyntax_value Ext_code_annot_next_stmt
       type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "econt" Esyntax_control Ext_code_annot_loop type_foo
       ~scope:["a", Esyntax_default])
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "efunc" Esyntax_function Ext_code_annot_loop_and_stmt
       type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "edef2" Esyntax_default Ext_global type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "ebeh2" Esyntax_behavior Ext_global type_foo)
    false;
  catch "Invalid_argument"
    (Acsl_extension.register
       ~plugin:"myplugin1" "eval2" Esyntax_value Ext_global type_foo)
    false

let () =
  Format.printf "[test-extend_errors] Linking.@.";
  Acsl_extension.register
    ~plugin:"myplugin1" "foo" Esyntax_list Ext_contract type_foo false;
  Acsl_extension.register
    ~plugin:"myplugin2" "foo" Esyntax_list Ext_contract type_foo false;
  Acsl_extension.register
    ~plugin:"myplugin2" "bar" Esyntax_list Ext_contract type_foo false;

  if Kernel.GeneralDebug.get () = 1 then begin
    cover_warnings ();
    cover_errors ();
    cover_scope ();
    cover_unauthorised ()
  end
