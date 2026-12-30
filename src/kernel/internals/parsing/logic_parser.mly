/******************************************************************************/
/*                                                                            */
/*  SPDX-License-Identifier LGPL-2.1                                          */
/*  Copyright (C)                                                             */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)      */
/*  INRIA (Institut National de Recherche en Informatique et en Automatique)  */
/*                                                                            */
/******************************************************************************/

/* Grammar for C annotations */

%{

  open Cil_types
  open Logic_ptree
  open Logic_utils
  module PC = Frama_c_verified_v4_cores.Parser_core_rocq

  let bstring_of_string s =
    let n = String.length s in
    let rec loop i acc =
      if i < 0 then acc else loop (i - 1) (Z.of_int (Char.code s.[i]) :: acc)
    in
    loop (n - 1) []

  let string_of_bstring bs =
    let buf = Buffer.create (List.length bs) in
    List.iter (fun z -> Buffer.add_char buf (Char.chr (Z.to_int z))) bs;
    Buffer.contents buf

  (* Avoid deprecated warning from Logic_ptree.location, remove this type when
     removing Logic_ptree.location. *)
  type location = Fileloc.t

  type clauses_list =  {
    assumes : lexpr list;
    requires : toplevel_predicate list;
    extended : extension list;
    terminates : lexpr option;
    decreases : variant option;
    allocation : allocation;
    assigns : assigns;
    post_cond : (termination_kind * toplevel_predicate) list;
  }

  let empty_clauses_list () =
    { assumes = [];
      requires = [];
      extended = [];
      terminates = None;
      decreases = None;
      allocation = FreeAllocAny;
      assigns = WritesAny;
      post_cond = [];
    }

  let loc (start_pos, end_pos) =
    Errorloc.convert_loc (start_pos, end_pos)

  let from_pos pos =
    Errorloc.convert_pos_to_loc pos

  let loc_info lexpr_loc x = { lexpr_node = x; lexpr_loc }

  let info start_end x = loc_info (loc start_end) x

  (* Normalize p1 && (p2 && p3) into (p1 && p2) && p3 *)
  let rec pland p1 p2 =
    match p2.lexpr_node with
      | PLand (p3,p4) ->
        let loc = Fileloc.join p1.lexpr_loc p3.lexpr_loc in
        PLand(loc_info loc (pland p1 p3),p4)
      | _ -> PLand(p1,p2)

  let rec plor p1 p2 =
    match p2.lexpr_node with
      | PLor(p3,p4) ->
        let loc = Fileloc.join p1.lexpr_loc p3.lexpr_loc in
        PLor(loc_info loc (plor p1 p3),p4)
      | _ -> PLor(p1,p2)

  let clause_order start_end name1 name2 =
    raise
      (Not_well_formed
        (loc start_end,
         "Wrong order of clause in contract: " ^ name1 ^ " after " ^ name2 ^ "."))

  let missing start_end token next_token =
    raise
      (Not_well_formed
        (loc start_end,
         Format.asprintf "Expecting '%s' before %s." token next_token))

  type clause_type = Pre_clauses | Post_clauses

  let check_clause_order start_end clauses_record name = function
    | Pre_clauses ->
      if clauses_record.assumes <> []
      then
        clause_order start_end "assumes" name
      else
        ()
    | Post_clauses ->
      if clauses_record.assumes <> []
      then
        clause_order start_end "assumes" name
      else if clauses_record.requires <> []
      then
        clause_order start_end "requires" name
      else
        ()

  let check_ext_loop plugin clause loc =
    try
      begin match Logic_env.extension_category ~plugin clause with
        | Ext_code_annot_loop | Ext_code_annot_loop_and_stmt -> ()
        | Ext_code_annot_stmt | Ext_code_annot_next_stmt ->
          raise
            (Not_well_formed
              (loc, clause ^ " is not a loop annotation extension."))
        | _ -> raise Not_found
      end
    with Not_found ->
      Kernel.fatal ~loc
        "%s is not a code annotation extension. Parser got wrong lexeme." clause

  let check_ext_code_annot plugin clause loc =
    try
      begin match Logic_env.extension_category ~plugin clause with
        | Ext_code_annot_stmt
        | Ext_code_annot_next_stmt
        | Ext_code_annot_loop_and_stmt -> ()
        | Ext_code_annot_loop ->
          raise
            (Not_well_formed
              (loc,
                Printf.sprintf
                  "%s is a loop annotation extension. It can't be used as a \
                  plain code annotation extension. Did you mean 'loop %s'?"
                  clause clause))
        | _ -> raise Not_found
      end
    with Not_found ->
      Kernel.fatal ~loc
        "%s is not a code annotation extension. Parser got wrong lexeme."
        clause

  type sense_of_relation = Unknown | Disequal | Less | Greater

  let check_empty (loc,msg) l =
    match l with
      | [] -> ()
      | _ -> raise (Not_well_formed (loc,msg))

  let relation_sense rel sense =
    match rel, sense with
      | Eq, (Unknown|Greater|Less) -> sense, true
      | Neq, Unknown -> Disequal, false (* No chain of disequality for now*)
      | (Gt|Ge), (Unknown|Greater) -> Greater, true
      | (Lt|Le), (Unknown|Less) -> Less, true
      | _ -> sense, false

  let module_types : string list ref Stack.t = Stack.create ()

  let push_typename t =
    Logic_env.add_typename t ;
    try
      let r = Stack.top module_types in r := t :: !r
    with Stack.Empty -> ()

  let push_module_types () =
    Stack.push (ref []) module_types

  let pop_module_types () =
    let r = Stack.pop module_types in
    List.iter Logic_env.remove_typename !r

  let type_variables_stack = Stack.create ()

  let enter_type_variables_scope l =
    List.iter Logic_env.add_typename l;
    Stack.push l type_variables_stack

  let exit_type_variables_scope () =
    let l = Stack.pop type_variables_stack in
    List.iter Logic_env.remove_typename l

  let loc_decl start_end d = { decl_node = d; decl_loc = loc start_end }

  let filter_from l = function
    | FromAny ->
      l, FromAny
    | From ds ->
      let f ds d = if List.exists (is_same_lexpr d) ds then ds else d :: ds in
      l, From(List.(rev (fold_left f [] ds)))

  let concat_froms cura newa =
    let compare_pair (curb,_) (newb,_) = is_same_lexpr curb newb in
    (* NB: the following has an horrible complexity, but the order of
       clauses in the input is preserved. *)
    let concat_one acc (newloc, newf)  =
      let (newloc, newf) as p = filter_from newloc newf in
      try
        let (curloc,curf) = List.find (compare_pair p) acc
        in
        match (curf, newf) with
          | _,FromAny ->
            (* the new fundeps does not give more information than the one
               which is already present. Just ignore it.
             *)
           acc
          | FromAny, _ ->
              (* the new fundeps is strictly more precise than the old one.
                 We replace the old dependency by the new one, but keep
                 the location at its old place in the list. This ensures
                 that we get the exact same clause if we try to
                 link the original contract with its pretty-printed version. *)
              List.replace compare_pair p acc
          | From curl, From newl ->
            let incl l lin =
              List.(for_all (fun e -> exists (is_same_lexpr e) lin) l)
            in
            let drop d k =
              Kernel.warning ~current:false ~wkey:Kernel.wkey_multi_from
                "Drop '%a' \\from at %a for more precise one at %a"
                Logic_print.print_lexpr curloc
                Fileloc.pretty d.lexpr_loc
                Fileloc.pretty k.lexpr_loc
            in
            if incl curl newl then begin
              if not (incl newl curl) then drop newloc curloc;
              acc
            end
            else if incl newl curl then begin
              drop curloc newloc;
              List.replace compare_pair p acc
            end
            else acc @ [p]
      with Not_found -> acc @ [p]
    in List.fold_left concat_one cura newa

  let concat_allocation fa1 fa2 =
    match fa1,fa2 with
      | FreeAllocAny,_ -> fa2
      | _,FreeAllocAny -> fa1
      | FreeAlloc(f1,a1),FreeAlloc(f2,a2) -> FreeAlloc(f2@f1,a2@a1)

  (* a1 represents the assigns _after_ the current clause a2. *)
  let concat_assigns start_pos a1 a2 =
    match a1,a2 with
      | WritesAny,a -> Writes (concat_froms [] a)
      | Writes [], [] -> a1
      | Writes [], _  | Writes _, [] ->
        raise
          (Not_well_formed
            (loc start_pos, "Mixing \\nothing and a real location."))
      | Writes a1, a2 -> Writes (concat_froms (concat_froms [] a2) a1)

  let concat_loop_assigns_allocation_verified start_pos annots bhvs2 a2 fa2 =
    let bhv_to_z = Hashtbl.create 17 in
    let z_to_bhv = Hashtbl.create 17 in
    let next_id = ref 1 in
    let intern b =
      match Hashtbl.find_opt bhv_to_z b with
      | Some z -> z
      | None ->
        let z = Z.of_int !next_id in
        incr next_id;
        Hashtbl.add bhv_to_z b z;
        Hashtbl.add z_to_bhv z b;
        z
    in
    let unintern zs = List.map (Hashtbl.find z_to_bhv) zs in
    let annots_arr = Array.of_list annots in
    let pc_annots =
      Array.to_list
        (Array.mapi
           (fun i ca ->
              let zi = Z.of_int i in
              match ca with
              | AAssigns (bhvs1, _) ->
                { PC.la_bhvs = List.map intern bhvs1;
                  PC.la_kind = PC.LCAssigns [zi] }
              | AAllocation (bhvs1, _) ->
                { PC.la_bhvs = List.map intern bhvs1;
                  PC.la_kind = PC.LCAllocates [zi] }
              | _ ->
                { PC.la_bhvs = []; PC.la_kind = PC.LCInvariant zi })
           annots_arr)
    in
    let a2_opt =
      match a2 with WritesAny -> None | Writes _ -> Some [Z.of_int (-1)]
    in
    let fa2_opt =
      match fa2 with FreeAllocAny -> None | FreeAlloc _ -> Some [Z.of_int (-1)]
    in
    let pc_res =
      PC.api_concat_loop_assigns_alloc (List.map intern bhvs2) a2_opt fa2_opt pc_annots
    in
    List.map
      (fun la ->
         match la.PC.la_kind with
         | PC.LCInvariant idx | PC.LCVariant idx ->
           annots_arr.(Z.to_int idx)
         | PC.LCAssigns ids ->
           let bhvs = unintern la.PC.la_bhvs in
           begin match ids with
           | [idx] when Z.to_int idx >= 0 ->
             begin match annots_arr.(Z.to_int idx) with
             | AAssigns (_, a1) -> AAssigns (bhvs, a1)
             | other -> other
             end
           | [idx1; idx2] when Z.to_int idx1 >= 0 && Z.to_int idx2 = -1 ->
             begin match annots_arr.(Z.to_int idx1), a2 with
             | AAssigns (_, a1), Writes l2 ->
               AAssigns (bhvs, concat_assigns start_pos a1 l2)
             | AAssigns (_, a1), WritesAny -> AAssigns (bhvs, a1)
             | other, _ -> other
             end
           | _ -> AAssigns (bhvs, a2)
           end
         | PC.LCAllocates ids ->
           let bhvs = unintern la.PC.la_bhvs in
           begin match ids with
           | [idx] when Z.to_int idx >= 0 ->
             begin match annots_arr.(Z.to_int idx) with
             | AAllocation (_, fa1) -> AAllocation (bhvs, fa1)
             | other -> other
             end
           | [idx1; idx2] when Z.to_int idx1 >= 0 && Z.to_int idx2 = -1 ->
             begin match annots_arr.(Z.to_int idx1) with
             | AAllocation (_, fa1) ->
               AAllocation (bhvs, concat_allocation fa1 fa2)
             | other -> other
             end
           | _ -> AAllocation (bhvs, fa2)
           end)
      pc_res

  let concat_loop_assigns_allocation start_pos annots bhvs2 a2 fa2 =
    (* NB: this is supposed to merge assigns related to named behaviors, in
       case of annotation like
       for a,b: assigns x,y;
       for b,c: assigns z,t;
       DO NOT CALL this function for loop assigns not attached to specific
       behaviors.
     *)
    assert (bhvs2 <> []);
    if fa2 == FreeAllocAny && a2 == WritesAny
    then annots
    else concat_loop_assigns_allocation_verified start_pos annots bhvs2 a2 fa2

  let obsolete name ~loc ~now =
    Kernel.warning ~loc
      "Parsing obsolete ACSL construct '%s'. '%s' should be used instead."
      name now

  let escape str =
    string_of_bstring (PC.api_escape_acsl_label (bstring_of_string str))

  let cv_const = ("const", [])
  let cv_volatile = ("volatile", [])
  let cv_ghost = ("ghost", [])

  let toplevel_pred tp_kind tp_statement = { tp_kind; tp_statement }

  let extension ext_clause ext_plugin ext_content =
    {ext_clause; ext_plugin; ext_content}

  let import loader module_name module_alias =
    let import_loader =
      match loader with
      | None -> None
      | Some (loader_name, loader_plugin) ->
          Some {loader_name;loader_plugin}
    in
    LDimport { import_loader; module_name; module_alias}


%}

/*****************************************************************************/
/* IMPORTANT NOTE: When you add a new token, be sure that it will be         */
/* recognized by the any: rule at the end of this file.                      */
/* Otherwise, the token will not be usable inside a contract.                */
/*****************************************************************************/

%token EXT_SPEC_MODULE EXT_SPEC_FUNCTION EXT_SPEC_CONTRACT EXT_SPEC_INCLUDE
%token EXT_SPEC_AT EXT_SPEC_LET
%token <string> LONGIDENT IDENTIFIER TYPENAME IDENTIFIER_EXT IDENTIFIER_LOADER
%token <bool*string> STRING_LITERAL
%token <string> INT_CONSTANT
%token <string> FLOAT_CONSTANT
%token <string> STRING_CONSTANT
%token <string> WSTRING_CONSTANT
%token LPAR RPAR IF ELSE COLON COLON2 COLONCOLON DOT DOTDOT DOTDOTDOT
%token INT INTEGER REAL BOOLEAN BOOL FLOAT FLOAT32 FLOAT64 LT GT LE GE EQ NE
%token COMMA RARROW LARROW EQUAL PLUS_EQ MINUS_EQ COLON_EQ STAR_EQ SLASH_EQ
%token PERCENT_EQ PIPE_EQ AND_EQ CIRC_EQ
%token FORALL EXISTS IFF IMPLIES AND OR NOT SEPARATED
%token TRUE FALSE OLD AS AT RESULT
%token BLOCK_LENGTH BASE_ADDR OFFSET VALID VALID_READ VALID_INDEX VALID_RANGE
%token OBJECT_POINTER VALID_FUNCTION POINTER_COMPARABLE
%token ALLOCATION STATIC REGISTER AUTOMATIC DYNAMIC UNALLOCATED
%token ALLOCABLE FREEABLE FRESH
%token DOLLAR QUESTION MINUS PLUS STAR AMP SLASH PERCENT LSQUARE RSQUARE EOF
%token GLOBAL INVARIANT VARIANT DECREASES FOR LABEL ASSERT CHECK ADMIT
%token SEMICOLON NULL EMPTY
%token REQUIRES ENSURES ALLOCATES FREES ASSIGNS LOOP NOTHING FROM
%token CHECK_REQUIRES CHECK_LOOP CHECK_INVARIANT CHECK_LEMMA
%token CHECK_ENSURES CHECK_EXITS CHECK_CONTINUES CHECK_BREAKS CHECK_RETURNS
%token ADMIT_REQUIRES ADMIT_LOOP ADMIT_INVARIANT ADMIT_LEMMA
%token ADMIT_ENSURES ADMIT_EXITS ADMIT_CONTINUES ADMIT_BREAKS ADMIT_RETURNS
%token <string * string> EXT_GLOBAL_ELIST EXT_GLOBAL_EDEFAULT
%token <string * string> EXT_GLOBAL_EBEHAVIOR EXT_GLOBAL_EVALUE
%token <string * string> EXT_GLOBAL_EBLOCK EXT_GLOBAL_ECONTROL
%token <string * string> EXT_GLOBAL_EFUNCTION EXT_GLOBAL_EPREDICATE
%token <string * string> EXT_GLOBAL_ETYPEDEF
%token <string * string> EXT_CODE_ANNOT_ELIST EXT_CODE_ANNOT_EBLOCK
%token <string * string> EXT_CONTRACT_ELIST EXT_CONTRACT_EBLOCK
%token <string * string> EXT_LOADER EXT_LOADER_PLUGIN
%token EXITS BREAKS CONTINUES RETURNS
%token VOLATILE READS WRITES
%token LOGIC PREDICATE INDUCTIVE AXIOM LEMMA LBRACE RBRACE
%token AXIOMATIC MODULE IMPORT
%token MODEL CASE
%token VOID CHAR SIGNED UNSIGNED SHORT LONG DOUBLE STRUCT ENUM UNION
%token BSUNION INTER
%token TYPE BEHAVIOR BEHAVIORS ASSUMES COMPLETE DISJOINT
%token TERMINATES
%token BIFF BIMPLIES STARHAT HAT HATHAT PIPE TILDE GTGT LTLT
%token ALIGNOF SIZEOF LAMBDA LET
%token TYPEOF BSTYPE
%token WITH CONST GHOST
%token INITIALIZED DANGLING ALIGNED
%token LSQUAREPIPE RSQUAREPIPE
%token IN
%token PI

%right prec_named
%nonassoc prec_forall prec_exists prec_lambda LET
%right QUESTION prec_question
%left IFF
%right IMPLIES
%left OR
%left HATHAT
%left AND
%left BIFF
%right BIMPLIES
%left PIPE
%left HAT
%left STARHAT
%left AMP
%nonassoc IN
%left LTLT GTGT
%left PLUS MINUS
%left STAR SLASH PERCENT
%right prec_cast TILDE NOT prec_unary_op
%left DOT RARROW LSQUARE

%type <Logic_ptree.lexpr> lexpr_eof
%start lexpr_eof

%type <Logic_ptree.lexpr list> lexpr_list_eof
%start lexpr_list_eof

%type <Logic_ptree.annot> annot
%start annot

%type <Logic_ptree.spec> spec
%start spec

%type <Logic_ptree.ext_spec> ext_spec
%start ext_spec

%%

/*** predicates and terms ***/

lexpr_list_eof:
| lexpr_list EOF { $1 }
;

lexpr_list:
| /* epsilon */ { [] }
| ne_lexpr_list { $1 }
;

ne_lexpr_list:
| lexpr                     { [$1] }
| lexpr COMMA ne_lexpr_list { $1 :: $3 }
;

lexpr_eof:
| lexpr EOF { $1 }
;

lexpr_option:
| /* epsilon */ { None }
| lexpr         { Some $1 }
;

lexpr:
/* predicates */
| lexpr IMPLIES lexpr { info $sloc (PLimplies ($1, $3)) }
| lexpr IFF lexpr { info $sloc (PLiff ($1, $3)) }
| lexpr OR lexpr { info $sloc (plor $1 $3) }
| lexpr AND lexpr { info $sloc (pland $1 $3) }
| lexpr HATHAT lexpr { info $sloc (PLxor ($1, $3)) }
/* terms */
| lexpr AMP lexpr { info $sloc (PLbinop ($1, Bbw_and, $3)) }
| lexpr PIPE lexpr { info $sloc (PLbinop ($1, Bbw_or, $3)) }
| lexpr HAT lexpr { info $sloc (PLbinop ($1, Bbw_xor, $3)) }
| lexpr BIMPLIES lexpr
    { info $sloc (PLbinop (info $sloc (PLunop (Ubw_not, $1)), Bbw_or, $3)) }
| lexpr BIFF lexpr
    { info $sloc (PLbinop (info $sloc (PLunop (Ubw_not, $1)), Bbw_xor, $3)) }
| lexpr IN lexpr
    { info $sloc (PLapp ("\\subset", [], [info $sloc (PLset [$1]);$3])) }
| lexpr QUESTION lexpr COLON2 lexpr %prec prec_question
    { info $sloc (PLif ($1, $3, $5)) }
/* both terms and predicates */
| any_identifier COLON lexpr %prec prec_named { info $sloc (PLnamed ($1, $3)) }
| string COLON lexpr %prec prec_named
    { let (iswide,str) = $1 in
      if iswide then begin
         let l = loc $sloc in
         raise (Not_well_formed (l, "Wide strings are not allowed as labels."))
       end;
      let str = escape str in
       info $sloc (PLnamed (str, $3))
     }
| lexpr_rel { $1 }
;

lexpr_rel:
| lexpr_end_rel { $1 }
| lexpr_inner rel_list
    { let rel, rhs, _, oth_rel = $2 in
      let loc = Fileloc.join $1.lexpr_loc rhs.lexpr_loc in
      let relation = loc_info loc (PLrel($1,rel,rhs)) in
      match oth_rel with
        | None -> relation
        | Some oth_relation -> info $sloc (pland relation oth_relation)
    }
;

lexpr_binder:
| LET bounded_var EQUAL lexpr SEMICOLON lexpr %prec LET
    { info $sloc (PLlet($2,$4,$6))}
| FORALL binders SEMICOLON lexpr  %prec prec_forall
    { info $sloc (PLforall ($2, $4)) }
| EXISTS binders SEMICOLON lexpr  %prec prec_exists
    { info $sloc (PLexists ($2, $4)) }
| LAMBDA binders SEMICOLON lexpr  %prec prec_lambda
    { info $sloc (PLlambda ($2,$4)) }
;

lexpr_end_rel:
| lexpr_inner      { $1 }
| lexpr_binder     { $1 }
| NOT lexpr_binder { info $sloc (PLnot $2) }
;

rel_list:
| relation lexpr_end_rel
    { $1, $2, fst(relation_sense $1 Unknown), None }
| relation lexpr_inner rel_list
    { let next_rel, rhs, sense, oth_rel = $3 in
      let (sense, correct) = relation_sense $1 sense
      in
      if correct then
        let loc = Fileloc.join $2.lexpr_loc rhs.lexpr_loc in
        let my_rel = loc_info loc (PLrel($2,next_rel,rhs)) in
        let oth_rel =
          match oth_rel with
          | None -> my_rel
          | Some rel ->
            let loc = Fileloc.join $2.lexpr_loc rel.lexpr_loc in
	          loc_info loc (pland my_rel rel)
        in
        $1,$2,sense,Some oth_rel
      else begin
        let loc = loc $sloc in
        raise (Not_well_formed (loc,"Inconsistent relation chain."));
      end
    }
;

relation:
| LT { Lt }
| GT { Gt }
| LE { Le }
| GE { Ge }
| EQ { Eq }
| NE { Neq }
    /* C. Marche: added to produce better error messages */
| EQUAL
    { let l = loc $sloc in
      raise
        (Not_well_formed
          (l, "Assignment operators not allowed in annotations."))
    }
;

lexpr_inner:
| string
    { let (is_wide,content) = $1 in
      let cst = if is_wide then
        WStringConstant content
      else
        StringConstant content
      in
      info $sloc (PLconstant cst)
    }
| NOT lexpr_inner { info $sloc (PLnot $2) }
| TRUE { info $sloc PLtrue }
| FALSE { info $sloc PLfalse }
| OBJECT_POINTER opt_label_1 LPAR lexpr RPAR
    { info $sloc (PLobject_pointer ($2,$4)) }
| VALID opt_label_1 LPAR lexpr RPAR { info $sloc (PLvalid ($2,$4)) }
| VALID_READ opt_label_1 LPAR lexpr RPAR { info $sloc (PLvalid_read ($2,$4)) }
| VALID_FUNCTION LPAR lexpr RPAR { info $sloc (PLvalid_function $3) }
| VALID_INDEX opt_label_1 LPAR lexpr COMMA lexpr RPAR
    { let loc = loc $sloc in
      obsolete ~loc "\\valid_index(addr,idx)" ~now:"\\valid(addr+idx)";
      info $sloc (PLvalid ($2,info $sloc (PLbinop ($4, Badd, $6))))
    }
| VALID_RANGE opt_label_1 LPAR lexpr COMMA lexpr COMMA lexpr RPAR
    { let loc = from_pos $symbolstartpos in
      obsolete "\\valid_range(addr,min,max)"
        ~loc ~now:"\\valid(addr+(min..max))";
      info $sloc (PLvalid
        ($2,info $sloc (PLbinop ($4, Badd, (info $sloc (PLrange((Some $6),Some $8)))))))
    }
| INITIALIZED opt_label_1 LPAR lexpr RPAR { info $sloc (PLinitialized ($2,$4)) }
| DANGLING opt_label_1 LPAR lexpr RPAR { info $sloc (PLdangling ($2,$4)) }
| POINTER_COMPARABLE opt_label_1 LPAR lexpr COMMA lexpr RPAR
    { info $sloc (PLpointer_comparable ($2, $4, $6)) }
| ALIGNED LPAR lexpr COMMA lexpr RPAR { info $sloc (PLaligned ($3,$5)) }
| FRESH opt_label_2 LPAR lexpr COMMA lexpr RPAR
    { info $sloc (PLfresh ($2,$4, $6)) }
| BASE_ADDR opt_label_1 LPAR lexpr RPAR { info $sloc (PLbase_addr ($2,$4)) }
| BLOCK_LENGTH opt_label_1 LPAR lexpr RPAR
    { info $sloc (PLblock_length ($2,$4)) }
| OFFSET opt_label_1 LPAR lexpr RPAR { info $sloc (PLoffset ($2,$4)) }
| ALLOCABLE opt_label_1 LPAR lexpr RPAR { info $sloc (PLallocable ($2,$4)) }
| FREEABLE opt_label_1 LPAR lexpr RPAR { info $sloc (PLfreeable ($2,$4)) }
| ALLOCATION opt_label_1 LPAR lexpr RPAR
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\allocation"
    }
| AUTOMATIC
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\automatic"
    }
| DYNAMIC
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\dynamic"
    }
| REGISTER
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\register"
    }
| STATIC
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\static"
    }
| UNALLOCATED
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "\\unallocated"
    }
| NULL { info $sloc PLnull }
| constant { info $sloc (PLconstant $1) }
| lexpr_inner PLUS lexpr_inner { info $sloc (PLbinop ($1, Badd, $3)) }
| lexpr_inner MINUS lexpr_inner { info $sloc (PLbinop ($1, Bsub, $3)) }
| lexpr_inner STAR lexpr_inner { info $sloc (PLbinop ($1, Bmul, $3)) }
| lexpr_inner SLASH lexpr_inner { info $sloc (PLbinop ($1, Bdiv, $3)) }
| lexpr_inner PERCENT lexpr_inner { info $sloc (PLbinop ($1, Bmod, $3)) }
| lexpr_inner STARHAT lexpr_inner  { info $sloc (PLrepeat ($1, $3)) }
| lexpr_inner RARROW identifier_or_typename_full { info $sloc (PLarrow ($1, $3)) }
| lexpr_inner DOT identifier_or_typename_full { info $sloc (PLdot ($1, $3)) }
| lexpr_inner LSQUARE range RSQUARE { info $sloc (PLarrget ($1, $3)) }
| lexpr_inner LSQUARE lexpr RSQUARE { info $sloc (PLarrget ($1, $3)) }
| LSQUAREPIPE lexpr_list RSQUAREPIPE { info $sloc (PLlist $2) }
| MINUS lexpr_inner %prec prec_unary_op { info $sloc (PLunop (Uminus, $2)) }
| PLUS  lexpr_inner %prec prec_unary_op
    { (* fix informed by a verified model (Parser_core, #341) *)
      info $sloc (PLbinop (info $sloc (PLconstant (IntConstant "0")), Badd, $2)) }
| TILDE lexpr_inner { info $sloc (PLunop (Ubw_not, $2)) }
| STAR  lexpr_inner %prec prec_unary_op { info $sloc (PLunop (Ustar, $2)) }
| AMP   lexpr_inner %prec prec_unary_op { info $sloc (PLunop (Uamp, $2)) }
| SIZEOF LPAR lexpr RPAR { info $sloc (PLsizeofE $3) }
| SIZEOF LPAR cast_logic_type RPAR { info $sloc (PLsizeof $3) }
| ALIGNOF LPAR cast_logic_type RPAR { info $sloc (PLalignof $3) }
| OLD LPAR lexpr RPAR { info $sloc (PLold $3) }
| AT LPAR lexpr COMMA label_name RPAR { info $sloc (PLat ($3, $5)) }
| RESULT { info $sloc PLresult }
| SEPARATED LPAR ne_lexpr_list RPAR
    { info $sloc (PLseparated $3) }
| symbol_identifier LPAR ne_lexpr_list RPAR
    { info $sloc (PLapp ($1, [], $3)) }
| symbol_identifier LBRACE ne_label_args RBRACE LPAR ne_lexpr_list RPAR
    { info $sloc (PLapp ($1, $3, $6)) }
| symbol_identifier LBRACE ne_label_args RBRACE
    { info $sloc (PLapp ($1, $3, [])) }
| symbol_identifier  { info $sloc (PLvar $1) }
| PI  { info $sloc (PLvar "\\pi") }
| lexpr_inner GTGT lexpr_inner { info $sloc (PLbinop ($1, Brshift, $3))}
| lexpr_inner LTLT lexpr_inner { info $sloc (PLbinop ($1, Blshift, $3))}
| LPAR lexpr RPAR { info $sloc $2.lexpr_node }
| LPAR range RPAR { info $sloc $2.lexpr_node }
| LPAR cast_logic_type RPAR lexpr_inner %prec prec_cast
    { info $sloc (PLcast ($2, $4)) }
| TYPEOF LPAR lexpr RPAR { info $sloc (PLtypeof $3) }
| BSTYPE LPAR type_spec(typename) RPAR { info $sloc (PLtype $3) }
| BSTYPE LPAR type_spec(typename) stars RPAR { info $sloc (PLtype ($4 $3)) }
    /* tsets */
| EMPTY { info $sloc PLempty }
| BSUNION LPAR lexpr_list RPAR { info $sloc (PLunion $3) }
| INTER LPAR lexpr_list RPAR { info $sloc (PLinter $3) }
| LBRACE RBRACE { info $sloc (PLset []) }
/* because LONGIDENT can be both a type name or a plain identifier,
   we can't have a full lexpr here, as there would be an ambiguity
   in { x | a::b * ...: should a::b be considered as a type (hence
   we are parsing a comprehension with a binder), or an identifier
   (hence, we are still parsing an lexpr).
*/
| LBRACE lexpr_inner RBRACE
    { info $sloc (PLset [$2]) }
| LBRACE lexpr_inner COMMA lexpr_list RBRACE
    { info $sloc (PLset ($2 :: $4)) }
| LBRACE lexpr_inner PIPE binders RBRACE
    { info $sloc (PLcomprehension ($2,$4,None)) }
| LBRACE lexpr_inner PIPE binders SEMICOLON lexpr RBRACE
    { info $sloc (PLcomprehension ($2,$4,Some $6)) }
/* Aggregated object initialization */
| LBRACE field_init RBRACE
    { info $sloc (PLinitField($2)) }
| LBRACE array_init RBRACE
    { info $sloc (PLinitIndex($2)) }
| LBRACE lexpr_inner WITH update RBRACE
    { List.fold_left
	      (fun a (path,upd_val) -> info $sloc (PLupdate(a,path,upd_val))) $2 $4
    }
| LBRACE lexpr_inner WITH updext RBRACE
    { List.fold_left
	      (fun a (path,op,upd_val) -> info $sloc (PLupdExt(a,path,op,upd_val))) $2 $4
    }
/*
| LET bounded_var EQUAL lexpr SEMICOLON lexpr %prec LET { info $sloc (PLlet($2,$4,$6))}*/
;

ne_label_args:
| identifier_or_typename_full                     { [ $1 ] }
| identifier_or_typename_full COMMA ne_label_args { $1 :: $3 }
;

string:
| STRING_LITERAL { $1 }
| string STRING_LITERAL
    { let (is_wide,prefix) = $1 in
      let (is_wide2,suffix) = $2 in
      (is_wide || is_wide2, prefix ^ suffix)
    }
;

range:
| lexpr_option DOTDOT lexpr_option { info $sloc (PLrange($1,$3)) }
;

/*** Aggregated object initialization ***/

field_path_elt:
| DOT identifier_or_typename_full { $2 }
;

field_init_elt:
| field_path_elt EQUAL lexpr { ($1, $3) }
;

field_init:
| field_init_elt                  { [$1] }
| field_init_elt COMMA field_init { $1::$3 }
;

array_path_elt:
| LSQUARE lexpr RSQUARE { $2 }
| LSQUARE range RSQUARE { $2 }
;

array_init_elt:
| array_path_elt EQUAL lexpr { ($1, $3) }
;

array_init:
| array_init_elt                  { [$1] }
| array_init_elt COMMA array_init { $1::$3 }
;

/*** Functional update ***/
update:
| update_elt                    { [$1] }
| update_elt COMMA update_comma { $1::$3 }
;

update_comma:
| /* epsilon */                 { [] }
| update_elt                    { [$1] }
| update_elt COMMA update_comma { $1::$3 }
;

update_elt:
| path EQUAL lexpr                     { $1, PLupdateTerm $3 }
| path EQUAL LBRACE WITH update RBRACE { $1, PLupdateCont $5 }
;

updext:
| updext_elt                            { [$1] }
| updext_elt SEMICOLON updext_semicolon { $1::$3 }
;

updext_semicolon:
| /* epsilon */                         { [] }
| updext_elt                            { [$1] }
| updext_elt SEMICOLON updext_semicolon { $1::$3 }
;

updext_elt:
| identifier_or_typename_full update_op lexpr                     { $1, $2, PLupdateTerm $3 }
| identifier_or_typename_full update_op LBRACE WITH updext RBRACE { $1, $2, PLupdExtCont $5 }
| identifier_or_typename_full update_op LBRACE WITH update RBRACE { $1, $2, PLupdateCont $5 }
;

update_op:
| EQ         { UPeq }
| EQUAL      { UPequal }
| COLON_EQ   { UPcolon_eq }
| PLUS_EQ    { UPplus_eq }
| MINUS_EQ   { UPminus_eq }
| STAR_EQ    { UPstar_eq }
| SLASH_EQ   { UPslash_eq }
| PERCENT_EQ { UPpercent_eq }
| PIPE_EQ    { UPpipe_eq }
| AND_EQ     { UPand_eq }
| CIRC_EQ    { UPcirc_eq }
| RARROW     { UPrarrow }
| LARROW     { UPlarrow }
;

path:
| path_elt      { [$1] }
| path_elt path { $1::$2 }
;

path_elt:
| field_path_elt { PLpathField $1 }
| array_path_elt { PLpathIndex $1 }
;

/*** binders ***/

binders:
| binders_reentrance { let (_lt, vars) = $1 in vars }
;

binders_reentrance:
| decl_spec { let (lt, var) = $1 in (lt, [var]) }
| binders_reentrance COMMA decl_spec
    { let _, vars = $1 in
      let (lt, var) = $3 in
      (lt, vars @ [ var ])
    }
| binders_reentrance COMMA var_spec
    { let last_type_spec, vars = $1 in
      (last_type_spec, vars @
        [ let (modif, name) = $3 in (modif last_type_spec, name)])
    }
;

decl_spec:
| type_spec(typesymbol) var_spec
    { ($1, let (modif, name) = $2 in (modif $1, name)) }
;

var_spec:
| var_spec_bis
    { let (outer, inner,name) = $1 in
      ((fun x -> outer (inner x)), name)
    }
| stars var_spec_bis
    { let (outer, inner, name) = $2 in
      ((fun x -> outer (inner ($1 x))), name)
    }
;

constant:
| INT_CONSTANT     { IntConstant $1 }
| FLOAT_CONSTANT   { FloatConstant $1 }
| STRING_CONSTANT  { StringConstant $1 }
| WSTRING_CONSTANT { WStringConstant $1 }
;

array_size:
| /* epsilon */ { None }
| lexpr         {Some $1}
;

var_spec_bis:
| full_identifier
    { ((fun x -> x),(fun x -> x), $1) }
| var_spec_bis LSQUARE array_size RSQUARE
    { let (outer, inner, name) = $1 in
      (outer, (fun x -> inner (LTarray (x,$3))), name)
    }
| LPAR var_spec RPAR
    { let (modif, name) = $2 in
      (modif, (fun x -> x), name)
    }
| var_spec_bis LPAR abs_param_type_list RPAR
    { let (outer, inner,name) = $1 in
      let params = $3 in
      (outer, (fun x -> inner (LTarrow (params,x))), name)
    }
;

abs_param_type_list:
| /* epsilon */  { [ ] }
| abs_param_list { $1 }
| abs_param_list COMMA DOTDOTDOT
    { let loc = from_pos $symbolstartpos in
      Kernel.not_yet_implemented ~loc "variadic C function types"
    }
;

abs_param_list:
| abs_param                      { [ $1 ] }
| abs_param_list COMMA abs_param { $1 @ [ $3 ] }
;

/* TODO: abs_param should be less restrictive than parameter
since its name can be omitted
*/
abs_param:
| type_spec(identifier_or_typename) abs_spec_option { $2 $1 }
| parameter                                         { fst $1 }
;

ne_parameters:
| parameter                     { [$1] }
| parameter COMMA ne_parameters { $1 :: $3 }
;

parameter:
| type_spec(identifier_or_typename) var_spec
  { let (modif, name) = $2 in
    (modif $1, name)
  }
;


/*** type expressions ***/

logic_type_gen(tname):
| type_spec(tname) abs_spec_option { $2 $1 }
;

typename:
| name = TYPENAME { name }
;

typesymbol:
| name = TYPENAME  { name }
| name = LONGIDENT { name }
/* TODO treat the case of an ACSL keyword that is also a typedef */
;

logic_type:
| logic_type_gen(typesymbol) { $1 }
;

cv:
| CONST    { cv_const }
| VOLATILE { cv_volatile }
| GHOST    { cv_ghost }
;

type_spec_cv:
| type_spec(TYPENAME) cv_after { $2 $1 }
| cv type_spec_cv              { LTattribute ($2, $1) }
;

cv_after:
| /* epsilon */ { fun t -> t }
| cv cv_after   { fun t -> $2 (LTattribute (t,$1)) }
;

cast_logic_type:
| type_spec_cv abs_spec_cv_option { $2 $1 }
;

logic_rt_type:
| logic_type_gen(identifier_or_typename) { $1 }
;

abs_spec_option:
| /* epsilon */ { fun t -> t }
| abs_spec      { $1 }
;

abs_spec_cv_option:
| /* epsilon */ { fun t -> t }
| abs_spec_cv   { $1 }
;

abs_spec:
|                    tabs { $1 }
| stars                   { $1 }
| stars              tabs { fun t -> $2 ($1 t) }
| stars abs_spec_bis      { fun t -> $2 ($1 t) }
| stars abs_spec_bis tabs { fun t -> $2 ($3 ($1 t)) }
|       abs_spec_bis tabs { fun t -> $1 ($2 t) }
|       abs_spec_bis      { $1 }
;

abs_spec_cv:
|                          tabs { $1 }
| stars_cv                      { $1 }
| stars_cv                 tabs { fun t -> $2 ($1 t) }
| stars_cv abs_spec_bis_cv      { fun t -> $2 ($1 t) }
| stars_cv abs_spec_bis_cv tabs { fun t -> $2 ($3 ($1 t)) }
|          abs_spec_bis_cv tabs { fun t -> $1 ($2 t) }
|          abs_spec_bis_cv      { $1 }
;

abs_spec_bis:
| LPAR abs_spec RPAR                         { $2 }
| abs_spec_bis LPAR abs_param_type_list RPAR { fun t -> $1 (LTarrow($3,t)) };
;

abs_spec_bis_cv:
| LPAR abs_spec_cv RPAR                         { $2 }
| abs_spec_bis_cv LPAR abs_param_type_list RPAR { fun t -> $1 (LTarrow($3,t)) };
;

stars:
| STAR       { fun t -> LTpointer t }
| stars STAR { fun t -> (LTpointer ($1 t)) }
;

stars_cv:
| STAR             { fun t -> LTpointer t }
| STAR cv          { fun t -> LTattribute ((LTpointer t), $2) }
| stars_cv STAR    { fun t -> (LTpointer ($1 t)) }
| stars_cv STAR cv { fun t -> (LTattribute ((LTpointer ($1 t)), $3)) }
;

tabs:
| LSQUARE array_size RSQUARE      { fun t -> LTarray (t,$2) }
| LSQUARE array_size RSQUARE tabs { fun t -> (LTarray ($4 t,$2)) }
;

type_spec(tname):
| INTEGER            { LTinteger }
| REAL               { LTreal }
| BOOLEAN            { LTboolean }
| VOID               { LTvoid }
| BOOL               { LTint IBool }
| CHAR               { LTint IChar }       /** [char] */
| SIGNED CHAR        { LTint ISChar }      /** [signed char] */
| UNSIGNED CHAR      { LTint IUChar }      /** [unsigned char] */
| INT                { LTint IInt }        /** [int] */
| SIGNED INT         { LTint IInt }        /** [int] */
| UNSIGNED INT       { LTint IUInt }       /** [unsigned int] */
| UNSIGNED           { LTint IUInt }
| SHORT              { LTint IShort }      /** [short] */
| SIGNED SHORT       { LTint IShort }      /** [short] */
| UNSIGNED SHORT     { LTint IUShort }     /** [unsigned short] */
| SHORT INT          { LTint IShort }      /** [short] */
| SIGNED SHORT INT   { LTint IShort }      /** [short] */
| UNSIGNED SHORT INT { LTint IUShort }     /** [unsigned short] */
| LONG               { LTint ILong }       /** [long] */
| SIGNED LONG        { LTint ILong }       /** [long] */
| UNSIGNED LONG      { LTint IULong }      /** [unsigned long] */
| SIGNED LONG INT    { LTint ILong }       /** [long] */
| LONG  INT          { LTint ILong }       /** [long] */
| UNSIGNED LONG INT  { LTint IULong }      /** [unsigned long] */
| LONG LONG          { LTint ILongLong }   /** [long long] (or [_int64] on
					   Microsoft Visual C) */
| SIGNED LONG LONG   { LTint ILongLong }   /** [long long] (or [_int64] on
					   Microsoft Visual C) */
| UNSIGNED LONG LONG { LTint IULongLong }  /** [unsigned long long]
                                (or [unsigned _int64] on Microsoft Visual C) */
| LONG LONG INT      { LTint ILongLong }   /** [long long] (or [_int64] on
					   Microsoft Visual C) */
| SIGNED LONG LONG INT { LTint ILongLong }   /** [long long] (or [_int64] on
					   Microsoft Visual C) */
| UNSIGNED LONG LONG INT { LTint IULongLong }  /** [unsigned long long]
                                (or [unsigned _int64] on Microsoft Visual C) */
| FLOAT              { LTfloat FFloat }
| FLOAT32            { LTfloat FFloat32 }
| FLOAT64            { LTfloat FFloat64 }
| DOUBLE             { LTfloat FDouble }
| LONG DOUBLE        { LTfloat FLongDouble }
| STRUCT id = identifier_or_typename_full { LTstruct id }
| ENUM id = identifier_or_typename_full   { LTenum id }
| UNION id = identifier_or_typename_full  { LTunion id }
| name = tname                                        { LTnamed (name,[]) }
| name = tname LT prms = ne_logic_type_list(tname) GT { LTnamed(name,prms) }
;

ne_logic_type_list(tname):
| l = separated_nonempty_list(COMMA,logic_type_gen(tname)) { l }
;

symbol_identifier:
| id = full_identifier { id }
| name = LONGIDENT     { name }
;

full_identifier:
| id = identifier { id }
| ADMIT { "admit" }
| ALLOCATES { "allocates" }
| ASSERT { "assert" }
| ASSIGNS { "assigns" }
| ASSUMES { "assumes" }
| AXIOM { "axiom" }
| AXIOMATIC { "axiomatic" }
| BEHAVIOR { "behavior" }
| BREAKS { "breaks" }
| CHECK { "check" }
| COMPLETE { "complete" }
| CONTINUES { "continues" }
| DECREASES { "decreases" }
| DISJOINT { "disjoint" }
| ENSURES { "ensures" }
| EXITS { "exits" }
| FREES { "frees" }
| GLOBAL { "global" }
| IMPORT { "import" }
| INDUCTIVE { "inductive" }
| INVARIANT { "invariant" }
| LEMMA { "lemma" }
| LOGIC { "logic" }
| LOOP { "loop" }
| MODEL { "model" }
| MODULE { "module" }
| PREDICATE { "predicate" }
| REQUIRES { "requires" }
| RETURNS { "returns" }
| TERMINATES { "terminates" }
| TYPE { "type" }
| VARIANT { "variant" }
| EXT_SPEC_MODULE { "module" }
| EXT_SPEC_FUNCTION { "function" }
| EXT_SPEC_CONTRACT { "contract" }
| EXT_SPEC_INCLUDE { "include" }
| EXT_SPEC_AT { "at" }
| EXT_SPEC_LET { "let" }
| id = EXT_CODE_ANNOT_ELIST { fst id }
| id = EXT_CODE_ANNOT_EBLOCK { fst id }
| id = EXT_CONTRACT_ELIST { fst id }
| id = EXT_CONTRACT_EBLOCK { fst id }
| id = EXT_GLOBAL_ELIST { fst id }
| id = EXT_GLOBAL_EDEFAULT { fst id }
| id = EXT_GLOBAL_EBEHAVIOR { fst id }
| id = EXT_GLOBAL_EVALUE { fst id }
| id = EXT_GLOBAL_EBLOCK { fst id }
| id = EXT_GLOBAL_ECONTROL { fst id }
| id = EXT_GLOBAL_EFUNCTION { fst id }
| id = EXT_GLOBAL_EPREDICATE { fst id }
| id = EXT_GLOBAL_ETYPEDEF { fst id }
| id = EXT_LOADER { fst id }
| id = EXT_LOADER_PLUGIN { fst id }
| id = IDENTIFIER_EXT { id }
| id = IDENTIFIER_LOADER { id }
;

%inline unknown_extension:
| id=IDENTIFIER_EXT content=extension_content { (id,content) }
;

/*** ACSL extension for external spec file ***/

ext_spec:
| ext_global_clauses_opt ext_module_specs_opt ext_global_specs_opt EOF
    { (None,$1,$2)::$3 }
;

ext_global_clauses_opt:
| /* epsilon */      { [] }
| ext_global_clauses { $1 }
;

ext_global_clauses:
| ext_global_clause                    { [$1] }
| ext_global_clause ext_global_clauses { $1::$2 }
;

ext_global_clause:
| decl
    { Ext_decl (loc_decl $sloc $1) }
| GLOBAL EXT_SPEC_LET any_identifier EQUAL lexpr SEMICOLON
    { Ext_macro (true, $3, $5) }
| EXT_SPEC_LET any_identifier EQUAL lexpr SEMICOLON
    { Ext_macro (false, $2, $4) }
| EXT_SPEC_INCLUDE string SEMICOLON
    { let b,s = $2 in Ext_include(b,s, loc $sloc) }
;

ext_global_specs_opt:
| /* epsilon */    { [] }
| ext_global_specs { $1 }
;

ext_global_specs:
| ext_global_spec                  { [$1] }
| ext_global_spec ext_global_specs { $1::$2 }
;

ext_global_spec:
| ext_module_markup ext_global_clauses_opt ext_module_specs { (Some $1),$2,$3 }
| ext_module_markup ext_global_clauses_opt                  { (Some $1),$2,[] }
;

ext_module_specs_opt:
| /* epsilon */                  { [] }
| ext_module_specs               { $1 }
| ext_fun_specs                  { [None, $1] }
| ext_fun_specs ext_module_specs { (None, $1)::$2 }
;

ext_module_specs:
| ext_module_spec                  { [$1] }
| ext_module_spec ext_module_specs { $1::$2 }
;

ext_module_spec:
| ext_function_markup ext_function_specs_opt { (Some $1),$2 }
;

ext_function_specs_opt:
| /* epsilon */      { [] }
| ext_function_specs { $1 }
;

ext_function_specs:
| ext_at_stmt_markup                   { []}
| ext_function_spec                    { [$1] }
| ext_function_spec ext_function_specs { $1::$2 }
;

ext_function_spec:
| ext_global_clause { Ext_glob $1 }
| ext_fun_spec      { $1 }
;

ext_fun_specs:
| ext_fun_spec               { [$1] }
| ext_fun_spec ext_fun_specs { $1::$2 }
;

ext_fun_spec:
| ext_at_stmt_markup ext_stmt_loop_spec { Ext_stmt($1,$2,loc $sloc) }
| ext_contract_markup contract          { let s,pos = $2 in Ext_spec (s,pos) }
;

ext_stmt_loop_spec:
| annotation { $1 }
| ext_contract_markup contract
    { let s, pos = $2 in
      Acode_annot (pos, AStmtSpec ([],s))
    }
;

ext_identifier_opt:
| /* epsilon*/   { "" }
| ext_identifier { $1 }
;

ext_identifier:
| any_identifier { $1 }
;

ext_module_markup:
| EXT_SPEC_MODULE ext_identifier COLON { $2 }
;

ext_function_markup:
| EXT_SPEC_FUNCTION ext_identifier COLON { $2, loc $sloc }
;

ext_contract_markup:
| EXT_SPEC_CONTRACT ext_identifier_opt COLON { $2 }
;

stmt_markup:
| any_identifier { $1 }
| INT_CONSTANT   { $1 }
;

stmt_markup_attr:
| stmt_markup                  { [$1] }
| stmt_markup stmt_markup_attr { $1 :: $2 }
;

ext_at_stmt_markup:
| EXT_SPEC_AT stmt_markup_attr COLON { $2 }
;

/*** function and statement contracts ***/

spec:
| contract EOF { fst $1 }
;

contract:
| clauses_list behaviors complete_or_disjoint
    { let { assumes; requires; extended; terminates; decreases; allocation;
            assigns; post_cond } = $1 in
      if assumes <> []
      then
        raise (Not_well_formed
                (loc $loc($1), "Assumes outside behaviors is not allowed."));
      let (completes,disjoints) = $3 in
      let behaviors =
        if requires <> [] || post_cond <> [] ||
           allocation <> FreeAllocAny || assigns <> WritesAny ||
           extended <> []
        then
          (Cabshelper.mk_behavior ~requires ~post_cond ~assigns ~allocation
                                  ~extended ())::$2
        else if Option.is_some terminates || Option.is_some decreases ||
                $2 <> [] || completes <> [] || disjoints <> []
        then
          $2
        else
          raise (Not_well_formed
                  (loc $sloc, "Empty annotation is not allowed."))
      in
        { spec_terminates = terminates;
          spec_variant = decreases;
          spec_behavior = behaviors;
          spec_complete_behaviors = completes;
          spec_disjoint_behaviors = disjoints;
        }, loc $sloc
    }
;

behaviors:
| /* epsilon */ { [] }
| ne_behaviors  { $1 }
;

ne_behaviors:
| BEHAVIOR behavior_name COLON clauses_list behaviors
    { let { assumes; requires; extended; terminates; decreases; allocation;
            assigns; post_cond } = $4 in
      if Option.is_some terminates
      then
        raise
          (Not_well_formed
            (loc $loc($4), "Terminates in behaviors is not allowed."));
      if Option.is_some decreases
      then
        raise
          (Not_well_formed
            (loc $loc($4), "Decreases in behaviors is not allowed."));
      if assumes = [] && requires = [] && post_cond = [] &&
         allocation = FreeAllocAny && assigns = WritesAny && extended = []
      then
        raise
          (Not_well_formed
            (loc $loc($4), "Empty named behavior is not allowed."));
      let behaviors = $5 in
      let b = Cabshelper.mk_behavior ~name:$2 ~assumes ~requires ~post_cond
                                     ~assigns ~allocation ~extended ()
      in b::behaviors
    }
;

complete_or_disjoint:
| /* epsilon */           { [],[] }
| ne_complete_or_disjoint { $1 }
;

ne_complete_or_disjoint:
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON complete_or_disjoint
    { let complete,disjoint = $5 in $3::complete, disjoint }
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON complete_or_disjoint
    { let complete,disjoint = $5 in complete,$3::disjoint }
/* complete behaviors decreases; is valid (provided there's a behavior
   named decreases)
*/
| COMPLETE BEHAVIORS ne_behavior_name_list clause_kw { missing $loc($3) ";" $4 }
| DISJOINT BEHAVIORS ne_behavior_name_list clause_kw { missing $loc($3) ";" $4 }
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON BEHAVIOR
    { clause_order $loc($2) "list of behaviors" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON BEHAVIOR
    { clause_order $loc($2) "list of behaviors" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON ASSUMES
    { clause_order $loc($2) "assumes" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON ASSUMES
    { clause_order $loc($2) "assumes" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON REQUIRES
    { clause_order $loc($2) "requires" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON REQUIRES
    { clause_order $loc($2) "requires" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON CHECK_REQUIRES
    { clause_order $loc($2) "requires" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON CHECK_REQUIRES
    { clause_order $loc($2) "requires" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON ADMIT_REQUIRES
    { clause_order $loc($2) "requires" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON ADMIT_REQUIRES
    { clause_order $loc($2) "requires" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON ext_kw
    { clause_order $loc($2) "extension" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON ext_kw
    { clause_order $loc($2) "extension" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON TERMINATES
    { clause_order $loc($2) "terminates" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON TERMINATES
    { clause_order $loc($2) "terminates" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON DECREASES
    { clause_order $loc($2) "decreases" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON DECREASES
    { clause_order $loc($2) "decreases" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON post_cond
    { clause_order $loc($2) "post_cond" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON post_cond
    { clause_order $loc($2) "post_cond" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON allocation
    { clause_order $loc($2) "allocation" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON allocation
    { clause_order $loc($2) "allocation" "disjoint behaviors"}
| COMPLETE BEHAVIORS behavior_name_list SEMICOLON ASSIGNS
    { clause_order $loc($2) "assigns" "complete behaviors"}
| DISJOINT BEHAVIORS behavior_name_list SEMICOLON ASSIGNS
    { clause_order $loc($2) "assigns" "disjoint behaviors"}
;

ext_kw:
| EXT_CONTRACT_ELIST {}
| EXT_CONTRACT_EBLOCK {}
;

clauses_list:
| /* epsilon */ { empty_clauses_list () }
| ASSUMES lexpr SEMICOLON clauses_list
    { { $4 with assumes = $2::$4.assumes } }
| REQUIRES lexpr SEMICOLON clauses_list
    { check_clause_order $loc($2) $4 "requires" Pre_clauses;
      { $4 with requires = toplevel_pred Assert $2::$4.requires }
    }
| CHECK_REQUIRES lexpr SEMICOLON clauses_list
    { check_clause_order $loc($2) $4 "requires" Pre_clauses;
      { $4 with requires = toplevel_pred Check $2::$4.requires }
    }
| ADMIT_REQUIRES lexpr SEMICOLON clauses_list
    { check_clause_order $loc($2) $4 "requires" Pre_clauses;
      { $4 with requires = toplevel_pred Admit $2::$4.requires }
    }
| contract_extension clauses_list
    { check_clause_order $loc($1) $2 "extended" Pre_clauses;
      { $2 with extended = $1::$2.extended }
    }
| TERMINATES lexpr SEMICOLON clauses_list
    { if $4.terminates <> None
      then
        raise
          (Not_well_formed
            (loc $loc($1), "A contract can contain at most one terminates clause."));
      check_clause_order $loc($2) $4 "terminates" Post_clauses;
      { $4 with terminates = Some($2)}
    }
| DECREASES variant SEMICOLON clauses_list
    { if $4.decreases <> None
      then
        raise
          (Not_well_formed
            (loc $loc($1), "A contract can contain at most one decreases clause."));
      check_clause_order $loc($2) $4 "decreases" Post_clauses;
      { $4 with decreases = Some($2) }
    }
| post_cond_kind lexpr SEMICOLON clauses_list
    { check_clause_order $loc($2) $4 "post_cond" Post_clauses;
      let tp_kind, kind = $1 in
      { $4 with post_cond = (kind,toplevel_pred tp_kind $2)::$4.post_cond }
    }
| allocation SEMICOLON clauses_list
    { check_clause_order $loc($1) $3 "allocates" Post_clauses;
      { $3 with allocation = concat_allocation $3.allocation $1 }
    }
| ASSIGNS assigns SEMICOLON clauses_list
    { check_clause_order $loc($2) $4 "assigns" Post_clauses;
      { $4 with assigns = concat_assigns $sloc $4.assigns $2 }
    }
| unknown_extension SEMICOLON clauses_list
    { check_clause_order $loc($1) $3 "extended" Pre_clauses;
      $3
    }
| ASSUMES lexpr clause_kw { missing $loc($2) ";" $3 }
| REQUIRES lexpr clause_kw { missing $loc($2) ";" $3 }
| CHECK_REQUIRES lexpr clause_kw { missing $loc($2) ";" $3 }
| ADMIT_REQUIRES lexpr clause_kw { missing $loc($2) ";" $3 }
| EXT_CONTRACT_ELIST ne_extension_content clause_kw { missing $loc($2) ";" $3 }
| TERMINATES lexpr clause_kw { missing $loc($2) ";" $3 }
| DECREASES variant clause_kw { missing $loc($2) ";" $3 }
| post_cond_kind lexpr clause_kw { missing $loc($2) ";" $3 }
| allocation clause_kw { missing $loc($1) ";" $2 }
| ASSIGNS assigns clause_kw { missing $loc($2) ";" $3 }
;

contract_extension:
| EXT_CONTRACT_ELIST extension_content SEMICOLON
    { let clause, plugin = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_list $2)
      in
      extension clause plugin content
    }
| ext_contract_eblock_header LBRACE ext_pe_decl_list RBRACE
    { let (clause, plugin), id = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_block (id, $3))
      in
      extension clause plugin content
    }
;

ext_contract_eblock_header:
| EXT_CONTRACT_EBLOCK any_identifier { Logic_env.push_scope $1; $1,$2 }
;

variant:
| lexpr FOR full_identifier { ($1, Some $3) }
| lexpr                     { ($1, None) }
;

allocation:
| ALLOCATES zones { FreeAlloc([],$2) }
| FREES zones     { FreeAlloc($2,[]) }
;

/* possibly empty list of terms, for ACSL extensions registered by plugins. */
extension_content:
| /* epsilon */ { [] }
| zones         { $1 }
;

ne_extension_content:
| zones { $1 }
;

post_cond_kind:
| post_cond { fst $1 }
;

// use that to detect potentially missing ';' at end of clause
clause_kw:
| ADMIT_REQUIRES { "admit requires" }
| ADMIT_INVARIANT { "admit invariant" }
| ADMIT_LEMMA { "admit lemma" }
| ADMIT_LOOP { "admit loop" }
| CHECK_REQUIRES { "check requires" }
| CHECK_INVARIANT { "check invariant" }
| CHECK_LEMMA { "check lemma" }
| CHECK_LOOP { "check loop" }
| REQUIRES { "requires" }
| ASSUMES {"assumes"}
| ASSIGNS { "assigns" }
| post_cond { snd $1 }
| DECREASES { "decreases"}
| BEHAVIOR { "behavior"}
| ALLOCATES {"allocates"}
| FREES {"frees"}
| COMPLETE {"complete"}
| DISJOINT {"disjoint"}
| EXT_CONTRACT_ELIST { fst $1 }
| EXT_CONTRACT_EBLOCK { fst $1 }
| id=IDENTIFIER_EXT { id }
| EOF { "end of annotation" }
;

/*** assigns and tsets ***/

assigns:
| zones { List.map (fun x -> (x,FromAny)) $1 }
| ne_zones FROM zones {List.map (fun x -> (x, From $3)) $1}
;

zones:
| ne_zones { $1 }
| NOTHING  { [] }
;

ne_zones:
| ne_lexpr_list { $1 }
;

/*** annotations ***/

annot:
| annotation EOF       { $1 }
| is_acsl_spec any EOF { Aspec }
| unknown_extension SEMICOLON annot_after_unknown_ext { $3 }
| decl_list EOF        { Adecl ($1) }
;

annot_after_unknown_ext:
| is_acsl_spec any EOF
    { (* fix informed by a verified model (Parser_core, #340) *)
      Aspec }
| unknown_extension SEMICOLON annot_after_unknown_ext { $3 }
| EOF { raise Unknown_ext }
;

// Not supported anymore
attribute_annot:
| identifier { $1 }
| GHOST      { "\\ghost" }
;

annotation:
| loop_annotations
    { let (b,v,p) = $1 in
      (* TODO: do better, do not lose the structure ! *)
      let l = b@v@p in
      Aloop_annot (loc $sloc, l) }
| FOR ne_behavior_name_list COLON contract_or_code_annotation
    { $4 $2 }
| code_annotation { Acode_annot (loc $sloc,$1 []) }
| code_annotation beg_code_annotation
    { raise
        (Not_well_formed
          (loc $sloc, "Only one code annotation is allowed per comment."))
    }
| attribute_annot
    { raise
        (Not_well_formed
          (loc $sloc,
           "Attribute annotation '"^ $1 ^"' are not supported anymore, use regular C attributes instead."))
    }
;

contract_or_code_annotation:
| contract
    { fun bhvs -> let s, pos = $1 in Acode_annot (pos, AStmtSpec (bhvs,s)) }
| code_annotation { fun bhvs -> Acode_annot (loc $sloc, ($1 bhvs)) }
;

/*** loop annotations ***/

loop_annotations:
| loop_annot_stack
    { let (i,fa,a,b,v,p, e) = $1 in
      let invs = List.map (fun i -> AInvariant([],true,i)) i in
      let ext = List.map (fun x -> AExtended([],true, x)) e in
      let oth = match a with
        | WritesAny -> b
        | Writes _ ->
            (* by definition all existing AAssigns are tied to at least
               one behavior. No need to merge against them. *)
            AAssigns ([],a)::b
      in
      let oth = match fa with
        | FreeAllocAny -> oth
        | _ -> AAllocation ([],fa)::oth
      in
	    (invs@oth@ext,v,p)
    }
;

/* TODO: gather loop assigns that are related to the same behavior */
loop_annot_stack:
| loop_invariant loop_annot_opt
    { let (i,fa,a,b,v,p,e) = $2 in ($1::i,fa,a,b,v,p,e) }
| loop_effects loop_annot_opt
    { let (i,fa,a,b,v,p,e) = $2 in (i,fa,concat_assigns $sloc a $1,b,v,p,e) }
| loop_allocation loop_annot_opt
    { let (i,fa,a,b,v,p,e) = $2 in (i,concat_allocation fa $1,a,b,v,p,e) }
| FOR ne_behavior_name_list COLON loop_annot_stack
    { let (i,fa,a,b,v,p,e) = $4 in
      let behav = $2 in
      let invs = List.map (fun i -> AInvariant(behav,true,i)) i in
      let ext = List.map (fun x -> AExtended(behav,true,x)) e in
      let oth = concat_loop_assigns_allocation $sloc b behav a fa in
      ([],FreeAllocAny,WritesAny,invs@ext@oth,v,p,[])
    }
| loop_variant loop_annot_opt
    { let pos,loop_variant = $1 in
      let (i,fa,a,b,v,p,e) = $2 in
      check_empty
        (pos,"loop invariant is not allowed after loop variant.") i ;
      check_empty
        (pos, "loop extension is not allowed after loop variant.") e;
      (match fa with
        | FreeAlloc(f,a) ->
	    check_empty
              (pos,"loop frees is not allowed after loop variant.") f ;
	    check_empty
              (pos,"loop allocates is not allowed after loop variant.") a
        | FreeAllocAny -> ());
      (match a with
        | WritesAny -> ()
        | Writes _ ->
          raise
            (Not_well_formed
              (pos,"Loop assigns is not allowed after loop variant.")));
      check_empty
        (pos,"Loop behavior is not allowed after loop variant.") b ;
      check_empty
        (pos,"Loop annotations can have at most one variant.") v ;
      (i,fa,a,b,AVariant loop_variant::v,p,e)
    }
| loop_grammar_extension loop_annot_opt
    { let (i,fa,a,b,v,p,e) = $2 in
      (i,fa,a,b,v,p, $1::e)
    }
| LOOP unknown_extension SEMICOLON loop_annot_opt { $4 }
;

loop_annot_opt:
| /* epsilon */    { ([], FreeAllocAny, WritesAny, [], [], [], []) }
| loop_annot_stack { $1 }
;

loop_effects:
| LOOP ASSIGNS assigns SEMICOLON { $3 }
;

loop_allocation:
| LOOP allocation SEMICOLON { $2 }
;

loop_invariant:
| LOOP INVARIANT lexpr SEMICOLON       { toplevel_pred Assert $3 }
| CHECK_LOOP INVARIANT lexpr SEMICOLON { toplevel_pred Check $3 }
| ADMIT_LOOP INVARIANT lexpr SEMICOLON { toplevel_pred Admit $3 }
;

loop_variant:
| LOOP VARIANT variant SEMICOLON { loc $sloc,$3 }
;

/* Grammar Extensibility for plugins */

loop_grammar_extension:
| LOOP EXT_CODE_ANNOT_ELIST extension_content SEMICOLON
    { let clause, plugin = $2 in
      check_ext_loop plugin clause (loc $loc($2));
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_list $3)
      in
      extension clause plugin content
    }
| LOOP ext_code_annot_eblock_header LBRACE ext_pe_decl_list RBRACE
    { let (clause, plugin), id = $2 in
      check_ext_loop plugin clause (loc $loc($2));
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_block (id, $4))
      in
      extension clause plugin content
    }
;

/*** code annotations ***/

beg_code_annotation:
| FOR {}
| ASSERT {}
| CHECK {}
| ADMIT {}
| INVARIANT {}
| CHECK_INVARIANT {}
| ADMIT_INVARIANT {}
| CHECK_LOOP {}
| ADMIT_LOOP {}
| EXT_CODE_ANNOT_ELIST {}
| EXT_CODE_ANNOT_EBLOCK {}
;

code_annotation:
| ASSERT lexpr SEMICOLON
    { fun bhvs -> AAssert (bhvs,toplevel_pred Assert $2) }
| CHECK lexpr SEMICOLON
    { fun bhvs -> AAssert (bhvs,toplevel_pred Check $2) }
| ADMIT lexpr SEMICOLON
    { fun bhvs -> AAssert (bhvs,toplevel_pred Admit $2) }
| INVARIANT lexpr SEMICOLON
    { fun bhvs -> AInvariant (bhvs,false,toplevel_pred Assert $2) }
| CHECK_INVARIANT lexpr SEMICOLON
    { fun bhvs -> AInvariant (bhvs,false,toplevel_pred Check $2) }
| ADMIT_INVARIANT lexpr SEMICOLON
    { fun bhvs -> AInvariant (bhvs,false,toplevel_pred Admit $2) }
| code_annotation_extension
    { fun bhvs -> AExtended (bhvs,false,$1) }
;

code_annotation_extension:
| EXT_CODE_ANNOT_ELIST extension_content SEMICOLON
    { let clause, plugin = $1 in
      check_ext_code_annot plugin clause (loc $loc($1));
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_list $2)
      in
      extension clause plugin content
    }
| ext_code_annot_eblock_header LBRACE ext_pe_decl_list RBRACE
    { let (clause, plugin), id = $1 in
      check_ext_code_annot plugin clause (loc $loc($1));
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_block (id, $3))
      in
      extension clause plugin content
    }
;

ext_code_annot_eblock_header:
| EXT_CODE_ANNOT_EBLOCK any_identifier { Logic_env.push_scope $1; $1,$2 }
;

/*** declarations and logical definitions ***/

ext_pe_decl_list:
| /* epsilon */ { Logic_env.pop_scope (); [] }
| decl_list     { Logic_env.pop_scope (); $1 }
;

decl_list:
| decl           { [loc_decl $sloc $1] }
| decl decl_list { (loc_decl $sloc $1) :: $2 }
;

decl:
| GLOBAL INVARIANT any_identifier COLON lexpr SEMICOLON
    { LDinvariant ($3, $5) }
| VOLATILE ne_zones volatile_opt SEMICOLON { LDvolatile ($2, $3) }
| type_annot {LDtype_annot $1}
| model_annot {LDmodel_annot $1}
| logic_decl { $1 }
| decl_extension { LDextended $1 }
;

decl_extension:
| EXT_GLOBAL_ELIST extension_content SEMICOLON
    { let clause, plugin = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_list $2)
      in
      extension clause plugin content
    }
| EXT_GLOBAL_EDEFAULT COLON
    { let clause, plugin = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause Ext_default
      in
      extension clause plugin content
    }
| EXT_GLOBAL_EBEHAVIOR any_identifier COLON
    { let clause, plugin = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_behavior $2)
      in
      extension clause plugin content
    }
| EXT_GLOBAL_EVALUE LPAR lexpr RPAR COLON
    { let clause, plugin = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_value $3)
      in
      extension clause plugin content
    }
| ext_global_eblock_header LBRACE ext_pe_decl_list RBRACE
    { let (clause, plugin), id = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_block (id, $3))
      in
      extension clause plugin content
    }
| ext_global_econtrol_header LBRACE ext_pe_decl_list RBRACE
    { let (clause, plugin), lexpr = $1 in
      let content =
        Logic_env.preprocess_extension ~plugin clause (Ext_control (lexpr, $3))
      in
      extension clause plugin content
    }
| EXT_GLOBAL_EFUNCTION logic_rt_type poly_id opt_parameters ext_clause_def
    { let clause, plugin = $1 in
      let id, labels, tvars = $3 in
      let content =
        Logic_env.preprocess_extension ~plugin clause
          (Ext_function (id, labels, tvars, Some $2, $4, $5))
      in
      extension clause plugin content
    }
| EXT_GLOBAL_EPREDICATE poly_id opt_parameters ext_clause_def
    { let clause, plugin = $1 in
      let id, labels, tvars = $2 in
      let content =
        Logic_env.preprocess_extension ~plugin clause
          (Ext_function (id, labels, tvars, None, $3, $4))
      in
      extension clause plugin content
    }
| EXT_GLOBAL_ETYPEDEF poly_id_type_add_typename ext_clause_def_typ
    { let clause, plugin = $1 in
      let (id, labels) = $2 in
      exit_type_variables_scope ();
      let content =
        Logic_env.preprocess_extension ~plugin clause
          (Ext_typedef (id, labels, $3))
      in
      extension clause plugin content
    }
;

ext_clause_def_typ:
| EQUAL typedef SEMICOLON { Def_typ ($2) }
| SEMICOLON { Abstract_typ }
;

ext_clause_def:
| EQUAL lexpr SEMICOLON { Def ($2) }
| SEMICOLON { Abstract }
;

ext_global_eblock_header:
| EXT_GLOBAL_EBLOCK any_identifier { Logic_env.push_scope $1; $1,$2 }
;

ext_global_econtrol_header:
| EXT_GLOBAL_ECONTROL LPAR lexpr RPAR { Logic_env.push_scope $1; $1,$3 }
;

volatile_opt:
| /* epsilon */ { None, None }
| READS any_identifier volatile_opt
    { let read,write=$3 in
      if read = None
      then
		    (Some $2),write
		  else
        (Format.eprintf "Warning: read %s ignored@." $2; $3)
	  }
| WRITES any_identifier volatile_opt
    { let read,write=$3 in
      if write = None
      then
		    read,(Some $2)
		  else
        (Format.eprintf "Warning: write %s ignored@." $2; $3)
	  }
;

type_annot:
| TYPE INVARIANT any_identifier LPAR parameter RPAR EQUAL lexpr SEMICOLON
    { let typ,name = $5 in
      { inv_name = $3; this_name = name; this_type = typ; inv = $8; }
    }
;

opt_semicolon:
| /* epsilon */ { }
| SEMICOLON     { }
;

model_annot:
| MODEL type_spec(typename) LBRACE parameter opt_semicolon RBRACE SEMICOLON
    { let typ,name = $4 in
      { model_for_type = $2; model_name = name; model_type = typ; }
    }
;

poly_id_type:
| full_identifier
    { enter_type_variables_scope []; ($1,[]) }
| full_identifier LT ne_tvar_list GT
    { enter_type_variables_scope $3; ($1,$3) }
;

/* we need to recognize the typename as soon as it has been declared,
  so that it can be used in data constructors in the type definition itself
*/
poly_id_type_add_typename:
| poly_id_type { push_typename (fst $1) ; $1 }
;

poly_id:
| poly_id_type { let (id,tvar) = $1 in (id,[],tvar) }
| full_identifier LBRACE ne_label_list RBRACE
    { enter_type_variables_scope []; ($1,$3,[]) }
| full_identifier LBRACE ne_label_list RBRACE LT ne_tvar_list GT
    { enter_type_variables_scope $6; $1,$3,$6 }
;

opt_parameters:
| /*epsilon*/ { [] }
| parameters  { $1 }
;

parameters:
| LPAR ne_parameters RPAR { $2 }
;

logic_def:
/* logic function definition */
| LOGIC logic_rt_type poly_id opt_parameters EQUAL lexpr SEMICOLON
    { let (id, labels, tvars) = $3 in
      exit_type_variables_scope ();
      LDlogic_def (id, labels, tvars, $2, $4, $6)
    }
/* predicate definition */
| PREDICATE poly_id opt_parameters EQUAL lexpr SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDpredicate_def (id, labels, tvars, $3, $5)
    }
/* inductive predicate definition */
| INDUCTIVE pred = poly_id params = parameters
    LBRACE cases = indcases RBRACE
    { let (id,labels,tvars) = pred in
      exit_type_variables_scope ();
      let cases =
        List.map
          (fun (cid, clabels, ctvars, cexpr) ->
             let inherited =
               List.filter (fun v -> not (List.mem v ctvars)) tvars
             in
             (cid, clabels, inherited @ ctvars, cexpr))
          cases
      in
      LDinductive_def(id, labels, tvars, params, cases)
    }
| LEMMA poly_id COLON lexpr SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDlemma (id, labels, tvars, toplevel_pred Assert $4)
    }
| CHECK_LEMMA poly_id COLON lexpr SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDlemma (id, labels, tvars, toplevel_pred Check $4)
    }
| ADMIT_LEMMA poly_id COLON lexpr SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDlemma (id, labels, tvars, toplevel_pred Admit $4)
    }
| AXIOMATIC any_identifier LBRACE logic_decls RBRACE
    { LDaxiomatic($2,$4) }
| MODULE push_module_name LBRACE logic_decls RBRACE
    { pop_module_types () ; LDmodule($2,$4) }
| IMPORT mId = module_name SEMICOLON
    { import None mId None }
| IMPORT mId = module_name AS id = IDENTIFIER SEMICOLON
    { import None mId (Some id) }
| IMPORT loader = ext_loader mId = module_name SEMICOLON
    { import (Some loader) mId None }
| IMPORT loader = ext_loader mId = module_name AS id = IDENTIFIER SEMICOLON
    { import (Some loader) mId (Some id) }
| TYPE poly_id_type_add_typename EQUAL typedef SEMICOLON
    { let (id,tvars) = $2 in
      exit_type_variables_scope ();
      LDtype(id,tvars,Some $4)
    }
;

module_name:
| IDENTIFIER { $1 }
| LONGIDENT  { $1 }
;

push_module_name:
| module_name { push_module_types () ; $1 }
;

ext_loader:
| IDENTIFIER COLON
    { Kernel.warning ~once:true ~wkey:Kernel.wkey_extension_unknown
        ~loc:(loc $sloc)
        "Ignoring unregistered module importer extension '%s'." $1;
      raise Unknown_ext
    }
| EXT_LOADER COLON  { $1 }
| EXT_LOADER_PLUGIN { $1 }
| IDENTIFIER_LOADER { raise Unknown_ext }
;

logic_decls:
| /* epsilon */              { [] }
| logic_decl_loc logic_decls { $1::$2 }
;

logic_decl:
| logic_def  { $1 }
/* logic function declaration */
| LOGIC logic_rt_type poly_id opt_parameters reads_clause SEMICOLON
    { let (id, labels, tvars) = $3 in
      exit_type_variables_scope ();
      LDlogic_reads (id, labels, tvars, $2, $4, $5)
    }
/* predicate declaration */
| PREDICATE poly_id opt_parameters reads_clause SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDpredicate_reads (id, labels, tvars, $3, $4)
    }
/* type declaration */
| TYPE poly_id_type SEMICOLON
    { let (id,tvars) = $2 in
      exit_type_variables_scope ();
      push_typename id;
      LDtype(id,tvars,None)
    }
/* axiom */
| AXIOM poly_id COLON lexpr SEMICOLON
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      LDlemma (id, labels, tvars, toplevel_pred Admit $4)
    }
;

logic_decl_loc:
| logic_decl { loc_decl $sloc $1 }
;

reads_clause:
| /* epsilon */ { None }
| READS zones   { Some $2 }
;

typedef:
| ne_datacons_list { TDsum $1 }
| logic_type       { TDsyn $1 }
;

datacons_list:
| /* epsilon */               { [] }
| PIPE datacons datacons_list { $2 :: $3 }
;

ne_datacons_list:
| datacons datacons_list      { $1 :: $2 }
| PIPE datacons datacons_list { $2 :: $3 }
;

datacons:
| full_identifier                        { ($1,[]) }
| full_identifier LPAR ne_type_list RPAR { ($1,$3) }
;

ne_type_list:
| logic_type                    { [$1] }
| logic_type COMMA ne_type_list { $1::$3 }

indcases:
| /* epsilon */
    { [] }
| CASE poly_id COLON lexpr SEMICOLON indcases
    { let (id,labels,tvars) = $2 in
      exit_type_variables_scope ();
      (id,labels,tvars,$4)::$6
    }
;


tvar_name:
| full_identifier { $1 }
| TYPENAME        { $1 }
;

ne_tvar_list:
| tvar_name                    { [$1] }
| tvar_name COMMA ne_tvar_list { $1 :: $3 }
;

ne_label_list:
| label_name                     { [$1] }
| label_name COMMA ne_label_list { $1 :: $3 }
;

opt_label_1:
| opt_label_list
    { match $1 with
		  | [] -> None
		  | l::[] -> Some l
		  | _ -> raise (Not_well_formed
                     (loc $sloc, "Only one label is allowed."))
    }
;

opt_label_2:
| opt_label_list
    { match $1 with
		  | [] -> None
	    | l1::l2::[] -> Some (l1,l2)
		  | _::[] -> raise (Not_well_formed
                         (loc $sloc, "One label is missing."))
		  | _ -> raise (Not_well_formed
                     (loc $sloc, "Only two labels are allowed."))
    }
;

opt_label_list:
| /* epsilon */               { [] }
| LBRACE ne_label_list RBRACE { $2 }
;

/* names */
label_name:
| any_identifier { $1 }
;

behavior_name_list:
| /* epsilon */         { [] }
| ne_behavior_name_list { $1 }
;

ne_behavior_name_list:
| behavior_name                             { [$1] }
| behavior_name COMMA ne_behavior_name_list {$1 :: $3}
;

behavior_name:
| any_identifier { $1 }
;

any_identifier:
| identifier       { $1 }
| is_acsl_typename { $1 }
| TYPENAME         { $1 }
| keyword          { $1 }
;

identifier_or_typename:
| TYPENAME        { $1 }
| LONGIDENT       { $1 }
| full_identifier { $1 }
;

identifier_or_typename_full: /* allowed as C field names */
| is_acsl_typename { $1 }
| TYPENAME         { $1 }
| full_identifier  { $1 }
;

identifier: /* part included into 'identifier_or_typename', but duplicated to avoid parsing conflicts */
| IDENTIFIER { $1 }
/* token list used inside acsl clauses: */
| BEHAVIORS  { "behaviors" }
| LABEL      { "label" }
| READS      { "reads" }
| WRITES     { "writes" }
;

bounded_var:
| full_identifier { $1 }
| is_acsl_typename /* Since TYPENAME cannot be accepted by lexpr rule */
    { raise
	      (Not_well_formed
          (loc $sloc, "Type names are not allowed as binding variable."))
    }
| TYPENAME  /* Since TYPENAME cannot be accepted by lexpr rule */
    { raise
	      (Not_well_formed
          (loc $sloc, "Type names are not allowed as binding variable."))
    }
;

c_keyword:
| ALIGNOF  { "alignof" }
| CHAR     { "char" }
| BOOLEAN  { "boolean" }
| BOOL     { "_Bool" }
| CONST    { "const" }
| DOUBLE   { "double" }
| ENUM     { "enum" }
| ELSE     { "else" }
| FLOAT    { "float" }
| FLOAT32  { "_Float32" }
| FLOAT64  { "_Float64" }
| IF       { "if" }
| INT      { "int" }
| LONG     { "long" }
| SHORT    { "short" }
| SIGNED   { "signed" }
| SIZEOF   { "sizeof" }
| STATIC   { "static" }
| STRUCT   { "struct" }
| UNION    { "union" }
| UNSIGNED { "unsigned" }
| VOID     { "void" }
;

acsl_c_keyword:
| CASE     { "case" }
| FOR      { "for" }
| VOLATILE { "volatile" }
;

post_cond:
| ENSURES         { (Assert,Normal), "ensures" }
| EXITS           { (Assert,Exits), "exits" }
| BREAKS          { (Assert,Breaks), "breaks" }
| CONTINUES       { (Assert,Continues), "continues" }
| RETURNS         { (Assert,Returns), "returns" }
| CHECK_ENSURES   { (Check,Normal), "check ensures" }
| CHECK_EXITS     { (Check,Exits), "check exits" }
| CHECK_BREAKS    { (Check,Breaks), "check breaks" }
| CHECK_CONTINUES { (Check,Continues), "check continues" }
| CHECK_RETURNS   { (Check,Returns), "check returns" }
| ADMIT_ENSURES   { (Admit,Normal), "admit ensures" }
| ADMIT_EXITS     { (Admit,Exits), "admit exits" }
| ADMIT_BREAKS    { (Admit,Breaks), "admit breaks" }
| ADMIT_CONTINUES { (Admit,Continues), "admit continues" }
| ADMIT_RETURNS   { (Admit,Returns), "admit returns" }
;

is_acsl_spec:
| post_cond           { snd $1 }
| EXT_CONTRACT_ELIST  { fst $1 }
| EXT_CONTRACT_EBLOCK { fst $1 }
| ASSIGNS             { "assigns" }
| ASSUMES             { "assumes" }
| ALLOCATES           { "allocates" }
| FREES               { "frees" }
| BEHAVIOR            { "behavior" }
| REQUIRES            { "requires" }
| CHECK_REQUIRES      { "check requires" }
| ADMIT_REQUIRES      { "admit requires" }
| TERMINATES          { "terminates" }
| COMPLETE            { "complete" }
| DECREASES           { "decreases" }
| DISJOINT            { "disjoint" }
;

is_acsl_decl_or_code_annot:
| EXT_CODE_ANNOT_ELIST { fst $1 }
| EXT_CODE_ANNOT_EBLOCK { fst $1 }
| EXT_GLOBAL_ELIST { fst $1 }
| EXT_GLOBAL_EDEFAULT { fst $1 }
| EXT_GLOBAL_EBEHAVIOR { fst $1 }
| EXT_GLOBAL_EVALUE { fst $1 }
| EXT_GLOBAL_EBLOCK { fst $1 }
| EXT_GLOBAL_ECONTROL { fst $1 }
| EXT_GLOBAL_EFUNCTION { fst $1 }
| EXT_GLOBAL_EPREDICATE { fst $1 }
| EXT_GLOBAL_ETYPEDEF { fst $1 }
| EXT_LOADER { fst $1 }
| EXT_LOADER_PLUGIN { fst $1 }
| IDENTIFIER_EXT { $1 }
| IDENTIFIER_LOADER { $1 }
| ASSERT    { "assert" }
| CHECK     { "check" }
| ADMIT     { "admit" }
| GLOBAL    { "global" }
| INDUCTIVE { "inductive" }
| INVARIANT { "invariant" }
| ADMIT_INVARIANT { "admit invariant" }
| CHECK_INVARIANT { "check invariant" }
| LEMMA     { "lemma" }
| ADMIT_LEMMA { "admit lemma" }
| CHECK_LEMMA { "check lemma" }
| LOOP      { "loop" }
| ADMIT_LOOP { "admit loop" }
| CHECK_LOOP { "check loop" }
| PREDICATE { "predicate" }
| TYPE      { "type" }
| MODEL     { "model" }
| AXIOM     { "axiom" }
| VARIANT   { "variant" }
| AXIOMATIC { "axiomatic" }
| MODULE    { "module" }
| IMPORT    { "import" }
;

is_acsl_typename:
| INTEGER { "integer" (* token that can be used in C fields *) }
| REAL    { "real" (* token that can be used in C fields *) }
;

is_ext_spec:
| EXT_SPEC_MODULE   { "module" }
| EXT_SPEC_FUNCTION { "function" }
| EXT_SPEC_CONTRACT { "contract" }
| EXT_SPEC_INCLUDE  { "include" }
| EXT_SPEC_AT       { "at" }
| EXT_SPEC_LET      { "let" }
;

keyword:
| LOGIC             { "logic" }
| non_logic_keyword { $1 }
;

non_logic_keyword:
| c_keyword                  { $1 }
| acsl_c_keyword             { $1 }
| is_ext_spec                { $1 }
| is_acsl_spec               { $1 }
| is_acsl_decl_or_code_annot { $1 }
;

bs_keyword:
| ALLOCABLE { () }
| ALLOCATION { () }
| AUTOMATIC { () }
| AT { () }
| AS { () }
| BASE_ADDR { () }
| BLOCK_LENGTH { () }
| DYNAMIC { () }
| EMPTY { () }
| FALSE { () }
| FORALL { () }
| FREEABLE { () }
| FRESH { () }
| FROM { () }
| GHOST { () }
| INTER { () }
| LAMBDA { () }
| LET { () }
| NOTHING { () }
| NULL { () }
| OLD { () }
| OFFSET { () }
| REGISTER { () }
| RESULT { () }
| SEPARATED { () }
| TRUE { () }
| BSTYPE { () }
| TYPEOF { () }
| BSUNION { () }
| UNALLOCATED { () }
| OBJECT_POINTER { () }
| VALID { () }
| VALID_INDEX { () }
| VALID_RANGE { () }
| VALID_READ { () }
| VALID_FUNCTION { () }
| INITIALIZED { () }
| DANGLING { () }
| POINTER_COMPARABLE { () }
| ALIGNED { () }
| WITH { () }
;

wildcard:
| any_identifier { () }
| LONGIDENT { () }
| bs_keyword { () }
| AMP { () }
| AND { () }
| AND_EQ { () }
| BIFF { () }
| BIMPLIES { () }
| CIRC_EQ { () }
| COLON { () }
| COLON2 { () }
| COLONCOLON { () }
| COLON_EQ { () }
| COMMA { () }
| INT_CONSTANT { () }
| FLOAT_CONSTANT { () }
| STRING_CONSTANT { () }
| WSTRING_CONSTANT { () }
| DOLLAR { () }
| DOT { () }
| DOTDOT { () }
| DOTDOTDOT { () }
| EQ { () }
| EQUAL { () }
| EXISTS { () }
| GE { () }
| GT { () }
| GTGT { () }
| HAT { () }
| HATHAT { () }
| IFF { () }
| IMPLIES { () }
| LARROW { () }
| LBRACE { () }
| LE { () }
| LPAR { () }
| LSQUARE { () }
| LSQUAREPIPE { () }
| LT { () }
| LTLT { () }
| MINUS { () }
| MINUS_EQ { () }
| NE { () }
| NOT { () }
| OR { () }
| PERCENT { () }
| PERCENT_EQ { () }
| PI { () }
| PIPE { () }
| PIPE_EQ { () }
| PLUS { () }
| PLUS_EQ { () }
| QUESTION { () }
| RARROW { () }
| RBRACE { () }
| RPAR { () }
| RSQUARE { () }
| RSQUAREPIPE { () }
| SEMICOLON { () }
| SLASH { () }
| SLASH_EQ { () }
| STAR { () }
| STAR_EQ { () }
| STARHAT { () }
| STRING_LITERAL { () }
| TILDE { () }
| IN { () }
;

any:
| wildcard { () }
| wildcard any { () }
;

%%
