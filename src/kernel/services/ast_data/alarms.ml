(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cil_datatype

type overflow_kind =
    Signed | Unsigned | Signed_downcast | Unsigned_downcast | Pointer_downcast
type access_kind = For_reading | For_writing
type bound_kind = Lower_bound | Upper_bound

let string_of_overflow_kind = function
  | Signed -> "signed_overflow"
  | Unsigned -> "unsigned_overflow"
  | Signed_downcast -> "signed_downcast"
  | Unsigned_downcast -> "unsigned_downcast"
  | Pointer_downcast -> "pointer_downcast"

type alarm =
  | Division_by_zero of exp
  | Memory_access of lval * access_kind
  | Index_out_of_bound of
      exp (* index *)
      * exp option (* None = lower bound is zero; Some up = upper bound *)
  | Invalid_pointer of exp
  | Unaligned_pointer of exp * typ
  | Invalid_shift of exp * int option (* strict upper bound, if any *)
  | Pointer_comparison of
      exp option (* [None] when implicit comparison to 0 *)
      * exp
  | Differing_blocks of exp * exp
  | Overflow of
      overflow_kind
      * exp
      * Z.t (* the bound *)
      * bound_kind
  | Float_to_int of
      exp
      * Z.t (* the bound *)
      * bound_kind
  | Not_separated of lval * lval
  | Overlap of lval * lval
  | Uninitialized of lval
  | Dangling of lval
  | Is_nan_or_infinite of exp * fkind
  | Is_nan of exp * fkind
  | Function_pointer of exp * exp list option
  | Invalid_bool of lval

(* If you add one constructor to this type, make sure to add a dummy value
   in the 'reprs' value below, and increase 'nb_alarms' *)
let nb_alarm_constructors = 18

module D =
  Datatype.Make_with_collections
    (struct
      type t = alarm
      let name = "Alarms"

      let reprs = (* This reprs is exhaustive (there is one value by
                     constructor) for introspection purposes. *)
        let e = List.hd Exp.reprs in
        let lv = List.hd Lval.reprs in
        [ Division_by_zero e;
          Memory_access (lv, For_reading);
          Index_out_of_bound (e, None);
          Unaligned_pointer (e, Cil_const.voidPtrType);
          Invalid_pointer e;
          Invalid_shift (e, None);
          Pointer_comparison (None, e);
          Differing_blocks (e, e);
          Overflow (Signed, e, Z.one, Lower_bound);
          Float_to_int (e, Z.one, Lower_bound);
          Not_separated (lv, lv);
          Overlap (lv, lv);
          Uninitialized lv;
          Dangling lv;
          Is_nan_or_infinite (e, FFloat);
          Is_nan (e, FFloat);
          Function_pointer (e, None);
          Invalid_bool lv;
        ]

      let nb = function
        | Division_by_zero _ -> 0
        | Memory_access _ -> 1
        | Index_out_of_bound _ -> 2
        | Unaligned_pointer _ -> 3
        | Invalid_pointer _ -> 4
        | Invalid_shift _ -> 5
        | Pointer_comparison _ -> 6
        | Overflow _ -> 7
        | Not_separated _ -> 8
        | Overlap _ -> 9
        | Uninitialized _ -> 10
        | Is_nan_or_infinite _ -> 11
        | Is_nan _ -> 12
        | Float_to_int _ -> 13
        | Differing_blocks _ -> 14
        | Dangling _ -> 15
        | Function_pointer _ -> 16
        | Invalid_bool _ -> 17

      let () = (* Lightweight checks *)
        for i = 0 to nb_alarm_constructors - 1 do
          assert (List.exists (fun a -> nb a = i) reprs);
        done

      let compare a1 a2 = match a1, a2 with
        | Division_by_zero e1, Division_by_zero e2 -> Exp.compare e1 e2
        | Is_nan_or_infinite (e1, fk1), Is_nan_or_infinite (e2, fk2) ->
          let n = Exp.compare e1 e2 in
          if n = 0 then Extlib.compare_basic fk1 fk2 else n
        | Is_nan (e1, fk1), Is_nan (e2, fk2) ->
          let n = Exp.compare e1 e2 in
          if n = 0 then Extlib.compare_basic fk1 fk2 else n
        | Memory_access(lv1, access_kind1), Memory_access(lv2, access_kind2) ->
          let n = Stdlib.compare access_kind1 access_kind2 in
          if n = 0 then Lval.compare lv1 lv2 else n
        | Index_out_of_bound(e11, e12), Index_out_of_bound(e21, e22) ->
          let n = Exp.compare e11 e21 in
          if n = 0 then Option.compare Exp.compare e12 e22 else n
        | Invalid_pointer e1, Invalid_pointer e2 -> Exp.compare e1 e2
        | Unaligned_pointer (e1, t1), Unaligned_pointer (e2, t2) ->
          let n = Typ.compare t1 t2 in
          if n = 0 then Exp.compare e1 e2 else n
        | Invalid_shift(e1, n1), Invalid_shift(e2, n2) ->
          let n = Exp.compare e1 e2 in
          if n = 0 then Option.compare Datatype.Int.compare n1 n2 else n
        | Pointer_comparison(e11, e12), Pointer_comparison(e21, e22) ->
          let n = Option.compare Exp.compare e11 e21 in
          if n = 0 then Exp.compare e12 e22 else n
        | Overflow(s1, e1, n1, b1), Overflow(s2, e2, n2, b2) ->
          let n = Stdlib.compare s1 s2 in
          if n = 0 then
            let n = Exp.compare e1 e2 in
            if n = 0 then
              let n = Stdlib.compare b1 b2 in
              if n = 0 then Z.compare n1 n2 else n
            else
              n
          else
            n
        | Float_to_int(e1, n1, b1), Float_to_int(e2, n2, b2) ->
          let n = Exp.compare e1 e2 in
          if n = 0 then
            let n = Stdlib.compare b1 b2 in
            if n = 0 then Z.compare n1 n2 else n
          else
            n
        | Not_separated(lv11, lv12), Not_separated(lv21, lv22)
        | Overlap(lv11, lv12), Overlap(lv21, lv22)
          ->
          let n = Lval.compare lv11 lv21 in
          if n = 0 then Lval.compare lv12 lv22 else n
        | Uninitialized lv1, Uninitialized lv2 -> Lval.compare lv1 lv2
        | Dangling lv1, Dangling lv2 -> Lval.compare lv1 lv2
        | Differing_blocks (e11, e12), Differing_blocks (e21, e22) ->
          let n = Exp.compare e11 e21 in
          if n = 0 then Exp.compare e12 e22 else n
        | Function_pointer (e1, l1), Function_pointer (e2, l2) ->
          let n = Exp.compare e1 e2 in
          if n <> 0 then n
          else Option.compare (List.compare Exp.compare) l1 l2
        | Invalid_bool lv1, Invalid_bool lv2 -> Lval.compare lv1 lv2
        | _, (Division_by_zero _ | Memory_access _ |
              Index_out_of_bound _ | Invalid_pointer _ | Unaligned_pointer _ |
              Invalid_shift _ | Pointer_comparison _ |
              Overflow _ | Not_separated _ | Overlap _ | Uninitialized _ |
              Dangling _ | Is_nan_or_infinite _ | Is_nan _ | Float_to_int _ |
              Differing_blocks _ | Function_pointer _ |
              Invalid_bool _)
          ->
          let n = nb a1 - nb a2 in
          assert (n <> 0);
          n

      let equal = Datatype.from_compare

      let hash a = match a with
        | Division_by_zero e ->
          Hashtbl.hash (nb a, Exp.hash e)
        | Is_nan_or_infinite (e, fk)
        | Is_nan (e, fk) ->
          Hashtbl.hash (nb a, Exp.hash e, fk)
        | Memory_access(lv, b) -> Hashtbl.hash (nb a, Lval.hash lv, b)
        | Index_out_of_bound(e1, e2) ->
          Hashtbl.hash
            (nb a,
             Exp.hash e1,
             match e2 with None -> 0 | Some e -> 17 + Exp.hash e)
        | Unaligned_pointer (e, t) ->
          Hashtbl.hash (nb a, Exp.hash e, Typ.hash t)
        | Invalid_pointer e -> Hashtbl.hash (nb a, Exp.hash e)
        | Invalid_shift(e, n) -> Hashtbl.hash (nb a, Exp.hash e, n)
        | Pointer_comparison(e1, e2) ->
          Hashtbl.hash
            (nb a,
             (match e1 with None -> 0 | Some e -> 17 + Exp.hash e),
             Exp.hash e2)
        | Differing_blocks (e1, e2) ->
          Hashtbl.hash (nb a, Exp.hash e1, Exp.hash e2)
        | Overflow(s, e, n, b) ->
          Hashtbl.hash (s, nb a, Exp.hash e, Z.hash n, b)
        | Float_to_int(e, n, b) ->
          Hashtbl.hash (nb a, Exp.hash e, Z.hash n, b)
        | Not_separated(lv1, lv2) | Overlap(lv1, lv2) ->
          Hashtbl.hash (nb a, Lval.hash lv1, Lval.hash lv2)
        | Uninitialized lv -> Hashtbl.hash (nb a, Lval.hash lv)
        | Dangling lv -> Hashtbl.hash (nb a, Lval.hash lv)
        | Function_pointer (e, _) -> Hashtbl.hash (nb a, Exp.hash e)
        | Invalid_bool lv -> Hashtbl.hash (nb a, Lval.hash lv)

      let structural_descr = Structural_descr.t_abstract
      let rehash = Datatype.identity

      let pretty fmt = function
        | Division_by_zero e ->
          Format.fprintf fmt "Division_by_zero(@[%a@])" Printer.pp_exp e
        | Is_nan_or_infinite (e, fk) ->
          Format.fprintf fmt "Is_nan_or_infinite(@[(%a)%a@])"
            Printer.pp_fkind fk Printer.pp_exp e
        | Is_nan (e, fk) ->
          Format.fprintf fmt "Is_nan(@[(%a)%a@])"
            Printer.pp_fkind fk Printer.pp_exp e
        | Memory_access(lv, read) ->
          Format.fprintf fmt "Memory_access(@[%a@],@ %s)"
            Printer.pp_lval lv
            (match read with For_reading -> "read" | For_writing -> "write")
        | Index_out_of_bound(e1, e2) ->
          Format.fprintf fmt "Index_out_of_bound(@[%a@]@ %s@ @[%a@])"
            Printer.pp_exp e1
            (match e2 with None -> ">=" | Some _ -> "<")
            Printer.pp_exp
            (match e2 with None -> Cil.zero ~loc:e1.eloc | Some e -> e)
        | Unaligned_pointer (e, t) ->
          Format.fprintf fmt "Unaligned_pointer(@[%a@],@ %a)"
            Exp.pretty e
            Typ.pretty t
        | Invalid_pointer e ->
          Format.fprintf fmt "Invalid_pointer(@[%a@])" Exp.pretty e
        | Invalid_shift(e, n) ->
          Format.fprintf fmt "Invalid_shift(@[%a@]@ %s)"
            Printer.pp_exp e
            (match n with None -> "" | Some n -> "<= " ^ string_of_int n)
        | Pointer_comparison(e1, e2) ->
          Format.fprintf fmt "Pointer_comparison(@[%a@],@ @[%a@])"
            Printer.pp_exp
            (match e1 with None -> Cil.zero ~loc:e2.eloc | Some e -> e)
            Printer.pp_exp e2
        | Differing_blocks (e1, e2) ->
          Format.fprintf fmt "Differing_blocks(@[%a@],@ @[%a@])"
            Printer.pp_exp e1 Printer.pp_exp e2
        | Overflow(s, e, n, b) ->
          Format.fprintf fmt "%s(@[%a@]@ %s@ @[%a@])"
            (String.capitalize_ascii (string_of_overflow_kind s))
            Printer.pp_exp e
            (match b with Lower_bound -> ">=" | Upper_bound -> "<=")
            Z.pretty n
        | Float_to_int(e, n, b) ->
          Format.fprintf fmt "Float_to_int(@[%a@]@ %s@ @[%a@])"
            Printer.pp_exp e
            (match b with Lower_bound -> ">" | Upper_bound -> "<")
            Z.pretty
            ((match b with
                | Lower_bound -> Z.sub
                | Upper_bound -> Z.add) n Z.one)
        | Not_separated(lv1, lv2) ->
          Format.fprintf fmt "Not_separated(@[%a@],@ @[%a@])"
            Lval.pretty lv1 Lval.pretty lv2
        | Overlap(lv1, lv2) ->
          Format.fprintf fmt "Overlap(@[%a@],@ @[%a@])"
            Lval.pretty lv1 Lval.pretty lv2
        | Uninitialized lv ->
          Format.fprintf fmt "Uninitialized(@[%a@])" Lval.pretty lv
        | Dangling lv ->
          Format.fprintf fmt "Unspecified(@[%a@])" Lval.pretty lv
        | Function_pointer (e, _) ->
          Format.fprintf fmt "Function_pointer(@[%a@])" Exp.pretty e
        | Invalid_bool lv ->
          Format.fprintf fmt "Invalid_bool(@[%a@])" Lval.pretty lv

      let copy = Datatype.undefined
      let mem_project = Datatype.never_any_project
    end)

include D

module Usable_emitter = struct
  include Emitter.Usable_emitter
  let local_clear _ h = Hashtbl.clear h
  let usable_get e = e
end

module Rank = State_builder.Counter(struct let name = "Alarms.Rank" end)

module State =
  Emitter.Make_table
    (Kinstr.Hashtbl)
    (Usable_emitter)
    (D.Hashtbl.Make
       (Datatype.Quadruple
          (Code_annotation)(Kernel_function)(Stmt)(Datatype.Int)))
    (struct
      let name = "Alarms.State"
      let dependencies = [ Ast.self; Rank.self ]
      let kinds = [ Emitter.Alarm ]
      let size = 97
    end)

let () =
  State.add_hook_on_remove
    (fun e _ h ->
       D.Hashtbl.iter
         (fun _ (a, kf, s, _) ->
            Annotations.remove_code_annot
              (Emitter.Usable_emitter.get e) ~kf s a)
         h)

module Alarm_of_annot =
  State_builder.Hashtbl
    (Code_annotation.Hashtbl)
    (D)
    (struct
      let name = "Alarms.Alarm_of_annot"
      let dependencies = [ Ast.self; Rank.self ]
      let size = 97
    end)

let self = State.self
let () = Ast.add_monotonic_state self

let emit_status emitter kf stmt annot status =
  let p = Property.ip_of_code_annot_single kf stmt annot in
  Property_status.emit emitter ~hyps:[] p ~distinct:true status

(* kf and stmt at which an alarm emitted at [kinstr] should be registered.
   When [kinstr] is [Kglobal], we root the code annotation at the first
   statement of the main function. We should probably be using a precondition
   instead. *)
let alarm_kf_stmt ?kf kinstr =
  match kinstr with
  | Kglobal -> begin
      let kf = match kf with
        | None -> fst (Globals.entry_point ())
        | Some kf ->
          Kernel.fatal "inconsistency in alarm location" Kernel_function.pretty kf
      in
      try
        let stmt = Kernel_function.find_first_stmt kf in
        kf, stmt
      with Kernel_function.No_Statement ->
        (* TODO: this can actually happen *)
        Kernel.fatal "[Alarm] main function has no code"
    end
  | Kstmt stmt -> begin
      let kf = match kf with
        | None -> Kernel_function.find_englobing_kf stmt
        | Some kf -> kf
      in
      kf, stmt
    end

let add_annotation tbl alarm emitter ?kf kinstr annot =
  let kf, stmt = alarm_kf_stmt ?kf kinstr in
  Annotations.add_code_annot emitter ~kf stmt annot;
  let id = Rank.next () in
  D.Hashtbl.add tbl alarm (annot, kf, stmt, id);
  Alarm_of_annot.add annot alarm

let get_name = function
  | Division_by_zero _ -> "division_by_zero"
  | Memory_access _ -> "mem_access"
  | Index_out_of_bound _ -> "index_bound"
  | Unaligned_pointer _ -> "pointer_alignment"
  | Invalid_pointer _ -> "pointer_value"
  | Invalid_shift _ -> "shift"
  | Pointer_comparison _ -> "ptr_comparison"
  | Differing_blocks _ -> "differing_blocks"
  | Overflow(s, _, _, _) -> string_of_overflow_kind s
  | Not_separated _ -> "separation"
  | Overlap _ -> "overlap"
  | Uninitialized _ -> "initialization"
  | Dangling _ -> "dangling_pointer"
  | Is_nan_or_infinite _ -> "is_nan_or_infinite"
  | Is_nan _ -> "is_nan"
  | Float_to_int _ -> "float_to_int"
  | Function_pointer _ -> "function_pointer"
  | Invalid_bool _ -> "bool_value"

let get_short_name = function
  | Overflow _ -> "overflow"
  | a -> get_name a

let get_description = function
  | Division_by_zero _ -> "Integer division by zero"
  | Memory_access _ -> "Invalid pointer dereferencing"
  | Index_out_of_bound _ -> "Array access out of bounds"
  | Unaligned_pointer _ -> "Unaligned pointer computation"
  | Invalid_pointer _ -> "Invalid pointer computation"
  | Invalid_shift _ -> "Invalid shift"
  | Pointer_comparison _ -> "Invalid pointer comparison"
  | Differing_blocks _ -> "Operation on pointers within different blocks"
  | Overflow(_, _, _, _) -> "Integer overflow or downcast"
  | Not_separated _ -> "Unsequenced side-effects on non-separated memory"
  | Overlap _ -> "Overlap between left- and right-hand-side in assignment"
  | Uninitialized _ -> "Uninitialized memory read"
  | Dangling _ -> "Read of a dangling pointer"
  | Is_nan_or_infinite _ -> "Non-finite (nan or infinite) floating-point value"
  | Is_nan _ -> "NaN floating-point value"
  | Float_to_int _ -> "Overflow in float to int conversion"
  | Function_pointer _ -> "Pointer to a function with non-compatible type"
  | Invalid_bool _ -> "Trap representation of a _Bool lvalue"


(* Given a "topmost" location and another one supposed to be more precise,
   returns the best (hopefully not empty) one. *)
let best_loc ~loc loc' =
  if Fileloc.is_empty loc' then loc else loc'

let overflowed_expr_to_term ~loc e =
  let loc = best_loc ~loc e.eloc in
  match e.enode with
  | UnOp(op, e, ty) ->
    let t = Logic_utils.expr_to_term ~coerce:`Always e in
    let lty = Logic_utils.coerce_type ty in
    Logic_const.term ~loc (TUnOp(op, t)) lty
  | BinOp(op, e1, e2, ty) ->
    let t1 = Logic_utils.expr_to_term ~coerce:`Always e1 in
    let t2 = Logic_utils.expr_to_term ~coerce:`Always e2 in
    let lty = Logic_utils.coerce_type ty in
    Logic_const.term ~loc (TBinOp(op, t1, t2)) lty
  | SizeOf t -> Logic_const.term ~loc (TSizeOf t) Linteger
  | SizeOfE e ->
    (* it's the type of e that's interesting, so no coercion *)
    let t = Logic_utils.expr_to_term ~coerce:`Never e in
    Logic_const.term ~loc (TSizeOfE t) Linteger
  | _ -> Logic_utils.expr_to_term ~coerce:`Always e

(* Creates \is_finite((fkind)e) or \is_nan((fkind)e) according to
   [predicate]. *)
let create_special_float_predicate ~loc e fkind predicate =
  let loc = best_loc ~loc e.eloc in
  let t = Logic_utils.expr_to_term e in
  let typ = match fkind with
    | FFloat   -> Cil_const.floatType
    | FFloat32 -> Cil_const.float32Type
    | FFloat64 -> Cil_const.float64Type
    | FDouble  -> Cil_const.doubleType
    | FLongDouble -> Cil_const.longDoubleType
  in
  let t = Logic_utils.mk_cast ~loc typ t in
  (* Different signatures, depending on the type of the argument *)
  let all_predicates = Logic_env.find_all_logic_functions predicate in
  let compatible li =
    Logic_type.equal t.term_type (List.hd li.l_profile).lv_type
  in
  let pi =
    try List.find compatible all_predicates
    with Not_found ->
      Kernel.fatal "Unexpected type %a for predicate %s"
        Printer.pp_logic_type t.term_type predicate
  in
  Logic_const.unnamed ~loc (Papp (pi, [], [ t ]))

let rocq_ikind_of_cil ik =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  match ik with
  | IBool -> RT.IBool
  | _ ->
    let s = Cil.isSigned ik in
    match Cil.bitsSizeOfInt ik, s with
    | 8, true -> RT.ISChar
    | 8, false -> RT.IUChar
    | 16, true -> RT.IShort
    | 16, false -> RT.IUShort
    | 32, true -> RT.IInt
    | 32, false -> RT.IUInt
    | 64, true -> RT.ILong
    | 64, false -> RT.IULong
    | _, true -> RT.IInt
    | _, false -> RT.IUInt

let rec rocq_typ_of_cil (t : Cil_types.typ) :
  Frama_c_verified_non_eva_cores.Rte_core_rocq.typ =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  match t.tnode with
  | TVoid -> RT.TVoid
  | TInt ik -> RT.TInt (rocq_ikind_of_cil ik)
  | TEnum ei -> RT.TEnum (rocq_ikind_of_cil ei.ekind)
  | TFloat (FFloat | FFloat32) -> RT.TFloat RT.FFloat
  | TFloat _ -> RT.TFloat RT.FDouble
  | TPtr pt -> RT.TPtr (rocq_typ_of_cil pt)
  | TArray (bt, _) -> RT.TArray (rocq_typ_of_cil bt, None)
  | TComp ci -> RT.TComp (ci.cstruct, Z.zero, Z.one)
  | TFun (_, args, _) -> RT.TFun (Option.fold ~none:0 ~some:List.length args)
  | TNamed ti ->
    RT.TNamed
      (RT.NOther (Z.of_int (Stdlib.Hashtbl.hash ti.tname)),
       rocq_typ_of_cil ti.ttype)
  | TBuiltin_va_list -> RT.TVoid

let rocq_f64_of_float f =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  let z = Z.of_int64 (Int64.bits_of_float f) in
  let u = if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 64) else z in
  RT.api_f64_of_bits u

let rocq_f32_of_float f =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  let z = Z.of_int32 (Int32.bits_of_float f) in
  let u = if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 32) else z in
  RT.api_f32_of_bits u

let rec rocq_exp_of_cil (ex : Cil_types.exp) :
  Frama_c_verified_non_eva_cores.Rte_core_rocq.exp =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  match ex.enode with
  | Const (CReal (f, (FFloat | FFloat32), _)) ->
    RT.EFConst32 (rocq_f32_of_float f)
  | Const (CReal (f, _, _)) ->
    RT.EFConst64 (rocq_f64_of_float f)
  | UnOp (Neg, e1, ty) ->
    RT.EUnOp (RT.Neg, rocq_exp_of_cil e1, rocq_typ_of_cil ty)
  | BinOp ((PlusA | MinusA | Mult | Div as op), e1, e2, ty) ->
    let rop =
      match op with
      | PlusA -> RT.PlusA
      | MinusA -> RT.MinusA
      | Mult -> RT.Mult
      | _ -> RT.Div
    in
    RT.EBinOp (rop, rocq_exp_of_cil e1, rocq_exp_of_cil e2, rocq_typ_of_cil ty)
  | _ ->
    RT.ELval
      (RT.LV
         (RT.LVar
            { RT.vid = Z.of_int ex.eid;
              RT.vtype = rocq_typ_of_cil (Cil.typeOf ex);
              RT.vglob = false;
              RT.vformal = false;
              RT.vtemp = false;
              RT.vaddrof = false },
          RT.ONo))

let decode_f2i_pred ~loc e p =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  let decode_term = function
    | RT.TmC _ | RT.TmRaw _ | RT.TmUintptr _ ->
      Logic_const.tlogic_coerce ~loc (Logic_utils.expr_to_term e) Lreal
    | RT.TmMath _ ->
      Logic_const.tlogic_coerce ~loc (overflowed_expr_to_term ~loc e) Lreal
    | RT.TmZ z ->
      Logic_const.tlogic_coerce ~loc (Logic_const.tint ~loc z) Lreal
  in
  let decode_rel = function
    | RT.RLt -> Rlt
    | RT.RLe -> Rle
    | RT.REq -> Req
    | RT.RNe -> Rneq
  in
  match p with
  | RT.PRel (r, t1, t2) ->
    Logic_const.prel ~loc (decode_rel r, decode_term t1, decode_term t2)
  | _ ->
    Kernel.fatal
      "Rte_core_rocq.api_create_pred returned non-relational Float_to_int predicate"

(* Verified drop-in (Rte_core, issue #194): delegate Float_to_int predicate
   construction directly to Rte_core_rocq.api_create_pred so the rounded
   IEEE-754 float term (TmC) and shifted bounds (n - 1 / n + 1) follow
   C99 6.3.1.4p1. *)
let create_float_to_int_predicate ~loc e n bound =
  let module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq in
  let loc = best_loc ~loc e.eloc in
  let rb = match bound with Lower_bound -> RT.Lower | Upper_bound -> RT.Upper in
  decode_f2i_pred ~loc e
    (RT.api_create_pred (RT.AFloatToInt (rocq_exp_of_cil e, n, rb)))

let create_predicate ?(loc=Kernel.gen_loc) alarm =
  let mkAddrOfLval lv = (* we might need the address of bitfields or register *)
    let llv = Logic_utils.lval_to_term_lval lv in
    let lt = Ctype (Cil.typeOfLval lv) in
    Logic_utils.mk_logic_AddrOf ~loc llv lt
  in
  let aux = function
    | Division_by_zero e ->
      (* e != 0 *)
      let loc = best_loc ~loc e.eloc in
      let t = Logic_utils.expr_to_term ~coerce:`Always e in
      Logic_const.prel ~loc (Rneq, t, Cil.lzero ())

    | Memory_access(lv, read) ->
      (* \valid(lv) or \valid_read(lv) according to read *)
      let valid = match read with
        | For_reading -> Logic_const.pvalid_read
        | For_writing -> Logic_const.pvalid
      in
      let t = mkAddrOfLval lv in
      valid ~loc (Logic_const.here_label, t)

    | Index_out_of_bound(e1, e2) ->
      (* 0 <= e1 < e2, left part if None, right part if Some e *)
      let loc = best_loc ~loc e1.eloc in
      let t1 = Logic_utils.expr_to_term ~coerce:`Always e1 in
      (match e2 with
       | None ->
         Logic_const.prel ~loc (Rle, Cil.lzero (), t1)
       | Some e2 ->
         let t2 = Logic_utils.expr_to_term ~coerce:`Always e2 in
         Logic_const.prel ~loc (Rlt, t1, t2))

    | Unaligned_pointer (e, typ) ->
      let e =
        if not @@ Ast_types.C.is_ptr @@ Cil.typeOf e
        then Cil.mkCast ~check:false ~newt:Cil_const.voidPtrType e
        else e
      in
      let loc = best_loc ~loc e.eloc in
      let t = Logic_utils.expr_to_term e in
      let align = Logic_const.talignof ~loc typ in
      Logic_const.paligned ~loc (t, align)

    | Invalid_pointer e ->
      let loc = best_loc ~loc e.eloc in
      let t = Logic_utils.expr_to_term e in
      let null = Logic_const.term ~loc Tnull t.term_type in
      Logic_const.por ~loc
        (Logic_const.prel (Req, null, t),
         if Ast_types.C.is_fun_ptr (Cil.typeOf e)
         then Logic_const.pvalid_function ~loc t
         else Logic_const.pobject_pointer ~loc (Logic_const.here_label, t))

    | Invalid_shift(e, n) ->
      (* 0 <= e < n *)
      let loc = best_loc ~loc e.eloc in
      let t = Logic_utils.expr_to_term ~coerce:`Always e in
      let low_cmp = Logic_const.prel ~loc (Rle, Cil.lzero (), t) in
      (match n with
       | None -> low_cmp
       | Some n ->
         let tn = Logic_const.tinteger ~loc n in
         let up_cmp = Logic_const.prel ~loc (Rlt, t, tn) in
         Logic_const.pand ~loc (low_cmp, up_cmp))

    | Pointer_comparison(e1, e2) ->
      (* \pointer_comparable(e1, e2) *)
      let loc = best_loc ~loc e2.eloc in
      let t1 = match e1 with
        | None -> begin
            let typ =
              match Ast_types.C.unroll_deep_node (Cil.typeOf e2) with
              | TPtr { tnode = TFun _ } ->
                Cil_const.(mk_tptr (mk_tfun voidType None false))
              | _ -> Cil_const.voidPtrType
            in
            let zero = Cil.lzero () in
            Logic_const.term (TCast (false, Ctype typ, zero)) (Ctype typ)
          end
        | Some e -> Logic_utils.expr_to_term e
      in
      let t2 = Logic_utils.expr_to_term e2 in
      Logic_utils.pointer_comparable ~loc t1 t2

    | Differing_blocks(e1, e2) ->
      (* \base_addr(e1) == \base_addr(e2) *)
      let loc = best_loc ~loc e1.eloc in
      let t1 = Logic_utils.expr_to_term e1 in
      let here = Logic_const.here_label in
      let typ = Ctype Cil_const.charPtrType in
      let t1 =
        Logic_const.term ~loc:(best_loc ~loc e1.eloc) (Tbase_addr(here, t1)) typ
      in
      let t2 = Logic_utils.expr_to_term e2 in
      let t2 =
        Logic_const.term ~loc:(best_loc ~loc e2.eloc) (Tbase_addr(here, t2)) typ
      in
      Logic_const.prel ~loc (Req, t1, t2)

    | Overflow(kind, e, n, bound) ->
      (* n <= e or e <= n according to bound *)
      let loc = best_loc ~loc e.eloc in
      let t = match kind with
        | Pointer_downcast ->
          let t = Logic_utils.expr_to_term e in
          Logic_const.tcast ~loc t (Machine.uintptr_type ())
        | Signed_downcast | Unsigned_downcast ->
          Logic_utils.expr_to_term ~coerce:`Always e
        | _ ->
          (* For overflows, the computation must be done on mathematical types,
             else the value is necessarily in bounds. *)
          overflowed_expr_to_term ~loc e
      in
      let tn = Logic_const.tint ~loc n in
      Logic_const.prel ~loc
        (match bound with
         | Lower_bound -> Rle, tn, t
         | Upper_bound -> Rle, t, tn)

    | Float_to_int(e, n, bound) ->
      create_float_to_int_predicate ~loc e n bound

    | Not_separated(lv1, lv2) ->
      (* \separated(lv1, lv2) *)
      let t1 = mkAddrOfLval lv1 in
      let t2 = mkAddrOfLval lv2 in
      Logic_const.pseparated ~loc [ t1; t2 ]

    | Overlap(lv1, lv2) ->
      (* (lv1 == lv2) || \separated(lv1, lv2) *)
      let t1 = mkAddrOfLval lv1 in
      let t2 = mkAddrOfLval lv2 in
      let eq = Logic_const.prel ~loc (Req, t1, t2) in
      let sep = Logic_const.pseparated ~loc [ t1; t2 ] in
      Logic_const.por ~loc (eq, sep)

    | Uninitialized lv ->
      (* \initialized(lv) *)
      let t = mkAddrOfLval lv in
      Logic_const.pinitialized ~loc (Logic_const.here_label, t)

    | Dangling lv ->
      (* !\dangling(lv) *)
      let t = mkAddrOfLval lv in
      Logic_const.(pnot ~loc (pdangling ~loc (Logic_const.here_label, t)))

    | Is_nan_or_infinite (e, fkind) ->
      create_special_float_predicate ~loc e fkind "\\is_finite"
    | Is_nan (e, fkind) ->
      let pred = create_special_float_predicate ~loc e fkind "\\is_NaN" in
      Logic_const.pnot ~loc pred

    | Function_pointer (e, args) ->
      let loc = e.eloc in
      let t = Cil.typeOf e in
      let e =
        let t' = Ast_types.C.unroll_deep t in
        match t'.tnode, args with
        | TPtr { tnode = TFun (_, Some _, _) }, _
        | TPtr { tnode = TFun _ }, None -> e
        | TPtr { tnode = TFun (ret, None, var); tattr }, Some args ->
          let ltyps = List.map (fun arg -> "", Cil.typeOf arg, []) args in
          let typ = Cil_const.mk_tfun ~tattr ret (Some ltyps) var in
          Cil.mkCast ~check:false ~newt:(Cil_const.mk_tptr typ) e
        | _, _ ->
          Kernel.fatal
            "Trying to emit a Function_pointer alarm over expression %a \
             that has unexpected type %a (unrolled as %a)"
            Printer.pp_exp e Printer.pp_typ t Printer.pp_typ t'
      in
      let t = Logic_utils.expr_to_term e in
      Logic_const.(pvalid_function ~loc t)

    | Invalid_bool lv ->
      let e = Cil.new_exp ~loc (Lval lv) in
      let t = Logic_utils.expr_to_term ~coerce:`Always e in
      let zero = Logic_const.prel ~loc (Req, t, Cil.lzero ()) in
      let one = Logic_const.prel ~loc (Req, t, Cil.lone ()) in
      Logic_const.por ~loc (zero, one)
  in
  let p = aux alarm in
  assert (p.pred_name = []);
  { p with pred_name = [ get_name alarm ] }

exception Found of (code_annotation * kernel_function * stmt * int)
let find_alarm_in_emitters tbl alarm =
  try
    Usable_emitter.Hashtbl.iter
      (fun _ h ->
         try
           let triple = D.Hashtbl.find h alarm in
           raise (Found triple)
         with Not_found ->
           ())
      tbl;
    None
  with Found x ->
    Some x


(** Converts an alarm to a code annotation. Returns the code annotation,
    whether said code annotation is new, and the table in which the code annot
    is/should be inserted. *)
let to_annot_aux kinstr ?loc alarm =
  (*  Kernel.debug "registering alarm %a" D.pretty alarm;*)
  let loc = match loc, kinstr with
    | Some l, _ -> l
    | None, Kstmt stmt -> Stmt.loc stmt
    | None, Kglobal -> Kernel.gen_loc
  in
  let add alarm =
    let pred = create_predicate ~loc alarm in
    let pred = Logic_const.toplevel_predicate pred in
    Logic_const.new_code_annotation (AAssert([], pred))
  in
  try
    let by_emitter = State.find kinstr in
    match find_alarm_in_emitters by_emitter alarm with
    | None ->
      (* some alarms already associated to this [kinstr],
         but not this [alarm] *)
      add alarm, true, by_emitter
    | Some (annot, _kf, _stmt, _) ->
      (* this alarm was already emitted *)
      annot, false, by_emitter
  with Not_found ->
    (* no alarm associated to this [kinstr] *)
    let by_emitter = Usable_emitter.Hashtbl.create 7 in
    State.add kinstr by_emitter;
    add alarm, true, by_emitter

let to_annot kinstr ?loc alarm =
  let ca, fresh, _ = to_annot_aux kinstr ?loc alarm in
  ca, fresh

let register emitter ?kf kinstr ?loc ?status alarm =
  let annot, fresh, by_emitter = to_annot_aux kinstr ?loc alarm in
  if fresh then begin
    let e = Emitter.get emitter in
    let tbl =
      try Usable_emitter.Hashtbl.find by_emitter e
      with Not_found ->
        let h = D.Hashtbl.create 7 in
        Usable_emitter.Hashtbl.add by_emitter e h;
        h
    in
    add_annotation tbl alarm emitter ?kf kinstr annot;
  end;
  begin match status with
    | Some status ->
      let kf, stmt = alarm_kf_stmt ?kf kinstr in
      emit_status emitter kf stmt annot status;
    | _ -> ()
  end;
  annot, fresh

let iter f =
  State.iter
    (fun _ by_emitter ->
       Usable_emitter.Hashtbl.iter
         (fun e h ->
            D.Hashtbl.iter
              (fun alarm (annot, kf, stmt, rank) ->
                 f (Usable_emitter.get e) kf stmt ~rank alarm annot)
              h)
         by_emitter)

let fold f =
  State.fold
    (fun _ by_emitter acc ->
       Usable_emitter.Hashtbl.fold
         (fun e h acc ->
            D.Hashtbl.fold
              (fun alarm (annot, kf, stmt, rank) acc ->
                 f (Usable_emitter.get e) kf stmt ~rank alarm annot acc)
              h
              acc)
         by_emitter
         acc)

let to_seq () =
  State.to_seq () |>
  Seq.flat_map (fun (_,emitter) -> Usable_emitter.Hashtbl.to_seq emitter) |>
  Seq.flat_map
    (fun (e,h) ->
       D.Hashtbl.to_seq h |>
       Seq.map (fun (alarm, (annot, kf, stmt, rank)) ->
           Usable_emitter.get e, kf, stmt, rank, alarm, annot))

let find annot =
  try Some (Alarm_of_annot.find annot)
  with Not_found -> None

let unsafe_remove ?filter ?kinstr e =
  let usable_e = Emitter.get e in
  let remove also_alarm by_emitter =
    try
      let tbl = Usable_emitter.Hashtbl.find by_emitter usable_e in
      let to_be_removed = D.Hashtbl.create 7 in
      let stmt_ref = ref Cil_datatype.Stmt.dummy in
      let extend_del a (annot, _, stmt, _ as t) =
        D.Hashtbl.add to_be_removed a t;
        Alarm_of_annot.remove annot;
        stmt_ref := stmt
      in
      D.Hashtbl.iter
        (fun alarm v ->
           match filter with
           | Some f when not (f alarm) -> ()
           | _ -> extend_del alarm v)
        tbl;
      if also_alarm then begin
        let remove alarm _ = D.Hashtbl.remove tbl alarm in
        D.Hashtbl.iter remove to_be_removed;
      end; (* else the alarm is removed by the global [remove] of
              [filtered_remove] *)
      State.apply_hooks_on_remove
        (Emitter.get e)
        (Kstmt !stmt_ref)
        to_be_removed
    with Not_found ->
      ()
  in
  let filtered_remove tbl = match filter with
    | None ->
      remove false tbl;
      Usable_emitter.Hashtbl.remove tbl usable_e
    | Some _ ->
      remove true tbl
  in
  match kinstr with
  | None ->
    State.iter (fun _ by_emitter -> filtered_remove by_emitter)
  | Some ki ->
    try
      let by_emitter = State.find ki in
      filtered_remove by_emitter
    with Not_found ->
      ()

let remove ?filter ?kinstr e =
  unsafe_remove ?filter ?kinstr e

let () =
  Annotations.remove_alarm_ref :=
    (fun e stmt annot ->
       try
         let a = Alarm_of_annot.find annot in
         (* [JS 2013/01/09] could be more efficient but seems we only consider
            the alarms of one statement, it should be enough yet *)
         let filter a' = a == a' in
         let kinstr = Kstmt stmt in
         remove ~filter ~kinstr (Emitter.Usable_emitter.get e)
       with Not_found ->
         ())
