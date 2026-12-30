(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Empty Memory Model                                                 --- *)
(* -------------------------------------------------------------------------- *)

open Cil_types
open Cil_datatype
open Ctypes
open Lang
open Lang.E
open Sigma
open Memory
open Definitions
open MemMemory

let dkey_layout = Wp_parameters.register_category "layout"

module L = Qed.Logic

(* -------------------------------------------------------------------------- *)
(* --- Model Configuration                                                --- *)
(* -------------------------------------------------------------------------- *)

let datatype = "MemTyped"
let hypotheses p = p
let configure () =
  begin
    let ptr = !@MemAddr.t_addr in
    let is_null = F.p_equal !@MemAddr.null in
    let orig_pointer = Context.push Lang.pointer ptr in
    let orig_null    = Context.push Cvalues.null is_null in
    let rollback () =
      Context.pop Lang.pointer orig_pointer ;
      Context.pop Cvalues.null orig_null ;
    in
    rollback
  end

let configure_ia =
  let no_binder = { bind = fun _ f v -> f v } in
  fun _vertex -> no_binder

(* -------------------------------------------------------------------------- *)
(* --- Model Parameters                                                   --- *)
(* -------------------------------------------------------------------------- *)

type pointer = NoCast | Fits | Unsafe
let pointer = Context.create "MemTyped.pointer"

(* -------------------------------------------------------------------------- *)
(* --- Model Semantics                                                    --- *)
(* -------------------------------------------------------------------------- *)

(*

   the semantic is defined using these notions:
    - base, offset: has the usual C semantic

    - memory model consists of:
         - an allocation table A : base -> int
         - for each kind of cell (char,int,float,pointer(ptr)) with type T, a map (M_T) : addr -> T

    - a pointer is record { base ; offset }, offset are in number of cells

    - allocation table: indicate the size (in number of cell not sizeof)
       allocated of each base.
         - = 0 : free
         - > 0 : allocated read-write
         - < 0 : allocated read only

   semantic of all these functions:

    - region(base -> int): the regions represent the natural partition of the memory
       by the time when it have been allocated. So the regions are
       identified by a number. So the addresses in one base are all in
       the same region. Caveat the [region] function doesn't associate
       the base to its region directly but to a congruence class that
       depend of each function but which keeps the order:
        - = 1 : regions corresponds to formals
        - = 2 : regions corresponds to locals
        - > 2 : freshly allocated bases (malloc)
        - = 0 : globals (except string literals)
        - < 0 : string literals (-its id)

    - framed(M_ptr): All pointer values accessible from the memory M (of pointers),
      lives in region <= 0. Hence separated from locals, formals, and
      freshly allocated in the current function.

    - linked(A): The proposition [linked] indicate that an allocation
      table were the globals are allocated.

    - sconst(M_char): Indicate that the memory M (of chars) contains the values of
      string literals at their bases.

*)

(* -------------------------------------------------------------------------- *)
(* --- Chunks                                                             --- *)
(* -------------------------------------------------------------------------- *)

type chunk =
  | M_int of Ctypes.c_int
  | M_f32
  | M_f64
  | M_pointer
  | T_alloc
  | T_init

module Chunk =
struct
  type t = chunk
  let self = "typed"
  (* Verified drop-in (WpQed_core, issue #170): map every chunk bijectively
     through Wp_qed_core_rocq.api_chunk_rank so UInt128/SInt128 never collide
     with M_f32/M_f64. *)
  let to_rocq_chunk = function
    | M_int CBool -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_Bool
    | M_int UInt8 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_U8
    | M_int SInt8 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_S8
    | M_int UInt16 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_U16
    | M_int SInt16 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_S16
    | M_int UInt32 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_U32
    | M_int SInt32 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_S32
    | M_int UInt64 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_U64
    | M_int SInt64 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_S64
    | M_int UInt128 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_U128
    | M_int SInt128 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_S128
    | M_f32 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_F32
    | M_f64 -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_F64
    | M_pointer -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_Ptr
    | T_alloc -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_Alloc
    | T_init -> Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_Init

  let rank c =
    Z.to_int (Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_chunk_rank (to_rocq_chunk c))
  let hash = rank
  let basename_of_chunk = function
    | M_int i when Ctypes.is_char i -> "Mchar"
    | M_int _ -> "Mint"
    | M_f32 -> "Mf32"
    | M_f64 -> "Mf64"
    | M_pointer -> "Mptr"
    | T_alloc -> "Malloc"
    | T_init -> "Init"
  let compare a b = rank a - rank b
  let equal = (=)
  let pretty fmt = function
    | M_int i -> Format.fprintf fmt "M%a" Ctypes.pp_int i
    | m -> Format.pp_print_string fmt (basename_of_chunk m)

  let tau_of_chunk = function
    | M_int _ -> t_mem L.Int
    | M_f32 -> t_mem (Cfloat.tau_of_float Ctypes.Float32)
    | M_f64 -> t_mem (Cfloat.tau_of_float Ctypes.Float64)
    | T_alloc -> t_malloc
    | M_pointer -> !@t_mptr
    | T_init -> !@t_init
  let is_init = function T_init -> true | _ -> false
  let is_primary _ = false
  let is_framed _ = false
end

module State = Sigma.Make(Chunk)

type loc = F.term (* of type addr *)

(* -------------------------------------------------------------------------- *)
(* --- Utilities on locations                                             --- *)
(* -------------------------------------------------------------------------- *)

let m_float = function Float32 -> M_f32 | Float64 -> M_f64

let rec footprint = function
  | C_int i -> State.singleton (M_int i)
  | C_float f -> State.singleton (m_float f)
  | C_pointer _ -> State.singleton M_pointer
  | C_array a -> footprint (object_of a.arr_element)
  | C_comp c -> footprint_comp c

and footprint_comp { cfields } =
  match cfields with
  | None -> all_value_chunks ()
  | Some fields ->
    List.fold_left
      (fun ft f ->
         Sigma.union ft (footprint (object_of f.ftype))
      ) Sigma.empty fields

and all_value_chunks () =
  let pool = ref Domain.empty in
  let add c = pool := Domain.add (State.chunk c) !pool in
  let addi i = add (M_int i) in
  begin
    add M_pointer ;
    add M_f32 ; add M_f64 ;
    addi Ctypes.CBool ;
    addi SInt8  ; addi UInt8 ;
    addi SInt16 ; addi UInt16 ;
    addi SInt32 ; addi UInt32 ;
    addi SInt64 ; addi UInt64 ;
    addi SInt128 ; addi UInt128 ;
  end ; !pool

let init_footprint _ _ = State.singleton T_init
let value_footprint obj _l = footprint obj

(* Note that it is the length in MemTyped and not the occupied bytes *)
module OPAQUE_COMP_LENGTH = WpContext.Generator(Cil_datatype.Compinfo)
    (struct
      let name = "MemTyped.EmptyCompLength"
      type key = compinfo
      type data = lfun
      let compile c =
        if c.cfields <> None then
          Wp_parameters.fatal
            "Asking for opaque struct length on non opaque struct" ;
        let result = Lang.t_int in
        let size =
          Lang.generated_f ~params:[] ~result "Length_of_%s" (Lang.comp_id c)
        in
        (* Registration *)
        Definitions.define_symbol {
          d_cluster = Definitions.compinfo c ;
          d_lfun = size ; d_types = 0 ; d_params = [] ;
          d_definition = Logic result ;
        } ;
        Definitions.define_lemma {
          l_kind = Admit ;
          l_name = "Positive_Length_of_" ^ Lang.comp_id c ;
          l_triggers = [] ; l_forall = [] ;
          l_cluster = Definitions.compinfo c ;
          l_lemma = F.p_lt F.e_zero (F.e_fun size [])
        } ;
        size
    end)

let rec length_of_object = function
  | C_int _ | C_float _ | C_pointer _ -> F.e_one
  | C_comp c -> length_of_comp c
  | C_array { arr_flat = Some { arr_size = n } ; arr_element = elt } ->
    F.e_mul (F.e_int n) (length_of_typ elt)
  | C_array _ as a ->
    if Wp_parameters.ExternArrays.get () then
      F.e_int max_int
    else
      Warning.error ~source:"Typed Model"
        "Undefined array-size (%a)" Ctypes.pretty a

and length_of_typ t = length_of_object (object_of t)
and length_of_field f = length_of_typ f.ftype
and length_of_comp c =
  match c.cfields with
  | None ->
    F.e_fun (OPAQUE_COMP_LENGTH.get c) []
  | Some fields ->
    (* union field are considered as struct field *)
    F.e_sum (List.map length_of_field fields)

let position_of_field f =
  let rec fnext k f = function
    | [] -> assert false
    | g::gs ->
      if Fieldinfo.equal f g then k
      else fnext (F.e_add k (length_of_field g)) f gs
      (* Just as we fail if the field does not exists, we fail
         if we try to get a field position in an opaque struct. *)
  in fnext F.e_zero f (Option.get f.fcomp.cfields)

(* -------------------------------------------------------------------------- *)
(* --- Utilities on loc-as-term                                           --- *)
(* -------------------------------------------------------------------------- *)

type segment = loc rloc

let pretty fmt l = F.pp_term fmt l
let vars l = F.vars l
let occurs x l = F.occurs x l

(* -------------------------------------------------------------------------- *)
(* --- Generated Axiomatization                                           --- *)
(* -------------------------------------------------------------------------- *)

let cluster_globals () =
  Definitions.cluster ~id:"Globals" ~title:"Global Variables" ()

type shift =
  | RS_Field of fieldinfo * F.term (* offset of the field *)
  | RS_Index of F.term  (* size of the shift *)

let phi_base = function
  | p::_ -> MemAddr.base p
  | _ -> raise Not_found

let phi_field offset = function
  | [p] -> F.e_add (MemAddr.offset p) offset
  | _ -> raise Not_found

let phi_index size = function
  | [p;k] -> F.e_add (MemAddr.offset p) (F.e_mul size k)
  | _ -> raise Not_found

module RegisterShift = WpContext.Static
    (struct
      include Lang.Fun
      type key = lfun
      type data = shift
      let name = "MemTyped.RegisterShift"
    end)

module ShiftFieldDef = WpContext.StaticGenerator(Cil_datatype.Fieldinfo)
    (struct
      let name = "MemTyped.ShiftFieldDef"
      type key = fieldinfo
      type data = dfun

      let generate f =
        let addr = !@MemAddr.t_addr in
        let d_lfun =
          Lang.generated_f
            ~result:addr ~params:[addr]
            "shiftfield_%s" (Lang.field_id f) in
        let position = position_of_field f in
        (* Since its a generated it is the unique name given *)
        let xloc = Lang.freshvar ~basename:"p" addr in
        let loc = F.e_var xloc in
        let def = MemAddr.shift loc position in
        let dfun = Definitions.Function( addr , Def , def) in
        RegisterShift.define d_lfun (RS_Field(f,position)) ;
        MemAddr.register ~base:phi_base ~offset:(phi_field position) d_lfun ;
        {
          d_lfun ; d_types = 0 ;
          d_params = [xloc] ;
          d_definition = dfun ;
          d_cluster = Definitions.dummy () ;
        }

      let compile = Lang.local generate
    end)

module ShiftField = WpContext.Generator(Cil_datatype.Fieldinfo)
    (struct
      let name = "MemTyped.ShiftField"
      type key = fieldinfo
      type data = lfun
      let compile fd =
        let dfun = ShiftFieldDef.get fd in
        let d_cluster = MemLoader.cluster () in
        Definitions.define_symbol { dfun with d_cluster } ;
        dfun.d_lfun
    end)

module Cobj =
struct
  type t = c_object
  let pretty = C_object.pretty
  let compare = compare_ptr_conflated
end

(* This is a model-independent generator,
   which will be inherited from the model-dependent clusters *)
module ShiftGen = WpContext.StaticGenerator(Cobj)
    (struct
      let name = "MemTyped.ShiftDef"
      type key = c_object
      type data = dfun

      let rec c_object_id fmt = function
        | C_int i -> pp_int fmt i
        | C_float f -> pp_float fmt f
        | C_pointer _ -> Format.fprintf fmt "PTR"
        | C_comp c -> Format.pp_print_string fmt (Lang.comp_id c)
        | C_array a ->
          let te = object_of a.arr_element in
          match a.arr_flat with
          | None -> Format.fprintf fmt "A_%a" c_object_id te
          | Some f -> Format.fprintf fmt "A%d_%a" f.arr_size c_object_id te

      let c_object_id c = Format.asprintf "%a@?" c_object_id c

      let generate obj =
        let addr = !@MemAddr.t_addr in
        let shift =
          Lang.generated_f
            ~result:addr ~params:[addr;Int]
            "shift_%s" (c_object_id obj) in
        let size = length_of_object obj in
        (* Since its a generated it is the unique name given *)
        let xloc = Lang.freshvar ~basename:"p" addr in
        let loc = F.e_var xloc in
        let xk = Lang.freshvar ~basename:"k" Qed.Logic.Int in
        let k = F.e_var xk in
        let def = MemAddr.shift loc (F.e_mul size k) in
        let dfun = Definitions.Function( addr , Def , def) in
        RegisterShift.define shift (RS_Index size) ;
        MemAddr.register ~base:phi_base ~offset:(phi_index size)
          ~linear:true shift ;
        {
          d_lfun = shift ; d_types = 0 ;
          d_params = [xloc;xk] ;
          d_definition = dfun ;
          d_cluster = Definitions.dummy () ;
        }

      let compile = Lang.local generate
    end)

(* The model-dependent derivation of model-independent ShiftDef *)
module Shift = WpContext.Generator(Cobj)
    (struct
      let name = "MemTyped.Shift"
      type key = c_object
      type data = lfun
      let compile obj =
        let dfun = ShiftGen.get obj in
        let d_cluster = MemLoader.cluster () in
        Definitions.define_symbol { dfun with d_cluster } ;
        dfun.d_lfun
    end)

let field l f =
  MemMemory.unsupported_union ~model:"Typed" f ;
  MemMemory.unsupported_bitfield ~model:"Typed" f ;
  F.e_fun (ShiftField.get f) [l]

let shift l obj k = F.e_fun (Shift.get obj) [l;k]

module LITERAL =
struct
  type t = int * Cstring.cst
  let compare (a:t) (b:t) = Stdlib.compare (fst a) (fst b)
  let pretty fmt (eid,cst) = Format.fprintf fmt "%a@%d" Cstring.pretty cst eid
end

module EID = State_builder.Ref(Datatype.Int)
    (struct
      let name = "Wp.MemTyped.EID"
      let dependencies = [Ast.self]
      let default () = 0
    end)

module STRING = WpContext.Generator(LITERAL)
    (struct
      let name = "MemTyped.STRING"
      type key = LITERAL.t
      type data = F.term

      let linked prefix base cst =
        let name = prefix ^ "_linked" in
        let a = Lang.freshvar ~basename:"alloc" (Chunk.tau_of_chunk T_alloc) in
        let m = F.e_var a in
        let m_linked = MemAddr.linked m in
        let alloc = F.e_get m base in (* The size is alloc-1 *)
        let sized = Cstring.str_len cst (F.e_add alloc F.e_minus_one) in
        Definitions.define_lemma {
          l_kind = Admit ;
          l_name = name ;
          l_triggers = [] ; l_forall = [] ;
          l_lemma = F.p_forall [a] (F.p_imply m_linked sized) ;
          l_cluster = Cstring.cluster () ;
        }

      let region prefix base cst =
        let name = prefix ^ "_region" in
        let re = - Cstring.str_id cst in
        Definitions.define_lemma {
          l_kind = Admit ;
          l_name = name ; l_triggers = [] ; l_forall = [] ;
          l_lemma = F.p_equal (MemAddr.region base) (F.e_int re) ;
          l_cluster = Cstring.cluster () ;
        }

      let sconst prefix base cst =
        (* describe the content of literal strings *)
        let name = prefix ^ "_literal" in
        let i = Lang.freshvar ~basename:"i" L.Int in
        let c = Cstring.char_at cst (F.e_var i) in
        let ikind = Ctypes.c_char () in
        let addr = shift (MemAddr.global base) (C_int ikind) (F.e_var i) in
        let m =
          Lang.freshvar ~basename:"mchar" (Chunk.tau_of_chunk (M_int ikind)) in
        let m_sconst = MemMemory.sconst (F.e_var m) in
        let v = F.e_get (F.e_var m) addr in
        let read = F.p_equal c v in
        Definitions.define_lemma {
          l_kind = Admit ;
          l_name = name ; l_triggers = [] ;
          l_forall = [m;i] ;
          l_cluster = Cstring.cluster () ;
          l_lemma = F.p_imply m_sconst read ;
        }

      let fresh () =
        let eid = succ (EID.get ()) in
        EID.set eid ; eid

      let compile (_,cst) =
        let eid = fresh () in
        let lfun = Lang.generated_f ~result:Int ~params:[] "Str_%d" eid in
        (* Since its a generated it is the unique name given *)
        let prefix = Lang.Fun.name lfun in
        let base = F.e_fun lfun [] in
        Definitions.define_symbol {
          d_lfun = lfun ; d_types = 0 ; d_params = [] ;
          d_definition = Logic L.Int ;
          d_cluster = Cstring.cluster () ;
        } ;
        Definitions.define_lemma {
          l_name = prefix ^ "_base" ;
          l_kind = Admit ;
          l_triggers = [] ; l_forall = [] ;
          l_lemma = F.p_lt base F.e_zero ;
          l_cluster = Cstring.cluster () ;
        } ;
        region prefix base cst ;
        linked prefix base cst ;
        sconst prefix base cst ;
        base

    end)

(* -------------------------------------------------------------------------- *)
(* --- Base Registration                                                  --- *)
(* -------------------------------------------------------------------------- *)

module RegisterBASE = WpContext.Index
    (struct
      include Lang.Fun
      type key = lfun
      type data = varinfo
      let name = "MemTyped.RegisterBASE"
    end)

module BASE = WpContext.Generator(Varinfo)
    (struct
      let name = "MemTyped.BASE"
      type key = varinfo
      type data = F.term

      let region prefix x base =
        let name = prefix ^ "_region" in
        let re = if x.vglob then 0 else if x.vformal then 1 else 2 in
        Definitions.define_lemma {
          l_kind = Admit ;
          l_name = name ; l_triggers = [] ; l_forall = [] ;
          l_lemma = F.p_equal (MemAddr.region base) (F.e_int re) ;
          l_cluster = cluster_globals () ;
        }

      (* Verified drop-in (WpGap_core, #64): omit fixed allocation size for functions. *)
      let allow_var_alloc_sizeof x =
        let module Wg = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
        Wg.api_allow_var_alloc_sizeof (Ast_types.C.is_fun x.vtype)

      let sizeof x =
        if not (allow_var_alloc_sizeof x) then None else
          Warning.handle
            ~handler:(fun _ -> None)
            ~fallback:(Printf.sprintf "No allocation size for variable '%s'" x.vname)
            (fun t -> Some (length_of_object @@ Ctypes.object_of t))
            x.vtype

      let linked prefix x base =
        let name = prefix ^ "_linked" in
        let size = if x.vglob then sizeof x else Some F.e_zero in
        match size with
        | None -> ()
        | Some size ->
          let a = Lang.freshvar ~basename:"alloc" t_malloc in
          let m = F.e_var a in
          let m_linked = MemAddr.linked m in
          let base_size = F.p_equal (F.e_get m base) size in
          Definitions.define_lemma {
            l_kind = Admit ;
            l_name = name ;
            l_triggers = [] ; l_forall = [] ;
            l_lemma = F.p_forall [a] (F.p_imply m_linked base_size) ;
            l_cluster = cluster_globals () ;
          }

      let binit prefix x base =
        if Cvalues.always_initialized x then
          let name = prefix ^ "_binit" in
          Definitions.define_lemma {
            l_kind = Admit ;
            l_name = name ; l_triggers = [] ; l_forall = [] ;
            l_lemma = MemAddr.binit base ;
            l_cluster = cluster_globals () ;
          }

      let generate x =
        let acs_rd = Ast_types.C.has_qualifier "const" x.vtype in
        let prefix =
          if x.vglob
          then if acs_rd then "K" else "G"
          else if x.vformal then "P" else "L" in
        let lfun = Lang.generated_f
            ~category:L.Constructor
            ~result:Int ~params:[]
            "%s_%s_%d" prefix x.vorig_name x.vid in
        (* Since its a generated it is the unique name given *)
        let prefix = Lang.Fun.name lfun in
        let vid = if acs_rd then (-x.vid-1) else succ x.vid in
        let dfun = Definitions.Function( L.Int , Def , F.e_int vid ) in
        Definitions.define_symbol {
          d_lfun = lfun ; d_types = 0 ;
          d_params = [] ; d_definition = dfun ;
          d_cluster = cluster_globals () ;
        } ;
        let base = F.e_fun lfun [] in
        RegisterBASE.define lfun x ;
        region prefix x base ;
        linked prefix x base ;
        binit prefix x base ;
        base

      let compile = Lang.local generate
    end)

(* -------------------------------------------------------------------------- *)
(* --- Locations                                                          --- *)
(* -------------------------------------------------------------------------- *)

let null = MemAddr.null (* as a loc *)

let cvar x = MemAddr.global (BASE.get x)

let pointer_loc t = t
let pointer_val t = t

let allocated sigma l = F.e_get (State.value sigma T_alloc) (MemAddr.base l)

let base_addr l = MemAddr.mk_addr (MemAddr.base l) F.e_zero
let base_offset l = MemAddr.base_offset (MemAddr.base l) (MemAddr.offset l)
let block_length sigma obj l =
  let n_cells = F.e_div (allocated sigma l) (length_of_object obj) in
  match obj with
  | C_comp ({ cfields = None } as c) ->
    F.e_mul (Cvalues.bytes_length_of_opaque_comp c) n_cells
  | _ ->
    F.e_fact (Ctypes.sizeof_object obj) n_cells

(* -------------------------------------------------------------------------- *)
(* --- Cast                                                               --- *)
(* -------------------------------------------------------------------------- *)

module Layout : sig
  val pretty : Format.formatter -> c_object -> unit

  val fits: dst:c_object -> src:c_object -> bool
  (* returns [true] in these cases:
     - [dst] fits into [src] (exists cobj; [src] = [dst] concat cobj)
     - [dst] equals    [src] ([dst] = [src]) *)
end =
struct

  type atom = P of typ | I of c_int | F of c_float

  let pp_atom fmt = function
    | P ty -> Printer.pp_typ fmt (Cil_const.mk_tptr ty)
    | I i -> Ctypes.pp_int fmt i
    | F f -> Ctypes.pp_float fmt f

  let eq_atom a1 a2 =
    match a1 , a2 with
    | P _ , P _ -> true
    | I i1 , I i2 -> i1 = i2
    | F f1 , F f2 -> f1 = f2
    | _ -> false

  type slot = A of atom
            | S of Cil_types.compinfo (* delayed layout of a C struct *)
            | U of Cil_types.compinfo (* delayed layout of a C union *)

  let pp_slot fmt = function
    | A a -> pp_atom fmt a
    | S s -> Format.fprintf fmt "{struct %a}" Printer.pp_compinfo s
    | U u -> Format.fprintf fmt "{union %a}" Printer.pp_compinfo u

  let eq_slot a1 a2 = (* syntactic equality *)
    match a1 , a2 with
    | A a1 , A a2 -> eq_atom a1 a2
    | S c1 , S c2 | U c1, U c2 -> Compinfo.equal c1 c2
    | _ -> false

  let rec get_slot = function
    | C_int i -> A (I i)
    | C_float f -> A (F f)
    | C_pointer t -> A (P t)
    | C_comp ( { cfields = Some [f] } as c ) ->
      begin (* union having only one field is equivalent to a struct *)
        match Ctypes.object_of f.ftype with
        | C_array _ -> (if c.cstruct then S c else U c)
        | cobj -> get_slot cobj
      end
    | C_comp c -> if c.cstruct then S c else U c
    | C_array _ -> assert false

  type block =
    | Str of slot * int64
    | Arr of c_object * int64 (* delayed layout of a C type *)
    | Garbled

  let pp_block fmt = function
    | Str(a,n) when n=1L -> pp_slot fmt a
    | Str(a,n) -> Format.fprintf fmt "%a[%Ld]" pp_slot a n
    | Arr(o,n) -> Format.fprintf fmt "{ctype %a}[%Ld]" Ctypes.pretty o n
    | Garbled -> Format.fprintf fmt "..."

  let add_slot a n w =
    assert (n >= 1L) ;
    match w with
    | Str(b,m) :: w when eq_slot a b -> Str(b,Int64.add m n)::w
    | _ -> Str(a,n) :: w

  let add_block p w =
    match p , w with
    | Str(a,n) , Str(b,m)::w when eq_slot a b -> Str(b,Int64.add n m)::w
    | Garbled , Garbled::_ -> w
    | _ -> p :: w

  type layout = block list

  let pp_layout fmt = function
    | [b] -> pp_block fmt b
    | bs ->
      begin
        Format.fprintf fmt "@[<hov 2>{" ;
        List.iter (fun b -> Format.fprintf fmt "@ %a" pp_block b) bs ;
        Format.fprintf fmt " }@]" ;
      end

  (* requires n > 1 *)
  let rec add_many cobj n w = (* returns [layout obj]*n @ [w] *)
    assert (n > 1L) ;
    match cobj, w with
    | C_array { arr_flat = Some a }, _ when a.arr_cell_nbr = 1L ->
      add_many (Ctypes.object_of a.arr_cell) n w
    | C_array _, Arr(o, m)::w when 0 = compare_ptr_conflated o cobj ->
      Arr(o, Int64.add m n)::w
    | C_array _, _ -> Arr(cobj, n)::w
    | _  -> add_slot (get_slot cobj) n w

  let rec rlayout w = function (* returns [layout obj] @ [w] *)
    | C_array { arr_flat = Some a } ->
      let cobj = Ctypes.object_of a.arr_cell in
      if a.arr_cell_nbr = 1L
      then rlayout w cobj
      else add_many cobj a.arr_cell_nbr w
    | C_array { arr_element = e } ->
      if Wp_parameters.ExternArrays.get () then
        add_many (Ctypes.object_of e) Int64.max_int w
      else
        add_block Garbled w
    | cobj -> add_slot (get_slot cobj) 1L w

  let layout (obj : c_object) : layout = rlayout [] obj

  let clayout (c: Cil_types.compinfo) : layout =
    match c.cfields with
    | None ->
      [Garbled]
    | Some fields ->
      let flayout w f = rlayout w (Ctypes.object_of f.ftype) in
      List.fold_left flayout [] (List.rev fields)

  type comparison = Srem of layout | Drem of layout | Equal | Mismatch

  let add_array o n w =
    assert (n > 0L) ;
    if n=1L then rlayout w o else Arr(o, n)::w

  let decr_slot a n w =
    assert (n >= 1L);
    if n=1L then w else Str(a, Int64.pred n)::w

  let rec equal u v =
    match compare ~dst:u ~src:v with
    | Equal -> true
    | _ -> false
  and compare_slot ~dst ~src =
    match dst, src with
    | A a1, A a2 -> if eq_atom a1 a2 then Equal else Mismatch
    | S c1, S c2 | U c1, U c2 when Compinfo.equal c1 c2 -> Equal
    | S c1, _    -> compare ~dst:(clayout c1) ~src:[Str(src,1L)]
    |    _, S c2 -> compare ~dst:[Str(dst,1L)] ~src:(clayout c2)
    | U c1, U c2 ->  (* for union, the layouts must be equal *)
      if equal (clayout c1) (clayout c2) then Equal else Mismatch
    | U _, A _ -> Mismatch
    | A _, U _ -> Mismatch
  and compare ~dst ~src =
    match dst , src with
    | [] , [] -> Equal     (* src = dst *)
    | [] , obj -> Srem obj (* src = dst @ obj *)
    | obj , [] -> Drem obj (* dst = src @ obj *)
    | p::w1 , q::w2 ->
      match p , q with
      | Garbled , _ | _ , Garbled -> Mismatch
      | Str(a,n) , Str(b,m) ->
        begin
          match compare_slot ~dst:a ~src:b with
          | Mismatch -> Mismatch
          | Drem a'->
            let w1 = a' @ decr_slot a n w1 in
            let w2 =      decr_slot b m w2 in
            compare ~dst:w1 ~src:w2
          | Srem b' ->
            let w1 =      decr_slot a n w1 in
            let w2 = b' @ decr_slot b m w2 in
            compare ~dst:w1 ~src:w2
          | Equal ->
            if n < m then
              let w2 = Str(a,Int64.sub m n)::w2 in
              compare ~dst:w1 ~src:w2
            else if n > m then
              let w1 = Str(a,Int64.sub n m)::w1 in
              compare ~dst:w1 ~src:w2
            else
              (* n = m *)
              compare ~dst:w1 ~src:w2
        end
      | Arr(u,n) , Arr(v,m) ->
        begin
          match compare ~dst:(layout u) ~src:(layout v) with
          | Mismatch -> Mismatch
          | Drem u' ->
            let w1 = u' @ add_array u (Int64.pred n) w1 in
            let w2 =      add_array v (Int64.pred m) w2 in
            compare ~dst:w1 ~src:w2
          | Srem v' ->
            let w1 =      add_array u (Int64.pred n) w1 in
            let w2 = v' @ add_array v (Int64.pred m) w2 in
            compare ~dst:w1 ~src:w2
          | Equal ->
            if n < m then
              let w2 = add_array v (Int64.sub m n) w2 in
              compare ~dst:w1 ~src:w2
            else if n > m then
              let w1 = add_array u (Int64.sub n m) w1 in
              compare ~dst:w1 ~src:w2
            else
              (* n = m *)
              compare ~dst:w1 ~src:w2
        end
      | Arr(u,n) , Str _ ->
        compare ~dst:((layout u) @ add_array u (Int64.pred n) w1) ~src
      | Str _ , Arr(v,n) ->
        compare ~dst ~src:((layout v) @ add_array v (Int64.pred n) w2)

  let rec repeated ~dst ~src =
    match dst , src with
    | [] , [] -> true (* src = dst *)
    | _ , [] -> false  (* empty source layout *)
    | [] , _ -> false  (* empty destination layout *)
    | [p] , [q] -> begin
        match p , q with
        | Garbled , _ | _ , Garbled -> false
        | Str(a,n) , Str(b,m) -> (* dst =?= repeated(src,n/m) *)
          begin
            match compare_slot ~dst:a ~src:b with
            | Mismatch -> false
            | Drem a' ->
              let w1 = a' @ decr_slot a n [] in
              let w2 =      decr_slot b m [] in
              let cmp = compare ~dst:w1 ~src:w2 in
              repeated_result ~src cmp
            | Srem _ ->
              false
            | Equal -> (* dst =?= repeated(src,n/m) *)
              n >= m && (Int64.rem n m = 0L)
          end
        | Arr(u,n) , Arr(v,m) ->
          begin
            match compare ~dst:(layout u) ~src:(layout v) with
            | Mismatch -> false
            | Drem u' ->
              let w1 = u' @ add_array u (Int64.pred  n) [] in
              let w2 = add_array v (Int64.pred m) [] in
              let cmp = compare ~dst:w1 ~src:w2 in
              repeated_result ~src cmp
            | Srem _ ->
              false
            | Equal -> (* dst =?= repeated(src,n/m) *)
              n >= m && (Int64.rem n m = 0L)
          end
        | _ , _ -> repeated_compare ~dst ~src
      end
    | _ , _ -> repeated_compare ~dst ~src
  and repeated_compare ~dst ~src = repeated_result ~src (compare ~dst ~src)
  and repeated_result ~src = function
    | Equal -> true
    | Mismatch | Srem _ -> false
    | Drem dst -> repeated ~dst ~src

  let ptee_chunk_of_typ t =
    match Ast_types.C.unroll_node t with
    | TVoid -> None
    | TInt ik | TEnum { ekind = ik } -> Some (Chunk.to_rocq_chunk (M_int (Ctypes.c_int ik)))
    | TFloat fk -> Some (Chunk.to_rocq_chunk (m_float (Ctypes.c_float fk)))
    | TPtr _ | TArray _ -> Some Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.CM_Ptr
    | _ -> None

  let typed_fields_of_obj obj =
    let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
    let ptr_sz = Z.of_int (try max 1 (Ctypes.i_bits (Ctypes.c_ptr ()) / 8) with _ -> 8) in
    let rec collect base_off = function
      | C_int i ->
        let sz = Z.of_int (max 1 (Ctypes.i_bits i / 8)) in
        Some (sz, [ { W.tf_layout = { W.fl_byte_off = base_off; W.fl_size = sz;
                                      W.fl_chunk = Chunk.to_rocq_chunk (M_int i) };
                      W.tf_ptee = None } ])
      | C_float fk ->
        let sz = Z.of_int (match fk with Float32 -> 4 | Float64 -> 8) in
        Some (sz, [ { W.tf_layout = { W.fl_byte_off = base_off; W.fl_size = sz;
                                      W.fl_chunk = Chunk.to_rocq_chunk (m_float fk) };
                      W.tf_ptee = None } ])
      | C_pointer t ->
        Some (ptr_sz, [ { W.tf_layout = { W.fl_byte_off = base_off; W.fl_size = ptr_sz;
                                          W.fl_chunk = W.CM_Ptr };
                          W.tf_ptee = ptee_chunk_of_typ t } ])
      | C_comp ({ cstruct = true; cfields = Some fields } as c) ->
        begin try
          let ctyp = Cil_const.mk_tcomp c in
          let total_sz = Z.of_int (Cil.bytesSizeOf ctyp) in
          let rec loop acc = function
            | [] -> Some (total_sz, List.rev acc)
            | f :: rest ->
              if f.fbitfield <> None then None
              else
                let bits_off, _ = Cil.bitsOffset ctyp (Field (f, NoOffset)) in
                if bits_off mod 8 <> 0 then None
                else
                  let f_off = Z.add base_off (Z.of_int (bits_off / 8)) in
                  match collect f_off (Ctypes.object_of f.ftype) with
                  | None -> None
                  | Some (_, fs) -> loop (List.rev_append fs acc) rest
          in
          loop [] fields
        with Cil.SizeOfError _ | Invalid_argument _ -> None
        end
      | C_array { arr_flat = Some a } when a.arr_cell_nbr > 0L && a.arr_cell_nbr <= 64L ->
        let n = Int64.to_int a.arr_cell_nbr in
        let elt = Ctypes.object_of a.arr_cell in
        begin match collect base_off elt with
        | None -> None
        | Some (esize, _) ->
          let rec loop i acc =
            if i >= n then Some (Z.mul esize (Z.of_int n), List.rev acc)
            else
              let off = Z.add base_off (Z.mul esize (Z.of_int i)) in
              match collect off elt with
              | None -> None
              | Some (_, fs) -> loop (i + 1) (List.rev_append fs acc)
          in
          loop 0 []
        end
      | _ -> None
    in
    collect Z.zero obj

  let rec take_n n xs =
    if n <= 0 then []
    else match xs with [] -> [] | x :: tl -> x :: take_n (n - 1) tl

  (* Verified drop-in (WpQed_core, issue #177): enforce byte offsets, tail
     padding, and pointer-to-pointer pointee compatibility via
     Wp_qed_core_rocq.api_layout_fits_typed. *)
  let check_typed_field_layouts (dsz, dfs) (ssz, sfs) =
    let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
    let ld = List.length dfs and ls = List.length sfs in
    if ld = ls then W.api_layout_fits_typed dsz ssz dfs sfs
    else if ld < ls then
      Z.leq dsz ssz && W.api_layout_fits_typed dsz dsz dfs (take_n ld sfs)
    else if ls > 0 && Z.gt ssz Z.zero && Z.equal (Z.rem dsz ssz) Z.zero then
      W.api_layout_fits_typed ssz ssz (take_n ls dfs) sfs
    else
      W.api_layout_fits_typed dsz ssz dfs sfs

  let rec fits ~dst ~src =
    match dst , src with
    | C_int i1 , C_int i2 -> i1 = i2
    | C_float f1 , C_float f2 -> f1 = f2
    | C_comp c , C_comp d when Compinfo.equal c d -> true
    | C_pointer t1 , C_pointer t2 ->
      let check_ptee =
        match typed_fields_of_obj dst, typed_fields_of_obj src with
        | Some dl, Some sl -> check_typed_field_layouts dl sl
        | _ -> false
      in
      if not check_ptee then false
      else begin
        match Ast_types.C.unroll_node t1, Ast_types.C.unroll_node t2 with
        | TPtr _, TPtr _ -> fits ~dst:(Ctypes.object_of t1) ~src:(Ctypes.object_of t2)
        | TComp _, TComp _ -> fits ~dst:(Ctypes.object_of t1) ~src:(Ctypes.object_of t2)
        | _ -> true
      end
    | _ ->
      let src_l = layout src in
      let raw_ok =
        match compare ~dst:(layout dst) ~src:src_l with
        | Equal | Srem _ -> true
        | Mismatch -> false
        | Drem dst_l -> repeated ~dst:dst_l ~src:src_l
      in
      if not raw_ok then false
      else begin
        match typed_fields_of_obj dst, typed_fields_of_obj src with
        | Some dl, Some sl -> check_typed_field_layouts dl sl
        | _ -> raw_ok
      end

  let rec pretty fmt = function
    | C_pointer ty -> Format.fprintf fmt "%a*" pretty (Ctypes.object_of ty)
    | obj -> pp_layout fmt (layout obj)

end


let pp_mismatch fmt s =
  if Context.get pointer <> NoCast && Wp_parameters.has_dkey dkey_layout then
    Format.fprintf fmt
      "Cast with incompatible pointers types@\n\
       @[@[Source: %a*@]@ @[(layout: %a)@]@]@\n\
       @[@[Target: %a*@]@ @[(layout: %a)@]@]"
      Ctypes.pretty s.pre Layout.pretty s.pre
      Ctypes.pretty s.post Layout.pretty s.post
  else
    Format.fprintf fmt
      "@[<hov 3>Cast with incompatible pointers types\
       @ (source: %a*)@ (target: %a*)@]"
      Ctypes.pretty s.pre Ctypes.pretty s.post

(* Verified drop-in (WpQed_core, issue #178): reject cross-chunk casts
   under Typed+cast when Wp_qed_core_rocq.api_typed_cast_sound returns
   false, preventing unsound split-heap type punning. *)
let typed_cast_chunks_sound c1 c2 =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_typed_cast_sound
    (Chunk.to_rocq_chunk c1)
    (Chunk.to_rocq_chunk c2)

let cast s l =
  if l == !@null then l else
    begin
      match Context.get pointer with
      | NoCast -> Warning.error ~source:"Typed Model" "%a" pp_mismatch s
      | Fits ->
        if Layout.fits ~dst:s.post ~src:s.pre then l else
          Warning.error ~source:"Typed Model" "%a" pp_mismatch s
      | Unsafe ->
        let chunk_sound =
          match s.pre, s.post with
          | C_int i1, C_int i2 ->
            typed_cast_chunks_sound (M_int i1) (M_int i2)
          | C_float f1, C_float f2 ->
            typed_cast_chunks_sound (m_float f1) (m_float f2)
          | C_int i1, C_float f2 ->
            typed_cast_chunks_sound (M_int i1) (m_float f2)
          | C_float f1, C_int i2 ->
            typed_cast_chunks_sound (m_float f1) (M_int i2)
          | _ -> Layout.fits ~dst:s.post ~src:s.pre
        in
        if chunk_sound && Layout.fits ~dst:s.post ~src:s.pre then l
        else Warning.error ~source:"Typed Model" "%a" pp_mismatch s
    end

let loc_of_int _ v = MemAddr.addr_of_int v
let int_of_loc iota l = Cint.of_integer iota @@ MemAddr.int_of_addr l

(* -------------------------------------------------------------------------- *)
(* --- Chunk element type                                                 --- *)
(* -------------------------------------------------------------------------- *)

module ChunkContent = WpContext.Generator(Chunk)
    (struct
      let name = "MemTyped.ChunkContent"
      type key = Chunk.t
      type data = lfun

      let int_kind = function
        | M_int k -> k
        | _ -> failwith "MemTyped asked constraint for non int type"

      let generate c =
        let k = int_kind c in
        let t = Chunk.tau_of_chunk c in
        let p = Lang.freshvar ~basename:"m" t in
        let m = F.e_var p in
        let coloring = true in
        let d_lfun =
          Lang.generated_p ~coloring
            ~params:[t]
            "is_%a_chunk" Ctypes.pp_int k in
        let l = Lang.freshvar ~basename:"l" (Lang.t_addr()) in
        let is_int = Cint.range k in
        let def = F.p_forall [l] (is_int (F.e_get m (F.e_var l))) in
        Definitions.define_symbol {
          d_lfun ; d_types = 0 ;
          d_params = [p] ;
          d_definition = Predicate(Def, def) ;
          d_cluster = cluster ~id:"Chunk" ~title:"Chunk type constraint" () ;
        } ;
        d_lfun

      let compile = Lang.local generate
    end)

let is_well_formed sigma =
  let pool = ref [] in
  let have p = pool := p :: !pool in
  Sigma.iter (fun c m ->
      match Sigma.ckind c with
      | State.Mu (M_int _ as chunk) ->
        have @@ F.p_call (ChunkContent.get chunk) [F.e_var m]
      | _ -> ()
    ) sigma ;
  F.p_conj !pool

(* -------------------------------------------------------------------------- *)
(* --- Loader                                                             --- *)
(* -------------------------------------------------------------------------- *)

module LOADER =
struct
  let name = "MemTyped.LOADER"
  type loc = F.term
  let pretty = F.pp_term
  let field = field
  let shift = shift
  let sizeof = length_of_object
  let init_footprint = init_footprint
  let value_footprint = value_footprint
  let to_region_pointer l = 0,l
  let of_region_pointer _ _ l = l

  let last sigma obj l =
    let n = length_of_object obj in
    F.e_sub (F.e_div (allocated sigma l) n) F.e_one

  let load_int sigma i l = F.e_get (State.value sigma (M_int i)) l
  let load_float sigma f l = F.e_get (State.value sigma (m_float f)) l
  let load_pointer sigma _t l = F.e_get (State.value sigma M_pointer) l
  let load_init_atom sigma _ l = F.e_get (State.value sigma T_init) l

  let fresh _l =
    let t = !@MemAddr.t_addr in
    let x = Lang.freshvar ~basename:"p" t in
    [x] , F.e_var x
  let separated p n p' n' = F.p_call !@MemAddr.p_separated [p;n;p';n']

  let eqmem _chunk m0 m1 l n = F.p_call !@MemMemory.f_eqmem [m0;m1;l;n]
  let memcpy _chunk m l m0 l0 n = F.e_fun !@MemMemory.f_memcpy [m;l;m0;l0;n]

  let updated sigma c l v = State.chunk c , F.e_set (State.value sigma c) l v

  let store_int sigma i l v = updated sigma (M_int i) l v
  let store_float sigma f l v = updated sigma (m_float f) l v
  let store_pointer sigma _ty l v = updated sigma M_pointer l v
  let store_init_atom sigma _obj l v = updated sigma T_init l v

end

include MemLoader.Make(LOADER)

(* -------------------------------------------------------------------------- *)
(* --- Loc Comparison                                                     --- *)
(* -------------------------------------------------------------------------- *)

let loc_compare f_cmp i_cmp p q =
  match F.is_equal (MemAddr.base p) (MemAddr.base q) with
  | L.Yes -> i_cmp (MemAddr.offset p) (MemAddr.offset q)
  | L.Maybe | L.No -> f_cmp p q

let is_null p = F.p_equal !@null p
let loc_eq = F.p_equal
let loc_neq = F.p_neq
let loc_lt = loc_compare MemAddr.addr_lt F.p_lt
let loc_leq = loc_compare MemAddr.addr_le F.p_leq
let loc_diff obj p q =
  let delta = F.e_sub (MemAddr.offset p) (MemAddr.offset q) in
  let size = length_of_object obj in
  F.e_div delta size

(* -------------------------------------------------------------------------- *)
(* --- Validity                                                           --- *)
(* -------------------------------------------------------------------------- *)

let s_valid sigma acs p n =
  let valid = match acs with
    | RW -> MemAddr.valid_rw
    | RD -> MemAddr.valid_rd
    | OBJ -> (fun m p _ -> MemAddr.valid_obj m p)
  in
  valid (State.value sigma T_alloc) p n

let s_invalid sigma p n =
  MemAddr.invalid (State.value sigma T_alloc) p n

let segment phi = function
  | Rloc(obj,l) ->
    phi l (length_of_object obj)
  | Rrange(l,obj,Some a,Some b) ->
    let l = shift l obj a in
    let n = F.e_mul (length_of_object obj) (F.e_range a b) in
    phi l n
  | Rrange(l,_,a,b) ->
    Wp_parameters.abort ~current:true
      "Invalid infinite range @[<hov 2>%a+@,(%a@,..%a)@]"
      F.pp_term l Vset.pp_bound a Vset.pp_bound b

(* Verified drop-in (WpQed_core, issue #175): check empty ranges for
   \object_pointer(l + (a..b)) via Wp_qed_core_rocq.api_valid_obj. *)
let valid_obj_empty_range zn =
  let module W = Frama_c_verified_non_eva_cores.Wp_qed_core_rocq in
  W.api_valid_obj Z.zero { W.a_base = Z.one; W.a_offset = Z.zero } zn

let valid sigma acs = function
  | Rrange(l,obj,Some a,Some b) when acs = OBJ ->
    let alloc = State.value sigma T_alloc in
    let n_opt =
      match F.repr a, F.repr b, F.repr (length_of_object obj) with
      | Qed.Logic.Kint za, Qed.Logic.Kint zb, Qed.Logic.Kint zs ->
        Some (Z.mul zs (Z.succ (Z.sub zb za)))
      | _ -> None
    in
    begin match n_opt with
    | Some zn when Z.leq zn Z.zero ->
      if valid_obj_empty_range zn
      then F.p_true else F.p_false
    | _ ->
      F.p_imply (F.p_leq a b)
        (F.p_and
           (MemAddr.valid_obj alloc (shift l obj a))
           (MemAddr.valid_obj alloc (shift l obj b)))
    end
  | seg -> segment (s_valid sigma acs) seg
let invalid sigma = segment (s_invalid sigma)

let comparable sigma l1 l2 =
  MemAddr.comparable (State.value sigma T_alloc) l1 l2

let dangling sigma = function
  | Rloc(_, l) | Rrange (l, _, _, _) ->
    F.p_and
      (F.p_not @@ is_null l)
      (F.p_equal (allocated sigma l) F.e_zero)

let frame sigma =
  let wellformed_frame phi chunk =
    if State.mem sigma chunk
    then [ phi (State.value sigma chunk) ]
    else []
  in
  wellformed_frame MemAddr.linked T_alloc @
  wellformed_frame MemMemory.scinit T_init @
  wellformed_frame MemMemory.sconst (M_int (Ctypes.c_char ())) @
  wellformed_frame MemMemory.framed M_pointer

let alloc sigma xs =
  if xs = [] then sigma else Sigma.havoc_chunk sigma (State.chunk T_alloc)

let scope seq scope xs =
  if xs = [] then [] else
    let alloc =
      List.fold_left
        (fun m x ->
           let size = match scope with
             | Memory.Leave -> F.e_zero
             | Memory.Enter -> length_of_typ x.vtype
           in F.e_set m (BASE.get x) size)
        (State.value seq.pre T_alloc) xs in
    [ F.p_equal (State.value seq.post T_alloc) alloc ]

let global _sigma p = F.p_leq MemAddr.(region @@ base p) F.e_zero

(* -------------------------------------------------------------------------- *)
(* --- Segments                                                           --- *)
(* -------------------------------------------------------------------------- *)

let included =
  let addrof l = l in
  let sizeof = length_of_object in
  MemAddr.included ~shift ~addrof ~sizeof

let separated =
  let addrof l = l in
  let sizeof = length_of_object in
  MemAddr.separated ~shift ~addrof ~sizeof

(* -------------------------------------------------------------------------- *)
(* --- State Model                                                        --- *)
(* -------------------------------------------------------------------------- *)

let rec lookup_a e =
  match F.repr e with
  | L.Fun( f , [e] ) when MemAddr.is_f_global f -> lookup_a e
  | L.Fun( f , es ) -> lookup_f f es
  | _ -> raise Not_found

and lookup_f f es =
  try match RegisterShift.find f , es with
    | RS_Field(fd,_) , [e] -> Mstate.field (lookup_lv e) fd
    | RS_Index _ , [e;k] -> Mstate.index (lookup_lv e) k
    | _ -> raise Not_found
  with Not_found when es = [] ->
    Memory.(Mvar (RegisterBASE.find f),[])

and lookup_lv e = try lookup_a e with Not_found -> Memory.(Mmem e,[])

let lookup s e =
  match F.repr e with
  | L.Fun( f , es ) -> Memory.Maddr (lookup_f f es)
  | L.Aget( m , k ) ->
    begin
      match Sigma.ckind @@ F.Tmap.find m s with
      | State.Mu T_alloc -> raise Not_found
      | State.Mu T_init -> Memory.Minit (lookup_lv k)
      | State.Mu _ -> Memory.Mlval (lookup_lv k)
      | _ -> raise Not_found
    end
  | _ -> raise Not_found

let heap domain state =
  F.Tmap.fold (fun m c w ->
      if F.Vars.intersect (F.vars m) domain
      then Heap.Map.add c m w else w
    ) state Heap.Map.empty

let rec diff v1 v2 =
  if v1 == v2 then Bag.empty else
    match F.repr v2 with
    | L.Aset( m , k , v ) ->
      let lv = lookup_lv k in
      let upd = Mstore( lv , v ) in
      Bag.append (diff v1 m) upd
    | _ ->
      Bag.empty

let updates seq domain =
  let pool = ref Bag.empty in
  let pre = heap domain seq.pre in
  let post = heap domain seq.post in
  Heap.Map.iter2
    (fun chunk v1 v2 ->
       match Sigma.ckind chunk with
       | State.Mu mc ->
         begin
           if mc <> T_alloc then
             match v1 , v2 with
             | Some v1 , Some v2 -> pool := Bag.concat (diff v1 v2) !pool
             | _ -> ()
         end
       | _ -> ())
    pre post ;
  !pool

(* -------------------------------------------------------------------------- *)
