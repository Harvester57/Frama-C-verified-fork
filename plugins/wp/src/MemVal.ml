(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Value Separation Analysis' Based Memory Model                      --- *)
(* -------------------------------------------------------------------------- *)

open Cil_types
open Cil_datatype
open Ctypes
open Lang
open Lang.E
open Sigma
open Memory
open Definitions

module Logic = Qed.Logic

module type State =
sig
  type t

  val bottom : t
  val join : t -> t -> t

  val of_kinstr : Cil_types.kinstr -> t
  val of_stmt : Cil_types.stmt -> t
  val of_kf : Cil_types.kernel_function -> t

  val pretty : Format.formatter -> t -> unit
end

module type Value =
sig
  val configure : unit -> WpContext.rollback
  val datatype : string

  module State : State

  type t
  type state = State.t

  val null : t
  val cvar : varinfo -> t

  val field : t -> Cil_types.fieldinfo -> t
  val shift : t -> Ctypes.c_object -> F.term -> t
  val base_addr : t -> t

  val load : state -> t -> Ctypes.c_object -> t

  val domain : t -> Base.t list
  val offset : t -> (F.term -> F.pred)

  val pretty : Format.formatter -> t -> unit
end

module type Base =
sig
end

let dkey = Wp_parameters.register_category "memval" (* Debugging key *)
let dkey_val = Wp_parameters.register_category "memval:val"

let debug fmt = Wp_parameters.debug ~dkey fmt
let debug_val = Wp_parameters.debug ~dkey:dkey_val

(* -------------------------------------------------------------------------- *)
(* ---  Cmath Wrapper                                                     --- *)
(* -------------------------------------------------------------------------- *)
let a_iabs i = F.e_fun ~result:Logic.Int !@Cmath.f_iabs [i]    (* x -> |x| *)

(* -------------------------------------------------------------------------- *)
(* ---  MemValue Types                                                     --- *)
(* -------------------------------------------------------------------------- *)
(* Model utilities *)
let t_words = Logic.Array (Logic.Int, Logic.Int) (* TODO: A way to abstract this ? *)

(* -------------------------------------------------------------------------- *)
(* ---  Utilities                                                         --- *)
(* -------------------------------------------------------------------------- *)

(* Value utilities *)
module Base =
struct
  include Base

  let bitsize_from_validity = function
    | Invalid -> Z.zero
    | Empty -> Z.zero
    | Known (_, m)
    | Unknown (_, _, m) -> Z.succ m
    | Variable { max_allocable } -> Z.succ max_allocable

  let size_from_validity b = Z.(ediv (bitsize_from_validity b) (of_int 8))
end


(* -------------------------------------------------------------------------- *)
(* ---  Memory Model                                                      --- *)
(* -------------------------------------------------------------------------- *)
module Make(V : Value) =
struct
  (* -------------------------------------------------------------------------- *)
  (* ---  Model Parameters                                                  --- *)
  (* -------------------------------------------------------------------------- *)
  let datatype = "MemVal." ^ V.datatype
  let configure () =
    let rollback = V.configure () in
    let t_addr = !@MemAddr.t_addr in
    let orig_pointer = Context.push Lang.pointer t_addr in
    let rollback () =
      rollback ();
      Context.pop Lang.pointer orig_pointer;
    in
    rollback

  module StateRef =
  struct
    let model : V.State.t Context.value = Context.create "Memval.model"
    let get () = Context.get model
    let update () =
      try
        (match WpContext.get_scope () with
         | WpContext.Global -> assert false
         | WpContext.Kf kf -> Context.set model (V.State.of_kf kf))
      with | Invalid_argument _ -> Context.set model (V.State.of_kinstr Kglobal)
           | Kernel_function.No_Definition -> assert false
  end
  (* -------------------------------------------------------------------------- *)
  (* ---  Chunk                                                             --- *)
  (* -------------------------------------------------------------------------- *)

  module Chunk =
  struct
    type t = Base.t
    let self = "MemVal.Chunk"
    let hash = Base.hash
    let equal = Base.equal
    let compare = Base.compare
    let pretty = Base.pretty
    let tau_of_chunk _base = t_words
    let basename_of_chunk = function
      | Base.Var (vi, _) -> Format.sprintf "MVar_%s" (LogicUsage.basename vi)
      | Base.CLogic_Var (_, _, _) -> assert false (* not supposed to append. *)
      | Base.Null -> "MNull"
      | Base.Absolute { id } -> Format.sprintf "MAbsolute_%d" id
      | Base.Allocated (vi, _dealloc, _) ->
        Format.sprintf "MAlloc_%s" (LogicUsage.basename vi)

    let is_init _ = false
    let is_primary = function Base.Var _ -> true | _ -> false

    let is_framed b =
      try
        (match WpContext.get_scope () with
         | WpContext.Global -> assert false
         | WpContext.Kf kf -> Base.is_formal_or_local b (Kernel_function.get_definition kf))
      with Invalid_argument _ | Kernel_function.No_Definition ->
        assert false (* by context. *)

  end

  let cluster () = Definitions.cluster ~id:"MemVal"  ()

  module State = Sigma.Make(Chunk)

  type loc = {
    loc_v : V.t;
    loc_t : F.term (* of type addr *)
  }

  type segment = loc rloc

  let lookup _ _ = raise Not_found
  let updates _ _ = Bag.empty

  let pretty fmt l =
    Format.fprintf fmt "([@ t:%a,@ v:%a @])"
      F.pp_term l.loc_t
      V.pretty l.loc_v

  let vars _l = F.Vars.empty
  let occurs _x _l = false

  (* -------------------------------------------------------------------------- *)
  (* ---  Constructors                                                      --- *)
  (* -------------------------------------------------------------------------- *)
  let null =
    Lang.extern_map (fun loc_t -> { loc_v = V.null ; loc_t }) MemAddr.null

  let cvar x = {
    loc_v = V.cvar x;
    loc_t = MemAddr.mk_addr (F.e_int Base.(id @@ of_varinfo x)) F.e_zero;
  }

  (* -------------------------------------------------------------------------- *)
  (* --- Generated Axiomatization                                           --- *)
  (* -------------------------------------------------------------------------- *)

  module Obj =
  struct
    include C_object

    let compare a b =
      if a==b then 0 else
        match a, b with
        | C_pointer _, C_pointer _ -> 0
        | _ -> compare a b
  end

  module Access = WpContext.Generator(Obj)
      (struct
        let name = "MemVal.Access"
        type key = c_object
        type data = lfun * lfun

        let read suffix t_mem t_data  =
          let result = t_data in
          let lfun = Lang.generated_f
              ~result ~params:[t_mem;Int]
              "read_%s" suffix in
          let xw = Lang.freshvar ~basename:"w" t_mem in
          let xo = Lang.freshvar ~basename:"o" Int in
          let dfun = Definitions.Logic result in
          let cluster = cluster () in
          Definitions.define_symbol {
            d_lfun = lfun; d_types = 0;
            d_params = [xw; xo];
            d_definition = dfun;
            d_cluster = cluster;
          };
          lfun

        let write suffix t_mem t_data =
          let result = t_mem in
          let lfun = Lang.generated_f
              ~result ~params:[t_mem;Int;t_data]
              "write_%s" suffix in
          let xw = Lang.freshvar ~basename:"w" t_mem in
          let xo = Lang.freshvar ~basename:"o" Int in
          let xv = Lang.freshvar ~basename:"v" t_data in
          let dfun = Definitions.Logic result in
          let cluster = cluster () in
          Definitions.define_symbol {
            d_lfun = lfun; d_types = 0;
            d_params = [xw; xo; xv];
            d_definition = dfun;
            d_cluster = cluster;
          };
          lfun

        let axiomatize ~obj:_ suffix t_mem t_data f_rd f_wr =
          let name = "axiom_" ^ suffix in
          let xw = Lang.freshvar ~basename:"w" t_mem in
          let w = F.e_var xw in
          let xo = Lang.freshvar ~basename:"o" Logic.Int in
          let o = F.e_var xo in
          let xv = Lang.freshvar ~basename:"v" t_data in
          let v = F.e_var xv in
          let p_write = F.e_fun f_wr [w; o; v] ~result:t_mem in
          let p_read = F.e_fun f_rd [p_write; o] ~result:t_data in
          let lemma = F.p_equal p_read v in
          let cluster = cluster () in
          (* if not (Wp_parameters.debug_atleast 1) then begin
           *   F.set_builtin_2 f_rd (phi_read ~obj ~read:f_rd ~write:f_wr)
           * end; *)
          Definitions.define_lemma {
            l_kind = Cil_types.Admit;
            l_name = name;
            l_triggers = [];
            l_forall = [xw; xo; xv];
            l_lemma = lemma;
            l_cluster = cluster;
          }

        let axiomatize2 ~obj suffix t_mem t_data f_rd f_wr =
          let name = "axiom_" ^ suffix ^ "_2" in
          let xw = Lang.freshvar ~basename:"w" t_mem in
          let w = F.e_var xw in
          let xwo = Lang.freshvar ~basename:"xwo" Logic.Int in
          let wo = F.e_var xwo in
          let xro = Lang.freshvar ~basename:"xro" Logic.Int in
          let ro = F.e_var xro in
          let xv = Lang.freshvar ~basename:"v" t_data in
          let v = F.e_var xv in
          let p_write = F.e_fun f_wr [w; wo; v] ~result:t_mem in
          let p_read = F.e_fun f_rd [p_write; ro] ~result:t_data in
          let sizeof = (F.e_int (Ctypes.sizeof_object obj)) in
          let offset = a_iabs (F.e_sub ro wo) in
          let lemma =
            F.p_imply
              (F.p_leq sizeof offset)
              (F.p_equal p_read (F.e_fun f_rd [w; ro] ~result:t_data))
          in
          let cluster = cluster () in
          Definitions.define_lemma {
            l_kind = Cil_types.Admit;
            l_name = name;
            l_triggers = [];
            l_forall = [xw; xwo; xro; xv];
            l_lemma = lemma;
            l_cluster = cluster;
          }

        let generate obj =
          let suffix = Ctypes.basename obj in
          let t_mem = t_words in
          let t_data = Lang.tau_of_object obj in
          let d_read = read suffix t_mem t_data in
          let d_write = write suffix t_mem t_data in
          axiomatize ~obj suffix t_mem t_data d_read d_write;
          axiomatize2 ~obj suffix t_mem t_data d_read d_write;
          d_read, d_write

        let compile = Lang.local generate
      end)

  let read obj ~mem ~offset =
    F.e_fun (fst (Access.get obj)) [mem; offset] ~result:(Lang.tau_of_object obj)
  let write obj ~mem ~offset ~value =
    F.e_fun (snd (Access.get obj)) [mem; offset; value] ~result:t_words

  let fold_ite f l =
    let rec aux = function
      | [] -> assert false
      | [x] -> f x
      | x :: xs ->
        F.e_if
          (F.e_eq (MemAddr.base l.loc_t) (F.e_int (Base.id x)))
          (f x)
          (aux xs)
    in
    aux (V.domain l.loc_v)

  let fold_ite_pred f l =
    let rec aux = function
      | [] -> assert false
      | [x] -> f x
      | x :: xs ->
        F.p_if
          (F.p_equal (MemAddr.base l.loc_t) (F.e_int (Base.id x)))
          (f x)
          (aux xs)
    in
    aux (V.domain l.loc_v)

  (* -------------------------------------------------------------------------- *)
  (* ---  Logic to Location (and resp.)                                     --- *)
  (* -------------------------------------------------------------------------- *)
  let pointer_loc _ = Warning.error ~source:"MemVal" "Cannot build top from EVA"

  let pointer_val l = l.loc_t


  (* -------------------------------------------------------------------------- *)
  (* ---  Lifting                                                           --- *)
  (* -------------------------------------------------------------------------- *)
  let field l fd =
    let offs = Z.of_int (Ctypes.field_offset fd) in
    {
      loc_v = V.field l.loc_v fd;
      loc_t = MemAddr.shift l.loc_t (F.e_bigint offs);
    }

  let shift l obj k =
    let size = Z.of_int (Ctypes.sizeof_object obj) in
    let offs = F.e_times size k in
    {
      loc_v = V.shift l.loc_v obj k;
      loc_t = MemAddr.shift l.loc_t offs;
    }

  let base_addr l =
    {
      loc_v = V.base_addr l.loc_v;
      loc_t = MemAddr.mk_addr (MemAddr.base l.loc_t) F.e_zero;
    }

  let block_length _s _obj l =
    let size_from_base base =
      F.e_bigint Base.(size_from_validity (validity base))
    in
    fold_ite size_from_base l

  (* -------------------------------------------------------------------------- *)
  (* ---  Casting                                                           --- *)
  (* -------------------------------------------------------------------------- *)
  let cast _ l = l

  let loc_of_int _ v =
    if F.is_zero v then !@null
    else
      (*TODO: Reinterpret integer with Value *)
      Warning.error ~source:"MemVal Model"
        "Forbidden cast of int to pointer"

  let int_of_loc _ l = pointer_val l

  let domain _ l =
    let d = V.domain l.loc_v in
    assert (d <> []);
    List.fold_left
      (fun acc b -> Domain.add (State.chunk b) acc)
      Domain.empty d

  (* -------------------------------------------------------------------------- *)
  (* ---  Memory Load                                                       --- *)
  (* -------------------------------------------------------------------------- *)
  let load_value sigma obj l =
    let load_base base =
      let mem = State.value sigma base in
      let offset = MemAddr.offset l.loc_t in
      read obj ~mem ~offset
    in
    let t = fold_ite load_base l in
    begin if Wp_parameters.has_dkey dkey_val then
        let v = V.load (StateRef.get ()) l.loc_v obj in
        debug_val "load: %a -> %a" V.pretty l.loc_v V.pretty v
    end;
    Val t

  let load_loc ~assume sigma obj l =
    let load_base v' base =
      let mem = State.value sigma base in
      let offset = MemAddr.offset l.loc_t in
      let rd = read obj ~mem ~offset in
      if assume then begin
        let pred = V.offset v' (MemAddr.offset rd) in
        Lang.assume pred (* Yet another mutable. *)
      end;
      rd
    in
    let v' = V.load (StateRef.get ()) l.loc_v obj in
    let t = fold_ite (load_base v') l in
    Loc {
      loc_v = V.load (StateRef.get ()) l.loc_v obj;
      loc_t = t;
    }

  let load sigma obj l =
    StateRef.update ();
    begin match obj with
      | C_int _ | C_float _ -> load_value sigma obj l
      | C_pointer _ -> load_loc ~assume:true sigma obj l
      | _ -> load_loc ~assume:false sigma obj l
    end

  let load_init _sigma obj _loc =
    F.e_var @@ Lang.freshvar ~basename:"i" @@ Lang.init_of_object obj

  (* -------------------------------------------------------------------------- *)
  (* ---  Memory Store                                                      --- *)
  (* -------------------------------------------------------------------------- *)
  let stored seq obj l v =
    let mk_write cond base =
      let wpre = State.value seq.pre base in
      let wpost = State.value seq.post base in
      let write = write obj ~mem:wpre ~offset:(MemAddr.offset l.loc_t) ~value:v in
      F.p_equal wpost (F.e_if cond write wpre)
    in
    let rec store acc = function
      | [] -> assert false
      | [c] ->
        let cond = F.e_and ((List.map (F.e_neq (MemAddr.base l.loc_t))) acc) in
        [ Assert (mk_write cond c) ]
      | c :: cs ->
        let bid = (F.e_int (Base.id c)) in
        let cond = F.e_eq (MemAddr.base l.loc_t) bid in
        [ Assert (mk_write cond c) ]
        @ store (bid :: acc) cs
    in
    store [ ] (V.domain l.loc_v)

  let stored_init _seq _obj _loc _t = []

  let copied seq obj ll lr =
    let v = match load seq.pre obj lr with
      | Memory.Val v -> v
      | Memory.Loc l -> l.loc_t
    in
    stored seq obj ll v

  let copied_init _seq _obj _ll _lr = []

  let assigned _s _obj _sloc = [ Assert F.p_true ]


  (* -------------------------------------------------------------------------- *)
  (* ---  Pointer Comparison                                                --- *)
  (* -------------------------------------------------------------------------- *)
  let is_null l = F.p_equal l.loc_t !@MemAddr.null

  let loc_delta l1 l2 =
    match F.is_equal (MemAddr.base l1.loc_t) (MemAddr.base l2.loc_t) with
    | Logic.Yes -> F.e_sub (MemAddr.offset l1.loc_t) (MemAddr.offset l2.loc_t)
    | Logic.Maybe | Logic.No ->
      Warning.error "Can only compare pointers with same base."

  let base_eq l1 l2 = F.p_equal (MemAddr.base l1.loc_t) (MemAddr.base l2.loc_t)
  let offset_cmp cmpop l1 l2 = cmpop (MemAddr.offset l1.loc_t) (MemAddr.offset l2.loc_t)

  let loc_diff _obj l1 l2 = loc_delta l1 l2
  let loc_eq l1 l2 = F.p_and (base_eq l1 l2) (offset_cmp F.p_equal l1 l2)
  let loc_lt l1 l2 = F.p_lt (loc_delta l1 l2) F.e_zero
  let loc_leq l1 l2 = F.p_leq (loc_delta l1 l2) F.e_zero
  let loc_neq l1 l2 = F.p_neq (loc_delta l1 l2) F.e_zero

  (* -------------------------------------------------------------------------- *)
  (* --- Segments                                                           --- *)
  (* -------------------------------------------------------------------------- *)

  type range =
    | LOC of loc * F.term (*size*)
    | RANGE of loc * Vset.set (* offset range access from *loc* *)

  let range_of_rloc = function
    | Rloc (obj, l) ->
      LOC (l, F.e_int (Ctypes.sizeof_object obj))
    | Rrange (l, obj, Some a, Some b) ->
      let la = shift l obj a in
      let n = F.e_fact (Ctypes.sizeof_object obj) (F.e_range a b) in
      LOC (la, n)
    | Rrange (l, obj, a_opt, b_opt) ->
      let f = F.e_fact (Ctypes.sizeof_object obj) in
      RANGE (l, Vset.range (Option.map f a_opt) (Option.map f b_opt))

  (* -------------------------------------------------------------------------- *)
  (* ---  Validity                                                          --- *)
  (* -------------------------------------------------------------------------- *)
  (** [vset_from_validity base] returns the logical set of all valid bytes of
      [base]. **)
  (* Verified drop-in (WpRegionWhy3_core, issue #289d): map Base.validity
     through Wp_region_why3_core_rocq.vset_of_validity_fixed so Base.Invalid
     yields Vset.empty instead of Vset.singleton 0. *)
  let vset_of_rocq_vset =
    let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
    function
    | WR.VEmpty -> Vset.empty
    | WR.VSingle z -> Vset.singleton (F.e_bigint z)
    | WR.VRange (lo, hi) -> Vset.range (Some (F.e_bigint lo)) (Some (F.e_bigint hi))
    | WR.VRangeSup lo -> Vset.range (Some (F.e_bigint lo)) None
    | WR.VRangeInf hi -> Vset.range None (Some (F.e_bigint hi))
    | WR.VAll -> Vset.range None None
    | WR.VUnion _ | WR.VInter _ -> Vset.empty

  let vset_from_validity =
    let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
    function
    (* fix informed by a verified model (WpRegionWhy3_core, #289) *)
    | Base.Empty -> Vset.empty
    | Base.Invalid -> Vset.empty
    | Base.Known (min_valid, max_valid)
    | Base.Unknown (min_valid, Some max_valid, _) ->
      (* valid between min_valid .. max_valid inclusive *)
      let mn = Z.(ediv min_valid (of_int 8)) in
      let mx = Z.(ediv max_valid (of_int 8)) in
      vset_of_rocq_vset (WR.vset_of_validity_fixed (WR.BKnown (mn, mx)))
    | Base.Variable { Base.min_alloc = min_valid } ->
      (* valid between 0 .. min_valid inclusive *)
      let mx = Z.(ediv min_valid (of_int 8)) in
      vset_of_rocq_vset (WR.vset_of_validity_fixed (WR.BKnown (Z.zero, mx)))
    | Base.Unknown (_, None, _) -> Vset.empty

  (* Verified drop-in (WpRegionWhy3_core): evaluate concrete base validity
     offsets via Wp_region_why3_core_rocq.api_memval_valid_base. *)
  let eval_memval_valid_base validity zo zn =
    let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
    let bv = match validity with
      | Base.Empty -> WR.BEmpty
      | Base.Invalid -> WR.BInvalid
      | Base.Known (min_valid, max_valid)
      | Base.Unknown (min_valid, Some max_valid, _) ->
        WR.BKnown (Z.(ediv min_valid (of_int 8)), Z.(ediv max_valid (of_int 8)))
      | Base.Variable { Base.min_alloc = min_valid } ->
        WR.BKnown (Z.zero, Z.(ediv min_valid (of_int 8)))
      | Base.Unknown (_, None, _) -> WR.BInvalid
    in
    F.p_bool (F.e_bool (WR.api_memval_valid_base bv zo zn))

  let valid_range acs r =
    let for_writing = match acs with RW -> true | RD -> false
                                   | OBJ -> true (* TODO:  *) in
    let l, base_offset, concrete_loc = match r with
      | LOC (l, n) ->
        let a = MemAddr.offset l.loc_t in
        let b = F.e_add a (F.e_sub n F.e_one) in
        let c = match F.repr a, F.repr n with
          | Logic.Kint zo, Logic.Kint zn -> Some (zo, zn)
          | _ -> None
        in
        l, Vset.range (Some a) (Some b), c
      | RANGE (l, r) -> l, Vset.lift_add (Vset.singleton l.loc_t) r, None
    in
    let valid_base set base =
      if for_writing && (Base.is_read_only base) then
        F.p_false
      else
        match concrete_loc with
        | Some (zo, zn) -> eval_memval_valid_base (Base.validity base) zo zn
        | None ->
          let base_vset = vset_from_validity (Base.validity base) in
          Vset.subset set base_vset
    in
    fold_ite_pred (valid_base base_offset) l

  (** [valid sigma acs seg] returns the formula that tests if a given memory
      segment [seg] (in bytes) is valid (according to [acs]) at memory state
      [sigma]. **)
  let valid _sigma acs seg = valid_range acs (range_of_rloc seg)

  let invalid = fun _ _ -> F.p_true (* TODO *)

  let dangling = fun _ _ -> F.p_false (* TODO *)

  (* -------------------------------------------------------------------------- *)
  (* ---  Scope                                                             --- *)
  (* -------------------------------------------------------------------------- *)
  let alloc_vars sigma xs =
    let alloc sigma x =
      let havoc s b = Sigma.havoc_chunk s (State.chunk b) in
      let v = V.cvar x in
      List.fold_left havoc sigma (V.domain v)
    in
    List.fold_left alloc sigma xs

  let alloc_pred _ _ _ = []

  let alloc sigma xs =
    if xs = [] then sigma else alloc_vars sigma xs

  let scope seq scope xs =
    match scope with
    | Enter -> []
    | Leave ->
      alloc_pred seq xs ()

  let scope seq sc xs =
    let preds = scope seq sc xs in
    debug "[scope pre:%a post:%a xs:%a] -> preds:%a"
      Sigma.pretty seq.pre
      Sigma.pretty seq.post
      (Pretty_utils.pp_iter ~sep:" " List.iter Varinfo.pretty) xs
      (Pretty_utils.pp_iter ~sep:" " List.iter F.pp_pred) preds;
    preds

  let global _ _ =
    F.p_true (* True is harmless and WP never call this function... *)

  (* -------------------------------------------------------------------------- *)
  (* ---  Separation                                                        --- *)
  (* -------------------------------------------------------------------------- *)
  (* Verified drop-in (WpRegionWhy3_core, issues #289a, #289b, #289c):
     - #289b: closed byte range is [a, a + n - 1] (not [a, a + n])
     - #289a: separated uses p_imply (b1 = b2 -> disjoint), checked via
       Wp_region_why3_core_rocq.api_separated on concrete bounds
     - #289c: initialized checks api_memval_init and leaves unknown locations
       uninterpreted (never unsoundly F.p_true). *)
  let range_to_base_offset = function
    | LOC (l, n) ->
      let a = MemAddr.offset l.loc_t in
      let b = F.e_add a (F.e_sub n F.e_one) in
      l, Vset.range (Some a) (Some b)
    | RANGE (l, r) -> l, Vset.lift_add (Vset.singleton l.loc_t) r

  let eval_memval_included zb1 zo1 zn1 zb2 zo2 zn2 =
    F.p_bool (F.e_bool
      (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_included
         zb1 zo1 zn1 zb2 zo2 zn2))

  let eval_memval_separated zb1 zo1 zn1 zb2 zo2 zn2 =
    F.p_bool (F.e_bool
      (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_separated
         zb1 zo1 zn1 zb2 zo2 zn2))

  let included : segment -> segment -> F.pred = fun s1 s2 ->
    let r1 = range_of_rloc s1 in
    let r2 = range_of_rloc s2 in
    match r1, r2 with
    | LOC (l1, n1), LOC (l2, n2) ->
      let b1 = MemAddr.base l1.loc_t and o1 = MemAddr.offset l1.loc_t in
      let b2 = MemAddr.base l2.loc_t and o2 = MemAddr.offset l2.loc_t in
      begin match F.repr b1, F.repr o1, F.repr n1, F.repr b2, F.repr o2, F.repr n2 with
      | Logic.Kint zb1, Logic.Kint zo1, Logic.Kint zn1,
        Logic.Kint zb2, Logic.Kint zo2, Logic.Kint zn2 ->
        eval_memval_included zb1 zo1 zn1 zb2 zo2 zn2
      | _ ->
        let _, vs1 = range_to_base_offset r1 in
        let _, vs2 = range_to_base_offset r2 in
        F.p_if (F.p_equal b1 b2) (Vset.subset vs1 vs2) (Vset.is_empty vs1)
      end
    | _ ->
      let l1, vs1 = range_to_base_offset r1 in
      let l2, vs2 = range_to_base_offset r2 in
      F.p_if (F.p_equal (MemAddr.base l1.loc_t) (MemAddr.base l2.loc_t))
        (Vset.subset vs1 vs2)
        (Vset.is_empty vs1)

  let separated : segment -> segment -> F.pred = fun s1 s2 ->
    let r1 = range_of_rloc s1 in
    let r2 = range_of_rloc s2 in
    match r1, r2 with
    | LOC (l1, n1), LOC (l2, n2) ->
      let b1 = MemAddr.base l1.loc_t and o1 = MemAddr.offset l1.loc_t in
      let b2 = MemAddr.base l2.loc_t and o2 = MemAddr.offset l2.loc_t in
      begin match F.repr b1, F.repr o1, F.repr n1, F.repr b2, F.repr o2, F.repr n2 with
      | Logic.Kint zb1, Logic.Kint zo1, Logic.Kint zn1,
        Logic.Kint zb2, Logic.Kint zo2, Logic.Kint zn2 ->
        eval_memval_separated zb1 zo1 zn1 zb2 zo2 zn2
      | _ ->
        let _, vs1 = range_to_base_offset r1 in
        let _, vs2 = range_to_base_offset r2 in
        (* fix informed by a verified model (WpRegionWhy3_core, #289) *)
        F.p_imply (F.p_equal b1 b2) (Vset.disjoint vs1 vs2)
      end
    | _ ->
      let l1, vs1 = range_to_base_offset r1 in
      let l2, vs2 = range_to_base_offset r2 in
      (* fix informed by a verified model (WpRegionWhy3_core, #289) *)
      F.p_imply (F.p_equal (MemAddr.base l1.loc_t) (MemAddr.base l2.loc_t))
        (Vset.disjoint vs1 vs2)

  module MEMVAL_INIT = WpContext.StaticGenerator(Datatype.Unit)
      (struct
        let name = "MemVal.InitPred"
        type key = unit
        type data = Lang.lfun
        let compile () =
          let d_lfun =
            Lang.generated_p ~context:false
              ~params:[Qed.Logic.Int; Qed.Logic.Int] "memval_initialized"
          in
          Definitions.define_symbol {
            Definitions.d_lfun ;
            d_types = 0 ;
            d_params = [ Lang.freshvar ~basename:"b" Qed.Logic.Int ;
                         Lang.freshvar ~basename:"o" Qed.Logic.Int ] ;
            d_cluster = Definitions.dummy () ;
            d_definition = Definitions.Logic Qed.Logic.Prop ;
          } ;
          d_lfun
      end)

  (* Verified drop-in (WpRegionWhy3_core, #289c): check initialized status
     of concrete locations via Wp_region_why3_core_rocq.api_memval_init and
     return uninterpreted predicate when unconfirmed. *)
  let check_memval_init_const b o inited zb zo =
    let decode ok =
      if ok then F.p_true else F.p_call (MEMVAL_INIT.get ()) [b; o]
    in
    decode (Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_memval_init inited zb zo)

  let initialized _sigma seg =
    let l = match seg with Rloc (_, l) | Rrange (l, _, _, _) -> l in
    let b = MemAddr.base l.loc_t in
    let o = MemAddr.offset l.loc_t in
    let inited =
      List.filter_map (fun base ->
        match base with
        | Base.Var (vi, _) when Cvalues.always_initialized vi ->
          Some (Z.of_int vi.vid, Z.zero)
        | _ -> None
      ) (V.domain l.loc_v)
    in
    match F.repr b, F.repr o with
    | Logic.Kint zb, Logic.Kint zo ->
      check_memval_init_const b o inited zb zo
    | _ ->
      F.p_call (MEMVAL_INIT.get ()) [b; o]
  let is_well_formed _ = F.p_true (* todo *)
  let base_offset _loc = assert false (* TODO *)
  let no_binder = { bind = fun _ f v -> f v }
  let configure_ia _ = no_binder (* todo *)
  let hypotheses x = x (* todo *)
  let frame _sigma = [] (* todo *)

end

(* -------------------------------------------------------------------------- *)
(* ---  EVA Instance                                                      --- *)
(* -------------------------------------------------------------------------- *)
module Eva =
struct
  open Cvalue

  let datatype = "Eva"
  let configure () =
    if not (Wp_eva.is_computed ()) then
      Wp_parameters.abort ~current:true
        "Could not use Eva memory model without a previous run of the analysis.";
    (fun () -> ())

  module State =
  struct
    type t = Model.t

    let bottom = Model.bottom
    let join = Model.join

    let of_kinstr k = Wp_eva.get_cvalue_state k
    let of_stmt s = Wp_eva.get_cvalue_state (Kstmt s)
    let of_kf kf =
      let state = ref bottom in
      let vis = object
        inherit Cil.nopCilVisitor
        method !vstmt stmt =
          state := join (of_stmt stmt) !state;
          Cil.DoChildren
      end in
      ignore (Cil.visitCilFunction vis (Kernel_function.get_definition kf));
      !state

    let pretty = Model.pretty
  end

  type t = V.t
  type state = Model.t

  let null = V.inject Base.null Ival.zero
  let cvar x = V.inject (Base.of_varinfo x) Ival.zero

  let field v fd =
    let bsize = Ctypes.field_offset fd |> Z.of_int in
    let offs = Ival.inject_singleton bsize in
    Cvalue.V.shift offs v
  let shift v obj t =
    let bsize = 8 * Ctypes.sizeof_object obj |> Z.of_int in
    let offs = match F.repr t with
      | Logic.Kint z -> Ival.inject_singleton (Z.mul bsize z)
      | _ -> Ival.top in
    Cvalue.V.shift offs v
  let base_addr v =
    Cvalue.V.fold_topset_ok
      (fun b _ v -> Cvalue.V.add b Ival.zero v)
      v (Cvalue.V.bottom)

  let load state v obj =
    let bsize = 8 * Ctypes.sizeof_object obj in
    let addr_bits = Addresses.Bits.of_bytes v in
    let size = bsize |> Z_or_top.of_int in
    let vloc = Locations.make addr_bits size in
    Cvalue.Model.find state vloc

  let domain v =
    Cvalue.V.fold_topset_ok
      (fun b _ acc -> b :: acc)
      v []

  let logic_ival ival = fun x ->
    (* assert (not (Ival.is_float ival)); (* by integer offsets *) *)
    match Ival.project_small_set ival with
    | Some is ->
      F.p_any
        (fun i -> F.p_equal x (F.e_bigint i))
        is
    | None -> begin
        match Ival.min_and_max ival with
        | Some mn, Some mx ->
          F.p_and
            (F.p_leq (F.e_bigint mn) x)
            (F.p_leq x (F.e_bigint mx))
        | Some mn, None -> F.p_leq (F.e_bigint mn) x
        | None, Some mx -> F.p_leq x (F.e_bigint mx)
        | None, None -> F.p_true
      end

  let offset v = fun x ->
    let ivals =
      Cvalue.V.fold_topset_ok
        (fun _ ival acc -> ival :: acc)
        v []
    in
    F.p_any (fun ival -> logic_ival ival x) ivals

  let pretty = Cvalue.V.pretty

end
