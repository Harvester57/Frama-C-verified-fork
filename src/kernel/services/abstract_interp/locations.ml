(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

type t =
  { addr : Addresses.Bits.t;
    size : Z_or_top.t }

type access = Read | Write | Object_pointer | Any_pointer

let project_size = function
  | `Value size -> size
  | `Top -> Z.zero

(* Conversion into Base.access. A location valid for an access of unknown size
   must be at least valid for an empty access, so accesses of unknown sizes are
   converted into empty accesses. *)
let base_access ~size = function
  | Object_pointer -> Base.Object_pointer
  | Any_pointer -> Base.Any_pointer
  | Read -> Base.Read (project_size size)
  | Write -> Base.Write (project_size size)

(* Verified Model_core_rocq LocationsExt bridge (Layer 16 kernel_v11). *)
module MC_loc = struct
  module MC = Frama_c_verified_cores.Model_core_rocq

  let access_to_mc = function
    | Read -> MC.AKRead
    | Write -> MC.AKWrite
    | Object_pointer -> MC.AKObjectPointer
    | Any_pointer -> MC.AKAnyPointer

  let val_to_mc = function
    | Base.Invalid -> MC.VInvalid
    | Base.Empty -> MC.VEmpty
    | Base.Known (a, b) -> MC.VKnown (a, b)
    | Base.Unknown (a, k, b) ->
      MC.VUnknown (a, (match k with None -> Z.minus_one | Some m -> m), b)
    | Base.Variable vv ->
      MC.VVariable (vv.Base.weak, vv.Base.min_alloc, vv.Base.max_alloc)

  let kind_of_base = function
    | Base.Null -> MC.BKNull
    | Base.Var _ -> MC.BKLocal
    | Base.CLogic_Var _ -> MC.BKLogic
    | Base.Allocated _ -> MC.BKAllocated
    | Base.Absolute _ -> MC.BKAbsolute

  let ival_to_mc_ext (iv : Ival.t) : MC.ival_in_ext =
    if Ival.is_bottom iv then MC.IExtBot
    else
      match Ival.project_small_set iv with
      | Some l -> MC.IExtSet l
      | None ->
        let mn, mx, r, m = Ival.min_max_r_mod iv in
        if Z.sign m <= 0 then MC.IExtItv (mn, mx, Z.zero, Z.one)
        else MC.IExtItv (mn, mx, r, m)

  let ival_of_mc_ext : MC.ival_in_ext -> Ival.t = function
    | MC.IExtBot | MC.IExtSet [] -> Ival.bottom
    | MC.IExtSet [ x ] -> Ival.inject_singleton x
    | MC.IExtSet (hd :: tl) ->
      List.fold_left
        (fun acc x -> Ival.join acc (Ival.inject_singleton x))
        (Ival.inject_singleton hd) tl
    | MC.IExtItv (mn, mx, r, m) ->
      Ival.inject_interval ~min:mn ~max:mx ~rem:r ~modu:m

  let record_base (bases : (Z.t * Base.t) list ref) (id : Z.t) (b : Base.t) =
    bases := (id, b) :: !bases

  let lookup_base (bases : (Z.t * Base.t) list) (id : Z.t) : Base.t option =
    let rec find = function
      | [] -> None
      | (k, b) :: tl -> if Z.equal k id then Some b else find tl
    in
    find bases

  let default_bi =
    { MC.bi_kind = MC.BKGlobal; bi_validity = MC.VInvalid; bi_read_only = false }

  let bi_of_base b =
    { MC.bi_kind = kind_of_base b;
      bi_validity = val_to_mc (Base.validity b);
      bi_read_only = Base.is_read_only b }

  let env_of_bases (bases : (Z.t * Base.t) list) : MC.model_env =
    match bases with
    | [] -> fun _ -> default_bi
    | [ (id0, b0) ] ->
      let bi0 = bi_of_base b0 in
      fun id -> if Z.equal id id0 then bi0 else default_bi
    | _ ->
      fun id ->
        match lookup_base bases id with
        | None -> default_bi
        | Some b -> bi_of_base b

  let loc_to_mc_ext (bases : (Z.t * Base.t) list ref) (l : t) : MC.location_ext * Origin.t option =
    let addr_ext, orig =
      match l.addr with
      | Addresses.Bits.Top (Base.SetLattice.Top, o) ->
        MC.ABExtTop (MC.BSTop, Z.zero), Some o
      | Addresses.Bits.Top (Base.SetLattice.Set bs, o) ->
        let ids =
          Base.Hptset.fold
            (fun b acc ->
               let id = Z.of_int (Base.id b) in
               record_base bases id b;
               id :: acc)
            bs []
        in
        MC.ABExtTop (MC.BSFin (List.sort_uniq Z.compare ids), Z.zero), Some o
      | Addresses.Bits.Map m ->
        if Addresses.Bits.(equal bottom l.addr) then MC.ABExtMap [], None
        else
          try
            let b, iv = Addresses.Bits.find_lonely_key l.addr in
            let id = Z.of_int (Base.id b) in
            bases := [ (id, b) ];
            MC.ABExtMap [ (id, ival_to_mc_ext iv) ], None
          with Not_found ->
            let entries =
              Addresses.Bits.M.fold
                (fun b iv acc ->
                   let id = Z.of_int (Base.id b) in
                   record_base bases id b;
                   (id, ival_to_mc_ext iv) :: acc)
                m []
            in
            (match entries with
             | [] | [ _ ] -> MC.ABExtMap entries, None
             | _ ->
               MC.ABExtMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries), None)
    in
    let sz_mc = match l.size with `Top -> MC.STop | `Value z -> MC.SValue z in
    { MC.loc_ext_addr = addr_ext; loc_ext_size = sz_mc }, orig

  let addr_of_mc_ext (bases : (Z.t * Base.t) list) (orig : Origin.t option)
      (a : MC.addr_bits_ext) : Addresses.Bits.t =
    match a with
    | MC.ABExtTop (MC.BSTop, _) ->
      Addresses.Bits.top_with_origin (Option.value ~default:Origin.unknown orig)
    | MC.ABExtTop (MC.BSFin ids, _) ->
      let bs =
        List.fold_left
          (fun acc id ->
             match lookup_base bases id with
             | Some b -> Base.Hptset.add b acc
             | None -> acc)
          Base.Hptset.empty ids
      in
      Addresses.Bits.inject_top_origin (Option.value ~default:Origin.unknown orig) bs
    | MC.ABExtMap entries ->
      List.fold_left
        (fun acc (id, iv_ext) ->
           match lookup_base bases id with
           | None -> acc
           | Some b ->
             let iv = ival_of_mc_ext iv_ext in
             if Ival.is_bottom iv then acc
             else Addresses.Bits.add b iv acc)
        Addresses.Bits.bottom entries

  let itvs_of_mc : MC.int_intervals -> Int_Intervals.t = function
    | MC.IItvBot -> Int_Intervals.bottom
    | MC.IItvTop -> Int_Intervals.top
    | MC.IItvList l -> Int_Intervals.inject l

  let zone_of_mc (bases : (Z.t * Base.t) list) : MC.zone -> Memory_zone.t = function
    | MC.ZTop (MC.BSTop, _) -> Memory_zone.top
    | MC.ZTop (MC.BSFin ids, _) ->
      List.fold_left
        (fun acc id ->
           match lookup_base bases id with
           | Some b -> Memory_zone.add b Int_Intervals.top acc
           | None -> acc)
        Memory_zone.bottom ids
    | MC.ZMap entries ->
      List.fold_left
        (fun acc (id, itvs) ->
           match lookup_base bases id with
           | None -> acc
           | Some b ->
             let ivs = itvs_of_mc itvs in
             if Int_Intervals.(equal bottom ivs) then acc
             else Memory_zone.add b ivs acc)
        Memory_zone.bottom entries
end

exception Found_two

let valid_cardinal_zero_or_one ~for_writing { addr; size } =
  Addresses.Bits.equal Addresses.Bits.bottom addr ||
  let found_one =
    let already = ref false in
    function () ->
      if !already then raise Found_two;
      already := true
  in
  try
    match addr, size with
    | Addresses.Bits.Top _, _ -> false
    | _, `Top -> false
    | Addresses.Bits.Map m, `Value size ->
      Addresses.Bits.M.iter
        (fun base offsets ->
           if Base.is_weak base then raise Found_two;
           let access =
             if for_writing then Base.Write size else Base.Read size
           in
           let valid_offsets =
             Ival.narrow offsets (Base.valid_offset access base)
           in
           if Ival.cardinal_zero_or_one valid_offsets
           then begin
             if not (Ival.is_bottom valid_offsets)
             then found_one ()
           end
           else raise Found_two
        ) m;
      true
  with Found_two -> false


let addr_bytes { addr } = Addresses.Bits.to_bytes addr
let size { size = size } = size

let make addr_bits size = { addr = addr_bits; size = size }

let is_valid access loc =
  let bases = ref [] in
  let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let env =
    match loc.size, access with
    | `Value sz, (Read | Write) when Z.is_zero sz ->
      (* For zero-size Read/Write on Var/Allocated bases ending in an empty
         struct (verified via Base.is_valid_offset / Eva_gap_core_rocq),
         one-past-the-end (hi + 1) is valid. *)
      fun id ->
        let bi = MC_loc.env_of_bases base_table id in
        (match MC_loc.lookup_base base_table id with
         | Some ((Base.Var _ | Base.Allocated _) as b) ->
           let bump_hi hi =
             if Base.is_valid_offset (Base.Read Z.zero) b
                  (Ival.inject_singleton (Z.succ hi))
             then Z.succ hi else hi
           in
           let bi_validity =
             match bi.MC_loc.MC.bi_validity with
             | MC_loc.MC.VKnown (lo, hi) -> MC_loc.MC.VKnown (lo, bump_hi hi)
             | MC_loc.MC.VUnknown (lo, kh, hi) ->
               MC_loc.MC.VUnknown (lo, bump_hi kh, hi)
             | MC_loc.MC.VVariable (w, mn, mx) ->
               MC_loc.MC.VVariable (w, bump_hi mn, mx)
             | v -> v
           in
           { bi with MC_loc.MC.bi_validity }
         | _ -> bi)
    | _ -> MC_loc.env_of_bases base_table
  in
  MC_loc.MC.api_loc_is_valid_ext env (MC_loc.access_to_mc access) l_ext


let filter_base f loc =
  let bases = ref [] in
  let l_ext, orig = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let pred id =
    match MC_loc.lookup_base base_table id with
    | Some b -> f b
    | None -> false
  in
  let res_ext = MC_loc.MC.api_loc_filter_base_ext pred l_ext in
  { loc with addr = MC_loc.addr_of_mc_ext base_table orig res_ext.MC_loc.MC.loc_ext_addr }

let size_of_varinfo v =
  try Cil.bitsSizeOf v.vtype |> Z_or_top.of_int
  with Cil.SizeOfError (msg, _) ->
    Abstract_interp.feedback_approximation
      "imprecise size for variable %a (%s)" Printer.pp_varinfo v msg;
    Z_or_top.top

let of_varinfo v =
  let base = Base.of_varinfo v in
  make (Addresses.Bits.inject base Ival.zero) (size_of_varinfo v)

let of_base v =
  make (Addresses.Bits.inject v Ival.zero) (Base.bits_sizeof v)

let of_type_offset b typ offset =
  try
    let offs, size = Cil.bitsOffset typ offset in
    let size = Z_or_top.of_int size in
    make (Addresses.Bits.inject b (Ival.of_int offs)) size
  with Cil.SizeOfError _ as _e ->
    make (Addresses.Bits.inject b Ival.top) Z_or_top.top

let top = make Addresses.Bits.top Z_or_top.top
let bottom = make Addresses.Bits.bottom Z_or_top.top
let is_bottom l = Addresses.Bits.(equal l.addr bottom)

let cardinal_zero_or_one loc =
  match loc.size, loc.addr with
  | `Top, _ | _, Addresses.Bits.Top _ ->
    MC_loc.MC.api_loc_cardinal_zero_or_one_ext (fun _ -> MC_loc.default_bi)
      { MC_loc.MC.loc_ext_addr = MC_loc.MC.ABExtTop (MC_loc.MC.BSTop, Z.zero);
        loc_ext_size = MC_loc.MC.STop }
  | _ ->
    let bases = ref [] in
    let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
    let env = MC_loc.env_of_bases !bases in
    MC_loc.MC.api_loc_cardinal_zero_or_one_ext env l_ext

let equal_loc { addr = addr1 ; size = size1 } { addr = addr2 ; size = size2 } =
  Z_or_top.equal size1 size2 &&
  Addresses.Bits.equal addr1 addr2

let hash_loc { addr ; size } =
  Z_or_top.hash size + 317 * Addresses.Bits.hash addr

let compare_loc { addr = addr1 ; size = size1 } { addr = addr2 ; size = size2 } =
  let c1 = Z_or_top.compare size1 size2 in
  if c1 <> 0 then c1
  else Addresses.Bits.compare addr1 addr2

let pretty_loc fmt { addr ; size = size } =
  Format.fprintf fmt "%a (size:%a)"
    Addresses.Bits.pretty addr
    Z_or_top.pretty size

let pretty_english ~prefix fmt { addr = m ; size = size } =
  match m with
  | Addresses.Bits.Top (Base.SetLattice.Top,a) ->
    Format.fprintf fmt "somewhere unknown (origin:%a)"
      Origin.pretty a
  | Addresses.Bits.Top (s,a) ->
    Format.fprintf fmt "somewhere in %a (origin:%a)"
      Base.SetLattice.pretty s
      Origin.pretty a
  | Addresses.Bits.Map _ when Addresses.Bits.(equal m bottom) ->
    Format.fprintf fmt "nowhere"
  | Addresses.Bits.Map off ->
    let print_binding fmt (k, v) =
      ( match Ival.is_zero v, Base.validity k, size with
        | true, Base.Known (_,s1), `Value s2 when Z.equal (Z.succ s1) s2 ->
          Format.fprintf fmt "@[<h>%a@]" Base.pretty k
        | _ ->
          Format.fprintf fmt "@[<h>%a with offsets %a@]"
            Base.pretty k
            Ival.pretty v)
    in
    Pretty_utils.pp_iter
      ~pre:(if prefix then format_of_string "in " else "") ~suf:"" ~sep:";@,@ "
      (fun f -> Addresses.Bits.M.iter (fun k v -> f (k, v)))
      print_binding fmt off

let enumerate_valid_bits access loc =
  let bases = ref [] in
  let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let env = MC_loc.env_of_bases base_table in
  let plevel = Z.of_int (Offsetmap.get_plevel ()) in
  MC_loc.zone_of_mc base_table
    (MC_loc.MC.api_loc_enumerate_valid_bits_ext
       plevel env (MC_loc.access_to_mc access) l_ext)

let enumerate_valid_bits_under access loc =
  let bases = ref [] in
  let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let env = MC_loc.env_of_bases base_table in
  let plevel = Z.of_int (Offsetmap.get_plevel ()) in
  MC_loc.zone_of_mc base_table
    (MC_loc.MC.api_loc_enumerate_valid_bits_under_ext
       plevel env (MC_loc.access_to_mc access) l_ext)

(** [valid_part l] is an over-approximation of the valid part
    of the location [l]. *)
let valid_part access ?(bitfield=true) loc =
  let bases = ref [] in
  let l_ext, orig = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let env =
    match loc.size, access with
    | `Value sz, (Read | Write) when Z.is_zero sz ->
      (* Model_core_rocq.last_valid_offset always adds +1 on zero-size R/W;
         match Base.last_valid_offset which only allows hi+1 when the base
         ends in an empty struct (verified via Base.is_valid_offset). *)
      fun id ->
        let bi = MC_loc.env_of_bases base_table id in
        (match MC_loc.lookup_base base_table id with
         | Some b ->
           let adj_hi hi =
             if Base.is_valid_offset (Base.Read Z.zero) b
                  (Ival.inject_singleton (Z.succ hi))
             then hi else Z.pred hi
           in
           let bi_validity =
             match bi.MC_loc.MC.bi_validity with
             | MC_loc.MC.VKnown (lo, hi) -> MC_loc.MC.VKnown (lo, adj_hi hi)
             | MC_loc.MC.VUnknown (lo, kh, hi) ->
               MC_loc.MC.VUnknown (lo, kh, adj_hi hi)
             | MC_loc.MC.VVariable (w, mn, mx) ->
               MC_loc.MC.VVariable (w, mn, adj_hi mx)
             | v -> v
           in
           { bi with MC_loc.MC.bi_validity }
         | None -> bi)
    | _ -> MC_loc.env_of_bases base_table
  in
  let res_ext =
    MC_loc.MC.api_loc_valid_part_ext
      env (MC_loc.access_to_mc access) bitfield l_ext
  in
  make
    (MC_loc.addr_of_mc_ext base_table orig res_ext.MC_loc.MC.loc_ext_addr)
    loc.size

let enumerate_bits loc =
  let bases = ref [] in
  let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
  let plevel = Z.of_int (Offsetmap.get_plevel ()) in
  MC_loc.zone_of_mc !bases
    (MC_loc.MC.api_loc_enumerate_bits_ext plevel l_ext)

let enumerate_bits_under loc =
  let bases = ref [] in
  let l_ext, _ = MC_loc.loc_to_mc_ext bases loc in
  let base_table = !bases in
  let env = MC_loc.env_of_bases base_table in
  let plevel = Z.of_int (Offsetmap.get_plevel ()) in
  MC_loc.zone_of_mc base_table
    (MC_loc.MC.api_loc_enumerate_bits_under_ext plevel env l_ext)


let zone_of_varinfo var = enumerate_bits (of_varinfo var)

(** [invalid_part l] is an over-approximation of the invalid part
    of the location [l] *)
let invalid_part l = l (* TODO (but rarely useful) *)

let rec is_volatile_cil_offset = function
  | NoOffset -> false
  | Index (_exp, offset) -> is_volatile_cil_offset offset
  | Field (field, offset) ->
    Ast_types.C.has_qualifier "volatile" field.ftype
    || is_volatile_cil_offset offset

let is_volatile_offset vi offset size =
  match Ival.project_small_set offset, size with
  | None, _
  | _, `Top -> true
  | Some list, `Value size ->
    try
      let size = Bit_utils.MatchSize size in
      let aux offset =
        let offset, typ = Bit_utils.find_offset vi.vtype ~offset size in
        is_volatile_cil_offset offset || Ast_types.C.is_volatile typ
      in
      List.exists aux list
    with Bit_utils.NoMatchingOffset -> true

let is_volatile loc =
  let is_base_volatile base offset =
    match base with
    | Base.Var (vi, _) ->
      Ast_types.C.has_qualifier "volatile" vi.vtype
      || (Ast_types.C.has_attribute_memory_block "volatile" vi.vtype
          && is_volatile_offset vi offset loc.size)
    | Base.Absolute { volatile } -> volatile
    | _ -> false
  in
  Addresses.Bits.exists is_base_volatile loc.addr

let overlaps ~partial l1 l2 =
  (* Verified drop-in (Model_core_rocq.api_loc_overlaps_ext): exact IExtSet
     overlap check with distinct location sizes. *)
  let bases = ref [] in
  let l1_ext, _ = MC_loc.loc_to_mc_ext bases l1 in
  let l2_ext, _ = MC_loc.loc_to_mc_ext bases l2 in
  MC_loc.MC.api_loc_overlaps_ext partial l1_ext l2_ext

module Datatype_Input = struct
  include Datatype.Serializable_undefined
  type nonrec t = t
  let structural_descr =
    Structural_descr.t_record
      [| Addresses.Bits.packed_descr; Z_or_top.packed_descr |]
  let reprs =
    List.fold_left
      (fun acc l ->
         List.fold_left
           (fun acc n -> { addr = l; size = n } :: acc)
           acc
           Z_or_top.reprs)
      []
      Addresses.Bits.reprs
  let name = "Locations"
  let mem_project = Datatype.never_any_project
  let equal = equal_loc
  let compare = compare_loc
  let hash = hash_loc
  let pretty = pretty_loc
end

include (Datatype.Make (Datatype_Input) : Datatype.S with type t := t)
