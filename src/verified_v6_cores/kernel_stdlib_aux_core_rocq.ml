
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _ :: l' -> Stdlib.succ (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



module Pos =
 struct
  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont r p q)
        (fun q -> compare_cont 1 p q)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont (-1) p q)
        (fun q -> compare_cont r p q)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x
 end

module Z =
 struct
  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
          Zarith_shim.z_one
      in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun _ ->
      if Zarith_shim.z_leb (Zarith_shim.z_2p Zarith_shim.z_one) b
      then (Zarith_shim.z_zero, Zarith_shim.z_one)
      else (Zarith_shim.z_one, Zarith_shim.z_zero))
      a
 end

(** val skipn : int -> 'a1 list -> 'a1 list **)

let rec skipn n l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> l)
    (fun n0 -> match l with
               | [] -> []
               | _ :: l0 -> skipn n0 l0)
    n

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n0 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n0)
    n

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

type ksa_err =
| KErrNone
| KErrInvalidFormat
| KErrNotAscii
| KErrTypeMismatch
| KErrMissingVar
| KErrOutOfBounds
| KErrContractUnsound
| KErrCrash
| KErrParse
| KErrSyntax
| KErrDomain

type 'a ksa_res =
| KOk of 'a
| KErr of ksa_err

type bstring = Zarith_shim.z list

type loc_id = Zarith_shim.z

type byte_range = { br_base : loc_id; br_lo : Zarith_shim.z;
                    br_hi : Zarith_shim.z }

type zone = byte_range list

type c_int_kind =
| CIKBool
| CIKChar
| CIKSChar
| CIKUChar
| CIKShort
| CIKUShort
| CIKInt
| CIKUInt
| CIKLong
| CIKULong
| CIKLongLong
| CIKULongLong
| CIKInt128
| CIKUInt128

type c_float_kind =
| CFKFloat
| CFKDouble
| CFKLongDouble

type c_qual = { cq_const : bool; cq_volatile : bool }

type node_id = Zarith_shim.z

type cfg_edge = node_id * node_id

type length_modifier =
| LMNone
| LMhh
| LMh
| LMl
| LMll
| LMj
| LMz
| LMt
| LML

type precision_spec =
| PNone
| PInt of Zarith_shim.z
| PStar

type scanf_conv =
| SC_d
| SC_i
| SC_u
| SC_o
| SC_x
| SC_f
| SC_f64
| SC_c
| SC_s
| SC_brackets of bstring
| SC_p
| SC_n

type printf_conv =
| PC_d
| PC_i
| PC_u
| PC_o
| PC_x
| PC_f
| PC_f64
| PC_c
| PC_s
| PC_p
| PC_n

type scanf_spec = { ss_suppress : bool; ss_width : Zarith_shim.z option;
                    ss_lm : length_modifier; ss_conv : scanf_conv }

type arg_dir =
| ArgIn
| ArgInArray of precision_spec option
| ArgOut
| ArgOutArray
| ArgInOut

type c_signedness =
| CSigned
| CUnsigned

type var_ctype =
| VTInt of c_int_kind
| VTFloat of c_float_kind
| VTPtr of var_ctype
| VTVoid

type var_fun_sig = { vfs_fixed : var_ctype list; vfs_variadic : bool;
                     vfs_ret : var_ctype }

(** val scanf_arg_dir : scanf_spec -> arg_dir **)

let scanf_arg_dir s =
  match s.ss_conv with
  | SC_c ->
    (match s.ss_width with
     | Some w ->
       if Zarith_shim.z_gtb w Zarith_shim.z_one then ArgOutArray else ArgOut
     | None -> ArgOut)
  | SC_s -> ArgOutArray
  | SC_brackets _ -> ArgOutArray
  | _ -> ArgOut

(** val infer_scanf_spec_from_arg :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let infer_scanf_spec_from_arg = function
| VTPtr pointed ->
  (match pointed with
   | VTInt c ->
     (match c with
      | CIKChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKSChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKUChar -> KOk ((VTPtr pointed), ArgOutArray)
      | CIKInt128 -> KErr KErrInvalidFormat
      | CIKUInt128 -> KErr KErrInvalidFormat
      | _ -> KOk ((VTPtr pointed), ArgOut))
   | _ -> KOk ((VTPtr pointed), ArgOut))
| _ -> KErr KErrTypeMismatch

type global_format_var = { gfv_qual : c_qual; gfv_init : bstring option }

(** val static_string : global_format_var -> bstring option **)

let static_string g =
  if (&&) g.gfv_qual.cq_const (negb g.gfv_qual.cq_volatile)
  then g.gfv_init
  else None

(** val parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res **)

let parse_precision_literal n =
  if Zarith_shim.z_ltb n Zarith_shim.z_zero
  then KErr KErrInvalidFormat
  else KOk (PInt n)

type var_acsl_plan =
| VPlanTrue
| VPlanValidReadString
| VPlanValidReadNStringConst of Zarith_shim.z
| VPlanValidReadNStringDyn
| VPlanPrecLtZero
| VPlanPrecGeZero
| VPlanResLe of Zarith_shim.z
| VPlanInitialized
| VPlanAnd of var_acsl_plan * var_acsl_plan
| VPlanOr of var_acsl_plan * var_acsl_plan

(** val printf_s_precond_plan : precision_spec -> var_acsl_plan **)

let printf_s_precond_plan = function
| PNone -> VPlanValidReadString
| PInt n ->
  if Zarith_shim.z_ltb n Zarith_shim.z_zero
  then VPlanValidReadString
  else VPlanValidReadNStringConst n
| PStar ->
  VPlanAnd ((VPlanOr (VPlanPrecLtZero, VPlanValidReadNStringDyn)), (VPlanOr
    (VPlanPrecGeZero, VPlanValidReadString)))

(** val scanf_init_plan :
    bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
    option * Zarith_shim.z **)

let scanf_init_plan is_scanf ret_is_void is_n out_idx =
  if (&&) is_scanf (negb ret_is_void)
  then if is_n
       then (None, out_idx)
       else ((Some (VPlanOr ((VPlanResLe out_idx), VPlanInitialized))),
              (Zarith_shim.z_add out_idx Zarith_shim.z_one))
  else ((Some VPlanInitialized), out_idx)

(** val cHAR_NUL : Zarith_shim.z **)

let cHAR_NUL =
  Zarith_shim.z_zero

(** val cHAR_SUB : Zarith_shim.z **)

let cHAR_SUB =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val cHAR_RBRACKET : Zarith_shim.z **)

let cHAR_RBRACKET =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val buffer_get : bstring -> int -> Zarith_shim.z * int **)

let buffer_get ws i =
  match nth_error ws i with
  | Some c ->
    if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero c)
         (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
    then (c, (Stdlib.succ i))
    else (cHAR_SUB, (Stdlib.succ i))
  | None -> (cHAR_NUL, i)

(** val scan_brackets_aux :
    bstring -> int -> bstring -> (bstring * int) ksa_res **)

let rec scan_brackets_aux xs idx acc =
  match xs with
  | [] -> KErr KErrInvalidFormat
  | c :: rest ->
    if Zarith_shim.z_eqb c cHAR_NUL
    then KErr KErrInvalidFormat
    else if Zarith_shim.z_eqb c cHAR_RBRACKET
         then KOk ((rev acc), (Stdlib.succ idx))
         else scan_brackets_aux rest (Stdlib.succ idx) (c :: acc)

(** val parse_scanset : bstring -> int -> (bstring * int) ksa_res **)

let parse_scanset ws i =
  scan_brackets_aux (skipn i ws) i []

(** val format_of_ikind :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let format_of_ikind = function
| CIKBool -> KOk (LMNone, PC_d)
| CIKChar -> KOk (LMNone, PC_c)
| CIKSChar -> KOk (LMhh, PC_d)
| CIKUChar -> KOk (LMhh, PC_u)
| CIKShort -> KOk (LMh, PC_d)
| CIKUShort -> KOk (LMh, PC_u)
| CIKInt -> KOk (LMNone, PC_d)
| CIKUInt -> KOk (LMNone, PC_u)
| CIKLong -> KOk (LMl, PC_d)
| CIKULong -> KOk (LMl, PC_u)
| CIKLongLong -> KOk (LMll, PC_d)
| CIKULongLong -> KOk (LMll, PC_u)
| _ -> KErr KErrInvalidFormat

(** val vPAR_ID : Zarith_shim.z **)

let vPAR_ID =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))

(** val vPAR_TYPE : var_ctype **)

let vPAR_TYPE =
  VTPtr (VTPtr VTVoid)

type va_formal = { vf_id : Zarith_shim.z; vf_is_ghost : bool;
                   vf_ty : var_ctype }

(** val va_start_find_vpar : va_formal list -> va_formal ksa_res **)

let rec va_start_find_vpar = function
| [] -> KErr KErrMissingVar
| f :: rest ->
  if (&&) (negb f.vf_is_ghost) (Zarith_shim.z_eqb f.vf_id vPAR_ID)
  then KOk f
  else va_start_find_vpar rest

(** val int_conv_signedness : scanf_conv -> c_signedness option **)

let int_conv_signedness = function
| SC_d -> Some CSigned
| SC_i -> Some CSigned
| SC_u -> Some CUnsigned
| SC_o -> Some CUnsigned
| SC_x -> Some CUnsigned
| SC_n -> Some CSigned
| _ -> None

(** val type_int_lm : length_modifier -> scanf_conv -> c_int_kind option **)

let type_int_lm lm c =
  match int_conv_signedness c with
  | Some c0 ->
    (match c0 with
     | CSigned ->
       (match lm with
        | LMNone -> Some CIKInt
        | LMhh -> Some CIKSChar
        | LMh -> Some CIKShort
        | LMll -> Some CIKLongLong
        | LMj -> Some CIKLongLong
        | LML -> None
        | _ -> Some CIKLong)
     | CUnsigned ->
       (match lm with
        | LMNone -> Some CIKUInt
        | LMhh -> Some CIKUChar
        | LMh -> Some CIKUShort
        | LMll -> Some CIKULongLong
        | LMj -> Some CIKULongLong
        | LML -> None
        | _ -> Some CIKULong))
  | None -> None

type vf_class =
| VFGeneric
| VFBuiltin
| VFFormatFun
| VFOverload
| VFMisc

(** val translate_fun_sig : var_fun_sig -> var_fun_sig **)

let translate_fun_sig sig0 =
  if sig0.vfs_variadic
  then { vfs_fixed = (app sig0.vfs_fixed (vPAR_TYPE :: [])); vfs_variadic =
         false; vfs_ret = sig0.vfs_ret }
  else sig0

(** val funptr_compat :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let funptr_compat cls fixed ret =
  let tr =
    translate_fun_sig { vfs_fixed = fixed; vfs_variadic = true; vfs_ret =
      ret }
  in
  (match cls with
   | VFGeneric -> KOk (tr, tr)
   | _ -> KErr KErrTypeMismatch)

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type lval_offset =
| ONoOffset
| OField of field_id * bool * bool * bool * lval_offset
| OIndex of Zarith_shim.z * lval_offset

type lval =
| LVar of var_id * bool * lval_offset
| LMem of Zarith_shim.z * lval_offset

(** val may_overlap_offset : lval_offset -> lval_offset -> bool **)

let rec may_overlap_offset o1 o2 =
  match o1 with
  | ONoOffset -> true
  | OField (f1, s1, _, _, r1) ->
    (match o2 with
     | OField (f2, s2, _, _, r2) ->
       if (||) (negb s1) (negb s2)
       then true
       else (&&) (Zarith_shim.z_eqb f1 f2) (may_overlap_offset r1 r2)
     | _ -> true)
  | OIndex (_, r1) ->
    (match o2 with
     | OIndex (_, r2) -> may_overlap_offset r1 r2
     | _ -> true)

(** val offset_addr_taken : lval_offset -> bool **)

let rec offset_addr_taken = function
| ONoOffset -> false
| OField (_, is_s, fa, ufa, r) ->
  (||) ((||) fa ((&&) (negb is_s) ufa)) (offset_addr_taken r)
| OIndex (_, r) -> offset_addr_taken r

(** val may_overlap_lval_verified : lval -> lval -> bool **)

let may_overlap_lval_verified lv1 lv2 =
  match lv1 with
  | LVar (v1, va, o1) ->
    (match lv2 with
     | LVar (v2, _, o2) ->
       (&&) (Zarith_shim.z_eqb v1 v2) (may_overlap_offset o1 o2)
     | LMem (_, _) -> (||) va (offset_addr_taken o1))
  | LMem (_, _) ->
    (match lv2 with
     | LVar (_, va, o) -> (||) va (offset_addr_taken o)
     | LMem (_, _) -> true)

type bit_field_desc = { bf_id : Zarith_shim.z; bf_off : Zarith_shim.z;
                        bf_width : Zarith_shim.z; bf_typ_bits : Zarith_shim.z;
                        bf_is_bitfield : bool; bf_volatile : bool;
                        bf_elem_bits : Zarith_shim.z;
                        bf_array_len : Zarith_shim.z }

type matched_offset =
| MField of Zarith_shim.z * bool
| MFieldIndex of Zarith_shim.z * Zarith_shim.z * bool

(** val offset_matches_verified : Zarith_shim.z -> bit_field_desc -> bool **)

let offset_matches_verified req_size f =
  if f.bf_is_bitfield
  then Zarith_shim.z_eqb req_size f.bf_width
  else Zarith_shim.z_eqb req_size f.bf_typ_bits

(** val find_offset_verified :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let rec find_offset_verified fields offset req_size =
  match fields with
  | [] -> None
  | f :: rest ->
    if (||) (Zarith_shim.z_ltb offset f.bf_off)
         (Zarith_shim.z_leb (Zarith_shim.z_add f.bf_off f.bf_width) offset)
    then find_offset_verified rest offset req_size
    else let rem = Zarith_shim.z_sub offset f.bf_off in
         if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_array_len)
              (Zarith_shim.z_ltb Zarith_shim.z_zero f.bf_elem_bits)
         then let idx = Zarith_shim.z_fdiv rem f.bf_elem_bits in
              if (&&)
                   ((&&)
                     ((&&)
                       ((&&)
                         (Zarith_shim.z_eqb
                           (Zarith_shim.z_fmod rem f.bf_elem_bits)
                           Zarith_shim.z_zero)
                         (Zarith_shim.z_leb Zarith_shim.z_zero idx))
                       (Zarith_shim.z_ltb idx f.bf_array_len))
                     (Zarith_shim.z_eqb req_size f.bf_elem_bits))
                   (Zarith_shim.z_leb (Zarith_shim.z_add rem req_size)
                     f.bf_width)
              then Some (MFieldIndex (f.bf_id, idx, f.bf_volatile))
              else find_offset_verified rest offset req_size
         else if (&&)
                   ((&&) (Zarith_shim.z_eqb rem Zarith_shim.z_zero)
                     (offset_matches_verified req_size f))
                   (Zarith_shim.z_leb req_size f.bf_width)
              then Some (MField (f.bf_id, f.bf_volatile))
              else find_offset_verified rest offset req_size

type sg_status = { sg_is_root : bool; sg_root : node_id }

type sg_state = node_id -> sg_status

(** val sg_upd : sg_state -> node_id -> sg_status -> sg_state **)

let sg_upd st v s x =
  if Zarith_shim.z_eqb x v then s else st x

(** val has_diff_pred_root : cfg_edge list -> sg_state -> node_id -> bool **)

let rec has_diff_pred_root edges st v =
  match edges with
  | [] -> false
  | c :: rest ->
    let (u, w) = c in
    (||)
      ((&&) (Zarith_shim.z_eqb w v)
        (negb (Zarith_shim.z_eqb (st u).sg_root (st v).sg_root)))
      (has_diff_pred_root rest st v)

(** val sg_update_vertex :
    cfg_edge list -> sg_state -> node_id -> sg_state * bool **)

let sg_update_vertex edges st v =
  if (&&) (negb (st v).sg_is_root) (has_diff_pred_root edges st v)
  then ((sg_upd st v { sg_is_root = true; sg_root = v }), true)
  else (st, false)

(** val sg_pass :
    cfg_edge list -> node_id list -> sg_state -> sg_state * bool **)

let rec sg_pass edges order st =
  match order with
  | [] -> (st, false)
  | v :: rest ->
    let (st1, ch1) = sg_update_vertex edges st v in
    let (st2, ch2) = sg_pass edges rest st1 in (st2, ((||) ch1 ch2))

(** val sg_fixpoint :
    int -> cfg_edge list -> node_id list -> sg_state -> sg_state **)

let rec sg_fixpoint fuel edges order st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> st)
    (fun fuel' ->
    let (st', changed) = sg_pass edges order st in
    if changed then sg_fixpoint fuel' edges order st' else st')
    fuel

(** val service_graph_compute_verified :
    cfg_edge list -> node_id list -> sg_state -> sg_state **)

let service_graph_compute_verified edges order init =
  sg_fixpoint (Stdlib.succ (length order)) edges order init

type exn_ty = Zarith_shim.z

type handler_lbl = Zarith_shim.z

(** val lBL_RET : handler_lbl **)

let lBL_RET =
  Zarith_shim.z_zero

type catch_frame = { cf_typed : (exn_ty * handler_lbl) list;
                     cf_catch_all : handler_lbl option }

type handler_stack = catch_frame list

type throw_stmt =
| ThrowVal of exn_ty
| ThrowRethrow

(** val assoc_exn :
    exn_ty -> (exn_ty * handler_lbl) list -> handler_lbl option **)

let rec assoc_exn ty = function
| [] -> None
| p :: rest ->
  let (t, lbl) = p in
  if Zarith_shim.z_eqb ty t then Some lbl else assoc_exn ty rest

(** val effective_exn_ty : exn_ty -> throw_stmt -> exn_ty **)

let effective_exn_ty active_ty = function
| ThrowVal t -> t
| ThrowRethrow -> active_ty

(** val exn_dispatch_stack : handler_stack -> exn_ty -> handler_lbl **)

let rec exn_dispatch_stack stack eff_ty =
  match stack with
  | [] -> lBL_RET
  | f :: rest ->
    (match assoc_exn eff_ty f.cf_typed with
     | Some lbl -> lbl
     | None ->
       (match f.cf_catch_all with
        | Some lbl -> lbl
        | None -> exn_dispatch_stack rest eff_ty))

(** val exn_dispatch_verified :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let exn_dispatch_verified stack active_ty th =
  exn_dispatch_stack stack (effective_exn_ty active_ty th)

type dep_zone =
| DepZone of zone
| DepTop

(** val dep_zone_join : dep_zone -> dep_zone -> dep_zone **)

let dep_zone_join d1 d2 =
  match d1 with
  | DepZone z1 ->
    (match d2 with
     | DepZone z2 -> DepZone (app z1 z2)
     | DepTop -> DepTop)
  | DepTop -> DepTop

type dep_summary = { ds_zone : dep_zone; ds_alloc : bool }

(** val dep_empty : dep_summary **)

let dep_empty =
  { ds_zone = (DepZone []); ds_alloc = false }

(** val dep_join : dep_summary -> dep_summary -> dep_summary **)

let dep_join d1 d2 =
  { ds_zone = (dep_zone_join d1.ds_zone d2.ds_zone); ds_alloc =
    ((||) d1.ds_alloc d2.ds_alloc) }

type logic_label =
| LHere
| LPre
| LPost
| LOld
| LStmt of Zarith_shim.z

type acsl_term =
| ATConst of Zarith_shim.z
| ATLval of loc_id * Zarith_shim.z
| ATAdd of acsl_term * acsl_term
| ATApp of logic_label list * acsl_term_list
and acsl_term_list =
| ATNil
| ATCons of acsl_term * acsl_term_list

type acsl_pred =
| APEq of acsl_term * acsl_term
| APAnd of acsl_pred * acsl_pred
| APValid of logic_label * acsl_term

(** val logic_deps_term_verified : acsl_term -> dep_summary **)

let rec logic_deps_term_verified = function
| ATConst _ -> dep_empty
| ATLval (b, off) ->
  { ds_zone = (DepZone ({ br_base = b; br_lo = off; br_hi =
    (Zarith_shim.z_add off Zarith_shim.z_one) } :: [])); ds_alloc = false }
| ATAdd (t1, t2) ->
  dep_join (logic_deps_term_verified t1) (logic_deps_term_verified t2)
| ATApp (lbls, args) ->
  (match lbls with
   | [] -> logic_deps_terms_verified args
   | _ :: _ -> { ds_zone = DepTop; ds_alloc = true })

(** val logic_deps_terms_verified : acsl_term_list -> dep_summary **)

and logic_deps_terms_verified = function
| ATNil -> dep_empty
| ATCons (h, r) ->
  dep_join (logic_deps_term_verified h) (logic_deps_terms_verified r)

(** val logic_deps_pred_verified : acsl_pred -> dep_summary **)

let rec logic_deps_pred_verified = function
| APEq (t1, t2) ->
  dep_join (logic_deps_term_verified t1) (logic_deps_term_verified t2)
| APAnd (p1, p2) ->
  dep_join (logic_deps_pred_verified p1) (logic_deps_pred_verified p2)
| APValid (_, ptr) ->
  dep_join (logic_deps_term_verified ptr) { ds_zone = (DepZone []); ds_alloc =
    true }

(** val loop_annot_target_verified :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let loop_annot_target_verified loop_sid = function
| [] -> KOk loop_sid
| b :: _ -> KOk b

(** val resolve_contract_label_verified :
    bool -> logic_label -> logic_label ksa_res **)

let resolve_contract_label_verified in_ensures = function
| LPre -> KOk LOld
| LPost -> KOk (if in_ensures then LHere else LPost)
| x -> KOk x

type c_stmt =
| CSAssign of Zarith_shim.z
| CSBreak
| CSGoto of Zarith_shim.z
| CSBlock of c_block
| CSIf of Zarith_shim.z * c_block * c_block
| CSIfGhostElse of Zarith_shim.z * c_block * c_block
| CSLoop of bool * Zarith_shim.z * c_block
and c_block =
| CBNil
| CBCons of c_stmt * c_block

(** val block_has_dangling_else : c_block -> bool **)

let rec block_has_dangling_else = function
| CBNil -> false
| CBCons (s, rest) ->
  (match rest with
   | CBNil -> stmt_has_dangling_else s
   | CBCons (_, _) -> false)

(** val stmt_has_dangling_else : c_stmt -> bool **)

and stmt_has_dangling_else = function
| CSBlock blk -> block_has_dangling_else blk
| CSIf (_, t, e) ->
  (match t with
   | CBNil -> true
   | CBCons (s0, rest) ->
     (match s0 with
      | CSGoto _ ->
        (match rest with
         | CBNil -> true
         | CBCons (_, _) ->
           (match e with
            | CBNil -> true
            | CBCons (s2, rest1) ->
              (match s2 with
               | CSGoto _ ->
                 (match rest1 with
                  | CBNil -> true
                  | CBCons (_, _) -> block_has_dangling_else e)
               | _ -> block_has_dangling_else e)))
      | _ ->
        (match e with
         | CBNil -> true
         | CBCons (s1, rest0) ->
           (match s1 with
            | CSGoto _ ->
              (match rest0 with
               | CBNil -> true
               | CBCons (_, _) -> block_has_dangling_else e)
            | _ -> block_has_dangling_else e))))
| CSIfGhostElse (_, _, _) -> true
| CSLoop (_, _, body) -> block_has_dangling_else body
| _ -> false

type c_tok =
| CTAssign of Zarith_shim.z
| CTBreak
| CTGoto of Zarith_shim.z
| CTLBrace
| CTRBrace
| CTIf of Zarith_shim.z
| CTElse
| CTGhostElse
| CTLoop of bool * Zarith_shim.z

(** val print_c_stmt_with : (c_block -> bool) -> c_stmt -> c_tok list **)

let rec print_c_stmt_with de_fn = function
| CSAssign v -> (CTAssign v) :: []
| CSBreak -> CTBreak :: []
| CSGoto l -> (CTGoto l) :: []
| CSBlock blk ->
  CTLBrace :: (app (print_c_stmts_with de_fn blk) (CTRBrace :: []))
| CSIf (c, t, e) ->
  (match e with
   | CBNil -> (CTIf c) :: (print_c_branch_with de_fn false t)
   | CBCons (_, _) ->
     (CTIf
       c) :: (app (print_c_branch_with de_fn true t)
               (app (CTElse :: []) (print_c_branch_with de_fn false e))))
| CSIfGhostElse (c, t, ge) ->
  (CTIf
    c) :: (app (print_c_branch_with de_fn true t)
            (app (CTGhostElse :: []) (print_c_branch_with de_fn false ge)))
| CSLoop (is_for, c, body) ->
  (CTLoop (is_for, c)) :: (print_c_branch_with de_fn false body)

(** val print_c_stmts_with : (c_block -> bool) -> c_block -> c_tok list **)

and print_c_stmts_with de_fn = function
| CBNil -> []
| CBCons (s, rest) ->
  app (print_c_stmt_with de_fn s) (print_c_stmts_with de_fn rest)

(** val print_c_branch_with :
    (c_block -> bool) -> bool -> c_block -> c_tok list **)

and print_c_branch_with de_fn in_then = function
| CBNil -> CTLBrace :: (CTRBrace :: [])
| CBCons (s1, rest) ->
  (match rest with
   | CBNil ->
     (match s1 with
      | CSBlock b ->
        CTLBrace :: (CTLBrace :: (app (print_c_stmts_with de_fn b)
                                   (CTRBrace :: (CTRBrace :: []))))
      | _ ->
        if in_then
        then if de_fn (CBCons (s1, CBNil))
             then CTLBrace :: (app (print_c_stmt_with de_fn s1)
                                (CTRBrace :: []))
             else print_c_stmt_with de_fn s1
        else print_c_stmt_with de_fn s1)
   | CBCons (s2, sr) ->
     CTLBrace :: (app (print_c_stmt_with de_fn s1)
                   (app (print_c_stmt_with de_fn s2)
                     (app (print_c_stmts_with de_fn sr) (CTRBrace :: [])))))

(** val print_c_stmt : c_stmt -> c_tok list **)

let print_c_stmt s =
  print_c_stmt_with block_has_dangling_else s

type ltype =
| LTInt
| LTInteger
| LTReal
| LTBool
| LTSet

(** val ltype_eqb : ltype -> ltype -> bool **)

let ltype_eqb t1 t2 =
  match t1 with
  | LTInt -> (match t2 with
              | LTInt -> true
              | _ -> false)
  | LTInteger -> (match t2 with
                  | LTInteger -> true
                  | _ -> false)
  | LTReal -> (match t2 with
               | LTReal -> true
               | _ -> false)
  | LTBool -> (match t2 with
               | LTBool -> true
               | _ -> false)
  | LTSet -> (match t2 with
              | LTSet -> true
              | _ -> false)

(** val should_print_coerce : bool -> ltype -> ltype -> bool **)

let should_print_coerce dbg ty t_ty =
  (||) (negb (ltype_eqb ty t_ty)) dbg

type lt_binop =
| LBAdd
| LBDiv
| LBBitOr

type lterm =
| LTConst of Zarith_shim.z
| LTVar of Zarith_shim.z * ltype
| LTBin of lt_binop * lterm * lterm
| LTApp of bool * Zarith_shim.z * lterm
| LTCoerce of ltype * lterm

(** val lterm_type : lterm -> ltype **)

let rec lterm_type = function
| LTVar (_, ty) -> ty
| LTBin (op, e1, e2) ->
  (match op with
   | LBBitOr -> LTInteger
   | _ ->
     if (||) (ltype_eqb (lterm_type e1) LTReal)
          (ltype_eqb (lterm_type e2) LTReal)
     then LTReal
     else LTInteger)
| LTCoerce (ty, _) -> ty
| _ -> LTInteger

(** val lPREC_ATOM : Zarith_shim.z **)

let lPREC_ATOM =
  Zarith_shim.z_zero

(** val lPREC_CAST : Zarith_shim.z **)

let lPREC_CAST =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))

(** val lPREC_DIV : Zarith_shim.z **)

let lPREC_DIV =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val lPREC_ADD : Zarith_shim.z **)

let lPREC_ADD =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val lPREC_COMP : Zarith_shim.z **)

let lPREC_COMP =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val lPREC_BITOR : Zarith_shim.z **)

let lPREC_BITOR =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))

(** val lt_binop_prec : lt_binop -> Zarith_shim.z **)

let lt_binop_prec = function
| LBAdd -> lPREC_ADD
| LBDiv -> lPREC_DIV
| LBBitOr -> lPREC_BITOR

(** val lterm_prec : lterm -> Zarith_shim.z **)

let lterm_prec = function
| LTBin (op, _, _) -> lt_binop_prec op
| LTCoerce (_, _) -> lPREC_CAST
| _ -> lPREC_ATOM

(** val lterm_printed_prec : bool -> lterm -> Zarith_shim.z **)

let rec lterm_printed_prec dbg t = match t with
| LTCoerce (ty, e) ->
  if should_print_coerce dbg ty (lterm_type e)
  then lPREC_CAST
  else lterm_printed_prec dbg e
| _ -> lterm_prec t

type lt_tok =
| LTTConst of Zarith_shim.z
| LTTVar of Zarith_shim.z
| LTTApp of bool * Zarith_shim.z
| LTTCast of ltype
| LTTBin of lt_binop
| LTTLParen
| LTTRParen

(** val wrap_lt_parens : bool -> lt_tok list -> lt_tok list **)

let wrap_lt_parens need ts =
  if need then app (LTTLParen :: []) (app ts (LTTRParen :: [])) else ts

(** val print_lterm_raw : bool -> lterm -> lt_tok list **)

let rec print_lterm_raw dbg = function
| LTConst v -> (LTTConst v) :: []
| LTVar (id, _) -> (LTTVar id) :: []
| LTBin (op, e1, e2) ->
  let p = lt_binop_prec op in
  app
    (wrap_lt_parens
      (Zarith_shim.z_leb (Zarith_shim.z_add p Zarith_shim.z_one)
        (lterm_printed_prec dbg e1))
      (print_lterm_raw dbg e1))
    (app ((LTTBin op) :: [])
      (wrap_lt_parens (Zarith_shim.z_leb p (lterm_printed_prec dbg e2))
        (print_lterm_raw dbg e2)))
| LTApp (ov, fn, arg) ->
  app ((LTTApp (ov, fn)) :: (LTTLParen :: []))
    (app (print_lterm_raw dbg arg) (LTTRParen :: []))
| LTCoerce (ty, e) ->
  if should_print_coerce dbg ty (lterm_type e)
  then (LTTCast
         ty) :: (wrap_lt_parens
                  (Zarith_shim.z_leb
                    (Zarith_shim.z_add lPREC_CAST Zarith_shim.z_one)
                    (lterm_printed_prec dbg e))
                  (print_lterm_raw dbg e))
  else print_lterm_raw dbg e

type stmt_meta = { sm_labels : Zarith_shim.z list;
                   sm_attrs : Zarith_shim.z list; sm_has_code_annot : 
                   bool; sm_has_contract : bool; sm_is_ghost : bool }

type annot_stmt =
| ASGoto of stmt_meta * Zarith_shim.z
| ASAssign of stmt_meta * Zarith_shim.z
| ASIf of stmt_meta * Zarith_shim.z * annot_block * annot_block * bool
and annot_block =
| ABNil
| ABCons of annot_stmt * annot_block

(** val annot_stmt_meta : annot_stmt -> stmt_meta **)

let annot_stmt_meta = function
| ASGoto (m, _) -> m
| ASAssign (m, _) -> m
| ASIf (m, _, _, _, _) -> m

(** val meta_has_spec : stmt_meta -> bool **)

let meta_has_spec m =
  (||) ((||) m.sm_has_code_annot m.sm_has_contract) m.sm_is_ghost

(** val may_be_skipped : annot_stmt -> bool **)

let may_be_skipped s =
  let m = annot_stmt_meta s in
  (match m.sm_labels with
   | [] ->
     (match m.sm_attrs with
      | [] -> negb (meta_has_spec m)
      | _ :: _ -> false)
   | _ :: _ -> false)

(** val is_elidable_goto : Zarith_shim.z -> bool -> annot_block -> bool **)

let is_elidable_goto next_id print_as_is blk =
  if print_as_is
  then false
  else (match blk with
        | ABNil -> false
        | ABCons (s, rest) ->
          (match s with
           | ASGoto (_, tgt) ->
             (match rest with
              | ABNil ->
                (&&) (Zarith_shim.z_eqb tgt next_id) (may_be_skipped s)
              | ABCons (_, _) -> false)
           | _ -> false))

(** val elide_if_goto_with :
    (Zarith_shim.z -> bool -> annot_block -> bool) -> Zarith_shim.z -> bool ->
    annot_stmt -> annot_stmt **)

let elide_if_goto_with elide_fn next_id print_as_is s = match s with
| ASIf (m, c, t, e, ghost_else) ->
  if elide_fn next_id print_as_is e
  then ASIf (m, c, t, ABNil, false)
  else if (&&) (negb ghost_else) (elide_fn next_id print_as_is t)
       then ASIf (m, (Zarith_shim.z_opp c), e, ABNil, false)
       else ASIf (m, c, t, e, ghost_else)
| _ -> s

(** val elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let elide_if_goto =
  elide_if_goto_with is_elidable_goto

(** val is_printable_c_char : Zarith_shim.z -> bool **)

let is_printable_c_char b =
  (&&)
    ((&&)
      ((&&)
        (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))) b)
        (Zarith_shim.z_leb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))
      (negb
        (Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))))
    (negb
      (Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))))))))

(** val encode_c_byte_octal : Zarith_shim.z -> bstring **)

let encode_c_byte_octal b =
  if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) :: [])
  else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one))))))
       then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) :: [])
       else if Zarith_shim.z_eqb b (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p Zarith_shim.z_one)))
            then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))))) :: [])
            else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                      (Zarith_shim.z_2p Zarith_shim.z_one)))
                 then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        (Zarith_shim.z_2p
                        Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                        Zarith_shim.z_one)))))) :: [])
                 else if Zarith_shim.z_eqb b (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           Zarith_shim.z_one)))
                      then (Zarith_shim.z_2p (Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p
                             (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                             (Zarith_shim.z_2p (Zarith_shim.z_2p1
                             (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: [])
                      else if is_printable_c_char b
                           then b :: []
                           else (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                  Zarith_shim.z_one)))))) :: ((Zarith_shim.z_add
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p
                                                                (Zarith_shim.z_2p1
                                                                Zarith_shim.z_one)))))
                                                                (Zarith_shim.z_fdiv
                                                                  b
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  (Zarith_shim.z_2p
                                                                  Zarith_shim.z_one)))))))) :: (
                                  (Zarith_shim.z_add (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                    Zarith_shim.z_one)))))
                                    (Zarith_shim.z_fmod
                                      (Zarith_shim.z_fdiv b (Zarith_shim.z_2p
                                        (Zarith_shim.z_2p (Zarith_shim.z_2p
                                        Zarith_shim.z_one))))
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p Zarith_shim.z_one))))) :: (
                                  (Zarith_shim.z_add (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                                    (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                    Zarith_shim.z_one)))))
                                    (Zarith_shim.z_fmod b (Zarith_shim.z_2p
                                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                                      Zarith_shim.z_one))))) :: [])))

(** val encode_c_string : bstring -> bstring **)

let encode_c_string bs =
  flat_map encode_c_byte_octal bs

(** val display_comment : bool -> bool -> bool **)

let display_comment in_ghost keep_comments =
  (&&) (negb in_ghost) keep_comments

(** val tok_unspec_comment : bstring **)

let tok_unspec_comment =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: ((Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))))) :: [])))))))))))))))

(** val tok_lbrace : bstring **)

let tok_lbrace =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) :: []

(** val unspec_seq_open : bool -> bool -> bool -> bstring **)

let unspec_seq_open req_braces in_ghost keep_comments =
  if req_braces
  then if display_comment in_ghost keep_comments
       then tok_unspec_comment
       else tok_lbrace
  else []

(** val needs_lexpr_inner_parens : Zarith_shim.z -> bool **)

let needs_lexpr_inner_parens p =
  Zarith_shim.z_leb lPREC_COMP p

(** val is_ascii_alpha : Zarith_shim.z -> bool **)

let is_ascii_alpha c =
  (||)
    ((&&)
      (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))) c)
      (Zarith_shim.z_leb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p Zarith_shim.z_one))))))))
    ((&&)
      (Zarith_shim.z_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))))) c)
      (Zarith_shim.z_leb c (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))

(** val is_ascii_digit : Zarith_shim.z -> bool **)

let is_ascii_digit c =
  (&&)
    (Zarith_shim.z_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))) c)
    (Zarith_shim.z_leb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))

(** val is_ident_start : Zarith_shim.z -> bool **)

let is_ident_start c =
  (||) (is_ascii_alpha c)
    (Zarith_shim.z_eqb c (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))

(** val is_ident_cont : Zarith_shim.z -> bool **)

let is_ident_cont c =
  (||) (is_ident_start c) (is_ascii_digit c)

(** val is_valid_acsl_ident : bstring -> bool **)

let is_valid_acsl_ident = function
| [] -> false
| c :: rest -> (&&) (is_ident_start c) (forallb is_ident_cont rest)

(** val needs_quote : bstring -> bool **)

let needs_quote s =
  negb (is_valid_acsl_ident s)

(** val print_acsl_label_with : (bstring -> bool) -> bstring -> bstring **)

let print_acsl_label_with nq s =
  if nq s
  then (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) :: (app (encode_c_string s) ((Zarith_shim.z_2p
                                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                                     Zarith_shim.z_one))))) :: []))
  else s

(** val print_acsl_label : bstring -> bstring **)

let print_acsl_label =
  print_acsl_label_with needs_quote

type named_pred =
| NPRel of Zarith_shim.z list * Zarith_shim.z * Zarith_shim.z
| NPAnd of Zarith_shim.z list * named_pred * named_pred
| NPChain of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

(** val fold_pand_chain : named_pred -> named_pred **)

let fold_pand_chain p = match p with
| NPAnd (names, p1, p2) ->
  (match names with
   | [] ->
     (match p1 with
      | NPRel (names0, a, b1) ->
        (match names0 with
         | [] ->
           (match p2 with
            | NPRel (names1, b2, c) ->
              (match names1 with
               | [] ->
                 if Zarith_shim.z_eqb b1 b2 then NPChain (a, b1, c) else p
               | _ :: _ -> p)
            | _ -> p)
         | _ :: _ -> p)
      | _ -> p)
   | _ :: _ -> p)
| _ -> p

type attrparam =
| APInt of Zarith_shim.z
| APId of Zarith_shim.z
| APCons of Zarith_shim.z * attrparam_list
and attrparam_list =
| APLNil
| APLCons of attrparam * attrparam_list

type ap_tok =
| APTInt of Zarith_shim.z
| APTId of Zarith_shim.z
| APTLParen
| APTRParen
| APTComma

(** val print_attrparam_with : bool -> attrparam -> ap_tok list **)

let rec print_attrparam_with use_comma = function
| APInt n -> (APTInt n) :: []
| APId id -> (APTId id) :: []
| APCons (name, args) ->
  app ((APTId name) :: (APTLParen :: []))
    (app (print_attrparam_list_with use_comma args) (APTRParen :: []))

(** val print_attrparam_list_with : bool -> attrparam_list -> ap_tok list **)

and print_attrparam_list_with use_comma = function
| APLNil -> []
| APLCons (x, rest) ->
  (match rest with
   | APLNil -> print_attrparam_with use_comma x
   | APLCons (_, _) ->
     app (print_attrparam_with use_comma x)
       (app (if use_comma then APTComma :: [] else [])
         (print_attrparam_list_with use_comma rest)))

(** val print_attrparam : attrparam -> ap_tok list **)

let print_attrparam =
  print_attrparam_with true

(** val assoc_sg_lookup :
    node_id -> (node_id * sg_status) list -> sg_status **)

let rec assoc_sg_lookup k = function
| [] -> { sg_is_root = false; sg_root = k }
| p :: tl ->
  let (id, st) = p in
  if Zarith_shim.z_eqb k id then st else assoc_sg_lookup k tl

(** val api_var_scanf_arg_dir : scanf_spec -> arg_dir **)

let api_var_scanf_arg_dir =
  scanf_arg_dir

(** val api_var_infer_scanf_spec :
    var_ctype -> (var_ctype * arg_dir) ksa_res **)

let api_var_infer_scanf_spec =
  infer_scanf_spec_from_arg

(** val api_var_static_string : global_format_var -> bstring option **)

let api_var_static_string =
  static_string

(** val api_var_printf_s_precond_plan : precision_spec -> var_acsl_plan **)

let api_var_printf_s_precond_plan =
  printf_s_precond_plan

(** val api_var_parse_precision_literal :
    Zarith_shim.z -> precision_spec ksa_res **)

let api_var_parse_precision_literal =
  parse_precision_literal

(** val api_var_scanf_init_plan :
    bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
    option * Zarith_shim.z **)

let api_var_scanf_init_plan =
  scanf_init_plan

(** val api_var_buffer_get : bstring -> int -> Zarith_shim.z * int **)

let api_var_buffer_get =
  buffer_get

(** val api_var_parse_scanset : bstring -> int -> (bstring * int) ksa_res **)

let api_var_parse_scanset =
  parse_scanset

(** val api_var_format_of_ikind :
    c_int_kind -> (length_modifier * printf_conv) ksa_res **)

let api_var_format_of_ikind =
  format_of_ikind

(** val api_var_va_start_find_vpar : va_formal list -> va_formal ksa_res **)

let api_var_va_start_find_vpar =
  va_start_find_vpar

(** val api_var_type_int_lm :
    length_modifier -> scanf_conv -> c_int_kind option **)

let api_var_type_int_lm =
  type_int_lm

(** val api_var_funptr_compat :
    vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
    ksa_res **)

let api_var_funptr_compat =
  funptr_compat

(** val api_ana_may_overlap_lval : lval -> lval -> bool **)

let api_ana_may_overlap_lval =
  may_overlap_lval_verified

(** val api_ana_find_offset :
    bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
    option **)

let api_ana_find_offset =
  find_offset_verified

(** val api_ana_service_graph_compute :
    cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
    sg_status **)

let api_ana_service_graph_compute edges order init_list query =
  service_graph_compute_verified edges order (fun v ->
    assoc_sg_lookup v init_list) query

(** val api_ana_exn_dispatch :
    handler_stack -> exn_ty -> throw_stmt -> handler_lbl **)

let api_ana_exn_dispatch =
  exn_dispatch_verified

(** val api_ana_logic_deps_pred : acsl_pred -> dep_summary **)

let api_ana_logic_deps_pred =
  logic_deps_pred_verified

(** val api_ana_loop_annot_target :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res **)

let api_ana_loop_annot_target =
  loop_annot_target_verified

(** val api_ana_resolve_contract_label :
    bool -> logic_label -> logic_label ksa_res **)

let api_ana_resolve_contract_label =
  resolve_contract_label_verified

(** val api_print_c_stmt : c_stmt -> c_tok list **)

let api_print_c_stmt =
  print_c_stmt

(** val api_print_lterm : bool -> lterm -> lt_tok list **)

let api_print_lterm =
  print_lterm_raw

(** val api_elide_if_goto :
    Zarith_shim.z -> bool -> annot_stmt -> annot_stmt **)

let api_elide_if_goto =
  elide_if_goto

(** val api_encode_c_string : bstring -> bstring **)

let api_encode_c_string =
  encode_c_string

(** val api_unspec_seq_open : bool -> bool -> bool -> bstring **)

let api_unspec_seq_open =
  unspec_seq_open

(** val api_needs_lexpr_inner_parens : Zarith_shim.z -> bool **)

let api_needs_lexpr_inner_parens =
  needs_lexpr_inner_parens

(** val api_print_acsl_label : bstring -> bstring **)

let api_print_acsl_label =
  print_acsl_label

(** val api_fold_pand_chain : named_pred -> named_pred **)

let api_fold_pand_chain =
  fold_pand_chain

(** val api_print_attrparam : attrparam -> ap_tok list **)

let api_print_attrparam =
  print_attrparam
