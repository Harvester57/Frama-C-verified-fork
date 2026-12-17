(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
module Ksa = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq

(* Print a warning message when an undefined behavior may occurs in an
   unspecified sequence, i.e. two writes or a write and a read. See full
   doc in .mli. *)
let ksa_may_overlap_lval lv1 lv2 =
  Ksa.api_ana_may_overlap_lval lv1 lv2

let check_sequences file =
  let field_id_of f =
    let fields = Option.value ~default:[] f.fcomp.cfields in
    let rec idx n = function
      | [] -> n
      | hd :: tl -> if String.equal hd.fname f.fname then n else idx (n + 1) tl
    in
    Z.of_int (f.fcomp.ckey * 1024 + idx 0 fields)
  in
  let union_peer_has_addrof f =
    if f.fcomp.cstruct then false
    else
      List.exists
        (fun peer -> peer.faddrof)
        (Option.value ~default:[] f.fcomp.cfields)
  in
  let rec ksa_offset_of = function
    | NoOffset -> Ksa.ONoOffset
    | Field (f, rest) ->
      Ksa.OField
        (field_id_of f, f.fcomp.cstruct, f.faddrof, union_peer_has_addrof f, ksa_offset_of rest)
    | Index (i, rest) ->
      let idx =
        match Cil.constFoldToInt i with
        | Some c -> c
        | None -> Z.of_int (-1)
      in
      Ksa.OIndex (idx, ksa_offset_of rest)
  in
  let ksa_lval_of (base, offs) =
    match base with
    | Mem _ -> Ksa.LMem (Z.zero, ksa_offset_of offs)
    | Var v -> Ksa.LVar (Z.of_int v.vid, v.vaddrof, ksa_offset_of offs)
  in
  (* checks whether two lval may overlap, routed through Kernel_stdlib_aux_core_rocq *)
  let may_overlap_lval lv1 lv2 =
    ksa_may_overlap_lval (ksa_lval_of lv1) (ksa_lval_of lv2)
  in
  (* checks whether some element of the first list may overlap with some
     element of the second one. *)
  let may_overlap l1 l2 =
    List.product_fold (fun f e1 e2 -> f || may_overlap_lval e1 e2)
      false l1 l2
  in
  let check_unspec = object
    inherit Cil.nopCilVisitor
    method! vstmt s =
      (match s.skind with
       | UnspecifiedSequence [] | UnspecifiedSequence [ _ ] -> ()
       | UnspecifiedSequence seq ->
         (* We have more than one side-effect in an unspecified sequence.
            For each statement, we check whether its side effects may overlap
            with the others, or with the reads. *)
         let my_stmt_print = object(self)
           inherit Cil_printer.extensible_printer () as super
           method! stmt fmt = function
             | {skind = UnspecifiedSequence seq } ->
               Pretty_utils.pp_list ~sep:"@\n"
                 (fun fmt (s,m,w,r,_) ->
                    Format.fprintf fmt
                      "/*@ %t%a@ <-@ %a@ */@\n%a"
                      (fun fmt -> if (Kernel.debug_atleast 2) then
                          Pretty_utils.pp_list
                            ~pre:"@[("
                            ~suf:")@]"
                            ~sep:"@ "
                            self#lval fmt m)
                      (Pretty_utils.pp_list ~sep:"@ " self#lval) w
                      (Pretty_utils.pp_list ~sep:"@ " self#lval) r
                      self#stmt s)
                 fmt
                 seq
             | s -> super#stmt fmt s
         end in
         (* when checking for overlaps, we do not consider temporaries
            introduced by the normalization. In other words,
            we assume that the normalization itself is correct. *)
         let remove_mod m l =
           List.filter
             (fun x -> not (List.exists (Cil_datatype.Lval.equal x) m)) l
         in
         (* l1 contains two lists: the first one is the temporaries we
            do not want to consider, the second one are locations that
            are read by a given statement. l2 contains locations that are
            written by another statement. *)
         let may_overlap_modified l1 l2 =
           List.fold_left
             (fun flag (m,r) -> flag || may_overlap (remove_mod m l2) r)
             false l1
         in
         let warn,_,_ =
           List.fold_left
             (fun ((warn,writes,reads) as res) (_,m,w,r,_) ->
                (* the accumulator contains the lists of written
                   and read locations from the previous statements.
                   We check for overlapping between the following pairs:
                   - w vs writes
                   - r vs writes (modulo temporaries m as explained above).
                   - reads vs w (id. )
                     As soon as we have identified a potential overlap, we
                     output the whole unspecified sequence.
                *)
                if warn then res else begin
                  let new_writes = w @ writes in
                  let new_reads = (m,r)::reads in
                  let new_warn =
                    warn || may_overlap writes w ||
                    may_overlap (remove_mod m writes) r ||
                    may_overlap_modified reads w
                  in
                  new_warn,new_writes,new_reads
                end)
             (false, [], []) seq
         in
         if warn then
           Kernel.warning ~current:true ~once:true
             "Unspecified sequence with side effect:@\n%a@\n"
             (my_stmt_print#without_annot my_stmt_print#stmt) s
       | _ -> ());
      Cil.DoChildren

    method! vinst _ = Cil.SkipChildren
    method! vexpr _ = Cil.SkipChildren
    method! vlval _ = Cil.SkipChildren
    method! vtype _ = Cil.SkipChildren
    method! vspec _ = Cil.SkipChildren
    method! vcode_annot _ = Cil.SkipChildren
  end
  in
  Cil.visitCilFileFunctions check_unspec file
