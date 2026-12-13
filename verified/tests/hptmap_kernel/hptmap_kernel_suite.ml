(* Comprehensive offline verification, stress-testing, and microbenchmark
   suite for Kernel-Wide Hptmap_core Drop-In (Hptmap / Hptset).

   Covers:
   1. All 4 confirmed live Frama-C Hptmap defects (#416-#419) + 4 paired controls.
   2. Project.copy and Frama-C Project.save / Project.load marshalling + rehash
      (both abstract-key and non-abstract shifting-key Id_Datatype).
   3. Datatype laws (equal, compare total order, hash/id bijectivity, pretty).
   4. GC weak-table & Ephemeron.K1.Bucket retention stress (25,000 transient
      trees across 5 rounds + Gc.full_major / Gc.compact + pinned anchors).
   5. Non-trivial Hptmap & Hptset callbacks (~symmetric:false, ~idempotent:false,
      replace_key, merge Neutral/Absorbing/Traversing, generic_join, inter,
      binary_predicate, fold2_join_heterogeneous, cached_fold, cached_map,
      clear_caches).
   6. Microbenchmark (1% delta join at N=64, 256, 1024, 4096 + find/add/set).

   Outputs JSON report to path given by HPTMAP_SUITE_OUT (or stdout). *)

open Frama_c_kernel

module MakeIdInt (N : sig val name : string end) = struct
  include Datatype.Make (struct
    type t = int
    let name = N.name
    let reprs = [ 0 ]
    let structural_descr = Structural_descr.t_int
    let equal = Int.equal
    let compare = Int.compare
    let hash x = x
    let rehash x = x
    let copy x = x
    let pretty fmt x = Format.fprintf fmt "%d" x
    let mem_project = Datatype.never_any_project
  end)
  let id x = x
end

module IdInt = MakeIdInt (struct let name = "Hptmap_suite.IdInt" end)
module IdIntComp = MakeIdInt (struct let name = "Hptmap_suite.IdIntComp" end)
module IdIntSet = MakeIdInt (struct let name = "Hptmap_suite.IdIntSet" end)
module IdIntInit = MakeIdInt (struct let name = "Hptmap_suite.IdIntInit" end)
module IdIntInitSet = MakeIdInt (struct let name = "Hptmap_suite.IdIntInitSet" end)
module IdIntSmall = MakeIdInt (struct let name = "Hptmap_suite.IdIntSmall" end)
module IdIntXor = MakeIdInt (struct let name = "Hptmap_suite.IdIntXor" end)
module IdIntAnd = MakeIdInt (struct let name = "Hptmap_suite.IdIntAnd" end)

module CompEven = struct
  let empty = false
  let leaf _k v = (v mod 2) = 0
  let compose a b = a || b
end

module CompXor = struct
  let empty = false
  let leaf _k v = (v mod 2) = 0
  let compose a b = a <> b
end

module CompAnd = struct
  let empty = true
  let leaf _k v = v > 0
  let compose a b = a && b
end

module EmptyInfo = struct
  let initial_values = [ [] ]
  let dependencies = []
end

module M = Hptmap.Make (IdInt) (Datatype.Int) (EmptyInfo)
module MC = Hptmap.Make_with_compositional_bool (IdIntComp) (Datatype.Int) (CompEven) (EmptyInfo)
module MXor = Hptmap.Make_with_compositional_bool (IdIntXor) (Datatype.Int) (CompXor) (EmptyInfo)
module MAnd = Hptmap.Make_with_compositional_bool (IdIntAnd) (Datatype.Int) (CompAnd) (EmptyInfo)
module S = Hptset.Make (IdIntSet) (struct let initial_values = [ [] ] let dependencies = [] end)

(* Non-abstract Id_Datatype whose key id shifts on unmarshalling to exercise
   the non-abstract rebuild branch of Hptmap.rehash during Project.load. *)
module ShiftingKey = struct
  type raw = { kid : int; label : string }
  let shift_offset = ref 0

  include Datatype.Make (struct
    type t = raw
    let name = "Hptmap_kernel_suite.ShiftingKey"
    let reprs = [ { kid = 0; label = "" } ]
    open Structural_descr
    let structural_descr = t_record [| p_int; p_string |]
    let equal a b = Int.equal a.kid b.kid
    let compare a b = Int.compare a.kid b.kid
    let hash a = a.kid
    let rehash x = { kid = x.kid + !shift_offset; label = x.label }
    let copy x = { kid = x.kid; label = x.label }
    let pretty fmt x = Format.fprintf fmt "%s#%d" x.label x.kid
    let mem_project = Datatype.never_any_project
  end)

  let id x = x.kid
  let make kid label = { kid; label }
end

module MShift = Hptmap.Make (ShiftingKey) (Datatype.Int) (EmptyInfo)

module SavedMapState = State_builder.Ref (M) (struct
  let name = "Hptmap_kernel_suite.SavedMapState"
  let dependencies = []
  let default () = M.empty
end)

module SavedCompState = State_builder.Ref (MC) (struct
  let name = "Hptmap_kernel_suite.SavedCompState"
  let dependencies = []
  let default () = MC.empty
end)

module SavedSetState = State_builder.Ref (S) (struct
  let name = "Hptmap_kernel_suite.SavedSetState"
  let dependencies = []
  let default () = S.empty
end)

module SavedShiftState = State_builder.Ref (MShift) (struct
  let name = "Hptmap_kernel_suite.SavedShiftState"
  let dependencies = []
  let default () = MShift.empty
end)

module SavedXorState = State_builder.Ref (MXor) (struct
  let name = "Hptmap_kernel_suite.SavedXorState"
  let dependencies = []
  let default () = MXor.empty
end)

module SavedAndState = State_builder.Ref (MAnd) (struct
  let name = "Hptmap_kernel_suite.SavedAndState"
  let dependencies = []
  let default () = MAnd.empty
end)

type check_result = {
  id : string;
  passed : bool;
  detail : string;
}

let json_escape s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c -> Buffer.add_char buf c
  ) s;
  Buffer.contents buf

let check id f =
  try
    let ok, detail = f () in
    { id; passed = ok; detail }
  with exn ->
    { id; passed = false; detail = "exception: " ^ Printexc.to_string exn }

(* ------------------------------------------------------------------------ *)
(* 1. Defect reproducers (#416-#419) and paired controls                    *)
(* ------------------------------------------------------------------------ *)

let test_hpt01_defect () =
  let m0 = M.add 0 10 (M.singleton 1 20) in
  let m1 = M.replace (fun _ -> None) 0 m0 in
  let m2 = M.replace (fun _ -> None) 1 m1 in
  let sing_ok =
    match M.is_singleton m1 with
    | Some (1, 20) -> true
    | _ -> false
  in
  let min_ok =
    try M.min_binding m1 = (1, 20)
    with Not_found -> false
  in
  let eq_sing = m1 == M.singleton 1 20 in
  let empty_ok = M.is_empty m2 && m2 == M.empty in
  let no_inter =
    not (M.symmetric_binary_predicate Hptmap_sig.NoCache M.ExistentialPredicate
           ~decide_fast:M.decide_fast_intersection
           ~decide_one:(fun _ _ -> false)
           ~decide_both:(fun _ _ _ -> true)
           m2 m2)
  in
  let ok = sing_ok && min_ok && eq_sing && empty_ok && no_inter in
  (ok, Printf.sprintf "sing=%b min=%b eq_sing=%b empty=%b no_inter=%b"
     sing_ok min_ok eq_sing empty_ok no_inter)

let test_hpt01_control () =
  let m0 = M.add 0 10 (M.singleton 1 20) in
  let m1 = M.replace (function Some x -> Some (x + 5) | None -> Some 99) 0 m0 in
  let m2 = M.replace (function Some x -> Some x | None -> Some 77) 2 m1 in
  let ok =
    M.cardinal m2 = 3
    && M.find 0 m2 = 15
    && M.find 1 m2 = 20
    && M.find 2 m2 = 77
  in
  (ok, Printf.sprintf "card=%d" (M.cardinal m2))

let test_hpt02_defect () =
  let shape = M.singleton 0 2 in
  let m_idem = M.add 0 10 (M.singleton 2 10) in
  let mod1, r_idem = M.replace_key ~decide:(fun _ v1 v2 -> v1 + v2) shape m_idem in
  let v_idem = M.find 2 r_idem in
  let m_nonsym = M.add 0 100 (M.singleton 2 30) in
  let mod2, r_nonsym = M.replace_key ~decide:(fun _ v1 v2 -> v1 - v2) shape m_nonsym in
  let v_nonsym = M.find 2 r_nonsym in
  let ok = mod1 && v_idem = 20 && mod2 && v_nonsym = 70 in
  (ok, Printf.sprintf "mod1=%b v_idem=%d mod2=%b v_nonsym=%d"
     mod1 v_idem mod2 v_nonsym)

let test_hpt02_control () =
  let m = M.add 0 10 (M.singleton 2 30) in
  let mod_disj, r_disj =
    M.replace_key ~decide:(fun _ v1 v2 -> v1 + v2) (M.singleton 99 100) m
  in
  let mod_move, r_move =
    M.replace_key ~decide:(fun _ v1 v2 -> v1 + v2) (M.singleton 0 5) m
  in
  let ok =
    (not mod_disj) && r_disj == m
    && mod_move && M.cardinal r_move = 2
    && (not (M.mem 0 r_move)) && M.find 5 r_move = 10 && M.find 2 r_move = 30
  in
  (ok, Printf.sprintf "disj_unchanged=%b move_ok=%b" (not mod_disj && r_disj == m) mod_move)

let test_hpt03_defect () =
  let module MInit = Hptmap.Make (IdIntInit) (Datatype.Int) (struct
    let initial_values = [ []; [ (0, 10) ]; [ (0, 10); (1, 20) ]; [ (2, 30); (5, 50); (9, 90) ] ]
    let dependencies = []
  end) in
  let module SInit = Hptset.Make (IdIntInitSet) (struct
    let initial_values = [ []; [ 0; 1; 2 ] ]
    let dependencies = []
  end) in
  let m_a = MInit.add 0 10 (MInit.singleton 1 20) in
  let m_b = MInit.add 1 20 (MInit.singleton 0 10) in
  let s_a = SInit.of_list [ 0; 1; 2 ] in
  let s_b = SInit.of_list [ 2; 0; 1 ] in
  let ok =
    m_a == m_b
    && MInit.cardinal m_a = 2
    && s_a == s_b
    && SInit.cardinal s_a = 3
  in
  (ok, Printf.sprintf "map_phys_eq=%b set_phys_eq=%b" (m_a == m_b) (s_a == s_b))

let test_hpt03_control () =
  let module MSmall = Hptmap.Make (IdIntSmall) (Datatype.Int) (struct
    let initial_values = [ []; [ (7, 70) ] ]
    let dependencies = []
  end) in
  let m = MSmall.singleton 7 70 in
  let ok = MSmall.cardinal m = 1 && MSmall.find 7 m = 70 in
  (ok, Printf.sprintf "card=%d" (MSmall.cardinal m))

let contains_substr hay needle =
  let hl = String.length hay and nl = String.length needle in
  let rec loop i =
    if i + nl > hl then false
    else if String.sub hay i nl = needle then true
    else loop (i + 1)
  in
  loop 0

let test_hpt04_defect () =
  let t1 = MC.singleton 1 10 in
  let t2 = MC.singleton 1 20 in
  try
    MC.comp_prefixes t1 t2;
    (false, "comp_prefixes did not raise Found_prefix")
  with MC.Found_prefix (pref, s1, s2) ->
    let printed1 = Format.asprintf "%a" (MC.pretty_prefix pref) t1 in
    let printed2 = Format.asprintf "%a" (MC.pretty_prefix pref) t2 in
    let fp1 = match MC.find_prefix t1 pref with Some sub -> MC.equal_subtree sub s1 | None -> false in
    let fp2 = match MC.find_prefix t2 pref with Some sub -> MC.equal_subtree sub s2 | None -> false in
    let ok =
      contains_substr printed1 "1 -> 10"
      && contains_substr printed2 "1 -> 20"
      && fp1
      && fp2
    in
    (ok, Printf.sprintf "p1=%S p2=%S fp1=%b fp2=%b"
       printed1 printed2 fp1 fp2)

let test_hpt04_control () =
  let t1 = MC.add 0 10 (MC.singleton 1 20) in
  let t2 = MC.add 0 10 (MC.singleton 1 30) in
  try
    MC.comp_prefixes t1 t2;
    (false, "comp_prefixes did not raise Found_prefix on branches")
  with MC.Found_prefix (pref, s1, _s2) ->
    let printed = Format.asprintf "%a" (MC.pretty_prefix pref) t1 in
    let fp = match MC.find_prefix t1 pref with Some sub -> MC.equal_subtree sub s1 | None -> false in
    let ok =
      contains_substr printed "0 -> 10"
      && contains_substr printed "1 -> 20"
      && fp
    in
    (ok, Printf.sprintf "branch_printed=%S fp=%b" printed fp)

(* ------------------------------------------------------------------------ *)
(* 2. Project.copy and Project.save / Project.load marshalling + rehash     *)
(* ------------------------------------------------------------------------ *)

let test_project_copy_and_marshal () =
  let p_orig =
    try Project.current ()
    with _ ->
      let p = Project.create "hptmap_test_default" in
      Project.set_current p;
      p
  in
  let m0 = List.fold_left (fun acc i -> M.add (i * 3) (i * 11 + 1) acc) M.empty (List.init 40 Fun.id) in
  let mc0 = List.fold_left (fun acc i -> MC.add i (if i = 17 then 42 else 3) acc) MC.empty (List.init 25 Fun.id) in
  let mx0 = List.fold_left (fun acc i -> MXor.add i (if i = 5 || i = 11 || i = 19 then 2 else 3) acc) MXor.empty (List.init 25 Fun.id) in
  let ma0 = List.fold_left (fun acc i -> MAnd.add i (i + 1) acc) MAnd.empty (List.init 20 Fun.id) in
  let s0 = S.of_list (List.init 35 (fun i -> i * 2 + 1)) in
  let ms0 =
    List.fold_left
      (fun acc i -> MShift.add (ShiftingKey.make (i * 5) (Printf.sprintf "k%d" i)) (i * 13) acc)
      MShift.empty (List.init 20 Fun.id)
  in
  SavedMapState.set m0;
  SavedCompState.set mc0;
  SavedXorState.set mx0;
  SavedAndState.set ma0;
  SavedSetState.set s0;
  SavedShiftState.set ms0;

  (* Test Project.copy *)
  let p_copy = Project.create_by_copy ~last:false "hptmap_copy_proj" in
  let copy_ok =
    Project.on p_copy (fun () ->
      let m_c = SavedMapState.get () in
      let mc_c = SavedCompState.get () in
      let mx_c = SavedXorState.get () in
      let ma_c = SavedAndState.get () in
      let s_c = SavedSetState.get () in
      let ms_c = SavedShiftState.get () in
      M.cardinal m_c = 40
      && M.find 27 m_c = 100
      && MC.compositional_bool mc_c = true
      && MXor.compositional_bool mx_c = true
      && MAnd.compositional_bool ma_c = true
      && MAnd.compositional_bool MAnd.empty = true
      && S.cardinal s_c = 35
      && S.mem 19 s_c
      && MShift.cardinal ms_c = 20
      && MShift.find (ShiftingKey.make 15 "k3") ms_c = 39
    ) ()
  in

  (* Test Project.save / Project.load full marshal + unmarshal + rehash *)
  let save_path = Filepath.of_string "/tmp/hptmap_kernel_marshal_test.sav" in
  Project.save save_path;
  ShiftingKey.shift_offset := 1000;
  let p_loaded = Project.load ~name:"hptmap_loaded_proj" save_path in
  ShiftingKey.shift_offset := 0;
  let load_ok =
    Project.on p_loaded (fun () ->
      let m_l = SavedMapState.get () in
      let mc_l = SavedCompState.get () in
      let mx_l = SavedXorState.get () in
      let ma_l = SavedAndState.get () in
      let s_l = SavedSetState.get () in
      let ms_l = SavedShiftState.get () in
      let m_rebuilt = List.fold_left (fun acc i -> M.add (i * 3) (i * 11 + 1) acc) M.empty (List.init 40 Fun.id) in
      let mx_rebuilt = List.fold_left (fun acc i -> MXor.add i (if i = 5 || i = 11 || i = 19 then 2 else 3) acc) MXor.empty (List.init 25 Fun.id) in
      let ma_rebuilt = List.fold_left (fun acc i -> MAnd.add i (i + 1) acc) MAnd.empty (List.init 20 Fun.id) in
      let s_rebuilt = S.of_list (List.init 35 (fun i -> i * 2 + 1)) in
      (* After rehash: unmarshalled abstract-key maps share physical identity with rebuilt maps! *)
      let phys_m = (m_l == m_rebuilt) && (mx_l == mx_rebuilt) && (ma_l == ma_rebuilt) in
      let phys_s = (s_l == s_rebuilt) in
      let comp_ok =
        MC.compositional_bool mc_l = true && MC.id mc_l > 0
        && MXor.compositional_bool mx_l = true && MXor.id mx_l = MXor.id mx_rebuilt
        && MAnd.compositional_bool ma_l = true && MAnd.id ma_l = MAnd.id ma_rebuilt
      in
      (* Non-abstract ShiftingKey had all keys shifted by +1000 during unmarshal & rehashed cleanly! *)
      let shift_ok =
        MShift.cardinal ms_l = 20
        && (not (MShift.mem (ShiftingKey.make 15 "k3") ms_l))
        && MShift.find (ShiftingKey.make 1015 "k3") ms_l = 39
        && MShift.find (ShiftingKey.make 1000 "k0") ms_l = 0
        && MShift.find (ShiftingKey.make 1095 "k19") ms_l = 247
      in
      phys_m && phys_s && comp_ok && shift_ok
    ) ()
  in
  Project.set_current p_orig;
  Project.remove ~project:p_copy ();
  Project.remove ~project:p_loaded ();
  (try Sys.remove "/tmp/hptmap_kernel_marshal_test.sav" with _ -> ());

  (* Cross-project isolation check (mirrors Cil_datatype.Kf.equal):
     keys from two different projects sharing the same id must NEVER be
     compared against each other in the hash-consing table. *)
  let module ProjKey = struct
    type raw = { pid : int; kid : int }
    include Datatype.Make (struct
      include Datatype.Undefined
      type t = raw
      let name = "Hptmap_kernel_suite.ProjKey"
      let reprs = [ { pid = 0; kid = 0 } ]
      let equal a b =
        if a.kid = b.kid && a.pid <> b.pid then
          failwith "cross-project key comparison detected";
        a.kid = b.kid
      let compare a b = Int.compare a.kid b.kid
      let hash a = a.kid
      let mem_project = Datatype.never_any_project
    end)
    let id x = x.kid
  end in
  let module MProj = Hptmap.Make (ProjKey) (Datatype.Int) (EmptyInfo) in
  let p1 = Project.create "hptmap_iso_p1" in
  let p2 = Project.create "hptmap_iso_p2" in
  let m_p1 = Project.on p1 (fun () ->
    MProj.add { ProjKey.pid = 1; kid = 21 } 100
      (MProj.singleton { ProjKey.pid = 1; kid = 22 } 200)) ()
  in
  let m_p2 = Project.on p2 (fun () ->
    MProj.add { ProjKey.pid = 2; kid = 21 } 100
      (MProj.singleton { ProjKey.pid = 2; kid = 22 } 200)) ()
  in
  let iso_ok =
    MProj.cardinal m_p1 = 2 && MProj.cardinal m_p2 = 2
    && MProj.find { ProjKey.pid = 1; kid = 21 } m_p1 = 100
    && MProj.find { ProjKey.pid = 2; kid = 21 } m_p2 = 100
  in
  Project.set_current p_orig;
  Project.remove ~project:p1 ();
  Project.remove ~project:p2 ();
  (copy_ok && load_ok && iso_ok,
   Printf.sprintf "copy_ok=%b load_marshal_rehash_ok=%b cross_project_iso=%b"
     copy_ok load_ok iso_ok)

(* ------------------------------------------------------------------------ *)
(* 3. Datatype laws (equal, compare, hash/id, pretty)                       *)
(* ------------------------------------------------------------------------ *)

let test_datatype_laws () =
  let maps =
    Array.init 32 (fun i ->
      if i = 0 then M.empty
      else
        List.fold_left
          (fun acc j ->
             if ((i lsr (j mod 5)) land 1) = 1 then M.add (j * 7 + (i mod 3)) (j + i) acc
             else acc)
          M.empty (List.init 16 Fun.id))
  in
  let refl = ref true and antisym = ref true and trans = ref true and id_ok = ref true in
  if M.id M.empty <> 0 || M.hash M.empty <> 0 then id_ok := false;
  for i = 0 to Array.length maps - 1 do
    let a = maps.(i) in
    if M.compare a a <> 0 || not (M.equal a a) then refl := false;
    if i > 0 && not (M.is_empty a) && M.id a <= 0 then id_ok := false;
    for j = 0 to Array.length maps - 1 do
      let b = maps.(j) in
      let cab = M.compare a b and cba = M.compare b a in
      if (cab = 0) <> M.equal a b then antisym := false;
      if (cab < 0 && not (cba > 0)) || (cab > 0 && not (cba < 0)) then antisym := false;
      if M.equal a b && M.hash a <> M.hash b then id_ok := false;
      if (not (M.equal a b)) && M.id a = M.id b then id_ok := false;
      for k = 0 to Array.length maps - 1 do
        let c = maps.(k) in
        if cab <= 0 && M.compare b c <= 0 && M.compare a c > 0 then trans := false
      done
    done
  done;
  let pretty_ok =
    let s1 = Format.asprintf "%a" M.pretty maps.(3) in
    let s2 = Format.asprintf "%a" M.pretty_debug maps.(3) in
    String.length s1 > 0 && String.length s2 > 0
  in
  let ok = !refl && !antisym && !trans && !id_ok && pretty_ok in
  (ok, Printf.sprintf "refl=%b antisym=%b trans=%b id_ok=%b pretty=%b"
     !refl !antisym !trans !id_ok pretty_ok)

(* ------------------------------------------------------------------------ *)
(* 4. GC weak-table & Ephemeron.K1.Bucket retention stress                  *)
(* ------------------------------------------------------------------------ *)

let test_gc_ephemeron_stress () =
  (* Build 64 pinned anchor maps for BOTH CompEven (OR) and CompXor (general XOR) *)
  let anchors =
    Array.init 64 (fun i ->
      let m = ref MC.empty in
      for j = 0 to 31 do
        let v = if (i mod 2 = 0) && j = 10 then 2 else 3 + j * 2 in
        m := MC.add ((i * 37) + (j * 3)) v !m
      done;
      !m)
  in
  let xor_anchors =
    Array.init 64 (fun i ->
      let m = ref MXor.empty in
      for j = 0 to 31 do
        let v = if j < (i mod 5) then 2 else 3 + j * 2 in
        m := MXor.add ((i * 41) + (j * 3)) v !m
      done;
      !m)
  in
  let anchor_ids = Array.map MC.id anchors in
  let anchor_comps = Array.map MC.compositional_bool anchors in
  let anchor_cards = Array.map MC.cardinal anchors in
  let xor_ids = Array.map MXor.id xor_anchors in
  let xor_comps = Array.map MXor.compositional_bool xor_anchors in
  let xor_cards = Array.map MXor.cardinal xor_anchors in

  let live_after_round = Array.make 5 0 in
  for round = 0 to 4 do
    for t = 0 to 2499 do
      let base = (round * 1_000_000) + (t * 100) in
      let m = ref MC.empty in
      let mx = ref MXor.empty in
      for j = 0 to 31 do
        m := MC.add (base + j * 2) (t + j) !m;
        mx := MXor.add (base + j * 2 + 1) (t + j) !mx
      done;
      ignore (Sys.opaque_identity (MC.id !m));
      ignore (Sys.opaque_identity (MC.compositional_bool !m));
      ignore (Sys.opaque_identity (MXor.id !mx));
      ignore (Sys.opaque_identity (MXor.compositional_bool !mx))
    done;
    Gc.full_major ();
    Gc.compact ();
    live_after_round.(round) <- (Gc.stat ()).Gc.live_words
  done;

  let anchors_intact = ref true in
  for i = 0 to 63 do
    if MC.id anchors.(i) <> anchor_ids.(i)
       || MC.compositional_bool anchors.(i) <> anchor_comps.(i)
       || MC.cardinal anchors.(i) <> anchor_cards.(i)
       || MXor.id xor_anchors.(i) <> xor_ids.(i)
       || MXor.compositional_bool xor_anchors.(i) <> xor_comps.(i)
       || MXor.cardinal xor_anchors.(i) <> xor_cards.(i)
    then anchors_intact := false
  done;

  (* Round 4 live_words should stay bounded relative to round 0 (no leak) *)
  let w0 = live_after_round.(0) in
  let w4 = live_after_round.(4) in
  let delta = w4 - w0 in
  let no_leak = delta < 500_000 && float_of_int w4 <= float_of_int (max 1 w0) *. 1.35 in
  let ok = !anchors_intact && no_leak in
  (ok, Printf.sprintf "anchors_intact=%b xor_tested=true w0=%d w4=%d delta=%d"
     !anchors_intact w0 w4 delta)

(* ------------------------------------------------------------------------ *)
(* 4b. Canonical subtrees in fold2/binary_predicate + O(log N) comp scaling *)
(* ------------------------------------------------------------------------ *)

let test_canonical_subtrees_and_comp_scaling () =
  let exact_or m = MC.fold (fun _ v acc -> acc || ((v mod 2) = 0)) m false in
  let rebuild_mc m = MC.fold (fun k v acc -> MC.add k v acc) m MC.empty in
  let exact_xor m = MXor.fold (fun _ v acc -> acc <> ((v mod 2) = 0)) m false in
  let rebuild_xor m = MXor.fold (fun k v acc -> MXor.add k v acc) m MXor.empty in

  (* Build maps with multiple branches and shared subtrees *)
  let mc1 =
    List.fold_left (fun acc (k, v) -> MC.add k v acc) MC.empty
      [ (0, 1); (1, 2); (2, 3); (3, 5); (8, 7); (9, 4); (10, 9); (11, 11); (16, 13); (17, 6) ]
  in
  let mc2 =
    List.fold_left (fun acc (k, v) -> MC.add k v acc) MC.empty
      [ (0, 1); (1, 2); (2, 3); (3, 5); (32, 8); (33, 9); (34, 11) ]
  in

  (* 1. fold2_join_heterogeneous: verify canonical ==, id, hash, compositional_bool
        on every subtree passed to ~empty_left / ~empty_right, plus Mem_exec-style
        subtree escape (~empty_right:(fun v -> v)). *)
  let f2_sub_ok = ref true in
  let f2_calls = ref 0 in
  let check_mc_sub sub =
    incr f2_calls;
    let canon = rebuild_mc sub in
    if not (sub == canon
            && MC.equal sub canon
            && MC.id sub = MC.id canon
            && MC.hash sub = MC.hash canon
            && MC.compositional_bool sub = exact_or sub)
    then f2_sub_ok := false
  in
  let f2_check =
    MC.fold2_join_heterogeneous ~cache:Hptmap_sig.NoCache
      ~empty_left:(fun t -> check_mc_sub t; MC.cardinal t)
      ~empty_right:(fun s -> check_mc_sub s; MC.cardinal s)
      ~both:(fun _ _ _ -> 1)
      ~join:( + ) ~empty:0
  in
  ignore (f2_check mc1 mc2);
  ignore (f2_check mc2 mc1);

  (* Mem_exec.diff_base_full_zone pattern: ~empty_right:(fun v -> v) escapes subtree! *)
  let mc_join =
    MC.join ~cache:(Hptmap_sig.PersistentCache "suite_escape_join")
      ~symmetric:true ~idempotent:true ~decide:(fun _ a b -> max a b)
  in
  let escape_diff =
    MC.fold2_join_heterogeneous ~cache:Hptmap_sig.NoCache
      ~empty_left:(fun _ -> MC.empty)
      ~empty_right:(fun v -> v)
      ~both:(fun _ _ _ -> MC.empty)
      ~join:mc_join ~empty:MC.empty
  in
  let escaped = escape_diff mc1 mc2 in
  let escaped_canon = rebuild_mc escaped in
  let escape_ok =
    escaped == escaped_canon
    && MC.id escaped = MC.id escaped_canon
    && MC.hash escaped = MC.hash escaped_canon
    && MC.compositional_bool escaped = exact_or escaped
    && MC.cardinal escaped = 6
  in

  (* Same check for MXor (Comp_general) *)
  let mx1 =
    List.fold_left (fun acc (k, v) -> MXor.add k v acc) MXor.empty
      [ (0, 2); (1, 3); (2, 2); (3, 2); (8, 4); (9, 5); (10, 6) ]
  in
  let mx2 =
    List.fold_left (fun acc (k, v) -> MXor.add k v acc) MXor.empty
      [ (0, 2); (1, 3); (32, 8); (33, 9) ]
  in
  let xor_sub_ok = ref true in
  let f2_xor =
    MXor.fold2_join_heterogeneous ~cache:Hptmap_sig.NoCache
      ~empty_left:(fun t ->
        let c = rebuild_xor t in
        if not (t == c && MXor.compositional_bool t = exact_xor t) then xor_sub_ok := false;
        MXor.cardinal t)
      ~empty_right:(fun s ->
        let c = rebuild_xor s in
        if not (s == c && MXor.compositional_bool s = exact_xor s) then xor_sub_ok := false;
        MXor.cardinal s)
      ~both:(fun _ _ _ -> 1)
      ~join:( + ) ~empty:0
  in
  ignore (f2_xor mx1 mx2);

  (* 2. binary_predicate custom ~decide_fast (Lmap.is_included pattern):
        verify shared subtrees satisfy a == b, and EVERY callback receives exact
        compositional_bool, id, hash, and canonical ==! *)
  let bp_sub_ok = ref true in
  let bp_shared_phys_hits = ref 0 in
  let bp_calls = ref 0 in
  let bp_custom =
    MC.binary_predicate Hptmap_sig.NoCache MC.UniversalPredicate
      ~decide_fast:(fun a b ->
        incr bp_calls;
        let ca = rebuild_mc a and cb = rebuild_mc b in
        if not (a == ca && b == cb
                && MC.id a = MC.id ca && MC.hash a = MC.hash ca
                && MC.id b = MC.id cb && MC.hash b = MC.hash cb
                && MC.compositional_bool a = exact_or a
                && MC.compositional_bool b = exact_or b)
        then bp_sub_ok := false;
        if MC.equal a b then begin
          if a == b then incr bp_shared_phys_hits else bp_sub_ok := false;
          MC.PTrue
        end else MC.PUnknown)
      ~decide_fst:(fun _ _ -> true)
      ~decide_snd:(fun _ _ -> true)
      ~decide_both:(fun _ x y -> x <= y)
  in
  ignore (bp_custom mc1 mc2);
  ignore (bp_custom mc2 mc1);

  (* Also verify CompAnd (empty = true) passes exact MAnd.empty (==) in binary_predicate *)
  let and_empty_ok = ref true in
  let ma1 = List.fold_left (fun acc (k, v) -> MAnd.add k v acc) MAnd.empty [ (1, 1); (2, 2); (8, 3); (9, 4) ] in
  let ma2 = List.fold_left (fun acc (k, v) -> MAnd.add k v acc) MAnd.empty [ (1, 1); (2, 2) ] in
  let bp_and =
    MAnd.binary_predicate Hptmap_sig.NoCache MAnd.UniversalPredicate
      ~decide_fast:(fun a b ->
        if MAnd.is_empty a && not (a == MAnd.empty && MAnd.compositional_bool a = true) then
          and_empty_ok := false;
        if MAnd.is_empty b && not (b == MAnd.empty && MAnd.compositional_bool b = true) then
          and_empty_ok := false;
        if a == b then MAnd.PTrue else MAnd.PUnknown)
      ~decide_fst:(fun _ _ -> true)
      ~decide_snd:(fun _ _ -> true)
      ~decide_both:(fun _ x y -> x = y)
  in
  ignore (bp_and ma1 ma2);
  ignore (bp_and ma2 ma1);

  (* 3. Scaling of MC.add (Make_with_compositional_bool, all-false CompEven)
        against M.add, each building a map of N = 4096 keys.

        What the bound rejects.  When the compositional_bool of a new branch
        is composed in O(1) from those of its two children, MC.add does the
        work of M.add plus one [compose] per node on the insertion path, and
        the ratio stays near 1.  An MC.add that recomputes compositional_bool
        by walking the subtree instead (every leaf is false here, so an OR
        cannot stop early) does O(N) work per insertion and O(N^2) for the
        loop: its ratio grows with N, and at N = 4096 it lies well above 1.80.
        The bound also rejects a constant overhead of MC.add over M.add above
        80%.

        How it is measured.  One loop takes a few milliseconds at most, about
        as long as the share of a processor the scheduler gives a process on a
        loaded machine.  Timed by the wall clock, a loop also counts every
        interval in which the process waited for a processor.  On a shared CI
        runner, with the other checks of the fork assessment running beside
        this suite, one wall-clock sample of each loop put the O(1)
        implementation above the bound, and even the fastest of several
        wall-clock samples depends on which loop happened to run once without
        being preempted.  Each loop is therefore timed by the processor time
        of the process (Sys.time), which does not advance while the process
        waits, and [scale_reps] times, the two loops interleaved with their
        order alternated.  The ratio divides the fastest MC.add loop by the
        fastest M.add loop (not the fastest of the per-repetition ratios,
        which a slowed M.add sample would lower): what processor time still
        picks up from other work, such as cache and memory contention, only
        adds time, so the fastest sample is the closest to the loop's own
        cost, while a slowdown of MC.add itself is in every sample, the
        fastest included.  Each repetition inserts its own odd values, so no
        hash-consed node of an earlier repetition is reused and every leaf
        stays false, and starts after a Gc.full_major outside the timed
        region, so every sample starts from the same heap state. *)
  let n_scale = 4096 in
  let scale_reps = 15 in
  let keys = Array.init n_scale (fun i -> (i * 13) + 1) in
  let time_build add empty rep =
    let base = 2 * n_scale * rep in
    Gc.full_major ();
    let t0 = Sys.time () in
    let m = ref empty in
    for i = 0 to n_scale - 1 do
      m := add keys.(i) (base + (2 * i) + 1) !m
    done;
    let dt = Sys.time () -. t0 in
    (dt, !m)
  in
  let best_plain = ref infinity and best_comp = ref infinity in
  let scale_maps_ok = ref true in
  let run_plain rep =
    let dt, m = time_build M.add M.empty rep in
    if dt < !best_plain then best_plain := dt;
    if M.cardinal m <> n_scale then scale_maps_ok := false
  in
  let run_comp rep =
    let dt, m = time_build MC.add MC.empty rep in
    if dt < !best_comp then best_comp := dt;
    if not (MC.cardinal m = n_scale && MC.compositional_bool m = false) then
      scale_maps_ok := false
  in
  for rep = 0 to scale_reps - 1 do
    if rep mod 2 = 0 then (run_plain rep; run_comp rep)
    else (run_comp rep; run_plain rep)
  done;
  (* The floor only guards against a zero reading of the clock. *)
  let comp_ratio = !best_comp /. max 1e-6 !best_plain in
  let scale_ok = !scale_maps_ok && comp_ratio < 1.80 in

  let ok =
    !f2_sub_ok && !f2_calls > 0 && escape_ok && !xor_sub_ok
    && !bp_sub_ok && !bp_calls > 0 && !bp_shared_phys_hits > 0
    && !and_empty_ok && scale_ok
  in
  (ok, Printf.sprintf
     "f2_sub=%b(calls=%d) escape=%b xor_sub=%b bp_sub=%b(calls=%d,phys_hits=%d) and_empty=%b scale_4096=%.3fx(min_of=%d,maps=%b)"
     !f2_sub_ok !f2_calls escape_ok !xor_sub_ok !bp_sub_ok !bp_calls !bp_shared_phys_hits
     !and_empty_ok comp_ratio scale_reps !scale_maps_ok)

(* ------------------------------------------------------------------------ *)
(* 5. Non-trivial Hptmap & Hptset callbacks & caches                        *)
(* ------------------------------------------------------------------------ *)

let test_nontrivial_callbacks () =
  let m1 = List.fold_left (fun acc (k, v) -> M.add k v acc) M.empty [ (1, 100); (2, 200); (3, 300); (5, 50) ] in
  let m2 = List.fold_left (fun acc (k, v) -> M.add k v acc) M.empty [ (2, 20); (3, 300); (4, 40); (5, 50) ] in

  (* Non-symmetric, non-idempotent join with PersistentCache *)
  let j_sub =
    M.join ~cache:(Hptmap_sig.PersistentCache "suite_j_sub")
      ~symmetric:false ~idempotent:false
      ~decide:(fun _ a b -> a - b)
  in
  let r12 = j_sub m1 m2 in
  let r21 = j_sub m2 m1 in
  let j_ok =
    M.find 1 r12 = 100 && M.find 2 r12 = 180 && M.find 3 r12 = 0 && M.find 4 r12 = 40 && M.find 5 r12 = 0
    && M.find 2 r21 = -180 && M.find 3 r21 = 0 && M.find 5 r21 = 0
    (* Cached repeat call *)
    && j_sub m1 m2 == r12 && j_sub m2 m1 == r21
  in

  (* Non-idempotent join on equal values (must NOT skip decide!) *)
  let j_add =
    M.join ~cache:(Hptmap_sig.TemporaryCache "suite_j_add")
      ~symmetric:true ~idempotent:false
      ~decide:(fun _ a b -> a + b)
  in
  let r_self = j_add m1 m1 in
  let non_idem_ok =
    M.find 1 r_self = 200 && M.find 2 r_self = 400 && M.find 3 r_self = 600 && M.find 5 r_self = 100
  in

  (* Merge with Traversing / Absorbing / Neutral, ~symmetric:false ~idempotent:false *)
  let m_trav =
    M.merge ~cache:(Hptmap_sig.PersistentCache "suite_m_trav")
      ~symmetric:false ~idempotent:false
      ~decide_both:(fun _ a b -> if a = b then None else Some (a - b))
      ~decide_left:(M.Traversing (fun _ v -> Some (v + 1)))
      ~decide_right:M.Absorbing
  in
  let rm = m_trav m1 m2 in
  let merge_ok =
    M.find 1 rm = 101 && M.find 2 rm = 180
    && (not (M.mem 3 rm)) && (not (M.mem 4 rm)) && (not (M.mem 5 rm))
  in

  (* generic_join ~symmetric:false ~idempotent:false *)
  let gj =
    M.generic_join ~cache:Hptmap_sig.NoCache
      ~symmetric:false ~idempotent:false
      ~decide:(fun _ o1 o2 ->
        match o1, o2 with
        | Some a, Some b -> a * 10 + b
        | Some a, None -> a + 1000
        | None, Some b -> b + 2000
        | None, None -> 0)
  in
  let rgj = gj m1 m2 in
  let gj_ok =
    M.find 1 rgj = 1100 && M.find 2 rgj = 2020 && M.find 4 rgj = 2040
  in

  (* inter ~symmetric:false ~idempotent:false *)
  let it =
    M.inter ~cache:(Hptmap_sig.PersistentCache "suite_inter")
      ~symmetric:false ~idempotent:false
      ~decide:(fun _ a b -> Some (a - b + 1))
  in
  let rit = it m1 m2 in
  let inter_ok =
    M.cardinal rit = 3 && M.find 2 rit = 181 && M.find 3 rit = 1 && M.find 5 rit = 1
  in

  (* shape combinators *)
  let inter_s = M.inter_with_shape m2 m1 in
  let diff_s = M.diff_with_shape m2 m1 in
  let p_inter, p_diff = M.partition_with_shape m2 m1 in
  let shape_ok =
    inter_s == p_inter && diff_s == p_diff
    && M.cardinal inter_s = 3 && M.cardinal diff_s = 1 && M.find 1 diff_s = 100
  in

  (* cached_fold, cached_map, fold2_join_heterogeneous, binary_predicate, clear_caches *)
  let sum_fold =
    M.cached_fold ~cache:(Hptmap_sig.PersistentCache "suite_cfold")
      ~f:(fun _ v -> v) ~joiner:( + ) ~empty:0
  in
  let cfold_ok = sum_fold m1 = 650 && sum_fold m1 = 650 in
  let cmap = M.cached_map ~cache:("suite_cmap", 64) ~temporary:false ~f:(fun _ v -> v * 2) in
  let cm1 = cmap m1 in
  let cmap_ok = M.find 1 cm1 = 200 && M.find 3 cm1 = 600 && cmap m1 == cm1 in
  let f2 =
    M.fold2_join_heterogeneous ~cache:(Hptmap_sig.PersistentCache "suite_f2")
      ~empty_left:(fun t -> M.fold (fun _ v acc -> acc + v) t 0)
      ~empty_right:(fun s -> M.fold (fun _ v acc -> acc + v) s 0)
      ~both:(fun _ a b -> a + b)
      ~join:( + ) ~empty:0
  in
  let f2_ok = f2 m1 m2 = (650 + 410) in
  let bp_inc =
    M.binary_predicate (Hptmap_sig.PersistentCache "suite_bp") M.UniversalPredicate
      ~decide_fast:M.decide_fast_inclusion
      ~decide_fst:(fun _ _ -> false)
      ~decide_snd:(fun _ _ -> true)
      ~decide_both:(fun _ a b -> a <= b)
  in
  let bp_ok = bp_inc (M.singleton 2 10) m2 && not (bp_inc m1 m2) && bp_inc m1 m1 in

  (* Hptset operations + physical sharing *)
  let s1 = S.of_list [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9 ] in
  let s2 = S.of_list [ 5; 6; 7; 8; 9; 10; 11; 12; 13; 14 ] in
  let si1 = S.fold (fun x acc -> if S.mem x s1 then S.add x acc else acc) s2 S.empty in
  let si2 = S.inter s1 s2 in
  let sd = S.diff s1 s2 in
  let su = S.union s1 s2 in
  let module SMap = Hptmap.Make (IdIntSet) (Datatype.Int) (EmptyInfo) in
  let sm1 = List.fold_left (fun acc (k, v) -> SMap.add k v acc) SMap.empty [ (1, 100); (2, 200); (3, 300); (5, 50) ] in
  let s_from = S.from_map sm1 in
  let s_mod, s_rep = S.replace (SMap.singleton 1 99) s_from in
  let set_ok =
    si1 == si2
    && S.cardinal si2 = 5
    && S.cardinal sd = 5 && S.subset sd s1 && not (S.intersects sd s2)
    && S.cardinal su = 15 && S.subset s1 su && S.subset s2 su
    && S.cardinal s_from = 4 && s_mod && S.mem 99 s_rep && not (S.mem 1 s_rep)
  in

  M.clear_caches ();
  S.clear_caches ();
  let post_clear_ok = j_sub m1 m2 == r12 && sum_fold m1 = 650 in

  let ok =
    j_ok && non_idem_ok && merge_ok && gj_ok && inter_ok && shape_ok
    && cfold_ok && cmap_ok && f2_ok && bp_ok && set_ok && post_clear_ok
  in
  (ok, Printf.sprintf "j=%b non_idem=%b merge=%b gj=%b inter=%b shape=%b cfold=%b cmap=%b f2=%b bp=%b set=%b clear=%b"
     j_ok non_idem_ok merge_ok gj_ok inter_ok shape_ok cfold_ok cmap_ok f2_ok bp_ok set_ok post_clear_ok)

(* ------------------------------------------------------------------------ *)
(* 6. Microbenchmark                                                        *)
(* ------------------------------------------------------------------------ *)

type bench_meas = {
  us_per_op : float;
  words_per_op : float;
  iters : int;
}

let measure iters f =
  for _ = 1 to 10 do ignore (Sys.opaque_identity (f ())) done;
  Gc.minor ();
  let g0 = Gc.quick_stat () in
  let t0 = Unix.gettimeofday () in
  for _ = 1 to iters do ignore (Sys.opaque_identity (f ())) done;
  let t1 = Unix.gettimeofday () in
  let g1 = Gc.quick_stat () in
  let fi = float_of_int iters in
  let w = ((g1.Gc.minor_words -. g0.Gc.minor_words) +. (g1.Gc.major_words -. g0.Gc.major_words)) /. fi in
  let us = ((t1 -. t0) *. 1_000_000.0) /. fi in
  { us_per_op = us; words_per_op = w; iters }

let run_microbench () =
  let sizes = [ 64; 256; 1024; 4096 ] in
  List.map (fun n ->
    let mutated = max 1 (n / 100) in
    let iters =
      if n <= 64 then 4000
      else if n <= 256 then 2000
      else if n <= 1024 then 800
      else 300
    in
    let keys = Array.init n (fun i -> (i * 13) + 1) in
    let m0 = ref M.empty in
    let mc0 = ref MC.empty in
    let s0 = ref S.empty in
    for i = 0 to n - 1 do
      m0 := M.add keys.(i) ((i * 7) mod 1000) !m0;
      mc0 := MC.add keys.(i) ((i * 2) + 1) !mc0;
      s0 := S.add keys.(i) !s0
    done;
    let stride = max 1 (n / mutated) in
    let m1 = ref !m0 in
    let s1 = ref !s0 in
    for k = 0 to mutated - 1 do
      let idx = (k * stride) mod n in
      m1 := M.add keys.(idx) (10000 + k) !m1;
      s1 := S.add (keys.(idx) + 1) !s1
    done;
    let a = !m0 and b = !m1 and ac = !mc0 in
    let sa = !s0 and sb = !s1 in
    let join_nocache =
      M.join ~cache:Hptmap_sig.NoCache ~symmetric:true ~idempotent:true
        ~decide:(fun _ x y -> max x y)
    in
    let join_cached =
      M.join ~cache:(Hptmap_sig.PersistentCache (Printf.sprintf "bench_join_%d" n))
        ~symmetric:true ~idempotent:true ~decide:(fun _ x y -> max x y)
    in
    let b_join_nc = measure iters (fun () -> join_nocache a b) in
    let b_join_c = measure (iters * 4) (fun () -> join_cached a b) in
    let b_find =
      measure (iters * 4) (fun () ->
        let acc = ref 0 in
        for i = 0 to 15 do acc := !acc + M.find keys.((i * 17) mod n) a done;
        !acc)
    in
    let b_add = measure iters (fun () -> M.add keys.(n / 2) 999999 a) in
    let b_add_comp_false = measure iters (fun () -> MC.add keys.(n / 2) 999999 ac) in
    let b_set_union = measure (iters * 2) (fun () -> S.union sa sb) in
    (n, mutated, b_join_nc, b_join_c, b_find, b_add, b_add_comp_false, b_set_union)
  ) sizes

let () =
  (try ignore (Project.current ())
   with _ ->
     let p = Project.create "hptmap_suite_default" in
     Project.set_current p);
  let defects = [
    check "HPT-01" test_hpt01_defect;
    check "HPT-02" test_hpt02_defect;
    check "HPT-03" test_hpt03_defect;
    check "HPT-04" test_hpt04_defect;
  ] in
  let controls = [
    check "HPT-01-ctrl" test_hpt01_control;
    check "HPT-02-ctrl" test_hpt02_control;
    check "HPT-03-ctrl" test_hpt03_control;
    check "HPT-04-ctrl" test_hpt04_control;
  ] in
  let stresses = [
    check "project_copy_and_marshal" test_project_copy_and_marshal;
    check "datatype_laws" test_datatype_laws;
    check "gc_ephemeron_stress" test_gc_ephemeron_stress;
    check "canonical_subtrees_and_comp_scaling" test_canonical_subtrees_and_comp_scaling;
    check "nontrivial_callbacks" test_nontrivial_callbacks;
  ] in
  let bench_rows = run_microbench () in

  let fmt_check c =
    Printf.sprintf "{\"id\": \"%s\", \"passed\": %b, \"detail\": \"%s\"}"
      c.id c.passed (json_escape c.detail)
  in
  let fmt_meas m =
    Printf.sprintf "{\"us_per_op\": %.3f, \"words_per_op\": %.1f, \"iters\": %d}"
      m.us_per_op m.words_per_op m.iters
  in
  let fmt_bench (n, mut, jnc, jc, fnd, addm, addcf, su) =
    Printf.sprintf
      "{\"n\": %d, \"mutated\": %d, \"join_nocache\": %s, \"join_cached\": %s, \"find_16\": %s, \"add\": %s, \"add_comp_false\": %s, \"set_union\": %s}"
      n mut (fmt_meas jnc) (fmt_meas jc) (fmt_meas fnd) (fmt_meas addm) (fmt_meas addcf) (fmt_meas su)
  in

  let out_path = Sys.getenv_opt "HPTMAP_SUITE_OUT" in
  let oc = match out_path with Some p -> open_out p | None -> stdout in
  Printf.fprintf oc "{\n";
  Printf.fprintf oc "  \"defects\": [\n    %s\n  ],\n"
    (String.concat ",\n    " (List.map fmt_check defects));
  Printf.fprintf oc "  \"controls\": [\n    %s\n  ],\n"
    (String.concat ",\n    " (List.map fmt_check controls));
  Printf.fprintf oc "  \"stresses\": [\n    %s\n  ],\n"
    (String.concat ",\n    " (List.map fmt_check stresses));
  Printf.fprintf oc "  \"microbench\": [\n    %s\n  ]\n"
    (String.concat ",\n    " (List.map fmt_bench bench_rows));
  Printf.fprintf oc "}\n";
  (match out_path with Some _ -> close_out oc | None -> ());
  List.iter (fun c ->
    Printf.eprintf "[suite] %-26s passed=%b (%s)\n" c.id c.passed c.detail)
    (defects @ controls @ stresses)
