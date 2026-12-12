
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y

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
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val insert_itv :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec insert_itv lo hi = function
| [] -> (lo, hi) :: []
| p :: tl ->
  let (a, b) = p in
  if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
  then (lo, hi) :: ((a, b) :: tl)
  else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
       then (a, b) :: (insert_itv lo hi tl)
       else insert_itv (Zarith_shim.z_min lo a) (Zarith_shim.z_max hi b) tl

(** val itv_contained_in_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let itv_contained_in_list lo hi l =
  existsb (fun pat ->
    let (a, b) = pat in (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b))
    l

(** val itv_list_included :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_included l1 l2 =
  forallb (fun pat -> let (lo, hi) = pat in itv_contained_in_list lo hi l2) l1

(** val itv_is_included : int_intervals -> int_intervals -> bool **)

let itv_is_included s1 s2 =
  match s1 with
  | IItvBot -> true
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_included l1 l2)

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

(** val itv_join : int_intervals -> int_intervals -> int_intervals **)

let itv_join s1 s2 =
  match s1 with
  | IItvBot -> s2
  | IItvTop -> (match s2 with
                | IItvBot -> s1
                | _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvTop
     | IItvList l2 -> IItvList (itv_list_union l1 l2))

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

(** val am_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec am_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k' k
  then Some v
  else if Zarith_shim.z_ltb k k' then None else am_find k r

(** val am_add :
    Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let rec am_add k v m = match m with
| [] -> (k, v) :: []
| p :: r ->
  let (k', v') = p in
  if Zarith_shim.z_ltb k k'
  then (k, v) :: m
  else if Zarith_shim.z_eqb k k'
       then (k, v) :: r
       else (k', v') :: (am_add k v r)

(** val am_filter_map :
    (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list **)

let rec am_filter_map f = function
| [] -> []
| p :: r ->
  let (k, v) = p in
  (match f k v with
   | Some w -> (k, w) :: (am_filter_map f r)
   | None -> am_filter_map f r)

(** val am_filter :
    (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let am_filter f m =
  am_filter_map (fun k v -> if f k v then Some v else None) m

(** val opt_cons :
    Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let opt_cons k o l =
  match o with
  | Some c -> (k, c) :: l
  | None -> l

(** val am_merge :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 ->
    'a3 option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) ->
    (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a2) list ->
    (Zarith_shim.z * 'a3) list **)

let rec am_merge fb fl fr m1 m2 =
  match m1 with
  | [] -> am_filter_map fr m2
  | p :: r1 ->
    let (k1, a) = p in
    let rec merge_r m2' = match m2' with
    | [] -> am_filter_map fl m1
    | p0 :: r2 ->
      let (k2, b) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then opt_cons k1 (fl k1 a) (am_merge fb fl fr r1 m2')
      else if Zarith_shim.z_ltb k2 k1
           then opt_cons k2 (fr k2 b) (merge_r r2)
           else opt_cons k1 (fb k1 a b) (am_merge fb fl fr r1 r2)
    in merge_r m2

(** val am_forall2 :
    (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
    (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list -> bool **)

let am_forall2 pb pl pr m1 m2 =
  forallb snd
    (am_merge (fun k a b -> Some (pb k a b)) (fun k a -> Some (pl k a))
      (fun k b -> Some (pr k b)) m1 m2)

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_add b l =
  map fst (am_add b () (tag l))

(** val ls_filter :
    (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_filter f l =
  map fst (am_filter (fun k _ -> f k) (tag l))

(** val bs_union : base_set0 -> base_set0 -> base_set0 **)

let bs_union s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val bs_included : base_set0 -> base_set0 -> bool **)

let bs_included s1 s2 =
  match s1 with
  | BSTop -> (match s2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_is_bottom : zone -> bool **)

let z_is_bottom = function
| ZTop (_, _) -> false
| ZMap m -> (match m with
             | [] -> true
             | _ :: _ -> false)

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_is_included : zone -> zone -> bool **)

let z_is_included z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match z2 with
     | ZTop (s2, _) -> bs_included s1 s2
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 ->
       am_forall2 (fun _ -> itv_is_included) (fun _ _ -> false) (fun _ _ ->
         true) m1 m2)

(** val z_join_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_join_map m1 m2 =
  am_merge (fun _ a b -> Some (itv_join a b)) (fun _ a -> Some a) (fun _ b ->
    Some b) m1 m2

(** val z_join : zone -> zone -> zone **)

let z_join z1 z2 =
  match z1 with
  | ZTop (s1, o) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap _ -> z1)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union s1 s2), o)
        | ZMap m -> ZTop ((BSFin (ls_union l (map fst m))), o)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, o) ->
       (match bs with
        | BSTop -> z2
        | BSFin l -> ZTop ((BSFin (ls_union (map fst m1) l)), o))
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val z_filter_base : (base_id0 -> bool) -> zone -> zone **)

let z_filter_base f z0 = match z0 with
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> z0
   | BSFin l -> ZTop ((BSFin (ls_filter f l)), o))
| ZMap m -> ZMap (am_filter (fun k _ -> f k) m)

type 'v store = base_id0 -> 'v

(** val mem_list_b : base_id0 list -> base_id0 -> bool **)

let mem_list_b l b =
  existsb (Zarith_shim.z_eqb b) l

type base_set_lat =
| BSLTop
| BSLSet of base_id0 list

(** val bsl_empty : base_set_lat **)

let bsl_empty =
  BSLSet []

(** val bsl_join : base_set_lat -> base_set_lat -> base_set_lat **)

let bsl_join s1 s2 =
  match s1 with
  | BSLTop -> BSLTop
  | BSLSet l1 ->
    (match s2 with
     | BSLTop -> BSLTop
     | BSLSet l2 -> BSLSet (ls_union l1 l2))

(** val bsl_is_included : base_set_lat -> base_set_lat -> bool **)

let bsl_is_included s1 s2 =
  match s1 with
  | BSLTop -> (match s2 with
               | BSLTop -> true
               | BSLSet _ -> false)
  | BSLSet l1 ->
    (match s2 with
     | BSLTop -> true
     | BSLSet l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

type ('d, 'v) memexec_domain = { md_relate : (base_id0 list -> 'd ->
                                             base_set_lat);
                                 md_filter : (base_id0 list -> 'd -> 'd);
                                 md_reuse : (base_id0 list -> 'd -> 'd -> 'd);
                                 md_eqb : ('d -> 'd -> bool) }

(** val prod_relate :
    ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
    ('a1 * 'a2) -> base_set_lat **)

let prod_relate d1 d2 b p =
  bsl_join (d1.md_relate b (fst p)) (d2.md_relate b (snd p))

(** val prod_filter :
    ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
    ('a1 * 'a2) -> 'a1 * 'a2 **)

let prod_filter d1 d2 b p =
  ((d1.md_filter b (fst p)), (d2.md_filter b (snd p)))

(** val prod_reuse :
    ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
    ('a1 * 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2 **)

let prod_reuse d1 d2 o cur prev_out =
  ((d1.md_reuse o (fst cur) (fst prev_out)),
    (d2.md_reuse o (snd cur) (snd prev_out)))

(** val prod_eqb :
    ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> ('a1 * 'a2) ->
    ('a1 * 'a2) -> bool **)

let prod_eqb d1 d2 p1 p2 =
  (&&) (d1.md_eqb (fst p1) (fst p2)) (d2.md_eqb (snd p1) (snd p2))

(** val product_domain :
    ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> ('a1 * 'a2, 'a3)
    memexec_domain **)

let product_domain d1 d2 =
  { md_relate = (prod_relate d1 d2); md_filter = (prod_filter d1 d2);
    md_reuse = (prod_reuse d1 d2); md_eqb = (prod_eqb d1 d2) }

type base_validity =
| BVEmpty
| BVVariable
| BVKnown of Zarith_shim.z * Zarith_shim.z
| BVUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

(** val zone_bases : zone -> base_id0 list option **)

let zone_bases = function
| ZTop (bs, _) -> (match bs with
                   | BSTop -> None
                   | BSFin l -> Some l)
| ZMap m -> Some (map fst m)

(** val int_itvs_project_singleton :
    int_intervals -> (Zarith_shim.z * Zarith_shim.z) option **)

let int_itvs_project_singleton = function
| IItvList l ->
  (match l with
   | [] -> None
   | p :: l0 -> (match l0 with
                 | [] -> Some p
                 | _ :: _ -> None))
| _ -> None

(** val keep_uncertain_base :
    (base_id0 -> base_validity) -> (base_id0 * int_intervals) list -> base_id0
    -> bool **)

let keep_uncertain_base val_fn under_map b =
  match am_find b under_map with
  | Some range ->
    (match val_fn b with
     | BVEmpty -> false
     | BVVariable -> true
     | BVKnown (lo, hi) ->
       (match int_itvs_project_singleton range with
        | Some p ->
          let (lo', hi') = p in
          negb ((&&) (Zarith_shim.z_eqb lo lo') (Zarith_shim.z_eqb hi hi'))
        | None -> true)
     | BVUnknown (lo, _, hi) ->
       (match int_itvs_project_singleton range with
        | Some p ->
          let (lo', hi') = p in
          negb ((&&) (Zarith_shim.z_eqb lo lo') (Zarith_shim.z_eqb hi hi'))
        | None -> true))
  | None -> true

(** val diff_base_full_zone :
    (base_id0 -> base_validity) -> base_id0 list -> zone -> base_id0 list **)

let diff_base_full_zone val_fn bases = function
| ZTop (_, _) -> bases
| ZMap m -> ls_filter (keep_uncertain_base val_fn m) bases

(** val expand_inputs_with_relations :
    ('a1, 'a2) memexec_domain -> int -> base_id0 list -> 'a1 -> base_set_lat **)

let rec expand_inputs_with_relations dom fuel bases st =
  match dom.md_relate bases st with
  | BSLTop -> BSLTop
  | BSLSet new_bases ->
    let expanded = ls_union new_bases bases in
    if bsl_is_included (BSLSet expanded) (BSLSet bases)
    then BSLSet expanded
    else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ -> BSLTop)
            (fun fuel' ->
            expand_inputs_with_relations dom fuel' expanded st)
            fuel)

type kf_id = Zarith_shim.z

type inout_summary = { io_over_inputs : zone; io_over_logic_inputs : 
                       zone; io_over_outputs : zone; io_under_outputs : 
                       zone }

type ('d, 'k, 'a) cache_entry = { ce_kf : kf_id; ce_args : 'a list;
                                  ce_input_bases : base_id0 list;
                                  ce_filtered_input : 'd;
                                  ce_all_output_bases : base_id0 list;
                                  ce_outputs : ('k * 'd) list;
                                  ce_call_id : Zarith_shim.z }

type ('d, 'k, 'a) memexec_cache = ('d, 'k, 'a) cache_entry list

(** val add_opt_base : base_id0 option -> base_id0 list -> base_id0 list **)

let add_opt_base ob bs =
  match ob with
  | Some b -> ls_add b bs
  | None -> bs

(** val store_computed_call :
    ('a1, 'a4) memexec_domain -> bool -> (base_id0 -> base_validity) -> int ->
    kf_id -> 'a3 list -> inout_summary -> base_id0 option -> 'a1 ->
    ('a2 * 'a1) list -> Zarith_shim.z -> ('a1, 'a2, 'a3) memexec_cache ->
    ('a1, 'a2, 'a3) memexec_cache **)

let store_computed_call dom remove_sure_outputs val_fn fuel kf args inout ret_base init_st call_result call_id cache =
  match zone_bases inout.io_over_outputs with
  | Some out_b ->
    (match zone_bases inout.io_over_inputs with
     | Some in_b ->
       (match zone_bases inout.io_over_logic_inputs with
        | Some logic_in_b ->
          let raw_in = ls_union in_b logic_in_b in
          let eff_in =
            if remove_sure_outputs
            then ls_union raw_in
                   (diff_base_full_zone val_fn out_b inout.io_under_outputs)
            else ls_union raw_in out_b
          in
          (match expand_inputs_with_relations dom fuel eff_in init_st with
           | BSLTop -> cache
           | BSLSet input_bases ->
             let state_input = dom.md_filter input_bases init_st in
             let all_out_bases =
               if remove_sure_outputs
               then ls_union input_bases out_b
               else input_bases
             in
             let all_out_bases0 = add_opt_base ret_base all_out_bases in
             let outputs =
               map (fun kd -> ((fst kd),
                 (dom.md_filter all_out_bases0 (snd kd)))) call_result
             in
             { ce_kf = kf; ce_args = args; ce_input_bases = input_bases;
             ce_filtered_input = state_input; ce_all_output_bases =
             all_out_bases0; ce_outputs = outputs; ce_call_id =
             call_id } :: cache)
        | None -> cache)
     | None -> cache)
  | None -> cache

(** val args_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool **)

let rec args_eqb aeqb l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match l2 with
     | [] -> false
     | y :: ys -> (&&) (aeqb x y) (args_eqb aeqb xs ys))

(** val find_match_in_cache :
    ('a1, 'a4) memexec_domain -> ('a3 -> 'a3 -> bool) -> kf_id -> 'a3 list ->
    'a1 -> ('a1, 'a2, 'a3) memexec_cache -> (('a2 * 'a1) list * Zarith_shim.z)
    option **)

let rec find_match_in_cache dom aeqb kf args cur_st = function
| [] -> None
| e :: rest ->
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_eqb e.ce_kf kf) (args_eqb aeqb e.ce_args args))
         (bsl_is_included (dom.md_relate e.ce_input_bases cur_st) (BSLSet
           e.ce_input_bases)))
       (dom.md_eqb (dom.md_filter e.ce_input_bases cur_st)
         e.ce_filtered_input)
  then let reused =
         map (fun kd -> ((fst kd),
           (dom.md_reuse e.ce_all_output_bases cur_st (snd kd)))) e.ce_outputs
       in
       Some (reused, e.ce_call_id)
  else find_match_in_cache dom aeqb kf args cur_st rest

(** val reuse_previous_call :
    ('a1, 'a4) memexec_domain -> ('a3 -> 'a3 -> bool) -> kf_id -> 'a3 list ->
    'a1 -> ('a1, 'a2, 'a3) memexec_cache -> (('a2 * 'a1) list * Zarith_shim.z)
    option **)

let reuse_previous_call =
  find_match_in_cache

type access = { acc_read : zone; acc_write : zone }

(** val acc_bottom : access **)

let acc_bottom =
  { acc_read = z_bottom; acc_write = z_bottom }

(** val acc_is_bottom : access -> bool **)

let acc_is_bottom a =
  (&&) (z_is_bottom a.acc_read) (z_is_bottom a.acc_write)

(** val acc_is_included : access -> access -> bool **)

let acc_is_included a1 a2 =
  (&&) (z_is_included a1.acc_read a2.acc_read)
    (z_is_included a1.acc_write a2.acc_write)

(** val acc_join : access -> access -> access **)

let acc_join a1 a2 =
  { acc_read = (z_join a1.acc_read a2.acc_read); acc_write =
    (z_join a1.acc_write a2.acc_write) }

(** val acc_make : zone -> zone -> access **)

let acc_make r w =
  { acc_read = r; acc_write = w }

(** val acc_add_read : zone -> access -> access **)

let acc_add_read z0 a =
  { acc_read = (z_join a.acc_read z0); acc_write = a.acc_write }

(** val acc_add_write : zone -> access -> access **)

let acc_add_write z0 a =
  { acc_read = a.acc_read; acc_write = (z_join a.acc_write z0) }

(** val acc_mk_filter : (base_id0 -> bool) -> access -> access **)

let acc_mk_filter filter_base a =
  { acc_read = (z_filter_base filter_base a.acc_read); acc_write =
    (z_filter_base filter_base a.acc_write) }

(** val acc_keep_globals_only : (base_id0 -> bool) -> access -> access **)

let acc_keep_globals_only =
  acc_mk_filter

type imp_stmt =
| ISkip
| IAssign of base_id0 * base_id0 list
| IPtrAssign of base_id0 list * base_id0 list * base_id0 list
| ISeq of imp_stmt * imp_stmt
| IIf of base_id0 list * imp_stmt * imp_stmt
| IWhile of base_id0 list * imp_stmt
| ICall of base_id0 list * access

(** val zone_of_base_list : base_id0 list -> zone **)

let rec zone_of_base_list = function
| [] -> z_bottom
| b :: rest -> z_join (z_inject b IItvTop) (zone_of_base_list rest)

(** val stmt_access : imp_stmt -> access **)

let rec stmt_access = function
| ISkip -> acc_bottom
| IAssign (dst, rhs) ->
  acc_make (zone_of_base_list rhs) (zone_of_base_list (dst :: []))
| IPtrAssign (ptr_r, tgts, rhs) ->
  acc_make (zone_of_base_list (app ptr_r rhs)) (zone_of_base_list tgts)
| ISeq (s1, s2) -> acc_join (stmt_access s1) (stmt_access s2)
| IIf (cond_r, s1, s2) ->
  acc_add_read (zone_of_base_list cond_r)
    (acc_join (stmt_access s1) (stmt_access s2))
| IWhile (cond_r, body) ->
  acc_add_read (zone_of_base_list cond_r) (stmt_access body)
| ICall (arg_r, callee) -> acc_add_read (zone_of_base_list arg_r) callee

type analysis_target =
| ATBuiltin of Zarith_shim.z
| ATSpec
| ATBody of bool

type result_kind =
| RKComplete
| RKPartial
| RKNoResults

type analysis_status =
| ASUnreachable
| ASSpecUsed
| ASBuiltin of Zarith_shim.z
| ASAnalyzed of result_kind

(** val use_spec_instead_of_def :
    bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let use_spec_instead_of_def is_builtin is_def in_use_spec rec_depth0 max_unroll =
  (||)
    ((||) ((||) is_builtin (Zarith_shim.z_leb max_unroll rec_depth0))
      (negb is_def))
    in_use_spec

(** val analysis_target_dispatch :
    Zarith_shim.z option -> bool -> bool -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> analysis_target **)

let analysis_target_dispatch builtin_id is_def in_use_spec save_results rec_depth0 max_unroll =
  match builtin_id with
  | Some bid -> ATBuiltin bid
  | None ->
    if Zarith_shim.z_leb max_unroll rec_depth0
    then ATSpec
    else if negb is_def
         then ATSpec
         else if in_use_spec then ATSpec else ATBody save_results

(** val merge_status :
    analysis_status -> analysis_status -> analysis_status **)

let merge_status s1 s2 =
  match s1 with
  | ASSpecUsed ->
    (match s2 with
     | ASAnalyzed r ->
       ASAnalyzed (match r with
                   | RKComplete -> RKPartial
                   | _ -> r)
     | _ -> s1)
  | ASAnalyzed r ->
    (match r with
     | RKPartial ->
       (match s2 with
        | ASSpecUsed ->
          ASAnalyzed (match r with
                      | RKComplete -> RKPartial
                      | _ -> r)
        | ASAnalyzed _ -> ASAnalyzed RKPartial
        | _ -> s1)
     | _ ->
       (match s2 with
        | ASSpecUsed ->
          ASAnalyzed (match r with
                      | RKComplete -> RKPartial
                      | _ -> r)
        | ASAnalyzed r0 ->
          (match r0 with
           | RKPartial -> ASAnalyzed RKPartial
           | _ -> s1)
        | _ -> s1))
  | _ -> s1

type rec_info = { rec_depth : Zarith_shim.z;
                  rec_subst : (base_id0 * base_id0) list;
                  rec_withdrawal : base_id0 list }

(** val rec_make :
    Zarith_shim.z -> ((base_id0 * base_id0) * bool) list -> rec_info option **)

let rec_make depth formals_locals =
  if Zarith_shim.z_ltb Zarith_shim.z_zero depth
  then let sub =
         flat_map (fun p ->
           let (p0, used) = p in if used then p0 :: [] else []) formals_locals
       in
       let wd =
         flat_map (fun p ->
           let (p0, used) = p in
           let (v1, _) = p0 in if used then [] else v1 :: []) formals_locals
       in
       Some { rec_depth = depth; rec_subst = sub; rec_withdrawal = wd }
  else None

(** val rec_revert : rec_info -> rec_info **)

let rec_revert r =
  { rec_depth = r.rec_depth; rec_subst =
    (map (fun pat -> let (v1, v2) = pat in (v2, v1)) r.rec_subst);
    rec_withdrawal = r.rec_withdrawal }

(** val subst_base : (base_id0 * base_id0) list -> base_id0 -> base_id0 **)

let rec subst_base sub b =
  match sub with
  | [] -> b
  | p :: rest ->
    let (v1, v2) = p in
    if Zarith_shim.z_eqb v1 b then v2 else subst_base rest b

type rval =
| RVInt of Zarith_shim.z
| RVPtr of base_id0 * Zarith_shim.z

(** val subst_rval : (base_id0 * base_id0) list -> rval -> rval **)

let subst_rval sub = function
| RVInt z0 -> RVInt z0
| RVPtr (b, ofs) -> RVPtr ((subst_base sub b), ofs)

(** val inverse_subst_base :
    (base_id0 * base_id0) list -> base_id0 -> base_id0 **)

let inverse_subst_base sub b =
  subst_base (map (fun pat -> let (v1, v2) = pat in (v2, v1)) sub) b

(** val start_recursive_mem : rec_info -> rval store -> rval store **)

let start_recursive_mem r m b =
  if mem_list_b r.rec_withdrawal b
  then RVInt Zarith_shim.z_zero
  else if mem_list_b (map fst r.rec_subst) b
       then RVInt Zarith_shim.z_zero
       else subst_rval r.rec_subst (m (inverse_subst_base r.rec_subst b))

(** val finalize_recursive_mem :
    rec_info -> rval store -> rval store -> rval store **)

let finalize_recursive_mem r pre post =
  let rev_sub = (rec_revert r).rec_subst in
  (fun b ->
  if mem_list_b r.rec_withdrawal b
  then pre b
  else subst_rval rev_sub (post (subst_base r.rec_subst b)))

(** val subst_base_list :
    (base_id0 * base_id0) list -> base_id0 list -> base_id0 list **)

let subst_base_list sub bs =
  map (subst_base sub) bs

(** val subst_zone : (base_id0 * base_id0) list -> zone -> zone **)

let subst_zone sub = function
| ZTop (bs, o) ->
  (match bs with
   | BSTop -> ZTop (BSTop, o)
   | BSFin l ->
     ZTop ((BSFin (fold_right ls_add [] (subst_base_list sub l))), o))
| ZMap m ->
  fold_right (fun pat acc ->
    let (b, itv) = pat in z_join (z_inject (subst_base sub b) itv) acc)
    z_bottom m

type val_mem_state = (base_id0 * (Zarith_shim.z * Zarith_shim.z)) list

(** val vm_relate : base_id0 list -> val_mem_state -> base_set_lat **)

let vm_relate _ _ =
  bsl_empty

(** val vm_filter : base_id0 list -> val_mem_state -> val_mem_state **)

let vm_filter b st =
  am_filter (fun k _ -> mem_list_b b k) st

(** val vm_reuse :
    base_id0 list -> val_mem_state -> val_mem_state -> val_mem_state **)

let vm_reuse o cur prev_out =
  am_merge (fun k _ p -> if mem_list_b o k then Some p else None) (fun k c ->
    if mem_list_b o k then None else Some c) (fun k p ->
    if mem_list_b o k then Some p else None) cur prev_out

(** val pair_eqb :
    (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) -> bool **)

let pair_eqb a b =
  (&&) (Zarith_shim.z_eqb (fst a) (fst b)) (Zarith_shim.z_eqb (snd a) (snd b))

(** val vm_eqb : val_mem_state -> val_mem_state -> bool **)

let vm_eqb s1 s2 =
  am_forall2 (fun _ -> pair_eqb) (fun _ _ -> false) (fun _ _ -> false) s1 s2

(** val vm_domain : (val_mem_state, Zarith_shim.z) memexec_domain **)

let vm_domain =
  { md_relate = vm_relate; md_filter = vm_filter; md_reuse = vm_reuse;
    md_eqb = vm_eqb }

type rel_pair = { rp_x : base_id0; rp_y : base_id0; rp_lo : Zarith_shim.z;
                  rp_hi : Zarith_shim.z }

type rel_state = { rs_pairs : rel_pair list; rs_modified : base_id0 list }

(** val rp_eqb : rel_pair -> rel_pair -> bool **)

let rp_eqb p1 p2 =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_eqb p1.rp_x p2.rp_x)
        (Zarith_shim.z_eqb p1.rp_y p2.rp_y))
      (Zarith_shim.z_eqb p1.rp_lo p2.rp_lo))
    (Zarith_shim.z_eqb p1.rp_hi p2.rp_hi)

(** val rs_relate_list : base_id0 list -> rel_pair list -> base_id0 list **)

let rec rs_relate_list b = function
| [] -> []
| p :: rest ->
  let acc = rs_relate_list b rest in
  if (||) (mem_list_b b p.rp_x) (mem_list_b b p.rp_y)
  then ls_add p.rp_x (ls_add p.rp_y acc)
  else acc

(** val rs_relate : base_id0 list -> rel_state -> base_set_lat **)

let rs_relate b st =
  BSLSet (rs_relate_list b st.rs_pairs)

(** val rs_filter : base_id0 list -> rel_state -> rel_state **)

let rs_filter b st =
  { rs_pairs =
    (filter (fun p -> (&&) (mem_list_b b p.rp_x) (mem_list_b b p.rp_y))
      st.rs_pairs);
    rs_modified = (ls_filter (mem_list_b b) st.rs_modified) }

(** val rs_reuse : base_id0 list -> rel_state -> rel_state -> rel_state **)

let rs_reuse o cur prev_out =
  let kept_cur =
    filter (fun p ->
      (&&) (negb (mem_list_b o p.rp_x)) (negb (mem_list_b o p.rp_y)))
      cur.rs_pairs
  in
  let kept_prev =
    filter (fun p -> (&&) (mem_list_b o p.rp_x) (mem_list_b o p.rp_y))
      prev_out.rs_pairs
  in
  { rs_pairs = (app kept_cur kept_prev); rs_modified = cur.rs_modified }

(** val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool **)

let rec list_eqb eq l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match l2 with
     | [] -> false
     | y :: ys -> (&&) (eq x y) (list_eqb eq xs ys))

(** val rs_eqb : rel_state -> rel_state -> bool **)

let rs_eqb s1 s2 =
  (&&) (list_eqb rp_eqb s1.rs_pairs s2.rs_pairs)
    (list_eqb Zarith_shim.z_eqb s1.rs_modified s2.rs_modified)

(** val rs_domain : (rel_state, Zarith_shim.z) memexec_domain **)

let rs_domain =
  { md_relate = rs_relate; md_filter = rs_filter; md_reuse = rs_reuse;
    md_eqb = rs_eqb }

type prod_state = val_mem_state * rel_state

(** val prod_vm_rs_domain : (prod_state, Zarith_shim.z) memexec_domain **)

let prod_vm_rs_domain =
  product_domain vm_domain rs_domain

type taint_state = { ts_data : zone; ts_ctrl : zone; ts_tainted_call : 
                     bool; ts_acsl_written : base_id0 list }

(** val taint_start_recursive_fixed :
    rec_info -> taint_state -> taint_state **)

let taint_start_recursive_fixed r st =
  let sub = r.rec_subst in
  let keep = fun b ->
    (&&) (negb (mem_list_b r.rec_withdrawal b))
      (negb (mem_list_b (map fst sub) b))
  in
  { ts_data = (subst_zone sub (z_filter_base keep st.ts_data)); ts_ctrl =
  (subst_zone sub (z_filter_base keep st.ts_ctrl)); ts_tainted_call =
  st.ts_tainted_call; ts_acsl_written = st.ts_acsl_written }

(** val taint_finalize_recursive_fixed :
    rec_info -> taint_state -> taint_state -> taint_state **)

let taint_finalize_recursive_fixed r pre post =
  let rev_sub = (rec_revert r).rec_subst in
  let restored_wd_data =
    z_filter_base (mem_list_b r.rec_withdrawal) pre.ts_data
  in
  let restored_wd_ctrl =
    z_filter_base (mem_list_b r.rec_withdrawal) pre.ts_ctrl
  in
  { ts_data = (z_join (subst_zone rev_sub post.ts_data) restored_wd_data);
  ts_ctrl = (z_join (subst_zone rev_sub post.ts_ctrl) restored_wd_ctrl);
  ts_tainted_call = pre.ts_tainted_call; ts_acsl_written =
  post.ts_acsl_written }

(** val taint_finalize_recursive_upstream :
    base_id0 list -> taint_state -> taint_state -> taint_state **)

let taint_finalize_recursive_upstream leaving_vars pre post =
  let rem = fun b -> negb (mem_list_b leaving_vars b) in
  { ts_data = (z_filter_base rem post.ts_data); ts_ctrl =
  (z_filter_base rem post.ts_ctrl); ts_tainted_call = pre.ts_tainted_call;
  ts_acsl_written = post.ts_acsl_written }

(** val oct_finalize_call_upstream : rel_state -> rel_state -> rel_state **)

let oct_finalize_call_upstream pre post =
  let mod_bases = post.rs_modified in
  let kept =
    filter (fun p ->
      (&&) (negb (mem_list_b mod_bases p.rp_x))
        (negb (mem_list_b mod_bases p.rp_y)))
      pre.rs_pairs
  in
  { rs_pairs = kept; rs_modified =
  (ls_union post.rs_modified pre.rs_modified) }

(** val oct_finalize_call_fixed :
    rec_info option -> rel_state -> rel_state -> rel_state **)

let oct_finalize_call_fixed r_opt pre post =
  let mod_bases =
    match r_opt with
    | Some r -> subst_base_list (rec_revert r).rec_subst post.rs_modified
    | None -> post.rs_modified
  in
  let kept =
    filter (fun p ->
      (&&) (negb (mem_list_b mod_bases p.rp_x))
        (negb (mem_list_b mod_bases p.rp_y)))
      pre.rs_pairs
  in
  { rs_pairs = kept; rs_modified =
  (fold_right ls_add pre.rs_modified mod_bases) }

(** val taint_memexec_output_bases_fixed :
    base_id0 list -> taint_state -> base_id0 list **)

let taint_memexec_output_bases_fixed all_c_out post =
  fold_right ls_add all_c_out post.ts_acsl_written

(** val taint_filter : base_id0 list -> taint_state -> taint_state **)

let taint_filter bases st =
  { ts_data = (z_filter_base (mem_list_b bases) st.ts_data); ts_ctrl =
    (z_filter_base (mem_list_b bases) st.ts_ctrl); ts_tainted_call =
    st.ts_tainted_call; ts_acsl_written =
    (ls_filter (mem_list_b bases) st.ts_acsl_written) }

(** val taint_reuse :
    base_id0 list -> taint_state -> taint_state -> taint_state **)

let taint_reuse bases cur prev_out =
  let keep_out = fun b -> negb (mem_list_b bases b) in
  { ts_data = (z_join (z_filter_base keep_out cur.ts_data) prev_out.ts_data);
  ts_ctrl = (z_join (z_filter_base keep_out cur.ts_ctrl) prev_out.ts_ctrl);
  ts_tainted_call = cur.ts_tainted_call; ts_acsl_written =
  (ls_union cur.ts_acsl_written prev_out.ts_acsl_written) }

(** val api_val_validity_empty : base_validity **)

let api_val_validity_empty =
  BVEmpty

(** val api_val_validity_var : base_validity **)

let api_val_validity_var =
  BVVariable

(** val api_val_validity_known :
    Zarith_shim.z -> Zarith_shim.z -> base_validity **)

let api_val_validity_known lo hi =
  BVKnown (lo, hi)

(** val api_diff_base_full_zone :
    (base_id0 -> base_validity) -> base_id0 list -> zone -> base_id0 list **)

let api_diff_base_full_zone =
  diff_base_full_zone

(** val api_expand_relations_vm :
    int -> base_id0 list -> val_mem_state -> base_set_lat **)

let api_expand_relations_vm fuel bases st =
  expand_inputs_with_relations vm_domain fuel bases st

(** val api_expand_relations_rs :
    int -> base_id0 list -> rel_state -> base_set_lat **)

let api_expand_relations_rs fuel bases st =
  expand_inputs_with_relations rs_domain fuel bases st

(** val api_expand_relations_prod :
    int -> base_id0 list -> prod_state -> base_set_lat **)

let api_expand_relations_prod fuel bases st =
  expand_inputs_with_relations prod_vm_rs_domain fuel bases st

(** val api_cache_empty :
    (prod_state, Zarith_shim.z, Zarith_shim.z option) memexec_cache **)

let api_cache_empty =
  []

(** val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_z_eqb a b =
  match a with
  | Some x -> (match b with
               | Some y -> Zarith_shim.z_eqb x y
               | None -> false)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val api_store_call_prod :
    bool -> (base_id0 -> base_validity) -> int -> kf_id -> Zarith_shim.z
    option list -> inout_summary -> base_id0 option -> prod_state ->
    (Zarith_shim.z * prod_state) list -> Zarith_shim.z -> (prod_state,
    Zarith_shim.z, Zarith_shim.z option) memexec_cache -> (prod_state,
    Zarith_shim.z, Zarith_shim.z option) memexec_cache **)

let api_store_call_prod rm val_fn fuel kf args inout ret_base init_st call_res call_id cache =
  store_computed_call prod_vm_rs_domain rm val_fn fuel kf args inout ret_base
    init_st call_res call_id cache

(** val api_reuse_call_prod :
    kf_id -> Zarith_shim.z option list -> prod_state -> (prod_state,
    Zarith_shim.z, Zarith_shim.z option) memexec_cache ->
    ((Zarith_shim.z * prod_state) list * Zarith_shim.z) option **)

let api_reuse_call_prod kf args cur_st cache =
  reuse_previous_call prod_vm_rs_domain opt_z_eqb kf args cur_st cache

(** val api_acc_bottom : access **)

let api_acc_bottom =
  acc_bottom

(** val api_acc_is_bottom : access -> bool **)

let api_acc_is_bottom =
  acc_is_bottom

(** val api_acc_is_included : access -> access -> bool **)

let api_acc_is_included =
  acc_is_included

(** val api_acc_join : access -> access -> access **)

let api_acc_join =
  acc_join

(** val api_acc_make : zone -> zone -> access **)

let api_acc_make =
  acc_make

(** val api_acc_add_read : zone -> access -> access **)

let api_acc_add_read =
  acc_add_read

(** val api_acc_add_write : zone -> access -> access **)

let api_acc_add_write =
  acc_add_write

(** val api_acc_keep_globals : (base_id0 -> bool) -> access -> access **)

let api_acc_keep_globals =
  acc_keep_globals_only

(** val api_stmt_access : imp_stmt -> access **)

let api_stmt_access =
  stmt_access

(** val api_use_spec :
    bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_use_spec =
  use_spec_instead_of_def

(** val api_analysis_target :
    Zarith_shim.z option -> bool -> bool -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> analysis_target **)

let api_analysis_target =
  analysis_target_dispatch

(** val api_merge_status :
    analysis_status -> analysis_status -> analysis_status **)

let api_merge_status =
  merge_status

(** val api_rec_make :
    Zarith_shim.z -> ((base_id0 * base_id0) * bool) list -> rec_info option **)

let api_rec_make =
  rec_make

(** val api_rec_revert : rec_info -> rec_info **)

let api_rec_revert =
  rec_revert

(** val api_rec_start_mem : rec_info -> rval store -> rval store **)

let api_rec_start_mem =
  start_recursive_mem

(** val api_rec_finalize_mem :
    rec_info -> rval store -> rval store -> rval store **)

let api_rec_finalize_mem =
  finalize_recursive_mem

(** val api_rec_finalize_oct_fixed :
    rec_info option -> rel_state -> rel_state -> rel_state **)

let api_rec_finalize_oct_fixed =
  oct_finalize_call_fixed

(** val api_rec_finalize_oct_upstream :
    rel_state -> rel_state -> rel_state **)

let api_rec_finalize_oct_upstream =
  oct_finalize_call_upstream

(** val api_rec_start_taint_fixed : rec_info -> taint_state -> taint_state **)

let api_rec_start_taint_fixed =
  taint_start_recursive_fixed

(** val api_rec_finalize_taint_fixed :
    rec_info -> taint_state -> taint_state -> taint_state **)

let api_rec_finalize_taint_fixed =
  taint_finalize_recursive_fixed

(** val api_rec_finalize_taint_upstream :
    base_id0 list -> taint_state -> taint_state -> taint_state **)

let api_rec_finalize_taint_upstream =
  taint_finalize_recursive_upstream

(** val api_taint_memexec_store_fixed :
    base_id0 list -> taint_state -> taint_state **)

let api_taint_memexec_store_fixed all_c_out post =
  taint_filter (taint_memexec_output_bases_fixed all_c_out post) post

(** val api_taint_memexec_store_upstream :
    base_id0 list -> taint_state -> taint_state **)

let api_taint_memexec_store_upstream =
  taint_filter

(** val api_taint_memexec_reuse :
    base_id0 list -> taint_state -> taint_state -> taint_state **)

let api_taint_memexec_reuse =
  taint_reuse

(** val memexec_exported_ops : Zarith_shim.z **)

let memexec_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
