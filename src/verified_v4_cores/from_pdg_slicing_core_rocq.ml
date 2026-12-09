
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

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n
 end

module Z =
 struct
  (** val of_nat : int -> Zarith_shim.z **)

  let of_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_zero)
      (fun n0 -> (Pos.of_succ_nat n0))
      n
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

(** val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list **)

let rec combine l l' =
  match l with
  | [] -> []
  | x :: tl ->
    (match l' with
     | [] -> []
     | y :: tl' -> (x, y) :: (combine tl tl'))

type loc = Zarith_shim.z

type zone = loc list

type stmt_id = Zarith_shim.z

type fun_id = Zarith_shim.z

(** val z_mem : loc -> zone -> bool **)

let rec z_mem x = function
| [] -> false
| y :: tl -> (||) (Zarith_shim.z_eqb x y) (z_mem x tl)

(** val z_add : loc -> zone -> zone **)

let z_add x z0 =
  if z_mem x z0 then z0 else x :: z0

(** val z_union : zone -> zone -> zone **)

let rec z_union z1 z2 =
  match z1 with
  | [] -> z2
  | x :: tl -> z_add x (z_union tl z2)

(** val z_inter : zone -> zone -> zone **)

let rec z_inter z1 z2 =
  match z1 with
  | [] -> []
  | x :: tl -> if z_mem x z2 then z_add x (z_inter tl z2) else z_inter tl z2

(** val z_diff : zone -> zone -> zone **)

let rec z_diff z1 z2 =
  match z1 with
  | [] -> []
  | x :: tl -> if z_mem x z2 then z_diff tl z2 else z_add x (z_diff tl z2)

(** val z_subset : zone -> zone -> bool **)

let rec z_subset z1 z2 =
  match z1 with
  | [] -> true
  | x :: tl -> (&&) (z_mem x z2) (z_subset tl z2)

(** val z_intersects : zone -> zone -> bool **)

let rec z_intersects z1 z2 =
  match z1 with
  | [] -> false
  | x :: tl -> (||) (z_mem x z2) (z_intersects tl z2)

(** val z_eqb : zone -> zone -> bool **)

let z_eqb z1 z2 =
  (&&) (z_subset z1 z2) (z_subset z2 z1)

(** val z_empty : zone **)

let z_empty =
  []

(** val z_singleton : loc -> zone **)

let z_singleton x =
  x :: []

(** val z_range : loc -> int -> zone **)

let rec z_range base len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n ->
    base :: (z_range (Zarith_shim.z_add base Zarith_shim.z_one) n))
    len

type store = loc -> Zarith_shim.z

(** val store_upd : store -> loc -> Zarith_shim.z -> store **)

let store_upd s x v y =
  if Zarith_shim.z_eqb y x then v else s y

type binop =
| BAdd
| BSub
| BMul
| BEq
| BLt

type expr =
| EConst of Zarith_shim.z
| EVar of loc
| ELoad of expr * zone
| EBinop of binop * expr * expr

(** val eval_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let eval_binop op v1 v2 =
  match op with
  | BAdd -> Zarith_shim.z_add v1 v2
  | BSub -> Zarith_shim.z_sub v1 v2
  | BMul -> Zarith_shim.z_mul v1 v2
  | BEq ->
    if Zarith_shim.z_eqb v1 v2 then Zarith_shim.z_one else Zarith_shim.z_zero
  | BLt ->
    if Zarith_shim.z_ltb v1 v2 then Zarith_shim.z_one else Zarith_shim.z_zero

(** val read_loc : (loc -> bool) -> store -> store -> loc -> Zarith_shim.z **)

let read_loc is_vol env_vol s x =
  if is_vol x then env_vol x else s x

(** val eval_expr :
    (loc -> bool) -> store -> store -> expr -> Zarith_shim.z **)

let rec eval_expr is_vol env_vol s = function
| EConst n -> n
| EVar x -> read_loc is_vol env_vol s x
| ELoad (addr, _) ->
  let a = eval_expr is_vol env_vol s addr in read_loc is_vol env_vol s a
| EBinop (op, e1, e2) ->
  eval_binop op (eval_expr is_vol env_vol s e1)
    (eval_expr is_vol env_vol s e2)

(** val expr_direct_deps : expr -> zone **)

let rec expr_direct_deps = function
| EConst _ -> z_empty
| EVar x -> z_singleton x
| ELoad (_, pts) -> pts
| EBinop (_, e1, e2) -> z_union (expr_direct_deps e1) (expr_direct_deps e2)

(** val expr_addr_deps : expr -> zone **)

let rec expr_addr_deps = function
| ELoad (addr, _) -> z_union (expr_direct_deps addr) (expr_addr_deps addr)
| EBinop (_, e1, e2) -> z_union (expr_addr_deps e1) (expr_addr_deps e2)
| _ -> z_empty

(** val expr_all_deps : expr -> zone **)

let expr_all_deps e =
  z_union (expr_direct_deps e) (expr_addr_deps e)

type stmt =
| SSkip
| SAssign of loc * expr
| SStore of expr * expr * zone
| SArrayInit of loc * int * (int * expr) list
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt
| SWhile of expr * stmt
| SAsm of zone * Zarith_shim.z

(** val store_zero_range : store -> loc -> int -> store **)

let rec store_zero_range s base len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> s)
    (fun n ->
    store_zero_range (store_upd s base Zarith_shim.z_zero)
      (Zarith_shim.z_add base Zarith_shim.z_one) n)
    len

(** val exec_array_inits :
    (loc -> bool) -> store -> loc -> (int * expr) list -> store -> store **)

let rec exec_array_inits is_vol env_vol base inits s =
  match inits with
  | [] -> s
  | p :: tl ->
    let (idx, e) = p in
    let v = eval_expr is_vol env_vol s e in
    exec_array_inits is_vol env_vol base tl
      (store_upd s (Zarith_shim.z_add base (Z.of_nat idx)) v)

(** val exec_asm_outs : zone -> Zarith_shim.z -> store -> store **)

let rec exec_asm_outs outs delta s =
  match outs with
  | [] -> s
  | x :: tl ->
    exec_asm_outs tl delta (store_upd s x (Zarith_shim.z_add (s x) delta))

(** val exec_stmt :
    int -> (loc -> bool) -> store -> store -> stmt -> store option **)

let rec exec_stmt fuel is_vol env_vol s st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun fuel' ->
    match st with
    | SSkip -> Some s
    | SAssign (x, e) -> Some (store_upd s x (eval_expr is_vol env_vol s e))
    | SStore (addr, e, _) ->
      let a = eval_expr is_vol env_vol s addr in
      let v = eval_expr is_vol env_vol s e in Some (store_upd s a v)
    | SArrayInit (base, len, inits) ->
      let s0 = store_zero_range s base len in
      Some (exec_array_inits is_vol env_vol base inits s0)
    | SSeq (s1, s2) ->
      (match exec_stmt fuel' is_vol env_vol s s1 with
       | Some s' -> exec_stmt fuel' is_vol env_vol s' s2
       | None -> None)
    | SIf (cond, s1, s2) ->
      if Zarith_shim.z_eqb (eval_expr is_vol env_vol s cond)
           Zarith_shim.z_zero
      then exec_stmt fuel' is_vol env_vol s s2
      else exec_stmt fuel' is_vol env_vol s s1
    | SWhile (cond, body) ->
      if Zarith_shim.z_eqb (eval_expr is_vol env_vol s cond)
           Zarith_shim.z_zero
      then Some s
      else (match exec_stmt fuel' is_vol env_vol s body with
            | Some s' ->
              exec_stmt fuel' is_vol env_vol s' (SWhile (cond, body))
            | None -> None)
    | SAsm (outs, delta) -> Some (exec_asm_outs outs delta s))
    fuel

type deps = { d_data : zone; d_indirect : zone }

(** val deps_bot : deps **)

let deps_bot =
  { d_data = z_empty; d_indirect = z_empty }

(** val deps_direct : zone -> deps **)

let deps_direct z0 =
  { d_data = z0; d_indirect = z_empty }

(** val deps_indirect : zone -> deps **)

let deps_indirect z0 =
  { d_data = z_empty; d_indirect = z0 }

(** val deps_to_zone : deps -> zone **)

let deps_to_zone d =
  z_union d.d_data d.d_indirect

(** val deps_join : deps -> deps -> deps **)

let deps_join d1 d2 =
  { d_data = (z_union d1.d_data d2.d_data); d_indirect =
    (z_union d1.d_indirect d2.d_indirect) }

(** val deps_add_indirect : deps -> zone -> deps **)

let deps_add_indirect d z0 =
  { d_data = d.d_data; d_indirect = (z_union d.d_indirect z0) }

(** val deps_is_bot : deps -> bool **)

let deps_is_bot d =
  match d.d_data with
  | [] -> (match d.d_indirect with
           | [] -> true
           | _ :: _ -> false)
  | _ :: _ -> false

(** val deps_sub : deps -> deps -> bool **)

let deps_sub d1 d2 =
  (&&) (z_subset d1.d_data d2.d_data) (z_subset d1.d_indirect d2.d_indirect)

type dou =
| Unassigned
| AssignedFrom of deps
| MaybeAssignedFrom of deps

(** val dou_join : dou -> dou -> dou **)

let dou_join u1 u2 =
  match u1 with
  | Unassigned ->
    (match u2 with
     | AssignedFrom d -> MaybeAssignedFrom d
     | x -> x)
  | AssignedFrom d1 ->
    (match u2 with
     | Unassigned -> MaybeAssignedFrom d1
     | AssignedFrom d2 -> AssignedFrom (deps_join d1 d2)
     | MaybeAssignedFrom d2 -> MaybeAssignedFrom (deps_join d1 d2))
  | MaybeAssignedFrom d1 ->
    (match u2 with
     | Unassigned -> MaybeAssignedFrom d1
     | AssignedFrom d2 -> MaybeAssignedFrom (deps_join d1 d2)
     | MaybeAssignedFrom d2 -> MaybeAssignedFrom (deps_join d1 d2))

(** val dou_deps_for : loc -> dou -> deps **)

let dou_deps_for x = function
| Unassigned -> deps_direct (z_singleton x)
| AssignedFrom d -> d
| MaybeAssignedFrom d -> deps_join d (deps_direct (z_singleton x))

(** val dou_zone_for : loc -> dou -> zone **)

let dou_zone_for x u =
  deps_to_zone (dou_deps_for x u)

type fm_assoc = (loc * dou) list

type from_mem =
| FM_Bottom
| FM_Top
| FM_Map of fm_assoc

(** val fm_empty : from_mem **)

let fm_empty =
  FM_Map []

(** val assoc_find : fm_assoc -> loc -> dou **)

let rec assoc_find m x =
  match m with
  | [] -> Unassigned
  | p :: tl ->
    let (y, u) = p in if Zarith_shim.z_eqb x y then u else assoc_find tl x

(** val assoc_set : fm_assoc -> loc -> dou -> fm_assoc **)

let rec assoc_set m x u =
  match m with
  | [] -> (x, u) :: []
  | p :: tl ->
    let (y, u0) = p in
    if Zarith_shim.z_eqb x y
    then (y, u) :: tl
    else (y, u0) :: (assoc_set tl x u)

(** val assoc_keys : fm_assoc -> zone **)

let rec assoc_keys = function
| [] -> []
| p :: tl -> let (y, _) = p in z_add y (assoc_keys tl)

(** val assoc_join_at : fm_assoc -> fm_assoc -> zone -> fm_assoc **)

let assoc_join_at m1 m2 keys =
  map (fun x -> (x, (dou_join (assoc_find m1 x) (assoc_find m2 x)))) keys

(** val fm_join : from_mem -> from_mem -> from_mem **)

let fm_join fm1 fm2 =
  match fm1 with
  | FM_Bottom -> fm2
  | FM_Top -> (match fm2 with
               | FM_Bottom -> fm1
               | _ -> FM_Top)
  | FM_Map m1 ->
    (match fm2 with
     | FM_Bottom -> fm1
     | FM_Top -> FM_Top
     | FM_Map m2 ->
       FM_Map (assoc_join_at m1 m2 (z_union (assoc_keys m1) (assoc_keys m2))))

(** val fm_find_zone_assoc : (loc -> bool) -> fm_assoc -> zone -> deps **)

let rec fm_find_zone_assoc is_vol m = function
| [] -> deps_bot
| x :: tl ->
  let dx =
    if is_vol x
    then deps_direct (z_singleton x)
    else dou_deps_for x (assoc_find m x)
  in
  deps_join dx (fm_find_zone_assoc is_vol m tl)

(** val fm_substitute : (loc -> bool) -> from_mem -> deps -> deps option **)

let fm_substitute is_vol fm d =
  if deps_is_bot d
  then Some deps_bot
  else (match fm with
        | FM_Bottom -> Some deps_bot
        | FM_Top -> None
        | FM_Map m ->
          let from_data = fm_find_zone_assoc is_vol m d.d_data in
          let from_ind = fm_find_zone_assoc is_vol m d.d_indirect in
          Some { d_data = from_data.d_data; d_indirect =
          (z_union from_data.d_indirect (deps_to_zone from_ind)) })

(** val fm_compose : (loc -> bool) -> from_mem -> from_mem -> from_mem **)

let fm_compose is_vol fm_after fm_before =
  match fm_after with
  | FM_Bottom -> FM_Bottom
  | FM_Top -> (match fm_before with
               | FM_Bottom -> FM_Bottom
               | _ -> FM_Top)
  | FM_Map m2 ->
    (match fm_before with
     | FM_Map m1 ->
       let ks = z_union (assoc_keys m1) (assoc_keys m2) in
       let step = fun x ->
         match assoc_find m2 x with
         | Unassigned -> assoc_find m1 x
         | AssignedFrom d2 ->
           (match fm_substitute is_vol (FM_Map m1) d2 with
            | Some d' -> AssignedFrom d'
            | None -> AssignedFrom d2)
         | MaybeAssignedFrom d2 ->
           let d' =
             match fm_substitute is_vol (FM_Map m1) d2 with
             | Some ds -> ds
             | None -> d2
           in
           dou_join (MaybeAssignedFrom d') (assoc_find m1 x)
       in
       FM_Map (map (fun x -> (x, (step x))) ks)
     | x -> x)

(** val assoc_bind_one :
    (loc -> bool) -> bool -> fm_assoc -> loc -> deps -> fm_assoc **)

let assoc_bind_one is_vol exact m x d =
  let eff_exact = (&&) exact (negb (is_vol x)) in
  if eff_exact
  then assoc_set m x (AssignedFrom d)
  else assoc_set m x (dou_join (assoc_find m x) (MaybeAssignedFrom d))

(** val assoc_bind_zone :
    (loc -> bool) -> bool -> fm_assoc -> zone -> deps -> fm_assoc **)

let rec assoc_bind_zone is_vol exact m z0 d =
  match z0 with
  | [] -> m
  | x :: tl ->
    assoc_bind_zone is_vol exact (assoc_bind_one is_vol exact m x d) tl d

(** val fm_bind :
    (loc -> bool) -> bool -> from_mem -> zone -> deps -> from_mem **)

let fm_bind is_vol exact fm z0 d =
  match fm with
  | FM_Map m ->
    let is_single =
      match z0 with
      | [] -> false
      | _ :: l0 -> (match l0 with
                    | [] -> true
                    | _ :: _ -> false)
    in
    FM_Map (assoc_bind_zone is_vol ((&&) exact is_single) m z0 d)
  | x -> x

(** val fm_eval_expr_deps :
    (loc -> bool) -> from_mem -> expr -> deps option **)

let fm_eval_expr_deps is_vol fm e =
  fm_substitute is_vol fm { d_data = (expr_direct_deps e); d_indirect =
    (expr_addr_deps e) }

(** val fm_fold_array_inits :
    (loc -> bool) -> zone -> loc -> (int * expr) list -> from_mem -> from_mem **)

let rec fm_fold_array_inits is_vol ctrl base inits fm =
  match inits with
  | [] -> fm
  | p :: tl ->
    let (idx, e) = p in
    (match fm_eval_expr_deps is_vol fm e with
     | Some de ->
       let fm' =
         fm_bind is_vol true fm
           ((Zarith_shim.z_add base (Z.of_nat idx)) :: [])
           (deps_add_indirect de ctrl)
       in
       fm_fold_array_inits is_vol ctrl base tl fm'
     | None -> FM_Top)

(** val assoc_zero_range :
    (loc -> bool) -> zone -> fm_assoc -> loc -> int -> fm_assoc **)

let rec assoc_zero_range is_vol ctrl m base len =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> m)
    (fun n ->
    assoc_zero_range is_vol ctrl
      (assoc_bind_one is_vol true m base (deps_indirect ctrl))
      (Zarith_shim.z_add base Zarith_shim.z_one) n)
    len

(** val fm_array_init :
    (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
    from_mem **)

let fm_array_init is_vol ctrl base len inits = function
| FM_Map m ->
  let fm0 = FM_Map (assoc_zero_range is_vol ctrl m base len) in
  fm_fold_array_inits is_vol ctrl base inits fm0
| x -> x

type assigns_clause = { ac_over : zone; ac_under : zone; ac_from : zone }

(** val proto_collect_deps : assigns_clause list -> loc -> deps **)

let rec proto_collect_deps clauses x =
  match clauses with
  | [] -> deps_bot
  | c :: tl ->
    let rest = proto_collect_deps tl x in
    if z_mem x c.ac_over then deps_join (deps_direct c.ac_from) rest else rest

(** val proto_sure_overwrite : assigns_clause list -> loc -> bool **)

let rec proto_sure_overwrite clauses x =
  match clauses with
  | [] -> false
  | c :: tl ->
    (||) ((&&) (z_mem x c.ac_under) (negb (z_mem x c.ac_from)))
      (proto_sure_overwrite tl x)

(** val proto_all_targets : assigns_clause list -> zone **)

let rec proto_all_targets = function
| [] -> []
| c :: tl -> z_union c.ac_over (proto_all_targets tl)

(** val fm_from_prototype :
    (loc -> bool) -> assigns_clause list -> from_mem **)

let fm_from_prototype is_vol clauses =
  let targets = proto_all_targets clauses in
  let mk_entry = fun x ->
    let d = proto_collect_deps clauses x in
    if (&&) ((&&) (proto_sure_overwrite clauses x) (negb (is_vol x)))
         (negb (z_mem x d.d_data))
    then (x, (AssignedFrom d))
    else (x, (MaybeAssignedFrom d))
  in
  FM_Map (map mk_entry targets)

(** val dou_le : dou -> dou -> bool **)

let dou_le u1 u2 =
  match u1 with
  | Unassigned -> (match u2 with
                   | AssignedFrom _ -> false
                   | _ -> true)
  | AssignedFrom d1 ->
    (match u2 with
     | Unassigned -> false
     | AssignedFrom d2 -> deps_sub d1 d2
     | MaybeAssignedFrom d2 -> deps_sub d1 d2)
  | MaybeAssignedFrom d1 ->
    (match u2 with
     | MaybeAssignedFrom d2 -> deps_sub d1 d2
     | _ -> false)

(** val fm_le_sound : from_mem -> from_mem -> bool **)

let fm_le_sound fm1 fm2 =
  match fm1 with
  | FM_Bottom -> true
  | FM_Top -> (match fm2 with
               | FM_Top -> true
               | _ -> false)
  | FM_Map m1 ->
    (match fm2 with
     | FM_Bottom -> false
     | FM_Top -> true
     | FM_Map m2 ->
       forallb (fun x -> dou_le (assoc_find m1 x) (assoc_find m2 x))
         (z_union (assoc_keys m1) (assoc_keys m2)))

(** val wloop_iter :
    (loc -> bool) -> zone -> expr -> (zone -> from_mem -> from_mem) -> int ->
    from_mem -> from_mem **)

let rec wloop_iter is_vol ctrl cond step_body n cur =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> FM_Top)
    (fun n' ->
    match cur with
    | FM_Map _ ->
      (match fm_eval_expr_deps is_vol cur cond with
       | Some dc ->
         let ctrl' = z_union ctrl (deps_to_zone dc) in
         let step = step_body ctrl' cur in
         let next = fm_join cur step in
         if fm_le_sound next cur
         then cur
         else wloop_iter is_vol ctrl cond step_body n' next
       | None -> FM_Top)
    | x -> x)
    n

(** val from_stmt_clean :
    int -> (loc -> bool) -> zone -> stmt -> from_mem -> from_mem **)

let rec from_stmt_clean fuel is_vol ctrl st fm = match fm with
| FM_Map _ ->
  (match st with
   | SSkip -> fm
   | SAssign (x, e) ->
     (match fm_eval_expr_deps is_vol fm e with
      | Some de ->
        fm_bind is_vol true fm (x :: []) (deps_add_indirect de ctrl)
      | None -> FM_Top)
   | SStore (addr, e, targets) ->
     (match fm_eval_expr_deps is_vol fm addr with
      | Some da ->
        (match fm_eval_expr_deps is_vol fm e with
         | Some de ->
           let ind = z_union ctrl (deps_to_zone da) in
           fm_bind is_vol true fm targets (deps_add_indirect de ind)
         | None -> FM_Top)
      | None -> FM_Top)
   | SArrayInit (base, len, inits) ->
     fm_array_init is_vol ctrl base len inits fm
   | SSeq (s1, s2) ->
     let fm1 = from_stmt_clean fuel is_vol ctrl s1 fm in
     from_stmt_clean fuel is_vol ctrl s2 fm1
   | SIf (cond, s1, s2) ->
     (match fm_eval_expr_deps is_vol fm cond with
      | Some dc ->
        let ctrl' = z_union ctrl (deps_to_zone dc) in
        let fm1 = from_stmt_clean fuel is_vol ctrl' s1 fm in
        let fm2 = from_stmt_clean fuel is_vol ctrl' s2 fm in fm_join fm1 fm2
      | None -> FM_Top)
   | SWhile (cond, body) ->
     wloop_iter is_vol ctrl cond (fun c' cur ->
       from_stmt_clean fuel is_vol c' body cur) (Stdlib.succ fuel) fm
   | SAsm (outs, _) ->
     (match fm with
      | FM_Map m ->
        FM_Map (assoc_bind_zone is_vol false m outs (deps_indirect ctrl))
      | _ -> fm))
| x -> x

type fun_summary = { fs_mem : from_mem; fs_ret : deps }

(** val from_recursive_summary : bool -> fun_summary -> fun_summary **)

let from_recursive_summary in_cycle body_sum =
  if in_cycle then { fs_mem = FM_Top; fs_ret = body_sum.fs_ret } else body_sum

(** val substitute_formals_deps : (loc * deps) list -> deps -> deps **)

let substitute_formals_deps bindings d =
  let lookup = fun x ->
    match find (fun p -> Zarith_shim.z_eqb (fst p) x) bindings with
    | Some p -> let (_, da) = p in da
    | None -> deps_direct (z_singleton x)
  in
  let subst_z =
    let rec subst_z = function
    | [] -> deps_bot
    | x :: tl -> deps_join (lookup x) (subst_z tl)
    in subst_z
  in
  let d1 = subst_z d.d_data in
  let d2 = subst_z d.d_indirect in
  { d_data = d1.d_data; d_indirect =
  (z_union d1.d_indirect (deps_to_zone d2)) }

(** val callwise_indirect_merge : ((loc * deps) list * deps) list -> deps **)

let rec callwise_indirect_merge = function
| [] -> deps_bot
| p :: tl ->
  let (binds, ret_d) = p in
  deps_join (substitute_formals_deps binds ret_d) (callwise_indirect_merge tl)

(** val callwise_return_summary : bool -> from_mem -> deps -> fun_summary **)

let callwise_return_summary call_ret_reachable fm ret_d =
  if call_ret_reachable
  then { fs_mem = fm; fs_ret = ret_d }
  else { fs_mem = FM_Bottom; fs_ret = deps_bot }

(** val fm_dep_zone : (loc -> bool) -> fm_assoc -> loc -> zone **)

let fm_dep_zone is_vol m x =
  if is_vol x
  then z_add x (dou_zone_for x (assoc_find m x))
  else dou_zone_for x (assoc_find m x)

type node_id = Zarith_shim.z

type node_set = node_id list

type cfg = { cfg_nodes : node_set; cfg_exit : node_id;
             cfg_edges : (node_id * node_id) list }

(** val cfg_succs : cfg -> node_id -> node_set **)

let cfg_succs g u =
  map snd (filter (fun e -> Zarith_shim.z_eqb (fst e) u) g.cfg_edges)

(** val cfg_preds : cfg -> node_id -> node_set **)

let cfg_preds g v =
  map fst (filter (fun e -> Zarith_shim.z_eqb (snd e) v) g.cfg_edges)

type pdom_map = (node_id * node_set) list

(** val pdom_get : pdom_map -> node_set -> node_id -> node_set **)

let rec pdom_get pm dflt u =
  match pm with
  | [] -> dflt
  | p :: tl ->
    let (k, s) = p in if Zarith_shim.z_eqb u k then s else pdom_get tl dflt u

(** val z_inter_all : node_set -> node_set list -> node_set **)

let rec z_inter_all all = function
| [] -> all
| s :: tl ->
  (match tl with
   | [] -> s
   | _ :: _ -> z_inter s (z_inter_all all tl))

(** val pdom_step_node : cfg -> pdom_map -> node_id -> node_set **)

let pdom_step_node g pm u =
  if Zarith_shim.z_eqb u g.cfg_exit
  then z_singleton u
  else let ss = cfg_succs g u in
       (match ss with
        | [] -> z_singleton u
        | _ :: _ ->
          z_add u (z_inter_all g.cfg_nodes (map (pdom_get pm g.cfg_nodes) ss)))

(** val pdom_step : cfg -> pdom_map -> pdom_map **)

let pdom_step g pm =
  map (fun u -> (u, (pdom_step_node g pm u))) g.cfg_nodes

(** val pdom_init : cfg -> pdom_map **)

let pdom_init g =
  map (fun u -> (u,
    (if Zarith_shim.z_eqb u g.cfg_exit then z_singleton u else g.cfg_nodes)))
    g.cfg_nodes

(** val pdom_iter : cfg -> int -> pdom_map -> pdom_map **)

let rec pdom_iter g fuel pm =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> pm)
    (fun n -> pdom_iter g n (pdom_step g pm))
    fuel

(** val pdom_compute : cfg -> int -> pdom_map **)

let pdom_compute g fuel =
  pdom_iter g fuel (pdom_init g)

(** val ctrl_dpd_of : cfg -> pdom_map -> node_id -> node_set **)

let ctrl_dpd_of g pm a =
  let pa = pdom_get pm g.cfg_nodes a in
  fold_right (fun w acc ->
    let pw = pdom_get pm g.cfg_nodes w in z_union (z_diff pw pa) acc) z_empty
    (cfg_succs g a)

type loc_info_map = (loc * node_set) list

type pdg_state =
| PS_Bottom
| PS_Top
| PS_State of loc_info_map * zone

(** val li_find : loc_info_map -> loc -> node_set **)

let rec li_find m x =
  match m with
  | [] -> []
  | p :: tl ->
    let (y, ns) = p in if Zarith_shim.z_eqb x y then ns else li_find tl x

(** val li_set : loc_info_map -> loc -> node_set -> loc_info_map **)

let rec li_set m x ns =
  match m with
  | [] -> (x, ns) :: []
  | p :: tl ->
    let (y, ns0) = p in
    if Zarith_shim.z_eqb x y
    then (y, ns) :: tl
    else (y, ns0) :: (li_set tl x ns)

(** val li_keys : loc_info_map -> zone **)

let rec li_keys = function
| [] -> []
| p :: tl -> let (y, _) = p in z_add y (li_keys tl)

(** val pdg_state_le : pdg_state -> pdg_state -> bool **)

let pdg_state_le s1 s2 =
  match s1 with
  | PS_Bottom -> true
  | PS_Top -> (match s2 with
               | PS_Top -> true
               | _ -> false)
  | PS_State (m1, u1) ->
    (match s2 with
     | PS_Bottom -> false
     | PS_Top -> true
     | PS_State (m2, u2) ->
       (&&)
         (forallb (fun x -> z_subset (li_find m1 x) (li_find m2 x))
           (li_keys m1))
         (z_subset u2 u1))

(** val pdg_state_test_and_merge :
    pdg_state -> pdg_state -> bool * pdg_state **)

let pdg_state_test_and_merge old new_ =
  if pdg_state_le new_ old
  then (false, old)
  else (match old with
        | PS_Bottom -> (true, new_)
        | PS_Top ->
          (match new_ with
           | PS_Bottom -> (false, old)
           | _ -> (true, PS_Top))
        | PS_State (m1, u1) ->
          (match new_ with
           | PS_Bottom -> (false, old)
           | PS_Top -> (true, PS_Top)
           | PS_State (m2, u2) ->
             let ks = z_union (li_keys m1) (li_keys m2) in
             let m' =
               map (fun x -> (x, (z_union (li_find m1 x) (li_find m2 x)))) ks
             in
             (true, (PS_State (m', (z_inter u1 u2))))))

(** val pdg_state_write_one :
    (loc -> bool) -> bool -> node_id -> loc -> pdg_state -> pdg_state **)

let pdg_state_write_one is_vol exact w x = function
| PS_State (m, u) ->
  if (&&) exact (negb (is_vol x))
  then PS_State ((li_set m x (w :: [])), (z_add x u))
  else PS_State ((li_set m x (z_add w (li_find m x))), u)
| x0 -> x0

(** val pdg_state_write_range :
    (loc -> bool) -> node_id -> loc -> int -> pdg_state -> pdg_state **)

let rec pdg_state_write_range is_vol w base len st =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> st)
    (fun n ->
    pdg_state_write_range is_vol w (Zarith_shim.z_add base Zarith_shim.z_one)
      n (pdg_state_write_one is_vol true w base st))
    len

type dpd_kind =
| DData
| DAddr
| DCtrl

type pdg_edge = { pe_src : node_id; pe_dst : node_id; pe_kind : dpd_kind;
                  pe_zone : zone option }

type pdg_graph = { pg_nodes : node_set; pg_edges : pdg_edge list }

(** val pdg_direct_dpds : pdg_graph -> node_id -> node_set **)

let pdg_direct_dpds g dst =
  map (fun p -> p.pe_src)
    (filter (fun e -> Zarith_shim.z_eqb e.pe_dst dst) g.pg_edges)

(** val pdg_direct_codpds : pdg_graph -> node_id -> node_set **)

let pdg_direct_codpds g src =
  map (fun p -> p.pe_dst)
    (filter (fun e -> Zarith_shim.z_eqb e.pe_src src) g.pg_edges)

(** val pdg_backward_step : pdg_graph -> node_set -> node_set **)

let rec pdg_backward_step g = function
| [] -> []
| u :: tl -> z_union (z_add u (pdg_direct_dpds g u)) (pdg_backward_step g tl)

(** val pdg_backward_slice : pdg_graph -> int -> node_set -> node_set **)

let rec pdg_backward_slice g fuel seeds =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> seeds)
    (fun n ->
    let next = pdg_backward_step g seeds in
    if z_subset next seeds then seeds else pdg_backward_slice g n next)
    fuel

(** val pdg_forward_step : pdg_graph -> node_set -> node_set **)

let rec pdg_forward_step g = function
| [] -> []
| u :: tl -> z_union (z_add u (pdg_direct_codpds g u)) (pdg_forward_step g tl)

(** val pdg_forward_impact : pdg_graph -> int -> node_set -> node_set **)

let rec pdg_forward_impact g fuel seeds =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> seeds)
    (fun n ->
    let next = pdg_forward_step g seeds in
    if z_subset next seeds then seeds else pdg_forward_impact g n next)
    fuel

(** val pdg_build_call_ctrl_edges :
    node_id -> node_set -> node_set -> pdg_edge list **)

let pdg_build_call_ctrl_edges call_ctrl func_dpds func_decl =
  app
    (map (fun n -> { pe_src = n; pe_dst = call_ctrl; pe_kind = DAddr;
      pe_zone = None }) func_dpds)
    (map (fun n -> { pe_src = n; pe_dst = call_ctrl; pe_kind = DData;
      pe_zone = None }) func_decl)

(** val pdg_spec_ret_deps :
    pdg_state -> pdg_state -> zone -> node_set * zone **)

let pdg_spec_ret_deps pre_state _ ret_zone =
  match pre_state with
  | PS_State (m, u) ->
    let nodes =
      fold_right (fun x acc -> z_union (li_find m x) acc) z_empty ret_zone
    in
    let undef = z_diff ret_zone u in (nodes, undef)
  | _ -> ([], ret_zone)

(** val pdg_nodes_at_stmt :
    bool -> pdg_state -> pdg_state list -> loc -> node_set **)

let pdg_nodes_at_stmt before pre_state exit_states x =
  if before
  then (match pre_state with
        | PS_State (m, _) -> li_find m x
        | _ -> [])
  else fold_right (fun st acc ->
         match st with
         | PS_State (m, _) -> z_union (li_find m x) acc
         | _ -> acc) [] exit_states

type 'a pdg_sig = { ps_in_params : (Zarith_shim.z * 'a) list;
                    ps_outputs : (zone * 'a) list;
                    ps_implicit_inputs : (zone * 'a) list }

(** val merge_zone_alist :
    ('a1 -> 'a1 -> 'a1) -> (zone * 'a1) list -> (zone * 'a1) list ->
    (zone * 'a1) list **)

let rec merge_zone_alist comb l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl ->
    let (z0, a) = p in
    let rec_l = merge_zone_alist comb tl l2 in
    (match find (fun p0 -> z_eqb (fst p0) z0) rec_l with
     | Some p0 ->
       let (_, a2) = p0 in
       (z0,
       (comb a a2)) :: (filter (fun p1 -> negb (z_eqb (fst p1) z0)) rec_l)
     | None -> (z0, a) :: rec_l)

(** val pdg_sig_merge :
    ('a1 -> 'a1 -> 'a1) -> 'a1 pdg_sig -> 'a1 pdg_sig -> 'a1 pdg_sig **)

let pdg_sig_merge comb s1 s2 =
  { ps_in_params = (app s1.ps_in_params s2.ps_in_params); ps_outputs =
    (merge_zone_alist comb s1.ps_outputs s2.ps_outputs); ps_implicit_inputs =
    (merge_zone_alist comb s1.ps_implicit_inputs s2.ps_implicit_inputs) }

type slice_mark =
| MBot
| MSpare
| MCav of bool * bool * bool

(** val mark_make : bool -> bool -> bool -> slice_mark **)

let mark_make addr data ctrl =
  if (&&) ((&&) (negb addr) (negb data)) (negb ctrl)
  then MBot
  else MCav (addr, data, ctrl)

(** val mark_is_addr : slice_mark -> bool **)

let mark_is_addr = function
| MCav (a, _, _) -> a
| _ -> false

(** val mark_is_data : slice_mark -> bool **)

let mark_is_data = function
| MCav (_, d, _) -> d
| _ -> false

(** val bool_le : bool -> bool -> bool **)

let bool_le b1 b2 =
  (||) (negb b1) b2

(** val mark_le : slice_mark -> slice_mark -> bool **)

let mark_le m1 m2 =
  match m1 with
  | MBot -> true
  | MSpare -> (match m2 with
               | MBot -> false
               | _ -> true)
  | MCav (a1, d1, c1) ->
    (match m2 with
     | MCav (a2, d2, c2) ->
       (&&) ((&&) (bool_le a1 a2) (bool_le d1 d2)) (bool_le c1 c2)
     | _ -> false)

(** val mark_merge : slice_mark -> slice_mark -> slice_mark **)

let mark_merge m1 m2 =
  match m1 with
  | MBot -> m2
  | MSpare -> (match m2 with
               | MBot -> m1
               | _ -> m2)
  | MCav (a1, d1, c1) ->
    (match m2 with
     | MCav (a2, d2, c2) -> MCav (((||) a1 a2), ((||) d1 d2), ((||) c1 c2))
     | _ -> m1)

(** val mark_minus : slice_mark -> slice_mark -> slice_mark **)

let mark_minus m1 m2 =
  if mark_le m1 m2
  then MBot
  else (match m1 with
        | MBot -> MBot
        | MSpare -> (match m2 with
                     | MBot -> MSpare
                     | _ -> MBot)
        | MCav (a1, d1, c1) ->
          (match m2 with
           | MCav (a2, d2, c2) ->
             let a = (&&) a1 (negb a2) in
             let d = (&&) d1 (negb d2) in
             let c = (&&) c1 (negb c2) in mark_make a d c
           | _ -> MCav (a1, d1, c1)))

(** val stmt_may_write : stmt -> zone **)

let rec stmt_may_write = function
| SSkip -> z_empty
| SAssign (x, _) -> z_singleton x
| SStore (_, _, targets) -> targets
| SArrayInit (base, len, _) -> z_range base len
| SSeq (s1, s2) -> z_union (stmt_may_write s1) (stmt_may_write s2)
| SIf (_, s1, s2) -> z_union (stmt_may_write s1) (stmt_may_write s2)
| SWhile (_, body) -> stmt_may_write body
| SAsm (outs, _) -> outs

(** val array_inits_deps : (int * expr) list -> zone **)

let rec array_inits_deps = function
| [] -> z_empty
| p :: tl -> let (_, e) = p in z_union (expr_all_deps e) (array_inits_deps tl)

(** val stmt_all_reads : stmt -> zone **)

let rec stmt_all_reads = function
| SSkip -> z_empty
| SAssign (_, e) -> expr_all_deps e
| SStore (addr, e, _) -> z_union (expr_all_deps addr) (expr_all_deps e)
| SArrayInit (_, _, inits) -> array_inits_deps inits
| SSeq (s1, s2) -> z_union (stmt_all_reads s1) (stmt_all_reads s2)
| SIf (c, s1, s2) ->
  z_union (expr_all_deps c) (z_union (stmt_all_reads s1) (stmt_all_reads s2))
| SWhile (c, body) -> z_union (expr_all_deps c) (stmt_all_reads body)
| SAsm (outs, _) -> outs

(** val needed_vars : (loc -> bool) -> stmt -> zone -> zone **)

let rec needed_vars is_vol st crit =
  match st with
  | SSkip -> crit
  | SAssign (x, e) ->
    if z_mem x crit
    then let base_c = if is_vol x then crit else z_diff crit (z_singleton x)
         in
         z_union base_c (expr_all_deps e)
    else crit
  | SStore (addr, e, targets) ->
    if z_intersects targets crit
    then z_union crit (z_union (expr_all_deps addr) (expr_all_deps e))
    else crit
  | SArrayInit (base, len, inits) ->
    if z_intersects (z_range base len) crit
    then z_union crit (array_inits_deps inits)
    else crit
  | SSeq (s1, s2) ->
    let c2 = needed_vars is_vol s2 crit in needed_vars is_vol s1 c2
  | SIf (c, s1, s2) ->
    if z_intersects (stmt_may_write (SIf (c, s1, s2))) crit
    then z_union (expr_all_deps c)
           (z_union (needed_vars is_vol s1 crit) (needed_vars is_vol s2 crit))
    else crit
  | SWhile (c, body) ->
    if z_intersects (stmt_may_write body) crit
    then z_union crit (z_union (expr_all_deps c) (stmt_all_reads body))
    else crit
  | SAsm (outs, _) ->
    if z_intersects outs crit then z_union crit outs else crit

(** val slice_stmt : (loc -> bool) -> stmt -> zone -> stmt **)

let rec slice_stmt is_vol st crit =
  match st with
  | SSkip -> SSkip
  | SAssign (x, e) -> if z_mem x crit then SAssign (x, e) else SSkip
  | SStore (addr, e, targets) ->
    if z_intersects targets crit then SStore (addr, e, targets) else SSkip
  | SArrayInit (base, len, inits) ->
    if z_intersects (z_range base len) crit
    then SArrayInit (base, len, inits)
    else SSkip
  | SSeq (s1, s2) ->
    let c2 = needed_vars is_vol s2 crit in
    SSeq ((slice_stmt is_vol s1 c2), (slice_stmt is_vol s2 crit))
  | SIf (c, s1, s2) ->
    if z_intersects (stmt_may_write (SIf (c, s1, s2))) crit
    then SIf (c, (slice_stmt is_vol s1 crit), (slice_stmt is_vol s2 crit))
    else SSkip
  | SWhile (c, body) ->
    if z_intersects (stmt_may_write body) crit
    then SWhile (c, body)
    else SSkip
  | SAsm (outs, delta) ->
    if z_intersects outs crit then SAsm (outs, delta) else SSkip

type fun_sig_flags = { fsf_addr_taken : bool; fsf_is_extern : bool;
                       fsf_is_main : bool; fsf_use_spec : bool }

(** val can_prune_params : fun_sig_flags -> bool **)

let can_prune_params fl =
  (&&)
    ((&&) ((&&) (negb fl.fsf_addr_taken) (negb fl.fsf_is_extern))
      (negb fl.fsf_is_main))
    (negb fl.fsf_use_spec)

(** val prune_call_params :
    fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list **)

let prune_call_params fl used_flags args =
  if can_prune_params fl
  then map snd (filter fst (combine used_flags args))
  else args

(** val prune_globals : zone -> zone -> zone -> zone **)

let prune_globals c_used_globals acsl_used_globals all_globs =
  filter (fun g -> (||) (z_mem g c_used_globals) (z_mem g acsl_used_globals))
    all_globs

(** val sparecode_annot_visible : bool -> bool -> bool -> bool **)

let sparecode_annot_visible sparecode_annot stmt_reachable deps_marked =
  (&&) ((&&) sparecode_annot stmt_reachable) deps_marked

(** val slicing_propagate_inimpl : zone -> zone -> zone **)

let slicing_propagate_inimpl =
  z_union

type rw_stmt_kind =
| RW_Assign of zone * zone
| RW_Return of zone option
| RW_Other

(** val slice_rd_zone : rw_stmt_kind -> zone **)

let slice_rd_zone = function
| RW_Assign (rd, _) -> rd
| RW_Return rd0 -> (match rd0 with
                    | Some rd -> rd
                    | None -> z_empty)
| RW_Other -> z_empty

(** val postcond_visible : node_set option -> (node_id -> bool) -> bool **)

let postcond_visible data_nodes is_marked =
  match data_nodes with
  | Some ns -> forallb is_marked ns
  | None -> false

type impact_node_kind =
| INK_Stmt of stmt_id
| INK_InCtrl of fun_id
| INK_InParam of fun_id * Zarith_shim.z
| INK_InImpl of fun_id * zone
| INK_CallOut of stmt_id * zone

(** val impact_filter : impact_node_kind -> zone -> bool **)

let impact_filter _ = function
| [] -> false
| _ :: _ -> true

type todo_entry = { te_init : bool; te_zone : zone }

type todo_map = (node_id * todo_entry) list

(** val todo_find : todo_map -> node_id -> todo_entry option **)

let rec todo_find tm n =
  match tm with
  | [] -> None
  | p :: tl ->
    let (k, e) = p in if Zarith_shim.z_eqb n k then Some e else todo_find tl n

(** val todo_set : todo_map -> node_id -> todo_entry -> todo_map **)

let rec todo_set tm n e =
  match tm with
  | [] -> (n, e) :: []
  | p :: tl ->
    let (k, e0) = p in
    if Zarith_shim.z_eqb n k
    then (k, e) :: tl
    else (k, e0) :: (todo_set tl n e)

(** val impact_add_todo : todo_map -> node_id -> bool -> zone -> todo_map **)

let impact_add_todo tm n init z0 =
  match todo_find tm n with
  | Some cur ->
    todo_set tm n { te_init = ((&&) cur.te_init init); te_zone =
      (z_union cur.te_zone z0) }
  | None -> todo_set tm n { te_init = init; te_zone = z0 }

(** val impact_downward_inimpl : zone -> zone -> zone **)

let impact_downward_inimpl =
  z_inter

(** val impact_call_out_safe : pdg_state option -> zone -> node_set **)

let impact_call_out_safe callee_last_state out_z =
  match callee_last_state with
  | Some p ->
    (match p with
     | PS_State (m, _) ->
       fold_right (fun x acc -> z_union (li_find m x) acc) [] out_z
     | _ -> [])
  | None -> []

(** val impact_outputs : (loc -> bool) -> fm_assoc -> zone -> zone -> zone **)

let impact_outputs is_vol m src_mut candidates =
  filter (fun out -> z_intersects (fm_dep_zone is_vol m out) src_mut)
    candidates

type ds_state =
| DS_NotSeen
| DS_SameVal
| DS_Modif
| DS_Start

(** val ds_transfer : bool -> ds_state -> ds_state **)

let ds_transfer modif = function
| DS_NotSeen -> DS_NotSeen
| DS_Modif -> DS_Modif
| _ -> if modif then DS_Modif else DS_SameVal

(** val ds_stmt_modifies : stmt -> zone -> bool **)

let ds_stmt_modifies st z0 =
  z_intersects (stmt_may_write st) z0

(** val beh_implies : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let beh_implies beh_src beh_dst =
  match beh_src with
  | Some b1 ->
    (match beh_dst with
     | Some b2 -> Zarith_shim.z_eqb b1 b2
     | None -> false)
  | None -> true

(** val datascope_can_prove_assert :
    (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let datascope_can_prove_assert is_vol mid beh_src loc_src val_src beh_dst loc_dst val_dst =
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_eqb loc_src loc_dst)
          (Zarith_shim.z_eqb val_src val_dst))
        (negb (is_vol loc_src)))
      (negb (ds_stmt_modifies mid (z_singleton loc_src))))
    (beh_implies beh_src beh_dst)

(** val zones_compound_init_bw : loc -> (int * expr) list -> zone -> zone **)

let rec zones_compound_init_bw base inits acc =
  match inits with
  | [] -> acc
  | p :: tl ->
    let (idx, e) = p in
    let acc_after = zones_compound_init_bw base tl acc in
    let elem = Zarith_shim.z_add base (Z.of_nat idx) in
    if z_mem elem acc_after
    then z_union (z_diff acc_after (z_singleton elem)) (expr_all_deps e)
    else acc_after

(** val zones_process_one_call :
    zone -> loc option -> zone -> (zone -> zone) -> zone **)

let zones_process_one_call data ret_dst ret_dpds apply_froms_mem =
  match ret_dst with
  | Some lv ->
    if z_mem lv data
    then let rem = z_diff data (z_singleton lv) in
         z_union ret_dpds (apply_froms_mem rem)
    else apply_froms_mem data
  | None -> apply_froms_mem data

(** val zones_combine_stmt_data : zone -> zone -> zone option **)

let zones_combine_stmt_data old new_ =
  if z_subset new_ old then None else Some (z_union old new_)

type call_graph_defs = { cgd_intra_defs : (fun_id -> zone -> node_set * zone);
                         cgd_callers : (fun_id -> fun_id list) }

(** val defs_ascend_callers :
    call_graph_defs -> int -> fun_id list -> fun_id -> zone -> node_set * zone **)

let rec defs_ascend_callers cg fuel visited cur_f z0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> ([], z0))
    (fun n ->
    if z_mem cur_f visited
    then ([], z_empty)
    else let visited' = z_add cur_f visited in
         let (d_here, undef_here) = cg.cgd_intra_defs cur_f z0 in
         (match undef_here with
          | [] -> (d_here, z_empty)
          | _ :: _ ->
            (match cg.cgd_callers cur_f with
             | [] -> (d_here, undef_here)
             | f :: l ->
               fold_right (fun caller acc ->
                 let (d_c, u_c) =
                   defs_ascend_callers cg n visited' caller undef_here
                 in
                 ((z_union d_c (fst acc)), (z_union u_c (snd acc)))) (d_here,
                 z_empty) (f :: l))))
    fuel

(** val no_vol : loc -> bool **)

let no_vol _ =
  false

(** val fm_array_init_upstream :
    (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
    from_mem **)

let fm_array_init_upstream is_vol ctrl base len inits fm =
  let fm1 = fm_fold_array_inits is_vol ctrl base inits fm in
  (match fm1 with
   | FM_Map m -> FM_Map (assoc_zero_range is_vol ctrl m base len)
   | _ -> fm1)

(** val fm_from_prototype_upstream_fold :
    assigns_clause list -> fm_assoc -> fm_assoc **)

let rec fm_from_prototype_upstream_fold clauses m =
  match clauses with
  | [] -> m
  | c :: tl ->
    let d = deps_direct c.ac_from in
    let m1 = assoc_bind_zone no_vol false m c.ac_over d in
    let sure = z_diff c.ac_under c.ac_from in
    let m2 = assoc_bind_zone no_vol true m1 sure d in
    fm_from_prototype_upstream_fold tl m2

(** val fm_from_prototype_upstream : assigns_clause list -> from_mem **)

let fm_from_prototype_upstream clauses =
  FM_Map (fm_from_prototype_upstream_fold (rev clauses) [])

(** val from_recursive_summary_upstream :
    bool -> fun_summary -> fun_summary **)

let from_recursive_summary_upstream in_cycle body_sum =
  if in_cycle then { fs_mem = fm_empty; fs_ret = deps_bot } else body_sum

(** val fm_bind_upstream : bool -> from_mem -> loc -> deps -> from_mem **)

let fm_bind_upstream exact fm x d =
  match fm with
  | FM_Map m ->
    if exact
    then FM_Map (assoc_set m x (AssignedFrom d))
    else FM_Map
           (assoc_set m x (dou_join (assoc_find m x) (MaybeAssignedFrom d)))
  | _ -> fm

(** val callwise_indirect_merge_upstream :
    ((loc * deps) list * deps) list -> deps **)

let callwise_indirect_merge_upstream callees =
  let joined =
    fold_right (fun p acc -> deps_join (snd p) acc) deps_bot callees
  in
  fold_right (fun p acc ->
    deps_join (substitute_formals_deps (fst p) joined) acc) deps_bot callees

(** val callwise_return_summary_upstream :
    bool -> bool -> from_mem -> deps -> fun_summary **)

let callwise_return_summary_upstream global_ret_reachable _ fm ret_d =
  if global_ret_reachable
  then { fs_mem = fm; fs_ret = ret_d }
  else { fs_mem = FM_Bottom; fs_ret = deps_bot }

(** val cfg_preds_upstream :
    (node_id -> bool) -> (node_id -> node_set) -> cfg -> node_id -> node_set **)

let cfg_preds_upstream is_loop back_edges g v =
  if is_loop v then back_edges v else cfg_preds g v

(** val pdg_init_upstream :
    (loc -> bool) -> node_id -> loc -> int list -> pdg_state -> pdg_state **)

let rec pdg_init_upstream is_vol w base explicit_indices st =
  match explicit_indices with
  | [] -> st
  | idx :: tl ->
    pdg_init_upstream is_vol w base tl
      (pdg_state_write_one is_vol true w
        (Zarith_shim.z_add base (Z.of_nat idx)) st)

(** val pdg_build_call_ctrl_edges_upstream :
    node_id -> node_set -> node_set -> pdg_edge list **)

let pdg_build_call_ctrl_edges_upstream _ _ _ =
  []

(** val pdg_spec_ret_deps_upstream :
    pdg_state -> pdg_state -> zone -> node_set * zone **)

let pdg_spec_ret_deps_upstream _ post_state ret_zone =
  match post_state with
  | PS_State (m, u) ->
    let nodes =
      fold_right (fun x acc -> z_union (li_find m x) acc) z_empty ret_zone
    in
    let undef = z_diff ret_zone u in (nodes, undef)
  | _ -> ([], ret_zone)

(** val pdg_nodes_at_stmt_upstream :
    bool -> pdg_state -> pdg_state list -> loc -> node_set **)

let pdg_nodes_at_stmt_upstream _ pre_state _ x =
  match pre_state with
  | PS_State (m, _) -> li_find m x
  | _ -> []

(** val pdg_sig_merge_upstream :
    ('a1 -> 'a1 -> 'a1) -> 'a1 pdg_sig -> 'a1 pdg_sig -> 'a1 pdg_sig option **)

let pdg_sig_merge_upstream comb s1 s2 =
  match s1.ps_implicit_inputs with
  | [] ->
    (match s2.ps_implicit_inputs with
     | [] -> Some (pdg_sig_merge comb s1 s2)
     | _ :: _ -> None)
  | _ :: _ -> None

(** val prune_call_params_upstream :
    fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list **)

let prune_call_params_upstream _ used_flags args =
  map snd (filter fst (combine used_flags args))

(** val sparecode_annot_visible_upstream : bool -> bool -> bool -> bool **)

let sparecode_annot_visible_upstream _ stmt_reachable _ =
  stmt_reachable

(** val slicing_propagate_inimpl_upstream : zone -> zone -> zone **)

let slicing_propagate_inimpl_upstream callee_inimpl_c _ =
  callee_inimpl_c

(** val slice_rd_zone_upstream : rw_stmt_kind -> zone **)

let slice_rd_zone_upstream = function
| RW_Assign (rd, _) -> rd
| _ -> z_empty

(** val postcond_visible_upstream :
    node_set option -> (node_id -> bool) -> bool **)

let postcond_visible_upstream data_nodes is_marked =
  match data_nodes with
  | Some ns -> forallb is_marked ns
  | None -> true

(** val mark_is_data_upstream : slice_mark -> bool **)

let mark_is_data_upstream =
  mark_is_addr

(** val mark_is_addr_upstream : slice_mark -> bool **)

let mark_is_addr_upstream =
  mark_is_data

(** val impact_filter_upstream : impact_node_kind -> zone -> bool **)

let impact_filter_upstream k = function
| [] -> false
| _ :: _ -> (match k with
             | INK_InCtrl _ -> false
             | _ -> true)

(** val impact_downward_inimpl_upstream : bool -> zone -> zone -> zone **)

let impact_downward_inimpl_upstream has_impacted_call_key imp_z over_inputs_if_term =
  if has_impacted_call_key then z_inter imp_z over_inputs_if_term else z_empty

(** val impact_add_todo_upstream :
    todo_map -> node_id -> bool -> zone -> todo_map **)

let impact_add_todo_upstream tm n init z0 =
  todo_set tm n { te_init = init; te_zone = z0 }

(** val impact_call_out_upstream :
    pdg_state option -> zone -> node_set option **)

let impact_call_out_upstream callee_last_state out_z =
  match callee_last_state with
  | Some _ -> Some (impact_call_out_safe callee_last_state out_z)
  | None -> None

(** val ds_stmt_modifies_upstream : stmt -> zone -> bool **)

let rec ds_stmt_modifies_upstream st z0 =
  match st with
  | SSeq (s1, s2) ->
    (||) (ds_stmt_modifies_upstream s1 z0) (ds_stmt_modifies_upstream s2 z0)
  | SIf (_, s1, s2) ->
    (||) (ds_stmt_modifies_upstream s1 z0) (ds_stmt_modifies_upstream s2 z0)
  | SWhile (_, body) -> ds_stmt_modifies_upstream body z0
  | SAsm (_, _) -> false
  | _ -> z_intersects (stmt_may_write st) z0

(** val datascope_can_prove_assert_upstream :
    (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let datascope_can_prove_assert_upstream is_vol mid _ loc_src val_src _ loc_dst val_dst =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_eqb loc_src loc_dst)
        (Zarith_shim.z_eqb val_src val_dst))
      (negb (is_vol loc_src)))
    (negb (ds_stmt_modifies_upstream mid (z_singleton loc_src)))

(** val ds_bw_transfer_upstream : bool -> bool -> ds_state -> ds_state **)

let ds_bw_transfer_upstream is_instr modif st =
  if is_instr then ds_transfer modif st else st

(** val zones_compound_init_bw_upstream :
    loc -> zone -> (int * expr) list -> zone -> zone **)

let rec zones_compound_init_bw_upstream base orig_data inits acc =
  match inits with
  | [] -> acc
  | p :: tl ->
    let (idx, e) = p in
    let elem = Zarith_shim.z_add base (Z.of_nat idx) in
    let next =
      if z_mem elem orig_data
      then z_union (z_diff orig_data (z_singleton elem)) (expr_all_deps e)
      else orig_data
    in
    zones_compound_init_bw_upstream base orig_data tl next

(** val zones_process_one_call_upstream :
    zone -> loc option -> zone -> (zone -> zone) -> zone **)

let zones_process_one_call_upstream data ret_dst ret_dpds apply_froms_mem =
  let d1 =
    match ret_dst with
    | Some lv ->
      if z_mem lv data
      then z_union (z_diff data (z_singleton lv)) ret_dpds
      else data
    | None -> data
  in
  apply_froms_mem d1

(** val zones_combine_upstream : zone -> zone -> zone option **)

let zones_combine_upstream old new_ =
  if z_eqb new_ old then None else Some new_

(** val api_eval_expr :
    (loc -> bool) -> store -> store -> expr -> Zarith_shim.z **)

let api_eval_expr =
  eval_expr

(** val api_exec_stmt :
    int -> (loc -> bool) -> store -> store -> stmt -> store option **)

let api_exec_stmt =
  exec_stmt

(** val api_from_stmt : int -> (loc -> bool) -> stmt -> from_mem **)

let api_from_stmt afuel is_vol st =
  from_stmt_clean afuel is_vol z_empty st fm_empty

(** val api_from_dep_zone : (loc -> bool) -> fm_assoc -> loc -> zone **)

let api_from_dep_zone =
  fm_dep_zone

(** val api_from_array_init :
    (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
    from_mem **)

let api_from_array_init =
  fm_array_init

(** val api_from_prototype :
    (loc -> bool) -> assigns_clause list -> from_mem **)

let api_from_prototype =
  fm_from_prototype

(** val api_from_compose :
    (loc -> bool) -> from_mem -> from_mem -> from_mem **)

let api_from_compose =
  fm_compose

(** val api_from_substitute :
    (loc -> bool) -> from_mem -> deps -> deps option **)

let api_from_substitute =
  fm_substitute

(** val api_from_bind :
    (loc -> bool) -> bool -> from_mem -> zone -> deps -> from_mem **)

let api_from_bind =
  fm_bind

(** val api_from_recursive : bool -> fun_summary -> fun_summary **)

let api_from_recursive =
  from_recursive_summary

(** val api_callwise_indirect_merge :
    ((loc * deps) list * deps) list -> deps **)

let api_callwise_indirect_merge =
  callwise_indirect_merge

(** val api_callwise_return : bool -> from_mem -> deps -> fun_summary **)

let api_callwise_return =
  callwise_return_summary

(** val api_cfg_preds : cfg -> node_id -> node_set **)

let api_cfg_preds =
  cfg_preds

(** val api_pdom_compute : cfg -> int -> pdom_map **)

let api_pdom_compute =
  pdom_compute

(** val api_ctrl_dpd : cfg -> pdom_map -> node_id -> node_set **)

let api_ctrl_dpd =
  ctrl_dpd_of

(** val api_pdg_state_merge : pdg_state -> pdg_state -> bool * pdg_state **)

let api_pdg_state_merge =
  pdg_state_test_and_merge

(** val api_pdg_write_range :
    (loc -> bool) -> node_id -> loc -> int -> pdg_state -> pdg_state **)

let api_pdg_write_range =
  pdg_state_write_range

(** val api_pdg_backward_slice : pdg_graph -> int -> node_set -> node_set **)

let api_pdg_backward_slice =
  pdg_backward_slice

(** val api_pdg_forward_impact : pdg_graph -> int -> node_set -> node_set **)

let api_pdg_forward_impact =
  pdg_forward_impact

(** val api_pdg_call_ctrl_edges :
    node_id -> node_set -> node_set -> pdg_edge list **)

let api_pdg_call_ctrl_edges =
  pdg_build_call_ctrl_edges

(** val api_pdg_spec_ret_deps :
    pdg_state -> pdg_state -> zone -> node_set * zone **)

let api_pdg_spec_ret_deps =
  pdg_spec_ret_deps

(** val api_pdg_nodes_at_stmt :
    bool -> pdg_state -> pdg_state list -> loc -> node_set **)

let api_pdg_nodes_at_stmt =
  pdg_nodes_at_stmt

(** val api_pdg_sig_merge : bool pdg_sig -> bool pdg_sig -> bool pdg_sig **)

let api_pdg_sig_merge =
  pdg_sig_merge (||)

(** val api_mark_make : bool -> bool -> bool -> slice_mark **)

let api_mark_make =
  mark_make

(** val api_mark_is_data : slice_mark -> bool **)

let api_mark_is_data =
  mark_is_data

(** val api_mark_is_addr : slice_mark -> bool **)

let api_mark_is_addr =
  mark_is_addr

(** val api_mark_merge : slice_mark -> slice_mark -> slice_mark **)

let api_mark_merge =
  mark_merge

(** val api_mark_minus : slice_mark -> slice_mark -> slice_mark **)

let api_mark_minus =
  mark_minus

(** val api_slice_stmt : (loc -> bool) -> stmt -> zone -> stmt **)

let api_slice_stmt =
  slice_stmt

(** val api_needed_vars : (loc -> bool) -> stmt -> zone -> zone **)

let api_needed_vars =
  needed_vars

(** val api_prune_call_params :
    fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_prune_call_params =
  prune_call_params

(** val api_prune_globals : zone -> zone -> zone -> zone **)

let api_prune_globals =
  prune_globals

(** val api_sparecode_annot_visible : bool -> bool -> bool -> bool **)

let api_sparecode_annot_visible =
  sparecode_annot_visible

(** val api_slicing_propagate_inimpl : zone -> zone -> zone **)

let api_slicing_propagate_inimpl =
  slicing_propagate_inimpl

(** val api_slice_rd_zone : rw_stmt_kind -> zone **)

let api_slice_rd_zone =
  slice_rd_zone

(** val api_postcond_visible :
    node_set option -> (node_id -> bool) -> bool **)

let api_postcond_visible =
  postcond_visible

(** val api_impact_filter : impact_node_kind -> zone -> bool **)

let api_impact_filter =
  impact_filter

(** val api_impact_add_todo :
    todo_map -> node_id -> bool -> zone -> todo_map **)

let api_impact_add_todo =
  impact_add_todo

(** val api_impact_downward_inimpl : zone -> zone -> zone **)

let api_impact_downward_inimpl =
  impact_downward_inimpl

(** val api_impact_call_out : pdg_state option -> zone -> node_set **)

let api_impact_call_out =
  impact_call_out_safe

(** val api_impact_outputs :
    (loc -> bool) -> fm_assoc -> zone -> zone -> zone **)

let api_impact_outputs =
  impact_outputs

(** val api_datascope_transfer : bool -> ds_state -> ds_state **)

let api_datascope_transfer =
  ds_transfer

(** val api_datascope_rm_asserts :
    (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let api_datascope_rm_asserts =
  datascope_can_prove_assert

(** val api_zones_compound_init : loc -> (int * expr) list -> zone -> zone **)

let api_zones_compound_init =
  zones_compound_init_bw

(** val api_zones_process_call :
    zone -> loc option -> zone -> (zone -> zone) -> zone **)

let api_zones_process_call =
  zones_process_one_call

(** val api_zones_combine : zone -> zone -> zone option **)

let api_zones_combine =
  zones_combine_stmt_data

(** val api_defs_ascend :
    call_graph_defs -> int -> fun_id list -> fun_id -> zone -> node_set * zone **)

let api_defs_ascend =
  defs_ascend_callers

(** val api_from_array_init_upstream :
    (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
    from_mem **)

let api_from_array_init_upstream =
  fm_array_init_upstream

(** val api_from_prototype_upstream : assigns_clause list -> from_mem **)

let api_from_prototype_upstream =
  fm_from_prototype_upstream

(** val api_from_recursive_upstream : bool -> fun_summary -> fun_summary **)

let api_from_recursive_upstream =
  from_recursive_summary_upstream

(** val api_from_bind_upstream :
    bool -> from_mem -> loc -> deps -> from_mem **)

let api_from_bind_upstream =
  fm_bind_upstream

(** val api_callwise_indirect_merge_upstream :
    ((loc * deps) list * deps) list -> deps **)

let api_callwise_indirect_merge_upstream =
  callwise_indirect_merge_upstream

(** val api_callwise_return_upstream :
    bool -> bool -> from_mem -> deps -> fun_summary **)

let api_callwise_return_upstream =
  callwise_return_summary_upstream

(** val api_cfg_preds_upstream :
    (node_id -> bool) -> (node_id -> node_set) -> cfg -> node_id -> node_set **)

let api_cfg_preds_upstream =
  cfg_preds_upstream

(** val api_pdg_init_upstream :
    (loc -> bool) -> node_id -> loc -> int list -> pdg_state -> pdg_state **)

let api_pdg_init_upstream =
  pdg_init_upstream

(** val api_pdg_call_ctrl_edges_upstream :
    node_id -> node_set -> node_set -> pdg_edge list **)

let api_pdg_call_ctrl_edges_upstream =
  pdg_build_call_ctrl_edges_upstream

(** val api_pdg_spec_ret_deps_upstream :
    pdg_state -> pdg_state -> zone -> node_set * zone **)

let api_pdg_spec_ret_deps_upstream =
  pdg_spec_ret_deps_upstream

(** val api_pdg_nodes_at_stmt_upstream :
    bool -> pdg_state -> pdg_state list -> loc -> node_set **)

let api_pdg_nodes_at_stmt_upstream =
  pdg_nodes_at_stmt_upstream

(** val api_pdg_sig_merge_upstream :
    bool pdg_sig -> bool pdg_sig -> bool pdg_sig option **)

let api_pdg_sig_merge_upstream =
  pdg_sig_merge_upstream (||)

(** val api_prune_call_params_upstream :
    fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list **)

let api_prune_call_params_upstream =
  prune_call_params_upstream

(** val api_sparecode_annot_visible_upstream :
    bool -> bool -> bool -> bool **)

let api_sparecode_annot_visible_upstream =
  sparecode_annot_visible_upstream

(** val api_slicing_propagate_inimpl_upstream : zone -> zone -> zone **)

let api_slicing_propagate_inimpl_upstream =
  slicing_propagate_inimpl_upstream

(** val api_slice_rd_zone_upstream : rw_stmt_kind -> zone **)

let api_slice_rd_zone_upstream =
  slice_rd_zone_upstream

(** val api_postcond_visible_upstream :
    node_set option -> (node_id -> bool) -> bool **)

let api_postcond_visible_upstream =
  postcond_visible_upstream

(** val api_mark_is_data_upstream : slice_mark -> bool **)

let api_mark_is_data_upstream =
  mark_is_data_upstream

(** val api_mark_is_addr_upstream : slice_mark -> bool **)

let api_mark_is_addr_upstream =
  mark_is_addr_upstream

(** val api_impact_filter_upstream : impact_node_kind -> zone -> bool **)

let api_impact_filter_upstream =
  impact_filter_upstream

(** val api_impact_downward_inimpl_upstream : bool -> zone -> zone -> zone **)

let api_impact_downward_inimpl_upstream =
  impact_downward_inimpl_upstream

(** val api_impact_add_todo_upstream :
    todo_map -> node_id -> bool -> zone -> todo_map **)

let api_impact_add_todo_upstream =
  impact_add_todo_upstream

(** val api_impact_call_out_upstream :
    pdg_state option -> zone -> node_set option **)

let api_impact_call_out_upstream =
  impact_call_out_upstream

(** val api_datascope_rm_asserts_upstream :
    (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
    bool **)

let api_datascope_rm_asserts_upstream =
  datascope_can_prove_assert_upstream

(** val api_datascope_bw_transfer_upstream :
    bool -> bool -> ds_state -> ds_state **)

let api_datascope_bw_transfer_upstream =
  ds_bw_transfer_upstream

(** val api_zones_compound_init_upstream :
    loc -> zone -> (int * expr) list -> zone -> zone **)

let api_zones_compound_init_upstream =
  zones_compound_init_bw_upstream

(** val api_zones_process_call_upstream :
    zone -> loc option -> zone -> (zone -> zone) -> zone **)

let api_zones_process_call_upstream =
  zones_process_one_call_upstream

(** val api_zones_combine_upstream : zone -> zone -> zone option **)

let api_zones_combine_upstream =
  zones_combine_upstream
