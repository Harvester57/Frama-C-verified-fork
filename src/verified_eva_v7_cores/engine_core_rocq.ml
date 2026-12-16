
(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y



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

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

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

(** val am_remove :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list **)

let rec am_remove k = function
| [] -> []
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k k' then r else (k', v) :: (am_remove k r)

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

type alarm_status =
| STTrue
| STFalse
| STUnknown

type alarmset =
| ASJust of (Zarith_shim.z * alarm_status) list
| ASAllBut of (Zarith_shim.z * alarm_status) list

(** val as_get : alarmset -> (Zarith_shim.z * alarm_status) list **)

let as_get = function
| ASJust m -> m
| ASAllBut m -> m

(** val as_default : alarmset -> alarm_status **)

let as_default = function
| ASJust _ -> STTrue
| ASAllBut _ -> STUnknown

(** val as_find : Zarith_shim.z -> alarmset -> alarm_status **)

let as_find key a =
  match am_find key (as_get a) with
  | Some s -> s
  | None -> as_default a

(** val status_eqb : alarm_status -> alarm_status -> bool **)

let status_eqb s t =
  match s with
  | STTrue -> (match t with
               | STTrue -> true
               | _ -> false)
  | STFalse -> (match t with
                | STFalse -> true
                | _ -> false)
  | STUnknown -> (match t with
                  | STUnknown -> true
                  | _ -> false)

(** val as_status_join : alarm_status -> alarm_status -> alarm_status **)

let as_status_join s t =
  match s with
  | STTrue -> (match t with
               | STTrue -> STTrue
               | _ -> STUnknown)
  | STFalse -> (match t with
                | STTrue -> STUnknown
                | x -> x)
  | STUnknown -> STUnknown

(** val as_status_narrow :
    alarm_status -> alarm_status -> alarm_status option **)

let as_status_narrow s t =
  match s with
  | STTrue ->
    (match t with
     | STTrue -> Some STTrue
     | STFalse -> None
     | STUnknown -> Some s)
  | STFalse ->
    (match t with
     | STTrue -> None
     | STFalse -> Some STFalse
     | STUnknown -> Some s)
  | STUnknown -> Some t

(** val as_status_narrow_total :
    alarm_status -> alarm_status -> alarm_status **)

let as_status_narrow_total s t =
  match as_status_narrow s t with
  | Some r -> r
  | None -> STUnknown

(** val status_consistent : alarm_status -> alarm_status -> bool **)

let status_consistent s t =
  match as_status_narrow s t with
  | Some _ -> true
  | None -> false

(** val as_none : alarmset **)

let as_none =
  ASJust []

(** val as_all : alarmset **)

let as_all =
  ASAllBut []

(** val as_is_empty : alarmset -> bool **)

let as_is_empty = function
| ASJust m -> (match m with
               | [] -> true
               | _ :: _ -> false)
| ASAllBut _ -> false

(** val as_only_true : alarmset -> bool **)

let as_only_true = function
| ASJust m -> (match m with
               | [] -> true
               | _ :: _ -> false)
| ASAllBut _ -> false

(** val as_singleton : alarm_status -> Zarith_shim.z -> alarmset **)

let as_singleton s key =
  match s with
  | STTrue -> ASJust []
  | _ -> ASJust ((key, s) :: [])

(** val as_set : Zarith_shim.z -> alarm_status -> alarmset -> alarmset **)

let as_set key s = function
| ASJust m ->
  (match s with
   | STTrue -> ASJust (am_remove key m)
   | _ -> ASJust (am_add key s m))
| ASAllBut m ->
  (match s with
   | STUnknown -> ASAllBut (am_remove key m)
   | _ -> ASAllBut (am_add key s m))

(** val as_of_default :
    alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset **)

let as_of_default d m =
  match d with
  | STTrue -> ASJust m
  | _ -> ASAllBut m

(** val as_norm : alarm_status -> alarm_status -> alarm_status option **)

let as_norm d s =
  if status_eqb s d then None else Some s

(** val as_merge :
    bool -> (alarm_status -> alarm_status -> alarm_status) -> alarmset ->
    alarmset -> alarmset **)

let as_merge combine f a b =
  let d1 = as_default a in
  let d2 = as_default b in
  let d = f d1 d2 in
  as_of_default d
    (am_merge (fun _ p q -> as_norm d (f p q)) (fun _ p ->
      as_norm d (if combine then p else f p d2)) (fun _ q ->
      as_norm d (if combine then q else f d1 q)) (as_get a) (as_get b))

(** val as_union : alarmset -> alarmset -> alarmset **)

let as_union a b =
  as_merge false as_status_join a b

(** val as_consistent : alarmset -> alarmset -> bool **)

let as_consistent a b =
  am_forall2 (fun _ -> status_consistent) (fun _ p ->
    status_consistent p (as_default b)) (fun _ q ->
    status_consistent (as_default a) q) (as_get a) (as_get b)

(** val as_inter : alarmset -> alarmset -> alarmset option **)

let as_inter a b =
  if as_consistent a b
  then Some (as_merge false as_status_narrow_total a b)
  else None

(** val as_combine : alarmset -> alarmset -> alarmset **)

let as_combine a b =
  as_merge true as_status_narrow_total a b

(** val api_as_none : alarmset **)

let api_as_none =
  as_none

(** val api_as_all : alarmset **)

let api_as_all =
  as_all

(** val api_as_is_empty : alarmset -> bool **)

let api_as_is_empty =
  as_is_empty

(** val api_as_only_true : alarmset -> bool **)

let api_as_only_true =
  as_only_true

(** val api_as_singleton : alarm_status -> Zarith_shim.z -> alarmset **)

let api_as_singleton =
  as_singleton

(** val api_as_set : Zarith_shim.z -> alarm_status -> alarmset -> alarmset **)

let api_as_set =
  as_set

(** val api_as_union : alarmset -> alarmset -> alarmset **)

let api_as_union =
  as_union

(** val api_as_inter : alarmset -> alarmset -> alarmset option **)

let api_as_inter =
  as_inter

(** val api_as_combine : alarmset -> alarmset -> alarmset **)

let api_as_combine =
  as_combine

(** val api_as_status_narrow :
    alarm_status -> alarm_status -> alarm_status option **)

let api_as_status_narrow =
  as_status_narrow

(** val api_as_find : Zarith_shim.z -> alarmset -> alarm_status **)

let api_as_find =
  as_find
