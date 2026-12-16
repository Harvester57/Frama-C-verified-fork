
val snd : ('a1 * 'a2) -> 'a2



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
 end

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

val am_forall2 :
  (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
  (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list -> bool

type alarm_status =
| STTrue
| STFalse
| STUnknown

type alarmset =
| ASJust of (Zarith_shim.z * alarm_status) list
| ASAllBut of (Zarith_shim.z * alarm_status) list

val as_get : alarmset -> (Zarith_shim.z * alarm_status) list

val as_default : alarmset -> alarm_status

val as_find : Zarith_shim.z -> alarmset -> alarm_status

val status_eqb : alarm_status -> alarm_status -> bool

val as_status_join : alarm_status -> alarm_status -> alarm_status

val as_status_narrow : alarm_status -> alarm_status -> alarm_status option

val as_status_narrow_total : alarm_status -> alarm_status -> alarm_status

val status_consistent : alarm_status -> alarm_status -> bool

val as_none : alarmset

val as_all : alarmset

val as_is_empty : alarmset -> bool

val as_only_true : alarmset -> bool

val as_singleton : alarm_status -> Zarith_shim.z -> alarmset

val as_set : Zarith_shim.z -> alarm_status -> alarmset -> alarmset

val as_of_default :
  alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset

val as_norm : alarm_status -> alarm_status -> alarm_status option

val as_merge :
  bool -> (alarm_status -> alarm_status -> alarm_status) -> alarmset ->
  alarmset -> alarmset

val as_union : alarmset -> alarmset -> alarmset

val as_consistent : alarmset -> alarmset -> bool

val as_inter : alarmset -> alarmset -> alarmset option

val as_combine : alarmset -> alarmset -> alarmset

val api_as_none : alarmset

val api_as_all : alarmset

val api_as_is_empty : alarmset -> bool

val api_as_only_true : alarmset -> bool

val api_as_singleton : alarm_status -> Zarith_shim.z -> alarmset

val api_as_set : Zarith_shim.z -> alarm_status -> alarmset -> alarmset

val api_as_union : alarmset -> alarmset -> alarmset

val api_as_inter : alarmset -> alarmset -> alarmset option

val api_as_combine : alarmset -> alarmset -> alarmset

val api_as_status_narrow : alarm_status -> alarm_status -> alarm_status option

val api_as_find : Zarith_shim.z -> alarmset -> alarm_status
