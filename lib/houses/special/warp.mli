(** warp special house. *)

val house : Sp.house

val bridle : Sp.slot_state -> Sp.slot_update -> unit
(** Silences the creature: [st] must already be off the slot (Scala [Warp.bridle]). *)

val unbridle : Sp.slot_update -> unit

val cloned_source : Sp.creature -> Sp.card option
(** The source of a Stranger's currently copied effects, if it copied any. *)

val cloaked_source : Sp.slot_state -> Sp.card option
(** The creature currently hidden under a Cloak, if this slot holds one. *)
