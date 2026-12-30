(** blacksmith special house. *)

val house : Sp.house
val wielder_phase : string

(** Cost above which a summoned creature cannot become a wielder.  The GUI
    and command builder hide pricier creatures during the wielder phase. *)
val max_wielder_cost : int

val spell_of_mark : string -> Sp.card option
(** The spell whose rules text belongs to a runtime wielder mark. *)
