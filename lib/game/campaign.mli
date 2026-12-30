(** The single-player campaign map: nodes, unlocks and the lines spoken after a fight. Port of
    [priv.sp.campaign.Campaign]. *)

open Sp

type chapter = Day | Night

type unlock =
  | Open
  | After of string list  (** every listed id is completed *)
  | After_any of string list  (** any listed id is completed *)

(** Who takes the first turn of a campaign duel. Opponent starts unless listed in {!starters}. *)
type starter = Opponent_starts | Player_starts | Random_starts

type fight = {
  house_key : string;
  bot_id : string;
  portrait_id : string;
  life : int option;
  passable : bool;  (** the player may skip this fight from the map dialog *)
  portrait_scale : float;
      (** the mage's portrait is drawn at [112 *. portrait_scale] pixels on the duel card; defaults to
          1.2 *)
}

type choice = { id : string }
(** Optional map-fork buttons on a meeting. [id] is stored in campaign progress. *)

type meeting = {
  portrait_id : string option;
  image : string option;
      (** picture for an image-only narration ([campaign/<name>.jpg|png]). Exactly one of [portrait_id]
          and [image] is set. *)
  choices : choice list;
  intro : bool;
      (** the meeting opens with a narration ([campaign.<id>.intro]) shown before the portrait card *)
  intro_image : string option;
      (** optional picture for the intro narration ([campaign/<name>.jpg|png]); [None] shows no picture *)
  outro : bool;
      (** the meeting ends with a narration ([campaign.<id>.outro]) shown after the portrait card, before
          the node completes *)
  outro_image : string option;
      (** picture for the outro narration ([campaign/<name>.jpg|png]); [None] falls back to the node id *)
  portrait_scale : float;
      (** the portrait is drawn at [112 *. portrait_scale] pixels on the card *)
}

type node = {
  id : string;
  chapter : chapter;
  x : float;
  y : float;
  fight : fight option;
  unlock : unlock;
  meeting : meeting option;
}

type edge = { from : string; toward : string; via : string option }

val go_city : string
val avoid_city : string
val bring_city : string
val stay_land : string
val to_mountain : string
val to_valley : string
val day_last : string
val night_last : string
val day_start_id : string
val night_start_id : string
val nodes : unit -> node list
val edges : unit -> edge list

val reload : unit -> (unit, string) result
(** Re-reads the map from [MANCER_CAMPAIGN_MAP] (default [lib/game/campaign_map.json], relative to the working
    directory), replacing {!nodes}, {!edges} and {!by_id}. On error the old map is kept. *)
val by_id : string -> node option
val node : string -> node
val is_fight : node -> bool
val is_playable : node -> bool
val is_passable : node -> bool
(** A fight the player may skip: the map dialog offers a Pass button that completes the node without a
    game. Meetings and ordinary fights are not passable. *)
val starter_of : string -> starter

val starter_player : ?rng:Random.State.t -> string -> player_id
(** Resolves {!starter_of} to a seat; [Random_starts] draws from [rng]. *)

val play_bot : string -> string
(** The Tournament bot that plays a campaign [bot_id]. Summoner, strategist and diviner play as themselves.
    Unported kinds fall back (gambler/apprentice and unknown → lecturer), matching Scala [GameBot.byId]. *)

val hard_difficulty : string
val hard_life : int
(** The hard difficulty: every campaign fight starts with the full 60 life. *)

val easy_difficulty : string
val easy_bonus : int
val easy_bonus_big : int
(** The easy difficulty: the player gets 5 more life on the day chapter, and 10 on its hardest fights. *)

val top_tier_classes : string list
(** The campaign's strongest special houses, by [h_key]: a player wielding one of them needs no warning
    before the mountains. *)

val is_top_tier_class : string -> bool

val rabbit_warning_key : string
val beaver_warning_key : string
(** The second line an NPC gives a player whose class is not {!top_tier_classes}. *)

val meeting_warning_key : class_key:string -> string -> string option
(** [Some key] when the meeting node's own message is followed by a second line for that class. *)

val node_bot : difficulty:string -> node -> fight -> string
(** The bot a node names at the given difficulty: the diviner plays every day node on {!hard_difficulty},
    the node's own [bot_id] otherwise. *)

val fight_bot : difficulty:string -> node -> fight -> string
(** The Tournament bot that plays a node: {!node_bot} through {!play_bot}. *)

val fight_life : difficulty:string -> fight -> int option
(** The starting life of a fight at the given difficulty: {!hard_life} on {!hard_difficulty}, the node's own
    life otherwise. *)

val player_life_bonus : difficulty:string -> node -> int
(** The extra life the player gets at a node: {!easy_bonus} on the day chapter at {!easy_difficulty} (and
    {!easy_bonus_big} on its hardest fights), except against the wind; 0 otherwise. *)

val chapter_of : string list -> chapter

val day_progress : string list -> string list
(** Day nodes only, so a night restart keeps the day peak and drops night stops. *)

val is_finished : string list -> bool
val is_unlocked : node -> string list -> bool
val isolate_path : (string * string list) list

val available : string list -> string list
(** Playable, unlocked, incomplete nodes of the current chapter. Winning a key node in {!isolate_path} locks
    the rest of the map to that path. *)

val next_position : string -> string
val house_of : house list -> string -> house option

val end_message_key : node_id:string -> bot_id:string -> won:bool -> has_key:(string -> bool) -> string
(** Prefers [campaign.<id>.win|lose], then [campaign.end.<bot>.win|lose], then the generic
    [campaign.end.win|lose]. [has_key] lets tests resolve without the i18n bundle. *)

val npcs : string list
(** Non-playable campaign faces ([Portraits.npcs]). *)

val campaign_portraits : string list
(** Campaign-only fight faces, named after their node ([Portraits.campaign]). *)
