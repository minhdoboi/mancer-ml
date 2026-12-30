(* The single-player campaign map. Port of priv.sp.campaign.Campaign. *)

open Sp

type chapter = Day | Night
type unlock = Open | After of string list | After_any of string list
type starter = Opponent_starts | Player_starts | Random_starts
type fight = {
  house_key : string;
  bot_id : string;
  portrait_id : string;
  life : int option;
  passable : bool;
  portrait_scale : float;
      (** the mage's portrait is drawn at [112 *. portrait_scale] pixels on the
          duel card, so a fight can show its picture bigger than the usual face.
          Defaults to 1.2. *)
}
type choice = { id : string }
type meeting = {
  portrait_id : string option;
  image : string option;
      (** a campaign scene shown instead of a portrait, looked up by
          {!Assets.campaign}; exactly one of [portrait_id] and [image] is set *)
  choices : choice list;
  intro : bool;
      (** when true, the map dialog first shows [campaign.<id>.intro] as a
          narration without a portrait, then the meeting card itself *)
  intro_image : string option;
      (** an optional scene for the intro narration, looked up by
          {!Assets.campaign}; [None] shows the narration without a picture *)
  outro : bool;
      (** when true, the meeting card's leave button first shows
          [campaign.<id>.outro] as a narration (over {!outro_image}) before
          completing the node *)
  outro_image : string option;
      (** the picture the outro narration is shown over, looked up by
          {!Assets.campaign}; [None] falls back to the node id *)
  portrait_scale : float;
      (** the portrait is drawn at [112 *. portrait_scale] pixels on the card,
          so a meeting can show its picture bigger than the usual face *)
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

let go_city = "go_city"
let avoid_city = "avoid_city"
let bring_city = "bring_city"
let stay_land = "stay_land"
let to_mountain = "to_mountain"
let to_valley = "to_valley"
let day_last = "wind"
let night_last = "highpriest"
let day_start_id = "day_start"
let night_start_id = "night_start"
let choice id = { id }

let starters =
  [
    ("dudes", Player_starts);
    ("disciples", Player_starts);
    ("seasons", Random_starts);
    ("junk", Random_starts);
    ("dreamweaver", Random_starts);
    ("colors", Random_starts);
    ("elementalist", Random_starts);
    ("zen", Random_starts);
    ("spiritshaman", Random_starts);
    ("faerie_druid", Random_starts);
    ("soulbinder", Random_starts);
    ("chronomaster", Random_starts);
  ]

let starter_of id = match List.assoc_opt id starters with Some s -> s | None -> Opponent_starts

let starter_player ?(rng = Random.State.make_self_init ()) id =
  match starter_of id with
  | Player_starts -> owner
  | Opponent_starts -> opponent
  | Random_starts -> if Random.State.bool rng then owner else opponent

(* Scala [GameBot.byId]: unknown and apprentice land on lecturer. Gambler is
   not ported, so it uses lecturer too. *)
let play_bot = function
  | "gambler" | "apprentice" -> "lecturer"
  | ("summoner" | "strategist" | "diviner" | "oracle" | "lecturer" | "greedy") as id -> id
  | _ -> "lecturer"

(* The hard difficulty plays the campaign at full strength: every fight starts
   with the full life and the diviner takes the whole day chapter. The easy
   difficulty gives the player a little more life on the day. *)
let hard_difficulty = "hard"
let hard_life = 60
let easy_difficulty = "easy"
let easy_bonus = 5
let easy_bonus_big = 10

(* The top-tier classes: the campaign's strongest special houses. A player who
already wields one of these needs no warning before the mountains. The keys
are the houses' [h_key] values, so Troopers keeps its capital letter. *)
let top_tier_classes = [ "paganist"; "seasons"; "highpriest"; "technomage"; "Troopers" ]
let is_top_tier_class key = List.mem key top_tier_classes

(* The second line an NPC gives a player whose class is not top tier: the map
dialog shows it after {!campaign.<node>.message}. *)
let rabbit_warning_key = "campaign.rabbit.message.warning"
let beaver_warning_key = "campaign.beaver.message.warning"

let warning_key_of_node = function
  | "rabbit" -> Some rabbit_warning_key
  | "beaver" -> Some beaver_warning_key
  | _ -> None

(* [Some key] when meeting [id] adds a second line for [class_key]. A player
   already wielding a top-tier class needs no warning. *)
let meeting_warning_key ~class_key id =
  if is_top_tier_class class_key then None else warning_key_of_node id

(* These five fights are the hard part of the day, so the easy bonus is twice
   as big there. *)
let easy_bonus_big_nodes = [ "entomologist"; "meteomancer"; "disciples"; "emotion"; "seasons" ]

(* The wind is the day's last fight: the easy bonus skips it, so that one
   stays the day's test. *)
let easy_bonus_skip = "wind"

let is_hard difficulty = String.lowercase_ascii (String.trim difficulty) = hard_difficulty
let is_easy difficulty = String.lowercase_ascii (String.trim difficulty) = easy_difficulty

(* The bot a node names at a given difficulty: the diviner plays every day
   node on hard, the node's own bot otherwise. *)
let node_bot ~difficulty (n : node) (f : fight) =
  if is_hard difficulty && n.chapter = Day then "diviner" else f.bot_id

(* The bot that plays a node: [node_bot] through [play_bot]. *)
let fight_bot ~difficulty n f = play_bot (node_bot ~difficulty n f)

(* The starting life of a fight at a given difficulty: the full life on hard,
   the node's own life otherwise. *)
let fight_life ~difficulty (f : fight) = if is_hard difficulty then Some hard_life else f.life

(* The extra life the player gets at a node: the easy bonus on the day
   chapter, except against the wind, and twice as big on the day's hardest
   fights. *)
let player_life_bonus ~difficulty (n : node) =
  if not (is_easy difficulty) || n.chapter <> Day || n.id = easy_bonus_skip then 0
  else if List.mem n.id easy_bonus_big_nodes then easy_bonus_big
  else easy_bonus

(* The map itself (nodes, positions, unlocks, edges) lives in [campaign_map.json]
   and is embedded at build time as [Campaign_map_data.json]. Dev mode can
   re-read the file from disk with [reload]. *)
let parse_node j =
  let open Yojson.Basic.Util in
  let strings k j = j |> member k |> to_list |> List.map to_string in
  let fight_of j =
    {
      house_key = j |> member "house_key" |> to_string;
      bot_id = j |> member "bot_id" |> to_string;
      portrait_id = j |> member "portrait_id" |> to_string;
      life = j |> member "life" |> to_int_option;
      (* A passable fight is one the player may skip: the map dialog offers a
         Pass button that completes the node without a game. *)
      passable = (match member "passable" j with `Bool b -> b | _ -> false);
      portrait_scale =
        (match member "portrait_scale" j with `Null -> 1.2 | v -> Yojson.Basic.Util.to_number v);
    }
  in
  let meeting_of j =
    let portrait_id = j |> member "portrait_id" |> to_string_option in
    let image = j |> member "image" |> to_string_option in
    (match (portrait_id, image) with
    | Some _, None | None, Some _ -> ()
    | _ -> failwith "campaign_map.json: a meeting needs exactly one of portrait_id or image");
    {
      portrait_id;
      image;
      choices = (match member "choices" j with `Null -> [] | _ -> List.map choice (strings "choices" j));
      intro = (match member "intro" j with `Bool b -> b | _ -> false);
      intro_image = (match member "intro_image" j with `String s -> Some s | _ -> None);
      outro = (match member "outro" j with `Bool b -> b | _ -> false);
      outro_image = (match member "outro_image" j with `String s -> Some s | _ -> None);
      portrait_scale =
        (match member "portrait_scale" j with `Null -> 1.0 | v -> Yojson.Basic.Util.to_number v);
    }
  in
  let opt f k = match member k j with `Null -> None | v -> Some (f v) in
  {
    id = j |> member "id" |> to_string;
    chapter =
      (match j |> member "chapter" |> to_string with
      | "day" -> Day
      | "night" -> Night
      | c -> failwith ("campaign_map.json: unknown chapter " ^ c));
    x = j |> member "x" |> to_number;
    y = j |> member "y" |> to_number;
    fight = opt fight_of "fight";
    unlock =
      (match (member "after" j, member "after_any" j) with
      | `Null, `Null -> Open
      | _, `Null -> After (strings "after" j)
      | `Null, _ -> After_any (strings "after_any" j)
      | _ -> failwith "campaign_map.json: both after and after_any");
    meeting = opt meeting_of "meeting";
  }

let parse_map json =
  let open Yojson.Basic.Util in
  let nodes = json |> member "nodes" |> to_list |> List.map parse_node in
  let edges =
    json |> member "edges" |> to_list
    |> List.map (fun j ->
           {
             from = j |> member "from" |> to_string;
             toward = j |> member "to" |> to_string;
             via = j |> member "via" |> to_string_option;
           })
  in
  let tbl = Hashtbl.create 64 in
  List.iter (fun n -> Hashtbl.replace tbl n.id n) nodes;
  (nodes, edges, tbl)

let current = ref (parse_map (Yojson.Basic.from_string Campaign_map_data.json))
let nodes () = let n, _, _ = !current in n
let edges () = let _, e, _ = !current in e
let by_id id = let _, _, t = !current in Hashtbl.find_opt t id
let node id = match by_id id with Some n -> n | None -> failwith ("unknown campaign node " ^ id)

let map_file () =
  Option.value (Sys.getenv_opt "MANCER_CAMPAIGN_MAP") ~default:"lib/game/campaign_map.json"

let reload () =
  try
    current := parse_map (Yojson.Basic.from_file (map_file ()));
    Ok ()
  with e -> Error (Printexc.to_string e)

let is_fight n = Option.is_some n.fight
let is_playable n = Option.is_some n.fight || Option.is_some n.meeting

(* A fight the player may pass instead of playing (the map dialog offers a
   Pass button for it). *)
let is_passable n = match n.fight with Some f -> f.passable | None -> false
let mem_id ids id = List.mem id ids
let chapter_of completed = if mem_id completed day_last then Night else Day

let day_progress completed =
  List.filter (fun id -> match by_id id with Some n -> n.chapter = Day | None -> false) completed

let is_finished completed = mem_id completed night_last

let is_unlocked n completed =
  match n.unlock with
  | Open -> true
  | After ids -> List.for_all (mem_id completed) ids
  | After_any ids -> List.exists (mem_id completed) ids

let isolate_path =
  [
    ( "antimancer",
      [
        "zen";
        "fisherman";
        "kahjivir";
        "catwoman";
        "envoys";
        "shaman";
        "conjurer";
        "chronomaster";
        "limbo";
        "highpriest";
      ] );
  ]

let available completed =
  let chapter = chapter_of completed in
  let open_ids =
    List.filter_map
      (fun n ->
        if n.chapter = chapter && is_playable n && (not (mem_id completed n.id)) && is_unlocked n completed
        then Some n.id
        else None)
      (nodes ())
  in
  match List.find_opt (fun (won, _) -> mem_id completed won) isolate_path with
  | Some (_, path) -> List.filter (mem_id path) open_ids
  | None -> open_ids

let next_position won_id =
  if won_id = day_last then night_start_id
  else match List.assoc_opt won_id isolate_path with Some (hd :: _) -> hd | _ -> won_id

let house_of specials key =
  let n = Catalog.token key in
  match List.find_opt (fun (h : house) -> Catalog.token h.h_key = n) specials with
  | Some h -> Some h
  | None -> List.find_opt (fun (h : house) -> Catalog.token h.h_name = n) specials

let end_message_key ~node_id ~bot_id ~won ~has_key =
  let suffix = if won then "win" else "lose" in
  let candidates =
    [
      "campaign." ^ node_id ^ "." ^ suffix; "campaign.end." ^ bot_id ^ "." ^ suffix; "campaign.end." ^ suffix;
    ]
  in
  match List.find_opt has_key candidates with Some k -> k | None -> List.hd (List.rev candidates)

let npcs =
  [
    "porter";
    "chronicler";
    "farmer";
    "duckwoman";
    "pug";
    "ram";
    "rabbit";
    "beaver";
    "otter";
    "elder";
    "fishman";
    "fisherman";
    "deer";
    "girl";
    "patou";
    "catboy";
    "catwoman";
    "goatwoman";
    "panther";
    "crowd";
    "gardener";
    "pigboy";
    "fairy_sage";
    "innkeeper";
    "night-host";
    "night-soup";
  ]

let campaign_portraits =
  [
    "disciples";
    "junk";
    "sower";
    "trappers";
    "beastlord";
    "colors";
    "elementalist";
    "powermancer";
    "mountainking";
    "seasons";
    "emotion";
    "paganist";
    "technomage";
    "quantumancer";
    "spiritshaman";
    "fairy_knight";
    "dreamweaver";
    "lightstave";
    "chaospriest";
    "antimancer";
    "zen";
    "kahjivir";
    "conjurer";
    "envoys";
    "chronomaster";
    "shaman";
    "warp";
    "kinetician";
    "blacksmith";
    "rogue";
    "tinker";
    "battlemage";
    "snowblood";
    "shadowmage";
    "shadowcaster";
    "darkpriest";
    "vampires";
    "plaguebringer";
    "soulreaper";
    "darksider";
    "limbo";
    "highpriest";
    "soulbinder";
    "barbarians";
    "elitesoldiers";
  ]
