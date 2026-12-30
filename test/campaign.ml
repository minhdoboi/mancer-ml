(* Campaign map: unlocks, forks, houses and i18n, from CampaignTest.scala. *)

open Mancer

let check_bool = Alcotest.(check bool)
let ss = Alcotest.(list string)
let sorted xs = List.sort String.compare xs
let available done_ = sorted (Campaign.available done_)
let has done_ id = List.mem id (Campaign.available done_)
let has_not done_ id = not (has done_ id)
let meeting_portrait id =
  Option.bind (Campaign.node id).meeting (fun (m : Campaign.meeting) -> m.portrait_id)

let open_at_start () = Alcotest.check ss "start" [ "porter" ] (available [])

let duckwoman_fork () =
  let after = [ "porter"; "chronicler"; "entomologist" ] in
  Alcotest.check ss "after entomologist" [ "duckwoman"; "meteomancer" ] (available after);
  check_bool "porter gates chronicler" true (has_not [] "chronicler");
  check_bool "porter gates entomologist" true (has_not [ "porter" ] "entomologist");
  check_bool "porter gates meteomancer" true (has_not [ "porter" ] "meteomancer");
  check_bool "porter opens the chronicler" true (has [ "porter" ] "chronicler");
  check_bool "chronicler opens both" true
    (has [ "porter"; "chronicler" ] "entomologist"
    && has [ "porter"; "chronicler" ] "meteomancer");
  check_bool "no farmer" true (has_not after "farmer");
  check_bool "no disciples" true (has_not after "disciples");
  check_bool "no dudes" true (has_not after "dudes");
  let met = [ "entomologist"; "duckwoman" ] in
  check_bool "meeting alone no dudes" true (has_not met "dudes");
  check_bool "meeting alone no disciples" true (has_not met "disciples");
  let city = Campaign.go_city :: met in
  check_bool "go city dudes" true (has city "dudes");
  check_bool "go city no disciples" true (has_not city "disciples");
  let avoid = Campaign.avoid_city :: met in
  check_bool "avoid disciples" true (has avoid "disciples");
  check_bool "avoid no dudes" true (has_not avoid "dudes");
  check_bool "seasons no dudes yet" true (has_not [ "meteomancer"; "seasons" ] "dudes");
  check_bool "otter no dudes" true
    (has_not [ "meteomancer"; "emotion"; "sower"; "otter" ] "dudes");
  check_bool "blacksmith after otter" true
    (has [ "meteomancer"; "emotion"; "sower"; "otter" ] "blacksmith");
  check_bool "smith opens dudes" true
    (has [ "meteomancer"; "emotion"; "sower"; "otter"; "blacksmith" ] "dudes");
  check_bool "farmer not a fight" true (not (Campaign.is_fight (Campaign.node "farmer")));
  Alcotest.(check (option string)) "farmer portrait" (Some "farmer") (meeting_portrait "farmer");
  check_bool "duckwoman not a fight" true (not (Campaign.is_fight (Campaign.node "duckwoman")));
  Alcotest.check ss "duckwoman choices"
    [ Campaign.go_city; Campaign.avoid_city ]
    (match (Campaign.node "duckwoman").meeting with
    | Some m -> List.map (fun (c : Campaign.choice) -> c.id) m.choices
    | None -> [])

let mountain_approaches () =
  check_bool "not before quantumancer" true
    (has_not [ "entomologist"; "disciples"; "junk"; "spiritshaman"; "paganist" ] "mountainking");
  check_bool "quantumancer" true (has [ "entomologist"; "disciples"; "junk"; "spiritshaman"; "paganist"; "quantumancer" ] "goatwoman");
  check_bool "king waits for the goat" true
    (has_not [ "entomologist"; "disciples"; "junk"; "spiritshaman"; "paganist"; "quantumancer" ] "mountainking");
  check_bool "king after the goat" true
    (has
       [ "entomologist"; "disciples"; "junk"; "spiritshaman"; "paganist"; "quantumancer"; "goatwoman" ]
       "mountainking");
  check_bool "dreamweaver needs barbarians first" true
    (has_not [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver" ] "mountainking");
  check_bool "barbarians after dreamweaver" true
    (has [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver" ] "barbarians");
  check_bool "elite soldiers after barbarians" true
    (has [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver"; "barbarians" ] "elitesoldiers");
  check_bool "technomage waits for the elite soldiers" true
    (has_not
       [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver"; "barbarians" ]
       "technomage");
  check_bool "technomage after the elite soldiers" true
    (has
       [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver"; "barbarians"; "elitesoldiers" ]
       "technomage");
  check_bool "barbarians open the king" true
    (has
       [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "dreamweaver"; "barbarians" ]
       "mountainking");
  check_bool "lightstave" true
    (has [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram" ] "lightstave");
  check_bool "the priest gates the king on the stave branch" true
    (has_not [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "lightstave" ] "mountainking");
  check_bool "the king opens after the priest" true
    (has
       [ "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "lightstave"; "chaospriest" ]
       "mountainking");
  check_bool "the power branch reaches the king through the powermancer" true
    (has
       [ "entomologist"; "seasons"; "dudes"; "colors"; "elementalist"; "gardener"; "powermancer" ]
       "mountainking");
  check_bool "the technomage does not open the king" true
    (has_not [ "technomage" ] "mountainking")

let wind_after_king () =
  check_bool "wind after the king" true
    (has
       [ "entomologist"; "disciples"; "spiritshaman"; "paganist"; "quantumancer"; "mountainking" ]
       "wind");
  check_bool "wind after the technomage" true (has [ "technomage" ] "wind")

let disciples_path () =
  let fork = [ "entomologist"; "duckwoman"; Campaign.avoid_city ] in
  check_bool "disciples" true (has fork "disciples");
  check_bool "farmer after disciples" true (has (fork @ [ "disciples" ]) "farmer");
  check_bool "no junk yet" true (has_not (fork @ [ "disciples" ]) "junk");
  check_bool "junk after farmer" true (has (fork @ [ "disciples"; "farmer" ]) "junk");
  check_bool "beaver after junk" true (has (fork @ [ "disciples"; "farmer"; "junk" ]) "beaver");
  check_bool "spirit after beaver" true
    (has (fork @ [ "disciples"; "farmer"; "junk"; "beaver" ]) "spiritshaman");
  check_bool "seasons no spirit" true (has_not [ "meteomancer"; "seasons" ] "spiritshaman");
  check_bool "city no spirit" true (has_not [ "entomologist"; Campaign.go_city; "dudes" ] "spiritshaman");
  Alcotest.(check (option int))
    "spirit life" (Some 50)
    (Option.bind (Campaign.node "spiritshaman").fight (fun f -> f.life))

let meteomancer_path () =
  let done_ = [ "meteomancer" ] in
  check_bool "emotion opens" true (has done_ "emotion");
  check_bool "seasons opens" true (has done_ "seasons");
  check_bool "no sower yet" true (has_not done_ "sower");
  check_bool "no trappers yet" true (has_not done_ "trappers");
  check_bool "no otter yet" true (has_not done_ "otter");
  check_bool "sower after emotion" true (has (done_ @ [ "emotion" ]) "sower");
  check_bool "no sower after seasons" true (has_not (done_ @ [ "seasons" ]) "sower");
  check_bool "pigboy after seasons" true (has (done_ @ [ "seasons" ]) "pigboy");
  check_bool "no trappers after seasons" true (has_not (done_ @ [ "seasons" ]) "trappers");
  check_bool "trappers after pigboy" true
    (has (done_ @ [ "seasons"; "pigboy" ]) "trappers");
  check_bool "no trappers after emotion" true (has_not (done_ @ [ "emotion" ]) "trappers");
  check_bool "otter after sower" true (has (done_ @ [ "emotion"; "sower" ]) "otter");
  check_bool "no otter after trappers" true (has_not (done_ @ [ "seasons"; "trappers" ]) "otter");
  check_bool "fairy after otter" true
    (has (done_ @ [ "emotion"; "sower"; "otter" ]) "fairy_knight");
  check_bool "beastlord after trappers" true
    (has (done_ @ [ "seasons"; "trappers" ]) "beastlord");
  check_bool "fairy after beastlord" true
    (has (done_ @ [ "seasons"; "trappers"; "beastlord" ]) "fairy_knight");
  check_bool "no fairy after trappers" true
    (has_not (done_ @ [ "seasons"; "trappers" ]) "fairy_knight");
  check_bool "no fairy before otter" true (has_not (done_ @ [ "emotion"; "sower" ]) "fairy_knight");
  check_bool "no trappers via otter" true
    (has_not (done_ @ [ "emotion"; "sower"; "otter" ]) "trappers");
  let faerie = done_ @ [ "emotion"; "sower"; "otter"; "fairy_knight" ] in
  check_bool "sage after the knight" true (has faerie "fairy_sage");
  check_bool "sage blocks ram" true (has_not faerie "ram");
  let sage = faerie @ [ "fairy_sage" ] in
  check_bool "ram not dreamweaver" true (has_not sage "dreamweaver");
  check_bool "ram" true (has sage "ram");
  check_bool "fork at ram" true
    (has (sage @ [ "ram" ]) "lightstave" && has (sage @ [ "ram" ]) "dreamweaver");
  check_bool "dreamweaver" true (has (sage @ [ "ram" ]) "dreamweaver");
  check_bool "lightstave" true (has (sage @ [ "ram" ]) "lightstave");
  check_bool "no king from ram alone" true (has_not (sage @ [ "ram" ]) "mountainking");
  check_bool "barbarians after dreamweaver" true
    (has (sage @ [ "ram"; "dreamweaver" ]) "barbarians");
  check_bool "no king from dreamweaver alone" true
    (has_not (sage @ [ "ram"; "dreamweaver" ]) "mountainking");
  check_bool "barbarians open the king and the elite soldiers" true
    (has (sage @ [ "ram"; "dreamweaver"; "barbarians" ]) "mountainking"
    && has (sage @ [ "ram"; "dreamweaver"; "barbarians" ]) "elitesoldiers");
  check_bool "the elite soldiers open the technomage" true
    (has (sage @ [ "ram"; "dreamweaver"; "barbarians"; "elitesoldiers" ]) "technomage");
  check_bool "the technomage opens the wind, not the king" true
    (has (sage @ [ "ram"; "dreamweaver"; "barbarians"; "elitesoldiers"; "technomage" ]) "wind"
    && has_not [ "technomage" ] "mountainking");
  check_bool "king after lightstave" false
    (has (sage @ [ "ram"; "lightstave" ]) "mountainking");
  check_bool "king after lightstave and priest" true
    (has (sage @ [ "ram"; "lightstave"; "chaospriest" ]) "mountainking");
  check_bool "ram meeting" true (not (Campaign.is_fight (Campaign.node "ram")))

let innkeeper_node () =
  let n = Campaign.node "innkeeper" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "innkeeper" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "innkeeper") (meeting_portrait "innkeeper");
  Alcotest.check ss "choices" [ "accept"; "pass" ]
    (match n.meeting with
    | Some m -> List.map (fun (c : Campaign.choice) -> c.id) m.choices
    | None -> []);
  check_bool "after dudes" true (has [ "dudes" ] "innkeeper");
  check_bool "no innkeeper before dudes" true (has_not [ "entomologist" ] "innkeeper")

let dudes_path () =
  let done_ = [ "entomologist"; "dudes" ] in
  check_bool "rabbit" true (has done_ "rabbit");
  check_bool "no colors yet" true (has_not done_ "colors");
  check_bool "no junk" true (has_not done_ "junk");
  check_bool "colors" true (has (done_ @ [ "rabbit" ]) "colors");
  check_bool "elementalist" true (has (done_ @ [ "rabbit"; "colors" ]) "elementalist");
  check_bool "gardener" true (has (done_ @ [ "rabbit"; "colors"; "elementalist" ]) "gardener");
  check_bool "no powermancer yet" true
    (has_not (done_ @ [ "rabbit"; "colors"; "elementalist" ]) "powermancer");
  check_bool "powermancer" true
    (has (done_ @ [ "rabbit"; "colors"; "elementalist"; "gardener" ]) "powermancer");
  check_bool "the powermancer reaches the king on the dudes branch" true
    (has
       (done_ @ [ "rabbit"; "colors"; "elementalist"; "gardener"; "powermancer" ])
       "mountainking");
  check_bool "technomage is not on the dudes branch" true
    (has_not (done_ @ [ "rabbit"; "colors"; "elementalist"; "gardener"; "powermancer" ]) "technomage")

let junk_to_king () =
  let done_ = [ "entomologist"; "duckwoman"; Campaign.avoid_city; "disciples" ] in
  check_bool "farmer" true (has done_ "farmer");
  check_bool "paganist after spirit" true
    (has (done_ @ [ "farmer"; "junk"; "beaver"; "spiritshaman" ]) "paganist");
  check_bool "quantumancer after paganist" true
    (has (done_ @ [ "farmer"; "junk"; "beaver"; "spiritshaman"; "paganist" ]) "quantumancer");
  check_bool "king after quantumancer" true
    (has
       (done_ @ [ "farmer"; "junk"; "beaver"; "spiritshaman"; "paganist"; "quantumancer"; "goatwoman" ])
       "mountainking");
  check_bool "beaver is day" true ((Campaign.node "beaver").chapter = Campaign.Day)

let pigboy_node () =
  let n = Campaign.node "pigboy" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "pigboy" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "pigboy") (meeting_portrait "pigboy");
  check_bool "between seasons and trappers" true
    (has [ "meteomancer"; "seasons" ] "pigboy");
  check_bool "trappers wait for the boy" true
    (has_not [ "meteomancer"; "seasons" ] "trappers");
  check_bool "trappers after the boy" true
    (has [ "meteomancer"; "seasons"; "pigboy" ] "trappers")

let fairy_sage_node () =
  let n = Campaign.node "fairy_sage" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "fairy_sage" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "fairy_sage") (meeting_portrait "fairy_sage");
  check_bool "has an intro" true (match n.meeting with Some m -> m.intro | None -> false);
  check_bool "has an outro" true (match n.meeting with Some m -> m.outro | None -> false);
  Alcotest.(check (option string))
    "an outro picture" (Some "fairy_sage_bed")
    (match n.meeting with Some m -> m.outro_image | None -> None);
  Alcotest.(check (float 0.001))
    "a bigger picture" 2.0
    (match n.meeting with Some m -> m.portrait_scale | None -> 1.0);
  check_bool "no choices" true
    (match n.meeting with Some m -> m.choices = [] | None -> false);
  check_bool "after the knight" true (has [ "fairy_knight" ] "fairy_sage");
  check_bool "gates ram" true (has_not [ "fairy_knight" ] "ram");
  check_bool "ram after the sage" true (has [ "fairy_knight"; "fairy_sage" ] "ram")

let panther_node () =
  let n = Campaign.node "panther" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "registered npc" true (List.mem "panther" Campaign.npcs);
  match n.meeting with
  | None -> Alcotest.fail "panther has no meeting"
  | Some m ->
      Alcotest.(check (option string)) "portrait" (Some "panther") m.portrait_id;
      check_bool "has an intro" true m.intro;
      Alcotest.(check (option string)) "intro picture" (Some "panther_eyes") m.intro_image;
      if Option.is_some (Assets.campaign "map") then
        match Assets.campaign "panther_eyes" with
        | Some _ -> ()
        | None -> Alcotest.fail "panther_eyes missing campaign scene"

let pug_node () =
  let n = Campaign.node "pug" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "pug" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "pug") (meeting_portrait "pug");
  let after =
    [
      "entomologist"; "duckwoman"; Campaign.avoid_city; "disciples"; "farmer"; "junk"; "beaver";
      "spiritshaman"; "paganist";
    ]
  in
  check_bool "after paganist" true (has after "pug");
  check_bool "no dudes before the pug" true (has_not after "dudes");
  check_bool "no gardener before the pug" true (has_not after "gardener");
  check_bool "dudes after the pug" true (has (after @ [ "pug" ]) "dudes");
  check_bool "gardener waits for the elementalist" true
    (has_not (after @ [ "pug"; "dudes"; "rabbit"; "colors" ]) "gardener");
  check_bool "gardener after the elementalist" true
    (has (after @ [ "pug"; "dudes"; "rabbit"; "colors"; "elementalist" ]) "gardener")

let technomage_node () =
  let n = Campaign.node "technomage" in
  let f = match n.fight with Some f -> f | None -> assert false in
  check_bool "a fight" true (Campaign.is_fight n);
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  Alcotest.(check string) "house" "technomage" f.house_key;
  Alcotest.(check string) "bot" "gambler" f.bot_id;
  Alcotest.(check string) "portrait" "technomage" f.portrait_id;
  Alcotest.(check (float 0.001)) "usual portrait" 1.2 f.portrait_scale;
  Alcotest.(check (option int)) "life" (Some 50) f.life;
  let before =
    [
      "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram";
      "dreamweaver"; "barbarians";
    ]
  in
  check_bool "waits for the elite soldiers" true (has_not before "technomage");
  check_bool "after the elite soldiers" true (has (before @ [ "elitesoldiers" ]) "technomage");
  check_bool "opens the wind" true
    (has (before @ [ "elitesoldiers"; "technomage" ]) "wind");
  check_bool "does not open the king" true (has_not [ "technomage" ] "mountainking")

let elitesoldiers_node () =
  let n = Campaign.node "elitesoldiers" in
  let f = match n.fight with Some f -> f | None -> assert false in
  check_bool "a fight" true (Campaign.is_fight n);
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  Alcotest.(check string) "house" "elitesoldiers" f.house_key;
  Alcotest.(check string) "bot" "strategist" f.bot_id;
  Alcotest.(check string) "portrait" "elitesoldiers" f.portrait_id;
  Alcotest.(check (option int)) "life" (Some 40) f.life;
  check_bool "portrait registered" true (List.mem "elitesoldiers" Campaign.campaign_portraits);
  check_bool "house resolves" true
    (Option.is_some (Campaign.house_of (Catalog.init (); Catalog.specials) "elitesoldiers"));
  let before =
    [ "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram"; "dreamweaver" ]
  in
  check_bool "waits for the barbarians" true (has_not before "elitesoldiers");
  check_bool "after the barbarians" true (has (before @ [ "barbarians" ]) "elitesoldiers");
  check_bool "gates the technomage" true
    (has_not (before @ [ "barbarians" ]) "technomage"
    && has (before @ [ "barbarians"; "elitesoldiers" ]) "technomage")

let early_life () =
  Alcotest.(check (option int))
    "entomologist" (Some 30)
    (Option.bind (Campaign.node "entomologist").fight (fun f -> f.life));
  Alcotest.(check (option int))
    "disciples" (Some 40)
    (Option.bind (Campaign.node "disciples").fight (fun f -> f.life));
  Alcotest.(check (option int))
    "mountainking" (Some 50)
    (Option.bind (Campaign.node "mountainking").fight (fun f -> f.life));
  Alcotest.(check (option int)) "wind" None (Option.bind (Campaign.node "wind").fight (fun f -> f.life))

let night_unlock () =
  check_bool "night after wind" true (Campaign.chapter_of [ "wind" ] = Campaign.Night);
  Alcotest.check ss "night start" [ "faerie_druid"; "rogue"; "warp" ] (available [ "wind" ]);
  check_bool "no fishman yet" true (has_not [ "wind" ] "fishman");
  check_bool "rogue after wind" true (has [ "wind" ] "rogue");
  check_bool "no antimancer" true (has_not [ "wind" ] "antimancer")

let rogue_path () =
  let done_ = [ "wind"; "rogue" ] in
  check_bool "fishman" true (has done_ "fishman");
  check_bool "no elder" true (has_not done_ "elder");
  check_bool "no tinker yet" true (has_not done_ "tinker");
  check_bool "tinker" true (has (done_ @ [ "fishman" ]) "tinker");
  check_bool "battlemage" true (has (done_ @ [ "fishman"; "tinker" ]) "battlemage");
  check_bool "chronomaster" true (has (done_ @ [ "fishman"; "tinker"; "battlemage" ]) "chronomaster");
  check_bool "limbo" true (has (done_ @ [ "fishman"; "tinker"; "battlemage"; "chronomaster" ]) "limbo")

let dark_land_node () =
  let n = Campaign.node "dark_land" in
  let m = match n.meeting with Some m -> m | None -> assert false in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "night chapter" true (n.chapter = Campaign.Night);
  Alcotest.(check (option string)) "no portrait" None m.portrait_id;
  Alcotest.(check (option string)) "scene" (Some "dark_land") m.image;
  check_bool "no choices" true (m.choices = []);
  let chosen = [ "wind"; "faerie_druid"; "soulbinder"; "catboy"; Campaign.stay_land ] in
  check_bool "after staying in the land" true (has chosen "dark_land");
  check_bool "shadowmage waits for the scene" true (has_not chosen "shadowmage");
  check_bool "shadowmage after the scene" true (has (chosen @ [ "dark_land" ]) "shadowmage");
  if Option.is_some (Assets.campaign "map") then
    match Assets.campaign "dark_land" with
    | Some _ -> ()
    | None -> Alcotest.fail "dark_land missing campaign scene"

let shadow_path () =
  let done_ =
    [ "wind"; "faerie_druid"; "soulbinder"; "catboy"; Campaign.stay_land; "dark_land" ]
  in
  check_bool "shadowmage" true (has done_ "shadowmage");
  check_bool "no crowd" true (has_not done_ "crowd");
  check_bool "panther" true (has (done_ @ [ "shadowmage" ]) "panther");
  check_bool "shadowcaster" true (has (done_ @ [ "shadowmage"; "panther" ]) "shadowcaster");
  check_bool "darkpriest" true (has (done_ @ [ "shadowmage"; "panther"; "shadowcaster" ]) "darkpriest");
  check_bool "vampires" true
    (has (done_ @ [ "shadowmage"; "panther"; "shadowcaster"; "darkpriest" ]) "vampires");
  let vampires = done_ @ [ "shadowmage"; "panther"; "shadowcaster"; "darkpriest"; "vampires" ] in
  check_bool "plaguebringer after vampires" true (has vampires "plaguebringer");
  check_bool "deer waits for the plague" true (has_not vampires "deer");
  let plague = vampires @ [ "plaguebringer" ] in
  check_bool "deer after the plague" true (has plague "deer");
  check_bool "no reaper yet" true (has_not plague "soulreaper");
  let deer = plague @ [ "deer" ] in
  check_bool "soulreaper after deer" true (has deer "soulreaper");
  check_bool "limbo" true (has (deer @ [ "soulreaper" ]) "limbo")

let antimancer_path () =
  let fork = [ "wind"; "faerie_druid"; "soulbinder"; "catboy"; Campaign.bring_city ] in
  check_bool "crowd" true (has fork "crowd");
  check_bool "no dark land" true (has_not fork "dark_land");
  check_bool "no shadow" true (has_not fork "shadowmage");
  check_bool "antimancer after crowd" true (has (fork @ [ "crowd" ]) "antimancer");
  let done_ = fork @ [ "crowd"; "antimancer" ] in
  Alcotest.check ss "isolated to zen" [ "zen" ] (available done_);
  check_bool "no warp" true (has_not done_ "warp");
  Alcotest.(check string) "next" "zen" (Campaign.next_position "antimancer");
  Alcotest.check ss "after zen" [ "fisherman"; "kahjivir" ] (available (done_ @ [ "zen" ]));
  Alcotest.check ss "after fisherman" [ "conjurer"; "kahjivir" ]
    (available (done_ @ [ "zen"; "fisherman" ]));
  Alcotest.check ss "after kahjivir" [ "catwoman"; "fisherman" ]
    (available (done_ @ [ "zen"; "kahjivir" ]));
  Alcotest.check ss "after catwoman" [ "envoys"; "fisherman" ]
    (available (done_ @ [ "zen"; "kahjivir"; "catwoman" ]));
  Alcotest.check ss "after envoys" [ "chronomaster"; "fisherman" ]
    (available (done_ @ [ "zen"; "kahjivir"; "catwoman"; "envoys" ]));
  Alcotest.check ss "fisherman branch" [ "kahjivir"; "shaman" ]
    (available (done_ @ [ "zen"; "fisherman"; "conjurer" ]));
  Alcotest.check ss "kahjivir branch" [ "fisherman"; "limbo" ]
    (available (done_ @ [ "zen"; "kahjivir"; "catwoman"; "envoys"; "chronomaster" ]));
  Alcotest.check ss "after shaman" [ "kahjivir"; "limbo" ]
    (available (done_ @ [ "zen"; "fisherman"; "conjurer"; "shaman" ]));
  check_bool "crowd meeting" true (not (Campaign.is_fight (Campaign.node "crowd")))

let envoys_node () =
  let n = Campaign.node "envoys" in
  let f = match n.fight with Some f -> f | None -> Alcotest.fail "envoys has no fight" in
  check_bool "night chapter" true (n.chapter = Campaign.Night);
  Alcotest.(check string) "house" "envoys" f.house_key;
  Alcotest.(check string) "bot" "summoner" f.bot_id;
  Alcotest.(check string) "portrait" "envoys" f.portrait_id;
  Alcotest.(check (option int)) "full life" None f.life;
  check_bool "not passable" false f.passable;
  check_bool "portrait registered" true (List.mem "envoys" Campaign.campaign_portraits);
  check_bool "house resolves" true
    (Option.is_some (Campaign.house_of (Catalog.init (); Catalog.specials) "envoys"));
  let after_catwoman = [ "wind"; "kahjivir"; "catwoman" ] in
  check_bool "after catwoman" true (has after_catwoman "envoys");
  check_bool "catwoman no longer opens chronomaster directly" true (has_not after_catwoman "chronomaster");
  check_bool "envoys opens chronomaster" true (has (after_catwoman @ [ "envoys" ]) "chronomaster");
  check_bool "other chronomaster approaches stay direct" true
    (has [ "wind"; "battlemage" ] "chronomaster"
    && has [ "wind"; Campaign.to_mountain ] "chronomaster"
    && has [ "wind"; "snowblood" ] "chronomaster")

let faerie_path () =
  let done_ = [ "wind"; "faerie_druid" ] in
  check_bool "soulbinder" true (has done_ "soulbinder");
  check_bool "no catboy yet" true (has_not done_ "catboy");
  check_bool "catboy" true (has (done_ @ [ "soulbinder" ]) "catboy");
  check_bool "no limbo" true (has_not (done_ @ [ "soulbinder"; "catboy" ]) "limbo");
  Alcotest.check ss "catboy choices"
    [ Campaign.bring_city; Campaign.stay_land ]
    (match (Campaign.node "catboy").meeting with
    | Some m -> List.map (fun (c : Campaign.choice) -> c.id) m.choices
    | None -> [])

let warp_fork () =
  let done_ = [ "wind"; "warp" ] in
  check_bool "elder" true (has done_ "elder");
  check_bool "no kinetician yet" true (has_not done_ "kinetician");
  check_bool "kinetician" true (has (done_ @ [ "elder" ]) "kinetician");
  check_bool "girl" true (has (done_ @ [ "elder"; "kinetician" ]) "girl");
  let girl = done_ @ [ "elder"; "kinetician"; "girl" ] in
  check_bool "no chronomaster yet" true (has_not girl "chronomaster");
  check_bool "mountain chronomaster" true (has (girl @ [ Campaign.to_mountain ]) "chronomaster");
  check_bool "mountain no darksider" true (has_not (girl @ [ Campaign.to_mountain ]) "darksider");
  check_bool "valley darksider" true (has (girl @ [ Campaign.to_valley ]) "darksider");
  check_bool "patou" true (has [ "wind"; "darksider" ] "patou");
  check_bool "patou then snowblood" true (has [ "wind"; "darksider"; "patou" ] "snowblood")

let priest_between_king_and_stave () =
  let base = [ "entomologist"; "disciples"; "junk"; "spiritshaman"; "paganist" ] in
  check_bool "no priest before lightstave" true (has_not base "chaospriest");
  check_bool "priest after lightstave" true
    (has (base @ [ "ram"; "lightstave" ]) "chaospriest");
  check_bool "king still open after the priest" true
    (has (base @ [ "ram"; "lightstave"; "chaospriest" ]) "mountainking");
  check_bool "the priest does not unlock the night" true
    (has_not (base @ [ "ram"; "lightstave"; "chaospriest" ]) "limbo")

let highpriest_gate () =
  check_bool "no priest before limbo" true
    (has_not [ "wind"; "rogue"; "tinker"; "battlemage"; "snowblood" ] "highpriest");
  check_bool "priest" true
    (has [ "wind"; "rogue"; "tinker"; "battlemage"; "snowblood"; "limbo" ] "highpriest")

let positions () =
  Alcotest.(check string) "after wind" Campaign.night_start_id (Campaign.next_position "wind");
  Alcotest.(check string) "after priest" "highpriest" (Campaign.next_position "highpriest");
  check_bool "finished" true (Campaign.is_finished [ "highpriest" ])

let night_restart () =
  let done_ = [ "wind"; "entomologist"; "warp"; "kinetician"; "girl"; "limbo" ] in
  Alcotest.check ss "day progress" [ "entomologist"; "wind" ] (sorted (Campaign.day_progress done_));
  check_bool "still night" true (Campaign.chapter_of (Campaign.day_progress done_) = Campaign.Night);
  Alcotest.check ss "night opens again" [ "faerie_druid"; "rogue"; "warp" ]
    (available (Campaign.day_progress done_))

let houses_resolve () =
  Catalog.init ();
  List.iter
    (fun (n : Campaign.node) ->
      match n.fight with
      | None -> ()
      | Some f ->
          check_bool f.house_key true (Option.is_some (Campaign.house_of Catalog.specials f.house_key)))
    (Campaign.nodes ())

let portraits_exist () =
  let known =
    List.map (fun (o : Table.opponent) -> o.Table.opp_portrait) Table.duel_opponents
    @ Campaign.campaign_portraits
  in
  let have_files = Option.is_some (Assets.portrait "ember") in
  List.iter
    (fun (n : Campaign.node) ->
      match n.fight with
      | None -> ()
      | Some f -> (
          check_bool (f.portrait_id ^ " known") true
            (List.mem f.portrait_id known
            || List.mem f.portrait_id (Table.faces_for_bot f.bot_id)
            || List.mem f.portrait_id Campaign.npcs);
          if have_files then
            match Assets.portrait f.portrait_id with
            | Some _ -> ()
            | None -> Alcotest.fail (f.portrait_id ^ " missing portrait file")))
    (Campaign.nodes ());
  List.iter
    (fun (n : Campaign.node) ->
      match n.meeting with
      | None -> ()
      | Some m -> (
          match (m.portrait_id, m.image) with
          | Some id, None ->
              check_bool (id ^ " npc") true (List.mem id Campaign.npcs);
              if have_files then (
                match Assets.portrait id with
                | Some _ -> ()
                | None -> Alcotest.fail (id ^ " missing npc portrait"))
          | None, Some image ->
              if Option.is_some (Assets.campaign "map") then (
                match Assets.campaign image with
                | Some _ -> ()
                | None -> Alcotest.fail (image ^ " missing campaign scene"))
          | _ -> Alcotest.fail (n.id ^ " meeting needs exactly one picture")))
    (Campaign.nodes ())

let porter_node () =
  let n = Campaign.node "porter" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "porter" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "porter") (meeting_portrait "porter");
  check_bool "no choices" true
    (match n.meeting with Some m -> m.choices = [] | None -> false);
  check_bool "opens the day" true (has [ "porter" ] "chronicler");
  if Option.is_some (Assets.portrait "ember") then
    match Assets.portrait "porter" with
    | Some _ -> ()
    | None -> Alcotest.fail "porter missing portrait file"

let chronicler_node () =
  let n = Campaign.node "chronicler" in
  check_bool "not a fight" true (not (Campaign.is_fight n));
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  check_bool "registered npc" true (List.mem "chronicler" Campaign.npcs);
  Alcotest.(check (option string)) "portrait" (Some "chronicler") (meeting_portrait "chronicler");
  check_bool "no choices" true
    (match n.meeting with Some m -> m.choices = [] | None -> false);
  check_bool "after porter" true (has [ "porter" ] "chronicler");
  check_bool "waits for the porter" true (has_not [] "chronicler");
  check_bool "gates the day's first forks" true
    (has_not [ "porter" ] "entomologist" && has_not [ "porter" ] "meteomancer");
  if Option.is_some (Assets.portrait "ember") then
    match Assets.portrait "chronicler" with
    | Some _ -> ()
    | None -> Alcotest.fail "chronicler missing npc portrait"

let end_lines () =
  let keys = function
    | "campaign.wind.win" | "campaign.end.lecturer.lose" | "campaign.end.win" | "campaign.end.lose" -> true
    | _ -> false
  in
  Alcotest.(check string)
    "node win" "campaign.wind.win"
    (Campaign.end_message_key ~node_id:"wind" ~bot_id:"lecturer" ~won:true ~has_key:keys);
  Alcotest.(check string)
    "bot lose" "campaign.end.lecturer.lose"
    (Campaign.end_message_key ~node_id:"wind" ~bot_id:"lecturer" ~won:false ~has_key:keys);
  Alcotest.(check string)
    "generic win" "campaign.end.win"
    (Campaign.end_message_key ~node_id:"zen" ~bot_id:"oracle" ~won:true ~has_key:keys);
  Alcotest.(check string)
    "generic lose" "campaign.end.lose"
    (Campaign.end_message_key ~node_id:"zen" ~bot_id:"oracle" ~won:false ~has_key:keys)

let lightstave_node () =
  let n = Campaign.node "lightstave" in
  check_bool "is a fight" true (Campaign.is_fight n);
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  (match n.fight with
  | Some f ->
      Alcotest.(check string) "house" "lightstave" f.house_key;
      Alcotest.(check string) "portrait" "lightstave" f.portrait_id;
      Alcotest.(check (option int)) "life" (Some 40) f.life
  | None -> Alcotest.fail "lightstave has no fight");
  check_bool "portrait registered" true (List.mem "lightstave" Campaign.campaign_portraits);
  check_bool "house resolves" true
    (Option.is_some (Campaign.house_of (Catalog.init (); Catalog.specials) "lightstave"))

let barbarians_node () =
  let n = Campaign.node "barbarians" in
  check_bool "is a fight" true (Campaign.is_fight n);
  check_bool "day chapter" true (n.chapter = Campaign.Day);
  (match n.fight with
  | Some f ->
      Alcotest.(check string) "house" "barbarians" f.house_key;
      Alcotest.(check string) "portrait" "barbarians" f.portrait_id;
      Alcotest.(check (option int)) "life" (Some 40) f.life
  | None -> Alcotest.fail "barbarians has no fight");
  check_bool "portrait registered" true (List.mem "barbarians" Campaign.campaign_portraits);
  check_bool "house resolves" true
    (Option.is_some (Campaign.house_of (Catalog.init (); Catalog.specials) "barbarians"));
  check_bool "between dreamweaver and the king" true
    (has
       [ "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram"; "dreamweaver" ]
       "barbarians");
  check_bool "elite soldiers after barbarians" true
    (has
       [ "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram"; "dreamweaver"; "barbarians" ]
       "elitesoldiers");
  check_bool "technomage waits for the elite soldiers" true
    (has_not
       [ "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram"; "dreamweaver"; "barbarians" ]
       "technomage");
  check_bool "opens the king" true
    (has
       [
         "entomologist"; "meteomancer"; "emotion"; "sower"; "otter"; "fairy_knight"; "ram";
         "dreamweaver"; "barbarians";
       ]
       "mountainking");
  check_bool "not a night node" true (has_not [ "wind" ] "barbarians")

let i18n_keys () =
  let langs = [ "en"; "fr"; "es"; "ru"; "vi" ] in
  let required =
    [
      "campaign.end.win.title";
      "campaign.end.lose.title";
      "campaign.end.map";
      "campaign.end.replay";
      "campaign.end.win";
      "campaign.end.lose";
      "campaign.continue";
      "campaign.epilogue";
      "campaign.epilogue.menu";
      "campaign.night.rest.title";
      "campaign.night.rest";
      "campaign.night.visit.title";
      "campaign.night.visit";
      "campaign.next";
      "campaign.night.meal.title";
      "campaign.night.meal";
      "campaign.night.out.title";
      "campaign.night.out";
      "campaign.antimancer.wake.title";
      "campaign.antimancer.wake";
      Campaign.rabbit_warning_key;
      Campaign.beaver_warning_key;
      "campaign.innkeeper.rest";
      "campaign.innkeeper.wake.title";
      "campaign.innkeeper.wake";
    ]
    (* Every fight node carries its own name, message and win/lose text, so
       {!Campaign.end_message_key}'s per-bot fallback never fires and no
       campaign.end.<bot>.* key is required. *)
    @ List.concat_map
        (fun (n : Campaign.node) ->
          if Campaign.is_fight n then
            List.map (fun suffix -> "campaign." ^ n.id ^ "." ^ suffix) [ "name"; "message"; "win"; "lose" ]
          else [])
        (Campaign.nodes ())
    @ List.concat_map
        (fun (n : Campaign.node) ->
          match n.meeting with
          | Some _ -> [ "campaign." ^ n.id ^ ".name"; "campaign." ^ n.id ^ ".message" ]
          | None -> [])
        (Campaign.nodes ())
    @ List.concat_map
        (fun (n : Campaign.node) ->
          match n.meeting with
          | Some m when m.intro -> [ "campaign." ^ n.id ^ ".intro" ]
          | _ -> [])
        (Campaign.nodes ())
    @ List.concat_map
        (fun (n : Campaign.node) ->
          match n.meeting with
          | Some m when m.outro -> [ "campaign." ^ n.id ^ ".outro" ]
          | _ -> [])
        (Campaign.nodes ())
    @ List.concat_map
        (fun (n : Campaign.node) ->
          match n.meeting with
          | Some m -> List.map (fun (c : Campaign.choice) -> "campaign." ^ n.id ^ ".choice." ^ c.id) m.choices
          | None -> [])
        (Campaign.nodes ())
  in
  List.iter
    (fun lang ->
      let file = Filename.concat (Assets.root ()) (Filename.concat "i18n" (lang ^ ".properties")) in
      if Sys.file_exists file then
        let props = Assets.load_properties file in
        List.iter
          (fun key -> if not (Hashtbl.mem props key) then Alcotest.fail (lang ^ " missing " ^ key))
          required)
    langs

(* Letters the GUI atlas rasterizes (see [load_fonts] in bin/gui.ml). A
   translation that steps outside this set shows tofu / missing glyphs. *)
let font_covers cp =
  (cp >= 32 && cp <= 126)
  || (cp >= 160 && cp <= 255)
  || (cp >= 0x100 && cp <= 0x17F)
  || cp = 0x1A0 || cp = 0x1A1 || cp = 0x1AF || cp = 0x1B0
  || (cp >= 0x400 && cp <= 0x45F)
  || (cp >= 0x1EA0 && cp <= 0x1EF9)
  || List.mem cp [ 0x2013; 0x2014; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2026 ]

let i18n_font_coverage () =
  List.iter
    (fun lang ->
      let file = Filename.concat (Assets.root ()) (Filename.concat "i18n" (lang ^ ".properties")) in
      if Sys.file_exists file then
        Hashtbl.iter
          (fun key v ->
            let rec go i =
              if i < String.length v then
                let d = String.get_utf_8_uchar v i in
                let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
                if cp >= 0xA0 && not (font_covers cp) then
                  Alcotest.fail
                    (Printf.sprintf "%s / %s: U+%04X not in the rasterized font charset" lang key cp)
                else go (i + Uchar.utf_decode_length d)
            in
            go 0)
          (Assets.load_properties file))
    [ "en"; "fr"; "es"; "ru"; "vi" ]

(* The classes that need no warning before the mountains, and the extra lines
   a non-top-tier player gets at the warning meetings. *)
let top_tier_classes () =
  List.iter
    (fun key -> check_bool (key ^ " top tier") true (Campaign.is_top_tier_class key))
    [ "paganist"; "seasons"; "highpriest"; "technomage"; "Troopers" ];
  check_bool "shaman not top tier" false (Campaign.is_top_tier_class "shaman");
  check_bool "lowercase troopers not top tier" false (Campaign.is_top_tier_class "troopers");
  Alcotest.(check string) "rabbit warning" "campaign.rabbit.message.warning" Campaign.rabbit_warning_key;
  Alcotest.(check string) "beaver warning" "campaign.beaver.message.warning" Campaign.beaver_warning_key;
  let warns class_key id = Campaign.meeting_warning_key ~class_key id in
  Alcotest.(check (option string))
    "rabbit warns a shaman" (Some Campaign.rabbit_warning_key) (warns "shaman" "rabbit");
  Alcotest.(check (option string))
    "beaver warns a shaman" (Some Campaign.beaver_warning_key) (warns "shaman" "beaver");
  Alcotest.(check (option string))
    "top tier needs no warning" None (warns "technomage" "rabbit");
  Alcotest.(check (option string)) "other nodes never warn" None (warns "shaman" "farmer")

let play_bot_map () =
  Alcotest.(check string) "summoner" "summoner" (Campaign.play_bot "summoner");
  Alcotest.(check string) "strategist" "strategist" (Campaign.play_bot "strategist");
  Alcotest.(check string) "gambler" "lecturer" (Campaign.play_bot "gambler");
  Alcotest.(check string) "diviner" "diviner" (Campaign.play_bot "diviner");
  Alcotest.(check string) "lecturer" "lecturer" (Campaign.play_bot "lecturer");
  Alcotest.(check string) "oracle" "oracle" (Campaign.play_bot "oracle")

(* The hard difficulty plays the whole campaign at full life, with the
   diviner taking the day chapter. Every other difficulty keeps the map. *)
let hard_difficulty () =
  let fight id = match (Campaign.node id).fight with Some f -> f | None -> assert false in
  let entomologist = Campaign.node "entomologist" in
  let wind = Campaign.node "wind" in
  let zen = Campaign.node "zen" in
  (* Life: always the full 60 on hard. *)
  Alcotest.(check (option int))
    "entomologist hard" (Some 60)
    (Campaign.fight_life ~difficulty:"hard" (fight "entomologist"));
  Alcotest.(check (option int))
    "wind hard" (Some 60) (Campaign.fight_life ~difficulty:"hard" (fight "wind"));
  Alcotest.(check (option int))
    "entomologist normal" (Some 30)
    (Campaign.fight_life ~difficulty:"normal" (fight "entomologist"));
  Alcotest.(check (option int))
    "entomologist easy" (Some 30)
    (Campaign.fight_life ~difficulty:"easy" (fight "entomologist"));
  Alcotest.(check (option int)) "wind normal" None (Campaign.fight_life ~difficulty:"normal" (fight "wind"));
  (* The bot: the diviner plays every day node on hard, the night chapter
     keeps its own bots. *)
  Alcotest.(check string)
    "entomologist hard" "diviner"
    (Campaign.node_bot ~difficulty:"hard" entomologist (fight "entomologist"));
  Alcotest.(check string)
    "entomologist hard plays" "diviner"
    (Campaign.fight_bot ~difficulty:"hard" entomologist (fight "entomologist"));
  Alcotest.(check string)
    "wind hard" "diviner" (Campaign.node_bot ~difficulty:"hard" wind (fight "wind"));
  Alcotest.(check string)
    "night keeps its bot" "lecturer" (Campaign.node_bot ~difficulty:"hard" zen (fight "zen"));
  Alcotest.(check string)
    "entomologist normal" "summoner"
    (Campaign.node_bot ~difficulty:"normal" entomologist (fight "entomologist"));
  Alcotest.(check string)
    "entomologist normal plays" "summoner"
    (Campaign.fight_bot ~difficulty:"normal" entomologist (fight "entomologist"))

(* The easy difficulty gives the player a little more life on the day
   chapter, but not against the wind, and twice as much on the day's hardest
   fights. *)
let easy_difficulty () =
  let entomologist = Campaign.node "entomologist" in
  let zen = Campaign.node "zen" in
  let bonus id = Campaign.player_life_bonus ~difficulty:"easy" (Campaign.node id) in
  Alcotest.(check int) "entomologist easy" 10 (bonus "entomologist");
  Alcotest.(check int) "meteomancer easy" 10 (bonus "meteomancer");
  Alcotest.(check int) "disciples easy" 10 (bonus "disciples");
  Alcotest.(check int) "emotion easy" 10 (bonus "emotion");
  Alcotest.(check int) "seasons easy" 10 (bonus "seasons");
  Alcotest.(check int) "other day easy" 5 (bonus "junk");
  Alcotest.(check int) "wind easy" 0 (bonus "wind");
  Alcotest.(check int) "night easy" 0
    (Campaign.player_life_bonus ~difficulty:"easy" zen);
  Alcotest.(check int) "entomologist normal" 0
    (Campaign.player_life_bonus ~difficulty:"normal" entomologist);
  Alcotest.(check int) "entomologist hard" 0
    (Campaign.player_life_bonus ~difficulty:"hard" entomologist)

let () =
  Alcotest.run "campaign"
    [
      ( "day",
        [
          Alcotest.test_case "start" `Quick open_at_start;
          Alcotest.test_case "duckwoman" `Quick duckwoman_fork;
          Alcotest.test_case "mountain approaches" `Quick mountain_approaches;
          Alcotest.test_case "wind" `Quick wind_after_king;
          Alcotest.test_case "disciples path" `Quick disciples_path;
          Alcotest.test_case "meteomancer path" `Quick meteomancer_path;
          Alcotest.test_case "dudes path" `Quick dudes_path;
          Alcotest.test_case "innkeeper" `Quick innkeeper_node;
          Alcotest.test_case "junk to king" `Quick junk_to_king;
          Alcotest.test_case "lightstave" `Quick lightstave_node;
          Alcotest.test_case "priest between king and stave" `Quick priest_between_king_and_stave;
          Alcotest.test_case "barbarians" `Quick barbarians_node;
          Alcotest.test_case "elite soldiers" `Quick elitesoldiers_node;
          Alcotest.test_case "pigboy" `Quick pigboy_node;
          Alcotest.test_case "fairy sage" `Quick fairy_sage_node;
          Alcotest.test_case "pug" `Quick pug_node;
          Alcotest.test_case "technomage" `Quick technomage_node;
          Alcotest.test_case "early life" `Quick early_life;
        ] );
      ( "night",
        [
          Alcotest.test_case "unlock" `Quick night_unlock;
          Alcotest.test_case "rogue path" `Quick rogue_path;
          Alcotest.test_case "dark land" `Quick dark_land_node;
          Alcotest.test_case "shadow path" `Quick shadow_path;
          Alcotest.test_case "antimancer path" `Quick antimancer_path;
          Alcotest.test_case "envoys" `Quick envoys_node;
          Alcotest.test_case "faerie path" `Quick faerie_path;
          Alcotest.test_case "warp fork" `Quick warp_fork;
          Alcotest.test_case "highpriest" `Quick highpriest_gate;
          Alcotest.test_case "positions" `Quick positions;
          Alcotest.test_case "night restart" `Quick night_restart;
        ] );
      ( "content",
        [
          Alcotest.test_case "houses" `Quick houses_resolve;
          Alcotest.test_case "portraits" `Quick portraits_exist;
          Alcotest.test_case "panther" `Quick panther_node;
          Alcotest.test_case "porter" `Quick porter_node;
          Alcotest.test_case "chronicler" `Quick chronicler_node;
          Alcotest.test_case "end lines" `Quick end_lines;
          Alcotest.test_case "i18n" `Quick i18n_keys;
          Alcotest.test_case "i18n font" `Quick i18n_font_coverage;
          Alcotest.test_case "top tier" `Quick top_tier_classes;
          Alcotest.test_case "play bot" `Quick play_bot_map;
          Alcotest.test_case "hard difficulty" `Quick hard_difficulty;
          Alcotest.test_case "easy difficulty" `Quick easy_difficulty;
        ] );
    ]
