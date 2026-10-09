(* Mechanics for the Blacksmith house. *)

open Mancer
open Sp
open Engine
open Common
open Support

let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)
let check_string = Alcotest.(check string)
let ten = [ 10; 10; 10; 10; 10 ]

let ctx pid = { ctx_player = pid; ctx_card = None; ctx_selected = 0 }

let hit u pid num amount =
  step u (fun () ->
      Slot.inflict (slot u pid num) (mk_damage amount (ctx (1 - pid))))

let spell_hit u pid num amount =
  step u (fun () ->
      Slot.inflict (slot u pid num) (mk_damage ~is_spell:true amount (ctx (1 - pid))))

let ability_hit u pid num amount =
  step u (fun () ->
      Slot.inflict (slot u pid num) (mk_damage ~is_ability:true amount (ctx (1 - pid))))

let hit_player u pid amount =
  step u (fun () -> Player.inflict (player u pid) (mk_damage ~is_spell:true amount (ctx (1 - pid))))

let kill u pid num = hit u pid num 1000
let mana u pid i = (player u pid).houses_update.hu_value.(i).mana
let on_turn u pid = step u (fun () -> Player.apply_effects (player u pid) On_turn)
let on_end u pid = step u (fun () -> Player.apply_effects (player u pid) On_end_turn)

let run_at u pid num =
  step u (fun () -> Option.iter (fun st -> Player.run_slot (player u pid) num st) (slot u pid num).value)

let max_life_at u pid num = match (slot u pid num).value with Some st -> st.max_life | None -> -1
let marks u pid num = match (slot u pid num).value with Some st -> st.marks | None -> []

let marked u pid num key =
  List.exists (fun (m : blacksmith_mark) -> m.bm_key = key) (marks u pid num)

let mark_used u pid num key =
  List.exists (fun (m : blacksmith_mark) -> m.bm_key = key && m.bm_used) (marks u pid num)

(* Casting a wielder spell queues it: the input only reserves the slot the
   summoned wielder will need. *)
let cast u pid key cost = play u pid key ~input:(Some 0) ~cost

(* ----------------------------------------------------------- wielder gate *)

let blacksmith_cmds u pid =
  Game.available_commands u (player u pid)
  |> List.filter (fun c ->
         String.length c.cmd_card.key >= 10
         && String.sub c.cmd_card.key 0 10 = "blacksmith")

let wielder_needs_open_slot () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  for i = 0 to 5 do place u 0 "joy.faune" i done;
  step u (fun () -> ());
  check_bool "no blacksmith offer on a full board" true (blacksmith_cmds u 0 = []);
  check_bool "legal commands agree" true
    (Game.legal_commands 0 u.desc u.state
    |> List.filter (fun c -> c.cmd_card.key = "blacksmith.excalibur")
    |> fun cs -> cs = [])

(* The spell waits for a creature: summoning one makes it the wielder. *)
let summon_becomes_wielder () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  place u 0 "joy.faune" 2;
  step u (fun () -> ());
  check_int "attack" 8 (attack_at u 0 2);
  check_bool "icon" true (marked u 0 2 "spear")

(* A wielder must cost 8 or less: a pricier summon does not take the spell. *)
let expensive_summon_does_not_take_it () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  place u 0 "joy.sunstonegolem" 2;
  check_bool "no icon on a cost 10 creature" false (marked u 0 2 "spear");
  place u 0 "joy.faune" 3;
  step u (fun () -> ());
  check_bool "the next cheap creature carries it" true (marked u 0 3 "spear");
  check_int "attack" 8 (attack_at u 0 3)

(* A queued spell only lives for its own turn: the wielder phase must be used
   to summon the creature. *)
let turn_end_loses_the_spell () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  on_end u 0;
  place u 0 "joy.faune" 2;
  check_bool "summoned next turn, no wielder" false (marked u 0 2 "spear")

(* Casting the spell opens a wielder phase in the same turn: the caster plays
   again right away and the creature it summons becomes the wielder. *)
let wielder_same_turn_phase () =
  let desc =
    {
      gd_players =
        [|
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
        |];
    }
  in
  let s = Session.create ~mana0:ten ~mana1:ten ~starting:owner desc in
  let cmd key input cost =
    { cmd_player = 0; cmd_card = card_by_key key; cmd_input = Some input; cmd_cost = cost; cmd_flag = None }
  in
  Session.submit s (Some (cmd "blacksmith.mithrilspear" 0 1));
  check_bool "the caster plays again" true
    (match Session.status s with Session.To_move 0 -> true | _ -> false);
  Session.submit s (Some (cmd "joy.faune" 2 8));
  let st = (Session.state s).players.(0).ps_slots.(2) in
  check_bool "the same-turn summon is the wielder" true
    (match st with
    | Some st -> List.exists (fun (m : blacksmith_mark) -> m.bm_key = "spear") st.marks
    | None -> false);
  check_int "attack" 8 (match st with Some st -> st.attack | None -> -1)

(* The spell's overlay must follow the wielder: the board announces the summon
   first, and the look rides the wielder's own slot afterwards. *)
let spell_look_waits_for_the_wielder () =
  let seen = ref [] in
  let on_event e = seen := e :: !seen in
  let desc =
    {
      gd_players =
        [|
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
        |];
    }
  in
  let s = Session.create ~mana0:ten ~mana1:ten ~starting:owner ~on_event desc in
  let cmd key input cost =
    { cmd_player = 0; cmd_card = card_by_key key; cmd_input = Some input; cmd_cost = cost; cmd_flag = None }
  in
  Session.submit s (Some (cmd "blacksmith.mithrilspear" 0 1));
  Session.submit s (Some (cmd "joy.faune" 2 8));
  let events = List.rev !seen in
  let index p = List.find_mapi (fun i e -> if p e then Some i else None) events in
  let summoned = index (function Ev_summon { num; _ } -> num = 2 | _ -> false) in
  let looked =
    index (function
      | Ev_ability { kind; num; _ } -> kind = "blacksmith.mithrilspear" && num = 2
      | _ -> false)
  in
  check_bool "the wielder is summoned" true (Option.is_some summoned);
  check_bool "its look is announced" true (Option.is_some looked);
  check_bool "the look comes after the summon" true
    (match (summoned, looked) with Some i, Some j -> i < j | _ -> false)

(* The wielder turn names its phase, like the Wind extra turns. *)
let wielder_phase_is_published () =
  let desc =
    {
      gd_players =
        [|
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
        |];
    }
  in
  let s = Session.create ~mana0:ten ~mana1:ten desc in
  let cmd key input cost =
    { cmd_player = 0; cmd_card = card_by_key key; cmd_input = Some input; cmd_cost = cost; cmd_flag = None }
  in
  Session.submit s (Some (cmd "blacksmith.mithrilspear" 0 1));
  Alcotest.(check (option string))
    "the wielder turn announces its phase" (Some Blacksmith.wielder_phase)
    (Session.state s).players.(0).ps_phase;
  Session.submit s (Some (cmd "joy.faune" 2 8));
  Alcotest.(check (option string))
    "the summoned wielder ends the phase" None (Session.state s).players.(0).ps_phase

(* The wielder phase must only offer creatures the queued spell can ride: a
   pricier summon or any spell stays in hand, so the phase cannot be spent on
   a card that would silently refuse the spell. *)
let wielder_phase_hides_expensive_creatures () =
  init_all_houses ();
  let golem = card_by_key "joy.sunstonegolem" in
  check_bool "the golem costs more than the wielder cap" true
    (golem.cost > Blacksmith.max_wielder_cost);
  let cd key =
    let c = card_by_key key in
    { cd_card = c; cd_cost = c.cost; cd_enabled = true; cd_extra_mana = 0 }
  in
  let side cards =
    {
      pd_houses =
        [|
          { phd_house = Anger.house; phd_cards = Array.of_list cards };
          { phd_house = Blacksmith.house; phd_cards = [| cd "blacksmith.mithrilspear" |] };
        |];
    }
  in
  let desc = { gd_players = [| side [ cd "joy.sunstonegolem"; cd "joy.faune" ]; side [] |] } in
  let mana = [ 20; 20; 20; 20; 20 ] in
  let s = Session.create ~mana0:mana ~mana1:mana ~starting:owner desc in
  let spear =
    {
      cmd_player = 0;
      cmd_card = card_by_key "blacksmith.mithrilspear";
      cmd_input = Some 0;
      cmd_cost = 1;
      cmd_flag = None;
    }
  in
  Session.submit s (Some spear);
  Alcotest.(check (option string))
    "the phase is open" (Some Blacksmith.wielder_phase) (Session.state s).players.(0).ps_phase;
  let keys = Session.legal_commands s |> List.map (fun c -> c.cmd_card.key) in
  check_bool "the cheap creature is offered" true (List.mem "joy.faune" keys);
  check_bool "the pricey creature is hidden" false (List.mem "joy.sunstonegolem" keys);
  check_bool "spells are hidden too" false (List.mem "blacksmith.mithrilspear" keys)

(* Each cast spell takes its own wielder, oldest first. *)
let each_spell_waits_for_its_own_wielder () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  cast u 0 "blacksmith.mithrilshield" 3;
  place u 0 "joy.faune" 2;
  place u 0 "joy.faune" 3;
  check_bool "first wielder has the spear" true (marked u 0 2 "spear");
  check_bool "second wielder has the shield" true (marked u 0 3 "shield");
  check_int "second max life" 36 (max_life_at u 0 3)

(* -------------------------------------------------------------- mithril *)

(* A multi-attacker does not get the +2 attack (it would sweep the whole
   enemy board with it): it ticks the opposing creature for 2 each turn. *)
let spear_sweeper_ticks () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  place u 0 "joy.cat" 2;
  place u 1 "anger.werewolf" 2;
  check_bool "marked" true (marked u 0 2 "spear");
  check_int "no flat bonus" 1 (attack_at u 0 2);
  on_turn u 0;
  check_int "tick" 14 (life_at u 1 2)

(* Every creature whose attack sweeps the enemy side takes the tick, not just
   the plain Multi_target ones: Sun Priest is a custom multi-attacker. *)
let spear_sweeper_sunpriest () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilspear" 1;
  place u 0 "highpriest.sunpriest" 2;
  place u 1 "anger.werewolf" 2;
  check_bool "marked" true (marked u 0 2 "spear");
  check_int "no flat bonus" 2 (attack_at u 0 2);
  on_turn u 0;
  check_int "tick" 14 (life_at u 1 2)

let bow_runs_and_stuns_once () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilbow" 2;
  place ~run:false u 0 "joy.faune" 2;
  place u 1 "anger.werewolf" 2;
  check_bool "same-turn attack" true
    (match (slot u 0 2).value with Some st -> has_flag st run_flag | None -> false);
  run_at u 0 2;
  check_bool "stunned" true
    (match (slot u 1 2).value with Some st -> has_flag st stun_flag | None -> false);
  check_bool "used" true (mark_used u 0 2 "bow")

(* The bow casts no overlay on the summon: the shot is announced when the run
   stuns a creature, and it names that creature, so the GUI draws the arrow on
   the one it hits. *)
let bow_shot_names_the_stunned_creature () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilbow" 2;
  place ~run:false u 0 "joy.faune" 2;
  place u 1 "anger.werewolf" 2;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  run_at u 0 2;
  check_bool "the shot names the stunned creature" true
    (List.mem
       (Ev_ability
          { kind = "blacksmith.mithrilbow"; player = 0; num = 2; target = Some (1, 2) })
       !events)

(* A bow with nothing to hit draws nothing: no stun, so no shot, and the stun
   is still owed to the next creature it wounds. *)
let bow_shot_without_a_target_is_silent () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilbow" 2;
  place ~run:false u 0 "joy.faune" 2;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  run_at u 0 2;
  check_bool "no shot with nothing to hit" false
    (List.exists
       (function Ev_ability { kind = "blacksmith.mithrilbow"; _ } -> true | _ -> false)
       !events);
  check_bool "the stun is still owed" false (mark_used u 0 2 "bow")

let shield_raises_max_life () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.mithrilshield" 3;
  place u 0 "joy.faune" 2;
  check_int "life" 36 (life_at u 0 2);
  check_int "max life" 36 (max_life_at u 0 2)

let hat_stops_effects_only () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.wizardshat" 4;
  place u 0 "joy.faune" 2;
  spell_hit u 0 2 10;
  ability_hit u 0 2 10;
  check_int "spell and ability" 26 (life_at u 0 2);
  hit u 0 2 10;
  check_int "normal attack lands" 16 (life_at u 0 2)

(* --------------------------------------------------------- flying chariot *)

let chariot_hides_and_returns () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.flyingchariot" 5;
  place u 1 "anger.werewolf" 2;
  place u 0 "joy.faune" 2;
  check_string "pegasus" "blacksmith.pegasus" (Option.get (occupant u 0 2));
  check_string "rider is carried" "joy.faune"
    (match (slot u 0 2).value with
    | Some { data = Ridden hidden; _ } -> hidden.card.c_card.key
    | _ -> "");
  on_end u 0;
  check_int "X+4" 6 (life_at u 1 2);
  kill u 0 2;
  check_string "wielder returns" "joy.faune" (Option.get (occupant u 0 2))

(* The rider is only carried over the turn.  The Pegasus has to survive the
   end-of-turn chain and keep the slot on the next turn. *)
let chariot_survives_the_turn () =
  let desc =
    {
      gd_players =
        [|
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
          Game.make_player_desc ~special:Blacksmith.house Anger.house;
        |];
    }
  in
  let s = Session.create ~mana0:ten ~mana1:ten ~starting:owner desc in
  let chariot =
    {
      cmd_player = 0;
      cmd_card = card_by_key "blacksmith.flyingchariot";
      cmd_input = Some 0;
      cmd_cost = 5;
      cmd_flag = None;
    }
  in
  Session.submit s (Some chariot);
  (* the caster plays again at once, in the same turn, to summon the wielder:
     the queued chariot rides it, and the end-of-turn chain runs *)
  let summon =
    {
      cmd_player = 0;
      cmd_card = card_by_key "anger.werewolf";
      cmd_input = Some 2;
      cmd_cost = 4;
      cmd_flag = None;
    }
  in
  Session.submit s (Some summon);
  let state = Session.state s in
  let st = state.players.(0).ps_slots.(2) in
  check_bool "pegasus stays after the turn" true
    (match st with Some st -> st.card.c_card.key = "blacksmith.pegasus" | None -> false);
  (* the werewolf is carried, so it does not attack; the pegasus hits the
     opponent for X+4 = 8 instead of the werewolf's 4 *)
  check_int "pegasus hits the opponent for X+4" 52 state.players.(1).ps_life

(* A neighbour bonus (Orc chieftain beside, Bull Commander anywhere) is a
   source on the wielder's attack while it stands in the slot.  Leaving the
   slot hands the source back, so the Pegasus strikes for the plain X+4 and the
   wielder gets its bonus again when it comes back. *)
let chariot_drops_neighbour_bonus giver giver_num =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  place u 0 giver giver_num;
  cast u 0 "blacksmith.flyingchariot" 5;
  place u 0 "joy.faune" 2;
  place u 1 "anger.werewolf" 2;
  step u (fun () -> ());
  (match (slot u 0 2).value with
  | Some { data = Ridden hidden; _ } ->
      check_int "hidden attack without the neighbour bonus" 6 hidden.attack
  | _ -> Alcotest.fail "the wielder is not riding");
  on_end u 0;
  (* 6+4 damage: 16 - 10 *)
  check_int "X+4 without the neighbour bonus" 6 (life_at u 1 2);
  kill u 0 2;
  check_string "wielder returns" "joy.faune" (Option.get (occupant u 0 2));
  check_bool "bonus back with the wielder" true (attack_at u 0 2 > 6)

let chariot_vs_orc () = chariot_drops_neighbour_bonus "anger.chainbreaker" 1
let chariot_vs_bull () = chariot_drops_neighbour_bonus "anger.gorilla" 0

(* ------------------------------------------------------- cloak and dagger *)

let cloak_and_dagger_aura () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.cloakanddagger" 6;
  place u 1 "anger.werewolf" 2;
  place u 0 "joy.faune" 2;
  check_string "cloak left" "blacksmith.astralcloak" (Option.get (occupant u 0 1));
  check_string "dagger right" "blacksmith.astraldagger" (Option.get (occupant u 0 3));
  hit_player u 0 5;
  check_int "owner protected" 56 (player_life u 0);
  hit u 0 2 10;
  check_int "wielder protected" 17 (life_at u 0 2);
  hit_player u 1 5;
  check_int "dagger raises opponent damage" 54 (player_life u 1);
  hit u 1 2 10;
  check_int "dagger raises opposing damage" 5 (life_at u 1 2)

let astral_deaths_give_power () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.cloakanddagger" 6;
  place u 0 "joy.faune" 2;
  let sadness = mana u 0 1 and joy = mana u 0 3 and anger = mana u 0 0 and fear = mana u 0 2 in
  kill u 0 1;
  check_int "sadness" (sadness + 1) (mana u 0 1);
  check_int "joy" (joy + 1) (mana u 0 3);
  kill u 0 3;
  check_int "anger" (anger + 1) (mana u 0 0);
  check_int "fear" (fear + 1) (mana u 0 2)

(* --------------------------------------------------------------- excalibur *)

let excalibur_cleaves () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.excalibur" 7;
  place u 1 "anger.werewolf" 2;
  place u 0 "joy.faune" 2;
  step u (fun () -> ());
  check_bool "opposite destroyed" true (is_empty u 1 2);
  check_int "attack halved" 3 (attack_at u 0 2);
  place u 1 "anger.werewolf" 0;
  run_at u 0 2;
  check_int "player hit" 57 (player_life u 1);
  check_int "all creatures hit" 13 (life_at u 1 0)

let excalibur_unopposed () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.excalibur" 7;
  place u 0 "joy.faune" 2;
  check_int "15 to the player" 45 (player_life u 1)

(* The blade is queued by the cast and only lands when the wielder is
   summoned: an opposing creature must survive the cast itself. *)
let excalibur_waits_for_wielder () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  place u 1 "anger.werewolf" 2;
  cast u 0 "blacksmith.excalibur" 7;
  check_bool "the foe survives the cast" false (is_empty u 1 2);
  place u 0 "joy.faune" 2;
  check_bool "the wielder destroys it" true (is_empty u 1 2)

(* ------------------------------------------------------- bargulian gauntlet *)

let gauntlet_burns_max_life () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  cast u 0 "blacksmith.barguliangauntlet" 8;
  place u 1 "joy.sunstonegolem" 2;
  place u 0 "joy.faune" 2;
  check_int "life" 30 (life_at u 1 2);
  check_int "max life" 30 (max_life_at u 1 2);
  run_at u 0 2;
  check_int "attack life" 24 (life_at u 1 2);
  check_int "attack max life" 24 (max_life_at u 1 2)

let () =
  Alcotest.run "blacksmith"
    [
      ( "wielder",
        [
          Alcotest.test_case "open slot" `Quick wielder_needs_open_slot;
          Alcotest.test_case "expensive does not take" `Quick expensive_summon_does_not_take_it;
          Alcotest.test_case "turn end loses it" `Quick turn_end_loses_the_spell;
          Alcotest.test_case "same-turn phase" `Quick wielder_same_turn_phase;
          Alcotest.test_case "look waits for wielder" `Quick spell_look_waits_for_the_wielder;
          Alcotest.test_case "wielder phase" `Quick wielder_phase_is_published;
          Alcotest.test_case "phase hides pricy summons" `Quick wielder_phase_hides_expensive_creatures;
          Alcotest.test_case "each waits for its own" `Quick each_spell_waits_for_its_own_wielder;
        ] );
      ( "mithril",
        [
          Alcotest.test_case "spear" `Quick summon_becomes_wielder;
          Alcotest.test_case "spear sweeper" `Quick spear_sweeper_ticks;
          Alcotest.test_case "spear sweeper sunpriest" `Quick spear_sweeper_sunpriest;
          Alcotest.test_case "bow" `Quick bow_runs_and_stuns_once;
          Alcotest.test_case "bow shot targets the stun" `Quick
            bow_shot_names_the_stunned_creature;
          Alcotest.test_case "bow shot needs a target" `Quick
            bow_shot_without_a_target_is_silent;
          Alcotest.test_case "shield" `Quick shield_raises_max_life;
          Alcotest.test_case "hat" `Quick hat_stops_effects_only;
        ] );
      ( "chariot",
        [
          Alcotest.test_case "rides and returns" `Quick chariot_hides_and_returns;
          Alcotest.test_case "survives turn" `Quick chariot_survives_the_turn;
          Alcotest.test_case "drops orc bonus" `Quick chariot_vs_orc;
          Alcotest.test_case "drops bull bonus" `Quick chariot_vs_bull;
        ] );
      ( "cloak and dagger",
        [
          Alcotest.test_case "auras" `Quick cloak_and_dagger_aura;
          Alcotest.test_case "death power" `Quick astral_deaths_give_power;
        ] );
      ( "excalibur",
        [
          Alcotest.test_case "cleaves" `Quick excalibur_cleaves;
          Alcotest.test_case "unopposed" `Quick excalibur_unopposed;
          Alcotest.test_case "waits for wielder" `Quick excalibur_waits_for_wielder;
        ] );
      ( "gauntlet",
        [ Alcotest.test_case "max life" `Quick gauntlet_burns_max_life ] );
    ]
