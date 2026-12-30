(* Envoys (by Badsleep): messaging, emergency tempo, protection, growing
   vines, damage-triggered healing, and the two replacing movement spells. *)

open Mancer
open Sp
open Engine
open Support

let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)
let check_string = Alcotest.(check string)
let check_list = Alcotest.(check (list int))
let check_strings = Alcotest.(check (list string))

let on_turn u pid = step u (fun () -> Player.apply_effects (player u pid) On_turn)
let on_end u pid = step u (fun () -> Player.apply_effects (player u pid) On_end_turn)
let run_at u pid num = step u (fun () -> Option.iter (fun st -> Player.run_slot (player u pid) num st) (slot u pid num).value)

let hit ?(spell = false) ?(ability = false) ?card ?(source = 1) ?(selected = -1) u pid num amount =
  step u (fun () ->
      Slot.inflict (slot u pid num)
        (mk_damage ~is_spell:spell ~is_ability:ability amount
           { ctx_player = source; ctx_card = card; ctx_selected = selected }))

let hurt_player u pid amount =
  step u (fun () ->
      Player.inflict
        (player u pid)
        (mk_damage ~is_ability:true amount
           { ctx_player = 1 - pid; ctx_card = None; ctx_selected = -1 }))

let effective u pid key =
  let c = card_by_key key in
  let pd = (player u pid).pstate.ps_desc in
  let h =
    Option.get
      (Array.find_opt
         (fun (h : player_house_desc) -> List.exists (fun (c : card) -> c.key = key) h.phd_house.h_cards)
         pd.init_desc.pd_houses)
  in
  let probe = [| { cd_card = c; cd_cost = c.cost; cd_enabled = true; cd_extra_mana = 0 } |] in
  (List.fold_left (fun cs m -> m h cs) probe pd.desc_mods).(0)

let command pid key input cost =
  { cmd_player = pid; cmd_card = card_by_key key; cmd_input = input; cmd_cost = cost; cmd_flag = None }

let has_skip (state : game_state) pid =
  List.exists (fun m -> m == Common.skip_turn_mod) state.players.(pid).ps_desc.desc_mods

(* ------------------------------------------------------------ cards / Messenger *)

let costs_and_stats () =
  init_all_houses ();
  check_list "main cards use costs 1 through 8" [ 1; 2; 3; 4; 5; 6; 7; 8 ]
    (List.map (fun (c : card) -> c.cost) Envoys.cards);
  check_int "Acolyte cost" 5 Envoys.acolyte.cost;
  check_int "Creeping Plant cost" 6 Envoys.creeping_plant.cost;
  let dealt =
    (Game.make_player_desc ~special:Envoys.house Anger.house).pd_houses.(1).phd_cards
    |> Array.to_list |> List.map (fun (cd : card_desc) -> cd.cd_card.key)
  in
  check_strings "dealt special cards follow the swapped cost order"
    [ "envoys.messenger"; "envoys.hellpotion"; "envoys.acolyte"; "envoys.healer" ]
    dealt;
  check_int "Healer Move cost" 3 Envoys.healer_move.cost;
  check_int "Archer Move cost" 4 Envoys.archer_move.cost;
  let messenger_body = Option.get Envoys.messenger.creature_body in
  let acolyte_body = Option.get Envoys.acolyte.creature_body in
  let healer_body = Option.get Envoys.healer.creature_body in
  let archer_body = Option.get Envoys.archer.creature_body in
  check_int "Messenger attack" 2 (Option.get messenger_body.b_attack.base);
  check_int "Acolyte attack" 4 (Option.get acolyte_body.b_attack.base);
  check_int "Acolyte printed life" 22 acolyte_body.b_life;
  check_int "Healer printed life" 27 healer_body.b_life;
  check_int "Archer attack" 5 (Option.get archer_body.b_attack.base);
  check_int "Archer printed life" 35 archer_body.b_life

let messenger_uses_the_highest_life_attack () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  on_turn u 0;
  check_int "the opposite creature takes the dragon's 9 attack" 7 (life_at u 1 2);
  check_bool "the beam event names the source, Messenger, and victim" true
    (List.exists
       (function
         | Ev_ability
             {
               kind = "envoys.messenger.3";
               player = 0;
               num = 2;
               target = Some (1, 2);
             } ->
             true
         | _ -> false)
       !events)

let messenger_lethal_link_is_announced_before_death () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  hit u 1 2 12;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  on_turn u 0;
  check_bool "the link kills the opposite creature" true (is_empty u 1 2);
  let rec link_before_death = function
    | Ev_ability { kind = "envoys.messenger.3"; _ } :: _ -> true
    | Ev_die { player = 1; num = 2 } :: _ -> false
    | _ :: rest -> link_before_death rest
    | [] -> false
  in
  check_bool "the ability event precedes the death" true (link_before_death (List.rev !events))

let messenger_also_triggers_on_summon () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  play u 0 "envoys.messenger" ~input:(Some 2) ~cost:1;
  check_int "summoning Messenger immediately lends the highest-life attack" 7 (life_at u 1 2)

let messenger_link_excludes_messenger () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  hit u 0 3 35;
  (* Messenger has more current life, but cannot lend its own attack.  The
     dragon remains the only eligible source. *)
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  on_turn u 0;
  check_int "the other creature lends its attack" 7 (life_at u 1 2);
  check_bool "the beam starts at the other creature" true
    (List.exists
       (function
         | Ev_ability { kind = "envoys.messenger.3"; player = 0; num = 2; target = Some (1, 2) } -> true
         | _ -> false)
       !events)

let messenger_alone_has_no_effect_or_fx () =
  let u = new_game ~special:Envoys.house () in
  place u 1 "anger.werewolf" 2;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  play u 0 "envoys.messenger" ~input:(Some 2) ~cost:1;
  on_turn u 0;
  check_int "neither summon nor turn damages the opposite creature" 16 (life_at u 1 2);
  check_bool "no Messenger ability FX is emitted" false
    (List.exists
       (function
         | Ev_ability { kind; _ } -> String.starts_with ~prefix:"envoys.messenger." kind
         | _ -> false)
       !events)

let hit_opposite u num amount =
  hit ~source:1 ~selected:num ~card:(card_by_key "anger.werewolf") u 0 num amount

let messenger_reflects_opposite_creature_damage () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  hit_opposite u 2 5;
  check_int "Messenger takes the original hit" 7 (life_at u 0 2);
  check_int "the highest-life ally takes the reflected hit" 36 (life_at u 0 3);
  check_bool "the red reflection event names the attacker, Messenger, and target" true
    (List.exists
       (function
         | Ev_ability
             {
               kind = "envoys.messenger.reflect.2";
               player = 0;
               num = 2;
               target = Some (0, 3);
             } ->
             true
         | _ -> false)
       !events)

let messenger_does_not_reflect_other_damage () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 1;
  place u 1 "anger.sentinel" 2;
  hit ~source:1 ~selected:1 ~card:(card_by_key "anger.werewolf") u 0 2 5;
  hit ~spell:true ~source:1 ~selected:2 ~card:(card_by_key "anger.wave") u 0 2 5;
  check_int "Messenger still takes both original hits" 2 (life_at u 0 2);
  check_int "non-opposite and spell damage are not reflected" 41 (life_at u 0 3)

let messenger_opposite_damage_can_reflect_to_itself () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 1 "anger.werewolf" 2;
  hit_opposite u 2 5;
  check_int "two non-recursive hits land on the only friendly creature" 2 (life_at u 0 2)

let messenger_fatal_opposite_damage_still_reflects () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.messenger" 2;
  place u 0 "anger.dragon" 3;
  place u 1 "anger.werewolf" 2;
  hit_opposite u 2 12;
  check_bool "Messenger dies" true (is_empty u 0 2);
  check_int "the surviving ally still receives the reflection" 29 (life_at u 0 3)

(* ------------------------------------------------------------ Emergency *)

let emergency_grants_exactly_two_extra_plays_then_skips () =
  let u = new_game ~mana:[ 20; 20; 4; 4; 20 ] ~special:Envoys.house () in
  let cast = Game.simulate u.desc u.state 0 (Some (command 0 "envoys.emergency" None 2)) in
  check_int "the caster receives the first extra play" 0 cast.next;
  check_bool "the skip is not installed during the cast" false (has_skip cast.state 0);
  let extra1 = Game.simulate u.desc cast.state 0 (Some (command 0 "anger.wave" None 6)) in
  check_int "the caster receives the second extra play" 0 extra1.next;
  check_bool "the skip is still absent between extra plays" false (has_skip extra1.state 0);
  let extra2 = Game.simulate u.desc extra1.state 0 (Some (command 0 "anger.wave" None 6)) in
  check_int "the second extra play ends the turn" 1 extra2.next;
  check_bool "the skip starts at that end of turn" true (has_skip extra2.state 0);
  let opponent = Game.simulate u.desc extra2.state 1 (Some (command 1 "anger.wave" None 6)) in
  check_int "play returns to the skipped owner" 0 opponent.next;
  let skipped = Updater.create opponent.state u.desc in
  check_int "the owner has no legal play on the skipped turn" 0
    (List.length (Game.available_commands skipped (player skipped 0)));
  on_end skipped 0;
  check_bool "the skip releases at the next end of turn" false (has_skip skipped.state 0);
  check_bool "the owner can play again" true
    (Game.available_commands skipped (player skipped 0) <> [])

(* ------------------------------------------------------------ Hell Potion / Guard *)

let hell_potion_heals_one_and_hurts_every_other_creature () =
  let u = new_game ~mana:[ 6; 4; 4; 4; 6 ] ~special:Envoys.house () in
  place u 0 "sadness.stag" 2;
  place u 0 "anger.werewolf" 3;
  place u 1 "anger.sentinel" 4;
  hit u 0 2 10;
  let targets =
    Game.legal_commands 0 u.desc u.state
    |> List.filter (fun c -> c.cmd_card.key = "envoys.hellpotion")
    |> List.map (fun c -> (c.cmd_input, c.cmd_flag))
    |> List.sort_uniq compare
  in
  check_bool "only owner creatures can be selected" true
    (targets = [ (Some 2, None); (Some 3, None) ]);
  play u 0 "envoys.hellpotion" ~input:(Some 2) ~cost:3;
  check_int "the target is healed by 10, not also hit" 20 (life_at u 0 2);
  check_int "another friendly creature takes 5" 11 (life_at u 0 3);
  check_int "an opposing creature takes 5" 8 (life_at u 1 4)

let guard_reduces_non_opposite_damage_only_to_neighbours () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.guard" 2;
  place u 0 "anger.werewolf" 3;
  place u 0 "anger.sentinel" 5;
  hit ~spell:true u 0 3 6;
  hit ~spell:true u 0 5 6;
  check_int "an adjacent creature absorbs 2" 12 (life_at u 0 3);
  check_int "a non-adjacent creature gets no protection" 7 (life_at u 0 5);
  hit ~ability:true ~card:(card_by_key "anger.dragon") ~selected:2 u 0 3 6;
  check_int "a non-opposite creature hit is also reduced" 8 (life_at u 0 3);
  hit ~ability:true ~card:(card_by_key "anger.dragon") ~selected:3 u 0 3 6;
  check_int "the opposite creature's hit bypasses Guard" 2 (life_at u 0 3)

(* ------------------------------------------------------------ Creeping Plant *)

let creeping_plant_grows_without_touching_the_opposite_column () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.creepingplant" 2;
  List.iter (fun n -> place u 1 "anger.werewolf" n) [ 0; 1; 2; 3; 4; 5 ];
  on_turn u 0;
  check_int "first vine left" 2 (attack_at u 1 1);
  check_int "first vine right" 2 (attack_at u 1 3);
  check_int "directly opposite is untouched" 4 (attack_at u 1 2);
  check_int "the frontier has not jumped yet" 4 (attack_at u 1 4);
  on_turn u 0;
  check_int "second growth reaches zero" 2 (attack_at u 1 0);
  check_int "second growth reaches four" 2 (attack_at u 1 4);
  check_int "opposite is still untouched" 4 (attack_at u 1 2);
  on_turn u 0;
  check_int "the frontier advances to five" 2 (attack_at u 1 5);
  check_int "opposite remains immune to the vines" 4 (attack_at u 1 2)

let creeping_plant_marks_later_summons_and_recovers_on_movement () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.creepingplant" 2;
  on_turn u 0;
  place u 1 "anger.werewolf" 1;
  step u (fun () -> ());
  check_int "a later summon enters an already touched slot" 2 (attack_at u 1 1);
  step u (fun () -> Slots.move (player u 1).slots_update 1 4);
  check_int "moving out removes the vine malus" 4 (attack_at u 1 4);
  check_bool "the old slot is empty" true (is_empty u 1 1)

let creeping_plant_spell_damage_resets_the_frontier () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.creepingplant" 2;
  List.iter (fun n -> place u 1 "anger.werewolf" n) [ 0; 1; 2; 3; 4 ];
  on_turn u 0;
  on_turn u 0;
  hit ~spell:true u 0 2 1;
  check_int "all old vine maluses are removed" 4 (attack_at u 1 0);
  check_int "the other old frontier is removed too" 4 (attack_at u 1 4);
  on_turn u 0;
  check_int "regrowth starts at the first adjacent slot" 2 (attack_at u 1 1);
  check_int "regrowth does not retain the old outer frontier" 4 (attack_at u 1 0);
  check_int "the opposite column is still untouched" 4 (attack_at u 1 2)

let creeping_plant_fatal_spell_also_cleans_up () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.creepingplant" 2;
  place u 1 "anger.werewolf" 1;
  on_turn u 0;
  hit ~spell:true u 0 2 25;
  check_bool "the plant dies" true (is_empty u 0 2);
  check_int "its vines die with it" 4 (attack_at u 1 1)

(* ------------------------------------------------------------ Acolyte *)

let acolyte_heals_the_largest_life_deficit () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "anger.sentinel" 1;
  place u 0 "envoys.acolyte" 2;
  place u 1 "anger.werewolf" 2;
  hit u 0 0 20;
  hit u 0 1 10;
  check_int "Dragon has 20 missing life" 21 (life_at u 0 0);
  check_int "Sentinel has lower current life but only 10 missing" 3 (life_at u 0 1);
  run_at u 0 2;
  check_int "the opponent takes Acolyte's 4 attack" 12 (life_at u 1 2);
  check_int "the largest life deficit heals 4" 25 (life_at u 0 0);
  check_int "the lower-current-life creature is not selected" 3 (life_at u 0 1);
  check_int "Acolyte is not healed while another ally is more wounded" 22 (life_at u 0 2)

let acolyte_healing_announces_the_link () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "envoys.acolyte" 2;
  place u 1 "anger.werewolf" 2;
  hit u 0 0 20;
  let events = ref [] in
  Updater.listen u (fun e -> events := e :: !events);
  run_at u 0 2;
  check_bool "the healing event names Acolyte and the healed ally" true
    (List.exists
       (function
         | Ev_ability
             {
               kind = "envoys.acolyte";
               player = 0;
               num = 2;
               target = Some (0, 0);
             } ->
             true
         | _ -> false)
       !events)

let acolyte_player_damage_uses_the_post_mitigation_amount () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "envoys.acolyte" 2;
  place u 1 "envoys.healer" 0;
  hit u 0 0 20;
  run_at u 0 2;
  check_int "Healer halves the direct hit from 4 to 2" 58 (player_life u 1);
  check_int "Acolyte heals the actual 2 damage, not its printed attack" 23 (life_at u 0 0)

let acolyte_lethal_overkill_heals_only_life_actually_lost () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "envoys.acolyte" 2;
  place u 1 "anger.sentinel" 2;
  hit u 0 0 20;
  hit u 1 2 12;
  check_int "the target has only 1 life left" 1 (life_at u 1 2);
  run_at u 0 2;
  check_bool "the 4-attack hit is lethal" true (is_empty u 1 2);
  check_int "only the actual 1 damage is healed" 22 (life_at u 0 0)

let acolyte_healing_caps_at_max_life () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "envoys.acolyte" 2;
  place u 1 "anger.sentinel" 2;
  hit u 0 0 2;
  check_int "Dragon is missing only 2 life" 39 (life_at u 0 0);
  run_at u 0 2;
  check_int "healing stops at maximum life" 41 (life_at u 0 0);
  check_int "the owner player is not healed instead" 60 (player_life u 0)

let acolyte_heals_for_ability_damage_too () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "anger.dragon" 0;
  place u 0 "envoys.acolyte" 2;
  place u 1 "anger.sentinel" 3;
  hit u 0 0 20;
  hit ~ability:true ~card:Envoys.acolyte ~source:0 ~selected:2 u 1 3 3;
  check_int "the ability target takes 3" 10 (life_at u 1 3);
  check_int "the same damage heals the most wounded ally" 24 (life_at u 0 0)

let acolyte_has_no_legacy_phase_discount_or_summon_effect () =
  let u = new_game ~mana:[ 20; 20; 20; 20; 20 ] ~special:Envoys.house () in
  place u 0 "envoys.acolyte" 2;
  on_turn u 0;
  check_bool "Acolyte has no turn effect" true
    (match Envoys.acolyte.effects.on_turn with None -> true | Some _ -> false);
  check_int "basic creature costs are unchanged" 7 (effective u 0 "anger.gorilla").cd_cost;
  let offered key cmds = List.exists (fun (c : command) -> c.cmd_card.key = key) cmds in
  check_bool "spells remain in legal commands" true
    (offered "anger.wave" (Game.legal_commands 0 u.desc u.state));
  check_bool "spells remain in available commands" true
    (offered "anger.wave" (Game.available_commands u (player u 0)));
  play u 0 "anger.gorilla" ~input:(Some 3) ~cost:7;
  check_int "basic summons keep their current life" 20 (life_at u 0 3);
  check_int "basic summons keep their maximum life" 20 (Option.get (slot u 0 3).value).max_life

(* ------------------------------------------------------------ Healer *)

let healer_bond_healing_replacement_and_movement () =
  let u = new_game ~special:Envoys.house () in
  play u 0 "envoys.healer" ~input:(Some 2) ~cost:7;
  check_int "summon heals the owner by 20" 80 (player_life u 0);
  check_string "the living Healer replaces its card" "envoys.healermove" (effective u 0 "envoys.healer").cd_card.key;
  check_int "the replacement costs 3" 3 (effective u 0 "envoys.healer").cd_cost;
  place u 0 "anger.werewolf" 3;
  hit u 0 3 10;
  on_turn u 0;
  check_int "an adjacent creature is healed by 3" 9 (life_at u 0 3);
  play u 0 "envoys.healermove" ~input:(Some 4) ~cost:3;
  check_bool "the old slot is empty" true (is_empty u 0 2);
  check_string "two slots away is legal" "envoys.healer" (Option.get (occupant u 0 4));
  check_string "moving preserves the replacement" "envoys.healermove" (effective u 0 "envoys.healer").cd_card.key;
  play u 0 "envoys.healermove" ~input:(Some 1) ~cost:3;
  check_string "three slots away is rejected" "envoys.healer" (Option.get (occupant u 0 4));
  hit u 0 4 40;
  check_int "lethal damage deals 20 to the owner" 60 (player_life u 0);
  check_string "death restores the creature card" "envoys.healer" (effective u 0 "envoys.healer").cd_card.key

let envoy_halves_only_owner_damage key num =
  let u = new_game ~special:Envoys.house () in
  place u 0 key num;
  let creature_life = life_at u 0 num in
  hurt_player u 0 9;
  check_int (key ^ " halves owner damage, rounded up") 55 (player_life u 0);
  hit u 0 num 9;
  check_int (key ^ " does not halve creature damage") (creature_life - 9) (life_at u 0 num);
  step u (fun () -> Slot.destroy (slot u 0 num));
  hurt_player u 0 8;
  check_int (key ^ " stops protecting its owner when destroyed") 47 (player_life u 0)

let healer_halves_owner_damage () = envoy_halves_only_owner_damage "envoys.healer" 2

(* ------------------------------------------------------------ Archer *)

let archer_bond_replacement_and_adjacent_movement () =
  let u = new_game ~special:Envoys.house () in
  play u 0 "envoys.archer" ~input:(Some 2) ~cost:8;
  check_int "summon heals the owner by 30" 90 (player_life u 0);
  check_string "the living Archer replaces its card" "envoys.archermove"
    (effective u 0 "envoys.archer").cd_card.key;
  check_int "the replacement costs 4" 4 (effective u 0 "envoys.archer").cd_cost;
  play u 0 "envoys.archermove" ~input:(Some 3) ~cost:4;
  check_string "an adjacent empty slot is legal" "envoys.archer" (Option.get (occupant u 0 3));
  play u 0 "envoys.archermove" ~input:(Some 5) ~cost:4;
  check_string "a two-slot move is rejected" "envoys.archer" (Option.get (occupant u 0 3));
  hit u 0 3 35;
  check_int "lethal damage deals 30 to the owner" 60 (player_life u 0);
  check_string "death restores the creature card" "envoys.archer"
    (effective u 0 "envoys.archer").cd_card.key

let archer_halves_owner_damage () = envoy_halves_only_owner_damage "envoys.archer" 2

let archer_volleys_every_third_turn_except_opposite () =
  let u = new_game ~special:Envoys.house () in
  List.iter (fun n -> place u 1 "anger.dragon" n) [ 0; 1; 2; 3; 4; 5 ];
  play u 0 "envoys.archer" ~input:(Some 2) ~cost:8;
  let check_targets expected =
    List.iter
      (fun n ->
        check_int (Printf.sprintf "opposing slot %d has the expected life" n) expected (life_at u 1 n))
      [ 0; 1; 3; 4; 5 ]
  in
  check_targets 41;
  on_turn u 0;
  check_targets 41;
  on_turn u 0;
  check_targets 41;
  on_turn u 0;
  check_targets 37;
  check_int "the opposite creature is excluded from the first volley" 41 (life_at u 1 2);
  on_turn u 0;
  on_turn u 0;
  check_targets 37;
  on_turn u 0;
  check_targets 33;
  check_int "the opposite creature is excluded from every volley" 41 (life_at u 1 2);
  check_int "the volley does not damage the opposing player" 60 (player_life u 1)

let archer_volley_counter_survives_movement () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.archer" 2;
  place u 1 "anger.dragon" 2;
  place u 1 "anger.dragon" 3;
  on_turn u 0;
  on_turn u 0;
  play u 0 "envoys.archermove" ~input:(Some 3) ~cost:4;
  on_turn u 0;
  check_int "the third turn still triggers after movement" 37 (life_at u 1 2);
  check_int "the new opposite creature is excluded" 41 (life_at u 1 3)

(* ------------------------------------------------------------ life warning *)

let life_warning_uses_each_envoys_death_damage () =
  let u = new_game ~special:Envoys.house () in
  let p () = (player u 0).pstate in
  step u (fun () -> (p ()).ps_life <- 29);
  check_bool "no Envoy means no red warning" false (Envoys.life_label_warning (p ()));
  place u 0 "envoys.messenger" 1;
  check_bool "other Envoys do not trigger the warning" false
    (Envoys.life_label_warning (p ()));
  place u 0 "envoys.healer" 2;
  step u (fun () -> (p ()).ps_life <- 19);
  check_bool "Healer warns below 20" true (Envoys.life_label_warning (p ()));
  step u (fun () -> (p ()).ps_life <- 20);
  check_bool "exactly 20 is not under 20" false (Envoys.life_label_warning (p ()));
  step u (fun () -> (p ()).ps_life <- 29);
  check_bool "Healer does not use the Archer's 30 threshold" false
    (Envoys.life_label_warning (p ()));
  step u (fun () -> (p ()).ps_life <- 15);
  check_bool "the red warning also applies in the usual low-life range" true
    (Envoys.life_label_warning (p ()))

let life_warning_is_per_owner () =
  let u = new_game ~special:Envoys.house () in
  place u 0 "envoys.healer" 2;
  place u 1 "envoys.archer" 3;
  step u (fun () ->
      (player u 0).pstate.ps_life <- 19;
      (player u 1).pstate.ps_life <- 29);
  check_bool "the Healer's owner is warned" true
    (Envoys.life_label_warning (player u 0).pstate);
  check_bool "the Archer's owner is warned independently" true
    (Envoys.life_label_warning (player u 1).pstate)

(* ------------------------------------------------------------ destroy effects *)

let fear_of_fear_does_not_trigger_the_bond key num =
  let u =
    new_game ~mana:[ 12; 12; 12; 12; 12 ] ~house:Fear.house ~special:Envoys.house ()
  in
  let life = if key = "envoys.healer" then 19 else 29 in
  place u 1 key num;
  step u (fun () -> (player u 1).pstate.ps_life <- life);
  check_bool (key ^ " warns before destruction") true
    (Envoys.life_label_warning (player u 1).pstate);
  play u 0 "fear.fear" ~input:(Some num) ~cost:10;
  check_bool (key ^ " is destroyed") true (is_empty u 1 num);
  check_int (key ^ " destroy deals no owner damage") life (player_life u 1);
  check_bool (key ^ " destruction clears the warning") false
    (Envoys.life_label_warning (player u 1).pstate);
  check_string (key ^ " card returns after destroy") key (effective u 1 key).cd_card.key

let destroyed_healer_does_not_hurt_the_owner () =
  fear_of_fear_does_not_trigger_the_bond "envoys.healer" 2

let destroyed_archer_does_not_hurt_the_owner () =
  fear_of_fear_does_not_trigger_the_bond "envoys.archer" 2

let () =
  Alcotest.run "Envoys"
    [
      ( "cards and Messenger",
        [
          Alcotest.test_case "costs and stats" `Quick costs_and_stats;
          Alcotest.test_case "highest-life attack" `Quick messenger_uses_the_highest_life_attack;
          Alcotest.test_case "lethal link precedes death" `Quick messenger_lethal_link_is_announced_before_death;
          Alcotest.test_case "also triggers on summon" `Quick messenger_also_triggers_on_summon;
          Alcotest.test_case "link excludes Messenger" `Quick messenger_link_excludes_messenger;
          Alcotest.test_case "alone has no effect or FX" `Quick messenger_alone_has_no_effect_or_fx;
          Alcotest.test_case "opposite reflection" `Quick messenger_reflects_opposite_creature_damage;
          Alcotest.test_case "other damage is not reflected" `Quick messenger_does_not_reflect_other_damage;
          Alcotest.test_case "self reflection" `Quick messenger_opposite_damage_can_reflect_to_itself;
          Alcotest.test_case "fatal opposite reflection" `Quick messenger_fatal_opposite_damage_still_reflects;
        ] );
      ( "spells and Guard",
        [
          Alcotest.test_case "Emergency" `Quick emergency_grants_exactly_two_extra_plays_then_skips;
          Alcotest.test_case "Hell Potion" `Quick hell_potion_heals_one_and_hurts_every_other_creature;
          Alcotest.test_case "Guard" `Quick guard_reduces_non_opposite_damage_only_to_neighbours;
        ] );
      ( "Creeping Plant",
        [
          Alcotest.test_case "growth" `Quick creeping_plant_grows_without_touching_the_opposite_column;
          Alcotest.test_case "later summons and movement" `Quick creeping_plant_marks_later_summons_and_recovers_on_movement;
          Alcotest.test_case "spell reset" `Quick creeping_plant_spell_damage_resets_the_frontier;
          Alcotest.test_case "fatal cleanup" `Quick creeping_plant_fatal_spell_also_cleans_up;
        ] );
      ( "Acolyte",
        [
          Alcotest.test_case "largest life deficit" `Quick acolyte_heals_the_largest_life_deficit;
          Alcotest.test_case "healing link event" `Quick acolyte_healing_announces_the_link;
          Alcotest.test_case "post-mitigation player damage" `Quick
            acolyte_player_damage_uses_the_post_mitigation_amount;
          Alcotest.test_case "lethal overkill" `Quick acolyte_lethal_overkill_heals_only_life_actually_lost;
          Alcotest.test_case "healing cap" `Quick acolyte_healing_caps_at_max_life;
          Alcotest.test_case "ability damage" `Quick acolyte_heals_for_ability_damage_too;
          Alcotest.test_case "legacy effects removed" `Quick
            acolyte_has_no_legacy_phase_discount_or_summon_effect;
        ] );
      ( "life warning",
        [
          Alcotest.test_case "Envoy-specific death-damage thresholds" `Quick
            life_warning_uses_each_envoys_death_damage;
          Alcotest.test_case "warning is per owner" `Quick life_warning_is_per_owner;
        ] );
      ( "destroy effects",
        [
          Alcotest.test_case "destroyed Healer spares its owner" `Quick destroyed_healer_does_not_hurt_the_owner;
          Alcotest.test_case "destroyed Archer spares its owner" `Quick
            destroyed_archer_does_not_hurt_the_owner;
        ] );
      ( "Healer",
        [
          Alcotest.test_case "bond and movement" `Quick healer_bond_healing_replacement_and_movement;
          Alcotest.test_case "halves owner damage" `Quick healer_halves_owner_damage;
        ] );
      ( "Archer",
        [
          Alcotest.test_case "bond and movement" `Quick archer_bond_replacement_and_adjacent_movement;
          Alcotest.test_case "halves owner damage" `Quick archer_halves_owner_damage;
          Alcotest.test_case "volleys every third turn except opposite" `Quick
            archer_volleys_every_third_turn_except_opposite;
          Alcotest.test_case "volley counter survives movement" `Quick archer_volley_counter_survives_movement;
        ] );
    ]
