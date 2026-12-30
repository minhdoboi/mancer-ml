(* Spell and ability visuals: stage helpers and the spell/ability tables. *)

open Mancer
open Sp
module R = Raylib
open Fx_core
open Fx_lightning
open Fx_particles
open Fx_flames
open Fx_dedicated
open Fx_scenes

(* ---------------------------------------------------------------- stage helpers *)

let own_foe layout player = (slots_of player layout.slot_center, slots_of (other player) layout.slot_center)

let oppress_foe layout player =
  let foe = other player in
  match layout.scarecrow player with
  | None -> slots_of foe layout.slot_center
  | Some n ->
      List.filter in_slot_range [ n - 1; n; n + 1 ] |> Array.of_list |> Array.map (layout.slot_center foe)

let source_or_life layout (c : command) =
  Option.value (layout.source_of c) ~default:(layout.life c.cmd_player)

let target_spot layout (c : command) =
  match (c.cmd_input, Table.target_side c) with
  | Some n, Some pid -> Some (layout.slot_center pid n)
  | _ -> None

(* Blacksmith wielder spells do not flare on the empty slot picked when the
   spell is cast: they land on the creature the wielder phase summons.  The
   board announces that summon (see blacksmith.ml) and [for_ability] draws the
   overlay on the wielder's own lane, the way [for_spell] used to on the cast.
   The bow is the exception: its arrow is loosed at the creature its run stuns,
   announced with that creature as the target, so a bow with nothing to hit
   draws no shot at all. *)
let blacksmith_bow_recipe layout ~player ~lane ~target =
  match target with
  | None -> None
  | Some (tp, tn) ->
      let wielder = layout.slot_center player lane in
      Some
        (recipe ~sound:"mithrilbow" ~duration:mithril_bow_duration ~blocking:true (fun ~start ->
             spawn_mithril_bow ~from_p:wielder ~to_p:(layout.slot_center tp tn) ~start))

let blacksmith_gauntlet_recipe layout ~player ~lane =
  let wielder = layout.slot_center player lane in
  let foe_pid = other player in
  let foe = slots_of foe_pid layout.slot_center in
  recipe ~sound:"barguliangauntlet" ~duration:gauntlet_duration ~blocking:true (fun ~start ->
      spawn_gauntlet ~wielder ~foe ~foe_pid ~start)

let blacksmith_excalibur_recipe layout ~player ~lane =
  let foe_pid = other player in
  let wielder = layout.slot_center player lane in
  let through =
    if layout.slot_card foe_pid lane = None then layout.life foe_pid
    else layout.slot_center foe_pid lane
  in
  recipe ~sound:"excalibur" ~duration:excalibur_duration ~blocking:true (fun ~start ->
      spawn_excalibur ~wielder ~through ~start)

(* Astral Storm sweeps the foe's whole row; the lash grazes the edge of the
   slots facing away from the caster, so it cuts across the row instead of
   running through the middle of the creatures. *)
let astral_row_edge layout ~from_ foe =
  let centers = slots_of foe layout.slot_center in
  let floors = slots_of foe layout.slot_floor in
  let last = centers.(nb_slots - 1) in
  let half = floors.(nb_slots - 1).y -. last.y in
  let y = if last.y > from_.y then last.y +. half else last.y -. half in
  { x = last.x; y }

(* The Elite Soldiers upgrades only mean something while their soldier stands:
   the effect lands on that one card, never on the whole row. *)
let elite_slot layout player key =
  List.find_map
    (fun n -> match layout.slot_card player n with Some k when k = key -> Some n | _ -> None)
    (layout.occupied player)

let shaman_wolf_slot layout player =
  List.find_opt (fun n -> layout.slot_card player n = Some "shaman.ghost") (layout.occupied player)

(* A pulse of light on the soldier's own card, wherever it stands. *)
let elite_flash ?(hue = Gold) layout player soldier =
  Option.map
    (fun n ->
      recipe ~duration:pulse_flash_duration ~blocking:true (fun ~start ->
          spawn_upgrade_flash ~hue ~at:(layout.slot_center player n) ~start ()))
    (elite_slot layout player soldier)

let look_recipe layout (c : command) look =
  let own, foe0 = own_foe layout c.cmd_player in
  let foe = if c.cmd_card.key = "disciples.wind" then oppress_foe layout c.cmd_player else foe0 in
  let foe =
    if look.Spell_looks.style = Spell_looks.Spikes then slots_of (other c.cmd_player) layout.slot_floor
    else foe
  in
  let own, foe =
    if look.Spell_looks.style = Spell_looks.Stones then
      (slots_of c.cmd_player layout.slot_floor, slots_of (other c.cmd_player) layout.slot_floor)
    else (own, foe)
  in
  let own_life = layout.life c.cmd_player and foe_life = layout.life (other c.cmd_player) in
  let target = target_spot layout c in
  let duration = style_duration look in
  recipe ~duration ~blocking:true (fun ~start ->
      spawn_style look ~own ~foe ~own_life ~foe_life ~target ~start)

(* Seconds after a spell's effect starts that its sound should begin, for spells whose impact comes late. *)
let sound_delay key =
  match key with
  | "NuclearMissile" -> missile_fall
  | "barbarians.dwarvenhammer" -> dwarven_hammer_swing (* the clang lands with the head *)
  | "elitesoldiers.sniper" -> buckshot_flight (* the blast lands with the pellets *)
  | _ -> 0.

(* A Blacksmith wielder spell is cast onto an empty slot: its effect, and so
   its clip, wait for the creature the wielder phase summons.  The cast is
   silent, the sound rides the ability the summon announces (see [for_ability]).
   The bow announces nothing on the summon: its clip rides the shot it looses
   when its wielder's run stuns a creature. *)
let blacksmith_wielder_sounds =
  [
    ("blacksmith.mithrilspear", "mithrilspear");
    ("blacksmith.mithrilbow", "mithrilbow");
    ("blacksmith.mithrilshield", "mithrilshield");
    ("blacksmith.wizardshat", "wizardshat");
    ("blacksmith.cloakanddagger", "cloakanddagger");
    ("blacksmith.excalibur", "excalibur");
    ("blacksmith.barguliangauntlet", "barguliangauntlet");
  ]

let defers_sound key = List.mem_assoc key blacksmith_wielder_sounds

let blacksmith_sound key =
  Option.value (List.assoc_opt key blacksmith_wielder_sounds) ~default:key

let for_spell layout (c : command) =
  let player = c.cmd_player in
  let other = other player in
  let source = source_or_life layout c in
  let target = target_spot layout c in
  let foe_life = layout.life other in
  match c.cmd_card.key with
  | "colors.Discoloration.name" ->
      let own =
        layout.occupied player
        |> List.filter (fun n ->
            match layout.slot_card player n with
            | Some k -> String.starts_with ~prefix:"colors." k
            | None -> false)
        |> List.map (layout.slot_center player)
        |> Array.of_list
      in
      let look =
        {
          Spell_looks.style = Spell_looks.Ring;
          aim = Spell_looks.Own_slots;
          r = 0.9;
          g = 0.9;
          b = 0.95;
          power = 1.;
        }
      in
      let own_life = layout.life player and foe_life = layout.life other in
      Some
        (recipe ~duration:(style_duration look) ~blocking:true (fun ~start ->
             spawn_style look ~own ~foe:[||] ~own_life ~foe_life ~target:None ~start))
  | "fear.strike" ->
      Option.map
        (fun t ->
          let pts = [ source; t; foe_life ] in
          recipe ~duration:(lightning_duration 3) ~blocking:true (fun ~start ->
              spawn_lightning ~style:fear_bolt pts ~start))
        target
  | "fear.spirit" ->
      Some
        (recipe ~duration:(lightning_duration 2) ~blocking:true (fun ~start ->
             spawn_lightning ~darken:0.42 [ source; foe_life ] ~start))
  | "fear.fear" ->
      Option.bind c.cmd_input (fun n ->
          Option.map
            (fun pid ->
              let floor = layout.slot_floor pid n in
              recipe ~duration:1.7 ~blocking:true (fun ~start -> spawn_twister ~floor ~start))
            (Table.target_side c))
  | "fear.invasion" ->
      (* ghosts pour in from the right and sweep left onto every creature the
         opponent owns, and onto the opponent itself *)
      let row = slots_of other layout.slot_center in
      let targets =
        Array.of_list (List.map (layout.slot_center other) (layout.occupied other) @ [ foe_life ])
      in
      Some
        (recipe ~duration:ghost_invasion_duration ~blocking:true (fun ~start ->
             spawn_ghost_invasion ~row ~targets ~start))
  | "wind.BallLightning.name" ->
      Some
        (recipe ~duration:ball_duration ~blocking:true (fun ~start ->
             spawn_ball_lightning ~from_p:source ~to_p:foe_life ~start))
  | "anger.wave" ->
      Some
        (recipe ~duration:1.5 ~blocking:true (fun ~start ->
             spawn_flame_wave (slots_of other layout.slot_floor) ~start))
  | "NuclearMissile" ->
      let bases = slots_of other layout.slot_floor in
      Some (recipe ~duration:1.7 ~blocking:true (fun ~start -> spawn_missiles ~pid:other ~bases ~start))
  | "anger.inferno" ->
      Option.map
        (fun n ->
          let bases = slots_of other layout.slot_floor in
          let others = Array.init (nb_slots - 1) (fun i -> bases.(if i < n then i else i + 1)) in
          recipe ~duration:1.7 ~blocking:true (fun ~start -> spawn_inferno ~target:bases.(n) ~others ~start))
        c.cmd_input
  | "envoys.hellpotion" ->
      (* Blink the healed card, then throw red ray-particles from it to every
         other occupied slot on both sides. *)
      Option.bind c.cmd_input (fun n ->
          Option.map
            (fun pid ->
              let at = layout.slot_center pid n in
              let targets =
                [ player; other ]
                |> List.concat_map (fun side ->
                       layout.occupied side
                       |> List.filter (fun m -> side <> pid || m <> n)
                       |> List.map (layout.slot_center side))
                |> Array.of_list
              in
              recipe ~duration:(hell_potion_duration targets) ~blocking:true (fun ~start ->
                  spawn_hell_potion ~at ~targets ~start))
            (Table.target_side c))
  | "disciples.madden" ->
      let foe_occ = layout.occupied other in
      let foe_row = slots_of other layout.slot_center in
      let own_row = slots_of player layout.slot_center in
      let eye =
        {
          x = Array.fold_left (fun s p -> s +. p.x) 0. foe_row /. float nb_slots;
          y = (foe_row.(0).y +. own_row.(0).y) *. 0.5;
        }
      in
      let nums = if foe_occ = [] then List.init nb_slots Fun.id else foe_occ in
      let foe_ids = List.map (fun n -> (other, n, layout.slot_center other n)) nums in
      let ally_ids = List.map (fun n -> (player, n, layout.slot_center player n)) (layout.occupied player) in
      Some
        (recipe ~duration:madden_duration ~blocking:true (fun ~start ->
             spawn_madden ~foes:foe_ids ~allies:ally_ids ~eye ~start))
  | "joy.care" ->
      let life = layout.life player in
      let spots = match target with Some t -> [ t; life ] | None -> [ life ] in
      Some
        (recipe ~duration:nature_care_duration ~blocking:true (fun ~start -> spawn_nature_care spots ~start))
  | "joy.bond" ->
      let spots = [ layout.life player ] in
      (* Sexual Bond: the same therapy motes, blushed pink *)
      Some (recipe ~duration:pollen_duration ~blocking:true (fun ~start -> spawn_pollen ~pink:true spots ~start))
  | "joy.burst" ->
      (* Solar Burst: a curtain of solar light rolls across the board and every
         slot it touches is left burning *)
      let floors = Array.append (slots_of player layout.slot_floor) (slots_of other layout.slot_floor) in
      Some (recipe ~duration:solar_burst_duration ~blocking:true (fun ~start -> spawn_solar_burst ~floors ~start))
  | "joy.fusion" ->
      (* Fusion: the caster's two strongest creatures pour their joy into one
         strike at the opponent -- an arc of pink, yellow and red from each. *)
      let strongest =
        layout.occupied player
        |> List.filter_map (fun n ->
               match layout.slot_attack player n with
               | Some a -> Some (a, layout.slot_center player n)
               | None -> None)
        |> List.sort (fun (a, _) (b, _) -> compare b a)
        |> List.map snd
      in
      let froms = Array.of_list (List.filteri (fun i _ -> i < 2) strongest) in
      if Array.length froms = 0 then None
      else
        Some
          (recipe ~duration:fusion_duration ~blocking:true (fun ~start ->
               spawn_fusion ~froms ~to_:foe_life ~start))
  | "faerie.fire" ->
      let floors = slots_of other layout.slot_floor in
      Some (recipe ~duration:1.9 ~blocking:true (fun ~start -> spawn_faerie_fire ~floors ~start))
  | "water.shower" ->
      let floors = Array.append (slots_of player layout.slot_floor) (slots_of other layout.slot_floor) in
      Some (recipe ~duration:2.4 ~blocking:true (fun ~start -> spawn_acid_rain floors ~start))
  | "sadness.tears" ->
      let floors = Array.append (slots_of player layout.slot_floor) (slots_of other layout.slot_floor) in
      (* the same acidic downpour, but clean water-blue instead of toxic green *)
      Some (recipe ~duration:2.4 ~blocking:true (fun ~start -> spawn_acid_rain ~blue:true floors ~start))
  | "elementalist.frost" ->
      let mid = match target_spot layout c with Some t -> t | None -> layout.slot_center other 2 in
      Some
        (recipe ~duration:(lightning_duration 3) ~blocking:true (fun ~start ->
             spawn_lightning ~style:frost [ source; mid; foe_life ] ~start))
  | "darkpriest.BlackMass.name" ->
      let origin = match target_spot layout c with Some t -> t | None -> source in
      let corner = layout.slot_center other 0 in
      Some
        (recipe ~duration:1. ~blocking:true (fun ~start ->
             spawn_black_mass ~source:origin ~target:corner ~w:500. ~h:100. ~start))
  | "kinetician.call" ->
      Option.bind c.cmd_input (layout.slot_house player)
      |> Option.map (fun idx ->
          let cards = Array.of_list (layout.house_cards player idx) in
          recipe ~duration:1.5 ~blocking:true (fun ~start -> spawn_heal_haze cards ~start))
  | "elementalist.incineration" ->
      (* only the weakest friendly and the strongest enemy creature burn; ties keep the first slot *)
      let pick pid better =
        List.fold_left
          (fun acc n ->
            match (layout.slot_life pid n, acc) with
            | Some l, None -> Some (n, l)
            | Some l, Some (_, bl) when better l bl -> Some (n, l)
            | _ -> acc)
          None (layout.occupied pid)
        |> Option.map (fun (n, _) -> layout.slot_center pid n)
      in
      let spots pid better = Option.to_list (pick pid better) |> Array.of_list in
      let own = spots player ( < ) and foe = spots other ( > ) in
      let look =
        {
          Spell_looks.style = Spell_looks.Fireburst;
          aim = Spell_looks.All_slots;
          r = 1.;
          g = 0.28;
          b = 0.02;
          power = 1.;
        }
      in
      let own_life = layout.life player and foe_life = layout.life other in
      Some
        (recipe ~duration:(style_duration look) ~blocking:true (fun ~start ->
             spawn_style look ~own ~foe ~own_life ~foe_life ~target:None ~start))
  | "elementalist.avalanche" ->
      let floors = slots_of other layout.slot_floor in
      let rock_look =
        {
          Spell_looks.style = Spell_looks.Stones;
          aim = Spell_looks.Foe_slots;
          r = 0.4;
          g = 0.36;
          b = 0.3;
          power = 1.15;
        }
      in
      let base = look_recipe layout c rock_look in
      Some
        (recipe ~duration:base.duration ~blocking:true (fun ~start ->
             let rocks = base.make ~start in
             mk ~start ~duration:base.duration (fun ~age ->
                 rocks.draw ~age;
                 let fade = Float.min 1. ((base.duration -. age) /. 0.2) in
                 if fade > 0.02 then snow_fall ~floors ~age ~fade)))
  | "sower.tangling" ->
      Option.map
        (fun n ->
          let from_ = layout.slot_center other n and to_ = layout.slot_center player n in
          recipe ~duration:1.0 ~blocking:true (fun ~start -> spawn_tangling ~from_ ~to_ ~start))
        c.cmd_input
  | "vampires.ties" ->
      Option.map
        (fun n ->
          let targets =
            List.filter (fun i -> in_slot_range i && List.mem i (layout.occupied player)) [ n - 1; n + 1 ]
            |> List.map (layout.slot_center player)
            |> Array.of_list
          in
          let from_ = layout.slot_center player n in
          recipe ~duration:1.1 ~blocking:true (fun ~start -> spawn_blood_ties ~from_ ~targets ~start))
        c.cmd_input
  | "dreamweaver.aurora" ->
      let occ pid = layout.occupied pid |> List.map (layout.slot_center pid) |> Array.of_list in
      let foe = occ other and own = occ player in
      let bounds = Array.append (slots_of other layout.slot_center) (slots_of player layout.slot_center) in
      Some (recipe ~duration:2.4 ~blocking:true (fun ~start -> spawn_aurora ~bounds ~foe ~own ~start))
  | "powermancer.bargain" ->
      let cards =
        List.concat_map (fun idx -> layout.house_cards player idx) [ 0; 1; 2; 3; 4; 5 ] |> Array.of_list
      in
      Some (recipe ~duration:1.75 ~blocking:true (fun ~start -> spawn_page_fire ~cards ~start))
  | "powermancer.burial" ->
      Option.map
        (fun at -> recipe ~duration:2.0 ~blocking:true (fun ~start -> spawn_burial ~at ~start))
        target
  | "powermancer.equilibrium" ->
      let opp_hi = layout.extreme_house other `Highest in
      let own_lo = layout.extreme_house player `Lowest in
      let opp_house = layout.house other opp_hi in
      let own_house = layout.house player own_lo in
      let opp_life = layout.life other in
      let own_life = layout.life player in
      Some
        (recipe ~duration:1.4 ~blocking:true (fun ~start ->
             spawn_equilibrium ~opp_house ~opp_life ~own_house ~own_life ~start))
  | "anger.apocalypse" ->
      let spots pid = layout.occupied pid |> List.map (layout.slot_center pid) in
      let everything =
        slots_of player layout.slot_center |> Array.to_list |> fun l ->
        l @ Array.to_list (slots_of other layout.slot_center)
      in
      let n = float (List.length everything) in
      let sum f = List.fold_left (fun a (p : spot) -> a +. f p) 0. everything in
      let center = { x = sum (fun p -> p.x) /. n; y = sum (fun p -> p.y) /. n } in
      let targets = Array.of_list (spots player @ spots other @ [ layout.life other ]) in
      Some (recipe ~duration:2.6 ~blocking:true (fun ~start -> spawn_apocalypse ~center ~targets ~start))
  | "shaman.hunger" ->
      (* Hunger has no clicked target.  Find the wolf itself: the generic
         Own_target fallback would otherwise paint the effect on slot five,
         even when the engine buffs a wolf that has moved to another slot. *)
      Option.map
        (fun n ->
          recipe ~duration:hunger_mist_duration ~blocking:true (fun ~start ->
              spawn_hunger_mist ~at:(layout.slot_center player n) ~start))
        (shaman_wolf_slot layout player)
  | "shaman.moon" ->
      (* only the ghost wolf and its two neighbours glow *)
      let wolf = shaman_wolf_slot layout player in
      let own =
        match wolf with
        | None -> slots_of player layout.slot_center
        | Some w ->
            List.filter (fun i -> in_slot_range i && List.mem i (layout.occupied player)) [ w - 1; w; w + 1 ]
            |> List.map (layout.slot_center player)
            |> Array.of_list
      in
      let look =
        {
          Spell_looks.style = Spell_looks.Rays;
          aim = Spell_looks.Own_slots;
          r = 0.75;
          g = 0.8;
          b = 1.;
          power = 1.;
        }
      in
      let own_life = layout.life player and foe_life = layout.life other in
      Some
        (recipe ~duration:(style_duration look) ~blocking:true (fun ~start ->
             spawn_style look ~own ~foe:[||] ~own_life ~foe_life ~target:None ~start))
  | "shaman.fury" ->
      let foe = slots_of other layout.slot_center in
      Some (recipe ~duration:1.2 ~blocking:true (fun ~start -> spawn_claws ~foe ~start))
  | "shadowcaster.wave" ->
      let floors = slots_of other layout.slot_floor in
      Some (recipe ~duration:1.2 ~blocking:true (fun ~start -> spawn_shadow_wave ~floors ~start))
  | "shadowcaster.scythe" ->
      let foe = slots_of other layout.slot_center in
      Some (recipe ~duration:1.15 ~blocking:true (fun ~start -> spawn_scythe ~foe ~foe_life ~start))
  | "junk.poison" ->
      (* every cheap owner creature blooms: poison in its lane and smoke on the
         owner and the occupied opposite neighbours *)
      let blooms =
        layout.occupied player
        |> List.filter (fun n ->
            match layout.slot_cost player n with Some cost -> cost < 6 | None -> false)
        |> List.map (fun n ->
            let own = layout.slot_center player n in
            let facing = layout.slot_center other n in
            let extras =
              if List.mem n (layout.occupied other) then
                List.filter in_slot_range [ n - 1; n; n + 1 ]
                |> List.filter (fun i -> List.mem i (layout.occupied other))
                |> List.map (layout.slot_center other)
              else []
            in
            (own, facing, Array.of_list (own :: extras)))
      in
      Some
        (recipe ~duration:1.2 ~blocking:true (fun ~start ->
             let effects =
               List.map (fun (own, facing, smoke) -> spawn_poison ~own ~facing ~smoke ~start) blooms
             in
             mk ~start ~duration:1.2 (fun ~age ->
                 List.iter (fun (e : t) -> e.draw ~age) effects)))
  | "tinker.scatter" ->
      let bases =
        let nums = match layout.occupied other with [] -> base_slot_list | ns -> ns in
        Array.of_list (List.map (fun n -> (n, layout.slot_floor other n)) nums)
      in
      Some
        (recipe ~duration:1.75 ~blocking:true (fun ~start ->
             spawn_scatterbomb ~pid:other ~src:source ~bases ~start))
  | "rogue.trap" ->
      let houses = Array.init 5 (layout.house other) in
      let center = fst (Fx_core.trap_center_of layout other) in
      Some (recipe ~duration:2.6 ~blocking:true (fun ~start -> spawn_arcane_trap ~houses ~center ~start))
  | "wind.Simoom.name" ->
      Option.map
        (fun t -> recipe ~duration:1.5 ~blocking:true (fun ~start -> spawn_simoom ~target:t ~start))
        target
  | "wind.Whirlwind.name" ->
      (* Whirlwind destroys the chosen creature and the one facing it: one gale joining the two slots. *)
      Option.map
        (fun n ->
          let a = layout.slot_center player n and b = layout.slot_center other n in
          recipe ~duration:1.4 ~blocking:true (fun ~start -> spawn_whirlwind ~a ~b ~start))
        c.cmd_input
  | "seasons.SolarWave.name" ->
      let own = slots_of player layout.slot_center and foe = slots_of other layout.slot_center in
      Some (recipe ~duration:1.8 ~blocking:true (fun ~start -> spawn_solar_wave ~own ~foe ~foe_life ~start))
  | "seasons.EternalSummer.name" ->
      let own = slots_of player layout.slot_center and foe = slots_of other layout.slot_center in
      let hand = source in
      Some (recipe ~duration:2.2 ~blocking:true (fun ~start -> spawn_eternal_summer ~own ~foe ~hand ~start))
  | "kinetician.warp" ->
      Option.map
        (fun t -> recipe ~duration:1.6 ~blocking:true (fun ~start -> spawn_warp_reality ~target:t ~start))
        target
  | "kinetician.barrier" ->
      Option.map
        (fun t -> recipe ~duration:2.0 ~blocking:true (fun ~start -> spawn_force_barrier ~target:t ~start))
        target
  | "conjurer.pain" ->
      Option.map
        (fun t ->
          recipe ~duration:2.0 ~blocking:true (fun ~start -> spawn_pain_of_essence ~target:t ~foe_life ~start))
        target
  | "conjurer.bravery" ->
      let spots = Array.of_list (List.map (layout.slot_center player) (layout.occupied player)) in
      Some (recipe ~duration:1.5 ~blocking:true (fun ~start -> spawn_bravery ~spots ~start))
  | "emotion.revolt" ->
      let from_points =
        layout.occupied other |> List.map (layout.slot_center other) |> Array.of_list
      in
      Some
        (recipe ~duration:1.15 ~blocking:true (fun ~start ->
             spawn_revolt ~from_points ~to_:foe_life ~start))
  | "emotion.loneliness" ->
      let lonely pid =
        layout.occupied pid
        |> List.filter (fun n -> layout.slot_card (Sp.other pid) n = None)
        |> List.map (layout.slot_center pid)
      in
      let spots = Array.of_list (lonely player @ lonely other) in
      Some
        (recipe ~duration:1.7 ~blocking:true (fun ~start -> spawn_loneliness ~spots ~start))
  | "conjurer.nectar" ->
      Option.map
        (fun t ->
          let house =
            match (c.cmd_input, Table.target_side c) with
            | Some n, Some tp -> Option.map (layout.house player) (layout.slot_house tp n)
            | _ -> None
          in
          recipe ~duration:1.8 ~blocking:true (fun ~start -> spawn_lavender_nectar ~target:t ~house ~start))
        target
  | "beastlord.poison" ->
      (* the dart flies from the card to the creature it targets, not to the portrait *)
      Option.map
        (fun t ->
          recipe ~duration:poison_dart_duration ~blocking:true (fun ~start ->
              spawn_poison_dart ~from_:source ~target:t ~start))
        target
  | "trappers.rose" ->
      (* the stems need both ends of the creature: the card they drink from and
         the ground they come up through *)
      Option.bind c.cmd_input (fun n ->
          Option.map
            (fun tp ->
              recipe ~duration:underworld_rose_duration ~blocking:true (fun ~start ->
                  spawn_underworld_rose ~source ~target:(layout.slot_center tp n) ~start))
            (Table.target_side c))
  | "trappers.undergroundpoison" ->
      (* the poison comes up under the creature it kills and runs out along the roots
         to every other creature on that side, bursting through each lane's ground *)
      Option.bind c.cmd_input (fun n ->
          Option.map
            (fun pid ->
              let foes =
                List.filter (fun m -> m <> n) (layout.occupied pid)
                |> List.map (fun m -> (layout.slot_floor pid m, layout.slot_center pid m))
                |> Array.of_list
              in
              recipe ~duration:underground_poison_duration ~blocking:true (fun ~start ->
                  spawn_underground_poison ~target:(layout.slot_center pid n) ~floor:(layout.slot_floor pid n)
                    ~foes ~start))
            (Table.target_side c))
  | "trappers.roots" ->
      (* the creatures on that side are bound, and green smoke puffs up from each one's floor *)
      let floors = Array.of_list (List.map (layout.slot_floor other) (layout.occupied other)) in
      if floors = [||] then None
      else Some (recipe ~duration:roots_smoke_duration ~blocking:true (fun ~start -> spawn_roots_smoke ~floors ~start))
  | "wind.EnergeticVortex.name" ->
      let foe_air = layout.house other 2 and own_air = layout.house player 2 in
      let life = layout.life player in
      Some
        (recipe ~duration:2.2 ~blocking:true (fun ~start ->
             spawn_energetic_vortex ~foe_air ~own_air ~life ~start))
  | "wind.EternalStorm.name" ->
      let slots = Array.append (slots_of player layout.slot_center) (slots_of other layout.slot_center) in
      Some (recipe ~duration:1.3 ~blocking:true (fun ~start -> spawn_eternal_storm ~slots ~start))
  | "battlemage.warcry" ->
      let foe = slots_of other layout.slot_center in
      Some
        (recipe ~duration:1.25 ~blocking:true (fun ~start ->
             spawn_warcry ~source ~foe ~foe_life ~foe_pid:other ~start))
  | "elementalist.freeze" ->
      (* Deep Freeze touches the players, not the slots: icicles fall on both portraits. *)
      let look =
        {
          Spell_looks.style = Spell_looks.Ice;
          aim = Spell_looks.Own_life;
          r = 0.7;
          g = 0.9;
          b = 1.;
          power = 1.;
        }
      in
      let duration = style_duration look in
      let lives = [| layout.life player; layout.life other |] in
      Some
        (recipe ~duration ~blocking:true (fun ~start ->
             mk ~start ~duration (fun ~age ->
                 let fade = Float.min 1. ((duration -. age) /. 0.22) in
                 if fade > 0.02 then
                   Array.iter
                     (fun own_life ->
                       draw_style look ~own:[||] ~foe:[||] ~own_life ~foe_life:own_life ~target:None ~age fade)
                     lives)))
  | "warp.quake" ->
      let centers = slots_of other layout.slot_center in
      let floors = slots_of other layout.slot_floor in
      Some
        (recipe ~duration:1.9 ~blocking:true (fun ~start ->
             spawn_quake ~centers ~floors ~foe_pid:other ~start))
  | "limbo.nether" ->
      let row_mid pid =
        let r = slots_of pid layout.slot_center in
        let m = r.(Array.length r / 2) in
        { x = m.x; y = m.y }
      in
      let mine = row_mid player and theirs = row_mid other in
      (* the sphere hangs between the two rows *)
      let hub = { x = (mine.x +. theirs.x) /. 2.; y = (mine.y +. theirs.y) /. 2. } in
      let own_centers = Array.of_list (List.map (layout.slot_center player) (layout.occupied player)) in
      let foe_targets = Array.of_list (List.map (layout.slot_center other) (layout.occupied other)) in
      (* every creature the caster owns is given up, and each is worth 3 damage *)
      let souls = Array.length own_centers in
      Some
        (recipe ~duration:1.8 ~blocking:true (fun ~start ->
             spawn_nether_grasp ~own_centers ~foe_targets ~hub ~souls ~foe_pid:other ~start))
  | "limbo.redemption" ->
      let spot = match target with Some p -> p | None -> layout.slot_center player 0 in
      Some (recipe ~duration:1.6 ~blocking:true (fun ~start -> spawn_redemption ~target:spot ~start))
  | "paganist.offering" ->
      (* whatever the caster can give up is what feeds the stream; a bare board
         falls back to the caster itself, which is the only thing left to pay *)
      let own =
        let occ = layout.occupied player |> List.map (layout.slot_center player) |> Array.of_list in
        if Array.length occ = 0 then [| layout.life player |] else occ
      in
      Some
        (recipe ~duration:final_offering_duration ~blocking:true (fun ~start ->
             spawn_final_offering ~own ~foe_life ~start))
  | "paganist.contract" ->
      Option.map
        (fun t ->
          recipe ~duration:unholy_contract_duration ~blocking:true (fun ~start ->
              spawn_unholy_contract ~at:t ~foe_life ~start))
        target
  | "paganist.terrorize" ->
      (match (c.cmd_input, Table.target_side c) with
      | Some n, Some tp ->
          Some
            (recipe ~duration:terrorize_duration ~blocking:true (fun ~start ->
                 spawn_terrorize ~at:(layout.slot_center tp n) ~pid:tp ~num:n ~start))
      | _ -> None)
  | "paganist.obliterate" ->
      let foe = slots_of other layout.slot_center in
      Some
        (recipe ~duration:obliterate_duration ~blocking:true (fun ~start ->
             spawn_obliterate ~foe ~occupied:(layout.occupied other) ~foe_pid:other ~start))
  | "paganist.blood" ->
      (* the cut is all the spell shows; the flood follows as its own ability, and only if the caster survives *)
      Some
        (recipe ~duration:blood_cut_duration ~blocking:true (fun ~start ->
             spawn_blood_cut ~own_life:(layout.life player) ~start))
  | "reaper.furious" ->
      (* The layout reads [last_frame] on [Ev_spell_played], before [furious]
         clears [Reaper_data].  One flight is made for each of those souls. *)
      let souls = layout.soul_count player in
      Some
        (recipe ~duration:(furious_souls_duration souls) ~blocking:true (fun ~start ->
             spawn_furious_souls ~from_:(layout.life player) ~to_:foe_life ~souls ~start))
  | "reaper.damnation" ->
      (* a yellow rune is burned onto the creature the spell wounds; unlike the
         Snowblood blade marks it does not sweep, the sign just appears there *)
      (match (c.cmd_input, Table.target_side c) with
      | Some n, Some tp ->
          Some
            (recipe ~duration:damnation_sigil_duration ~blocking:true (fun ~start ->
                 spawn_damnation_sigil ~at:(layout.slot_center tp n) ~pid:tp ~num:n ~start))
      | _ -> None)
  | "blacksmith.mithrilspear" | "blacksmith.mithrilbow" | "blacksmith.mithrilshield"
  | "blacksmith.wizardshat" | "blacksmith.cloakanddagger" | "blacksmith.excalibur"
  | "blacksmith.barguliangauntlet" ->
      (* A wielder spell casts no overlay of its own: the effect waits for the
         creature the wielder phase summons and flares on its slot then (see
         [for_ability]).  Flying Chariot is carried by its Pegasus summon
         slide, so it carries no look here either. *)
      None
  | "barbarians.dwarvenhammer" ->
      (* a spectral hammer is forged in the air above the chosen creature and
         driven straight down onto it like a smith's blow, and the creature
         itself trembles under it *)
      Option.bind c.cmd_input (fun n ->
          Option.map
            (fun tp ->
              recipe ~duration:dwarven_hammer_duration ~blocking:true (fun ~start ->
                  spawn_dwarven_hammer ~target:(layout.slot_center tp n) ~pid:tp ~num:n ~start))
            (Table.target_side c))
  | "zen.focus" ->
      (* Focus casts no overlay of its own: the lens that closes over each
         creature it reads, and the arc of that creature's mana, are the whole
         effect, and they are announced when the spell resolves (see
         [for_ability]). *)
      None
  | "technomage.fortification" ->
      (* every elemental creature is turned to stone where it stands, the stone
         breaks apart, and the tower of its own element is left behind *)
      let slots =
        List.filter_map
          (fun n ->
            match layout.slot_house player n with
            | Some h when h < special_house_index -> Some (n, h, layout.slot_center player n)
            | _ -> None)
          base_slot_list
      in
      if slots = [] then None
      else
        Some
          (recipe ~duration:fortification_duration ~blocking:true (fun ~start ->
               spawn_fortification ~pid:player ~slots ~start))
  | "elitesoldiers.bolster" -> elite_flash layout player "elitesoldiers.clubman"
  | "elitesoldiers.ironsling" -> elite_flash layout player "elitesoldiers.slinger"
  | "elitesoldiers.chainmail" -> elite_flash ~hue:Steel layout player "elitesoldiers.swordmaster"
  | "elitesoldiers.warbackpack" -> elite_flash layout player "elitesoldiers.commando"
  | "elitesoldiers.wideshield" ->
      (* the shield settles on the Spearman in green, and the healing rises as
         motes on the neighbours it mends *)
      Option.map
        (fun n ->
          let at = layout.slot_center player n in
          let neighbours =
            layout.occupied player
            |> List.filter (fun m -> abs (m - n) = 1)
            |> List.map (layout.slot_center player)
          in
          recipe ~duration:wide_shield_duration ~blocking:true (fun ~start ->
              spawn_wide_shield ~at ~neighbours ~start))
        (elite_slot layout player "elitesoldiers.spearman")
  | "elitesoldiers.ballistic" ->
      (* the crossbowman is loaded where it stands, then slides to its lane *)
      elite_flash layout player "elitesoldiers.crossbowman"
  | "elitesoldiers.sniper" -> (
      (* a flash on the Shotgunner, then a spread of pellets at the creature it
         wounds: the 13 damage is the shot itself, not a beam across the board *)
      match (elite_slot layout player "elitesoldiers.shotgunner", target, c.cmd_input) with
      | Some n, Some to_, Some tn ->
          let at = layout.slot_center player n in
          let foe = Option.value (Table.target_side c) ~default:other in
          Some
            (recipe ~duration:buckshot_duration ~blocking:true (fun ~start ->
                 add_shake foe tn ~start:(start +. buckshot_flight) ~duration:0.24 ~strength:0.6;
                 spawn_sniper_shot ~at ~to_ ~start))
      | _ -> None)
  | "chronomaster.groundhog" ->
      (* the board is wound back a turn: a transparent clock over the middle of
         the board runs counter-clockwise, giving the last hour back *)
      let center = fst (trap_center_of layout player) in
      Some
        (recipe ~duration:groundhog_clock_duration ~blocking:true (fun ~start ->
             spawn_groundhog_clock ~center ~start))
  | _ -> Option.map (look_recipe layout c) (Spell_looks.get c.cmd_card.key)

(* Contextual mana: arcs from a creature to the house labels it moved. *)
let mana_arcs ~from_ ~links =
  recipe ~duration:mana_arc_duration ~blocking:false (fun ~start -> spawn_mana_arcs ~from_ ~links ~start)

let for_ability layout ~kind ~player ~num ~target =
  match kind with
  | "envoys.acolyte" ->
      (* Acolyte has only two endpoints.  Collapsing Messenger's source and
         middle spots onto Acolyte leaves one green healing link. *)
      Option.map
        (fun (tp, tn) ->
          let acolyte = layout.slot_center player num in
          recipe ~duration:messenger_link_duration ~blocking:true (fun ~start ->
              spawn_messenger_link ~green:true ~red:false ~source:acolyte ~messenger:acolyte
                ~target:(layout.slot_center tp tn) ~start))
        target
  | kind when String.starts_with ~prefix:"envoys.messenger." kind ->
      (* The suffix is the creature at the other end of the link; [num] is
         Messenger.  Attacks lend a friendly creature's attack in white;
         reflections come from the opposite creature and burn red.  Both block
         so a lethal target remains visible until its link has played. *)
      let red = String.starts_with ~prefix:"envoys.messenger.reflect." kind in
      let source =
        match List.rev (String.split_on_char '.' kind) with
        | n :: _ -> int_of_string_opt n
        | [] -> None
      in
      Option.bind source (fun source_num ->
          Option.map
            (fun (tp, tn) ->
              let messenger = layout.slot_center player num in
              let source_player = if red then other player else player in
              recipe ~duration:messenger_link_duration ~blocking:true (fun ~start ->
                  spawn_messenger_link ~green:false ~red
                    ~source:(layout.slot_center source_player source_num) ~messenger
                    ~target:(layout.slot_center tp tn) ~start))
            target)
  | "paganist.flood" ->
      (* only creatures take the flood, so only creatures get splashed *)
      let foe = other player in
      let foes = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      Some
        (recipe ~duration:blood_flood_duration ~blocking:true (fun ~start ->
             spawn_blood_flood ~own_life:(layout.life player) ~foe:foes ~foe_life:(layout.life foe) ~start))
  | "zen.spark" ->
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:(lightning_duration 2) ~blocking:true (fun ~start ->
              spawn_lightning ~style:spark [ layout.slot_center player num; layout.slot_center tp tn ] ~start))
        target
  | kind when String.starts_with ~prefix:"zen.heal" kind ->
      (* Inertia hands its life to the creature it heals: a dim green line, a
         small pulse on the stone, and one mote per life on the healed card *)
      let amount =
        match List.rev (String.split_on_char '.' kind) with
        | n :: _ -> Option.value (int_of_string_opt n) ~default:1
        | [] -> 1
      in
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:inertia_heal_duration ~blocking:false (fun ~start ->
              spawn_inertia_heal ~pulse:true ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~amount ~start))
        target
  | kind when String.starts_with ~prefix:"zen.inertia.life" kind ->
      (* Inertia also pours its life into its owner: the same green line, and
         one mote per life on the owner's life column.  It waits until the
         creature's line has faded, so the two tethers are not on screen at
         once. *)
      let amount =
        match List.rev (String.split_on_char '.' kind) with
        | n :: _ -> Option.value (int_of_string_opt n) ~default:1
        | [] -> 1
      in
      Some
        (recipe ~duration:inertia_heal_duration ~blocking:false (fun ~start ->
             spawn_inertia_heal ~pulse:false ~from_:(layout.slot_center player num)
               ~to_:(layout.life player) ~amount
               ~start:(start +. inertia_heal_duration)))
  | "zen.redlight" ->
      (* Redlight throws its light at the opponent's strongest creature: red
         motes ride an arc from the stone onto the card they hit.  It blocks,
         so the wound is shown when the motes land, not when they leave. *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:life_flow_duration ~blocking:true (fun ~start ->
              spawn_life_flow ~red:true ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~start))
        target
  | "zen.focus" ->
      (* the creature Focus reads is boxed in a blinking light-blue outline *)
      Some
        (recipe ~duration:focus_box_duration ~blocking:false (fun ~start ->
             spawn_focus_box ~at:(layout.slot_center player num) ~start))
  | "zen.guard.zap" ->
      (* The Electric Guard answers the creature that hurt its owner with a
         flash of electricity.  It does not block: the bolt is over before the
         turn moves on. *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:zap_duration ~blocking:false (fun ~start ->
              spawn_zap_arc ~from_:(layout.slot_center player num) ~to_:(layout.slot_center tp tn) ~start))
        target
  | "phosphor_rays" | "phosphor.rays" | "quantumancer.phosphor" ->
      let foe = match target with Some (tp, _) -> tp | None -> other player in
      let hits =
        match layout.occupied foe with
        | [] -> slots_of foe layout.slot_center
        | ns -> Array.of_list (List.map (layout.slot_center foe) ns)
      in
      Some
        (recipe ~duration:0.7 ~blocking:true (fun ~start ->
             spawn_phosphor ~from_:(layout.slot_center player num) ~targets:hits ~start ()))
  | "technomage.daggers" ->
      (* the wall throws a dagger at every foe creature it can see, and its own
         attack straight at the opponent *)
      let foe = other player in
      let hits = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      let targets = Array.append hits [| layout.life foe |] in
      Some
        (recipe ~sound:"shadowscythe" ~duration:dagger_volley_duration ~blocking:true
           (fun ~start ->
             spawn_daggers ~from_:(layout.slot_center player num) ~targets ~start))
  | "technomage.distortion" ->
      (* every foe creature reels from the wall's wound: the phosphor shape,
         thrown in silver and purple *)
      let foe = other player in
      let hits = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      Some
        (recipe ~sound:"warpreality" ~duration:0.7 ~blocking:true (fun ~start ->
             spawn_phosphor ~palette:phosphor_silver ~from_:(layout.slot_center player num)
               ~targets:hits ~start ()))
  | "technomage.battery" ->
      (* the battery launches one rocket at the attacker it caught *)
      Option.map
        (fun (tp, tn) ->
          recipe ~sound:"scatterbomb" ~duration:rocket_duration ~blocking:true (fun ~start ->
              add_shake tp tn ~start:(start +. rocket_flight) ~duration:0.35 ~strength:0.8;
              spawn_rocket ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~start))
        target
  | "technomage.flame" ->
      (* the flame tower spits a bolt of fire at the weakest foe it can see *)
      Option.map
        (fun (tp, tn) ->
          recipe ~sound:"flamewave" ~duration:fire_shot_duration ~blocking:true (fun ~start ->
              add_shake tp tn ~start:(start +. fire_shot_flight) ~duration:0.22 ~strength:0.55;
              spawn_fire_shot ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~start))
        target
  | "emotion.coward" ->
      Some
        (recipe ~duration:0.58 ~blocking:true (fun ~start ->
             spawn_coward ~at:(layout.slot_center player num) ~pid:player ~num ~start))
  | "emotion.love" ->
      Some
        (recipe ~duration:0.62 ~blocking:false (fun ~start ->
             spawn_love_flash ~at:(layout.slot_center player num) ~start))
  | "emotion.hope" ->
      let allies =
        layout.occupied player
        |> List.filter (( <> ) num)
        |> List.map (layout.slot_center player)
        |> Array.of_list
      in
      let foes =
        layout.occupied (other player) |> List.map (layout.slot_center (other player)) |> Array.of_list
      in
      Some
        (recipe ~duration:1.55 ~blocking:false (fun ~start ->
             spawn_hope ~from_:(layout.slot_center player num) ~allies ~foes ~start))
  | "dark_flock_bats" | "vampires.flock" ->
      Option.map
        (fun (_, dest) ->
          recipe ~duration:1.02 ~blocking:false (fun ~start ->
              spawn_bats ~from_:(layout.slot_center player num) ~to_:(layout.slot_center player dest) ~start))
        target
  | "soul_taken" | "soul.taken" | "reaper.soul" ->
      let dead_p, slot = match target with Some t -> t | None -> (other player, num) in
      Some
        (recipe ~duration:0.95 ~blocking:false (fun ~start ->
             spawn_harvest ~from_:(layout.slot_center dead_p slot) ~to_:(layout.life player) ~souls:1 ~start))
  | "disciples.falconer" ->
      (* The Falconer's bird loops through the turn and stoops at every foe
         creature as it crosses the row: exactly who the card hurts. *)
      let foe = other player in
      let foes =
        layout.occupied foe |> List.sort compare |> List.map (layout.slot_center foe) |> Array.of_list
      in
      let row = slots_of foe layout.slot_center in
      let foe_x = Array.fold_left (fun a s -> a +. s.x) 0. row /. float (Array.length row) in
      let foe_y = row.(0).y in
      let left = Array.fold_left (fun a s -> Float.min a s.x) row.(0).x row in
      let right = Array.fold_left (fun a s -> Float.max a s.x) row.(0).x row in
      let foe_span = (right -. left) /. 2. in
      Some
        (recipe ~duration:falcon_duration ~blocking:true (fun ~start ->
             spawn_falcon ~from_:(layout.slot_center player num) ~foe_x ~foe_y ~foe_span ~targets:foes
               ~start))
  | "meteomancer.storm" ->
      (* Astral Storm: the storm card cracks a whip at the foe's portrait, then
         the tip is whipped across the foe's row, whipping every creature *)
      let foe = other player in
      let from_ = layout.slot_center player num in
      let foes = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      Some
        (recipe ~duration:astral_storm_duration ~blocking:true (fun ~start ->
             spawn_astral_storm ~from_ ~targets:foes ~foe_life:(layout.life foe)
               ~row_edge:(astral_row_edge layout ~from_ foe) ~start))
  | kind when String.starts_with ~prefix:"meteomancer.prism." kind ->
      (* Prism Mage: a ray from the foe's Called Element label is refracted by
         the mage onto every foe creature *)
      let called =
        match String.split_on_char '.' kind with
        | [ _; _; n ] -> Option.value (int_of_string_opt n) ~default:0
        | _ -> 0
      in
      let foe = other player in
      let targets = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      Some
        (recipe ~duration:prism_duration ~blocking:true (fun ~start ->
             spawn_prism ~from_:(layout.house foe called) ~at:(layout.slot_center player num)
               ~targets ~called ~start))
  | "meteomancer.grenadier" ->
      (* Astral Grenadier: a single astral grenade is lobbed at the creature
         the foe just summoned *)
      Option.map
        (fun (tp, tn) ->
          recipe ~sound:"scatterbomb" ~duration:grenade_duration ~blocking:true (fun ~start ->
              spawn_grenade ~src:(layout.slot_center player num) ~target:(layout.slot_center tp tn)
                ~pid:tp ~num:tn ~start))
        target
  | kind when String.starts_with ~prefix:"chaospriest.cannon.bomb" kind ->
      (* Unstable Cannon: a salvo of bombs flies from the cannon onto the foe
         creatures it went for; the kind names their slots *)
      let foe = other player in
      let targets =
        kind |> String.split_on_char '.' |> List.tl |> List.filter_map int_of_string_opt
      in
      Some
        (recipe ~sound:"scatterbomb"
           ~duration:(cannon_bomb_span (List.length targets))
           ~blocking:true
           (fun ~start ->
             spawn_cannon_bombs ~src:(layout.slot_center player num)
               ~targets:(List.map (fun n -> (foe, n, layout.slot_center foe n)) targets)
               ~start))
  | "chaospriest.shockwave" ->
      (* the dice spared one lane; the wave rolls out of it over the stunned
         slots on either side *)

      let foe = other player in
      let spared = match target with Some (_, n) -> n | None -> num in
      let slots = slots_of foe layout.slot_center in
      Some
        (recipe ~duration:shockwave_duration ~blocking:true (fun ~start ->
             spawn_shockwave ~slots ~spared ~foe_pid:foe ~start))
  | "chaospriest.distort" ->
      (* the Distorter bends the foe's card to a random slot: white rings peel
         off the Distorter and a crest runs to the slot the dice chose *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:distort_wave_duration ~blocking:false (fun ~start ->
              spawn_distort_wave ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~start))
        target
  | "chaospriest.unstablehealing" ->
      (* the dice healed one of the caster's own creatures: the healing falls on
         that creature alone, the way Nature's Care falls on its target *)
      Option.map
        (fun (tp, tn) ->
          recipe ~sound:"naturescare" ~duration:nature_care_duration ~blocking:true (fun ~start ->
              spawn_nature_care [ layout.slot_center tp tn ] ~start))
        target
  | "snowblood.hunter" ->
      (* a short blade strike on the creature the bounty hunter faces *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:hunter_strike_duration ~blocking:true (fun ~start ->
              spawn_blade_strike ~at:(layout.slot_center tp tn) ~pid:tp ~num:tn ~start))
        target
  | kind when String.starts_with ~prefix:"snowblood.guide" kind ->
      (* the War guide's summon blast: one vertical slash on every enemy creature
         the blast reaches, all cutting at once (the kind names their slots) *)
      let foe = other player in
      let nums = kind |> String.split_on_char '.' |> List.filter_map int_of_string_opt in
      let ats = List.map (layout.slot_center foe) nums in
      Some
        (recipe ~duration:hunter_strike_duration ~blocking:true (fun ~start ->
             spawn_vertical_slashes ~ats ~pid:foe ~nums ~start))
  | kind when String.starts_with ~prefix:"snowblood.kojiro" kind ->
      (* a blade mark on the creature facing Kojiro; if neighbours stand in a
         run with it, the cut races through them too.  The slots are named in
         the event so a summon still sliding in does not hide the cut. *)
      let foe, origin =
        match target with Some (tp, tn) -> (tp, tn) | None -> (other player, num)
      in
      let nums =
        match String.split_on_char '.' kind with
        | "snowblood" :: "kojiro" :: rest -> List.filter_map int_of_string_opt rest
        | _ -> []
      in
      let nums = if nums = [] then [ origin ] else nums in
      (match nums with
      | [ n ] ->
          Some
            (recipe ~duration:hunter_strike_duration ~blocking:true (fun ~start ->
                 spawn_blade_strike ~at:(layout.slot_center foe n) ~pid:foe ~num:n ~start))
      | ns ->
          let slots = Array.of_list (List.map (layout.slot_center foe) ns) in
          Some
            (recipe ~duration:kojiro_slash_duration ~blocking:true (fun ~start ->
                 spawn_kojiro_slash ~origin:(layout.slot_center foe origin) ~slots
                   ~nums:(Array.of_list ns) ~foe_pid:foe ~start)))
  | "plaguebringer.injector" ->
      (* the plague cloud chips every foe creature: one drop of poison for each *)
      let foe = other player in
      let targets = layout.occupied foe |> List.map (layout.slot_center foe) |> Array.of_list in
      if Array.length targets = 0 then None
      else
        Some
          (recipe ~duration:injector_duration ~blocking:true (fun ~start ->
               spawn_injector_drops ~from_:(layout.slot_center player num) ~targets ~start))
  | "plaguebringer.consume" ->
      (* a spell consumer has no card on the board: the pain runs from the
         caster's portrait to the creature it drained *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:disease_drain_duration ~blocking:true (fun ~start ->
              spawn_disease_drain ~from_:(layout.life player)
                ~targets:[| layout.slot_center tp tn |] ~start))
        target
  | kind when String.starts_with ~prefix:"plaguebringer.drain" kind ->
      (* a creature consumer ties its own card to every victim named in the kind *)
      let foe = other player in
      let nums = kind |> String.split_on_char '.' |> List.filter_map int_of_string_opt in
      let targets = Array.of_list (List.map (layout.slot_center foe) nums) in
      if Array.length targets = 0 then None
      else
        Some
          (recipe ~duration:disease_drain_duration ~blocking:true (fun ~start ->
               spawn_disease_drain ~from_:(layout.slot_center player num) ~targets ~start))
  | "plaguebringer.soulleech" ->
      (* Soul Leech drinks the dying creature's soul and casts it at the foe's
         portrait, the player the counters wound *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:0.95 ~blocking:true (fun ~start ->
              spawn_harvest ~from_:(layout.slot_center tp tn) ~to_:(layout.life tp) ~souls:1 ~start))
        target
  | "elitesoldiers.volley" ->
      (* the Shotgunner's opening volley: a spread of pellets on every foe
         creature it wounds *)
      let foe = other player in
      let nums = layout.occupied foe in
      if nums = [] then None
      else
        let targets = Array.of_list (List.map (layout.slot_center foe) nums) in
        Some
          (recipe ~sound:"shotgun" ~duration:buckshot_duration ~blocking:true (fun ~start ->
               List.iter
                 (fun n -> add_shake foe n ~start:(start +. buckshot_flight) ~duration:0.22 ~strength:0.5)
                 nums;
               spawn_buckshot ~from_:(layout.slot_center player num) ~targets ~start))
  | "elitesoldiers.sling" ->
      (* the Slinger's unopposed stone: a rock arcs from the soldier to the
         creature with the most life *)
      Option.map
        (fun (tp, tn) ->
          recipe ~duration:sling_stone_duration ~blocking:false (fun ~start ->
              spawn_sling_stone ~from_:(layout.slot_center player num)
                ~to_:(layout.slot_center tp tn) ~start))
        target
  | "blacksmith.mithrilspear" | "blacksmith.mithrilshield"
  | "blacksmith.wizardshat" | "blacksmith.cloakanddagger" -> (
      (* A wielder spell's cast overlay is deferred to here: it lands on the
         creature the wielder phase summoned, on that creature's own slot. *)
      match Spell_looks.get kind with
      | None -> None
      | Some look ->
          let own = slots_of player layout.slot_center in
          let foe = slots_of (other player) layout.slot_center in
          let at = layout.slot_center player num in
          Some
            (recipe ~sound:(blacksmith_sound kind) ~duration:(style_duration look) ~blocking:true
               (fun ~start ->
                 spawn_style look ~own ~foe ~own_life:(layout.life player)
                   ~foe_life:(layout.life (other player)) ~target:(Some at) ~start)))
  | "blacksmith.mithrilbow" -> blacksmith_bow_recipe layout ~player ~lane:num ~target
  | "blacksmith.barguliangauntlet" ->
      Some (blacksmith_gauntlet_recipe layout ~player ~lane:num)
  | "blacksmith.excalibur" ->
      Some (blacksmith_excalibur_recipe layout ~player ~lane:num)
  | _ -> None

let demo_names =
  [
    "stones";
    "sprout";
    "eyes";
    "rise";
    "strike";
    "swirl";
    "ice";
    "shadow";
    "rays";
    "drops";
    "fireburst";
    "ring";
    "spikes";
    "lightning";
    "ball";
    "flames";
    "inferno";
    "missile";
    "heal";
    "hunger";
    "faerie";
    "rain";
    "madden";
    "shockwave";
    "warcry";
    "bats";
    "harvest";
    "furious";
    "phosphor";
    "victory";
    "blackmass";
    "poison";
    "flux";
    "nether";
    "blood";
    "redemption";
    "frost";
    "drain";
    "firewall";
    "equilibrium";
    "revolt";
    "loneliness";
    "hope";
    "coward";
    "love";
    "offering";
    "contract";
    "terrorize";
    "obliterate";
    "riverofblood";
    "bow";
    "excalibur";
    "gauntlet";
    "hammer";
    "rose";
    "poison_dart";
    "underground";
    "fusion";
    "ghosts";
    "healflow";
    "prism";
    "grenade";
    "astralstorm";
    "quake";
    "falcon";
    "cannonbomb";
    "naturecare";
    "distort";
    "kojiro";
    "hunter";
    "fortify";
    "sling";
    "damnation";
    "groundhog";
  ]

let spawn_demo layout name =
  let now = R.get_time () in
  let own = slots_of owner layout.slot_center in
  let foe = slots_of opponent layout.slot_center in
  let own_life = layout.life owner and foe_life = layout.life opponent in
  let target = Some foe.(2) in
  let look style aim r g b power = { Spell_looks.style; aim; r; g; b; power } in
  let go e = spawn e in
  match name with
  | "stones" ->
      go
        (spawn_style
           (look Spell_looks.Stones Spell_looks.All_slots 0.4 0.36 0.3 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "sprout" ->
      go
        (spawn_style
           (look Spell_looks.Sprout Spell_looks.Own_life 0.2 0.75 0.2 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "eyes" ->
      go
        (spawn_style
           (look Spell_looks.Eyes Spell_looks.Own_life 1. 0.55 0.05 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "rise" ->
      go
        (spawn_style
           (look Spell_looks.Rise Spell_looks.Own_life 0.35 0.7 1. 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "strike" ->
      go
        (spawn_style
           (look Spell_looks.Strike Spell_looks.Foe_slots 0.7 0.15 0.9 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "swirl" ->
      go
        (spawn_style
           (look Spell_looks.Swirl Spell_looks.Foe_slots 0.75 0.9 1. 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "ice" ->
      go
        (spawn_style
           (look Spell_looks.Ice Spell_looks.All_slots 0.7 0.9 1. 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "shadow" ->
      go
        (spawn_style
           (look Spell_looks.Shadow Spell_looks.Target 0.45 0.1 0.7 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "rays" ->
      go
        (spawn_style
           (look Spell_looks.Rays Spell_looks.All_slots 0.55 0.95 0.7 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "drops" ->
      go
        (spawn_style
           (look Spell_looks.Drops Spell_looks.Target 0.6 0.75 0.2 1.3)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "fireburst" ->
      go
        (spawn_style
           (look Spell_looks.Fireburst Spell_looks.All_slots 1. 0.4 0.05 1.35)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "ring" ->
      go
        (spawn_style
           (look Spell_looks.Ring Spell_looks.Target 0.4 0.75 1. 1.)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "spikes" ->
      let foe = slots_of opponent layout.slot_floor in
      go
        (spawn_style
           (look Spell_looks.Spikes Spell_looks.Foe_slots 0.92 0.08 0.1 1.2)
           ~own ~foe ~own_life ~foe_life ~target ~start:now)
  | "lightning" -> go (spawn_lightning [ own_life; foe.(2); foe_life ] ~start:now)
  | "ball" -> go (spawn_lightning ~style:ball [ own_life; foe_life ] ~start:now)
  | "flames" -> go (spawn_flame_wave (slots_of opponent layout.slot_floor) ~start:now)
  | "inferno" ->
      let bases = slots_of opponent layout.slot_floor in
      go
        (spawn_inferno ~target:bases.(2)
           ~others:(Array.append (Array.sub bases 0 2) (Array.sub bases 3 3))
           ~start:now)
  | "missile" -> go (spawn_missiles ~pid:opponent ~bases:(slots_of opponent layout.slot_floor) ~start:now)
  | "heal" -> go (spawn_heal_motes [ own.(2); own_life ] ~start:now)
  | "hunger" -> go (spawn_hunger_mist ~at:own.(1) ~start:now)
  | "faerie" -> go (spawn_row_particles faerie_fire foe ~start:now)
  | "rain" -> go (spawn_acid_rain (Array.append own foe) ~start:now)
  | "madden" ->
      go
        (spawn_madden
           ~foes:(List.init nb_slots (fun n -> (opponent, n, foe.(n))))
           ~allies:(List.init nb_slots (fun n -> (owner, n, own.(n))))
           ~eye:{ x = (foe.(2).x +. foe.(3).x) *. 0.5; y = (own.(0).y +. foe.(0).y) *. 0.5 }
           ~start:now)
  | "shockwave" ->
      go (spawn_shockwave ~slots:foe ~spared:2 ~foe_pid:opponent ~start:now)
  | "warcry" -> go (spawn_warcry ~source:own_life ~foe ~foe_life ~foe_pid:opponent ~start:now)
  | "bats" -> go (spawn_bats ~from_:own.(1) ~to_:own.(4) ~start:now)
  | "harvest" -> go (spawn_harvest ~from_:foe.(2) ~to_:own_life ~souls:3 ~start:now)
  | "furious" -> go (spawn_furious_souls ~from_:own_life ~to_:foe_life ~souls:8 ~start:now)
  | "phosphor" -> go (spawn_phosphor ~from_:own.(3) ~targets:foe ~start:now ())
  | "victory" -> victory layout ~winner:(Some owner) ~you:true ~start:now
  | "blackmass" -> go (spawn_black_mass ~source:own.(2) ~target:foe.(0) ~w:500. ~h:100. ~start:now)
  | "poison" -> go (spawn_poison ~own:own.(2) ~facing:foe.(2) ~smoke:[| own.(2); foe.(2) |] ~start:now)
  | "flux" -> go (spawn_green_flux ~from_:(layout.house owner 3) ~to_:own_life ~start:now)
  | "nether" -> go (spawn_particles nether_grasp ~x:own.(0).x ~y:own.(0).y ~start:now)
  | "blood" -> go (spawn_particles blood_burst ~x:foe.(2).x ~y:foe.(2).y ~start:now)
  | "redemption" -> go (spawn_particles redemption ~x:own.(2).x ~y:own.(2).y ~start:now)
  | "frost" -> go (spawn_lightning ~style:frost [ own_life; foe.(2); foe_life ] ~start:now)
  | "drain" -> go (spawn_lightning ~style:drain [ layout.house opponent 0; foe_life ] ~start:now)
  | "firewall" -> go (spawn_row_particles fire_wall foe ~start:now)
  | "equilibrium" ->
      let opp_hi = layout.extreme_house opponent `Highest in
      let own_lo = layout.extreme_house owner `Lowest in
      go
        (spawn_equilibrium ~opp_house:(layout.house opponent opp_hi) ~opp_life:foe_life
           ~own_house:(layout.house owner own_lo) ~own_life ~start:now)
  | "revolt" -> go (spawn_revolt ~from_points:foe ~to_:foe_life ~start:now)
  | "loneliness" ->
      go (spawn_loneliness ~spots:[| own.(0); own.(2); foe.(1); foe.(4) |] ~start:now)
  | "hope" ->
      go
        (spawn_hope ~from_:own.(2)
           ~allies:[| own.(0); own.(1); own.(3); own.(4); own.(5) |]
           ~foes:foe ~start:now)
  | "coward" -> go (spawn_coward ~at:own.(2) ~pid:owner ~num:2 ~start:now)
  | "love" -> go (spawn_love_flash ~at:own.(2) ~start:now)
  | "offering" ->
      go (spawn_final_offering ~own:[| own.(1); own.(2); own.(3) |] ~foe_life ~start:now)
  | "contract" -> go (spawn_unholy_contract ~at:foe.(2) ~foe_life ~start:now)
  | "terrorize" -> go (spawn_terrorize ~at:foe.(2) ~pid:opponent ~num:2 ~start:now)
  | "obliterate" ->
      go (spawn_obliterate ~foe ~occupied:base_slot_list ~foe_pid:opponent ~start:now)
  | "riverofblood" ->
      go (spawn_blood_cut ~own_life ~start:now);
      go (spawn_blood_flood ~own_life ~foe:[| foe.(1); foe.(2); foe.(3) |] ~foe_life ~start:(now +. blood_cut_duration))
  | "bow" -> go (spawn_mithril_bow ~from_p:own.(2) ~to_p:foe.(2) ~start:now)
  | "excalibur" -> go (spawn_excalibur ~wielder:own.(2) ~through:foe.(2) ~start:now)
  | "gauntlet" -> go (spawn_gauntlet ~wielder:own.(2) ~foe ~foe_pid:opponent ~start:now)
  | "hammer" -> go (spawn_dwarven_hammer ~target:foe.(2) ~pid:opponent ~num:2 ~start:now)
  | "rose" -> go (spawn_underworld_rose ~source:own.(2) ~target:foe.(2) ~start:now)
  | "poison_dart" -> go (spawn_poison_dart ~from_:own.(2) ~target:foe.(2) ~start:now)
  | "underground" ->
      let foes =
        Array.of_list
          (List.map (fun m -> (layout.slot_floor opponent m, layout.slot_center opponent m)) [ 0; 1; 3; 4; 5 ])
      in
      go (spawn_underground_poison ~target:foe.(2) ~floor:(layout.slot_floor opponent 2) ~foes ~start:now)
  | "fusion" ->
      go (spawn_fusion ~froms:[| own.(1); own.(3) |] ~to_:foe_life ~start:now)
  | "ghosts" ->
      let targets =
        Array.of_list
          (List.map (layout.slot_center opponent) (layout.occupied opponent) @ [ foe_life ])
      in
      go (spawn_ghost_invasion ~row:foe ~targets ~start:now)
  | "healflow" ->
      (* Zen's Inertia: a dim green line, a small pulse on the stone, and one
         mote per life on the creature and the owner *)
      go (spawn_inertia_heal ~pulse:true ~from_:own.(1) ~to_:own.(4) ~amount:4 ~start:now);
      go
        (spawn_inertia_heal ~pulse:false ~from_:own.(1) ~to_:own_life ~amount:4
           ~start:(now +. inertia_heal_duration))
  | "prism" ->
      let targets = Array.of_list (List.map (layout.slot_center opponent) (layout.occupied opponent)) in
      go (spawn_prism ~from_:(layout.house opponent 0) ~at:own.(2) ~targets ~called:0 ~start:now)
  | "grenade" -> go (spawn_grenade ~src:own.(2) ~target:foe.(2) ~pid:opponent ~num:2 ~start:now)
  | "astralstorm" ->
      let targets = Array.of_list (List.map (layout.slot_center opponent) (layout.occupied opponent)) in
      let from_ = own.(2) in
      go
        (spawn_astral_storm ~from_ ~targets ~foe_life
           ~row_edge:(astral_row_edge layout ~from_ opponent) ~start:now)
  | "quake" ->
      let centers = slots_of opponent layout.slot_center in
      let floors = slots_of opponent layout.slot_floor in
      go (spawn_quake ~centers ~floors ~foe_pid:opponent ~start:now)
  | "falcon" ->
      (* the Disciples' Falconer: its bird loops over and crosses the foe row *)
      let targets = Array.of_list (List.map (layout.slot_center opponent) (layout.occupied opponent)) in
      let row = slots_of opponent layout.slot_center in
      let foe_x = Array.fold_left (fun a s -> a +. s.x) 0. row /. float (Array.length row) in
      let foe_y = row.(0).y in
      let left = Array.fold_left (fun a s -> Float.min a s.x) row.(0).x row in
      let right = Array.fold_left (fun a s -> Float.max a s.x) row.(0).x row in
      let foe_span = (right -. left) /. 2. in
      go (spawn_falcon ~from_:own.(2) ~foe_x ~foe_y ~foe_span ~targets ~start:now)
  | "cannonbomb" ->
      (* the Unstable Cannon's salvo: two bombs onto the foe row *)
      go
        (spawn_cannon_bombs ~src:own.(2)
           ~targets:[ (opponent, 1, foe.(1)); (opponent, 3, foe.(3)) ]
           ~start:now)
  | "naturecare" ->
      (* the Chaos Priest's Unstable Healing: nature's care on one creature *)
      go (spawn_nature_care [ own.(2) ] ~start:now)
  | "distort" ->
      (* the Chaos Priest's Distorter: white waves from it to the chosen slot *)
      go (spawn_distort_wave ~from_:own.(2) ~to_:foe.(3) ~start:now)
  | "kojiro" ->
      (* Kojiro's turn cut: a blade mark from the opposite slot through the run *)
      go
        (spawn_kojiro_slash ~origin:foe.(2)
           ~slots:[| foe.(1); foe.(2); foe.(3) |]
           ~nums:[| 1; 2; 3 |] ~foe_pid:opponent ~start:now)
  | "hunter" ->
      (* the Bounty hunter's summon strike: a short gash on the opposite creature *)
      go (spawn_blade_strike ~at:foe.(2) ~pid:opponent ~num:2 ~start:now)
  | "sling" ->
      (* the Elite Slinger's unopposed shot: a stone arcs onto the foe creature *)
      go (spawn_sling_stone ~from_:own.(2) ~to_:foe.(3) ~start:now)
  | "damnation" ->
      (* the Soul Reaper's Damnation: a yellow rune burned onto one creature *)
      go (spawn_damnation_sigil ~at:foe.(2) ~pid:opponent ~num:2 ~start:now)
  | "groundhog" ->
      (* Chronomaster's Groundhog Day: a transparent clock rewinds an hour over
         the middle of the board *)
      go (spawn_groundhog_clock ~center:(fst (trap_center_of layout owner)) ~start:now)
  | "fortify" ->
      (* Technomage's Fortification: elemental creatures turn to stone and break
         into the tower of their own element *)
      let slots = [ (1, 0, own.(1)); (2, 1, own.(2)); (4, 2, own.(4)); (5, 3, own.(5)) ] in
      go (spawn_fortification ~pid:owner ~slots ~start:now)
  | _ -> ()
