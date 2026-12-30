(* Shared spell looks, from SpellEffects.scala SpellLooks. Only keys that exist
   in the OCaml card list are kept, so the table and the houses stay in sync. *)

type style =
  | Stones
  | Sprout
  | Eyes
  | Rise
  | Strike
  | Swirl
  | Ice
  | Shadow
  | Rays
  | Drops
  | Fireburst
  | Ring
  | Spikes

type aim = All_slots | Foe_slots | Own_slots | Own_life | Target | Own_target
type look = { style : style; aim : aim; r : float; g : float; b : float; power : float }

let look style aim r g b ?(power = 1.) () = { style; aim; r; g; b; power }

let looks =
  [
    ("sadness.retirement", look Rise Own_life 0.6 0.55 0.95 ());
    ("Conscription", look Rise Own_life 0.95 0.8 0.35 ());
    ("wind.Simoom.name", look Swirl Foe_slots 0.9 0.72 0.4 ());
    ("wind.Squall.name", look Swirl Foe_slots 0.7 0.88 1. ());
    ("wind.Whirlwind.name", look Swirl Foe_slots 0.8 0.92 1. ~power:1.2 ());
    ("wind.EnergeticVortex.name", look Swirl Foe_slots 0.55 0.75 1. ~power:1.25 ());
    ("wind.EternalStorm.name", look Swirl Foe_slots 0.65 0.8 1. ~power:1.35 ());
    ("disciples.wind", look Swirl Foe_slots 0.55 0.5 0.45 ());
    ("faerie.cloud", look Rise Own_slots 0.7 0.85 1. ());
    ("chronomaster.aging", look Shadow Target 0.28 0.26 0.24 ~power:1.15 ());
    ("chronomaster.freeze", look Ice Target 0.7 0.9 1. ~power:1.1 ());
    ("chronomaster.accelerate", look Rays Own_target 1. 0.78 0.28 ~power:1.15 ());
    ("chronomaster.groundhog", look Ring All_slots 0.45 0.85 0.9 ~power:1.2 ());
    ("disciples.drug", look Rise Own_slots 0.5 0.95 0.3 ());
    ("snowblood.echo", look Ring Own_slots 0.6 0.85 1. ());
    ("antimancer.3.name", look Ring Own_slots 0.4 0.85 1. ());
    ("antimancer.9.name", look Ring Foe_slots 0.8 0.45 1. ());
    ("powermancer.stasis", look Ice Foe_slots 0.65 0.8 1. ~power:1.1 ());
    ("powermancer.rainbow", look Rays Own_slots 0.95 0.55 1. ~power:1.15 ());
    ("battlemage.taunt", look Ring Target 0.95 0.45 0.15 ~power:1.1 ());
    ("rogue.sneak", look Shadow Target 0.25 0.35 0.2 ~power:1.1 ());
    ("entomologist.locust", look Drops Target 0.6 0.75 0.2 ~power:1.3 ());
    ("entomologist.hivemind", look Ring Target 0.8 0.9 0.3 ());
    ("soulbinder.summon", look Ring Target 0.7 0.85 1. ());
    ("soulbinder.release", look Rise Own_slots 0.4 0.95 0.7 ());
    ("tinker.plant", look Drops Target 0.75 0.5 0.18 ());
    ("shadowcaster.scythe", look Strike Foe_slots 0.55 0.08 0.12 ~power:1.2 ());
    ("spiritshaman.awakening", look Rise Own_slots 0.55 0.9 0.45 ~power:1.15 ());
    ("shadowmage.spike", look Spikes Foe_slots 0.92 0.08 0.1 ~power:1.2 ());
    ("conjurer.nectar", look Rise Target 0.72 0.5 0.95 ());
    ("conjurer.bravery", look Rise Own_slots 0.95 0.75 0.28 ());
    ("conjurer.nurture", look Rise Own_slots 0.35 0.85 0.4 ());
    ("conjurer.pain", look Shadow Target 0.55 0.12 0.35 ~power:1.1 ());
    ("quantumancer.surge", look Rays Foe_slots 0.55 0.4 1. ~power:1.2 ());
    ("seasons.SolarWave.name", look Rays All_slots 1. 0.8 0.3 ());
    ("seasons.EternalSummer.name", look Rays Own_slots 1. 0.7 0.25 ~power:1.2 ());
    ("seasons.TheGreatAurora.name", look Rays All_slots 0.4 1. 0.75 ~power:1.2 ());
    ("reaper.onslaught", look Shadow Foe_slots 0.4 0.1 0.65 ());
    ("reaper.sentence", look Shadow All_slots 0.35 0.08 0.55 ~power:1.2 ());
    ("reaper.rage", look Shadow Target 1. 0.7 0.12 ());
    ("reaper.tribute", look Shadow Target 0.4 0.12 0.6 ());
    ("reaper.shackles", look Ring Target 0.45 0.2 0.75 ());
    ("reaper.passage", look Rise Target 0.35 0.9 0.55 ());
    ("sower.devouring", look Shadow Own_slots 0.3 0.55 0.2 ());
    ("sower.pollination", look Rise Target 0.85 0.9 0.35 ());
    ("elementalist.freeze", look Ice Own_life 0.7 0.9 1. ());
    ("elementalist.incineration", look Fireburst All_slots 1. 0.28 0.02 ());
    ("highpriest.Simoom", look Swirl Foe_slots 0.9 0.7 0.35 ());
    ("highpriest.Curseofchaos", look Fireburst Target 0.95 0.25 0.1 ());
    ("highpriest.EyeofWajet", look Rays All_slots 1. 0.85 0.4 ());
    ("kinetician.force", look Ring Target 0.4 0.75 1. ());
    ("kahjivir.hunger", look Rise Own_target 0.95 0.3 0.2 ());
    ("kahjivir.ambush", look Spikes Own_target 0.9 0.7 0.25 ~power:1.1 ());
    ("blacksmith.mithrilspear", look Rays Own_target 0.92 0.82 0.5 ());
    ("blacksmith.mithrilshield", look Ring Own_target 0.5 0.8 1. ());
    ("blacksmith.wizardshat", look Rise Own_target 0.7 0.6 1. ());
    ("blacksmith.cloakanddagger", look Shadow Own_target 0.45 0.35 0.55 ());
    ("beastlord.ritual", look Rise Own_slots 0.5 0.85 0.4 ());
    ("chaospriest.deepmeditation", look Rise Own_life 0.55 0.4 0.9 ());
    ("technomage.repair", look Rise Own_slots 0.95 0.8 0.4 ~power:1.15 ());
    ("plaguebringer.infect", look Drops Target 0.5 0.72 0.18 ~power:1.2 ());
    ("plaguebringer.infest", look Eyes Target 0.8 0.6 0.15 ~power:1.15 ());
    ("elitesoldiers.battleshout", look Ring Target 0.9 0.4 0.15 ~power:1.1 ());
    ("envoys.emergency", look Ring Own_life 1. 0.8 0.3 ~power:1.2 ());
    ("envoys.healermove", look Swirl Own_target 0.55 0.95 0.65 ~power:1.1 ());
    ("envoys.archermove", look Swirl Own_target 0.65 0.75 1. ~power:1.1 ());
  ]

(* Spells the GUI draws itself, either from [for_spell] (a bespoke case on the
   card key) or from [for_ability] (the card's own effect announces what
   happened, and the board draws that).  The second kind is what a spell with a
   rolled target needs: the target is only known once the card resolves. *)
let custom =
  [
    "elementalist.avalanche";
    "kinetician.call";
    "kinetician.barrier";
    "kinetician.warp";
    "shadowcaster.wave";
    "fear.strike";
    "fear.spirit";
    "fear.invasion";
    "fear.fear";
    "wind.BallLightning.name";
    "anger.wave";
    "anger.wave";
    "anger.inferno";
    "disciples.madden";
    "joy.care";
    "joy.burst";
    "joy.fusion";
    "joy.bond";
    "faerie.fire";
    "sadness.tears";
    "junk.poison";
    "limbo.nether";
    "limbo.redemption";
    "powermancer.equilibrium";
    "sower.tangling";
    (* Furious Souls throws one arc per stored soul at the opposing portrait;
       Damnation burns a yellow rune onto the creature it wounds. *)
    "reaper.furious";
    "reaper.damnation";
    "anger.apocalypse";
    "NuclearMissile";
    "powermancer.burial";
    "powermancer.bargain";
    "dreamweaver.aurora";
    "shaman.fury";
    (* no clicked target: the bespoke case locates the wolf, wherever it moved *)
    "shaman.hunger";
    "rogue.trap";
    "tinker.scatter";
    "shaman.moon";
    "vampires.flock";
    "vampires.ties";
    "warp.quake";
    (* the three Blacksmith spells whose look follows the wielder, not the cast:
       [for_ability] draws them once the wielder phase has summoned its creature *)
    "blacksmith.mithrilbow";
    "blacksmith.excalibur";
    "blacksmith.barguliangauntlet";
    "barbarians.dwarvenhammer";
    "elementalist.frost";
    "darkpriest.BlackMass.name";
    "battlemage.warcry";
    "colors.Discoloration.name";
    "emotion.revolt";
    "emotion.loneliness";
    "paganist.offering";
    "paganist.contract";
    "paganist.terrorize";
    "paganist.obliterate";
    "paganist.blood";
    "trappers.rose";
    "trappers.undergroundpoison";
    "trappers.roots";
    "beastlord.poison";
    "chaospriest.shockwave";
    "chaospriest.unstablehealing";
    "technomage.fortification";
    (* Elite Soldiers: the upgrade lands on the soldier's own card, so the GUI
       draws it itself instead of a look over the row. *)
    "elitesoldiers.wideshield";
    "elitesoldiers.ballistic";
    "elitesoldiers.bolster";
    "elitesoldiers.ironsling";
    "elitesoldiers.chainmail";
    "elitesoldiers.warbackpack";
    "elitesoldiers.sniper";
    (* Hell Potion blinks its target and then sends travelling ray-particles
       to the other creatures, so it needs a bespoke effect. *)
    "envoys.hellpotion";
    (* Focus has no cast overlay: the boxes over the creatures it reads, and the
       arc of their mana, are the whole effect (see [for_ability]). *)
    "zen.focus";
  ]

(* Spells whose visual is not a cast overlay at all. Eclipse darkens the whole
   board for as long as the shield is up -- see [draw_eclipse] in gui_board.ml,
   which reads the player's own shield value every frame -- so casting it needs
   nothing here, and a flare on top only fought with that. Flying Chariot is
   carried by its Pegasus summon slide, not by a spell overlay. *)
let elsewhere = [ "shadowmage.eclipse"; "blacksmith.flyingchariot" ]
let get key = List.assoc_opt key looks
let covered key = Option.is_some (get key) || List.mem key custom || List.mem key elsewhere
