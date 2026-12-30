(* Special house Envoys, by Badsleep.  Celestial messengers bind wounds,
   emotions and growing vines into one support house. *)

open Sp
open Engine
open Common

let house_id = 53
let emergency_phase1 = "emergency phase 1"
let emergency_phase2 = "emergency phase 2"
let vine_tag = "envoy_vine"

let messenger_ref : card option ref = ref None
let guard_ref : card option ref = ref None
let plant_ref : card option ref = ref None
let acolyte_ref : card option ref = ref None
let healer_ref : card option ref = ref None
let archer_ref : card option ref = ref None
let healer_mod : desc_mod ref = ref (fun _ cards -> cards)
let archer_mod : desc_mod ref = ref (fun _ cards -> cards)

let is_card_ref r (c : card) = is_card !r c

(* ------------------------------------------------------------ Messenger *)

let highest_life_creature (exclude : slot_update option) (p : player_update) =
  Slots.foldl p.slots_update None (fun acc s ->
      if Option.exists (fun excluded -> s == excluded) exclude then acc
      else match acc with None -> Some s | Some a -> Some (highest_life a s))

let messenger_context me =
  {
    ctx_player = me.slots.player.pid;
    ctx_card = !messenger_ref;
    ctx_selected = me.num;
  }

let messenger_turn : card_effect =
 fun env ->
  let p = player_of_env env in
  let me = own_slot_of_env env in
  let opposite = Slot.opposite me in
  match (highest_life_creature (Some me) p, opposite.value) with
  | Some source, Some _ ->
      let amount = Slots.current_attack source (Slot.get source) in
      if amount > 0 then (
        focus_slot me;
        (* The GUI needs the actual source as well as the victim: the highest-life
           ally cannot be inferred reliably from a frame that may already show
           the damage.  Encode its slot like the other multi-slot abilities. *)
        emit p.updater
          (Ev_ability
             {
               kind = Printf.sprintf "envoys.messenger.%d" source.num;
               player = p.pid;
               num = me.num;
               target = Some (opposite.slots.player.pid, opposite.num);
             });
        Slot.inflict opposite (mk_damage ~is_ability:true amount (messenger_context me)))
  | _ -> ()

let damage_from_opposite_creature me d =
  let ctx = d.context in
  let opposite = Slot.opposite me in
  ctx.ctx_player = opposite.slots.player.pid
  && ctx.ctx_selected = opposite.num
  && match ctx.ctx_card with
     | Some c -> Option.is_some c.creature_body
     | None -> false

let messenger_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_my_damage =
      (fun d ->
        let me = Reaction.bound_slot r in
        if d.amount > 0 && (not d.redirected) && damage_from_opposite_creature me d then
          (* Fatal removal has already happened when this callback runs, so a
             dead Messenger cannot be selected as the reflection target. *)
          let exclude = if Option.is_none me.value then Some me else None in
          match highest_life_creature exclude me.slots.player with
          | None -> ()
          | Some target ->
              (* Announce the reverse link before the reflected blow, so the
                 GUI can play it before a fatal target starts its death. *)
              let opposite = Slot.opposite me in
              emit me.slots.player.updater
                (Ev_ability
                   {
                     kind = Printf.sprintf "envoys.messenger.reflect.%d" opposite.num;
                     player = me.slots.player.pid;
                     num = me.num;
                     target = Some (target.slots.player.pid, target.num);
                   });
              Slot.inflict target { d with redirected = true });
  }

(* ------------------------------------------------------------ Emergency *)

let emergency_release : card_effect =
 fun env -> Player.remove_desc_mod (player_of_env env) skip_turn_mod

let emergency_begin_skip : card_effect =
 fun env ->
  let p = player_of_env env in
  (* This runs at the end of the cast turn, not when the spell resolves: the
     two extra plays must remain available.  The release runs at the end of
     the following owner turn, after that turn has been locked. *)
  Player.add_desc_mod p skip_turn_mod;
  Player.add_effect p (On_end_turn, one_time_player_effect emergency_release)

let emergency : card_effect =
 fun env ->
  let p = player_of_env env in
  Player.add_transition p (Wait_player (p.pid, Some emergency_phase2));
  Player.add_transition p (Wait_player (p.pid, Some emergency_phase1));
  Player.add_effect p (On_end_turn, one_time_player_effect emergency_begin_skip)

(* ------------------------------------------------------------ Hell Potion *)

let hell_potion : card_effect =
 fun env ->
  let target = (player_of_env env).slots_update.slot_updates.(env.env_selected) in
  if Option.is_some target.value then (
    Slot.heal target 10;
    let hit_other p =
      Slots.foreach p.slots_update (fun s ->
          if s != target then Slot.inflict s (spell_damage env 5))
    in
    hit_other (player_of_env env);
    hit_other (other_of_env env))

(* ------------------------------------------------------------ Envoy Guard *)

let from_opposite_creature (target : slot_update) (d : damage) =
  d.context.ctx_player <> target.slots.player.pid
  && d.context.ctx_selected = target.num
  &&
  match d.context.ctx_card with
  | Some c -> Option.is_some c.creature_body
  | None -> false

let guard_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_protect =
      (fun e ->
        let me = Reaction.bound_slot r in
        match e.de_target with
        | Some num
          when e.de_player.pid = me.slots.player.pid && num <> me.num && abs (num - me.num) = 1 ->
            let target = me.slots.slot_updates.(num) in
            if from_opposite_creature target e.de_damage then e.de_damage
            else { e.de_damage with amount = max 0 (e.de_damage.amount - 2) }
        | _ -> e.de_damage);
  }

let install_guard (p : player_update) =
  Array.iter
    (fun (slot : slot_update) ->
      let old = slot.protect_hook in
      slot.protect_hook <-
        (fun d ->
          let d = old d in
          Slots.foldl p.slots_update d (fun acc s ->
              match s.value with
              | Some st when is_card_ref guard_ref st.card.c_card ->
                  st.reaction.on_protect
                    { de_damage = acc; de_target = Some slot.num; de_player = p }
              | _ -> acc)))
    p.slots_update.slot_updates

(* ------------------------------------------------------------ Creeping Plant *)

let vine_source id = Attack_bonus { tag = vine_tag; pos = id; bonus = (fun a -> max 0 (a - 2)) }

let strip_vine_sources (st : slot_state) =
  let sources =
    List.filter
      (function Attack_bonus b when b.tag = vine_tag -> false | _ -> true)
      st.attack_sources.sources
  in
  { st with attack_sources = { st.attack_sources with sources } }

let plant_id (me : slot_update) = (Slot.get me).slot_id

let mark_vine (plant : slot_update) (target : slot_update) =
  let id = plant_id plant in
  if Option.is_some target.value
     && not (has_source target (function Attack_bonus b -> b.tag = vine_tag && b.pos = id | _ -> false))
  then add_attack target (vine_source id)

let clear_vines (me : slot_update) =
  let id = plant_id me in
  Slots.foreach (other_player me.slots.player).slots_update (fun s ->
      remove_any_attack s (vine_source id))

let reset_vines (me : slot_update) =
  clear_vines me;
  if Option.is_some me.value then Slot.set_data me (Envoy_vines (me.num, []))

let vines_of (st : slot_state) = match st.data with Envoy_vines (_, xs) -> xs | _ -> []

let refresh_vines (owner : player_update) (target : slot_update) =
  if Option.is_some target.value then (
    Slot.update target strip_vine_sources;
    Slots.foreach owner.slots_update (fun plant ->
        match plant.value with
        | Some st when is_card_ref plant_ref st.card.c_card ->
            if List.mem target.num (vines_of st) then mark_vine plant target
        | _ -> ()))

(* Vines belong to slots, not to the creatures currently standing in them.
   Decorating addition and removal therefore handles later summons, moves and
   swaps as well as the initial growth. *)
let install_vines (p : player_update) =
  let op = other_player p in
  Array.iter
    (fun (slot : slot_update) ->
      let old_add = slot.add_hook in
      slot.add_hook <-
        (fun st ->
          old_add st;
          refresh_vines p slot);
      let old_remove = slot.remove_hook in
      slot.remove_hook <-
        (fun dead ->
          let st = old_remove dead in
          strip_vine_sources st))
    op.slots_update.slot_updates

let creeping_plant_turn : card_effect =
 fun env ->
  let me = own_slot_of_env env in
  let st = Slot.get me in
  let opposite, touched =
    match st.data with Envoy_vines (opposite, touched) -> (opposite, touched) | _ -> (me.num, [])
  in
  let frontier = match touched with [] -> [ opposite ] | xs -> xs in
  let grown =
    List.concat_map adjacents frontier
    |> List.filter (fun n -> n <> opposite && not (List.mem n touched))
    |> List.sort_uniq compare
  in
  let touched = List.sort_uniq compare (touched @ grown) in
  Slot.set_data me (Envoy_vines (opposite, touched));
  let op = other_of_env env in
  List.iter
    (fun n -> mark_vine me op.slots_update.slot_updates.(n))
    touched

let creeping_plant_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_add =
      (fun slot ->
        let me = Reaction.bound_slot r in
        if me == slot then
          let touched = vines_of (Slot.get me) in
          Slot.set_data me (Envoy_vines (me.num, touched)));
    on_my_damage =
      (fun d ->
        let me = Reaction.bound_slot r in
        (* A fatal spell already cleared the vines through [on_my_remove]. *)
        if d.is_spell && d.amount > 0 && Option.is_some me.value then reset_vines me);
    on_my_remove = (fun _ -> reset_vines (Reaction.bound_slot r));
  }

(* ------------------------------------------------------------ Acolyte *)

(* Damage hooks report the post-mitigation life actually lost.  Each damage
   instance heals one ally; equal life deficits keep the leftmost slot. *)
let acolyte_dealt (owner : player_update) (d : damage) =
  d.amount > 0 && d.context.ctx_player = owner.pid
  && match d.context.ctx_card with Some c -> is_card !acolyte_ref c | None -> false

let life_deficit (s : slot_update) =
  let st = Slot.get s in
  st.max_life - st.life

let most_wounded a b = if life_deficit b > life_deficit a then b else a

let acolyte_heal (owner : player_update) source amount =
  match reduce_filled owner.slots_update most_wounded with
  | Some target when life_deficit target > 0 && amount > 0 ->
      Slot.heal target amount;
      emit owner.updater
        (Ev_ability
           {
             kind = "envoys.acolyte";
             player = owner.pid;
             num = source;
             target = Some (owner.pid, target.num);
           });
      focus_slot ~blocking:false target
  | _ -> ()

let install_acolyte (p : player_update) =
  let op = other_player p in
  let heal d =
    if acolyte_dealt p d then acolyte_heal p d.context.ctx_selected d.amount
  in
  Array.iter
    (fun (slot : slot_update) ->
      let old = slot.on_damage_hook in
      slot.on_damage_hook <- (fun st d -> old st d; heal d))
    op.slots_update.slot_updates;
  let old = op.on_player_damage_hook in
  op.on_player_damage_hook <- (fun d -> old d; heal d)

(* ------------------------------------------------------------ movement *)

let with_replacement (from_ref : card option ref) (mod_ref : desc_mod ref) (base : unit -> reaction) () =
  let r = base () in
  let old_add = r.on_add and old_remove = r.on_my_remove in
  {
    r with
    on_add =
      (fun slot ->
        old_add slot;
        let me = Reaction.bound_slot r in
        if me == slot && Option.is_some !from_ref then
          let m = !mod_ref in
          if not (has_desc_mod me.slots.player m) then Player.add_desc_mod me.slots.player m);
    on_my_remove =
      (fun dead ->
        old_remove dead;
        let me = Reaction.bound_slot r in
        let still_here =
          Array.exists
            (fun s ->
              s != me
              && match s.value with Some st -> is_card_ref from_ref st.card.c_card | None -> false)
            me.slots.slot_updates
        in
        if not still_here then Player.remove_desc_mod me.slots.player !mod_ref);
  }

let move_dests (from_ref : card option ref) distance pid (state : game_state) =
  let p = state.players.(pid) in
  let sources =
    Array.to_list p.ps_slots
    |> List.mapi (fun num st -> (num, st))
    |> List.filter_map (fun (num, st) ->
        match st with Some st when is_card_ref from_ref st.card.c_card -> Some num | _ -> None)
  in
  List.init nb_slots Fun.id
  |> List.filter (fun dest ->
      List.mem dest p.ps_slot_list
      && Option.is_none p.ps_slots.(dest)
      && List.exists (fun source ->
          let d = abs (dest - source) in
          d > 0 && d <= distance) sources)

let move_envoy (from_ref : card option ref) distance : card_effect =
 fun env ->
  let p = player_of_env env in
  let dest = env.env_selected in
  if List.mem dest (Slots.get_open p.slots_update) then
    let sources =
      Slots.foldl p.slots_update [] (fun acc s ->
          match s.value with
          | Some st when is_card_ref from_ref st.card.c_card ->
              let d = abs (dest - s.num) in
              if d > 0 && d <= distance then (s, d) :: acc else acc
          | _ -> acc)
      |> List.sort (fun (a, da) (b, db) ->
          let by_distance = compare da db in
          if by_distance <> 0 then by_distance else compare a.num b.num)
    in
    match sources with
    | [] -> ()
    | (source, _) :: _ ->
        focus_slot ~blocking:false source;
        Slots.move p.slots_update source.num dest

(* ------------------------------------------------------------ Healer / Archer *)

let healer_bond_amount = 20
let archer_bond_amount = 30

let is_bond_card (c : card) =
  match c.key with "envoys.healer" | "envoys.archer" -> true | _ -> false

let bond_damage (c : card) =
  match c.key with
  | "envoys.healer" -> healer_bond_amount
  | "envoys.archer" -> archer_bond_amount
  | _ -> 0

(* The owner's life total warns when a damage-death would be lethal.  This is
   presentation only; explicit destruction still spares the owner, as
   [bond_reaction] below implements. *)
let life_label_warning (p : player_state) =
  Array.exists
    (function
      | Some st when is_bond_card st.card.c_card ->
          p.ps_life < bond_damage st.card.c_card
      | _ -> false)
    p.ps_slots

let bond_summon amount : card_effect =
  fun env -> Player.heal (player_of_env env) amount

let bond_reaction amount () =
  let r = Reaction.default () in
  {
    r with
    on_protect =
      (fun e ->
        match e.de_target with
        | None ->
            { e.de_damage with amount = int_of_float (ceil (float_of_int e.de_damage.amount /. 2.0)) }
        | Some _ -> e.de_damage);
    on_my_death =
      (fun dead ->
        (* Destroy effects such as Fear of Fear remove the Envoy without
           triggering its damage-death penalty. *)
        if not (dead_is_destroy dead) then
          Player.inflict dead.d_player
            (mk_damage ~is_ability:true amount
               {
                 ctx_player = dead.d_player.pid;
                 ctx_card = Some dead.d_slot.card.c_card;
                 ctx_selected = dead.d_num;
               }));
  }

let healer_turn : card_effect =
 fun env -> List.iter (fun s -> Slot.heal s 3) (Slot.filled_adjacent (own_slot_of_env env))

let archer_turn : card_effect =
 fun env ->
  let me = own_slot_of_env env in
  let turns = match (Slot.get me).data with Envoy_archer n -> n + 1 | _ -> 1 in
  Slot.set_data me (Envoy_archer turns);
  if turns mod 3 = 0 then
    Slots.foreach (other_of_env env).slots_update (fun target ->
        if target.num <> me.num then Slot.inflict target (ability_damage env 4))

(* ------------------------------------------------------------ cards *)

let messenger =
  creature ~key:"envoys.messenger" ~attack:(attack 2) ~life:12
    ~description:"envoys.messenger.description"
    ~effects:(effects [ (Direct, messenger_turn); (On_turn, messenger_turn) ])
    ~new_reaction:messenger_reaction ()

let emergency_card =
  spell ~key:"envoys.emergency" ~description:"envoys.emergency.description"
    ~effects:(effects [ (Direct, emergency) ]) ()

let hell_potion_card =
  spell ~key:"envoys.hellpotion" ~description:"envoys.hellpotion.description"
    ~input_spec:Select_owner_creature ~effects:(effects [ (Direct, hell_potion) ]) ()

let guard =
  creature ~key:"envoys.guard" ~attack:(attack 3) ~life:21
    ~description:"envoys.guard.description" ~new_reaction:guard_reaction ()

let creeping_plant =
  creature ~key:"envoys.creepingplant" ~attack:(attack 3) ~life:25
    ~description:"envoys.creepingplant.description"
    ~effects:(effects [ (On_turn, creeping_plant_turn) ])
    ~new_reaction:creeping_plant_reaction ()

let acolyte =
  creature ~key:"envoys.acolyte" ~attack:(attack 4) ~life:22
    ~description:"envoys.acolyte.description" ()

let healer =
  creature ~key:"envoys.healer" ~attack:(attack 4) ~life:27
    ~description:"envoys.healer.description"
    ~effects:
      (effects [ (Direct, bond_summon healer_bond_amount); (On_turn, healer_turn) ])
    ~new_reaction:
      (with_replacement healer_ref healer_mod (bond_reaction healer_bond_amount)) ()

let archer =
  creature ~key:"envoys.archer" ~attack:(attack 5) ~life:35
    ~description:"envoys.archer.description" ~data:(Envoy_archer 0)
    ~effects:
      (effects [ (Direct, bond_summon archer_bond_amount); (On_turn, archer_turn) ])
    ~new_reaction:
      (with_replacement archer_ref archer_mod (bond_reaction archer_bond_amount)) ()

let healer_move =
  spell ~key:"envoys.healermove" ~description:"envoys.healermove.description"
    ~input_spec:(Select_owner (move_dests healer_ref 2))
    ~effects:(effects [ (Direct, move_envoy healer_ref 2) ]) ()

let archer_move =
  spell ~key:"envoys.archermove" ~description:"envoys.archermove.description"
    ~input_spec:(Select_owner (move_dests archer_ref 1))
    ~effects:(effects [ (Direct, move_envoy archer_ref 1) ]) ()

let () =
  messenger_ref := Some messenger;
  guard_ref := Some guard;
  plant_ref := Some creeping_plant;
  acolyte_ref := Some acolyte;
  healer_ref := Some healer;
  archer_ref := Some archer;
  healer_move.cost <- 3;
  archer_move.cost <- 4;
  healer_mod := ability ~from_card:healer ~to_card:healer_move;
  archer_mod := ability ~from_card:archer ~to_card:archer_move

let cards =
  [
    messenger;
    emergency_card;
    hell_potion_card;
    guard;
    acolyte;
    creeping_plant;
    healer;
    archer;
  ]

let envoy_listener () =
  {
    default_listener with
    hl_init =
      (fun p ->
        install_acolyte p;
        install_guard p;
        install_vines p);
  }

let house =
  special_house ~key:"envoys" ~id:house_id ~listener:envoy_listener
    ~additional_cards:[ healer_move; archer_move ] cards
