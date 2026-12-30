(* Special house Warp — port of priv/sp/house/Warp.scala.

   A silenced creature ("bridled", Scala's MereMortal) is a copy of its card with no effects, no reaction and
   the plain attack; it keeps the card id and points back to the original through [Mortal_of], so
   [unbridle] can restore it. Scala caches one MereMortal per card; this port builds a new one each time,
   as nothing compares them. *)

open Sp
open Engine
open Common

let photographer_ref : card option ref = ref None

(* --------------------------------------------------------- silenced cards *)

(* MereMortalReaction: only forwards the binding and the clean-up to the original's reaction *)
let mere_reaction (orig : creature) () =
  let inner = orig.c_body.b_new_reaction () in
  { (Reaction.default ()) with selected = inner.selected; clean_up = inner.clean_up }

let mere_mortal (orig : creature) : creature =
  let body =
    {
      orig.c_body with
      b_new_reaction = mere_reaction orig;
      b_run_attack = normal_run_attack;
      b_is_altar = false;
      b_mod = None;
      b_data = Mortal_of orig;
    }
  in
  let card =
    {
      orig.c_card with
      effects = no_effects;
      input_spec = Select_owner_slot;
      description = "";
      creature_body = Some body;
    }
  in
  { c_card = card; c_body = body; c_cloned_from = None }

(* [st] has already been taken off the slot *)
let bridle (st : slot_state) (slot : slot_update) =
  let m = mere_mortal st.card in
  let reaction = m.c_body.b_new_reaction () in
  reaction.selected := Some slot;
  slot.value <- Some { st with card = m; reaction; attack = Slots.current_attack slot st }

let unbridle (slot : slot_update) =
  match slot.value with
  | Some { card = { c_body = { b_data = Mortal_of orig; _ }; _ }; _ } ->
      let removed = slot.remove_hook None in
      let reaction = orig.c_body.b_new_reaction () in
      Slot.overwrite_add slot
        { removed with card = orig; reaction; attack = Slots.current_attack slot removed }
  | _ -> ()

(* ------------------------------------------------------------------ spells *)

let quake : card_effect =
 fun env ->
  let op = other_of_env env in
  (* The cost has already been taken from the house that paid it, so that house
     must be measured against the mana it held before the cast. *)
  let paid = match env.env_card with Some c -> c.house_index | None -> special_house_index in
  Slots.foreach op.slots_update (fun slot ->
      let h = (Slot.get slot).card.c_card.house_index in
      let mine = get_mana env h + if h = paid then env.env_paid_cost else 0 in
      let amount = abs (mine - op.houses_update.hu_value.(h).mana) in
      Slot.inflict slot (spell_damage env amount))

(* The Ram halves the life of the opposite creature (the damage is rounded up),
   and the mana of the houses moves with it: the victim gains 1 mana of its own
   house and loses 1 of every other one.  Without a creature to hit, nothing
   happens. *)
let ram : card_effect =
 fun env ->
   let op = other_of_env env in
   let slot = op.slots_update.slot_updates.(env.env_selected) in
   match slot.value with
   | None -> ()
   | Some (s : slot_state) ->
       let house = s.card.c_card.house_index in
       let half = (s.life + 1) / 2 in
       Slot.inflict slot (ability_damage env half);
       let others =
         List.filter (fun i -> i <> house) (List.init (Array.length op.houses_update.hu_value) Fun.id)
       in
       incr_mana_from (own_slot_of_env env) op 1 [ house ];
       incr_mana_from (own_slot_of_env env) op (-1) others;
       let p = player_of_env env in
       note p.updater p.pid "warp.ram.effect" []

(* The Queen silences every enemy creature, hurts them, and lets them go at the end of the next turn *)
let queen : card_effect =
 fun env ->
  let op = other_of_env env in
  Slots.foreach op.slots_update (fun slot -> bridle (slot.remove_hook None) slot);
  Slots.inflict_creatures op.slots_update (ability_damage env 4);
  Player.add_effect (player_of_env env)
    (On_end_turn, countdown 2 (fun env -> Slots.foreach (other_of_env env).slots_update unbridle))

(* ---------------------------------------------------------------- stranger *)

let stranger_source =
  Attack_state_func
    (fun a p -> a + Array.fold_left (fun m h -> max m h.mana) 0 (other_player p).houses_update.hu_value)

let has_effects (e : phase_effects) =
  Option.is_some e.direct || Option.is_some e.on_turn || Option.is_some e.on_end_turn
  || Option.is_some e.on_start

(* MergeStranger: the Stranger's body with the opposite creature's effects, reaction and attack kind *)
let merge_stranger (s : creature) (c : creature) : creature =
  let sb = s.c_body and cb = c.c_body in
  let body =
    {
      cb with
      b_attack = sb.b_attack;
      b_life = sb.b_life;
      (* Stats come from the Stranger, so its roll (normally none) wins over
         the merged creature's: a Stranger copying a Mimic must not roll. *)
      b_roll = sb.b_roll;
      b_run_attack = (if is_multi_run cb.b_run_attack then sb.b_run_attack else cb.b_run_attack);
    }
  in
  let card =
    {
      s.c_card with
      id = c.c_card.id;
      effects = c.c_card.effects;
      description = c.c_card.description;
      creature_body = Some body;
    }
  in
  let source = match c.c_cloned_from with Some source -> source | None -> c.c_card in
  {
    c_card = card;
    c_body = body;
    c_cloned_from = (if has_effects card.effects then Some source else None);
  }

let cloned_source (c : creature) =
  if c.c_card.key = "warp.stranger" && has_effects c.c_card.effects then c.c_cloned_from else None

let cloaked_source (st : slot_state) =
  match st.data with Cloaked hidden -> Some hidden.card.c_card | _ -> None

let merge : card_effect =
 fun env ->
  let slot = own_slot_of_env env in
  Option.iter
    (fun (opp : slot_state) ->
      let s = Slot.get slot in
      (* The merge transforms the Stranger where it stands; it is not a death.
         Remove it without the death hook, or death-watching houses (Soul
         Reaper's souls, Darksider, ...) count the transformation as a kill. *)
      ignore (slot.remove_hook None);
      let merged = merge_stranger s.card opp.card in
      let b = s.card.c_body in
      let st =
        {
          s with
          card = merged;
          (* Scala reuses [s.id]; here the id is also what the board keys its
             death fade on, so the new occupant needs a fresh one *)
          slot_id = fresh_slot_id ();
          attack_sources = b.b_attack;
          reaction = merged.c_body.b_new_reaction ();
          data = merged.c_body.b_data;
        }
      in
      Slot.overwrite_add slot { st with attack = Slots.current_attack slot st })
    (Slot.opposite slot).value

(* ------------------------------------------------------------------- cloak *)

(* Cloak adds only the cloaked creature's printed attack, never the value its
   attack sources fold to on the board: an elemental's attack is mana (an X),
   so cloaking one must not carry the mana value over as well. *)
let cloak_source =
  Attack_slot_state_func
    (fun a slot ->
      match slot.value with
      | Some { data = Cloaked c; _ } -> a + Option.value c.attack_sources.base ~default:0
      | _ -> a)

let cloak_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_spawn_over =
      (fun _ ->
        let me = Reaction.bound_slot r in
        let cloaked = Slot.get me in
        ignore (me.remove_hook None);
        Some
          (fun st ->
            {
              st with
              data = Cloaked cloaked;
              life = st.life + cloaked.life;
              max_life = st.max_life + cloaked.life;
            }));
    on_my_death =
      (fun dead ->
        match dead.d_slot.data with
        | Cloaked c ->
            let slot = dead.d_player.slots_update.slot_updates.(dead.d_num) in
            (* Restore the captured state as it was: [c.data] may itself be
               [Cloaked inner] when this Cloak was summoned over another
               Cloak, and resetting it to the body's data would lose the
               creature under that inner Cloak. *)
            let b = c.card.c_body in
            let st = { c with attack_sources = b.b_attack; target = [ slot.num ]; data = c.data } in
            Slot.overwrite_add slot { st with attack = Slots.current_attack slot st }
        | _ -> ());
  }

(* -------------------------------------------------------- errant and others *)

let errant_attack target d player =
  if single_target_attack target d player then
    Slot.toggle player.slots_update.slot_updates.(d.context.ctx_selected) paused_flag

let errant_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_my_damage =
      (fun _ ->
        let me = Reaction.bound_slot r in
        match me.value with Some st when has_flag st paused_flag -> Slot.toggle_off me paused_flag | _ -> ());
  }

(* The Photographer a death leaves behind is silenced: it keeps the printed
   body but has no reaction of its own, so it cannot answer the next death.
   [mere_mortal] gives it the same look as a Schizo/Queen silenced creature. *)
let silent_photographer (photo : card) : creature =
  let inert =
    match photo.creature_body with
    | Some b ->
        let body = { b with b_new_reaction = Reaction.default } in
        { c_card = { photo with creature_body = Some body }; c_body = body; c_cloned_from = None }
    | None -> failwith "warp.photographer is not a creature"
  in
  mere_mortal inert

let photo_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_death =
      (fun dead ->
        let me = Reaction.bound_slot r in
        match (!photographer_ref, me.value) with
        | Some photo, Some mine
          when not (is_card (Some photo) dead.d_slot.card.c_card)
               && dead.d_player.pid = me.slots.player.pid
               && abs (dead.d_num - me.num) = 1 ->
            let slot = dead.d_player.slots_update.slot_updates.(dead.d_num) in
            Slots.add_creature slot (silent_photographer photo);
            Slot.update slot (fun st -> { st with life = mine.life })
        | _ -> ());
  }

(* The opposite creature loses its abilities until the Schizo leaves *)
let schizo_reaction () =
  let r = Reaction.default () in
  {
    r with
    on_add =
      (fun slot ->
        let me = Reaction.bound_slot r in
        if me.num = slot.num then
          let opp = Slot.opposite me in
          Option.iter
            (fun (st : slot_state) ->
              ignore (opp.remove_hook None);
              Slot.set_data me (Schizo_target st.slot_id);
              bridle st opp;
              note me.slots.player.updater me.slots.player.pid "warp.schizo.effect" [ st.card.c_card.name ])
            opp.value);
    on_my_remove =
      (fun _ ->
        let me = Reaction.bound_slot r in
        match me.value with
        | Some { data = Schizo_target id; _ } ->
            (* the creature may have moved *)
            Option.iter unbridle (Slots.find_slot_id (other_player me.slots.player).slots_update id)
        | _ -> ());
  }

(* ---------------------------------------------------------------- listener *)

(* OpponentListener: Warp plays with the listener of the opponent's special house, on top of its own, and
   takes over the opponent's player data *)
let warp_listener () =
  let inner = ref default_listener in
  {
    hl_on_death = (fun () -> !inner.hl_on_death ());
    hl_mod = Fun.id;
    hl_intercept_submit = (fun c -> !inner.hl_intercept_submit c);
    hl_init =
      (fun p ->
        let op = other_player p in
        Array.iter
          (fun h ->
            if h.phd_house.h_index = special_house_index && h.phd_house.h_key <> "warp" then
              match h.phd_house.h_key with
              | "limbo" | "colors" | "soulbinder" | "reaper" -> ()
              | _ -> inner := h.phd_house.h_make_listener ())
          p.updater.desc.gd_players.(op.pid).pd_houses;
        !inner.hl_init p;
        init_owner_death p;
        match op.pstate.ps_data with
        | No_player_data | Reaper_data _ | Plague_data _ -> ()
        | data -> Player.set_data p data);
  }

let errant =
  creature ~key:"warp.errant" ~attack:(attack 4) ~life:18 ~description:"warp.errant.description"
    ~run_attack:(custom_run_attack errant_attack) ~new_reaction:errant_reaction ()

let photographer =
  creature ~key:"warp.photographer" ~attack:(attack 3) ~life:18 ~description:"warp.photographer.description"
    ~new_reaction:photo_reaction ()

let () = photographer_ref := Some photographer

let cards =
  [
    errant;
    spell ~key:"warp.quake" ~description:"warp.quake.description" ~effects:(effects [ (Direct, quake) ]) ();
    photographer;
    creature ~key:"warp.cloak"
      ~attack:{ base = Some 2; sources = [ cloak_source ] }
      ~life:15 ~description:"warp.cloak.description" ~input_spec:Select_owner_creature
      ~new_reaction:cloak_reaction ();
    creature ~key:"warp.schizo" ~attack:(attack 5) ~life:22 ~description:"warp.schizo.description"
      ~new_reaction:schizo_reaction ();
    creature ~key:"warp.ram" ~attack:(attack 6) ~life:26 ~description:"warp.ram.description"
      ~effects:(effects [ (Direct, ram) ])
      ();
    creature ~key:"warp.stranger"
      ~attack:{ base = None; sources = [ stranger_source ] }
      ~life:30 ~description:"warp.stranger.description"
      ~effects:(effects [ (Direct, merge) ])
      ();
    creature ~key:"warp.queen" ~attack:(attack 6) ~life:32 ~description:"warp.queen.description"
      ~effects:(effects [ (Direct, queen) ])
      ();
  ]

let house = special_house ~key:"warp" ~id:15 ~listener:warp_listener cards
