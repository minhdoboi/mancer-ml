(* Runtime card effects whose rules text belongs in a creature's hover preview.
   This module is deliberately independent of Raylib so the lookups can be
   tested without opening a window. *)

open Sp

let auras_on_slot (state : game_state) slot_id =
  Array.to_list state.players
  |> List.concat_map Lightstave.auras
  |> List.filter (fun (a : aura_state) -> a.au_target = slot_id)

let supplementary_cards (state : game_state) (st : slot_state) =
  let wielded_spells =
    List.filter_map (fun (m : blacksmith_mark) -> Blacksmith.spell_of_mark m.bm_key) st.marks
  in
  let auras =
    auras_on_slot state st.slot_id
    |> List.filter_map (fun (a : aura_state) -> Lightstave.aura_card a.au_key)
  in
  let cloned = Option.to_list (Warp.cloned_source st.card) in
  let cloaked = Option.to_list (Warp.cloaked_source st) in
  wielded_spells @ auras @ cloned @ cloaked
