(* Runtime rules text exposed by the board creature hover preview. *)

open Mancer
open Sp
open Engine
open Support

let check_keys = Alcotest.(check (list string))
let check_bool = Alcotest.(check bool)
let ten = [ 10; 10; 10; 10; 10 ]
let settle u = step u (fun () -> ())

let shown_slot u pid num =
  match u.state.players.(pid).ps_slots.(num) with
  | Some st -> st
  | None -> Alcotest.fail "expected a creature in the shown state"

let supplementary_keys u pid num =
  Hover_details.supplementary_cards u.state (shown_slot u pid num)
  |> List.map (fun (c : card) -> c.key)

let check_supplementary expected u pid num =
  check_keys (Printf.sprintf "P%d slot %d" pid num) expected (supplementary_keys u pid num)

let ordinary_creature_has_no_supplement () =
  let u = new_game () in
  place u 0 "anger.oni" 0;
  settle u;
  check_supplementary [] u 0 0

let every_wielder_mark_resolves_its_spell () =
  let marks =
    [
      ("spear", "blacksmith.mithrilspear");
      ("bow", "blacksmith.mithrilbow");
      ("shield", "blacksmith.mithrilshield");
      ("hat", "blacksmith.wizardshat");
      ("chariot", "blacksmith.flyingchariot");
      ("cloakdagger", "blacksmith.cloakanddagger");
      ("excalibur", "blacksmith.excalibur");
      ("gauntlet", "blacksmith.barguliangauntlet");
    ]
  in
  init_all_houses ();
  List.iter
    (fun (mark, expected) ->
      match Blacksmith.spell_of_mark mark with
      | Some c -> check_keys mark [ expected ] [ c.key ]
      | None -> Alcotest.fail ("no spell for mark " ^ mark))
    marks;
  check_bool "unrelated marks are ignored" true (Blacksmith.spell_of_mark "redlight" = None)

let wielder_hover_includes_the_spell () =
  let u = new_game ~mana:ten ~special:Blacksmith.house () in
  play u 0 "blacksmith.mithrilspear" ~input:(Some 0) ~cost:1;
  place u 0 "joy.faune" 2;
  settle u;
  check_supplementary [ "blacksmith.mithrilspear" ] u 0 2

let aura_hover_is_limited_to_its_target () =
  let u = new_duel ~mana:ten ~special0:Lightstave.house ~special1:Anger.house () in
  place u 0 "anger.oni" 1;
  place u 0 "anger.oni" 2;
  settle u;
  play u 0 "lightstave.auraofprotection" ~input:(Some 1) ~cost:4;
  check_supplementary [ "lightstave.auraofprotection" ] u 0 1;
  check_supplementary [] u 0 2

let stranger_hover_keeps_the_actual_source () =
  let u = new_duel ~mana:ten ~special0:Warp.house ~special1:Anger.house () in
  place u 1 "anger.hotspot" 0;
  play u 0 "warp.stranger" ~input:(Some 0) ~cost:7;
  check_supplementary [ "anger.hotspot" ] u 0 0;
  (* The source need not remain opposite (or even on the board) for the hover
     to identify the effect that was copied. *)
  step u (fun () -> ignore (Slot.remove (slot u 1 0) None));
  check_supplementary [ "anger.hotspot" ] u 0 0

let stranger_without_a_cloned_effect_has_no_supplement () =
  let u = new_duel ~mana:ten ~special0:Warp.house ~special1:Anger.house () in
  place u 1 "anger.oni" 0;
  play u 0 "warp.stranger" ~input:(Some 0) ~cost:7;
  let st = shown_slot u 0 0 in
  check_bool "no source" true (Warp.cloned_source st.card = None);
  check_supplementary [] u 0 0

let cloak_hover_shows_the_hidden_creature () =
  let u = new_game ~mana:ten ~special:Warp.house () in
  place u 0 "anger.hotspot" 0;
  play u 0 "warp.cloak" ~input:(Some 0) ~cost:4;
  check_supplementary [ "anger.hotspot" ] u 0 0;
  (* Once the Cloak dies, the restored creature uses its normal description
     rather than retaining a supplementary copy of itself. *)
  step u (fun () ->
      Slot.inflict (slot u 0 0)
        (mk_damage 1000 { ctx_player = 1; ctx_card = None; ctx_selected = 0 }));
  check_supplementary [] u 0 0

let () =
  Alcotest.run "hover_details"
    [
      ( "supplementary rules text",
        [
          Alcotest.test_case "ordinary creature" `Quick ordinary_creature_has_no_supplement;
          Alcotest.test_case "all wielder marks" `Quick every_wielder_mark_resolves_its_spell;
          Alcotest.test_case "Blacksmith wielder" `Quick wielder_hover_includes_the_spell;
          Alcotest.test_case "Lightstave Aura target" `Quick aura_hover_is_limited_to_its_target;
          Alcotest.test_case "Warp Stranger source" `Quick stranger_hover_keeps_the_actual_source;
          Alcotest.test_case "Warp Stranger without an effect" `Quick
            stranger_without_a_cloned_effect_has_no_supplement;
          Alcotest.test_case "Warp Cloak hidden creature" `Quick cloak_hover_shows_the_hidden_creature;
        ] );
    ]
