(* Raylib UI: the campaign map and its intro and epilogue. *)

open Mancer
open Sp
module R = Raylib
open Gui_draw
open Gui_lobby

(* ----------------------------------------------------------- campaign *)

type campaign_dlg =
  | Camp_none
  | Camp_fight of Campaign.node
  | Camp_meeting of Campaign.node * bool (* node, still showing its intro narration *)
  | Camp_restart
  | Camp_note of {
      title : string;
      body : string;
      portrait : string option;
      voice : string option;
      button : string;
      ack : unit -> unit;
    }
  | Camp_scene of {
      image : string;
      title : string;
      body : string;
      voice : string option;
      button : string;
      ack : unit -> unit;
    }

type campaign_ui = {
  mutable dlg : campaign_dlg;
  mutable night : float;
  mutable night_target : float;
  mutable pending_fight : Campaign.node option;
  mutable pending_epilogue : bool;
  mutable pending_lobby : bool;
  mutable show_settings : bool;
  gs : game_settings;
}

let map_x x = x *. vw
let map_y y = (1. -. y) *. vh
let hit_r = 17.

let circle_at x y radius color =
  let p = pos x y in
  R.draw_circle
    (int_of_float (R.Vector2.x p +. 0.5))
    (int_of_float (R.Vector2.y p +. 0.5))
    (radius *. !scale) color

let bez a c b t =
  let u = 1. -. t in
  (u *. u *. a) +. (2. *. u *. t *. c) +. (t *. t *. b)

let draw_curve (from : Campaign.node) (toward : Campaign.node) width color =
  let x0 = map_x from.x and y0 = map_y from.y in
  let x1 = map_x toward.x and y1 = map_y toward.y in
  let dx = x1 -. x0 and dy = y1 -. y0 in
  let len = Float.max 16. (sqrt ((dx *. dx) +. (dy *. dy))) in
  let sign = if (Hashtbl.hash from.id + Hashtbl.hash toward.id) mod 2 = 0 then 1. else -1. in
  let bulge = Float.min 58. (len *. 0.24) *. sign in
  let cx = ((x0 +. x1) *. 0.5) -. (dy /. len *. bulge) in
  let cy = ((y0 +. y1) *. 0.5) +. (dx /. len *. bulge) in
  let steps = 22 in
  for i = 0 to steps - 1 do
    let t0 = float i /. float steps and t1 = float (i + 1) /. float steps in
    R.draw_line_ex
      (pos (bez x0 cx x1 t0) (bez y0 cy y1 t0))
      (pos (bez x0 cx x1 t1) (bez y0 cy y1 t1))
      (width *. !scale) color
  done

let campaign_progress () =
  let p = Prefs.load () in
  (Prefs.campaign_completed p, Prefs.campaign_position p)

(* The campaign class and difficulty now live in the game settings dialog's
   Campaign tab ({!Gui_lobby.campaign_classes}). *)

let mage_line (n : Campaign.node) =
  match n.fight with
  | None -> Assets.text ("campaign." ^ n.id ^ ".name")
  | Some f ->
      (* The hard difficulty gives every fight the full life and hands the day
         chapter to the diviner; the easy one gives the player a little more
         life on the day. *)
      let difficulty = Prefs.campaign_difficulty (Prefs.load ()) in
      let mage =
        Assets.format (Assets.text "campaign.mage")
          [
            Assets.text f.house_key;
            Assets.text ("campaign.role." ^ Campaign.node_bot ~difficulty n f);
          ]
      in
      let life = Option.value (Campaign.fight_life ~difficulty f) ~default:Game.default_life in
      let bonus = Campaign.player_life_bonus ~difficulty n in
      Assets.text ("campaign." ^ n.id ^ ".name")
      ^ " (" ^ mage ^ ")   "
      ^ Assets.format (Assets.text "campaign.life") [ string_of_int life ]
      ^ (if bonus = 0 then "" else " (+" ^ string_of_int bonus ^ ")")

let end_line ~node_id ~bot_id ~won =
  Assets.text (Campaign.end_message_key ~node_id ~bot_id ~won ~has_key:Assets.has_key)

(* A small amber button that replays the line's voice-over, drawn as a
   loudspeaker icon.  Drawn only when the clip exists for the current
   language; [top] puts it on the sheet's top-right, the default, and [false]
   in the bottom-left corner instead. *)
let voice_button ?(top = true) ?x ~key ~box () =
  match Gui_voice.path key with
  | None -> ()
  | Some _ ->
      (* Start the line by itself the first frame the dialog is up. *)
      Gui_voice.autoplay key;
      let w = 34. in
      let x =
        match x with
        | Some x -> x
        | None -> if top then box.x +. box.w -. 34. -. w else box.x +. 36.
      in
      let y = if top then box.y +. 18. else box.y +. box.h -. 46. in
      picon_button ~size:15. (rect x y w 24.) (fun ~cx ~cy ~s -> volume_icon ~cx ~cy ~s ()) (fun () ->
          Gui_voice.play_key key)

(* A small rolled parchment, drawn by hand: the icon atlas has no scroll. *)
let scroll_icon ?(color = ink) ~cx ~cy ~s () =
  let edge = alpha_color color in
  let paper_c = alpha_color (rgba 246 226 172 255) in
  let w = s *. 0.74 and h = s *. 1.04 in
  let page = rect (cx -. (w /. 2.)) (cy -. (h /. 2.)) w h in
  fill ~round:0.06 page paper_c;
  outline ~round:0.06 ~thick:(Float.max 1.2 (s *. 0.08) *. !scale) page edge;
  let thick = Float.max 1.1 (s *. 0.06) *. !scale in
  for i = 0 to 2 do
    let ly = cy -. (h *. 0.2) +. (float i *. h *. 0.2) in
    R.draw_line_ex
      (pos (cx -. (w *. 0.28)) ly)
      (pos (cx +. (w *. 0.28)) ly)
      thick (alpha_color ink_soft)
  done

let parchment_card ?voice_key ?history_btn ?image ?(portrait_size = 112.) ~title ~portrait ~subtitle ~message
    buttons =
  click_full (fun () -> ());
  let msg_w = 400. in
  let face = portrait_size in
  (* A campaign picture, if given, fills the card the way a portrait does,
     keeping its own aspect ratio. *)
  let pic =
    match image with Some path -> Option.map (fun t -> (path, t)) (texture (Assets.campaign path)) | None -> None
  in
  let pic_h =
    match pic with
    | Some (_, t) -> msg_w *. float (R.Texture.height t) /. float (R.Texture.width t)
    | None -> 0.
  in
  let face_h = if pic = None && Option.is_some portrait then face +. 12. else 0. in
  let type_size = 20. in
  let line_h = 26. in
  let lines = wrap ~font:paper_font type_size msg_w message in
  let nlines = List.length lines in
  let edge = 36. in
  let title_h = 32. in
  let sub_h = if subtitle = "" then 0. else 28. in
  let msg_h = float (max 1 nlines) *. line_h in
  let media_h = if pic_h > 0. then pic_h +. 12. else face_h in
  let box_w = 520. in
  let box_h =
    Float.min (vh -. 16.)
      (edge +. title_h +. 8. +. media_h +. sub_h +. 8. +. msg_h +. 16. +. btn_h +. edge)
  in
  let box = rect ((vw -. box_w) /. 2.) ((vh -. box_h) /. 2.) box_w box_h in
  paper box;
  on_click box (fun () -> ());
  (* The history toggle sits on the far right; the voice button slides left
     when it is there so the two never overlap. *)
  let hb = 34. in
  let hist_x = box.x +. box.w -. 34. -. hb in
  (match history_btn with
  | Some f ->
      picon_button ~size:15. (rect hist_x (box.y +. 18.) hb 24.)
        (fun ~cx ~cy ~s -> scroll_icon ~cx ~cy ~s ())
        f
  | None -> ());
  let voice_x = if Option.is_some history_btn then hist_x -. 8. -. 34. else hist_x in
  Option.iter (fun key -> voice_button ~x:voice_x ~key ~box ()) voice_key;
  text ~font:paper_font ~size:22. ~color:ink (box.x +. 40.) (box.y +. 22.) title;
  (match pic with
  | Some (_, t) ->
      Gui_draw.image t (rect (box.x +. ((box.w -. msg_w) /. 2.)) (box.y +. edge +. title_h) msg_w pic_h)
  | None -> (
      match portrait with
      | Some id ->
          draw_face id (rect (box.x +. ((box.w -. face) /. 2.)) (box.y +. edge +. title_h) face face)
      | None -> ()));
  let y = ref (box.y +. edge +. title_h +. media_h) in
  if subtitle <> "" then (
    text_c ~font:paper_font ~size:type_size ~color:ink box !y subtitle;
    y := !y +. sub_h);
  y := !y +. 8.;
  List.iteri
    (fun i l ->
      text_c ~font:paper_font ~size:type_size ~color:ink (rect box.x !y box.w 0.)
        (!y +. (float i *. line_h))
        l)
    lines;
  paper_btn_row ~size:16. ~cx:(box.x +. (box.w /. 2.)) ~y:(box.y +. box.h -. edge -. btn_h) buttons

(* The end sheet's history view: the same parchment, but the portrait and
   the message give way to the whole play log, scrollable. *)
let history_drag : (float * float) option ref = ref None

(* How far a history note sits under the play it belongs to. *)
let history_indent = 26.

let parchment_history_card ~title ~lines ~scroll ~buttons ~toggle_history =
  if not (R.is_mouse_button_down R.MouseButton.Left) then history_drag := None;
  click_full (fun () -> ());
  let box_w = 560. in
  let box_h = Float.min (vh -. 16.) 620. in
  let box = rect ((vw -. box_w) /. 2.) ((vh -. box_h) /. 2.) box_w box_h in
  paper box;
  on_click box (fun () -> ());
  text ~font:paper_font ~size:22. ~color:ink (box.x +. 40.) (box.y +. 22.) title;
  let hb = 34. in
  picon_button ~selected:true ~size:15.
    (rect (box.x +. box.w -. 34. -. hb) (box.y +. 18.) hb 24.)
    (fun ~cx ~cy ~s -> scroll_icon ~cx ~cy ~s ())
    toggle_history;
  let edge = 36. and line_h = 24. in
  let view =
    rect (box.x +. 30.) (box.y +. 76.) (box.w -. 78.) (box.h -. 76. -. btn_h -. edge -. 8.)
  in
  let text_lines =
    List.concat_map
      (fun (indent, l) ->
        let avail = view.w -. (float indent *. history_indent) in
        wrap ~font:paper_font 17. avail l |> List.map (fun w -> (indent, w)))
      lines
  in
  let content_h = float (List.length text_lines) *. line_h in
  let max_scroll = Float.max 0. (content_h -. view.h) in
  scroll := Float.min max_scroll (Float.max 0. !scroll);
  if text_lines = [] then
    text_c ~font:paper_font ~size:18. ~color:ink_soft view (view.y +. 8.) (Assets.text "history.empty")
  else (
    begin_clip view;
    List.iteri
      (fun i (indent, l) ->
        let y = view.y -. !scroll +. (float i *. line_h) in
        if y +. line_h > view.y && y < view.y +. view.h then
          text ~font:paper_font ~size:17. ~color:ink (view.x +. (float indent *. history_indent)) y l)
      text_lines;
    end_clip ());
  if max_scroll > 0. then (
    let bar = rect (view.x +. view.w +. 6.) view.y 12. view.h in
    fill bar (rgba 140 107 41 90);
    let th = Float.max 24. (view.h *. view.h /. content_h) in
    let span = Float.max 1. (view.h -. th) in
    let thumb = rect bar.x (view.y +. (!scroll /. max_scroll *. span)) bar.w th in
    fill ~round:0.4 thumb (rgba 140 107 41 220);
    let _, my = mouse () in
    match !history_drag with
    | Some (grab, scroll0) ->
        if R.is_mouse_button_released R.MouseButton.Left then history_drag := None
        else scroll := Float.min max_scroll (Float.max 0. (scroll0 +. ((my -. grab) *. max_scroll /. span)))
    | None ->
        if R.is_mouse_button_down R.MouseButton.Left && inside thumb then (
          hovering := true;
          history_drag := Some (my, !scroll)));
  paper_btn_row ~size:16. ~cx:(box.x +. (box.w /. 2.)) ~y:(box.y +. box.h -. edge -. btn_h) buttons

(* [final] is the last duel of the campaign: the button leads on to the
   epilogue instead of back to the map. *)
let draw_campaign_end ~final ~node ~won ~replay ~next
    ~history_open ~history_scroll ~history_lines ~toggle_history =
  match node.Campaign.fight with
  | None -> ()
  | Some f ->
      let key = Campaign.end_message_key ~node_id:node.id ~bot_id:f.bot_id ~won ~has_key:Assets.has_key in
      let buttons =
        (if won then [] else [ (Assets.text "campaign.end.replay", replay) ])
        @ [ (Assets.text (if final then "campaign.continue" else "campaign.end.map"), next) ]
      in
      if history_open then
        parchment_history_card
          ~title:(Assets.text "history.title")
          ~lines:history_lines ~scroll:history_scroll ~buttons ~toggle_history
      else
        parchment_card
          ~voice_key:key
          ~history_btn:toggle_history
          ~portrait_size:(112. *. f.portrait_scale)
          ~title:(Assets.text (if won then "campaign.end.win.title" else "campaign.end.lose.title"))
          ~portrait:(Some f.portrait_id) ~subtitle:(mage_line node)
          ~message:(end_line ~node_id:node.id ~bot_id:f.bot_id ~won)
          buttons

let dlg_open = function Camp_none -> false | _ -> true

let maybe_notes (camp : campaign_ui) =
  if dlg_open camp.dlg then ()
  else
    try
      let p = Prefs.load () in
      let completed = Prefs.campaign_completed p in
      let chapter = Campaign.chapter_of completed in
      if
        chapter = Campaign.Night
        && Prefs.campaign_position p = Campaign.night_start_id
        && not (Prefs.campaign_night_rest p)
      then
        camp.dlg <-
          Camp_note
            {
              title = Assets.text "campaign.night.rest.title";
              body = Assets.text "campaign.night.rest";
              portrait = None;
              voice = Some "campaign.night.rest";
              button = Assets.text "campaign.next";
              ack =
                (fun () ->
                  camp.dlg <-
                    Camp_note
                      {
                        title = Assets.text "campaign.night.visit.title";
                        body = Assets.text "campaign.night.visit";
                        portrait = Some "night-host";
                        voice = Some "campaign.night.visit";
                        button = Assets.text "campaign.next";
                        ack =
                          (fun () ->
                            camp.dlg <-
                              Camp_note
                                {
                                  title = Assets.text "campaign.night.meal.title";
                                  body = Assets.text "campaign.night.meal";
                                  portrait = Some "night-soup";
                                  voice = Some "campaign.night.meal";
                                  button = Assets.text "campaign.next";
                                  ack =
                                    (fun () ->
                                      camp.dlg <-
                                        Camp_note
                                          {
                                            title = Assets.text "campaign.night.out.title";
                                            body = Assets.text "campaign.night.out";
                                            portrait = None;
                                            voice = Some "campaign.night.out";
                                            button = Assets.text "campaign.continue";
                                            ack = (fun () -> Prefs.mark_night_rested (Prefs.load ()));
                                          });
                                });
                      });
            }
      else
        match List.assoc_opt "antimancer" Campaign.isolate_path with
        | Some (only :: _)
          when List.mem "antimancer" completed
               && (not (List.mem only completed))
               && not (Prefs.campaign_wake_far p) ->
            camp.dlg <-
              Camp_note
                {
                  title = Assets.text "campaign.antimancer.wake.title";
                  body = Assets.text "campaign.antimancer.wake";
                  portrait = None;
                  voice = Some "campaign.antimancer.wake";
                  button = Assets.text "campaign.continue";
                  ack = (fun () -> Prefs.mark_wake_far (Prefs.load ()));
                }
        | _ -> ()
    with _ -> ()

let new_campaign ?(from_game = false) () =
  let completed, _ = campaign_progress () in
  let night = if Campaign.chapter_of completed = Campaign.Night then 1. else 0. in
  let camp =
    {
      dlg = Camp_none;
      night = (if from_game then night else if night = 1. then 0. else 0.);
      night_target = night;
      pending_fight = None;
      pending_epilogue = false;
      pending_lobby = false;
      show_settings = false;
      gs = game_settings_from_prefs ();
    }
  in
  maybe_notes camp;
  camp

let draw_campaign_intro lobby ~start =
  click_full (fun () -> close_dialog "campaign-intro" (fun () -> lobby.show_campaign_intro <- false));
  let box = rect 156. 80. 520. 560. in
  paper box;
  on_click box (fun () -> ());
  voice_button ~key:"campaign.intro" ~box ();
  text_c ~font:paper_font ~size:22. ~color:ink box (box.y +. 16.) (Assets.text "campaign.title");
  let p = Prefs.load () in
  let id = Prefs.player_portrait p in
  draw_portrait_chooser ~x:box.x ~y:(box.y +. 56.) ~size:96. ~col_w:box.w id Table.player_portraits (fun v ->
      Prefs.set_player_portrait (Prefs.load ()) v);
  (* The class and difficulty, under the portrait: the house the player keeps
     from the first node to the last, and the bot time a fight uses. *)
  let sel_y = box.y +. 192. in
  let sel_w = 176. in
  (* Tag and box, centered as a pair. Two rows, class then difficulty. *)
  let sel_row y tag state items selected on_pick =
    let tag_w = text_w 14. tag in
    let gx = box.x +. ((box.w -. (tag_w +. 10. +. sel_w)) /. 2.) in
    text ~size:14. ~color:ink_soft gx (y +. 6.) tag;
    pselect ~size:16. ~width:sel_w ~state ~x:(gx +. tag_w +. 10.) ~y ~items ~selected ~on_pick
  in
  (* The difficulty is pills, like the bot time on the Game tab. *)
  let pill_row y tag items selected on_pick =
    let widths = List.map (fun (_, l) -> paper_btn_w ~size:16. l) items in
    let pills_w = List.fold_left (fun acc w -> acc +. w +. 6.) 0. widths -. 6. in
    let tag_w = text_w 14. tag in
    let gx = box.x +. ((box.w -. (tag_w +. 10. +. pills_w)) /. 2.) in
    text ~size:14. ~color:ink_soft gx (y +. 6.) tag;
    let bx = ref (gx +. tag_w +. 10.) in
    List.iter
      (fun ((v, label), w) ->
        pbutton ~selected:(v = selected) ~size:16. (rect !bx y w 28.) label (fun () -> on_pick v);
        bx := !bx +. w +. 6.)
      (List.combine items widths)
  in
  let lines = wrap ~font:paper_font 20. 440. (Assets.text "campaign.intro") in
  List.iteri
    (fun i l -> text_c ~font:paper_font ~size:20. ~color:ink box (box.y +. 270. +. (float i *. 26.)) l)
    lines;
  paper_btn_row ~size:16.
    ~cx:(box.x +. (box.w /. 2.))
    ~y:(box.y +. box.h -. 52.)
    [
      ( Assets.text "button.startcampaign",
        fun () ->
          drop_dialog ();
          lobby.show_campaign_intro <- false;
          start () );
      ( Assets.text "button.cancel",
        fun () -> close_dialog "campaign-intro" (fun () -> lobby.show_campaign_intro <- false) );
    ];
  (* The selector is drawn last: its list opens over the dialog and covers the
     difficulty pills above it. *)
  pill_row (sel_y +. 30.) "Difficulty" (campaign_difficulties ())
    (Prefs.campaign_difficulty p)
    (fun d -> Prefs.set_campaign_difficulty (Prefs.load ()) d);
  sel_row sel_y (Assets.text "campaign.class") lobby.class_select (campaign_classes ())
    (Table.campaign_class_of (Prefs.campaign_class p))
    (fun key -> Prefs.set_campaign_class (Prefs.load ()) key)

(* Complete a node without playing it: the Pass button on a passable fight,
   and the debug win button on an ordinary one. *)
let skip_fight camp n =
  Prefs.complete_campaign (Prefs.load ()) n.Campaign.id;
  camp.dlg <- Camp_none;
  let completed = Prefs.campaign_completed (Prefs.load ()) in
  if Campaign.is_finished completed then camp.pending_epilogue <- true
  else if Campaign.chapter_of completed = Campaign.Night then camp.night_target <- 1.

let draw_campaign (camp : campaign_ui) =
  camp.night <- camp.night +. ((camp.night_target -. camp.night) *. Float.min 1. (R.get_frame_time () *. 1.6));
  if abs_float (camp.night -. camp.night_target) < 0.002 then camp.night <- camp.night_target;
  let completed, here = campaign_progress () in
  let prefs = Prefs.load () in
  let chapter = Campaign.chapter_of completed in
  let open_ids = Campaign.available completed in
  let pulse = 8.4 +. (sin (R.get_time () *. 4.) *. 1.6) in
  (match texture (Assets.campaign "map") with
  | Some t -> Map_weather.draw_map ~night:camp.night t
  | None -> fill (rect 0. 0. vw vh) bg);
  List.iter
    (fun (e : Campaign.edge) ->
      match (Campaign.by_id e.from, Campaign.by_id e.toward) with
      | Some a, Some b when a.chapter = chapter && b.chapter = chapter ->
          let via_ok = match e.via with None -> true | Some v -> List.mem v completed in
          let lit = ((not (Campaign.is_playable a)) || List.mem a.id completed) && via_ok in
          draw_curve a b (if lit then 3.1 else 2.2) (if lit then rgba 237 199 82 217 else rgba 46 41 31 115)
      | _ -> ())
    (Campaign.edges ());
  List.iter
    (fun (n : Campaign.node) ->
      if n.chapter = chapter then (
        let x = map_x n.x and y = map_y n.y in
        if not (Campaign.is_playable n) then circle_at x y 5. (rgba 242 230 178 140)
        else if List.mem n.id completed then (
          circle_at x y 7.5 (rgba 107 82 36 230);
          circle_at x y 4.2 (rgba 209 173 77 242))
        else if List.mem n.id open_ids then (
          circle_at x y (pulse +. 6.) (rgba 242 209 71 71);
          circle_at x y pulse (rgba 250 219 87 242);
          circle_at x y 3.4 (rgba 51 31 10 230))
        else circle_at x y 5.5 (rgba 31 28 23 140);
        if n.id = here then (
          circle_at x y 12.5 (rgba 242 242 255 217);
          circle_at x y 9.5 (rgba 38 46 71 89))))
    (Campaign.nodes ());
  (match Campaign.by_id here with
  | None -> ()
  | Some n ->
      let face = rect (map_x n.x -. 14.) (map_y n.y -. 24.) 28. 28. in
      draw_face (Prefs.player_portrait prefs) face);
  List.iter
    (fun (n : Campaign.node) ->
      if n.chapter = chapter && Campaign.is_playable n && List.mem n.id open_ids then
        let r = rect (map_x n.x -. hit_r) (map_y n.y -. hit_r) (hit_r *. 2.) (hit_r *. 2.) in
        on_click r (fun () -> camp.dlg <- (if Campaign.is_fight n then Camp_fight n else Camp_meeting (n, true))))
    (Campaign.nodes ());
  let finished = Campaign.is_finished completed in
  let back = Assets.text "button.back" in
  pbutton ~size:16.
    (rect 16. 12. (paper_btn_w ~size:16. back) 26.)
    back
    (fun () -> camp.pending_lobby <- true);
  let restart = Assets.text "campaign.restart" in
  let rw = paper_btn_w ~size:16. restart in
  pbutton ~size:16. (rect (vw -. 16. -. rw) 12. rw 26.) restart (fun () -> camp.dlg <- Camp_restart);
  (* The campaign class and difficulty moved into the game settings dialog's
     Campaign tab; this button opens it there. *)
  let settings = Assets.text "button.settings" in
  let sw = paper_btn_w ~size:16. settings in
  pbutton ~size:16.
    (rect (vw -. 16. -. rw -. 10. -. sw) 12. sw 26.)
    settings
    (fun () ->
      camp.gs.tab <- 2;
      camp.show_settings <- true);
  (if debug_mode () then
     let label = "Reload map" in
     let w = paper_btn_w ~size:16. label in
     pbutton ~size:16. (rect (vw -. 16. -. w) 44. w 26.) label (fun () ->
         match Campaign.reload () with
         | Ok () -> ()
         | Error e -> prerr_endline ("campaign reload failed: " ^ e)));
  text_c ~font:bold ~size:22. ~color:fg (rect 0. 0. vw 0.) 16.
    (Assets.text (if finished then "campaign.complete" else "campaign.title"));
  text_c ~size:14. ~color:muted (rect 0. 0. vw 0.) 44.
    (Assets.text (if chapter = Campaign.Night then "campaign.night" else "campaign.day"));
  (if finished then
     let epi = Assets.text "campaign.epilogue" in
     let ew = paper_btn_w ~size:16. epi in
     pbutton ~size:16.
       (rect ((vw -. ew) /. 2.) (vh -. 48.) ew 28.)
       epi
       (fun () -> camp.pending_epilogue <- true));
  run_dialog "campaign" (camp.dlg <> Camp_none) (fun () ->
      match camp.dlg with
      | Camp_none -> ()
      | Camp_note n ->
          parchment_card ?voice_key:n.voice ~title:n.title ~portrait:n.portrait ~subtitle:"" ~message:n.body
            [
              ( n.button,
                fun () ->
                  camp.dlg <- Camp_none;
                  n.ack () );
            ]
      | Camp_restart ->
          let night = chapter = Campaign.Night in
          let buttons =
            (if night then
               [
                 ( Assets.text "campaign.restart.all",
                   fun () ->
                     Prefs.reset_campaign (Prefs.load ());
                     camp.dlg <- Camp_none;
                     camp.night_target <- 0. );
                 ( Assets.text "campaign.restart.night",
                   fun () ->
                     Prefs.reset_night_campaign (Prefs.load ());
                     camp.dlg <- Camp_none;
                     camp.night_target <- 1. );
               ]
             else
               [
                 ( Assets.text "button.yes",
                   fun () ->
                     Prefs.reset_campaign (Prefs.load ());
                     camp.dlg <- Camp_none;
                     camp.night_target <- 0. );
               ])
            @ [ (Assets.text "button.cancel", fun () -> camp.dlg <- Camp_none) ]
          in
          parchment_card ~voice_key:(if night then "campaign.restart.choice" else "campaign.restart.confirm")
            ~title:(Assets.text "campaign.restart")
            ~portrait:None ~subtitle:""
            ~message:(Assets.text (if night then "campaign.restart.choice" else "campaign.restart.confirm"))
            buttons
      | Camp_fight n -> (
          match n.fight with
          | None -> camp.dlg <- Camp_none
          | Some f ->
              let passable = Campaign.is_passable n in
              parchment_card
                ~voice_key:("campaign." ^ n.id ^ ".message")
                ~portrait_size:(112. *. f.portrait_scale)
                ~title:(Assets.text ("campaign." ^ n.id ^ ".name"))
                ~portrait:(Some f.portrait_id) ~subtitle:(mage_line n)
                ~message:(Assets.text ("campaign." ^ n.id ^ ".message"))
                (( Assets.text "button.fight",
                   fun () ->
                     camp.dlg <- Camp_none;
                     camp.pending_fight <- Some n )
                 ::
                 (if passable then [ (Assets.text "button.pass", fun () -> skip_fight camp n) ]
                  else if debug_mode () then [ (Assets.text "button.debugwin", fun () -> skip_fight camp n) ]
                  else [])
                @ [ (Assets.text "button.cancel", fun () -> camp.dlg <- Camp_none) ]))
      | Camp_meeting (n, intro) -> (
          match n.meeting with
          | None -> camp.dlg <- Camp_none
          | Some m when intro && m.intro ->
              let title = Assets.text ("campaign." ^ n.id ^ ".name") in
              let body = Assets.text ("campaign." ^ n.id ^ ".intro") in
              let voice = Some ("campaign." ^ n.id ^ ".intro") in
              let button = Assets.text "campaign.next" in
              let ack () = camp.dlg <- Camp_meeting (n, false) in
              camp.dlg <-
                (match m.intro_image with
                | Some image -> Camp_scene { image; title; body; voice; button; ack }
                | None -> Camp_note { title; body; portrait = None; voice; button; ack })
          | Some m ->
              let choices =
                match m.choices with
                | [] ->
                    let complete () =
                      Prefs.complete_campaign (Prefs.load ()) n.id;
                      camp.dlg <- Camp_none
                    in
                    (* A node may close on a narrator's aside over a picture
                       (the fairy sage's sleeping glade), shown before the
                       node completes. *)
                    let finish () =
                      if m.outro then
                        camp.dlg <-
                          Camp_scene
                            {
                              image = Option.value m.outro_image ~default:n.id;
                              title = Assets.text ("campaign." ^ n.id ^ ".name");
                              body = Assets.text ("campaign." ^ n.id ^ ".outro");
                              voice = Some ("campaign." ^ n.id ^ ".outro");
                              button = Assets.text "campaign.continue";
                              ack = complete;
                            }
                      else complete ()
                    in
                    let continue_click =
                      match Campaign.meeting_warning_key ~class_key:(Table.campaign_class ()) n.id with
                      | None -> finish
                      | Some key ->
                          fun () ->
                            camp.dlg <-
                              Camp_note
                                {
                                  title = Assets.text ("campaign." ^ n.id ^ ".name");
                                  body = Assets.text key;
                                  portrait = m.portrait_id;
                                  voice = Some key;
                                  button = Assets.text "campaign.continue";
                                  ack = finish;
                                }
                    in
                    [ (Assets.text "campaign.continue", continue_click) ]
                | cs ->
                    let finish (c : Campaign.choice) =
                      Prefs.complete_campaign (Prefs.load ()) ~extras:[ c.id ] n.id;
                      camp.dlg <- Camp_none
                    in
                    (* The innkeeper offers a bed: accepting shows the room, then
                       the waking line, before the node completes. *)
                    let innkeeper_rest () =
                      camp.dlg <-
                        Camp_scene
                          {
                            image = "innkeeper";
                            title = Assets.text ("campaign." ^ n.id ^ ".name");
                            body = Assets.text ("campaign." ^ n.id ^ ".rest");
                            voice = Some ("campaign." ^ n.id ^ ".rest");
                            button = Assets.text "campaign.continue";
                            ack =
                              (fun () ->
                                camp.dlg <-
                                  Camp_note
                                    {
                                      title = Assets.text ("campaign." ^ n.id ^ ".wake.title");
                                      body = Assets.text ("campaign." ^ n.id ^ ".wake");
                                      portrait = None;
                                      voice = Some ("campaign." ^ n.id ^ ".wake");
                                      button = Assets.text "campaign.continue";
                                      ack =
                                        (fun () ->
                                          Prefs.complete_campaign (Prefs.load ()) ~extras:[ "accept" ] n.id);
                                    });
                          }
                    in
                    List.map
                      (fun (c : Campaign.choice) ->
                        ( Assets.text ("campaign." ^ n.id ^ ".choice." ^ c.id),
                          fun () ->
                            if n.id = "innkeeper" && c.id = "accept" then innkeeper_rest () else finish c ))
                      cs
              in
              parchment_card ?image:m.image
                ~voice_key:("campaign." ^ n.id ^ ".message")
                ~portrait_size:(112. *. m.portrait_scale)
                ~title:(Assets.text ("campaign." ^ n.id ^ ".name"))
                ~portrait:m.portrait_id
                ~subtitle:
                  (if Option.is_some m.portrait_id then Assets.text ("campaign." ^ n.id ^ ".name") else "")
                ~message:(Assets.text ("campaign." ^ n.id ^ ".message"))
                choices)
      | Camp_scene s ->
          parchment_card ?voice_key:s.voice ?image:(Some s.image) ~title:s.title ~portrait:None
            ~subtitle:"" ~message:s.body
            [
              ( s.button,
                fun () ->
                  camp.dlg <- Camp_none;
                  s.ack () );
            ]);
  run_dialog "settings" camp.show_settings (fun () ->
      draw_game_settings camp.gs ~show_seed:false ~on_budget:ignore ~close:(fun () ->
          camp.show_settings <- false;
          camp.gs.seed_focus <- false))

let draw_epilogue ~menu =
  (match texture (Assets.campaign "epilogue") with Some t -> cover t | None -> fill (rect 0. 0. vw vh) bg);
  let line_h = 26. in
  let lines = wrap ~font:paper_font 20. 520. (Assets.text "campaign.epilogue") in
  let nlines = max 1 (List.length lines) in
  let box_w = 592. in
  let box_h = Float.min (vh -. 32.) (24. +. (float nlines *. line_h) +. 16. +. 48.) in
  let box = rect ((vw -. box_w) /. 2.) (vh -. box_h -. 32.) box_w box_h in
  paper box;
  voice_button ~top:false ~key:"campaign.epilogue" ~box ();
  List.iteri
    (fun i l -> text_c ~font:paper_font ~size:20. ~color:ink box (box.y +. 24. +. (float i *. line_h)) l)
    lines;
  paper_btn_row ~size:16.
    ~cx:(box.x +. (box.w /. 2.))
    ~y:(box.y +. box.h -. 48.)
    [ (Assets.text "campaign.epilogue.menu", menu) ]
