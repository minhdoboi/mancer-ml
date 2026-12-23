(* Plaguebringer's board bed: a looping theme that eases in and out with the
   board. It follows the same ambient setting as the other board beds. The
   sample is quiet between its peaks, so it uses a higher level than the
   brighter house themes. *)

open Mancer
module R = Raylib

let level = 0.2
let fade_time = 1.5 (* seconds to ease in and out *)

type t = { music : R.Music.t; mutable fade : float }

let state : t option ref = ref None

let create () =
  match Assets.sound "plaguebringer_bg" with
  | None -> None
  | Some path ->
      let music = R.load_music_stream path in
      if R.is_music_valid music then (
        R.Music.set_looping music true;
        R.set_music_volume music 0.;
        R.play_music_stream music;
        Some { music; fade = 0. })
      else None

let update ~dt ~active ~volume =
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun m ->
      let target = if active then 1. else 0. in
      let step = dt /. fade_time in
      m.fade <-
        (if m.fade < target then Float.min target (m.fade +. step) else Float.max target (m.fade -. step));
      if m.fade <= 0. && not active then (
        R.stop_music_stream m.music;
        R.unload_music_stream m.music;
        state := None)
      else (
        R.update_music_stream m.music;
        R.set_music_volume m.music (m.fade *. level *. volume ())))
    !state

let unload () =
  Option.iter
    (fun m ->
      R.stop_music_stream m.music;
      R.unload_music_stream m.music)
    !state;
  state := None
