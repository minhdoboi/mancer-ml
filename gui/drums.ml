(* Shaman drums for the Spiritshaman board. The drum loop runs the whole time
   the board is up; an envelope lifts it into the foreground for twenty
   seconds, eases it down over ten seconds to a quiet background bed (it never
   falls silent), holds there, then brings it back up at the top of the next
   round. Same ambient toggle as the ocean, the earthquake rumble and the
   choir. *)

open Mancer
module R = Raylib

let level = 0.7 (* under the effects, like the other board beds *)
let foreground = 20.0 (* seconds of drums at full level *)
let fade = 10.0 (* seconds easing down to the background bed *)
let hold = 10.0 (* seconds on the background bed before rising again *)
let cycle = foreground +. fade +. hold
let background_level = 0.28 (* the bed never falls silent *)
let ease = 1.5 (* seconds at the end of the round to rise back to full *)
let ambient_time = 1.5 (* seconds to ease the bed in and out with the board *)

type t = {
  music : R.Music.t;
  mutable clock : float; (* seconds into the forty-second round *)
  mutable ambient : float; (* 0..1, follows the board and the sound toggle *)
  mutable was_active : bool;
}

let state : t option ref = ref None

let create () =
  match Assets.sound "shaman" with
  | None -> None
  | Some path ->
      let music = R.load_music_stream path in
      if R.is_music_valid music then (
        R.Music.set_looping music true;
        R.set_music_volume music 0.;
        R.play_music_stream music;
        Some { music; clock = 0.; ambient = 0.; was_active = false })
      else None

(* Full for [foreground], eased down to the background over [fade], held
   there, then lifted back to full over the last [ease] seconds so the round
   starts from a level again. *)
let envelope t =
  if t < foreground then 1.
  else if t < foreground +. fade then begin
    let u = (t -. foreground) /. fade in
    1. -. ((1. -. background_level) *. u)
  end
  else
    let rise = cycle -. ease in
    if t >= rise then background_level +. ((1. -. background_level) *. ((t -. rise) /. ease))
    else background_level

let update ~active ~volume =
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun d ->
      let dt = Float.min 0.1 (R.get_frame_time ()) in
      let step = dt /. ambient_time in
      d.ambient <- (if active then Float.min 1. (d.ambient +. step) else Float.max 0. (d.ambient -. step));
      (* a fresh visit starts the round from the top *)
      if active && not d.was_active then d.clock <- 0.;
      d.was_active <- active;
      if active then (
        d.clock <- d.clock +. dt;
        if d.clock >= cycle then d.clock <- d.clock -. cycle;
        R.update_music_stream d.music;
        R.set_music_volume d.music (envelope d.clock *. level *. d.ambient *. volume ()))
      else if d.ambient <= 0. then (
        R.stop_music_stream d.music;
        R.unload_music_stream d.music;
        state := None)
      else (
        R.update_music_stream d.music;
        R.set_music_volume d.music (envelope d.clock *. level *. d.ambient *. volume ())))
    !state

let unload () =
  Option.iter
    (fun d ->
      R.stop_music_stream d.music;
      R.unload_music_stream d.music)
    !state;
  state := None
