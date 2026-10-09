(* Magnet hums over the Kinetician board. Two clips alternate: each is started
   from the top and fades in over its own slot, and the fade-out reaches
   silence in the quiet gap the clip itself carries before its tail, so one
   pulse is separated from the next by quiet. The clips carry a different
   first phrase, so each gets its own slot rather than a shared interval.
   Played as music streams because the envelope follows the active playhead.
   Same ambient toggle as the ocean, the earthquake rumble, the choir, the
   drums and the howl. *)

open Mancer
module R = Raylib

let slot_a = 10.0 (* magnet: first phrase ends ~9.1s, its silence runs to ~10.3s *)
let slot_b = 16.0 (* magnet_2: first phrase ends ~13.6s, its silence runs to ~16.8s *)
let fade_in = 1.5 (* seconds easing a pulse in *)
let fade_out = 1.5 (* seconds easing it back to silence at the end of its slot *)
let level = 0.7 (* under the effects, like the other board beds *)
let ambient_time = 1.5 (* seconds to ease the bed in and out with the board *)

type t = {
  a : R.Music.t; (* magnet *)
  b : R.Music.t; (* magnet_2 *)
  mutable on_b : bool; (* which clip owns the current slot *)
  mutable clock : float; (* seconds into the current slot *)
  mutable ambient : float; (* 0..1, follows the board and the sound toggle *)
  mutable was_active : bool;
}

let state : t option ref = ref None

let create () =
  match (Assets.sound "magnet", Assets.sound "magnet_2") with
  | Some pa, Some pb ->
      let a = R.load_music_stream pa in
      let b = R.load_music_stream pb in
      if R.is_music_valid a && R.is_music_valid b then (
        R.Music.set_looping a true;
        R.Music.set_looping b true;
        R.set_music_volume a 0.;
        R.set_music_volume b 0.;
        R.play_music_stream a;
        Some { a; b; on_b = false; clock = 0.; ambient = 0.; was_active = false })
      else (
        if R.is_music_valid a then R.unload_music_stream a;
        if R.is_music_valid b then R.unload_music_stream b;
        None)
  | _ -> None

let current m = if m.on_b then m.b else m.a
let slot m = if m.on_b then slot_b else slot_a

(* One in, hold, one out, reaching silence exactly at the end of the slot so
   the next pulse can start from the top without a click. *)
let envelope s t =
  if t < fade_in then t /. fade_in
  else
    let out_at = s -. fade_out in
    if t >= out_at then Float.max 0. ((s -. t) /. fade_out)
    else 1.

(* Restart the whole alternation from the first clip (a fresh visit). *)
let restart m =
  R.stop_music_stream m.a;
  R.stop_music_stream m.b;
  R.set_music_volume m.a 0.;
  R.set_music_volume m.b 0.;
  m.on_b <- false;
  m.clock <- 0.;
  R.seek_music_stream m.a 0.;
  R.play_music_stream m.a

(* Hand the next slot to the other clip. *)
let switch m =
  R.stop_music_stream (current m);
  R.set_music_volume (current m) 0.;
  m.on_b <- not m.on_b;
  R.seek_music_stream (current m) 0.;
  R.play_music_stream (current m)

let update ~active ~volume =
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun m ->
      let dt = Float.min 0.1 (R.get_frame_time ()) in
      let step = dt /. ambient_time in
      m.ambient <- (if active then Float.min 1. (m.ambient +. step) else Float.max 0. (m.ambient -. step));
      (* a fresh visit starts the alternation from the first clip *)
      if active && not m.was_active then restart m;
      m.was_active <- active;
      if active then (
        m.clock <- m.clock +. dt;
        if m.clock >= slot m then (
          m.clock <- m.clock -. slot m;
          switch m));
      if active || m.ambient > 0. then (
        let c = current m in
        R.update_music_stream c;
        R.set_music_volume c (envelope (slot m) m.clock *. level *. m.ambient *. volume ()))
      else (
        R.stop_music_stream m.a;
        R.stop_music_stream m.b;
        R.unload_music_stream m.a;
        R.unload_music_stream m.b;
        state := None))
    !state

let unload () =
  Option.iter
    (fun m ->
      R.stop_music_stream m.a;
      R.stop_music_stream m.b;
      R.unload_music_stream m.a;
      R.unload_music_stream m.b)
    !state;
  state := None
