(* Chronomaster's board bed: the clock loop eases in and out with the board,
   while a bell sounds once a minute. It follows the same ambient setting as
   the other board beds. *)

open Mancer
module R = Raylib

let level = 0.02
let bell_level = 0.85 (* the clip sits under the effects, like the other board beds *)
let bell_interval = 60.0
let fade_time = 1.5 (* seconds to ease in and out *)

type t = {
  music : R.Music.t;
  bell : R.Sound.t option;
  mutable fade : float;
  mutable clock : float; (* seconds the board has been up *)
  mutable next_bell : float;
  mutable was_active : bool;
}

let state : t option ref = ref None

let load_bell () =
  match Assets.sound "bell" with
  | None -> None
  | Some path ->
      let bell = R.load_sound path in
      if R.is_sound_valid bell then Some bell else None

let create () =
  match Assets.sound "chronomaster_bg" with
  | None -> None
  | Some path ->
      let music = R.load_music_stream path in
      if R.is_music_valid music then (
        R.Music.set_looping music true;
        R.set_music_volume music 0.;
        R.play_music_stream music;
        Some
          {
            music;
            bell = load_bell ();
            fade = 0.;
            clock = 0.;
            next_bell = bell_interval;
            was_active = false;
          })
      else None

(* A fresh board starts the minute schedule over. Needed because a rematch, a
   replay or a side switch builds the new game straight from the old one, so
   the board never goes inactive and the [was_active] edge never fires. The
   render thread only requests the reset; the audio worker applies it. *)
let reset_requested = Atomic.make false
let reset () = Atomic.set reset_requested true

let apply_reset () =
  if Atomic.exchange reset_requested false then
    Option.iter
      (fun m ->
        Option.iter R.stop_sound m.bell;
        m.clock <- 0.;
        m.next_bell <- bell_interval;
        m.was_active <- false)
      !state

let update ~dt ~active ~volume =
  apply_reset ();
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun m ->
      (* a fresh visit starts the minute schedule from the top *)
      if active && not m.was_active then (
        m.clock <- 0.;
        m.next_bell <- bell_interval);
      if m.was_active && not active then Option.iter R.stop_sound m.bell;
      m.was_active <- active;
      if active then (
        m.clock <- m.clock +. dt;
        if m.clock >= m.next_bell then (
          Option.iter
            (fun bell ->
              R.set_sound_volume bell (bell_level *. volume ());
              R.play_sound bell)
            m.bell;
          m.next_bell <- m.next_bell +. bell_interval));
      let target = if active then 1. else 0. in
      let step = dt /. fade_time in
      m.fade <-
        (if m.fade < target then Float.min target (m.fade +. step) else Float.max target (m.fade -. step));
      if m.fade <= 0. && not active then (
        R.stop_music_stream m.music;
        R.unload_music_stream m.music;
        Option.iter R.unload_sound m.bell;
        state := None)
      else (
        R.update_music_stream m.music;
        R.set_music_volume m.music (m.fade *. level *. volume ())))
    !state

let unload () =
  Option.iter
    (fun m ->
      R.stop_music_stream m.music;
      R.unload_music_stream m.music;
      Option.iter
        (fun bell ->
          R.stop_sound bell;
          R.unload_sound bell)
        m.bell)
    !state;
  state := None
