(* Wolf howls over the Shaman board, the ghost wolf calling through the fog.
   Two one-shot clips: the first greets the board the moment it opens, again
   half a minute in, and the second a minute and a half later. Same ambient
   toggle as the ocean, the earthquake rumble, the choir and the drums. *)

open Mancer
module R = Raylib

let first_at = 30.0 (* seconds into the board before the first howl repeats *)
let second_at = first_at +. 90.0 (* the second, a minute and a half after it *)
let level = 0.85 (* the clip sits under the effects, like the other board beds *)

type t = {
  howl : R.Sound.t;
  second : R.Sound.t;
  mutable clock : float; (* seconds the board has been up *)
  mutable intro_done : bool;
  mutable first_done : bool;
  mutable second_done : bool;
  mutable was_active : bool;
}

let state : t option ref = ref None

let load name =
  match Assets.sound name with
  | None -> None
  | Some path ->
      let s = R.load_sound path in
      if R.is_sound_valid s then Some s else None

let create () =
  match (load "wolf_howl", load "wolf_howl_2") with
  | Some howl, Some second ->
      Some
        {
          howl;
          second;
          clock = 0.;
          intro_done = false;
          first_done = false;
          second_done = false;
          was_active = false;
        }
  | _ -> None

let fire s v =
  R.set_sound_volume s v;
  R.play_sound s

(* A fresh board starts the whole sequence over. Needed because a rematch, a
   replay or a side switch builds the new game straight from the old one, so
   the board never goes inactive and the [was_active] edge never fires. The
   render thread only requests the reset; the audio worker applies it. *)
let reset_requested = Atomic.make false
let reset () = Atomic.set reset_requested true

let apply_reset () =
  if Atomic.exchange reset_requested false then
    Option.iter
      (fun w ->
        R.stop_sound w.howl;
        R.stop_sound w.second;
        w.clock <- 0.;
        w.intro_done <- false;
        w.first_done <- false;
        w.second_done <- false;
        w.was_active <- false)
      !state

let update ~dt ~active ~volume =
  apply_reset ();
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun w ->
      (* a fresh visit starts the clock from the top and lets every howl sound again *)
      if active && not w.was_active then (
        w.clock <- 0.;
        w.intro_done <- false;
        w.first_done <- false;
        w.second_done <- false);
      w.was_active <- active;
      if active then (
        w.clock <- w.clock +. dt;
        let v = level *. volume () in
        if not w.intro_done then (
          w.intro_done <- true;
          fire w.howl v);
        if (not w.first_done) && w.clock >= first_at then (
          w.first_done <- true;
          fire w.howl v);
        if (not w.second_done) && w.clock >= second_at then (
          w.second_done <- true;
          fire w.second v))
      else if not (R.is_sound_playing w.howl || R.is_sound_playing w.second) then (
        R.unload_sound w.howl;
        R.unload_sound w.second;
        state := None))
    !state

let unload () =
  Option.iter
    (fun w ->
      R.stop_sound w.howl;
      R.stop_sound w.second;
      R.unload_sound w.howl;
      R.unload_sound w.second)
    !state;
  state := None
