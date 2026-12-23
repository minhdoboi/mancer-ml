(* Soulbinder's board ambience: an owl calls after five seconds, then once
   every thirty seconds. Same ambient toggle as the other board beds. *)

open Mancer
module R = Raylib

let first_at = 5.0
let interval = 30.0
let level = 0.85 (* the clip sits under the effects, like the other board beds *)

type t = {
  owl : R.Sound.t;
  mutable clock : float; (* seconds the board has been up *)
  mutable next_at : float;
  mutable was_active : bool;
}

let state : t option ref = ref None

let create () =
  match Assets.sound "owl" with
  | None -> None
  | Some path ->
      let owl = R.load_sound path in
      if R.is_sound_valid owl then Some { owl; clock = 0.; next_at = first_at; was_active = false } else None

(* A fresh board starts the schedule over. Needed because a rematch, a replay
   or a side switch builds the new game straight from the old one, so the board
   never goes inactive and the [was_active] edge never fires. The render thread
   only requests the reset; the audio worker applies it. *)
let reset_requested = Atomic.make false
let reset () = Atomic.set reset_requested true

let apply_reset () =
  if Atomic.exchange reset_requested false then
    Option.iter
      (fun s ->
        R.stop_sound s.owl;
        s.clock <- 0.;
        s.next_at <- first_at;
        s.was_active <- false)
      !state

let update ~dt ~active ~volume =
  apply_reset ();
  (match !state with None when active -> state := create () | _ -> ());
  Option.iter
    (fun s ->
      (* a fresh visit starts the clock from the top *)
      if active && not s.was_active then (
        s.clock <- 0.;
        s.next_at <- first_at);
      s.was_active <- active;
      if active then (
        s.clock <- s.clock +. dt;
        if s.clock >= s.next_at then (
          R.set_sound_volume s.owl (level *. volume ());
          R.play_sound s.owl;
          s.next_at <- s.next_at +. interval))
      else if not (R.is_sound_playing s.owl) then (
        R.unload_sound s.owl;
        state := None))
    !state

let unload () =
  Option.iter
    (fun s ->
      R.stop_sound s.owl;
      R.unload_sound s.owl)
    !state;
  state := None
