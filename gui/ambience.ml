(* Background ambience streaming, independent of window presentation.

   Raylib refills music and procedural streams from the calling thread. On some
   window managers SwapBuffers can block for about a second while the window is
   unfocused or occluded, so calling these updates from the render loop starves
   the streams even when the window itself keeps running. This worker owns all
   ambient stream state; the render thread only publishes immutable control
   snapshots and joins the worker before closing the audio device. *)

module R = Raylib

type controls = { enabled : bool; lobby : bool; house : string }

type t = {
  controls : controls Atomic.t;
  stop : bool Atomic.t;
  worker : unit Domain.t;
}

let inactive = { enabled = false; lobby = false; house = "" }

let update ~dt c =
  let active house = c.enabled && c.house = house in
  let volume = Gui_draw.ambient_level in
  Ocean.update ~active:(c.enabled && (c.lobby || c.house = "wind")) ~wind:(c.house = "wind") ~volume;
  Rumble.update ~dt ~active:(active "elementalist") ~volume;
  Mountain_theme.update ~dt ~active:(active "mountainking") ~volume;
  Powermancer_theme.update ~dt ~active:(active "powermancer") ~volume;
  Plaguebringer_theme.update ~dt ~active:(active "plaguebringer") ~volume;
  Chronomaster_theme.update ~dt ~active:(active "chronomaster") ~volume;
  Tinker_theme.update ~dt ~active:(active "tinker") ~volume;
  Soulreaper_theme.update ~dt ~active:(active "reaper") ~volume;
  Soulbinder_theme.update ~dt ~active:(active "soulbinder") ~volume;
  Choir.update ~active:(active "limbo") ~volume;
  Drums.update ~dt ~active:(active "spiritshaman") ~volume;
  Howl.update ~dt ~active:(active "shaman") ~volume;
  Magnet.update ~dt ~active:(active "kinetician") ~volume

let unload () =
  Ocean.unload ();
  Rumble.unload ();
  Mountain_theme.unload ();
  Powermancer_theme.unload ();
  Plaguebringer_theme.unload ();
  Chronomaster_theme.unload ();
  Tinker_theme.unload ();
  Soulreaper_theme.unload ();
  Soulbinder_theme.unload ();
  Choir.unload ();
  Drums.unload ();
  Howl.unload ();
  Magnet.unload ()

let worker_main controls stop =
  try
    Fun.protect ~finally:unload (fun () ->
      let previous = ref (Unix.gettimeofday ()) in
      while not (Atomic.get stop) do
        let now = Unix.gettimeofday () in
        let dt = Float.min 0.1 (Float.max 0. (now -. !previous)) in
        previous := now;
        update ~dt (Atomic.get controls);
        Unix.sleepf 0.005
      done)
  with e -> Printf.eprintf "mancer: ambience worker: %s\n%!" (Printexc.to_string e)

let start () =
  (* This is process-wide raylib state, not a per-stream setting. Set it once,
     before either thread creates a stream, rather than changing it from the
     procedural stream constructors. Ocean and Choir both use this chunk size. *)
  R.set_audio_stream_buffer_size_default Ocean.chunk;
  let controls = Atomic.make inactive in
  let stop = Atomic.make false in
  let worker = Domain.spawn (fun () -> worker_main controls stop) in
  { controls; stop; worker }

let publish t ~enabled ~lobby ~house = Atomic.set t.controls { enabled; lobby; house }

let stop t =
  Atomic.set t.stop true;
  Domain.join t.worker
