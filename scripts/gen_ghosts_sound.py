#!/usr/bin/env python3
"""Bring the ghost take into the game for Ghost Invasion (fear house).

    python3 scripts/gen_ghosts_sound.py

Writes assets/sounds/ghosts.mp3 (mono 44.1k), the clip fear.invasion (Ghost
Invasion) plays.  The recording is kept as assets/source/audio/ghosts.mp3 so
the clip can be rebuilt; the raw take is quiet (peak ~0.15) and its first
swell has faded by the end of the sweep, so it is normalised to the same 0.89
peak as the other clips and kept to 2.6s: the 1.8s the invasion animation runs
(ghost_invasion_duration in gui/fx_dedicated.ml) plus a tail.  The ghosts
cross the board fast, so the clip begins easing from the midpoint (0.9s) and
dies away over the second half and that tail, still fading after the sweep has
finished.

The source clip lives in the lfs-tracked assets/source/audio/, so this tool
only runs where it was kept.
"""
import os
import subprocess
import tempfile
import wave

import numpy as np

SR = 44100
ROOT = os.path.join(os.path.dirname(__file__), "..", "assets")
OUT = os.path.join(ROOT, "sounds", "ghosts.mp3")
SRC = os.path.join(ROOT, "source", "audio", "ghosts.mp3")

OUT_LEN = 2.6    # seconds; the 1.8s invasion plus the tail the clip fades into
FADE_FROM = 0.9  # the fast sweep is halfway across; begin easing there
PEAK = 0.89      # the source is quiet; lift it so the ghosts read over the board


def decode(path):
    """[path] decoded to mono 44.1k float in [-1, 1]."""
    with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as tf:
        wav = tf.name
    subprocess.run(
        ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(SR), wav],
        check=True,
    )
    with wave.open(wav, "rb") as w:
        x = np.frombuffer(w.readframes(w.getnframes()), dtype="<i2").astype(np.float64) / 32768.0
    os.unlink(wav)
    return x


def save(path, x, peak=PEAK):
    x = np.tanh(x)                             # soft clip any boosted transient
    x = x / (np.max(np.abs(x)) + 1e-9) * peak
    with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as tf:
        p = tf.name
    with wave.open(p, "wb") as w:
        w.setnchannels(1)
        w.setsampwidth(2)
        w.setframerate(SR)
        w.writeframes((x * 32767).astype("<i2").tobytes())
    subprocess.run(
        ["ffmpeg", "-y", "-loglevel", "error", "-i", p, "-codec:a", "libmp3lame", "-b:a", "128k", path],
        check=True,
    )
    os.unlink(p)
    print("wrote", path, f"{len(x) / SR:.2f}s")


def main():
    if not os.path.exists(SRC):
        raise SystemExit(f"missing source clip: {SRC}")
    x = decode(SRC)[: int(OUT_LEN * SR)]
    fi = int(0.02 * SR)  # the take opens on silence; ease in so it does not click
    x[:fi] *= np.linspace(0.0, 1.0, fi)
    fo = int((OUT_LEN - FADE_FROM) * SR)  # die away over the second half and the tail
    x[-fo:] *= 0.5 * (1.0 + np.cos(np.pi * np.arange(fo) / fo))
    save(OUT, x)


if __name__ == "__main__":
    main()
