#!/usr/bin/env python3
"""Bring the sparkling-stars take into the game for Sexual Bond (joy house).

    python3 scripts/gen_stars_sound.py

Writes assets/sounds/stars.mp3 (mono 44.1k), the clip joy.bond (Sexual Bond)
plays.  The recording is kept as assets/source/audio/stars.mp3 so the clip can
be rebuilt; the raw take is quiet (peak ~0.14) and its sparkle dies away well
before the end, so it is normalised to the same 0.89 peak as the other clips
and trimmed to the 2.35s the pink pollen animation runs (pollen_duration in
gui/fx_particles.ml), with short fades so neither end clicks.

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
OUT = os.path.join(ROOT, "sounds", "stars.mp3")
SRC = os.path.join(ROOT, "source", "audio", "stars.mp3")

OUT_LEN = 2.35  # seconds; the pink pollen animation (pollen_duration)
PEAK = 0.89     # the source is quiet; lift it so the sparkle reads over the board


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
    fo = int(0.03 * SR)  # fade the cut tail out with the animation
    x[-fo:] *= np.linspace(1.0, 0.0, fo)
    save(OUT, x)


if __name__ == "__main__":
    main()
