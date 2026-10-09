#!/usr/bin/env python3
"""Bring the wolf-howl takes into the game for the Shaman board.

    python3 scripts/gen_wolf_howl_sound.py

Writes assets/sounds/wolf_howl.mp3 and assets/sounds/wolf_howl_2.mp3 (mono
44.1k), the two howls gui/howl.ml plays over the shaman board.  The
recordings are kept as assets/source/audio/wolf_howl.mp3 and
wolf_howl_2.mp3 so the clips can be rebuilt; the raw takes are normalised to
the same 0.89 peak as the other clips.

The source clips live in the lfs-tracked assets/source/audio/, so this tool
only runs where they were kept.
"""
import os
import subprocess
import tempfile
import wave

import numpy as np

SR = 44100
ROOT = os.path.join(os.path.dirname(__file__), "..", "assets")
PEAK = 0.89  # the same headroom as the other clips

# One clip per howl: the first greets the board as it opens and repeats half a
# minute in, the second a minute and a half later (gui/howl.ml).
TAKES = [
    ("wolf_howl", "wolf_howl.mp3"),
    ("wolf_howl_2", "wolf_howl_2.mp3"),
]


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
    for stem, src_name in TAKES:
        src = os.path.join(ROOT, "source", "audio", src_name)
        if not os.path.exists(src):
            raise SystemExit(f"missing source clip: {src}")
        save(os.path.join(ROOT, "sounds", stem + ".mp3"), decode(src))


if __name__ == "__main__":
    main()
