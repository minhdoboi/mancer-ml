#!/usr/bin/env python3
"""Bring the fear take into the game for Fear of Fear (fear house).

    python3 scripts/gen_fear_sound.py

Writes assets/sounds/fear.mp3 (and the woman's fear-woman.mp3), the clip
fear.fear (Fear of Fear) plays, the one matching the gender of the creature's
owner.  The recordings are kept as assets/source/audio/fear.mp3 and
fear.woman.mp3 so the clips can be rebuilt; the raw take is quiet (peak
~0.33), so it is normalised to the same 0.89 peak as the other clips and
trimmed to the 1.7s the twister animation runs (the recipe duration in
gui/fx_stage.ml); because it is still sounding at that cut, the last 0.45s is
eased out with a raised cosine instead of clicking off.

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
# One recording per voice: the man's is the default, the woman's a variant.
# The game picks one by the target creature's owner gender (Fear of Fear is a
# scream from the creature it destroys).
VOICES = [
    ("fear", "fear.mp3"),
    ("fear-woman", "fear.woman.mp3"),
]

OUT_LEN = 1.7  # seconds; the twister animation (gui/fx_stage.ml)
OUT_FADE = 0.45  # seconds to ease out; the dread is still sounding at the cut
PEAK = 0.89    # the source is quiet; lift it so the dread reads over the board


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
    for stem, src_name in VOICES:
        src = os.path.join(ROOT, "source", "audio", src_name)
        if not os.path.exists(src):
            raise SystemExit(f"missing source clip: {src}")
        x = decode(src)[: int(OUT_LEN * SR)]
        fi = int(0.02 * SR)  # the take opens on silence; ease in so it does not click
        x[:fi] *= np.linspace(0.0, 1.0, fi)
        fo = int(OUT_FADE * SR)  # the take is still sounding at the cut; die away smoothly
        x[-fo:] *= 0.5 * (1.0 + np.cos(np.pi * np.arange(fo) / fo))
        save(os.path.join(ROOT, "sounds", stem + ".mp3"), x)


if __name__ == "__main__":
    main()
