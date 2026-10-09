#!/usr/bin/env python3
"""Bring the shaman-drum take into the game for the Spiritshaman board.

    python3 scripts/gen_shaman_sound.py

Writes assets/sounds/shaman.mp3 (mono 44.1k), the drum bed the spiritshaman
board loops while it plays.  The recording is kept as
assets/source/audio/shaman.mp3 so the bed can be rebuilt; the raw take is
quiet and five seconds long, so it is normalised to the same 0.89 peak as the
other clips and trimmed to its repeat (found by matching the opening against
the rest of the take), the samples just past the repeat crossfaded over the
head — gui/drums.ml keeps the clip looping and shapes the foreground /
background rhythm with an envelope.  scripts/find_loop.py runs the same search
on any clip; docs/tech/audio-loops.md explains it.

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
OUT = os.path.join(ROOT, "sounds", "shaman.mp3")
SRC = os.path.join(ROOT, "source", "audio", "shaman.mp3")

PEAK = 0.89    # the source is quiet; lift it so the drums read over the board
XFADE = 0.12   # seconds of tail blended over the head so the loop has no seam
MATCH = 0.50   # seconds of the opening compared against the take to find the loop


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


def loop_point(x, match):
    """Sample index where [x] starts repeating: the opening [match] seconds are
    matched against every window in the back half and the strongest match is
    taken as the next pass of the same bar.  Picking the loop point this way
    makes the tail rejoin the head in phase, instead of over a different beat
    (which doubled the drum and swallowed the downbeat)."""
    n = len(x)
    w = int(match * SR)
    head = x[:w]
    corr = np.correlate(x, head, "valid")           # dot(head, x[i:i+w])
    energy = np.concatenate([[0.0], np.cumsum(x * x)])
    energy = energy[w:] - energy[:-w]               # energy of each window
    score = corr / (np.sqrt(np.maximum(energy, 1e-12)) * (np.linalg.norm(head) + 1e-9))
    start = max(1, n // 2)                          # the repeat lives in the back half
    return start + int(np.argmax(score[start : n - w + 1]))


def loopify(x, xfade):
    """[x] cut to a seamless loop at its detected repeat: the [xfade] samples
    just past the loop point are blended over the head, so the loop rejoins in
    phase without a step or an overlapping beat."""
    length = loop_point(x, MATCH)
    out = x[:length].copy()
    w = np.linspace(0.0, 1.0, xfade)
    out[:xfade] = x[:xfade] * w + x[length : length + xfade] * (1.0 - w)
    return out


def save(path, x, peak=PEAK):
    x = np.tanh(x)                             # soft clip the boosted transient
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
    save(OUT, loopify(decode(SRC), int(XFADE * SR)))


if __name__ == "__main__":
    main()
