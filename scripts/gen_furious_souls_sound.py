#!/usr/bin/env python3
"""Bring the recorded soul volley into the game for Furious Souls.

    python3 scripts/gen_furious_souls_sound.py

Writes assets/sounds/furioussouls.mp3 (mono 44.1k), the clip reaper.furious
plays through the usual English-card-name sound lookup.  The recording is kept
as assets/source/audio/furious-souls.mp3 so the clip can be rebuilt.  The full
six-second take, including its natural leading and trailing silence, is kept;
its quiet peak is normalised to the same 0.89 peak as the other recorded clips,
with short edge fades so neither end clicks.

The source clip lives in the lfs-tracked assets/source/audio/, so this tool
only runs where it was kept.
"""
import os
import subprocess
import tempfile
import wave

import numpy as np

SR = 44100
PROJECT = os.path.join(os.path.dirname(__file__), "..")
ROOT = os.path.join(PROJECT, "assets")
TMP = os.path.join(PROJECT, ".tmp")
OUT = os.path.join(ROOT, "sounds", "furioussouls.mp3")
SRC = os.path.join(ROOT, "source", "audio", "furious-souls.mp3")
PEAK = 0.89


def decode(path):
    """[path] decoded to mono 44.1k float in [-1, 1]."""
    with tempfile.TemporaryDirectory(dir=TMP) as tmp:
        wav = os.path.join(tmp, "source.wav")
        subprocess.run(
            ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(SR), wav],
            check=True,
        )
        with wave.open(wav, "rb") as w:
            return np.frombuffer(w.readframes(w.getnframes()), dtype="<i2").astype(np.float64) / 32768.0


def save(path, x):
    x = np.tanh(x)  # soft clip any boosted transient
    x = x / (np.max(np.abs(x)) + 1e-9) * PEAK
    with tempfile.TemporaryDirectory(dir=TMP) as tmp:
        wav = os.path.join(tmp, "output.wav")
        with wave.open(wav, "wb") as w:
            w.setnchannels(1)
            w.setsampwidth(2)
            w.setframerate(SR)
            w.writeframes((x * 32767).astype("<i2").tobytes())
        subprocess.run(
            ["ffmpeg", "-y", "-loglevel", "error", "-i", wav, "-codec:a", "libmp3lame", "-b:a", "128k", path],
            check=True,
        )
    print("wrote", path, f"{len(x) / SR:.2f}s")


def main():
    if not os.path.exists(SRC):
        raise SystemExit(f"missing source clip: {SRC}")
    os.makedirs(TMP, exist_ok=True)
    x = decode(SRC)
    fi = int(0.02 * SR)
    x[:fi] *= np.linspace(0.0, 1.0, fi)
    fo = int(0.03 * SR)
    x[-fo:] *= np.linspace(1.0, 0.0, fo)
    save(OUT, x)


if __name__ == "__main__":
    main()
