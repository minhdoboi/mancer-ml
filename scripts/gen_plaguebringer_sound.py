#!/usr/bin/env python3
"""Bring the plague theme into the game for the Plaguebringer board.

    python3 scripts/gen_plaguebringer_sound.py

Writes assets/sounds/plaguebringer_bg.mp3 (mono 44.1k), the loop played by
gui/plaguebringer_theme.ml. The source is
assets/source/audio/plaguebringer_bg.mp3. Its opening and ending do not match,
so the last half second is crossfaded over the first half second with an
equal-power fade and the tail is trimmed. The recording is normalised to the
same 0.89 peak as the other clips; gui/plaguebringer_theme.ml raises its level
to compensate for the quiet body between the sample's peaks.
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
OUT = os.path.join(ROOT, "sounds", "plaguebringer_bg.mp3")
SRC = os.path.join(ROOT, "source", "audio", "plaguebringer_bg.mp3")
PEAK = 0.89
XFADE = 0.5


def decode(path):
    """Decode [path] to mono 44.1k float in [-1, 1]."""
    with tempfile.TemporaryDirectory(dir=TMP) as tmp:
        wav = os.path.join(tmp, "source.wav")
        subprocess.run(
            ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(SR), wav],
            check=True,
        )
        with wave.open(wav, "rb") as w:
            return np.frombuffer(w.readframes(w.getnframes()), dtype="<i2").astype(np.float64) / 32768.0


def loopify(x):
    """Crossfade the tail over the head, leaving a seamless shorter loop."""
    fade = int(XFADE * SR)
    if len(x) <= 2 * fade:
        raise ValueError("source is too short for the loop crossfade")
    out = x[:-fade].copy()
    t = np.linspace(0.0, np.pi / 2.0, fade)
    out[:fade] = x[:fade] * np.sin(t) + x[-fade:] * np.cos(t)
    return out


def save(path, x):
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
    save(OUT, loopify(decode(SRC)))


if __name__ == "__main__":
    main()
