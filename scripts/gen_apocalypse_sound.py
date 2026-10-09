#!/usr/bin/env python3
"""Mix the recorded scream into the Apocalypse blast (anger house).

    python3 scripts/gen_apocalypse_sound.py

Writes assets/sounds/apocalypse.mp3 (and the woman's apocalypse-woman.mp3),
the clip anger.apocalypse (Apocalypse) plays, the one matching the caster's
gender.  The work is the same as the Inferno mix (gen_inferno_sound.py): the
bed is the original apocalypse recording, kept as
assets/source/audio/apocalypse-fire.mp3 so the mix can be rebuilt; a scream
(assets/source/audio/scream.mp3, or scream.woman.mp3) is trimmed to its voice,
laid a breath behind the blast, and summed under a soft clip.  The cry opens
low so the blast is heard with it, swells to full, then is progressively
attenuated to nothing as the rumble runs on, so the fire comes over it.  Both
source clips live in the lfs-tracked assets/source/audio/, so this tool only
runs where they were kept.

The clip runs 2.6s, matching the Fire apocalypse animation (gui/fx_stage.ml):
the scream is gone by the end and the dying rumble is the last thing heard.
"""
import os
import subprocess
import tempfile
import wave

import numpy as np

SR = 44100
ROOT = os.path.join(os.path.dirname(__file__), "..", "assets")
FIRE = os.path.join(ROOT, "source", "audio", "apocalypse-fire.mp3")
# One recording per voice: the man's is the default, the woman's a variant.
VOICES = [
    ("apocalypse", "scream.mp3"),
    ("apocalypse-woman", "scream.woman.mp3"),
]

SCREAM_AT = 0.05    # the cry enters just after the blast hits
SCREAM_GAIN = 0.70  # the voice sits under the fire, loud enough to read
SCREAM_START = 0.45 # but opens lower so the blast is heard with it
SCREAM_ATTACK = 0.35  # seconds to swell from [SCREAM_START] to full
SCREAM_HOLD = 0.50    # hold full this long, then duck under the fire
FIRE_GAIN = 1.0
OUT_LEN = 2.6       # seconds; the scream is silent by the end, fire is not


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


def onset(x, thresh=0.02, win=0.02):
    """First sample index where the 20ms RMS crosses [thresh]."""
    step = int(win * SR)
    for i in range(0, len(x) - step, step):
        if np.sqrt(np.mean(x[i : i + step] ** 2)) > thresh:
            return i
    return 0


def put(buf, x, at):
    i = int(at * SR)
    j = min(len(buf), i + len(x))
    if j > i:
        x = x[: j - i]
        fi = int(0.02 * SR)
        x[:fi] *= np.linspace(0.0, 1.0, fi)  # no click when the voice enters
        buf[i:j] += x


def arc(n, attack, hold, end, start):
    """Swell from [start] to full over [attack], hold to [hold], then a smooth
    cosine ramp to silence at [end]."""
    t = np.arange(n) / SR
    rise = start + (1.0 - start) * np.clip(t / attack, 0.0, 1.0)
    fall = 0.5 * (1.0 + np.cos(np.pi * np.clip((t - hold) / (end - hold), 0.0, 1.0)))
    return rise * fall


def save(path, x, peak=0.89):
    x = np.tanh(x * 1.0)                       # soft clip the overlap
    x = x / (np.max(np.abs(x)) + 1e-9) * peak
    fade = int(0.03 * SR)
    x[-fade:] *= np.linspace(1.0, 0.0, fade)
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


def build(scream_path, out_path):
    fire = decode(FIRE) * FIRE_GAIN
    scr = decode(scream_path)
    # drop the sample's silent lead-in so the voice starts with the fire
    scr = scr[max(0, onset(scr) - int(0.01 * SR)) :]
    # the cry is heard over the whole clip and ducks to silence by the end,
    # letting the fire come over it as the rumble runs on
    end = OUT_LEN - SCREAM_AT
    scr = scr[: int(end * SR)]
    scr *= SCREAM_GAIN * arc(len(scr), SCREAM_ATTACK, SCREAM_HOLD, end, SCREAM_START)
    n = int(OUT_LEN * SR)
    buf = np.zeros(n)
    m = min(len(fire), n)
    buf[:m] += fire[:m]
    put(buf, scr, SCREAM_AT)
    save(out_path, buf)


def main():
    for stem, scream_name in VOICES:
        scream = os.path.join(ROOT, "source", "audio", scream_name)
        if not os.path.exists(scream):
            raise SystemExit(f"missing source clip: {scream}")
        build(scream, os.path.join(ROOT, "sounds", stem + ".mp3"))


if __name__ == "__main__":
    main()
