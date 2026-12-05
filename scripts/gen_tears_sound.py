#!/usr/bin/env python3
"""Mix the man's sob into the Rain of Tears downpour (sadness house).

    python3 scripts/gen_tears_sound.py

Writes assets/sounds/tears.mp3 (and the woman's tears-woman.mp3), the clip
sadness.tears (Rain of Tears) plays, the one matching the caster's gender.
The bed is the old Acidic shower rain recording, kept as
assets/source/audio/tears-rain.mp3 so the mix can be rebuilt; a sob
(assets/source/audio/sob.mp3, or sob.woman.mp3) is trimmed to its voice and
laid over the rain.
The sob opens low so the downpour is heard with it, swells under the rain as
the first real sob lands, holds, then is progressively attenuated as the rain
runs on, so the shower is the last thing heard.  The rain bed is only ~1.15s,
so it is repeated end-to-end with a short crossfade to cover the animation and
swells from a soft start instead of opening at full; the recorded sob is played
once, never looped.  Both source clips live in the
git-lfs-ignored assets/source/audio/, so this tool only runs where they were
kept.

The clip runs 2.4s, matching the Rain of Tears downpour (gui/fx_stage.ml): the
sob is gone by the end and the dying rain is the last thing heard.
"""
import os
import subprocess
import tempfile
import wave

import numpy as np

SR = 44100
ROOT = os.path.join(os.path.dirname(__file__), "..", "assets")
RAIN = os.path.join(ROOT, "source", "audio", "tears-rain.mp3")
# One recording per voice: the man's is the default, the woman's a variant.
VOICES = [
    ("tears", "sob.mp3"),
    ("tears-woman", "sob.woman.mp3"),
]

SOB_AT = 0.10      # the sob enters just after the rain starts
SOB_GAIN = 1.80    # the recording is quiet; lift it so it reads under the rain
SOB_START = 0.55   # but opens lower so the downpour is heard with the first sob
SOB_ATTACK = 0.35  # seconds to swell from [SOB_START] to full
SOB_HOLD = 1.00    # hold full this long, then duck under the rain
RAIN_GAIN = 1.0
RAIN_START = 0.25  # the downpour opens soft instead of at full
RAIN_ATTACK = 1.30 # seconds to grow from [RAIN_START] to full
RAIN_HOLD = 2.00   # hold full, then ease out with the animation
RAIN_XFADE = 0.12  # crossfade when the 1.15s rain bed is repeated
OUT_LEN = 2.4      # seconds; the sob is silent by the end, the rain is not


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


def tile(x, n, xfade):
    """[n] samples built by repeating [x], crossfading its tail into the next
    head so the rain bed can run under the whole sob without a seam."""
    if len(x) >= n:
        return x[:n]
    out = x.copy()
    while len(out) < n:
        f = min(xfade, len(x), len(out))
        w = np.linspace(0.0, 1.0, f)
        out[-f:] = out[-f:] * (1.0 - w) + x[:f] * w
        out = np.concatenate([out, x[f:]])
    return out[:n]


def put(buf, x, at):
    i = int(at * SR)
    j = min(len(buf), i + len(x))
    if j > i:
        x = x[: j - i]
        fi = int(0.02 * SR)
        x[:fi] *= np.linspace(0.0, 1.0, fi)  # no click when the sob enters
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


def build(sob_path, out_path):
    rain = decode(RAIN) * RAIN_GAIN
    n = int(OUT_LEN * SR)
    bed = tile(rain, n, int(RAIN_XFADE * SR))
    # the downpour opens soft and swells to full, then eases out with the animation
    bed *= arc(len(bed), RAIN_ATTACK, RAIN_HOLD, OUT_LEN, RAIN_START)
    sob = decode(sob_path)
    # drop the sample's silent lead-in so the voice starts with the rain
    sob = sob[max(0, onset(sob) - int(0.01 * SR)) :]
    # the sob is heard over the whole clip and ducks to silence by the end,
    # letting the rain come over it as the shower runs on
    end = OUT_LEN - SOB_AT
    sob = sob[: int(end * SR)]
    sob *= SOB_GAIN * arc(len(sob), SOB_ATTACK, SOB_HOLD, end, SOB_START)
    buf = np.zeros(n)
    buf[: len(bed)] += bed
    put(buf, sob, SOB_AT)
    save(out_path, buf)


def main():
    for stem, sob_name in VOICES:
        sob = os.path.join(ROOT, "source", "audio", sob_name)
        if not os.path.exists(sob):
            raise SystemExit(f"missing source clip: {sob}")
        build(sob, os.path.join(ROOT, "sounds", stem + ".mp3"))


if __name__ == "__main__":
    main()
