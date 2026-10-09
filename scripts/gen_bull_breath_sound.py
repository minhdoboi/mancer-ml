#!/usr/bin/env python3
"""Synthesise the Scorching Breath intro sound (anger house).

    python3 scripts/gen_bull_breath_sound.py

Writes assets/sounds/bullbreath.mp3 (mono 44.1k).  Scorching Breath
(anger.wave) is a wave of flame; its clip, flamewave.mp3, is a fire roar that
swells over the first half-second.  This clip is the *start* of the card: the
angry, wet snort of a bull, played on top of the cast so the roar rises out of
the animal.  It is short (~0.8s) and all low-mid air, so the two do not fight:
the snort owns the first tenth of a second, the flame takes the rest.
"""
import subprocess, tempfile, os, wave
import numpy as np

SR = 44100
rng = np.random.default_rng(23)
ROOT = os.path.join(os.path.dirname(__file__), "..", "assets", "sounds")


def t_(d): return np.arange(int(d * SR)) / SR
def noise(d): return rng.standard_normal(int(d * SR))


def fft_filter(x, lo=None, hi=None):
    X = np.fft.rfft(x)
    f = np.fft.rfftfreq(len(x), 1 / SR)
    m = np.ones_like(f)
    if lo: m *= 1 / (1 + (lo / np.maximum(f, 1e-3)) ** 4)   # high-pass
    if hi: m *= 1 / (1 + (f / hi) ** 4)                      # low-pass
    return np.fft.irfft(X * m, len(x))


def put(buf, x, at, gain=1.0):
    i = int(at * SR); j = min(len(buf), i + len(x))
    if j > i: buf[i:j] += x[: j - i] * gain


def norm(x, peak=0.89):
    x = np.tanh(x * 1.0)
    return x / (np.max(np.abs(x)) + 1e-9) * peak


def save(name, x, drive=None):
    if drive:  # scale so the loudest peak sits at `drive` before the soft clip
        x = x / (np.max(np.abs(x)) + 1e-9) * drive
    x = norm(x)
    fade = int(0.03 * SR); x[-fade:] *= np.linspace(1, 0, fade)
    with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as tf:
        p = tf.name
    with wave.open(p, "wb") as w:
        w.setnchannels(1); w.setsampwidth(2); w.setframerate(SR)
        w.writeframes((x * 32767).astype("<i2").tobytes())
    out = os.path.join(ROOT, name + ".mp3")
    subprocess.run(["ffmpeg", "-y", "-loglevel", "error", "-i", p, "-codec:a", "libmp3lame",
                    "-b:a", "128k", out], check=True)
    os.unlink(p)
    print("wrote", out, f"{len(x) / SR:.2f}s")


def burst(d, attack, tau):
    """one huff: a hard attack that decays away"""
    t = t_(d)
    return (1 - np.exp(-t / attack)) * np.exp(-t / tau)


def bull_breath():
    d = 0.8

    # -- the snort: a blast of air, wide and bright, gone in ~0.2s --
    snort = burst(d, 0.007, 0.17)
    huff = burst(d, 0.02, 0.11)
    air = fft_filter(noise(d), lo=380, hi=4600); air /= np.max(np.abs(air)) + 1e-9
    nose = fft_filter(noise(d), lo=110, hi=900); nose /= np.max(np.abs(nose)) + 1e-9

    b = np.zeros(int(d * SR))
    t = t_(d)
    flutter = 0.80 + 0.20 * np.sin(2 * np.pi * 26 * t)  # the rasp of a flared nostril
    put(b, air * snort * flutter, 0.00, 1.05)  # the hiss out of the nostrils
    put(b, nose * snort, 0.00, 0.90)           # and the wet hollow behind it
    put(b, air * huff * flutter, 0.28, 0.55)   # a second, softer snort on the way down
    put(b, nose * huff, 0.28, 0.42)

    # -- the growl underneath: low, rough, and rising as it gets angrier --
    freq = 58 + 9 * np.sin(2 * np.pi * 6.0 * t) + 14 * (t / d)
    ph = 2 * np.pi * np.cumsum(freq) / SR
    growl = np.sin(ph) + 0.4 * np.sin(2 * ph)
    rough = 0.72 + 0.28 * np.sin(2 * np.pi * 23 * t)
    put(b, np.tanh(growl * 1.6) * rough * burst(d, 0.03, 0.42), 0.0, 0.30)

    # -- a chest rumble so it has weight, not just wind --
    rumble = fft_filter(noise(d), lo=45, hi=180); rumble /= np.max(np.abs(rumble)) + 1e-9
    put(b, rumble * burst(d, 0.02, 0.30), 0.0, 0.32)

    # keep it a breath, not a hiss, and add a little chest warmth
    b = fft_filter(b, hi=6500)
    b += 0.18 * fft_filter(b, lo=60, hi=520)
    rel = int(0.04 * SR); b[-rel:] *= np.linspace(1, 0, rel)
    save("bullbreath", b, drive=1.35)


if __name__ == "__main__":
    bull_breath()
