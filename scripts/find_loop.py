#!/usr/bin/env python3
"""Find the best loop point in an audio clip and build a seamless loop.

    python3 scripts/find_loop.py assets/source/audio/shaman.mp3
    python3 scripts/find_loop.py take.wav --top 8 --plot /tmp/loop.png
    python3 scripts/find_loop.py take.wav --write /tmp/loop.wav --xfade 0.12

The method is described in docs/tech/audio-loops.md.  In short: the loop point
is the place in the take where its opening seconds repeat, measured with a
normalised cross-correlation.  Splicing there means the tail and the head are
already in phase, so the crossfade that hides the unavoidable step does not
also superimpose two different drum hits.  Cutting at an arbitrary length (say
the whole take) overlaps whatever beat happens to sit at the end with the first
beat at the start, which is heard as an overlap / double hit.

Without --write the clip is only analysed and the ranked candidates are
printed.  With it, the same transform the gen_*_sound.py scripts use (trim at
the loop point, crossfade the samples just past it over the head) is written to
a wav, or to mp3 when the path ends in .mp3.
"""
import argparse
import os
import subprocess
import sys
import tempfile
import wave

import numpy as np

SR = 44100


def decode(path, sr=SR):
    """[path] decoded to mono [sr] float in [-1, 1]."""
    with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as tf:
        wav = tf.name
    subprocess.run(
        ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(sr), wav],
        check=True,
    )
    with wave.open(wav, "rb") as w:
        x = np.frombuffer(w.readframes(w.getnframes()), dtype="<i2").astype(np.float64) / 32768.0
    os.unlink(wav)
    return x


def scores(x, match, sr=SR):
    """Normalised cross-correlation of x's opening [match] seconds against every
    later window of the same length.  ``score[i]`` is in [-1, 1]; the first
    sample (the opening against itself) is 1 unless the region is excluded."""
    n = len(x)
    w = max(1, int(match * sr))
    head = x[:w]
    corr = np.correlate(x, head, "valid")           # dot(head, x[i:i+w])
    energy = np.concatenate([[0.0], np.cumsum(x * x)])
    energy = energy[w:] - energy[:-w]               # energy of each window
    return corr / (np.sqrt(np.maximum(energy, 1e-12)) * (np.linalg.norm(head) + 1e-9))


def find_loops(x, match=0.5, min_length=1.0, search_from=0.5, top=5, separation=0.05, sr=SR):
    """Ranked loop points for [x].

    [match]        seconds of the opening matched against the take
    [min_length]   shortest loop accepted, seconds
    [search_from]  only look at positions past this fraction of the take
    [top]          how many candidates to keep
    [separation]   minimum distance between accepted candidates, seconds

    Returns a list of ``(score, index)`` sorted by score, and the full score
    curve with the ``(lo, hi)`` search bounds it was read from.
    """
    n = len(x)
    w = max(1, int(match * sr))
    if n <= 2 * w:
        raise ValueError("clip is shorter than two match windows")
    s = scores(x, match, sr)
    lo = max(w, int(min_length * sr), int(search_from * n))
    hi = n - w
    if hi <= lo:
        raise ValueError("no room to search for a loop")

    sep = max(1, int(separation * sr))
    picked = []
    for idx in np.argsort(s[lo : hi + 1])[::-1]:
        i = lo + int(idx)
        if s[i] <= 0.0:
            break
        if all(abs(i - j) >= sep for _, j in picked):
            picked.append((float(s[i]), i))
            if len(picked) >= top:
                break
    return picked, s, (lo, hi)


def build_loop(x, length, xfade, sr=SR, equal_power=False):
    """[x] trimmed at sample [length], with the [xfade] samples just past the
    cut blended over the head.  [equal_power] uses a sin/cos pair instead of the
    linear fade, which holds the level for uncorrelated material."""
    f = int(xfade * sr)
    if f <= 0 or length + f > len(x):
        raise ValueError("xfade does not fit before the end of the clip")
    out = x[:length].copy()
    t = np.linspace(0.0, 1.0, f)
    head = np.sin(t * np.pi / 2) if equal_power else t
    out[:f] = x[:f] * head + x[length : length + f] * (1.0 - head)
    return out


def encode(path, x, sr=SR):
    """Write [x] to [path]; mp3 goes through libmp3lame, anything else is wav."""
    data = (np.clip(x, -1.0, 1.0) * 32767).astype("<i2")
    mp3 = path.lower().endswith(".mp3")
    wav_path = path
    if mp3:
        with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as tf:
            wav_path = tf.name
    with wave.open(wav_path, "wb") as w:
        w.setnchannels(1)
        w.setsampwidth(2)
        w.setframerate(sr)
        w.writeframes(data.tobytes())
    if mp3:
        subprocess.run(
            ["ffmpeg", "-y", "-loglevel", "error", "-i", wav_path, "-codec:a", "libmp3lame",
             "-b:a", "128k", path],
            check=True,
        )
        os.unlink(wav_path)


def envelope(x, columns):
    """RMS per column, for drawing."""
    step = max(1, len(x) // columns)
    n = len(x) // step
    return np.sqrt((x[: n * step].reshape(n, step) ** 2).mean(axis=1))


def bucket_max(x, columns):
    """Largest value of [x] in each of [columns] equal buckets."""
    edges = np.linspace(0, len(x), columns + 1).astype(int)
    out = np.array([x[a:b].max() if b > a else 0.0 for a, b in zip(edges[:-1], edges[1:])])
    return out


def plot(path, x, score, lo, hi, chosen, match, sr=SR):
    """Diagnostic image: match score on top, waveform underneath, the picked
    loop point and search bounds marked."""
    from PIL import Image, ImageDraw

    W, H = 1200, 500
    top, mid, bottom = 40, 250, H - 30
    img = Image.new("RGB", (W, H), "white")
    d = ImageDraw.Draw(img)
    n = len(x)

    def col(i):
        return int(i / max(1, n - 1) * (W - 1))

    d.text((6, 8), f"match score (window {match:.2f}s) — the loop point sits on a strong peak", fill="black")
    s = bucket_max(score, W)
    smin, smax = float(s.min()), float(s.max())
    span = max(1e-9, smax - smin)
    pts = [(c, top + int((mid - top) * (1 - (s[c] - smin) / span))) for c in range(W)]
    d.line(pts, fill=(30, 90, 200), width=1)

    env = envelope(x, W)
    espan = max(1e-9, float(env.max()))
    epts = [(c, int(bottom - (bottom - mid) * env[c] / espan)) for c in range(min(W, len(env)))]
    d.line(epts, fill=(120, 120, 120), width=1)

    for i, color in [(lo, (200, 160, 0)), (hi, (200, 160, 0))]:
        d.line([(col(i), top), (col(i), bottom)], fill=color, width=1)
    for rank, (sc, i) in enumerate(chosen):
        color = (220, 40, 40) if rank == 0 else (40, 160, 40)
        d.line([(col(i), top), (col(i), bottom)], fill=color, width=2)
        d.text((col(i) + 3, top + 2 + 14 * rank), f"#{rank + 1} {i / sr:.3f}s {sc:.2f}", fill=color)

    img.save(path)
    print("wrote", path)


def main(argv=None):
    ap = argparse.ArgumentParser(description="Find a clip's best loop point.")
    ap.add_argument("input", help="audio file (anything ffmpeg reads)")
    ap.add_argument("--write", metavar="OUT", help="write the looped clip (.wav or .mp3)")
    ap.add_argument("--match", type=float, default=0.5, help="seconds matched against the take (default 0.5)")
    ap.add_argument("--xfade", type=float, default=0.12, help="seam crossfade, seconds (default 0.12)")
    ap.add_argument("--min-length", type=float, default=1.0, help="shortest accepted loop, seconds (default 1.0)")
    ap.add_argument("--search-from", type=float, default=0.5, help="search only past this fraction (default 0.5)")
    ap.add_argument("--top", type=int, default=5, help="candidates to list (default 5)")
    ap.add_argument("--separation", type=float, default=0.05, help="minimum gap between candidates, seconds")
    ap.add_argument("--equal-power", action="store_true", help="sin/cos crossfade instead of linear")
    ap.add_argument("--plot", metavar="PNG", help="write a diagnostic image")
    args = ap.parse_args(argv)

    x = decode(args.input)
    print(f"{args.input}: {len(x) / SR:.3f}s, peak {np.max(np.abs(x)):.3f}")
    candidates, score, (lo, hi) = find_loops(
        x,
        match=args.match,
        min_length=args.min_length,
        search_from=args.search_from,
        top=args.top,
        separation=args.separation,
    )
    if not candidates:
        print("no positive match found", file=sys.stderr)
        return 1

    print(f"search {lo / SR:.3f}s .. {hi / SR:.3f}s")
    for rank, (sc, i) in enumerate(candidates, 1):
        mark = "  <- chosen" if rank == 1 else ""
        print(f"  #{rank}  {i / SR:8.4f}s  score {sc:.3f}  loop {i / SR:.3f}s{mark}")
    if candidates[0][0] < 0.4:
        print(
            f"note: best score {candidates[0][0]:.2f} is low — the clip may not repeat; a fade-out is \n"
            "      probably the right tail, not a loop.",
            file=sys.stderr,
        )

    if args.plot:
        plot(args.plot, x, score, lo, hi, candidates, args.match)

    if args.write:
        _, length = candidates[0]
        out = build_loop(x, length, args.xfade, equal_power=args.equal_power)
        encode(args.write, out)
        jump = abs(out[-1] - out[0])
        print(f"wrote {args.write}  loop {len(out) / SR:.3f}s  seam step {jump:.4f}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
