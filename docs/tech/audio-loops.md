# Finding a clip's loop point

How the board beds (`assets/sounds/*.mp3`, held looping by `gui/drums.ml` and
friends) pick where to loop, and the tool that does it:
`scripts/find_loop.py`.

## The problem

A recording almost never ends on a multiple of its own rhythm. Loop the whole
5.00 s shaman-drum take and the last beat sits right before the seam, so the
file's end is followed by its start after an interval of

    5.00 - 3.95 = 1.05 s

instead of the ~1.30 s the take has between every other beat. On top of that
the waveform at the seam does not line up (the end is `-0.08`, the start
`0.08`, a step of `0.16`). A crossfade hides the step, but if it blends the
tail with a *different* beat of the bar it superimposes two hits — heard as an
overlap / double drum — and it fades the downbeat in over its own attack,
swallowing it.

That was the original `loopify`: it always cut at `len - xfade`, wherever that
landed, and crossfaded the samples after it over the head.

## The method

Cut where the take **starts repeating**, so the tail and the head are already
in phase and the crossfade has nothing different to blend.

**1. Match the opening against the take.** Take the first `w` samples (the
*head*) and compare them with every later window of the same length using the
normalised cross-correlation, i.e. the cosine similarity

    score[i] = (head · x[i : i+w]) / (||head|| * ||x[i : i+w]||)

`score[i]` is in `[-1, 1]` and is `1` where `x[i : i+w]` is the head itself.
A strong peak means *this is where the opening is played again*.

In code the numerator is `np.correlate(x, head, "valid")` and the per-window
energies come from a prefix sum of `x²`:

    energy = cumsum(x²);  win_energy[i] = energy[i+w] - energy[i]

so the whole curve costs one correlation pass.

**2. Ignore the trivial match.** `score[0] = 1` (the head against itself) and
the samples near it are high too, so the search starts at `min_length` seconds
and/or past `search_from` of the take. For a drum bed, `search_from = 0.5`
keeps the loop at least half the recording.

**3. Pick a peak.** The candidates are the local maxima of `score` in the
search region, thinned by a minimum separation so the tool does not list five
samples of the same peak. The highest peak is the best loop point; the ranked
list is printed so a human can overrule it.

**4. Build the loop.** Trim at the chosen sample `L` and crossfade the samples
just past the cut over the head:

    out      = x[:L]
    tail     = x[L : L+f]
    fade     = linspace(0, 1, f)
    out[:f]  = x[:f] * fade + tail * (1 - fade)

Because `x[L : L+w]` matches `x[0 : w]`, the two signals being blended are the
same waveform, so the seam is smooth *and* the downbeat is preserved — the
crossfade adds nothing that was not already there. The linear fade keeps the
sum constant (`fade + (1-fade) = 1`), which is what you want when the two sides
are correlated; use `--equal-power` (`sin`/`cos`) when they are not.

## Worked example: `assets/source/audio/shaman.mp3`

    $ python3 scripts/find_loop.py assets/source/audio/shaman.mp3
    assets/source/audio/shaman.mp3: 5.000s, peak 0.795
    search 2.500s .. 4.500s
      #1    2.6329s  score 0.631  loop 2.633s  <- chosen
      #2    3.9436s  score 0.514  loop 3.944s
      ...

The take is a repeating ~2.63 s bar, so the loop is that bar, not the 5 s
recording. (The same behaviour was baked into `scripts/gen_shaman_sound.py` by
hand; the general tool is what to reach for on a new clip.)

Measured on the result:

| | whole-take crossfade | repeat-aligned loop |
|---|---|---|
| first downbeat (5 ms RMS) | `0.032, 0.054 …` | `0.407, 0.496 …` (preserved) |
| seam step | `0.16` (bridged) | `0.009` |
| last-beat-to-first-beat gap | `1.05 s` (wrong) | the bar's own beat |

## Using the tool

    python3 scripts/find_loop.py clip.wav                          # just rank candidates
    python3 scripts/find_loop.py clip.wav --top 8 --plot /tmp/l.png
    python3 scripts/find_loop.py clip.wav --write loop.wav --xfade 0.12

| flag | meaning | default |
|---|---|---|
| `--match` | seconds of the opening matched against the take | `0.5` |
| `--xfade` | seam crossfade length | `0.12` |
| `--min-length` | shortest accepted loop | `1.0` |
| `--search-from` | only search past this fraction of the take | `0.5` |
| `--separation` | minimum gap between reported candidates | `0.05` |
| `--top` | candidates to list | `5` |
| `--equal-power` | `sin`/`cos` crossfade instead of linear | off |
| `--plot` | write a diagnostic image | – |
| `--write` | write the looped clip (`.wav`/`.mp3`) | – |

`--plot` draws the score curve over the waveform, with the search bounds and
the chosen peak marked, which is the fastest way to see whether a loop is real
or a coincidence. The gen_*_sound.py scripts keep the few lines of trimming
inline; this tool is the reference and the way to inspect a take before wiring
it into one.

## Limits and refinements

- **The clip must repeat.** A one-shot (a scream, an impact) has no strong
  later match. The tool still prints its best candidates, but they are
  coincidences and it is not a loop: the generator should fade that clip out
  instead (see `gen_ghosts_sound.py`, `gen_tears_sound.py`).
- **A human recording drifts.** The match is sample-exact, so it locks onto a
  single phase; the tempo either side can still be a few milliseconds off.
  Over a ~2.6 s bar this is inaudible, but a very long take may want a shorter
  loop or a second crossfade.
- **`--match` trades sensitivity for robustness.** `0.25 s` locks onto the
  transient (good for percussion), `0.5–1.0 s` wants the whole bar to agree
  (good for tonal pads). If the list looks noisy, lengthen it.
- **Not sure of the tempo?** Correlate the onset-strength envelope with itself
  instead of the waveform; its strongest non-zero lag is the beat period, and
  the loop point can be snapped to the nearest multiple of it. The waveform
  match is stricter and is what makes the seam click-free, so use the envelope
  to *choose between* the waveform peaks, not to replace them.
