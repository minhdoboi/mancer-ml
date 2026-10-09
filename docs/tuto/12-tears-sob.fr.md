# 12. Le sanglot de Rain of Tears

Rain of Tears — `sadness.tears` dans `lib/houses/basic/sadness.ml:94` — est le
sort de la maison Tristesse qui inflige 15 dégâts à toutes les créatures puis
vole 1 mana à chaque maison adverse. Il joue `assets/sounds/tears.mp3`.

Jusqu'ici le clip n'existait pas : la carte empruntait `acidicshower.mp3`, la
pluie toxique d'Acidic shower. Le travail a donc été de **mélanger un vrai
sanglot d'homme** à ce lit de pluie, puis de faire en sorte que le sanglot
**s'efface progressivement sous l'averse** — l'inverse d'un sanglot qui reste
au premier plan. C'est la même idée que le cri d'Inferno (document 11), avec
deux différences : le lit de pluie est **plus court que l'animation** et doit
donc se répéter, et l'enregistrement du sanglot est **très bas** (crête 0,28)
et demande un gain honnête. Le script `scripts/gen_tears_sound.py` fait ce
mélange :

```sh
python3 scripts/gen_tears_sound.py
# wrote .../assets/sounds/tears.mp3 2.40s
```

Il part de **deux** fichiers, gardés à part et non versionnés :

- `assets/source/audio/sob.mp3` — le sanglot (48 kHz stéréo, 3.0 s) ;
- `assets/source/audio/tears-rain.mp3` — le lit de pluie, copie de l'ancien
  `acidicshower.mp3` (44.1 kHz mono, 1.15 s).

Comme pour le cri d'Inferno, il faut `python3` avec **numpy** et **ffmpeg**
avec `libmp3lame` ; le jeu, lui, ne voit jamais qu'un seul `.mp3`.

## 1. Ce que le jeu cherche

Un son de carte n'est pas indexé par la clé de la carte. Le nom est construit
par `card_sound_name` (`gui/gui_draw.ml:427`) à partir du nom **anglais**,
minuscules et espaces supprimés — sauf pour une poignée de cartes qui ont une
exception écrite à la main :

```ocaml
let card_sound_name (c : card) =
  match c.key with
  | ...
  | "sadness.tears" -> "tears"
```

Le nom anglais de la carte est `Rain of Tears` (`assets/i18n/en.properties:402`),
donc sans cette ligne le jeu chercherait `rainoftears.mp3` ; la ligne existe
précisément parce que le fichier livré s'appelle `tears.mp3`.
`Assets.sound` cherche ensuite `assets/sounds/tears` avec les extensions
`.mp3`, `.ogg`, `.wav` (`lib/game/assets.ml:192`).

Le plateau joue le clip directement sur `Ev_spell_played`
(`gui/gui_board.ml:158`) :

```ocaml
| Ev_spell_played c ->
    if (not (Fx.defers_sound c.cmd_card.key)) && Fx.sound_delay c.cmd_card.key = 0. then
      play_card_sound c.cmd_card;
```

`play_card_sound` (`gui/gui_draw.ml:449`) monte le volume à `0.9 · game_level
()`, le curseur Jeu de Réglages → Son. Pour `sadness.tears`, `sound_delay` vaut
`0.` (`gui/fx_stage.ml:110`) : le son ne passe donc pas par `ui.late_sounds`, il
part **avec** l'effet.

L'effet visuel est la recette `sadness.tears` (`gui/fx_stage.ml:269`) :

```ocaml
| "sadness.tears" ->
    let floors = Array.append (slots_of player layout.slot_floor) (slots_of other layout.slot_floor) in
    (* the same acidic downpour, but clean water-blue instead of toxic green *)
    Some (recipe ~duration:2.4 ~blocking:true (fun ~start -> spawn_acid_rain ~blue:true floors ~start))
```

dont le corps est `spawn_acid_rain ~blue:true` (`gui/fx_particles.ml:351`) : les
mêmes traînées obliques qu'Acidic shower, mais en bleu d'eau claire. C'est cette
durée de **2,4 s** que le clip doit suivre.

## 2. Deux sources, un mélange

Le script ne synthétise rien : il décode les deux mp3 en mono 44,1 kHz, les
aligne, les additionne et réencode. `decode` confie la conversion à ffmpeg, qui
ramène le sanglot stéréo 48 kHz et le lit mono au même format qu'`Assets.sound`
attend :

```python
subprocess.run(
    ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(SR), wav],
    check=True,
)
```

Pourquoi garder l'ancien `acidicshower.mp3` sous un autre nom ? Parce que la
sortie du script **écrase** l'unique copie du lit. Un générateur qui relit sa
propre sortie n'est pas reproductible : au deuxième lancement, le sanglot
serait mélangé deux fois. Le lit est donc une *entrée* figée,
`tears-rain.mp3`, et la sortie un simple dérivé.

Ces deux entrées vivent sous `assets/source/audio/`, que le `.gitignore` du
sous-module ignore (`source/audio`, comme `source/cards` pour les images). Elles
ne sont donc **pas** commitées : le script ne se relance que là où on les a
gardées. C'est le prix de ne pas versionner les masters audio, et c'est déjà la
règle pour les sources d'images. L'ancien `assets/sounds/acidicshower.mp3` n'est
plus joué par aucune carte : il reste en place comme copie versionnée du lit,
au cas où le master ignoré viendrait à manquer.

## 3. Le lit de pluie qui tourne et qui monte

Le lit ne fait que **1,15 s** alors que l'animation en dure 2,4 : joué une seule
fois, il laisserait le sanglot seul dans le vide — l'inverse du « mélange pluie
et sanglot ». Le script le **répète bout à bout** jusqu'à la longueur voulue,
en croisant chaque fin avec le début suivant :

```python
def tile(x, n, xfade):
    if len(x) >= n:
        return x[:n]
    out = x.copy()
    while len(out) < n:
        f = min(xfade, len(x), len(out))
        w = np.linspace(0.0, 1.0, f)
        out[-f:] = out[-f:] * (1.0 - w) + x[:f] * w
        out = np.concatenate([out, x[f:]])
    return out[:n]
```

Sur `f = RAIN_XFADE = 0.12 s`, la queue de la copie courante s'efface pendant
que la tête de la suivante monte, puis le reste de la copie est ajouté. Sans ce
croisement, la couture entre deux pluies serait un clic — la pluie est du bruit,
mais coupé net elle claque quand même. Deux répétitions suffisent à couvrir
2,4 s. Le **sanglot, lui, n'est jamais répété** : c'est un enregistrement, pas
une texture, et le boucler s'entendrait tout de suite.

Une fois le lit à la bonne longueur, il reçoit sa propre **enveloppe** (le
même `arc` que le sanglot, voir § 4) : il ouvre à `RAIN_START = 0.25` au lieu
de tomber à plein, puis monte sur `RAIN_ATTACK = 1,30 s`, tient jusqu'à
`RAIN_HOLD = 2,00 s` et s'éteint en cosinus jusqu'à 2,4 s, comme le fondu de
l'animation. L'averse **se lève** donc sous la voix au lieu de la noyer dès la
première image.

## 4. L'enveloppe du sanglot

Le sanglot est un enregistrement continu de 3 s : une fois son silence de tête
retiré, il ne s'arrête plus de lui-même. Le jouer à gain constant reviendrait à
couvrir la pluie du début à la fin. Le script lui applique donc une **enveloppe
en arc** : il ouvre bas, monte à plein, tient, puis retombe à zéro.

### Retirer le silence de tête

`onset` cherche le premier échantillon où la moyenne quadratique sur 20 ms
dépasse `0.02` :

```python
def onset(x, thresh=0.02, win=0.02):
    step = int(win * SR)
    for i in range(0, len(x) - step, step):
        if np.sqrt(np.mean(x[i : i + step] ** 2)) > thresh:
            return i
    return 0
```

Sur ce sanglot, le premier vrai son arrive à **0,20 s** (un petit souffle
inaudible précède). On coupe 10 ms avant, par sécurité, pour ne pas amputer
l'attaque : le `t = 0` du clip est donc le tout début du premier sanglot, pas
les deux dixièmes de seconde de pièce silencieuse de la prise.

### L'arc

`arc` combine deux lois, une montée linéaire et une chute en cosinus, puis les
multiplie :

```python
def arc(n, attack, hold, end, start):
    t = np.arange(n) / SR
    rise = start + (1.0 - start) * np.clip(t / attack, 0.0, 1.0)
    fall = 0.5 * (1.0 + np.cos(np.pi * np.clip((t - hold) / (end - hold), 0.0, 1.0)))
    return rise * fall
```

- **`rise`** va de `start` à `1` sur `attack` secondes, puis reste à `1`.
- **`fall`** reste à `1` jusqu'à `hold`, puis descend de `1` à `0` en cosinus
  surélevé (`0.5 · (1 + cos πu)`), une rampe douce dont la pente est nulle aux
  deux bouts — pas de cassure audible quand le sanglot commence à céder.

Les réglages, en tête de fichier :

```python
SOB_AT = 0.10     # the sob enters just after the rain starts
SOB_GAIN = 1.80   # the recording is quiet; lift it so it reads under the rain
SOB_START = 0.55  # but opens lower so the downpour is heard with the first sob
SOB_ATTACK = 0.35 # seconds to swell from [SOB_START] to full
SOB_HOLD = 1.00   # hold full this long, then duck under the rain
RAIN_GAIN = 1.0
RAIN_START = 0.25  # the downpour opens soft instead of at full
RAIN_ATTACK = 1.30 # seconds to grow from [RAIN_START] to full
RAIN_HOLD = 2.00   # hold full, then ease out with the animation
RAIN_XFADE = 0.12  # crossfade when the 1.15s rain bed is repeated
OUT_LEN = 2.4     # seconds; the sob is silent by the end, the rain is not
```

Le gain effectif du sanglot (`SOB_GAIN · arc`) vaut :

| t | 0.00 | 0.10 | 0.20 | 0.35 | 0.75 | 1.00 | 1.25 | 1.50 | 1.75 | 2.00 | 2.25 |
|---|---|---|---|---|---|---|---|---|---|---|---|
| gain | 0.99 | 1.22 | 1.45 | 1.80 | 1.80 | 1.80 | 1.64 | 1.22 | 0.69 | 0.23 | 0.01 |

C'est l'allure voulue : le sanglot **ouvre bas** (`0.99` à `t = 0`) pour que la
pluie, déjà installée, reste entendue — on entend l'averse **et** le premier
sanglot dès le début, puis la voix monte. Il **referme à zéro** avant la fin, si
bien que la pluie reprend le dessus au lieu d'un sanglot qui s'entend encore
quand l'averse s'éteint. Le pic réel reste modeste : l'enregistrement ne crête
qu'à `0,28`, donc à plein le sanglot ne pèse que `0,28 · 1,80 ≈ 0,50`, sous la
pluie, mais lisible.

### Pourquoi 2,4 s

Le lit est répété sur la durée de l'animation, **2,4 s**. L'arc est réglé pour
que le sanglot soit muet exactement à la fin du clip (`end = OUT_LEN - SOB_AT`).
Régler `OUT_LEN` sous 2,4 s couperait l'averse en plein milieu de l'animation ;
bien au-dessus laisserait une queue de pluie hors animation.

### L'enveloppe du lit

Le lit n'est pas laissé à plat : `main` lui applique le même `arc`, avec
`RAIN_START = 0.25`, `RAIN_ATTACK = 1.30` et `RAIN_HOLD = 2.00` :

```python
bed *= arc(len(bed), RAIN_ATTACK, RAIN_HOLD, OUT_LEN, RAIN_START)
```

Le gain du lit vaut donc :

| t | 0.00 | 0.25 | 0.50 | 0.75 | 1.00 | 1.30 | 2.00 | 2.20 | 2.40 |
|---|---|---|---|---|---|---|---|---|---|
| gain | 0.25 | 0.39 | 0.54 | 0.68 | 0.83 | 1.00 | 1.00 | 0.50 | 0.00 |

L'averse **monte progressivement** et ne couvre le sanglot qu'à partir de la
deuxième seconde. À l'inverse d'un lit à gain constant, le début du clip est
presque sec et c'est la voix qui occupe le devant avant que la pluie ne prenne
le dessus.

## 5. Assemblage et sauvegarde

Une fois l'arc appliqué, `put` pose le sanglot sur le lit, avec un court fondu
d'entrée pour éviter le clic d'un signal qui démarre net, et tronque à la
frontière du tampon :

```python
def put(buf, x, at):
    i = int(at * SR)
    j = min(len(buf), i + len(x))
    if j > i:
        x = x[: j - i]
        fi = int(0.02 * SR)
        x[:fi] *= np.linspace(0.0, 1.0, fi)  # no click when the sob enters
        buf[i:j] += x
```

`SOB_AT = 0.10` laisse la pluie s'installer un dixième de seconde avant le
premier sanglot. `main` empile le lit puis la voix :

```python
rain = decode(RAIN) * RAIN_GAIN
n = int(OUT_LEN * SR)
bed = tile(rain, n, int(RAIN_XFADE * SR))
# the downpour opens soft and swells to full, then eases out with the animation
bed *= arc(len(bed), RAIN_ATTACK, RAIN_HOLD, OUT_LEN, RAIN_START)
sob = decode(SOB)
sob = sob[max(0, onset(sob) - int(0.01 * SR)) :]
end = OUT_LEN - SOB_AT
sob = sob[: int(end * SR)]
sob *= SOB_GAIN * arc(len(sob), SOB_ATTACK, SOB_HOLD, end, SOB_START)
buf = np.zeros(n)
buf[: len(bed)] += bed
put(buf, sob, SOB_AT)
save(OUT, buf)
```

`save` écrête doucement et fixe le niveau :

```python
x = np.tanh(x * 1.0)                       # soft clip the overlap
x = x / (np.max(np.abs(x)) + 1e-9) * peak  # peak = 0.89
```

`tanh` est un écrêtage doux : quand le sanglot et la pluie se chevauchent, la
somme dépasse la pleine échelle, et `tanh` la replie en harmoniques au lieu de
l'écrêter tout net. Le pic final de `0.89` vaut −1.0 dBFS et est appliqué
*après* le `tanh` : c'est l'écrêtage qui décide du volume, pas la somme. Un
fondu de sortie de 30 ms ferme le tampon, puis le WAV 16 bits est confié à
ffmpeg :

```python
subprocess.run(
    ["ffmpeg", "-y", "-loglevel", "error", "-i", p, "-codec:a", "libmp3lame", "-b:a", "128k", path],
    check=True,
)
```

Mono 44,1 kHz 128 kbps, comme tous les clips de sort : raylib le décode une
fois et le joue au milieu du mélange, pas dans un coin.

## 6. Régler, et les pièges

Les boutons, dans l'ordre où on les attraperait :

| bouton | effet |
|---|---|
| `SOB_START` | niveau du sanglot à `t = 0` ; le baisser fait ressortir la pluie |
| `SOB_ATTACK` | temps que met le sanglot à monter à plein |
| `SOB_HOLD` | durée à plein avant que la pluie reprenne le dessus |
| `SOB_GAIN` | niveau de crête du sanglot sous la pluie |
| `SOB_AT` | décalage du sanglot après l'entrée de la pluie |
| `OUT_LEN` | longueur du clip ; doit rester à 2,4 s (la recette) |
| `RAIN_START` | niveau de la pluie à `t = 0` ; le baisser rend le début plus sec |
| `RAIN_ATTACK` | temps que met l'averse à monter à plein |
| `RAIN_HOLD` | durée à plein avant que la pluie ne s'éteigne avec l'animation |
| `RAIN_XFADE` | longueur du croisement quand la pluie se répète |
| `RAIN_GAIN` | niveau du lit ; à monter si la pluie doit couvrir le sanglot plus tôt |

Quelques pièges :

- **Le lit doit se répéter, pas le sanglot.** Le lit est du bruit, un
  croisement court suffit à le boucler sans l'entendre ; le sanglot est une
  voix, la boucler produirait une scie. Ne les traitez pas de la même façon.
- **Le `tanh` ne dispense pas de régler `SOB_GAIN`.** Il empêche l'écrêtage
  net, il ne rend pas le sanglot audible : si `SOB_GAIN` est trop bas, il reste
  sous la pluie même après normalisation, parce que c'est la pluie qui mène le
  pic.
- **Pas de diff pour un mp3.** Un diff git d'un `.mp3` ne dit rien de ce qui a
  bougé. Gardez l'intention dans les commentaires et les constantes, comme le
  fait déjà le script — c'est tout ce qu'on peut relire.
- **Le script n'est pas reproductible sans ses entrées.** `sob.mp3` et
  `tears-rain.mp3` sont sous `assets/source/audio/`, ignoré. Un clone frais n'a
  que la sortie et ne peut pas la refaire : gardez les deux masters.
- **Les assets sont un sous-module.** Le script écrit directement dans
  `assets/sounds/` : committez avec `scripts/push_assets.sh "message"`, comme
  n'importe quel autre changement d'asset.

## Essayez

```sh
python3 scripts/gen_tears_sound.py
dune build && dune exec ./bin/gui.exe
# jouez Tristesse, lancez Rain of Tears (sadness.tears) sur une créature
```

Pour entendre la bascule, écoutez les 500 premières millisecondes : la pluie
doit y être **plus basse** que le premier sanglot, puis le couvrir petit à
petit. Montez `RAIN_START` vers `1.0` et l'averse tombe à plein dès le début ;
baissez-le vers `0.1` et elle se lève plus tard. `RAIN_ATTACK` règle la vitesse
de cette montée, `RAIN_HOLD` le moment où elle s'éteint. Côté voix, montez
`SOB_START` vers `1.0` et le sanglot écrase la pluie dès le départ ; baissez-le
vers `0.1` et le sanglot n'arrive qu'en fondu. Pour déplacer le moment où la
pluie reprend le dessus, jouez sur `SOB_HOLD` (le sanglot reste à plein plus ou
moins longtemps) plus que sur `SOB_GAIN` (qui règle le niveau, pas le
basculement).
