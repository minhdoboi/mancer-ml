# 11. Le cri d'Inferno

Scorching Voice — `anger.inferno` dans `lib/houses/basic/anger.ml:116` — est le
sort de la maison Colère qui inflige 18 dégâts à une créature et 10 à tout le
reste du plateau adverse. Il joue `assets/sounds/inferno.mp3`.

Ce clip existait déjà : une explosion suivie d'un lit de flammes. Le travail
n'a donc pas été de **synthétiser** un son, comme pour le Forgeron
(document 9) ou l'océan (document 8), mais de **mélanger un vrai cri d'homme**
à ce lit sonore, puis de faire en sorte que le cri **s'efface progressivement
sous les flammes** — l'inverse d'un cri qui reste au premier plan. Le script
`scripts/gen_inferno_sound.py` fait ce mélange :

```sh
python3 scripts/gen_inferno_sound.py
# wrote .../assets/sounds/inferno.mp3 1.75s
```

Il part de **deux** fichiers, gardés à part et non versionnés :

- `assets/source/audio/scream.mp3` — le cri (48 kHz stéréo, 3.0 s) ;
- `assets/source/audio/inferno-fire.mp3` — le lit explosion + flammes, copie de
  l'ancien `inferno.mp3` (44.1 kHz mono, 1.7 s).

Comme pour les sons du Forgeron, il faut `python3` avec **numpy** et **ffmpeg**
avec `libmp3lame` ; le jeu, lui, ne voit jamais qu'un seul `.mp3`. À ne pas
confondre avec `gui/scream.ml` : c'est un cri *synthétisé* en OCaml pour Pain
of essence (`conjurer.pain`), pas le cri enregistré dont il est question ici.

## 1. Ce que le jeu cherche

Un son de carte n'est pas indexé par la clé de la carte. Le nom est construit
par `card_sound_name` (`gui/gui_draw.ml:427`) à partir du nom **anglais**,
minuscules et espaces supprimés — sauf pour une poignée de cartes qui ont une
exception écrite à la main :

```ocaml
let card_sound_name (c : card) =
  match c.key with
  | ...
  | "anger.inferno" -> "inferno"
```

Le nom anglais de la carte est `Scorching Voice` (`assets/i18n/en.properties:374`),
donc sans cette ligne le jeu chercherait `scorchingvoice.mp3` ; la ligne existe
précisément parce que le fichier livré s'appelle `inferno.mp3`.
`Assets.sound` cherche ensuite `assets/sounds/inferno` avec les extensions
`.mp3`, `.ogg`, `.wav` (`lib/game/assets.ml:192`).

Le plateau joue le clip directement sur `Ev_spell_played`
(`gui/gui_board.ml:158`) :

```ocaml
| Ev_spell_played c ->
    if (not (Fx.defers_sound c.cmd_card.key)) && Fx.sound_delay c.cmd_card.key = 0. then
      play_card_sound c.cmd_card;
```

`play_card_sound` (`gui/gui_draw.ml:449`) monte le volume à `0.9 · game_level
()`, le curseur Jeu de Réglages → Son. Pour `anger.inferno`, `sound_delay` vaut
`0.` (`gui/fx_stage.ml:110`) : le son ne passe donc pas par `ui.late_sounds`, il
part **avec** l'effet.

L'effet visuel est la recette `anger.inferno` (`gui/fx_stage.ml:208`) :

```ocaml
| "anger.inferno" ->
    ...
    recipe ~duration:1.7 ~blocking:true (fun ~start -> spawn_inferno ~target:bases.(n) ~others ~start))
```

dont le corps est `spawn_inferno` (`gui/fx_flames.ml:142`) : la cible est
d'abord engloutie par une colonne de feu, puis la vague part vers les autres
emplacements à `delay = 0.16`. C'est cette durée de **1.7 s** que le clip doit
suivre.

## 2. Deux sources, un mélange

Le script ne synthétise rien : il décode les deux mp3 en mono 44.1 kHz, les
aligne, les additionne et réencode. `decode` confie la conversion à ffmpeg,
qui ramène le cri stéréo 48 kHz et le lit mono au même format qu'`Assets.sound`
attend :

```python
subprocess.run(
    ["ffmpeg", "-y", "-loglevel", "error", "-i", path, "-ac", "1", "-ar", str(SR), wav],
    check=True,
)
```

Pourquoi garder l'ancien `inferno.mp3` sous un autre nom ? Parce que la sortie
du script **écrase** l'unique copie du lit. Un générateur qui relit sa propre
sortie n'est pas reproductible : au deuxième lancement, le cri serait mélangé
deux fois. Le lit est donc une *entrée* figée, `inferno-fire.mp3`, et la sortie
un simple dérivé.

Ces deux entrées vivent sous `assets/source/audio/`, que le `.gitignore` du
sous-module ignore (`source/audio`, comme `source/cards` pour les images). Elles
ne sont donc **pas** commitées : le script ne se relance que là où on les a
gardées. C'est le prix de ne pas versionner les masters audio, et c'est déjà la
règle pour les sources d'images.

## 3. L'enveloppe du cri

Le cri est un enregistrement continu de 3 s : une fois son silence de tête
retiré, il ne s'arrête plus de lui-même. Le jouer à gain constant reviendrait à
couvrir le feu du début à la fin. Le script lui applique donc une **enveloppe en
arc** : il ouvre bas, monte à plein, tient, puis retombe à zéro.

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

Sur ce cri, le premier son arrive à **0.62 s**. On coupe 10 ms avant, par
sécurité, pour ne pas amputer l'attaque : le `t = 0` du clip est donc le tout
début de la voix, pas les deux tiers de seconde de pièce silencieuse de la
prise.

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
  deux bouts — pas de cassure audible quand le cri commence à céder.

Les réglages, en tête de fichier :

```python
SCREAM_AT = 0.05    # the cry enters just after the blast hits
SCREAM_GAIN = 0.70  # the voice sits under the fire, loud enough to read
SCREAM_START = 0.45 # but opens lower so the blast is heard with it
SCREAM_ATTACK = 0.35  # seconds to swell from [SCREAM_START] to full
SCREAM_HOLD = 0.50    # hold full this long, then duck under the fire
OUT_LEN = 1.75      # seconds; the scream is silent by the end, fire is not
```

Le gain effectif du cri (`SCREAM_GAIN · arc`) vaut :

| t | 0.00 | 0.10 | 0.20 | 0.35 | 0.50 | 0.75 | 1.00 | 1.25 | 1.50 | 1.69 |
|---|---|---|---|---|---|---|---|---|---|---|
| gain | 0.32 | 0.43 | 0.54 | 0.70 | 0.70 | 0.63 | 0.44 | 0.22 | 0.05 | 0.00 |

C'est l'allure voulue : le cri **ouvre bas** (`0.32`
à `t = 0`) pour que le blast, qui est alors à son maximum, reste entendu — on
entend le feu **et** le cri dès le début, puis le cri monte. Il **referme à
zéro** avant la fin, si bien que les flammes reprennent le dessus au lieu d'un
cri qui s'entend encore quand le feu s'éteint.

### Pourquoi 1.75 s

Le lit fait 1.7 s, la durée de l'animation. L'arc est réglé pour que le cri
soit muet exactement à la fin du clip (`end = OUT_LEN - SCREAM_AT`), lui-même
coupé à **1.75 s** : les 50 ms de marge laissent le feu — et non le cri — être
la dernière chose entendue, sans ajouter de silence après. Régler `OUT_LEN`
sous 1.7 s couperait le feu ; bien au-dessus laisserait une queue de cri hors
animation.

## 4. Assemblage et sauvegarde

Une fois l'arc appliqué, `put` pose le cri sur le lit, avec un court fondu
d'entrée pour éviter le clic d'un signal qui démarre net, et tronque à la
frontière du tampon :

```python
def put(buf, x, at):
    i = int(at * SR)
    j = min(len(buf), i + len(x))
    if j > i:
        x = x[: j - i]
        fi = int(0.02 * SR)
        x[:fi] *= np.linspace(0.0, 1.0, fi)  # no click when the voice enters
        buf[i:j] += x
```

`SCREAM_AT = 0.05` décale légèrement le cri après le tout premier impact de
l'explosion. `main` empile le lit puis le cri :

```python
fire = decode(FIRE) * FIRE_GAIN
scr = decode(SCREAM)
scr = scr[max(0, onset(scr) - int(0.01 * SR)) :]
end = OUT_LEN - SCREAM_AT
scr = scr[: int(end * SR)]
scr *= SCREAM_GAIN * arc(len(scr), SCREAM_ATTACK, SCREAM_HOLD, end, SCREAM_START)
n = int(OUT_LEN * SR)
buf = np.zeros(n)
buf[: len(fire)] += fire
put(buf, scr, SCREAM_AT)
save(OUT, buf)
```

`save` écrête doucement et fixe le niveau :

```python
x = np.tanh(x * 1.0)                       # soft clip the overlap
x = x / (np.max(np.abs(x)) + 1e-9) * peak  # peak = 0.89
```

`tanh` est un écrêtage doux : quand le cri et le feu se chevauchent, la somme
dépasse la pleine échelle, et `tanh` la replie en harmoniques au lieu de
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

Mono 44.1 kHz 128 kbps, comme tous les clips de sort : raylib le décode une
fois et le joue au milieu du mélange, pas dans un coin.

## 5. Régler, et les pièges

Les boutons, dans l'ordre où on les attraperait :

| bouton | effet |
|---|---|
| `SCREAM_START` | niveau du cri à `t = 0` ; le baisser fait ressortir le blast |
| `SCREAM_ATTACK` | temps que met le cri à monter à plein |
| `SCREAM_HOLD` | durée à plein avant que le feu reprenne le dessus |
| `SCREAM_GAIN` | niveau de crête du cri sous le feu |
| `SCREAM_AT` | décalage du cri après l'impact |
| `OUT_LEN` | longueur du clip ; doit rester ≥ 1.7 s (la recette) |
| `FIRE_GAIN` | niveau du lit ; à monter si le feu doit couvrir le cri plus tôt |

Quelques pièges :

- **Pas de diff pour un mp3.** Un diff git d'un `.mp3` ne dit rien de ce qui a
  bougé. Gardez l'intention dans les commentaires et les constantes, comme le
  fait déjà le script — c'est tout ce qu'on peut relire.
- **Le script n'est pas reproductible sans ses entrées.** `scream.mp3` et
  `inferno-fire.mp3` sont sous `assets/source/audio/`, ignoré. Un clone frais
  n'a que la sortie et ne peut pas la refaire : gardez les deux masters.
- **Une enveloppe, pas un fondu global.** Si vous remplacez `arc` par un simple
  fondu de fin, le cri reste à plein jusqu'à la toute fin et couvre le feu ;
  c'est la partie montante (`SCREAM_START`) qui fait entendre les deux au début.
- **Les assets sont un sous-module.** Le script écrit directement dans
  `assets/sounds/` : committez avec `scripts/push_assets.sh "message"`, comme
  n'importe quel autre changement d'asset.

## Essayez

```sh
python3 scripts/gen_inferno_sound.py
dune build && dune exec ./bin/gui.exe
# jouez Colère, lancez Scorching Voice (anger.inferno) sur une créature
```

Pour entendre la bascule, écoutez les 300 premières millisecondes : le blast
doit y être aussi présent que le cri. Montez `SCREAM_START` vers `1.0` et le
cri écrase le feu dès le départ ; baissez-le vers `0.1` et le cri n'arrive
qu'en fondu. Pour déplacer le moment où le feu reprend le dessus, jouez sur
`SCREAM_HOLD` (le cri reste à plein plus ou moins longtemps) plus que sur
`SCREAM_GAIN` (qui règle le niveau, pas le basculement).
