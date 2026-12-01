# Hettie — `campaign.duckwoman`

Fiche de langue pour la rencontre `duckwoman` (chapitre *day*, x 0,33 / y 0,43,
débloquée après `entomologist` — Mirelle — ; le nœud est une **rencontre**, non
un duel : il figure dans `Campaign.npcs`, son portrait est `duckwoman` et son
nom `Hettie`). C'est le carrefour de la journée : la cane Hettie propose deux
`choice`, `go_city` (`Vào thành phố`), qui mène à l'arène des `dudes` (Brannoc),
et `avoid_city` (`Tránh thành phố`), qui mène aux `disciples` (Anh Ezra). Elle
n'a donc qu'un `message` à étudier, et les deux mots qui le referment.

**Ton.** Hettie adresse au joueur `bạn`, la deuxième personne neutre et amicale
déjà entendue chez Mirelle (`campaign.entomologist.md`), chez Ezra
(`campaign.disciples.md`) et chez Perrin (`campaign.innkeeper.md`) — jamais le
`ngươi` autoritaire des maîtres de la montagne. La particule `nhé` adoucit
encore l'adresse : ce n'est pas un ordre, c'est un conseil de voisine. Le
message n'affirme rien, il propose (`Hoặc`), et les deux `choice` font de
l'auditeur le seul maître du départ. En français, la phrase appelle d'ailleurs
le vouvoiement (« Ouvrez l'œil ») : la cane est polie, pas familière.

---

## 1. `message` — la ville et le chemin creux

> Thành phố dạo này đông nghẹt. Để mắt tới nhé — may ra bạn sẽ gặp một pháp sư thật sự biết dùng phép thuật. Hoặc đi những con đường vắng cho khỏi đám đông.

*La ville est bondée ces jours-ci. Ouvre l'œil — avec un peu de chance tu
rencontreras un mage qui sait vraiment se servir de la magie. Ou prends les
chemins déserts pour éviter la foule.*

### `Thành phố` — la ville

- `thành` : cité, enceinte fortifiée (**sino-vietnamien `城`**). `phố` :
  rue marchande, boutique (emprunt ancien au chinois `舖`, « boutique, rue des
  boutiques »).
- Le mot accole la citadelle et la rue commerçante : « la ville » vietnamienne
  est d'abord un marché derrière des murs. À rapprocher du `mùi thành phố`
  d'Ulfgar (`campaign.barbarians.md`), où la ville sent la vie molle.

### `dạo này` — ces jours-ci

- `dạo` : un temps, une période (il y a quelque temps) —
  **purement vietnamien**. `này` : ce …-ci (native).
- `dạo này` = « ces derniers temps ». La locution est floue et parlée : Hettie
  ne date rien, elle constate une vague de monde, comme on parle de la saison.

### `đông nghẹt` — bondée, noire de monde

- `đông` : nombreux (**purement vietnamien**). `nghẹt` : bouché, obstrué
  (native).
- Le redoublement expressif dit plus que « beaucoup de gens » : la ville est
  *engorgée*, saturée. C'est le contraire exact du `vắng` (désert) de la fin du
  message, et l'annonce du `đám đông` (la foule). Voir `campaign.antimancer.md`,
  où Corvin méprise la même masse.

### `Để mắt tới` — ouvrir l'œil, surveiller

- `để` : poser (**purement vietnamien**). `mắt` : œil (native). `tới` : vers,
  jusqu'à (native).
- Littéralement « poser l'œil vers ». L'expression est concrète : on tourne le
  regard vers ce qui va passer. Hettie ne promet pas le mage, elle demande de
  guetter.

### `nhé` — hein, dis donc (particule d'adoucissement)

- **Purement vietnamien.** `nhé` se place en fin de phrase et cherche
  l'accord : « d'accord ? », mais avec plus de douceur que `nhé` ne l'avoue.
- C'est le seul vrai geste de la cane : elle met une main sur l'épaule du
  voyageur. Comparer l'exhortation `đi` de Perrin (`campaign.innkeeper.md`),
  qui invitait à entrer ; `nhé` n'invite à rien, il rend le conseil complice.

### `may ra` — avec un peu de chance

- `may` : la chance, le sort favorable (**purement vietnamien**), le même mot
  que dans `may mắn`. `ra` : particule de résultat (native).
- `may ra` = « si le sort le veut ». Hettie met le mage sous le signe du
  hasard : elle ne le connaît pas, elle en a seulement entendu parler.

### `bạn` — toi, toi qui es là

- Pronom de la deuxième personne, neutre et amical, étymologiquement « ami »
  (**sino-vietnamien `伴`**, « compagnon »), mais senti comme
  **purement vietnamien** à l'usage. C'est le `bạn` des rencontres paisibles :
  Mirelle (`campaign.entomologist.md`), Ezra (`campaign.disciples.md`), la
  loutre (`campaign.beaver.md`).
- Hettie ne se place pas au-dessus : elle parle *à* un voyageur, pas *à* un
  élève.

### `sẽ` — marqueur du futur

- **Purement vietnamien.** `sẽ` place l'événement devant : « tu rencontreras »,
  non « tu rencontres ». Il ouvre la promesse.

### `gặp` — rencontrer

- **Purement vietnamien.** `gặp` = croiser, tomber sur quelqu'un. Le verbe du
  hasard plus que du rendez-vous.

### `pháp sư` — le mage

- **Sino-vietnamien `法師`** : `pháp` `法` (« loi, méthode, magie ») + `sư`
  `師` (« maître »). Le mot savant, celui des duels et de l'épilogue
  (`campaign.epilogue.md`), de la panthère (`campaign.panther.md`) et du
  pêcheur (`campaign.fisherman.md`).
- Hettie le prononce sans crainte : pour elle, le mage est un spectacle de rue,
  quelque chose à trouver dans la foule.

### `thật sự` — vraiment, véritablement

- `thật` : vrai (**purement vietnamien**). `sự` : nominalisateur
  **sino-vietnamien `事`** (« chose, affaire » ; le même que dans `sự cân bằng`
  de `campaign.epilogue.md`).
- `thật sự` = « pour de vrai ». Le mot suppose des faux : parmi les mages de la
  ville, beaucoup font semblant. Hettie cherche l'authentique.

### `biết dùng phép thuật` — savoir se servir de la magie

- `biết` : savoir (**purement vietnamien**). `dùng` : employer, se servir de
  (native).
- `biết dùng` = non pas « connaître » la magie, mais *savoir s'en servir* —
  une compétence de la main, pas un titre. C'est le critère d'Hettie.

### `phép thuật` — la magie, le sort

- `phép` : procédé, sort (reflexe populaire de `法`, le caractère lu savamment
  `pháp`), **purement vietnamien** à l'oreille. `thuật` : art, technique
  (**sino-vietnamien `術`**).
- **Le trait de langue du message.** Le même caractère `法` paraît deux fois
  dans la phrase, sous deux formes : `pháp sư` (le mage, lecture savante) puis
  `phép thuật` (la magie, forme courante). Hettie passe du titre au
  savoir-faire, du personnage à la chose. À rapprocher de `phép thuật` chez
  Orsino (`campaign.conjurer.md`), dans l'épilogue et chez Kahjivir
  (`campaign.kahjivir.md`), où la magie est un métier qui se travaille.

### `Hoặc` — ou

- **Sino-vietnamien `或`.** La conjonction pose l'alternative : c'est
  exactement la bifurcation que les deux `choice` proposent ensuite. Le message
  est le panneau indicateur ; les boutons, la route.

### `những con đường vắng` — les chemins déserts

- `những` : marque du pluriel indéfini (**purement vietnamien**). `con` :
  classificateur des voies (native). `đường` : chemin, route (native, voir
  `con đường` chez Brannoc, `campaign.dudes.md`). `vắng` : désert, silencieux
  (native).
- `vắng` est l'antithèse exacte de `đông nghẹt` : au lieu de la foule
  engorgée, les routes vides. Tout le message tient dans cette opposition, et
  les deux `choice` la rejouent.

### `cho khỏi` — pour éviter

- `cho` : pour, afin de (**purement vietnamien**). `khỏi` : être quitte de,
  échapper à (native, le même mot que dans `khỏi bệnh`).
- `cho khỏi` = « pour s'épargner ». Hettie ne dit pas « fuis », mais
  « épargne-toi » : elle comprend qu'on puisse vouloir éviter la foule.

### `đám đông` — la foule

- `đám` : tas, groupe, troupe (**purement vietnamien**, vaguement
  dépréciatif). `đông` : nombreux (native), le même `đông` que dans
  `đông nghẹt`.
- `đám đông` = « la masse ». Le message se referme sur le mot qui le hantait :
  `đông nghẹt` (la ville engorgée) devient `đám đông` (la foule anonyme). Voir
  Corvin (`campaign.antimancer.md`), qui appelle ainsi la meute des médiocres.

---

## 2. `choice.go_city` — entrer

> Vào thành phố

*Aller en ville.*

### `Vào` — entrer, aller dans

- **Purement vietnamien.** `vào` = pénétrer dans un lieu clos, entrer.
- Le choix est un mouvement *vers l'intérieur* : on ne va pas « en direction
  de » la ville, on y entre. Le verbe répond au `thành` du § 1 (l'enceinte) :
  franchir le mur, entrer dans le marché. C'est la porte de l'arène de Brannoc
  (`campaign.dudes.md`).

### `thành phố` — la ville

(`thành phố` est expliqué au § 1.)

---

## 3. `choice.avoid_city` — contourner

> Tránh thành phố

*Éviter la ville.*

### `Tránh` — éviter, contourner

- **Purement vietnamien.** `tránh` = se détourner de, esquiver, laisser de
  côté. Le verbe du détour et de l'écart.
- C'est l'exact contraire de `Vào` : au lieu d'entrer, on contourne. `tránh`
  réalise le `cho khỏi đám đông` du § 1 (s'épargner la foule) : le conseil
  devient geste. La route mène alors à Ezra (`campaign.disciples.md`).

### `thành phố` — la ville

(`thành phố` est expliqué au § 1.)

---

*Les deux `choice` ne font que rejouer l'alternative du § 1 : `Vào` (entrer)
contre `Tránh` (contourner), la ville contre les chemins déserts, Brannoc
contre Ezra. Hettie n'a pas de maison : elle est un carrefour, et son seul
vocabulaire est celui du marchand, du mage et de la foule — le monde des
hommes.*
