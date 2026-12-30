# Bagh — `campaign.panther`

Fiche de langue pour le texte de la rencontre `panther` (chapitre *night*,
débloqué après `shadowmage` ; le nœud est une **rencontre**, non un duel :
`Campaign.npcs`, portrait `panther`, nom `Bagh`). Bagh n'a pas de maison : la
rencontre associe une narration liminaire, `campaign.panther.intro`, illustrée
par `assets/campaign/panther_eyes.jpg`, et son propre avertissement,
`campaign.panther.message`. Le premier champ place le joueur face à l'animal ;
le second est un avertissement de promeneur nocturne, le pendant animal de la
séquence `campaign.night` : la nuit, sous ses airs de calme, fabrique des
histoires. Elle trouve son contrepoint dans `campaign.elder.md` : la même nuit,
mais vue par un ancien, qui avertit non des récits mais des royaumes que les
mages s'y bâtissent.

**Ton.** La narration liminaire interpelle le joueur avec `bạn`. Bagh parle
ensuite à la première personne neutre (`tôi`), comme l'hôte de la nuit
(`campaign.night.md`), et non au `ta` dominateur des maîtres. Il s'adresse
d'abord directement au joueur avec ce même `bạn` neutre (« Bạn không cần sợ
đâu »), puis décrit les victimes par `họ` (les gens déjà pris dans les
histoires). Il ne dit ni `ngươi` ni `ta` : son ouverture apaise le joueur au
lieu de l'abaisser. Son sujet n'est pas le duel mais le récit qui l'entoure —
`thôi miên` (« hypnotiser »), `câu chuyện` (« histoire »), `khoảng trống` (« le
vide ») et `nghi ngờ` (« le doute »).

---

## 1. `campaign.panther.intro` — deux yeux dans la nuit

> Trong bóng tối, một đôi mắt đang nhìn chằm chằm vào bạn. Chúng ngang tầm mắt bạn, và mặc dù sợ hãi, bạn vẫn tiến lại gần.

*Dans l'obscurité, deux yeux vous fixent. Ils sont à la hauteur de vos yeux et,
malgré votre peur, vous vous approchez.*

### `Trong bóng tối` — dans les ténèbres

- `trong` : dans (**purement vietnamien**). `bóng tối` : littéralement « ombre
  sombre » (`bóng` et `tối` sont natifs), voir le § 2 et `campaign.night.md`.
- La narration ne nomme pas encore la panthère : l'image montre deux petits
  points lumineux sous les branches à peine visibles d'un arbre, sans révéler
  l'animal, avant que Bagh ne prenne la parole.

### `một đôi mắt` — une paire d'yeux

- `một` : un (**purement vietnamien**). `đôi` : paire, duo (natif). `mắt` :
  œil (natif). `một đôi mắt` dit naturellement « une paire d'yeux », donc
  exactement deux yeux.
- Le classificateur insiste sur le couple plutôt que sur un visage complet :
  le regard précède l'identification de l'animal.

### `nhìn chằm chằm vào bạn` — vous fixer du regard

- `nhìn` : regarder (**purement vietnamien**). `chằm chằm` : fixement, sans
  détourner les yeux (réduplication native). `vào` : vers (natif). `bạn` :
  pronom d'adresse neutre, voir `campaign.dark_land.md`.
- Comme dans l'ouverture du monologue de Bagh au § 2, la narration s'adresse
  directement au joueur : ses yeux croisent ceux de la créature.

### `ngang tầm mắt bạn` — à la hauteur de vos yeux

- `ngang` : de même niveau (**purement vietnamien**). `tầm` : portée, niveau
  (natif dans `tầm mắt`). `mắt bạn` : vos yeux (`mắt` + `bạn`, voir ci-dessus).
- La créature n'est ni au-dessus ni au-dessous du joueur : cette hauteur des
  yeux supprime le repère de taille et rend la rencontre plus intime.

### `mặc dù sợ hãi` — malgré la peur

- `mặc dù` : bien que, malgré (**purement vietnamien**). `sợ` : craindre ;
  `hãi` : effrayer (natifs). `sợ hãi` : être effrayé.
- La peur est ici ressentie directement, alors que le § 2 la nomme avec
  `nỗi sợ` et en fait une présence qui suit les victimes.

### `vẫn tiến lại gần` — malgré tout, s'approcher

- `vẫn` : encore, toujours (**purement vietnamien**). `tiến` : avancer
  (**sino-vietnamien `進`**). `lại` : particule de direction ou de retour
  (native). `gần` : proche (natif). `tiến lại gần` : avancer vers, s'approcher.
- `vẫn` marque la contradiction avec la peur : le joueur surmonte sa peur, ou
  du moins avance avec elle. Ce pas vers les yeux prépare la confidence de Bagh.

## 2. `campaign.panther.message` — les histoires qui tiennent les gens

> Bạn không cần sợ đâu. Tôi chỉ nhìn thôi. Ở quanh đây, tôi đã thấy các pháp sư thôi miên người ta và nhốt họ vào những câu chuyện không hề có thật. Và trong những câu chuyện đó, ánh sáng cũng nguy hiểm không kém bóng tối — nó đã bị bóp méo, bị lợi dụng để che giấu những gì bóng tối che chở. Ánh sáng khiến họ nghi ngờ những gì sống trong bóng tối, cái khoảng trống mà chính họ có thể đã lấp đầy. Trong khoảng trống ấy, nỗi sợ len vào và đi theo họ ra ngoài, đến tận ban ngày.

*Vous n'avez pas besoin d'avoir peur. Je me contente de regarder. Dans les
environs, j'ai vu des mages hypnotiser les gens et les enfermer dans des
histoires qui n'existent pas. Et dans ces histoires, la lumière est tout aussi
dangereuse que l'ombre — on l'a trafiquée, utilisée pour cacher ce que
l'obscurité abrite. La lumière leur fait douter de ce qui vit dans les ténèbres, du
vide qu'ils auraient pu combler eux-mêmes. Dans ce vide, la peur s'insinue et
les suit dehors, même en plein jour.*

### `Bạn không cần sợ đâu` — vous n'avez pas besoin d'avoir peur

- `bạn` : pronom d'adresse neutre, voir le § 1. `không cần` : ne pas avoir
  besoin ; `sợ` : craindre ; `đâu` : particule finale qui adoucit la phrase.
  Cette tournure de rassurance est **purement vietnamienne**.
- Bagh parle ici directement au joueur, contrairement à la suite où il décrit
  les victimes par `họ`. La particule `đâu` et l'absence de `ngươi` ou de `ta`
  rendent cette ouverture calme et bienveillante, sans supériorité.

### `Tôi chỉ nhìn thôi` — je me contente de regarder

- `tôi` : première personne neutre ; `nhìn` : regarder ; `chỉ … thôi` : double
  restriction signifiant « ne … que » (**purement vietnamiens**, voir `nhìn`
  au § 1).
- Bagh précise qu'il observe sans attaquer. Ce « ne … que » rassure le joueur
  et installe le calme de la créature avant le récit plus inquiet qui suit.

### `Ở quanh đây` — ici, dans les environs

- `ở` : dans, à ; `quanh` : autour ; `đây` : ici (**purement vietnamiens**).
- Le repère est désormais spatial plutôt que temporel : Bagh situe les faits
  dans les environs au lieu d'ouvrir par `Ban đêm`. La nuit demeure dans
  l'intro et dans la chute `đến tận ban ngày` ; voir `campaign.night.md`,
  `campaign.elder.md` (`Ban đêm`) et `campaign.soulbinder.md` (`vào ban đêm`).

### `các pháp sư` — les mages

- `các` : marque du pluriel (**sino-vietnamien `各`**, voir
  `campaign.intro.md`). `pháp sư` : mage (**sino-vietnamien `法師`** : `pháp`
  法 « loi, magie » + `sư` 師 « maître »).
- Le mot neutre du sorcier, celui de `campaign.powermancer.md` et
  `campaign.epilogue.md`. Bagh ne les juge pas par leur puissance mais par
  leur art du récit.

### `thôi miên` — hypnotiser

- **Sino-vietnamien** : `thôi` 催 (« pousser, presser ») + `miên` 眠
  (« sommeil »). Le mot évoque la suggestion qui endort la vigilance.
- `thôi miên người ta` = « hypnotiser les gens ». Ce n'est pas tuer ni
  blesser : c'est faire tomber la conscience dans un autre état, une violence
  douce.

### `người ta` — les gens, on

- `người` : personne (**purement vietnamien**). `ta` : ici « soi, on », dans le
  composé `người ta` = « les gens, autrui ».
- `người ta` = « les gens », indéterminé et presque impersonnel : Bagh ne
  nomme aucune victime, ce qui rend la scène plus inquiétante.

### `nhốt` — enfermer

- **Purement vietnamien.** `nhốt` = enfermer (un animal, une personne) dans un
  espace clos.
- `nhốt họ vào những câu chuyện` = « les enfermer dans des histoires ». La
  prison n'est pas de pierre mais de récit : on est enfermé par ce qu'on croit.
  Voir `giam cầm` (`campaign.trappers.md`).

### `câu chuyện` — l'histoire

- `câu` : phrase (native, comme dans `câu chữ`). `chuyện` : histoire, affaire
  (**purement vietnamien**).
- `những câu chuyện` = « les histoires ». À distinguer de l'histoire vraie du
  narrateur : `chuyện` peut être raconté ou inventé, et c'est précisément le
  point de Bagh.

### `không hề có thật` — qui n'a pas la moindre réalité

- `không` : négation. `hề` : particule qui renforce l'absolu de la négation
  (**purement vietnamien**). `có thật` : être vrai (`thật` : vrai, réel,
  native).
- `không hề có thật` = « pas vrai du tout ». La négation est catégorique : ces
  histoires ne sont pas seulement exagérées, elles n'existent pas.

### `Và trong những câu chuyện đó` — et dans ces histoires-là

- `Và` : et. `trong` : dans (**purement vietnamien**). `những` : marque du
  pluriel. `đó` : là, ces …-là.
- La locution reprend `câu chuyện` pour ouvrir le second mouvement : le lieu
  des histoires a ses propres lois, où la lumière elle-même est piégée.

### `ánh sáng` — la lumière

- `ánh` : reflet, éclat (**purement vietnamien**). `sáng` : clair, lumineux
  (native).
- `ánh sáng` = « la lumière ». C'est la matière même de la maison `lightstave`
  (`campaign.lightstave.md`, `ánh sáng`, `bóng tối`) : ici, Bagh inverse
  l'opposition — la lumière n'est pas le bien, elle peut être le piège.

### `nguy hiểm không kém` — aussi dangereuse que

- `nguy hiểm` : dangereux (**sino-vietnamien `危險`** : `nguy` 危 « péril » +
  `hiểm` 險 « pente raide, danger »). `không kém` : pas moins (que).
- `nguy hiểm không kém bóng tối` = « aussi dangereuse que l'ombre ». Le
  comparatif inverse la morale habituelle : ni la lumière ni l'ombre ne sont
  sûres.

### `bóng tối` — l'ombre, les ténèbres

- `bóng` : ombre portée (**purement vietnamien**). `tối` : sombre (native).
- Voir `campaign.lightstave.md`, `campaign.darkpriest.md`,
  `campaign.dreamweaver.md`. Bagh réunit enfin les deux termes de l'opposition
  lumière/ténèbres pour les déclarer équivalents en danger.

### `nó đã bị bóp méo` — on l'a déformée, faussée

- `bị` : particule passive (**purement vietnamien**). `bóp méo` : déformer,
  fausser (`bóp` : presser ; `méo` : de travers, natifs).
- `nó đã bị bóp méo` = « elle a été déformée ». La lumière n'est plus la
  lumière nue : quelqu'un y a touché.

### `bị lợi dụng` — on l'a exploitée, détournée

- `lợi dụng` : profiter de, exploiter (**sino-vietnamien** : `lợi` 利
  « profit » + `dụng` 用 « user »). Registre neutre à péjoratif.
- `bị lợi dụng để che giấu` = « détournée pour cacher ». La lumière sert de
  paravent à ce que la nuit abrite.

### `che giấu` — cacher, dissimuler

- `che` : couvrir, voiler (**purement vietnamien**). `giấu` : cacher (native).
- `che giấu những gì bóng tối che chở` = « cacher ce que l'ombre abrite ». La
  lumière ne dissimule plus une *action* de la nuit, mais le refuge qu'elle
  offre : on ne sait plus si l'ombre cache un monstre ou un abri.

### `che chở` — abriter, protéger

- `che` : couvrir (native, voir ci-dessus). `chở` : porter, transporter
  (**purement vietnamien**), au sens de prendre sous son aile.
- `những gì bóng tối che chở` = « ce que l'ombre abrite ». Le verbe est
  **positif** : la nuit protège quelque chose. C'est le renversement de la
  phrase : la lumière, qui cache, devient le voile ; l'ombre, qui abrite,
  devient le refuge. Voir `campaign.night.md`, où la nuit « tient » déjà ses
  créatures.

### `Nó` — elle, cela

- Pronom anaphorique neutre renvoyant à `ánh sáng` (la lumière, ici traitée
  comme une force). Il est sujet de `nó đã bị bóp méo` ; la phrase suivante
  reprend explicitement `Ánh sáng` comme sujet de `khiến`.
- L'alternance `nó` → `Ánh sáng` lève toute ambiguïté sur l'auteur du doute :
  ce n'est pas l'ombre, mais la lumière trafiquée qui agit sur les esprits.

### `khiến` — faire que, provoquer

- **Purement vietnamien** (voir `campaign.intro.md`, `điều gì đó khiến bạn lo
  lắng`).
- `Ánh sáng khiến họ nghi ngờ` = « la lumière les fait douter ». La lumière
  est explicitement le sujet de cet effet mental, tandis que les victimes sont
  désignées par le collectif `họ`, et non par le `bạn` interpellé au début.

### `họ` — eux, les gens

- Pronom de la troisième personne du pluriel, **purement vietnamien**. Il
  reprend `người ta` (les gens) : Bagh ne parle plus au joueur, il décrit les
  victimes restées prisonnières des histoires.
- Le glissement `người ta` → `họ` referme la phrase sur les mêmes gens : ce
  sont eux qui doutent, et la peur les suivra, pas le joueur directement.

### `nghi ngờ` — douter, suspecter

- `nghi` : douter, **sino-vietnamien `疑`**. `ngờ` : suspecter, se méfier
  (**purement vietnamien**).
- Voir `campaign.snowblood.md` (`Không còn chỗ cho nghi ngờ`) : le même
  composé, mais ici le doute n'est pas dissipé — il est inoculé par la magie.
  Douter de ce qui `sống trong bóng tối`, c'est douter aussi de ce que la
  lumière montre.

### `sống` — vivre

- **Purement vietnamien.** Verbe de la vie. À comparer à l'ancien `che giấu` :
  la nuit n'est pas un vide qui dissimule, c'est un lieu où quelque chose
  **vit** et respire.
- `những gì sống trong bóng tối` = « ce qui vit dans les ténèbres ». La
  formule évoque des créatures, pas un secret : l'obscurité est habitée.

### `khoảng trống` — le vide, la lacune

- `khoảng` : intervalle, espace (**sino-vietnamien `曠`** : « étendu, laissé
  vide »). `trống` : vide, vacant (**purement vietnamien**). Le composé désigne
  un espace laissé libre, une place vacante.
- `cái khoảng trống` = « le vide ». Il naît du doute : en doutant de ce qui
  vit dans l'ombre, on ouvre une place en soi. Voir `nỗi sợ` plus bas : c'est
  ce vide que la peur va occuper.

### `mà chính họ có thể đã lấp đầy` — qu'ils auraient pu combler eux-mêmes

- `mà` : relatif. `chính` : précisément, même (**purement vietnamien**) — il
  rejette la responsabilité sur les victimes. `lấp đầy` : remplir jusqu'au
  bord (`lấp` : combler un trou, `đầy` : plein, natifs).
- `cái khoảng trống mà chính họ có thể đã lấp đầy` = « le vide qu'ils
  auraient pu remplir eux-mêmes ». La phrase renvoie au libre arbitre : le vide
  aurait pu être comblé par les victimes elles-mêmes, avant que la lumière ne
  s'y glisse.

### `nỗi sợ` — la peur

- `nỗi` : classificateur des états affectifs (**purement vietnamien**, comme
  dans `nỗi buồn`, `nỗi đau`). `sợ` : craindre (native).
- `nỗi sợ` = « la peur » comme sentiment durable, presque une entité. Voir le
  concept de nỗi sợ dans les classes du jeu (`fear`).
- Elle vient occuper le `khoảng trống` du § précédent : le vide ouvert par le
  doute ne reste pas vide, il se remplit de peur.

### `len vào` — s'insinuer, se glisser dans

- `len` : se glisser, pénétrer doucement (**purement vietnamien**). `vào` :
  entrer (native).
- `nỗi sợ len vào` = « la peur s'insinue ». Le verbe dit une entrée lente et
  silencieuse, sans effraction : la peur n'attaque pas, elle se coule dans le
  vide déjà ouvert par le doute.

### `đi theo` — suivre, accompagner

- `đi` : aller. `theo` : suivre (**purement vietnamien**, voir aussi
  `campaign.night.md`, `theo … lên núi`).
- `đi theo họ ra ngoài` = « les suivre dehors ». La peur est un animal familier
  qui emboîte le pas aux victimes, de la nuit au jour.

### `tận ban ngày` — jusqu'en plein jour

- `tận` : jusqu'à, jusqu'au bout (**purement vietnamien**). `ban ngày` :
  plein jour (`ban` moment + `ngày` jour, voir `campaign.powermancer.md`).
- `đến tận ban ngày` = « jusque dans la journée même ». La préposition `tận`
  souligne que la nuit ne s'arrête pas au lever du soleil : les histoires la
  transportent avec elles. C'est la conclusion exacte de la séquence nocturne.
