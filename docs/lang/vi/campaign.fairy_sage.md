# Thistle trưởng lão — `campaign.fairy_sage`

Fiche de langue pour la rencontre `fairy_sage` (chapitre *day*, débloquée après
le duel de `fairy_knight`, `campaign.fairy_knight.md` ; elle ouvre à son tour le
nœud `ram`, `campaign.ram.md`). C'est une **rencontre**, non un duel : le
portrait est `fairy_sage`, déclaré dans `Campaign.npcs`. La carte se présente en
**trois temps** : un paragraphe de narration (`campaign.fairy_sage.intro`) que le
bouton `campaign.next` fait suivre du discours du sage
(`campaign.fairy_sage.message`), puis, le discours achevé, un dernier
paragraphe de narration (`campaign.fairy_sage.outro`) posé sur la clairière
endormie (`assets/campaign/fairy_sage_bed.jpg`), où le voyageur s'endort. Le
vieux sage est assis, appuyé sur une canne,
ailes déployées, sous la robe à capuche : il est la voix du peuple féerique, non
un garde comme Elowen.

**Ton.** La narration s'adresse au lecteur avec `bạn`, le `vous` neutre des
scènes de repos (`campaign.night.rest`, `campaign.antimancer.wake`), et non le
`ngươi` des maîtres. Le sage, lui, parle de lui et des siens à la première
personne du pluriel **exclusif**, `bọn ta` (« nous autres, pas toi ») : c'est le
`ta` souverain d'Elowen (`campaign.fairy_knight.md`) mis au pluriel. Il emploie
`bạn` pour s'adresser au joueur — la Cour peut toiser, le vieux sage accueille.
Sa phrase s'ouvre sur un constat — le voyageur tient debout seul, et peut-être
l'entend —, puis se bâtit comme un adieu qui se ravise : l'intention, la
réalité, le déclin, puis l'accueil. Il ne congédie pas le voyageur, il l'invite
à se reposer.

---

## 1. `intro` — au seuil du royaume

> Choáng ngợp trước những cây cổ thụ, bạn bước vào cõi tiên. Những đốm sáng lượn vòng đằng xa trên đầu bạn.

*Impressionné par les arbres géants, tu entres dans le royaume des fées. Des
lumières tournoient au loin, au-dessus de ta tête.*

### `choáng ngợp` — saisi, submergé par l'ampleur

- `choáng` : pris de vertige, étourdi (**purement vietnamien**) ; `ngợp` :
  submergé, comme privé d'air devant trop de grandeur (native). Le composé dit
  l'**excès** : les arbres dépassent le voyageur avant même qu'il ne les nomme.
- L'intro s'ouvre sur l'**effet produit sur le voyageur**, non sur le lieu. Le
  royaume des fées ne se décrit pas de l'extérieur : il s'éprouve. C'est déjà la
  leçon du sage, dont le pouvoir agit par l'impression et non par la force
  (§ 2, `Ảnh hưởng`).

### `bước vào` — entrer, franchir le seuil

- `bước` : le pas (**purement vietnamien**, voir `bước chân` chez Bram,
  `campaign.ram.md`) + `vào` : entrer (native).
- Le même pas que la frontière d'Elowen (`đặt chân`, `campaign.fairy_knight.md`)
  et que l'engagement de Bram (`đã bước vào`, `campaign.ram.md`) : on ne visite
  pas le royaume des fées, on y **entre**.

### `cõi tiên` — le royaume des fées, le monde des immortels

- `cõi` : domaine, royaume (**purement vietnamien**), souvent spirituel
  (`cõi âm`, le monde des morts). `tiên` : fée, immortelle (**sino-vietnamien
  `仙`**, le même que `Tiên nữ`, `campaign.fairy_knight.md`).
- `cõi tiên` n'est pas un pays sur la carte : c'est un **plan** à part, ce que
  confirmera le discours (« le monde imaginaire »). L'errant n'a pas changé de
  province, il a changé de monde.

### `những cây cổ thụ` — les arbres géants, les arbres anciens

- `cây` : arbre (**purement vietnamien**). `cổ` 古 (« ancien ») + `thụ` 樹
  (« arbre ») : **sino-vietnamien**.
- L'accent est sur la **taille et l'âge** : `cổ thụ` est l'arbre qui a vu les
  siècles. Le seuil féerique se reconnaît à ses arbres, comme la frontière
  d'Elowen se reconnaissait à ses roseaux. Ils sont aussi la **première
  impression** du royaume : c'est leur grandeur qui fait basculer le voyageur.

### `đốm sáng` — les points de lumière

- `đốm` : tache, point (**purement vietnamien**). `sáng` : clair, lumineux
  (native).
- Petites lumières sans nom, comme les `ánh sáng` de Liriel
  (`campaign.faerie_druid.md`) : même peuple, lumière plus froide ici.

### `lượn vòng` — tournoyer, décrire des cercles

- `lượn` : glisser, évoluer en rond (**purement vietnamien**). `vòng` : cercle,
  tour (native).
- Le mot dit le **mouvement continu** : les lumières ne volent pas vers le
  voyageur, elles dansent à distance. Le royaume se donne à voir, pas à saisir.

### `đằng xa` — au loin

- `đằng` : direction, côté (**purement vietnamien**, comme dans `đằng kia`).
  `xa` : loin (native).
- L'ouverture garde ses distances : le merveilleux est **déjà là mais pas encore
  atteint**. Même distance que la montagne chez Bram (`campaign.ram.md`).

### `trên đầu bạn` — au-dessus de ta tête

- `trên` : sur, au-dessus (**purement vietnamien**). `đầu` : tête (native).
- Le regard doit se lever : le monde féerique occupe le **haut**, comme les
  cimes. Cette verticalité relie la scène à l'ascension de la montagne.

---

## 2. `message` — l'aveu du vieux sage

> Bạn có vẻ đã tự đứng vững. Có lẽ bạn có thể nghe được lời này. Bọn ta, những vị tiên, cố giúp loài người tìm đường qua thế giới tưởng tượng. Trong thế giới thực, bọn ta không mang hình dạng này. Ảnh hưởng của bọn ta nay đang tàn lụi, vì những pháp sư khác dùng sức mạnh của họ để lu mờ bọn ta. Bạn đến với bọn ta qua đầm lầy. Bạn có tưởng nó có thể che giấu một nơi như thế này không? Ồ! Hẳn bạn đã mệt. Xin cứ tự nhiên như ở nhà và nghỉ ngơi một chút.

*Tu sembles capable de te tenir debout par toi-même. Tu peux peut-être
entendre ces paroles. Nous, les fées, nous efforçons d'aider les humains à
trouver leur chemin à travers le monde imaginaire. Dans le monde réel, nous ne
portons pas cette forme. Notre influence décline à présent, car d'autres mages
nous éclipsent de leur propre pouvoir. Tu es venu à nous par le marais.
Imaginais-tu qu'il pût cacher un endroit comme celui-ci ? Oh ! Tu dois être
fatigué. Je t'en prie, fais comme chez toi et repose-toi un peu.*

### `có vẻ` — sembler, avoir l'air de

- `Bạn` : toi (**purement vietnamien**), l'adresse d'accueil déjà posée dans le
  `Ton.`. `có` : avoir (**purement vietnamien**) + `vẻ` : air, apparence
  (native).
- `có vẻ` = « avoir l'air de ». Le sage n'affirme pas, il **observe** : comme
  plus bas `Hẳn` (« sans doute »), la fée lit l'état du voyageur au lieu de le
  lui demander.

### `tự đứng vững` — se tenir debout par soi-même

- `tự` 自 (« soi-même », **sino-vietnamien**) ; `đứng` : être debout
  (**purement vietnamien**) ; `vững` : ferme, stable (native).
- `đứng vững` dit la stabilité sous la poussée, comme l'arbre qui résiste au
  vent ; `tự` en fait une **autonomie**. Le voyageur n'a plus besoin qu'on le
  porte — le seuil même qui, plus tard, pourra le rendre `điếc` (§ 3).

### `Có lẽ` — peut-être

- `có` : avoir (**purement vietnamien**) ; `lẽ` : raison, droit (native, le
  même que dans `lẽ ra`, « en principe »).
- `Có lẽ` marque la **probabilité prudente** : le sage ignore si le voyageur
  l'entend. La locution suspend la phrase comme un test.

### `nghe được lời này` — entendre ces paroles

- `nghe` : écouter, entendre (**purement vietnamien**) ; `được` : pouvoir, être
  en mesure de (native) ; `lời` : parole, propos (native) ; `này` : ce, cette
  (native).
- `nghe được` insiste sur la **capacité** : non pas écouter, mais parvenir à
  percevoir. `lời này` désigne le discours qui suit. Le couple
  `nghe`/`điếc` (§ 3) encadre tout le message : ce que la première phrase
  accorde, la dernière le remet en doute.

### `Bọn ta` — nous autres (exclusif)

- `bọn` : groupe, bande (**purement vietnamien**, familier) ; `ta` : je/nous
  souverain (**purement vietnamien**, le `ta` d'Elowen,
  `campaign.fairy_knight.md`).
- `bọn ta` **exclut** l'auditeur, à la différence du `chúng ta` inclusif : le
  sage parle au nom d'un peuple, pas au nom de l'humanité. Voir `các tiên nữ
  của ta` chez Liriel (`campaign.faerie_druid.md`).

### `những vị tiên` — les fées (personnes féeriques)

- `những` : pluriel (**purement vietnamien**). `vị` : classificateur de respect
  pour les personnes (native, un peu solennel). `tiên` : fée
  (**sino-vietnamien `仙`**, § 1).
- Par rapport à `Tiên nữ` d'Elowen (`campaign.fairy_knight.md`), `vị tiên`
  insiste sur la **dignité** plus que sur le genre : la Cour-institution cède la
  place à des personnes. L'apposition reprend le sujet pour le définir :
  « nous, c'est-à-dire les fées ».

### `cố` — s'efforcer, tâcher

- **Purement vietnamien.** `cố` = faire effort, s'appliquer à.
- Le mot est modeste : les fées **essaient**, elles ne réussissent pas. Il
  annonce l'aveu de faiblesse qui suit.

### `loài người` — les humains, l'espèce humaine

- `loài` : espèce, sorte (**purement vietnamien**). `người` : humain, personne
  (native, classificateur de l'humain).
- L'humanité est vue comme une **espèce** parmi d'autres, du point de vue de la
  fée. Voir `người` chez Bram (`campaign.ram.md`).

### `tìm đường` — chercher son chemin

- `tìm` : chercher (**purement vietnamien**). `đường` : chemin, route (native ;
  voir `nhường đường`, `campaign.fairy_knight.md`).
- `tìm đường qua` = « trouver un chemin à travers ». C'est la mission que le
  vieux sage assigne aux fées : non gouverner, mais **guider**.

### `thế giới tưởng tượng` — le monde imaginaire

- `thế giới` 世界 et `tưởng tượng` 想像 : deux emprunts **sino-vietnamiens**.
- Nom savant du monde dans lequel le joueur se bat. Le sage dit ce que les
  autres mages ne savent même pas nommer. Le `thế giới thực` du membre suivant
  lui répond.

### `thế giới thực` — le monde réel

- `thế giới` 世界 (**sino-vietnamien**, déjà au membre précédent) ; `thực` 實
  (« réel, véritable », **sino-vietnamien**) : le monde **réel**.
- Le sage oppose terme à terme `thế giới tưởng tượng` et `thế giới thực`, sous
  le même moule sino-vietnamien : l'imaginaire est un monde parmi d'autres. Le
  membre **corrige** ce qui précède — après l'intention vient la vérité du corps.

### `không mang hình dạng này` — ne pas porter cette forme

- `không` : négation (**purement vietnamien**). `mang` : porter, revêtir
  (native). `hình dạng` 形狀 (**sino-vietnamien**) : forme, apparence.
- L'aveu central : l'apparence du vieux sage est un **costume**, pas un corps, et
  il le dit sans gêne. Contrairement aux autres êtres de la campagne, qui ne
  doutent jamais de leur propre forme.

### `Ảnh hưởng` — l'influence

- **Sino-vietnamien `影響`** : `ảnh` 影 (« ombre, image ») + `hưởng` 響
  (« écho, résonance »).
- Le mot dit un pouvoir **indirect**, qui agit par reflet et par écho — le
  pouvoir propre des fées, opposé à la force brute des `pháp sư`.

### `nay` — aujourd'hui, maintenant

- **Purement vietnamien.** `nay` = à présent, de nos jours.
- Placé au cœur de la phrase, il marque le **basculement du temps** : il y a un
  avant et un après. Le déclin a une date.

### `tàn lụi` — se faner, dépérir

- `tàn` 殘 (**sino-vietnamien**) : se flétrir, être ruiné ; `lụi` : s'affaiblir,
  s'éteindre à petit feu (**purement vietnamien**).
- Le mot est **végétal** — la fleur qui se fane —, accordé au peuple des arbres.
  L'influence ne s'effondre pas : elle se **dessèche**.

### `vì` — parce que, car

- **Purement vietnamien.** `vì` = à cause de, parce que.
- Il introduit la cause du déclin : non une défaite, mais la concurrence des
  autres.

### `pháp sư` — le mage, le maître des lois

- `pháp` 法 (« loi, dharma ») + `sư` 師 (« maître ») : **sino-vietnamien**.
- C'est le mot de la campagne pour les magiciens rivaux (voir `campaign.mage`).
  Les fées ne sont pas des `pháp sư` : elles n'édictent pas les lois, elles
  éclairent. Le sage nomme ses rivaux sans mépris.

### `dùng sức mạnh của họ` — user de leur force

- `dùng` : utiliser (**purement vietnamien**). `sức` : force (native). `mạnh` :
  fort (native). `của họ` : « le leur, d'eux » (`họ` = eux).
- `sức mạnh` est la force **brute**, celle des duellistes. Les mages éclipsent
  les fées non par la ruse mais par la puissance.

### `lu mờ` — éclipser, ternir

- `lu` : ternir, faner (**purement vietnamien**). `mờ` : trouble, effacé
  (native).
- Le mot est **optique** : `mờ` décrit ce qui perd sa netteté. Être « éclipsé »,
  c'est perdre de sa lumière — l'image exacte pour un roi des lumières. La même
  métaphore lumineuse que l'intro : après les `đốm sáng`, la lumière qui `mờ`.
  Mais le discours ne s'achève pas sur le déclin : le sage enchaîne sur
  l'accueil, et à la lumière qui s'éteint succède le foyer (`như ở nhà`).

### `Bạn đến với bọn ta` — tu es venu à nous

- `đến` : venir (**purement vietnamien**) ; `với` : avec, vers (native) ;
  `đến với` = venir à, rejoindre.
- La phrase reprend les deux pôles du discours dans un même membre : `Bạn`
  (l'accueil) et `bọn ta` (§ 2). Le voyageur et le peuple fée s'y rencontrent.

### `qua đầm lầy` — à travers le marais

- `qua` : passer par, à travers (**purement vietnamien**) ; `đầm lầy` : le
  marais (voir le semeur, `campaign.sower.md` § 1).
- Le sage nomme l'épreuve traversée : c'est le chemin qui a mené l'errant
  jusqu'à lui. Écho de `tìm đường qua` au début du discours.

### `Bạn có tưởng nó có thể che giấu một nơi như thế này không?` — imaginais-tu qu'il pût cacher un tel lieu ?

- `tưởng` 想 (« croire, s'imaginer », **sino-vietnamien**) ; `che giấu` : cacher
  (**purement vietnamien**, `che` « couvrir » + `giấu` « dissimuler ») ; `nó` :
  pronom renvoyant au marais ; `nơi` : lieu (native) ; `như thế này` : « comme
  ceci » (native, avec `thế` 勢 sino-vietnamien).
- La question est **rhétorique** : le sage y répond lui-même, et elle retourne le
  marais. Ce qui n'était que l'épreuve traversée (`qua đầm lầy`, membre
  précédent) devient un **seuil** — le lieu qui cache la clairière. Le semeur
  traverse le même `đầm lầy` (`campaign.sower.md` § 1), mais lui ne s'arrête pas
  pour s'en étonner.
- `Ồ!` : interjection de surprise (**purement vietnamien**), unique exclamation
  du discours. Elle fend le registre calme de la fée et trahit son amusement :
  le vieux sage s'étonne encore, lui qui a tout vu.

### `Hẳn` — sans doute, sûrement

- **Purement vietnamien.** `hẳn` = certes, assurément ; marque une inférence.
- Le sage ne demande pas si le joueur est fatigué, il le **lit** sur lui : une
  fée voit l'état, elle n'a pas besoin qu'on le lui dise.

### `đã mệt` — être déjà fatigué

- `đã` : marqueur de l'accompli, « déjà » (**purement vietnamien**) ; `mệt` :
  fatigué (native, voir l'aubergiste, `campaign.innkeeper.md`).
- `đã` fait de la fatigue un état **acquis**, le résultat du voyage, non une
  humeur passagère. L'aubergiste disait `Trông bạn mệt lắm` ; le sage constate
  `đã mệt`.

### `Xin` — je t'en prie, s'il te plaît

- **Purement vietnamien.** `xin` = demander, solliciter ; en tête de phrase,
  formule de politesse.
- Le seul impératif **poli** du discours : après le constat vient la demande,
  non l'ordre. La Cour disait `Rút kiếm` (`campaign.fairy_knight.md`) ; le sage
  dit `Xin`.

### `cứ tự nhiên như ở nhà` — fais comme chez toi

- `cứ` : particule permissive, « vas-y, n'hésite pas » (**purement
  vietnamien**). `tự nhiên` : naturel (**sino-vietnamien `自然`**, voir
  `campaign.intro.md`). `như` : comme (native). `ở nhà` : chez soi, à la maison
  (`ở`, `nhà`, natifs).
- `tự nhiên` reste **sino-vietnamien**, mais employé dans son sens courant,
  « sans façon » : le lettré se met à la portée du voyageur.

### `nghỉ ngơi một chút` — se reposer un peu

- `nghỉ ngơi` : redoublement **purement vietnamien** de `nghỉ` (« se
  reposer »), plus doux que `nghỉ` seul. `một chút` : un peu (voir l'aubergiste,
  `campaign.innkeeper.md` § 1).
- La halte de l'aubergiste réapparaît dans la bouche d'un être immortel : le
  royaume des fées n'offre pas un lit, mais un instant de repos.

---

## 3. `outro` — le sommeil inquiet

> Bạn thiếp đi, lòng bồn chồn vì những lời của vị trưởng lão: phải chăng bạn đã hòa lẫn vào chính sức mạnh của mình, và đã trở nên điếc trước những lời mách bảo của những vị tiên.

*Tu t'endors, le cœur inquiet des paroles du vieil homme : et si tu ne faisais
déjà qu'un avec tes propres pouvoirs, et si tu étais devenu sourd aux
suggestions des fées.*

Le sage a parlé de ses rivaux plus forts que lui (`sức mạnh của họ`, § 2) :
resté seul, le voyageur retourne cette force contre lui-même et s'endort sur le
doute. La scène est celle du doute, non de la réponse.

### `thiếp đi` — s'endormir, sombrer dans le sommeil

- `thiếp` : s'assoupir, perdre conscience (**purement vietnamien**) ; `đi`
  marque l'éloignement, le passage (native, voir l'aubergiste,
  `campaign.innkeeper.md` § 1).
- Plus doux que `ngủ` : on ne se couche pas, on **glisse** dans le sommeil. Le
  corps cède avant l'esprit.

### `bồn chồn` — inquiet, agité

- Redoublement **purement vietnamien** ; `bồn` et `chồn` disent le remuement
  intérieur, l'agitation qui empêche le repos.
- Le contraste est le sujet de la scène : le corps dort (`thiếp đi`) tandis que
  le cœur veille et s'inquiète.

### `phải chăng` — serait-ce que, se peut-il que

- `phải` : devoir, falloir (**purement vietnamien**) ; `chăng` : particule
  interrogative « ou non » (**purement vietnamien**), survivance de la langue
  ancienne que le vietnamien courant réserve à l'écrit soigné.
- `phải chăng` ouvre une **question indirecte**, non une interrogation adressée
  à quelqu'un : c'est le doute du narrateur, rendu en français par le « et si »
  de la traduction. La locution est **littéraire** et suspensive ; elle met le
  sommeil en balance au lieu de trancher.
- Elle naît du discours du sage : après les constats du § 2 (le déclin, la force
  des `pháp sư`), `phải chăng` retourne l'observation en hypothèse sur le
  voyageur lui-même. Le vieux sage n'a pas dit cela ; c'est la nuit qui le
  formule.

### `hòa lẫn` — se fondre, se confondre

- `hòa` 和 (« harmoniser, mêler », **sino-vietnamien**) ; `lẫn` : se mêler,
  confondre (**purement vietnamien**).
- Le doute central : le voyageur aurait **cessé de distinguer** ses pouvoirs de
  lui-même. Écho de `sức mạnh của họ` (§ 2) — la force dont les mages éclipsent
  les fées — et de `hình dạng` (§ 2) : la forme qu'on porte et le soi qu'on est.

### `chính sức mạnh` — sa force même, sa propre puissance

- `chính` 正 (« exactement, en personne ») : **sino-vietnamien**, employé ici en
  **particule de mise en relief** — non l'adjectif « principal ». `sức mạnh` :
  la force brute, déjà expliquée au § 2 (`dùng sức mạnh của họ`).
- `chính` **désigne sans détour** et renvoie la force au sujet : ce n'est pas une
  puissance extérieure, mais `của mình`, « la sienne propre ». Le § 2 parlait de
  `sức mạnh của họ` — la force des mages rivaux ; ici la même force **change de
  propriétaire** : elle est passée au voyageur, qui s'y est `hòa lẫn`.
- L'écho ferme le mouvement lumineux du message : ce qui, au § 2, servait à
  `lu mờ` les fées est devenu ce qui rend le voyageur `điếc` (§ 3). Le doute
  n'est plus « sont-ils trop faibles ? » mais « suis-je devenu trop fort ? ».

### `điếc` — sourd

- **Purement vietnamien.** `điếc` = qui n'entend plus (l'oreille est `tai`).
- La surdité est ici **morale** : le bruit de sa propre puissance couvre la voix
  des fées. Reprend `lu mờ` (§ 2) par l'autre sens : ce n'est plus la lumière
  des fées qui faiblit, c'est l'oreille du voyageur qui se ferme.

### `trước` — devant, face à

- **Purement vietnamien** (le sino-vietnamien `tiền` 前 ne sert pas ici) :
  `trước` = avant, devant, en face de.
- Il n'est pas **temporel** dans cette phrase mais **relationnel** : `điếc
  trước` = « sourd devant », « sourd à ». Il campe les paroles des fées
  **face** au voyageur — elles sont là, devant lui, et il ne les entend pas.
  L'image répond à `mách bảo` (§ 3), le conseil soufflé à l'oreille : ce qui se
  murmure tout près n'atteint plus.
- Écho de l'ouverture : l'intro disait déjà `Choáng ngợp trước những cây cổ
  thụ` (§ 1) — le voyageur **submergé devant** les arbres. `trước` encadre le
  récit : au seuil, ce qui écrase ; à la fin, ce qu'on n'entend plus.

### `mách bảo` — le conseil soufflé à l'oreille

- `mách` : souffler, rapporter (**purement vietnamien**) ; `bảo` : dire,
  conseiller (native).
- `mách bảo` dit le conseil **à voix basse**, glissé à l'oreille — exactement
  ce qu'un sourd n'entend plus. Les `những vị tiên` du § 2 reparaissent, non
  comme des puissances, mais comme des voix.
