# Les partitions de piano : comment elles sont faites

Chaque chanson est décrite dans `outils/chansons/<nom>.py`. `outils/graver.py` en tire la page `<nom>.html` :
dix niveaux gravés par LilyPond, les paroles en six langues, les notes pour le jeu. **On ne modifie jamais un `.html` à la main.**

    pip install lilypond==2.25.12                       # une fois
    python3 outils/graver.py --verifier frere_jacques    # contrôle (mesures, syllabes, mains), sans graver
    python3 outils/graver.py frere_jacques               # grave la page

`frere_jacques.py` est le modèle : paroles en six langues et un niveau 10 écrit à la main.

Dans la page, les pages gravées sont rangées serrées (gzip, puis base64 : 113 Mo pour 64 chansons, 12 Mo ainsi). `gravures.js` les déplie
au même endroit, au caractère près, avant `partitions.js`. Contrôle : `node partitions/outils/gravures.js`.

## Les dix niveaux

| n° | nom | contenu |
|---|---|---|
| 1 | Premières notes | le début de la chanson (`debut` notes), main droite, nom des notes écrit, lent |
| 2 | Une main, avec le nom des notes | toute la chanson dans `cinq_doigts` |
| 3 | Une main | la vraie mélodie, avec les doigtés |
| 4 | Deux mains | une note tenue à gauche |
| 5 | Deux notes à gauche | quintes |
| 6 | Des accords | accords plaqués |
| 7 | Boum-tchac | basse puis accord (valse en 3/4) |
| 8 | La main gauche roule | basse d'Alberti, pédale |
| 9 | Grands arpèges | arpèges larges à gauche, mélodie doublée à droite |
| 10 | Concert | ce qu'un bon pianiste jouerait |

Sans rien écrire, les niveaux 4 à 10 sont fabriqués à partir de `melodie` et `accords`. C'est correct mais mécanique :
**les niveaux 8, 9 et 10 méritent d'être écrits à la main** (`niveaux={8: dict(...), ...}`), le 10 surtout, qui doit donner
envie : introduction, mélodie en octaves ou en accords, contre-chants, traits, changement de registre, variation, vraie fin.
Les niveaux bas doivent rester vraiment simples.

## Le format

- `melodie`, `cinq_doigts`, `md`, `mg` : un petit sous-ensemble de LilyPond, en **hauteurs absolues** (`c'` = do du milieu, `c` l'octave
  en dessous, `c,` `c,,` plus bas, `c''` plus haut). Altérations : `fis` `bes` `ees` `cis`… Durées : `4` noire, `8` croche, `2.` blanche pointée ;
  la durée se garde d'une note à la suivante. Accord : `<c e g>4`. Silence : `r4`. Liaison de prolongation : `c'2~ c'8`.
  Triolet : `\tuplet 3/2 { c'8 d' e' }`. Après une note : nuances `\p \mf \f \< \> \!`, articulations `-. ->`, liaisons `( )`.
  Aussi `\clef treble|bass` et `\ottava #1`.
- `|` sépare les mesures et **doit tomber juste** : le graveur refuse sinon, en disant où.
- `levee` : la durée de l'anacrouse, en noires (absent s'il n'y en a pas). La première « mesure » de chaque texte est alors cette levée.
- `tempo` : en noires par minute (en 6/8 aussi).
- `accords` : un par durée en noires, `C*4`, `G7*2 C*2`, `Am*3`, `F/A*2`, `N*1` (rien). Qualités : rien, `m`, `7`, `m7`, `maj7`, `dim`, `dim7`, `sus4`, `6`, `aug`.
  Ils servent aux niveaux fabriqués et à la pédale.
- `doigts` : un doigt (1 à 5, `.` pour rien) par note jouée de `melodie`.
- `cinq_doigts` : même rythme que `melodie`, note pour note, mais tout tient sous cinq doigts posés (do-sol en général) : les notes qui débordent sont repliées.
- Les doigts des niveaux 1 et 2 sont calculés tout seuls : la main posée sur le début (la note la plus basse = pouce), déplacée juste assez si une note sort.
  Pour mieux, les donner dans `doigts_cinq` (un par note, comme `doigts`).
- `debut` : combien de notes au niveau 1 ; choisir la fin d'une phrase (8 à 16 notes).
- `tonalite` : `'f \\major'`, `'a \\minor'`… si la chanson n'est pas en do.
- `paroles` : pour chaque langue `fr en it lb de zh`, **exactement une syllabe par note jouée de `melodie`** (une note liée à la précédente ne compte pas).
  Séparées par des espaces ; un tiret en fin de syllabe quand le mot continue (`Frè- re`) ; `~` pour une espace dans la même note (`vous~?`, `l'a~mi`) ;
  `_` pour une note sans syllabe (mélisme). Les `|` et les retours à la ligne sont libres, mettez-en pour vous relire. Le graveur compte et refuse en montrant chaque ligne.
- `couplets=[dict(fr=…, en=…, it=…, lb=…, de=…, zh=…), …]` : les couplets 2, 3, 4… (le premier est `paroles`), même règle : une syllabe par note de `melodie`.
  **Les niveaux 8, 9 et 10 déroulent alors la chanson entière** : introduction, tous les couplets l'un après l'autre (numérotés), puis la fin écrite à la main.
  Au niveau 10, les couplets du milieu de rang pair prennent la musique du niveau 9, pour varier. Les niveaux 1 à 7 gardent le premier couplet.
  Mettre tous les couplets que l'on chante couramment (six en tout au plus ; au-delà, choisir ceux qui racontent l'histoire jusqu'au bout), dans les six langues.
  « Une note passe par-dessus le début ou la fin du chant » : couper cette note en deux, liées par `~`, à l'endroit où le chant commence ou finit.
- `niveaux={k: dict(md=..., mg=..., tempo=..., intro=..., pedale=True, doigts=..., libre=True, noms=True)}` remplace le niveau k.
  `md` et `mg` doivent avoir la même durée. `intro` = durée, en noires (mesures entières), ajoutée avant le chant : les paroles sont décalées d'autant.
  `mg` peut aussi être le nom d'un accompagnement fabriqué : `tenue quinte accords boum roule arpege torrent`.
  `libre=True` si le chant est volontairement déplacé ou varié (sinon le graveur signale les notes du chant qu'il ne retrouve pas).
  Les paroles se placent toujours aux temps de `melodie` (plus `intro`) : la structure de la chanson doit donc rester la même, les ajouts vont dans l'intro ou après la fin.

## Les paroles

Une vraie version chantée quand elle existe dans la langue (« Bruder Jakob », « Are you sleeping », « Fra Martino », « 两只老虎 »…) ;
sinon une traduction chantable, fidèle au sens, qui tombe sur les notes. En chinois : un caractère par note, la ponctuation collée au caractère.
Luxembourgeois : orthographe officielle (Eifeler Regel comprise). Domaine public seulement : pas de paroles sous droits.
Si la chanson d'origine a plus de syllabes que de notes dans une langue, on adapte les mots, jamais la mélodie.

## Avant de publier une chanson

1. `--verifier` sans faute, et lire chaque remarque (« joué par les deux mains à la fois », « accord trop large »…) : corriger ou savoir pourquoi.
2. Graver, ouvrir la page dans un navigateur (Chromium et Playwright sont installés), regarder **chaque niveau** et **chaque langue** :
   rien ne se chevauche, les syllabes sont sous les bonnes notes, le niveau 10 est lisible. « Écouter » doit sonner juste : relire les accords à l'oreille de la théorie.
3. Vérifier la mélodie et les paroles d'origine contre ce que l'on sait de la chanson : la source a été extraite automatiquement de l'ancienne page et peut contenir des erreurs.

## « Premières notes » à l'écran

La gravure du niveau 1 est une longue ligne. `disposer()` (`niveaux.js`) la recoupe aux barres de mesure, en autant de lignes qu'il faut pour que les notes soient les plus grosses
possible sur l'écran du moment, et pose le piano dessous. Rien à changer dans la gravure ni dans le `.html`. Après une nouvelle chanson : `node partitions/outils/premieres.js nom_de_la_chanson`.
