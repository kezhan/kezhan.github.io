# Outils du « Voyage dans le corps »

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/` et la visionneuse d'atelier.

## Les modèles (Blender en Python)

    pip install bpy numpy
    python3 outils/modeles.py            # corps.glb, bras.glb, objets.glb et reperes.js
    python3 outils/modeles.py corps      # un seul fichier (corps | bras | objets)

- `corpslib.py` : la bibliothèque. Les formes sont calculées avec numpy (tubes le long d'une courbe, ellipsoïdes
  déformés, solides de révolution) ; Blender les soude (remaillage en voxels), les lisse, les allège, calcule les
  normales et écrit le GLB. Pas de texture : tout est en couleurs par sommet.
- `modeles.py` : les mesures. 1 unité = 1 mètre, l'enfant mesure 1,24 m.
  - `corps.glb` : `peau`, `cheveux`, `oeil_g/d`, `bouche`, `langue`, les organes (`cerveau`, `coeur`, `poumon_g/d`,
    `trachee`, `foie`, `oesophage`, `estomac`, `grele`, `gros`), le squelette (`os_crane`, `os_colonne`, `os_cotes`,
    `os_bassin`, `os_bras_g/d`, `os_femur_g/d`, `os_jambe_g/d`), `arteres` et `veines`.
  - `bras.glb` : `humerus`, `avantbras`, `peau_haut`, `peau_bas`, et deux muscles (`biceps`, `triceps`) modelés comme des
    fuseaux de longueur 1 : le jeu les tend entre leurs deux attaches, ils gonflent quand ils raccourcissent.
  - `objets.glb` : le sous-marin (`sm_*`), `globule_rouge`, `globule_blanc`, `microbe_rond`, `microbe_baton`,
    `bouchee`, `pomme`.
  - `reperes.js` : où sont les choses (centres des organes, points du visage, attaches des muscles) et les chemins que
    suivent la bouchée (`digestion`), l'air (`air`) et le sous-marin (`sang_poumons`, `sang_corps`, `sang_retour`).
- Axes : dans Blender z vers le haut, le personnage regarde vers -y, sa gauche est en +x ; dans le jeu Y vers le haut,
  il regarde vers +Z (le cœur est donc un peu à droite de l'écran, comme sur une planche d'anatomie).

## Voir un modèle

`outils/voir.html?m=corps&vue=face&sans=os_,arteres,veines&zoom=1.8` — `m` : corps, bras, objets ; `vue` : face, cote,
dos, 3q, haut ; `seul=` / `sans=` : débuts de noms séparés par des virgules ; `verre=` : ce qui est dessiné translucide.

## three.js

`../jeu-3d-chateau/lib/three-gltf.min.js` (un seul fichier pour tous les jeux 3D) est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module,
fait par esbuild (la commande est dans le LISEZMOI de `jeu-3d-dinos`). Licence MIT dans `lib/LICENSE-three.txt`.

L'export range les couleurs et les normales sur 4 octets (`allege` dans `corpslib.py`), ce que le GLTFLoader sait lire.

## Essais automatiques (Playwright)

    node outils/jouer.js 7 390 844        # joue toutes les missions d'un âge, à une taille, avec une erreur exprès par étape
    CALME=1 SANS_PAQUET=1 CAPTURES=/tmp/vues DEBUT=2 FIN=4 node outils/jouer.js 4
    node outils/epreuves.js doigts        # sauvegarde | doigts | tunnel | ecran | divers (sans argument : tout)
    node outils/mesurer.js                # appels de dessin, triangles, temps par image et délai du doigt, processeur ralenti 4 fois
    node outils/captures.js apres         # images de outils/avant-apres/

`jouer.js` vérifie aussi que chaque cible répond sur au moins 44 px et chaque bouton aussi. `RACINE=dossier` essaie une autre version.

## La série difficile (mesures, enchaînements de causes)

`donnees9.js` : ses six missions et ses calculs. Elle s'ouvre par la seconde porte quand le niveau du joueur (`../joueurs/joueurs.js`) le permet, ou quand la
série 7 est finie ; « Plus facile » et « Plus difficile » sont sur la carte. Étapes ajoutées dans `jeu.js` : `compte` (pouls sur 15 s), `regle` (curseur), `ordre`
(cartes à enchaîner), `reaction` (vrai chronomètre ; la moyenne est demandée ensuite).

    node verifier.js                          # sans navigateur : recalcule les réponses, relit les aides
    node outils/jouer.js 9 390 844            # les six missions au doigt, une erreur exprès par étape
    node outils-jeux/ages.js jeu-3d-corps     # depuis la racine : la série ouverte à chaque âge

| Dit dans le jeu | Vérification, simplification |
|---|---|
| Cœur d'un enfant au repos : 60 à 100 battements par minute | Fourchette courante à l'âge scolaire ; les plus jeunes sont un peu au-dessus. |
| 12 L de sang par minute à l'effort, 80 mL par battement | Ordres de grandeur d'un grand enfant qui court ; 12 000 ÷ 80 = 150. |
| Le gaz carbonique prévient le cerveau | Vrai et important ; les muscles en mouvement et l'anticipation accélèrent aussi le cœur. |
| 8 L d'air par minute, un demi-litre par respiration | Adulte au repos. Air inspiré : 21 % d'oxygène ; rejeté : environ 16 %. |
| 10 s, 3 h, 5 h, plus d'un jour | Moyennes : le trajet varie beaucoup selon les repas et les personnes. Grêle 6 m, gros intestin 1,5 m (adulte). |
| Biceps à 5 cm du coude, main à 30 cm | 2 × 30 = 12 × 5. Le poids de l'avant-bras est oublié, et la phrase le dit. |
| Réagir à ce qu'on voit : un quart de seconde ; nerfs à 50 m/s | Ordres de grandeur ; l'écran et le tactile ajoutent quelques centièmes. |
| Une bactérie se divise toutes les 20 minutes | Cas rapide, dans de bonnes conditions (*E. coli*). |
| Un antibiotique ne fait rien à un virus | Exact. |

## Paramètres d'essai dans l'adresse

| Paramètre | Effet |
|---|---|
| `?age=4`, `?age=7` ou `?age=9` | saute l'accueil, ouvre la carte du voyage |
| `?age=7&m=3` | va droit à la mission 3 de cet âge |
| `?tout` | ouvre toutes les missions sur la carte |
| `?sansgl=1` | montre le message « pas de WebGL » |
| `?calme` | comme `prefers-reduced-motion` : pas de balancement, tunnel deux fois plus lent, le rendu s'arrête dès que plus rien ne bouge |
| `?q=0` … `?q=3` | fixe la finesse du rendu (0 = la plus fine) au lieu de la laisser s'adapter |

`window.__jeu` sert aux essais automatiques : `etat` (écran, mission, étape, type d'étape, cibles attendues),
`ips`, `qualite`, `tourne` (la boucle de rendu tourne-t-elle ?), `vite` (accélère le temps du jeu), `mesure()` (appels de dessin et triangles de l'image),
`ou(id)` (où toucher pour atteindre une cible), `tunnel()` et `versEcran(x, y)` (pour piloter dans le vaisseau).

La progression est gardée dans `localStorage['voyage-corps']` (`{"4": ["coeur", …], "7": […]}`). Un paquet de cartes
est donné une seule fois par mission : `Paquet.donner(age, 'corps3d-<âge>-<mission>')`.

## Les faits enseignés

Chaque mission se termine par une phrase « À retenir ». Toutes les phrases du jeu sont dans `donnees.js`.

### 4 ans

| Mission | À retenir | Vérification |
|---|---|---|
| Le cœur | Ton cœur bat tout le temps, même quand tu dors. | Le cœur bat sans interruption, plus lentement pendant le sommeil. |
| Les poumons | Quand tu respires, tes poumons se remplissent d'air. | À l'inspiration, l'air entre dans les poumons, qui se gonflent. |
| La pomme | Ce que tu manges descend dans ton estomac, puis dans ton intestin. | Bouche, œsophage, estomac, intestin : l'ordre du tube digestif. |
| Le cerveau | Ton cerveau est dans ta tête. Il te sert à penser. | Le cerveau est dans la boîte crânienne ; c'est l'organe de la pensée. |
| Les os | Tes os sont durs. Ils te tiennent debout. | Le squelette est la charpente du corps. |
| Le sang | Ton cœur pousse le sang partout dans ton corps. | Le cœur est la pompe de la circulation. |
| Les muscles | Tes muscles tirent sur tes os pour te faire bouger. | Un muscle se contracte et tire sur l'os où il est attaché. |
| Le grand tour | Cœur, poumons, estomac, cerveau, os : tu connais ton corps ! | Révision. |

### 7 ans

| Mission | À retenir | Vérification |
|---|---|---|
| Le cœur, une pompe | Le cœur est un muscle creux, gros comme ton poing. Il pompe le sang sans jamais s'arrêter. | Le cœur est un muscle (le myocarde) creux, de la taille du poing de la personne environ. |
| Le voyage du sang | Les artères emportent le sang du cœur vers tout le corps. Les veines le ramènent au cœur. | Définition des artères et des veines. Le trajet joué : cœur → poumons → cœur → corps → cœur. |
| La respiration | Dans les poumons, le sang prend l'oxygène de l'air et rejette le gaz carbonique. | Échanges gazeux dans les alvéoles : O₂ vers le sang, CO₂ vers l'air. Chemin joué : nez, trachée, poumons. |
| La digestion | Bouche, œsophage, estomac, intestin grêle, gros intestin : dans l'intestin grêle, les nutriments passent dans le sang. | L'absorption des nutriments se fait surtout dans l'intestin grêle ; le gros intestin reprend surtout l'eau. |
| Le squelette | Le squelette tient le corps et protège les organes. Un adulte a 206 os ; le plus long est le fémur. | 206 os chez l'adulte ; le fémur est l'os le plus long ; le crâne protège le cerveau, les côtes le cœur et les poumons. |
| Les muscles | Un muscle ne sait que tirer. Pour plier le bras, le biceps tire ; pour le tendre, c'est le triceps. | Muscles antagonistes : le biceps fléchit le coude, le triceps l'étend. |
| Les cinq sens | La vue, l'ouïe, l'odorat, le goût et le toucher : les nerfs portent leurs messages au cerveau, qui les comprend. | Œil, oreille, nez, langue, peau ; les nerfs conduisent les messages au cerveau. |
| Les défenses | Les globules blancs défendent ton corps contre les microbes. Les globules rouges, eux, transportent l'oxygène. | Globules blancs : défense (certains avalent les microbes) ; globules rouges : transport de l'oxygène. |
| Le grand voyage | Le sang, l'air, les aliments, les os, les muscles, les sens et les défenses : dans ton corps, tout travaille ensemble. | Révision. |

### Dits en chemin (questions et aides)

| Phrase | Vérification |
|---|---|
| Le cœur est dans la poitrine, entre les deux poumons, un peu tourné vers ton côté gauche. | Position du cœur dans le médiastin, la pointe vers la gauche. |
| Le bleu, c'est seulement pour le dessin. En vrai, le sang des veines est rouge sombre. | Le sang humain est toujours rouge : vif quand il est riche en oxygène, sombre sinon. |
| La trachée est le tuyau de l'air ; les aliments passent derrière, par l'œsophage. | L'œsophage est situé derrière la trachée. |
| L'estomac brasse les aliments et les réduit en bouillie. | Brassage et sucs gastriques ; la bouillie s'appelle le chyme. |
| Le gros intestin reprend l'eau de ce qui reste. | Réabsorption de l'eau dans le côlon. |
| Le foie aide à digérer et nettoie le sang. | Il fabrique la bile et filtre le sang. |
| Rien que dans une main, il y a 27 os. | 8 os du carpe, 5 métacarpiens, 14 phalanges. |
| La colonne vertébrale, faite de vertèbres, tient le dos droit. | Exact. |
| Un muscle ne sait que se raccourcir : il tire. Les muscles vont souvent par deux. | Contraction musculaire ; paires de muscles antagonistes. |
| Le gaz carbonique : le sang s'en débarrasse dans les poumons. | Exact. |
| Les globules rouges portent l'oxygène des poumons à tout le corps. | Exact (grâce à l'hémoglobine). |

Les couleurs sont celles des planches d'anatomie (artères en rouge, veines en bleu, organes roses et orangés) ; les
formes sont simplifiées et adoucies, les proportions des organes sont respectées dans leurs grandes lignes. Le visage
des cellules et des microbes est bien sûr inventé.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-corps
    node outils-jeux/partager-glb.js --verifier
