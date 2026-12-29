# Outils de « Mission fusée »

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb`, `../textures/*.jpg`
et `../lib/`, et l'essai automatique qui joue toutes les missions.

## Les modèles (Blender en Python)

    pip install bpy numpy pillow
    python3 outils/modeles.py                 # tout -> modeles/*.glb
    python3 outils/modeles.py fusee station   # seulement ceux-là

- `atelier.py` : la petite bibliothèque de modelage (formes tournées, boîtes, tubes, boules, couleurs par sommet,
  export GLB). Le **nom de la matière** d'un maillage choisit son rendu dans le jeu (`../matieres.js` : `peint`,
  `metal`, `or`, `verre`, `panneau`, `lum`…).
- `modeles.py` : la fusée (`etage1`, `appoint_g/d`, `etage2`, `vaisseau`, `coiffe_g/d`, toutes posées sur la base
  de la fusée), le pas de tir (`decor`), la station et ses ailes solaires, son intérieur, les objets qui flottent,
  l'astronaute (membres articulés, vêtements en couches `combi`, `botte`, `gant`, `sac`, `casque`) et le module
  lunaire. Tous sont des modèles originaux : aucune agence, aucun logo, aucun engin réel copié.
- Axes : dans Blender z vers le haut ; dans le jeu Y vers le haut. 1 unité ≈ 1 mètre pour les décors proches
  (la fusée est volontairement trapue, comme un jouet).

## Les textures

    python3 outils/textures.py     # textures/terre.jpg, terre-mat.jpg, nuages.jpg, lune.jpg

Dessinées par le script (continents tracés à la main, mers lunaires à leur vraie place, cratères au hasard) :
aucune image prise ailleurs.

## Voir un modèle

`outils/voir.html?m=fusee&vue=3q` (vues : 3q, face, cote, haut, arr, dedans ; `zoom=`, `cache=nom`, `seul=nom`).

## three.js

`../jeu-3d-chateau/lib/three-gltf.min.js` (un seul fichier pour tous les jeux 3D) est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul
module, fait ainsi :

    npm install three esbuild
    echo "export * from 'three'; export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';" > entree.js
    npx esbuild entree.js --bundle --format=esm --minify --outfile=three-gltf.min.js

## Essais

Le jeu accepte `?age=4&m=5` (aller droit à une mission), `?tout` (tout ouvrir), `?sansgl=1` (voir le message sans
WebGL), `?q=0|1|2` (fixer la qualité : 0 la plus belle) et `?vite=3` (récits et pauses trois fois plus rapides ;
la physique des pilotages ne change pas). `window.__jeu` donne l'état, les images par seconde et, pour chaque
cible de l'étape, un point de l'écran où le doigt l'atteint.

    python3 -m http.server 8765                              # à la racine du site
    node jeu-3d-fusee/outils/essai.js 4 1180 820 captures/   # âge, largeur, hauteur, dossier des captures
    node jeu-3d-fusee/outils/essai.js 7 390 844 captures/ 2.5 1   # téléphone debout, au doigt

Tous les scripts lisent `FUSEE_URL` (par défaut `http://localhost:8765/jeu-3d-fusee/`) si le serveur est ailleurs.

`essai.js` (Playwright) part de l'accueil, choisit l'âge, joue les huit missions jusqu'au bout — en touchant
les vrais boutons et la vraie scène — et fait exprès une erreur à chaque sorte d'étape pour vérifier que l'aide
s'affiche. Sans le dernier `1`, il clique à la souris et pilote au clavier. Avec lui, **tout se fait au doigt** :
de vrais `touchstart`/`touchmove`/`touchend` (protocole du navigateur), les boutons de l'amarrage et de
l'alunissage tenus enfoncés, parfois deux à la fois, les curseurs et la capsule glissés. `FUSEE_MISSIONS=5,8` ne
joue que ces missions. Il échoue s'il voit une erreur ou un avertissement dans la console, une requête ratée ou
externe (hors polices), un bouton qui dépasse de l'écran ou caché par un autre, une cible de moins de 44 px, un
texte coupé, deux panneaux qui se recouvrent, une consigne qui passe sous la barre du haut, un bouton tenu que
le jeu ne voit pas, une progression non gardée ou un paquet de cartes donné deux fois.

    node jeu-3d-fusee/outils/essai-doigts.js 844 390        # largeur, hauteur

`essai-doigts.js` malmène les doigts et la sauvegarde : appui très long, doigt qui glisse hors du bouton, toucher
annulé par le système, deux boutons à la fois, deux doigts sur le même bouton, onglet caché pendant l'appui,
pincement à deux doigts et paume posée sur la scène (rien ne doit être validé, la page ne doit pas zoomer), sept
sauvegardes abîmées, rechargement en pleine mission, navigateur sans voix et sans son.

    node jeu-3d-fusee/outils/essai-divers.js captures/

`essai-divers.js` vérifie le reste : le message sans WebGL, le jeu sans `../cartes/paquet.js`, le paquet donné une
seule fois par mission, la voix (lue d'office à 4 ans, sur demande à 7 ans), le bouton du son, la pause quand
l'onglet est caché, la qualité qui s'allège toute seule, les mouvements réduits, et l'accueil et le plan à sept
tailles d'écran.

    node jeu-3d-fusee/outils/mesure.js captures/ 1180 820        # largeur, hauteur (2 points par pixel)
    node jeu-3d-fusee/outils/vue.js vue.jpg 7 8 844 390 1500 descente

`mesure.js` relève, au début de chaque mission, les appels de dessin, les triangles, les textures et la taille de
l'image calculée (`renderer.info`), puis le délai entre le doigt posé sur « Freiner » et la réaction du jeu avec
le processeur ralenti quatre fois. `vue.js` fait une seule capture d'un début de mission, pour juger un cadrage.

### Mesures (décembre 2026, tablette 1180 × 820 à 2 points par pixel, qualité la plus belle)

| | Avant | Après |
|---|---|---|
| Image calculée (écran 2360 × 1640) | 2065 × 1435 = 2,96 millions de points | 1858 × 1291 = 2,40 millions (−19 %) |
| Alunissage, 4 ans / 7 ans | 19 / 27 appels, 107 788 / 108 444 triangles | 19 / 28 appels, 75 756 / 76 620 triangles (−30 %) |
| Station, 4 ans (« Tout flotte ! ») | 37 appels, 45 140 triangles, ombres portées | 31 appels, 43 126 triangles, sans passe d'ombres |
| Amarrage, 7 ans | 42 appels, 59 260 triangles | 41 appels, 58 460 triangles |
| Les autres missions | 9 à 73 appels, 13 690 à 66 000 triangles | inchangées |
| Derrière le plan / l'écran de fin | une image à chaque tour | une sur deux / une sur trois |
| Doigt → réaction, processeur ÷ 4 (médiane / pire) | 686 / 1 157 ms | 521 / 857 ms |

Les comptes (appels, triangles, points) sont exacts. Les durées viennent d'un rendu logiciel sur une machine
partagée : elles ne valent que l'une par rapport à l'autre, et ne disent rien d'une vraie tablette. Textures :
3 à 13 par scène, la plus grande fait 1536 × 768 (inchangé).

`avant-apres/` garde quelques captures d'avant et d'après ces retouches.

## Les faits, relus un par un

Ce que le jeu affirme, et la valeur de référence.

| Dans le jeu | Référence |
|---|---|
| On lâche les étages et les fusées d'appoint vides pour s'alléger ; plus légère, la fusée accélère mieux | principe des fusées à étages |
| La coiffe protège pendant la traversée de l'air ; on la largue vers 110 km | larguée en général entre 100 et 120 km, quand l'air ne chauffe plus |
| Pour décoller, la poussée doit dépasser le poids | à poussée égale au poids, la fusée ne monte pas |
| En orbite basse : 28 000 km/h à 400 km | 7,67 km/s = 27 600 km/h à 400 km |
| Un tour de Terre en 1 h 30 ; 16 levers de Soleil par jour | 92 min ; 15,5 tours par jour |
| À 400 km, la Terre attire presque aussi fort qu'au sol ; on flotte parce que tout tombe ensemble autour de la Terre, pas parce qu'il n'y aurait plus de gravité | 8,7 m/s² contre 9,8 au sol (89 %) |
| À 10 000 ou 20 000 km/h, la capsule retombe | le jeu intègre la vraie loi (µ = 398 600 km³/s², rayon 6 371 km) : 5,6 km/s à 400 km ne suffit pas |
| Pas de son dans le vide ; on se parle par radio | le son a besoin d'un milieu (air, eau, parois…) ; les ondes radio traversent le vide |
| Brûlant au soleil, glacial à l'ombre | environ +120 °C et −150 °C en orbite |
| Le sac à dos emporte l'air : plusieurs heures dehors | sorties de 6 à 8 heures |
| Visière dorée contre l'éblouissement | visière couverte d'une très fine couche d'or |
| Repas en sachet (réchauffés ou réhydratés), pas de miettes, boisson en gourde souple avec paille | pratique courante à bord des stations |
| On dort dans un sac de couchage attaché au mur, dans une petite cabine | idem |
| La station fabrique son électricité avec ses panneaux solaires, face au Soleil | idem |
| La Lune est à 384 000 km : 30 Terres alignées | 384 400 km en moyenne ; diamètre de la Terre 12 742 km → 30,2 |
| La Lune dessinée « à la bonne taille » | diamètre 3 474 km = 0,273 Terre (valeur utilisée) |
| La station vole presque mille fois plus près que la Lune | 384 400 / 400 = 961 |
| En voiture sur l'autoroute sans s'arrêter : 4 mois | à 130 km/h : 2 957 h = 123 jours |
| Environ trois jours de voyage vers la Lune | missions Apollo (1968-1972) : environ 3 jours ; un trajet moins direct peut durer plus longtemps |
| Moteur éteint, la capsule continue : pas d'air pour la freiner ; la Terre la retient, puis la Lune l'attire | inertie et gravité |
| Sur la Lune, la gravité est six fois plus faible | 1,62 m/s² contre 9,81 (16,5 %) ; valeur utilisée pour la descente et les sauts |
| Saut de 30 cm sur Terre → 1 m 80 sur la Lune | à élan égal, la hauteur est inversement proportionnelle à la gravité |
| 120 kg sur la balance sur Terre → 20 kg sur la Lune | la masse ne change pas, le poids est divisé par six |
| Les empreintes peuvent rester des millions d'années | ni air, ni vent, ni pluie : seules les micrométéorites les effacent, très lentement |
| 4 ans : la Terre est bleue, la Lune grise et pleine de trous tourne autour de la Terre, le Soleil est une étoile, bien plus proche que les autres ; on ne le regarde jamais en face | — |

Simplifications voulues (elles ne sont pas présentées comme des faits) : la fusée est imaginaire (300 t, poussées
de 150 à 410 t, vitesses et altitudes de séparation simplement plausibles) ; l'amarrage tolère 0,8 m/s et
l'alunissage 2 m/s, plus que dans la réalité, et un peu plus encore à partir du quatrième essai manqué (jusqu'à
1,4 m/s et 3,4 m/s : personne ne reste bloqué) ; le module lunaire du fichier
`lunaire.glb` est agrandi 1,9 fois dans le jeu (`GROS` dans `missions.js`) : il se voit de haut et fait à peu
près quatre fois la taille de l'astronaute, comme un vrai module d'environ 7 m ; les distances des scènes d'orbite sont resserrées pour l'image ;
seule la scène « Cap sur la Lune » est à l'échelle (tailles et distance).

## La série difficile (gravité et orbites)

`orbites.js` contient les calculs et les questions (sans 3D), `missions9.js` les six missions. Elle s'ouvre par la seconde porte quand le niveau
du joueur (`../joueurs/joueurs.js`) le permet, ou quand les huit missions de la série 7 sont faites ; « Plus facile » et « Plus difficile » sont sur le plan.

    node verifier.js                                   # sans navigateur : recalcule les réponses et les réglages
    node outils/essai.js 9 1024 768 captures/ 2.5 1    # les six missions au doigt
    node outils-jeux/ages.js jeu-3d-fusee              # depuis la racine : la série ouverte à chaque âge

Vols calculés avec la vraie loi (µ = 398 600 km³/s², rayon 6 371 km) : 7,67 km/s à 400 km, libération 10,85 km/s, satellite fixe à 35 800 km,
transfert de 400 à 10 000 km : + 1,45 puis + 1,16 km/s. Le voyage de 3 jours vers la Lune ne tient compte que de l'attraction de la Terre ; la Lune
avance de 360 ÷ 27,3 ≈ 13,2° par jour. Simplifications : engins, antenne, Lune et (mission 6) Terre dessinés bien plus gros ; la station vole
réellement vers 400 km, ici à 2 000 km pour qu'on la voie ; orbites toutes dans le même plan ; à l'arrivée, la capsule tourne autour de la Lune sans calcul.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` (le pas de tir et la fusée) est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-fusee
    node outils-jeux/partager-glb.js --verifier      # tous.js le lance aussi

## La cabine d’Apollo 11 (`../cabine.html`)

Un vrai lieu, dans sa propre page : le scan CC0 du Smithsonian, allégé et éclairé. Sources : `outils-jeux/sources.md`, « La cabine d’Apollo 11 ».

    MESHOPT=…/node_modules/meshoptimizer python3 outils/cabine/cabine.py DOSSIER_DES_SCANS   # le modèle (1,2 Mo) et ses cinq textures (2 Mo) ; les scans se téléchargent seuls et restent hors du dépôt
    node outils/cabine/images.js                                       # les images de secours, sans WebGL ; à refaire après une vue ou une texture changée
    node verifier-cabine.js                                            # les faits, les dates, l’ordinateur, le poids
    node outils/cabine/jouer.js --taille=390x844 --partie=siege        # un robot aux vrais touchers (petits, siege, calendrier, ordinateur) ; --sansgl, --voir=DOSSIER

- `cabine.py` a besoin de numpy, scipy, pillow, DracoPy et d’un compilateur C (`lumiere.c` : la lampe et l’ombre, par sommet, avec et sans le siège du milieu). Le siège du milieu est détaché du scan. Le tableau de bord est refait depuis le scan fin.
- Le modèle est dans `modeles/cabine/` : `partager-glb.js` efface tout `.glb.gz` qu’il ne connait pas dans `modeles/`.
- `cabine-vues.js` dit d’où l’on regarde chaque chose ; la 3D, les images de secours et les gestes s’en servent tous.
- L’image n’est redessinée que si quelque chose bouge. `?essai` ouvre `window.__lieu` ; `?net=.4` fixe la finesse (robots) ; `?sansgl` montre les images.

Reste à faire, rien ne bloque : relire en entier les pages de la NASA, du MIT et du Smithsonian, vues seulement en extraits ; regarder la fluidité sur un vrai téléphone (mesurée ici en rendu logiciel seulement).
