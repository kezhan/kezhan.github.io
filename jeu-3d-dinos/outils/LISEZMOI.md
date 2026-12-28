# Outils du musée des dinosaures

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb` et `../lib/`.

## Les modèles (Blender en Python)

    pip install bpy numpy
    python3 outils/dinos.py            # les six animaux -> modeles/*.glb
    python3 outils/dinos.py trex       # un seul
    python3 outils/decor.py            # socle, sol, enfant, bus, maison -> modeles/decor.glb
    python3 outils/alleger.py          # TOUJOURS ensuite : nombres courts (positions 16 bits, normales et couleurs 8 bits), -40 % d'octets

(Marche aussi avec `blender --background --python outils/dinos.py`. Vérifié avec le module bpy de Blender 5.3.)
`alleger.py` n'a besoin que de numpy ; le jeu remet les positions en mètres au chargement (`deplie` dans jeu.js,
même chose dans voir.html).

Budget des modèles seuls (sans la forêt, voir plus bas) : pas plus de 45 000 triangles par image en moyenne et 40 appels de dessin (l'ombre du soleil n'est
recalculée qu'une image sur deux, voir `image` dans jeu.js ; une image avec ombre peut monter à 53 000 triangles quand
trois animaux sont à l'écran), 2,8 Mo de modèles, 5 Mo pour tout le dossier. Un animal vivant fait 3 400 à 5 900
triangles, un squelette environ 7 000.

- `dinolib.py` : la bibliothèque. Un animal est décrit par des « stations » le long de la colonne (position, largeur,
  hauteur) ; elle en tire la chair (un seul maillage, squelette d'animation, animations `marche` et `repos`) et les os
  (des pièces séparées nommées `os_*`, que le jeu regroupe en gros morceaux selon l'âge). La peau a trois couches :
  - les volumes : `bosses` dans la fiche de l'animal (épaules, cuisses, joues… des renflements posés sur le corps) ;
  - les couleurs par sommet : ventre clair, dos sombre, bec, et l'ombre des creux (`ombre_creux` lance des rayons
    autour de chaque sommet et assombrit ceux qui sont enfermés : aisselles, dessous de la queue, entre les plaques) ;
  - une image de 512 x 256 points par animal (`Toile`, fonction `motif_…` de chaque fiche dans dinos.py) : rayures,
    taches, écailles, anneaux des pattes. Elle multiplie les couleurs des sommets ; elle est rangée dans le .glb (JPEG).
  Les yeux ont un iris, une pupille, un reflet et une paupière : l'os `paupiere.G/.D` grossit pour fermer l'œil
  (`cligne` dans jeu.js).
- `dinos.py` : les mesures de chaque animal (longueurs vraies : 1 unité = 1 mètre), ses bosses, ses couleurs, son motif.
- `decor.py` : le socle, le relief du sol et les repères de taille. L'ancienne rotonde, les plantes, l'eau, le lointain et les ombres
  peintes en ont été retirés (GR12) : de 671 à 85 Ko, 327 Ko à télécharger devenus 37. Les objets gardés n'ont pas bougé d'un point.
  Une allée reste libre au milieu (|y| < 3,4) : c'est là que se tiennent les animaux, le bus et la maison.
- Axes : dans Blender x vers l'avant, z vers le haut ; dans le jeu +X vers l'avant, Y vers le haut (y de Blender = -Z
  du jeu : le lac, à y = +62, est au fond de l'image).

## La rotonde (`../musee.js`) et le bac de fouille (`../bac.js`)

Tout est fait en code, sans fichier à télécharger. `musee.js` : la salle (`salle`, que le jeu agrandit quand la caméra recule) et, à leur vraie
taille, les vitrines, le cordon et les visiteurs (`objets`, seulement à l'entrée, derrière le plan et pendant la visite). Le reflet du sol est
calculé dans la matière, sans redessiner la salle ; les huit visiteurs sont un seul maillage. Au niveau le plus léger : ni reflets, ni poussière, ni rais de lumière.
La visite (bouton « Visiter la rotonde », ou une vitrine touchée à l'entrée) n'est pas une mission : rien n'est noté.
`bac.js` : un vrai volume de sable. Le pinceau baisse la surface, la couleur dépend de la profondeur (quatre couches). Ce qui compte pour
réussir n'a pas changé : 80 % des cases au-dessus du fossile.

Plumes et écailles : le tyrannosaure garde ses écailles (des empreintes en montrent), et sa fiche dit que la question des plumes est discutée ;
le sinosauroptéryx, petit théropode, est couvert de plumes dans sa vitrine. Sources : `outils-jeux/sources.md`, « Les vitrines de la rotonde ».

    node jeu-3d-dinos/outils/visite.js               # la visite et la fouille au doigt, aux quatre tailles (--taille=390x844, --calme, --images=dossier)

## Le paysage vivant (`../foret.js`)

Du paysage de `decor.py`, le jeu ne garde que le sol. Le ciel, l'eau, les plantes, la brume, les rais de lumière, l'averse et le désert de la fouille
viennent de `../foret.js`, avec `../../joueurs/nature3d.js` ; ce qui pousse dépend de l'époque de l'animal. Les pieds se posent grâce à
`../../joueurs/pas3d.js`, et les bruits du dehors viennent de `../../joueurs/sons-nature.js`.
Budget à 1024x768 : 150 000 triangles et 50 appels de dessin par image au niveau 0 (49 mesurés dans la forêt depuis GR1, donc plus que les 45 visés), 60 000 et 30 au dernier (matières simples, sans ombres). Le niveau se choisit tout seul.

    node outils-jeux/paysage3d.js jeu-3d-dinos --q=0       # triangles, appels de dessin, images par seconde
    node outils-jeux/pieds3d.js jeu-3d-dinos               # les pieds glissent-ils ?

## Voir un modèle

`outils/voir.html?m=trex&vue=cote&quoi=tout&anim=marche&t=.3` (vues : cote, face, haut, 3q, arr ; quoi : chair, os, tout).

## three.js

`lib/three-gltf.min.js` est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module, avec tous les noms :
c'est le même fichier que `jeu-3d-safari/lib/three-gltf.min.js` (807 Ko). La version réduite d'avant n'avait ni les plantes répétées ni les matières de l'eau et du ciel.

## Essais

    python3 -m http.server 8802                      # à la racine du site
    node jeu-3d-dinos/verifier.js                    # sans navigateur : textes, réponses, calculs de la série difficile
    node jeu-3d-dinos/outils/jouer.js                # les deux premières séries au doigt
    node jeu-3d-dinos/outils/jouer9.js 390 844       # la série difficile au doigt (son propre serveur)
    node outils-jeux/ages.js jeu-3d-dinos            # la série ouverte à chaque âge
    node jeu-3d-dinos/outils/jouer.mjs               # rejoue tout et affiche OK / ÉCHEC (voir l'en-tête du fichier)

Le jeu accepte `?age=4&m=5` (aller droit à une mission), `?tout` (tout ouvrir), `?sansgl=1` (voir le message sans
WebGL), `?q=0` à `?q=5` (qualité fixe : 0 = la meilleure ; sans ce paramètre elle s'adapte toute seule à l'appareil) et
`?vite` (sans temps de lecture). `window.__jeu` donne l'état, le nombre d'images par seconde (`ips`), le rendu, la
qualité en cours et la place des pièces à l'écran.

## La série difficile (`../donnees9.js`)

La seconde porte l'ouvre quand le niveau du joueur (`../joueurs/joueurs.js`) le permet, ou quand la série 7 est finie ; « Plus facile » et « Plus difficile »
sont sur le plan du musée. Le ruban et la toise sont de vrais objets de la scène, à l'échelle : on lit la longueur du modèle, pas un nombre inventé.
On n'est jugé qu'en touchant « Vérifier ».

| Dit dans le jeu | Vérification, simplification |
|---|---|
| Hanche = 4 fois la longueur du pied | Règle d'Alexander (1976), une approximation. Empreinte de 85 cm : les plus grandes attribuées au tyrannosaure. |
| 1,5 mètre par seconde | Pas de 2 m environ ; les études donnent 1,3 à 2 m/s pour la marche. |
| Une dent de diplodocus tous les 35 jours | D'Emic et collègues (2013). |
| 1 mètre de boue en 10 000 ans | Un rythme possible pour une plaine de rivière ; il change beaucoup d'un lieu à l'autre, et la boue se tasse. |
| Premiers dinosaures : 230 millions d'années | 233 à 230 millions d'années pour les plus anciens squelettes sûrs. |
| Notre espèce : 300 000 ans | Jebel Irhoud, au Maroc. |
| Astéroïde : 10 km, 20 km par seconde, tombé au Mexique | Cratère de Chicxulub. L'atmosphère n'a pas de bord net : 100 km est la limite admise de l'espace. |
| Les oiseaux sont des dinosaures | Classification actuelle. |

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` (le décor et le tyrannosaure) est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-dinos
    node outils-jeux/partager-glb.js --verifier      # tous.js le lance aussi
