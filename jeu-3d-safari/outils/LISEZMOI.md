# Outils du grand safari

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb`.

## Les modèles (Blender en Python)

    pip install bpy numpy
    python3 outils/animaux.py            # les 14 animaux, l'éléphanteau et l'ourson -> modeles/*.glb
    python3 outils/animaux.py lion       # un seul
    python3 outils/decor.py              # la jeep, sa roue, les arbres, les rochers, la glace -> modeles/decor.glb
    python3 outils/allege.py             # à lancer ensuite : couleurs, normales et poids de peau passent en octets (un tiers de moins)

- `safarilib.py` : la bibliothèque (reprise de celle du musée des dinosaures, sans les os). Un animal est décrit par des
  « stations » le long de la colonne, de la pointe de la queue au bout du museau (position, largeur, hauteur) ; elle en
  tire un seul maillage coloré par sommet, avec un squelette et des poids de peau.
- `animaux.py` : les mesures de chaque animal (tailles vraies, 1 unité = 1 mètre ; le jeu grossit les petits pour qu'on
  les voie de la jeep), leurs couleurs et leurs motifs (rayures, taches).
- `decor.py` : les pièces du décor, à facettes. Le jeu les sème en instances.
- Il n'y a pas d'animation dans les fichiers : la marche, la tête, la queue, les oreilles, la trompe sont jouées par le
  jeu sur les os (`monde.js`, classe `Bete`). Noms des os : `bassin`, `dos`, `poitrine`, `cou1…`, `tete`, `queue1…`,
  `haut_av.G`, `bas_av.G`, `haut_ar.G`… , `oreille.G`, `trompe1…`, `aile.G`, `nageoire.G`.
- Axes : dans Blender x vers l'avant, z vers le haut ; dans le jeu +X vers l'avant, Y vers le haut.

## Voir les modèles

`outils/planche.html?m=lion,zebre,decor:jeep&vue=cote,3q,face&t=300` (vues : cote, face, haut, 3q, arr).

## three.js

`lib/three-gltf.min.js` est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module,
le même fichier que celui du musée des dinosaures :

    npm install three esbuild
    echo "export * from 'three'; export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';" > entree.js
    npx esbuild entree.js --bundle --format=esm --minify --outfile=three-gltf.min.js

## Essais

Le jeu accepte `?age=4&m=5` (aller droit à une mission), `?tout` (tout ouvrir), `?q=0…3` (fixer la qualité : 0 = tout,
2 = sans ombres, 3 = image réduite) et `?sansgl=1` (voir le message sans WebGL). `window.__safari` donne l'état, le
nombre d'images par seconde (`M.ips`), les appels de dessin (`infos()`) et la place des animaux à l'écran (`ou(id)`).
