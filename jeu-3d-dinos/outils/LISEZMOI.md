# Outils du musée des dinosaures

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb` et `../lib/`.

## Les modèles (Blender en Python)

    pip install bpy numpy
    python3 outils/dinos.py            # les six animaux -> modeles/*.glb
    python3 outils/dinos.py trex       # un seul
    python3 outils/decor.py            # musée, socle, paysage, enfant, bus, maison -> modeles/decor.glb

- `dinolib.py` : la bibliothèque. Un animal est décrit par des « stations » le long de la colonne (position, largeur,
  hauteur) ; elle en tire la chair (un seul maillage, couleurs par sommet, squelette d'animation, animations `marche`
  et `repos`) et les os (des pièces séparées nommées `os_*`, que le jeu regroupe en gros morceaux selon l'âge).
- `dinos.py` : les mesures de chaque animal (longueurs vraies : 1 unité = 1 mètre).
- `decor.py` : la rotonde du musée et le paysage.
- Axes : dans Blender x vers l'avant, z vers le haut ; dans le jeu +X vers l'avant, Y vers le haut.

## Voir un modèle

`outils/voir.html?m=trex&vue=cote&quoi=tout&anim=marche&t=.3` (vues : cote, face, haut, 3q, arr ; quoi : chair, os, tout).

## three.js

`lib/three-gltf.min.js` est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module :

    npm install three esbuild
    echo "export * from 'three'; export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';" > entree.js
    npx esbuild entree.js --bundle --format=esm --minify --outfile=three-gltf.min.js

## Essais

Le jeu accepte `?age=4&m=5` (aller droit à une mission), `?tout` (tout ouvrir) et `?sansgl=1` (voir le message sans
WebGL). `window.__jeu` donne l'état, le nombre d'images par seconde (`ips`) et la place des pièces à l'écran.
