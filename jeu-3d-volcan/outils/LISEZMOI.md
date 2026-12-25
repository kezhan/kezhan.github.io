# Outils du jeu « Le volcan et le cœur de la Terre »

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb` et `../lib/`.

## Les modèles (Blender en Python)

    pip install bpy numpy pillow
    python3 outils/ile.py       # l'île, la mer, le socle, la coupe peinte, les coulées -> modeles/ile.glb
    python3 outils/terre.py     # la Terre et son quartier qu'on retire            -> modeles/terre.glb
    python3 outils/objets.py    # animaux et bateau, trois roches, plaques          -> animaux.glb, roches.glb, plaques.glb
    python3 outils/alleger.py modeles/ile.glb modeles/animaux.glb    # normales, couleurs et indices en entiers : fichiers bien plus légers

- `atelier.py` : la petite bibliothèque commune (bruit, couleurs, création d'un maillage colorié, formes à
  assembler, export GLB). La classe `Pate` modèle les animaux comme de la pâte : des boules et des boudins qui
  fusionnent (métaballes de Blender), lissés, allégés, puis peints ; les parties fines (pattes, becs, yeux) restent
  des formes dures ajoutées par-dessus.
- `alleger.py` : réécrit un GLB avec des normales sur 8 bits, des couleurs et des indices sur 16 bits
  (extension KHR_mesh_quantization, que three.js lit sans rien ajouter).
- `ile.py` : le relief vient d'une fonction `hauteur(x, y)` ; la coupe (plan y = 0 de Blender, z = 0 dans le jeu)
  est une image peinte avec la même fonction, pour que le dessin des strates tombe juste sous le relief. La
  chambre magmatique, la cheminée, le lac de lave et les coulées sont des maillages à part, que le jeu anime.
- `terre.py` : la carte est dessinée ici à partir de contours simplifiés des continents. Les rayons des couches
  sont à l'échelle (noyau interne 1 220 km, noyau externe jusqu'à 3 480 km du centre), sauf la croûte, grossie
  pour qu'on la voie (le jeu le dit aux enfants).
- Axes : dans Blender z vers le haut ; dans le jeu y vers le haut, et le plan de coupe est z = 0.

## Voir un modèle

`outils/voir.html?m=ile&az=25&el=22&d=30` (ajouter `&coupe=1` pour l'île coupée, `&cache=quartier` pour ouvrir la Terre).

## three.js

`lib/three-gltf.min.js` est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module :

    npm install three@0.188.0 esbuild
    echo "export * from 'three'; export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';" > entree.js
    npx esbuild entree.js --bundle --format=esm --minify --outfile=three-gltf.min.js

## Essais

Le jeu accepte `?age=4&m=5` (aller droit à une mission ; l'adresse suit la partie, si bien qu'un rechargement
reprend à la même mission), `?tout` (tout ouvrir), `?q=haut`, `?q=bas` ou `?q=mini` (forcer la qualité) et
`?sansgl=1` (voir le message sans WebGL). `window.__jeu` donne l'état (`etat`), le monde (`M`, avec `M.ips`,
`M.qualite`, `M.infos()` : triangles, appels de dessin, images calculées) et `ou(nom)` : un point de l'écran où
toucher « nom » (volcan, mer, chambre, tortue…).

    python3 -m http.server 8765                      # à la racine du site
    node jeu-3d-volcan/outils/jouer.mjs              # joue tout, aux deux âges, sur cinq tailles d'écran (long)
    node jeu-3d-volcan/outils/jouer.mjs 390x844 7 2,3,4,7,8
    node jeu-3d-volcan/outils/jouer.mjs limites      # cas limites : sauvegarde abîmée, WebGL perdu, deux doigts…
    node jeu-3d-volcan/outils/jouer.mjs perf         # triangles, appels de dessin, images calculées au repos
    node jeu-3d-volcan/outils/scenes.mjs dossier     # une capture de chaque décor

`avant-apres/` : les décors avant et après le contrôle qualité, côte à côte.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` (l'île) est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-volcan
    node outils-jeux/partager-glb.js --verifier      # tous.js le lance aussi
