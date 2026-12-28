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

`../jeu-3d-chateau/lib/three-gltf.min.js` (un seul fichier pour tous les jeux 3D) est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module :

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

    node jeu-3d-volcan/verifier.js                   # sans navigateur : textes, réponses, calculs de la série difficile
    node jeu-3d-volcan/outils/jouer9.js 390 844      # la série difficile au doigt, à la vraie vitesse (son propre serveur)
    node outils-jeux/ages.js jeu-3d-volcan           # depuis la racine : la série ouverte à chaque âge

## La série difficile (mesures et enchaînements de causes)

`donnees9.js` : six missions en deux étapes. Elle s'ouvre par la seconde porte quand le niveau du joueur (`../joueurs/joueurs.js`) le permet, ou quand la série 7
est finie ; « Plus facile » et « Plus difficile » sont sur la liste. Pas ajoutés dans `jeu.js` : `regle` (curseur), `cartes` (chaîne des causes), `chrono` (vraie
mesure d'un temps, puis un calcul avec cette mesure ; l'événement attendu se voit aussi, pour qui joue sans le son).

| Dit dans le jeu | Vérification, simplification |
|---|---|
| 4 m de roche pèsent autant que l'atmosphère | Roche de 2 500 kg/m³ : 1 bar pour 4,1 m. La bulle 300 fois plus grosse : loi de Boyle, à température égale. |
| Coulée de 500 à 1 000 m par heure | Front d'une coulée fluide ; près de la sortie, elle peut aller bien plus vite. |
| 3 secondes par kilomètre pour le son | 340 m/s : 2,9 s. |
| Tambora (1815), « année sans été » (1816) | Ce sont surtout les gouttelettes nées des gaz soufrés qui voilent le Soleil. |
| 30 °C de plus par kilomètre | Moyenne de la croûte continentale ; bien moins dans certaines mines d'Afrique du Sud. |
| Atlantique : 2,5 cm par an ; Himalaya : 5 mm par an | Ordres de grandeur mesurés par satellite ; l'usure n'est pas comptée, et la phrase le dit. |
| 8 km par seconde d'écart entre les deux ondes | Ondes P à 5,9 km/s et S à 3,4 km/s, dans la croûte. |
| Énergie multipliée par 30 à chaque degré | Environ 32 (10 puissance 1,5). |
| Tsunami à 700 km/h | En océan profond (4 000 m) : racine de g × h, environ 710 km/h. |

`avant-apres/` : les décors avant et après le contrôle qualité, côte à côte.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` (l'île) est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-volcan
    node outils-jeux/partager-glb.js --verifier      # tous.js le lance aussi
