# Outils du globe des explorateurs

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../textures/`, `../terre.js` et `../moteur/`.

## Les textures de la Terre et les contours des pays

    npm install world-atlas topojson-client          # dans un dossier de travail quelconque
    node outils/extraire.js <ce dossier>/node_modules <ce dossier>
    pip install numpy pillow scipy
    python3 outils/textures.py <ce dossier>          # écrit textures/*.jpg, textures/*.png et terre.js

- `extraire.js` sort du paquet npm `world-atlas` les terres (au 1:50 000 000) et les contours de 23 pays.
  Ces données sont celles de **Natural Earth** (naturalearthdata.com), qui sont dans le **domaine public**.
- `textures.py` dessine tout le reste, à la main et par le calcul :
  - `terre.jpg` : les couleurs (déserts, forêts, toundra, glaces : des taches placées à la main), les quatre fleuves ;
  - `relief.png` : la hauteur, à partir d'une soixantaine de chaînes de montagnes tracées à grands traits (très exagérée dans le jeu) ;
  - `nuages.jpg` : des nuages inventés (du bruit étiré par un vent imaginaire) ;
  - `lumieres.jpg` : les lumières des villes, à partir d'une liste de grandes villes ;
  - `lieux.png` : « qui est où ». Chaque point porte un code (× 10) : 1 Europe, 2 Asie, 3 Afrique, 4 Amérique du Nord,
    5 Amérique du Sud, 6 Océanie, 7 Antarctique, 10 Atlantique, 11 Pacifique, 12 Indien, 13 Arctique, 14 Austral,
    15 Méditerranée, 16 mer Noire, 17 mer Rouge, 18 mer Caspienne, 19 lac. Les limites entre continents (Oural, Caucase,
    Bosphore, Suez, Panama) et entre océans (cap Horn, cap des Aiguilles, Tasmanie, détroits d'Indonésie, cercle polaire
    arctique, 60° sud) y sont tracées à la main. Le script écrit aussi `lieux-couleurs.png` dans le dossier de travail pour vérifier à l'œil.
- Les fleuves (Nil, Amazone, Mississippi, Yangzi Jiang) sont tracés à grands traits, à la main, dans `textures.py`.

## Les petits modèles

L'avion, les voiliers et les quatre animaux ne sont pas des fichiers : ils sont assemblés dans `../monde.js`
à partir de boules, de tubes et de cônes.

## three.js

`moteur/three.min.js` est three.js (paquet npm `three`, version 0.188, licence MIT dans `moteur/LICENSE-three.txt`),
copié tel quel depuis `../jeu-3d-ocean/moteur/`. `outils/moteur.sh` le refabrique.

## Essais

Le jeu accepte `?age=7&m=3` (aller droit à une mission), `?q=0` (la plus belle image, sans adaptation), `?q=2`
(la plus légère) et `?sansgl=1` (voir le message sans WebGL). `window.__globe` donne l'état et le monde 3D.

    python3 -m http.server 8801                          # à la racine du site
    node outils/essai.js 4 1180 820 captures/ 1          # âge, largeur, hauteur, dossier des captures, 1 = erreurs exprès
    node outils/essai.js 7 844 390 captures/ 1           # téléphone couché
    node outils/essai.js 9 1024 768 captures/ 1          # la série difficile (avec un joueur d'essai)
    node verifier.js                                     # sans navigateur : recalcule coordonnées, heures et distances
    node outils-jeux/ages.js jeu-3d-globe                # depuis la racine : la série ouverte à chaque âge (outils/ages.js)
    node outils/essai-divers.js                          # doigts, pincement, sauvegarde, pannes, mouvement réduit…
    node outils/mesure.js                                # appels de dessin, triangles, délai toucher -> image

- `commun.js` ouvre Chromium en rendu logiciel et envoie de vrais événements tactiles (CDP `Input.dispatchTouchEvent`) :
  toucher (avec tremblement ou appui long), glisser, pincer à deux doigts, lever un doigt sur deux.
- `essai.js` part de l'accueil, choisit l'âge et joue toutes les missions jusqu'à l'écran de fin, au doigt : il fait
  tourner le globe jusqu'à voir la réponse, puis la touche (le doigt tremble de 2 points). Il juge lui-même où est la
  bonne réponse, plus sévèrement que le jeu. Avec `1`, il se trompe exprès à chaque étape et vérifie l'aide. Il échoue
  pour : erreur ou avertissement dans la console, requête ratée ou externe (hors polices), bouton hors écran ou de moins
  de 44 points, texte coupé, éléments d'interface qui se chevauchent, réponse cachée par l'interface, consigne affichée
  différente de `donnees.js`, tampon non gardé, paquet de cartes absent ou donné deux fois.
- `essai-divers.js` : toucher tremblant, appui long, glissé sans élan parasite, pincement (tablette, téléphone, 4 ans),
  trois doigts, départ pendant le vol de l'avion, neuf sauvegardes abîmées, rechargement en cours de mission, mouvement
  réduit (aucune image redessinée au repos), son coupé, pas de voix, voix en panne, pas de Web Audio, pas de WebGL,
  contexte WebGL perdu, `../cartes/paquet.js` absent, onglet caché, rotation de l'écran, clavier, passeport.
- L'avertissement de Chromium « GPU stall due to ReadPixels » (photos de l'accueil et portraits des animaux, au
  chargement seulement) est ignoré par les essais.
- `avant-apres/` : captures et chiffres d'avant et d'après le contrôle qualité.

Ici le rendu est logiciel (SwiftShader) : les images par seconde ne disent rien d'une vraie tablette, et un « coup de
doigt vif » ne peut pas toujours être imité (l'essai le dit quand il renonce).
