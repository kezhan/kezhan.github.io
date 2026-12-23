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
