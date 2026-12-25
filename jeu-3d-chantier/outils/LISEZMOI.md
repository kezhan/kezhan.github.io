# Le grand chantier : outils

Le jeu n'a besoin d'aucun de ces fichiers pour tourner.

## Modèles (Blender en Python : `pip install bpy`)
- `atelier.py` : ce qui est commun (formes arrondies, matières, export).
- `engins.py`, `ecole.py`, `objets.py` : fabriquent `modeles/*.glb`.
- `poids.py` : pèse les modèles (à garder sous 2 Mo en tout).
- `galerie.html`, `voir.mjs` : regarder les modèles un par un.

## Essais (Playwright, WebGL logiciel)
- `jouer.mjs 1180x820 4:1 7:3 ...` : joue les missions jusqu'au bout au doigt, en suivant l'aide du jeu, avec une mauvaise réponse à chaque question ; vérifie taille et place des boutons, cibles cachées, erreurs console. Sans mission : toutes. Réglages : `CAPTURES=dossier`, `LIMITE=secondes`, `VITE=4`.
- `erreurs.mjs` : une erreur volontaire par mission, et l'explication attendue.
- `epreuves.mjs` : sauvegarde abîmée ou interdite, sans WebGL, sans `paquet.js`, double toucher, plusieurs doigts, mouvement réduit, onglet caché, mission qu'on ne gagne pas sans agir, menus aux quatre tailles.
- `reperes.mjs` : mission du plan, repères visibles dans les quatre sens.
- `voirjeu.mjs dossier 1180 820 "age=4&m=2" ...` : captures en pleine qualité et nombre d'appels de dessin.
- `apercu.mjs` : refait `apercu.jpg`.
- `../verifier.js` : sans navigateur (`node verifier.js`), contrôle les données, la voix, les nombres et joue les missions des machines simples.

## Adresse
`?age=4|7`, `&m=1..9`, `&tout` (missions ouvertes), `&beau` (qualité fixe), `&q=mini` (image allégée).

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-chantier
    node outils-jeux/partager-glb.js --verifier
