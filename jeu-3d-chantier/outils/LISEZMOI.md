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
`?age=4|7|9`, `&m=1..9`, `&tout` (missions ouvertes), `&beau` (qualité fixe), `&q=mini` (image allégée).

## La série difficile : « L'atelier des machines »
`donnees9.js` (questions, réponses, explications) et `missions9.js` (scènes et déroulement). Neuf missions de quatre étapes ; à chaque étape on règle un nombre puis on essaie, ou on choisit une réponse. Une erreur est jouée par la scène, puis expliquée.
La porte « 7 » ouvre cette série quand le niveau de l'enfant atteint 8,8, ou quand les neuf missions du milieu sont réussies ; « Plus facile » et « Plus difficile » sont toujours dans la liste. Chaque étape donne un seul avis au niveau : la première erreur, ou la réussite sans erreur.
`verifier.js` refait tous les calculs à part (table `CALCULS`), joue chaque mission et essaie un cran de moins et un cran de plus à chaque réglage. `ages.js` : le parcours d'essai pour `outils-jeux/ages.js jeu-3d-chantier --ensemble=1`.

| Sujet | Règle utilisée | D'où elle vient |
|---|---|---|
| Levier, treuil | force × bras = poids × bras | loi du levier, sans frottement |
| Treuil | un tour de tambour de 10 cm de rayon : 2 × π × 10 ≈ 63 cm, dit « environ 60 cm » | périmètre du cercle |
| Grue | charge × distance ≤ limite ; 48 est une valeur inventée pour le jeu | principe des tableaux de charge, sans le poids de la flèche |
| Roues dentées | dents × tours égal pour toutes les roues d'une file ; chaque contact inverse le sens | |
| Palan | force = tout ce qui monte ÷ nombre de brins ; « un quart en plus » pour le frottement est un exemple | |
| Rampe d'accès | 5 % au plus ; 8 % admis sur 2 m, 10 % sur 0,50 m | arrêté du 20 avril 2017 (bâtiments neufs ouverts au public) |
| Vérin | force et surface dans le même rapport, chemin dans le rapport inverse | principe de Pascal |
| Briques | décalages 12 ÷ 1, 12 ÷ 2, 12 ÷ 3… pour des briques de 24 cm | centre d'équilibre de la pile |

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-chantier
    node outils-jeux/partager-glb.js --verifier
