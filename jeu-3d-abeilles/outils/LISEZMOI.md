# Outils de « La ruche en 3D »

Rien de ce dossier n'est chargé par le jeu : ce sont les outils qui ont servi à le fabriquer et à le vérifier.

## Les modèles 3D

`modeles/ruche.glb` est fabriqué par Blender, piloté en Python (couleurs par sommet, pas de texture).

    pip install bpy
    python3 outils/modeles.py        # réécrit modeles/ruche.glb

- `atelier.py` : les petites fonctions de modelage (boules, tubes, surfaces, couleurs, export).
- `modeles.py` : l'abeille, la reine, le faux bourdon, la larve, les petites bêtes, les fleurs, la ruche, le décor.
- `galerie.html` : pour regarder un modèle seul, par exemple `outils/galerie.html?m=abeille&vue=3q`.

## Jouer tout le jeu automatiquement

`jouer.mjs` lance Chromium (Playwright), joue chaque mission au doigt, fait exprès des erreurs,
vérifie les phrases « À retenir », la progression gardée, les paquets de cartes, l'absence de
débordement et d'erreur de console.

    node outils/jouer.mjs                 # 4 ans puis 7 ans, 1180×820
    node outils/jouer.mjs 7 390 844       # 7 ans, sur téléphone
    CAPTURES=/tmp/images node outils/jouer.mjs 4      # garder des captures
    DEBUT=6 FIN=8 node outils/jouer.mjs 4             # quelques missions seulement
    CALME=1 node outils/jouer.mjs 4                   # avec « réduire les animations »
    SANS_PAQUET=1 node outils/jouer.mjs 7             # comme si ../cartes/paquet.js n'existait pas

## Les cas tordus, la fluidité, les images

    node outils/epreuves.mjs              # sauvegarde abîmée, doigts, écran tourné, sans WebGL, tailles au doigt…
    node outils/epreuves.mjs mission5     # une seule partie (voir la liste en haut du fichier)
    node outils/mesurer.mjs               # appels de dessin, triangles, délai du doigt (processeur ralenti 4 fois)
    node outils/captures.mjs apres        # images de outils/avant-apres/

L'export du modèle range les couleurs et les normales sur 4 octets (`allege` dans `atelier.py`) : fichier un tiers plus léger.

## Adresses utiles pendant la mise au point

- `index.html?age=7&m=4` : ouvrir directement une mission.
- `?tout` : toutes les missions ouvertes. `?beau` : garder toute la qualité, même si c'est lent.
- `?sansgl` : voir le message affiché quand l'appareil ne sait pas faire de 3D.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. Il n'y a qu'une partie, tout entière à l'entrée.
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-abeilles
    node outils-jeux/partager-glb.js --verifier

## Les grandes enquêtes (série difficile)

- `enquetes.js [--taille=1180x820] [--de=1] [--a=10] [--niveau=3]` : joue les dix enquêtes au doigt, une erreur à chaque question. Pour aller vite, les lancer en quatre morceaux à la fois (1 à 2, 3 à 5, 6 à 7, 8 à 10) : un peu plus d'une minute. `../verifier.js` refait tous les comptes depuis la scène.
- `../grands.js` : les tirages et les textes, sans écran. `../releves.js` : la scène, avec les modèles du jeu. `../enquetes.js` : l'écran et les façons de répondre.
- `index.html?enquetes` : la carte des enquêtes ; `?enquete=4&n=3` : l'enquête 4 au niveau 3.
