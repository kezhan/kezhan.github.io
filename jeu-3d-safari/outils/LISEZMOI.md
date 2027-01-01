# Outils du grand safari

Rien ici n'est chargé par le jeu : ce sont les scripts qui ont fabriqué `../modeles/*.glb`.

## Les modèles (Blender en Python)

    pip install bpy numpy scipy
    python3 outils/animaux.py            # les 14 animaux, l'éléphanteau et l'ourson -> modeles/*.glb
    python3 outils/animaux.py lion       # un seul
    python3 outils/decor.py              # la jeep, sa roue, la termitière, le rocher -> modeles/decor.glb
    python3 outils/allege.py             # à lancer ensuite : couleurs, normales et poids de peau passent en octets (un tiers de moins)

- `safarilib.py` : la bibliothèque (reprise de celle du musée des dinosaures, sans les os). Un animal est décrit par des
  « stations » le long de la colonne, de la pointe de la queue au bout du museau (position, largeur, hauteur) ; elle en
  tire un seul maillage coloré par sommet, avec un squelette et des poids de peau.
- `animaux.py` : les mesures de chaque animal (tailles vraies, 1 unité = 1 mètre ; le jeu grossit les petits pour qu'on
  les voie de la jeep), leurs couleurs et leurs motifs (rayures, taches).
- `decor.py` : la jeep, la termitière, le rocher. Le jeu les sème en instances. Les plantes et le perchoir du toucan sont dans `joueurs/nature3d.js`.
- Il n'y a pas d'animation dans les fichiers : la marche, la tête, la queue, les oreilles, la trompe sont jouées par le
  jeu sur les os (`monde.js`, classe `Bete`). Noms des os : `bassin`, `dos`, `poitrine`, `cou1…`, `tete`, `queue1…`,
  `haut_av.G`, `bas_av.G`, `haut_ar.G`… , `oreille.G`, `trompe1…`, `aile.G`, `nageoire.G`.
- Axes : dans Blender x vers l'avant, z vers le haut ; dans le jeu +X vers l'avant, Y vers le haut.

## De près

- `fonte.py` : fond les pièces d'un animal en une seule peau, la réduit, puis pose les yeux, la truffe et la bouche sur la peau réduite.
- `../betes.js` : ce que le jeu ajoute sans rien télécharger : rides, écailles, plumes, taches, touffes de poils, regard, paupières,
  respiration. Aux qualités 3 et 4, l'animal redevient lisse, sans poils.
- L’œil : troisième nombre de `yeux`, son rayon ; quatrième, de combien il est enfoncé (0,55 à 0,80 : plus bas, la paupière fait une bille). La couleur de la paupière et du bord est dans `betes.js`.
- `naseau` (une fente et son aile), `truffe(…, narines=…)`, `pavillon(…, pointe_=…, mat=.45)` : narines moulées sur la peau, bout d’oreille d’une autre couleur, oreille sans poils.
- Une pièce ajoutée ne porte pas le motif de la peau (sauf `F.raye`) : avant GR23 les oreilles de la girafe et du zèbre le recevaient par erreur.
- `outils/pres.js dossier [--animaux=ours,lion] [--q=0] [--calme] [--tete] [--racine=ancienne version]` : une planche de huit vues par animal, ou de la tête seule avec `--tete`.
- `outils/images.js` : refait les portraits `images/*.webp` de « La piste du ranger » ; à relancer quand un modèle change.
- Ce qu'un animal peut ajouter à ses mesures : `teinte` (une couleur nette selon l'endroit, posée après le fondu), `tisse` (une peau en anneaux réguliers
  au lieu d'une peau fondue : la vipère), un sixième nombre dans `yeux` (un œil de face), `F.raye` (une pièce ajoutée qui porte aussi le motif : la crinière du zèbre).
- `node outils-jeux/pieds3d.js jeu-3d-safari` : de combien les pieds posés glissent dans les virages (2 % au plus en décembre 2026).
- Budget : un `.glb.gz` ne dépasse pas d'un tiers sa taille d'avant le ticket GR10.

## Les grandes enquêtes

- `enquetes.js [--taille=1180x820] [--de=1] [--a=10] [--niveau=3]` : joue les dix enquêtes au doigt, une erreur à chaque question. `../verifier.js` refait tous les comptes.
- `../grands.js` : les tirages et les textes, sans écran. `../releves.js` : le terrain vu du ciel, avec les bêtes photographiées depuis les modèles du jeu. `../enquetes.js` : l'écran.
- Le niveau (1 à 4) est gardé comme un mot (« 2 ») : `joueurs.js` compte les nombres qui montent comme des réussites.
- Adresse directe : `jeu-3d-safari/?age=9&m=4`.

## Voir les modèles

`outils/planche.html?m=lion,zebre,decor:jeep&vue=cote,3q,face&t=300` (vues : cote, face, haut, 3q, arr).

## three.js

`../jeu-3d-chateau/lib/three-gltf.min.js` (un seul fichier pour tous les jeux 3D) est three.js (paquet npm `three`, version 0.188) et son GLTFLoader réunis en un seul module,
fait ainsi :

    npm install three esbuild
    echo "export * from 'three'; export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';" > entree.js
    npx esbuild entree.js --bundle --format=esm --minify --outfile=three-gltf.min.js

## La police

`lib/baloo2-latin.woff2` est Baloo 2 (graisses 400 à 800, sous-ensemble latin, licence OFL dans `lib/LICENCE-baloo2.txt`),
le même fichier que celui du musée des dinosaures. Rien n'est chargé depuis un autre serveur.

## Essais

Le jeu accepte `?age=4&m=5` (aller droit à une mission), `?tout` (tout ouvrir), `?q=0…4` (fixer la qualité : 0 = tout,
2 = sans ombres, 3 = image réduite), `?vite` (la jeep fait chaque trajet en une seconde) et `?sansgl=1` (voir le message
sans WebGL). `window.__safari` donne l'état, le nombre d'images par seconde (`M.ips`), les appels de dessin (`infos()`),
la place des animaux à l'écran (`ou(id)`) et ce qui les cache éventuellement (`masque(id)`).

`outils/jouer.mjs` rejoue tout le jeu dans Chromium (Playwright) et affiche OK / ÉCHEC :

    python3 -m http.server 8766                      # à la racine du site
    node jeu-3d-safari/outils/jouer.mjs              # tout : parcours, limites, perf (environ une heure sans carte graphique)
    node jeu-3d-safari/outils/jouer.mjs '' '' limites,perf
    node jeu-3d-safari/outils/jouer.mjs '' /tmp/captures parcours 390x844

- parcours : les 8 missions des deux âges jusqu'au bout, à 1180×820, 820×1180, 1024×768, 844×390 et 390×844, avec une
  erreur volontaire puis la bonne réponse à chaque étape. Il vérifie que l'animal à toucher est à l'écran, pas sous un
  bouton ni derrière un arbre, que les boutons font 44 px, que rien ne dépasse de l'écran, que chaque erreur donne une aide.
- limites : pas de WebGL, contexte perdu puis rendu, modèle manquant, sauvegarde abîmée, localStorage interdit ou plein,
  rechargement, mouvement réduit, son coupé, `paquet.js` manquant, deux doigts, onglet caché, écran qui tourne.
- perf : triangles, appels de dessin, images par seconde, poids du dossier.

`outils/avant-apres/` garde des captures du jeu avant et après la reprise de décembre 2026 (cadrage, modèles), puis d'un ticket à l'autre.
En webp, 100 Ko au plus chacune : le dossier entier doit rester sous 5 Mo.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-safari
    node outils-jeux/partager-glb.js --verifier
