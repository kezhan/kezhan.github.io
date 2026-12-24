# Outils du jeu « Les secrets de la pyramide »

Rien ici n'est chargé par le jeu : ce dossier sert à refaire les modèles et à vérifier le jeu.

## Modèles

Fabriqués par des scripts Python pour Blender (module `bpy`), sans fichier `.blend`.

    pip install bpy
    cd jeu-3d-egypte/outils
    python3 decor.py      # → ../modeles/decor.glb    (pyramides, sphinx, maisons, palmiers, meubles…)
    python3 vivants.py    # → ../modeles/vivants.glb  (personnages, animaux, statues)
    python3 objets.py     # → ../modeles/objets.glb   (bateaux, outils, trouvailles)

- `atelier.py` : la boîte à outils commune (maillages, couleurs par sommet, export GLB allégé).
- Une matière ne porte qu'un nom dans le GLB : `matieres.js` fabrique les vraies, dessinées dans un canvas.
- Les hiéroglyphes sont des tracés dessinés pour le jeu, dans `signes.js`. Aucune police, aucune image à télécharger.
- `voir.html` montre un modèle seul, `lieu.html` un lieu du jeu (à ouvrir par un petit serveur local).

## Où est quoi

`monde.js` : les lieux, l'eau, la lumière, la caméra. `scenes.js` : les décors propres à une mission.
`jeu.js` : les écrans, les doigts, le son, la progression. `missions.js` : les missions et tous les textes.

## Options d'adresse

`?age=4|7` ouvre la liste de cet âge, `&m=3` une mission, `&q=0…3` fixe la qualité (0 la plus belle),
`&pr=.5` fixe la finesse de l'image, `&sansgl=1` montre le message affiché sans WebGL.

## Essais (Playwright, Chromium en rendu logiciel)

    python3 -m http.server 8765                              # à la racine du site
    cd jeu-3d-egypte
    node outils/jouer.cjs 1180x820 4 tout                    # taille, âge, missions (« 1,2,3 » ou « tout »)
    node outils/jouer.cjs 390x844 7 7,8 captures/ "q=0&pr=1" # dossier de captures, options d'adresse
    node outils/cas.cjs                                      # tous les cas tordus
    node outils/cas.cjs doigts,rotation                      # ou quelques-uns

`jouer.cjs` joue chaque mission au doigt jusqu'au bout, avec une erreur volontaire. Il signale : erreur de console,
requête externe, plus de 200 appels de dessin, bouton de moins de 44 px, texte qui déborde, boutons qui se
chevauchent, cible cachée ou minuscule, erreur sans aide. `CALME=1` simule les mouvements réduits, `TEXTES=1`
affiche les phrases, `PRENOM=…` change le prénom écrit en hiéroglyphes.

`cas.cjs` vérifie : sauvegarde abîmée, interdite ou pleine, fichier des cartes absent, ni voix ni son, pas de WebGL,
mouvements réduits avec premières images lentes, onglet caché, deux doigts, doigt qui tremble, touchers répétés,
rien faire, quitter chaque mission, tourner l'écran, souris et clavier, paquet donné une seule fois, image lente.

## Sans navigateur

`node verifier.js` déroule les dix-neuf missions avec un joueur automatique et contrôle textes, questions, labyrinthes, nombres et signes.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-egypte
    node outils-jeux/partager-glb.js --verifier
