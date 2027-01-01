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
`jeu.js` : les écrans, les doigts, le son, la progression. `missions.js`, `missions9.js`, `missions-neuves.js` : les missions et leurs textes.
`marches.js` : l’ordre des missions, de la plus facile à la plus difficile.

## Options d'adresse

`?age=4|6|7|8|9|11` ouvre la liste de cette marche, `&m=3` une mission, `&q=0…3` fixe la qualité (0 la plus belle),
`&pr=.5` fixe la finesse de l'image, `&sansgl=1` montre le message affiché sans WebGL.

## Essais (Playwright, Chromium en rendu logiciel)

    python3 -m http.server 8765                              # à la racine du site
    cd jeu-3d-egypte
    node outils/jouer.cjs 1180x820 4 tout                    # taille, âge, missions (« 1,2,3 » ou « tout »)
    node outils/jouer.cjs 390x844 7 2,3 captures/ "q=0&pr=1" # dossier de captures, options d'adresse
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

`node verifier.js` déroule les trente-trois missions avec un joueur automatique et contrôle textes, questions, labyrinthes, nombres et signes.

## Les six marches (`marches.js`)

L’enfant voit ★ 1 2 3 4 5 ; dans le code et dans l’adresse, ce sont 4, 6, 7, 8, 9 et 11. Tout est ouvert ; le niveau du joueur choisit seulement la marche où l’on commence (`marche0`).

| Marche | Missions |
|---|---|
| ★ (rien à lire, aucun nombre) | les neuf premières, et « Avant, après » |
| 1 | des rangées de blocs, à chacun ses pains, des bâtons et des anses, lis le mot du scribe |
| 2 | tirer les blocs, le prénom, les dieux, la fouille |
| 3 | la crue, le cœur de la pyramide, les bâtisseurs, compter, le labyrinthe du scribe |
| 4 | la pierre de Rosette, le million, les échanges, doubler, le temps |
| 5 | les pains, mesurer, l’ombre, vingt ans, faut-il rendre la pierre |

Une mission garde sa place d’origine dans la sauvegarde (`cle : [liste, rang]`, listes 4, 6, 7, 9 et 11) et dans le nom de son paquet de cartes : on peut la changer de marche sans effacer ce qui est réussi.
Dans « Faut-il rendre la pierre ? », la dernière question n’a ni bonne ni mauvaise réponse (`c.libre`). `verifier.js` recalcule chaque réponse chiffrée. Essais au doigt :

    node jeu-3d-egypte/outils/jouer.js --age=9 --taille=390x844    # une marche entière (4, 6, 7, 8, 9 ou 11)
    node outils-jeux/ages.js jeu-3d-egypte                         # la marche ouverte à chaque âge

Les robots suspendent le dessin entre deux photos : pour voir les ombres, ouvrir la page ou ajouter `--dessin`.

| Dit dans le jeu | Source, simplification |
|---|---|
| Doigt = 10 000, têtard = 100 000 | Signes D50 et I8 de la liste de Gardiner ; les dessins sont simplifiés. |
| Multiplier en doublant | Papyrus Rhind (vers 1550 avant notre ère). |
| 6 pains pour 10 ouvriers : 1/2 + 1/10 | Papyrus Rhind, problème 3. Le partage de 3 pains en 4 est inventé sur le même modèle. |
| 280 coudées de haut, 440 de côté, coudée de 52,4 cm | Mesures de la pyramide de Khéops (146,6 m ; 230,3 m), arrondies. |
| Seked de 5 paumes et demie | 220 / 280 × 7. Papyrus Rhind, problèmes 56 à 60, pour la méthode. |
| Thalès et l'ombre | Une histoire racontée par des auteurs bien plus tardifs (Diogène Laërce, Plutarque) : le jeu dit « on raconte ». Ombre perpendiculaire à un côté. |
| 172 hommes, 58 tonnes | Tombeau de Djéhoutihotep ; le poids de la statue est une estimation. |
| 2 300 000 blocs en 20 ans | Estimation courante ; durée rapportée par Hérodote. |
| Nord à un dixième de degré | Erreur mesurée : environ 3 à 4 minutes d'arc. |
| 365 jours, un jour d'écart tous les 4 ans | Année civile égyptienne. |
| Khéops 4 600 ans, Toutânkhamon 3 350, Cléopâtre 2 050, Champollion 200 | Arrondis. |

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-egypte
    node outils-jeux/partager-glb.js --verifier
