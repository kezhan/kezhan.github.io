# Outils du jeu « Le château fort »

Les modèles 3D du jeu sont fabriqués par des scripts Python pour Blender (module `bpy`), sans fichier `.blend`.
Rien ici n'est chargé par le jeu : ce dossier sert seulement à refaire les modèles.

    pip install bpy
    cd jeu-3d-chateau/outils
    python3 chateau.py     # → ../modeles/chateau.glb  (château, douves, village, champs, camp de siège, arbres)
    python3 gens.py        # → ../modeles/gens.glb     (personnages, cheval, objets)
                           #   ../modeles/histoire.glb (motte castrale, donjon roman)

- `atelier.py` : la boîte à outils commune (maillages construits face par face, couleurs par sommet,
  UV en mètres, export GLB puis allègement : couleurs sur 8 bits, normales sur 8 bits, UV retirés là où
  la matière n'a pas de texture).
- Les matières ne portent qu'un **nom** dans le GLB (`pierre`, `ardoise`, `bois`…) : c'est `monde.js` qui
  fabrique les vraies matières et leurs textures (dessinées dans un canvas, aucune image à télécharger).
- Chaque pièce du château est un objet nommé (`donjon`, `herse`, `pont`, `tourjeu_0`…) ; `monde.js` les
  range en zones que l'on peut toucher.
- Les arbres ne sont modélisés qu'une fois : des repères vides `I_<modèle>_<n>` disent où les planter.
- Repère Blender : x vers l'est, y vers le nord, z vers le haut ; l'entrée du château regarde le sud.

`voir.html` affiche les modèles sans le jeu (à ouvrir par un petit serveur local) :
`voir.html?az=.5&el=.3&d=120`, `voir.html?m=gens`, `voir.html?pont=1&herse=0`.

## Essais

Le jeu accepte `?test` (expose `window.chateauTest` : l'état, l'étape en cours, et pour chaque zone, personnage
ou vieux château un point de l'écran où le doigt l'atteint), `&vite` (animations et caméra accélérées), `&tout`
(toutes les missions ouvertes), `&age=7&m=3` (aller droit à une mission), `&q=0|1|2` (fixer la qualité : 0 la plus
belle), `&pr=.3` (fixer la résolution de la scène) et `&sansgl=1` (le message affiché sans WebGL).

    python3 -m http.server 8803                               # à la racine du site
    node jeu-3d-chateau/outils/essai.js 4 1180 820 captures/  # âge, largeur, hauteur, dossier des captures
    node jeu-3d-chateau/outils/essai.js 7 390 844 captures/ lent   # « lent » : vitesse et qualité réelles
    node jeu-3d-chateau/outils/essai-divers.js captures/

`essai.js` (Playwright, Chromium en rendu logiciel, écran tactile simulé) part de l'accueil, choisit l'âge et joue
les huit missions jusqu'au bout en touchant la vraie scène et les vrais boutons. À chaque étape il fait d'abord
toutes les erreurs possibles (mauvaise zone, mauvais personnage, chaque mauvaise réponse) pour voir chaque aide.
Il échoue s'il voit une erreur ou un avertissement dans la console, une requête ratée ou externe (hors polices),
un bouton ou une bulle hors de l'écran, deux bulles qui se chevauchent, un texte coupé, un bouton de moins de
44 px, une cible introuvable ou cachée par l'interface, une progression non gardée, un paquet de cartes donné
deux fois. Par défaut (« vite ») la scène est dessinée en petit pour que l'essai dure trois minutes ; la mise en
page, elle, est la vraie. Tailles à essayer : 1180×820, 820×1180, 1024×768, 844×390, 390×844.

`essai-divers.js` : sans WebGL, sauvegarde abîmée, `../cartes/paquet.js` absent, mouvement réduit, son coupé,
ni voix ni son, pincement à deux doigts, toucher long et tremblé, glisser, rechargement en pleine mission,
écran qui tourne, onglet caché, écran de fin.

`avant-apres/` garde quelques captures d'avant et d'après le contrôle qualité.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-chateau
    node outils-jeux/partager-glb.js --verifier
