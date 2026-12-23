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

Essais du jeu : `index.html?test` expose `window.chateauTest` ; `&vite` accélère les animations,
`&tout` ouvre toutes les missions, `&age=7&m=3` lance une mission, `&q=0|1|2` fixe la qualité,
`&sansgl=1` montre le message affiché sans WebGL.
