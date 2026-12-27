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

## La série difficile (`donnees9.js`)

Huit missions pour la suite : le plan vu du ciel (échelles), le tour et la surface, la corde à treize nœuds, l'échelle d'assaut,
le chantier en chiffres, tenir un siège, le trébuchet, pourquoi les châteaux changent. Elle s'ouvre par la seconde porte quand le niveau de
l'enfant (`joueurs.js`) atteint 8,8 ou quand les huit missions de la série 7 sont réussies ; « Plus facile » et « Plus difficile »
changent de série à tout moment, et `?age=9&m=3` y va tout droit. Une erreur ou une réussite du premier coup fait bouger le niveau de l'enfant,
jamais dans une mission déjà réussie.

Le château modélisé est à l'échelle 1 (une unité = un mètre) : 40 m entre les centres des tours, 68 m d'un bord des douves à l'autre, donjon de
10 m de côté et 25 m de haut, chemin de ronde à 9 m. Les questions se servent de ces mesures, tracées dans la scène.

    node jeu-3d-chateau/verifier.js                                # les 24 missions ; la série difficile est recalculée à part
    node jeu-3d-chateau/outils/essai.js 9 1024 768 captures/ vite  # la série jouée au doigt, toutes les erreurs comprises
    node outils-jeux/ages.js jeu-3d-chateau --ensemble=1           # la série ouverte selon l'enfant

| Fait | Source |
| --- | --- |
| Château-Gaillard : bâti de 1196 à 1198, assiégé d'août ou septembre 1203 à mars 1204 (« plus de six mois ») | [Ministère de la Culture](https://www.culture.gouv.fr/regions/drac-normandie/Dossiers/ressources/chateau-gaillard-aux-andelys), [Eure](https://www.eure.gouv.fr/contenu/telechargement/6577/38235/file/09+Historique+complet+de+Ch%C3%A2teau+Gaillard.pdf) |
| Grands trébuchets : contrepoids de 10 t et plus, pierres d'environ 100 kg, portée d'environ 200 m, 1 à 2 tirs par heure | [Musée du Génie](https://www.musee-du-genie-angers.fr/fpdb/11355528-Artillerie-m--di--vale.pdf), [Vikidia](https://fr.vikidia.org/wiki/Tr%C3%A9buchet) |
| Corde à treize nœuds, triangle 3-4-5, Guédelon | [Futura](https://www.futura-sciences.com/sciences/questions-reponses/mathematiques-jeu-mathematique-triangle-egyptien-11345/), [académie de Rouen](https://rouen-nord.circonscription.ac-normandie.fr/IMG/pdf/2-corde_a_13_noeuds.pdf) |
| Le canon transforme les enceintes autour de 1500 | [OpenEdition](https://books.openedition.org/edul/1512) |

Simplifié, et dit comme tel dans les questions : la portée proportionnelle au contrepoids (vrai pour une machine idéale), la vitesse des maçons, la portée des
archers (150 m, une donnée du problème). L'horizon à 3,6 × √hauteur (en km et en m) est la formule habituelle, arrondie.

## Ce que le jeu télécharge

Le jeu ne lit pas les `.glb` : il lit les `modeles/*.glb.gz`, plus légers, qui en sont tirés sans rien changer aux formes. `entree` est ce que montre le premier écran, `suite` arrive pendant que l'enfant choisit son âge (partage écrit dans `modeles/partage.json`).
Après chaque export de Blender (et après `alleger-glb.js`), depuis la racine du site :

    node outils-jeux/partager-glb.js jeu-3d-chateau
    node outils-jeux/partager-glb.js --verifier
