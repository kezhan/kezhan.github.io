# Refonte visuelle « Plein jour »

Académia est un monde d'aventure où l'on apprend : on y joue en plein jour, dans un paysage net et lumineux.

- **Le décor raconte, l'interface se tait.** Les dessins du jeu gardent leur contour ; les boutons, cartes et panneaux n'en ont plus : surfaces blanches, coins ronds, ombres douces en plusieurs couches.
- **Quatre couleurs, un rôle chacune.** Jaune soleil : l'action à faire. Bleu lagon : ce qui est choisi. Vert : c'est juste, on y va. Corail : l'accent, les Ombres et ce qui presse. Le texte est toujours bleu encre (contraste AA).
- **Une seule action évidente par écran**, grande et jaune ; le reste est blanc et discret.
- **Lettres** : Gabarito pour les titres et les boutons, Figtree pour lire (`a` et `l` faciles à reconnaître), servies par le jeu lui-même, donc aussi sans réseau.
- **Mouvement** : court, et seulement `transform` et `opacity`.

## Ce qui a changé

Tout le style est dans **`style_moderne.css`**, chargée en dernier. La logique du jeu, les questions, les sauvegardes et les identifiants HTML n'ont pas changé.

La section « 2 bis » de cette feuille reprend une par une des règles des autres feuilles (violets, ombres dures, gros contours). Si une de ces règles change dans l'autre dépôt, c'est la valeur de `style_moderne.css` qui gagne.

### Fichiers nouveaux (à copier tels quels)

- `style_moderne.css`
- `js/scene_accueil.js` : construit le paysage de l'accueil (avec le muret devant les Gardiens), et celui de la création et du choix (collines et bosquets, sans le village) ; il est caché, donc immobile, sur les autres écrans
- `assets/moderne/logo.svg`
- `assets/moderne/village_ete.webp`, `village_hiver.webp` (du 20 décembre au 6 janvier) : composés avec les dessins du jeu ; en hiver, l'Arbre-Monde est redessiné sans fleurs ni fruits, sous la neige
- `assets/moderne/gardien_1.webp`, `gardien_2.webp` : dessins du jeu, en plus net
- `assets/moderne/gabarito.woff2`, `figtree.woff2` : polices Google Fonts, licence SIL Open Font 1.1
- `REFONTE.md`

### Lignes modifiées ailleurs

`index.html`
- `<link rel="stylesheet" href="style_moderne.css?v=…">` après `style_kleeschen.css`
- `<script src="js/scene_accueil.js?v=…">` avant `js/demarrage.js`
- `theme-color` : `#2B1E5C` devient `#14304A`
- écran de secours (script du haut) : fond et texte `#14304A`, bouton `#FFC530`, polices Figtree et Gabarito en tête de liste

`js/transition.js` : couleur de l'étoile de passage, `#1D1640` devient `#14304A`

`js/jeu/lanceur.js` : `backgroundColor` `#2B1E5C` devient `#14304A` ; `fadeOut(180, 29, 22, 64)` devient `fadeOut(180, 20, 48, 74)`

`js/jeu/monde.js` : `fadeIn(220, 29, 22, 64)` devient `fadeIn(220, 20, 48, 74)`

`js/jeu/betes_village.js`, `combat_spectacle.js`, `portes_village.js`, `scene_combat.js`, `vie_village.js` : textes dessinés, `fontFamily` devient `"Gabarito, Fredoka, sans-serif"` et `stroke` `#1D1640` devient `#14304A`

`js/jeu/decor_village_hd_jeu.js` (pastilles des noms) : même police, y compris dans `document.fonts.load` ; texte `#14304A` sans contour ; fond `0x1D1640, .6` remplacé par trois formes : ombre `0x14304A, .22`, liseré `0x9DB7C7`, blanc `0xFFFFFF`

`sw.js` et `precache.json` : numéro de version ; les deux fichiers nouveaux et `assets/moderne/*` ajoutés à `coquille`, les images et polices aussi à `fichiers` (12 premiers caractères de leur SHA-256)

## Reporter la refonte dans l'autre dépôt

1. Copier les fichiers nouveaux.
2. Refaire les lignes ci-dessus. Seules les deux d'`index.html` (feuille et script) sont indispensables ; les autres accordent les couleurs.
3. Ajouter les fichiers nouveaux à `coquille` et `fichiers`, puis changer le numéro de version partout où il apparaît : `index.html` (`?v=`), `sw.js` et `precache.json`. Sans cela, les appareils gardent l'ancien design.
