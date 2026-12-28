# GR1. Safari et dinosaures en 3D : un vrai paysage

Vu le 27 décembre sur les aperçus : dans jeu-3d-safari, des animaux petits et ternes sur un sable vide ; dans jeu-3d-dinos, un pré presque nu. À remettre au niveau du volcan, du château et du chantier : lumière, plans successifs, végétation, animaux plus grands et mieux éclairés, sans ralentir les tablettes.

## Où j’en suis
Fait. Avant et après côte à côte : `jeu-3d-safari/outils/avant-apres/gr1-avant-gauche-apres-droite.jpg`, et le même dans `jeu-3d-dinos`.
Fichiers communs, expliqués en tête : `joueurs/nature3d.js` (ciel, brume, herbe, plantes, eau, pluie), `joueurs/pas3d.js` (des pieds qui restent posés), `joueurs/sons-nature.js` (sons du dehors).

Mesures en 1024x768, rendu logiciel, même machine, sans autre travail en cours. Elles comparent deux versions, elles ne disent pas la vitesse d'une tablette.

| Scène | Avant, tout | Après, tout | Avant, au plus léger | Après, au plus léger |
|---|---|---|---|---|
| Savane | 135 848 triangles, 37 dessins, 12,7 images/s | 234 281, 50, 5,2 | 77 758, 20, 31,3 | 81 495, 25, 26,9 |
| Jungle | 136 332, 37, 11 | 159 164, 39, 4,9 | 86 518, 21, 28,9 | 72 304, 26, 24,5 |
| Trois dinosaures | 43 816, 16, 12,3 | 149 418, 35, 5,1 | 35 623, 14, 29,4 | 58 574, 25, 31,7 |
| Tricératops | 26 572, 12, 14 | 142 458, 44, 5,3 | 24 101, 12, 37,2 | 54 465, 31, 28,9 |

À pleine qualité, c'est donc plus de deux fois plus lourd ; le jeu descend tout seul de niveau (cinq au safari, six chez les dinosaures). Jamais essayé sur une vraie tablette.
Glissement des pieds posés (`node outils-jeux/pieds3d.js`) : de 113 à 191 % de la vitesse de marche avant ; 0 % chez les dinosaures et 25 % au plus au safari après.
Reste : GR10 (animaux du safari de près), GR11 (le musée et le bac de fouille), GR12 (vieux paysage du modèle, plumes).
