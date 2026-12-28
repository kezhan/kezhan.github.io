# D'où vient ce que dit « Avec mes briques »

Ticket H23, 28 décembre 2026. Aucune marque n'est nommée dans le jeu ; aucun modèle ne vient d'une notice : les douze ont été inventés ici, et `verifier.js` les remonte pièce par pièce.

| Ce que le jeu dit | D'où |
|---|---|
| Un plot tous les 8 mm, une brique haute de 9,6 mm, une plaque de 3,2 mm ; les grosses briques : le double | dimensions connues du système le plus courant, dites de mémoire : à mesurer sur une vraie brique. Le jeu n'affiche pas ces nombres, il s'en sert pour les proportions |
| 3, 8 et 24 façons d'assembler deux briques | calculé par `verifier.js`, de deux façons. La même méthode donne 1 560 façons pour trois briques de 2 × 4 |
| 915 103 765 façons pour six briques de 2 × 4 de la même couleur, comptées par ordinateur | Bergfinnur Durhuus et Søren Eilers, [On the entropy of LEGO](https://arxiv.org/abs/math/0504039) ; [page de S. Eilers](https://web.math.ku.dk/~eilers/lego.html). Lu en extrait de recherche |
| On annonçait avant 103 millions, en ne comptant que les tours de six étages | S. Eilers, [même université](https://web.math.ku.dk/%7Eeilers/doc.pdf) (102 981 500, lu en extrait) ; notre calcul donne (46⁵ + 2⁵) / 2 = 102 981 504 |
| 29 ans, à une façon par seconde | calcul : 915 103 765 secondes |
| Un mur aux joints alignés, ce sont des tours séparées ; un seul rang décalé suffit pour un seul morceau | calculé (`morceaux`, pieces.js). « Plus il y a de rangs croisés, plus le poids se partage » : connaissance générale, à essayer en vrai |
| Le contrepoids, l'avancée de 4 plots avec trois briques | calculé : le milieu du poids reste au-dessus de la brique du bas |
| Avancer pierre par pierre au-dessus du vide s'appelle un encorbellement | définition courante de l'architecture, à relire dans un dictionnaire |
| Petites pièces : jamais avant 3 ans | la même règle que dans `joueurs/jouets-liste.js` ; c'est l'avertissement habituel des jouets à petits éléments |

## Ce que le calcul simplifie
- Le poids d'une pièce suit son volume (une pièce de toit : 65 %). Les vraies sont creuses : c'est proche, pas exact. Le jeu le dit aux parents.
- Une pièce qui dépasse de plus de la moitié doit tenir par deux plots au moins. La force d'un plot n'est pas mesurée : ni l'usure des pièces, ni un choc.
- La pomme pèse comme soixante briques de 2 × 4 (150 g à peu près). Que le pont à la brique jaune la porte en vrai n'a pas été essayé ici.
