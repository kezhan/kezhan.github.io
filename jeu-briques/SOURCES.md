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

## Les six essais sur la vraie table (ticket H24, 28 décembre 2026)
Tous les nombres sont refaits par `outils/preuves.js`, sans les formules du jeu : en nombres entiers, en essayant toutes les piles.

| Ce que le jeu dit | D'où |
|---|---|
| Posés : 1/2, 1/4, 1/6, 1/8 de longueur ; trois livres 11/12, quatre 25/24 | calculé, et retrouvé par recherche complète au vingt-quatrième de livre (un objet par étage). La même suite : [Block-stacking problem](https://en.wikipedia.org/wiki/Block-stacking_problem), lu en extrait |
| Pour dépasser de deux longueurs, 31 livres ; de trois, 227 | calculé en fractions exactes. Avec plusieurs objets par étage et des contrepoids on va plus loin ([M. Paterson et U. Zwick](https://arxiv.org/pdf/0710.2357), lu en extrait) : le jeu parle d'un seul par étage |
| Léger en haut, lourd en bas : plus loin ; l'inverse : moins loin | calculé |
| Emboîtées, un seul corps : 4 plots et un tiers avec trois briques, 5 plots et demi avec quatre | calculé en essayant tous les décalages. Vrai si aucun plot ne lâche ; le jeu le demande après l'essai |
| 14, 30 et 91 briques ; équerres de 1, 3, 5, 7 | compté |
| La première grande pyramide d'Égypte : six étages de pierre, à Saqqarah, il y a plus de 4 600 ans | [Larousse](https://www.larousse.fr/encyclopedie/images/Imhotep_pyramide_de_Djoser_Saqqarah/1314794) et [World History Encyclopedia](https://www.worldhistory.org/trans/fr/2-862/pyramide-a-degres-de-djeser-a-saqqarah/), lus en extrait : six degrés confirmés, la date (vers 2670 à 2650 av. J.-C.) à relire. Ses étages sont des rectangles, pas des carrés : le jeu dit « ressemblait à cela » |
| Moitié de corde, octave ; deux tiers, quinte ; « les Grecs en parlaient déjà » | loi des cordes ([Mersenne](https://en.wikipedia.org/wiki/Mersenne%27s_laws)) et la tradition de Pythagore, lues en extrait. Vrai à tension égale : un vrai élastique se tend un peu quand on le soulève, le jeu ne promet donc que « plus aigu » sur la boîte |


## Le robot, c'est un grand (ticket H26, 28 décembre 2026)
Où le robot s'arrête, quelle brique répare la rangée, combien de briques au moins pour un chemin : tout est refait par `outils/preuves-robot.js`, avec un autre robot et en essayant toutes les rangées plus courtes. Aucun matériel n'est nommé : on ne connaît pas celui de la maison.

Les pages des sources n'ont pas pu être ouvertes (réseau fermé) : tout ce tableau est **lu en extrait de recherche, à relire en entier**.

| Ce que le jeu dit | D'où |
|---|---|
| Le métier de Jacquard : un trou, le crochet lève le fil ; une carte par rang | [Scientific American](https://www.scientificamerican.com/article/the-mechanical-loom/), [Science History Institute](https://www.sciencehistory.org/stories/magazine/the-french-connection/) |
| Son portrait tissé, environ 24 000 cartes | [Science History Institute](https://www.sciencehistory.org/stories/magazine/the-french-connection/) et [History Today](https://www.historytoday.com/archive/months-past/jacquard-patents-his-first-loom), d'accord |
| Des visiteurs le prenaient pour une gravure | raconté chez Babbage ([même article](https://www.sciencehistory.org/distillations/magazine/the-french-connection)) : le jeu dit « on raconte » |
| « Il y a deux cents ans, à Lyon » | les brevets sont du début du XIXe siècle (History Today) ; Lyon : connaissance générale, à relire |
| 1843, Ada Lovelace : la machine « tisse des motifs algébriques, comme le métier de Jacquard tisse des fleurs et des feuilles » | note A, recopiée par [Yale](https://www.cs.yale.edu/homes/tap/Files/ada-lovelace-notes.html) et [St Andrews](https://mathshistory.st-andrews.ac.uk/Biographies/Lovelace/quotations/) ; traduit ici |
| La machine jamais finie ; « le premier programme », discuté par les historiens | [Computer History Museum](https://www.computerhistory.org/babbage/adalovelace/) ; la part discutée : `outils-jeux/sources.md`, « La machine obéit » |
| 9 septembre 1947, Harvard Mark II : un papillon de nuit, collé dans le cahier, « first actual case of bug being found » | [Smithsonian](https://www.si.edu/object/log-book-computer-bug:nmah_334663), [Computer History Museum](https://www.computerhistory.org/tdih/september/9/) |
| « Bug » se disait déjà pour une panne | la phrase du cahier elle-même, et `outils-jeux/sources.md` |
| Grace Hopper l'aurait trouvé elle-même | seulement raconté : le Smithsonian écrit que le cahier n'était sans doute pas le sien. Le jeu le dit |
| Une roue avance, l'autre recule : il pivote ; un triangle : 120 degrés à chaque coin | calculé (deux roues, sans glissade) ; en vrai, le sol et les roues font un écart, le jeu le dit |

## La balance et la petite maison (ticket H27, 28 décembre 2026)
Tout est refait par `outils/preuves-balance.js` et `outils/preuves-maison.js`, sans les formules du jeu. Aucune histoire n'est racontée : les pages n'ont pas pu être ouvertes, et l'on ne raconte que ce que l'on a lu.

| Ce que le jeu dit | D'où |
|---|---|
| Deux fois plus loin, deux fois moins lourd ; le côté qui descend | calculé : poids × distance, des deux côtés |
| Des repères tous les 3 cm, des paquets de deux briques | calculé avec des poids réels : à 2 cm, une erreur d'un repère pouvait laisser la règle à plat sur un appui large. Une brique de 2 × 4 : 2,31 g ; une règle en plastique de 30 cm : environ 25 g. **Lus en extrait de recherche** (une page de mesures, une fiche de vendeur), à peser en vrai |
| Des murs aux joints alignés : quatre tours séparées ; à cheval : un seul morceau | calculé (`morceaux`), aussi pour les maisons refaites avec les briques de l'enfant |
| À plat, l'eau reste ; en pente, elle part, et tombe plus loin que le mur | calculé : la pente, et le carton qui dépasse. Le carton boit et une goutte s'accroche : l'écart est dans la dernière question |
| 4 cm et 3 cm : 5 cm de carton | 4 × 4 + 3 × 3 = 5 × 5 ; l'enfant le mesure sur une feuille |
| Une gouttière en bas du toit ; un tuyau, un trou ou une pente légère sur un toit plat | connaissance générale : l'enfant est invité à regarder, dehors, si c'est vrai |

## Un pont sans colle (ticket H27, 28 décembre 2026)
Refait par `outils/preuves-voute.js`. Aucune histoire racontée ici non plus, ni date, ni bâtisseur.

| Ce que le jeu dit | D'où |
|---|---|
| Sept pierres en coin tiennent sans colle entre deux blocs, même avec le personnage dessus | calculé : on trouve une ligne de poussée qui reste dans toutes les pierres |
| Sans les blocs, l'arc s'ouvre | calculé : toutes les lignes possibles poussent chaque pied de côté avec au moins 0,59 fois son poids ; la table du jeu n'en retient que 0,4. Un arc plus haut, ou une table qui accroche plus, pourrait tenir : c'est cet arc-là qui tombe |
| Deux livres presque droits (70 degrés) tiennent, couchés (33 degrés) ils glissent | calculé avec leur épaisseur, pour des tables de 0,25 à 0,55. La table de l'enfant est l'écart, demandé à la fin |
| Un demi-livre de poussée, puis un livre entier quand la tente est deux fois moins haute | calculé pour des livres minces : moitié de la largeur ÷ (2 × hauteur) |
| La pierre du haut s'appelle la clé | mot courant de l'architecture (clé de voûte), à relire dans un dictionnaire |

## Ce que le calcul simplifie
- Les pierres de l'arc sont rigides et ne s'écrasent pas ; la chute dessinée est une image, pas un calcul.
- La maison au vent : le jeu dit ce qui est attaché et ce qui ne l'est pas, pas la force du vent. Des tours séparées peuvent rester debout si l'on souffle doucement.
- Les livres sont rigides, pareils, et ne glissent pas. En vrai, on s'arrête avant la limite, les bords sont ronds, le dos est plus lourd : ces écarts sont la dernière question de l'essai.
- Une vraie brique posée sur le côté garde ses plots d'un côté : le milieu de son poids n'est pas tout à fait au centre. À essayer.
- Le poids d'une pièce suit son volume (une pièce de toit : 65 %). Les vraies sont creuses : c'est proche, pas exact. Le jeu le dit aux parents.
- Une pièce qui dépasse de plus de la moitié doit tenir par deux plots au moins. La force d'un plot n'est pas mesurée : ni l'usure des pièces, ni un choc.
- La pomme pèse comme soixante briques de 2 × 4 (150 g à peu près). Que le pont à la brique jaune la porte en vrai n'a pas été essayé ici.

## Une brique en morceaux (ticket H28, 29 décembre 2026)

- Le mot « fraction » : du bas latin *fractio*, « action de briser », de *frangere*, « briser » ; même famille que fracture et fragile (Dictionnaire de l'Académie française, 9e édition, article A9F1478 ; lu dans l'extrait de la recherche).
- Les façons de couvrir, les défis et les nombres dits : comptés en les essayant tous, `outils/preuves-part.js`.
- Pas encore essayé avec un enfant ni de vraies briques.

## La maison à moitié (ticket H28, 29 décembre 2026)

- Les reflets, plot par plot, et les nombres de rangs (16, puis 4) : `outils/preuves-miroir.js`.
- Le mot AMBULANCE retourné sur l'avant des véhicules, lu dans le rétroviseur : usage courant. Le jeu dit « beaucoup d'ambulances », pas toutes.
- Pas encore essayé avec de vraies briques et un vrai miroir.

## La planche que l'on lève (ticket H28, 29 décembre 2026)

- Le poids s'annule quand une brique glisse, et la pile ne bascule pas avant : `outils/preuves-pente.js` (loi du frottement sec : ce qui retient est proportionnel à l'appui). C'est une loi approchée ; la vraie table la vérifie.
- Le nombre de livres du jeu (planche lisse, tissu) est choisi pour l'image. Le jeu ne dit jamais ce que retient la planche de l'enfant : il la lui fait mesurer.
- Un tas de grains garde la même pente (l'angle de repos) ; le sable sur la glace accroche, le sel fait fondre : faits courants, à relire dans une source ouverte en entier.
