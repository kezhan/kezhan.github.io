# Les règles du travail

À lire une fois au début d’une séance, pas à chaque ticket.

## Le but (dit par l’auteur, 26 décembre 2026)
Réconcilier la vraie vie, l'apprentissage et les jeux. Il y a trop de jeux dont on ne sait pas s'ils servent à quelque chose, et les parents n'ont pas confiance. Ici, chaque jeu suit un programme, et c'est le programme officiel : l'enfant joue, il apprend en jouant, et le parent voit si le programme est satisfait. Les contrôles existent aussi, parce qu'ils existent dans la vraie vie : une note, un chrono si l'on veut. Comme Khan Academy, mais avec de vrais jeux, plus d'interaction et de la 3D plutôt qu'un tableau noir.

## Le programme officiel d’abord
La règle : on ne crée plus de jeu « au hasard ». On part du texte officiel, ligne par ligne ; chaque ligne mène à une mission précise, et chaque nouvelle mission cite sa ligne (pays, texte, classe). Jamais de mémoire : une ligne qu'on n'a pas lue reste « non vérifiée ». Départ : `joueurs/programmes.js` et `outils-jeux/sources.md`, faits d'après des extraits seulement.
Le cahier de l'école (`jeu-programme`) porte tout : un fichier par classe et par matière dans `programmes/`, chaque ligne recopiée mot pour mot du texte officiel (contrôlé par `outils/lignes.js`), une mission de cinq questions par ligne (`exos.js`) et un essai à faire en vrai. Une ligne pareille dans un autre pays reprend le même exercice.

## Au-delà du programme : la culture et le cœur
Demande de l'auteur (26 décembre) : aller plus loin que le programme. Culture, musique, logique, mathématiques, empathie, et les œuvres les plus importantes, avec des citations qui font réfléchir.
- Ce qui n'est pas dans un programme le dit clairement au parent : « culture, au-delà du programme ».
- Une citation, une date, un auteur se vérifient dans une source ; sans source, on ne l'écrit pas. Images, textes et musiques : domaine public ou notre propre création.
- Philosophie et empathie : pas de note, pas de point enlevé, plusieurs réponses peuvent être bonnes.
- Le monde entier, pas un seul pays.

## La vie privée
Le site et ce dossier sont publics : rien sur les enfants de l'auteur (prénom, âge, école, club, horaires, photo). On écrit « un enfant qui fait du karaté », jamais de qui il s'agit.

## Les personnages et les objets en 3D
Chercher d'abord ce qui existe, en domaine public (CC0), avant de modeler soi-même ; vérifier la licence de chaque lot et la noter dans `outils-jeux/sources.md`. Le style est celui des petits : grosse tête, formes rondes, couleurs franches (KayKit, Kenney). Pas d'humains réalistes : l'essai a déplu. Les héros se chargent par `joueurs/heros3d.js`.

## Les séries difficiles
Le plan de la semaine (mis au propre le 26 décembre, à la demande de l'auteur). On suit l'ordre ; une ligne = un résultat visible, publié et vérifié.
Une série difficile, c'est : 8 à 11 missions pour les 9-12 ans, un niveau qui suit l'enfant, un escalier « Plus facile / Plus difficile », et un vérificateur qui refait les comptes. Modèles à copier : `jeu-internet/grands.js` (jeu à données), `jeu-route/grands.js` (jeu à scènes).

Séries difficiles déjà faites : horloge, grammaire, hasard, lecture, solfège, échecs, formes, carte au trésor, engrenages, planètes, circuits, ponts, lumière, matière, météo, microscope, santé, cuisine, métiers, potager, corps humain, aéroport, métro, moulin à mots, ferme, poste, route, internet, histoires, pixel, gardiens, forêt, olympiades, maison, émotions, pompiers, rythmes, mélodies, studio, couleurs, artistes, dessin, ludothèque, cubes, globe, fusée, corps, volcan, océan, dinosaures, Égypte, château, chantier.

Académia : la réponse est l’attaque, l’enfant la fabrique (`academia/js/question_gestes.js`).

## Où l'on va
À terme, ce site devient une application qui réunit tout pour l'enfant et ses parents : apprendre, jouer, gagner des points en aidant dans la vraie vie, les dépenser, garder l'historique. Plusieurs enfants sur le même appareil : on change de joueur d'un geste, partout. Tout s'exporte et s'importe dans un seul fichier (`joueurs/sauvegarde.js`) : une nouvelle clé de mémoire y est prise d'office.
