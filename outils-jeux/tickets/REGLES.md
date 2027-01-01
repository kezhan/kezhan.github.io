# Les règles du travail

À lire une fois au début d’une séance, pas à chaque ticket.

## Travailler à plusieurs
Demande de l'auteur (27 décembre) : plusieurs sessions, de plusieurs comptes, travaillent sur ce dépôt ; chacune traite ses tickets sans gêner les autres. Le modèle est celui de ses autres dépôts : ce qui est pris se voit d'un coup d'œil, et la prise est poussée avant de travailler.
1. **Rien sans ticket.** `node outils-jeux/tickets.js`, choisir un ticket libre, puis `prendre A8 --qui="mon sujet" --touche=jeu-route`. L'outil écrit la prise sur ta branche et la pousse ; il lit celles de toutes les branches. Il refuse un ticket déjà pris ou déjà fini ailleurs.
2. **Un ticket, une branche partie de `origin/pre-prod`**, et un petit sujet. Plus la branche vit longtemps, plus la réunion est dure.
3. **Avant de toucher à un jeu** : `node outils-jeux/tickets.js qui jeu-route` dit quelles branches y ont du travail pas encore réuni. S'il y en a, on part de ce travail ou on choisit un autre ticket.
4. **Fichiers communs** (`joueurs/joueurs.js`, `ile-des-jeux/jeux.js`, `outils-jeux/tous.js`) : de petits changements, poussés vite, et annoncés par `--touche`.
5. **Pousser souvent.** Une branche muette depuis 24 heures ne tient plus son ticket : une autre session le reprend, après avoir regardé ce qui est fait.
6. **Finir** : `finir A8 "ce qui est fait, et le contrôle qui le prouve"`. La session n'écrit que ses propres fichiers. Celle qui réunit dans `pre-prod` lance ensuite `ranger`, qui met à jour ce sommaire et les renvois.
7. **On ne touche pas au ticket, à la branche ni aux fichiers en cours d'une autre session.** Une remarque s'écrit dans un nouveau ticket : `nouveau M "titre" "ce qui est demandé"`.
8. **La tablette d'abord** (demande de l'auteur, 31 décembre 2026) : les joueurs sont surtout sur tablette. Regarder chaque écran couché (1180 × 820) et debout (820 × 1180), au doigt, puis sur téléphone, qui doit marcher aussi.
Contrôle du système : `node outils-jeux/tickets.essai.js`.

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

## Les histoires, la théorie et la pratique
Demandes de l'auteur (27 décembre) :
- **L'histoire derrière.** Un mot ou un fait de tous les jours a souvent une petite histoire (septembre veut dire sept, et c'est le neuvième mois) : la raconter, en profondeur, et vérifiée. Une légende est dite comme une légende.
- **La théorie et la pratique.** L'idée du livre et l'expérience à faire en vrai vont ensemble : une notion mène à un essai avec ce qu'on a à la maison, un essai mène à la notion qui l'explique.
- **Tout se relie.** Un fait nouveau dit à quoi il ressemble et pourquoi, en une phrase : c'est le réseau des savoirs (`univers/`). Clair et rangé avant d'être grand.
- **Raconter.** Ce qu'on a appris se raconte à quelqu'un ; un parent valide, et les points arrivent.
- **Le graphisme avance par étapes.** On commence, on publie ce qui est juste et lisible, et une image pas assez belle devient un ticket `GR` au lieu de bloquer le jeu.

## Apprendre à réfléchir : le recul, la structure, l'efficacité
Demande de l'auteur (28 décembre). À prévoir dans chaque jeu créé ou repris, souvent, pas une fois pour l'exemple :
- **Prendre du recul.** Autour d'une chose, plusieurs petites histoires et non une seule : d'où vient le mot et ce qu'il veut dire dans sa langue, une date, un événement, ce que cela a changé. On pose d'abord la question à l'enfant ; après sa réponse, on va un cran plus loin et on explique l'effet derrière.
- **Structurer.** Commencer par une carte simple de l'ensemble (trois à cinq branches, un mot chacune), puis entrer dans le détail, et revenir à la carte. L'enfant sait toujours où il est ; plus grand, il construit la carte lui-même.
- **Le même principe pour construire.** Voir l'ensemble, relier, creuser : cela vaut aussi pour ranger et créer. Avant un nouveau jeu, regarder où il tient dans l'ensemble (`jeux/monde.js`, `outils-jeux/CARTE.md`). Le relier : son île, ses suites, si possible un fil, sa place dans l'univers. Puis une seule idée menée jusqu'au fond, plutôt que dix effleurées. S'il ne se relie à rien, ou répète un jeu qui existe, enrichir celui-là.
- **Relier, puis approfondir.** Vaut pour toutes les matières. La géographie part de la carte du monde, l'histoire du ruban des grandes époques, la physique et la chimie de leur carte ; ensuite les liens : un pays et son histoire, la physique et la chimie, les deux et les mathématiques. Puis on creuse : sur n'importe quel sujet, il y a toujours un « et pourquoi ? » de plus.
- **Être efficace.** Montrer le chemin court et pourquoi il marche : 9 × 8, c'est 10 × 8, moins 8. Faire comparer deux méthodes, et laisser choisir. Comprendre un truc vaut mieux que l'apprendre par cœur.
- **Montrer, puis dire.** Aux plus jeunes, on montre seulement. Plus tard, on le dit de temps en temps, en une phrase (« Tu as regardé l'ensemble avant le détail : fais pareil la prochaine fois »), pour que l'enfant le refasse seul devant un autre problème.

## Le style commun : le cahier
`cahier/cahier.css` et `cahier/cahier.js` (guide : `cahier/index.html`) : les lettres, les tailles, les papiers, les encres et une couleur par matière, de la maternelle à l'adulte. Tout nouveau jeu en part ; un jeu repris y passe quand on y touche. Contrôle : `node cahier/verifier.js`.

## La vie privée
Le site et ce dossier sont publics : rien sur les enfants de l'auteur (prénom, âge, école, club, horaires, photo). On écrit « un enfant qui fait du karaté », jamais de qui il s'agit.

## Les personnages et les objets en 3D
Chercher d'abord ce qui existe, en domaine public (CC0), avant de modeler soi-même ; vérifier la licence de chaque lot et la noter dans `outils-jeux/sources.md`. Le style est celui des petits : grosse tête, formes rondes, couleurs franches (KayKit, Kenney). Pas d'humains réalistes : l'essai a déplu. Les héros se chargent par `joueurs/heros3d.js`.

## Les séries difficiles
Le plan de la semaine (mis au propre le 26 décembre, à la demande de l'auteur). On suit l'ordre ; une ligne = un résultat visible, publié et vérifié.
Une série difficile, c'est : 8 à 11 missions pour les 9-12 ans, un niveau qui suit l'enfant, un escalier « Plus facile / Plus difficile », et un vérificateur qui refait les comptes. Modèles à copier : `jeu-internet/grands.js` (jeu à données), `jeu-route/grands.js` (jeu à scènes).

Séries difficiles déjà faites : horloge, grammaire, hasard, lecture, solfège, échecs, formes, carte au trésor, engrenages, planètes, circuits, ponts, lumière, matière, météo, microscope, santé, cuisine, métiers, potager, corps humain, aéroport, métro, moulin à mots, abeilles, ferme, poste, route, internet, histoires, pixel, gardiens, forêt, olympiades, maison, émotions, pompiers, rythmes, mélodies, studio, couleurs, artistes, dessin, ludothèque, cubes, globe, fusée, corps, volcan, océan, dinosaures, Égypte, château, chantier.

Académia : la réponse est l’attaque, l’enfant la fabrique (`academia/js/question_gestes.js`).

## Où l'on va
À terme, ce site devient une application qui réunit tout pour l'enfant et ses parents : apprendre, jouer, gagner des points en aidant dans la vraie vie, les dépenser, garder l'historique. Plusieurs enfants sur le même appareil : on change de joueur d'un geste, partout. Tout s'exporte et s'importe dans un seul fichier (`joueurs/sauvegarde.js`) : une nouvelle clé de mémoire y est prise d'office.
