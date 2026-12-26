# La liste des améliorations

Une séance prend la première ligne non cochée, la finit, la vérifie, la publie, la coche. Une seule à la fois.
Pause et reprise : la session de coordination, ou l'auteur du site, le dit ; en pause, on ne commence rien.

## 0. Des combats où l'on apprend (demandé le 25 décembre, à faire en premier)
La réponse est l'attaque : l'enfant la fabrique, et elle vole jusqu'à l'Ombre (`academia/js/question_gestes.js`).

- [x] Maths : composer un nombre (cubes, dizaines, centaines), sauter sur la droite des nombres, couper et remplir des fractions
- [x] Langues : écrire le mot entendu avec son article, ranger les mots d'une phrase
- [x] Une première erreur donne un indice et un deuxième essai ; la notion revient plus tard
- [x] Sciences et logique : levier, balance, soleil et ombre, températures de l'eau, circuit, classement par déduction, suites à continuer (`academia/js/question_experiences.js`)
- [x] D'autres expériences : flotte ou coule, la chaîne alimentaire, les phases de la Lune, les planètes à placer
- [x] Le bouclier : renvoyer les affirmations fausses (calculs, mots, phrases) ou estimer un résultat (`academia/js/question_parades.js`)
- [x] Les six chefs : un combat en trois temps, qui finit par une épreuve propre à chaque maison (`academia/js/question_chefs.js`)
- [x] Une épreuve du chef pour les moins de 6 ans, sans rien à lire
- [x] Une deuxième épreuve par chef, tirée en alternance (`academia/js/question_chefs2.js`)
- [x] Le combo : une chaîne de trois questions d'une même famille, où chaque réponse aide la suivante (`academia/js/combo_famille.js`)

## 1. Combats d'Académia (demandé le 25 décembre)
- [x] Un geste animé par attaque : élan, coup, impact, retour, avec un effet propre à l'élément
- [x] De temps en temps, l'enfant contrôle le geste : viser, toucher au bon moment, tracer une forme, charger l'énergie. Jamais bloquant, toujours possible sans
- [x] Fluidité et mouvement réduit des combats, mesurés en simulation (en 3D, un appareil lent redessine les créatures une image sur deux). À confirmer sur une vraie tablette

## 2. Créatures d'Académia (demandé le 25 décembre)
Trois créatures menées jusqu'au bout d'abord (Léiwchen, Bärli, Plumix), vues sur téléphone, puis les autres par petits lots. Le jeu reste fluide.

- [x] Matière plus fine : poils, plumes, écailles, pierre, avec du relief et des reflets, sur les 18 compagnons (`outils3d/creatures*.py`, `js/jeu3d/creatures3d.js`)
- [x] Petits mouvements vivants au repos : respiration, clignements, oreilles, queue, regard qui suit, reniflement, étirement ; propres à chaque famille
- [x] Mêmes détails pour les Ombres et les six chefs ; le Roi, le Vizir, l'Esprit, le Gardien et Néantik ont chacun leur matière (`MATIERES` dans `js/jeu3d/pelage3d.js`)
- [x] Le dragon chinois (`creatures_long.py`) comme septième compagnon d'Académia, avec ses quatre formes
- [x] 25 décembre : une quatrième forme (niveau 45) pour les six autres familles : Dodécamat, Plumoon, Sternbär, Sonneléiw, Pégastral, Saisonor ; chacune apprend un mot ou une notion en évoluant
- [x] 25 décembre : tous les dessins 2D à poil refaits (couleurs plus chaudes, touffes nettes)

## 3. L'école des langues
- [x] 25 décembre : 114 vraies phrases de lod.lu, dites par ses voix (`jeu-langues/outils/phrases_lod.json`, puis `phrases_lod.js`) : reconnaître un mot, comprendre la phrase, entendre un calcul ; une leçon « De vraies phrases » sur le chemin
- [x] 25 décembre : petites histoires à écouter, puis des questions (`jeu-langues/histoires.js`) : 8 pour le luxembourgeois avec les vraies phrases de lod.lu, 8 pour l'allemand, l'anglais et le chinois avec les phrases du cours
- [x] 25 décembre : les amis en 3D dans la leçon, à la fin et dans l'évolution (`jeu-langues/ami3d.js`, modèles d'Académia) : ils parlent, sautent de joie, cherchent ; une quatrième forme à treize chapitres ; un bouton pour revenir au dessin. Fluidité à confirmer sur une vraie tablette
- [ ] Faire réécouter les 30 sons chinois de synthèse par quelqu'un qui parle chinois

## 4. Les autres jeux
Le plan de la semaine (mis au propre le 26 décembre, à la demande de l'auteur). On suit l'ordre ; une ligne = un résultat visible, publié et vérifié.
Une série difficile, c'est : 8 à 11 missions pour les 9-12 ans, un niveau qui suit l'enfant, un escalier « Plus facile / Plus difficile », et un vérificateur qui refait les comptes. Modèles à copier : `jeu-internet/grands.js` (jeu à données), `jeu-route/grands.js` (jeu à scènes).

Séries difficiles déjà faites : horloge, grammaire, hasard, lecture, solfège, échecs, formes, carte au trésor, engrenages, planètes, circuits, ponts, lumière, matière, météo, microscope, santé, cuisine, métiers, potager, corps humain, aéroport, métro, moulin à mots, ferme, poste, route, internet, histoires, pixel, gardiens, forêt, olympiades, maison, émotions, pompiers, rythmes, mélodies, studio, couleurs, artistes, dessin, ludothèque, cubes, globe, fusée, corps, volcan, océan, dinosaures, Égypte, château, chantier.

### Ce que nous voulons (dit par l'auteur le 26 décembre 2026)
Réconcilier la vraie vie, l'apprentissage et les jeux. Il y a trop de jeux dont on ne sait pas s'ils servent à quelque chose, et les parents n'ont pas confiance. Ici, chaque jeu suit un programme, et c'est le programme officiel : l'enfant joue, il apprend en jouant, et le parent voit si le programme est satisfait. Les contrôles existent aussi, parce qu'ils existent dans la vraie vie : une note, un chrono si l'on veut. Comme Khan Academy, mais avec de vrais jeux, plus d'interaction et de la 3D plutôt qu'un tableau noir.

### P. Les programmes officiels d'abord (demande de l'auteur, 26 décembre) : passe avant tout le reste
La règle : on ne crée plus de jeu « au hasard ». On part du texte officiel, ligne par ligne ; chaque ligne mène à une mission précise, et chaque nouvelle mission cite sa ligne (pays, texte, classe). Jamais de mémoire : une ligne qu'on n'a pas lue reste « non vérifiée ». Départ : `joueurs/programmes.js` et `outils-jeux/sources.md`, faits d'après des extraits seulement.
Le cahier de l'école (`jeu-programme`) porte tout : un fichier par classe et par matière dans `programmes/`, chaque ligne recopiée mot pour mot du texte officiel (contrôlé par `outils/lignes.js`), une mission de cinq questions par ligne (`exos.js`) et un essai à faire en vrai. Une ligne pareille dans un autre pays reprend le même exercice.
- [x] P1. France, CP, mathématiques : 69 lignes sur 69, lues dans le PDF officiel entier
- [x] X1. Le contrôle dans le cahier : dix questions, un essai, une note, la correction ; avec ou sans chrono ; par partie, ou le grand contrôle
- [x] X2. Pour les parents : le programme officiel ligne par ligne, ce qui est réussi en jouant et ce qui est su au contrôle, sans aide
- [ ] X3. Khan Academy en français : pour une ligne difficile, proposer sa vidéo (un lien ou le lecteur, jamais une copie ; vérifier chaque vidéo et l'accord des parents déjà en place), et une explication à manipuler dans nos jeux
- [ ] K1. (demande de l'auteur) La carte des notions : une même idée revue de plus en plus profondément. Un seul fichier de données (`savoirs/notions.js`) : chaque case est une notion à un niveau (maternelle, CP, CE, CM, collège, lycée, après le bac), avec « on en a besoin pour » et « on la revoit plus tard dans ». Première colonne complète : l'addition, de « je réunis deux paquets » aux nombres relatifs, fractions, vecteurs, polynômes, matrices, puis loi de composition, groupe, anneau, espace vectoriel. Chaque case : une phrase simple, une petite animation à manipuler, la ligne officielle quand le texte a été lu (sinon « non vérifié »), et le jeu
- [ ] K2. Dans la même carte : la multiplication, les fractions, la mesure (longueur, aire, intégrale), les figures et les symétries, le hasard, les suites et les fonctions, une notion par carte publiée
- [ ] K3. Le graphisme suit le niveau : animaux et décors pour les petits ; plus sobre au collège ; au lycée et après, fond uni, courbes et vecteurs animés à la manière de 3Blue1Brown (nos propres animations, ou Manim, sous licence MIT). Le niveau suit l'élève, jamais son âge écrit à l'écran
- [ ] P0. (demande de l'auteur, à faire en premier) Relier tous les jeux déjà faits au programme, même quand il ne les cite pas : construire avec des cubes, c'est reconnaître des formes et des solides, se repérer. Un seul programme pour tout le site : chaque jeu dit quelles lignes il travaille et ce que l'enfant y apprend, chaque ligne du cahier mène à ses jeux. Les jeux restent créatifs ; ne pas forcer un lien qui n'existe pas
- [ ] P2. France, CE1, mathématiques (même PDF)
- [ ] P3. France, CE2, mathématiques (même PDF)
- [ ] P4. France, grande section de maternelle, mathématiques (programme de cycle 1), puis CM1 et CM2 (cycle 3)
- [ ] P6. Le choix du pays et de la classe dans le cahier ; la classe proposée suit le niveau de l'enfant
- [ ] P7. Luxembourg (plan d'études 2026) et Angleterre (National Curriculum) : mathématiques, en reprenant les exercices déjà faits. Chine : le site du ministère ne répond pas d'ici, trouver le texte entier ailleurs
- [ ] P8. Français, CP puis CE1 et CE2
- [ ] P9. Sciences (BO n° 24 du 11 juin 2026), puis histoire-géographie (BO n° 22 du 28 mai 2026), cycles 2 et 3
- [ ] P10. Corriger `joueurs/programmes.js` et `sources.md` avec les textes maintenant lus en entier
- [ ] P5. Safari, Abeilles et Sentier (partie C) : choisir d'abord les lignes du programme, écrire la série ensuite

**Et dans la vraie vie (demande de l'auteur, 26 décembre).** Chaque ligne du programme mène à trois choses : une mission à l'écran, un essai à faire en vrai, et un jouet qui aide.
- [x] V1. « Essaie en vrai » : après une mission du cahier, l'enfant essaie, dit s'il avait deviné, et le parent valide dans son espace (10 points la première fois, 5 ensuite). Rien ne bouge avant son oui
- [x] V4. « Mes vœux » (demande de l'auteur) : plusieurs vœux à la fois, chacun avec son symbole ; le parent aide à écrire, donne les points et le jour (Noël, anniversaire). Assez de points ne suffit pas : il faut aussi que le jour soit venu
- [ ] V2. « Nos jouets », dans l'espace des parents : cocher les jouets de la maison (la liste reste dans ce navigateur, rien n'est envoyé) ; les essais proposés se servent d'abord de ceux-là
- [ ] V3. « Quoi acheter ? », pour les parents seulement, jamais montré à l'enfant : pour une ligne du programme mal couverte, un genre de jouet et ce qu'il apprend, d'abord une solution gratuite, sans publicité ni lien payant
- Question à l'auteur : quels jouets avez-vous déjà ? (Conseil : une simple liste suffit, les noms des boîtes sont parfaits.)

### A. Les jeux où l'on apprend le plus (séries difficiles)
- [x] 26 décembre : Histoires : textes plus longs, ce qui n'est pas dit, l'ordre des causes, le sens d'un mot par la phrase
- [x] 26 décembre : Pixel : coordonnées négatives, rotations, images codées en binaire, agrandir et réduire
- [x] 26 décembre : Gardiens (nature) : kWh, eau, bilan d'une semaine, choisir avec un budget
- [x] 26 décembre : Gardiens, la ville en 3D (`jeu-gardiens/ville3d.js`) : elle change à chaque mission, le personnage va où l’on touche, la bulle jaune ouvre la mission, bouton 2D/3D (demande de l’auteur)
- [x] 26 décembre : Forêt : réseaux alimentaires, clés de détermination (arbres, animaux), âge d'un arbre, traces mesurées ; son vérificateur recalcule 400 tirages par enquête
- [x] Olympiades : moyennes, temps au centième, graphiques, classements
- [x] Maison : planning, budget, recettes à changer d'échelle, étiquettes de lavage
- [x] Émotions : émotions mêlées, points de vue, trouver un accord
- [x] Pompiers : lire un plan d'évacuation, triangle du feu, les bons numéros, premiers gestes

### B. La musique et les arts (séries difficiles)
- [x] 26 décembre : Rythmes : contretemps, triolets, mesures à 3 et 6 temps
- [x] 26 décembre : Mélodies : intervalles, accords majeurs et mineurs, dictée de cinq notes
- [x] Studio : images par seconde, trajectoires, montage
- [x] Couleurs : codes rouge-vert-bleu, complémentaires, contrastes
- [x] Artistes : point de fuite, horizon, proportions, mise au carreau, ombres portées, valeurs, règle des tiers
- [x] Dessin : perspective, proportions, ombres
- [x] Ludothèque : des adversaires plus forts et des problèmes à résoudre

### C. Les mondes en 3D (séries difficiles), et la vue fluide sur tablette
- [x] Cubes : plans à chiffres, volumes, dés à plier, cube peint, maisons avec le moins ou le plus de cubes
- [x] Globe : fuseaux horaires et coordonnées
- [x] Fusée : gravité et orbites
- [x] Corps : mesures et enchaînements de causes
- [x] Volcan : mesures et enchaînements de causes
- [x] Océan : mesures et enchaînements de causes
- [x] Dinos : mesures et frises du temps
- [x] Égypte : numération égyptienne, mesures de la pyramide
- [x] Château : plans à l'échelle, mesures et causes
- [x] Chantier : machines simples, leviers et poulies
- [ ] Safari : enquêtes, comptages, calculs plus durs
- [ ] Abeilles : enquêtes, comptages, calculs plus durs
- [ ] Sentier : enquêtes, comptages, calculs plus durs
(Une carte par jeu : on découpe la ligne au moment de la commencer.)

### D. Ce que l'on voit partout
- [x] 26 décembre : au début, on choisit son personnage, son âge (le départ) et son niveau de début (plus facile, comme mon âge, plus difficile) ; sans joueur, chaque jeu à portes n'a qu'un bouton « Jouer » qui y mène (demande de l'auteur ; robot `joueurs/outils/debut.js`)
- [ ] Des petits films animés d'explication, trois d'abord : les fractions, la retenue, le jour et la nuit ; puis un par grande notion
- [ ] Une place sur l'île en 3D pour L'école des langues
- [x] Demandé par l’auteur le 26/12 : des points pour les tâches de la vraie vie et l’escalade, une boutique, « Mes comptes » pour l’enfant (joueurs/missions.js ; robot : joueurs/outils/missions.js)
- [ ] Retirer « 4 ans » et « 7 ans » des descriptions de pages qui les montrent encore (une seule passe, tous les jeux)

### E. Vers l'application (`univers/APPLICATION.md`)
- [ ] Ranger la police Baloo 2 dans le site : plus rien à télécharger ailleurs
- [ ] Jouer sans connexion : vérifier les jeux un par un, réseau coupé
- [ ] La voix du système, avec un repli quand il n'y en a pas

### F. Plus tard : les jeux de Noël
- [ ] Flocons, Marché de Noël, Orchestre, Tournée du traîneau : leurs séries difficiles attendront l'automne, ils ne servent plus avant décembre

## Fait
- [x] 25 décembre : le dragon de jade, septième compagnon d'Académia : un œuf éclot dès trois amis, quatre formes (niveaux 1, 15, 30, 45), accessoires, geste d'attaque, 2D et 3D
- [x] 25 décembre : en 2D aussi, compagnons, Ombres et chefs redessinés avec leur poil et leurs écailles ; les noms des attaques tiennent dans leur bouton
- [x] 25 décembre : la vue 3D sur tablette, le héros va où l'on touche même si le doigt glisse, suit le doigt posé, et des flèches restent à l'écran
- [x] 25 décembre : en 3D, poils, écailles et petits gestes de vie pour toutes les créatures
- [x] 25 décembre : combats d'Académia, un geste animé par famille en deux forces (2D et 3D), et quatre moments tenus par l'enfant (guider, tendre, charger, sauter)
- [x] 25 décembre : le chinois dans L'école des langues, avec un dragon à quatre formes puis légendaire ; des évolutions pour les quatre amis

## Questions pour l'auteur
- Les 30 sons chinois de synthèse (`jeu-langues/outils/voix_zh/`) : connais-tu quelqu'un qui parle chinois pour les réécouter ? Conseil : les garder en attendant, une reconnaissance vocale les comprend (aucune oreille humaine ne les a vérifiés), et ne remplacer que ceux qui sonnent faux.
- Le plan ci-dessus : l'ordre te va-t-il ? Conseil : A d'abord (ce qui sert le plus à l'école), puis D, plus visible, en alternance avec B et C. Sans réponse, on suit l'ordre écrit.
- Une vraie tablette : peux-tu ouvrir un jeu en 3D sur la tienne et dire si c'est fluide ? Conseil : essayer Académia et le Sentier, où les personnages bougent le plus.
