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
- [ ] Des niveaux difficiles dans les jeux hors école qui n'en ont pas (environ 45), quelques-uns par séance. Faits : horloge, grammaire, hasard, lecture, solfège, échecs, formes, carte au trésor, engrenages, planètes, circuits, ponts, lumière, matière, météo, microscope, santé, cuisine, métiers, potager, corps humain, aéroport, métro, moulin à mots, ferme, poste, route, internet.
- [ ] Plus de petits films animés d'explication
- [ ] Une place sur l'île en 3D pour L'école des langues
- [ ] Vers l'application : polices rangées dans le site, voix du système (`univers/APPLICATION.md`)

## Fait
- [x] 25 décembre : le dragon de jade, septième compagnon d'Académia : un œuf éclot dès trois amis, quatre formes (niveaux 1, 15, 30, 45), accessoires, geste d'attaque, 2D et 3D
- [x] 25 décembre : en 2D aussi, compagnons, Ombres et chefs redessinés avec leur poil et leurs écailles ; les noms des attaques tiennent dans leur bouton
- [x] 25 décembre : la vue 3D sur tablette, le héros va où l'on touche même si le doigt glisse, suit le doigt posé, et des flèches restent à l'écran
- [x] 25 décembre : en 3D, poils, écailles et petits gestes de vie pour toutes les créatures
- [x] 25 décembre : combats d'Académia, un geste animé par famille en deux forces (2D et 3D), et quatre moments tenus par l'enfant (guider, tendre, charger, sauter)
- [x] 25 décembre : le chinois dans L'école des langues, avec un dragon à quatre formes puis légendaire ; des évolutions pour les quatre amis

## Questions pour l'auteur
- Les 30 sons chinois de synthèse (`jeu-langues/outils/voix_zh/`) : connais-tu quelqu'un qui parle chinois pour les réécouter ? Conseil : les garder en attendant, une reconnaissance vocale les comprend (aucune oreille humaine ne les a vérifiés), et ne remplacer que ceux qui sonnent faux.
