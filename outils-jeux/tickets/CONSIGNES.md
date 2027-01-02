# Les consignes

Plusieurs comptes travaillent sur ce projet, et aucun n'est indispensable : tout est dans Git, versionné. Un compte peut disparaître à tout moment sans rien emporter, un autre reprend le même [rôle](roles/LISEZ-MOI.md). Une session lit `CLAUDE.md`, puis [REGLES](REGLES.md) (les tickets et la façon de concevoir), puis cette page (ce que veut l'auteur) ; [SAVOIR](SAVOIR.md) dit le métier.

Certains postes préparent leur travail dans un autre dépôt, puis le publient ici. Celui-ci est public et ne dit donc pas tout. Les tickets se prennent quand même ici : c'est ce qui évite que deux postes touchent au même jeu, et c'est l'histoire du projet (`FAIT.md`).

## Où est quoi
- Tout ce que l'auteur a demandé, et où cela en est : [DEMANDES](DEMANDES.md). La liste des tickets : `node outils-jeux/tickets.js`.
- D'où vient chaque fait, chaque image, chaque modèle 3D, et sa licence : `outils-jeux/sources.md`.
- La carte des jeux et ce qui se ressemble : `outils-jeux/CARTE.md`. Les images à refaire avec Gemini : `outils-jeux/images-gemini.md`.
- Les idées et réflexions de l'auteur, datées, reformulées et sans rien de personnel : [creation](../../creation/LISEZ-MOI.md). Ce qui parle aux parents va aussi dans `joueurs/pourquoi.html`.

## Les consignes permanentes de l'auteur
- **Answer the author in English, always, even when they write in French** (28 December); think in English too, it saves tokens. Simple and brief. Tickets and notes may be written in English. The games themselves become bilingual, French and English (see DEMANDES): never remove the French.
- Continuer sans attendre, sauf si l'auteur ou sa session de coordination dit « stop » ou « pause » ; alors pousser ce qui marche, noter où l'on en est dans le ticket, s'arrêter.
- L'auteur autorise la publication sur le site public sans lui demander, une fois tout vérifié, mais rarement (28 décembre) : tout va d'abord dans `pre-prod`, et `pre-prod` va dans `master` deux fois par jour au plus ([V6](V6.md)). Pas de pull request sans demande, jamais de force-push, jamais d'historique réécrit.
- Une demande s'écrit d'abord dans DEMANDES, avec son ticket, puis se traite ; elle passe avant la liste.
- Rester sobre en tokens : pas d'agents ni de sessions en plus sans demande.
- Pas de « 4 ans » ni « 7 ans » à l'écran : des niveaux, du très simple au difficile, qui suivent l'enfant. Aucun badge, aucun progrès supprimé.
- Dans chaque jeu, l'histoire d'abord : une entrée pour la maternelle (sans lire, sans nombre), puis le primaire, si possible année par année. Le collège et le lycée ne pressent pas. Le tableau : [K52](K52.md).
- Rien n'est fermé : jamais « il faut d'abord ». On entre tout de suite, on pose les questions tout de suite.
- Le jeu n’est jamais une contrainte (29 décembre) : il aide l’enfant à découvrir. Apprendre reste le plus important, mais caché dans de vrais lieux et de vraies choses, pas annoncé comme une leçon. Un programme ou un rappel est une invitation, réglée par le parent.
- Les combats sont entre personnages, avec des questions. Les personnes ne changent pas de nom : elles gagnent des trésors ; les objets, eux, évoluent vers un but.
- Ce qui se fait en vrai et demande une aide dit « à faire avec un grand ».
- Sur un téléphone tenu debout, le jeu remplit l'écran : ni grand vide, ni tout coincé en bas.
- Le luxembourgeois : jamais la voix de l'appareil, seulement les sons de lod.lu.
- Un programme scolaire, une citation, une date : jamais de mémoire, toujours une source lue.
- Dessins et photos de l'enfant restent sur l'appareil. Le code du parent n'est gardé qu'en empreinte, dans `joueurs/parents.js` : ne pas changer la vraie.

## Vérifier et publier
1. Le `verifier.js` du jeu touché et son robot dans `outils/`. Les robots appellent un serveur local ; leur première ligne dit le port.
2. `node outils-jeux/fumee.js` (toutes les pages), `node outils-jeux/petits-ecrans.js jeu-x --taille=390x844 --captures=DOSSIER`, `node joueurs/verifier.js`, et ceux de `univers`, `cartes`, `ile-des-jeux`, `jeux` si on y a touché. Regarder les captures avant de publier ; `node outils-jeux/mosaique.js sortie.png 4 300 *.png` les met côte à côte.
   Une page nouvelle prend ses polices dans le site : `<link rel="stylesheet" href="../polices/polices.css">`, jamais chez Google ni ailleurs. `node outils-jeux/polices.js` le contrôle (une seconde ; `--pages=jeu-x` ouvre les pages).
3. Pas plus de trois ou quatre robots 3D à la fois.
4. Un fichier js ou css changé : augmenter son `?v=` dans la page. Académia : lancer `python3 outils3d/version.py` depuis `academia/`. Une liste `jeux:` de `jeu-notions` changée : `node cartes/outils/cartes-des-jeux.js`.
5. Tout committer, puis `bash outils-jeux/publier.sh` : il réunit `pre-prod` et `master`, et pousse `pre-prod` ; rien ne part en ligne. La session qui coordonne met en ligne avec `publier.sh en-ligne`, qui attend le déploiement et compare avec le site. Sur un conflit dans `sources.md` ou DEMANDES, garder les deux côtés ; sur les fichiers fabriqués d'Académia, prendre les leurs et relancer `version.py`. Si GitHub répond « No artifacts named github-pages », c'est une panne de leur côté : ne pas relancer l'étape (l'archive serait en double et l'échec certain), mais publier le prochain vrai commit, ou lancer « Deploy static content to Pages » à la main dans l'onglet Actions.

## Où en est le chantier (28 décembre)
- Toutes les demandes de l'auteur ont été traitées au moins une fois ; ce qui attend est dit ligne par ligne dans DEMANDES. Les deux dernières : l'application (installable, sans réseau ; [MAGASINS](MAGASINS.md) pour la suite) et le graphisme qui suit le niveau.
- Rien n'a été essayé sur une vraie tablette, ni installé sur un vrai Android ou iPad.
- Pour la suite, dans l'ordre : D5 et D6 (avec une tablette), E4 et les tickets GR (avec Gemini), puis les autres tickets libres.
- Les branches `claude/jeu-…`, `claude/qualite-…` et `claude/fusion-…` sont celles d'anciennes sessions : leur travail utile est en principe déjà réuni. Regarder ce qu'elles ont de plus avant de les réunir ou de les laisser ; n'en effacer aucune sans l'accord de l'auteur.

## Questions posées à l'auteur, encore sans réponse
- La mesure d'audience (Google Analytics) est aussi sur les pages des enfants : la retirer des jeux, en la gardant sur le reste du site ? À décider avant tout magasin d'applications.
- « Des cartes plus grandes » : les lieux où l'on marche, ou les cartes à collectionner ?
- Sur une vraie tablette : la 3D et la marche en 2D sont-elles fluides ? L'écran reste-t-il allumé pendant « En vrai » ? Faut-il y ôter aussi les flèches ?
- Avec un vrai appareil photo : les coins de la feuille sont-ils bien trouvés ?
- À l'oreille : la voix de « Les sons », les voyelles chantées, les notes graves, la voix du phonographe sont-elles bonnes ?
- Quels jouets sont à la maison, le nom exact de la boîte Lego, et quel instrument ? La réponse ne s'écrit pas ici si elle dit quelque chose des enfants.
- « Toutes les matières » (`univers/grandes-cartes.html`) : montrer à un enfant la maison des maths, la frise et l'escalier du calcul sans rien lire. Qu'est-ce que c'est ? Y a-t-il un ordre ? Par où commencerait-il ? Des agents ont bien répondu, aucun enfant n'a encore essayé. Sa réponse ne s'écrit ici que si elle ne dit rien de lui.

## Ce qui n'est pas ici, exprès
Rien sur les enfants ni sur l'auteur : ce dépôt est public.
