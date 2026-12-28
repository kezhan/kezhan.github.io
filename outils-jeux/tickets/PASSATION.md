# La passation

Demande de l'auteur (28 décembre) : le compte qui a mené ce chantier va fermer. Tout ce qu'il savait est ici ou dans les fichiers cités ; rien ne doit dépendre d'un compte. Une session qui reprend lit `CLAUDE.md`, puis [REGLES](REGLES.md), puis cette page ; [SAVOIR](SAVOIR.md) dit le métier : comment le site tient, les outils, les pièges, ce qui plaît.

## Où est quoi
- Tout ce que l'auteur a demandé, et où cela en est : [DEMANDES](DEMANDES.md). La liste des tickets : `node outils-jeux/tickets.js`.
- D'où vient chaque fait, chaque image, chaque modèle 3D, et sa licence : `outils-jeux/sources.md`.
- La carte des jeux et ce qui se ressemble : `outils-jeux/CARTE.md`. Les images à refaire avec Gemini : `outils-jeux/images-gemini.md`.

## Les consignes permanentes de l'auteur
- Répondre en français, simplement et brièvement. Continuer sans attendre, sauf si l'auteur ou sa session de coordination dit « stop » ou « pause » ; alors pousser ce qui marche, noter où l'on en est dans le ticket, s'arrêter.
- L'auteur autorise la publication directe sur le site public (`master`), une fois tout vérifié. Pas de pull request sans demande, jamais de force-push, jamais d'historique réécrit.
- Une demande s'écrit d'abord dans DEMANDES, avec son ticket, puis se traite ; elle passe avant la liste.
- Rester sobre en tokens : pas d'agents ni de sessions en plus sans demande.
- Pas de « 4 ans » ni « 7 ans » à l'écran : des niveaux, du très simple au difficile, qui suivent l'enfant. Aucun badge, aucun progrès supprimé.
- Rien n'est fermé : jamais « il faut d'abord ». On entre tout de suite, on pose les questions tout de suite.
- Les combats sont entre personnages, avec des questions. Les personnes ne changent pas de nom : elles gagnent des trésors ; les objets, eux, évoluent vers un but.
- Ce qui se fait en vrai et demande une aide dit « à faire avec un grand ».
- Sur un téléphone tenu debout, le jeu remplit l'écran : ni grand vide, ni tout coincé en bas.
- Le luxembourgeois : jamais la voix de l'appareil, seulement les sons de lod.lu.
- Un programme scolaire, une citation, une date : jamais de mémoire, toujours une source lue.
- Dessins et photos de l'enfant restent sur l'appareil. Le code du parent n'est gardé qu'en empreinte, dans `joueurs/parents.js` : ne pas changer la vraie.

## Vérifier et publier
1. Le `verifier.js` du jeu touché et son robot dans `outils/`. Les robots appellent un serveur local ; leur première ligne dit le port.
2. `node outils-jeux/fumee.js` (toutes les pages), `node outils-jeux/petits-ecrans.js jeu-x --taille=390x844 --captures=DOSSIER`, `node joueurs/verifier.js`, et ceux de `univers`, `cartes`, `ile-des-jeux`, `jeux` si on y a touché. Regarder les captures avant de publier ; `node outils-jeux/mosaique.js sortie.png 4 300 *.png` les met côte à côte.
3. Pas plus de trois ou quatre robots 3D à la fois.
4. Un fichier js ou css changé : augmenter son `?v=` dans la page. Académia : lancer `python3 outils3d/version.py` depuis `academia/`. Une liste `jeux:` de `jeu-notions` changée : `node cartes/outils/cartes-des-jeux.js`.
5. Tout committer, puis `bash outils-jeux/publier.sh` : il réunit `master`, pousse, attend le déploiement et compare avec le site en ligne. Sur un conflit dans `sources.md` ou DEMANDES, garder les deux côtés ; sur les fichiers fabriqués d'Académia, prendre les leurs et relancer `version.py`.

## La tâche de chaque jour
Le compte qui ferme avait une tâche planifiée à 4 h 34 (Luxembourg), prévue jusqu'au 1er janvier 2027 inclus. Celui qui reprend la recrée s'il le faut, avec ce texte :

> Si la dernière consigne est « stop » ou « pause », ne commence rien. Pars du dernier `origin/master`, lance `node outils-jeux/tickets.js`, prends le premier ticket libre, un seul, finis-le, vérifie-le, publie si tout passe, contrôle le site en ligne, puis fais un compte rendu court en français.

## Le réseau
L'environnement doit laisser passer, en plus des hôtes habituels : kezhan.github.io, www.youtube.com, www.youtube-nocookie.com, i.ytimg.com, lod.lu, www.lod.lu, www.education.gouv.fr, eduscol.education.gouv.fr, bulletin-officiel-dsfr.education.gouv.fr, script.lu, men.public.lu, www.gov.uk, assets.publishing.service.gov.uk, www.moe.gov.cn. Aucun secret, aucune variable, aucun script d'installation. Wikipédia, Gutenberg et Nobelprize restent fermés aux téléchargements : les textes du domaine public se lisent entiers sur raw.githubusercontent.com (dépôts GITenberg et standardebooks). Des modèles 3D CC0 pour enfants (KayKit, Kenney) : paquet npm `@nice2dev/assets-3d-games` ; c'est une donnée à lire, pas un programme à lancer.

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

## Ce qui n'est pas ici, exprès
Rien sur les enfants ni sur l'auteur : ce dépôt est public. L'auteur le dit lui-même à la session qui reprend.

## Après le départ
- À refaire chaque mois : les sorties de `jeu-spectacle/musicale.js`.
- Une branche `claude/…` pas réunie : regarder son ticket avant d'y toucher ; elle est peut-être à une autre session.
