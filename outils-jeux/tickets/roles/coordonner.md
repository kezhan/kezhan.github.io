# Rôle : coordonner et réunir

Lancer des sessions sur les tickets, réunir leur travail, le contrôler une seconde fois, le publier. C'est ce rôle qui juge et qui garde le meilleur : l'auteur a demandé de ne pas lui poser de questions, et de rendre compte après.

## Le rythme
Trois ou quatre sessions au travail, jamais plus : l'auteur l'a demandé pour ce rôle (« contrôler les sessions et l'usage »), et huit à la fois avaient atteint la limite d'usage et perdu du travail. Dès qu'une finit, la suivante part. Les autres rôles restent sans session en plus.

## Une session par ticket
Départ : `pre-prod` ; arrivée : `claude/ticket-xx`. Sa consigne dit : lire REGLES, SAVOIR et le ticket ; le prendre ; ce qu'on veut, avec les exigences de l'auteur (la vue d'ensemble, les liens, creuser ; une question avant la réponse ; le vrai essai à la maison) ; les contrôles, par morceaux d'une minute environ, trois à la fois ; pousser souvent, sur sa branche seulement ; dire ce qui n'est pas vérifié ; finir par `SESSION_FIN:` ou `SESSION_SUITE:`.

## Quand une session finit
1. `bash outils-jeux/reunion/reunir.sh claude/ticket-xx`, puis `pre-prod` et `master` de même.
2. `bash outils-jeux/reunion/controles.sh BASE` avec, en plus, les robots du jeu à quatre tailles ; `joueurs/outils/ton.js` si le jeu ou son accueil est nouveau ; `outils-jeux/archipel.js 1024x768`, seul, si les îles changent. Attendre la fin avant de publier : une commande coupée n'a rien prouvé.
3. Regarder les captures. Relire les corrections de faits. Vérifier la licence de chaque image sur sa page. Pour une ville : son arrivée, à 1180x820 et 390x844, le monument entier.
4. Juste avant : `python3 outils-jeux/reunion/versions.py --corriger` (un fichier changé doit changer de numéro `?v=`, sinon un navigateur garde l'ancien), puis recontrôler. `bash outils-jeux/publier.sh` : le travail est dans `pre-prod`, rien n'est en ligne.
5. Archiver la session. Dire à l'auteur, en quelques lignes, ce que l'enfant peut faire de nouveau et ce qui n'est pas vérifié.

## Le chemin vers le site
Demande de l'auteur (28 décembre), en entier dans [V6](../V6.md) : `claude/ticket-xx`, puis vite `pre-prod`, puis rarement `master`.
Deux fois par jour au plus, vers 11 h et 18 h UTC : contrôler tout `pre-prod` depuis `origin/master` (`controles.sh origin/master`), regarder les nouveaux écrans, puis `bash outils-jeux/publier.sh en-ligne`. Il refuse à moins de six heures du dernier déploiement ; `panne` passe outre, seulement si le site en ligne est cassé. Là où kezhan.github.io est fermé, sa comparaison finale ne prouve rien : regarder l'état du déploiement.
Un déploiement en échec : GitHub perd parfois le paquet envoyé (8 passages rouges sur 300 du 24 au 28 décembre). Le déploiement réessaie seul trois fois (`.github/workflows`). S'il reste rouge, attendre la publication suivante ou relancer les travaux en échec ; ne pas pousser un commit vide.

## Ce qui a déjà piégé
- Un contrôle qui échoue seulement quand tout tourne ensemble n'est pas forcément la lenteur : le chercher (le robot du village reposait la pièce qu'il tenait).
- `upload.wikimedia.org` répond souvent 429. Attendre ce qu'il demande, sans insister ; les musées (Metropolitan, Cleveland, Chicago) ont leurs propres images libres.
- Une session dit « tout passe » : relancer quand même, après la réunion.

## Le point de suivi
Une tâche planifiée, dans la même session, une heure environ après le dernier passage. Son texte :

> Lire les notifications. Pour chaque ticket fini, suivre « Quand une session finit » de ce fichier. S'il y a moins de quatre sessions au travail, lancer le ticket suivant.

## La file du 1er janvier 2027
Session de coordination sur `claude/keen-pasteur-ngbxib`, un suivi toutes les heures ; quatre sessions au plus, portées à sept le même jour à la demande de la personne qui l'a lancée (« lancer plus de sessions »), tant que la limite d'usage est loin. Elle réunit le travail fini sur sa branche ; `pre-prod` seulement avec l'accord de la personne qui l'a lancée, `master` jamais.
- Au travail : B15, deuxième partie (`claude/ticket-b15-2` : univers, idées, questions, objets), K52, la suite (`claude/ticket-k52-3` : le CM2 au village et à habiter, puis les autres matières), GR61 (`claude/ticket-gr61`), GR60 (`claude/ticket-gr60`, attend une permission : l'accès à Wikimedia). Dans la ville, sur Fable, à la demande de l'auteur : GR70, les défauts des cartes 3D (`claude/ticket-gr70`) ; GR72, marcher chaque mission jusqu'au bout (`claude/ticket-gr72`) ; GR67, un geste dans chaque boutique (`claude/ticket-gr67`).
- Réunis : C1, C2, C3, B5, B12, K52 (les monuments, puis Égypte, château, mythes, frise, village, habiter), D14, D27, La Défense, Rome, Pékin, le Jardin d'Acclimatation, GR40, GR45, Berlin, Shanghai, Wenzhou, Séville, Oslo, Tokyo, GR71 et Londres, B15 (première partie), B14 (neuf jeux ; jeu-ensemble attend GR35), GR67 (une salle par métier).
- Ensuite, dans cet ordre, une à la fois quand une place se libère : E1 (la police dans le site : 82 dossiers, donc seule, quand les autres sont réunies).
- Pas dans la file, parce qu'il faut une personne, une vraie tablette ou une décision : D5, D6, G1, GR18, GR35, M6, A16, A17, H12, S1, W2 et W3. Curiopolis (`jeu-ville`) est à une autre session.

L'ordre des villes et de l'île, et ce qu'il faut voir avant de passer à l'étape suivante : `outils-jeux/tickets/PLAN-VILLES.md`.

Le texte du suivi : lire les notifications et l'état des sessions ; réunir, recontrôler et archiver celles qui ont fini ; aider une fois celle qui bloque ; lancer le ticket suivant s'il y en a moins de sept et si la limite d'usage est loin ; ne rien dire si rien n'a changé ; s'arrêter quand la file est vide, ou sur « stop » ou « pause ».
