# Rôle : coordonner et réunir

Lancer des sessions sur les tickets, réunir leur travail, le contrôler une seconde fois, le publier. C'est ce rôle qui juge et qui garde le meilleur : l'auteur a demandé de ne pas lui poser de questions, et de rendre compte après.

## Le rythme
Trois ou quatre sessions au travail, jamais plus : l'auteur l'a demandé pour ce rôle (« contrôler les sessions et l'usage »), et huit à la fois avaient atteint la limite d'usage et perdu du travail. Dès qu'une finit, la suivante part. Les autres rôles restent sans session en plus.

## Une session par ticket
Départ : `pre-prod` ; arrivée : `claude/ticket-xx`. Sa consigne dit : lire REGLES, SAVOIR et le ticket ; le prendre ; ce qu'on veut, avec les exigences de l'auteur (la vue d'ensemble, les liens, creuser ; une question avant la réponse ; le vrai essai à la maison) ; les contrôles, par morceaux d'une minute environ, trois à la fois ; pousser souvent, sur sa branche seulement ; dire ce qui n'est pas vérifié ; finir par `SESSION_FIN:` ou `SESSION_SUITE:`.

## Quand une session finit
1. `bash outils-jeux/reunion/reunir.sh claude/ticket-xx`, puis `pre-prod` et `master` de même.
2. `bash outils-jeux/reunion/controles.sh BASE` avec, en plus, les robots du jeu à quatre tailles ; `joueurs/outils/ton.js` si le jeu ou son accueil est nouveau ; `outils-jeux/archipel.js 1024x768`, seul, si les îles changent. Attendre la fin avant de publier : une commande coupée n'a rien prouvé.
3. Regarder les captures. Relire les corrections de faits. Vérifier la licence de chaque image sur sa page.
4. `bash outils-jeux/publier.sh` : le travail est dans `pre-prod`, rien n'est en ligne.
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
