# Pour toute session qui travaille ici

Plusieurs sessions, de plusieurs comptes, travaillent en même temps sur ce dépôt. Avant d'écrire la première ligne :

1. `git fetch origin`, puis `node outils-jeux/tickets.js` : ce qui est libre, pris, fini.
2. Prendre un ticket : `node outils-jeux/tickets.js prendre A8 --qui="mon sujet" --touche=jeu-route`. Refusé : en prendre un autre.
3. Avant de toucher à un jeu : `node outils-jeux/tickets.js qui jeu-route`.
4. À la fin : `finir A8 "…"`, ou `rendre A8 "où j'en suis"`.

**Ne jamais pousser sur `master` : chaque envoi déploie le site, et il y en avait trop.** Le travail fini et vérifié va dans la branche `pre-prod` (`bash outils-jeux/publier.sh`) ; elle part en ligne deux fois par jour au plus. Le chemin : `outils-jeux/tickets/V6.md`.

Une demande de l'auteur s'écrit d'abord dans `outils-jeux/tickets/DEMANDES.md`, avec son ticket. Les règles : `outils-jeux/tickets/REGLES.md`. Le dépôt et le site sont publics : rien de personnel, aucun code secret.

Ce que veut l'auteur, comment vérifier et publier, les questions ouvertes : `outils-jeux/tickets/CONSIGNES.md`. Le métier : `SAVOIR.md`. Le rôle que l'on tient : `roles/`.

Aucun compte n'est indispensable : toute consigne, tout outil utile, tout texte de tâche planifiée est écrit ici et envoyé dans la même séance. Rien ne reste dans la mémoire d'un compte ou d'une session.
