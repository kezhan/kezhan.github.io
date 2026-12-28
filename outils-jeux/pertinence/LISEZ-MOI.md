
- Un nouveau jeu arrive avec sa fiche : sans elle, `node outils-jeux/pertinence.js` et `node jeux/verifier.js` échouent.
- Sa ligne dans `outils-jeux/trouver/textes.js` aussi (titre et description pour les moteurs de recherche). Une fiche changée : `node outils-jeux/trouver.js --ecrire` refait `jeux/parents/`.
- Les parents lisent `avec`, `pourquoi`, `parent` et `ensemble` (accueil des jeux, `joueurs/ensemble.html`). Après toute correction : `node outils-jeux/pertinence.js --ecrire`. Sur un conflit dans `joueurs/avec-liste.js` ou `avec-textes.js`, relancer la même commande.
- « Ce soir, on joue ensemble » (`joueurs/ensemble.html`) tire trois jeux parmi ceux qui ont un `parent`. `"soir": false` écarte un jeu qui ne se fait pas le soir ; un verdict `reprendre` l'écarte d'office. Le signe et l'âge : `joueurs/avec.js`. Contrôle : `node joueurs/outils/ensemble.js`.
