# Un seul univers, et un jour une application

Le site reste la source unique. L'application Android et Apple sera la même chose, emballée (Capacitor) : on ne récrit rien, on n'entretient pas deux versions.

## Les pièces

| Pièce | Dossier | Rôle |
|---|---|---|
| Le monde | `academia/` | Le village où l'on se promène. Porte d'entrée à terme. |
| La carte | `univers/carte.js` | La place de chaque jeu dans le monde, son guide et sa phrase d'entrée. |
| Le réseau des savoirs | `univers/index.html`, `chemin.js` | On entre par une question, puis une étoile à la fois. `ciel.html` montre tout le ciel, `temps.html` le temps. Un seul réseau : `reseau.js`, nourri par `etoiles.js` (lit les jeux) `raisons.js` (la raison écrite de chaque fil que le réseau fabrique) et `fils.js` (les raisons, écrites à la main). `node univers/verifier-reseau.js`, `node univers/outils/chemin.js`. |
| Toutes les matières (avant : « Les grandes cartes ») | `univers/grandes-cartes.html` | L'entrée simple. Un dessin par sens : une maison et ses pièces (`maison.js`, scènes dans `maison-scenes.js` et `maison-scenes-2.js`), une frise et un escalier (`frise.js`), la vraie carte du monde (`carte-du-monde.js`). Puis « Et pourquoi ? ». Les textes : `grandes-cartes-liste.js`. `grande-carte.js` (l'étoile) ne sert plus ici, seulement à d'autres jeux. `node univers/verifier-cartes.js`, `node univers/outils/cartes.js 390x844`. |
| L'enfant | `joueurs/` | Personnage, points, niveau, sauvegarde. Un seul pour tous les jeux. |
| La liste | `ile-des-jeux/jeux.js` | Titres, textes et images des jeux. |
| Les jeux | `jeu-*/` et les autres | Chacun marche seul : on peut en changer un sans toucher aux autres. |
| Les vidéos | `videos/` | Le petit cinéma, que le parent peut fermer. |

## Règles pour tout ce qui s'ajoute

1. Chemins relatifs seulement (`../joueurs/…`), jamais `/joueurs/…`.
2. Tout ce qui sert à jouer est dans le site : images, sons, polices, bibliothèques. Seules les vidéos demandent le réseau.
3. La mémoire de l'enfant ne change jamais de nom ni de forme sans reprise de l'ancienne. Rien d'acquis ne se perd.
4. Un nouveau jeu : son dossier, une ligne dans `ile-des-jeux/jeux.js`, une ligne dans `univers/carte.js`, puis `node univers/verifier.js`.
5. Aucun compte, aucune donnée envoyée. Un lien qui sort du site passe par l'espace des parents.
6. Tout se joue au doigt, en portrait et en paysage, à partir de 360 px, sans clavier ni survol.

## Avant la bascule

`node univers/verifier.js` compte ce qui reste.

- **Polices** : les ranger dans le site, au lieu de les prendre chez Google.
- **Voix** : la voix du navigateur n'existe pas dans une application Android. `joueurs/joueurs.js`, chargé partout, la remplacera d'un seul endroit par celle du système.
- **Sauvegarde** : l'application a sa propre mémoire, vide au départ. La sauvegarde de l'espace des parents (télécharger, reprendre) y transporte joueurs, points et parties. À essayer en vrai avant d'inviter à changer.
- **Taille** : partitions, Île aux Mots et Académia pèsent l'essentiel. Livrer le monde et les petits jeux, télécharger le reste à la demande.
- **Vidéos** : les magasins sont stricts sur la publicité et les liens dans les applications pour enfants. Prévoir de les laisser fermées dans l'application, ou d'obtenir l'accord des auteurs.
- **Comptes** : un compte développeur Google et un compte développeur Apple, payants, au nom du propriétaire.
