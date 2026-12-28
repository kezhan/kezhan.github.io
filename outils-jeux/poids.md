# Le poids du site : mesures et suites possibles (ticket V2)

Contrôle : `node outils-jeux/poids.js`.
## Ce que dit GitHub (lu le 28 décembre 2026 dans sa documentation, dépôt github/docs)
- Site publié : 1 Go au plus. L'historique n'est pas dans le site publié : il ne compte pas là.
- Dépôt source : 1 Go conseillé, pas imposé ; l'historique y compte. Le 28 décembre, l'API donne 853 Mo. Le nettoyer demanderait de réécrire l'historique de tous : à ne pas faire sans l'accord de l'auteur.
- Trafic : environ 100 Go par mois, limite souple.
- Un compte peut avoir un site par dépôt, en plus du principal : `kezhan.github.io/<dépôt>/`, même adresse de base, 1 Go chacun, gratuit. C'est la suite si alléger ne suffit pas : d'abord les cours (vidéos), les jeux restent ici. L'auteur a dit (28 décembre) être prêt à créer plusieurs sites, ou à payer un hébergement : pas nécessaire aujourd'hui.

## Où j'en suis
Le dossier « - » est retiré (118 Mo). Puis, le 28 décembre 2026, de 842 à 713 Mo (en millions d'octets, comme `poids.js`) :

| Quoi | Avant | Après | Comment, et la preuve |
|---|---|---|---|
| `partitions` | 118 Mo | 17 Mo | les pages gravées sont serrées dans leur fichier (gzip, base64), `gravures.js` les déplie ; même page au caractère près pour les 64 chansons |
| `academia` | 113 Mo | 92 Mo | 1 222 PNG en WebP sans perte, identiques au pixel près ; seuls les 29 grands personnages (`hd/humains`) sont en qualité 92, comparés à l'œil |
| Moteurs 3D | 10 copies | 2 | `jeu-3d-chateau/lib` pour six autres jeux, `jeu-3d-globe/moteur` pour deux : 6,5 Mo, et un seul téléchargement pour l'enfant |

`node outils-jeux/poids.js` surveille, et `reunion/controles.sh` le lance.

## Regardé, et laissé
- `ile-aux-mots` : 11 171 voix de 4 ou 5 Ko, déjà en Opus ; toutes sont dans `js/voix.js`. Les serrer plus s'entendrait.
- Fichiers que rien n'appelle : aucun de prouvé dans les jeux. Les noms introuvables sont fabriqués par le code.
- Les `.glb` à côté de leurs `.glb.gz` (17 Mo) : ce sont les originaux dont `partager-glb.js` tire les morceaux, et les vérificateurs les lisent.
- `jeu-3d-*/outils/avant-apres` (11 Mo de captures) : cités par les LISEZMOI. Ils n'ont pas besoin d'être en ligne.
- Les aperçus JPEG des jeux (9 Mo) : déjà avec perte ; les refaire en WebP gagnerait 2 ou 3 Mo et un peu de netteté perdue.
- Suite possible, sans rien effacer : que `static.yml` retire avant l'envoi ce qui ne sert qu'à nous (`outils/`, `outils-jeux/`, `.glb` d'origine), environ 40 Mo. À essayer avec un déploiement sous les yeux.

## Les cours de l'auteur : ce qu'on y gagnerait (rien n'a été touché)
- `detection_fraude_elearning` : 247 Mo, dont cinq vidéos de 246 Mo (1280 × 720, 0,6 à 1,2 Mbit/s). Le plus simple et sans aucune perte : un second dépôt, `kezhan.github.io/<dépôt>/`, ou YouTube. Les réencoder (H.264 plus lent, ou AV1) gagnerait sans doute un tiers à la moitié ; pas essayé, à juger à l'œil sur les textes à l'écran.
- Images PNG en WebP sans perte, mesuré : `ia-generative-actuariat` 20,7 → 8,4 Mo, `ia-generative-assurance` 8,3 → 4,4, `demystifier-ia-generative` 3,0 → 1,3. Soit 18 Mo, avec `outils-jeux/webp.py`, puis les appels à changer dans les pages.
- Une douzaine d'images y sont en double sous deux noms (`alm_…` et `protos_…`), environ 2 Mo.
- Les pages HTML de la racine, d'`actuariat` et de `machine_learning_r` (R Markdown, 60 Mo environ) portent leurs images et leurs bibliothèques en elles : les refaire avec `self_contained: false` partagerait les bibliothèques.
