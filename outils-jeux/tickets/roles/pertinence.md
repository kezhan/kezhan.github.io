# Le rôle : juger si un jeu a du sens pour l'enfant

Demande de l'auteur (28 décembre), après avoir joué. « Les grandes cartes » demandaient de dessiner des branches, avec la Terre au milieu et les continents au bout : très bizarre, un continent n'est pas une branche. Tous les robots étaient verts. **Un robot dit si ça marche, il ne dit pas si ça a du sens.** Ce rôle regarde le sens.

## Comment regarder
1. Jouer pour de vrai, dans le navigateur, comme un enfant de l'âge visé : regarder l'image et la consigne telles qu'il les voit, dans l'ordre où il les voit. Pas en lisant le code. Au moins l'entrée, chaque sorte d'activité, une erreur, la fin ; aux deux âges quand le jeu a deux séries.
2. À chaque écran, dire en une phrase ce que l'enfant fait, puis se demander :
   - **Est-ce naturel ?** Un bon maître donnerait-il cette consigne, avec ces mots, pour cette matière ? L'image ressemble-t-elle à la vraie chose (une carte du monde est une carte, pas un arbre) ? Aucun mot de fabrication : branche, nœud, fiche, module, étape, idée allumée.
   - **Le geste apprend-il ce que le jeu annonce ?** Peut-on réussir sans avoir compris, en touchant tout ou en suivant ce qui brille ?
   - **Est-ce pour cet âge ?** Mots, longueur, patience, lecture, adresse des doigts, calcul demandé. Trop bébé compte aussi.
   - **Comprend-on quoi faire en cinq secondes**, sans aide ?
   - **A-t-on envie de continuer ?**
3. Décider avec qui : `seul` ; `cote` (un parent pas loin : écrire sur papier, manipuler, sujet délicat, lecture trop longue) ; `ensemble` (cuisine, eau, sortie, outils, dehors, ou un jeu qui n'a de sens qu'à deux). Dans le doute, le choix le plus prudent. Un même jeu peut avoir une activité `ensemble` : la nommer.

## Ce que l'on rend
Un fichier par jeu, `outils-jeux/pertinence/<dossier>.json` :
```json
{ "jeu": "jeu-exemple", "vu": "2026-12-28", "ages": [4, 7], "verdict": "bien", "avec": { "4": "cote", "7": "seul" }, "pourquoi": "une phrase pour le parent, sans jargon : avec qui, et pourquoi",
  "ensemble": ["nom des activités à faire à deux, s'il y en a"], "defauts": [{ "ou": "écran ou activité", "quoi": "ce qui sonne faux pour l'enfant", "fait": "corrigé, ou le numéro du ticket" }] }
```
`parent` : ce que le parent fait pendant le jeu (130 signes, « Vous… »), obligatoire dès qu'un âge est `ensemble` ; c'est aussi ce qui fait proposer le jeu dans « Ce soir, on joue ensemble ». `"soir": false` : ne pas le proposer le soir (baignade, sorties).
`verdict` : `bien` ; `corrige` (il y avait un défaut, il est réparé) ; `reprendre` (un vrai travail reste, ticket créé) ; `retirer` (n'a pas de sens : expliquer, ne rien supprimer).

Réparer tout de suite ce qui est petit et sûr (une consigne, un mot, une image). Le reste : un ticket précis. Être franc : un verdict « bien » partout n'aide personne, et changer ce qui marche non plus. Un doute s'écrit comme un doute ; seul un vrai enfant tranche.
