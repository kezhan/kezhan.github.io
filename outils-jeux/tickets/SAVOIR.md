# Ce qu'une session a appris ici

Demande de l'auteur (28 décembre) : tout ce qui n'était que dans la mémoire d'un compte est écrit dans le dépôt. Les consignes et l'état sont dans [CONSIGNES](CONSIGNES.md) ; ici, le métier. On ajoute une ligne quand on apprend quelque chose qui resservira.

## Comment le site tient ensemble
- Tout est statique, sans construction : ce qui est dans le dépôt est ce qui est servi. Un envoi sur `master` publie. Au moment du déploiement, trois programmes ajoutent la mesure d'audience (`.github/ajouter_mesure.py`), ce que lit un moteur de recherche (`outils-jeux/trouver.js --poser` : titre, description, partage, plan du site, robots.txt) et la liste des fichiers à garder sans réseau (`.github/liste_hors_ligne.py`) : une page en ligne diffère donc toujours du dépôt, c'est normal.
- Se faire trouver : l'adresse du site n'est écrite que dans `outils-jeux/trouver/site.json`. Un nouveau jeu ajoute sa ligne à `outils-jeux/trouver/textes.js` (les mots que tape un parent, une description vraie). Les pages pour les parents (`jeux/parents/`) sont fabriquées : on corrige `trouver/pages.js` ou la fiche, puis `node outils-jeux/trouver.js --ecrire` ; sur un conflit, la même commande. Le titre s'écrit « nom du jeu | mots cherchés » : le carnet de points coupe au « | ».
- `joueurs/joueurs.js` est chargé par tous les jeux. Son en-tête décrit toutes les clés de mémoire. Ce qu'un jeu utilise : `Joueurs.resultat(juste)` après chaque réponse, `Joueurs.difficulte()` pour le niveau, `Joueurs.actif()` pour le joueur ; les points se gagnent tout seuls quand la partie enregistrée avance.
- Un nouveau jeu garde sa partie sous une seule clé ; il l'ajoute à `PARTIES` (joueurs.js), sinon elle ne suit pas le joueur quand on en change.
- Le graphisme suit le niveau : `joueurs/ton.js` et `ton.css`. 0 dessins, 1 sobre (vers le collège), 2 nuit et courbes (vers le lycée). Trois listes dans joueurs.js : `TON_SANS` (la scène est le jeu), `TON_NUIT` (titres clairs, donc fond sombre), `TON_COURBES` (où le ton 2 existe). Un nouveau jeu : l'essayer avec `captures.js --decor=1` et `--decor=2`, puis le ranger.
- Sans réseau : `jeux-sw.js` (réseau d'abord, copie ensuite) et `jeux/hors-ligne.html`. Académia et l'Île aux Mots ont chacune leur gardien. Un nouveau dossier qui ne commence pas par `jeu` s'ajoute à `A_GARDER`, à `GARDES` (joueurs.js) et à `liste_hors_ligne.py`.

- L'accueil (`jeux/`) suit la règle « voir l'ensemble, relier, creuser » : quatre terres, onze îles, puis des fils (une question, quatre jeux qui se répondent). Tout est dans `jeux/monde.js` : `terres`, `ilots`, `fils`, `suites`. Un jeu qui arrive y trouve son île, et si possible un fil.

- Le mot des points (`annoncer`, joueurs.js) cherche sa place tout seul : ni sur un texte, ni sur un bouton, près de la place d'avant. Un jeu n'a rien à faire. Pour qu'il le voie, une chose à toucher est un vrai bouton, a un rôle, ou un curseur « pointer » ; un texte dessiné dans un canvas lui échappe. Une page peut aussi lui garder une place avec `[data-points]` (44 px de haut), comme `univers/grandes-cartes.html`.

## Les outils
| Pour | Commande |
|---|---|
| L'accueil, de la terre au jeu et retour | `node jeux/outils/accueil.js [dossier]` |
| Voir plusieurs jeux d'un coup | `node outils-jeux/captures.js DOSSIER jeu-a jeu-b --dedans`, puis `mosaique.js` |
| Trouver les écrans pleins de vide, tablette debout et couchée | `node outils-jeux/vide.js jeu-a jeu-b` ; tous les jeux : sept minutes, à couper avec `--part=1/3` |
| Tous les jeux, réseau coupé | `node jeux/outils/hors-ligne.js` |
| Les trois tons, textes lisibles | `node joueurs/outils/ton.js` |
| Le mot « +4 points » et la pastille d'entrée ne cachent rien | `node outils-jeux/bulle.js` (un échantillon, une minute), `--tous --part=1/8` pour tous les jeux |
| Les moments « comprendre l'autre » (`autre.html` de six jeux, moteur `joueurs/autre.js`) | `node joueurs/outils/autre-verifier.js` (sans navigateur), `node joueurs/outils/autre.js [jeux] [tailles] [captures]` ; le Dragon d'Académia : `node outils-jeux/parler-chef.js` |
| L'espace des parents, les missions, les jouets, les contrôles préparés | `node joueurs/outils/{missions,jouets,prepares,questions}.js` |
| Changer de joueur sans rien perdre | `node joueurs/outils/changer.js` |
| L'accueil du cahier, sa carte des familles et ses ponts entre lignes (`jeu-programme/familles.js`) | `node jeu-programme/outils/chemin.js` |
| Les gestes du cahier au vrai doigt : fils tirés, casiers, escalier, signe « reprendre » (`jeu-programme/parlants.css`) | `node jeu-programme/outils/parlants.js` |
| Le poids du site publié (900 Mo au plus, aucun dossier de captures) | `node outils-jeux/poids.js`, `--fichiers` pour les plus gros ; mesures et suites : `outils-jeux/poids.md` |
| Une image PNG en WebP, la même au pixel près | `python3 outils-jeux/webp.py fichier.png`, puis changer les appels |
| Les chansons rangées serrées se déplient à l'identique | `node partitions/outils/gravures.js` |
| Les premières notes des chansons remplissent la feuille ; après une retouche du code, l'écoute, « À toi ! » et le rythme sont comme avant | `node partitions/outils/premieres.js` ; `--jeux --avant=COPIE --niveaux=0,2,9 chanson` (COPIE : un `git worktree` d'avant) |
| Le cahier sur téléphone : relier, ranger, trier, ordre et frise tiennent jusqu’à « Vérifier », toutes les étiquettes posées. Mesurer la question remplie : vide, elle tenait souvent, pleine, elle défilait | `node jeu-programme/outils/tient.js` (`--classe=…`, `--tirages=3`) |
| Les phrases célèbres : les apprendre, les retrouver, les réciter (`joueurs/phrases.js`, `jeu-raconter/parcoeur.js`) | `node jeu-raconter/outils/phrases.js` (`--tailles=`, `--ages=`, `--captures=`) |
| Chercher et vérifier une vidéo | `python3 outils-jeux/youtube.py "…"` |
| Les phrases luxembourgeoises et leurs sons | `node jeu-langues/outils/phrases_lod.js` |
| Titres, descriptions, plan du site, pages pour les parents : le contrôle | `node outils-jeux/trouver.js`, `--ecrire` pour refaire les pages |
| Les textes des autres langues : rien d'oublié, rien d'orphelin, rien qui déborde | `node outils-jeux/langues.js`, `… ecrans jeu-x`, `… jouer jeu-x/outils/jouer.js` |
| L'icône de l'application | `node jeux/outils/icone.js ilot-nature` |
| Sculpter une créature | `academia/outils3d/creatures.py` : son en-tête dit tout, avec `MESHOPT` |
- « Et avec tes briques ? » : un essai se décrit dans `joueurs/briques.js` (l'idée, ce qui remplace les briques, les jeux qui en parlent) et se joue dans `jeu-briques/essais.js` ou `pile.js` (`Aide.demander`, `marche`, `table`), ou `robot.js` (sans 3D : `E.robot.plat = true`, il dessine dans `#tapis`). `joueurs.js` le propose au retour du jeu, `fil.js` dans la grande question. Ses nombres se prouvent dans `jeu-briques/outils/preuves*.js`, avec des mesures réelles et leurs écarts (table qui glisse ou accroche, règle qui pèse) : c'est là que l'on découvre qu'un conseil pour la vraie table ne marcherait pas. L'accueil du jeu en montre quatre par âge (`AGE`, jeu.js).

## Traduire un jeu
Le jeu reste écrit en français, on n'y touche pas. `joueurs/langues.js` remplace à l'écran, dans la voix et dans les `canvas` chaque phrase française par celle du fichier de la langue ; le code du jeu, lui, relit toujours du français (`textContent`, `getAttribute`…).
1. `node outils-jeux/langues.js extraire jeu-x` : les phrases du jeu. Les écrire dans `joueurs/textes/en/jeu-x.js`, `"phrase française": "English sentence"`. Modèles : `jeu-train.js`, `jeu-mythes.js`, `jeu-3d-cubes.js`. Les mots de tous les jeux (Jouer, Bravo…) sont dans `commun.js`.
2. Une phrase assemblée est un modèle : `"Encore {n} points"`. `{n}` nombre, `{h}` heure, `{d}` date, `{x}` texte traduit à son tour, `{=x}` gardé tel quel (un prénom). À droite : `{n?point|points}` accorde, `{x^}` met une majuscule, `{x_}` une minuscule.
3. Une phrase avec du gras se traduit entière, ses balises numérotées : `"Il reste <1>{n}</1> pommes"`. Plusieurs phrases connues à la suite se traduisent une par une.
4. On écrit pour un enfant : court, naturel, orthographe britannique. Une blague, une rime, l'origine d'un mot s'adaptent. Un jeu qui apprend le français garde ses mots français : `garde: ['chat', …]` ; dans la page, tout ce qui porte `lang="fr"` reste tel quel, écrit et dit.
5. Autres réglages, à la fin du fichier : `avec: ['jeux']` (un autre fichier en plus), `pareil: [...]` (identique exprès), `composes: ['^Et ']` (morceau que le contrôle ne retrouve pas dans le code), `ignore`, `css` (un détail pour cette langue seule ; c’est aussi là que se redit un mot écrit par la feuille de style, `content: "Pesée "`, avec un sélecteur plus précis que le sien, car elle est chargée après), `gras: '*'` (le jeu écrit ses mots en gras `*mot*`, comme jeu-hasard).
6. `node outils-jeux/langues.js --ecrire` refait `joueurs/textes/liste.js` (sur un conflit : la même commande). C'est là que la page devient traduite ; avant, elle reste entièrement en français.
7. `node outils-jeux/langues.js jeu-x` : une phrase sans traduction, ou dont le français a changé. Le jeu change sa phrase ? On change la clé.
8. `node outils-jeux/langues.js ecrans jeu-x` : français resté à l'écran, texte qui déborde plus qu'en français. `node outils-jeux/langues.js jouer jeu-x/outils/jouer.js …` : le robot du jeu en anglais ; il compare du français, et finit par la liste des phrases oubliées.
9. Regarder : `/jeu-x/?langue=en`. Une phrase oubliée se montre en français, entière, jamais une clé ni un blanc.
10. Une autre langue (allemand, chinois…) : un dossier `joueurs/textes/de/` avec `fiche.json` (nom, drapeau, voix, nombres, heures) et ses fichiers. Aucun code à changer. Le luxembourgeois n'a pas de `voix` dans sa fiche : l'appareil ne parle jamais à sa place.
11. Un jeu qui dit autrement qu'il n'écrit (« km/h » lu « kilomètres-heure ») le signale : `Langues.dit(écrit, dit)` dans sa fonction `dire` ; la voix retrouve alors la phrase anglaise. Une phrase en gras lue à voix haute a aussi besoin de sa clé sans balises.
    La voix : le jeu garde `u.lang = 'fr-FR'`, dans toutes les langues. C’est `joueurs/langues.js` qui traduit la phrase et prend la bonne voix ; avec `en-GB` dans le jeu, une voix anglaise lirait le français (vu le 29 décembre dans neuf jeux ; le contrôle le refuse).
12. La clé `"{h}": "{h}"` dans le fichier d'un jeu montre ses heures seules à l'anglaise (« 8 h 05 » → « 8:05 ») ; une durée garde sa clé à elle (`"1 h {n}": "1 h {n} min"`). Modèle : `jeu-aeroport.js`.
13. Dans un robot, `textContent()` de Playwright voit l'anglais ; `evaluate(e => e.textContent)` lit le français attendu.
14. Pièges : un modèle trop large avale ses voisins (« La lettre {=x} » prenait « La lettre muette » et sa consigne) : écrire alors une clé par cas. Le robot ne le voit pas, les captures oui. Un robot lit par `evaluate` ; `hasText`, `:has-text` et `page.textContent` voient l’anglais. Ce que l’enfant écrit lui-même porte `translate="no"`.
15. Un message à décoder ou un ordre en Python se traduit aussi : `Langues.t` dans le jeu (jeu-codes, `Py.affiche` de jeu-atelier-robot).
16. La clé `"{n} €": "€{n}"` met à l'anglaise tous les prix écrits seuls ou dans un calcul (« 5 € − 2 € » → « €5 − €2 ») ; une phrase avec un prix garde son modèle. Modèle : `jeu-monnaie.js`. Une chaîne sans deux lettres de suite, ou qui a l'air d'une mesure (« 14 h », « 60° O »), ne passe pas par les modèles : il lui faut sa clé exacte (`jeu-3d-globe.js`). Le robot ne signale pas ces chaînes-là quand elles restent en français (« 41° N, 74° O » dans une réponse) : seules les captures le montrent. Après zéro, l'anglais met le pluriel : écrire `{n} {n?coin|coins}`, même pour une clé au singulier.
17. Un jeu qui a sa page `autre.html` met `avec: ['autre']`. Dans `css`, commencer chaque sélecteur par `html ` : il passe alors devant la feuille du jeu.
18. Un mot étranger dans une phrase : `<b><span lang="de">…</span></b>`. Si l'élément juste sous la phrase porte `lang`, la phrase n'est plus vue entière. Et `lang` ne se met que sur le mot étranger, pas sur le français qui le suit.
19. Un jeu qui fabrique ses phrases (jeu-calcul, jeu-monnaie) : les faire toutes sortir de son moteur par un petit script, puis les passer à `Langues.t` dans la page. On relit l'anglais d'un coup, et rien n'échappe au hasard du robot.
20. Les calculs choisis par `joueurs/calcul.js` (questions, méthodes, noms des savoirs) sont déjà en anglais dans `joueurs/textes/en/calcul.js` : `avec: ['calcul']`. L'option `lire: function (t) { … }` met une phrase anglaise en mots avant la voix, quand un simple remplacement ne suffit pas (3/4, x², f′(2)) ; le jeu appelle `Langues.dit(phrase écrite, phrase dite)`.
21. Tant qu'une page n'a pas son fichier dans `liste.js`, `langues.js jouer` répond « tout est traduit » : elle est restée en français et rien n'a été noté. Une page dont le stockage est refusé reste en français, c'est normal.
22. Un point « (3 ; 2) » s'écrit seul à la façon de la langue (`couple` dans `fiche.json`) ; si ses nombres sont en gras, le jeu demande le séparateur à `Langues.t('(1 ; 2)')` (`jeu-tresor/jeu.js`). Un jeu dont les mots sont la matière (un message codé) a une liste de mots par langue.
23. Un mot étranger écrit entre accolades par le jeu (jeu-allemand, jeu-espagnol) : `{{=x}}` dans la clé, `{{x}}` à droite. Dans une clé fixe, `{gato}` s'écrit tel quel.
24. Un jeu qui apprend le français : option `citations: true`. Ce qui est entre “ ” est alors du français, et la voix française le dit au milieu de la phrase anglaise ; un mot anglais cité prend des guillemets simples ‘ ’. Modèle : `jeu-lecture.js`.
25. Un modèle ouvert des deux côtés (`{=a} : {=b} !`) avale les phrases voisines quand la voix les enchaîne : partir du mot lui-même, dans une boucle. Le signe : une citation longue de plusieurs phrases dans l'anglais.
26. Le cahier d'écriture (`ecriture/`) a ses textes dans `ecriture.js` : un jeu qui l'ouvre met `avec: ['ecriture']`.
27. Une page rangée deux dossiers plus bas (`ile-des-jeux/village/`) est connue par son dernier dossier : `pages: ['village/']`, pas le chemin entier. Avec le chemin entier, rien ne signale la faute : `langues.js jouer` répond « tout est traduit » et la page reste en français. Regarder une capture : le drapeau ne suffit pas, il faut lire de l'anglais.
28. Dans un fichier où chaque ligne est longue, un commentaire `//` ajouté au milieu d'une ligne par un remplacement avale tout le reste de la ligne : `node --check` passe, le jeu ne bouge plus. Toujours finir le remplacement par un retour à la ligne, et rejouer le robot qui marche, pas seulement celui de la nouveauté.
29. La carte des pas du village (`carte.sorte`) range les passages pour piétons avec le trottoir (1) : pour savoir si une voiture est sur la chaussée, lire 3 aux quatre coins, et ne jamais la garer ni l'arrêter là où le milieu de la rue vaut 1. Hors du centre (x < -37, x > 53) la grande rue elle-même vaut 1 ou 2.

Le choix est gardé par enfant dans `joueurs-langue-ID` ; sans joueur, dans `joueurs-langue`. Une nouvelle page reçoit le drapeau avec `<header data-langue>` ; les jeux l'ont déjà, à l'entrée.

## Les pièges déjà rencontrés
- Un robot qui lit le texte par Playwright (`locator.textContent()`) voit l'anglais ; par `page.evaluate`, le français.
- La partie complète de `jeu-mesures/outils/jouer.js` est très longue : `--vite` suffit. Les vérificateurs des langues tirent des millions de questions : les lancer en arrière-plan.
- `Joueurs.lire` ne rend que des objets : une valeur simple se garde dans un objet (`{ ton: 1 }`).
- Un `id` en double dans `parents.html` casse un bouton sans rien dire : le robot des jouets le contrôle.
- Un décor sombre enlevé laisse des titres blancs sur du blanc. Et retourner les couleurs change le sens : un jeton jaune devient brun, les touches du piano s'inversent.
- Un dessin posé pour remplir une page peut souffler la réponse (« 1 h = 60 min ») ou montrer une autre forme que celle demandée : relire la question avec lui. Deux bandes à comparer restent l'une sous l'autre, de la même longueur.
- Un cadre dessiné autour d'un texte prend de la place : la mesure « ça tient sur une ligne » doit retirer ses marges.
- Un lien vers une source est petit au doigt : lui donner la forme d'un bouton.
- Sur 360 × 640, presque toute nouvelle page déborde au premier essai : commencer par là.
- Après un glissé vif, Chrome tactile perd le toucher suivant, même sur une page nue : `touch-action: none` ne suffit pas, il faut aussi un `preventDefault` sur `touchmove` (`jeu-programme/jeu.js`). Les clics de souris d'un robot ne le voient pas.
- `classList.add` d'une classe déjà là réveille quand même un `MutationObserver` : sans `contains` avant, la page tourne en rond.
- Un déploiement peut rester bloqué une demi-heure et finir seul : attendre, ne rien annuler.
- Le logiciel de rendu 3D est lent ici : une capture 3D lente n'est pas un jeu lent. Seule une vraie tablette le dit.

- Une voix de synthèse dit mal un son ou une syllabe seuls (« f », « ch »). Passer par de vrais mots : chat et pot font chapeau, noix sans son début donne oie, « le son du début de fusée » (`jeu-programme/exos-lg.js`, contrôlé par son `verifier.js`).
- Dans le cahier, une vignette « @mot » (`signes.js`) ne connait que les dessins d'`images-fr.js` : un autre mot donne un rond vide. `outils/chemin.js` ne le voit que si deux ronds vides se suivent dans la même classe : regarder la page.

- Une image nouvelle arrive en WebP, à deux fois sa taille à l'écran, pas plus. Le moteur 3D ne se recopie pas : `jeu-3d-chateau/lib/three-gltf.min.js` ou `ile-des-jeux/lib/` servent à tous.
- Les captures d'un robot vont dans un dossier hors du dépôt : « - » passé comme dossier a mis 118 Mo en ligne.
- Un robot qui se trompe exprès fait baisser l'âge des questions, et ses points le font monter : ses réponses attendues ne sont plus les bonnes. Il fixe `Joueurs.difficulte` avant chaque partie (`jeu-briques/outils/essais.js`). Et dans le jeu, un essai commencé puis repris garde le niveau de son début.
- Un nom de fichier introuvable dans le code n'est pas un fichier inutile : Académia, le musée et les langues fabriquent leurs noms (`chose_${région}_${id}`). Aucun orphelin prouvé le 28 décembre 2026.

## Ce qui plaît et ce qui a déplu
- A plu : les bouliers, la balance, l'avion ; les objets qui évoluent vers un but ; comprendre une date par ce qui l'entoure ; le côté « réseau de savoirs » quand on peut zoomer.
- A déplu : les têtes trop rondes et les yeux trop gros, les humains réalistes, le combat entre un soleil et un dinosaure, le volcan qui coule dans le mauvais sens, les animaux qui glissent ou restent de profil, les écrans pleins de vide, les phrases « il faut d'abord ».
- L'auteur veut du beau et du fin, et le dit franchement. Mieux vaut montrer une chose juste et finie que dix à moitié.

## A real place in 3D: where the shapes come from

`outils-jeux/lieux/extraire.py west,south,east,north place.json` gives the true outlines of a place in metres (buildings with their names, paths, trees, water), from Overture Maps / OpenStreetMap, reachable from our sessions although openstreetmap.org is not. `outils-jeux/lieux/plan.py place.json plan.svg` draws it, to check by eye. Heights are often missing (`h` null): around the Eiffel Tower one building in five has one, on the Kinneksbond campus none. Show « © OpenStreetMap contributors » on the page. Areas tried: campus 6.0268,49.6278,6.0362,49.6340; Eiffel Tower 2.284,48.851,2.306,48.865; La Défense 2.226,48.8845,2.2515,48.8965. In Luxembourg, `outils-jeux/lieux/luxembourg3d.py town place.json folder` adds the State's 3D buildings of 2023 (CC0): true roofs and heights, and a photo of each wall; also good for the Bock, the Adolphe bridge's banks, Vianden, any town.

From the plan to the city on screen (ticket D16): `jeu-3d-tour/outils/ville.py` takes the place, simplifies the outlines, adds roofs, streets and trees, bakes the light in Blender (`pip install bpy`) and writes compact files in `jeu-3d-tour/villes/` (under 3 MB a place); `outils/loin.py` does the far city and the relief (AWS Terrain Tiles, reachable, free). `jeu-3d-tour/ville.js` reads them: façades are drawn by a shader, so a building costs no picture. To rebuild: the header of each script. An axis of monuments is checked on coordinates, not on a drawing. Wikimedia Commons answered 429 (too many requests) from our sessions: do not count on its models. OpenStreetMap donne aussi le contour des stations de métro souterraines, sans hauteur ni étages : dessinées, elles deviennent des immeubles au milieu de l'avenue. Les écarter (`jeu-3d-tour/outils/loin.py`), comme le bloc d'un monument que l'on dessine soi-même. Pour vérifier une vue, lancer un rayon de l'œil jusqu'au but et regarder ce qu'il touche (`jouer-defense.js`).

## The open city: the side of the road (ticket GR71, 1 January 2027)

- **One place**: `jeu-ville/cote.js` is the only file that reads `gauche` from `villes/ID.js` (`cote.ville(v)`, called once in `jeu.js` before the city is built). Everything else asks it: `cote.k` (1 on the right, -1 on the left), `cote.bord(cap)` (the unit vector towards one's own kerb), `cote.volant`, `cote.double` (the side one overtakes on), `cote.dabord` (the side one looks at first before crossing). The rule to remember: **« metres to the right » × k = « metres towards the kerb »**. No other file may test `gauche`.
- **What follows the side**: the lane of the traffic and so its turns (`monde.js`), bus stops, stop lines, signs, lights and give way (`code.js`, `regles.js`, `decor.js`), parked cars (`decor.js`), the child's own lane, the yellow line of the driving school, the bicycle to overtake and the car one gives way to (`conduite.js`), the steering wheel and the seats (`autos.js`, `volant.js`, `jeu.js`), the advice after an accident (`accident.js`), the words of the lessons and the questions (`lecons.js`: `mots(gauche, iso)`, `ICI.gb`, six questions `pays: 'gb'`).
- **Not the same rule everywhere**: in the United Kingdom there is no « priorité à droite »; at a junction without marks nobody has priority (Highway Code, rule 146). The lesson `droite` becomes « Le carrefour sans marque » there. A question that is only true in France or Luxembourg is not asked elsewhere (`PARTOUT` in `lecons.js`).
- **For the robots only**: `?cote=gauche` or `?cote=droite` in the address forces the side, so that Paris can be driven on the left before London exists.
- **Checks**: `node jeu-ville/outils/code.js` (Paris also on the left: lanes, signs, stops on the kerb side, words); robot parts `gauche` (Paris forced on the left: every moving car, every parked car, the child's lane, the wheel) and `lecons3` (five lessons driven on the left). Each was seen to fail with the protection off (22 problems in `code.js` when `bord` forgets the side; 3 in `gauche` when the lane, the parked cars and the wheel forget it).
- **The five cities did not change**: a fingerprint of the sites, stops, crossings, signs and rides of Paris, Luxembourg, La Défense, Rome and Beijing is the same before and after; the robots give the same answers before and after.
- **Not done**: the arrows painted on the ground do not exist in the city yet (nothing to turn). Speeds stay in km/h, also where the country counts in miles. The words for Tokyo (`jp`) are not written: add `VELO.jp`, `ICI.jp` and questions `pays: 'jp'` from a source when Tokyo is built. `joueurs/promenade3d.js` and `rue.js` were read: they hold no side of the road.
