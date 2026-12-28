/* Mathématiques, CM1, France : le programme de cycle 3 en vigueur au CM1 depuis la rentrée 2025 (même forme que fr-ce2-maths.js).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vus ; ce n'est jamais une citation.
 * Un identifiant déjà pris au CP, au CE1 ou au CE2 désigne la même idée, un an plus loin. max : le plus grand nombre.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cm1-maths', pays: 'France', classe: 'CM1', matiere: 'Mathématiques', max: 999999,
  carte: { dit: 'La virgule arrive, on divise, on mesure des aires et des angles.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><path d="M6 8h44v44H6z" fill="#fff" stroke="#1f6f9e" stroke-width="2"/><path d="M6 8h13.200v44H6z" fill="#8fd0f0"/><path d="M19.200 8h4.400v17.600h-4.400z" fill="#f2a52b"/><path d="M10.400 8v44M14.800 8v44M19.200 8v44M23.600 8v44M28 8v44M32.400 8v44M36.800 8v44M41.200 8v44M45.600 8v44M6 12.400h44M6 16.800h44M6 21.200h44M6 25.600h44M6 30h44M6 34.400h44M6 38.800h44M6 43.200h44M6 47.600h44" stroke="#1f6f9e" stroke-width=".6" fill="none"/><path d="M66 34a5 5 0 1 0-4 5q0 6-5 9 10-3 9-14z" fill="#e2543b"/></svg>' },
  source: { titre: 'Programme de mathématiques pour le cycle 3, arrêté du 10 avril 2025, Bulletin officiel n° 16 du 17 avril 2025',
    url: 'https://www.education.gouv.fr/sites/default/files/programme-de-math-matiques-pour-le-cycle-3-439827.pdf' },
  histoires: {
    virgule: ['En 1585, Simon Stevin, à Leyde, écrit un petit livre pour les marchands et les arpenteurs : on peut compter les morceaux par dix, comme les nombres entiers. Il ne mettait pas de virgule, mais des petits chiffres entourés. D’autres savants, en pays arabe et en Perse, avaient déjà eu l’idée bien avant lui.', '../jeu-notions/#decimaux', 'D’où viennent les décimaux ?'],
    uniteduree: ['Il y a environ 4 000 ans, en Mésopotamie, on comptait par soixante. 60 se partage bien : par 2, 3, 4, 5, 6, 10, 12… On ne sait pas exactement pourquoi ce nombre a été choisi, mais nos heures l’ont gardé.', '../jeu-origines/#soixante', 'L’histoire du soixante'],
    unites: ['En 1791, on décide en France que le mètre sera le même pour tous : un dix-millionième du chemin entre le pôle Nord et l’équateur. Delambre et Méchain mesurent pendant des années, de Dunkerque à Barcelone, pour le calculer.', '../jeu-mesures/', 'Mesurer'],
    posee: ['Le mot « calcul » vient du latin calculus, le petit caillou : on comptait avec des cailloux. Quand tu échanges une dizaine contre dix unités, tu fais comme avec les cailloux.', '../jeu-films/#retenue', 'Le film de la retenue'],
    hasard: ['En 1654, Blaise Pascal et Pierre de Fermat s’écrivent des lettres pour partager justement la mise d’un jeu arrêté avant la fin. C’est ainsi que commence le calcul des chances.', '../jeu-hasard/', 'Jouer avec le hasard'],
    fracplus: ['Une fraction peut dépasser 1. Cinq quarts d’une pizza, c’est une pizza entière et encore un quart : les fractions comptent aussi ce qui dépasse.', '../jeu-notions/#fractions', 'Les fractions, plus loin']
  },
  parties: [
    { nom: 'Les nombres jusqu’à 999 999', dessin: 'nombres', extrait: true, lignes: [
      ['relation', 'Milliers, centaines, dizaines', 'À relire dans le texte officiel : connaitre et utiliser les relations entre les unités de numération.', 'relationQ', 'jeu-calcul', 'Une ramette contient 500 feuilles. Combien de ramettes pour avoir 10 000 feuilles ?'],
      ['ecritures', 'Lire et écrire un grand nombre', 'À relire dans le texte officiel : lire, écrire et décomposer les nombres entiers jusqu’à 999 999.', 'ecrituresQ', 'jeu-calcul', 'Cherche le nombre d’habitants de trois villes. Lis chaque nombre à voix haute, puis écris-le en lettres.'],
      ['valeur', 'La place de chaque chiffre', 'À relire dans le texte officiel : connaitre la valeur de chaque chiffre selon sa position.', 'valeurQ', 'jeu-calcul', 'Tire six cartes avec un chiffre. Fais le plus grand nombre possible, puis le plus petit.'],
      ['comparer', 'Comparer, encadrer', 'À relire dans le texte officiel : comparer, encadrer et intercaler des nombres entiers.', 'comparerQ', 'jeu-calcul', 'Compare le compteur de deux voitures. Laquelle a roulé le plus ? De combien, à peu près ?'],
      ['ranger', 'Ranger de grands nombres', 'À relire dans le texte officiel : ordonner des nombres entiers, dans l’ordre croissant ou décroissant.', 'rangerQ', 'jeu-calcul', 'Trouve le prix de quatre maisons ou de quatre voitures. Range-les du moins cher au plus cher.'],
      ['droite', 'Placer sur une droite graduée', 'À relire dans le texte officiel : placer un nombre entier sur une demi-droite graduée.', 'droiteQ', 'jeu-calcul', 'Tends une ficelle : un bout vaut 0, l’autre 100 000. Où accroches-tu 50 000 ? Et 10 000 ?'],
      ['suite', 'Passer la dizaine de milliers', 'À relire dans le texte officiel : connaitre la suite des nombres entiers.', 'suiteQ', 'jeu-calcul', 'Regarde un compteur d’eau ou de voiture. Que lira-t-on quand il aura avancé de mille ?'],
      ['arrondi', 'À peu près combien ?', 'À relire dans le texte officiel : utiliser un ordre de grandeur pour prévoir ou vérifier un résultat.', 'arrondiQ', 'jeu-calcul', 'Au magasin, devine à peu près le total du chariot avant la caisse. À combien d’euros es-tu tombé ?']
    ] },
    { nom: 'Les fractions', dessin: 'fractions', extrait: true, lignes: [
      ['fracplus', 'Des fractions plus grandes que 1', 'À relire dans le texte officiel : interpréter, représenter, écrire et lire des fractions, plus petites ou plus grandes que 1.', 'fracPlusQ', 'jeu-fractions', 'Coupe deux pizzas ou deux galettes en quatre. Montre cinq quarts : une entière, et encore un quart.'],
      ['fracent', 'Des entiers dans la fraction', 'À relire dans le texte officiel : écrire une fraction comme la somme d’un entier et d’une fraction plus petite que 1.', 'fracEntQ', 'jeu-fractions', 'Verse sept demi-verres d’eau dans un pot. Combien de verres pleins cela fait-il, et quel reste ?'],
      ['compfrac', 'Comparer deux fractions', 'À relire dans le texte officiel : comparer des fractions.', 'compFracQ', 'jeu-fractions', 'Coupe une pomme en deux, une autre en huit. Que préfères-tu : une moitié, ou trois huitièmes ?'],
      ['egalfrac', 'La même part, autrement', 'À relire dans le texte officiel : reconnaitre et produire des fractions égales.', 'egalFracQ', 'jeu-fractions', 'Plie une feuille en deux et colorie une moitié. Replie-la encore : combien de quarts sont coloriés ?'],
      ['fracdroite', 'Une fraction est un nombre', 'À relire dans le texte officiel : placer une fraction sur une demi-droite graduée.', 'fracDroiteQ', 'jeu-fractions', 'Sur un mètre ruban, plie pour trouver un quart de mètre, puis trois quarts. Combien de centimètres ?'],
      ['addfrac', 'Ajouter et enlever des parts', 'À relire dans le texte officiel : additionner et soustraire des fractions de même dénominateur.', 'addFracQ', 'jeu-fractions', 'Coupe un gâteau en huit. Tu manges un huitième, un grand en mange deux : quelle fraction reste-t-il ?']
    ] },
    { nom: 'Les nombres à virgule', dessin: 'decimaux', extrait: true, lignes: [
      ['dixiemes', 'Dixièmes et centièmes', 'À relire dans le texte officiel : connaitre les fractions décimales, dixièmes et centièmes, et les relations entre elles.', 'deciQ', 'jeu-fractions', 'Sur un mètre ruban, montre un dixième de mètre, puis un centième. Quel objet a cette longueur ?'],
      ['virgule', 'D’où vient la virgule', 'À relire dans le texte officiel : passer d’une fraction décimale à l’écriture à virgule, et retour.', 'virguleQ', 'jeu-fractions', 'Cherche cinq nombres à virgule dans la cuisine. Que comptent les chiffres après la virgule ?'],
      ['decivaleur', 'Glisser dans le tableau', 'À relire dans le texte officiel : connaitre la valeur des chiffres dans un nombre décimal.', 'deciValQ', 'jeu-calcul', 'Mesure ta taille. Écris-la en mètres : quel chiffre compte les mètres, les dixièmes, les centièmes ?'],
      ['decicomp', '3,12 ou 3,5 : lequel est plus grand ?', 'À relire dans le texte officiel : comparer des nombres décimaux.', 'deciCompQ', 'jeu-calcul', 'Compare 1,5 litre et 1,25 litre sur deux bouteilles. Laquelle contient le plus ? Vérifie en versant.'],
      ['deciranger', 'Ranger et intercaler', 'À relire dans le texte officiel : ordonner, encadrer et intercaler des nombres décimaux.', 'deciRangQ', 'jeu-calcul', 'Trouve quatre prix à virgule dans un magasin. Range-les, puis invente un prix entre les deux du milieu.'],
      ['decidroite', 'Entre deux entiers', 'À relire dans le texte officiel : placer un nombre décimal sur une demi-droite graduée.', 'deciDroiteQ', 'jeu-calcul', 'Regarde une règle : entre 3 et 4, il y a dix petits pas. Montre 3,7 cm, puis 3,2 cm.'],
      ['decifois', 'Fois dix, fois cent', 'À relire dans le texte officiel : multiplier et diviser par 10 et par 100.', 'deciFoisQ', 'jeu-calcul', 'Un bonbon coute 0,15 €. Combien coutent dix bonbons ? Et cent ?']
    ] },
    { nom: 'Calculer de tête', dessin: 'calcul', extrait: true, lignes: [
      ['tables', 'Les tables, dans tous les sens', 'À relire dans le texte officiel : mémoriser des faits numériques, dont les tables de multiplication.', 'tablesQ', 'jeu-tables', 'Demande à quelqu’un de t’interroger sur dix produits, au petit déjeuner. Recommence demain.'],
      ['multiples', 'Les multiples', 'À relire dans le texte officiel : reconnaitre les multiples de 2, de 5 et de 10, et ceux des autres tables.', 'multiplesQ', 'jeu-tables', 'Range 24 bouchons en rectangle, de toutes les façons possibles. Essaie ensuite avec 23.'],
      ['fois10', 'Par dix, cent ou mille', 'À relire dans le texte officiel : multiplier et diviser un nombre entier par 10, 100 et 1 000.', 'fois10Q', 'jeu-tables', 'Un pas fait à peu près 50 cm. Quelle distance fais-tu en 100 pas ? Et en 1 000 pas ?'],
      ['doubles', 'Doubles, moitiés, quarts', 'À relire dans le texte officiel : connaitre des doubles, des moitiés, et les façons de décomposer 60 et 100.', 'doublesQ', 'jeu-calcul', 'Prends une recette. Écris les quantités pour deux fois plus de monde, puis pour deux fois moins.'],
      ['compun', 'Jusqu’à l’unité, jusqu’à la centaine', 'À relire dans le texte officiel : trouver le complément d’un nombre à l’unité supérieure ou à la centaine supérieure.', 'compUnQ', 'jeu-monnaie', 'Joue au marchand : on te paie avec un billet de 10 €. Rends la monnaie en avançant petit à petit.'],
      ['addtete', 'Ajouter avec des ruses', 'À relire dans le texte officiel : apprendre des procédures de calcul mental pour additionner et soustraire.', 'addTeteQ', 'jeu-calcul', 'Ajoute 99 à ton année de naissance, sans papier. Explique ta ruse à quelqu’un.'],
      ['foistete', 'Multiplier avec des ruses', 'À relire dans le texte officiel : apprendre des procédures de calcul mental pour multiplier.', 'foisTeteQ', 'jeu-tables', 'Combien de pièces de 25 centimes américains dans un dollar ? Alors combien font 12 × 25 ?']
    ] },
    { nom: 'Poser les opérations', dessin: 'operations', extrait: true, lignes: [
      ['posee', 'De grandes additions et soustractions', 'À relire dans le texte officiel : poser l’addition et la soustraction de nombres entiers.', 'poseeQ', 'jeu-calcul', 'Trouve l’année d’un vieux bâtiment près de chez toi. Pose la soustraction pour connaitre son âge.'],
      ['deciadd', 'Ajouter des nombres à virgule', 'À relire dans le texte officiel : poser l’addition de nombres décimaux.', 'deciAddQ', 'jeu-monnaie', 'Prends un ticket de caisse. Cache le total, et refais l’addition. Trouves-tu pareil ?'],
      ['decisous', 'Enlever des nombres à virgule', 'À relire dans le texte officiel : poser la soustraction de nombres décimaux.', 'deciSousQ', 'jeu-monnaie', 'Mesure deux personnes de la maison, en mètres. Pose la soustraction : quelle est la différence ?'],
      ['foisposee', 'Poser une multiplication', 'À relire dans le texte officiel : poser la multiplication de deux nombres entiers.', 'foisPoseeQ', 'jeu-tables', 'Combien d’heures dans une année ? Pose 365 × 24, et vérifie avec une calculatrice.'],
      ['division', 'Poser une division', 'À relire dans le texte officiel : poser la division par un nombre à un chiffre.', 'divisionQ', 'jeu-tables', 'Un livre a combien de pages ? Partage-les en sept jours : combien de pages chaque soir ?'],
      ['divreste', 'Que faire du reste ?', 'À relire dans le texte officiel : résoudre des problèmes de division, et donner du sens au reste.', 'divResteQ', 'jeu-tables', 'Partage un paquet de biscuits entre les gens de la maison. Que fait-on de ceux qui restent ?']
    ] },
    { nom: 'Les problèmes', dessin: 'problemes', extrait: true, lignes: [
      ['pb1', 'Le tout, les parties, l’écart', 'À relire dans le texte officiel : résoudre des problèmes additifs, à l’aide d’un schéma en barres.', 'pb1Q', 'jeu-calcul', 'Dessine deux barres pour comparer la hauteur de deux tours. Que montre le morceau qui dépasse ?'],
      ['pb2', 'En deux étapes', 'À relire dans le texte officiel : résoudre des problèmes à deux étapes ou plus.', 'pb2Q', 'jeu-calcul', 'Tu as 20 €. Tu achètes trois choses. Écris l’histoire, et fais calculer à un grand ce qui reste.'],
      ['pb3', 'Des parts pareilles', 'À relire dans le texte officiel : résoudre des problèmes multiplicatifs, avec des parts égales.', 'pb3Q', 'jeu-tables', 'Compte les carreaux d’un mur ou d’une tablette de chocolat sans les compter un par un.'],
      ['pb4', 'Trois fois plus, trois fois moins', 'À relire dans le texte officiel : résoudre des problèmes de comparaison multiplicative.', 'pb4Q', 'jeu-tables', 'Trouve un objet trois fois plus long que ton crayon. Vérifie en reportant le crayon.'],
      ['pb6', 'Toutes les façons possibles', 'À relire dans le texte officiel : résoudre des problèmes où l’on compte toutes les possibilités.', 'pb6Q', 'jeu-logique', 'Avec trois hauts et deux bas, combien de tenues ? Pose-les sur le lit et compte.'],
      ['inconnue', 'Le nombre caché', 'À relire dans le texte officiel : trouver un nombre inconnu dans une égalité ou un problème.', 'inconnueQ', 'jeu-algebre', 'Pense à un nombre, double-le, ajoute 6, dis le résultat. L’autre retrouve-t-il ton nombre ?'],
      ['motif', 'Le motif qui grandit', 'À relire dans le texte officiel : trouver la règle d’une suite de motifs qui grandit.', 'motifQ', 'jeu-logique', 'Fais un escalier de carrés avec des morceaux de sucre. Combien en faut-il pour dix marches ?'],
      ['prop', 'Est-ce que tout grandit ensemble ?', 'À relire dans le texte officiel : identifier une situation de proportionnalité.', 'proporQ', 'jeu-cuisine', 'Au magasin, cherche une promotion. Trois paquets coutent-ils vraiment trois fois plus qu’un seul ?'],
      ['proportion', 'La recette pour plus de monde', 'À relire dans le texte officiel : résoudre un problème de proportionnalité.', 'recetteQ', 'jeu-cuisine', 'Choisis une recette pour quatre. Calcule ce qu’il faut pour deux, puis pour huit, et cuisine-la.']
    ] },
    { nom: 'Longueurs, périmètres, aires', dessin: 'longueurs', extrait: true, lignes: [
      ['unites', 'Des mètres à virgule', 'À relire dans le texte officiel : utiliser les unités de longueur et les relations entre elles.', 'unitesQ', 'jeu-mesures', 'Écris ta taille de trois façons : en mètres et centimètres, en centimètres, et avec une virgule.'],
      ['mesurer', 'Mesurer au millimètre', 'À relire dans le texte officiel : mesurer une longueur, et l’écrire avec un nombre décimal.', 'mesurerQ', 'jeu-mesures', 'Mesure cinq petits objets au millimètre. Écris chaque longueur en centimètres, avec une virgule.'],
      ['perimetre', 'Le périmètre : faire le tour', 'À relire dans le texte officiel : calculer le périmètre d’un polygone, d’un carré, d’un rectangle.', 'perimetreQ', 'jeu-mesures', 'Mesure le tour de ta chambre. Combien de mètres de guirlande pour en faire le tour ?'],
      ['aire', 'L’aire : la place à l’intérieur', 'À relire dans le texte officiel : comparer les aires de différentes figures planes, et déterminer des aires en centimètres carrés.', 'aireQ', 'jeu-mesures', 'Pose ta main sur du papier à carreaux et fais le contour. Combien de carreaux couvre-t-elle ?'],
      ['aireper', 'Même aire, un autre tour', 'À relire dans le texte officiel : distinguer l’aire et le périmètre d’une figure.', 'airePerQ', 'jeu-mesures', 'Avec 12 carrés de papier, fais des rectangles différents. Lequel a le plus petit tour ?']
    ] },
    { nom: 'Masses, contenances, monnaie', dessin: 'masses', extrait: true, lignes: [
      ['unitesmasse', 'Du gramme à la tonne', 'À relire dans le texte officiel : utiliser les unités de masse et les relations entre elles.', 'masseQ', 'jeu-mesures', 'Pèse ton cartable. Combien de grammes ? Combien faudrait-il de cartables pour faire une tonne ?'],
      ['contenances', 'Du millilitre au litre', 'À relire dans le texte officiel : utiliser les unités de contenance et les relations entre elles.', 'contenancesQ', 'jeu-mesures', 'Lis la contenance de quatre bouteilles ou flacons. Range-les, puis vérifie en versant de l’eau.'],
      ['prix', 'Le ticket de caisse', 'À relire dans le texte officiel : résoudre des problèmes de prix, avec des nombres décimaux.', 'ticketQ', 'jeu-monnaie', 'Garde un vrai ticket de caisse. Combien a-t-on rendu ? Refais le calcul.']
    ] },
    { nom: 'L’heure et les durées', dessin: 'heure', extrait: true, lignes: [
      ['heure', 'L’heure à la minute près', 'À relire dans le texte officiel : lire et écrire l’heure sur une horloge à aiguilles.', 'heureQ', 'jeu-horloge', 'Toute une journée, dis l’heure à la minute près sur une horloge à aiguilles, matin et soir.'],
      ['uniteduree', 'Soixante, pas cent', 'À relire dans le texte officiel : utiliser les unités de durée, et passer de l’une à l’autre.', 'uniteDureeQ', 'jeu-horloge', 'Combien de temps dure ton film préféré ? Écris la durée en minutes, puis en heures et minutes.'],
      ['durees', 'D’une heure à l’autre', 'À relire dans le texte officiel : calculer une durée entre deux instants.', 'dureesQ', 'jeu-horloge', 'Note l’heure où tu pars et l’heure où tu arrives. Combien de temps a duré le trajet ?'],
      ['pbduree', 'Quand cela finira-t-il ?', 'À relire dans le texte officiel : résoudre des problèmes de durées.', 'pbDureeQ', 'jeu-horloge', 'Un gâteau cuit 35 minutes. À quelle heure le sortir ? Calcule, puis mets un minuteur.']
    ] },
    { nom: 'Angles, droites et figures', dessin: 'figures', extrait: true, lignes: [
      ['angles', 'Aigu, droit, obtus', 'À relire dans le texte officiel : utiliser le lexique et les notations des angles, et comparer des angles.', 'anglesQ', 'jeu-formes', 'Plie deux fois une feuille pour faire un angle droit. Cherche des angles plus ouverts dans la maison.'],
      ['anglesfaire', 'Ouvrir un angle', 'À relire dans le texte officiel : construire un angle droit, un angle aigu ou obtus, ou un angle égal à un autre.', 'anglesFaireQ', 'jeu-formes', 'Ouvre une paire de ciseaux ou un livre : fais un angle aigu, droit, puis obtus.'],
      ['perp', 'Les droites perpendiculaires', 'À relire dans le texte officiel : reconnaitre et tracer des droites perpendiculaires.', 'perpQ', 'jeu-formes', 'Avec le coin d’une feuille, vérifie si le mur est bien perpendiculaire au sol.'],
      ['para', 'Les droites parallèles', 'À relire dans le texte officiel : reconnaitre et tracer des droites parallèles.', 'paraQ', 'jeu-formes', 'Trouve cinq paires de lignes parallèles dehors. Mesure l’écart à deux endroits pour vérifier.'],
      ['triangles', 'La famille des triangles', 'À relire dans le texte officiel : reconnaitre, décrire et construire des triangles particuliers.', 'trianglesQ', 'jeu-formes', 'Avec trois pailles, fais un triangle équilatéral, puis un triangle isocèle.'],
      ['quadri', 'Carré, rectangle, losange', 'À relire dans le texte officiel : reconnaitre, décrire et construire des quadrilatères particuliers.', 'quadriQ', 'jeu-formes', 'Quatre pailles pareilles, quatre boules de pâte : fais un carré, puis penche-le. Quel est son nom ?'],
      ['cercle', 'Le cercle et le disque', 'À relire dans le texte officiel : savoir que les points d’un cercle sont tous à la même distance du centre.', 'cercleQ', 'jeu-formes', 'Un piquet, une ficelle, un bâton : trace un grand cercle dans le sable. La ficelle est le rayon.'],
      ['axes', 'Les plis qui marchent', 'À relire dans le texte officiel : reconnaitre un axe de symétrie d’une figure.', 'axesQ', 'jeu-flocons', 'Écris ton prénom en majuscules. Quelles lettres ont un axe de symétrie ? Vérifie avec un miroir.'],
      ['symetrie', 'Compléter le reflet', 'À relire dans le texte officiel : compléter ou construire une figure symétrique, avec un axe vertical ou horizontal.', 'symetrieQ', 'jeu-pixel', 'Plie une feuille, découpe une forme sur le pli, puis ouvre. Devine le dessin avant d’ouvrir.']
    ] },
    { nom: 'Les solides', dessin: 'solides', extrait: true, lignes: [
      ['solides', 'Cube, pavé, prisme, pyramide', 'À relire dans le texte officiel : reconnaitre, nommer et décrire des solides, dont le prisme droit.', 'solidesQ', 'jeu-formes', 'Cherche dans la cuisine un cylindre, un pavé et un prisme. Combien de faces a chacun ?'],
      ['patron', 'Plier un cube', 'À relire dans le texte officiel : reconnaitre et compléter un patron de cube.', 'patronQ', 'jeu-formes', 'Déplie une petite boite en carton. Dessine son patron, découpe-le et refais la boite.'],
      ['assembler', 'Des assemblages de cubes', 'À relire dans le texte officiel : construire et décrire des assemblages de cubes.', 'assemblerQ', 'jeu-3d-cubes', 'Avec 12 morceaux de sucre, fais un pavé plein. Y a-t-il une autre façon ?']
    ] },
    { nom: 'Les données et le hasard', dessin: 'donnees', extrait: true, lignes: [
      ['enquete', 'Tableaux et diagrammes', 'À relire dans le texte officiel : présenter des données dans un tableau ou un diagramme en barres.', 'enqueteQ', 'jeu-hasard', 'Note chaque jour tes minutes de lecture. À la fin de la semaine, dessine un diagramme en barres.'],
      ['lirebarres', 'Lire pour répondre', 'À relire dans le texte officiel : lire des données dans un tableau ou un diagramme, et les utiliser dans un problème.', 'lireBarresQ', 'jeu-hasard', 'Trouve un graphique dans un journal ou une facture. Que montre la plus grande barre ?'],
      ['hasard', 'Possible, certain, impossible', 'À relire dans le texte officiel : parler du hasard, et comparer des chances dans des cas simples.', 'hasardQ', 'jeu-hasard', 'Lance un dé 30 fois et note les résultats. Chaque nombre est-il sorti autant de fois ?'],
      ['chances', 'Remplir le sac', 'À relire dans le texte officiel : dire une probabilité dans un cas simple, comme une chance sur deux.', 'chancesQ', 'jeu-hasard', 'Mets des bouchons de deux couleurs dans un sac. Tire vingt fois : obtiens-tu ce que tu attendais ?']
    ] },
    { nom: 'Répéter, programmer', dessin: 'code', extrait: true, lignes: [
      ['code', 'Lire un programme', 'À relire dans le texte officiel : comprendre un algorithme simple, avec une répétition.', 'codeQ', 'jeu-robot', 'Écris les étapes pour mettre la table. Quelles étapes se répètent, et combien de fois ?'],
      ['boucle', 'La boucle du robot', 'À relire dans le texte officiel : écrire un programme simple qui utilise une boucle.', 'boucleQ', 'jeu-robot', 'Guide quelqu’un, les yeux fermés, avec trois ordres seulement : avance, tourne à gauche, tourne à droite.']
    ] }
  ]
});
