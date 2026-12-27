/* Mathématiques, CE1, France : chaque ligne des « Objectifs d'apprentissage » du programme de cycle 2, mot pour mot (même forme que fr-cp-maths.js).
 * Un identifiant déjà pris au CP désigne la même idée, un an plus loin. max : le plus grand nombre. suite : ce qui n'est pas encore là, dit à l'enfant et au parent. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce1-maths', pays: 'France', classe: 'CE1', matiere: 'Mathématiques', max: 1000, suite: 'La suite du CE1 arrive : la monnaie, l’heure, les figures.',
  source: { titre: 'Programme de mathématiques du cycle 2, annexe 4 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%204%20%E2%80%93%20Programme%20de%20math%C3%A9matiques%20du%20cycle%202-403821.pdf' },
  parties: [
    { nom: 'Les nombres jusqu’à mille', dessin: 'nombres', lignes: [
      ['compter', 'Compter par cent et par dix', 'Dénombrer des collections en les organisant.', 'compterM', 'jeu-calcul', 'Compte les grains de riz d’une cuillère. Fais des tas de dix, puis des tas de cent.'],
      ['construire', 'Préparer un grand nombre', 'Construire des collections de cardinal donné.', 'construireM', 'jeu-calcul', 'Avec des papiers marqués 100, 10 et 1, prépare le nombre qu’on te dicte.'],
      ['relation', 'Dix dizaines, une centaine', 'Connaitre et utiliser la relation entre unités et dizaines, entre dizaines et centaines, entre unités et centaines.', 'relationM', 'jeu-calcul', 'Cherche une grosse boîte : trombones, cotons-tiges… Combien de paquets de dix pourrait-on faire ?'],
      ['suite', 'La file jusqu’à mille', 'Connaitre la suite écrite et la suite orale des nombres jusqu’à mille.', 'suiteM', 'jeu-calcul', 'Ouvre un gros livre au hasard. Lis le numéro de la page, puis dis les cinq suivants.'],
      ['ecritures', 'Un nombre, plusieurs habits', 'Connaitre et utiliser diverses représentations d’un nombre et passer de l’une à l’autre.', 'ecrituresM', 'jeu-calcul', 'Trouve un nombre à trois chiffres sur un emballage. Écris-le en lettres, puis en centaines, dizaines et unités.'],
      ['valeur', 'Centaines, dizaines, unités', 'Connaitre la valeur des chiffres en fonction de leur position dans un nombre.', 'valeurM', 'jeu-calcul', 'Tire trois cartes avec un chiffre. Fais le plus grand nombre possible, puis le plus petit.'],
      ['comparer', 'Plus grand, plus petit', 'Comparer, encadrer, intercaler des nombres entiers en utilisant les symboles (=, <, >).', 'comparerM', 'jeu-calcul', 'Compare le poids de deux paquets de la cuisine, en grammes. Lequel est le plus lourd ?'],
      ['ranger', 'Ranger des nombres', 'Ordonner des nombres dans l’ordre croissant ou décroissant.', 'rangerM', 'jeu-calcul', 'Prends cinq livres. Range-les selon leur nombre de pages.'],
      ['mots', 'Supérieur, inférieur, compris entre', 'Comprendre et savoir utiliser les expressions « égal à », « supérieur à », « inférieur à », « compris entre … et … ».', 'motsM', 'jeu-calcul', 'Pense à un nombre jusqu’à mille. L’autre le cherche, et tu réponds « supérieur » ou « inférieur ».'],
      ['droite', 'La ligne des nombres', 'Savoir placer des nombres sur une demi-droite graduée.', 'droiteM', 'jeu-mesures', 'Regarde un verre doseur : que vaut chaque petit trait ? Verse 250 millilitres d’eau.'],
      ['ordinaux', 'Du premier au centième', 'Connaitre les nombres ordinaux jusqu’à cent.', 'ordinauxM', '', 'Dans un livre, trouve le trentième mot d’une page. Compte par lignes si tu peux.'],
      ['gobelets', 'La course', 'Comprendre et utiliser les nombres ordinaux.', 'courseM', '', 'Faites une course à plusieurs. Dis la place de chacun, puis qui est juste avant et juste après toi.'],
      ['rang', 'Quelle place ?', 'Repérer un rang ou une position dans une file orientée ou dans une liste d’objets ou de personnes.', 'rangM', '', 'Cherche ta chanson préférée dans une longue liste. À quelle place est-elle ?'],
      ['devant', 'Combien avant lui ?', 'Faire le lien entre le rang d’un objet dans une liste et le nombre d’éléments qui le précèdent.', 'devantM', '', 'Prends un ticket ou une place dans une file. Combien de personnes passent avant toi ?'],
      ['motifs', 'Des suites qui continuent', 'Utiliser les nombres ordinaux dans le cadre de suite de symboles, de lettres ou de nombres.', 'motifsM', '', 'Fais un collier où trois couleurs se répètent. Devine la couleur de la vingtième perle, puis vérifie.']
    ] },
    { nom: 'Les fractions', dessin: 'fractions', extrait: true, lignes: [
      ['fracun', 'Un demi, un tiers, un quart', 'Savoir interpréter, représenter, écrire et lire les fractions 1/2, 1/3, 1/4, 1/5, 1/6, 1/8 et 1/10.', 'fracUnM', 'jeu-fractions', 'Plie une bande de papier en quatre parts égales. Colorie un quart. Et si tu la plies en huit ?'],
      ['frac', 'Trois quarts, deux tiers', 'Savoir interpréter, représenter, écrire et lire des fractions inférieures ou égales à 1.', 'fracM', 'jeu-fractions', 'Coupe une pomme en quatre avec un grand. Mange trois quarts. Que reste-t-il ?'],
      ['motsfrac', 'Numérateur, dénominateur', 'Connaitre et utiliser les mots « dénominateur » et « numérateur ».', 'motsFracM', 'jeu-fractions', 'Écris une fraction. Explique à un grand ce que dit le nombre du haut, puis celui du bas.'],
      ['compfrac', 'Qui a le plus de parts ?', 'Comparer des fractions ayant le même dénominateur.', 'compFracM', 'jeu-fractions', 'Partage une tablette en parts égales. Montre deux sixièmes, puis cinq sixièmes : que vois-tu ?'],
      ['compun', 'Un tiers ou un sixième ?', 'Comparer des fractions dont le numérateur est 1.', 'compUnM', 'jeu-fractions', 'Verse un verre d’eau en deux parts égales, puis un autre en quatre. Quelle part préfères-tu ?'],
      ['addfrac', 'Ajouter des parts', 'Additionner et soustraire des fractions de même dénominateur.', 'addFracM', 'jeu-fractions', 'Pose huit cartes en ligne : c’est le tout. Prends-en deux, puis trois. Quelle fraction as-tu ?']
    ] },
    { nom: 'Les opérations', dessin: 'operations', extrait: true, lignes: [
      ['posee', 'Poser une opération', 'Poser et effectuer des additions et des soustractions en colonnes.', 'poseeM', 'jeu-calcul', 'Prends deux nombres de pages. Pose l’addition sur une feuille, puis vérifie avec un grand.'],
      ['fois', 'Le signe ×', 'Comprendre et utiliser le symbole « × ».', 'foisM', 'jeu-tables', 'Cherche des objets en rangées : œufs, carreaux, chocolat. Écris la multiplication.'],
      ['commut', 'Dans un sens ou dans l’autre', 'Comprendre et savoir que la multiplication est commutative.', 'commutM', 'jeu-tables', 'Fais trois rangées de cinq pâtes. Regarde-les de côté : combien de rangées vois-tu ?']
    ] },
    { nom: 'Le calcul dans la tête', dessin: 'tete', extrait: true, lignes: [
      ['tables', 'Les tables d’addition', 'Connaitre dans les deux sens les tables d’addition.', 'tablesM', 'jeu-3d-sentier', 'Tire deux cartes et dis la somme. Puis cache une carte : quelqu’un la retrouve-t-il ?'],
      ['tablesx', 'Les tables de multiplication', 'Connaitre dans les deux sens les tables de multiplication.', 'tablesxM', 'jeu-tables', 'Monte l’escalier en disant la table de 3, une marche par nombre. Redescends sans regarder.'],
      ['doubles', 'Doubles, moitiés et 25', 'Connaitre des faits multiplicatifs usuels.', 'usuelsM', 'jeu-tables', 'Double une recette : écris deux fois chaque quantité. Un grand vérifie avec toi.'],
      ['pmdiz', 'Des dizaines, des centaines', 'À relire dans le texte officiel : ajouter ou soustraire des dizaines entières, des centaines entières.', 'pmdizM', 'jeu-3d-sentier', 'Prends un nombre de pages. Ajoute 30, puis 200, puis enlève 30, sans rien écrire.'],
      ['fois10', 'Dix fois plus', 'Multiplier par 10 un nombre inférieur à 100.', 'fois10M', 'jeu-tables', 'Combien de doigts ont toutes les personnes de ta classe ? Trouve sans compter un par un.'],
      ['plus9', 'Ajouter 9, 19 ou 29', 'Ajouter 9, 19 ou 29 à un nombre.', 'plus9M', 'jeu-3d-sentier', 'Un jouet à 19 euros, un autre à 34 euros. Trouve le total de tête, et explique ta ruse.'],
      ['moins9', 'Enlever 9 par ruse', 'Soustraire 9 à un nombre.', 'moins9M', 'jeu-3d-sentier', 'Pars de 100 et enlève 9, encore et encore. Regarde les chiffres : que remarques-tu ?'],
      ['moinsp', 'Enlever un petit nombre', 'Soustraire un nombre inférieur à 9 à un nombre.', 'moinspM', 'jeu-3d-sentier', 'Lance un dé et enlève-le de 100. Continue : qui arrive à zéro le premier ?'],
      ['moitie', 'La moitié d’un grand nombre', 'Déterminer la moitié d’un nombre pair.', 'moitieM', 'jeu-fractions', 'Pèse un paquet de farine de cuisine. Verse la moitié dans un bol, et vérifie.'],
      ['produit', 'Treize fois sept', 'Calculer le produit d’un nombre compris entre 11 et 19 par un nombre inférieur à 10.', 'produitM', 'jeu-tables', 'Compte les carreaux d’un mur : une grande partie de dix, puis le reste. Ajoute les deux.']
    ] },
    { nom: 'Les problèmes', dessin: 'problemes', extrait: true, lignes: [
      ['pb1', 'Le tout, le morceau, l’écart', 'Résoudre des problèmes additifs en une étape de types parties-tout et comparaison.', 'pb1M', 'jeu-calcul', 'Compare deux tailles de la famille. Combien de centimètres de plus pour le plus grand ?'],
      ['pb2', 'En deux étapes', 'Résoudre des problèmes additifs en deux étapes.', 'pb2M', 'jeu-calcul', 'Raconte ta collection : ce que tu avais, ce que tu as reçu, puis donné. Pose la question.'],
      ['pb3', 'Paquets et partages', 'Résoudre des problèmes multiplicatifs en une étape.', 'pb3M', 'jeu-tables', 'Mets la table : combien de couverts en tout ? Cherche une multiplication qui le dit.']
    ] },
    { nom: 'Longueurs et masses', dessin: 'longueurs', extrait: true, lignes: [
      ['unites', 'Mètre, centimètre, kilomètre', 'Connaitre et utiliser les unités mètre, centimètre, kilomètre et les symboles associés (m, cm et km).', 'unitesM', 'jeu-mesures', 'Sur la route, cherche des panneaux avec des kilomètres. Que disent-ils ?'],
      ['choisir', 'La bonne unité', 'Choisir l’unité la mieux adaptée pour exprimer une longueur.', 'choisirM', 'jeu-mesures', 'Choisis trois choses à la maison. Pour chacune, dis : en centimètres ou en mètres ?'],
      ['cent', 'D’une unité à l’autre', 'Connaitre les relations entre les unités de longueur usuelles.', 'relationsM', 'jeu-mesures', 'Mesure une table en centimètres. Puis dis sa longueur avec des mètres et des centimètres.'],
      ['regle', 'Bien poser la règle', 'Savoir mesurer la longueur d’un segment en utilisant une règle graduée.', 'regleM', 'jeu-mesures', 'Mesure un crayon en partant du zéro, puis en partant du 3. Que faut-il faire ?'],
      ['segments', 'Plus long, plus court', 'Comparer des longueurs.', 'longueursM', 'jeu-mesures', 'Faites un concours de saut. Mesurez chaque saut, puis rangez-les du plus court au plus long.'],
      ['reperes', 'Des longueurs à retenir', 'Connaitre quelques longueurs de référence.', 'reperesM', 'jeu-mesures', 'Trouve chez toi quelque chose qui mesure 1 cm, puis 10 cm, puis 1 m.'],
      ['estimer', 'À peu près combien ?', 'Estimer la longueur d’un objet du quotidien.', 'estimerM', 'jeu-mesures', 'Devine la longueur de ton lit. Écris-la, puis mesure. Étais-tu loin ?'],
      ['balance', 'Le plus lourd, le plus léger', 'Savoir identifier l’objet le plus léger (ou le plus lourd) parmi deux ou trois objets de volumes proches en les soupesant ou en utilisant une balance pour les peser.', 'balanceM', 'jeu-mesures', 'Prends trois fruits de la même taille. Soupèse-les, range-les, puis vérifie sur une balance.'],
      ['unitesmasse', 'Gramme et kilogramme', 'Connaitre et utiliser les unités gramme et kilogramme et les symboles associés (g, kg).', 'unitesMasseM', 'jeu-mesures', 'Avec un grand, pèse la farine d’un gâteau. Lis les grammes sur la balance.'],
      ['kilo', 'Mille grammes', 'Savoir que 1 kg est égal à 1 000 g.', 'kiloM', 'jeu-mesures', 'Dans le placard, trouve des paquets qui font 1 kg ensemble. Lis les étiquettes.'],
      ['masses', 'Comparer des masses', 'Comparer des masses.', 'massesM', 'jeu-mesures', 'Au marché, pèse deux fruits différents. De combien de grammes l’un dépasse-t-il l’autre ?'],
      ['repmasse', 'Des masses à retenir', 'Disposer de quelques masses de référence.', 'repMasseM', 'jeu-mesures', 'Pèse un œuf, une pomme et une brique de lait. Retiens ces trois nombres.'],
      ['estmasse', 'Grammes ou kilos ?', 'Estimer la masse d’objets du quotidien en gramme ou en kilogramme.', 'estMasseM', 'jeu-mesures', 'Soupèse ton cartable et devine sa masse. Puis pèse-le. Étais-tu loin ?']
    ] }
  ]
});
