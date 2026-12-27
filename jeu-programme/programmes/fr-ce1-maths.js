/* Mathématiques, CE1, France : chaque ligne des « Objectifs d'apprentissage » du programme de cycle 2, mot pour mot (même forme que fr-cp-maths.js).
 * Un identifiant déjà pris au CP désigne la même idée, un an plus loin. max : le plus grand nombre. suite : ce qui n'est pas encore là, dit à l'enfant et au parent. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce1-maths', pays: 'France', classe: 'CE1', matiere: 'Mathématiques', max: 1000, suite: 'Les autres parties du CE1 arrivent : les opérations, les problèmes, les mesures et les figures.',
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
    ] }
  ]
});
