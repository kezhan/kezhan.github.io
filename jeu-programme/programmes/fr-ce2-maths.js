/* Mathématiques, CE2, France : les lignes des « Objectifs d'apprentissage » du programme de cycle 2 (même forme que fr-cp-maths.js).
 * Le texte entier n'a pas pu être ouvert : toutes les lignes viennent d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vus ; ce n'est pas une citation.
 * Un identifiant déjà pris au CP ou au CE1 désigne la même idée, un an plus loin. max : le plus grand nombre. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce2-maths', pays: 'France', classe: 'CE2', matiere: 'Mathématiques', max: 10000,
  source: { titre: 'Programme de mathématiques du cycle 2, annexe 4 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%204%20%E2%80%93%20Programme%20de%20math%C3%A9matiques%20du%20cycle%202-403821.pdf' },
  parties: [
    { nom: 'Les nombres jusqu’à dix-mille', dessin: 'nombres', extrait: true, lignes: [
      ['compter', 'Compter par mille et par cent', 'Dénombrer des collections en les organisant.', 'compterD', 'jeu-calcul', 'Combien de feuilles dans une ramette de papier ? Et dans deux, puis dans dix ramettes ?'],
      ['construire', 'Préparer un très grand nombre', 'Construire des collections de cardinal donné.', 'construireD', 'jeu-calcul', 'Avec des papiers marqués 1 000, 100, 10 et 1, prépare l’année de ta naissance.'],
      ['relation', 'Dix centaines, un millier', 'Connaitre et utiliser les relations entre les unités de numération.', 'relationD', 'jeu-calcul', 'Il faut 2 400 trombones. Combien de boites de cent achètes-tu ? Vérifie sur une vraie boite.'],
      ['suite', 'La file jusqu’à dix-mille', 'Connaitre la suite écrite et la suite orale des nombres jusqu’à dix-mille.', 'suiteD', 'jeu-calcul', 'Regarde un compteur de voiture ou d’eau. Lis le nombre, puis dis les cinq suivants.'],
      ['ecritures', 'Un nombre, plusieurs habits', 'Connaitre et utiliser diverses représentations d’un nombre et passer de l’une à l’autre.', 'ecrituresD', 'jeu-calcul', 'Trouve l’altitude d’une montagne. Écris-la en lettres, puis en milliers, centaines, dizaines et unités.'],
      ['valeur', 'La place de chaque chiffre', 'Connaitre la valeur des chiffres en fonction de leur position dans un nombre.', 'valeurD', 'jeu-calcul', 'Tire quatre cartes avec un chiffre. Fais le plus grand nombre possible, puis le plus petit.'],
      ['comparer', 'Plus grand, plus petit', 'Comparer, encadrer, intercaler des nombres entiers en utilisant les symboles (=, <, >).', 'comparerD', 'jeu-calcul', 'Compare la hauteur de deux montagnes. Entre quels milliers se trouve chacune ?'],
      ['ranger', 'Ranger de grands nombres', 'Ordonner des nombres dans l’ordre croissant ou décroissant.', 'rangerD', 'jeu-calcul', 'Demande l’année de naissance de cinq personnes. Range-les de la plus ancienne à la plus récente.'],
      ['droite', 'La ligne des grands nombres', 'Savoir placer des nombres sur une demi-droite graduée.', 'droiteD', 'jeu-mesures', 'Trace une ligne de 10 cm. À gauche écris 0, à droite 10 000. Où va 5 000 ? Et 2 500 ?']
    ] },
    { nom: 'Les fractions', dessin: 'fractions', extrait: true, lignes: [
      ['egalfrac', 'Une moitié, deux quarts', 'Savoir établir des égalités de fractions inférieures ou égales à 1.', 'egalFracD', 'jeu-fractions', 'Plie une feuille en deux, puis encore en deux. Combien de quarts recouvrent une moitié ?'],
      ['mesfrac', 'Une unité et un petit bout', 'Partager une unité de longueur en fractions d’unité et mesurer des longueurs non entières par rapport à cette unité.', 'mesFracD', 'jeu-fractions', 'Prends une bande de papier comme unité et plie-la en quatre. Mesure une table avec elle.'],
      ['compfrac', 'Quelle fraction est la plus grande ?', 'Comparer des fractions inférieures à 1.', 'compFracD', 'jeu-fractions', 'Partage deux feuilles pareilles : une en 3, l’autre en 6. Que vaut-il mieux, 2 parts ou 3 ?'],
      ['addfrac', 'Ajouter des parts différentes', 'Additionner et soustraire des fractions.', 'addFracD', 'jeu-fractions', 'Verse un demi-verre d’eau, puis un quart de verre. Quelle fraction du verre est pleine ?']
    ] },
    { nom: 'Les opérations', dessin: 'operations', extrait: true, lignes: [
      ['posee', 'Poser une opération', 'Poser et effectuer des additions et des soustractions en colonnes.', 'poseeD', 'jeu-calcul', 'Cherche deux altitudes de montagnes. Pose la soustraction pour trouver l’écart, puis vérifie.'],
      ['foisposee', 'Poser une multiplication', 'Poser et effectuer des multiplications d’un nombre à deux ou trois chiffres par un nombre à un ou deux chiffres.', 'foisPoseeD', 'jeu-tables', 'Combien d’heures dans un mois de 30 jours ? Pose la multiplication sur une feuille.'],
      ['division', 'Le signe ÷', 'Comprendre le sens de la division et utiliser le symbole « ÷ ».', 'divisionD', 'jeu-tables', 'Partage un paquet de biscuits entre tous. Écris la division qui raconte le partage.']
    ] },
    { nom: 'Le calcul dans la tête', dessin: 'tete', extrait: true, lignes: [
      ['tables', 'Les tables d’addition', 'Connaitre dans les deux sens les tables d’addition.', 'tablesD', 'jeu-3d-sentier', 'Tire deux cartes. Dis la somme, puis les deux soustractions qui vont avec.'],
      ['tablesx', 'Toutes les tables', 'Connaitre dans les deux sens les tables de multiplication.', 'tablesxD', 'jeu-tables', 'Lance deux dés, ajoute 3 à chacun et multiplie. Le plus rapide gagne le tour.'],
      ['doubles', 'Doubles et moitiés', 'Connaitre des faits multiplicatifs usuels.', 'usuelsD', 'jeu-tables', 'Prends une recette pour six. Écris les quantités pour douze, puis pour trois.'],
      ['fois10', 'Dix fois, cent fois plus', 'Multiplier un nombre entier par 10 ou par 100.', 'fois10D', 'jeu-tables', 'Combien coutent 100 baguettes ? Et 10 livres ? Trouve le prix sans poser l’opération.'],
      ['plus9', 'Ajouter 8, 19 ou 39', 'Ajouter 8, 9, 18, 19, 28, 29, 38 ou 39 à un nombre.', 'plus9D', 'jeu-3d-sentier', 'Un jeu à 39 euros et un autre à 47 euros. Trouve le total de tête, et explique ta ruse.'],
      ['moins9', 'Enlever 19, 29 ou 39', 'Soustraire 9, 19, 29 ou 39 à un nombre.', 'moins9D', 'jeu-3d-sentier', 'Pars de 200 et enlève 19, encore et encore. Jusqu’où descends-tu ?'],
      ['fois48', 'Fois 4 et fois 8', 'Multiplier un nombre entier par 4 ou par 8.', 'fois48D', 'jeu-tables', 'Compte les pieds de toutes les chaises de la maison en doublant deux fois.'],
      ['foisdiz', 'Sept fois soixante', 'Multiplier un nombre inférieur à 10 par un nombre entier de dizaines.', 'foisDizD', 'jeu-tables', 'Une minute, c’est 60 secondes. Combien de secondes dans 3, 5, puis 8 minutes ?'],
      ['produit', 'Trente-quatre fois six', 'À relire dans le texte officiel : calculer le produit d’un nombre entre 11 et 99 par un nombre plus petit que 10, en coupant le plus grand.', 'produitD', 'jeu-tables', 'Compte les carreaux d’un mur de 6 rangées : les dizaines d’abord, puis le reste.']
    ] },
    { nom: 'Les problèmes', dessin: 'problemes', extrait: true, lignes: [
      ['pb1', 'Le tout, le morceau, l’écart', 'Résoudre des problèmes additifs en une étape de types parties-tout et comparaison.', 'pb1D', 'jeu-calcul', 'Cherche les habitants de deux villages près de chez toi. Lequel en a le plus, et de combien ?'],
      ['pb2', 'En deux étapes', 'Résoudre des problèmes additifs en deux étapes.', 'pb2D', 'jeu-calcul', 'Sur un ticket de caisse, choisis deux articles et trouve ce qui reste sur 50 euros.'],
      ['pb3', 'Paquets et partages', 'Résoudre des problèmes multiplicatifs en une étape.', 'pb3D', 'jeu-tables', 'Combien de verres d’eau boit ta famille en une semaine ? Écris le calcul.'],
      ['pb4', 'Trois fois plus, trois fois moins', 'Résoudre des problèmes de comparaison multiplicative en une étape.', 'pb4D', 'jeu-tables', 'Trouve à la maison un objet deux fois plus long qu’un autre. Vérifie en mesurant.'],
      ['pb5', 'Multiplier, puis ajouter', 'Résoudre des problèmes mixtes en deux étapes.', 'pb5D', 'jeu-calcul', 'Prépare un gouter : trois paquets pareils et une boisson. Combien cela coute-t-il ?'],
      ['pb6', 'Combien de tenues ?', 'Résoudre des problèmes mettant en jeu des produits cartésiens.', 'pb6D', 'jeu-logique', 'Pose trois hauts et deux pantalons sur le lit. Combien de tenues différentes peux-tu faire ?']
    ] }
    //SUITE
  ]
});
