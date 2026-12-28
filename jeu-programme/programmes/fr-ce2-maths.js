/* Mathématiques, CE2, France : les lignes des « Objectifs d'apprentissage » du programme de cycle 2 (même forme que fr-cp-maths.js).
 * Le texte entier n'a pas pu être ouvert : toutes les lignes viennent d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vus ; ce n'est pas une citation.
 * Un identifiant déjà pris au CP ou au CE1 désigne la même idée, un an plus loin. max : le plus grand nombre. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce2-maths', pays: 'France', classe: 'CE2', matiere: 'Mathématiques', max: 10000,
  carte: { dit: 'On va jusqu’à dix-mille, on pose de grands calculs, on trace.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g stroke="#2f6b46" stroke-width="1.500" stroke-linejoin="round"><path fill="#7fcf9b" d="M18 18h38v38H18z"/><path fill="#a9e2bc" d="M18 18 30 5h38L56 18z"/><path fill="#5fb37e" d="M56 18 68 5v38L56 56z"/></g><path d="M18 21.8h38l12-13M21.8 56V18l12-13M18 25.6h38l12-13M25.6 56V18l12-13M18 29.4h38l12-13M29.4 56V18l12-13M18 33.2h38l12-13M33.2 56V18l12-13M18 37.0h38l12-13M37.0 56V18l12-13M18 40.8h38l12-13M40.8 56V18l12-13M18 44.6h38l12-13M44.6 56V18l12-13M18 48.4h38l12-13M48.4 56V18l12-13M18 52.2h38l12-13M52.2 56V18l12-13" stroke="#2f6b46" stroke-width=".5" fill="none"/></svg>' },
  source: { titre: 'Programme de mathématiques du cycle 2, annexe 4 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%204%20%E2%80%93%20Programme%20de%20math%C3%A9matiques%20du%20cycle%202-403821.pdf' },
  parties: [
    { nom: 'Les nombres jusqu’à dix-mille', dessin: 'nombres', extrait: true, lignes: [
      ['compter', 'Compter par mille et par cent', 'Dénombrer des collections en les organisant.', 'compterD', 'jeu-calcul', 'Combien de feuilles dans une ramette de papier ? Et dans deux, puis dans dix ramettes ?'],
      ['construire', 'Préparer un grand nombre', 'Construire des collections de cardinal donné.', 'construireD', 'jeu-calcul', 'Avec des papiers marqués 1 000, 100, 10 et 1, prépare l’année de ta naissance.'],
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
      ['compfrac', 'Comparer des fractions', 'Comparer des fractions inférieures à 1.', 'compFracD', 'jeu-fractions', 'Partage deux feuilles pareilles : une en 3, l’autre en 6. Que vaut-il mieux, 2 parts ou 3 ?'],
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
      ['pb4', 'Fois plus, fois moins', 'Résoudre des problèmes de comparaison multiplicative en une étape.', 'pb4D', 'jeu-tables', 'Trouve à la maison un objet deux fois plus long qu’un autre. Vérifie en mesurant.'],
      ['pb5', 'Multiplier, puis ajouter', 'Résoudre des problèmes mixtes en deux étapes.', 'pb5D', 'jeu-calcul', 'Prépare un gouter : trois paquets pareils et une boisson. Combien cela coute-t-il ?'],
      ['pb6', 'Combien de tenues ?', 'Résoudre des problèmes mettant en jeu des produits cartésiens.', 'pb6D', 'jeu-logique', 'Pose trois hauts et deux pantalons sur le lit. Combien de tenues différentes peux-tu faire ?']
    ] },
    { nom: 'Les longueurs et les périmètres', dessin: 'longueurs', extrait: true, lignes: [
      ['unites', 'Du millimètre au kilomètre', 'Connaitre et utiliser les unités mètre, décimètre, centimètre, millimètre, kilomètre et les symboles associés (m, dm, cm, mm, km).', 'unitesD', 'jeu-mesures', 'Regarde ta règle : trouve un millimètre, un centimètre, un décimètre. Trouve un objet pour chacun.'],
      ['choisir', 'La bonne unité', 'Choisir l’unité la mieux adaptée pour exprimer une longueur.', 'choisirD', 'jeu-mesures', 'Choisis cinq choses autour de toi. Dis avec quelle unité tu mesurerais chacune.'],
      ['cent', 'Dix, cent ou mille', 'Connaitre les relations entre les unités de longueur usuelles.', 'relationsD', 'jeu-mesures', 'Mets bout à bout des bandes de 1 dm. Combien en faut-il pour faire 1 m ?'],
      ['tracerseg', 'Tracer au millimètre', 'À relire dans le texte officiel : tracer un segment dont on connait la longueur, en utilisant la règle graduée.', 'tracerSegD', 'jeu-mesures', 'Trace un trait de 7 cm 4 mm. Échange avec quelqu’un et vérifiez vos deux traits.'],
      ['segments', 'Plus long ou plus court ?', 'Comparer des longueurs.', 'segmentsD', 'jeu-mesures', 'Mesure deux livres, l’un en millimètres, l’autre en centimètres. Lequel est le plus haut ?'],
      ['reperes', 'Des longueurs à retenir', 'Disposer de quelques longueurs de référence.', 'reperesD', 'jeu-mesures', 'Mesure ton doigt, ta main et ton pas. Note-les : ce sont tes mesures à toi.'],
      ['estimer', 'À vue d’œil', 'Estimer la longueur d’un objet ou une distance.', 'estimerD', 'jeu-mesures', 'Combien de mètres jusqu’à la porte ? Annonce un nombre, puis compte tes grands pas.'],
      ['perimetre', 'Faire tout le tour', 'Savoir ce qu’est le périmètre d’une figure plane.', 'perimetreD', 'jeu-mesures', 'Pose une ficelle tout autour d’un livre, puis déplie-la : voilà son périmètre.'],
      ['compas', 'Comparer avec un compas', 'Comparer le périmètre de plusieurs polygones sans règle graduée, en utilisant un compas.', 'compasD', 'jeu-formes', 'Dessine deux triangles. Reporte leurs côtés au compas sur une ligne : lequel va le plus loin ?'],
      ['perimregle', 'Mesurer un périmètre', 'Déterminer le périmètre d’un polygone en utilisant une règle graduée.', 'perimRegleD', 'jeu-mesures', 'Trace une figure à quatre côtés. Mesure chaque côté, puis calcule son périmètre.']
    ] },
    { nom: 'Les masses et les contenances', dessin: 'longueurs', extrait: true, lignes: [
      ['unitesmasse', 'Gramme, kilogramme, tonne', 'Connaitre et utiliser les unités gramme, kilogramme et tonne et les symboles associés (g, kg, t).', 'unitesMasseD', 'jeu-mesures', 'Lis la masse écrite sur trois paquets de la cuisine. Lesquelles sont en grammes ?'],
      ['choisirmasse', 'Grammes ou tonnes ?', 'Choisir l’unité la mieux adaptée pour exprimer une masse.', 'choisirMasseD', 'jeu-mesures', 'Dis cinq choses que tu vois par la fenêtre. Se pèsent-elles en g, en kg ou en t ?'],
      ['kilo', 'Mille grammes, mille kilos', 'Connaitre les relations entre les unités de masse usuelles.', 'kiloD', 'jeu-mesures', 'Avec des paquets de la cuisine, fais exactement 1 kg. Quels paquets as-tu pris ?'],
      ['masses', 'Lequel est le plus lourd ?', 'Comparer des masses.', 'massesD', 'jeu-mesures', 'Pèse deux fruits sur une balance de cuisine. Lequel est le plus lourd, et de combien ?'],
      ['repmasse', 'Des masses à retenir', 'Disposer de quelques masses de référence.', 'repMasseD', 'jeu-mesures', 'Porte un litre de lait : c’est 1 kg. Trouve un objet plus lourd et un plus léger.'],
      ['estmasse', 'Combien ça pèse ?', 'Estimer la masse d’un objet.', 'estMasseD', 'jeu-mesures', 'Prends un objet dans la main, dis sa masse, puis pèse-le. De combien t’es-tu trompé ?'],
      ['contenances', 'Qui contient le plus ?', 'Comparer les contenances de différents objets.', 'contenancesD', 'jeu-mesures', 'Prends deux récipients de formes différentes. Remplis-les avec le même verre et compte.'],
      ['unitescont', 'Litre, décilitre, centilitre', 'Connaitre et utiliser les unités litre, décilitre et centilitre et les symboles associés (L, dL et cL).', 'unitesContD', 'jeu-mesures', 'Cherche L et cL sur les bouteilles et les pots de la cuisine. Range-les dans l’ordre.'],
      ['litre', 'Remplir un litre', 'Savoir que 1 L est égal à 10 dL et également à 100 cL.', 'litreD', 'jeu-mesures', 'Avec un verre doseur, verse 10 fois 1 dL dans une bouteille d’un litre. Est-elle pleine ?']
    ] },
    { nom: 'La monnaie', dessin: 'monnaie', extrait: true, lignes: [
      ['addeuro', 'Ajouter des prix à virgule', 'Poser et effectuer des additions de montants en euro.', 'addEuroD', 'jeu-monnaie', 'Prends deux prix sur un ticket de caisse. Pose l’addition, les virgules bien alignées.'],
      ['souseuro', 'Ce qu’il reste', 'Poser et effectuer des soustractions de montants en euro.', 'sousEuroD', 'jeu-monnaie', 'Choisis un article dans un catalogue. Que resterait-il d’un billet de 20 euros ?']
    ] },
    { nom: 'L’heure et les durées', dessin: 'heure', extrait: true, lignes: [
      ['heure', 'Lire l’heure à la minute', 'À relire dans le texte officiel : lire l’heure sur une horloge à aiguilles, en heures et en minutes.', 'heureD', 'jeu-horloge', 'Trois fois dans la journée, lis l’heure sur une horloge à aiguilles, à la minute près.'],
      ['aiguilles', 'Placer les aiguilles', 'À relire dans le texte officiel : positionner les aiguilles d’une horloge pour montrer une heure donnée, en heures et en minutes.', 'aiguillesD', 'jeu-horloge', 'Fabrique une horloge en carton. Montre l’heure du film de ce soir.'],
      ['uniteduree', 'Soixante minutes', 'À relire dans le texte officiel : savoir qu’une heure est égale à 60 minutes, une demi-heure à 30 minutes et un quart d’heure à 15 minutes.', 'dureeUD', 'jeu-horloge', 'Cherche la durée d’un film, écrite en minutes. Combien d’heures et de minutes cela fait-il ?'],
      ['durees', 'Du début à la fin', 'À relire dans le texte officiel : comparer et mesurer des durées écoulées entre deux instants.', 'dureesD', 'jeu-horloge', 'Note l’heure au début et à la fin du repas. Combien de temps a-t-il duré ?'],
      ['pbduree', 'Arriver à l’heure', 'À relire dans le texte officiel : résoudre des problèmes à une ou deux étapes impliquant des durées.', 'pbDureeD', 'jeu-horloge', 'À quelle heure faut-il se lever pour être à l’école à l’heure ? Compte chaque étape.']
    ] },
    { nom: 'Les solides', dessin: 'solides', extrait: true, lignes: [
      ['nomsolides', 'Le nom des solides', 'Nommer un cube, une boule, un pavé, un cône, une pyramide ou un cylindre.', 'nomSolidesD', 'jeu-3d-cubes', 'Trouve dans la maison un objet pour chacun des six solides. Lequel est le plus dur à trouver ?'],
      ['face', 'Faces, arêtes, sommets', 'Décrire un cube, un pavé ou une pyramide en utilisant les termes « face », « sommet » et « arête ».', 'decrireD', 'jeu-3d-cubes', 'Prends une boite. Colle une gommette sur chaque sommet, et compte-les.'],
      ['faces', 'Les faces du pavé', 'Connaitre le nombre et la nature des faces d’un cube ou d’un pavé.', 'facesD', 'jeu-3d-cubes', 'Trace le tour de chaque face d’une boite. Quels rectangles sont pareils ?'],
      ['assembler', 'Construire un solide', 'Construire un cube, un pavé ou une pyramide.', 'batirD', 'jeu-3d-cubes', 'Avec des pailles et de la pâte à modeler, construis un cube, puis une pyramide.'],
      ['patron', 'Plier un cube', 'Construire un cube à partir d’un patron.', 'patronD', 'jeu-3d-cubes', 'Dessine six carrés qui se touchent, découpe, plie. Est-ce que cela fait un cube ?']
    ] },
    { nom: 'Les figures', dessin: 'figures', extrait: true, lignes: [
      ['sommets', 'Les mots de la géométrie', 'Utiliser le vocabulaire géométrique approprié.', 'motsGeoD', 'jeu-formes', 'Cherche dehors un panneau à trois, quatre ou huit côtés. Montre un sommet et une diagonale.'],
      ['verifregle', 'Règle, équerre, compas', 'Utiliser la règle graduée, l’équerre et le compas comme instruments de tracé.', 'outilsD', 'jeu-formes', 'Trace un cercle au compas, puis un angle droit à l’équerre avec son sommet au centre.'],
      ['codage', 'Les petits signes', 'Connaitre et utiliser le codage d’un angle droit et celui qui indique que des segments ont la même longueur.', 'codageD', 'jeu-formes', 'Dessine un rectangle à main levée. Ajoute les signes pour dire ce qui est égal et droit.'],
      ['nomformes', 'Reconnaitre les figures', 'Reconnaitre, nommer et décrire le carré, le rectangle, le triangle, le triangle rectangle et le losange.', 'nomFormesD', 'jeu-formes', 'Trouve un losange dans la maison ou dans la rue. Comment sais-tu que c’en est un ?'],
      ['proprietes', 'Côtés égaux, angles droits', 'Connaitre les propriétés des angles et des égalités de longueur pour les carrés, les rectangles et les losanges.', 'proprietesD', 'jeu-formes', 'Avec quatre pailles pareilles, fais un carré, puis penche-le. Qu’est-ce qui a changé ?'],
      ['quadrillage', 'Tracer des figures', 'Reproduire ou construire un carré, un rectangle, un triangle, un triangle rectangle et un cercle ou des assemblages de ces figures sur tout support (papier quadrillé ou pointé ou papier uni), avec une règle graduée, une équerre ou un compas.', 'quadrillageD', 'jeu-pixel', 'Sur du papier à carreaux, dessine un carré penché. Vérifie ses angles avec une équerre.'],
      ['axes', 'Plier en deux', 'Reconnaitre si une figure possède un ou plusieurs axes de symétrie en utilisant des pliages ou du papier calque.', 'axesD', 'jeu-flocons', 'Découpe un carré de papier. De combien de façons peux-tu le plier en deux moitiés pareilles ?'],
      ['symetrie', 'Finir la figure', 'Compléter, sur une feuille quadrillée ou pointée, une figure simple pour la rendre symétrique par rapport à un axe donné.', 'symetrieD', 'jeu-pixel', 'Trace une moitié de papillon sur du papier à carreaux. Demande à quelqu’un de finir l’autre.']
    ] },
    { nom: 'Les données', dessin: 'enquetes', extrait: true, lignes: [
      ['enquete', 'Fabriquer un diagramme', 'Produire un tableau ou un diagramme en barres pour présenter des données recueillies.', 'enqueteD', 'jeu-hasard', 'Demande à dix personnes leur saison préférée. Fais un diagramme en barres.'],
      ['lirebarres', 'Lire un diagramme', 'Lire et interpréter les données d’un tableau à double entrée ou d’un diagramme en barres.', 'lireBarresD', 'jeu-hasard', 'Regarde la météo de la semaine. Quel jour fera-t-il le plus chaud ?'],
      ['pbdonnees', 'Calculer avec un tableau', 'Résoudre des problèmes en utilisant les données d’un tableau à double entrée ou d’un diagramme en barres.', 'pbDonneesD', 'jeu-hasard', 'Note le temps passé dehors chaque jour. Combien de minutes en une semaine ?']
    ] }
  ]
});
