/* La liste des jeux de l'île. C'est le seul fichier à toucher pour ajouter un jeu.
 *
 * Une ligne par jeu :
 *   dossier   le dossier du jeu, frère de celui-ci (on ouvre ../<dossier>/)
 *   titre     le nom affiché
 *   texte     une phrase qui dit ce qu'on y fait
 *   quartier  l'un des quartiers ci-dessous (son id)
 *   lieu      le lieu de l'île qui porte le jeu (voir « lieux » plus bas) ; sans lui, le jeu n'est que dans la liste
 *   apercu    facultatif : l'image d'aperçu (16:9). Sans elle, la page essaie
 *             ../<dossier>/apercu.jpg puis ../jeux/apercus/<dossier>.jpg
 *
 * Au chargement, la page demande au serveur si chaque dossier existe (requête
 * HEAD). Un jeu dont le dossier n'est pas encore en ligne n'a pas de lien : son
 * lieu reste « en chantier » sur l'île, et le jeu n'apparaît pas dans la liste.
 * Dès que le dossier est publié, le lieu s'ouvre tout seul.
 *
 * Les jeux marqués « à venir » ont un titre et un texte provisoires : à ajuster
 * quand le jeu arrive.
 */
window.ILE_DES_JEUX = {
  quartiers: [
    {id: 'nombres', nom: 'Nombres et logique', couleur: '#f28c38'},
    {id: 'sciences', nom: 'Sciences et nature', couleur: '#3fa66b'},
    {id: 'lettres', nom: 'Lettres et langues', couleur: '#4a90d9'},
    {id: 'musique', nom: 'Musique', couleur: '#c65fb0'},
    {id: 'monde', nom: 'Monde', couleur: '#e2574c'}
  ],

  /* « Pour commencer », en haut de ../jeux/ : quatre jeux par âge, simples dès le premier écran, un par thème si possible. */
  depart: {
    4: ['jeu-couleurs', 'jeu-ferme', 'jeu-formes', 'jeu-melodies'],
    7: ['jeu-robot', 'jeu-matiere', 'jeu-orthographe', 'jeu-tresor']
  },

  jeux: [
    /* --- nombres et logique --- */
    {dossier: 'jeu-melodies', titre: "La boîte à mélodies", quartier: 'musique', lieu: 'melodies',
     texte: "Réparer la boîte à musique de Picot à l'oreille, puis inventer ses propres mélodies."},
    {dossier: 'jeu-poste', titre: "La poste des petits facteurs", quartier: 'lettres', lieu: 'facteurs',
     texte: "Avec Plume le pigeon facteur, trier le courrier, coller les timbres et écrire sa vraie lettre."},
    {dossier: 'jeu-espagnol', titre: "¡Hola! La fiesta des mots", quartier: 'lettres', lieu: 'espagnol',
     texte: "Faire la fête avec Luz la luciole et découvrir ses premiers mots d'espagnol, puis de vraies phrases."},
    {dossier: 'jeu-allemand', titre: "Guten Tag ! Le petit train de la forêt", quartier: 'lettres', lieu: 'allemand',
     texte: "Les premiers mots d'allemand en petit train : écouter et charger les wagons, der die das, petits dialogues."},
    {dossier: 'jeu-3d-egypte', titre: "Les secrets de la pyramide", quartier: 'monde', lieu: 'egypte',
     texte: "L'Égypte ancienne en 3D : le Nil et ses champs, le chantier d'une pyramide, le scribe, un tombeau peint."},
    {dossier: 'jeu-3d-chantier', titre: "Le grand chantier en 3D", quartier: 'sciences', lieu: 'chantier',
     texte: "Construire une école de la terre nue jusqu'au toit : pelleteuse, grue, levier, rampe et poulie."},
    {dossier: 'jeu-metro', titre: "Le métro des explorateurs", quartier: 'monde', lieu: 'metro',
     texte: "Avec Pistache la taupe, lire le plan, compter les arrêts et trouver le plus court chemin en métro."},
    {dossier: 'jeu-microscope', titre: "Le microscope magique", quartier: 'sciences', lieu: 'microscope',
     texte: "Plonger du visible vers l'invisible : une feuille et ses cellules, une goutte de mare et ses habitants."},
    {dossier: 'jeu-internet', titre: "L'internet malin", quartier: 'sciences', lieu: 'internet',
     texte: "Comprendre comment voyagent les messages et apprendre les bons réflexes en ligne avec la chouette facteur."},
    {dossier: 'jeu-dessin', titre: "J'apprends à dessiner", quartier: 'monde', lieu: 'dessin',
     texte: "Apprendre vraiment à dessiner, au doigt ou au stylet, étape par étape : chat, voiture, renard, dinosaure."},
    {dossier: 'jeu-calcul', titre: "La course des dragons", quartier: 'nombres', lieu: 'calcul',
     texte: "Élever un petit dragon qui grandit et vole plus loin à chaque calcul réussi : les ruses du calcul mental."},
    {dossier: 'jeu-maison', titre: "La maison des grands", quartier: 'monde', lieu: 'maison',
     texte: "Habiller Noé, mettre la table, faire ses lacets, préparer son cartable : devenir grand, puis essayer en vrai."},
    {dossier: 'jeu-studio', titre: "Le studio de dessin animé", quartier: 'monde', lieu: 'studio',
     texte: "Avec Grigri, fabriquer un dessin animé image par image : poses, bruitages, et son film à la fin."},
    {dossier: 'jeu-olympiades', titre: "Les olympiades des animaux", quartier: 'monde', lieu: 'olympiades',
     texte: "Courir, sauter, lancer et jouer franc jeu avec Bondi la grenouille : le sport et l'esprit olympique."},
    {dossier: 'jeu-karate', titre: "Le dojo de karaté", quartier: 'monde',
     texte: "Le salut, les positions, les coups et les blocages, pas à pas avec son personnage en 3D, puis un premier kata."},
    {dossier: 'jeu-danse', titre: "Le studio de danse", quartier: 'musique',
     texte: "Sentir le temps, les positions, dix pas montrés lentement en 3D puis en musique, et sa danse à soi."},
    {dossier: 'jeu-aeroport', titre: "L'aéroport des petits pilotes", quartier: 'sciences', lieu: 'aeroport',
     texte: "Avec Pilou le manchot pilote, découvrir l'air, les ailes, la montgolfière et la tour de contrôle."},
    {dossier: 'jeu-notions', titre: "La carte des idées", quartier: 'nombres',
     texte: "Une même idée, de plus en plus loin : l'addition jusqu'à l'algèbre, la force jusqu'à la relativité. Pour les enfants et leurs parents."},
    {dossier: 'jeu-programme', titre: "Le cahier de l'école", quartier: 'nombres',
     texte: "Les lignes du programme de maths du CP et du CE1, une mission pour chacune, et un essai à faire en vrai."},
    {dossier: 'jeu-hasard', titre: "La fête foraine du hasard", quartier: 'nombres', lieu: 'hasard',
     texte: "Chez Pompon le lapin forain : trier, compter, construire des diagrammes et apprivoiser le hasard."},
    {dossier: 'jeu-pompiers', titre: "La caserne des pompiers", quartier: 'monde', lieu: 'pompiers',
     texte: "Avec Pimpon le dalmatien, apprendre les bons réflexes : dangers de la maison, 18 et 112, évacuation."},
    {dossier: 'jeu-rythmes', titre: "Le carnaval des rythmes", quartier: 'musique', lieu: 'rythmes',
     texte: "Taper, écouter et compter avec Samba le perroquet : pulsation, noires, croches et boucle de fanfare."},
    {dossier: 'jeu-fractions', titre: "La pizzeria des fractions", quartier: 'nombres', lieu: 'fractions',
     texte: "Couper, partager et servir pizzas et gâteaux avec Pipo le souriceau : moitiés, tiers, quarts, fractions."},
    {dossier: 'jeu-ludotheque', titre: "La ludothèque", quartier: 'nombres', lieu: 'ludotheque',
     texte: "Neuf jeux de société de toujours, à deux sur la tablette ou contre un adversaire gentil ou réfléchi."},
    {dossier: 'jeu-mesures', titre: "L'atelier des mesures", quartier: 'nombres', lieu: 'mesures',
     texte: "Mesurer, peser et verser avec Bricole le castor : règle, balance, verres gradués et mètre ruban à manipuler."},
    {dossier: 'jeu-artistes', titre: "L'atelier des artistes", quartier: 'monde', lieu: 'artistes',
     texte: "Peindre par points, coller des papiers, jouer avec l'ombre et le portrait, puis exposer ses tableaux."},
    {dossier: 'jeu-horloge', titre: "L'horloge du réveillon", quartier: 'nombres', lieu: 'horloge',
     texte: "Tourner les aiguilles pour réveiller le village et apprendre à lire l'heure.",
     apercu: '../jeux/apercus/jeu-horloge.jpg'},
    {dossier: 'jeu-marche-noel', titre: 'Le marché de Noël', quartier: 'nombres', lieu: 'marche',
     texte: 'Tenir un chalet : compter les objets, puis additionner et rendre la monnaie.',
     apercu: '../jeux/apercus/jeu-marche-noel.jpg'},
    {dossier: 'jeu-tournee-traineau', titre: 'La tournée du traîneau', quartier: 'nombres', lieu: 'traineau',
     texte: 'Donner des ordres au traîneau pour livrer toutes les maisons : les premiers pas en programmation.',
     apercu: '../jeux/apercus/jeu-tournee-traineau.jpg'},
    {dossier: 'jeu-flocons', titre: 'La fabrique de flocons', quartier: 'nombres', lieu: 'flocons',
     texte: 'Découper un papier plié, le déplier, et découvrir la symétrie.',
     apercu: '../jeux/apercus/jeu-flocons.jpg'},
    /* à venir */
    {dossier: 'jeu-patisserie', titre: "La petite pâtisserie", quartier: 'nombres', lieu: 'patisserie',
     texte: "Verser, peser, couper en parts : mesurer et partager pour remplir la vitrine de gâteaux."},
    {dossier: 'jeu-train', titre: "Le petit train des nombres", quartier: 'nombres', lieu: 'gare',
     texte: "Ranger les wagons, compléter à 10, puis charger des groupes égaux : dizaines et tables."},
    {dossier: 'jeu-circuits', titre: "L'atelier des guirlandes", quartier: 'nombres', lieu: 'circuits',
     texte: "Relier piles, fils et ampoules pour faire passer le courant et illuminer le jardin."},
    {dossier: 'jeu-echecs', titre: "Le royaume des échecs", quartier: 'nombres', lieu: 'echecs',
     texte: "Apprendre les échecs pièce par pièce, résoudre des mats en un coup, puis jouer une vraie partie."},
    {dossier: 'jeu-robot', titre: "Le robot explorateur", quartier: 'nombres', lieu: 'robot',
     texte: "Programmer un petit robot avec des blocs : flèches, boucles, conditions et chasse au bogue."},
    {dossier: 'jeu-langues', titre: "L'école des langues", quartier: 'lettres',      /* pas encore de lieu sur l'île : seulement dans la liste */
     texte: "De vrais cours de luxembourgeois, d'allemand, d'anglais et de chinois : écouter, lire, écrire et parler, avec quatre amis qui évoluent."},
    {dossier: 'jeu-anglais', titre: "Hello ! Le voyage en ballon", quartier: 'lettres', lieu: 'anglais',
     texte: "Premiers mots d'anglais en montgolfière : écouter, toucher, puis lire, écrire et faire de petites phrases."},
    {dossier: 'jeu-engrenages', titre: "L'atelier des engrenages", quartier: 'nombres', lieu: 'engrenages',
     texte: "Réparer de drôles de machines : roues dentées, sens et vitesse, puis leviers, poulies et plan incliné."},
    {dossier: 'jeu-potager', titre: "Le potager des saisons", quartier: 'sciences', lieu: 'potager',
     texte: "Semer, arroser et récolter, puis faire de vraies expériences : germination, besoins des plantes, pollinisation."},
    {dossier: 'jeu-meteo', titre: "La station météo", quartier: 'sciences', lieu: 'meteo',
     texte: "Faire la pluie et le beau temps, puis lire thermomètre et girouette, faire tourner le cycle de l'eau et présenter le bulletin."},
    {dossier: 'jeu-3d-volcan', titre: "Le volcan et le cœur de la Terre", quartier: 'sciences', lieu: 'volcan',
     texte: "Une île volcanique en 3D à couper en deux, faire entrer en éruption, puis descendre jusqu'au noyau de la Terre."},
    {dossier: 'jeu-histoire', titre: "La machine à remonter le temps", quartier: 'monde', lieu: 'histoire',
     texte: "Voyager dans six époques, de la Préhistoire aux premiers trains : objets cachés, intrus, frise et inventions."},
    {dossier: 'jeu-lumiere', titre: "Le phare et les ombres", quartier: 'sciences', lieu: 'lumiere',
     texte: "Jouer avec les ombres, guider un rayon avec des miroirs, lire un cadran solaire et séparer les couleurs avec un prisme."},
    {dossier: 'jeu-gardiens', titre: "Les gardiens de la planète", quartier: 'sciences', lieu: 'gardiens',
     texte: "Trier, éteindre, nettoyer la plage, puis choisir ses énergies et ses trajets : la ville grise redevient verte."},
    {dossier: 'jeu-chinois', titre: "Le pinceau du panda", quartier: 'lettres', lieu: 'chinois',
     texte: "Écrire en chinois : les huit gestes du pinceau, 60 caractères dans le bon ordre des traits, les tons et les premiers mots."},
    {dossier: 'jeu-emotions', titre: "Le pays des émotions", quartier: 'monde', lieu: 'emotions',
     texte: "Reconnaître la joie, la colère ou la peur, composer des visages, mesurer une émotion et trouver ce qui aide à se calmer."},
    {dossier: 'jeu-formes', titre: "L'atelier des formes", quartier: 'nombres', lieu: 'formes',
     texte: "Encastrer rond, carré et triangle, construire maison et fusée, puis relever 14 tangrams, des pavages, périmètres et aires."},
    {dossier: 'jeu-3d-safari', titre: "Le grand safari", quartier: 'monde', lieu: 'safari',
     texte: "En jeep dans quatre milieux en 3D : photographier les animaux, puis découvrir leurs adaptations, leurs repas et leurs empreintes."},
    {dossier: 'jeu-ecriture', titre: "Mon cahier d'écriture", quartier: 'lettres', lieu: 'ecriture',
     texte: "Écrire pour de vrai sur des lignes de cahier : traits et capitales, puis lettres attachées, mots, phrases et dictée."},
    {dossier: 'jeu-route', titre: "Le chemin de l'école", quartier: 'monde', lieu: 'route',
     texte: "Traverser, lire les panneaux, rouler à vélo : la sécurité routière sans jamais d'accident."},
    {dossier: 'jeu-pixel', titre: "L'atelier des mosaïques", quartier: 'nombres', lieu: 'pixel',
     texte: "Case par case : copier un modèle, lire un dessin codé, faire une symétrie, agrandir."},
    {dossier: 'jeu-monnaie', titre: "La tirelire et la petite épicerie", quartier: 'nombres', lieu: 'monnaie',
     texte: "Compter, payer le compte juste, rendre la monnaie : les pièces et les billets en euros."},
    {dossier: 'jeu-solfege', titre: "Les oiseaux sur le fil", quartier: 'musique', lieu: 'solfege',
     texte: "Lire la musique : aigu ou grave, les notes sur la portée, les durées, jouer une mélodie."},
    {dossier: 'jeu-3d-globe', titre: "Le globe des explorateurs", quartier: 'monde', lieu: 'globe',
     texte: "Un globe en 3D à faire tourner : continents, océans, pays, jour et nuit, saisons."},
    {dossier: 'jeu-lecture', titre: "La fabrique des syllabes", quartier: 'lettres', lieu: 'lecture',
     texte: "Apprendre à lire : les lettres et leurs sons, les syllabes, les sons ou, on, an, ch, puis des phrases."},
    {dossier: 'jeu-tables', titre: "L'école des petits sorciers", quartier: 'nombres', lieu: 'tables',
     texte: "Compter et doubler, puis comprendre et retenir les tables de multiplication."},
    {dossier: 'jeu-matiere', titre: "Le labo des petits savants", quartier: 'sciences', lieu: 'matiere',
     texte: "Des expériences : ça flotte ou ça coule, les aimants, la glace qui fond, l'eau qui bout, les mélanges."},
    {dossier: 'jeu-calendrier', titre: "La ronde du temps", quartier: 'monde', lieu: 'calendrier',
     texte: "Le matin et le soir, les jours, les mois, lire un calendrier, les saisons et pourquoi elles changent."},
    {dossier: 'jeu-logique', titre: "Le jardin des énigmes", quartier: 'nombres', lieu: 'logique',
     texte: "Des casse-tête de logique : grilles d'animaux, labyrinthes à clés, suites, qui habite où, pesées."},
    {dossier: 'jeu-3d-fusee', titre: "Mission fusée", quartier: 'sciences', lieu: 'fusee',
     texte: "En 3D : construire la fusée, décoller, rejoindre la station spatiale et se poser sur la Lune."},
    {dossier: 'jeu-3d-chateau', titre: "Le château fort", quartier: 'monde', lieu: 'chateau',
     texte: "En 3D : visiter un château du Moyen Âge, le construire, connaître ses habitants et le défendre."},
    {dossier: 'jeu-sante', titre: "Les petits docteurs", quartier: 'sciences', lieu: 'sante',
     texte: "Prendre soin de soi : se laver les mains, les dents, dormir, bien manger, le soleil, les petits bobos, appeler les secours."},
    {dossier: 'jeu-grammaire', titre: "Le cirque des mots", quartier: 'lettres', lieu: 'grammaire',
     texte: "Grammaire : un ou une, le pluriel, les rimes, puis le verbe, le sujet, les accords et la conjugaison."},
    {dossier: 'jeu-france', titre: "Le tour de France des explorateurs", quartier: 'monde', lieu: 'france',
     texte: "La carte de France : mers, montagnes, fleuves, villes, régions, monuments et outre-mer."},
    {dossier: 'jeu-ferme', titre: "La ferme des quatre saisons", quartier: 'sciences', lieu: 'ferme',
     texte: "Les animaux et leurs petits, d'où viennent le pain, le lait et le fromage, les récoltes au fil des saisons."},
    {dossier: 'jeu-metiers', titre: "La ville des métiers", quartier: 'monde', lieu: 'metiers',
     texte: "Douze métiers, leurs outils et leurs lieux : qui fait quoi, qui a besoin de qui, du blé au pain."},
    {dossier: 'jeu-3d-abeilles', titre: "La ruche en 3D", quartier: 'sciences', lieu: 'abeilles',
     texte: "Vole de fleur en fleur et entre dans la ruche : nectar, pollen, reine, alvéoles, miel et danse des abeilles."},
    {dossier: 'jeu-orthographe', titre: "La chasse aux mots", quartier: 'lettres', lieu: 'orthographe',
     texte: "Les lettres, les syllabes et l'orthographe avec Pépin l'écureuil : o, au, eau, lettres muettes, a ou à, et ou est."},
    {dossier: 'jeu-3d-corps', titre: "Le voyage dans le corps", quartier: 'sciences', lieu: 'corps3d',
     texte: "En sous-marin dans un corps en 3D : le cœur, le sang, les poumons, la digestion, les os, les muscles et les défenses."},
    {dossier: 'jeu-cuisine', titre: "Les petits chefs du monde", quartier: 'monde', lieu: 'cuisine',
     texte: "Fruits, légumes et recettes en images, puis les plats de dix pays sur la carte, les mesures et les quantités à doubler."},
    {dossier: 'jeu-ponts', titre: "Les bâtisseurs de ponts", quartier: 'nombres', lieu: 'pont',
     texte: "Planches, blocs et balances, puis poutres et triangles : construire des ponts qui tiennent."},
    {dossier: 'jeu-codes', titre: "L'agence des codes secrets", quartier: 'nombres', lieu: 'codes',
     texte: "Suites, intrus et coffres à images, puis messages codés, morse et codes à deviner avec des indices."},
    {dossier: 'jeu-3d-cubes', titre: "Les cubes de l'architecte", quartier: 'nombres', lieu: 'cubes',
     texte: "Poser des cubes en 3D : recopier, compter, puis construire d'après les vues, les ombres et les patrons."},

    {dossier: 'jeu-3d-sentier', titre: "Le sentier des calculs", quartier: 'nombres', lieu: 'sentier',
     texte: "Sauter d'île en île en 3D avec son personnage : des calculs qui suivent ce que l'on sait déjà, de 3 à 12 ans."},

    /* --- sciences et nature --- */
    {dossier: 'cartes', titre: 'Cartes des sciences', quartier: 'sciences', lieu: 'musee',
     texte: "Des cartes à gagner sur les animaux, l'espace et les savants : un défi, un duel de calcul, des paires.",
     apercu: '../jeux/apercus/cartes.jpg'},
    /* à venir */
    {dossier: 'jeu-foret', titre: "Les détectives de la forêt", quartier: 'sciences', lieu: 'foret',
     texte: "Retrouver les animaux à la loupe, lire les empreintes et comprendre qui mange qui, au fil des saisons."},
    {dossier: 'jeu-planetes', titre: "Mission planètes", quartier: 'sciences', lieu: 'observatoire',
     texte: "Piloter une fusée dans le Système solaire : ranger les planètes, jouer avec la gravité, le jour, la nuit et la Lune."},
    {dossier: 'jeu-corps', titre: "Mon corps, quelle machine !", quartier: 'sciences', lieu: 'corps',
     texte: "Les cinq sens, le squelette, le cœur, les poumons et le voyage des aliments."},
    {dossier: 'jeu-couleurs', titre: "Le labo des couleurs", quartier: 'sciences', lieu: 'couleurs',
     texte: "Mélanger la peinture avec Léon le caméléon, puis découvrir que la lumière se mélange autrement."},
    {dossier: 'jeu-3d-ocean', titre: "La grande plongée", quartier: 'sciences', lieu: 'phare',
     texte: "Piloter un sous-marin en 3D de la surface jusqu'aux abysses et photographier les animaux de l'océan."},
    {dossier: 'jeu-3d-dinos', titre: "Le musée des dinosaures", quartier: 'sciences', lieu: 'dinos',
     texte: "Remonter de grands squelettes en 3D, fouiller au pinceau, comparer les tailles et voir les dinosaures reprendre vie."},

    /* --- lettres et langues --- */
    {dossier: 'academia', titre: 'Académia', quartier: 'lettres', lieu: 'ecole',
     texte: 'Un village, des compagnons, et des Ombres à consoler en répondant juste.',
     apercu: '../jeux/apercus/academia.jpg'},
    {dossier: 'ile-aux-mots', titre: "L'Île aux Mots", quartier: 'lettres', lieu: 'port',
     texte: "Des jeux parlés pour apprendre l'anglais, l'allemand, le luxembourgeois et le chinois.",
     apercu: '../jeux/apercus/ile-aux-mots.jpg'},
    /* à venir */
    {dossier: 'jeu-lettres', titre: "L'école des lettres", quartier: 'lettres', lieu: 'poste',
     texte: "Tracer au doigt les lignes, les chiffres et les lettres, puis les lettres attachées."},
    {dossier: 'jeu-moulin', titre: "Le moulin à mots", quartier: 'lettres', lieu: 'moulin',
     texte: "Taper les syllabes, chasser les sons et les rimes, puis remettre lettres et mots en ordre au moulin."},
    {dossier: 'jeu-histoires', titre: "La fabrique d'histoires", quartier: 'lettres', lieu: 'histoires',
     texte: "Écouter, lire et remettre en ordre douze histoires rigolotes, puis inventer les siennes et les garder."},

    /* --- musique --- */
    {dossier: 'partitions', titre: 'Partitions de piano', quartier: 'musique', lieu: 'piano',
     texte: 'Les chansons connues en dix niveaux, des premières notes au concert : on écoute, on joue, on gagne des points.',
     apercu: '../jeux/apercus/partitions.jpg'},
    {dossier: 'jeu-orchestre', titre: "L'orchestre des lutins", quartier: 'musique', lieu: 'kiosque',
     texte: 'Écouter, retenir une mélodie, taper un rythme et composer sa chanson.',
     apercu: '../jeux/apercus/jeu-orchestre.jpg'},

    /* --- monde --- */
    {dossier: 'jeu-tour-du-monde', titre: 'Noël autour du monde', quartier: 'monde', lieu: 'ballon',
     texte: "Un globe à faire tourner, un ballon, et les fêtes de fin d'année de pays en pays.",
     apercu: '../jeux/apercus/jeu-tour-du-monde.jpg'},
    {dossier: 'calendriers-avent', titre: "Calendriers de l'avent", quartier: 'monde', lieu: 'avent',
     texte: 'Du 1er au 24 décembre, une fenêtre par jour : un mot en cinq langues et les jeux derrière.',
     apercu: '../jeux/apercus/vaisseau.jpg'},
    {dossier: 'jeu-tresor', titre: "La carte au trésor", quartier: 'monde', lieu: 'tresor',
     texte: "Lire un plan, suivre la boussole et déchiffrer les cartes pour retrouver les trésors de l'archipel."}
  ],

  /* Les lieux modélisés sur l'île (modeles/ile.glb, objets « lieu_<nom> ») et leur nom affiché.
   * Un lieu sans jeu reste un simple décor.
   * L'île n'a plus d'emplacement libre (LIBRES dans outils/lieux.py) : un nouveau lieu demande une place à trouver, ou un îlot. */
  lieux: {
    horloge: "La tour de l'horloge", marche: 'Le marché', patisserie: 'La pâtisserie', gare: 'La gare',
    traineau: 'Le chalet du traîneau', flocons: 'La fabrique de flocons', circuits: "L'atelier électrique",
    codes: 'La tour des codes', cubes: 'Les cubes géants', sentier: 'Les îles volantes', pont: 'Le grand pont', phare: 'Le phare',
    musee: 'Le musée', dinos: 'Le dinosaure', corps: 'La maison du corps', couleurs: "L'atelier des couleurs",
    foret: 'La cabane de la forêt', observatoire: "L'observatoire", ecole: "L'école-château",
    poste: 'La poste des lettres', port: 'Le port', kiosque: 'Le kiosque à musique', piano: 'Le piano géant',
    ballon: 'La montgolfière', avent: 'Le grand sapin', moulin: 'Le moulin à mots', tresor: "L'îlot au trésor",
    echecs: "L'échiquier géant", robot: 'La piste du robot', engrenages: 'Les grands engrenages', formes: 'Le tangram géant',
    potager: 'Le potager', meteo: 'La station météo', volcan: 'Le volcan', lumiere: "Le théâtre d'ombres",
    gardiens: 'La cabane des gardiens', anglais: 'Le bus anglais', chinois: 'La pagode du panda',
    ecriture: "L'ardoise géante", histoire: 'La machine du temps', emotions: 'Le jardin des émotions', safari: 'La savane',
    route: 'Le carrefour', pixel: 'La mosaïque géante', monnaie: 'La tirelire', solfege: 'La portée aux oiseaux',
    globe: 'Le grand globe', lecture: 'La fabrique des syllabes', tables: 'La tour des sorciers', matiere: 'Le labo',
    calendrier: 'La ronde des saisons', logique: 'Le jardin des énigmes', fusee: 'Le pas de tir', chateau: 'Le château fort',
    sante: 'Le cabinet des docteurs',
    metiers: 'La rue des métiers', orthographe: "Le chêne de l'écureuil", corps3d: 'Le sous-marin du corps',
    cuisine: 'Le restaurant des petits chefs', histoires: "L'îlot aux histoires", artistes: "L'îlot des artistes",
    ludotheque: "L'îlot de la ludothèque", mesures: "L'îlot des mesures", fractions: "L'îlot de la pizzeria", rythmes: "L'îlot du carnaval",
    aeroport: "L'îlot de l'aéroport", pompiers: "L'îlot des pompiers", hasard: "L'îlot de la fête foraine",
    olympiades: "L'îlot des olympiades", maison: "L'îlot de la maison des grands", studio: "L'îlot du studio",
    calcul: "L'îlot des dragons", dessin: "L'îlot du carnet à dessin", internet: "L'îlot de l'antenne", microscope: "L'îlot du microscope",
    metro: "L'îlot du métro", facteurs: "L'îlot des facteurs", espagnol: "L'îlot de la fiesta",
    chantier: "L'îlot du chantier", egypte: "L'îlot de la pyramide", allemand: "L'îlot du petit train", melodies: "L'îlot de la boîte à musique",
    ferme: 'La ferme', grammaire: 'La phrase géante', france: 'La carte de France', abeilles: 'La ruche'
  },

  /* Les lieux déjà bâtis pour des jeux qui arrivent : ils sont sur l'île, en décor, et n'attendent que leur jeu.
   * Le jour où le jeu est là : l'ajouter à « jeux » avec ce lieu (ferme et abeilles : quartier sciences ;
   * grammaire : lettres ; france : monde) et retirer le nom d'ici. */
  enAttente: []
};
