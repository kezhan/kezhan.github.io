/* La liste des jeux de l'île. C'est le seul fichier à toucher pour ajouter un jeu.
 *
 * Une ligne par jeu :
 *   dossier   le dossier du jeu, frère de celui-ci (on ouvre ../<dossier>/)
 *   titre     le nom affiché
 *   texte     une phrase qui dit ce qu'on y fait
 *   quartier  l'un des quartiers ci-dessous (son id)
 *   lieu      le lieu de l'île qui porte le jeu (voir « lieux » plus bas)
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

  jeux: [
    /* --- nombres et logique --- */
    {dossier: 'jeu-horloge', titre: "L'horloge du réveillon", quartier: 'nombres', lieu: 'horloge',
     texte: "Tourner les aiguilles pour réveiller le village et apprendre à lire l'heure.",
     apercu: '../jeux/apercus/jeu-horloge.jpg'},
    {dossier: 'jeu-marche-noel', titre: 'Le marché de Noël', quartier: 'nombres', lieu: 'marche',
     texte: 'Tenir un chalet : compter les objets à 4 ans, additionner et rendre la monnaie à 7 ans.',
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
    {dossier: 'jeu-ponts', titre: "Les bâtisseurs de ponts", quartier: 'nombres', lieu: 'pont',
     texte: "Planches, blocs et balances, puis poutres et triangles : construire des ponts qui tiennent."},
    {dossier: 'jeu-codes', titre: "L'agence des codes secrets", quartier: 'nombres', lieu: 'codes',
     texte: "Suites, intrus et coffres à images, puis messages codés, morse et codes à deviner avec des indices."},
    {dossier: 'jeu-engrenages', titre: "La fabrique à engrenages", quartier: 'nombres', lieu: 'engrenages',
     texte: "Réparer des machines avec des engrenages, des leviers et des poulies, et les regarder tourner."},
    {dossier: 'jeu-3d-cubes', titre: "Les cubes de l'architecte", quartier: 'nombres', lieu: 'cubes',
     texte: "Poser des cubes en 3D : recopier, compter, puis construire d'après les vues, les ombres et les patrons."},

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
    {dossier: 'jeu-potager', titre: "Le potager des saisons", quartier: 'sciences', lieu: 'potager',
     texte: "Semer, arroser et voir pousser, puis enquêter au potager : expériences, abeilles, calendrier et compost."},
    {dossier: 'jeu-meteo', titre: "La station météo", quartier: 'sciences', lieu: 'meteo',
     texte: "Observer le ciel, lire le thermomètre, faire tourner le cycle de l'eau et présenter le bulletin météo."},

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

    /* --- musique --- */
    {dossier: 'partitions', titre: 'Partitions de piano', quartier: 'musique', lieu: 'piano',
     texte: 'Les chansons connues, en version 4 ans et 7 ans : on écoute, puis la page écoute le piano.',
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
   * Un lieu sans jeu reste un simple décor. */
  lieux: {
    horloge: "La tour de l'horloge", marche: 'Le marché', patisserie: 'La pâtisserie', gare: 'La gare',
    traineau: 'Le chalet du traîneau', flocons: 'La fabrique de flocons', circuits: "L'atelier électrique",
    codes: 'La tour des codes', cubes: 'Les cubes géants', pont: 'Le grand pont', phare: 'Le phare',
    musee: 'Le musée', dinos: 'Le dinosaure', corps: 'La maison du corps', couleurs: "L'atelier des couleurs",
    foret: 'La cabane de la forêt', observatoire: "L'observatoire", ecole: "L'école-château",
    poste: 'La poste des lettres', port: 'Le port', kiosque: 'Le kiosque à musique', piano: 'Le piano géant',
    ballon: 'La montgolfière', avent: 'Le grand sapin', moulin: 'Le moulin à mots', potager: 'Le potager',
    meteo: 'La station météo', tresor: "L'îlot au trésor", engrenages: 'La fabrique à engrenages'
  }
};
