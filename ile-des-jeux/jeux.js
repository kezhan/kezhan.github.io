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
    {dossier: 'jeu-patisserie', titre: 'La pâtisserie', quartier: 'nombres', lieu: 'patisserie',
     texte: 'Peser, partager et compter pour réussir les gâteaux.'},
    {dossier: 'jeu-train', titre: 'Le petit train', quartier: 'nombres', lieu: 'gare',
     texte: "Accrocher les wagons, compter, et faire arriver le train à l'heure."},
    {dossier: 'jeu-circuits', titre: "L'atelier des circuits", quartier: 'nombres', lieu: 'circuits',
     texte: "Relier la pile, les fils et l'ampoule pour que la lumière s'allume."},
    {dossier: 'jeu-ponts', titre: 'Les ponts', quartier: 'nombres', lieu: 'pont',
     texte: 'Construire un pont assez solide pour traverser.'},
    {dossier: 'jeu-codes', titre: 'Les codes secrets', quartier: 'nombres', lieu: 'codes',
     texte: 'Chiffrer et déchiffrer des messages secrets.'},
    {dossier: 'jeu-3d-cubes', titre: 'Les cubes en 3D', quartier: 'nombres', lieu: 'cubes',
     texte: 'Empiler, compter et construire avec des cubes.'},

    /* --- sciences et nature --- */
    {dossier: 'cartes', titre: 'Cartes des sciences', quartier: 'sciences', lieu: 'musee',
     texte: "Des cartes à gagner sur les animaux, l'espace et les savants : un défi, un duel de calcul, des paires.",
     apercu: '../jeux/apercus/cartes.jpg'},
    /* à venir */
    {dossier: 'jeu-foret', titre: 'La forêt', quartier: 'sciences', lieu: 'foret',
     texte: 'Explorer la forêt, ses arbres et ses animaux.'},
    {dossier: 'jeu-planetes', titre: 'Les planètes', quartier: 'sciences', lieu: 'observatoire',
     texte: 'Voyager de planète en planète dans le système solaire.'},
    {dossier: 'jeu-corps', titre: 'Le corps humain', quartier: 'sciences', lieu: 'corps',
     texte: 'Découvrir comment le corps fonctionne.'},
    {dossier: 'jeu-couleurs', titre: 'Les couleurs', quartier: 'sciences', lieu: 'couleurs',
     texte: "Mélanger les couleurs et voir ce qu'elles deviennent."},
    {dossier: 'jeu-3d-ocean', titre: "L'océan en 3D", quartier: 'sciences', lieu: 'phare',
     texte: 'Plonger et rencontrer les animaux de la mer.'},
    {dossier: 'jeu-3d-dinos', titre: 'Les dinosaures en 3D', quartier: 'sciences', lieu: 'dinos',
     texte: 'Marcher parmi les dinosaures.'},

    /* --- lettres et langues --- */
    {dossier: 'academia', titre: 'Académia', quartier: 'lettres', lieu: 'ecole',
     texte: 'Un village, des compagnons, et des Ombres à consoler en répondant juste.',
     apercu: '../jeux/apercus/academia.jpg'},
    {dossier: 'ile-aux-mots', titre: "L'Île aux Mots", quartier: 'lettres', lieu: 'port',
     texte: "Des jeux parlés pour apprendre l'anglais, l'allemand, le luxembourgeois et le chinois.",
     apercu: '../jeux/apercus/ile-aux-mots.jpg'},
    /* à venir */
    {dossier: 'jeu-lettres', titre: 'Les lettres', quartier: 'lettres', lieu: 'poste',
     texte: 'Reconnaître les lettres, leurs sons, et former des mots.'},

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
     apercu: '../jeux/apercus/vaisseau.jpg'}
  ],

  /* Les lieux modélisés sur l'île (modeles/ile.glb, objets « lieu_<nom> ») et leur nom affiché.
   * Un lieu sans jeu reste un simple décor : « moulin » est libre pour un prochain jeu. */
  lieux: {
    horloge: "La tour de l'horloge", marche: 'Le marché', patisserie: 'La pâtisserie', gare: 'La gare',
    traineau: 'Le chalet du traîneau', flocons: 'La fabrique de flocons', circuits: "L'atelier électrique",
    codes: 'La tour des codes', cubes: 'Les cubes géants', pont: 'Le grand pont', phare: 'Le phare',
    musee: 'Le musée', dinos: 'Le dinosaure', corps: 'La maison du corps', couleurs: "L'atelier des couleurs",
    foret: 'La cabane de la forêt', observatoire: "L'observatoire", ecole: "L'école-château",
    poste: 'La poste des lettres', port: 'Le port', kiosque: 'Le kiosque à musique', piano: 'Le piano géant',
    ballon: 'La montgolfière', avent: 'Le grand sapin', moulin: 'Le moulin'
  }
};
