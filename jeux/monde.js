/* Le monde de l'accueil : dix îlots, et les jeux de chacun. C'est le seul fichier à changer quand un jeu arrive (puis : node jeux/outils/maquettes.js <dossier>).
 * montre : cinq lieux du modèle de l'île, posés sur l'îlot. sol : la couleur du sol. lieux : le modèle d'un jeu qui n'a pas le sien sur l'île.
 * suites : après ce jeu, un ou deux autres qui prolongent la même idée, avec la phrase dite à l'enfant. Montrées sur l'îlot quand on revient du jeu.
 * jeux : du plus simple à ouvrir au plus riche. Tous les jeux de ile-des-jeux/jeux.js y sont, une fois et une seule (jeux/verifier.js). */
var MONDE = {
  lieux: { 'jeu-notions': 'observatoire', 'jeu-programme': 'ecole', 'jeu-carnet-musique': 'kiosque', 'jeu-instruments': 'kiosque', 'jeu-cristaux': 'matiere', 'jeu-sports': 'olympiades' },
  ilots: [
    { id: 'nombres', nom: 'Compter', couleur: '#e8722c', montre: ['horloge', 'monnaie', 'tables', 'calcul', 'fractions'], jeux: ['jeu-calcul', 'jeu-train', 'jeu-monnaie', 'jeu-tables', 'jeu-horloge', 'jeu-fractions', 'jeu-mesures', 'jeu-3d-sentier', 'jeu-hasard', 'jeu-programme', 'jeu-notions'] },
    { id: 'lettres', nom: 'Lire et écrire', couleur: '#3f78cf', montre: ['lecture', 'ecriture', 'histoires', 'poste', 'grammaire'], jeux: ['jeu-lettres', 'jeu-lecture', 'jeu-ecriture', 'jeu-moulin', 'jeu-orthographe', 'jeu-grammaire', 'jeu-histoires', 'jeu-poste'] },
    { id: 'sciences', nom: 'Sciences', couleur: '#2b8f86', sol: '#6fc0a2', montre: ['observatoire', 'fusee', 'microscope', 'matiere', 'meteo'], jeux: ['jeu-matiere', 'jeu-planetes', 'jeu-corps', 'jeu-lumiere', 'jeu-meteo', 'jeu-3d-corps', 'jeu-microscope', 'jeu-3d-fusee', 'jeu-sante', 'jeu-internet', 'cartes'] },
    { id: 'nature', nom: 'Nature', couleur: '#3d9a4a', sol: '#78c25a', montre: ['foret', 'abeilles', 'ferme', 'potager', 'safari'], jeux: ['jeu-ferme', 'jeu-foret', 'jeu-potager', 'jeu-3d-abeilles', 'jeu-3d-safari', 'jeu-gardiens', 'jeu-3d-ocean', 'jeu-3d-volcan', 'jeu-3d-dinos', 'jeu-cristaux'] },
    { id: 'musique', nom: 'Musique', couleur: '#b04b9c', sol: '#93c979', montre: ['kiosque', 'piano', 'spectacle', 'danse', 'melodies'], jeux: ['jeu-melodies', 'jeu-rythmes', 'partitions', 'jeu-orchestre', 'jeu-solfege', 'jeu-danse', 'jeu-spectacle', 'jeu-carnet-musique', 'jeu-instruments'] },
    { id: 'logique', nom: 'Réfléchir', couleur: '#7657c4', sol: '#86c47c', montre: ['cubes', 'tresor', 'ludotheque', 'logique', 'echecs'], jeux: ['jeu-formes', 'jeu-logique', 'jeu-3d-cubes', 'jeu-tresor', 'jeu-ludotheque', 'jeu-codes', 'jeu-echecs'] },
    { id: 'langues', nom: 'Langues', couleur: '#d2473f', montre: ['langues', 'anglais', 'allemand', 'espagnol', 'chinois'], jeux: ['ile-aux-mots', 'jeu-langues', 'jeu-anglais', 'jeu-allemand', 'jeu-espagnol', 'jeu-chinois'] },
    { id: 'village', nom: 'Le village', couleur: '#c25a34', montre: ['pompiers', 'patisserie', 'maison', 'emotions', 'metiers'], jeux: ['jeu-patisserie', 'jeu-cuisine', 'jeu-emotions', 'jeu-pompiers', 'jeu-metiers', 'jeu-maison', 'jeu-route', 'jeu-metro', 'jeu-aeroport', 'jeu-karate', 'jeu-olympiades'] },
    { id: 'creer', nom: 'Créer', couleur: '#d48a00', sol: '#a2c66a', montre: ['engrenages', 'chantier', 'artistes', 'robot', 'couleurs'], jeux: ['jeu-couleurs', 'jeu-dessin', 'jeu-pixel', 'jeu-artistes', 'jeu-studio', 'jeu-robot', 'jeu-circuits', 'jeu-engrenages', 'jeu-ponts', 'jeu-3d-chantier'] },
    { id: 'voyages', nom: 'Voyager', couleur: '#1f7fb5', sol: '#dcc27a', arbres: ['modele_palmier', 'modele_feuillu'], montre: ['chateau', 'egypte', 'ballon', 'globe', 'musee'], jeux: ['jeu-tour-du-monde', 'jeu-france', 'jeu-3d-globe', 'jeu-histoire', 'jeu-3d-chateau', 'jeu-3d-egypte', 'jeu-calendrier', 'jeu-sports'] }
  ],
  suites: {
    'jeu-lettres': [['jeu-ecriture', 'Écris sur les lignes du cahier'], ['jeu-lecture', 'Écoute le son des lettres']],
    'jeu-ecriture': [['jeu-orthographe', 'Trouve les lettres qui se cachent'], ['jeu-poste', 'Écris une vraie lettre']],
    'jeu-lecture': [['jeu-moulin', 'Joue avec les syllabes et les rimes'], ['jeu-histoires', 'Lis une histoire']],
    'jeu-moulin': [['jeu-lecture', 'Lis les syllabes'], ['jeu-orthographe', 'Écris les mots']],
    'jeu-orthographe': [['jeu-grammaire', 'Fais des phrases avec les mots']],
    'jeu-grammaire': [['jeu-histoires', 'Invente une histoire'], ['jeu-poste', 'Écris une vraie lettre']],
    'jeu-histoires': [['jeu-studio', 'Fais-en un dessin animé'], ['jeu-poste', 'Raconte-la dans une lettre']],
    'jeu-poste': [['jeu-ecriture', 'Entraîne ta belle écriture']],
    'jeu-corps': [['jeu-3d-corps', 'Voyage dans le corps en sous-marin'], ['jeu-sante', 'Prends soin de ton corps']],
    'jeu-3d-corps': [['jeu-corps', 'Remonte le squelette, écoute le cœur'], ['jeu-microscope', 'Regarde encore plus petit']],
    'jeu-sante': [['jeu-corps', 'Découvre comment ton corps marche']],
    'jeu-langues': [['ile-aux-mots', 'Révise tes mots en jouant'], ['jeu-chinois', 'Trace des caractères chinois']],
    'ile-aux-mots': [['jeu-langues', 'Apprends les mots de la leçon'], ['jeu-anglais', 'Pars en voyage en ballon']],
    'jeu-anglais': [['jeu-langues', 'Suis le cours, leçon par leçon'], ['jeu-allemand', 'Prends le train vers l’allemand']],
    'jeu-allemand': [['jeu-langues', 'Suis le cours, leçon par leçon'], ['ile-aux-mots', 'Révise tes mots en jouant']],
    'jeu-espagnol': [['jeu-langues', 'Écoute d’autres langues'], ['jeu-anglais', 'Pars en voyage en ballon']],
    'jeu-chinois': [['jeu-langues', 'Écoute et parle le chinois'], ['ile-aux-mots', 'Révise tes mots en jouant']],
    'jeu-melodies': [['jeu-solfege', 'Lis les notes'], ['partitions', 'Joue une chanson au piano']],
    'jeu-rythmes': [['jeu-danse', 'Danse sur le rythme'], ['jeu-melodies', 'Trouve les notes']],
    'jeu-solfege': [['partitions', 'Joue ces notes au piano'], ['jeu-rythmes', 'Tiens le rythme']],
    'jeu-orchestre': [['jeu-spectacle', 'Va au spectacle'], ['jeu-solfege', 'Lis les notes']],
    'partitions': [['jeu-solfege', 'Lis les notes plus vite'], ['jeu-orchestre', 'Joue avec tout l’orchestre']],
    'jeu-danse': [['jeu-spectacle', 'Va voir un ballet'], ['jeu-rythmes', 'Tiens le rythme']],
    'jeu-sports': [['jeu-karate', 'Apprends les vrais gestes du karaté'], ['jeu-olympiades', 'Cours, saute et lance avec Bondi']],
    'jeu-cristaux': [['jeu-matiere', 'Essaie d’autres expériences'], ['jeu-flocons', 'Découpe un flocon à six branches']],
    'jeu-instruments': [['partitions', 'Joue ces chansons au piano'], ['jeu-solfege', 'Lis encore plus de notes']],
    'jeu-carnet-musique': [['jeu-solfege', 'Lis encore plus de notes'], ['jeu-rythmes', 'Tiens le rythme']],
    'jeu-spectacle': [['jeu-orchestre', 'Reconnais les instruments'], ['jeu-danse', 'Apprends des pas']],
    'jeu-train': [['jeu-calcul', 'Calcule de tête, avec des ruses'], ['jeu-tables', 'Fais des groupes égaux']],
    'jeu-calcul': [['jeu-3d-sentier', 'Calcule en sautant d’île en île'], ['jeu-tables', 'Apprends les tables']],
    'jeu-3d-sentier': [['jeu-tables', 'Apprends les tables'], ['jeu-monnaie', 'Sers-t’en à l’épicerie']],
    'jeu-tables': [['jeu-fractions', 'Partage une pizza'], ['jeu-notions', 'Vois où mène la multiplication']],
    'jeu-monnaie': [['jeu-calcul', 'Calcule plus vite'], ['jeu-mesures', 'Pèse et mesure']],
    'jeu-fractions': [['jeu-patisserie', 'Coupe un gâteau en parts'], ['jeu-hasard', 'Compte tes chances']],
    'jeu-mesures': [['jeu-cuisine', 'Mesure pour une recette'], ['jeu-ponts', 'Construis un pont']],
    'jeu-planetes': [['jeu-3d-fusee', 'Construis ta fusée'], ['jeu-3d-globe', 'Fais tourner la Terre']],
    'jeu-3d-fusee': [['jeu-planetes', 'Pars vers les planètes']],
    'jeu-robot': [['jeu-codes', 'Perce les codes secrets'], ['jeu-circuits', 'Fais passer le courant']],
    'jeu-ponts': [['jeu-3d-chantier', 'Construis une école'], ['jeu-engrenages', 'Fais tourner les roues']],
    'jeu-ferme': [['jeu-potager', 'Fais pousser des légumes'], ['jeu-foret', 'Va voir les animaux de la forêt']],
    'jeu-emotions': [['jeu-histoires', 'Raconte une histoire'], ['jeu-spectacle', 'Dis ce que tu as ressenti']]
  },
  noel: ['jeu-marche-noel', 'jeu-tournee-traineau', 'jeu-flocons', 'calendriers-avent']
};
if (typeof module === 'object') module.exports = MONDE;
