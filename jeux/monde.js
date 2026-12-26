/* Le monde de l'accueil : dix îlots, et les jeux de chacun. C'est le seul fichier à changer quand un jeu arrive (puis : node jeux/outils/maquettes.js <dossier>).
 * montre : cinq lieux du modèle de l'île, posés sur l'îlot. sol : la couleur du sol. lieux : le modèle d'un jeu qui n'a pas le sien sur l'île.
 * jeux : du plus simple à ouvrir au plus riche. Tous les jeux de ile-des-jeux/jeux.js y sont, une fois et une seule (jeux/verifier.js). */
var MONDE = {
  lieux: { 'jeu-notions': 'observatoire', 'jeu-programme': 'ecole', 'jeu-langues': 'port' },
  ilots: [
    { id: 'nombres', nom: 'Compter', couleur: '#e8722c', montre: ['horloge', 'monnaie', 'tables', 'calcul', 'fractions'], jeux: ['jeu-calcul', 'jeu-train', 'jeu-monnaie', 'jeu-tables', 'jeu-horloge', 'jeu-fractions', 'jeu-mesures', 'jeu-3d-sentier', 'jeu-hasard', 'jeu-programme', 'jeu-notions'] },
    { id: 'lettres', nom: 'Lire et écrire', couleur: '#3f78cf', montre: ['lecture', 'ecriture', 'histoires', 'poste', 'grammaire'], jeux: ['jeu-lettres', 'jeu-lecture', 'jeu-ecriture', 'jeu-moulin', 'jeu-orthographe', 'jeu-grammaire', 'jeu-histoires', 'jeu-poste'] },
    { id: 'sciences', nom: 'Sciences', couleur: '#2b8f86', sol: '#6fc0a2', montre: ['observatoire', 'fusee', 'microscope', 'matiere', 'meteo'], jeux: ['jeu-matiere', 'jeu-planetes', 'jeu-corps', 'jeu-lumiere', 'jeu-meteo', 'jeu-3d-corps', 'jeu-microscope', 'jeu-3d-fusee', 'jeu-sante'] },
    { id: 'nature', nom: 'Nature', couleur: '#3d9a4a', sol: '#78c25a', montre: ['foret', 'abeilles', 'ferme', 'potager', 'safari'], jeux: ['jeu-ferme', 'jeu-foret', 'jeu-potager', 'jeu-3d-abeilles', 'jeu-3d-safari', 'jeu-gardiens', 'jeu-3d-ocean', 'jeu-3d-volcan', 'jeu-3d-dinos'] },
    { id: 'musique', nom: 'Musique', couleur: '#b04b9c', sol: '#93c979', montre: ['kiosque', 'piano', 'rythmes', 'solfege', 'melodies'], jeux: ['jeu-melodies', 'jeu-rythmes', 'partitions', 'jeu-orchestre', 'jeu-solfege', 'jeu-danse', 'jeu-spectacle'] },
    { id: 'logique', nom: 'Réfléchir', couleur: '#7657c4', sol: '#86c47c', montre: ['cubes', 'tresor', 'ludotheque', 'logique', 'echecs'], jeux: ['jeu-formes', 'jeu-logique', 'jeu-3d-cubes', 'jeu-tresor', 'jeu-ludotheque', 'jeu-codes', 'jeu-echecs'] },
    { id: 'langues', nom: 'Langues', couleur: '#d2473f', montre: ['chinois', 'anglais', 'allemand', 'espagnol', 'port'], jeux: ['ile-aux-mots', 'jeu-langues', 'jeu-anglais', 'jeu-allemand', 'jeu-espagnol', 'jeu-chinois'] },
    { id: 'village', nom: 'Le village', couleur: '#c25a34', montre: ['pompiers', 'patisserie', 'maison', 'emotions', 'metiers'], jeux: ['jeu-patisserie', 'jeu-cuisine', 'jeu-emotions', 'jeu-pompiers', 'jeu-metiers', 'jeu-maison', 'jeu-route', 'jeu-metro', 'jeu-aeroport', 'jeu-karate'] },
    { id: 'creer', nom: 'Créer', couleur: '#d48a00', sol: '#a2c66a', montre: ['engrenages', 'chantier', 'artistes', 'robot', 'couleurs'], jeux: ['jeu-couleurs', 'jeu-dessin', 'jeu-pixel', 'jeu-artistes', 'jeu-studio', 'jeu-robot', 'jeu-circuits', 'jeu-engrenages', 'jeu-ponts', 'jeu-3d-chantier', 'jeu-internet'] },
    { id: 'voyages', nom: 'Voyager', couleur: '#1f7fb5', sol: '#dcc27a', arbres: ['modele_palmier', 'modele_feuillu'], montre: ['chateau', 'egypte', 'ballon', 'globe', 'musee'], jeux: ['jeu-tour-du-monde', 'jeu-france', 'jeu-3d-globe', 'jeu-histoire', 'jeu-3d-chateau', 'jeu-3d-egypte', 'cartes', 'jeu-calendrier', 'jeu-olympiades'] }
  ],
  noel: ['jeu-marche-noel', 'jeu-tournee-traineau', 'jeu-flocons', 'calendriers-avent']
};
if (typeof module === 'object') module.exports = MONDE;
