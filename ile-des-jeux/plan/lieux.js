/* The plan of the island (ticket D14): eight places along one road, from the harbour to the mountain. Each place has a few real buildings,
 * and a building holds the games that belong there. This is the only list: the page, the checker and the robot read it.
 * x, y: where the place is on ile.svg (its viewBox is 150 80 1180 800, cut out of creation/idees/ile-plan.svg). */
(function (R) {
  'use strict';
  var LIEUX = [
    { id: 'port', nom: 'Le port', c: '#1f7fb5', x: 455, y: 812, cote: 'd', dit: 'Ici arrivent les bateaux des pays lointains.', maisons: [
      ['Le phare', ['lumiere']], ['Le quai des pays lointains', ['3d-globe', 'tour-du-monde', 'pays', 'langues', 'anglais', 'espagnol', 'allemand', 'chinois']], ['La plage', ['3d-ocean', 'baignade']]] },
    { id: 'village', nom: 'Le village', c: '#c0532b', x: 700, y: 565, dit: 'Ici, on habite, on apprend et on travaille.', entrer: '../village/', maisons: [
      ['L’école', ['lettres', 'lecture', 'ecriture', 'orthographe', 'tables', 'calcul']], ['Les maisons', ['maison', 'cuisine', 'emotions']], ['Le carrefour', ['route']], ['La mairie', ['horloge', 'calendrier', 'village']],
      ['L’épicerie', ['monnaie']], ['La boulangerie', ['patisserie']], ['La pizzeria', ['fractions']], ['La poste', ['poste']], ['Le docteur', ['sante', 'corps', '3d-corps']], ['Les pompiers', ['pompiers']], ['La gare', ['train', 'metro']], ['Le chantier', ['3d-chantier', 'ponts']]] },
    { id: 'arts', nom: 'La place des arts', c: '#8a4fb0', x: 400, y: 445, dit: 'Ici, on joue de la musique, on danse et on peint.', maisons: [
      ['Le kiosque à musique', ['orchestre', 'instruments', 'solfege', 'rythmes', 'melodies']], ['Le théâtre', ['scene', 'danse', 'spectacle', 'histoires']], ['Le musée', ['musee', 'grandes-oeuvres', 'artistes', 'dessin']], ['Le petit cinéma', ['studio', 'films']]] },
    { id: 'stade', nom: 'Le stade', c: '#5b8a1c', x: 880, y: 722, dit: 'Ici, on court, on saute et on tente sa chance.', maisons: [
      ['La piste', ['olympiades', 'sports', 'karate']], ['La fête foraine', ['hasard', 'foire']]] },
    { id: 'ferme', nom: 'La ferme', c: '#a8820f', x: 1080, y: 555, dit: 'Ici poussent le blé et les légumes, et vivent les animaux.', maisons: [
      ['La basse-cour', ['ferme']], ['Le jardin', ['potager', 'plante']], ['Les ruches', ['3d-abeilles']], ['Le moulin', ['engrenages']]] },
    { id: 'foret', nom: 'La forêt', c: '#2c7a43', x: 1060, y: 372, dit: 'Ici, on suit les pistes sous les arbres.', maisons: [
      ['Les pistes', ['foret', 'gardiens']], ['L’étang', ['microscope']], ['La clairière', ['logique', '3d-sentier']]] },
    { id: 'montagne', nom: 'La montagne', c: '#5d5a55', x: 790, y: 232, dit: 'Ici tombe la neige, et la rivière commence.', maisons: [
      ['La station météo', ['meteo', 'flocons']], ['La grotte', ['cristaux', 'terre']], ['Le volcan', ['3d-volcan']], ['L’observatoire', ['planetes', '3d-fusee']]] },
    { id: 'temps', nom: 'Le chemin du temps', c: '#a3602c', x: 440, y: 262, dit: 'Ici, on marche du plus ancien au plus récent.', ordre: true, maisons: [
      ['Les dinosaures', ['3d-dinos']], ['L’Égypte', ['3d-egypte']], ['Le château fort', ['3d-chateau']], ['Le musée d’histoire', ['histoire', 'frise']]] }
  ];
  /* the games whose picture is in jeux/apercus/ and not in their own folder */
  var COMMUN = 'tour-du-monde pays baignade horloge village orchestre instruments scene danse spectacle musee grandes-oeuvres films sports karate foire plante flocons cristaux terre frise'.split(' ');
  var P = { lieux: LIEUX, commun: COMMUN, vue: [150, 80, 1180, 800], image: function (j) { return COMMUN.indexOf(j) < 0 ? 'jeu-' + j + '/apercu.jpg' : 'jeux/apercus/jeu-' + j + '.jpg'; } };
  if (typeof module !== 'undefined') module.exports = P; else R.PLAN = P;
})(this);
