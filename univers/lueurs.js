/* Ce que l'enfant sait déjà faire, posé à la date où des gens l'ont trouvé avant lui.
 * LUEURS : étape (epoques.js) ou personne (g:…, geants.js) : [ce qu'il sait faire, les jeux (ou un savoir « s: » de la carte des idées) où il l'a montré].
 * Une étape s'allume quand ces jeux lui ont rapporté SEUIL points : assez pour l'avoir vraiment fait. Elle ne s'éteint plus jamais.
 * On ne dit ici que ce que le jeu fait faire, et ce que l'étape raconte déjà avec sa source. */
(function () {
  'use strict';
  var T = {
    SEUIL: 20,
    faire: {
      flute: ['tu fais de la musique', 'jeu-melodies jeu-rythmes'],
      grotte: ['tu dessines', 'jeu-dessin jeu-studio'],
      ishango: ['tu sais compter', 'jeu-train jeu-3d-cubes'],
      champs: ['tu fais pousser des graines', 'jeu-potager jeu-ferme'],
      roue: ['tu fais tourner des roues', 'jeu-engrenages'],
      ecriture: ['tu traces des lettres', 'jeu-ecriture jeu-lettres'],
      pyramide: ['tu mesures avant de construire', 'jeu-mesures jeu-3d-egypte'],
      'g:ahmes': ['tu multiplies', 'jeu-tables'],
      'g:euclide': ['tu connais les formes', 'jeu-formes'],
      balle: ['tu fais du sport', 'jeu-olympiades jeu-karate'],
      aqueduc: ['tu construis des ponts', 'jeu-ponts'],
      'g:zu': ['tu connais les jours et les mois', 'jeu-calendrier'],
      'g:brahmagupta': ['tu comptes sous zéro', 's:relatifs'],
      'g:alkhwarizmi': ['tu calcules avec les dix chiffres', 'jeu-calcul jeu-3d-sentier'],
      echecs: ['tu joues aux échecs', 'jeu-echecs'],
      soutra: ['tu lis', 'jeu-lecture ile-aux-mots jeu-histoires'],
      'g:haytham': ['tu joues avec les ombres', 'jeu-lumiere'],
      'g:jazari': ['tu lis l’heure', 'jeu-horloge'],
      'g:fibonacci': ['tu comptes ta monnaie', 'jeu-monnaie'],
      pirogue: ['tu trouves ton chemin', 'jeu-tresor jeu-metro'],
      gutenberg: ['tu assembles des mots', 'jeu-moulin jeu-orthographe'],
      'g:copernic': ['tu connais les planètes', 'jeu-planetes'],
      'g:stevin': ['tu comptes avec des dixièmes', 's:decimaux'],
      'g:descartes': ['tu repères une case', 'jeu-pixel'],
      'g:bach': ['tu lis des notes', 'jeu-solfege partitions'],
      'g:haydn': ['tu reconnais les instruments', 'jeu-orchestre'],
      vaccin: ['tu prends soin de ton corps', 'jeu-sante'],
      'g:hokusai': ['tu regardes les tableaux', 'jeu-artistes'],
      'g:ada': ['tu écris des programmes', 'jeu-robot'],
      'g:vangogh': ['tu mélanges les couleurs', 'jeu-couleurs'],
      'g:rontgen': ['tu connais tes os et tes muscles', 'jeu-3d-corps jeu-corps'],
      'g:tesla': ['tu allumes des lampes', 'jeu-circuits'],
      cassenoisette: ['tu danses', 'jeu-danse'],
      avion: ['tu fais voler un avion', 'jeu-aeroport'],
      valentina: ['tu fais décoller une fusée', 'jeu-3d-fusee'],
      'g:turing': ['tu perces des messages secrets', 'jeu-codes'],
      enfants: ['tu sais dire ce que tu ressens', 'jeu-emotions'],
      web: ['tu es prudent sur internet', 'jeu-internet']
    },
    // points : { dossier: { points } } (Joueurs.parJeu) ; vus : { savoir: 1 } ; avant : ce qui était déjà allumé
    allumer: function (points, vus, avant) {
      var r = []; Object.keys(T.faire).forEach(function (k) {
        var n = 0, l = T.faire[k][1].split(' '); l.forEach(function (x) { if (x.indexOf('s:') === 0) { if (vus[x.slice(2)]) n = T.SEUIL; } else n += points[x] && points[x].points || 0; });
        if (n >= T.SEUIL || (avant || []).indexOf(k) >= 0) r.push(k);
      }); return r;
    },
    jeu: function (k) { var x = T.faire[k][1].split(' ')[0]; return x.indexOf('s:') === 0 ? 'jeu-notions/#' + x.slice(2) : x + '/'; }
  };
  if (typeof module === 'object') module.exports = T; if (typeof window === 'object') window.LUEURS = T;
})();
