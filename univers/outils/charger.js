// Le réseau entier, chargé comme dans la page, pour les vérificateurs et les robots. require('./charger.js')() ; charger({ sans: ['defis'] }) : comme si ce fichier manquait.
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm'), R = path.join(__dirname, '../..');
const FICHIERS = { histoires: 'jeu-origines/histoires.js', defis: 'jeu-defi/defis.js', experiences: 'jeu-experiences/donnees.js', notes: 'jeu-notes/recettes.js', philo: 'jeu-philo/questions.js', regards: 'jeu-regards/donnees.js', recits: 'jeu-recits/recits.js', musiques: 'jeu-grandes-musiques/toile.js', oeuvres: 'jeu-grandes-oeuvres/toile.js', scene: 'jeu-scene/toile.js', decouvertes: 'jeu-decouvertes/toile.js', films: 'jeu-films/liste.js', toileObjets: 'cartes/objets/toile.js' };
module.exports = function (o) {
  const w = global; w.window = global; require('../../joueurs/liens.js'); ['notions', 'multiplication', 'physique', 'son', 'onde', 'electricite', 'lumiere', 'chaleur', 'energie', 'quanta', 'vie-corps', 'vie-nature', 'vie-heritage', 'algebre', 'fractions', 'mesure', 'figures', 'hasard', 'suites', 'mots', 'musique'].forEach(f => require('../../jeu-notions/' + f + '.js')); require('../../cartes/evolutions.js');
  const c = {}; vm.runInNewContext(fs.readFileSync(path.join(R, 'cartes/cartes.js'), 'utf8') + ';this.C=CARTES', c); const G = require('../geants.js'), H = require('../fils.js'), S = { noms: LiensJeux.noms, sansFilms: ((o || {}).sans || []).includes('films') };
  Object.keys(FICHIERS).forEach(k => { if (!((o || {}).sans || []).includes(k)) S[k] = require(path.join(R, FICHIERS[k])); });
  require('../../cartes/objets/donnees.js'); require('../../cartes/objets/liens.js'); S.objets = w.OBJETS; S.liensObjets = w.OBJETS_LIENS;
  return { G, H, S, R: require('../raisons.js'), X: require('../reseau.js')(LiensJeux, Notions, c.C, EVOLUTIONS, G, { savoirs: require('../etoiles.js').lire(S), fils: H, raisons: require('../raisons.js') }) };
};
