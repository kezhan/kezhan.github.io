/* Comment réussir chaque étape d'action, avec les seuls outils que l'enfant a. Le vérificateur (sans écran) et le robot (dans la page) suivent la même liste.
 * [quoi, qui, combien] : c curseur, b bouton (début de son nom), t toucher, g glisser jusqu'à (x, y). Une fonction reçoit l'état e et rend le geste suivant, ou rien quand c'est fini.
 * rate : un essai manqué exprès avant, avec un mot attendu dans l'aide. */
'use strict';
const P = require('../calculs.js');
const c = (k, v) => ['c', k, v], b = nom => ['b', nom], t = g => ['t', g], g = (id, x, y) => ['g', id, x, y];
const gros = but => e => { const l = e.l.map((v, i) => [v, i]).sort((a, b) => b[0] - a[0]).slice(0, 2).map(q => q[1]), m = Object.keys(e.garde); if (but(e)) return; const r = l.filter(i => !e.garde[i]); return r.length ? t('e' + r[0]) : b('Semer'); };
module.exports = {
  marche: [[c('av', 45)], [c('froid', 80), b('Traverser')]],
  lumiere: [[g('torche', 78, 130), g('torche', 196, 110), t('torche')], [t('feu'), t('lampe'), t('bougie'), t('ampoule')]],
  graine: [[gros(e => e.gen >= 1)], [gros(e => P.moyenne(e.l) >= 11)]],
  compte: [[0, 1, 2, 3, 4, 5, 6].map(i => t('m' + i)), [b('Le soir')], [b('Un rond'), b('Un rond'), b('Une encoche'), b('Une encoche'), b('Une encoche')]],
  kadesh: [[t('egypte'), t('hatti')], [t('qui'), t('apres'), t('paix')], [c('aig', 62)]],
  vote: [[b('Être adulte'), b('Être un homme'), b('Être libre'), b('Parents')], [b('Être un homme'), b('Être libre')]],
  papier: [[b('Écraser'), b('Tamiser'), b('Sécher')], [t('samarcande'), t('bagdad'), t('espagne')]],
  etoiles: [[c('cap', 50), b('Naviguer')], [c('cap', 67), b('Naviguer')]],
  or: [[c('q', 90)], [c('q', 10)]],
  imprimer: [['L', 'U', 'N', 'E'].map(l => t('l' + l)), [c('h', 14)], ['U', 'N', 'E'].map(l => t('l' + l))],
  rencontre: [['Des Am', 'De l', 'Des Am', 'De l', 'Des Am', 'De l'].map(b), [c('an', 1600)]],
  tetes: [[b('Une voix par groupe')], [b('Une voix par personne')], [c('amis', 150)]],
  libres: [[t('revolte'), t('recit'), t('refus'), t('loi')], [c('an', 1888)]],
  vapeur: [[c('feu', 90)], [b('Partez')]],
  ligne: [[c('X', 100), c('X', 160), b('Pencher'), c('X', 230)], [b('Écouter')]],
  etincelle: [[b('Laisser')], [t('d'), b('Laisser')]],
  sel: [[c('j', 24)], [t('sel')], [b('Rester')]],
  ensemble: [[c('an', 2015)], [c('pays', 10)]],
  rate: { lumiere: [1, t('ampoule'), 'forêt'], papier: [0, b('Sécher'), 'écraser'], rencontre: [0, b('De l'), 'tomate'], imprimer: [0, t('lE'), 'lune'], sel: [2, b('Rendre'), '1922'], marche: [1, b('Traverser'), 'profonde'] }
};
