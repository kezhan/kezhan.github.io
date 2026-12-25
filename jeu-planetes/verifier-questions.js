// Refait les calculs de la troisième série de « Mission planètes » (grands.js), sans navigateur : node jeu-planetes/verifier-questions.js
'use strict';
var M = require('./grands.js'), P = require('./physique.js'), ko = 0, n = 0;
function dit(bon, txt) { n++; if (!bon) { ko++; console.log('  ✗ ' + txt); } }
dit(M.length === 10, 'dix missions');
M.forEach(function (m, i) {
  var ou = (i + 1) + '. ' + (m.t || m.etapes[0].t);
  dit(m.bravo && Array.isArray(m.visite), ou + ' : bravo et autocollants');
  dit(!/'|  /.test(JSON.stringify(m)), ou + ' : apostrophe droite ou espace double');
  if (m.type === 'lancer') dit(!!P.NIVEAUX[m.niveau], ou + ' : lancer inconnu');
  if (m.type === 'jour') m.etapes.forEach(function (e) { dit(((e.de + e.plus) % 24 + 24) % 24 === e.h, ou + ' : ' + e.t + ' → ' + e.h + ' h'); dit(e.tol < 15, ou + ' : une heure de trop serait acceptée'); });
  if (m.type === 'phases') m.etapes.forEach(function (e) {
    if (e.jours) dit(Math.abs((e.jours[0] + e.jours[1]) * 360 / 29.53 - e.phi) < 2, ou + ' : ' + e.t + ' → ' + e.phi + '°');
  });
  if (m.type === 'phases') m.etapes.forEach(function (e, k) { var av = k ? m.etapes[k - 1].phi : m.depart; dit(Math.abs(((av - e.phi) % 360 + 540) % 360 - 180) > e.tol, ou + ' : étape déjà gagnée au départ'); });
  (m.questions || []).forEach(function (q, k) {
    var o = ou + ', question ' + (k + 1), textes = q.choix.map(function (c) { return c[0]; });
    dit(textes.indexOf(q.bonne) >= 0 && new Set(textes).size === textes.length && q.choix.length >= 3, o + ' : choix');
    dit(q.q && q.astuce && q.ok && q.dessin, o + ' : il manque un texte');
    if (!q.calcul) { dit(q.dessin.genre === 'saisons', o + ' : une question chiffrée doit donner son calcul'); return; }
    dit(/^[\d.+*/()-]+$/.test(q.calcul), o + ' : calcul illisible');
    var v = Function('return ' + q.calcul)(), tol = q.tol || .06;
    var proches = q.choix.filter(function (c) { return Math.abs(c[1] - v) / v <= tol; });
    dit(proches.length === 1 && proches[0][0] === q.bonne, o + ' : le calcul donne ' + v);
  });
});
console.log(n + ' contrôles, ' + ko + ' échec(s).' + (ko ? '' : ' Tous les calculs sont justes.'));
process.exit(ko ? 1 : 0);
