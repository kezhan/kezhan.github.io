#!/usr/bin/env node
// node jeu-ecriture/verifier.js : les modèles de tracé, sans navigateur. Contrôle ici ET dans jeu-lettres (les deux jeux doivent apprendre le même geste) :
//   le nombre de traits, leur ordre et leur sens (chiffres, capitales) ; la hauteur des cursives, en interlignes Seyès ; le point et la barre posés
//   après le mot ; les ronds qui partent vers la gauche, sans trait d'attaque en début de mot.
// Ce qui vient d'Éduscol et ce qui reste un choix d'école est dit dans outils-jeux/sources.md.
'use strict';
var path = require('path'), faits = 0, soucis = 0;
function dit(ok, quoi) { faits++; if (!ok) { soucis++; console.log('  ✗ ' + quoi); } }
global.window = {};
require(path.join(__dirname, 'modeles.js')); require(path.join(__dirname, '..', 'jeu-lettres', 'lettres.js'));
var M = global.window.Modeles, L = global.window.Lettres;

// Les deux jeux dans le même repère : ligne d'écriture à y = 0, y vers le bas, un interligne = 100.
var JEUX = [
  { nom: 'écriture', pts: function (g, id) { return M.fiche(g, id).traits.map(function (t) { return t.pts || t; }); }, dy: 0, m: M },
  { nom: 'lettres', pts: function (g, id) { return L.fiche(g, id).traits; }, dy: -300, m: L }
];

// Chaque trait en une lettre : v = descend droit, h = va à droite, d = oblique vers la droite en descendant, g = oblique vers la gauche en descendant,
// r = rond ou courbe qui part vers la gauche, c = courbe ou ligne brisée qui part autrement.
var CHIFFRES = { '0': 'r', '1': 'c', '2': 'c', '3': 'c', '4': 'cv', '5': 'rh', '6': 'r', '7': 'ch', '8': 'r', '9': 'r' };
var CAPS = { A: 'gdh', B: 'vc', C: 'r', D: 'vc', E: 'vhhh', F: 'vhh', G: 'r', H: 'vvh', I: 'v', J: 'c', K: 'v', L: 'c', M: 'vc', N: 'vdv', O: 'r', P: 'vc', Q: 'rd', R: 'vc', S: 'r', T: 'vh', U: 'c', V: 'c', W: 'c', X: 'dg', Z: 'c' };
function genre(t) {
  var a = t[0], b = t[t.length - 1], dx = b.x - a.x, dy = b.y - a.y, l = 0, i;
  for (i = 1; i < t.length; i++) l += Math.hypot(t[i].x - t[i - 1].x, t[i].y - t[i - 1].y);
  if (Math.hypot(dx, dy) > 0.97 * l) {
    if (Math.abs(dx) < 12) return dy > 0 ? 'v' : '(vers le haut)';
    if (Math.abs(dy) < 12) return dx > 0 ? 'h' : '(vers la gauche)';
    return dy < 0 ? '(remonte)' : dx > 0 ? 'd' : 'g';
  }
  return t[Math.min(8, t.length - 1)].x < a.x - 2 && courbe(t) ? 'r' : 'c';
}
function courbe(t) {          // le début du trait est-il courbe (un rond), et non une ligne droite ?
  var a = t[0], n = Math.min(40, t.length - 1), b = t[n], k = t[n >> 1];
  return Math.abs((b.x - a.x) * (k.y - a.y) - (b.y - a.y) * (k.x - a.x)) / (Math.hypot(b.x - a.x, b.y - a.y) || 1) > 4;
}
JEUX.forEach(function (J) {
  [['chiffre', CHIFFRES], ['cap', CAPS]].forEach(function (x) {
    Object.keys(x[1]).forEach(function (id) {
      var t = J.pts(x[0], id), vu = t.map(genre).join('');
      if (id === 'K') { dit(vu[0] === 'v' && t.length > 1, J.nom + ', K : le trait debout d’abord (' + vu + ')'); return; }   // la suite en un ou deux traits, selon le jeu
      dit(vu === x[1][id], J.nom + ', ' + id + ' : traits « ' + vu + ' », attendus « ' + x[1][id] + ' »');
    });
  });
  // Y : la petite branche de gauche, puis la grande qui part d'en haut à droite et descend jusqu'à la ligne
  var y2 = J.pts('cap', 'Y'), g = y2[1]; dit(y2.length === 2 && genre(y2[0]) === 'd' && g[0].x > y2[0][0].x && Math.abs(g[g.length - 1].y + J.dy) < 5, J.nom + ', Y : la branche de gauche, puis la grande');
  // E et F : les barres dans l'ordre haut, milieu, bas
  ['E', 'F'].forEach(function (id) { var y = J.pts('cap', id).slice(1).map(function (t) { return t[0].y; }); dit(y.every(function (v, i) { return !i || v > y[i - 1]; }), J.nom + ', ' + id + ' : les barres vont de haut en bas'); });
});

// Cursives : [jusqu'où monte la lettre, jusqu'où elle descend], en interlignes.
var HAUT = {}, BAS = {};
'abcdefghijklmnopqrstuvwxyz'.split('').forEach(function (c) { HAUT[c] = 'bfhkl'.indexOf(c) >= 0 ? 3 : 'td'.indexOf(c) >= 0 ? 2 : 1; BAS[c] = 'fgjpqyz'.indexOf(c) >= 0 ? 2 : 0; });
JEUX.forEach(function (J) {
  Object.keys(HAUT).forEach(function (c) {
    if (!J.m.CUR[c]) { dit(false, J.nom + ' : la cursive ' + c + ' manque'); return; }
    var t = J.pts('cur', c), y = t[0].concat(c === 'x' ? t[1] : []).map(function (p) { return p.y + J.dy; }), h = -Math.min.apply(0, y) / 100, b = Math.max.apply(0, y) / 100;
    dit(Math.abs(h - HAUT[c]) < 0.2, J.nom + ', ' + c + ' : monte à ' + h.toFixed(2) + ' interligne(s), attendu ' + HAUT[c]);
    dit(Math.abs(b - BAS[c]) < 0.25, J.nom + ', ' + c + ' : descend à ' + b.toFixed(2) + ' interligne(s), attendu ' + BAS[c]);
    dit(t.length === ('ijtx'.indexOf(c) >= 0 ? 2 : 1), J.nom + ', ' + c + ' : ' + t.length + ' trait(s)');
    if ('acdgoq'.indexOf(c) >= 0) dit(t[0][0].y + J.dy < -60 && t[0][10].x < t[0][0].x, J.nom + ', ' + c + ' : le rond part d’en haut, vers la gauche, sans trait d’attaque');
    else if (c !== 'x') dit(Math.abs(t[0][0].y + J.dy) < 12, J.nom + ', ' + c + ' : le trait d’attaque part de la ligne');
  });
  // le point et la barre après le mot : dans « titi », un seul long trait, puis barre, point, barre, point
  var titi = J.pts('cur', 'titi').map(function (t) { return t.length === 1 ? 'point' : genre(t) === 'h' ? 'barre' : 'mot'; }).join(' ');
  dit(titi === 'mot barre point barre point', J.nom + ', « titi » : ' + titi);
});
console.log(faits + ' contrôles sur les modèles des deux jeux, ' + (soucis ? soucis + ' écart(s).' : 'tout est en ordre.'));
process.exit(soucis ? 1 : 0);
