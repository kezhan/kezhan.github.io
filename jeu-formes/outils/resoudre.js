// node outils/resoudre.js : cherche, pour chaque silhouette dessinée dans figures.js, une façon de la remplir
// avec ses pièces, et l'enregistre dans solutions.js. À relancer quand on dessine une nouvelle silhouette.
'use strict';
var fs = require('fs'), path = require('path');
var F = require('../figures.js');

var QUARTS = [[0.5, 0.2], [0.8, 0.5], [0.5, 0.8], [0.2, 0.5]];     // haut, droite, bas, gauche de chaque carreau
function dedans(p, poly) {
  var d = false;
  for (var i = 0, j = poly.length - 1; i < poly.length; j = i++) {
    var a = poly[i], b = poly[j];
    if ((a[1] > p[1]) !== (b[1] > p[1]) && p[0] < (b[0] - a[0]) * (p[1] - a[1]) / (b[1] - a[1]) + a[0]) d = !d;
  }
  return d;
}
function quarts(poly) {                 // les quarts de carreau couverts par un polygone posé sur le quadrillage
  var xs = poly.map(function (p) { return p[0]; }), ys = poly.map(function (p) { return p[1]; }), out = [];
  for (var y = Math.min.apply(0, ys); y < Math.max.apply(0, ys); y++) for (var x = Math.min.apply(0, xs); x < Math.max.apply(0, xs); x++)
    QUARTS.forEach(function (q, k) { if (dedans([x + q[0], y + q[1]], poly)) out.push(x + ',' + y + ',' + k); });
  return out;
}
function orientations(pts) {            // les façons de poser une pièce sur le quadrillage (quarts de tour, envers)
  var vues = {}, out = [];
  for (var f = 0; f < 2; f++) for (var r = 0; r < 4; r++) {
    var p = pts.map(function (q) { var x = f ? -q[0] : q[0], y = q[1], t; for (var i = 0; i < r; i++) { t = x; x = -y; y = t; } return [x, y]; });
    var mx = Math.min.apply(0, p.map(function (q) { return q[0]; })), my = Math.min.apply(0, p.map(function (q) { return q[1]; }));
    p = p.map(function (q) { return [q[0] - mx, q[1] - my]; });
    var k = quarts(p).sort().join(' ');
    if (!vues[k]) { vues[k] = 1; out.push(p); }
  }
  return out;
}
var LETTRES = { '#': [0, 1, 2, 3], a: [2, 3], b: [1, 2], c: [0, 1], d: [0, 3] };
function resoudre(dessin, pieces) {
  var but = {}, n = 0, H = dessin.length, W = Math.max.apply(0, dessin.map(function (l) { return l.length; }));
  dessin.forEach(function (l, y) { l.split('').forEach(function (ch, x) { (LETTRES[ch] || []).forEach(function (k) { but[x + ',' + y + ',' + k] = 1; n++; }); }); });
  var types = Object.keys(pieces.reduce(function (o, t) { o[t] = 1; return o; }, {})), reste = {}, poses = {};
  pieces.forEach(function (t) { reste[t] = (reste[t] || 0) + 1; });
  types.forEach(function (t) {
    poses[t] = [];
    orientations(F.FORMES[t].pts).forEach(function (o) {
      for (var y = -1; y <= H; y++) for (var x = -1; x <= W; x++) {
        var p = o.map(function (q) { return [q[0] + x, q[1] + y]; }), q = quarts(p);
        if (q.every(function (k) { return but[k]; })) poses[t].push({ pts: p, q: q });
      }
    });
  });
  var pris = {}, sol = [], cles = Object.keys(but).sort();
  function va() {
    var libre = null;
    for (var i = 0; i < cles.length; i++) if (!pris[cles[i]]) { libre = cles[i]; break; }
    if (!libre) return types.every(function (t) { return !reste[t]; });
    for (var ti = 0; ti < types.length; ti++) {
      var t = types[ti];
      if (!reste[t]) continue;
      for (var j = 0; j < poses[t].length; j++) {
        var po = poses[t][j];
        if (po.q.indexOf(libre) < 0 || po.q.some(function (k) { return pris[k]; })) continue;
        po.q.forEach(function (k) { pris[k] = 1; }); reste[t]--; sol.push([t, po.pts]);
        if (va()) return true;
        po.q.forEach(function (k) { pris[k] = 0; }); reste[t]++; sol.pop();
      }
    }
    return false;
  }
  return va() ? sol : null;
}

var sortie = {}, rates = 0;
Object.keys(F.DESSINS).forEach(function (nom) {
  var d = F.DESSINS[nom], sol = resoudre(d.dessin, d.pieces || F.TANGRAM);
  if (sol) sortie[nom] = sol; else rates++;
  console.log((sol ? '  ok     ' : '  SANS SOLUTION ') + nom);
});
var texte = '// Fichier écrit par « node outils/resoudre.js » : une solution enregistrée pour chaque silhouette de figures.js.\n' +
  '// « node verifier.js » contrôle que ces pièces ne se chevauchent pas et couvrent exactement la silhouette.\n' +
  '(function (racine) {\n  var S = {\n' + Object.keys(sortie).map(function (n) {
    return '    ' + JSON.stringify(n) + ': [' + sortie[n].map(function (s) { return JSON.stringify(s); }).join(', ') + ']';
  }).join(',\n') + '\n  };\n  if (typeof module !== \'undefined\' && module.exports) module.exports = S; else racine.Solutions = S;\n})(this);\n';
fs.writeFileSync(path.join(__dirname, '..', 'solutions.js'), texte);
console.log(Object.keys(sortie).length + ' solutions enregistrées' + (rates ? ', ' + rates + ' silhouettes sans solution' : ''));
process.exit(rates ? 1 : 0);
