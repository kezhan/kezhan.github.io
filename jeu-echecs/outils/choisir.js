// node outils/choisir.js fichier… > problemes.js : garde, parmi les lignes de fabriquer.js, des problèmes variés (pas deux voisins), du plus léger au plus chargé.
'use strict';
var fs = require('fs'), E = require('../moteur.js'), T = require('../tactique.js'), L = [], vus = {};
process.argv.slice(2).forEach(function (f) { fs.readFileSync(f, 'utf8').split('\n').forEach(function (l) { if (!l) return; try { var p = JSON.parse(l); if (!vus[p.fen]) { vus[p.fen] = 1; L.push(p); } } catch (e) { /* ligne coupée */ } }); });
function plat(f) { return f.split(' ')[0].replace(/\d/g, function (n) { return '........'.slice(0, +n); }).replace(/\//g, ''); }
function voisins(a, b) { var x = plat(a.fen), y = plat(b.fen), d = 0; for (var i = 0; i < 64; i++) if (x[i] !== y[i]) d++; return d < 9 || a.c === b.c && a.t === b.t; }
// la figure annoncée, un seul bon coup, et le gain tient encore quand on regarde deux demi-coups de plus
function sur(p) {
  if (/^mat/.test(p.th)) return true; var s = E.depuisFEN(p.fen), k = function (c) { return c.charCodeAt(0) - 97 + (8 - +c.charAt(1)) * 8; }, m = E.coups(s).filter(function (c) { return c.de === k(p.c.slice(0, 2)) && c.a === k(p.c.slice(2)); })[0];
  return !!m && T.seulBon(p.th, s, m) && T.gain(s, m, 3) >= 2 && T.gain(s, m, 4) >= 2;
}
function prendre(filtre, combien, parPiece) {
  var l = L.filter(filtre).sort(function (a, b) { return a.n - b.n; }), r = [], par = {}, i;
  // on parcourt toute la liste à pas réguliers pour mélanger les positions légères et chargées
  for (var pas = Math.max(1, Math.floor(l.length / combien / 2)), d = 0; d < pas && r.length < combien; d++) for (i = d; i < l.length && r.length < combien; i += pas) { var p = l[i]; if ((par[p.t] || 0) >= (parPiece || 99) || r.some(function (q) { return voisins(p, q); }) || !sur(p)) continue; par[p.t] = (par[p.t] || 0) + 1; r.push(p); }
  return r.sort(function (a, b) { return a.n - b.n; }).map(function (p) { return p.fen.split(' ')[0] + ' ' + p.c; });
}
var R = {
  prise: prendre(function (p) { return p.th === 'prise' && p.n >= 9 && p.n <= 18 && p.g >= 3 && p.t !== 'K'; }, 24, 7),
  cavalier: prendre(function (p) { return p.th === 'fourchette' && p.t === 'N' && p.n <= 18; }, 24),
  fourchette: prendre(function (p) { return p.th === 'fourchette' && p.t !== 'N' && p.n <= 18; }, 24, 8),
  clouage: prendre(function (p) { return p.th === 'clouage' && p.n <= 17; }, 24, 11),
  enfilade: prendre(function (p) { return p.th === 'enfilade' && p.n <= 17; }, 24, 9),
  decouverte: prendre(function (p) { return p.th === 'decouverte' && p.n <= 17; }, 24, 12),
  mat1: prendre(function (p) { return p.th === 'mat1' && p.n >= 7 && p.n <= 18; }, 30, 9),
  mat2: prendre(function (p) { return p.th === 'mat2' && p.n <= 8 && p.n >= 5; }, 24, 9),
  mat2dur: prendre(function (p) { return p.th === 'mat2' && p.n >= 9; }, 30, 10)
};
process.stdout.write("// Fabriqué par outils/fabriquer.js puis outils/choisir.js, revérifié par verifier.js : « position, blancs au trait » puis « le seul bon coup ».\n(function (racine) {\n  'use strict';\n  var P = {\n" + Object.keys(R).map(function (k) { return '    ' + k + ': [\n' + R[k].map(function (x) { return "      '" + x + "'"; }).join(',\n') + '\n    ]'; }).join(',\n') + "\n  };\n  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Problemes = P;\n})(this);\n");
console.error(Object.keys(R).map(function (k) { return k + ' ' + R[k].length; }).join(', '));
