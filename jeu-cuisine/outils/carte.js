// Fabrique jeu-cuisine/monde.js : les côtes et les seize pays du jeu, projetés et simplifiés.
//   (depuis la racine du site)  node jeu-cuisine/outils/carte.js
// Source : jeu-tour-du-monde/monde.js, c'est-à-dire Natural Earth 1:110m (domaine public, naturalearthdata.com),
// repris du paquet world-atlas de Mike Bostock (licence ISC).
'use strict';
var fs = require('fs'), path = require('path'), racine = path.join(__dirname, '..', '..');
global.window = {}; require(path.join(racine, 'jeu-tour-du-monde', 'monde.js'));
var MONDE = global.window.MONDE; delete global.window;
var G = require('../dessins.js');
var PAYS = { France: 'france', Italie: 'italie', Maroc: 'maroc', 'Sénégal': 'senegal', Mexique: 'mexique', 'Brésil': 'bresil', Inde: 'inde', Chine: 'chine', 'Viêt Nam': 'vietnam', Japon: 'japon',
  Espagne: 'espagne', 'Grèce': 'grece', 'Éthiopie': 'ethiopie', 'Pérou': 'perou', Canada: 'canada', 'Thaïlande': 'thailande' };

function points(anneau) {
  var p = []; for (var i = 0; i < anneau.length; i += 2) p.push([anneau[i] / 10, anneau[i + 1] / 10]);
  // un anneau qui traverse le 180e méridien est déroulé, et la pointe de la Sibérie reste collée à l'Asie
  for (i = 1; i < p.length; i++) { while (p[i][0] - p[i - 1][0] > 180) p[i][0] -= 360; while (p[i][0] - p[i - 1][0] < -180) p[i][0] += 360; }
  var milieu = p.reduce(function (s, q) { return s + q[0]; }, 0) / p.length;
  if (milieu < -169) p.forEach(function (q) { q[0] += 360; });
  return p;
}
// l'Oural et le fleuve du même nom : la limite d'usage entre l'Europe et l'Asie (longitude selon la latitude)
var OURAL = [[90, 66], [69, 66], [66, 64], [62, 60], [57, 59.5], [53, 59], [50, 60], [0, 60]];
function oural(lat) { for (var i = 1; i < OURAL.length; i++) if (lat >= OURAL[i][0]) { var a = OURAL[i], b = OURAL[i - 1]; return a[1] + (b[1] - a[1]) * (lat - a[0]) / (b[0] - a[0]); } return 60; }
// garde la partie d'un anneau à l'ouest (ou à l'est) de l'Oural, en suivant la limite
function couper(p, ouest) {
  var r = [];
  function dedans(q) { return ouest === (q[0] <= oural(q[1])); }
  p.forEach(function (a, i) {
    var b = p[(i + 1) % p.length];
    if (dedans(a)) r.push(a);
    if (dedans(a) !== dedans(b)) {
      var lat = (a[1] + b[1]) / 2; r.push([oural(lat), lat, 1]);
    }
  });
  // deux points de coupe qui se suivent sont reliés le long de la limite
  var s = [];
  r.forEach(function (a, i) {
    s.push(a); var b = r[(i + 1) % r.length];
    if (a[2] && b[2] && Math.abs(a[1] - b[1]) > 1) for (var k = 1; k < 12; k++) { var lat = a[1] + (b[1] - a[1]) * k / 12; s.push([oural(lat), lat]); }
  });
  return s;
}
function chemin(p, finesse, mini) {
  var q = p.map(function (c) { return G.projeter(c[0], c[1]); }), r = [q[0]], aire = 0;
  q.forEach(function (c) { var d = r[r.length - 1]; if (Math.hypot(c[0] - d[0], c[1] - d[1]) >= finesse) r.push(c); });
  r.forEach(function (c, i) { var d = r[(i + 1) % r.length]; aire += c[0] * d[1] - d[0] * c[1]; });
  if (r.length < 3 || Math.abs(aire / 2) < mini) return '';
  return 'M' + r.map(function (c) { return c[0] + ' ' + c[1]; }).join('L') + 'Z';
}
var terres = { AN: '', AS: '', EU: '', AF: '', SU: '', OC: '' }, pays = {};
var SUD_AM = ['Argentine', 'Chili', 'Uruguay', 'Brésil', 'Bolivie', 'Pérou', 'Colombie', 'Venezuela', 'Guyana', 'Suriname', 'Guyane (France)', 'Équateur', 'Paraguay', 'Îles Malouines', 'Trinité-et-Tobago'];
var ASIE = ['Turquie', 'Kazakhstan', 'Azerbaïdjan', 'Géorgie', 'Arménie', 'Chypre'];
MONDE.forEach(function (x) {
  if (x[0] === 'Antarctique') return;
  var c = SUD_AM.indexOf(x[0]) >= 0 ? 'SU' : ASIE.indexOf(x[0]) >= 0 ? 'AS' : (x[0] === 'Égypte' ? 'AF' : x[1].slice(0, 2));
  if (!(c in terres)) c = 'AN';
  x[2].map(points).forEach(function (p) {
    if (PAYS[x[0]]) pays[PAYS[x[0]]] = (pays[PAYS[x[0]]] || '') + chemin(p, 0.5, 0.3);
    if (x[0] === 'Russie') { [true, false].forEach(function (o) { var m = couper(p, o); if (m.length > 2) terres[o ? 'EU' : 'AS'] += chemin(m, 1.1, 0.8); }); return; }
    terres[c] += chemin(p, 1, 0.6);
  });
});
fs.writeFileSync(path.join(__dirname, '..', 'monde.js'),
  '// Fabriqué par outils/carte.js : ne pas modifier à la main.\n' +
  '// Côtes et pays : Natural Earth 1:110m, domaine public (naturalearthdata.com), via le paquet world-atlas (licence ISC). Contours indicatifs, à très petite échelle.\n' +
  '(function (racine) {\n  var M = ' + JSON.stringify({ terres: terres, pays: pays }) + ';\n' +
  "  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.MondeChefs = M;\n})(typeof window !== 'undefined' ? window : this);\n");
console.log(Object.keys(pays).length + ' pays, ' + Object.keys(terres).map(function (k) { return k + ' ' + terres[k].length; }).join(', '));
