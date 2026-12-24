// Prépare donnees-grands.js : le Rhin et les affluents des étapes « grands », tirés de Natural Earth (domaine public). Voir ../SOURCES.md.
//   node outils/preparer-grands.js <dossier avec ne_10m_rivers_lake_centerlines.geojson et ne_10m_rivers_europe.geojson>
// Même projection et même simplification que preparer.js ; chaque tracé va de la source vers l'aval.
'use strict';
var fs = require('fs'), path = require('path'), D = require('../donnees.js'), P = D.proj, SRC = process.argv[2];
if (!SRC) { console.error('usage : node preparer-grands.js <dossier NE>'); process.exit(1); }
function X(lon) { return (lon - P.ouest) * P.cos * P.k; } function Y(lat) { return (P.nord - lat) * P.k; } function r1(v) { return Math.round(v * 10) / 10; }
var tout = ['ne_10m_rivers_lake_centerlines', 'ne_10m_rivers_europe'].reduce(function (t, f) { return t.concat(JSON.parse(fs.readFileSync(path.join(SRC, f + '.geojson'), 'utf8')).features); }, []);
function troncons(noms) { var t = []; tout.forEach(function (f) { if (noms.indexOf(f.properties.name) < 0 || !f.geometry) return; (f.geometry.type === 'LineString' ? [f.geometry.coordinates] : f.geometry.coordinates).forEach(function (s) { if (s.length > 1) t.push(s); }); }); return t; }
function chaine(reste, fin) {        // recolle les tronçons bout à bout depuis la source
  var l = []; for (;;) {
    var k = -1, bd = 0.1, inv = false; reste.forEach(function (s, i) { var a = Math.hypot(s[0][0] - fin[0], s[0][1] - fin[1]), b = Math.hypot(s[s.length - 1][0] - fin[0], s[s.length - 1][1] - fin[1]); if (a < bd) { bd = a; k = i; inv = false; } if (b < bd) { bd = b; k = i; inv = true; } });
    if (k < 0) return l; var s = reste.splice(k, 1)[0]; if (inv) s = s.slice().reverse(); l = l.concat(s); fin = s[s.length - 1];
  }
}
function distSeg(px, py, ax, ay, bx, by) { var dx = bx - ax, dy = by - ay, t = dx || dy ? ((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy) : 0; t = Math.max(0, Math.min(1, t)); return Math.hypot(px - ax - t * dx, py - ay - t * dy); }
function simplifier(l, tol) {
  var p = l.map(function (c) { return [X(c[0]), Y(c[1])]; }).filter(function (c) { return c[0] > -20 && c[0] < D.vue[0] + 20 && c[1] > -20 && c[1] < D.vue[1] + 20; }), g = p.map(function (c, i) { return !i || i === p.length - 1; });
  (function dp(a, b) { var m = -1, md = tol; for (var i = a + 1; i < b; i++) { var d = distSeg(p[i][0], p[i][1], p[a][0], p[a][1], p[b][0], p[b][1]); if (d > md) { md = d; m = i; } } if (m > 0) { g[m] = true; dp(a, m); dp(m, b); } })(0, p.length - 1);
  var o = []; p.forEach(function (c, i) { if (g[i]) o.push(r1(c[0]), r1(c[1])); }); return o;
}
var L = [
  { id: 'rhin', nom: 'le Rhin', noms: ['Rhein', 'Rhin', 'Rhine'], de: [8.71, 46.62], vers: null },
  { id: 'marne', nom: 'la Marne', noms: ['Marne'], de: [5.41, 47.88], vers: 'seine' },
  { id: 'saone', nom: 'la Saône', noms: ['Saône', 'Sane'], de: [6.16, 48.09], vers: 'rhone' },
  { id: 'durance', nom: 'la Durance', noms: ['Durance'], de: [6.68, 44.92], vers: 'rhone' },
  { id: 'dordogne', nom: 'la Dordogne', noms: ['Dordogne'], de: [2.75, 45.59], vers: 'garonne' },
  { id: 'tarn', nom: 'le Tarn', noms: ['Tarn'], de: [3.59, 44.22], vers: 'garonne' },
  { id: 'allier', nom: 'l’Allier', noms: ['Allier'], de: [3.88, 44.58], vers: 'loire' }
].map(function (r) { var l = chaine(troncons(r.noms), r.de); console.log(r.id, l.length, 'points, de', l[0], 'à', l[l.length - 1]); return { id: r.id, nom: r.nom, vers: r.vers, pts: simplifier(l, 0.9) }; });
fs.writeFileSync(path.join(__dirname, '..', 'donnees-grands.js'), '// Fichier fabriqué par outils/preparer-grands.js à partir de Natural Earth (domaine public) : ne pas modifier à la main. Voir SOURCES.md.\n(function (r) { var L = ' + JSON.stringify(L) + ';\n  if (typeof module !== "undefined" && module.exports) module.exports = L; else r.RIVIERES = L; })(this);\n');
