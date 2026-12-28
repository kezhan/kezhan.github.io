// node jeu-decouvertes/outils/continents.js DOSSIER : refait jeu-decouvertes/terres.js, les vrais contours de l'Afrique, de l'Amérique du Sud et de l'Australie : la plage, et le bord sous la mer (à 1 000 mètres de fond).
// DOSSIER contient land50.json (ne_50m_land), land110.json (ne_110m_land) et b1000.json (ne_10m_bathymetry_J_1000) de Natural Earth, domaine public : raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/
'use strict';
const fs = require('fs'), path = require('path'), Z = process.argv[2], lire = f => JSON.parse(fs.readFileSync(path.join(Z, f), 'utf8')).features.flatMap(f => f.geometry.type === 'Polygon' ? [f.geometry.coordinates] : f.geometry.coordinates).flat();
// un masque par continent : on coupe à Suez, à Panama, et au nord de l'Australie
const MASQUES = {
  afrique: [[-26, 20], [-20, 34], [-6, 35.95], [2, 37.6], [10.2, 38], [12, 35], [20, 33.5], [32, 32], [32.6, 30], [34.5, 27.5], [39.3, 20], [43.2, 12.6], [44.5, 11.6], [52, 13.2], [62, 10], [48, -3], [41.6, -11.5], [40.6, -18], [38, -28], [30, -42], [8, -42], [2, -8], [-26, 0]],
  sud: [[-77.3, 8.7], [-79, 11.5], [-72, 14], [-60, 12.6], [-45, 9], [-28, 0], [-28, -12], [-44, -62], [-80, -62], [-84, -8], [-83, 3], [-78, 7]],
  australie: [[110, -10.8], [125, -9.9], [141, -10.4], [145, -10], [147, -13], [158, -22], [158, -45], [140, -48], [110, -40]]
}, DEDANS = { afrique: [20, 5], sud: [-60, -10], australie: [134, -25] };
const dans = (p, l) => { let r = false; for (let i = 0, j = l.length - 1; i < l.length; j = i++) if (l[i][1] > p[1] !== l[j][1] > p[1] && p[0] < (l[j][0] - l[i][0]) * (p[1] - l[i][1]) / (l[j][1] - l[i][1]) + l[i][0]) r = !r; return r; };
function simple(l, e) { if (l.length < 3) return l; const a = l[0], b = l[l.length - 1]; let m = 0, k = 0; for (let i = 1; i < l.length - 1; i++) { const dx = b[0] - a[0], dy = b[1] - a[1], n = dx * dx + dy * dy, t = n ? Math.max(0, Math.min(1, ((l[i][0] - a[0]) * dx + (l[i][1] - a[1]) * dy) / n)) : 0, d = Math.hypot(l[i][0] - a[0] - t * dx, l[i][1] - a[1] - t * dy); if (d > m) { m = d; k = i; } } return m > e ? simple(l.slice(0, k + 1), e).slice(0, -1).concat(simple(l.slice(k), e)) : [a, b]; }
// la plage : l'anneau qui contient le continent, coupé au masque
const R = {}, terre = lire('land50.json'), eau = lire('b1000.json'), PAS = 0.1; function range(r, e) { let m = 0, q = 0; r.forEach((p, i) => { const z = Math.hypot(p[0] - r[0][0], p[1] - r[0][1]); if (z > m) { m = z; q = i; } }); return simple(r.slice(0, q + 1), e).slice(0, -1).concat(simple(r.slice(q), e)).map(p => p.map(x => Math.round(x * 10) / 10)); }
// le bord sous la mer : la source le découpe en carreaux, alors on remplit une grille d'un dixième de degré, on garde le morceau qui tient au continent, et l'on suit son bord
function fond(k) {
  const M = MASQUES[k], x0 = Math.min(...M.map(p => p[0])) - 1, y0 = Math.min(...M.map(p => p[1])) - 1, L = Math.ceil((Math.max(...M.map(p => p[0])) + 1 - x0) / PAS), H = Math.ceil((Math.max(...M.map(p => p[1])) + 1 - y0) / PAS), g = new Uint8Array(L * H), sec = new Uint8Array(L * H);
  for (let j = 0; j < H; j++) { const y = y0 + (j + 0.503) * PAS, c = []; for (const r of eau) for (let i = 0; i < r.length - 1; i++) { const a = r[i], b = r[i + 1]; if (a[1] > y !== b[1] > y) c.push(a[0] + (y - a[1]) / (b[1] - a[1]) * (b[0] - a[0])); } c.sort((a, b) => a - b); for (let i = 0; i < L; i++) { const x = x0 + (i + 0.5) * PAS; let n = 0; while (n < c.length && c[n] < x) n++; if (!(n % 2) && dans([x, y], M)) g[j * L + i] = 1; } }
  const d = DEDANS[k], pile = [Math.floor((d[1] - y0) / PAS) * L + Math.floor((d[0] - x0) / PAS)]; while (pile.length) { const q = pile.pop(); if (!g[q] || sec[q]) continue; sec[q] = 1; pile.push(q - 1, q + 1, q - L, q + L); }
  // on longe le bord, la terre à main gauche
  const plein = (i, j) => sec[j * L + i]; let s = sec.indexOf(1), i = s % L, j = Math.floor(s / L), dir = 0; const D = [[1, 0], [0, 1], [-1, 0], [0, -1]], r = [], i0 = i, j0 = j;
  do { r.push([x0 + i * PAS, y0 + j * PAS]); const t = dir => { const [a, b] = [[[0, 0], [0, -1]], [[-1, 0], [0, 0]], [[-1, -1], [-1, 0]], [[0, -1], [-1, -1]]][dir]; return plein(i + a[0], j + a[1]) && !plein(i + b[0], j + b[1]); }; dir = [dir + 3, dir, dir + 1, dir + 2].map(q => q % 4).find(t); if (dir === undefined) throw new Error(k + ' : bord perdu'); i += D[dir][0]; j += D[dir][1]; } while (i !== i0 || j !== j0); return r;
}
for (const k in MASQUES) {
  const c = terre.filter(r => dans(DEDANS[k], r)).sort((a, b) => a.length - b.length)[0]; let r = c.slice(0, -1); const d = r.findIndex((p, i) => dans(p, MASQUES[k]) && !dans(r[(i + r.length - 1) % r.length], MASQUES[k])); if (d > 0) r = r.slice(d).concat(r.slice(0, d)); // la pointe de l'Espagne tombe aussi dans le masque : les bouts de moins de six points s'en vont
  const suites = [[]]; for (const p of r) if (dans(p, MASQUES[k])) suites[suites.length - 1].push(p); else if (suites[suites.length - 1].length) suites.push([]); r = suites.filter(l => l.length > 5).flat();
  R[k] = { plage: range(r, 0.3), fond: range(fond(k), 0.4) };
}
// les autres terres, seulement pour habiller la boule : un trait grossier (ne_110m_land)
R.autres = lire('land110.json').filter(r => r.length > 24).map(r => r.filter(p => !Object.keys(MASQUES).some(k => dans(p, MASQUES[k]) || k === 'australie' && dans(DEDANS[k], r) || k === 'sud' && p[1] < 8 && p[0] < -34 && p[0] > -82 && p[1] > -56))).filter(r => r.length > 12).map(r => range(r, 1.2));
fs.writeFileSync(path.join(__dirname, '../terres.js'), "/* Les vrais contours de trois continents, en degrés [longitude, latitude] : la plage, et le bord sous la mer, à 1 000 mètres de fond ; autres : le reste du monde, en gros. Natural Earth, domaine public ; fait par outils/continents.js, ne pas retoucher à la main. */\n(function (R) { 'use strict'; var T = " + JSON.stringify(R) + "; R.Terres = T; if (typeof module === 'object' && module.exports) module.exports = T; })(typeof window !== 'undefined' ? window : this);\n");
for (const k in MASQUES) console.log(k, R[k].plage.length, R[k].fond.length); console.log('autres', R.autres.map(r => r.length).join()); console.log(fs.statSync(path.join(__dirname, '../terres.js')).size);
