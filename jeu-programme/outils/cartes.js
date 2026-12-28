#!/usr/bin/env node
/* node jeu-programme/outils/cartes.js : fabrique ../cartes-hg.js, les fonds de carte du cahier, à partir des contours déjà dans le dépôt :
 * jeu-tour-du-monde/monde.js et jeu-france/donnees.js (Natural Earth, domaine public). Tout est simplifié : ces cartes servent à se repérer, pas à mesurer. */
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm'), R = path.join(__dirname, '../..'), w = {}; w.window = w; vm.createContext(w);
['jeu-tour-du-monde/monde.js', 'jeu-france/donnees.js'].forEach(f => vm.runInContext(fs.readFileSync(path.join(R, f), 'utf8'), w));
// un pays coupé par le 180e méridien (Russie, Fidji) est recousu vers l'est : la carte s'arrête au bord
w.MONDE.forEach(m => { if (m[1].slice(0, 2) !== 'AQ') m[2] = m[2].map(a => { const lon = a.filter((v, i) => i % 2 === 0); return Math.max(...lon) - Math.min(...lon) > 1800 ? a.map((v, i) => i % 2 || v > 0 ? v : v + 3600) : a; }); if (m[0] === 'Russie') m[2] = m[2].map(a => a[0] < -1500 ? a.map((v, i) => i % 2 ? v : v + 3600) : a); });
// Douglas-Peucker, puis un chemin en écarts entiers
function simple(P, e) { if (P.length < 3) return P; const [a, b] = [P[0], P[P.length - 1]], L = Math.hypot(b[0] - a[0], b[1] - a[1]) || 1; let m = 0, j = 0; P.forEach((p, i) => { const d = a[0] === b[0] && a[1] === b[1] ? Math.hypot(p[0] - a[0], p[1] - a[1]) : Math.abs((b[0] - a[0]) * (a[1] - p[1]) - (a[0] - p[0]) * (b[1] - a[1])) / L; if (d > m) { m = d; j = i; } }); return m > e ? simple(P.slice(0, j + 1), e).slice(0, -1).concat(simple(P.slice(j), e)) : [a, b]; }
const paires = t => { const P = []; for (let i = 0; i < t.length; i += 2) P.push([t[i], t[i + 1]]); return P; };
const aire = P => Math.abs(P.reduce((s, p, i) => { const q = P[(i + 1) % P.length]; return s + p[0] * q[1] - q[0] * p[1]; }, 0)) / 2;
function chemin(P, ferme) { let x = Math.round(P[0][0] * 10), y = Math.round(P[0][1] * 10), s = 'M' + x / 10 + ' ' + y / 10; P.slice(1).forEach(p => { const X = Math.round(p[0] * 10), Y = Math.round(p[1] * 10); if (X === x && Y === y) return; s += 'l' + (X - x) / 10 + ' ' + (Y - y) / 10; x = X; y = Y; }); return s + (ferme ? 'z' : ''); }
const dessine = (anneaux, pr, e, mini) => anneaux.map(a => simple(paires(a).map(pr), e)).filter(P => P.length > 3 && aire(P) > mini).map(P => chemin(P, true)).join('');
// le monde : 340 de large ; la bande du bas est l'Antarctique
const M = p => [170 + p[0] / 10 * 0.94, 98 - p[1] / 10 * 0.98], monde = {}; w.MONDE.forEach(([nom, c, a]) => { const k = nom === 'Russie' ? 'AS' : c.slice(0, 2); monde[k] = (monde[k] || '') + dessine(a, M, 0.7, 1.2); });
// l'Europe : de 11° ouest à 34° est, de 35° à 69° nord ; en couleur, les 27 pays de l'Union
const UE = 'Allemagne,Autriche,Belgique,Bulgarie,Chypre,Croatie,Danemark,Espagne,Estonie,Finlande,France,Grèce,Hongrie,Irlande,Italie,Lettonie,Lituanie,Luxembourg,Malte,Pays-Bas,Pologne,Portugal,Roumanie,Slovaquie,Slovénie,Suède,Tchéquie'.split(','), E = p => [(p[0] / 10 + 11) * 7.1, (69 - p[1] / 10) * 9.4], europe = { UE: '', HORS: '' }, vus = [];
w.MONDE.forEach(([nom, c, a]) => { const pres = a.filter(x => paires(x).some(p => p[0] > -110 && p[0] < 340 && p[1] > 350 && p[1] < 690)); if (!pres.length) return; const u = UE.includes(nom) || nom === 'République tchèque'; if (u) vus.push(nom); europe[u ? 'UE' : 'HORS'] += dessine(pres.map(x => x.map((v, i) => i % 2 ? Math.max(300, Math.min(730, v)) : Math.max(-140, Math.min(370, v)))), E, 0.7, 2.5); });
// la France : vue de 1184 sur 1080, ramenée à 320 sur 292
const F = p => [p[0] * 0.27, p[1] * 0.27], D = w.DONNEES, geo = (lat, lon) => [(lon + 6.6) * 100 * D.proj.cos * 0.27, (51.7 - lat) * 27];
const france = { regions: D.regions.map(r => dessine(r.polys, F, 0.6, 3)), fleuves: {}, massifs: {} };
D.fleuves.forEach(f => { france.fleuves[f.id] = chemin(simple(paires(f.pts).map(F), 0.6)); }); france.fleuves.rhin = chemin([[47.56, 7.59], [47.9, 7.57], [48.3, 7.74], [48.6, 7.8], [48.97, 8.23]].map(x => geo(x[0], x[1])));
D.massifs.forEach(m => { france.massifs[m.id] = chemin(simple(paires(m.poly).map(F), 0.8), true); });
const s = '/* Fabriqué par outils/cartes.js, à partir de Natural Earth (domaine public) : ne pas modifier à la main. Contours simplifiés, frontières indicatives. */\n(typeof window === \'undefined\' ? global : window).Exos.fonds = ' + JSON.stringify({ monde, europe, france }) + ';\n';
fs.writeFileSync(path.join(__dirname, '../cartes-hg.js'), s); console.log(s.length + ' octets ; Union : ' + vus.length + ' pays, sans ' + UE.filter(x => !vus.includes(x)).join(', ') + ' ; massifs ' + Object.keys(france.massifs) + ' ; fleuves ' + Object.keys(france.fleuves) + ' ; continents ' + Object.keys(monde));
