#!/usr/bin/env node
// node jeu-3d-notredame/verifier.js : les fichiers, puis chaque réponse recalculée, et chaque lieu atteint à pied, en bas et en haut des tours. Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), P = require('./mesures.js'), S = require('./secrets.js'), D = __dirname, n = 0, ko = 0, lire = function (f) { return fs.readFileSync(path.join(D, f), 'utf8'); };
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
var html = lire('index.html'), jeu = lire('jeu.js'), monde = ['monde', 'cathedrale', 'dedans', 'ile', 'tas'].map(function (f) { return lire(f + '.js'); }).join('\n'), sec = lire('secrets.js'), commun = lire('../joueurs/secrets3d.js'), N = {}; S.LISTE.forEach(function (s) { N[s.id] = s.niveaux; });
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^data:/.test(u)) ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(jeu + monde).replace(/from '(\.[^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])), 'module absent : ' + u); });
((jeu + commun).match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok((html + jeu + commun).indexOf('id="' + id + '"') > 0 || new RegExp("reglette\\('" + id + "'").test(jeu), 'élément absent : ' + id); });
ok((jeu + monde).match(/promenade3d\.js\?v=\d+/g).every(function (v) { return html.indexOf(v) > 0; }) && html.indexOf(/secrets3d\.js\?v=\d+/.exec(jeu)[0]) > 0, 'mêmes versions du moteur');
S.PHOTOS.forEach(function (p) { ok(fs.existsSync(path.join(D, 'images', p[0] + '.webp')) && /CC|domaine public/.test(p[2]), 'photo et licence : ' + p[0]); });
// l’étoile et la route : le zéro est le dernier panneau, pas l’entrée de la ville
ok(S.ROUTE.length === 4 && S.ROUTE[3][0] === '0' && S.ROUTE.every(function (r, i) { return !i || +r[0] < +S.ROUTE[i - 1][0]; }), 'la route descend jusqu’à zéro'); ok(N.zero[1].bon === 775 - 465 && 775 - 465 === 310, 'Lyon et Marseille');
// les rois et les arcs
ok(P.ROIS === 28 && S.ROIS === 28 && 4 * S.PAQUET === 28 && N.rois[0].bon === 28 && N.rois[1].bon === 28 - 21, '28 rois'); ok([0, 1, 2].map(S.TIENT).join() === 'false,false,true' && N.arcs[1].bon === 7 + 7 + 14, 'les arcs');
// la rose : une seule réponse, le miroir ; le modèle seul n’est pas fini
var fini = S.MODELE.map(function (c, i) { return i < 4 ? c : S.MODELE[S.miroir(i)]; }), bons = 0; for (var i = 0; i < 81; i++) { if (S.finie(S.MODELE.slice(0, 4).concat([i % 3, Math.floor(i / 3) % 3, Math.floor(i / 9) % 3, Math.floor(i / 27)]))) bons++; } ok(S.finie(fini) && !S.finie(S.MODELE) && bons === 1, 'une seule rose juste'); ok(N.rose[1].bon === 16 * 2 && N.rose[2].bon === 360 / 12, 'rayons et degrés');
// le temps
ok(S.AGES[S.CIEL][0] === 'ouvert' && S.AGES.length === 5, 'le ciel ouvert, le lendemain'); ok(N.feu[1].bon === (2024 - 2019) * 12 + 12 - 4, '68 mois'); ok(N.gargouille[2].bon === 1850 - 1163, '687 ans');
// les triangles : n − 3 barres, comptées en coupant vraiment la forme ; l’arbre ; les cloches
[4, 5, 6].forEach(function (c) { var d = 0; for (var k = 2; k < c - 1; k++) d++; ok(S.barres(c) === d, c + ' côtés'); }); ok(N.foret[1].bon === S.barres(6) && N.foret[0].formes[N.foret[0].bon] === 3 && N.foret[2].bon === 300 / 2, 'la forêt');
ok(S.NOTES[0][0] > S.NOTES[1][0] && S.NOTES[1][0] > S.NOTES[2][0] && N.cloches[0].bon === 2 && Math.abs(S.NOTES[2][0] - 185) < 1 && N.cloches[1].bon === 13000 / 25 && N.cloches[2].bon === 3 * S.SON, 'les cloches');
// on peut aller partout, en bas depuis le départ, en haut depuis l’escalier
ok(P.HAUT === 46 && P.MARCHES === 424, 'le balcon et ses marches');
var gz = require('zlib').gunzipSync(fs.readFileSync(path.join(D, 'modeles/ile.bin.gz'))); ok(gz.length > 1000 && fs.statSync(path.join(D, 'modeles/ile.bin.gz')).size < 4e5, 'l’île pèse peu');
var lg = gz.readUInt32LE(0), T = JSON.parse(gz.slice(4, 4 + lg).toString()), m = T.tableaux.marche, CB = P.carteBasse(T.pas, gz.slice(4 + lg + m[1], 4 + lg + m[1] + m[2])), CH = P.carteHaute(), lieux = Object.keys(S.LIEUX).map(function (k) { return [k].concat(S.LIEUX[k]); }), haut = lieux.filter(function (c) { return c[3]; }).concat(S.TROUVAILLES.filter(function (t) { return t[6]; }));
haut.forEach(function (c) { var p = CH.proche(c[1], c[2]), r = CH.route(-62.5, 0, c[1], c[2]); ok(p && Math.hypot(p[0] - c[1], p[1] - c[2]) < 2.6 && r && r.length, 'en haut, on va à ' + c[0]); });
lieux.filter(function (c) { return !c[3]; }).concat(S.TROUVAILLES.filter(function (t) { return !t[6]; }), [['la porte de la tour'].concat(P.PORTE_TOUR)]).forEach(function (c) { var p = CB.proche(c[1], c[2]), r = CB.route(-150, 0, c[1], c[2]); ok(p && Math.hypot(p[0] - c[1], p[1] - c[2]) < (c[5] || 2.6) && r && r.length, 'en bas, on va à ' + c[0]); });
ok(S.TROUVAILLES.length === 10 && Object.keys(S.LIEUX).sort().join() === Object.keys(N).sort().join() && S.LISTE.length === 8, 'huit secrets, dix surprises'); ok(S.TROUVAILLES.filter(function (t) { return t[6]; }).length === 3 && /Sept sont en bas, trois en haut/.test(jeu), 'sept en bas, trois en haut');
S.TROUVAILLES.forEach(function (a) { Object.keys(S.LIEUX).forEach(function (k) { if (!a[6] === !S.LIEUX[k][2]) ok(Math.hypot(a[1] - S.LIEUX[k][0], a[2] - S.LIEUX[k][1]) > 2.5, a[0] + ' trop près de ' + k); }); });
// les textes
S.LISTE.forEach(function (s) { ok(fs.existsSync(path.join(D, s.lien[0], 'index.html')), 'lien ' + s.id); ok(s.niveaux.length === 3, s.id); s.niveaux.forEach(function (x, i) { ok(x.q && (x.aide || x.aides) && x.histoire && x.formule && x.sert && x.vrai, s.id + (i + 1) + ' : textes'); if (x.choix && typeof x.choix[0] === 'number') ok(x.choix.indexOf(x.bon) >= 0, s.id + (i + 1) + ' : la réponse est proposée'); else if (x.choix) ok(x.choix[x.bon] && x.aides.length === x.choix.length && x.aides.every(function (a, k) { return k === x.bon ? !a : a; }), s.id + (i + 1) + ' : une aide par réponse'); }); });
ok(!/\b[3-9]\s*ans\b(?! ×|, donc)/.test(sec + jeu), 'pas d’âge d’enfant'); ok(!/'/.test(JSON.stringify([S.LISTE, S.TROUVAILLES, S.AGES])), 'apostrophes courbes'); ok(/dit-on/.test(N.rois[2].histoire) && /inventée/.test(sec) && /légende/.test(sec) && /un nombre pour compter/.test(N.foret[2].histoire) && /OpenStreetMap contributors/.test(jeu) && /imaginé/.test(jeu), 'l’imaginé, la légende et les sources sont dits');
// la première marche (école maternelle) : deux images qui existent, une bonne, des phrases courtes ; sans elle, l'étape 1 se fait déjà sans lire
var petits = lire('../joueurs/petits-dessins.js'), sans = S.LISTE.filter(function (s) { return !s.petit; }).map(function (s) { return s.id; }).join(); ok(sans === '', 'sans première marche : ' + sans);
S.LISTE.forEach(function (s) { var q = s.petit; if (!q) return; ok(q.choix.length === 2 && q.choix[q.bon] && q.choix.every(function (c) { return new RegExp('(^|[\\s,{])' + c[0] + ': ').test(petits) && c[1]; }) && q.choix[0][0] !== q.choix[1][0], s.id + ' : deux images'); [q.q, q.aide, q.histoire, q.vrai].forEach(function (t) { ok(t && t.length < 105 && t.split(/[.!?] /).every(function (p) { return p.split(' ').length < 16; }) && !/\d|'/.test(t), s.id + ' : court, sans nombre : ' + t); }); });
ok([0, 1].every(function (b) { return S.LISTE.filter(function (s) { return s.petit && s.petit.bon === b; }).length >= 3; }), 'la bonne image change de côté');
console.log(n + ' contrôles, ' + ko + ' souci' + (ko > 1 ? 's' : '')); process.exit(ko ? 1 : 0);
