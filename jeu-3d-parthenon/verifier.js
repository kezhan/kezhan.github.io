#!/usr/bin/env node
// node jeu-3d-parthenon/verifier.js : les fichiers, puis chaque réponse recalculée depuis les mesures, et chaque lieu atteint à pied. Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), P = require('./mesures.js'), S = require('./secrets.js'), D = __dirname, n = 0, ko = 0, lire = function (f) { return fs.readFileSync(path.join(D, f), 'utf8'); };
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
var html = lire('index.html'), jeu = lire('jeu.js'), monde = lire('monde.js') + lire('temple.js') + lire('autour.js'), sec = lire('secrets.js'), commun = lire('../joueurs/secrets3d.js'), N = {}; S.LISTE.forEach(function (s) { N[s.id] = s.niveaux; });
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^data:/.test(u)) ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(jeu + monde).replace(/from '([^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])), 'module absent : ' + u); });
((jeu + commun).match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok((html + jeu + commun).indexOf('id="' + id + '"') > 0 || new RegExp("reglette\\('" + id + "'").test(jeu), 'élément absent : ' + id); });
ok((jeu + monde).match(/promenade3d\.js\?v=\d+/g).every(function (v) { return html.indexOf(v) > 0; }) && html.indexOf(/secrets3d\.js\?v=\d+/.exec(jeu)[0]) > 0, 'mêmes versions du moteur');
S.PHOTOS.forEach(function (p) { ok(fs.existsSync(path.join(D, 'images', p[0] + '.webp')) && /CC|domaine public/.test(p[2]), 'photo et licence : ' + p[0]); });
// les colonnes
var front = P.COLONNES.filter(function (c) { return c[0] === P.X[0]; }); ok(P.COLONNES.length === 46 && N.compte[1].bon === 46 && 8 + 8 + 15 + 15 === 46, '46 colonnes'); ok(front.length === N.compte[0].bon && P.X.length === 17 && P.Z.length === 8, '8 et 17'); ok(17 === 2 * 8 + 1 && N.compte[2].bon === 2 * 6 + 1, 'la règle du double plus un');
ok(P.X[16] + P.BAS / 2 < P.A && P.Z[7] + P.BAS / 2 < P.B && P.X[16] + P.BAS / 2 > P.A - .15, 'les colonnes au bord du sol'); P.COLONNES.forEach(function (c, i) { ok(P.COLONNES.findIndex(function (d) { return d[0] === c[0] && d[1] === c[1]; }) === i, 'pas deux colonnes au même endroit'); });
// la bosse et la bille
ok(Math.abs(P.bosse(0, 0) - P.bosse(P.A, 0) - .103) < 1e-9 && P.bosse(0, 0) > P.bosse(20, 0) && P.bosse(0, 0) > P.bosse(0, 9), 'le sol est bombé, 10 cm sur le long côté'); ok(S.roule(-4.5) === -1 && S.roule(4.5) === 1 && S.roule(0) === 0 && N.bille[0].choix[N.bille[0].bon] === 'Une bosse', 'la bille va vers le bas'); ok(N.bille[1].bon === Math.round(P.PENCHE * 100 * 10) && P.HAUT / P.PENCHE > 100 && P.HAUT / P.PENCHE < 160, 'penche de 7 cm pour 10 m'); ok(P.B * P.HAUT / P.PENCHE > 1000, 'elles se touchent à plus d’un kilomètre');
// 4 et 9, et le nombre d’or
ok(Math.abs(P.LONG / P.LARGE - 9 / 4) < .01 && N.rapport[0].bon === 9, 'le sol : 4 sur 9'); ok(Math.abs(P.LARGE / (P.TOIT - P.SOCLE) - 9 / 4) < .01 && N.rapport[1].bon === 9, 'la façade : 4 sur 9'); ok(Math.abs(P.ENTRE / P.BAS - 9 / 4) < .01, 'la colonne : 4 sur 9');
var ec = S.CADRES.map(function (c, i) { return Math.abs(S.rapport(i) - S.OR); }); ok(ec.indexOf(Math.min.apply(null, ec)) === N.rapport[2].bon && S.rapport(3).toFixed(2) === '1.58' && Math.min.apply(null, ec) > .03, 'aucun cadre ne donne 1,62'); ok(S.CADRES.every(function (c) { return Math.abs((c[2] ? P.SOCLE : 0) + c[1] - (c[3] ? 19.58 : P.TOIT)) < .02; }), 'les cadres suivent les vraies hauteurs');
// la grue, la frise, les dalles, la statue
ok([1, 2, 3, 4, 5, 6].map(S.monte).join() === 'false,false,false,true,true,true' && S.FORCE === 3 * 50, 'quatre cordes'); ok(N.grue[1].bon === 4 * 8 && N.grue[2].bon === 16 / 2, 'grue 2 et 3'); ok(N.frise[1].bon === 160 / .5 && N.frise[2].bon === 160 - 50 - 80, 'la frise'); ok(N.couleur[2].bon === 2 * 14 + 2 * 32, 'les dalles'); ok(Math.abs(N.athena[0].bon * S.ENFANT - S.STATUE) < 1e-9 && N.athena[1].bon === 40 * 26 && N.athena[2].bon === 14 * 12, 'la statue');
ok(P.NAOS + S.STATUE < 14.4 && P.NAOS + 11 * S.ENFANT > 14.4, 'dix enfants tiennent sous le plafond, onze non');
// le temps
ok(S.AGES[S.SANS_TOIT][0] === 'explose' && /1687/.test(S.AGES[S.SANS_TOIT][1]) && S.AGES.length === 5, 'le toit part en 1687'); ok(N.vies[1].bon === 432 + 1687 - 1, '2118 ans : pas d’année zéro');
// on peut aller partout, aujourd’hui et quand le temple est entier
var gz = require('zlib').gunzipSync(fs.readFileSync(path.join(D, 'modeles/autour.bin.gz'))), t = JSON.parse(gz.slice(4, 4 + gz.readUInt32LE(0)).toString()); ok(fs.statSync(path.join(D, 'modeles/autour.bin.gz')).size < 4e5, 'la ville pèse peu');
[false, true].forEach(function (e) { var C = P.carte(P.obstacles(e), t.roc, []); Object.keys(S.LIEUX).map(function (k) { return [k].concat(S.LIEUX[k]); }).concat(S.TROUVAILLES).forEach(function (c) { var p = C.proche(c[1], c[2]), r = C.route(-66, -27, c[1], c[2]); if (e && c[0] === 'tresor') { ok(p && r, 'la salle au trésor a sa propre porte'); return; } ok(p && Math.hypot(p[0] - c[1], p[1] - c[2]) < 2.4 && r && r.length > 1, 'on va à ' + c[0] + (e ? ' (entier)' : '')); }); var r = C.route(-15, 0, 10, 6); ok(e ? r && r.some(function (q) { return Math.abs(q[0]) > 24; }) : r, 'pas de porte entre les deux salles quand il est entier'); });
ok(S.TROUVAILLES.length === 10 && Object.keys(S.LIEUX).sort().join() === Object.keys(N).sort().join() && S.LISTE.length === 8, 'huit secrets, dix surprises');
S.TROUVAILLES.forEach(function (a) { Object.keys(S.LIEUX).forEach(function (k) { ok(Math.hypot(a[1] - S.LIEUX[k][0], a[2] - S.LIEUX[k][1]) > 2.5, a[0] + ' trop près de ' + k); }); });
// les textes
S.LISTE.forEach(function (s) { ok(fs.existsSync(path.join(D, s.lien[0], 'index.html')), 'lien ' + s.id); ok(s.niveaux.length === 3, s.id); s.niveaux.forEach(function (x, i) { ok(x.q && x.aide && x.histoire && x.formule && x.sert && x.vrai, s.id + (i + 1) + ' : textes'); if (x.choix && typeof x.choix[0] === 'number') ok(x.choix.indexOf(x.bon) >= 0, s.id + (i + 1) + ' : la réponse est proposée'); else if (x.choix) ok(x.choix[x.bon] && x.aides.length === x.choix.length, s.id + (i + 1) + ' : une aide par réponse'); }); });
ok(!/\b\d+\s*ans\b/.test((sec + jeu).replace(/2118 ans|432 ans|1687 ans|2 400 ans|cent ans/g, '')), 'pas d’âge'); ok(!/'/.test(JSON.stringify([S.LISTE, S.TROUVAILLES, S.AGES])), 'apostrophes courbes'); ok(/légende/.test(N.rapport[2].histoire) && /imagin/.test(N.grue[0].histoire) && /imagin/.test(N.couleur[0].histoire) && /OpenStreetMap contributors/.test(jeu) && /imaginé/.test(jeu), 'l’imaginé, la légende et les sources sont dits');
// la première marche (école maternelle) : deux images qui existent, une bonne, des phrases courtes ; sans elle, l'étape 1 se fait déjà sans lire
require('../outils-jeux/marches.js')(S.LISTE, ok, 'compte,frise');
console.log(n + ' contrôles, ' + ko + ' souci' + (ko > 1 ? 's' : '')); process.exit(ko ? 1 : 0);
