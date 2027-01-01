#!/usr/bin/env node
// node jeu-3d-tour/verifier.js : les fichiers, puis chaque réponse recalculée depuis les mesures (le soleil, les charpentes, les noms). Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), S = require('./secrets.js'), n = 0, ko = 0, D = __dirname, lire = function (f) { return fs.readFileSync(path.join(D, f), 'utf8'); };
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
var html = lire('index.html'), jeu = lire('jeu.js') + lire('gestes-haut.js') + lire('derniers.js') + lire('paris.js') + lire('../joueurs/secrets3d.js'), monde = lire('monde.js') + lire('etages.js'), sec = lire('secrets.js'), R = Math.PI / 180;
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^(data|https):/.test(u)) ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(jeu + monde).replace(/from '([^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])) || fs.existsSync(path.join(D, '../joueurs', u.split('?')[0])), 'module absent : ' + u); });
(jeu.match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok(html.indexOf('id="' + id + '"') > 0 || jeu.indexOf('id="' + id + '"') > 0 || jeu.indexOf("glissiere('" + id + "'") > 0, 'élément absent : ' + id); });
ok(html.indexOf("jeu.js?v=") > 0 && /monde\.js\?v=(\d+)/.exec(html)[1] === /monde\.js\?v=(\d+)/.exec(jeu)[1], 'même version de monde.js dans la page et dans le jeu');

// le soleil : midi en juin à Paris, 64 à 65 degrés ; l'ombre s'allonge ; elle part du nord et tourne vers l'est
var midi = S.soleil(0); ok(Math.abs(midi.el / R - (90 - 48.86 + 23.44)) < .01, 'hauteur du soleil à midi'); ok(Math.abs(midi.x - Math.SQRT1_2) < 1e-6 && Math.abs(midi.z + Math.SQRT1_2) < 1e-6, 'à midi, l’ombre va au nord');
for (var h = 0, avant = 0; h <= 5; h += .1) { var s = S.soleil(h); ok(s.ombre > avant && Math.abs(Math.hypot(s.x, s.z) - 1) < 1e-9, 'l’ombre s’allonge à ' + h.toFixed(1)); avant = s.ombre; }
[.5, .8, 1].forEach(function (o) { ok(Math.abs(S.soleil(S.heure(o)).ombre - o) < 1e-6, 'l’heure où l’ombre vaut ' + o); });
var L = S.LISTE, O = L[0].niveaux, T = L[1].niveaux, N = L[2].niveaux;
ok(O[0].bon === S.HAUT, 'ombre 1'); ok(O[1].bon === S.HAUT * .5, 'ombre 2'); ok(Math.abs(O[2].bon - 9.6 / 1.2 * 1.5) < 1e-9, 'ombre 3'); var cones = JSON.parse(/\[\[1\.3.*?\]\]/.exec(monde)[0]), bout = Math.max.apply(null, cones.map(function (c) { return Math.max(.8 * c[1], .8 * c[0] + c[2]); })); ok(cones[2][1] === O[2].bon && Math.abs(bout - 9.6) < 1e-9, 'le bout de l’ombre du sapin est à 9,60 m : ' + bout);

// les charpentes : sans barre elles plient, avec le compte exact elles tiennent, avec une de moins jamais
function choix(l, k) { if (!k) return [[]]; if (l.length < k) return []; return choix(l.slice(1), k - 1).map(function (c) { return [l[0]].concat(c); }).concat(choix(l.slice(1), k)); }
S.CHARPENTES.forEach(function (F, i) {
  var libres = []; F.n.forEach(function (_, a) { F.n.forEach(function (_, b) { if (a < b && !F.b.some(function (m) { return m.indexOf(a) >= 0 && m.indexOf(b) >= 0; })) libres.push([a, b]); }); });
  ok(!S.tient(F.n, F.b), 'charpente ' + i + ' : elle plie au départ'); ok(!choix(libres, F.faut - 1).some(function (c) { return S.tient(F.n, F.b.concat(c)); }), 'charpente ' + i + ' : ' + F.faut + ' barres au moins'); var bons = choix(libres, F.faut).filter(function (c) { return S.tient(F.n, F.b.concat(c)); }).length; ok(bons > 0, 'charpente ' + i + ' : une solution'); ok(F.sol.length === 2, 'charpente ' + i + ' : deux appuis'); console.log('charpente ' + (i + 1) + ' : ' + bons + ' façons de la faire tenir'); });
ok(T[2].puis.bon === 10 - 3 && S.CHARPENTES[2].faut === 6 - 3 && S.CHARPENTES[0].faut === 4 - 3, 'la règle des côtés moins trois');

// les noms : quatre côtés de 18, tous différents, en capitales sans accent
var tous = []; Object.keys(S.NOMS).forEach(function (c) { ok(S.NOMS[c].length === 18, '18 noms : ' + c); tous = tous.concat(S.NOMS[c]); }); ok(tous.length === N[1].bon && tous.filter(function (x, i) { return tous.indexOf(x) === i; }).length === 72, '72 noms différents'); ok(tous.every(function (x) { return /^[A-Z -]+$/.test(x); }), 'des capitales sans accent'); ok(S.QUI.length === 18 && N[0].bon === 18, 'un métier par nom'); ok(S.NOMS.champ[17] === 'MONGE', 'le dernier nom'); ok(N[2].bon === 600 / 100, 'la lettre vue de loin');
var p = /noms: V\(0, 0, (\d+)\)/.exec(monde), dist = Math.hypot(54.9 - 1.6, +p[1] - 35.5); ok(dist > 95 && dist < 110, 'la frise est à environ 100 m : ' + dist.toFixed(0)); ok(jeu.indexOf('large(m)') > 0, 'le plan suit le vrai profil');

// les étages
var X = {}; L.forEach(function (s) { X[s.id] = s.niveaux; }); ok(L.length === 15 && L.map(function (s) { return s.groupe; }).filter(function (g, i, t) { return g !== t[i - 1]; }).length === 5, 'quinze secrets, cinq endroits');
ok(Math.round(S.MARCHE * 100) === 18 && Math.round(S.MARCHE * 1000) === 176 && X.escalier[0].bon === 18, 'une marche : ' + S.MARCHE.toFixed(3)); ok(X.escalier[1].bon === 15 * 18, 'escalier 2'); ok(2 * 18 + X.escalier[2].bon === 63, 'escalier 3');
ok(X.rivets[1].bon === 7 * 20 && Math.abs(S.RIVETS / S.PIECES - 140) < 3, 'rivets 2'); ok(X.rivets[2].bon === 18 * 140 && Math.abs(2520 - S.RIVETS / 1000) < 25, 'rivets 3');
var chute = function (o, H) { while (o.h < H) S.pasChute(o, .001); return o; }, b = S.BOULES.map(function (k) { return chute(S.boule(k), S.ETAGES[1]); }); ok(Math.abs(b[0].t - b[1].t) < .06 && Math.round(b[0].t) === 5 && b[1].t < b[0].t, 'les deux boules : ' + b.map(function (o) { return o.t.toFixed(2); })); ok(X.chute[2].bon === 40 && 40 * 3.6 === 144, 'chute 3');
ok([1, 2, 3, 4, 4.5].every(function (a) { return S.limite(S.caisse(a)) > S.CAISSE.douce + .02; }) && [5, 6, 8].every(function (a) { return chute(S.caisse(a), 100).v <= S.CAISSE.douce + .02; }), 'la caisse se pose bien avec 5 m² de toile, pas avec 4,5');
ok(Math.round(S.horizon(69)) === 30 && Math.abs(S.horizon(276) - 60) < 1 && 4 * 69 === 276 && X.horizon[1].bon === 60 && X.horizon[2].bon === 4 * 276 && Math.abs(S.horizon(1104) - 120) < 2, 'l’horizon'); ok(S.bateau(4) === 0 && S.bateau(30) === 1 && S.bateau(S.TERRE.max) === 2, 'le bateau caché, à moitié, visible');
ok(Math.abs(S.grandit(40) - .144) < 1e-9 && X.grandir[0].bon === 14 && X.grandir[1].bon === 36 && Math.abs(100 * 10 * S.DILATE - .012) < 1e-9 && X.grandir[2].bon === 144, 'le fer grandit');
ok(monde.match(/etages\.js\?v=\d+/)[0] === html.match(/etages\.js\?v=\d+/)[0] && (jeu.match(/etages\.js\?v=\d+/g) || []).every(function (v) { return html.indexOf(v) > 0; }), 'même version de etages.js');

// les quatre derniers : les cubes, la peinture, les nombres premiers, le vent et le coin droit
ok(2 * 2 * 2 === 8 && X.maquette[1].bon === 27 && Math.round(7300e6 / 1e9) === X.maquette[2].bon, 'la maquette'); ok(X.peinture[1].bon === 70 / 7 * 60 && X.peinture[2].bon === 60e6 / 250000 && Math.round(250000 / S.TERRAIN) === 35, 'la peinture');
ok(X.germain[1].choix.filter(S.germain).join() === '11' && X.germain[1].choix.every(S.premier) && S.germain(11) && S.germain(23) && ![24, 25, 26, 27, 28].some(S.germain) && S.germain(X.germain[2].bon), 'Sophie Germain'); (function () { var l = []; for (var i = 1; i <= 30; i++) if (S.germain(i)) l.push(i); ok(l.length === 6, 'six jusqu’à 30 : ' + l); })();
ok(S.MODES.every(function (m, i) { return !i || S.ton(m) - S.ton(S.MODES[i - 1]) > 3; }) && S.MODES.every(function (m) { return S.ton(m) >= 4 && S.ton(m) <= 40 && Math.abs(S.onde(m, .5, .5)) < 1e-9; }), 'quatre sons bien séparés, le centre immobile');
ok(X.pied[1].bon === 4 * Math.round(S.PIED) && Math.hypot(30, 40) === X.pied[2].bon && !S.debout(10) && !S.debout(30) && S.debout(48), 'le pied'); ok((html.match(/derniers\.js\?v=\d+/) || [])[0] === jeu.match(/derniers\.js\?v=\d+/)[0] && monde.indexOf(jeu.match(/derniers\.js\?v=\d+/)[0]) > 0, 'même version de derniers.js');

// la ville : l'immeuble de 1859, la règle devant la tour, le plan
ok(Math.abs(S.hauteur(S.NIVEAUX) - S.MUR) < 1e-9 && S.hauteur(S.NIVEAUX + 1) > S.MUR && X.toits[1].bon === S.HAUT / S.IMMEUBLE && X.toits[2].bon === S.MUR + 4, 'les toits');
var vis = /VISEE = \{ x: 0, y: 23\.6 \+ ([\d.]+), z: -(\d+) \}/.exec(jeu); ok(+vis[2] === 660 && X.regle[1].bon === S.HAUT && Math.abs(.3 / .6 - S.HAUT / vis[2]) < 1e-9 && X.regle[2].bon === 180 * 10 / 60 && X.regle[0].bon === 30 / 2, 'la règle de 30 cm à 60 cm de l’œil couvre 330 m à 660 m');
ok((23.6 + +vis[1]) * 589 / 660 > 23.6 + .94, 'le muret ne cache pas les pieds de la tour'); ok(X.plan[1].bon === 1.5 * S.ECHELLE && Math.abs(X.plan[1].bon - 155) < 10 && X.plan[2].bon === 10 * S.ECHELLE / 4000 * 60, 'le plan');

// La Défense : l'axe sur les coordonnées, les briques, les pieds, les réponses
var F = require('./secrets-defense.js'), Y = {}, def = lire('defense.js'), md = lire('monde-defense.js'), en = lire('entree.js'), vi = lire('ville.js'); F.LISTE.forEach(function (s) { Y[s.id] = s.niveaux; }); ok(F.LISTE.length === 4, 'quatre secrets à La Défense');
F.AXE.forEach(function (p) { ok(Math.abs(F.ecartAxe(p)) < 2, p[0] + ' est à moins de 2 m de la ligne : ' + F.ecartAxe(p).toFixed(1)); }); ok(Math.abs(F.ecartAxe(['pyramide du Louvre', 2.33584, 48.86101])) > 12, 'la pyramide du Louvre n’est pas sur la ligne : ' + F.ecartAxe(['', 2.33584, 48.86101]).toFixed(0));
var tr = [F.distance(0, 1), F.distance(1, 2), F.distance(2, 3)].map(function (d) { return Math.round(d / 100) * 100; }); ok(tr.join() === '4800,2100,1000' && Y.axe[1].bon === tr[0] + tr[1] + tr[2], 'les distances de la ligne : ' + tr); ok(Y.axe[2].bon === Math.floor(F.ARCHE.p / 9) && Math.abs(F.ARCHE.p * Math.tan(F.ARCHE.angle * R) - 12) < 1 && Math.abs(1 / Math.tan(F.ARCHE.angle * R) - 9) < .1, 'l’écart au bout de l’Arche');
ok(F.briques(3, 1) === Y.cube[1].bon && F.briques(5, 3) === Y.cube[2].bon, 'les briques'); ok(F.PASSE.map(function (p) { return p.h < F.VIDE.h && p.l < F.VIDE.l; }).join() === 'true,true,false', 'ce qui passe sous l’Arche'); ok(Y.verre[1].bon === 40 * 4 && Y.verre[2].bon === 30 && Y.trois[1].bon === 3 * 218 && Y.trois[2].bon === 4 && [2, 3, 4].map(F.pieds).join() === 'tombe,tient,boite', 'les autres réponses de La Défense');
ok(+/h: ([\d.]+)/.exec(md)[1] === F.ARCHE.h && +/l: ([\d.]+)/.exec(md)[1] === F.ARCHE.l, 'l’Arche a les mêmes mesures dans le lieu et dans les textes');
[def, md, vi, en].join().replace(/(?:from|import\()\s*'([^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])), 'module absent : ' + u); });
var vus = {}; [html, jeu, monde, def, md, vi, en].join().replace(/([\w-]+\.js)\?v=(\d+)/g, function (_, f, v) { (vus[f] = vus[f] || {})[v] = 1; }); Object.keys(vus).forEach(function (f) { ok(Object.keys(vus[f]).length === 1, 'une seule version de ' + f + ' : ' + Object.keys(vus[f])); });
var poids = 0; ['tour', 'defense'].forEach(function (l) { var p = 0; ['.bin.gz', '-sol.webp', '-pres.webp', '-lum.webp', '-lumpres.webp', '-pas.png'].concat().forEach(function (e) { p += fs.statSync(path.join(D, 'villes', l + e)).size; }); ['loin.bin.gz', 'loin-sol.webp'].forEach(function (e) { p += fs.statSync(path.join(D, 'villes', e)).size; }); ok(p < 3e6, l + ' pèse ' + (p / 1e6).toFixed(2) + ' Mo'); });
ok(/OpenStreetMap contributors/.test(html), 'le crédit du plan'); L = L.concat(F.LISTE); sec += lire('secrets-defense.js');

// les textes : jamais d'âge, la bonne ponctuation, une réponse parmi les choix
L.forEach(function (s) { ok(s.niveaux.length === 3, s.id + ' : trois étapes'); s.niveaux.forEach(function (x, i) { ok(x.q && x.aide && x.histoire, s.id + i + ' : textes'); if (x.choix) ok(x.choix.indexOf(x.bon) >= 0, s.id + i + ' : la réponse est proposée'); }); });
ok(!/\b\d+\s*ans\b(?!\. Il a attendu)/.test(sec.replace('2 600 ans', '').replace(/70 ans/g, '').replace('10 fois 7 ans', '')), 'pas d’âge'); ok(!/'/.test(L.map(function (s) { return JSON.stringify(s); }).join('')), 'apostrophes courbes'); ok(!/\d [;!?]/.test(html), 'espaces de la page');
// les marches douces : la maternelle, puis les deux étapes plus douces
require('../outils-jeux/marches.js')(S.LISTE, ok); require('../outils-jeux/marches.js')(F.LISTE, ok);
console.log(n + ' contrôles, ' + ko + ' souci' + (ko > 1 ? 's' : '')); process.exit(ko ? 1 : 0);
