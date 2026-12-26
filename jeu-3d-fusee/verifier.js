#!/usr/bin/env node
// node jeu-3d-fusee/verifier.js : la série difficile sans navigateur. Les réponses des questions et les bons réglages des curseurs sont recalculés
// ici par d'autres formules que celles du jeu, et les vols point par point sont comparés aux lois de Kepler. Code 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('  ✗ ' + t); } }
import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'orbites.js')).toString('base64')).then(function (O) {
  var Q = O.QUESTIONS, k, mu = 6.6743e-11 * 5.9722e24 / 1e9, R = 6371;      // µ recalculé avec G et la masse de la Terre
  function bon(q) { return Q[q].c.filter(function (c) { return c.ok; })[0].t; }
  function nb(t) { return parseFloat(t.replace(',', '.')); }
  function bons(f, a, b, pas) { var l = [], i; for (i = 0; a + i * pas <= b + 1e-9; i++) if (f(+(a + i * pas).toFixed(3)) === 0) l.push(+(a + i * pas).toFixed(3)); return l; }
  for (k in Q) { ok(Q[k].c.filter(function (c) { return c.ok; }).length === 1 && Q[k].c.every(function (c) { return c.ok || c.aide; }) && Q[k].r, k + ' : une bonne réponse, une aide à chaque erreur'); ok(new Set(Q[k].c.map(function (c) { return c.t; })).size === Q[k].c.length, k + ' : réponses en double'); }
  ok(Math.abs(O.MU - mu) / mu < .001, 'µ');
  ok(nb(bon('vitesse')) === 3 * 10 && Math.abs(3 * O.G_MONDES.terre - 30) < 1, 'bille après 3 s'); ok(nb(bon('jupiter')) === 20 * 2.5 && Math.abs(O.G_MONDES.jupiter / O.G_MONDES.terre - 2.5) < .05, 'Jupiter');
  ok(nb(bon('carre')) === 9, 'inverse du carré'); ok(Math.pow(4, 1.5) === 8 && nb(bon('huit')) === 48 / (2 * 8), 'troisième loi de Kepler');
  ok(Math.abs(O.G_MONDES.terre / O.G_MONDES.lune - 6) < .1 && O.G_MONDES.terre / O.G_MONDES.mars > 2.5 && O.G_MONDES.terre / O.G_MONDES.mars < 2.9, 'Lune six fois moins, Mars presque trois fois moins');
  ok(Math.round(O.chute(20, 9.81)) === 2 && Math.round(O.chute(20, 1.62)) === 5 && O.chute(20, 3.71) > 3 && O.chute(20, 3.71) < 3.5, 'chutes de 20 m : 2 s, un peu plus de 3 s, 5 s');
  // les vitesses : l'orbite ronde, le relais, la libération
  ok(Math.abs(O.ronde(400) - Math.sqrt(mu / (R + 400))) < .01 && Math.abs(O.ronde(400) * 3600 - 28000) < 500, 'orbite ronde'); ok(Math.abs(O.fuite(400) - 10.85) < .01, 'libération');
  var r = bons(O.jugeRonde, 6, 12, .1), l = bons(O.jugeRelais, 6, 12, .1), f = bons(O.jugeFuite, 6, 12, .1), x = bons(O.jugeFixe, 2000, 60000, 1000), m = bons(function (d) { return O.jugeRelais(O.ronde(400) + d); }, 0, 3, .1), a = bons(O.jugeArrondi, 0, 3, .1), d = bons(O.jugeRattrape, 0, 300, 10), u = bons(O.jugeLune, 0, 90, 1);
  [[r, 'ronde'], [l, 'relais'], [f, 'fuite'], [x, 'fixe'], [m, 'monter'], [a, 'arrondir'], [d, 'dosage'], [u, 'viser']].forEach(function (p) { ok(p[0].length >= 2 && p[0].length <= 12 && p[0].every(function (v, i) { return !i || v - p[0][i - 1] < (p[1] === 'fixe' ? 1001 : p[1] === 'dosage' ? 10.1 : 1.01); }), p[1] + ' : réglages acceptés ' + p[0]); });
  ok(r.indexOf(7.7) >= 0 && f[0] === 10.9 && x.indexOf(36000) >= 0 && u.indexOf(39) >= 0 && Math.abs(3 * 360 / 27.32 - 39.5) < .1, 'les valeurs dites dans les explications sont acceptées');
  // Newton pas à pas contre Kepler
  [[400, 7.67], [400, 9.1], [2000, 6.76], [10000, 4.93]].forEach(function (c) { var o = O.orbiteDe(c[0], c[1]), v = O.vol(c[0], c[1], o.tour), p = v.pts[v.pts.length - 1], loin = Math.max.apply(null, v.pts.map(function (p) { return Math.hypot(p[0], p[1]) - R; })); ok(!v.sol && Math.hypot(p[0], p[1] - R - c[0]) < 80, 'le tour se referme : ' + c); ok(Math.abs(loin - o.haut) < 30, 'altitude la plus haute : ' + c + ' ' + loin + ' ' + o.haut); });
  ok(O.vol(400, 6.5, 5000).sol && O.orbiteDe(400, 10.9).haut === Infinity, 'trop lent, on retombe ; à 10,9 on part');
  ok(Math.abs(O.vHaut() - 3.8) < .05 && Math.abs(O.ronde(O.RELAIS) - nb(bon('paradoxe'))) < .05, 'vitesses en haut'); ok(Math.abs(O.periode(R + 400) / 3600 - 1.5) < .1 && Math.abs(O.periode(R + 8000) / 3600 - 4.8) < .1 && Math.abs(O.periode(R + 20200) / 3600 - 12) < .1, 'tours : 1 h 30, presque 5 h, 12 h');
  ok(Math.abs(O.periode(42164) - 86164) < 20, 'satellite fixe'); ok(O.retard(-140) > 20 && Math.abs(O.retard(0) - 20) < 1e-6 && Math.abs(O.retard(140)) < 3, 'accélérer éloigne, freiner rapproche');
  var L = O.versLune(), z = L.pts[L.pts.length - 1]; ok(Math.abs(L.jours - 3) < .001 && Math.abs(Math.hypot(z[0], z[1]) - 384400) < 50 && L.v < O.fuite(400) && L.v > 10.7, 'le voyage de trois jours'); ok(Math.abs(Math.hypot(L.pts[0][0], L.pts[0][1]) - R - 400) < 1, 'départ à 400 km');
  console.log(n + ' contrôles. ' + (ko ? ko + ' ÉCHEC(S)' : 'Tout est juste.')); process.exit(ko ? 1 : 0);
}).catch(function (e) { console.error(e); process.exit(1); });
