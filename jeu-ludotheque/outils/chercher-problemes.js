#!/usr/bin/env node
// node jeu-ludotheque/outils/chercher-problemes.js jeu [secondes] : joue des parties, et garde les positions où Soleil gagne en 1, 2 ou 3 coups
// par un seul premier coup. Écrit des candidats, à choisir puis à recopier dans problemes.js.
'use strict';
var R = require('../regles.js'), IA = require('../ia.js'), P = require('../problemes.js'), id = process.argv[2], fin = Date.now() + 1000 * (+process.argv[3] || 60), J = R[id], g = 0, vus = {}, l = { 1: [], 2: [], 3: [] };
function graine(a) { return function () { a |= 0; a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
function menace(s) { var t = Object.assign({}, s, { tour: 1 }); return J.coups(t).some(function (c) { var f = J.fin(J.jouer(t, c)); return f && f.gagnant === 1; }); }
function photo(s) { return id === 'awale' ? s.t.concat(s.gr) : (id === 'dames' ? s.b : id === 'moulin' ? s.p : s.g).map(function (x) { return x < 0 ? '.' : x; }).join(''); }
while (Date.now() < fin) {
  var rng = graine(++g), s = J.nouveau({ age: '9', premier: g % 2, rng: rng }), n = 0;
  while (!J.fin(s) && n++ < 250) {
    if (s.tour === 0 && (id !== 'moulin' || !s.main[0] && !s.main[1])) {
      var cs = J.coups(s), q = Object.assign({}, s, { calme: 0, _c: undefined }), t = Date.now(), k, max = id === 'moulin' ? (s.reste[1] > 4 ? 0 : s.reste[1] === 3 && s.reste[0] < 5 ? 2 : 2) : 3;
      if (cs.length >= 4 && !(id === 'quatre' && menace(s)) && !vus[photo(s)]) for (k = 1; k <= max; k++) {
        if (!P.gagne(id, q, k)) continue;
        var b = P.bons(id, q, k); vus[photo(s)] = 1;
        if (b.length === 1) l[k].push({ p: photo(s), ms: Date.now() - t, o: cs.length, partie: g, pris: (J.jouer(q, b[0]).der.pris || []).length || (b[0].x >= 0 ? 1 : 0) });
        break;
      }
    }
    s = J.jouer(s, IA.choisir(id, s, rng() < 0.6 ? 3 : 2, rng, 8), rng);
  }
}
[1, 2, 3].forEach(function (k) { console.log(id + ' en ' + k + ' : ' + l[k].length); l[k].slice(0, 400).filter(function (x, i, t) { return !i || t[i - 1].partie !== x.partie; }).slice(0, 24).forEach(function (x) { console.log('  ' + JSON.stringify(x)); }); });
