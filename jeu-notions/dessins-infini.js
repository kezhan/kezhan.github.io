/* Les dessins de l'infini (ticket K45) : un de plus, chacun son double, l'hôtel sans dernière chambre, le collier oublié. Contrôle : verifier-infini.js.
 * parle(e) : ce que la voix dit après chaque geste (planche.js), quand la phrase écrite se dirait mal. */
(function () {
  'use strict';
  var O = window.OutilsDessin, V = O.V, txt = O.txt, rect = O.rect, ligne = O.ligne, mele = O.mele, D = window.DessinsNotions, E = '#1d2342', B = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function f1(x) { return x.toFixed(1); }
  function mille(s) { return String(s).replace(/\B(?=(\d{3})+$)/g, ' '); }
  function rond(x, y, r, c, o) { return '<circle cx="' + f1(x) + '" cy="' + f1(y) + '" r="' + r + '" fill="' + c + '" ' + (o === undefined ? B : o) + '/>'; }
  function trace(d, c, o) { return '<path d="' + d + '" fill="' + c + '" ' + (o === undefined ? B : o) + '/>'; }
  function touche(g, nom, dedans) { return '<g data-g="' + g + '" role="button" tabindex="0" aria-label="' + nom + '">' + dedans + '</g>'; }

  /* ---------- un de plus : deux tours de cubes, et celle de la coccinelle a toujours un cube de plus ---------- */
  // ce que l'on peut dire : [écrit, dit, dit avec un de plus]
  var DITS = [['5', 'cinq', 'six'], ['100', 'cent', 'cent un'], ['1000', 'mille', 'mille un'], ['1000000', 'un million', 'un million un'], ['1000000000', 'un milliard', 'un milliard un'], ['1000000000000', 'mille milliards', 'mille milliards et un'], ['1000000000000000', 'un million de milliards', 'un million de milliards et un'], ['1000000000000000000', 'un milliard de milliards', 'un milliard de milliards et un']];
  function plusUn(s) { return s === '5' ? '6' : s.slice(0, -1) + '1'; }
  D.undeplus = function () {
    function choisir(e, i, aller) { e.i = i; e.c = Math.floor(e.c) + 1; e.t = 0; aller('t', 1, 900); }
    return { e: { i: 0, c: 0, t: 0 }, dits: DITS, plusUn: plusUn, curseurs: [], boutons: [['Encore plus grand !', function (e, aller) { choisir(e, e.c ? Math.min(DITS.length - 1, e.i + 1) : 3, aller); }]], aideTirer: 'Touche un nombre, ou dis-en un plus grand.',
      toucher: function (e, g, aller) { choisir(e, +g[1], aller); },
      vue: function (e) {
        var s = rect(0, 243, 600, 6, '#8fce8a', 'rx="3"'), dit = e.c > 0 || e.t > 0, i, H = 32, C = ['#ffc93c', '#ff9a3d', '#e2543b', '#8f6be0', '#2f86d0', '#4fb865'], n = DITS[e.i][0], m = plusUn(n);
        function tour(x, k) { for (var j = 0, z = ''; j < k; j++) z += rect(x - 25, 246 - (j + 1) * H, 50, H, C[j], 'rx="5" ' + B); return z; }
        function nuage(x) { return '<g fill="#fff" stroke="' + E + '" stroke-width="3"><path d="M' + (x - 44) + ' 194q-14 -20 10 -26q6 -20 30 -12q22 -12 34 8q26 0 18 24q-4 12 -20 8q-14 10 -30 2q-20 10 -42 -4z"/></g>'; }
        function bulle(x, t, c) { var q = Math.min(40, 300 / t.length); return rect(x - 90, 96, 180, 62, '#fff', 'rx="22" stroke="' + c + '" stroke-width="4"') + txt(x, f1(127 + q * 0.35), t, E, f1(q)); }
        // l'enfant et son drapeau, à gauche ; la coccinelle, à droite
        s += tour(215, dit ? 5 : 1) + tour(385, dit ? 5 : 1); if (dit) { i = 246 - 6 * H; s += rect(360, f1(mele(-40, i, Math.min(1, e.t * 1.25))), 50, H, C[5], 'rx="5" ' + B); if (e.i) s += nuage(215) + nuage(385); }
        var yg = 246 - (dit ? 5 : 1) * H, yd = 246 - (dit ? mele(5, 6, Math.min(1, e.t * 1.25)) : 1) * H; s += '<path d="M215 ' + yg + 'v-46" ' + B + '/>' + trace('M215 ' + (yg - 46) + 'h34l-9 11l9 11h-34z', '#2f86d0') + '<g transform="translate(385 ' + f1(yd - 17) + ') scale(.9)">' + '<g stroke="#33253a" stroke-width="2.5"><path d="M-6-17l-6-8M6-17l6-8" fill="none"/><circle cy="-13" r="9" fill="#33253a"/><circle r="18" fill="#e2543b"/><path d="M0-18V18"/><g fill="#33253a" stroke="none"><circle cx="-8" cy="-5" r="3.400"/><circle cx="8" cy="-5" r="3.400"/><circle cx="-7" cy="8" r="3.400"/><circle cx="7" cy="8" r="3.400"/></g></g></g>';
        s += txt(95, 80, 'toi', V.t, 26) + bulle(95, dit ? mille(n) : '?', '#2f86d0') + txt(505, 80, 'coccinelle', V.t, 26) + bulle(505, dit && e.t > 0.7 ? mille(m) : dit ? '…' : '?', '#e2543b');
        for (i = 0; i < 4; i++) s += touche('n' + i, 'Dire ' + DITS[i][1], rect(8 + i * 148, 250, 140, 88, dit && e.i === i ? '#ffe28a' : '#fff', 'rx="18" ' + B) + txt(78 + i * 148, 304, mille(DITS[i][0]), E, i === 3 ? 27 : 32)); return s; },
      dit: function (e) { return !e.c ? 'Dis un nombre. Le plus grand possible !' : e.t < 1 ? 'Toi : ' + mille(DITS[e.i][0]) + '…' : 'Toi : ' + mille(DITS[e.i][0]) + '. La coccinelle : ' + mille(plusUn(DITS[e.i][0])) + ' !'; },
      parle: function (e) { return !e.c ? 'Dis un nombre. Le plus grand possible !' : 'Tu dis : ' + DITS[e.i][1] + '. Et moi : ' + DITS[e.i][2] + ' !'; } }; };

  /* ---------- chacun son double : en haut tous les nombres, en bas les nombres pairs, d'abord à leur place, puis en face de leur moitié ---------- */
  D.chacundouble = function () {
    var L = 98, DEPARTS = [1, 7, 50, 995, 12345];
    return { e: { d: 1, t: 0, s: null }, curseurs: [], boutons: [['Donner son double à chacun', function (e, aller) { e.s = null; aller('t', 1, 1500); }, function (e) { return e.t < 1; }], ['Aller plus loin', function (e) { var i = DEPARTS.indexOf(e.d) + 1; e.s = null; e.d = i && i < DEPARTS.length ? DEPARTS[i] : 100000 + Math.floor(Math.random() * 390000); }, function (e) { return e.t === 1; }], ['Revenir au début', function (e, aller) { e.d = 1; e.s = null; aller('t', 0, 700); }, function (e) { return e.t === 1; }]], aideTirer: 'Touche un nombre pour voir avec qui il est.',
      // h : un nombre du haut, sa place ; b : un nombre du bas, sa place
      toucher: function (e, g) { e.s = g; }, haut: function (e, k) { return e.d + k; },
      bas: function (e, k) { return e.t > 0.98 ? 2 * (e.d + k) : (e.d + k) % 2 ? 0 : e.d + k; },
      vue: function (e) {
        var s = '', k, X = function (k) { return 55 + k * L; }, self = this, vus = {}, l = [], n, S = e.s && +e.s[1], choisi = e.s ? e.s[0] === 'h' ? e.d + S : self.bas(e, S) / 2 : 0, fini = e.t > 0.98;
        function taille(n) { var t = mille(n); return t.length < 3 ? 38 : t.length < 5 ? 30 : t.length < 7 ? 25 : 20; }
        // les fils, derrière les cartes
        for (k = 0; k < 6; k++) if (e.t > 0.6) s += '<path d="M' + X(k) + ' 100V' + f1(mele(100, 232, (e.t - 0.6) / 0.4)) + '" stroke="' + (choisi === e.d + k ? '#e2543b' : '#8f6be0') + '" stroke-width="' + (choisi === e.d + k ? 9 : 5) + '" fill="none"/>'; if (!fini) for (k = 0; k < 6; k++) if ((e.d + k) % 2) s += rect(X(k) - 46, 232, 92, 88, 'none', 'rx="18" stroke="' + V.d + '" stroke-width="3" stroke-dasharray="7 8" opacity="' + f1(1 - e.t) + '"');
        for (k = 0; k < 6; k++) { n = e.d + k; s += touche('h' + k, 'Le nombre ' + n, rect(X(k) - 46, 12, 92, 88, choisi === n ? '#ffb347' : '#ffe28a', 'rx="18" stroke="' + E + '" stroke-width="' + (e.s === 'h' + k ? 6 : 3) + '"') + txt(X(k), f1(56 + taille(n) * 0.35), mille(n), E, taille(n))); }
        // les pairs que l'on voit au début, et ceux que l'on voit à la fin
        for (k = 0; k < 6; k++) { if ((e.d + k) % 2 === 0) l.push(e.d + k); l.push(2 * (e.d + k)); } l.forEach(function (m) { if (vus[m]) return; vus[m] = 1; var a = Math.min(m - e.d, 6 + Math.max(0, m / 2 - e.d)), b = m / 2 - e.d, x = X(mele(a, Math.max(b, -2), e.t)); if (x < -45 || x > 645) return; var c = fini ? b : a, g = 'b' + c, d = rect(f1(x - 46), 232, 92, 88, choisi === m / 2 ? '#7db8ff' : '#cfe5ff', 'rx="18" stroke="' + E + '" stroke-width="' + (e.s === g ? 6 : 3) + '"') + txt(f1(x), f1(276 + taille(m) * 0.35), mille(m), E, taille(m)); s += (fini || e.t < 0.02) && c >= 0 && c < 6 ? touche(g, 'Le nombre pair ' + m, d) : d; });
        return s + (fini ? '' : txt(300, 176, 'les nombres pairs, à leur place', V.d, 24, ' opacity="' + f1(Math.max(0, 1 - 3 * e.t)) + '"')); },
      dit: function (e) { var n; if (e.s) { n = e.s[0] === 'h' ? e.d + +e.s[1] : this.bas(e, +e.s[1]) / 2; return e.s[0] === 'h' ? 'Le double de ' + mille(n) + ', c’est ' + mille(2 * n) + '.' : mille(2 * n) + ' est le double de ' + mille(n) + '.'; } return e.t > 0.98 ? 'Chacun tient son double. Quelqu’un est-il tout seul ?' : 'Ici, sur six nombres, trois sont pairs.'; } }; };

  /* ---------- l'hôtel sans dernière chambre. q : 0 un voyageur, 1 un car sans fin ; p : combien de voyageurs poussés un par un ; r : la règle, 1 la chambre d'après, 2 le double ; t : tout le monde bouge, puis les nouveaux entrent ---------- */
  D.hotel = function () {
    var L = 94, COUL = ['#e2543b', '#2f86d0', '#4fb865', '#ff9a3d', '#8f6be0', '#e56aa0'], PEAU = ['#f6cfa4', '#c98a5b', '#8d5a3b', '#f0bf94'], CHEV = ['#5a3a22', '#1d2342', '#c9812f', '#7a4a2b'];
    function X(n) { return 52 + (n - 1) * L; }
    function gens(x, y, i, c, t) { return '<g transform="translate(' + f1(x) + ' ' + f1(y) + ')">' + trace('M-19 40Q-20 6 0 5Q20 6 19 40z', c) + rond(0, -8, 13, PEAU[i % 4]) + trace('M-13 -9Q-14 -23 0 -22Q14 -23 13 -9Q6 -15 0 -15Q-7 -15 -13 -9z', CHEV[(i + (i >> 2)) % 4], 'stroke="' + E + '" stroke-width="2"') + rond(-4, -6, 1.5, E, '') + rond(4, -6, 1.5, E, '') + '<path d="M-4 -1q4 3 8 0" fill="none" stroke="' + E + '" stroke-width="1.800"/>' + (t ? txt(0, 32, t, '#fff', 20) : '') + '</g>'; }
    function regle(r) { return function (e, aller) { e.p = 0; e.r = r; e.t = 0; aller('t', 1, 2600, true); }; }
    // les règles arrivent quand on a vu que pousser un par un ne finit jamais ; le car, quand le premier voyageur dort
    function assez(e) { return e.p > 2 || e.q || e.r; }
    return { e: { q: 0, p: 0, r: 0, t: 0 }, curseurs: [], boutons: [['Tous à la chambre d’après', regle(1), assez], ['Tous à la chambre double', regle(2), assez], ['Appeler le car sans fin', function (e) { e.q = 1; e.p = e.r = e.t = 0; }, function (e) { return !e.q && e.r && e.t === 1; }], ['Recommencer', function (e) { e.q = e.p = e.r = e.t = 0; }, function (e) { return e.p || e.q || e.r; }]], aideTirer: '',
      // où va celui de la chambre n ; où entre le nouveau numéro j (0 : il reste dehors)
      va: function (e, n) { return e.r === 1 ? n + 1 : e.r === 2 ? 2 * n : n; }, entre: function (e, j) { return e.q ? e.r === 2 ? 2 * j - 1 : e.r === 1 && j === 1 ? 1 : 0 : j === 1 && (e.r || e.p) ? 1 : 0; },
      toucher: function (e) { if (!e.r && !e.q && e.p < 5) e.p++; },
      vue: function (e) {
        var s = rect(0, 0, 600, 226, '#f7e3c4') + rect(0, 158, 600, 68, '#c9566b') + rect(0, 226, 600, 114, '#cfe9c0') + rect(0, 222, 600, 7, '#7a4a2b'), n, u = Math.min(1, e.t / 0.55), v = Math.max(0, Math.min(1, (e.t - 0.6) / 0.4)), g, T = this; u = u * u * (3 - 2 * u);
        for (n = 1; n < 8; n++) s += rect(X(n) - 40, 34, 80, 124, '#fff6e2', 'rx="8" ' + B) + rect(X(n) - 21, 8, 42, 30, '#ffc93c', 'rx="8" ' + B) + txt(X(n), 31, n, E, 22);
        function pose(n, x, y, plus) { return gens(x, y, n, COUL[(n - 1) % 6], n) + (plus || ''); }
        for (n = 1; n < 8; n++) { var x = X(n), y = 112; if (e.r) { x = X(mele(n, T.va(e, n), u)); y += Math.sin(u * Math.PI) * 62; } else if (n <= e.p) x = X(n + 1); else if (n === e.p + 1 && e.p) y = 176; g = pose(n, x, y); if (x > 660) continue;
          if (!e.q && !e.r && n === e.p + 1 && e.p < 5) g = touche('v', 'Pousser le voyageur ' + n + ' vers la chambre d’après', rect(X(n) - 44, 40, 88, 180, 'transparent') + g + trace('M' + (x + 24) + ' ' + (y + 8) + 'h14v-9l16 16l-16 16v-9h-14z', '#ffc93c')); s += g; }
        if (e.q) { var parti = function (j) { return T.entre(e, j) && v > 0; }; s += rect(14, 244, 640, 72, '#ffc93c', 'rx="16" ' + B) + [70, 260, 450, 640].map(function (x) { return rond(x, 318, 15, E) + rond(x, 318, 5, '#cfd8e6', ''); }).join(''); for (n = 1; n < 8; n++) s += rect(X(n) - 34, 252, 68, 46, parti(n) ? '#7d8aa8' : '#dff1ff', 'rx="8" stroke="' + E + '" stroke-width="2.500"'); for (n = 1; n < 8; n++) { var c = T.entre(e, n), a = X(n), b = 272; if (c) { a = X(mele(n, c, v)); b = mele(272, 112, v); } if (a < 660) s += '<g transform="translate(' + f1(a) + ' ' + f1(b) + ') scale(' + f1(c ? mele(0.62, 1, v) : 0.62) + ')">' + gens(0, 0, n + 1, '#5b6b8c', '') + '</g>'; } }
        else { var w = e.r ? v : e.p ? 1 : 0; s += gens(mele(66, X(1), w), mele(276, 112, w), 3, '#5b6b8c', ''); if (!w) s += trace('M96 292h34v26h-34zM106 292v-8h14v8', '#a86f3c') + txt(330, 292, 'Et moi, où dormir ?', E, 28); }
        return s + rect(566, 0, 34, 226, '#f7e3c4', 'opacity=".72"') + txt(583, 130, '…', E, 34); },
      dit: function (e) {
        if (!e.r) return e.q ? 'L’hôtel est plein, et le car n’a pas de dernier voyageur.' : !e.p ? 'L’hôtel est plein. Pousse le voyageur 1 !' : e.p < 3 ? 'Le voyageur ' + (e.p + 1) + ' est dans le couloir !' : 'Il y a toujours quelqu’un dans le couloir. Et si tous bougeaient ensemble ?';
        if (e.t < 1) return 'Tout le monde change de chambre…'; if (e.q) return e.r === 2 ? 'Tout le car est entré, et chacun a sa chambre !' : 'Un seul voyageur est entré. Tout le car attend encore !'; return e.r === 1 ? 'La chambre 1 est libre : le nouveau dort bien, et tous les autres aussi !' : 'Cela marche aussi, mais beaucoup de chambres restent vides.'; } }; };

  /* ---------- le collier oublié. g : six colliers de six perles (0 blanc, 1 bleu) ; k : perles déjà enfilées au nouveau ; n : le collier que l'on compare ---------- */
  D.collierperdu = function () {
    var G = [[1, 0, 1, 1, 0, 0], [0, 0, 1, 0, 1, 1], [1, 1, 1, 0, 0, 1], [0, 1, 0, 1, 0, 1], [1, 1, 0, 0, 0, 0], [0, 1, 1, 0, 1, 1]], T = ['blanche', 'bleue'], C = ['#ffffff', '#2b6cb0'];
    return { e: { g: G.map(function (l) { return l.slice(); }), k: 0, n: 1 }, curseurs: [['n', 'Comparer avec le collier', 1, 6, 1, function (e) { return e.k === 6; }]], boutons: [['Enfiler une perle', function (e) { if (e.k < 6) { e.k++; e.n = e.k; } }, function (e) { return e.k < 6; }], ['Une autre liste', function (e) { e.g = e.g.map(function (l) { return l.map(function () { return Math.random() < 0.5 ? 1 : 0; }); }); e.k = 0; e.n = 1; }, function (e) { return e.k === 6; }]],
      // la perle numéro i du nouveau : le contraire de la perle numéro i du collier numéro i
      neuve: function (e, i) { return 1 - e.g[i - 1][i - 1]; },
      vue: function (e) {
        var s = '', i, j, X = function (j) { return 150 + j * 66; }, Y = function (i) { return 26 + i * 41; }, n = Math.round(e.n), y = 304; s += rect(X(n - 1) - 24, 4, 48, 332, '#ffe28a', 'rx="16"');
        for (i = 0; i < 6; i++) { s += txt(70, Y(i) + 9, i + 1, i === n - 1 ? V.a : V.d, i === n - 1 ? 30 : 24) + ligne(110, Y(i), 545, Y(i), V.d, 3) + txt(570, Y(i) + 6, '…', V.d, 28); for (j = 0; j < 6; j++) s += rond(X(j), Y(i), 14, C[e.g[i][j]], 'stroke="' + E + '" stroke-width="2.500"') + (i === j && i < Math.max(e.k, 1) ? '<circle cx="' + X(j) + '" cy="' + Y(i) + '" r="19" fill="none" stroke="#e2543b" stroke-width="4"/>' : ''); }
        s += ligne(40, 266, 560, 266, V.t, 2, 'stroke-dasharray="3 8"') + txt(64, y + 8, 'neuf', V.a, 25) + ligne(110, y, 545, y, V.a, 4) + txt(570, y + 6, '…', V.a, 28); for (j = 0; j < 6; j++) s += j < e.k ? rond(X(j), y, 18, C[this.neuve(e, j + 1)], 'stroke="#e2543b" stroke-width="4"') : rond(X(j), y, 18, V.f, 'stroke="' + V.d + '" stroke-width="3" stroke-dasharray="5 6"'); return s; },
      dit: function (e) { var n = Math.round(e.n); if (!e.k) return 'Une liste de colliers sans fin. En manque-t-il un ?'; if (n > e.k) return 'Cette perle n’est pas encore enfilée.'; return 'Perle ' + n + ' : ' + T[e.g[n - 1][n - 1]] + ' dans le collier ' + n + ', ' + T[this.neuve(e, n)] + ' dans le nouveau.'; } }; };
})();
