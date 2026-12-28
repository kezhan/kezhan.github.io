/* Les dessins du hasard (ticket K2) : le sac de billes, mille lancers de dé, la pièce sans mémoire, la somme de deux dés. Tous les tirages sont vrais (Math.random) : rien n'est arrangé pour tomber juste. Contrôle : verifier-maths.js. */
(function () {
  'use strict';
  var O = window.OutilsDessin, V = O.V, txt = O.txt, rect = O.rect, ligne = O.ligne, mele = O.mele, D = window.DessinsNotions, B = 'stroke="' + V.t + '" stroke-width="3" stroke-linejoin="round"';
  function f1(x) { return x.toFixed(1); }
  function mille(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, ' '); }
  function de(k) { return 1 + Math.floor(Math.random() * k); }
  function bille(x, y, r, rouge) { return '<g><circle cx="' + f1(x) + '" cy="' + f1(y) + '" r="' + r + '" fill="' + (rouge ? '#e2543b' : '#2f86d0') + '" stroke="#1d2342" stroke-width="2.500"/><circle cx="' + f1(x - r * 0.3) + '" cy="' + f1(y - r * 0.35) + '" r="' + f1(r * 0.24) + '" fill="#fff" opacity=".85"/></g>'; }
  // une face de dé, avec ses points
  var POINTS = [[], [4], [0, 8], [0, 4, 8], [0, 2, 6, 8], [0, 2, 4, 6, 8], [0, 2, 3, 5, 6, 8]];
  function face(x, y, c, n, f, enc) { return rect(f1(x), f1(y), c, c, f || '#fff', 'rx="' + f1(c * 0.2) + '" stroke="#1d2342" stroke-width="2.500"') + POINTS[n].map(function (i) { return '<circle cx="' + f1(x + c * (0.24 + 0.26 * (i % 3))) + '" cy="' + f1(y + c * (0.24 + 0.26 * Math.floor(i / 3))) + '" r="' + f1(c * 0.09) + '" fill="' + (enc || '#1d2342') + '"/>'; }).join(''); }

  D.sac = function () { return { e: { r: 4, b: 2, l: [], q: '4,2', p: 1 }, curseurs: [['r', 'Billes rouges', 0, 6, 1], ['b', 'Billes bleues', 0, 6, 1]],
    boutons: [['Tirer une bille', function (e, aller) { if (e.r + e.b) { this.neuf(e); this.tirer1(e); e.p = 0; aller('p', 1, 600); } }], ['Tirer vingt fois', function (e) { this.neuf(e); for (var i = 0; i < 20; i++) this.tirer1(e); e.p = 1; }], ['Recommencer', function (e) { e.l = []; }]].map(function (q) { var f = q[1]; return [q[0], function (e, aller) { f.call(D.sac.outil, e, aller); }]; }),
    vue: function (e) {
      D.sac.outil.neuf(e); var n = e.r + e.b, i, s = '<path d="M88 92C30 140 14 250 58 300C96 328 214 328 252 300C296 250 280 140 222 92z" fill="#e7c48f" ' + B + '/><path d="M84 92Q155 118 226 92L240 62Q196 78 155 66Q112 78 70 62z" fill="#d9ae70" ' + B + '/><path d="M82 94Q155 122 228 94" fill="none" stroke="#a8432f" stroke-width="7" stroke-linecap="round"/>';
      for (i = 0; i < n; i++) s += bille(155 + ((i % 4) - (Math.min(4, n - Math.floor(i / 4) * 4) - 1) / 2) * 50, 282 - Math.floor(i / 4) * 50, 21, i < e.r); var l = e.l, t = l.length, R = l.filter(Boolean).length;
      if (t) s += bille(mele(155, 380, e.p), mele(140, 66, e.p) - 50 * Math.sin(Math.PI * e.p), 34, l[t - 1]) + txt(480, 76, l[t - 1] ? 'rouge' : 'bleue', V.t, 32); else s += txt(440, 80, n ? 'Que va-t-il sortir ?' : 'Rien à tirer !', V.d, 24);
      for (i = Math.max(0, t - 20); i < t; i++) { var j = i - Math.max(0, t - 20); s += bille(336 + (j % 10) * 26, 142 + Math.floor(j / 10) * 28, 10, l[i]); }
      if (t) s += rect(326, 208, 250 * R / t, 30, '#e2543b') + rect(326 + 250 * R / t, 208, 250 * (t - R) / t, 30, '#2f86d0') + rect(326, 208, 250, 30, 'none', B) + txt(451, 268, R + ' rouge' + (R > 1 ? 's' : '') + ' sur ' + t + ' tirage' + (t > 1 ? 's' : ''), V.t, 25) + (n ? ligne(326 + 250 * e.r / n, 200, 326 + 250 * e.r / n, 246, V.t, 4) : ''); return s; },
    dit: function (e) { var n = e.r + e.b; return !n ? 'Le sac est vide.' : !e.b ? 'Que des rouges : rouge, c’est sûr !' : !e.r ? 'Aucune rouge : rouge, c’est impossible.' : 'Rouge : ' + e.r + ' chance' + (e.r > 1 ? 's' : '') + ' sur ' + n; } }; };
  D.sac.outil = { neuf: function (e) { var q = e.r + ',' + e.b; if (q !== e.q) { e.q = q; e.l = []; } }, tirer1: function (e) { if (e.r + e.b) e.l.push(de(e.r + e.b) <= e.r ? 1 : 0); } };

  function lancers(n, k) { for (var l = [], i = 0; i < n; i++) l.push(de(k)); return l; }
  D.milledes = function () { return { e: { k: 0, l: lancers(1000, 6) }, curseurs: [['k', 'Nombre de lancers', 0, 1000, 10]], comptes: function (e) { var c = [0, 0, 0, 0, 0, 0], i, k = Math.round(e.k); for (i = 0; i < k; i++) c[e.l[i] - 1]++; return c; },
    boutons: [['Lancer dix fois', function (e, aller) { if (e.k > 990) { e.l = lancers(1000, 6); e.k = 0; } aller('k', Math.round(e.k) + 10, 700, true); }], ['Jusqu’à mille', function (e, aller) { if (e.k > 990) { e.l = lancers(1000, 6); e.k = 0; } aller('k', 1000, 3500, true); }], ['Un autre essai', function (e) { e.l = lancers(1000, 6); e.k = 0; }]],
    vue: function (e) {
      var k = Math.round(e.k), c = this.comptes(e), i, y = 262, H = 480, s = '', t = '', T = ['#e2543b', '#ff9a3d', '#ffc93c', '#4fb865', '#3f8fe8', '#8f6be0']; for (i = 0; i < 6; i++) { var h = k ? Math.min(236, c[i] / k * H) : 0, x = 40 + i * 74; s += rect(x, f1(y - h), 58, f1(h), T[i], 'rx="5" stroke="#1d2342" stroke-width="2"') + face(x + 9, y + 10, 40, i + 1) + ''; t += k ? txt(x + 29, f1(y - h - 8), c[i], V.t, 23, ' stroke="var(--papier)" stroke-width="7" paint-order="stroke" stroke-linejoin="round"') : ''; }
      s += ligne(28, y, 494, y, V.t, 3) + ligne(28, y - H / 6, 494, y - H / 6, V.t, 3, 'stroke-dasharray="9 8"') + txt(542, y - H / 6 + 1, 'un sur', V.t, 25) + txt(542, y - H / 6 + 26, 'six', V.t, 25); s += t; if (k) s += face(516, 34, 54, e.l[k - 1]); return s; },
    dit: function (e) { var k = Math.round(e.k), c = this.comptes(e); return !k ? 'Combien de fois lances-tu ?' : mille(k) + ' lancers : de ' + Math.min.apply(null, c) + ' à ' + Math.max.apply(null, c) + ' par face'; } }; };

  // après chaque série de s piles, qu'est-ce qui vient ? compte[s] = [pile, face]
  function suites(l, compte) { var d = 0, i, s; for (i = 0; i < l.length; i++) { for (s = 1; s <= Math.min(6, d); s++) compte[s][l[i] ? 0 : 1]++; d = l[i] ? d + 1 : 0; } }
  function mille1() { return lancers(1000, 2).map(function (v) { return v === 1 ? 1 : 0; }); }
  D.series = function () {
    function neuf() { var e = { s: 5, l: mille1(), c: [0, 1, 2, 3, 4, 5, 6].map(function () { return [0, 0]; }), n: 1000 }; suites(e.l, e.c); return e; }
    function encore(e, m) { for (var i = 0; i < m; i++) { e.l = mille1(); suites(e.l, e.c); e.n += 1000; } }
    return { e: neuf(), suites: suites, curseurs: [['s', 'Piles de suite', 1, 6, 1]], boutons: [['Encore 1 000 lancers', function (e) { encore(e, 1); }], ['Encore 10 000', function (e) { encore(e, 10); }], ['Recommencer', function (e) { var x = neuf(); e.l = x.l; e.c = x.c; e.n = x.n; }]],
      vue: function (e) {
        var P = 11.4, x0 = 15, y0 = 12, d = 0, i, s = '', q = '', X = function (i) { return x0 + (i % 50) * P; }, Y = function (i) { return y0 + Math.floor(i / 50) * P; }, dans = {}, apres = {}; for (i = 0; i < 1000; i++) { if (d >= e.s) { apres[i] = 1; for (var j = i - e.s; j < i; j++) dans[j] = 1; } d = e.l[i] ? d + 1 : 0; }
        for (i = 0; i < 1000; i++) q += '<circle cx="' + f1(X(i) + P / 2) + '" cy="' + f1(Y(i) + P / 2) + '" r="' + (apres[i] ? 5.6 : 4.3) + '" fill="' + (e.l[i] ? '#ffc93c' : '#2f86d0') + '"' + (apres[i] ? ' stroke="' + V.t + '" stroke-width="2.200"' : dans[i] ? '' : ' opacity=".28"') + '/>';
        var c = e.c[e.s], t = c[0] + c[1]; s += q + txt(300, 268, 'juste après ' + (e.s > 1 ? e.s + ' piles de suite' : 'une pile') + ', sur ' + mille(e.n) + ' lancers', V.d, 23); if (t) s += rect(40, 280, 520 * c[0] / t, 44, '#ffc93c') + rect(40 + 520 * c[0] / t, 280, 520 * c[1] / t, 44, '#2f86d0') + ligne(300, 274, 300, 330, V.t, 4); return s + rect(40, 280, 520, 44, 'none', B) + txt(110, 310, 'pile ' + mille(c[0]), '#1d2342', 23) + txt(488, 310, 'face ' + mille(c[1]), '#fff', 23); },
      dit: function (e) { var c = e.c[e.s]; return 'Après ' + (e.s > 1 ? e.s + ' piles' : 'une pile') + ' : encore pile ' + mille(c[0]) + ' fois, face ' + mille(c[1]) + ' fois'; } }; };

  D.deuxdes = function () { return { e: { s: 7, a: 3, b: 4, h: null, n: 0 }, curseurs: [['s', 'Le total cherché', 2, 12, 1]], facons: function (s) { for (var n = 0, a = 1; a < 7; a++) if (s - a > 0 && s - a < 7) n++; return n; },
    boutons: [['Lancer les deux dés', function (e) { e.a = de(6); e.b = de(6); e.s = e.a + e.b; }], ['Lancer mille fois', function (e) { if (!e.h) { e.h = []; for (var i = 0; i < 13; i++) e.h.push(0); } for (var k = 0; k < 1000; k++) e.h[de(6) + de(6)]++; e.n += 1000; }], ['Effacer', function (e) { e.h = null; e.n = 0; }]],
    vue: function (e) {
      var P = 44, x0 = 58, y0 = 60, a, b, s = '', i; if (e.a + e.b !== e.s) { e.a = Math.max(1, e.s - 6); e.b = e.s - e.a; } for (i = 1; i < 7; i++) s += face(x0 + (i - 1) * P + 5, 16, 34, i, '#cfe5fa') + face(14, y0 + (i - 1) * P + 5, 34, i, '#fbd3c8');
      for (a = 1; a < 7; a++) for (b = 1; b < 7; b++) { var on = a + b === e.s, ici = a === e.a && b === e.b; s += rect(x0 + (b - 1) * P, y0 + (a - 1) * P, P, P, on ? '#ffc93c' : '#fff', 'stroke="' + V.d + '" stroke-width="1.500"') + txt(x0 + (b - 0.5) * P, y0 + (a - 0.5) * P + 8, a + b, on ? '#1d2342' : '#56608a', on ? 27 : 21) + (ici ? rect(x0 + (b - 1) * P + 3, y0 + (a - 1) * P + 3, P - 6, P - 6, 'none', 'stroke="#1d2342" stroke-width="4" rx="6"') : ''); }
      var U = 32, X = 334, Y = 292; for (i = 2; i < 13; i++) { var n = this.facons(i), x = X + (i - 2) * 23.8; for (a = 0; a < n; a++) s += rect(x, Y - (a + 1) * U, 20, U - 2, i === e.s ? '#ffc93c' : '#c9d3ea', 'stroke="#1d2342" stroke-width="1.500"'); s += txt(x + 10, Y + 25, i, i === e.s ? V.t : V.d, 19); if (e.h) { var h = e.h[i] / e.n * 36 * U; s += ligne(x - 1, f1(Y - h), x + 21, f1(Y - h), V.a, 6); } }
      s += ligne(X - 6, Y, X + 262, Y, V.t, 3); return s + (e.h ? txt(462, 44, 'en rouge : ' + mille(e.n) + ' vrais lancers', V.a, 21) : txt(462, 44, 'une brique par façon', V.d, 23)); },
    dit: function (e) { var n = this.facons(e.s); return 'Faire ' + e.s + ' : ' + n + ' façon' + (n > 1 ? 's' : '') + ' sur 36'; } }; };
})();
