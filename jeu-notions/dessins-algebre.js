/* Les dessins de « L'algèbre ». Mêmes règles que dessins.js : tout est recalculé à chaque position des curseurs ; la phrase, avant « : », est une égalité vraie, ou un ≠. */
(function () {
  'use strict';
  var O = window.OutilsDessin, V = O.V, nb = O.nb, txt = O.txt, rect = O.rect, ligne = O.ligne, fleche = O.fleche, D = window.DessinsNotions;
  function bille(x, y) { return '<circle cx="' + x.toFixed(1) + '" cy="' + y.toFixed(1) + '" r="11" fill="' + V.b + '"/>'; }
  function boite(x, y, q, t) { return rect(x - q / 2, y - q, q, q, V.a, 'rx="8"') + txt(x, y - q / 2 + 9, t, '#fff', 26); }

  // une boîte et des billes à gauche, des billes à droite : l'angle vient de la vraie différence
  D.equilibre = function () { return { e: { x: 4, n: 4, g: 0, d: 0 }, curseurs: [['x', 'Dans la boîte', 1, 6, 1], ['g', 'Enlever à gauche', 0, 4, 1], ['d', 'Enlever à droite', 0, 4, 1]], boutons: [], vue: function (e) {
    var G = e.x + e.n - e.g, R = e.x + e.n - e.d, a = Math.max(-0.28, Math.min(0.28, Math.atan((R - G) / 9))), L = 185, cx = 300, cy = 80, s = ligne(cx, cy, cx, 300, V.d, 12) + ligne(220, 304, 380, 304, V.d, 12), i;
    function plateau(sens, billes, avec) { var x = cx + sens * L * Math.cos(a), y = cy + sens * L * Math.sin(a), bas = y + 130, r = ligne(x, y, x - 82, bas, V.d, 3) + ligne(x, y, x + 82, bas, V.d, 3) + ligne(x - 92, bas, x + 92, bas, V.t, 8), x0 = avec ? x + 12 : x - 46; if (avec) r += boite(x - 40, bas - 4, 58, '?'); for (i = 0; i < billes; i++) r += bille(x0 + (i % (avec ? 3 : 5)) * 24, bas - 15 - Math.floor(i / (avec ? 3 : 5)) * 23); return r; }
    return s + plateau(-1, e.n - e.g, true) + plateau(1, R, false) + ligne(cx - L * Math.cos(a), cy - L * Math.sin(a), cx + L * Math.cos(a), cy + L * Math.sin(a), V.t, 9) + '<circle cx="300" cy="80" r="12" fill="' + V.c + '"/>'; },
    dit: function (e) { var t = e.x + e.n, g = e.x + ' + ' + e.n + (e.g ? ' − ' + e.g : ''), d = t + (e.d ? ' − ' + e.d : ''); return g + (e.g === e.d ? ' = ' : ' ≠ ') + d + ' : ' + (e.g === e.d ? 'elle reste droite' : 'elle penche du côté ' + (e.g < e.d ? 'gauche' : 'droit')); } }; };

  // a barres pareilles et un bout, face au total ; trois moments : tout, sans le bout, une seule part
  D.equation = function () { return { e: { a: 3, x: 4, b: 2, k: 0 }, curseurs: [['a', 'Boîtes', 2, 4, 1], ['x', 'Dans chaque boîte', 1, 6, 1], ['b', 'Billes en plus', 1, 6, 1], ['k', 'Étape', 0, 2, 1]], boutons: [], vue: function (e) {
    var tot = e.a * e.x + e.b, u = 520 / tot, i, s = '', X = 40; function o(c) { return 'rx="6" stroke="var(--fond)" stroke-width="3" opacity="' + c + '"'; }
    for (i = 0; i < e.a; i++) { s += rect(X, 70, e.x * u, 74, V.a, o(e.k < 2 || !i ? 1 : 0.18)) + (e.k < 2 || !i ? txt(X + e.x * u / 2, 116, 'x', '#fff', 30) : ''); X += e.x * u; }
    s += rect(X, 70, e.b * u, 74, V.b, o(e.k ? 0.18 : 1)) + (e.k ? '' : txt(X + e.b * u / 2, 116, e.b, '#fff', 26));
    var reste = [tot, e.a * e.x, e.x][e.k]; for (i = 0; i < tot; i++) s += rect(40 + i * u, 164, u, 50, V.c, o(i < reste ? 1 : 0.18));
    return s + txt(300, 280, [e.a + 'x + ' + e.b + ' = ' + tot, e.a + 'x = ' + e.a * e.x, 'x = ' + e.x][e.k], V.t, 38); },
    dit: function (e) { var t = e.a * e.x + e.b; return [e.a + ' × ' + e.x + ' + ' + e.b + ' = ' + t + ' : tout est là', t + ' − ' + e.b + ' = ' + e.a * e.x + ' : on a enlevé ' + e.b + ' des deux côtés', e.a * e.x + ' ÷ ' + e.a + ' = ' + e.x + ' : on a partagé en ' + e.a][e.k]; } }; };

  D.carrecoupe = function () { return { e: { a: 5, b: 2 }, curseurs: [['a', 'a', 1, 8, 1], ['b', 'b', 1, 6, 1]], boutons: [], vue: function (e) {
    var C = 250, u = C / (e.a + e.b), A = e.a * u, B = e.b * u, x = 175, y = 60, o = 'stroke="var(--fond)" stroke-width="4" rx="4"'; function m(cx, cy, t, w) { return w > 34 ? txt(cx, cy + 8, t, '#fff', Math.min(26, w / 2)) : ''; }
    return rect(x, y, A, A, V.a, o) + rect(x + A, y, B, A, V.b, o) + rect(x, y + A, A, B, V.b, o) + rect(x + A, y + A, B, B, V.c, o) + m(x + A / 2, y + A / 2, 'a²', A) + m(x + A + B / 2, y + A / 2, 'ab', Math.min(A, B)) + m(x + A / 2, y + A + B / 2, 'ab', Math.min(A, B)) + m(x + A + B / 2, y + A + B / 2, 'b²', B)
      + txt(x + A / 2, 44, 'a = ' + e.a, V.t, 22) + txt(x + C + 44, y + A + B / 2 + 8, 'b = ' + e.b, V.t, 22); },
    dit: function (e) { var s = e.a + e.b, p = e.a * e.b; return s + ' × ' + s + ' = ' + e.a * e.a + ' + ' + p + ' + ' + p + ' + ' + e.b * e.b + ' = ' + s * s; } }; };

  D.machine = function () { return { e: { x: 3, a: 2, b: 1 }, curseurs: [['x', 'Ce qui entre', 0, 6, 1], ['a', 'Multiplier par', 1, 3, 1], ['b', 'Ajouter', 0, 5, 1]], boutons: [], vue: function (e) {
    var f = function (x) { return e.a * x + e.b; }, s = '', i, ox = 370, oy = 300, px = 32, py = 11.5;
    s += txt(52, 172, e.x, V.t, 40) + fleche(76, 160, 104, 160, V.d, 5) + rect(110, 100, 120, 120, V.a, 'rx="18"') + txt(170, 150, '× ' + e.a, '#fff', 28) + txt(170, 194, '+ ' + e.b, '#fff', 28) + fleche(236, 160, 264, 160, V.d, 5) + txt(298, 172, f(e.x), V.b, 40);
    s += ligne(ox, oy, ox + 210, oy, V.d, 3) + ligne(ox, oy, ox, 24, V.d, 3) + ligne(ox, oy - f(0) * py, ox + 6 * px, oy - f(6) * py, V.d, 2, 'stroke-dasharray="5 7"');
    for (i = 0; i <= 6; i++) s += '<circle cx="' + (ox + i * px) + '" cy="' + (oy - f(i) * py) + '" r="' + (i === e.x ? 11 : 6) + '" fill="' + (i === e.x ? V.b : V.a) + '"/>' + txt(ox + i * px, oy + 26, i, V.d, 17);
    return s; }, dit: function (e) { var r = e.a * e.x + e.b; return e.a + ' × ' + e.x + ' + ' + e.b + ' = ' + r + ' : f(' + e.x + ') = ' + r; } }; };

  D.systeme = function () { return { e: { s: 10, d: 4 }, curseurs: [['s', 'x + y', 4, 12, 1], ['d', 'x − y', 0, 4, 1]], boutons: [], vue: function (e) {
    var ox = 150, oy = 305, p = 23, X = (e.s + e.d) / 2, Y = (e.s - e.d) / 2, s = '', i; function q(x, y) { return [ox + x * p, oy - y * p]; } function trait(a, b, c, d, k) { var A = q(a, b), B = q(c, d); return ligne(A[0], A[1], B[0], B[1], k, 5); }
    for (i = 0; i <= 12; i++) s += ligne(ox + i * p, oy, ox + i * p, oy - 12 * p, V.f, 1.5) + ligne(ox, oy - i * p, ox + 12 * p, oy - i * p, V.f, 1.5);
    s += ligne(ox, oy, ox + 12.5 * p, oy, V.d, 3) + ligne(ox, oy, ox, oy - 12.5 * p, V.d, 3) + txt(ox + 13.2 * p, oy + 6, 'x', V.d, 22) + txt(ox - 20, oy - 12 * p + 8, 'y', V.d, 22);
    s += trait(0, e.s, e.s, 0, V.a) + trait(e.d, 0, 12, 12 - e.d, V.b); var c = q(X, Y);
    return s + ligne(c[0], c[1], c[0], oy, V.c, 2, 'stroke-dasharray="4 6"') + ligne(c[0], c[1], ox, c[1], V.c, 2, 'stroke-dasharray="4 6"') + '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="11" fill="' + V.c + '"/>' + txt(525, 60, 'x + y = ' + e.s, V.a, 23) + txt(525, 95, 'x − y = ' + e.d, V.b, 23) + txt(525, 160, 'x = ' + nb(X), V.c, 27) + txt(525, 196, 'y = ' + nb(Y), V.c, 27); },
    dit: function (e) { var X = (e.s + e.d) / 2, Y = (e.s - e.d) / 2; return nb(X) + ' + ' + nb(Y) + ' = ' + e.s + ' : et ' + nb(X) + ' − ' + nb(Y) + ' = ' + e.d; } }; };
})();
