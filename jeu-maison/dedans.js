/* Derrière les autres écrans de la maison. Le menu : la maison ouverte de l'accueil, vue de plus près ; chaque activité est une pièce, sa lampe s'allume quand elle est réussie (dedans.css).
 * Pendant une activité, on est dans la pièce : papier peint, fenêtre sur le jardin, lampe, parquet. */
(function () {
  'use strict';
  var D = window.Dessins, K = D.K, G = D.G, O = Lieu.outils(K.noir), S = O.S, r = O.r, p = O.p, l = O.l, c = O.c;
  function g(nom, x, y, e) { return O.pose(x, y, e, D.TRAIT + G[nom] + '</g>'); }
  function soir() { return '<defs>' + O.degrade('d-soir', [[0, '#7d6fc0'], [0.5, '#c58fc4'], [0.8, '#ffb48c'], [1, '#ffd29a']]) + O.degrade('d-lampe', [[0, '#fff0b8', 0.85], [1, '#fff0b8', 0]]) + '<pattern id="d-tuiles" width="34" height="26" patternUnits="userSpaceOnUse"><rect width="34" height="26" fill="#c4432f"/><path d="M0 0v7q8.500 9 17 0v-7M17 0v7q8.500 9 17 0v-7M-17 13v7q8.500 9 17 0v-7M0 13M8.500 13v7q8.500 9 17 0v-7M25.500 13v7q8.500 9 17 0v-7M-8.500 13v7q8.500 9 17 0v-7" fill="none" stroke="#9c2f22" stroke-width="2.400"/></pattern></defs>'; }
  function chambre(T, y, m, m2) {
    var X, f = soir() + r(0, 0, T.W, T.H, m, 0, 0), i;
    for (X = 0; X < T.W; X += 56) f += r(X, 0, 28, y, m2, 0, 0);
    f += r(-5, y, T.W + 10, T.H - y + 5, '#d9a066', 0, 0); for (i = 1; i < 5; i++) f += '<path d="M0 ' + (y + (T.H - y) * i * i / 20) + 'H' + T.W + '" stroke="#b97a45" stroke-width="2.400"/>';
    for (X = 30; X < T.W; X += 150) f += '<path d="M' + X + ' ' + y + 'V' + (y + (T.H - y) / 20) + 'M' + (X + 80) + ' ' + (y + (T.H - y) / 20) + 'V' + (y + (T.H - y) / 5) + 'M' + (X + 30) + ' ' + (y + (T.H - y) / 5) + 'V' + (y + (T.H - y) * 0.45) + '" stroke="#b97a45" stroke-width="2.400"/>';
    return f + r(-5, y - 14, T.W + 10, 15, '#fffaf0', 0, 2.6);
  }
  function lampe(x, y, larg, bas) { return '<path d="M' + (x - 30) + ' ' + (y + 28) + 'h60L' + (x + larg) + ' ' + bas + 'H' + (x - larg) + 'z" fill="url(#d-lampe)"/><path d="M' + x + ' -10V' + y + '"' + S(3) + '/>' + p('M' + (x - 34) + ' ' + (y + 28) + 'L' + (x - 16) + ' ' + y + 'h32l18 28z', '#ef6351', 3) + O.el(x, y + 29, 26, 6, '#fff0b8', 2.4); }
  function fenetre(x, y, w, h) { return r(x, y, w, h, '#bfe6f7', 3) + p('M' + x + ' ' + (y + h) + 'V' + (y + h * 0.7) + 'Q' + (x + w * 0.4) + ' ' + (y + h * 0.5) + ' ' + (x + w) + ' ' + (y + h * 0.74) + 'V' + (y + h) + 'z', '#a5d48c', 2) + c(x + w * 0.7, y + h * 0.28, 9, '#ffd76a', 0) + l('M' + (x + w / 2) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h / 2) + 'h' + w, '#fffaf0', 6) + p('M' + (x - 14) + ' ' + (y - 8) + 'h' + w * 0.4 + 'q-2 ' + h * 0.66 + ' -' + w * 0.3 + ' ' + (h + 22) + 'h-' + w * 0.1 + 'z', '#4aa3df') + p('M' + (x + w + 14) + ' ' + (y - 8) + 'h-' + w * 0.4 + 'q2 ' + h * 0.66 + ' ' + w * 0.3 + ' ' + (h + 22) + 'h' + w * 0.1 + 'z', '#4aa3df') + l('M' + (x - 24) + ' ' + (y - 9) + 'h' + (w + 48), '#a9713f', 6); }
  function dansPiece(T) {
    var y = T.H * (T.debout ? 0.84 : 0.82), age = T.serie, f = chambre(T, y, age === '4' ? '#ffeccb' : age === '9' ? '#dcecf6' : '#efe6f8', age === '4' ? '#ffe4b8' : age === '9' ? '#d0e4f1' : '#e6d9f3');
    f += lampe(T.W * 0.5, T.debout ? 128 * T.px : 104, T.debout ? 190 : 330, y - 14);
    if (!T.debout) f += '<g opacity=".7">' + fenetre(44, 176, 92, 118) + g('grandePlante', 14, y - 104, 1.1) + g('bibli', T.W - 142, y - 118, 1.2) + r(T.W - 116, 190, 74, 60, '#fffaf0', 2) + g('photo' in G ? 'photo' : 'dino', T.W - 106, 194, 0.5) + '</g>';
    return f;
  }
  Lieu.dedans({
    foyer: function (T) {
      var f = soir() + r(0, 0, T.W, T.H, 'url(#d-soir)', 0, 0), b = T.boite('#pieces'), i, X, sol = T.H - (T.debout ? 34 : 46); if (!b) return f;
      for (i = 0; i < 14; i++) f += c(O.hasard(i + 1) * T.W, O.hasard(i * 3 + 2) * T.H * 0.3, 1.8, '#fff', 0);
      f += p('M0 ' + (sol - 26) + 'Q' + T.W * 0.3 + ' ' + (sol - 60) + ' ' + T.W * 0.6 + ' ' + (sol - 20) + 'T' + T.W + ' ' + (sol - 40) + 'V' + T.H + 'H0z', '#6f9c5a', 0) + r(-5, sol, T.W + 10, 90, '#57904a', 0, 0);
      for (X = 8; X < T.W; X += 22) if (X < b.x - 30 || X > b.x + b.w + 20) f += p('M' + X + ' ' + (sol + 8) + 'v-34l7 -8 7 8v34z', '#fffaf0', 2.4);
      var m = T.debout ? 7 : 12, x0 = b.x - m, x1 = b.x + b.w + m, y0 = b.y - m, haut = 62 * T.px, av = T.debout ? 0 : 26, pente = Math.min(T.debout ? 16 : 70, (y0 - haut) * 0.8);
      f += r(x1 - 120, Math.max(haut - 34, 8), 40, y0 - haut, '#a9713f') + p('M' + (x0 - av) + ' ' + y0 + 'L' + (x0 + pente) + ' ' + haut + 'H' + (x1 - pente) + 'L' + (x1 + av) + ' ' + y0 + 'Z', 'url(#d-tuiles)', 4) + r(x0 - av - 2, y0 - 7, x1 - x0 + 2 * av + 4, 11, '#fffaf0', 4);
      return f + r(x0, y0 + 4, x1 - x0, b.h + 2 * m, '#ffe9cf', 4, 4) + r(x0 - 8, b.y + b.h + m - 2, x1 - x0 + 16, 10, '#b9a08a', 3);
    },
    jeu: dansPiece, defis: dansPiece,
    fete: function (T) {
      var f = dansPiece(T), i, n = T.debout ? 8 : 16, h = 76 * T.px, coul = ['#ffc94d', '#ef6351', '#63bd77', '#4aa3df']; f += '<path d="M-10 ' + h + 'Q' + T.W / 2 + ' ' + (h + 80) + ' ' + (T.W + 10) + ' ' + h + '" fill="none"' + S(2.4) + '/>';
      for (i = 0; i < n; i++) { var k = (i + 0.5) / n, y = h + 160 * k * (1 - k); f += c(T.W * k, y + 13, 18, '#fff0b8', 0).replace('/>', ' opacity=".5"/>') + p('M' + (T.W * k - 5) + ' ' + y + 'h10l3 14q-8 10 -16 0z', coul[i % 4], 2.2); }
      return f;
    }
  }, '#pieces');
})();
