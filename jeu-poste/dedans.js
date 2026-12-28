/* Derrière les autres écrans de la poste : la même salle, plus tard dans la matinée. Le jour est levé, les lampes restent allumées ; en bas, le comptoir où l'on pose les choses.
 * Au bureau, le menu est le casier de tri : chaque activité a sa case et son étiquette (dedans.css). */
(function () {
  'use strict';
  var O = Lieu.outils(window.Dessins.E), S = O.S, r = O.r, p = O.p, c = O.c, el = O.el, BOIS = '#a8673c', BOIS3 = '#c98a55';
  function mur(T, bas, doux) {
    var X, f = '<defs>' + O.degrade('d-mur', doux ? [[0, '#f0d29c'], [0.6, '#fbeccb'], [1, '#f6e0b4']] : [[0, '#d9a45f'], [0.55, '#f3d297'], [1, '#eec583']]) + O.degrade('d-bois', [[0, '#b9774a'], [1, '#8d5735']]) + O.degrade('d-lum', [[0, '#fff3c4', 0.75], [1, '#fff3c4', 0]]) + '</defs>' + r(0, 0, T.W, T.H, 'url(#d-mur)', 0, 0);
    for (X = 24; X < T.W; X += 48) f += '<path d="M' + X + ' 0V' + bas + '" stroke="#c98a55" stroke-width="2" opacity=".16"/>';
    return f;
  }
  function lampe(x, y, larg, haut) { return '<path d="M' + (x - 26) + ' ' + (y + 28) + 'h52L' + (x + larg) + ' ' + (y + haut) + 'H' + (x - larg) + 'z" fill="url(#d-lum)"/><path d="M' + x + ' -10V' + y + '"' + S(3) + '/>' + p('M' + (x - 34) + ' ' + (y + 26) + 'q4-28 34-28t34 28z', '#2f7f74') + el(x, y + 27, 25, 7, '#fff3c4', 2.4); }
  // la fenêtre : maintenant il fait jour
  function fenetre(x, y, w, h) {
    var i, L = w / 4, s = r(x - 9, y - 9, w + 18, h + 18, '#f7ead0', 5) + r(x, y, w, h, '#bfe3f5', 0, 0) + c(x + w * 0.72, y + h * 0.3, h * 0.14, '#fff4c9', 0);
    for (i = 0; i < 4; i++) { var m = h * (0.2 + O.hasard(i + 3) * 0.2), b = y + h; s += '<path d="M' + (x + i * L) + ' ' + b + 'v-' + m + 'l' + L / 2 + ' -' + L * 0.32 + 'l' + L / 2 + ' ' + L * 0.32 + 'v' + m + 'z" fill="' + (i % 2 ? '#e39a78' : '#f0bd8a') + '"/>' + r(x + i * L + L * 0.36, b - m * 0.75, L * 0.26, m * 0.4, '#fff4d8', 1, 0); }
    return s + '<path d="M' + (x + w / 2) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h * 0.45) + 'h' + w + '" stroke="#f7ead0" stroke-width="6"/><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" fill="none"' + S(3) + '/>' + r(x - 14, y + h + 7, w + 28, 9, BOIS3, 3);
  }
  function comptoir(T, y) {
    var X, f = r(-5, y, T.W + 10, T.H - y + 5, 'url(#d-bois)', 0, 0) + r(-5, y, T.W + 10, 15, '#dba86c', 0, 2.6) + '<path d="M0 ' + (y + 4) + 'H' + T.W + '" stroke="#f3cf9a" stroke-width="3"/>' + r(-5, y + 16, T.W + 10, 7, '#5a321d', 0, 0).replace('/>', ' opacity=".3"/>');
    for (X = T.debout ? 20 : 40; X < T.W - 40; X += T.debout ? 122 : 178) f += r(X, y + 38, T.debout ? 100 : 150, T.H, '#96603a', 6, 2.4);
    return f;
  }
  // une rangée de lettres sur une étagère, pour habiller le mur sans prendre la place du jeu
  function etagere(x, y, w) {
    var i, s = '', n = Math.floor(w / 9); for (i = 0; i < n; i++) if (O.hasard(i + x) > 0.24) { var h = 24 + O.hasard(i * 3 + x) * 12; s += r(x + 4 + i * 9, y - h, 8, h, ['#fffaf0', '#f6d9d2', '#d4e6f7', '#fbe9b9'][Math.floor(O.hasard(i * 7 + x) * 4)], 1, 1.4); }
    return s + r(x - 4, y, w + 8, 8, BOIS3, 2, 2.4) + p('M' + (x + 8) + ' ' + (y + 8) + 'v10l12 -10zM' + (x + w - 8) + ' ' + (y + 8) + 'v10l-12 -10z', BOIS, 2);
  }
  Lieu.dedans({
    bureau: function (T) {
      var X, sol = T.H - (T.debout ? 40 : 60), f = mur(T, sol) + r(-5, sol - 80, T.W + 10, 80, '#33698a', 0, 0);
      for (X = 0; X < T.W; X += 38) f += '<path d="M' + X + ' ' + (sol - 80) + 'V' + sol + '" stroke="#2a5874" stroke-width="3"/>';
      f += r(-5, sol - 89, T.W + 10, 11, BOIS3, 0, 2.4) + r(-5, sol, T.W + 10, 90, '#7a4a2d', 0, 2.6);
      return f + (T.debout ? lampe(T.W * 0.5, 22, 220, T.H * 0.6) : lampe(T.W * 0.22, 34, 200, 420) + lampe(T.W * 0.78, 34, 200, 420));
    },
    jeu: function (T) {
      var y = T.H * (T.debout ? 0.7 : 0.72), f = mur(T, y, 1);
      if (T.debout) f += lampe(T.W * 0.5, 150 * T.px, 170, y - 150 * T.px);
      else f += lampe(T.W * 0.5, 118, 250, y - 118) + '<g opacity=".6">' + fenetre(34, 172, Math.min(170, T.W * 0.17), 128) + etagere(T.W - Math.min(196, T.W * 0.2) - 26, 226, Math.min(196, T.W * 0.2)) + etagere(T.W - Math.min(196, T.W * 0.2) - 26, 302, Math.min(196, T.W * 0.2)) + '</g>';
      return f + comptoir(T, y);
    },
    // la fête : les fanions, et le courrier qui s'envole
    fete: function (T) {
      var i, y = T.H * 0.82, f = mur(T, y, 1) + comptoir(T, y), n = T.debout ? 9 : 18, coul = ['#e2574c', '#ffc94d', '#4aa3df', '#5fb878'], haut = 74 * T.px;
      f += '<path d="M-10 ' + haut + 'Q' + T.W / 2 + ' ' + (haut + 60) + ' ' + (T.W + 10) + ' ' + haut + '" fill="none"' + S(2.4) + '/>';
      for (i = 0; i < n; i++) { var x = T.W * (i + 0.2) / n, k = x / T.W, yy = haut + 120 * k * (1 - k), w = T.W / n * 0.6; f += p('M' + x + ' ' + yy + 'h' + w + 'l-' + w / 2 + ' ' + w * 0.95 + 'z', coul[i % 4], 2.4); }
      for (i = 0; i < 12; i++) { var a = O.hasard(i + 1) * T.W, b = T.H * (0.26 + O.hasard(i * 5 + 2) * 0.5); f += '<g transform="translate(' + a + ' ' + b + ') rotate(' + (O.hasard(i * 3) * 60 - 30) + ')">' + r(0, 0, 46, 30, ['#fffaf0', '#f6d9d2', '#d4e6f7'][i % 3], 3, 2.4) + '<path d="M1 2l22 15 22-15" fill="none"' + S(2) + '/></g>'; }
      return f;
    }
  }, '#liste');
})();
