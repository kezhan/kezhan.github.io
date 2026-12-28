/* Derrière les autres écrans de l'aéroport : l'aérogare. Le menu : les portes d'embarquement, devant la grande verrière et le jour qui se lève sur la piste.
 * Pendant une activité, on est dans l'aérogare, devant la vitre. À la fête, on regarde l'avion décoller. Comme dans tout le jeu, des aplats sans contour. */
(function () {
  'use strict';
  var D = window.Dessins, O = Lieu.outils(D.C.encre), pose = O.pose;
  function r(x, y, w, h, f, rx, a) { return O.r(x, y, w, h, f, rx, 0).replace('/>', a ? ' opacity="' + a + '"/>' : '/>'); }
  function p(d, f, a) { return O.p(d, f, 0).replace('/>', a ? ' opacity="' + a + '"/>' : '/>'); }
  function defs(jour) { return '<defs>' + O.degrade('d-ciel', jour ? [[0, '#8fcdf3'], [0.7, '#d6effb'], [1, '#fff0d8']] : [[0, '#6e8fc4'], [0.45, '#d6a9c4'], [0.8, '#ffc59a'], [1, '#ffe0a8']]) + O.degrade('d-carr', [[0, '#d9c9cf'], [1, '#b7a7b8']]) + O.degrade('d-mur', [[0, '#e9edf2'], [1, '#f7f2ea']]) + '</defs>'; }
  function dehors(T, h, jour) {
    var f = r(0, 0, T.W, T.H, 'url(#d-ciel)'), s = T.W * 0.74, m = jour ? '#9db6d6' : '#8d76a8';
    f += O.c(s, h - 34, 60, jour ? '#fff6dc' : '#ffe9b0', 0).replace('/>', ' opacity=".55"/>') + O.c(s, h - 34, 34, '#fff2c4', 0) + p('M0 ' + h + 'V' + (h - 40) + 'L' + T.W * 0.14 + ' ' + (h - 76) + 'L' + T.W * 0.3 + ' ' + (h - 38) + 'L' + T.W * 0.46 + ' ' + (h - 62) + 'L' + T.W * 0.66 + ' ' + (h - 26) + 'L' + T.W * 0.86 + ' ' + (h - 58) + 'L' + T.W + ' ' + (h - 34) + 'V' + h + 'z', m, 0.75);
    return f + r(0, h - 8, T.W, 60, jour ? '#8cb97a' : '#8a8f78') + r(0, h + 16, T.W, T.H, '#6f6a86') + '<path d="M0 ' + (h + 40) + 'H' + T.W + '" stroke="#fff" stroke-width="5" stroke-dasharray="40 30" opacity=".7"/>';
  }
  function verriere(T, y) {      // les montants, et leur reflet sur le sol poli
    var i, n = T.debout ? 3 : 6, f = r(0, 0, T.W, 58 * T.px, '#22405e') + r(0, 58 * T.px, T.W, 6, '#ffc93c'); for (i = 0; i <= n; i++) f += r(T.W * i / n - 5, 58 * T.px, 10, y, '#f3f1ee');
    f += r(0, y - 8, T.W, 16, '#f3f1ee') + r(0, y + 8, T.W, T.H, 'url(#d-carr)'); for (i = 0; i < n; i++) f += p('M' + (T.W * i / n + 14) + ' ' + (y + 8) + 'h' + (T.W / n - 28) + 'l' + (i - n / 2 + 0.5) * 26 + ' ' + (T.H - y) + 'h-' + (T.W / n - 28) + 'z', '#fff', 0.22);
    return f;
  }
  Lieu.dedans({
    hall: function (T) {
      var y = T.H * (T.debout ? 0.86 : 0.82), f = defs() + dehors(T, y - 70) + pose(T.W * 0.03, y - (T.debout ? 190 : 210), T.debout ? 1.2 : 1.7, D.o.avion);
      return f + verriere(T, y);
    },
    jeu: function (T) {      // l'écran de jeu est lui-même une vitre : autour, seulement le mur, le panneau du haut et le sol
      var y = T.H * 0.86, i, f = defs() + r(0, 0, T.W, T.H, 'url(#d-mur)') + r(0, 0, T.W, 58 * T.px, '#22405e') + r(0, 58 * T.px, T.W, 6, '#ffc93c');
      for (i = 1; i < (T.debout ? 3 : 7); i++) f += r(T.W * i / (T.debout ? 3 : 7) - 1.5, 64 * T.px, 3, y, '#cfd6de');
      return f + r(0, y, T.W, 10, '#b9c3cd') + r(0, y + 10, T.W, T.H, 'url(#d-carr)');
    },
    fete: function (T) {
      var h = T.H * 0.8, i, f = defs(1) + dehors(T, h, 1); [[0.12, 0.24, 1], [0.7, 0.17, 1.3], [0.42, 0.36, 0.7]].forEach(function (a) { f += '<g fill="#fff" opacity=".85" transform="translate(' + T.W * a[0] + ' ' + T.H * a[1] + ') scale(' + a[2] + ')"><ellipse cx="40" cy="22" rx="46" ry="13"/><ellipse cx="28" cy="12" rx="20" ry="14"/><ellipse cx="54" cy="8" rx="24" ry="17"/></g>'; });
      for (i = 0; i < 3; i++) f += p('M-20 ' + (T.H * 0.62 + i * 12) + 'Q' + T.W * 0.5 + ' ' + (T.H * 0.5 + i * 12) + ' ' + T.W * 0.8 + ' ' + (T.H * 0.2 + i * 6) + 'l6 5Q' + T.W * 0.52 + ' ' + (T.H * 0.5 + 12 + i * 12) + ' -20 ' + (T.H * 0.62 + 11 + i * 12) + 'z', ['#e8574a', '#ffc93c', '#3d8fd1'][i], 0.85);
      return f + '<g transform="translate(' + T.W * 0.76 + ' ' + (T.H * 0.2 - 62) + ') rotate(-24 50 50) scale(' + (T.debout ? 0.9 : 1.5) + ')">' + D.o.avion + '</g>';
    }
  }, '#portes');
})();
