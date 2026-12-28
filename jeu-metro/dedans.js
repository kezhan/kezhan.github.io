/* Derrière les autres écrans du métro : le quai, et les murs de carrelage. Le menu est le grand plan de la station : une vraie ligne, qui passe par chaque voyage dans l'ordre. */
(function () {
  'use strict';
  var O = Lieu.outils('#3b3350'), S = O.S, r = O.r, l = O.l, c = O.c;
  function carrelage(T, doux) {
    var a = doux ? '#edf4f3' : '#dfe9e8', b = doux ? '#d3e0e1' : '#b9cbce';
    return '<defs>' + O.degrade('d-voute', [[0, '#173a55'], [1, '#2a5d78']]) + O.degrade('d-quai', [[0, '#a39db4'], [1, '#c4bfd2']]) + O.degrade('d-neon', [[0, '#ffffff', 0.85], [1, '#ffffff', 0]]) + '<pattern id="d-car" width="64" height="44" patternUnits="userSpaceOnUse"><rect width="64" height="44" fill="' + a + '"/><path d="M0 0H64M0 22H64M0 0V22M32 22V44" stroke="' + b + '" stroke-width="2.400"/></pattern></defs>' + r(0, 0, T.W, T.H, 'url(#d-car)', 0, 0);
  }
  function neons(T, y) { var s = '', i, n = T.debout ? 2 : 3, L = T.W / n; for (i = 0; i < n; i++) s += '<path d="M' + (L * i + L * 0.2) + ' ' + y + 'h' + L * 0.6 + 'l' + L * 0.16 + ' ' + T.H * 0.4 + 'h-' + L * 0.92 + 'z" fill="url(#d-neon)"/>' + r(L * i + L * 0.2, y - 6, L * 0.6, 10, '#fdfdf2', 5, 2.4); return s; }
  function quai(T, y) {
    var i, f = r(-5, y, T.W + 10, T.H - y + 5, 'url(#d-quai)', 0, 0) + r(-5, y - 10, T.W + 10, 11, '#6b6580', 0, 2.4) + r(-5, y + 9, T.W + 10, 13, '#ffc93c', 0, 0) + '<path d="M0 ' + (y + 15.5) + 'H' + T.W + '" stroke="#e29a12" stroke-width="5" stroke-dasharray="1 9" stroke-linecap="round"/>';
    for (i = -5; i < 14; i++) f += '<path d="M' + (T.W / 2 + (i - 4) * T.W / 8) + ' ' + (y + 24) + 'L' + (T.W / 2 + (i - 4) * T.W / 5) + ' ' + T.H + '" stroke="#8d879c" stroke-width="2" opacity=".6"/>';
    return f;
  }
  function voute(T, y) { return r(-5, -5, T.W + 10, y + 5, 'url(#d-voute)', 0, 0) + r(-5, y - 9, T.W + 10, 10, '#2f6fb8', 0, 2.4); }
  Lieu.dedans({
    reseau: function (T) {
      var haut = 66 * T.px, f = carrelage(T) + voute(T, haut) + neons(T, haut + 16) + quai(T, T.H - (T.debout ? 34 : 46)), b = T.boite('#voyages'), im = T.boites('#voyages .image'), i, d = '', faits = '', q;
      if (!b || !im.length) return f;
      var g = T.debout ? 5 : 9, e = T.debout ? 11 : 14; b.x -= g; b.w += 2 * g; b.y -= g; b.h += 2 * g;
      // le panneau du plan, avec son parc et son fleuve
      f += [0.2, 0.8].map(function (a) { return r(b.x + b.w * a - 8, b.y + b.h - 10, 16, T.H - b.y - b.h, '#27477f', 0, 2.6); }).join('') + r(b.x - 7, b.y - 7, b.w + 14, b.h + 14, '#27477f', 18) + r(b.x, b.y, b.w, b.h, '#fffdf6', 12, 0) +
        '<clipPath id="d-plan"><rect x="' + b.x + '" y="' + b.y + '" width="' + b.w + '" height="' + b.h + '" rx="12"/></clipPath><g clip-path="url(#d-plan)">' + l('M' + (b.x - 30) + ' ' + (b.y + b.h * 0.36) + 'q' + b.w * 0.24 + ' ' + b.h * 0.05 + ' ' + b.w * 0.44 + ' ' + b.h * 0.22 + 't' + b.w * 0.7 + ' ' + b.h * 0.1, '#dcf0f8', T.debout ? 40 : 58) + O.el(b.x + b.w * 0.86, b.y + b.h * 0.12, b.w * 0.13, b.h * 0.15, '#e5f4dc', 0) + O.el(b.x + b.w * 0.12, b.y + b.h * 0.92, b.w * 0.12, b.h * 0.12, '#e5f4dc', 0) + '</g>';
      // la ligne : tout droit dans une rangée, et par le couloir entre deux rangées, avec des angles à 45°
      im = im.map(function (x) { return { x: x.x + x.w / 2, y: x.y + x.h / 2, h: x.h }; });
      var bt = T.boites('#voyages .mission'), a = 15;
      im.forEach(function (x, i) {
        if (!i) { d += 'M' + (b.x + 4) + ' ' + x.y + 'H' + x.x; return; }
        var av = im[i - 1]; if (Math.abs(av.y - x.y) < 12) { d += 'L' + x.x + ' ' + x.y; return; }
        var dr = Math.min(b.x + b.w - e / 2 - 1, bt[i - 1].x + bt[i - 1].w - 2), ga = Math.max(b.x + e / 2 + 1, bt[i].x + 2), m = (bt[i - 1].y + bt[i - 1].h + bt[i].y) / 2;
        d += 'H' + (dr - a) + 'L' + dr + ' ' + (av.y + a) + 'V' + (m - a) + 'L' + (dr - a) + ' ' + m + 'H' + (ga + a) + 'L' + ga + ' ' + (m + a) + 'V' + (x.y - a) + 'L' + (ga + a) + ' ' + x.y + 'H' + x.x;
      });
      return f + l(d, { 7: '#2f86d6', 9: '#8a63c4' }[T.serie] || '#e5484d', e);
    },
    jeu: function (T) { var y = T.H * (T.debout ? 0.76 : 0.78), h = 62 * T.px; return carrelage(T, 1) + voute(T, h) + neons(T, h + 16) + r(-5, y - 74, T.W + 10, 17, '#7fb2dd', 0, 0) + quai(T, y); },
    // la fête : la rame arrive au terminus, tout le monde est à la fenêtre
    fete: function (T) { var y = T.H * 0.84, h = 62 * T.px, k = T.debout ? 0.86 : 1.35; return carrelage(T, 1) + voute(T, h) + neons(T, h + 16) + r(-5, y - 26, T.W + 10, 26, '#3f3950', 0, 0) + O.pose(T.W * (T.debout ? 0.06 : 0.12), y - 222 * k, k, window.AccueilMetro.rame()) + quai(T, y); }
  }, '#voyages');
})();
