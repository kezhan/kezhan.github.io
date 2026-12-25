// Le microscope magique : tout ce qu'on voit dans l'oculaire, dessiné au canvas.
//   Vues.peindre(ctx, id, R, t)          : une image ronde (rayon R en pixels, centre à l'origine)
//   Vues.bete(ctx, id, x, y, l, angle, t): un habitant long de l pixels
//   Vues.monde(ctx, 'feuille'|'mare', champ, R, t, touches) : la vue continue, champ = largeur visible en micromètres
//   Vues.lame(ctx, 'oignon'|…, champ, R) : une préparation, à l'échelle, telle que la montre un objectif
// Toutes les longueurs des mondes sont en micromètres (1 µm = un millième de millimètre) : les tailles relatives sont les vraies.
(function (racine) {
  'use strict';
  var PI2 = Math.PI * 2, sin = Math.sin, cos = Math.cos, abs = Math.abs, min = Math.min, max = Math.max;
  function h(a, b, k) { var x = sin(a * 127.1 + b * 311.7 + (k || 0) * 74.7 + 3.3) * 43758.5453; return x - Math.floor(x); }   // hasard toujours pareil
  function borne(x, a, b) { return x < a ? a : x > b ? b : x; }
  function trace(c, p) {   // courbe fermée douce passant près des points
    var n = p.length, i, a = p[n - 1], b = p[0];
    c.beginPath(); c.moveTo((a[0] + b[0]) / 2, (a[1] + b[1]) / 2);
    for (i = 0; i < n; i++) { a = p[i]; b = p[(i + 1) % n]; c.quadraticCurveTo(a[0], a[1], (a[0] + b[0]) / 2, (a[1] + b[1]) / 2); }
    c.closePath();
  }
  function poly(c, p) { c.beginPath(); c.moveTo(p[0][0], p[0][1]); for (var i = 1; i < p.length; i++) c.lineTo(p[i][0], p[i][1]); c.closePath(); }
  function rond(c, x, y, r, f) { c.beginPath(); c.arc(x, y, r, 0, PI2); if (f) { c.fillStyle = f; c.fill(); } }
  function ov(c, x, y, a, b, r, f) { c.beginPath(); c.ellipse(x, y, a, b, r || 0, 0, PI2); if (f) { c.fillStyle = f; c.fill(); } }
  function trait(c, col, w) { c.strokeStyle = col; c.lineWidth = w; c.stroke(); }
  function ligne(c, x1, y1, x2, y2, col, w) { c.beginPath(); c.moveTo(x1, y1); c.lineTo(x2, y2); trait(c, col, w); }
  function rad(c, x, y, r0, r1, l) { var g = c.createRadialGradient(x, y, r0, x, y, r1); l.forEach(function (s, i) { g.addColorStop(i / (l.length - 1), s); }); return g; }
  function lin(c, x0, y0, x1, y1, l) { var g = c.createLinearGradient(x0, y0, x1, y1); l.forEach(function (s, i) { g.addColorStop(i / (l.length - 1), s); }); return g; }
  function cils(c, p, l, t, col, w, de, a) {   // une frange de cils qui ondule sur un contour
    var n = p.length, i, q, r, dx, dy, d, o; c.beginPath();
    for (i = de || 0; i < (a || n); i++) {
      q = p[i % n]; r = p[(i + 1) % n]; dx = r[0] - q[0]; dy = r[1] - q[1]; d = Math.hypot(dx, dy) || 1; o = sin(t * 7 - i * 0.7) * 0.5 - 0.35;
      c.moveTo(q[0], q[1]); c.lineTo(q[0] + (dy / d + o * dx / d) * l, q[1] + (-dx / d + o * dy / d) * l);
    }
    trait(c, col, w);
  }

  /* ═════════════ LES HABITANTS (longueur 1, tête vers la droite) ═════════════ */
  var B = {};
  B.paramecie = function (c, t) {
    var p = [], i, a, x, w, n = 64;
    for (i = 0; i < n; i++) { a = i / n * PI2; x = 0.47 * cos(a); w = 0.125 + 0.03 * cos((x + 0.12) * 5) - 0.02 * x; p.push([x, w * sin(a) * (1 + 0.12 * cos(a) * cos(a)) + 0.025 * sin(x * 5)]); }
    cils(c, p, 0.034, t, 'rgba(66,110,120,.75)', 0.005);
    trace(c, p); c.fillStyle = lin(c, 0, -0.15, 0, 0.16, ['#f6fbe6', '#cfe6c4', '#a9cdb8']); c.fill();
    c.save(); c.clip();
    for (i = 0; i < 42; i++) rond(c, (h(i, 1) - 0.5) * 0.9, (h(i, 2) - 0.5) * 0.26, 0.004 + h(i, 3) * 0.006, 'rgba(70,110,90,.35)');
    [[-0.27, 0.03, 0.036], [-0.18, -0.06, 0.03], [0.13, -0.075, 0.03], [-0.33, -0.03, 0.026], [0.02, 0.09, 0.028]].forEach(function (v) { rond(c, v[0], v[1], v[2], '#b98a4a'); rond(c, v[0], v[1], v[2] * 0.62, '#d9b877'); });
    c.restore();
    // le sillon qui mène à la bouche
    c.beginPath(); c.moveTo(0.4, 0.075); c.quadraticCurveTo(0.18, 0.16, 0.03, 0.035); c.quadraticCurveTo(0.17, 0.09, 0.38, 0.02); c.closePath(); c.fillStyle = 'rgba(72,120,116,.42)'; c.fill();
    ov(c, -0.05, -0.02, 0.085, 0.05, -0.25, '#7d6bb0'); ov(c, -0.065, -0.035, 0.05, 0.025, -0.25, '#a596d2'); rond(c, 0.035, 0.012, 0.016, '#594a8c');
    [[0.27, -0.05], [-0.3, 0.055]].forEach(function (v, k) {
      var g = 0.6 + 0.4 * sin(t * 1.6 + k * 3.1), j; for (j = 0; j < 7; j++) ligne(c, v[0], v[1], v[0] + cos(j * PI2 / 7) * 0.055, v[1] + sin(j * PI2 / 7) * 0.045, 'rgba(255,255,255,.85)', 0.008);
      rond(c, v[0], v[1], 0.014 + 0.014 * g, '#fff');
    });
    trace(c, p); trait(c, '#4d8078', 0.011);
  };
  B.amibe = function (c, t) {
    var p = [], i, a, r, n = 60, L = [[0.1, 1], [1.1, 0.75], [2.1, 0.55], [3.0, 0.85], [4.1, 0.7], [5.2, 0.6]];
    for (i = 0; i < n; i++) {
      a = i / n * PI2; r = 0.2;
      L.forEach(function (l, k) { var d = abs(((a - l[0] + Math.PI + PI2 + 0.12 * sin(t * 0.5 + k)) % PI2) - Math.PI); r += 0.27 * l[1] * (0.82 + 0.18 * sin(t * 0.7 + k * 1.9)) * Math.exp(-d * d * 11); });
      p.push([cos(a) * r, sin(a) * r * 0.86]);
    }
    trace(c, p); c.fillStyle = rad(c, 0, 0, 0.04, 0.5, ['#d8d3bb', '#dfe5cd', '#eef6e6']); c.fill();
    c.save(); c.clip();
    for (i = 0; i < 90; i++) { a = h(i, 4) * PI2; r = Math.sqrt(h(i, 5)) * 0.33; rond(c, cos(a) * r + 0.008 * sin(t + i), sin(a) * r * 0.86, 0.005 + 0.009 * h(i, 6), i % 5 ? 'rgba(110,104,72,.45)' : 'rgba(90,150,60,.65)'); }
    c.restore();
    rond(c, -0.07, 0.03, 0.068, '#8d7bbd'); rond(c, -0.08, 0.02, 0.036, '#b5a8d8');
    rond(c, 0.12, -0.05, 0.05, 'rgba(255,255,255,.9)'); trait(c, '#9fbcae', 0.006);
    [[0.05, 0.12, 0.035], [-0.17, -0.06, 0.03]].forEach(function (v) { rond(c, v[0], v[1], v[2], '#8fae5a'); trait(c, '#5f7d3a', 0.006); });
    trace(c, p); trait(c, '#7f9a80', 0.011);
  };
  B.rotifere = function (c, t) {
    var i, k, g = lin(c, 0, -0.14, 0, 0.14, ['#fdf6df', '#eedcae', '#d5b47a']);
    // le pied, qui rentre et sort, et ses deux orteils
    [[-0.27, 0.05], [-0.35, 0.036], [-0.42, 0.024]].forEach(function (s) { c.beginPath(); c.roundRect(s[0] - 0.05, -s[1], 0.12, s[1] * 2, 0.02); c.fillStyle = g; c.fill(); trait(c, '#8a6a38', 0.007); });
    c.beginPath(); c.moveTo(-0.46, -0.012); c.lineTo(-0.5, -0.04); c.moveTo(-0.46, 0.012); c.lineTo(-0.5, 0.04); trait(c, '#8a6a38', 0.012);
    c.beginPath(); c.moveTo(-0.24, -0.05); c.bezierCurveTo(-0.16, -0.17, 0.1, -0.17, 0.27, -0.085); c.lineTo(0.27, 0.085); c.bezierCurveTo(0.1, 0.17, -0.16, 0.17, -0.24, 0.05); c.closePath(); c.fillStyle = g; c.fill(); trait(c, '#8a6a38', 0.01);
    ov(c, -0.05, 0.02, 0.13, 0.068, 0.05, '#a9b254'); ov(c, -0.07, 0.01, 0.07, 0.035, 0.05, '#c9cf7a'); ov(c, -0.13, -0.07, 0.05, 0.034, 0, 'rgba(255,255,255,.6)');
    // les mâchoires
    var o = 0.012 * (1 + sin(t * 6)); ov(c, 0.14, -0.02 - o, 0.036, 0.018, 0.3, '#7a5128'); ov(c, 0.14, 0.02 + o, 0.036, 0.018, -0.3, '#7a5128');
    // les deux roues de cils
    [-1, 1].forEach(function (s) {
      c.beginPath(); c.moveTo(0.25, s * 0.02); c.quadraticCurveTo(0.31, s * 0.03, 0.34, s * 0.02); c.lineTo(0.34, s * 0.16); c.quadraticCurveTo(0.29, s * 0.13, 0.25, s * 0.085); c.closePath(); c.fillStyle = '#f3e3b8'; c.fill(); trait(c, '#8a6a38', 0.008);
      c.beginPath(); for (i = 0; i < 15; i++) { k = i / 14; var y = s * (0.005 + 0.175 * k), l = 0.05 + 0.05 * sin(k * Math.PI) + 0.022 * sin(t * 11 - i * 1.1); c.moveTo(0.345, y); c.lineTo(0.345 + l, y + 0.014 * sin(t * 11 - i * 1.1)); } trait(c, 'rgba(120,88,40,.85)', 0.006);
      ov(c, 0.345, s * 0.09, 0.014, 0.088, 0, '#fff4d2'); trait(c, '#8a6a38', 0.006);
      rond(c, 0.245, s * 0.032, 0.013, '#d2402f');
    });
  };
  B.vorticelle = function (c, t) {
    // la tige se tend, puis se replie d'un coup comme un ressort
    var ph = (t % 7) / 7, e = ph > 0.8 && ph < 0.94 ? sin((ph - 0.8) / 0.14 * Math.PI) : 0, L = 0.62 * (1 - 0.55 * e), i, k;
    c.save(); c.translate(-0.5, 0); c.beginPath(); c.moveTo(0, 0);
    for (i = 1; i <= 40; i++) { k = i / 40; c.lineTo(k * L, sin(k * 22) * (0.012 + 0.035 * e)); } trait(c, '#6d9488', 0.02); trait(c, '#cfe6da', 0.008);
    c.translate(L, 0); c.scale(1 - 0.12 * e, 1 - 0.12 * e);
    c.beginPath(); c.moveTo(0, 0); c.bezierCurveTo(0.04, -0.17, 0.2, -0.12, 0.29, -0.185); c.quadraticCurveTo(0.34, 0, 0.29, 0.185); c.bezierCurveTo(0.2, 0.12, 0.04, 0.17, 0, 0); c.closePath();
    c.fillStyle = lin(c, 0, 0, 0.32, 0, ['#a9cfbf', '#e2f3e4', '#f7fbea']); c.fill(); trait(c, '#4f8578', 0.011);
    c.beginPath(); c.moveTo(0.12, -0.07); c.bezierCurveTo(0.2, -0.05, 0.2, 0.05, 0.12, 0.07); trait(c, '#8674b8', 0.03);
    rond(c, 0.215, -0.05, 0.026, '#fff'); [[0.1, 0], [0.2, 0.08], [0.24, 0.02]].forEach(function (v) { rond(c, v[0], v[1], 0.018, '#c29a58'); });
    c.beginPath(); for (i = 0; i <= 16; i++) { k = i / 16 * 2 - 1; var y = k * 0.18, w = sin(t * 10 - i * 0.9) * (e ? 0 : 1); c.moveTo(0.31 - 0.02 * k * k, y); c.lineTo(0.37 + 0.014 * w - 0.03 * e, y * 1.12 + 0.02 * w); } trait(c, 'rgba(70,115,105,.85)', 0.007);
    ov(c, 0.303, 0, 0.022, 0.186, 0, '#e9f6e6'); trait(c, '#4f8578', 0.008); c.restore();
  };
  B.daphnie = function (c, t) {
    var bat = sin(t * 5), i, a;
    c.save(); c.translate(0.02, 0); c.rotate(-0.12);
    // les deux grandes antennes qui font nager
    [[1, 1], [-1, 0.8]].forEach(function (s, k) {
      c.save(); c.translate(0.26, -0.06 + 0.02 * k); c.rotate((k ? 0.55 : 0) - 1.25 + 0.25 * bat); c.globalAlpha = k ? 0.6 : 1;
      c.beginPath(); c.moveTo(0, 0); c.lineTo(0.13, 0); c.lineTo(0.27, -0.06); c.moveTo(0.13, 0); c.lineTo(0.28, 0.035);
      trait(c, '#b98f57', 0.02);
      c.beginPath(); for (i = 0; i < 4; i++) { c.moveTo(0.18 + i * 0.03, -0.022 - i * 0.013); c.lineTo(0.27 + i * 0.03, -0.055 - i * 0.03); c.moveTo(0.18 + i * 0.033, 0.012 + i * 0.008); c.lineTo(0.28 + i * 0.03, 0.05 + i * 0.013); } trait(c, '#c9a873', 0.007);
      c.restore();
    });
    // la carapace transparente et son épine
    c.beginPath(); c.moveTo(0.2, -0.13); c.bezierCurveTo(0.02, -0.29, -0.25, -0.22, -0.33, -0.05); c.lineTo(-0.52, 0.015); c.lineTo(-0.32, 0.03); c.bezierCurveTo(-0.24, 0.22, 0.02, 0.26, 0.19, 0.1); c.closePath();
    c.fillStyle = 'rgba(247,232,196,.86)'; c.fill(); trait(c, '#a87f45', 0.012);
    // la tête et son petit bec
    c.beginPath(); c.moveTo(0.17, -0.14); c.bezierCurveTo(0.29, -0.17, 0.41, -0.1, 0.41, 0); c.bezierCurveTo(0.41, 0.06, 0.36, 0.07, 0.31, 0.11); c.bezierCurveTo(0.29, 0.08, 0.23, 0.08, 0.17, 0.1); c.closePath(); c.fillStyle = '#f6e6bf'; c.fill(); trait(c, '#a87f45', 0.012);
    // l'intestin, les œufs, le cœur, les pattes
    c.beginPath(); c.moveTo(0.33, 0.045); c.bezierCurveTo(0.27, -0.07, 0.1, -0.07, -0.02, -0.02); c.bezierCurveTo(-0.14, 0.03, -0.2, 0.1, -0.26, 0.06); trait(c, '#6f9440', 0.04);
    [[-0.05, -0.145], [-0.13, -0.13], [-0.2, -0.09], [-0.1, -0.08]].forEach(function (v) { rond(c, v[0], v[1], 0.037, '#d8a24a'); trait(c, '#a5722a', 0.006); rond(c, v[0] - 0.01, v[1] - 0.012, 0.012, '#f3d592'); });
    ov(c, 0.075, -0.135, 0.032 + 0.006 * sin(t * 14), 0.025, 0, '#e2694f');
    c.beginPath(); for (i = 0; i < 5; i++) { a = 0.04 * sin(t * 8 + i); c.moveTo(0.1 - i * 0.06, 0.04 + i * 0.008); c.quadraticCurveTo(0.09 - i * 0.06, 0.1, 0.05 - i * 0.055 + a, 0.155); } trait(c, '#b98f57', 0.016);
    rond(c, 0.34, -0.035, 0.046, '#1d1a22'); rond(c, 0.355, -0.05, 0.014, '#fff');
    c.restore();
  };
  B.cyclope = function (c, t) {
    var i, s, b = sin(t * 4) * 0.05;
    [-1, 1].forEach(function (k) {
      c.beginPath(); c.moveTo(0.36, k * 0.05); c.quadraticCurveTo(0.36, k * 0.24, 0.12 + b, k * 0.33); trait(c, '#a56f3c', 0.018);
      c.beginPath(); for (i = 0; i < 6; i++) { s = i / 6; c.moveTo(0.355 - s * s * 0.2, k * (0.12 + s * 0.2)); c.lineTo(0.38 - s * s * 0.2, k * (0.16 + s * 0.21)); } trait(c, '#a56f3c', 0.006);
      c.beginPath(); c.moveTo(0.34, k * 0.06); c.lineTo(0.42, k * 0.13); trait(c, '#a56f3c', 0.012);
      ov(c, -0.15, k * 0.12, 0.115, 0.055, k * 0.35, '#8fa05a'); trait(c, '#5f6d33', 0.007);
      for (i = 0; i < 8; i++) rond(c, -0.22 + (i % 4) * 0.045, k * (0.105 + Math.floor(i / 4) * 0.045 - (i % 4) * 0.009), 0.016, '#b9c77e');
      c.beginPath(); c.moveTo(-0.32, k * 0.02); c.lineTo(-0.38, k * 0.035); c.lineTo(-0.5, k * 0.075); c.moveTo(-0.38, k * 0.03); c.lineTo(-0.5, k * 0.02); trait(c, '#a56f3c', 0.009);
    });
    c.beginPath(); c.moveTo(0.42, 0); c.bezierCurveTo(0.4, -0.13, 0.1, -0.16, -0.05, -0.06); c.lineTo(-0.34, -0.026); c.lineTo(-0.34, 0.026); c.lineTo(-0.05, 0.06); c.bezierCurveTo(0.1, 0.16, 0.4, 0.13, 0.42, 0); c.closePath();
    c.fillStyle = lin(c, 0, -0.13, 0, 0.13, ['#f3d6a4', '#e2ae6a', '#c98d4b']); c.fill(); trait(c, '#8c5a2b', 0.011);
    [[0.17, 0.118], [0.09, 0.104], [0.02, 0.083], [-0.05, 0.058], [-0.13, 0.046], [-0.2, 0.038], [-0.27, 0.032]].forEach(function (v) { c.beginPath(); c.moveTo(v[0], -v[1]); c.quadraticCurveTo(v[0] - 0.025, 0, v[0], v[1]); trait(c, 'rgba(140,90,43,.7)', 0.007); });
    ov(c, 0.13, 0, 0.13, 0.03, 0, 'rgba(120,132,60,.55)');
    rond(c, 0.36, 0, 0.026, '#c22f25'); rond(c, 0.367, -0.008, 0.008, '#ffb3a6');
  };
  B.hydre = function (c, t) {
    var i, k, a;
    for (i = 0; i < 7; i++) {
      a = (i - 3) * 0.36; c.beginPath(); c.moveTo(0.08, 0.02 * (i - 3) * 0.5);
      for (k = 1; k <= 12; k++) { var u = k / 12; c.lineTo(0.08 + cos(a) * u * 0.4 + 0.012 * sin(u * 9 + t + i), sin(a) * u * 0.42 + 0.035 * u * sin(u * 6 + t * 0.9 + i * 1.7)); }
      trait(c, '#4d7f33', 0.024); trait(c, '#b0d583', 0.015);
      for (k = 2; k < 12; k += 2) { u = k / 12; rond(c, 0.08 + cos(a) * u * 0.4 + 0.012 * sin(u * 9 + t + i), sin(a) * u * 0.42 + 0.035 * u * sin(u * 6 + t * 0.9 + i * 1.7), 0.011, '#6f9f49'); }
    }
    c.beginPath(); c.moveTo(-0.5, -0.045); c.quadraticCurveTo(-0.42, -0.028, -0.3, -0.036 + 0.01 * sin(t)); c.bezierCurveTo(-0.15, -0.055, 0, -0.06, 0.09, -0.042); c.quadraticCurveTo(0.15, 0, 0.09, 0.042); c.bezierCurveTo(0, 0.06, -0.15, 0.055, -0.3, 0.036); c.quadraticCurveTo(-0.42, 0.028, -0.5, 0.045); c.closePath();
    c.fillStyle = lin(c, 0, -0.06, 0, 0.06, ['#c9e79d', '#92c062', '#6d9d45']); c.fill(); trait(c, '#4d7f33', 0.01);
    c.beginPath(); c.moveTo(-0.4, 0); c.lineTo(0.07, 0); trait(c, 'rgba(255,255,220,.45)', 0.03);
    c.beginPath(); c.moveTo(-0.17, 0.045); c.quadraticCurveTo(-0.15, 0.13, -0.07, 0.15); trait(c, '#4d7f33', 0.052); trait(c, '#a5d075', 0.036);
  };
  B.euglene = function (c, t) {
    var i, p = [], n = 40, a, x;
    c.beginPath(); c.moveTo(0.27, 0); for (i = 1; i <= 20; i++) c.lineTo(0.27 + i * 0.0115, 0.035 * (i / 20) * sin(i * 0.65 - t * 8) * 1.4); trait(c, '#5d8a3b', 0.011);
    for (i = 0; i < n; i++) { a = i / n * PI2; x = cos(a); p.push([-0.1 + 0.4 * x, sin(a) * (0.088 + 0.02 * x) * (x < -0.6 ? 1 - (abs(x) - 0.6) * 1.6 : 1) + 0.012 * sin(x * 3 + t * 1.5)]); }
    trace(c, p); c.fillStyle = lin(c, 0, -0.1, 0, 0.1, ['#e2f3b4', '#bfe07b', '#9cc957']); c.fill(); c.save(); c.clip();
    for (i = 0; i < 13; i++) { ov(c, -0.37 + (i % 7) * 0.078 + 0.02 * h(i, 1), (i < 7 ? -0.035 : 0.04) + 0.02 * (h(i, 2) - 0.5), 0.037, 0.022, h(i, 3) * 3, '#4f9a34'); ov(c, -0.375 + (i % 7) * 0.078 + 0.02 * h(i, 1), (i < 7 ? -0.04 : 0.035) + 0.02 * (h(i, 2) - 0.5), 0.018, 0.009, h(i, 3) * 3, '#7cc256'); }
    c.restore(); rond(c, -0.09, 0.002, 0.043, '#8d7bbd'); rond(c, -0.095, -0.003, 0.02, '#b9acdc');
    trace(c, p); trait(c, '#4b7f2f', 0.01); rond(c, 0.215, -0.02, 0.026, '#d9331f'); rond(c, 0.21, -0.026, 0.009, '#ff9c86');
  };
  B.diatomee = function (c) {
    var i, x, w; function f() { c.beginPath(); c.moveTo(-0.5, 0); c.bezierCurveTo(-0.28, -0.17, 0.28, -0.17, 0.5, 0); c.bezierCurveTo(0.28, 0.17, -0.28, 0.17, -0.5, 0); c.closePath(); }
    f(); c.fillStyle = lin(c, 0, -0.14, 0, 0.14, ['#fff3c9', '#eec565', '#c68f2e']); c.fill();
    c.save(); c.clip(); ov(c, -0.02, -0.062, 0.33, 0.036, 0, 'rgba(150,98,20,.6)'); ov(c, -0.02, 0.062, 0.33, 0.036, 0, 'rgba(150,98,20,.6)');
    c.beginPath(); for (i = -23; i <= 23; i++) { x = i * 0.0205; w = 0.15; c.moveTo(x, -w); c.lineTo(x * 0.93, -0.026); c.moveTo(x, w); c.lineTo(x * 0.93, 0.026); } trait(c, 'rgba(96,62,14,.62)', 0.0055); c.restore();
    c.beginPath(); c.moveTo(-0.45, 0); c.lineTo(-0.035, 0); c.moveTo(0.035, 0); c.lineTo(0.45, 0); trait(c, '#6b4614', 0.009); rond(c, 0, 0, 0.022, '#fff6d6'); trait(c, '#6b4614', 0.006);
    f(); trait(c, '#7c5417', 0.014);
  };
  B.closterie = function (c) {
    function f() { c.beginPath(); c.moveTo(-0.5, 0.17); c.bezierCurveTo(-0.3, -0.2, 0.3, -0.2, 0.5, 0.17); c.bezierCurveTo(0.24, 0.02, -0.24, 0.02, -0.5, 0.17); c.closePath(); }
    f(); c.fillStyle = '#e4f5c4'; c.fill(); c.save(); c.clip();
    [-1, 1].forEach(function (s) {
      c.beginPath(); c.moveTo(s * 0.035, -0.12); c.bezierCurveTo(s * 0.2, -0.12, s * 0.34, -0.04, s * 0.42, 0.1); c.bezierCurveTo(s * 0.3, 0.03, s * 0.15, 0.03, s * 0.035, 0.04); c.closePath(); c.fillStyle = '#4fa03a'; c.fill();
      c.beginPath(); c.moveTo(s * 0.04, -0.045); c.quadraticCurveTo(s * 0.24, -0.04, s * 0.4, 0.075); trait(c, '#86cc5c', 0.012);
      [0.1, 0.19, 0.28].forEach(function (x) { rond(c, s * x, -0.05 + x * x * 0.7, 0.014, '#c9ee9d'); });
      rond(c, s * 0.455, 0.125, 0.012, '#8a5a2b');
    });
    rond(c, 0, -0.045, 0.028, '#8d7bbd'); c.restore(); f(); trait(c, '#3d7d2c', 0.011);
  };
  B.tardigrade = function (c, t) {
    var i, a;
    [-0.27, -0.08, 0.1, 0.27].forEach(function (x, k) {
      a = 0.14 * sin(t * 2.4 + k * 1.7); c.save(); c.translate(x, 0.1); c.rotate(a + (k === 0 ? 0.5 : 0)); c.beginPath(); c.roundRect(-0.045, -0.03, 0.09, 0.15, 0.04); c.fillStyle = '#d29a63'; c.fill(); trait(c, '#7d4c22', 0.01);
      c.beginPath(); for (i = -1; i <= 1; i++) { c.moveTo(i * 0.022, 0.115); c.quadraticCurveTo(i * 0.028, 0.14, i * 0.028 + 0.016, 0.152); } trait(c, '#5b3414', 0.009); c.restore();
    });
    c.beginPath(); c.moveTo(-0.4, 0.07); c.bezierCurveTo(-0.44, -0.12, -0.2, -0.19, 0.05, -0.17); c.bezierCurveTo(0.22, -0.16, 0.36, -0.13, 0.44, -0.05); c.bezierCurveTo(0.49, 0, 0.46, 0.06, 0.41, 0.07); c.bezierCurveTo(0.2, 0.15, -0.2, 0.17, -0.4, 0.07); c.closePath();
    c.fillStyle = lin(c, 0, -0.18, 0, 0.15, ['#f6d9ae', '#e2b07a', '#c98a50']); c.fill(); trait(c, '#7d4c22', 0.012);
    [[-0.22, 0.05], [-0.03, 0.055], [0.15, 0.05], [0.31, 0.04]].forEach(function (v) { c.beginPath(); c.moveTo(v[0], -0.155 + abs(v[0]) * 0.13); c.quadraticCurveTo(v[0] - v[1], 0, v[0], 0.12); trait(c, 'rgba(125,76,34,.55)', 0.009); });
    ov(c, 0.455, 0.015, 0.02, 0.034, 0, '#a8693a'); trait(c, '#7d4c22', 0.007); rond(c, 0.37, -0.045, 0.014, '#2a1a10');
  };
  // un filament de spirogyre : cellules bout à bout, chacune avec son ruban vert en spirale (largeur 1, centré, long de 2·n longueurs)
  function spirogyre(c, x0, x1) {
    var L = 3.1, i, k, x, i0 = Math.floor(x0 / L), i1 = Math.ceil(x1 / L);
    c.fillStyle = 'rgba(222,244,205,.9)'; c.fillRect(x0, -0.5, x1 - x0, 1);
    for (i = i0; i < i1; i++) {
      x = i * L; c.beginPath(); for (k = 0; k <= 48; k++) { var u = k / 48; c[k ? 'lineTo' : 'moveTo'](x + 0.12 + u * (L - 0.24), 0.34 * sin(u * PI2 * 2.5 + i)); } trait(c, '#3f8f33', 0.2); trait(c, '#6cbd4f', 0.09);
      for (k = 0; k < 11; k++) { u = (k + 0.5) / 11; rond(c, x + 0.12 + u * (L - 0.24), 0.34 * sin(u * PI2 * 2.5 + i), 0.055, '#d7f2a8'); }
      rond(c, x + L / 2, 0, 0.14, '#8d7bbd'); rond(c, x + L / 2 - 0.03, -0.03, 0.06, '#beb2e0'); ligne(c, x, -0.5, x, 0.5, '#6f9e58', 0.09);
    }
    ligne(c, x0, -0.5, x1, -0.5, '#6f9e58', 0.075); ligne(c, x0, 0.5, x1, 0.5, '#6f9e58', 0.075);
  }
  B.spirogyre = function (c) { c.save(); c.scale(0.16, 0.16); spirogyre(c, -3.1, 3.1); c.restore(); };
  function bete(c, id, x, y, l, a, t) { c.save(); c.translate(x, y); c.rotate(a || 0); c.scale(l, l); c.lineCap = c.lineJoin = 'round'; B[id](c, t || 0); c.restore(); }

  /* ═════════════ LES VUES RONDES (rayon 1) ═════════════ */
  function fondClair(c, l) { c.fillStyle = rad(c, -0.2, -0.25, 0.1, 1.35, l || ['#fbfff2', '#dff2e2', '#a9d3c6']); c.fillRect(-1.1, -1.1, 2.2, 2.2); }
  function fondNuit(c, l) { c.fillStyle = rad(c, 0, 0, 0.1, 1.3, l || ['#1f5b82', '#123a5c', '#0a2038']); c.fillRect(-1.1, -1.1, 2.2, 2.2); }
  function poussieres(c, n, col) { for (var i = 0; i < n; i++) rond(c, h(i, 11) * 2.2 - 1.1, h(i, 12) * 2.2 - 1.1, 0.006 + h(i, 13) * 0.012, col || 'rgba(90,140,120,.3)'); }

  function flocon(c, n, g, col) {   // un cristal de neige à n branches (le vrai en a 6), g = sa famille
    var k, j, l, s, a = PI2 / n, P = [
      { b: [[0.34, 0.26], [0.5, 0.3], [0.66, 0.2], [0.8, 0.11]], r: 0.2, bout: 0.93, w: 0.045 },
      { b: [[0.42, 0.18], [0.7, 0.24]], r: 0.3, bout: 0.92, w: 0.07 },
      { b: [[0.3, 0.12], [0.44, 0.2], [0.57, 0.26], [0.69, 0.2], [0.8, 0.12]], r: 0.15, bout: 0.95, w: 0.036 }][g % 3];
    c.lineCap = 'round'; c.lineJoin = 'round';
    for (var passe = 0; passe < 2; passe++) {
      c.strokeStyle = passe ? '#fff' : (col || '#7fc4ee');
      for (k = 0; k < n; k++) {
        c.save(); c.rotate(k * a - Math.PI / 2); c.lineWidth = P.w + (passe ? 0 : 0.035);
        c.beginPath(); c.moveTo(0, 0); c.lineTo(P.bout, 0);
        for (j = 0; j < P.b.length; j++) for (s = -1; s <= 1; s += 2) { l = P.b[j][1] * min(1, 6 / n + 0.08); c.moveTo(P.b[j][0], 0); c.lineTo(P.b[j][0] + l * cos(a > 1.2 ? 1.047 : a), s * l * sin(a > 1.2 ? 1.047 : a)); }
        c.stroke(); if (g % 3 === 1) { c.beginPath(); for (j = 0; j < 6; j++) c.lineTo(P.bout + 0.075 * cos(j * PI2 / 6), 0.075 * sin(j * PI2 / 6)); c.closePath(); c.fillStyle = passe ? '#fff' : (col || '#7fc4ee'); c.fill(); if (!passe) c.stroke(); }
        c.restore();
      }
      c.lineWidth = P.w + (passe ? 0 : 0.035); c.beginPath(); for (k = 0; k < n; k++) c.lineTo(P.r * cos(k * a - Math.PI / 2), P.r * sin(k * a - Math.PI / 2)); c.closePath(); if (passe) { c.fillStyle = 'rgba(200,235,255,.85)'; c.fill(); } c.stroke();
    }
    c.beginPath(); for (k = 0; k < n; k++) c.lineTo(P.r * 0.5 * cos(k * a - Math.PI / 2), P.r * 0.5 * sin(k * a - Math.PI / 2)); c.closePath(); trait(c, '#8accf0', 0.018);
  }
  function cube(c, x, y, s, a, l) {   // un cube transparent, vu de trois quarts
    c.save(); c.translate(x, y); c.rotate(a); c.scale(s, s); c.lineJoin = 'round'; var e = 0.866, L = l || ['#f7fdff', '#bfe3f4', '#86bfdf'];
    poly(c, [[0, -1], [e, -0.5], [0, 0], [-e, -0.5]]); c.fillStyle = L[0]; c.fill();
    poly(c, [[-e, -0.5], [0, 0], [0, 1], [-e, 0.5]]); c.fillStyle = L[1]; c.fill();
    poly(c, [[e, -0.5], [0, 0], [0, 1], [e, 0.5]]); c.fillStyle = L[2]; c.fill();
    c.globalAlpha = 0.55; poly(c, [[0, -0.72], [e * 0.6, -0.47], [0, -0.22], [-e * 0.6, -0.47]]); trait(c, '#fff', 0.05); poly(c, [[-e * 0.78, -0.27], [-0.13, 0.1], [-0.13, 0.75], [-e * 0.78, 0.37]]); trait(c, '#fff', 0.045); c.globalAlpha = 1;
    poly(c, [[0, -1], [e, -0.5], [e, 0.5], [0, 1], [-e, 0.5], [-e, -0.5]]); trait(c, '#fff', 0.07); c.beginPath(); c.moveTo(-e, -0.5); c.lineTo(0, 0); c.lineTo(e, -0.5); c.moveTo(0, 0); c.lineTo(0, 1); trait(c, '#fff', 0.06); c.restore();
  }
  function cristalSucre(c, x, y, s, a) {   // prisme allongé aux bouts en biais
    c.save(); c.translate(x, y); c.rotate(a); c.scale(s, s); c.lineJoin = 'round';
    poly(c, [[-0.8, -0.5], [0.55, -0.62], [0.95, -0.12], [-0.45, 0.02]]); c.fillStyle = '#ffffff'; c.fill();
    poly(c, [[-0.8, -0.5], [-0.45, 0.02], [-0.5, 0.66], [-0.92, 0.08]]); c.fillStyle = '#d9c9e8'; c.fill();
    poly(c, [[-0.45, 0.02], [0.95, -0.12], [0.86, 0.48], [-0.5, 0.66]]); c.fillStyle = '#eee3f5'; c.fill();
    c.globalAlpha = 0.7; ligne(c, -0.25, 0.14, 0.2, 0.09, '#fff', 0.09); c.globalAlpha = 1; ligne(c, -0.45, 0.02, 0.95, -0.12, '#fff', 0.05); ligne(c, -0.45, 0.02, -0.5, 0.66, '#fff', 0.05);
    poly(c, [[-0.8, -0.5], [0.55, -0.62], [0.95, -0.12], [0.86, 0.48], [-0.5, 0.66], [-0.92, 0.08]]); trait(c, '#a48fbd', 0.045); c.restore();
  }
  function chloroplaste(c, x, y, l, a, fin) {
    ov(c, x, y, l, l * 0.62, a, '#3d9436');
    if (!fin) { ov(c, x - l * 0.15, y - l * 0.15, l * 0.55, l * 0.3, a, '#6cc04f'); return; }
    c.save(); c.translate(x, y); c.rotate(a); c.scale(l, l); ov(c, 0, 0, 1, 0.62, 0, lin(c, 0, -0.6, 0, 0.6, ['#93d964', '#5cb443', '#3b8d34'])); trait(c, '#2b6f2a', 0.06);
    [[-0.6, 0.02], [-0.33, -0.22], [-0.3, 0.2], [0, 0.02], [0.3, -0.24], [0.33, 0.2], [0.6, -0.02]].forEach(function (g) { for (var j = -1; j <= 1; j++) { c.beginPath(); c.roundRect(g[0] - 0.105, g[1] + j * 0.075 - 0.027, 0.21, 0.054, 0.027); c.fillStyle = '#226a26'; c.fill(); } });
    c.restore();
  }
  function noyau(c, x, y, r) { rond(c, x, y, r, rad(c, x - r * 0.3, y - r * 0.3, r * 0.1, r * 1.1, ['#cdbff0', '#9a86cd', '#7460ad'])); trait(c, '#574590', r * 0.09); rond(c, x + r * 0.2, y + r * 0.15, r * 0.32, '#574590'); }

  var V = {};
  V.plume = function (c) {   // la hampe, les barbes, les barbules accrochées
    var i, j, s, k; c.fillStyle = '#134a63'; c.fillRect(-1.1, -1.1, 2.2, 2.2); c.save(); c.rotate(0.35);
    for (s = -1; s <= 1; s += 2) for (i = -11; i < 13; i++) {
      var y = i * 0.17; c.save(); c.translate(s * 0.07, y); c.rotate(s > 0 ? -0.6 : Math.PI + 0.6);
      c.beginPath(); for (j = 1; j < 26; j++) { k = 0.04 + j * 0.062; c.moveTo(k, 0); c.lineTo(k + 0.075, -0.075); c.moveTo(k, 0); c.lineTo(k + 0.075, 0.075); } trait(c, i % 2 ? '#7fd0e4' : '#5bb7d6', 0.021);
      ligne(c, 0, 0, 1.7, 0, '#d7f4fb', 0.036); c.restore();
    }
    c.beginPath(); c.moveTo(-0.1, -1.6); c.lineTo(0.1, -1.6); c.lineTo(0.1, 1.6); c.lineTo(-0.1, 1.6); c.fillStyle = lin(c, -0.1, 0, 0.1, 0, ['#c9a878', '#fff2d8', '#d9ba8c', '#a5804f']); c.fill(); c.restore();
  };
  V.orange = function (c) {   // les petits creux de l'écorce
    c.fillStyle = rad(c, -0.35, -0.4, 0.05, 1.6, ['#ffc04d', '#fb9a1e', '#e26f05']); c.fillRect(-1.1, -1.1, 2.2, 2.2);
    for (var i = -6; i < 7; i++) for (var j = -6; j < 7; j++) {
      var x = (i + (j % 2 ? 0.5 : 0) + 0.45 * (h(i, j, 1) - 0.5)) * 0.24, y = (j + 0.45 * (h(i, j, 2) - 0.5)) * 0.215, r = 0.045 + 0.035 * h(i, j, 3);
      ov(c, x, y, r * 1.25, r, 0, 'rgba(255,214,120,.75)'); ov(c, x - r * 0.1, y - r * 0.12, r, r * 0.78, 0, '#cf6303'); ov(c, x - r * 0.05, y + r * 0.06, r * 0.68, r * 0.5, 0, '#f08a16');
    }
    ov(c, -0.42, -0.5, 0.34, 0.16, -0.7, 'rgba(255,255,255,.28)');
  };
  V.sucre = function (c) {
    fondNuit(c, ['#8f4d9e', '#5d2c76', '#30154a']); [[-0.62, -0.55, 0.34, 0.4], [0.12, -0.7, 0.3, 2.2], [0.7, -0.45, 0.34, 1], [-0.75, 0.2, 0.32, 2.6], [0.62, 0.3, 0.38, -0.5], [-0.32, 0.72, 0.36, 0.3], [0.32, 0.78, 0.26, 1.6], [-0.08, 0.02, 0.44, -0.3]].forEach(function (s) { cristalSucre(c, s[0], s[1], s[2], s[3]); });
  };
  V.sel = function (c) {
    fondNuit(c); [[-0.6, -0.5, 0.25, 0.3], [0.2, -0.68, 0.2, 0.9], [0.7, -0.28, 0.24, 0.15], [-0.72, 0.28, 0.2, 0.7], [0.55, 0.52, 0.29, 0.4], [-0.25, 0.7, 0.22, 0.1], [-0.02, 0, 0.36, 0.05]].forEach(function (s) { cube(c, s[0], s[1], s[2], s[3]); });
  };
  V.tissu = function (c) {   // toile : un fil dessus, un fil dessous
    var i, j, p = 0.27; c.fillStyle = '#7d1f35'; c.fillRect(-1.1, -1.1, 2.2, 2.2);
    function fil(x, y, vert, col) { c.save(); c.translate(x, y); if (vert) c.rotate(Math.PI / 2); c.beginPath(); c.roundRect(-p * 0.62, -p * 0.42, p * 1.24, p * 0.84, p * 0.36); c.fillStyle = lin(c, 0, -p * 0.42, 0, p * 0.42, col); c.fill();
      c.beginPath(); for (var k = -3; k <= 3; k++) { c.moveTo(k * p * 0.18 - p * 0.13, p * 0.34); c.lineTo(k * p * 0.18 + p * 0.1, -p * 0.34); } trait(c, 'rgba(255,255,255,.35)', 0.009); c.restore(); }
    c.save(); c.rotate(0.18);
    for (i = -5; i < 6; i++) for (j = -5; j < 6; j++) fil(i * p, j * p, (i + j) % 2 !== 0, (i + j) % 2 ? ['#ff9fae', '#e8566f', '#a82c47'] : ['#fff0d9', '#f4cf9a', '#c99459']);
    for (i = 0; i < 9; i++) { c.beginPath(); var x = h(i, 1) * 2 - 1, y = h(i, 2) * 2 - 1; c.moveTo(x, y); c.quadraticCurveTo(x + 0.2 * (h(i, 3) - 0.5), y - 0.12, x + 0.3 * (h(i, 4) - 0.5), y - 0.16); trait(c, 'rgba(255,240,225,.8)', 0.008); }
    c.restore();
  };
  V.papillon = function (c) {   // des écailles rangées comme des tuiles
    c.fillStyle = '#1b1430'; c.fillRect(-1.1, -1.1, 2.2, 2.2); c.save(); c.rotate(-0.25);
    var C = [['#ffd166', '#f08a1c'], ['#ff9b54', '#d6490f'], ['#5a3b86', '#2a1748'], ['#67c7f2', '#1f6fb5']];
    for (var j = -9; j < 9; j++) for (var i = -8; i < 8; i++) {
      var x = (i + (j % 2 ? 0.5 : 0)) * 0.19, y = j * 0.155, d = Math.hypot(x - 0.25, y + 0.05) + 0.1 * (h(i, j, 1) - 0.5), k = d < 0.33 ? 3 : d < 0.55 ? 2 : y + x * 0.5 > 0.5 ? 1 : 0;
      c.save(); c.translate(x, y); c.rotate(0.12 * (h(i, j, 2) - 0.5)); c.beginPath(); c.moveTo(-0.07, -0.13); c.lineTo(0.07, -0.13); c.lineTo(0.098, 0.1); c.quadraticCurveTo(0.065, 0.165, 0.048, 0.125); c.quadraticCurveTo(0.02, 0.18, 0, 0.13); c.quadraticCurveTo(-0.02, 0.18, -0.048, 0.125); c.quadraticCurveTo(-0.065, 0.165, -0.098, 0.1); c.closePath();
      c.fillStyle = lin(c, 0, -0.1, 0, 0.17, [C[k][1], C[k][0]]); c.fill(); trait(c, 'rgba(20,10,35,.55)', 0.011);
      c.beginPath(); for (var s = -2; s <= 2; s++) { c.moveTo(s * 0.026, -0.1); c.lineTo(s * 0.033, 0.11); } trait(c, 'rgba(255,255,255,.22)', 0.007); c.restore();
    }
    c.restore();
  };
  V.fraise = function (c) {
    c.fillStyle = rad(c, -0.3, -0.35, 0.05, 1.5, ['#ff6a5c', '#e52b34', '#ab0f24']); c.fillRect(-1.1, -1.1, 2.2, 2.2);
    for (var i = -3; i < 4; i++) for (var j = -4; j < 5; j++) {
      var x = (i + (j % 2 ? 0.5 : 0)) * 0.46, y = j * 0.36; c.save(); c.translate(x, y); c.rotate(0.3 * (h(i, j) - 0.5)); ov(c, 0, 0, 0.15, 0.17, 0, rad(c, 0, 0.02, 0.02, 0.17, ['#7d0a1c', '#a81426', 'rgba(190,24,42,0)']));
      c.beginPath(); c.moveTo(0, -0.1); c.bezierCurveTo(0.075, -0.05, 0.07, 0.085, 0, 0.095); c.bezierCurveTo(-0.07, 0.085, -0.075, -0.05, 0, -0.1); c.fillStyle = lin(c, -0.06, 0, 0.06, 0, ['#ffe9a0', '#e8b648', '#a87420']); c.fill(); ov(c, -0.02, -0.02, 0.013, 0.036, 0.1, 'rgba(255,255,255,.75)');
      c.beginPath(); c.moveTo(0, -0.1); c.quadraticCurveTo(0.05, -0.19, 0.11, -0.2); trait(c, '#f7c9a0', 0.011); ov(c, 0.17, -0.12, 0.05, 0.026, 0.8, 'rgba(255,255,255,.32)'); c.restore();
    }
  };
  V.pain = function (c) {   // la mie et ses bulles
    c.fillStyle = '#f0d6a2'; c.fillRect(-1.1, -1.1, 2.2, 2.2);
    for (var i = 0; i < 260; i++) rond(c, h(i, 1) * 2.2 - 1.1, h(i, 2) * 2.2 - 1.1, 0.01 + 0.02 * h(i, 3), i % 2 ? 'rgba(255,246,218,.7)' : 'rgba(205,160,92,.4)');
    [[-0.45, -0.42, 0.3, 0.22, 0.5], [0.35, -0.55, 0.24, 0.17, -0.4], [0.5, 0.12, 0.33, 0.24, 0.9], [-0.2, 0.2, 0.22, 0.26, 0.3], [-0.72, 0.28, 0.16, 0.22, 0], [0.12, 0.68, 0.32, 0.18, -0.2], [-0.48, 0.74, 0.2, 0.14, 0.5], [0.05, -0.2, 0.12, 0.09, 0], [0.82, -0.3, 0.13, 0.17, 0], [-0.05, -0.82, 0.2, 0.11, 0.2], [0.75, 0.62, 0.14, 0.11, 0.6], [-0.85, -0.1, 0.1, 0.12, 0]].forEach(function (b) {
      ov(c, b[0], b[1], b[2] + 0.03, b[3] + 0.03, b[4], '#fff3d0'); ov(c, b[0], b[1], b[2], b[3], b[4], rad(c, b[0] - 0.03, b[1] - 0.05, 0.02, b[2] * 1.1, ['#94602a', '#b98345', '#dcb274'])); ov(c, b[0] + b[2] * 0.25, b[1] + b[3] * 0.35, b[2] * 0.4, b[3] * 0.3, b[4], 'rgba(236,200,140,.55)');
    });
  };
  V.nervures = function (c, t, R) { monde(c, 'feuille', 9000, R, 0); };
  V.cellules = function (c, t, R) { monde(c, 'feuille', 170, R, 0); };
  V.chloroplastes = function (c, t, R) { monde(c, 'feuille', 34, R, 0); };
  V.goutte = function (c, t, R) { monde(c, 'mare', 6800, R, 1); };
  V.mareloin = function (c, t, R) { monde(c, 'mare', 1250000, R, 0); };
  V.oignon = function (c, t, R) { lame(c, 'oignon', 600, R); };
  V.elodee = function (c, t, R) { lame(c, 'elodee', 260, R); };
  var ENTIER = { nervures: 1, cellules: 1, chloroplastes: 1, goutte: 1, mareloin: 1, oignon: 1, elodee: 1 };   // ceux-là se dessinent en pixels
  V.joue = function (c) {   // cellules de l'intérieur de la joue : pas de paroi, pas de grains verts
    fondClair(c, ['#f7fbff', '#dbe9f5', '#a9c3de']);
    [[-0.05, 0, 0.5, 0], [-0.75, -0.6, 0.36, 1], [0.72, -0.55, 0.38, 2], [0.68, 0.68, 0.36, 3], [-0.65, 0.72, 0.34, 4]].forEach(function (k) {
      var p = [], i, a, r; for (i = 0; i < 14; i++) { a = i / 14 * PI2; r = k[2] * (0.88 + 0.24 * h(i, k[3], 5)); p.push([k[0] + cos(a) * r, k[1] + sin(a) * r * 0.86]); }
      trace(c, p); c.fillStyle = 'rgba(244,190,204,.8)'; c.fill(); trait(c, '#c9768f', 0.02);
      for (i = 0; i < 26; i++) { a = h(i, k[3], 1) * PI2; r = k[2] * 0.72 * Math.sqrt(h(i, k[3], 2)); rond(c, k[0] + cos(a) * r, k[1] + sin(a) * r * 0.86, 0.01, 'rgba(180,90,120,.4)'); }
      noyau(c, k[0] + 0.03, k[1] - 0.02, k[2] * 0.2);
    });
  };
  V.plantecellule = function (c) { planche(c); };
  V.yaourt = function (c) {   // des bâtonnets et des boules en chaînettes
    var i, k; fondClair(c, ['#fffdf6', '#f6ead3', '#dcc39a']); poussieres(c, 60, 'rgba(180,140,80,.25)'); c.lineCap = 'round';
    [[-0.6, -0.45, 0.5], [0.25, -0.7, -0.3], [0.7, -0.1, 1.2], [-0.75, 0.25, 1.6], [-0.1, 0.05, 0.25], [0.45, 0.45, -0.6], [-0.35, 0.7, 0.1]].forEach(function (b) { c.save(); c.translate(b[0], b[1]); c.rotate(b[2]); ligne(c, -0.2, 0, 0.2, 0, '#5a4a9c', 0.15); ligne(c, -0.2, 0, 0.2, 0, '#8d7bd0', 0.115); ligne(c, -0.17, -0.025, 0.12, -0.025, 'rgba(255,255,255,.5)', 0.03); c.restore(); });
    [[-0.2, -0.45, 6, 0.25], [0.05, 0.38, 5, 1.1], [0.5, 0.78, 5, -0.4], [0.62, -0.5, 4, 0.6], [-0.7, 0.5, 5, 0.7]].forEach(function (b) { for (i = 0; i < b[2]; i++) { k = b[3] + i * 0.13; var x = b[0] + i * 0.112 * cos(k), y = b[1] + i * 0.112 * sin(k); rond(c, x, y, 0.062, '#2f8f86'); rond(c, x, y, 0.048, '#5cc0b0'); rond(c, x - 0.016, y - 0.018, 0.015, '#d9fff6'); } });
  };
  V.levure = function (c) {   // des cellules ovales, certaines avec un bourgeon
    fondClair(c, ['#fffaf0', '#f7e2bd', '#d9ad72']); poussieres(c, 40, 'rgba(160,110,50,.25)');
    [[-0.45, -0.45, 0.27, 0.4, 1], [0.3, -0.55, 0.23, 1.2, 0], [0.62, 0.02, 0.27, 2.2, 1], [-0.08, 0.1, 0.3, -0.3, 1], [-0.7, 0.2, 0.2, 0.8, 0], [0.32, 0.62, 0.26, 0.2, 1], [-0.42, 0.7, 0.24, 2.6, 0], [0.8, 0.62, 0.17, 0.3, 0], [-0.02, -0.88, 0.16, 0, 0], [0.8, -0.52, 0.16, 0.5, 0]].forEach(function (b) {
      c.save(); c.translate(b[0], b[1]); c.rotate(b[3]); if (b[4]) { rond(c, b[2] * 1.22, 0, b[2] * 0.42, '#f3cd8d'); trait(c, '#9c6a2c', 0.02); }
      ov(c, 0, 0, b[2], b[2] * 0.8, 0, rad(c, -b[2] * 0.3, -b[2] * 0.3, 0.02, b[2] * 1.1, ['#fff3d2', '#f0c67f', '#d79c4d'])); trait(c, '#9c6a2c', 0.022);
      rond(c, b[2] * 0.22, b[2] * 0.12, b[2] * 0.34, 'rgba(255,252,238,.85)'); trait(c, 'rgba(156,106,44,.5)', 0.009); rond(c, -b[2] * 0.42, -b[2] * 0.06, b[2] * 0.17, '#8d7bbd'); c.restore();
    });
  };
  V.moisissure = function (c) {   // des filaments, et des pinceaux chargés de spores
    fondClair(c, ['#fcfdf4', '#e6eed6', '#b8c9a5']); c.lineCap = 'round'; var i, j, k;
    [[-1.1, 0.75, -0.3, 0.45, 1.1, 0.8], [-1.1, 0.35, 0, 0.95, 1.1, 0.45], [-0.9, 1.1, -0.3, 0.6, 0.6, 1.1]].forEach(function (f) { c.beginPath(); c.moveTo(f[0], f[1]); c.quadraticCurveTo(f[2], f[3], f[4], f[5]); trait(c, '#8fa189', 0.06); trait(c, '#eef6e6', 0.035); });
    [[-0.55, 0.6, -0.5, -0.05, 0.85], [0.1, 0.68, 0.1, -0.2, 1], [0.66, 0.64, 0.62, 0.05, 0.8]].forEach(function (p, n) {
      c.beginPath(); c.moveTo(p[0], p[1]); c.lineTo(p[2], p[3]); trait(c, '#8fa189', 0.06); trait(c, '#eef6e6', 0.034);
      c.save(); c.translate(p[2], p[3]); c.scale(p[4], p[4]);
      for (i = -2; i <= 2; i++) { c.save(); c.rotate(i * 0.27); ligne(c, 0, 0, 0, -0.2, '#8fa189', 0.05); ligne(c, 0, 0, 0, -0.2, '#eef6e6', 0.028); for (j = 0; j < 7; j++) { k = -0.25 - j * 0.078; rond(c, 0.012 * sin(j * 2 + n), k, 0.041, '#2d7a78'); rond(c, 0.012 * sin(j * 2 + n) - 0.01, k - 0.012, 0.02, '#7fc7ba'); } c.restore(); }
      c.restore();
    });
    for (i = 0; i < 24; i++) rond(c, h(i, 3) * 2 - 1, h(i, 4) * 1.1 - 1, 0.028, '#4f9c94');
  };
  V.pollen = function (c) {
    fondNuit(c, ['#4d6f2f', '#2f4a1d', '#16260c']); [[-0.05, 0.02, 0.5], [-0.78, -0.55, 0.3], [0.75, -0.6, 0.27], [0.72, 0.62, 0.33], [-0.7, 0.7, 0.25]].forEach(function (g) {
      var i, a, r = g[2]; for (i = 0; i < 18; i++) { a = i / 18 * PI2; poly(c, [[g[0] + cos(a - 0.1) * r, g[1] + sin(a - 0.1) * r], [g[0] + cos(a) * r * 1.22, g[1] + sin(a) * r * 1.22], [g[0] + cos(a + 0.1) * r, g[1] + sin(a + 0.1) * r]]); c.fillStyle = '#ffce3a'; c.fill(); }
      rond(c, g[0], g[1], r, rad(c, g[0] - r * 0.35, g[1] - r * 0.35, r * 0.05, r * 1.1, ['#fff0a0', '#ffc62e', '#c98508']));
      for (i = 0; i < 16; i++) { a = i * 2.4; var d = r * 0.86 * Math.sqrt(i / 16), x = g[0] + cos(a) * d, y = g[1] + sin(a) * d; poly(c, [[x - r * 0.06, y + r * 0.05], [x - r * 0.02, y - r * 0.13], [x + r * 0.06, y + r * 0.05]]); c.fillStyle = '#ffe27a'; c.fill(); trait(c, 'rgba(160,98,0,.5)', r * 0.02); }
    });
  };
  [0, 1, 2].forEach(function (g) { [4, 5, 6, 8].forEach(function (n) { V['flocon' + n + 'abc'[g]] = function (c) { fondNuit(c); poussieres(c, 26, 'rgba(255,255,255,.35)'); c.save(); c.scale(0.86, 0.86); flocon(c, n, g); c.restore(); }; }); });
  V.flocon = V.flocon6a;
  // des formes qui ne sont pas celles du sel
  V.selboules = function (c) { fondNuit(c); [[-0.6, -0.5, 0.25], [0.2, -0.68, 0.2], [0.7, -0.2, 0.24], [-0.72, 0.28, 0.2], [0.55, 0.52, 0.28], [-0.25, 0.7, 0.22], [-0.02, 0, 0.34]].forEach(function (s) { rond(c, s[0], s[1], s[2], rad(c, s[0] - s[2] * 0.35, s[1] - s[2] * 0.4, s[2] * 0.05, s[2] * 1.1, ['#fff', '#bfe3f4', '#6da9cc'])); trait(c, '#fff', 0.02); }); };
  V.selpointes = function (c) { fondNuit(c); [[-0.6, -0.5, 0.3, 0.3], [0.2, -0.65, 0.24, 0.9], [0.7, -0.2, 0.28, 0.15], [-0.7, 0.3, 0.25, 0.7], [0.55, 0.55, 0.34, 0.4], [-0.25, 0.72, 0.27, 2.1], [0, 0, 0.42, 0.05]].forEach(function (s) { c.save(); c.translate(s[0], s[1]); c.rotate(s[3]); c.scale(s[2], s[2]); c.lineJoin = 'round'; poly(c, [[0, -1], [0.15, 0.75], [-0.85, 0.45]]); c.fillStyle = '#e6f6ff'; c.fill(); poly(c, [[0, -1], [0.85, 0.4], [0.15, 0.75]]); c.fillStyle = '#86bfdf'; c.fill(); poly(c, [[0, -1], [0.85, 0.4], [0.15, 0.75], [-0.85, 0.45]]); trait(c, '#fff', 0.07); ligne(c, 0, -1, 0.15, 0.75, '#fff', 0.06); c.restore(); }); };
  // les habitants, chacun dans son champ
  var SEUL = { paramecie: [1.5, -0.35], amibe: [1.6, 0], rotifere: [1.6, -0.5], vorticelle: [1.5, -1.3], daphnie: [1.5, -0.25], cyclope: [1.6, -0.35], hydre: [1.6, -1.2], euglene: [1.6, -0.3], diatomee: [1.5, -0.4], closterie: [1.55, -0.15], tardigrade: [1.55, 0] };
  Object.keys(SEUL).forEach(function (id) { V[id] = function (c, t) { fondClair(c); poussieres(c, 26); bete(c, id, 0, id === 'closterie' ? 0.05 : 0, SEUL[id][0], SEUL[id][1], t); }; });
  V.spirogyre = function (c) { fondClair(c); poussieres(c, 26); [[-0.1, 0.05, -0.35, 0.42], [0.1, 0.72, 0.15, 0.36], [0, -0.78, 0.25, 0.32]].forEach(function (f) { c.save(); c.translate(f[0], f[1]); c.rotate(f[2]); c.scale(f[3], f[3]); spirogyre(c, -4, 4); c.restore(); }); };

  /* ═════════════ LA PLANCHE : une cellule de feuille, avec ses parties ═════════════ */
  function planche(c, t, touches, R) {
    R = R || 1; var i, ch = [[-0.5, -0.5], [-0.18, -0.545], [0.16, -0.53], [0.6, -0.12], [0.61, 0.24], [-0.63, -0.15], [-0.63, 0.2], [-0.38, 0.53], [-0.03, 0.56], [0.3, 0.53]];
    function f(k) { c.beginPath(); c.roundRect(-0.76 + k, -0.68 + k, 1.52 - 2 * k, 1.36 - 2 * k, 0.2 - k * 0.6); }
    c.fillStyle = '#d9efc2'; c.fillRect(-1.1, -1.1, 2.2, 2.2);
    [[-0.9, -0.76], [0.9, -0.76], [-0.9, 0.76], [0.9, 0.76]].forEach(function (v) { ov(c, v[0], v[1], 0.14, 0.1, 0.4, '#a9d58c'); });
    c.beginPath(); c.moveTo(-1.1, -0.68); c.lineTo(-0.7, -0.62); c.moveTo(1.1, -0.68); c.lineTo(0.7, -0.62); c.moveTo(-1.1, 0.66); c.lineTo(-0.7, 0.6); c.moveTo(1.1, 0.66); c.lineTo(0.7, 0.6); c.moveTo(0.05, -1.1); c.lineTo(0.05, -0.65); c.moveTo(-0.1, 1.1); c.lineTo(-0.1, 0.65); trait(c, '#7fa64f', 0.075);
    f(0); c.fillStyle = '#8bb152'; c.fill(); f(0.028); c.fillStyle = '#c3dd85'; c.fill(); f(0.062); c.fillStyle = '#6b9340'; c.fill(); f(0.078); c.fillStyle = '#eef9d2'; c.fill();
    c.beginPath(); c.moveTo(-0.38, -0.4); c.bezierCurveTo(-0.1, -0.47, 0.2, -0.45, 0.3, -0.36); c.bezierCurveTo(0.34, -0.2, 0.33, -0.1, 0.46, 0.03); c.bezierCurveTo(0.52, 0.2, 0.46, 0.36, 0.36, 0.4); c.bezierCurveTo(0.1, 0.46, -0.3, 0.45, -0.44, 0.36); c.bezierCurveTo(-0.52, 0.1, -0.5, -0.25, -0.38, -0.4); c.closePath(); c.fillStyle = rad(c, -0.1, -0.1, 0.05, 0.7, ['#e3f5ff', '#bfe4fa', '#93c9ec']); c.fill(); trait(c, '#6da9cf', 0.014); ov(c, -0.22, -0.24, 0.14, 0.05, -0.3, 'rgba(255,255,255,.6)');
    ch.forEach(function (p, k) { chloroplaste(c, p[0], p[1], 0.092, h(k, 1) * 0.7 - 0.35 + (abs(p[0]) > 0.55 ? 1.57 : 0), true); });
    noyau(c, 0.47, -0.36, 0.135);
    if (touches) {
      touches.push({ type: 'noyau', x: 0.47 * R, y: -0.36 * R, r: 0.135 * R }); ch.forEach(function (p) { touches.push({ type: 'chloroplaste', x: p[0] * R, y: p[1] * R, r: 0.092 * R }); });
      touches.push({ type: 'vacuole', x: -0.02 * R, y: 0, r: 0.36 * R }); touches.push({ type: 'paroi', cadre: [-0.76 * R, -0.68 * R, 0.76 * R, 0.68 * R] });
    }
  }

  /* ═════════════ LES MONDES : le zoom continu ═════════════ */
  function fondu(v, a, b) { return borne(Math.log(a / v) / Math.log(a / b), 0, 1); }   // 0 quand v = a, 1 quand v = b (b < a)
  // un pavage d'hexagones irréguliers de côté a : les sommets sont partagés, donc sans trou
  function sommet(q, r, bas, a, g) { var x = a * 1.7320508 * (q + r / 2), y = a * (1.5 * r + (bas ? 1 : -1)), n = bas ? 5 : 9; return [x + (h(q, r, n) - 0.5) * a * g, y + (h(q, r, n + 1) - 0.5) * a * g]; }
  function mailles(demi, a, ox, oy, f) {
    var r0 = Math.floor((-demi - oy) / (1.5 * a)) - 1, r1 = Math.ceil((demi - oy) / (1.5 * a)) + 1, r, q;
    for (r = r0; r <= r1; r++) { var q0 = Math.floor((-demi - ox) / (1.732 * a) - r / 2) - 1, q1 = Math.ceil((demi - ox) / (1.732 * a) - r / 2) + 1; for (q = q0; q <= q1; q++) f(q, r); }
  }
  function reseau(c, demi, a, g, ox, oy, s, col, w) {
    c.beginPath(); mailles(demi, a, ox, oy, function (q, r) {
      var t = sommet(q, r, 0, a, g), x = (t[0] + ox) * s, y = (t[1] + oy) * s;
      [[q + 1, r - 1], [q, r - 1], [q + 1, r - 2]].forEach(function (v) { var b = sommet(v[0], v[1], 1, a, g); c.moveTo(x, y); c.lineTo((b[0] + ox) * s, (b[1] + oy) * s); });
    }); trait(c, col, w);
  }
  // la feuille : 80 mm de long, l'axe le long de x ; l'origine du monde est un point du limbe
  var FX = -6000, FY = 7600;   // où se trouve la nervure centrale par rapport à l'origine
  function largeurFeuille(u) { return u <= 0 || u >= 1 ? 0 : 23000 * Math.pow(sin(Math.pow(u, 0.8) * Math.PI), 0.72); }
  function dessineFeuille(c, s, detail, touches) {
    var i, u, p = [], L = 80000, x0 = -40000; for (i = 0; i <= 40; i++) { u = i / 40; p.push([(x0 + u * L) * s, -largeurFeuille(u) * s * (1 + (i % 2 ? 0.035 : 0))]); } for (i = 39; i > 0; i--) { u = i / 40; p.push([(x0 + u * L) * s, largeurFeuille(u) * s * (1 + (i % 2 ? 0.035 : 0))]); }
    c.beginPath(); c.moveTo((x0 - 24000) * s, 5000 * s); c.quadraticCurveTo((x0 - 8000) * s, 0, (x0 + 3000) * s, 0); trait(c, '#1f4d1c', 3600 * s); trait(c, '#86b344', 2000 * s);
    trace(c, p); c.fillStyle = lin(c, 0, -23000 * s, 0, 23000 * s, ['#7ccb45', '#55ab35', '#3f9330']); c.fill(); trait(c, '#1f4d1c', 900 * s);
    nervuresFeuille(c, s, touches);
  }
  function nervuresFeuille(c, s, touches) {
    var i, u, k, x, L = 80000, x0 = -40000; c.lineCap = 'round';
    for (i = 1; i < 9; i++) for (k = -1; k <= 1; k += 2) {
      u = i / 9.6; x = x0 + u * L + (k > 0 ? 1500 : 0); var l = largeurFeuille(min(0.98, u + 0.13)) * 0.93, dx = l * 0.62; c.beginPath(); c.moveTo(x * s, 0); c.quadraticCurveTo((x + dx * 0.55) * s, k * l * 0.4 * s, (x + dx) * s, k * l * s); trait(c, '#b9e07c', 420 * s);
      if (touches) for (var j = 0; j <= 10; j++) { var v = j / 10, bx = 2 * v * (1 - v) * dx * 0.55 + v * v * dx, by = 2 * v * (1 - v) * l * 0.4 + v * v * l; touches.push({ type: 'nervure', x: (x + bx + FX) * s, y: (k * by + FY) * s, r: 300 * s }); }
    }
    c.beginPath(); c.moveTo((x0 + 1000) * s, -650 * s); c.lineTo((x0 + L * 0.985) * s, 0); c.lineTo((x0 + 1000) * s, 650 * s); c.closePath(); c.fillStyle = '#cdeb93'; c.fill();
    if (touches) for (j = 0; j <= 60; j++) touches.push({ type: 'nervure', grosse: 1, x: (x0 + L * j / 60 + FX) * s, y: FY * s, r: 700 * s });
  }
  var CEL = 26, COX = 4, COY = 15;   // côté d'une cellule (donc environ 45 µm de large) et position de la grille
  var ETAGES = [1700, 1140, 765, 515, 345], toiles = { R: 0, l: [] };
  function etage(champ) { for (var i = 0; i < ETAGES.length - 2 && champ <= ETAGES[i + 1]; i++); return i; }
  function peintEtage(i, R) {
    if (toiles.R !== R) toiles = { R: R, l: [] }; if (toiles.l[i]) return toiles.l[i];
    var k = document.createElement('canvas'), r = R * 1.2, c, m = Math.sqrt(ETAGES[i] * ETAGES[i + 1]); k.width = k.height = Math.ceil(2 * r); c = k.getContext('2d'); c.translate(k.width / 2, k.width / 2);
    cellules(c, m, r, 2 * r / ETAGES[i], ETAGES[i] / 2 * 1.04, 1, null); return (toiles.l[i] = k);
  }
  function poseEtage(c, i, R, champ) { var k = peintEtage(i, R), l = R * ETAGES[i] / champ; c.drawImage(k, -l, -l, 2 * l, 2 * l); }
  function preparer(R) { for (var i = 0; i < ETAGES.length - 1; i++) if (toiles.R !== R || !toiles.l[i]) { peintEtage(i, R); return true; } return false; }   // un étage à la fois ; faux quand tout est prêt
  function mondeFeuille(c, champ, R, t, touches) {
    var s = 2 * R / champ, demi = champ / 2 * 1.04, i, a, p, k;
    if (champ > 45000) {
      c.fillStyle = lin(c, 0, -R, 0, R, ['#d8f4ff', '#c9efc4', '#7fc58a']); c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2);
      for (i = 0; i < 12; i++) rond(c, (h(i, 1) - 0.5) * 420000 * s, (h(i, 2) - 0.5) * 420000 * s, (14000 + h(i, 3) * 26000) * s, ['rgba(255,255,255,.3)', 'rgba(140,205,120,.32)', 'rgba(255,240,170,.35)'][i % 3]);
      c.beginPath(); c.moveTo(-260000 * s, 140000 * s); c.bezierCurveTo(-160000 * s, 60000 * s, -60000 * s, 30000 * s, 230000 * s, -120000 * s); trait(c, '#4a2f1b', 11000 * s); trait(c, '#8f6238', 7500 * s);
      [[-120000, -22000, -2.0], [95000, -100000, -1.7], [60000, 62000, 0.9], [-95000, 118000, 1.5], [165000, 6000, 0.35]].forEach(function (f) { c.save(); c.translate(f[0] * s, f[1] * s); c.rotate(f[2]); dessineFeuille(c, s); c.restore(); });
    } else { c.fillStyle = '#55ab35'; c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2); }
    var hc = fondu(champ, 1700, 500);   // les cellules apparaissent
    if (champ > 5000) {
      c.save(); c.translate(FX * s, FY * s); if (champ > 24000) dessineFeuille(c, s, 0, touches); else nervuresFeuille(c, s, touches); c.restore();
    }
    // le réseau des petites nervures
    if (hc < 1) {
      a = fondu(champ, 60000, 22000); if (a > 0 && champ > 700) { c.save(); if (champ > 24000) { c.beginPath(); c.ellipse(FX * s, FY * s, 33000 * s, 17500 * s, 0, 0, PI2); c.clip(); } c.globalAlpha = a * (1 - hc); reseau(c, demi, 1500, 0.55, 700, 300, s, '#9fd45f', max(0.6, 130 * s)); c.restore(); }
      a = fondu(champ, 14000, 6000) * (1 - hc); if (a > 0) { c.globalAlpha = a; reseau(c, demi, 330, 0.6, 60, 90, s, '#86c44c', max(0.5, 34 * s)); c.globalAlpha = 1; if (touches && champ < 14000) mailles(demi, 1500, 700, 300, function (q, r) { p = sommet(q, r, 0, 1500, 0.55); [[q + 1, r - 1], [q, r - 1], [q + 1, r - 2]].forEach(function (v) { var b = sommet(v[0], v[1], 1, 1500, 0.55); touches.push({ type: 'nervure', x: (p[0] + 700) * s, y: (p[1] + 300) * s, x2: (b[0] + 700) * s, y2: (b[1] + 300) * s, r: 65 * s }); }); }); }
      a = fondu(champ, 5000, 2400) * (1 - hc); if (a > 0) { c.globalAlpha = a; c.fillStyle = 'rgba(28,104,34,.5)'; c.beginPath(); k = demi / 26; for (i = 0; i < 700; i++) { var gx = (h(i, 21) * 2 - 1) * 2600, gy = (h(i, 22) * 2 - 1) * 2600; if (abs(gx) < demi && abs(gy) < demi) { c.moveTo(gx * s, gy * s); c.arc(gx * s, gy * s, 26 * s, 0, PI2); } } c.fill(); c.globalAlpha = 1; }
    }
    if (hc > 0 && champ > 348) {   // des centaines de cellules immobiles : peintes une fois par étage, puis seulement agrandies
      i = etage(champ); k = ETAGES[i] / ETAGES[i + 1]; p = Math.log(ETAGES[i] / champ) / Math.log(k) / 0.35; if (i > 0 && p < 1) { c.globalAlpha = hc; poseEtage(c, i - 1, R, champ); } c.globalAlpha = hc * (i > 0 ? min(1, p) : 1); poseEtage(c, i, R, champ); c.globalAlpha = 1;
      if (touches) mailles(demi, CEL, COX, COY, function (q, r) { var x = CEL * 1.732 * (q + r / 2) + COX, y = CEL * 1.5 * r + COY; if (Math.hypot(x, y) < demi) touches.push({ type: 'cellule', x: x * s, y: y * s, r: CEL * 0.86 * s }); });
    } else if (hc > 0) cellules(c, champ, R, s, demi, hc, touches);
  }
  function coins(q, r) { return [sommet(q, r, 0, CEL, 0.42), sommet(q + 1, r - 1, 1, CEL, 0.42), sommet(q, r + 1, 0, CEL, 0.42), sommet(q, r, 1, CEL, 0.42), sommet(q - 1, r + 1, 0, CEL, 0.42), sommet(q, r - 1, 1, CEL, 0.42)]; }
  function bord(k, cx, cy, u, d) { var i = Math.floor(u) % 6, f = u - Math.floor(u), a = k[i], b = k[(i + 1) % 6], x = a[0] + (b[0] - a[0]) * f + COX, y = a[1] + (b[1] - a[1]) * f + COY; return [cx + (x - cx) * d, cy + (y - cy) * d, Math.atan2(b[1] - a[1], b[0] - a[0])]; }
  var memoCel = {};
  function chloros(q, r) {   // la place des chloroplastes d'une cellule, contre la paroi, et celle du noyau
    var cle = q + ',' + r; if (memoCel[cle]) return memoCel[cle];
    var o = [], n = 14, i, k = coins(q, r), cx = 0, cy = 0, na = q === 0 && r === 0 ? 0.75 : h(q, r, 30) * 6;
    k.forEach(function (p) { cx += (p[0] + COX) / 6; cy += (p[1] + COY) / 6; });
    for (i = 0; i < n; i++) o.push(bord(k, cx, cy, (na + (i + 1.1) * 6 / (n + 1.2) + (h(q, r, i) - 0.5) * 0.12) % 6, 0.75 + 0.05 * (h(q, r, i + 40) - 0.5)));
    return (memoCel[cle] = { ch: o, n: bord(k, cx, cy, na, 0.66), c: [cx, cy], k: k.map(function (p) { return [p[0] + COX, p[1] + COY]; }) });
  }
  function cellules(c, champ, R, s, demi, hc, touches) {
    var L = []; c.globalAlpha = hc; c.fillStyle = '#cfeaa0'; c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2);
    mailles(demi, CEL, COX, COY, function (q, r) {
      var cx = CEL * 1.732 * (q + r / 2) + COX, cy = CEL * 1.5 * r + COY; if (Math.hypot(cx, cy) > demi + CEL * 1.2) return; L.push([q, r, cx, cy]);
      if (touches) touches.push({ type: 'cellule', x: cx * s, y: cy * s, r: CEL * 0.86 * s });
    });
    // la vacuole, une grande poche d'eau qui remplit le milieu de la cellule
    c.globalAlpha = hc * fondu(champ, 900, 300); c.fillStyle = '#c4e6f5'; L.forEach(function (l) {
      var o = chloros(l[0], l[1]); trace(c, o.k.map(function (p) { return [(o.c[0] + (p[0] - o.c[0]) * 0.68) * s, (o.c[1] + (p[1] - o.c[1]) * 0.68) * s]; })); c.fill(); if (champ < 200) trait(c, '#8cc3de', 0.5 * s);
    }); c.globalAlpha = hc;
    if (champ > 330) {   // de loin : des grains verts, d'un seul trait de pinceau
      c.fillStyle = '#4c9d3b'; c.beginPath(); L.forEach(function (l) { chloros(l[0], l[1]).ch.forEach(function (p, i) { if (champ > 1000 && i % 2) return; var x = p[0] * s, y = p[1] * s, r = 2.7 * s * (champ > 1000 ? 1.4 : 1); c.moveTo(x + r, y); c.arc(x, y, r, 0, PI2); }); }); c.fill();
    }
    if (champ <= 700) L.forEach(function (l) {
      var o = chloros(l[0], l[1]); if (champ <= 330) o.ch.forEach(function (p) { if (Math.hypot(p[0], p[1]) > demi + 4) return; chloroplaste(c, p[0] * s, p[1] * s, 2.9 * s, p[2], champ < 130); if (touches) touches.push({ type: 'chloroplaste', x: p[0] * s, y: p[1] * s, r: 2.9 * s }); });
      noyau(c, o.n[0] * s, o.n[1] * s, 4 * s); if (touches) touches.push({ type: 'noyau', x: o.n[0] * s, y: o.n[1] * s, r: 4 * s });
    });
    c.lineJoin = 'round'; reseau(c, demi, CEL, 0.42, COX, COY, s, '#5f8f33', max(0.7, 2.6 * s)); if (champ < 600) reseau(c, demi, CEL, 0.42, COX, COY, s, '#b7d879', 1.5 * s);
    c.globalAlpha = 1;
  }

  // la mare : des nénuphars, puis une goutte de 5 mm posée sur une feuille, puis ses habitants à leur vraie taille
  var GOUTTE = 2500;
  // [qui, x, y, longueur, angle, amplitude]
  var PEUPLE = [['daphnie', -1050, 620, 1500, -0.5, 60], ['cyclope', 1150, 900, 1100, 2.4, 70], ['daphnie', 900, -1250, 1300, 0.4, 60], ['rotifere', 330, 300, 330, -0.6, 18], ['amibe', -340, -270, 400, 0.3, 6], ['vorticelle', 420, -330, 260, -1.2, 0],
    ['paramecie', 52, -62, 220, 0.5, 14], ['paramecie', -420, 210, 230, 2.6, 60], ['paramecie', 480, 40, 200, -1, 50], ['paramecie', -80, 470, 210, 0.1, 60], ['euglene', -62, 18, 55, -0.7, 6], ['euglene', 20, 88, 50, 0.4, 8], ['diatomee', 10, 34, 60, 0.35, 0], ['diatomee', -72, -46, 55, 1.9, 0], ['diatomee', 160, 110, 70, -0.5, 0], ['closterie', -150, 96, 190, 0.5, 0], ['closterie', 260, -140, 200, -0.8, 0]];
  function nenuphar(c, x, y, r, a, s) {
    c.save(); c.translate(x * s, y * s); c.rotate(a); ov(c, r * 0.05 * s, r * 0.09 * s, r * 1.02 * s, r * 0.98 * s, 0, 'rgba(5,40,48,.35)');
    c.beginPath(); c.moveTo(0, 0); c.arc(0, 0, r * s, 0.22, PI2 - 0.22); c.closePath(); c.fillStyle = rad(c, 0, 0, r * 0.05 * s, r * s, ['#a4dc63', '#6fbf45', '#4a9c39']); c.fill(); trait(c, '#1f4d2a', r * 0.035 * s);
    c.beginPath(); for (var i = 1; i < 14; i++) { var b = 0.22 + i * (PI2 - 0.44) / 14; c.moveTo(0, 0); c.lineTo(cos(b) * r * 0.9 * s, sin(b) * r * 0.9 * s); } trait(c, 'rgba(214,246,160,.75)', r * 0.018 * s); c.restore();
  }
  function grenouille(c, x, y, l, a, s) {
    c.save(); c.translate(x * s, y * s); c.rotate(a); c.scale(l * s, l * s); c.lineJoin = c.lineCap = 'round'; var E = '#23491a';
    [-1, 1].forEach(function (k) {
      c.beginPath(); c.moveTo(-0.28, k * 0.16); c.quadraticCurveTo(0.02, k * 0.46, -0.3, k * 0.4); c.lineTo(-0.52, k * 0.46); trait(c, E, 0.17); trait(c, '#7cc13d', 0.115);
      c.beginPath(); c.moveTo(0.16, k * 0.18); c.quadraticCurveTo(0.24, k * 0.36, 0.38, k * 0.36); trait(c, E, 0.13); trait(c, '#7cc13d', 0.08);
      for (var i = -1; i <= 1; i++) { ligne(c, 0.38, k * 0.36, 0.46, k * 0.36 + i * 0.06, '#7cc13d', 0.035); ligne(c, -0.52, k * 0.46, -0.6, k * 0.46 + i * 0.07, '#7cc13d', 0.035); }
    });
    ov(c, -0.02, 0, 0.42, 0.25, 0, '#8fd04c'); trait(c, E, 0.03); ov(c, -0.05, 0, 0.3, 0.05, 0, '#bfe87d'); [[-0.2, -0.13], [-0.05, 0.14], [0.08, -0.13], [-0.26, 0.1]].forEach(function (v) { ov(c, v[0], v[1], 0.045, 0.035, 0, '#5f9f30'); });
    [-1, 1].forEach(function (k) { rond(c, 0.24, k * 0.15, 0.085, '#8fd04c'); trait(c, E, 0.025); rond(c, 0.26, k * 0.155, 0.045, '#ffd84d'); ov(c, 0.265, k * 0.155, 0.018, 0.034, 0, '#17230f'); }); c.restore();
  }
  function fleurEau(c, x, y, r, s) { c.save(); c.translate(x * s, y * s); c.scale(r * s, r * s); [[12, 1, '#f58bb0'], [10, 0.76, '#ffb7cd'], [7, 0.5, '#ffe1ea']].forEach(function (g, n) { for (var i = 0; i < g[0]; i++) { c.save(); c.rotate(i * PI2 / g[0] + n * 0.3); ov(c, g[1] * 0.6, 0, g[1] * 0.42, g[1] * 0.19, 0, g[2]); trait(c, '#a8375f', 0.03); c.restore(); } }); rond(c, 0, 0, 0.2, '#ffd23f'); trait(c, '#b67a12', 0.04); c.restore(); }
  function mondeMare(c, champ, R, t, touches) {
    var s = 2 * R / champ, demi = champ / 2 * 1.04, i, dedans = fondu(champ, 5600, 4400);
    if (dedans < 1) {
      if (champ > 90000) {
        c.fillStyle = rad(c, -R * 0.3, -R * 0.4, R * 0.1, R * 1.7, ['#5fc3bd', '#2b8b93', '#0f4f62']); c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2);
        for (i = 0; i < 7; i++) { var ph = (t * 0.12 + h(i, 1)) % 1; ov(c, (h(i, 2) - 0.5) * 1.5e6 * s, (h(i, 3) - 0.5) * 1.5e6 * s, (40000 + ph * 90000) * s, (22000 + ph * 50000) * s, 0); trait(c, 'rgba(225,255,250,' + 0.35 * (1 - ph) + ')', 4000 * s); }
        [[-480000, -380000, 1.9], [-520000, 300000, 1.2], [560000, 420000, 2.6], [610000, -330000, -2.4]].forEach(function (r, n) { for (i = 0; i < 7; i++) { var a = r[2] + (i - 3) * 0.28; c.beginPath(); c.moveTo(r[0] * s, r[1] * s); c.quadraticCurveTo((r[0] + cos(a) * 130000) * s, (r[1] + sin(a) * 130000) * s, (r[0] + cos(a + 0.25) * 270000) * s, (r[1] + sin(a + 0.25) * 270000) * s); trait(c, '#1f5a33', 19000 * s); trait(c, i % 2 ? '#7dbb4d' : '#5fa344', 11000 * s); } });
        nenuphar(c, 330000, -230000, 125000, 2.2, s); nenuphar(c, -330000, 60000, 140000, 0.7, s); nenuphar(c, 250000, 290000, 110000, -1.8, s); nenuphar(c, -190000, -330000, 90000, 1.2, s);
        fleurEau(c, 340000, 60000, 62000, s); fleurEau(c, -300000, 330000, 52000, s); grenouille(c, -335000, 60000, 85000, -0.6, s);
      }
      if (champ > 22000) nenuphar(c, 48000, 38000, 140000, 2.9, s); else { c.fillStyle = '#7cc64d'; c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2); ligne(c, -30000 * s, -9000 * s, 30000 * s, 13000 * s, '#c5ec8c', 1500 * s); }
      if (champ < 90000) { c.globalAlpha = fondu(champ, 90000, 25000) * 0.7; reseau(c, demi, 5200, 0.6, 1200, 6400, s, '#a9dd70', 420 * s); c.globalAlpha = 1; }
      // la goutte : une petite lentille d'eau, avec son reflet
      if (champ < 60000) [[9000, -5200, 900], [-8000, 4200, 1300], [5600, 7600, 700]].forEach(function (g) { gouttelette(c, g[0] * s, g[1] * s, g[2] * s); });
      gouttelette(c, 0, 0, GOUTTE * s);
      if (touches) { touches.push({ type: 'goutte', x: 0, y: 0, r: GOUTTE * s }); if (champ > 90000) { touches.push({ type: 'grenouille', x: -335000 * s, y: 60000 * s, r: 55000 * s }); touches.push({ type: 'nenuphar', x: 48000 * s, y: 38000 * s, r: 130000 * s }); } }
    }
    if (champ > 15000) return;
    c.save(); if (dedans < 1) { rond(c, 0, 0, GOUTTE * 0.97 * s); c.clip(); }
    c.globalAlpha = max(dedans, fondu(champ, 15000, 7000) * 0.55); c.fillStyle = rad(c, -R * 0.2, -R * 0.25, R * 0.1, R * 1.4, ['#fafff0', '#dcf2df', '#a4d2c6']); c.fillRect(-R * 1.1, -R * 1.1, R * 2.2, R * 2.2); c.globalAlpha = 1;
    if (champ < 2500) { c.save(); c.globalAlpha = fondu(champ, 2500, 1500); [[-240, 330, -0.25], [150, -420, 0.3]].forEach(function (f) { c.save(); c.translate(f[0] * s, f[1] * s); c.rotate(f[2]); c.scale(42 * s, 42 * s); var l = demi * 1.6 / 42 + 12; spirogyre(c, -l, l); c.restore(); }); c.restore(); }
    PEUPLE.forEach(function (p, n) {
      var l = p[3] * s, x = p[1] + p[5] * sin(t * 0.5 + n), y = p[2] + p[5] * cos(t * 0.37 + n * 2); if (l < 1.5 || abs(x) > demi + p[3] * 0.6 || abs(y) > demi + p[3] * 0.6 || l > R * 9) return;
      if (l < 5) rond(c, x * s, y * s, l * 0.3, 'rgba(70,110,90,.6)'); else bete(c, p[0], x * s, y * s, l, p[4] + (p[5] ? 0.12 * sin(t * 0.6 + n) : 0), t);
      if (touches) touches.push({ type: p[0], x: x * s, y: y * s, r: l * 0.36 });
    });
    if (champ < 260) {   // les bactéries : 2 micromètres
      c.lineCap = 'round'; c.globalAlpha = fondu(champ, 260, 120);
      for (i = 0; i < 46; i++) { var d = 3 + Math.sqrt(i) * 5.2, a = i * 2.4, bx = d * cos(a) + 0.7 * sin(t * 1.4 + i), by = d * sin(a) * 0.8 - 3 + 0.7 * cos(t * 1.1 + i * 2), b = i * 1.3 + 0.3 * sin(t + i); if (abs(bx) > demi || abs(by) > demi) continue; c.beginPath(); c.moveTo((bx - cos(b) * 0.65) * s, (by - sin(b) * 0.65) * s); c.lineTo((bx + cos(b) * 0.65) * s, (by + sin(b) * 0.65) * s); trait(c, '#4a3d8f', 0.95 * s); trait(c, '#9184d6', 0.66 * s); if (touches) touches.push({ type: 'bacterie', x: bx * s, y: by * s, r: 1.1 * s }); }
      c.globalAlpha = 1;
    }
    c.restore();
  }
  function gouttelette(c, x, y, r) {
    if (r < 0.5) return; ov(c, x + r * 0.08, y + r * 0.13, r * 1.03, r * 1.01, 0, 'rgba(20,70,20,.35)'); rond(c, x, y, r, rad(c, x + r * 0.3, y + r * 0.35, r * 0.05, r * 1.15, ['rgba(240,255,235,.95)', 'rgba(178,228,196,.88)', 'rgba(86,160,130,.9)'])); trait(c, 'rgba(24,84,70,.8)', r * 0.03);
    ov(c, x - r * 0.45, y - r * 0.5, r * 0.24, r * 0.13, -0.75, 'rgba(255,255,255,.95)'); rond(c, x - r * 0.66, y - r * 0.16, r * 0.055, 'rgba(255,255,255,.9)');
  }
  function monde(c, qui, champ, R, t, touches) { (qui === 'mare' ? mondeMare : mondeFeuille)(c, champ, R, t || 0, touches); }

  /* ═════════════ LES PRÉPARATIONS (à l'échelle, comme au microscope) ═════════════ */
  function briques(c, champ, R, L, l, g, f) {   // rangées de cellules allongées : f(x, y, L, l, i, j)
    var s = 2 * R / champ, d = champ / 2 * 1.75, i, j; for (j = Math.floor(-d / l); j * l < d; j++) for (i = Math.floor(-d / L) - 1; i * L < d; i++) f((i + 0.5 * (j & 1) + g * (h(j, 1) - 0.5)) * L * s, j * l * s, L * s, l * s, i, j, s);
  }
  function lame(c, qui, champ, R) {   // peint 1,75 fois le champ, pour pouvoir déplacer la lame
    var d = R * 1.75, s = 2 * R / champ, i;
    if (qui === 'oignon') {
      c.fillStyle = '#fff6dc'; c.fillRect(-d, -d, 2 * d, 2 * d); c.save(); c.rotate(0.22);
      briques(c, champ, R * 1.1, 300, 72, 0.7, function (x, y, L, l, i, j, s) {
        c.beginPath(); c.moveTo(x, y); c.lineTo(x + L, y); c.lineTo(x + L * 1.06, y + l / 2); c.lineTo(x + L, y + l); c.lineTo(x, y + l); c.lineTo(x + L * 0.06, y + l / 2); c.closePath();
        c.fillStyle = ['#fde9b4', '#fbe0a0', '#fff0c8'][(i * 7 + j * 3 & 0xff) % 3]; c.fill(); trait(c, '#b57f2c', max(0.6, 4.2 * s)); if (champ < 1500) trait(c, '#f0c877', 1.8 * s);
        var nx = x + L * (0.3 + 0.4 * h(i, j, 2)), ny = y + l * (h(i, j, 3) > 0.5 ? 0.27 : 0.73), r = 8 * s; if (r > 2.5) noyau(c, nx, ny, r); else rond(c, nx, ny, max(r, 0.7), '#8a5a9c');
        if (champ < 900) for (var k = 0; k < 9; k++) rond(c, x + L * (0.1 + 0.8 * h(k, i, j)), y + l * (0.12 + 0.76 * h(k, j, i + 3)), 1.3 * s, 'rgba(181,127,44,.45)');
      }); c.restore();
    } else if (qui === 'elodee') {
      c.fillStyle = '#eef9ee'; c.fillRect(-d, -d, 2 * d, 2 * d); c.save(); c.rotate(-0.4);
      var bord = 1250; c.beginPath(); c.rect(-d * 1.5, -bord * s, d * 3, 2 * bord * s); c.fillStyle = '#d5edae'; c.fill(); c.clip();
      briques(c, champ, R * 1.25, 95, 34, 0.7, function (x, y, L, l, i, j, s) {
        if (abs(y / s) > bord + 40) return; var k, a, g = 2.6 * s; c.beginPath(); c.rect(x, y, L, l); c.fillStyle = '#dff2b8'; c.fill(); trait(c, '#6f9c3c', max(0.4, 2.6 * s));
        if (g < 0.9) { c.fillStyle = 'rgba(66,146,52,.75)'; c.fillRect(x + L * 0.08, y + l * 0.15, L * 0.84, l * 0.7); return; }
        for (k = 0; k < 15; k++) { a = (k + 0.7 * h(k, i, j)) / 15 * PI2; chloroplaste(c, x + L / 2 + cos(a) * L * 0.39 + (h(k, j, i) - 0.5) * L * 0.12, y + l / 2 + sin(a) * l * 0.31, g * 1.1, a + 1.57, champ < 500 && R > 60); }
        rond(c, x + L * 0.5, y + l * 0.5, 3.6 * s, 'rgba(160,145,205,.75)');
      });
      c.fillStyle = 'rgba(120,170,60,.35)'; c.fillRect(-d * 1.5, -110 * s, d * 3, 220 * s); ligne(c, -d * 1.5, -bord * s, d * 1.5, -bord * s, '#4d8a30', 16 * s); ligne(c, -d * 1.5, bord * s, d * 1.5, bord * s, '#4d8a30', 16 * s); c.restore();
    } else {
      c.fillStyle = '#e4f5e6'; c.fillRect(-d, -d, 2 * d, 2 * d);
      for (i = 0; i < 120; i++) { var x = (h(i, 1) - 0.5) * 7800, y = (h(i, 2) - 0.5) * 7800; if (abs(x * s) < d && abs(y * s) < d) rond(c, x * s, y * s, max(0.6, (3 + 5 * h(i, 3)) * s), i % 3 ? 'rgba(90,140,70,.5)' : 'rgba(150,110,60,.45)'); }
      [[-1500, 1300, -0.35], [900, -1700, 0.3], [40, 170, -0.3]].forEach(function (f) { c.save(); c.translate(f[0] * s, f[1] * s); c.rotate(f[2]); c.scale(40 * s, 40 * s); spirogyre(c, -130, 130); c.restore(); });
      [['paramecie', 10, -40, 220, 0.5], ['paramecie', -900, -500, 230, 2.4], ['paramecie', 1100, 500, 210, -0.8], ['rotifere', 480, -330, 330, -0.8], ['amibe', -520, 330, 400, 0.4], ['daphnie', 1500, 1500, 1500, -0.6], ['cyclope', -1500, -1500, 1100, 0.7], ['diatomee', -140, -110, 60, 0.9], ['diatomee', 120, 30, 65, -0.7], ['closterie', -640, -120, 200, 0.5], ['diatomee', 700, 200, 70, 0.2], ['euglene', 130, -130, 55, 1.1]].forEach(function (p) { if (abs(p[1] * s) < d + p[3] * s && abs(p[2] * s) < d + p[3] * s) bete(c, p[0], p[1] * s, p[2] * s, p[3] * s, p[4], 1); });
    }
  }

  // la même image, de plus en plus floue : calculée une seule fois, pour que la mise au point ne coûte que deux dessins par image
  function flous(net) {
    var L = [net], n = net.width, src = net, k, D = [2, 4, 8, 14, 24];
    for (k = 0; k < D.length; k++) {
      var w = max(12, Math.round(n / D[k])), a = document.createElement('canvas'), b = document.createElement('canvas'), ca, cb, i, w0 = L.length > 1 ? L[L.length - 1] : src; a.width = a.height = b.width = b.height = w; ca = a.getContext('2d'); cb = b.getContext('2d');
      ca.imageSmoothingQuality = 'high'; ca.drawImage(w0, 0, 0, w, w); for (i = 0; i < 3; i++) { cb.globalAlpha = 1; cb.drawImage(a, 0, 0); [[1, 0], [0, 1], [-1, 0], [0, -1]].forEach(function (o, j) { cb.globalAlpha = 1 / (j + 2); cb.drawImage(a, o[0], o[1]); }); ca.globalAlpha = 1; ca.drawImage(b, 0, 0); }
      L.push(a);
    }
    return L;
  }

  function peindre(c, id, R, t) { if (!V[id]) return; c.save(); if (!ENTIER[id]) c.scale(R, R); c.lineCap = c.lineJoin = 'round'; V[id](c, t || 0, R); c.restore(); }
  var api = { peindre: peindre, preparer: preparer, bete: bete, monde: monde, lame: lame, planche: planche, flous: flous, spirogyre: spirogyre, fondClair: fondClair, poussieres: poussieres, flocon: flocon, existe: function (id) { return Object.prototype.hasOwnProperty.call(V, id); }, betes: Object.keys(B), PEUPLE: PEUPLE, liste: Object.keys(V), V: V, outils: { h: h, trace: trace, rond: rond, ov: ov, trait: trait, ligne: ligne, rad: rad, noyau: noyau } };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Vues = api;
})(typeof window !== 'undefined' ? window : this);
