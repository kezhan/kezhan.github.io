// Le microscope magique : les vues de la troisième série (sang, neurone, muscle, virus, ADN, division…), dans un cercle de rayon 1.
(function (racine) {
  'use strict';
  var U = typeof module !== 'undefined' && module.exports ? require('./vues.js') : racine.Vues, V = U.V, o = U.outils, h = o.h, trace = o.trace, rond = o.rond, ov = o.ov, trait = o.trait, ligne = o.ligne, rad = o.rad, noyau = o.noyau, PI2 = Math.PI * 2, sin = Math.sin, cos = Math.cos;
  function fond(c, l) { U.fondClair(c, l); }
  function tache(x, y, r, n, g, k) { var p = [], i, a, q; for (i = 0; i < n; i++) { a = i / n * PI2; q = r * (1 + (h(i, k || 1) - 0.5) * g); p.push([x + cos(a) * q, y + sin(a) * q]); } return p; }
  function tuyau(c, p, w, col, bord) { c.beginPath(); c.moveTo(p[0][0], p[0][1]); for (var i = 1; i < p.length - 1; i++) c.quadraticCurveTo(p[i][0], p[i][1], (p[i][0] + p[i + 1][0]) / 2, (p[i][1] + p[i + 1][1]) / 2); c.lineTo(p[p.length - 1][0], p[p.length - 1][1]); if (bord) trait(c, bord, w + 0.03); trait(c, col, w); }
  function rouge(c, x, y, r, a) { ov(c, x, y, r, r * (0.72 + 0.28 * abs1(cos(a * 3))), a, '#d8433f'); trait(c, '#9c2523', 0.014); ov(c, x, y, r * 0.5, r * 0.5 * (0.72 + 0.28 * abs1(cos(a * 3))), a, '#ef8f86'); }
  function abs1(x) { return x < 0 ? -x : x; }
  function lobes(c, x, y, r) { [[-0.42, -0.2], [0.06, 0.3], [0.44, -0.16]].forEach(function (q, i, l) { if (i) ligne(c, x + l[i - 1][0] * r, y + l[i - 1][1] * r, x + q[0] * r, y + q[1] * r, '#7460ad', r * 0.16); }); [[-0.42, -0.2], [0.06, 0.3], [0.44, -0.16]].forEach(function (q) { rond(c, x + q[0] * r, y + q[1] * r, r * 0.3, '#9a86cd'); trait(c, '#574590', r * 0.05); }); }
  function globuleBlanc(c, x, y, r, k) { trace(c, tache(x, y, r, 16, 0.18, k)); c.fillStyle = rad(c, x, y, r * 0.1, r, ['#ffffff', '#e9e4fa', '#cfc6ee']); c.fill(); trait(c, '#7f70b8', 0.018); lobes(c, x, y, r); }
  function baton(c, x, y, l, a, col) { c.save(); c.translate(x, y); c.rotate(a); c.beginPath(); c.moveTo(-l / 2, 0); c.lineTo(l / 2, 0); trait(c, '#3c2a6b', l * 0.5); trait(c, col || '#8b6fd0', l * 0.4); c.restore(); }

  V.sang = function (c) {
    fond(c, ['#fff6ec', '#fde5d8', '#f3c4b4']); var i, x, y, P = [];
    for (i = 0; i < 160 && P.length < 26; i++) { x = h(i, 31) * 2 - 1; y = h(i, 32) * 2 - 1; if (Math.hypot(x - 0.28, y + 0.2) < 0.5 || P.some(function (q) { return Math.hypot(q[0] - x, q[1] - y) < 0.29; })) continue; P.push([x, y]); rouge(c, x, y, 0.15, h(i, 33) * 6); }
    globuleBlanc(c, 0.28, -0.2, 0.3, 4); [[-0.12, -0.1], [-0.05, 0.02], [0.62, 0.24], [0.02, -0.55]].forEach(function (q, k) { ov(c, q[0], q[1], 0.045, 0.032, k, '#b89be0'); trait(c, '#6b4fa0', 0.012); });
  };
  V.blanc = function (c) {
    fond(c, ['#fff6ec', '#fde5d8', '#f3c4b4']); rouge(c, -0.78, -0.55, 0.24, 1); rouge(c, 0.72, 0.7, 0.24, 2.2); rouge(c, -0.7, 0.72, 0.22, 0.4);
    var p = tache(-0.08, 0, 0.55, 18, 0.2, 7); p[17] = [0.62, -0.26]; p[0] = [0.52, -0.02]; p[1] = [0.66, 0.24]; trace(c, p); c.fillStyle = rad(c, -0.1, 0, 0.1, 0.8, ['#ffffff', '#e9e4fa', '#cfc6ee']); c.fill(); trait(c, '#7f70b8', 0.022); lobes(c, -0.18, 0, 0.42);
    baton(c, 0.64, 0, 0.16, 0.5, '#4fae5c'); baton(c, 0.82, -0.2, 0.16, 1.4, '#4fae5c'); baton(c, 0.86, 0.22, 0.16, -0.5, '#4fae5c');
  };
  V.neurone = function (c) {
    fond(c, ['#26406b', '#152a4e', '#0a1730']); var or = '#ffc861', bo = '#a8641a';
    [[[-0.4, -0.2], [-0.6, -0.5], [-0.62, -0.85]], [[-0.5, -0.62], [-0.8, -0.7], [-0.98, -0.6]], [[-0.45, -0.15], [-0.8, -0.2], [-1, -0.08]], [[-0.72, -0.18], [-0.85, 0.1], [-1, 0.24]], [[-0.35, 0], [-0.5, 0.4], [-0.75, 0.66]], [[-0.5, 0.36], [-0.38, 0.66], [-0.42, 0.95]], [[-0.25, -0.3], [-0.12, -0.6], [-0.2, -0.95]], [[-0.15, -0.52], [0.05, -0.7], [0.12, -0.92]]].forEach(function (p) { tuyau(c, p, 0.055, or, bo); });
    tuyau(c, [[-0.2, -0.05], [0.1, 0.1], [0.35, 0.02], [0.62, 0.3]], 0.06, or, bo); [[0.02, 0.05, 0.2], [0.22, 0.05, -0.15], [0.42, 0.1, 0.5]].forEach(function (q) { ov(c, q[0], q[1], 0.1, 0.055, q[2], '#e7f2ff'); trait(c, '#6c93c4', 0.014); });
    [[0.9, 0.18], [0.92, 0.42], [0.76, 0.6]].forEach(function (q) { tuyau(c, [[0.58, 0.26], [(0.6 + q[0]) / 2, (0.3 + q[1]) / 2 - 0.03], q], 0.035, or, bo); rond(c, q[0], q[1], 0.045, or); trait(c, bo, 0.014); });
    trace(c, tache(-0.35, -0.14, 0.27, 11, 0.3, 9)); c.fillStyle = rad(c, -0.4, -0.2, 0.05, 0.34, ['#ffe9b8', '#ffc861', '#f0a63a']); c.fill(); noyau(c, -0.35, -0.14, 0.11);
  };
  V.muscle = function (c) {
    fond(c, ['#ffe9e4', '#f9cfc6', '#e6a297']); c.save(); c.rotate(-0.3);
    for (var j = -3; j <= 3; j++) { var y = j * 0.36; c.beginPath(); c.rect(-1.6, y - 0.16, 3.2, 0.32); c.fillStyle = j % 2 ? '#e8746a' : '#ef8479'; c.fill(); for (var i = -26; i < 26; i++) ligne(c, i * 0.06, y - 0.155, i * 0.06, y + 0.155, 'rgba(150,34,40,.5)', 0.02); ligne(c, -1.6, y - 0.16, 1.6, y - 0.16, '#9b2f2f', 0.02); ligne(c, -1.6, y + 0.16, 1.6, y + 0.16, '#9b2f2f', 0.02); [-0.75, 0, 0.7].forEach(function (x, k) { ov(c, x + (j % 2) * 0.25, y + (k % 2 ? 0.11 : -0.11), 0.09, 0.035, 0, '#9a86cd'); trait(c, '#574590', 0.012); }); }
    c.restore();
  };
  V.stomate = function (c) {
    fond(c, ['#eaf7cf', '#cfeaa2', '#a3cf73']); var i; for (i = 0; i < 30; i++) { trace(c, tache((i % 6 - 2.5) * 0.42 + (Math.floor(i / 6) % 2) * 0.2, (Math.floor(i / 6) - 2) * 0.44, 0.25, 9, 0.25, i)); c.fillStyle = i % 3 ? '#d3eda9' : '#c6e597'; c.fill(); trait(c, '#6f9c3c', 0.02); }
    [[-0.34, -0.3, 0.4, 0.34], [0.42, 0.34, -0.5, 0.3]].forEach(function (s) { c.save(); c.translate(s[0], s[1]); c.rotate(s[2]); c.scale(s[3], s[3]); ov(c, 0, 0, 1, 0.72, 0, '#7cbd45'); trait(c, '#3f7a26', 0.06); ov(c, 0, 0, 0.62, 0.24, 0, '#1c3a24'); trait(c, '#3f7a26', 0.06); ligne(c, -1, 0, -0.62, 0, '#3f7a26', 0.05); ligne(c, 0.62, 0, 1, 0, '#3f7a26', 0.05); for (var k = 0; k < 12; k++) { var a = (k + 0.5) / 12 * PI2; ov(c, cos(a) * 0.8, sin(a) * 0.49, 0.09, 0.06, a, '#2f8a3e'); } c.restore(); });
  };
  V.animale = function (c) {   // une cellule animale, en coupe
    fond(c, ['#fffaf0', '#fbe6d2', '#e9c3a5']); trace(c, tache(0, 0, 0.82, 14, 0.16, 5)); c.fillStyle = rad(c, -0.2, -0.2, 0.1, 1, ['#fff0f3', '#ffd9de', '#f6b4bf']); c.fill(); trait(c, '#b0596c', 0.035);
    [[-0.5, -0.3, 0.5], [0.45, -0.45, -0.6], [0.52, 0.28, 1.1], [-0.42, 0.45, -0.3], [0.05, 0.62, 0.1]].forEach(function (q) { c.save(); c.translate(q[0], q[1]); c.rotate(q[2]); ov(c, 0, 0, 0.15, 0.08, 0, '#ffb057'); trait(c, '#a8571a', 0.018); c.beginPath(); c.moveTo(-0.1, 0.03); for (var i = 1; i < 7; i++) c.lineTo(-0.1 + i * 0.033, i % 2 ? -0.045 : 0.04); trait(c, '#a8571a', 0.014); c.restore(); });
    [[0.2, -0.62], [-0.62, 0.1], [0.62, -0.1], [-0.15, 0.55]].forEach(function (q) { rond(c, q[0], q[1], 0.05, '#bfe3f7'); trait(c, '#5b93b8', 0.012); }); noyau(c, 0, -0.04, 0.28); rond(c, 0.06, 0, 0.08, '#574590');
  };
  V.bacterie = function (c) {   // une seule bactérie : pas de noyau
    fond(c, ['#eefcf4', '#cdeedd', '#93cdb5']); [[0.62, -0.1, 0.3], [0.62, 0.04, 0.05], [0.6, 0.16, -0.25]].forEach(function (q) { c.beginPath(); c.moveTo(q[0] - 0.1, q[1]); for (var i = 1; i < 14; i++) c.lineTo(q[0] - 0.1 + i * 0.045, q[1] + sin(i * 0.9 + q[2] * 9) * 0.05 - q[2] * i * 0.05); trait(c, '#2c6e58', 0.022); });
    c.beginPath(); c.moveTo(-0.45, 0); c.lineTo(0.28, 0); trait(c, '#2c6e58', 0.78); trait(c, '#79c9a2', 0.7); trait(c, '#a9e2c3', 0.58);
    c.beginPath(); for (var i = 0; i <= 60; i++) { var a = i / 60 * PI2, r = 1 + 0.32 * sin(a * 7); c[i ? 'lineTo' : 'moveTo'](-0.08 + cos(a) * 0.34 * r, sin(a) * 0.12 * r); } c.closePath(); trait(c, '#7f3fae', 0.035);
    for (i = 0; i < 34; i++) { var x = -0.68 + h(i, 51) * 1.2, y = (h(i, 52) - 0.5) * 0.46; if (abs1(y) > 0.17 || x < -0.5 || x > 0.36) rond(c, x, y, 0.016, '#2c6e58'); }
  };
  V.virus = function (c) {
    fond(c, ['#34305c', '#1f1c40', '#100e26']); [[-0.12, 0.04, 0.46], [0.66, -0.6, 0.2], [0.7, 0.62, 0.17], [-0.8, -0.68, 0.15]].forEach(function (v) { for (var i = 0; i < 18; i++) { var a = i / 18 * PI2, x = v[0] + cos(a) * v[2] * 1.28, y = v[1] + sin(a) * v[2] * 1.28; ligne(c, v[0] + cos(a) * v[2], v[1] + sin(a) * v[2], x, y, '#ff9aa8', v[2] * 0.07); rond(c, x, y, v[2] * 0.11, '#ff5d73'); } rond(c, v[0], v[1], v[2], rad(c, v[0] - v[2] * 0.3, v[1] - v[2] * 0.3, v[2] * 0.1, v[2] * 1.2, ['#d9f2b4', '#8ec75a', '#4f8a35'])); trait(c, '#2e5a1e', v[2] * 0.05); for (i = 0; i < 9; i++) rond(c, v[0] + (h(i, 61) - 0.5) * v[2] * 1.3, v[1] + (h(i, 62) - 0.5) * v[2] * 1.3, v[2] * 0.07, '#ff7d8e'); });
  };
  V.adn = function (c) {   // la double hélice : A avec T, C avec G
    fond(c, ['#e8f4ff', '#c3e0f8', '#8dbce4']); c.save(); c.rotate(0.5); var i, y, k, col = [['#ff6b5a', '#ffd23f'], ['#46b5e8', '#5bbf55'], ['#ffd23f', '#ff6b5a'], ['#5bbf55', '#46b5e8']];
    for (i = -11; i <= 11; i++) { y = i * 0.115; k = cos(i * 0.42) * 0.38; ligne(c, -k, y, 0, y, col[(i + 44) % 4][0], 0.05); ligne(c, 0, y, k, y, col[(i + 44) % 4][1], 0.05); }
    [1, -1].forEach(function (s) { c.beginPath(); for (i = -60; i <= 60; i++) c[i > -60 ? 'lineTo' : 'moveTo'](cos(i * 0.0921) * 0.38 * s, i * 0.0252); trait(c, '#1d3f73', 0.12); trait(c, s > 0 ? '#5a8fe0' : '#8a6fe0', 0.08); }); c.restore();
  };

  /* la division d'une cellule, en quatre images */
  function chromo(c, x, y, l, a, col) { c.save(); c.translate(x, y); c.rotate(a); ligne(c, -l * 0.28, -l * 0.5, l * 0.28, l * 0.5, '#3c2a6b', l * 0.34); ligne(c, l * 0.28, -l * 0.5, -l * 0.28, l * 0.5, '#3c2a6b', l * 0.34); ligne(c, -l * 0.28, -l * 0.5, l * 0.28, l * 0.5, col, l * 0.22); ligne(c, l * 0.28, -l * 0.5, -l * 0.28, l * 0.5, col, l * 0.22); c.restore(); }
  function vee(c, x, y, l, s, col) { c.beginPath(); c.moveTo(x + s * l * 0.5, y - l * 0.4); c.lineTo(x, y); c.lineTo(x + s * l * 0.5, y + l * 0.4); trait(c, '#3c2a6b', l * 0.3); trait(c, col, l * 0.18); }
  var CC = ['#e8574a', '#4a90e0', '#f0a63a', '#5bbf55'];
  function corps(c, x, y, a, b) { ov(c, x, y, a, b, 0, rad(c, x - a * 0.2, y - b * 0.2, 0.05, a * 1.2, ['#fffdf5', '#e4f2fb', '#b6d8ee'])); trait(c, '#3d7ba3', 0.035); }
  function fuseau(c) { for (var i = -3; i <= 3; i++) { c.beginPath(); c.moveTo(-0.66, 0); c.quadraticCurveTo(0, i * 0.2, 0.66, 0); trait(c, 'rgba(61,123,163,.45)', 0.014); } rond(c, -0.66, 0, 0.035, '#3d7ba3'); rond(c, 0.66, 0, 0.035, '#3d7ba3'); }
  var F = ['#f4fbff', '#d8ecf6', '#a5cbdf'];
  V.mitose1 = function (c) { fond(c, F); corps(c, 0, 0, 0.78, 0.7); c.setLineDash([0.07, 0.06]); rond(c, 0, 0, 0.44); trait(c, '#7460ad', 0.022); c.setLineDash([]); chromo(c, -0.18, -0.14, 0.26, 0.4, CC[0]); chromo(c, 0.16, -0.16, 0.26, -0.7, CC[1]); chromo(c, 0.18, 0.18, 0.2, 1.2, CC[2]); chromo(c, -0.15, 0.2, 0.2, -0.2, CC[3]); };
  V.mitose2 = function (c) { fond(c, F); corps(c, 0, 0, 0.82, 0.7); fuseau(c); [-0.42, -0.14, 0.14, 0.42].forEach(function (y, i) { chromo(c, 0, y, i > 1 ? 0.2 : 0.24, 0, CC[i]); }); };
  V.mitose3 = function (c) { fond(c, F); corps(c, 0, 0, 0.9, 0.62); fuseau(c); [-0.32, -0.11, 0.11, 0.32].forEach(function (y, i) { vee(c, -0.42, y * 0.9, 0.17, 1, CC[i]); vee(c, 0.42, y * 0.9, 0.17, -1, CC[i]); }); };
  V.mitose4 = function (c) { fond(c, F); corps(c, -0.45, 0, 0.44, 0.52); corps(c, 0.45, 0, 0.44, 0.52); noyau(c, -0.45, 0, 0.2); noyau(c, 0.45, 0, 0.2); };
  U.liste = Object.keys(V);
  if (typeof module !== 'undefined' && module.exports) module.exports = U;
})(typeof window !== 'undefined' ? window : this);
