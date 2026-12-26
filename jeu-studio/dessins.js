// Le studio de dessin animé : tous les dessins, en SVG, sans image ni émoji. Chaque dessin tient dans un cadre de 160 sur 120.
//   Dessins.image('fleur@500')   l'intérieur du SVG pour une clé (film@millièmes, ou dessin:réglages)
//   Dessins.svg(dedans, vb, cls) le SVG complet
//   Dessins.geo                  ce qu'on voit vraiment sur une image (le ballon touche-t-il le sol ?), pour verifier.js
// Grigri le gribouillis est un personnage original : une boule bleue gribouillée, trois cheveux, un pied clair, un pied foncé.
(function (racine) {
  'use strict';
  var E = '#2b3358', PI = Math.PI;
  function r1(x) { return Math.round(x * 10) / 10; }
  function c01(x) { return x < 0 ? 0 : x > 1 ? 1 : x; }
  function sin(t) { return Math.sin(2 * PI * t); }
  function cos(t) { return Math.cos(2 * PI * t); }
  function hex(n) { n = Math.round(n); return (n < 16 ? '0' : '') + n.toString(16); }
  function mix(a, b, t) { var s = ''; for (var i = 1; i < 7; i += 2) s += hex(parseInt(a.substr(i, 2), 16) * (1 - t) + parseInt(b.substr(i, 2), 16) * t); return '#' + s; }
  function rond(x, y, r, f, plus) { return '<circle cx="' + r1(x) + '" cy="' + r1(y) + '" r="' + r1(r) + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function ell(x, y, rx, ry, f, plus) { return '<ellipse cx="' + r1(x) + '" cy="' + r1(y) + '" rx="' + r1(rx) + '" ry="' + r1(ry) + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function rect(x, y, w, h, f, plus) { return '<rect x="' + r1(x) + '" y="' + r1(y) + '" width="' + r1(w) + '" height="' + r1(h) + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function trait(d, c, w, plus) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + (w || 2) + '" stroke-linecap="round" stroke-linejoin="round"' + (plus || '') + '/>'; }
  function forme(d, f, plus) { return '<path d="' + d + '" fill="' + f + '"' + (plus == null ? ' stroke="' + E + '" stroke-width="1.6" stroke-linejoin="round"' : plus) + '/>'; }
  function g(tr, dedans, plus) { return '<g transform="' + tr + '"' + (plus || '') + '>' + dedans + '</g>'; }
  var CT = ' stroke="' + E + '" stroke-width="1.6"';

  /* ───────── Grigri ───────── */
  function grigri(p) {
    p = p || {};
    var x = p.x == null ? 80 : p.x, y = p.y == null ? 102 : p.y, s = p.s || 1, ex = p.ex || 1, ey = p.ey || 1, pr = p.profil ? 1 : 0;
    var bas = p.assis ? 13 : (p.bas || 0), cy = -30 + bas, hx = pr ? 1.5 : 6, sx = pr ? 3 : 15, dx = pr ? 4 : 0;
    var bg = p.bg == null ? 12 : p.bg, bd = p.bd == null ? 12 : p.bd, jg = p.jg || 0, jd = p.jd || 0, L = 16 - bas;
    var yeux = p.yeux || 'o', bouche = p.bouche || 'sourire', so = p.sourcils || '', rx = p.rx == null ? (pr ? 1.4 : 0) : p.rx, ry = p.ry || 0, o = '';
    function jambe(cote, a, leve, coul, pied) {
      var X = cote * hx, Y = cy + 14, fx, fy;
      if (p.assis) { fx = X + cote * 5 + 13; fy = -3; if (!pr) { fx = cote * 13; fy = -2; } }
      else { fx = X + Math.max(L, 5) * Math.sin(a * PI / 180) + (bas && !pr ? cote * 4 : 0); fy = Math.min(0, Y + Math.max(L, 5) * Math.cos(a * PI / 180)) - (leve || 0); }
      return trait('M' + r1(X) + ' ' + r1(Y) + 'L' + r1(fx) + ' ' + r1(fy - 2), coul, 3) + ell(fx + (pr ? 2.5 : cote * 1.5), fy - 2, 5.5, 3.2, pied, CT);
    }
    function bras(cote, a, coul) {
      var X = cote * sx, Y = cy + 1, sg = pr ? 1 : cote, hxx = X + sg * 13 * Math.sin(a * PI / 180), hy = Y + 13 * Math.cos(a * PI / 180);
      return trait('M' + r1(X) + ' ' + r1(Y) + 'L' + r1(hxx) + ' ' + r1(hy), coul, 3) + rond(hxx, hy, 3, '#57b4e8', CT);
    }
    // le côté loin (gauche) : plus foncé, dessiné derrière le corps
    o += jambe(-1, jg, p.lg, '#59628f', '#c46f1c') + bras(-1, bg, '#59628f');
    if (pr) o += jambe(1, jd, p.ld, E, '#ffb347');
    // le corps gribouillé et les trois cheveux
    o += trait('M-4 ' + r1(cy - 16) + 'q-6 -8 -1 -12M0 ' + r1(cy - 17) + 'q1 -10 6 -11M4 ' + r1(cy - 16) + 'q8 -4 9 -9', E, 1.8);
    o += forme('M0 ' + r1(cy - 17) + 'c11 -1 18 7 17 17c0 10 -8 17 -17 17c-10 1 -18 -7 -17 -17c0 -9 7 -17 17 -17z', '#57b4e8', ' stroke="' + E + '" stroke-width="2" stroke-linejoin="round"');
    o += trait('M-11 ' + r1(cy + 6) + 'c4 6 12 8 19 3M-13 ' + r1(cy - 2) + 'c1 -6 5 -10 10 -11', '#8fd3f7', 1.6) + trait('M8 ' + r1(cy + 11) + 'c4 -2 6 -5 7 -9', '#3d94c9', 1.6);
    // le visage
    var fx = dx, ey0 = cy - 4, k;
    for (k = -1; k <= 1; k += 2) {
      var ox = fx + k * 6.5;
      if (yeux === 'f') o += trait('M' + r1(ox - 4) + ' ' + r1(ey0 - 1) + 'q4 4.500 8 0', E, 1.8);
      else if (yeux === 'r') o += trait('M' + r1(ox - 4) + ' ' + r1(ey0 + 1) + 'q4 -5.500 8 0', E, 1.8);
      else o += ell(ox, ey0, 5, yeux === 'g' ? 7 : 6, '#fff', ' stroke="' + E + '" stroke-width="1.2"') + rond(ox + rx, ey0 + 0.5 + ry, yeux === 'g' ? 1.7 : 2.3, E);
      if (so === 'ronds') o += trait('M' + r1(ox - 4) + ' ' + r1(cy - 12) + 'q4 -4.500 8 0', E, 1.8);
      if (so === 'fronces') o += trait('M' + r1(ox + k * 4.5) + ' ' + r1(cy - 15) + 'L' + r1(ox - k * 3.5) + ' ' + r1(cy - 10.5), E, 2.2);
      if (so === 'tombants') o += trait('M' + r1(ox + k * 4.5) + ' ' + r1(cy - 10.5) + 'L' + r1(ox - k * 3.5) + ' ' + r1(cy - 15), E, 2.2);
    }
    if (yeux !== 'f' || true) o += rond(fx - 12.5, cy + 4, 2.4, '#ff9db0', ' opacity=".7"') + rond(fx + 12.5, cy + 4, 2.4, '#ff9db0', ' opacity=".7"');
    var my = cy + 7;
    if (bouche === 'ligne') o += trait('M' + r1(fx - 4) + ' ' + r1(my) + 'h8', E, 1.8);
    if (bouche === 'sourire') o += trait('M' + r1(fx - 6) + ' ' + r1(my - 2) + 'q6 7 12 0', E, 1.8);
    if (bouche === 'envers') o += trait('M' + r1(fx - 6) + ' ' + r1(my + 3) + 'q6 -7 12 0', E, 1.8);
    if (bouche === 'rire') o += forme('M' + r1(fx - 7) + ' ' + r1(my - 3) + 'q7 13 14 0z', '#8c2f45') + ell(fx, my + 2, 3, 1.6, '#ff8fa3');
    if (bouche === 'ronde') o += ell(fx, my + 1, 3.2, 4.2, '#8c2f45', CT);
    if (!pr) o += jambe(1, jd, p.ld, E, '#ffb347');
    o += bras(1, bd, E);
    return g('translate(' + r1(x) + ' ' + r1(y) + ')' + (p.rot ? ' rotate(' + r1(p.rot) + ')' : '') + ' scale(' + r1(s * ex * 100) / 100 + ' ' + r1(s * ey * 100) / 100 + ')', o);
  }

  /* ───────── décors et objets ───────── */
  function pre(ciel) { return rect(0, 0, 160, 120, ciel || '#cfeefc') + rond(136, 22, 11, '#ffd75e') + forme('M0 98q40 -10 80 -3t80 -1v26H0z', '#8fd18a', '') + rect(0, 104, 160, 16, '#7cc477'); }
  function plage() { return rect(0, 0, 160, 120, '#cdeffd') + rond(28, 22, 11, '#ffd75e') + rect(0, 62, 160, 30, '#5ab6e6') + trait('M8 72q6 -4 12 0t12 0M96 80q6 -4 12 0t12 0M60 68q5 -3 10 0', '#fff', 1.6) + forme('M0 90q50 -8 160 0v30H0z', '#f6dd9c', '') + forme('M124 104l8 -12l8 12z', '#e9c46a') + rond(22, 108, 2, '#e9a23b') + rond(60, 113, 1.6, '#e9a23b'); }
  function nuit() { var s = rect(0, 0, 160, 120, '#2e3466'); [[14, 16], [40, 34], [66, 12], [98, 28], [150, 44], [120, 10], [26, 58], [142, 76]].forEach(function (p, i) { s += rond(p[0], p[1], i % 2 ? 1.2 : 1.8, '#fff3b0'); }); return s + rond(130, 26, 12, '#fff3b0') + rond(135, 22, 10, '#2e3466') + forme('M0 98q40 -8 80 -2t80 -2v26H0z', '#4a5a8f', ''); }
  var LIEUX = { pre: pre, plage: plage, nuit: nuit };
  function nuage(x, y, s, f) { return g('translate(' + x + ' ' + y + ') scale(' + s + ')', ell(0, 0, 16, 8, f) + rond(-8, -5, 8, f) + rond(4, -8, 10, f)); }
  function arbre(x, y, s, f) { return g('translate(' + x + ' ' + y + ') scale(' + (s || 1) + ')', rect(-3.5, -26, 7, 26, '#9c6b3f', CT) + rond(0, -38, 17, f || '#4fae6a', CT) + rond(-11, -28, 10, f || '#4fae6a', CT) + rond(11, -29, 11, f || '#4fae6a', CT) + rond(0, -34, 13, f || '#4fae6a')); }
  function oiselet(x, y, s, aile, f) { return g('translate(' + r1(x) + ' ' + r1(y) + ') scale(' + (s || 1) + ')', forme('M-9 2l-8 -3l2 7z', f || '#f0a030') + ell(0, 0, 10, 8, f || '#ffcf4a', CT) + rond(7, -6, 6, f || '#ffcf4a', CT) + forme('M12 -7l7 2l-7 3z', '#f08030') + rond(8.5, -7.5, 1.3, E) + forme('M-5 -1q4 ' + r1(aile == null ? 7 : aile) + ' 9 0z', '#f0a030')); }
  function ballon(x, y, r, ex, ey, f) { return g('translate(' + r1(x) + ' ' + r1(y) + ') scale(' + r1((ex || 1) * 100) / 100 + ' ' + r1((ey || 1) * 100) / 100 + ')', rond(0, 0, r, f || '#ef5b5b', CT) + trait('M' + r1(-r * 0.95) + ' 0q' + r1(r * 0.95) + ' ' + r1(r * 0.5) + ' ' + r1(r * 1.9) + ' 0', '#fff', r * 0.16) + ell(-r * 0.35, -r * 0.45, r * 0.22, r * 0.14, '#fff', ' opacity=".8"')); }
  function etoile(x, y, r, f) { var d = ''; for (var i = 0; i < 10; i++) { var a = -PI / 2 + i * PI / 5, q = i % 2 ? r * 0.45 : r; d += (i ? 'L' : 'M') + r1(x + q * Math.cos(a)) + ' ' + r1(y + q * Math.sin(a)); } return forme(d + 'z', f || '#ffd75e'); }
  function chocs(x, y, r) { var d = ''; for (var i = 0; i < 5; i++) { var a = -PI + i * PI / 4; d += 'M' + r1(x + r * Math.cos(a)) + ' ' + r1(y + r * Math.sin(a)) + 'L' + r1(x + r * 1.7 * Math.cos(a)) + ' ' + r1(y + r * 1.7 * Math.sin(a)); } return trait(d, '#f08030', 2); }

  /* ───────── les films : t de 0 à 1 ───────── */
  var F = {}, geo = {};
  F.fleur = function (t) {
    var h = 8 + 56 * t, y = 100 - h, fe = c01((t - 0.15) / 0.35) * 11, pe = c01((t - 0.55) / 0.45) * 9, o = pre(), i;
    o += ell(80, 101, 20, 5, '#9c6b3f') + trait('M80 100q' + r1(-6 * t) + ' ' + r1(-h / 2) + ' 0 ' + r1(-h), '#3f9d5a', 3);
    if (fe > 0.5) o += forme('M79 ' + r1(100 - h * 0.4) + 'q' + r1(-fe) + ' ' + r1(-fe) + ' ' + r1(-fe * 1.7) + ' ' + r1(-fe * 0.2) + 'q' + r1(fe * 0.8) + ' ' + r1(fe * 0.6) + ' ' + r1(fe * 1.7) + ' ' + r1(fe * 0.2) + 'z', '#5fc27a') + forme('M79 ' + r1(100 - h * 0.6) + 'q' + r1(fe) + ' ' + r1(-fe) + ' ' + r1(fe * 1.7) + ' ' + r1(-fe * 0.2) + 'q' + r1(-fe * 0.8) + ' ' + r1(fe * 0.6) + ' ' + r1(-fe * 1.7) + ' ' + r1(fe * 0.2) + 'z', '#5fc27a');
    if (pe > 0) for (i = 0; i < 6; i++) o += rond(80 + pe * 1.15 * Math.cos(i * PI / 3), y + pe * 1.15 * Math.sin(i * PI / 3), pe * 0.8, '#ff8fb5', CT);
    return o + rond(80, y, 2.5 + 2.5 * t + pe * 0.3, pe > 0 ? '#ffd75e' : '#5fc27a', CT);
  };
  function rebondPos(t) { var a = Math.abs(cos(t)), v = Math.abs(sin(t)), sol = a < 0.12; return { x: 18 + 124 * t, h: (62 - 14 * t) * a, sol: sol, ex: sol ? 1.3 : 1 - 0.1 * v, ey: sol ? 0.68 : 1 + 0.2 * v }; }
  geo.rebond = function (t) { return rebondPos(t).sol; };
  F.rebond = function (t) {
    var p = rebondPos(t), y = 100 - 9 * p.ey - p.h;
    return pre() + ell(p.x, 101, 9 - p.h * 0.06, 2.4, '#5d9c5a', ' opacity=".6"') + (p.sol ? chocs(p.x, 99, 11) : '') + ballon(p.x, y, 9, p.ex, p.ey);
  };
  F.soleil = function (t) {
    var y = 104 - 72 * t, o = rect(0, 0, 160, 120, mix('#3b3f73', '#aee2fb', t)), i, d = '';
    for (i = 0; i < 8; i++) d += 'M' + r1(80 + 19 * Math.cos(i * PI / 4)) + ' ' + r1(y + 19 * Math.sin(i * PI / 4)) + 'L' + r1(80 + (21 + 8 * t) * Math.cos(i * PI / 4)) + ' ' + r1(y + (21 + 8 * t) * Math.sin(i * PI / 4));
    o += trait(d, '#ffc93c', 2.5) + rond(80, y, 16, mix('#ff9d4a', '#ffd75e', t), CT);
    return o + forme('M0 92q40 -22 84 -4t76 -6v38H0z', mix('#2f5d55', '#7cc477', t), '') + forme('M0 104q60 -12 160 0v16H0z', mix('#27504a', '#8fd18a', t), '');
  };
  F.oeuf = function (t) {
    var u = c01((t - 0.4) / 0.6), k = Math.ceil(7 * c01(t / 0.4) - 0.001), zig = [[-19, 2], [-13, -5], [-7, 3], [-1, -5], [5, 3], [11, -5], [19, 2]], d = '', i, o = pre();
    o += ell(80, 104, 34, 7, '#c9a063', CT) + trait('M52 103l8 -4M64 106l10 -3M90 106l10 -4M100 102l8 2', '#9c6b3f', 1.6);
    for (i = 0; i < zig.length; i++) d += (i ? 'L' : 'M') + (80 + zig[i][0]) + ' ' + (76 + zig[i][1]);
    if (u > 0) o += g('translate(80 ' + r1(84 - 20 * u) + ')', ell(0, 0, 13, 13, '#ffe066', CT) + rond(-4.5, -3, 1.6, E) + rond(4.5, -3, 1.6, E) + forme('M-3 1l3 4l3 -4z', '#f08030') + trait('M-2 -13q0 -5 3 -6', E, 1.4) + (u > 0.6 ? forme('M-12 2q-8 -2 -9 6q5 2 9 -1z', '#ffd23c') + forme('M12 2q8 -2 9 6q-5 2 -9 -1z', '#ffd23c') : ''));
    // la coquille est d'abord entière : la fente y avance peu à peu, puis elle se sépare en deux
    if (u === 0) return o + g('rotate(' + r1(3 * Math.sin(t * 22)) + ' 80 100)', forme('M61 78q1 -26 19 -28q18 2 19 28q2 22 -19 26q-21 -4 -19 -26z', '#fff7e6') + (k > 1 ? trait(d.split('L').slice(0, k).join('L'), E, 2.2) : ''));
    o += forme(d + 'q2 22 -19 26q-21 -4 -19 -26z', '#fff7e6');
    var haut = forme(d + 'L99 78q-1 -26 -19 -28q-18 2 -19 28z', '#fff7e6');
    o += g('translate(' + r1(30 * u) + ' ' + r1(-14 * u + 34 * u * u) + ') rotate(' + r1(70 * u) + ' 80 60)', haut);
    return o;
  };
  F.gonfle = function (t) {
    var r = 5 + 25 * t, bx = 112, by = 78 - r;
    return pre() + trait('M' + bx + ' ' + r1(by + r + 3) + 'Q96 90 74 78', E, 1.3) + forme('M' + (bx - 3) + ' ' + r1(by + r + 4) + 'l3 -5l3 5z', '#ef5b5b') + ballon(bx, by, r, 0.92, 1, '#ef5b5b') +
      grigri({ x: 52, bouche: 'ronde', bd: 80, rx: 1.5, ex: 1 + 0.06 * t });
  };
  F.neige = function (t) {
    var a = 9 + 13 * c01(t / 0.3), b = 15 * c01((t - 0.3) / 0.3), c = 10 * c01((t - 0.6) / 0.25), f = c01((t - 0.85) / 0.15), o = rect(0, 0, 160, 120, '#d5e9f7') + forme('M0 98q40 -8 80 -2t80 -2v26H0z', '#fff', '');
    [[20, 20], [50, 40], [120, 16], [140, 52], [30, 70], [104, 46]].forEach(function (p) { o += rond(p[0], p[1], 1.8, '#fff'); });
    o += trait('M' + r1(30 + 40 * t) + ' 108h' + r1(20 - 14 * t), '#b9d4e8', 2);
    o += rond(80, 102 - a, a, '#fff', CT);
    if (b > 0) o += rond(80, 102 - 2 * a - b * 0.8, b, '#fff', CT);
    if (c > 0) { var hy = 102 - 2 * a - b * 1.6 - c * 0.8; o += rond(80, hy, c, '#fff', CT); if (f > 0) o += rond(76, hy - 2, 1.3, E) + rond(84, hy - 2, 1.3, E) + forme('M80 ' + r1(hy + 1) + 'l' + r1(9 * f) + ' 2l' + r1(-9 * f) + ' 2z', '#f08030') + g('translate(80 ' + r1(hy - c + 1) + ') scale(' + r1(f * 100) / 100 + ')', rect(-10, -2, 20, 3, E) + rect(-6, -13, 12, 12, E)); }
    return o;
  };
  F.fusee = function (t) {
    var y = 80 - 52 * Math.pow(t, 1.5), fl = 26 * t, o = rect(0, 0, 160, 120, mix('#cfeefc', '#7fb7e6', t)) + nuage(30, 30 + 40 * t, 1, '#fff') + nuage(128, 14 + 60 * t, 0.8, '#fff') + rect(0, 104, 160, 16, '#b9bfd0') + rect(60, 100, 40, 5, '#8b93ad', CT);
    if (t > 0) o += rond(66 - 14 * t, 100, 4 + 12 * t, '#eef1f7') + rond(94 + 14 * t, 100, 4 + 12 * t, '#eef1f7') + rond(80, 102, 3 + 9 * t, '#fff');
    if (fl > 0) o += forme('M73 ' + r1(y + 18) + 'q7 ' + r1(fl * 2) + ' 14 0z', '#ffb02e', '') + forme('M76 ' + r1(y + 18) + 'q4 ' + r1(fl) + ' 8 0z', '#fff3b0', '');
    return o + g('translate(80 ' + r1(y) + ')', forme('M-9 12l-9 9v-14l9 -8zM9 12l9 9v-14l-9 -8z', '#ef5b5b') + forme('M0 -22c8 6 11 16 9 40h-18c-2 -24 1 -34 9 -40z', '#f4f6fb') + forme('M0 -22c4 3 6.500 7 7.500 12h-15c1 -5 3.500 -9 7.500 -12z', '#ef5b5b') + rond(0, 0, 4.5, '#7fd0f5', CT));
  };
  F.escargot = function (t) {
    var x = 24 + 110 * t, w = 2 * Math.sin(t * 25), o = pre() + forme('M0 100h160v12H0z', '#e9d2a0', '');
    [[14, 96, '#ff8fb5'], [80, 95, '#ffd75e'], [146, 96, '#b79cf0']].forEach(function (f) { o += trait('M' + f[0] + ' 100v-' + (100 - f[1] + 6), '#3f9d5a', 1.8) + rond(f[0], f[1] - 8, 4, f[2], CT); });
    o += trait('M12 108H' + r1(x - 12), '#fff', 2.2, ' opacity=".8"');
    return o + g('translate(' + r1(x) + ' 106)', forme('M-16 0q-2 -5 4 -5h20q7 0 8 -10q5 0 5 6q0 9 -9 9z', '#f2c48a') + rond(-2, -11, 10, '#c98f4e', CT) + trait('M-2 -11m-5 0a5 5 0 1 0 5 -5a3 3 0 1 0 2 4', '#8a5a2b', 1.6) + trait('M17 -14l' + r1(2 + w) + ' -8M21 -13l' + r1(5 + w) + ' -7', E, 1.5) + rond(19 + w, -23, 1.6, E) + rond(26 + w, -21, 1.6, E) + trait('M19 -6q2 2 4 0', E, 1.2));
  };
  F.lune = function (t) {
    var o = rect(0, 0, 160, 120, '#2e3466');
    [[14, 16], [40, 94], [30, 40], [128, 22], [150, 60], [116, 100], [20, 74], [142, 92], [70, 10]].forEach(function (p, i) { o += rond(p[0], p[1], i % 2 ? 1.2 : 1.8, '#fff3b0'); });
    return o + rond(80, 58, 30, '#fff3b0') + rond(70, 50, 4, '#ecdc8c') + rond(88, 68, 6, '#ecdc8c') + rond(92, 44, 3, '#ecdc8c') + rond(86 + 56 * t, 58 - 4 * t, 30.5, '#2e3466');
  };
  F.salut = function (t) { return pre() + grigri({ bd: 12 + 150 * t, bouche: t > 0.6 ? 'rire' : 'sourire', yeux: t > 0.99 ? 'r' : 'o' }); };
  F.saut = function (t) {
    var s = Math.sin(PI * t), bas = t < 0.08 || t > 0.92;
    return pre() + forme('M68 104q2 -14 12 -14q11 0 13 14z', '#b9bfd0') + ell(28 + 104 * t, 104, 12 - 5 * s, 2.5, '#5d9c5a', ' opacity=".6"') +
      grigri({ x: 28 + 104 * t, y: 102 - 34 * s, bas: bas ? 6 : 0, ey: bas ? 0.9 : 1 + 0.08 * s, bg: 25 + 110 * s, bd: 25 + 110 * s, jg: -20 * s, jd: 20 * s, profil: 1, bouche: s > 0.5 ? 'rire' : 'sourire' });
  };
  function ouverture(t) { return c01((t - 0.35) / 0.4); }
  geo.rideau = function (t) { return ouverture(t) > 0; };
  F.rideau = function (t) {
    var ov = ouverture(t), w = 80 * (1 - 0.82 * ov), o = rect(0, 0, 160, 120, '#3a2f5b') + rond(80, 60, 34, '#5b4a8a') + rect(0, 100, 160, 20, '#c98f4e') + trait('M0 108h160', '#a8713a', 1.2), i, d = '';
    o += grigri({ y: 104, bd: 12 + 140 * c01((t - 0.75) / 0.25), bouche: ov > 0.9 ? 'rire' : 'sourire' });
    for (i = 1; i < 5; i++) d += 'M' + r1(w * i / 5) + ' 10V104M' + r1(160 - w * i / 5) + ' 10V104';
    o += rect(0, 8, w, 98, '#d8404d') + rect(160 - w, 8, w, 98, '#d8404d') + trait(d, '#a82a38', 1.6) + rond(26 + 108 * t, 44, 9, '#fff', ' opacity=".25"');
    return o + forme('M0 0h160v14q-10 8 -20 0t-20 0t-20 0t-20 0t-20 0t-20 0t-20 0t-20 0z', '#b5303b');
  };

  /* ───────── les cycles ───────── */
  function marcheur(t, x, y, plus) {
    var c = cos(t), s = sin(t), p = { x: x, y: y - 2 * Math.abs(s), profil: 1, jd: 32 * c, jg: -32 * c, ld: 6 * Math.max(0, -s), lg: 6 * Math.max(0, s), bd: -26 * c, bg: 26 * c }, k;
    for (k in plus || {}) p[k] = plus[k];
    return grigri(p);
  }
  geo.marche = function (t) { return Math.abs(cos(t)) > 0.99; };
  F.marche = function (t) {
    var o = pre(), d = '', i, dx = (t * 40) % 40;
    for (i = -1; i < 5; i++) d += 'M' + r1(i * 40 + 30 - dx) + ' 111h12';
    return o + trait(d, '#5d9c5a', 2.2) + marcheur(t, 80, 104);
  };
  F.oiseau = function (t) {
    var y = 60 + 5 * sin(t), w = 34 * cos(t), q = 10 * sin(t), a = w * PI / 180, tx = 30 * Math.cos(a), ty = -30 * Math.sin(a), o = rect(0, 0, 160, 120, '#cfeefc');
    o += nuage(160 - ((t * 160 + 40) % 200), 26, 1, '#fff') + nuage(200 - ((t * 160 + 150) % 220), 96, 0.8, '#fff');
    function aile(k) { return forme('M' + (80 + k * 8) + ' ' + r1(y - 2) + 'Q' + r1(80 + k * (8 + tx * 0.5)) + ' ' + r1(y + ty * 0.5 - 10 - q) + ' ' + r1(80 + k * (8 + tx)) + ' ' + r1(y + ty) + 'Q' + r1(80 + k * (8 + tx * 0.5)) + ' ' + r1(y + ty * 0.5 + 8 - q) + ' ' + (80 + k * 8) + ' ' + r1(y + 6) + 'z', '#f08a3c'); }
    return o + aile(-1) + aile(1) + ell(80, y, 13, 12, '#ffb347', CT) + rond(75, y - 3, 1.8, E) + rond(85, y - 3, 1.8, E) + forme('M77 ' + r1(y + 1) + 'h6l-3 5z', '#e8505b') + trait('M76 ' + r1(y + 12) + 'v4M84 ' + r1(y + 12) + 'v4', '#e8505b', 1.6) + trait('M80 ' + r1(y - 12) + 'q-2 -5 2 -7', E, 1.4);
  };
  F.roue = function (t) {
    var a = 360 * t, i, d = '', o = pre();
    for (i = 0; i < 8; i++) d += 'M80 62L' + r1(80 + 32 * Math.cos(i * PI / 4)) + ' ' + r1(62 + 32 * Math.sin(i * PI / 4));
    o += trait('M128 26a50 50 0 0 1 14 30', '#e8505b', 2.5) + forme('M147 52l-5 9l-5 -9z', '#e8505b', '');
    return o + rond(80, 62, 38, 'none', ' stroke="' + E + '" stroke-width="6"') + g('rotate(' + r1(a) + ' 80 62)', rond(80, 62, 33, '#eef1f7', ' stroke="#b9bfd0" stroke-width="2"') + trait(d, '#8b93ad', 1.6) + rect(76, 32, 8, 12, '#e8505b', CT) + rond(80, 86, 3, '#ffd75e', CT)) + rond(80, 62, 5, '#8b93ad', CT);
  };
  F.corde = function (t) {
    var c = cos(t), devant = sin(t) > 0, y = 102 - 13 * Math.max(0, -c), cy = 66 - 82 * c, co = trait('M54 ' + r1(y - 23) + 'Q80 ' + r1(cy) + ' 106 ' + r1(y - 23), devant ? '#e8505b' : '#f2a3aa', devant ? 2.6 : 2);
    var gr = grigri({ y: y, bg: 62, bd: 62, jg: -c < 0 ? 0 : -14 * -c, jd: -c < 0 ? 0 : 14 * -c, bouche: 'rire' });
    return pre() + ell(80, 104, 13 - 4 * Math.max(0, -c), 2.5, '#5d9c5a', ' opacity=".6"') + (devant ? gr + co : co + gr);
  };
  function angleMarteau(t) { var P = [[0, -90], [0.25, -120], [0.5, -60], [0.75, 0], [1, -90]], i; t = t - Math.floor(t); for (i = 0; i < 4; i++) if (t <= P[i + 1][0]) break; return P[i][1] + (P[i + 1][1] - P[i][1]) * (t - P[i][0]) / (P[i + 1][0] - P[i][0]); }
  geo.marteau = function (t) { return Math.abs(angleMarteau(t)) < 3; };
  F.marteau = function (t) {
    var a = angleMarteau(t), frappe = Math.abs(a) < 3, o = pre();
    o += rect(96, 88, 44, 9, '#c98f4e', CT) + rect(100, 97, 6, 8, '#a8713a', CT) + rect(130, 97, 6, 8, '#a8713a', CT) + rect(114.5, frappe ? 82 : 76, 3, frappe ? 6 : 12, '#8b93ad', CT) + rect(111, frappe ? 80 : 74, 10, 2.6, '#8b93ad', CT);
    o += grigri({ x: 62, bd: 96 + a * 0.45, bouche: frappe ? 'ronde' : 'sourire', rx: 1.5 });
    var hx = 62 + 15 + 13 * Math.sin((96 + a * 0.45) * PI / 180), hy = 102 - 29 + 13 * Math.cos((96 + a * 0.45) * PI / 180);
    o += g('rotate(' + r1(a * 0.72) + ' ' + r1(hx) + ' ' + r1(hy) + ')', trait('M' + r1(hx - 2) + ' ' + r1(hy) + 'h26', '#a8713a', 3.4) + rect(hx + 22, hy - 7, 10, 14, '#8b93ad', CT));
    return o + (frappe ? chocs(116, 78, 8) : '');
  };
  function couche(k, dx, seul) {
    var o = '', i, x;
    for (i = -1; i < 2; i++) {
      x = i * 160 - dx;
      if (k === 0) o += forme('M' + r1(x) + ' 86l28 -50l22 34l18 -24l30 46l22 -30l20 24z', '#9aa6d8', '') + forme('M' + r1(x + 28) + ' 36l-8 14l6 -3l4 5l5 -6l3 2zM' + r1(x + 68) + ' 46l-7 9l6 -2l5 4l3 -5z', '#fff', '') + forme('M' + r1(x) + ' 86h160v10H' + r1(x) + 'z', '#9aa6d8', '');
      if (k === 1) o += forme('M' + r1(x) + ' 100q20 -26 44 -14t40 -6t40 4t36 16z', '#7cc477', '') + g('translate(' + r1(x + 104) + ' 80)', rect(-7, -8, 14, 10, '#fff7e6', CT) + forme('M-10 -8l10 -9l10 9z', '#e8505b')) + rond(x + 40, 84, 5, '#5fae5c') + rond(x + 47, 86, 4, '#5fae5c');
      if (k === 2) o += arbre(x + 24, 120, 1.2, '#3f9d5a') + rond(x + 108, 116, 9, '#4fae6a', CT) + rond(x + 120, 117, 7, '#5fbf78', CT) + rond(x + 113, 110, 2, '#ff8fb5') + trait('M' + r1(x + 60) + ' 118l2 -7l2 7l3 -8l2 8M' + r1(x + 146) + ' 118l2 -7l2 7l3 -6', '#3f9d5a', 1.8);
    }
    return seul ? rect(0, 0, 160, 120, '#fffdf7') + o : o;
  }
  var VIT = [1, 2, 4];
  F.defile = function (t, v) {
    v = String(v || '012').split('').map(Number);
    return rect(0, 0, 160, 120, '#cfeefc') + rond(132, 20, 10, '#ffd75e') + couche(0, (160 * VIT[v[0]] * t) % 160) + couche(1, (160 * VIT[v[1]] * t) % 160) + rect(0, 98, 160, 22, '#8fd18a') + marcheur(t * 8, 74, 110) + couche(2, (160 * VIT[v[2]] * t) % 160);
  };
  F.couche = function (t, k) { var i = ['loin', 'milieu', 'pres'].indexOf(k); return couche(i, 0, 1) + (i === 1 ? rect(0, 99, 160, 21, '#7cc477') : ''); };

  /* ───────── les images des bruitages ───────── */
  F.pluie = function (t) {
    var o = rect(0, 0, 160, 120, '#b9cbe0') + rect(0, 102, 160, 18, '#8fa4be'), i, y;
    for (i = 0; i < 12; i++) { y = 40 + ((i * 23 + t * 64) % 64); o += trait('M' + (34 + i * 9 + (i % 3) * 3) + ' ' + r1(y) + 'l-2 7', '#3f8fdc', 2.2); }
    o += ell(60, 110, 6 + 12 * ((t * 2) % 1), 2 + 3 * ((t * 2) % 1), 'none', ' stroke="#fff" stroke-width="1.4" opacity="' + r1(1 - ((t * 2) % 1)) + '"') + ell(112, 108, 5 + 10 * ((t * 2 + 0.5) % 1), 2 + 2 * ((t * 2 + 0.5) % 1), 'none', ' stroke="#fff" stroke-width="1.4" opacity="' + r1(1 - ((t * 2 + 0.5) % 1)) + '"');
    return o + nuage(80, 34, 2.3, '#7f8aa8') + nuage(46, 30, 1.4, '#8f9ab8') + nuage(118, 32, 1.5, '#8f9ab8');
  };
  F.porte = function (t) {
    var c = c01((t - 0.2) / 0.4), w = 8 + 34 * c, clac = t > 0.6 && t < 0.85, o = rect(0, 0, 160, 120, '#f4e3c3') + rect(0, 102, 160, 18, '#c98f4e') + rect(56, 22, 48, 82, '#59628f', CT);
    o += forme('M60 26h' + r1(w) + 'l0 ' + r1(76 + (1 - c) * 6) + 'h-' + r1(w) + 'z', '#e8505b') + rond(60 + w - 5, 66, 2.2, '#ffd75e', CT);
    return o + (clac ? chocs(108, 40, 7) + chocs(108, 88, 7) + trait('M112 60h14M112 68h10', '#f08030', 2.5) : '');
  };
  F.rire = function (t) {
    var b = Math.abs(sin(t * 2)), o = pre(), i;
    for (i = 0; i < 3; i++) if (Math.floor(t * 6) % 3 >= i) o += trait('M' + (108 + i * 9) + ' ' + (50 - i * 7) + 'q5 -4 2 -10M' + (52 - i * 9) + ' ' + (50 - i * 7) + 'q-5 -4 -2 -10', '#f08030', 2.4);
    return o + grigri({ y: 102 - 4 * b, ey: 1 - 0.06 * b, bouche: 'rire', yeux: 'r', bg: 40 + 20 * b, bd: 40 + 20 * b });
  };
  F.cloche = function (t) {
    var a = 26 * sin(t), fort = Math.abs(sin(t)) > 0.6, o = rect(0, 0, 160, 120, '#cfeefc') + rect(40, 10, 80, 6, '#9c6b3f', CT) + rect(42, 16, 6, 98, '#9c6b3f', CT) + rect(112, 16, 6, 98, '#9c6b3f', CT);
    o += g('rotate(' + r1(a) + ' 80 18)', g('rotate(' + r1(-a * 1.6) + ' 80 60)', trait('M80 60v22', E, 2) + rond(80, 84, 4.5, '#8a5a2b', CT)) + forme('M80 20c-16 2 -18 24 -20 44q-2 6 -6 8h52q-4 -2 -6 -8c-2 -20 -4 -42 -20 -44z', '#ffc93c') + trait('M64 62h32', '#dba312', 2));
    return o + (fort ? trait(a > 0 ? 'M38 50q-8 8 0 16M30 44q-12 14 0 28' : 'M122 50q8 8 0 16M130 44q12 14 0 28', '#f08030', 2.4) : '');
  };
  F.grenouille = function (t) {
    var k = 0.5 - 0.5 * cos(t * 2), o = rect(0, 0, 160, 120, '#bfe4f5') + rect(0, 78, 160, 42, '#6cc0d8') + ell(80, 100, 46, 11, '#4fae6a', CT) + trait('M14 62v-26M22 66v-34M144 64v-28', '#3f9d5a', 2.4) + ell(14, 34, 3, 8, '#8a5a2b') + ell(144, 34, 3, 8, '#8a5a2b');
    o += ell(80, 96 - 2 * k, 8 + 9 * k, 6 + 8 * k, '#e6f7c8', CT) + ell(80, 82, 24, 17, '#7ed36a', CT) + rond(68, 66, 7, '#7ed36a', CT) + rond(92, 66, 7, '#7ed36a', CT) + rond(68, 66, 3, E) + rond(92, 66, 3, E) + trait('M66 84q14 ' + r1(6 + 4 * k) + ' 28 0', E, 1.8) + ell(58, 98, 10, 4, '#6cc45a', CT) + ell(102, 98, 10, 4, '#6cc45a', CT);
    return o + (k > 0.6 ? trait('M116 70q6 -3 5 -9M124 78q8 -2 9 -10M44 70q-6 -3 -5 -9', '#f08030', 2.2) : '');
  };
  function caisse(x, y) { return rect(x - 18, y - 4, 36, 20, '#e8505b', CT) + trait('M' + (x - 12) + ' ' + (y - 2) + 'l6 16l6 -16l6 16l6 -16', '#fff', 1.4) + ell(x, y - 4, 18, 5, '#fff7e6', CT); }
  F.tambour = function (t) {
    var d = sin(t * 2) > 0, o = pre() + grigri({ x: 80, y: 100, bd: d ? 70 : 115, bg: d ? 115 : 70, bouche: 'rire' });
    o += trait(d ? 'M94 68L84 86' : 'M100 60l10 -16', '#a8713a', 2.6) + trait(d ? 'M60 60l-10 -16' : 'M66 68l10 18', '#a8713a', 2.6);
    return o + caisse(80, 92) + chocs(d ? 86 : 74, 86, 5);
  };
  F.vent = function (t) {
    var s = 10 + 6 * sin(t), o = rect(0, 0, 160, 120, '#dfeef2') + rect(0, 102, 160, 18, '#a9cf8f'), i, x;
    o += trait('M40 104q2 -30 ' + r1(s) + ' -52', '#9c6b3f', 6) + rond(40 + s + 6, 44, 18, '#6cbf6a', CT) + rond(40 + s + 20, 52, 12, '#6cbf6a', CT) + rond(40 + s - 6, 52, 12, '#6cbf6a', CT) + rond(40 + s + 6, 46, 14, '#6cbf6a');
    for (i = 0; i < 4; i++) { x = (30 + i * 47 + t * 180) % 190 - 15; o += g('translate(' + r1(x) + ' ' + (30 + i * 19 + 5 * Math.sin(t * 12 + i)) + ') rotate(' + r1(t * 720 + i * 80) + ')', ell(0, 0, 5, 2.6, i % 2 ? '#e9a23b' : '#6cbf6a', CT)); }
    return o + trait('M' + r1(70 + 20 * t) + ' 30h40q8 0 8 -7t-7 -6M' + r1(60 + 30 * t) + ' 74h54q8 0 8 7t-7 6M' + r1(96 - 10 * t) + ' 52h34', '#8fa4be', 2.2);
  };

  /* ───────── la balle : écraser, étirer ───────── */
  var BALLE = [[1, 1], [0.78, 1.3], [1.36, 0.64]];
  function phase(t) { return t < 0.07 || t > 0.93 ? 2 : Math.abs(t - 0.5) < 0.17 ? 0 : 1; }
  geo.phase = phase;
  F.bond = function (t, v) {
    v = String(v || '012').split('').map(Number);
    var f = BALLE[v[phase(t)]], h = 4 * 66 * t * (1 - t), y = 102 - 12 * f[1] - h;
    return rect(0, 0, 160, 120, '#fffdf7') + rect(0, 102, 160, 18, '#e6dcc8') + ell(80, 104, 13 - h * 0.1, 2.6, '#b9a98a', ' opacity=".7"') + ballon(80, y, 12, f[0], f[1]);
  };
  F.balle = function (t, k) { var f = BALLE[['ronde', 'etiree', 'ecrasee'].indexOf(k)]; return rect(0, 0, 160, 120, '#fffdf7') + trait('M30 100h100', '#d2c4a8', 2.5) + ballon(80, 98 - 30 * f[1], 30, f[0], f[1]); };
  function arc(u) { return [22 + 116 * u, 100 - 10 - 4 * 70 * u * (1 - u)]; }
  F.moment = function (t, m) {
    var o = rect(0, 0, 160, 120, '#fffdf7') + rect(0, 100, 160, 20, '#e6dcc8'), d = '', i, p, u = { haut: 0.5, chute: 0.82, sol: 1 }[m];
    for (i = 0; i <= 24; i++) { p = arc(i / 24); d += (i ? 'L' : 'M') + r1(p[0]) + ' ' + r1(p[1]); }
    o += trait(d, '#b9bfd0', 2, ' stroke-dasharray="1 6"');
    p = arc(u);
    if (m === 'chute') o += trait('M' + r1(p[0] - 14) + ' ' + r1(p[1] - 26) + 'l5 12M' + r1(p[0] - 5) + ' ' + r1(p[1] - 30) + 'l5 12M' + r1(p[0] - 22) + ' ' + r1(p[1] - 20) + 'l5 10', '#f08030', 2.2);
    if (m === 'sol') o += chocs(p[0], 99, 16);
    return o + rond(p[0], p[1], 14, '#fff', ' stroke="#e8505b" stroke-width="2.500" stroke-dasharray="5 4"') + '<text x="' + r1(p[0]) + '" y="' + r1(p[1] + 7) + '" text-anchor="middle" font-size="20" font-weight="800" fill="#e8505b">?</text>' + forme('M' + r1(arc(0.14)[0]) + ' ' + r1(arc(0.14)[1]) + 'l-9 4l7 5z', '#b9bfd0', '');
  };
  function chronoU(sorte) {
    var us = [], k, y;
    for (k = 0; k <= 4; k++) { y = sorte === 'juste' ? 1 - Math.pow(1 - k / 4, 2) : sorte === 'egal' ? k / 4 : Math.pow(k / 4, 2); us.push((1 - Math.sqrt(1 - y)) / 2); }
    return us.concat(us.slice(0, 4).reverse().map(function (u) { return 1 - u; }));
  }
  geo.chrono = function (sorte) { return chronoU(sorte).map(function (u) { return 4 * u * (1 - u); }); };
  F.chrono = function (t, sorte) {
    var o = rect(0, 0, 160, 120, '#fffdf7') + rect(0, 100, 160, 20, '#e6dcc8');
    chronoU(sorte).forEach(function (u, i) { var p = arc(u); o += ballon(p[0], p[1], 8.5, 1, 1, i === 0 || i === 8 ? '#ef5b5b' : '#f59a9a'); });
    return o;
  };

  /* ───────── les poses, les visages, les émotions ───────── */
  var POSES = {
    debout: { bouche: 'ligne' }, clin: { bouche: 'ligne', yeux: 'f' }, sourire: { bouche: 'sourire' }, rire: { bouche: 'rire', yeux: 'r', bg: 45, bd: 45 },
    accroupi: { bas: 9, ey: 0.86, ex: 1.1, bouche: 'ligne', bg: 35, bd: 35 }, enlair: { y: 68, bg: 150, bd: 150, jg: -24, jd: 24, bouche: 'rire' },
    brasmi: { bd: 85, bouche: 'sourire' }, coucou: { bd: 160, bouche: 'rire' }, assis: { assis: 1, bouche: 'sourire', bg: 30, bd: 30 }
  };
  F.pose = function (t, k) { var p = POSES[k]; return pre() + ell(80, 104, k === 'enlair' ? 8 : 14, 2.6, '#5d9c5a', ' opacity=".6"') + grigri(p) + (k === 'enlair' ? trait('M66 96v-10M80 100v-12M94 96v-10', '#fff', 2.2) : ''); };
  var SO = ['ronds', 'fronces', 'tombants'], BO = ['sourire', 'envers', 'ronde'];
  F.visage = function (t, s, b) { return rect(0, 0, 160, 120, '#fffdf7') + grigri({ x: 80, y: 126, s: 2.2, sourcils: s === 'x' ? '' : SO[+s], bouche: b === 'x' ? 'rien' : BO[+b], yeux: b === 'x' ? 'o' : 'x0' }); };
  var ACCESSOIRES = {
    cadeau: function () { return rect(102, 78, 30, 24, '#e8505b', CT) + rect(99, 70, 36, 9, '#f2707a', CT) + rect(114, 70, 6, 32, '#ffd75e', CT) + trait('M117 70q-10 -12 -14 -4q2 6 14 4q10 -12 14 -4q-2 6 -14 4', '#dba312', 2.4); },
    glace: function () { return forme('M112 104l16 -18l8 8z', '#e9c46a') + ell(107, 104, 13, 4, '#ff9db0', CT) + rond(104, 100, 6, '#ff9db0', CT) + rond(96, 105, 2, '#ff9db0') + rond(122, 107, 1.6, '#ff9db0'); },
    tour: function () { return rect(104, 90, 14, 12, '#3f8fdc', CT) + g('rotate(24 126 96)', rect(120, 90, 14, 12, '#ffc93c', CT)) + g('rotate(-30 140 100)', rect(134, 94, 12, 10, '#e8505b', CT)) + g('rotate(50 112 78)', rect(106, 74, 11, 10, '#41b072', CT)) + chocs(124, 80, 6); },
    boite: function () { return rect(104, 84, 28, 20, '#8a6fd1', CT) + trait('M118 84l-5 -6l10 -5l-10 -6l10 -5l-5 -6', E, 2) + rond(118, 46, 9, '#ffc93c', CT) + rond(115, 45, 1.4, E) + rond(121, 45, 1.4, E) + trait('M114 49q4 4 8 0', E, 1.4) + forme('M110 40l8 -14l8 14z', '#e8505b') + forme('M104 84l-7 -9l14 5z', '#a48be0'); },
    orage: function () { return nuage(112, 30, 1.9, '#59628f') + nuage(72, 24, 1.3, '#6b7399') + forme('M112 40l-10 18h8l-6 16l18 -22h-9l7 -12z', '#ffd75e'); }
  };
  F.emo = function (t, sc, s, b) { return (sc === 'orage' ? rect(0, 0, 160, 120, '#aab6d3') + forme('M0 98q40 -10 80 -3t80 -1v26H0z', '#7fae8a', '') : pre()) + ACCESSOIRES[sc]() + grigri({ x: 56, sourcils: SO[+s], bouche: BO[+b], bg: b === '2' ? 70 : 12, bd: b === '2' ? 70 : b === '0' ? 60 : 12, rx: 1.6 }); };
  F.tete = function (t, h) {
    var p = { joie: { bouche: 'rire', yeux: 'r' }, dit: { bouche: 'sourire', sourcils: 'ronds' }, oups: { bouche: 'ronde', sourcils: 'tombants' }, pense: { bouche: 'ligne', sourcils: 'ronds', ry: -1.5, rx: 1.5 } }[h] || {};
    p.x = 50; p.y = 100; p.s = 1.75; p.bd = h === 'joie' ? 150 : 12; p.bg = h === 'joie' ? 150 : 12;
    return grigri(p);
  };

  /* ───────── le disque magique (thaumatrope) ───────── */
  var TH = {
    cage: function () { var d = '', i; for (i = 0; i < 7; i++) d += 'M' + (53 + i * 9) + ' ' + r1(30 + Math.abs(i - 3) * Math.abs(i - 3) * 2.6) + 'V94'; return trait('M80 16v8', E, 2.5) + rond(80, 14, 3, 'none', ' stroke="' + E + '" stroke-width="2"') + trait('M50 94V52q0 -28 30 -28t30 28v42' + d + 'M50 62h60', '#59628f', 2.2) + rect(46, 93, 68, 7, '#c98f4e', CT); },
    oiseau: function () { return oiselet(78, 74, 1.5, 7) + trait('M70 86v6M82 86v6', '#f08030', 2); },
    bocal: function () { return forme('M56 34q-22 20 -6 50q8 14 30 14t30 -14q16 -30 -6 -50z', '#9fdcf5', ' stroke="' + E + '" stroke-width="2" fill-opacity=".45"') + ell(80, 34, 24, 5, '#eaf8fe', CT) + trait('M52 50q10 -5 20 0t20 0t16 0', '#5ab6e6', 1.6); },
    poisson: function () { return forme('M60 72q16 -16 34 0q-18 16 -34 0z', '#ff8a3c') + forme('M94 72l12 -9v18z', '#ff8a3c') + rond(68, 70, 2, E) + trait('M78 64q4 8 0 16', '#d9601c', 1.6) + rond(54, 58, 2, 'none', ' stroke="#3f8fdc" stroke-width="1.2"') + rond(50, 50, 1.4, 'none', ' stroke="#3f8fdc" stroke-width="1.2"'); },
    vase: function () { return forme('M68 66h24l-3 8q12 10 5 26h-28q-7 -16 5 -26z', '#3f8fdc') + trait('M66 86h28', '#fff', 2); },
    bouquet: function () { var o = trait('M80 70V36M78 70L62 40M82 70l16 -30', '#3f9d5a', 2.4); [[80, 30, '#ff8fb5'], [60, 36, '#ffd75e'], [100, 36, '#b79cf0']].forEach(function (f) { for (var i = 0; i < 5; i++) o += rond(f[0] + 6 * Math.cos(i * 1.257), f[1] + 6 * Math.sin(i * 1.257), 4.5, f[2], CT); o += rond(f[0], f[1], 3.2, '#fff7e6', CT); }); return o; },
    panier: function () { return trait('M56 76q24 -44 48 0', '#a8713a', 4) + forme('M48 74h64l-7 26h-50z', '#d9a15a') + trait('M52 82h56M54 90h52M68 74l3 26M92 74l-3 26', '#a8713a', 1.6); },
    chaton: function () { return forme('M66 50l-3 -15l13 8zM94 50l3 -15l-13 8z', '#b9bfd0') + ell(80, 60, 17, 15, '#d5d9e6', CT) + trait('M72 58q2 3 5 0M83 58q2 3 5 0', E, 1.6) + forme('M78 63h4l-2 3z', '#ff9db0') + trait('M80 66q-3 4 -6 1M80 66q3 4 6 1M64 62l-10 -2M64 66l-9 3M96 62l10 -2M96 66l9 3', E, 1.2); },
    feuille: function () { return forme('M30 78q10 -50 100 -40q-10 54 -84 46q-10 -1 -16 -6z', '#6cbf6a') + trait('M24 84q50 -30 100 -44M60 66l-4 -14M80 56l-2 -13M100 48l-1 -8M66 62l10 10M88 52l10 9', '#3f9d5a', 1.8); },
    coccinelle: function () { return ell(80, 60, 15, 12, '#e8505b', CT) + forme('M92 53q8 2 8 7t-8 7z', E) + trait('M65 60h27', E, 1.6) + rond(74, 54, 2.4, E) + rond(84, 55, 2.2, E) + rond(72, 65, 2.2, E) + rond(83, 66, 2.4, E) + trait('M98 55l5 -5M98 65l5 5M70 49l-3 -5M82 48l1 -5M70 71l-3 5M82 72l1 5', E, 1.4); }
  };
  F.th = function (t, k) {
    var p = String(k).split('+'), o = rond(80, 60, 57, '#fffdf7', ' stroke="#d2c4a8" stroke-width="2.500"');
    if (p.length === 2 && p[0] !== 'feuille') p.reverse();
    return o + p.map(function (x) { return TH[x](); }).join('');
  };

  /* ───────── les plans d'une histoire, les cadrages ───────── */
  function cadrer(monde, c, cx, cy) { var k = c === 'gros' ? 3.4 : c === 'moyen' ? 1.75 : 1; return k === 1 ? monde : g('translate(80 60) scale(' + k + ') translate(' + r1(-cx) + ' ' + r1(-(c === 'gros' ? cy - 34 : cy - 26)) + ')', monde); }
  F.cadre = function (t, lieu, c) {
    var p = lieu === 'plage' ? { x: 70, bouche: 'rire', bd: 120 } : lieu === 'nuit' ? { x: 64, bouche: 'ronde', sourcils: 'ronds', yeux: 'g', bg: 60, bd: 60 } : { x: 92, bouche: 'sourire', bd: 60 };
    var m = LIEUX[lieu]() + (lieu === 'plage' ? ballon(104, 96, 7, 1, 1, '#ffd75e') : lieu === 'nuit' ? etoile(112, 60, 9) + trait('M124 48l10 -8M127 60h12', '#fff3b0', 1.8) : arbre(34, 102, 1) + rond(120, 100, 3, '#ff8fb5', CT));
    return cadrer(m + grigri(p), c, p.x, 102);
  };
  function gateau(x, y, part) { return rect(x - 10, y - 9, part ? 12 : 20, 9, '#f6d2a0', CT) + rect(x - 10, y - 12, part ? 12 : 20, 4, '#ff8fb5', CT) + rond(x - (part ? 4 : 0), y - 14, 2.2, '#e8505b', CT); }
  function nappe(x, y) { return forme('M' + (x - 26) + ' ' + y + 'l8 -8h36l8 8z', '#fff') + trait('M' + (x - 14) + ' ' + (y - 8) + 'l-6 8M' + (x - 2) + ' ' + (y - 8) + 'l-2 8M' + (x + 10) + ' ' + (y - 8) + 'l3 8M' + (x - 22) + ' ' + (y - 4) + 'h44', '#e8505b', 1.4); }
  function cerfvolant(x, y, a) { return g('translate(' + x + ' ' + y + ') rotate(' + (a || 0) + ')', forme('M0 -14l10 12l-10 18l-10 -18z', '#ffc93c') + trait('M0 -14v30M-10 -2h20', '#dba312', 1.4) + trait('M0 16q-6 6 0 11t0 10', '#e8505b', 1.8)); }
  var PLANS = {
    pique: [
      function () { return pre() + arbre(132, 100, 1) + marcheur(0, 44, 104, { bouche: 'sourire' }) + forme('M56 84h16l-2 12h-12z', '#d9a15a') + trait('M57 84q7 -12 14 0', '#a8713a', 2); },
      function () { return cadrer(pre() + arbre(132, 100, 1) + nappe(92, 106) + gateau(94, 100) + grigri({ x: 58, y: 104, bd: 80, bouche: 'rire', rx: 1.5 }), 'moyen', 76, 100); },
      function () { return g('translate(80 60) scale(1.900) translate(-92 -86)', pre() + nappe(92, 106) + gateau(94, 100) + oiselet(118, 92, 0.9, 7) + trait('M110 78l-4 -6M118 76v-7M126 78l4 -6', '#f08030', 1.6) + grigri({ x: 62, y: 106, bouche: 'ronde', sourcils: 'ronds', yeux: 'g', rx: 1.8 })); },
      function () { return pre() + arbre(132, 100, 1) + nappe(84, 108) + gateau(76, 101, 1) + gateau(100, 101, 1) + grigri({ x: 46, y: 104, assis: 1, bouche: 'rire', yeux: 'r', bd: 70 }) + oiselet(122, 96, 1, 7) + forme('M82 60q-5 -8 -10 0q0 6 10 12q10 -6 10 -12q-5 -8 -10 0z', '#ff8fb5'); }
    ],
    volant: [
      function () { return pre() + arbre(134, 100, 1.15) + marcheur(0, 60, 104, { bouche: 'rire', bd: 100 }) + trait('M74 70Q52 76 34 84', E, 1.2) + cerfvolant(28, 84, -60); },
      function () { return pre() + arbre(134, 100, 1.15) + grigri({ x: 54, y: 104, bouche: 'rire', bd: 150, ry: -1.5 }) + trait('M58 60Q70 40 86 26', E, 1.2) + cerfvolant(92, 22, 30) + nuage(30, 30, 0.8, '#fff'); },
      function () { return g('translate(80 60) scale(1.500) translate(-102 -66)', pre() + arbre(120, 100, 1.5) + cerfvolant(112, 44, 140) + trait('M108 52Q92 64 82 78', E, 1.2) + grigri({ x: 74, y: 104, bouche: 'envers', sourcils: 'tombants', bd: 100, rx: 1.5, ry: -1.5 })); },
      function () { return pre() + arbre(134, 100, 1.15) + grigri({ x: 54, y: 104, bouche: 'rire', yeux: 'r', bg: 150, bd: 150 }) + cerfvolant(86, 56, 10) + oiselet(96, 36, 0.9, -8) + trait('M90 42l-3 4', E, 1.2) + etoile(30, 40, 6) + etoile(120, 24, 5); }
    ]
  };
  F.plan = function (t, h, k) { return PLANS[h][+k](); };

  /* ───────── la batterie (ligne de temps), le cinéma ───────── */
  F.bat = function (t, m) {
    var o = rect(0, 0, 160, 120, '#f4e3c3') + rect(0, 102, 160, 18, '#c98f4e') + trait('M124 104V52', '#8b93ad', 2.5) + ell(124, 50, 20, 4.5, '#ffc93c', CT);
    o += grigri({ x: 76, y: 100, bg: m === 'B' ? 60 : 120, bd: m === 'C' ? 100 : m === 'B' ? 40 : 120, bouche: m === 'R' ? 'ligne' : 'rire', yeux: m === 'R' ? 'f' : 'o' });
    o += m === 'B' ? trait('M88 82l-14 8M52 60l-8 -14', '#a8713a', 2.6) : m === 'C' ? trait('M104 72l14 -18M52 60l-8 -14', '#a8713a', 2.6) : trait('M102 64l10 -14M52 60l-8 -14', '#a8713a', 2.6);
    return o + caisse(66, 94) + (m === 'B' ? chocs(66, 86, 10) : m === 'C' ? chocs(120, 46, 7) : '');
  };
  F.lieu = function (t, l) { return LIEUX[l](); };
  F.cine = function (t, l, a) {
    var p = { y: 104, bouche: 'rire' }, s = sin(t), s2 = sin(t * 2);
    if (a === 'saute') { p.y = 104 - 26 * Math.abs(s); p.bg = p.bd = 40 + 100 * Math.abs(s); p.jg = -18 * Math.abs(s); p.jd = 18 * Math.abs(s); p.ey = 1 + 0.08 * Math.abs(s); }
    if (a === 'danse') { p.rot = 12 * s; p.bd = 90 + 60 * s2; p.bg = 90 - 60 * s2; p.x = 80 + 10 * s; p.yeux = 'r'; p.y = 104 - 4 * Math.abs(s2); }
    if (a === 'coucou') { p.bd = 135 + 28 * s2; p.yeux = t % 0.5 > 0.42 ? 'f' : 'o'; }
    return LIEUX[l]() + grigri(p);
  };

  /* ───────── petits dessins : icônes, appareils ───────── */
  F.ic = function (t, k) {
    var o = rect(0, 0, 160, 120, 'none');
    if (k === 'tortue') return o + ell(52, 92, 9, 6, '#7ed36a', CT) + ell(104, 92, 9, 6, '#7ed36a', CT) + forme('M112 76q14 -10 22 0q2 10 -10 12q-8 0 -12 -6z', '#7ed36a') + rond(128, 76, 1.8, E) + forme('M38 86q4 -44 42 -44t42 44z', '#3f9d5a') + trait('M58 86l8 -22h28l8 22M66 64l14 -22l14 22', '#2a7a45', 1.8) + trait('M36 84l-8 4', '#3f9d5a', 3);
    if (k === 'lapin') return o + trait('M14 60h18M8 76h20M18 92h14', '#b9bfd0', 3) + ell(84, 80, 30, 18, '#f4f0ea', CT) + rond(50, 82, 8, '#fff', CT) + forme('M108 56q-6 -34 4 -38q9 4 6 36zM120 58q4 -30 14 -30q6 8 -4 34z', '#f4f0ea') + rond(118, 68, 15, '#f4f0ea', CT) + rond(123, 65, 2, E) + rond(133, 70, 2, '#ff9db0') + forme('M96 96q14 -4 24 6h-24zM60 96q-14 -2 -22 8h22z', '#f4f0ea');
    return o + marcheur(0.1, 80, 110, { s: 1.5, bouche: 'sourire' });
  };
  F.app = function (t, k) {
    var o = '', i;
    if (k === 'cinema') { o = rect(0, 0, 160, 120, '#3a2f5b') + rect(26, 16, 108, 68, '#fffdf7', CT) + '<svg x="26" y="16" width="108" height="68" viewBox="0 20 160 100" preserveAspectRatio="xMidYMid slice">' + pre() + grigri({ bouche: 'rire', bd: 150 }) + '</svg>' + rect(8, 8, 18, 84, '#d8404d', CT) + rect(134, 8, 18, 84, '#d8404d', CT); for (i = 0; i < 5; i++) o += forme('M' + (10 + i * 30) + ' 120v-14q10 -10 20 0v14z', '#59628f'); return o; }
    if (k === 'folio') { o = rect(0, 0, 160, 120, 'none'); for (i = 4; i >= 0; i--) o += forme('M40 ' + (30 + i * 3) + 'h' + (84 - i * 2) + 'q' + (6 + i * 4) + ' 26 0 56h-' + (84 - i * 2) + 'z', '#fffdf7'); return o + g('translate(56 34) scale(.4)', grigri({ bouche: 'rire', bd: 150, y: 110 })) + rect(32, 28, 12, 62, '#e8505b', CT) + trait('M128 40q10 -6 14 2M132 52q8 -4 12 2', '#f08030', 2.2); }
    if (k === 'pile') { o = rect(0, 0, 160, 120, 'none'); for (i = 0; i < 6; i++) o += g('rotate(' + (i * 3 - 8) + ' 80 70)', rect(40, 34 - i * 2, 80, 60, '#fffdf7', CT)); return o + g('translate(54 30) scale(.4)', grigri({ y: 104, bouche: 'sourire' })) + rond(126, 30, 17, '#ffc93c', CT) + '<text x="126" y="37" text-anchor="middle" font-size="19" font-weight="800" fill="' + E + '">12</text>'; }
    if (k === 'oeil') { o = rect(0, 0, 160, 120, 'none') + forme('M88 60q28 -30 60 0q-32 30 -60 0z', '#fff') + rond(118, 60, 12, '#57b4e8', CT) + rond(118, 60, 5, E) + trait('M92 44l-4 -7M106 36l-2 -8M122 34v-8M136 38l4 -7', E, 1.8); for (i = 0; i < 3; i++) o += g('translate(' + (8 + i * 24) + ' ' + (44 - i * 3) + ') rotate(' + (i * 6 - 6) + ')', rect(0, 0, 22, 28, '#fffdf7', CT) + rond(11, 10 + i * 4, 4, '#ef5b5b')); return o + trait('M74 60h8m-4 -4l4 4l-4 4', '#e8505b', 2.2); }
    if (k === 'zootrope' || k === 'praxi') {
      o = rect(0, 0, 160, 120, 'none') + trait('M80 84v22', E, 4) + ell(80, 108, 26, 5, '#c98f4e', CT);
      o += forme('M26 34v40q0 12 54 12t54 -12V34z', '#59628f') + ell(80, 34, 54, 12, '#3d456e', CT);
      if (k === 'zootrope') { for (i = 0; i < 7; i++) o += rect(34 + i * 15 - 2.5, 44 + (i === 3 ? 4 : Math.abs(i - 3)) * -1 + 4, 5, 18, '#fffdf7', CT); o += ell(80, 36, 44, 8, '#fffdf7', ' stroke="#d2c4a8" stroke-width="1"') + rond(56, 36, 2.5, '#ef5b5b') + rond(80, 39, 2.5, '#ef5b5b') + rond(104, 36, 2.5, '#ef5b5b'); }
      else { o += ell(80, 36, 44, 8, '#fffdf7', ' stroke="#d2c4a8" stroke-width="1"') + forme('M62 12h36v24q-18 6 -36 0z', '#cfeefc') + trait('M71 13v25M80 12v27M89 13v25', E, 1.2) + ell(80, 12, 18, 4, '#eaf8fe', CT) + trait('M66 18l4 8M84 16l3 8', '#fff', 2) + rond(46, 36, 2.5, '#ef5b5b') + rond(114, 36, 2.5, '#ef5b5b') + rond(75, 24, 1.6, '#ef5b5b') + rond(85, 26, 1.6, '#ef5b5b'); }
      return o;
    }
    if (k === 'scenar') { o = rect(0, 0, 160, 120, 'none') + rect(18, 10, 124, 100, '#fffdf7', CT); for (i = 0; i < 4; i++) o += rect(26 + (i % 2) * 58, 18 + Math.floor(i / 2) * 46, 50, 32, '#cfeefc', CT) + rond(40 + (i % 2) * 58 + i * 5, 36 + Math.floor(i / 2) * 46, 6 + i * 1.5, '#57b4e8', CT) + trait('M28 ' + (56 + Math.floor(i / 2) * 46) + 'h30', '#b9bfd0', 1.6); return o; }
    if (k === 'temps') { o = rect(0, 0, 160, 120, 'none') + rect(10, 20, 140, 30, '#fffdf7', CT) + rect(10, 58, 140, 22, '#fffdf7', CT) + rect(10, 86, 140, 22, '#fffdf7', CT); for (i = 0; i < 6; i++) o += rect(14 + i * 23, 24, 19, 22, '#cfeefc', CT) + rond(23 + i * 23, 40 - Math.abs(Math.sin(i * 1.05)) * 8, 4, '#ef5b5b'); return o + rond(23, 69, 6, '#ffc93c', CT) + rond(92, 69, 6, '#ffc93c', CT) + rect(40, 91, 80, 12, '#b79cf0', CT) + trait('M69 12v102', '#e8505b', 2.5) + forme('M63 8h12l-6 9z', '#e8505b', ''); }
    if (k === 'table') { o = rect(0, 0, 160, 120, 'none') + forme('M14 96l16 -70h100l16 70z', '#59628f') + forme('M36 88l11 -54h66l11 54z', '#fff9d6') + g('translate(58 30) scale(.45)', grigri({ y: 110, bouche: 'sourire', bd: 120 })) + g('rotate(35 124 40)', rect(120, 14, 8, 44, '#ffc93c', CT) + forme('M120 58h8l-4 9z', '#f6d2a0')); return o; }
    return o;
  };

  /* ───────── la série difficile (grands.js) ───────── */
  function mot(x, y, s, t, f, plus) { return '<text x="' + r1(x) + '" y="' + r1(y) + '" text-anchor="middle" font-size="' + s + '" font-weight="800" fill="' + (f || E) + '"' + (plus || '') + '>' + t + '</text>'; }
  function auto(x, y, s, f) { return g('translate(' + r1(x) + ' ' + r1(y) + ') scale(' + s + ')', forme('M-16 0v-7q1 -4 6 -4l4 -7h12l6 7q5 0 5 5v6z', f || '#ef5b5b') + forme('M-4 -11l3 -5h4v5zM5 -11v-5h1.500l4 5z', '#cfeefc', '') + rond(-9, 0, 4, E) + rond(10, 0, 4, E) + rond(-9, 0, 1.6, '#eef1f7') + rond(10, 0, 1.6, '#eef1f7')); }
  function engin(x, y, s) { return g('translate(' + r1(x) + ' ' + r1(y) + ') scale(' + s + ')', forme('M-7 10l-7 7v-11l7 -6zM7 10l7 7v-11l-7 -6z', '#ef5b5b') + forme('M0 -18c7 5 9 13 7 32h-14c-2 -19 0 -27 7 -32z', '#f4f6fb') + rond(0, -2, 3.6, '#7fd0f5', CT)); }
  function mobile(o, x, y, s) { return o === 'auto' ? auto(x, y + 4 * s, s) : o === 'fusee' ? engin(x, y, s) : o === 'oiseau' ? oiselet(x, y, s, 7) : ballon(x, y, 10 * s); }
  // le quadrillage : une colonne par image, la hauteur en carreaux (v) ; ou une ligne par image, la distance en carreaux (h)
  function endroit(sens, max, n, k, v) { return sens === 'v' ? [22 + (n > 1 ? 128 * k / (n - 1) : 64), 100 - 88 * v / max] : [24 + 120 * v / max, 20 + (n > 1 ? 84 * k / (n - 1) : 42)]; }
  F.pos = function (t, sens, max, liste, obj) {
    var o = rect(0, 0, 160, 120, '#fffdf7'), L = liste.split('-'), n = L.length, i, p, q, d = '', gras = '';
    max = +max;
    for (i = 0; i <= max; i++) {
      p = endroit(sens, max, n, 0, i); q = endroit(sens, max, n, n - 1, i);
      if (sens === 'v') { if (i % 4) d += 'M13 ' + r1(p[1]) + 'H158'; else gras += 'M13 ' + r1(p[1]) + 'H158'; if (i % 2 === 0) o += mot(6, p[1] + 2.2, 6.5, i, '#5b648c'); }
      else { if (i % 4) d += 'M' + r1(p[0]) + ' 12V112'; else gras += 'M' + r1(p[0]) + ' 12V112'; if (i % 2 === 0) o += mot(p[0], 8, 6.5, i, '#5b648c'); }
    }
    o += trait(d, '#d9e2ee', 0.7) + trait(gras, '#a9b8d0', 1);
    L.forEach(function (x, k) {
      var v = parseFloat(x), e = x.slice(String(v).length), c = endroit(sens, max, n, k, v), a = endroit(sens, max, n, k, 0), num = sens === 'v' ? [c[0], 117] : [7, a[1] + 2.5];
      var s = obj || (sens === 'h' ? 'auto' : 'balle'), taille = s === 'balle' ? 0.55 : s === 'auto' ? 0.42 : s === 'fusee' ? 0.4 : 0.5;
      if (sens === 'h') o += trait('M24 ' + r1(a[1] + 6) + 'H144', '#c9b48e', 1);
      if (e) o += sens === 'v' ? rect(c[0] - 6.5, 9, 13, 101, e === 'c' ? '#ffc93c' : '#ffe9ad', ' opacity=".35" rx="3"') : rect(18, a[1] - 6.5, 132, 13, e === 'c' ? '#ffc93c' : '#ffe9ad', ' opacity=".35" rx="3"');
      o += mobile(s, c[0], c[1], taille);
      if (e === 'c' || e === 'x') o += rond(c[0], c[1], 8.5, 'none', ' stroke="' + (e === 'x' ? '#d8404d' : '#3f8fdc') + '" stroke-width="1.800"' + (e === 'x' ? ' stroke-dasharray="3 2"' : ''));
      o += mot(num[0], num[1], 6.5, k + 1, e ? '#a8431f' : E);
    });
    return o;
  };
  F.mob = function (t, o, max, x, v) {
    if (o === 'auto') return pre() + rect(0, 92, 160, 20, '#8b93ad') + trait('M6 102h14M36 102h14M66 102h14M96 102h14M126 102h14', '#fff', 2) + auto(20 + 118 * v / max, 98, 0.9);
    var y = 94 - 74 * v / max;
    return (o === 'fusee' ? rect(0, 0, 160, 120, mix('#cfeefc', '#7fb7e6', v / max)) + rect(0, 104, 160, 16, '#b9bfd0') + (+v ? forme('M' + (x - 4) + ' ' + r1(y + 9) + 'q4 14 8 0z', '#ffb02e', '') : '') : pre() + (o === 'balle' ? ell(+x, 105, 9 - 4 * v / max, 2.2, '#5d9c5a', ' opacity=".6"') : '')) + mobile(o, +x, y, o === 'fusee' ? 0.8 : 1);
  };
  F.compte = function (t, ips, s) {
    var o = rect(0, 0, 160, 120, '#fffdf7') + rect(6, 10, 148, 46, E, ' rx="4"'), i;
    for (i = 0; i < 9; i++) o += rect(11 + i * 16, 13, 8, 5, '#fffdf7', ' rx="1"') + rect(11 + i * 16, 48, 8, 5, '#fffdf7', ' rx="1"');
    for (i = 0; i < 4; i++) o += rect(10 + i * 36, 21, 32, 24, '#cfeefc') + ballon(18 + i * 36 + i * 3, 40 - 9 * Math.sin(PI * i / 3), 4);
    o += rect(12, 66, 78, 44, '#ffc93c', CT + ' rx="8"') + mot(51, 90, 24, ips) + mot(51, 104, 9.5, 'images par s');
    return o + rond(124, 88, 22, '#fff', CT) + trait('M124 70v3M142 88h-3M124 106v-3M106 88h3', '#8b93ad', 2) + mot(124, 95, 18, s === 'q' ? '?' : s + ' s', '#d8404d');
  };
  F.feuille = function () {
    var o = rect(0, 0, 160, 120, 'none') + rect(14, 12, 132, 96, '#fffdf7', CT), i, j, r = [0, 0, 0, 1, 2, 2];
    for (i = 0; i < 6; i++) { o += rect(19 + i * 21, 32, 18, 24, ['#cfeefc', '#ffe066', '#ffd3df'][r[i]], CT) + mot(28 + i * 21, 27, 9, i + 1, '#5b648c') + mot(28 + i * 21, 50, 14, 'ABC'.charAt(r[i])); for (j = 0; j < 2; j++) o += rect(19 + i * 21, 62 + j * 21, 18, 17, '#f3eddf', ' stroke="#d2c4a8" stroke-width="1"'); }
    return o + rond(28, 70, 4, '#ef5b5b', CT) + rond(91, 91, 4, '#3f8fdc', CT);
  };
  // la caméra : on voit ce qu'elle filme. Elle attend un peu au départ et à l'arrivée
  F.cam = function (t, m) {
    var u = c01((t - 0.12) / 0.6), k, v;
    u = u * u * (3 - 2 * u);
    if (m === 'pano') return g('translate(' + r1(-170 * u) + ' 0)', rect(0, 0, 340, 120, '#cfeefc') + rond(150, 22, 11, '#ffd75e') + nuage(56, 26, 1, '#fff') + nuage(250, 24, 1.1, '#fff') + forme('M0 98q50 -16 110 -4t120 -4t110 2v28H0z', '#8fd18a', '') + rect(0, 104, 340, 16, '#7cc477') + arbre(36, 102, 1.1) + arbre(120, 100, 0.8) + g('translate(184 98)', rect(-16, -24, 32, 24, '#fff7e6', CT) + forme('M-21 -24l21 -18l21 18z', '#e8505b') + rect(-5, -14, 10, 14, '#9c6b3f', CT)) + grigri({ x: 262, y: 104, bd: 60 }) + arbre(318, 102, 1.1));
    v = m === 'avant' ? u : 1 - u; k = 1 + 2 * v;
    return g('translate(' + r1(80 - 80 * v) + ' ' + r1(60 - 60 * v) + ') translate(' + r1(80 * v) + ' ' + r1(60 * v) + ') scale(' + r1(k * 100) / 100 + ') translate(' + r1(-80 - 18 * v) + ' ' + r1(-60 - 11 * v) + ')', pre() + arbre(30, 102, 1.1) + arbre(140, 100, 0.8) + rond(62, 100, 3, '#ff8fb5', CT) + grigri({ x: 98 }));
  };
  F.angle = function (t, a) {
    var y = { haut: 22, face: 72, bas: 98 }[a], o = pre() + grigri({ x: 118, y: 104 }), r = { haut: 32, face: 0, bas: -18 }[a];
    o += g('rotate(' + r + ' 34 ' + y + ')', forme('M44 ' + y + 'L112 ' + (y - 20) + 'V' + (y + 20) + 'z', '#fff3b0', ' opacity=".6"'));
    if (a !== 'bas') o += trait(a === 'haut' ? 'M28 26L20 108M36 26L44 108M24 66h15M22 88h20' : 'M34 80L22 108M34 80L46 108M34 80V108', '#8a5a2b', 2.6);
    return o + g('rotate(' + r + ' 34 ' + y + ')', rect(20, y - 9, 22, 17, '#59628f', CT) + forme('M42 ' + (y - 4) + 'l8 -4v15l-8 -4z', '#3d456e') + rond(25, y - 13, 5, '#3d456e', CT) + rond(36, y - 13, 5, '#3d456e', CT) + rond(27, y - 1, 2, '#ef5b5b'));
  };
  function miroir(x, dedans) { return g('translate(' + r1(2 * x) + ' 0) scale(-1 1)', dedans); }
  F.rac = function (t, x, sens, lieu) { x = +x; var m = rect(x - 25, 66, 13, 19, '#e8505b', CT + ' rx="4"') + rect(x - 28, 75, 6, 9, '#ffc93c', CT + ' rx="2"') + marcheur(x / 44, x, 106); return LIEUX[lieu]() + (lieu === 'pre' ? arbre(46, 100, 0.8) : '') + (sens === 'g' ? miroir(x, m) : m); };
  function lapinou(x, y) { return g('translate(' + x + ' ' + y + ')', forme('M-7 -26q-10 -30 -1 -34q9 4 7 32zM3 -28q0 -32 9 -32q8 6 -3 36z', '#f4f0ea') + ell(-4, 10, 20, 24, '#f4f0ea', CT) + rond(2, -14, 17, '#f4f0ea', CT) + rond(8, -17, 2.4, E) + rond(18, -11, 2.4, '#ff9db0', CT) + trait('M16 -7q-3 4 -7 1', E, 1.5)); }
  F.face = function (t, qui, cote, regard) {
    var x = cote === 'g' ? 46 : 114, m = qui === 'grigri' ? grigri({ x: x, y: 124, s: 2, profil: 1, bouche: 'rire' }) : qui === 'oiseau' ? oiselet(x, 82, 3, 7) + trait('M' + (x - 8) + ' 106v14M' + (x + 8) + ' 106v14', '#f08030', 3) : lapinou(x, 88);
    return pre() + nuage(cote === 'g' ? 122 : 38, 30, 0.8, '#fff') + (regard === 'g' ? miroir(x, m) : m);
  };
  F.acc = function (t, x, b, c, cadre) {
    x = +x;
    var o = pre() + arbre(148, 100, 0.8) + trait('M' + (x + 16) + ' 74L' + (x + 24) + ' 60', E, 1.2) + ballon(x + 25, 51, 9.5, 0.92, 1, { r: '#ef5b5b', b: '#3f8fdc', j: '#ffc93c' }[b]) + marcheur(x / 44, x, 104, { bd: 95, bouche: 'sourire' });
    if (c === '1') o += rect(x - 12, 55, 24, 4, '#6a4a9c', CT) + rect(x - 8, 43, 16, 13, '#8a6fd1', CT) + rect(x - 8, 51, 16, 3, '#ffc93c');
    return cadre === 'moyen' ? g('translate(80 60) scale(1.700) translate(' + (-x - 6) + ' -74)', o) : o;
  };
  var MINES = { etoile: [{ bouche: 'rire', yeux: 'r' }, { bouche: 'envers', sourcils: 'fronces' }], gateau: [{ bouche: 'rire', yeux: 'r' }, { bouche: 'envers', sourcils: 'tombants' }], orage: [{ bouche: 'ronde', sourcils: 'tombants', yeux: 'g' }, { bouche: 'rire', yeux: 'r' }] };
  F.vois = function (t, s, k) {
    var fond = s === 'etoile' ? nuit : s === 'orage' ? function () { return rect(0, 0, 160, 120, '#aab6d3'); } : pre, p;
    if (k === '1') return fond() + (s === 'etoile' ? etoile(80, 62, 34) + trait('M80 14v8M36 40l8 5M124 40l-8 5M44 100l7 -7M116 100l-7 -7', '#fff3b0', 3) : s === 'gateau' ? g('translate(80 100) scale(3.600)', gateau(0, 0)) : g('translate(-76 4) scale(1.600)', ACCESSOIRES.orage()));
    p = k === '0' ? { bouche: 'ligne', ry: -1.5 } : MINES[s][k === '2' ? 0 : 1];
    return cadrer(fond() + grigri({ x: 80, bouche: p.bouche, yeux: p.yeux, sourcils: p.sourcils, ry: p.ry }), 'gros', 80, 102);
  };
  F.koul = function (t, s) {
    function plan(x, dedans) { return rect(x - 2, 28, 74, 64, E, ' rx="3"') + '<svg x="' + x + '" y="32" width="70" height="56" viewBox="5 0 150 120" preserveAspectRatio="xMidYMid slice">' + dedans + '</svg>'; }
    return rect(0, 0, 160, 120, '#fffdf7') + plan(6, F.vois(0, s, '1')) + plan(84, F.vois(0, s, '0')) + mot(41, 108, 11, 'Plan 1', '#5b648c') + mot(119, 108, 11, 'Plan 2', '#5b648c') + mot(80, 18, 11, 'puis', '#e8505b');
  };
  F.nb = function (t, n) { return rect(0, 0, 160, 120, '#fffdf7') + mot(80, 84, 68, n + ' s'); };
  F.ligne = function (t, total, vals, choisis) {
    vals = vals.split('.').map(Number); total = +total;
    var v = choisis.split('-').map(function (k) { return vals[+k]; }), somme = v.reduce(function (a, b) { return a + b; }, 0), M = Math.max(total, somme), u = 140 / M, o = rect(0, 0, 160, 120, '#fffdf7'), x = 10, i, d = '';
    v.forEach(function (n, k) { o += rect(x, 38, n * u, 36, ['#7fd0f5', '#ffc93c', '#ff9db0'][k], CT) + mot(x + n * u / 2, 54, n * u < 14 ? 9 : 13, k + 1) + mot(x + n * u / 2, 68, n * u < 14 ? 7 : 10, n + ' s', '#5b648c'); x += n * u; });
    for (i = 0; i <= M; i++) d += 'M' + r1(10 + i * u) + ' 78v' + (i % 5 ? 4 : 8);
    o += trait('M10 78h140' + d, '#8b93ad', 1.4) + trait('M' + r1(10 + total * u) + ' 24V92', '#d8404d', 2.2, ' stroke-dasharray="4 3"') + forme('M' + r1(10 + total * u) + ' 22h-26v12h26z', '#d8404d') + mot(10 + total * u - 13, 31, 8.5, total + ' s', '#fff');
    return o + mot(80, 110, 13, 'Total : ' + somme + ' s', somme === total ? '#1f7a49' : E);
  };

  /* ───────── le dessin libre du studio : traits et tampons ───────── */
  var ENCRES = ['#2b3358', '#e8505b', '#3f8fdc', '#41b072', '#ffb02e'];
  function tampon(k, x, y) { return k === 'grigri' ? grigri({ x: x, y: y + 18, s: 0.75 }) : k === 'balle' ? ballon(x, y, 10) : k === 'etoile' ? etoile(x, y, 11) : k === 'coeur' ? forme('M' + x + ' ' + (y + 9) + 'q-12 -8 -10 -15q3 -7 10 -1q7 -6 10 1q2 7 -10 15z', '#ff8fb5') : oiselet(x, y, 1, 7); }
  function libre(im, pelure) {
    var o = '';
    (im || []).forEach(function (e) {
      if (e.t === 't') { o += tampon(e.k, e.x / 2, e.y / 2); return; }
      var d = '', i;
      for (i = 0; i < e.p.length; i += 2) d += (i ? 'L' : 'M') + e.p[i] / 2 + ' ' + e.p[i + 1] / 2;
      if (e.p.length === 2) d += 'h.01';
      o += trait(d, ENCRES[e.c] || E, e.w || 2.5);
    });
    return pelure ? '<g opacity=".28" style="filter:saturate(.3)">' + o + '</g>' : o;
  }

  /* ───────── par clé ───────── */
  var cache = {}, nb = 0;
  function image(cle) {
    if (cache[cle]) return cache[cle];
    var p = String(cle).split('@'), a = p[0].split(':'), f = F[a[0]], t = p.length > 1 ? +p[1] / 1000 : 0, r;
    if (!f) return '';
    try { r = f.apply(null, [t].concat(a.slice(1))); } catch (e) { r = ''; }
    if (nb++ > 1500) { cache = {}; nb = 0; }
    cache[cle] = r;
    return r;
  }
  function svg(dedans, vb, cls) { return '<svg viewBox="' + (vb || '0 0 160 120') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
  var SIGNE = {
    coche: '<path d="M5 13l4.500 4.500L19 7" fill="none" stroke="currentColor" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>',
    lire: '<path d="M8 5.500v13l11 -6.500z" fill="currentColor" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/>',
    pause: '<path d="M8 6v12M16 6v12" fill="none" stroke="currentColor" stroke-width="3.500" stroke-linecap="round"/>',
    suite: '<path d="M5 12h13M13 6.500l5.500 5.500l-5.500 5.500" fill="none" stroke="currentColor" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>',
    avant: '<path d="M19 12H6M11 6.500L5.500 12l5.500 5.500" fill="none" stroke="currentColor" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>',
    son: '<path d="M4 9.500v5h3.500l4.500 4v-13l-4.500 4z" fill="currentColor"/><path d="M15.500 9a4.500 4.500 0 0 1 0 6M18 6.500a8 8 0 0 1 0 11" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round"/>',
    plus: '<path d="M12 5v14M5 12h14" fill="none" stroke="currentColor" stroke-width="3.200" stroke-linecap="round"/>',
    copie: '<path d="M9 9h10v10H9zM5 15V5h10" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linecap="round" stroke-linejoin="round"/>',
    poubelle: '<path d="M5 7h14M10 7V4.500h4V7M7 7l1 12.500h8L17 7M10.500 10.500v6M13.500 10.500v6" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round" stroke-linejoin="round"/>',
    retour: '<path d="M8 5L4 9l4 4M4 9h10a5 5 0 0 1 0 10h-4" fill="none" stroke="currentColor" stroke-width="2.600" stroke-linecap="round" stroke-linejoin="round"/>',
    oignon: '<path d="M12 4c5 3 8 7 8 10a8 6 0 0 1 -16 0c0 -3 3 -7 8 -10zM12 4c-2 5 -2 11 0 16M12 4c2 5 2 11 0 16" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/>',
    garde: '<path d="M5 4h11l3 3v13H5zM8 4v5h7V4M8 20v-6h8v6" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linejoin="round"/>',
    crayon: '<path d="M4 20l1 -4.500L16 4.500l3.500 3.500L8.500 19zM14 6.500l3.500 3.500" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linejoin="round"/>',
    films: '<path d="M4 5h16v14H4zM4 9h16M4 15h16M8 5v4M16 5v4M8 15v4M16 15v4" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/>',
    boucle: '<path d="M17 4l3 3l-3 3M20 7H8a4 4 0 0 0 -4 4v1M7 20l-3 -3l3 -3M4 17h12a4 4 0 0 0 4 -4v-1" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linecap="round" stroke-linejoin="round"/>',
    note: '<path d="M9 18V6l10 -2v12" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linejoin="round"/><ellipse cx="6.500" cy="18" rx="3" ry="2.400" fill="currentColor"/><ellipse cx="16.500" cy="16" rx="3" ry="2.400" fill="currentColor"/>',
    cadenas: '<path d="M6 11h12v9H6zM8.500 11V8a3.500 3.500 0 0 1 7 0v3" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linejoin="round"/>'
  };
  var Dessins = { image: image, svg: svg, endroit: endroit, grigri: grigri, libre: libre, tampon: tampon, geo: geo, SIGNE: SIGNE, ENCRES: ENCRES, TAMPONS: ['grigri', 'balle', 'etoile', 'coeur', 'oiseau'], F: F,
    COULEURS: ['#e8505b', '#ffc93c', '#41b072', '#3f8fdc', '#b79cf0', '#ff8fb5'] };
  if (typeof module !== 'undefined' && module.exports) module.exports = Dessins; else racine.Dessins = Dessins;
})(typeof window !== 'undefined' ? window : this);
