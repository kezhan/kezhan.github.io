/* Les paysages de « Drapeaux jumeaux » : chaque scène se dessine à la taille qu'on lui donne (S = { w, h, large }, en vrais pixels). Aucun texte à apprendre ici : des lieux, des gens, des drapeaux. */
(function (R) {
  'use strict';
  var node = typeof require !== 'undefined', D = R.Dessins || node && require('./dessins.js'), G = R.Gestes || node && require('./gestes.js'), O = G.outils, X = {}, r = D.r, c = D.c, t = D.t, a = D.a, p = D.p, n = D.n, borne = O.borne;
  function P(l) { return 'M' + l.map(function (z) { return n(z[0]) + ' ' + n(z[1]); }).join('L') + 'z'; }

  /* ---------- les pièces ---------- */
  // un drapeau à son mât ; (x, y) : le pied du mât ; H : la hauteur du mât ; h : celle du drapeau ; k : un code, ou « orange »
  X.orange = function (h) { var l = h * 1.5; return r(0, 0, l, h, 0, '#fff', 0) + r(0, 0, l, h / 3, 0, '#f58220', 0) + r(0, h * 2 / 3, l, h / 3, 0, '#1e4785', 0) + r(0, 0, l, h, 0, 'url(#gTissu)', 0) + r(0, 0, l, h, 0, 'none', 1.6); };
  X.mat = function (k, x, y, H, h, haut) { return a(x, y - H, r(-3.500, 0, 7, H, 3, '#e9c46a', 2) + c(0, -3, 5.500, '#ffd34d', 2) + a(3, 7 + (H - h - 12) * (1 - (haut === undefined ? 1 : haut)), k === 'orange' ? X.orange(h) : D.drapeau(k, h))); };
  // quelqu'un : robe ou manteau de couleur f, taille k ; plus : couronne, barbe, cheveux
  X.gens = function (x, y, k, o) {
    var s = ''; if (o.robe) s += p('M-13-34Q-30-12-27 0H27Q30-12 13-34z', o.f); else s += p('M-15-34L-21 0H-3L0-12L3 0H21L15-34z', o.f);
    s += p('M-13-36Q-25-30-23-16M13-36Q25-30 23-16', '', 6) + p('M-13-36Q-25-30-23-16M13-36Q25-30 23-16', '', 2.600, ' style="stroke:' + o.f + '"') + (o.echarpe ? p('M-13-33L12-16', '', 7) + p('M-13-33L12-16', '', 4, ' style="stroke:' + o.echarpe + '"') : '');
    s += c(0, -49, 14, o.peau || '#f3cda6') + (o.long ? p('M-14-46Q-18-66 0-66T14-46Q15-34 19-30Q8-30 11-50Q0-52-8-58Q-10-50-11-32L-19-30Q-15-36-14-46z', o.cheveux || '#6b4226', 2) : p('M-14-49Q-15-65 0-65T14-49Q6-56-3-56T-14-49z', o.cheveux || '#6b4226', 2));
    if (o.barbe) s += p('M-12-44Q-13-28 0-27T12-44Q6-38 0-40T-12-44z', o.cheveux || '#6b4226', 2); s += c(-5, -49, 1.700, '#1d2440', 0) + c(5, -49, 1.700, '#1d2440', 0) + (o.barbe ? '' : p('M-4-42q4 3.500 8 0', '', 1.800));
    if (o.couronne) s += a(0, -69, D.I.couronne(), 0.46); return a(x, y, s, k);
  };
  X.maison = function (x, y, l, h, f, toit) {      // une maison à pignon ; toit : 0 en escalier, 1 en cloche, 2 en pointe
    var s = r(x, y - h, l, h, 0, f, 2), g = l * 0.62, i, j, li = Math.max(1, Math.floor(h / 22)); s += toit === 0 ? p('M' + n(x) + ' ' + n(y - h) + 'v-' + n(g * 0.3) + 'h' + n(l * 0.17) + 'v-' + n(g * 0.3) + 'h' + n(l * 0.17) + 'v-' + n(g * 0.35) + 'h' + n(l * 0.32) + 'v' + n(g * 0.35) + 'h' + n(l * 0.17) + 'v' + n(g * 0.3) + 'h' + n(l * 0.17) + 'v' + n(g * 0.3) + 'z', f, 2) : toit === 1 ? p('M' + n(x) + ' ' + n(y - h) + 'q' + n(l * 0.28) + ' -2 ' + n(l * 0.28) + ' -' + n(g * 0.8) + 'q' + n(l * 0.22) + ' -' + n(g * 0.35) + ' ' + n(l * 0.44) + ' 0q0 ' + n(g * 0.78) + ' ' + n(l * 0.28) + ' ' + n(g * 0.8) + 'z', f, 2) : p('M' + n(x - 2) + ' ' + n(y - h) + 'l' + n(l / 2 + 2) + ' -' + n(g) + 'l' + n(l / 2 + 2) + ' ' + n(g) + 'z', '#4a5a78', 2);
    for (j = 0; j < li; j++) for (i = 0; i < 2; i++) s += r(x + l * (0.2 + i * 0.36), y - h + 5 + j * (h - 8) / li, l * 0.24, Math.min(11, (h - 8) / li * 0.62), 1, j === li - 1 && i ? '#7a4a28' : '#e9f6fb', 1.400); return s;
  };
  X.arbre = function (x, y, k, f) { return a(x, y, r(-3, -14, 6, 14, 1, '#8a5a2b', 2) + c(0, -26, 16, f || '#5d9b46', 2) + c(-6, -31, 4, '#86c063', 0), k); };
  X.vagues = function (x0, x1, y, f) { var s = 'M' + n(x0) + ' ' + n(y), x; for (x = x0; x < x1; x += 28) s += 'q7-6 14 0t14 0'; return '<path d="' + s + '" fill="none" stroke="' + (f || '#fff') + '" stroke-opacity=".7" stroke-width="2.4" stroke-linecap="round"/>'; };
  X.navire = function (x, y, k, pav) { return a(x, y, p('M-74-8H70Q64 26 40 28H-46Q-68 24-74-8z', '#8a5a2b') + p('M-74-8L-78-28H-48V-8z', '#a06a34') + p('M-60 6H60', '', 2, ' style="stroke:#e9c46a"') + p('M-28-8V-92M22-8V-104', '', 4.500) + p('M-26-84Q4-70-2-30H-46Q-36-58-26-84zM25-94Q60-78 52-28H4Q18-60 25-94z', '#fff6e2') + a(22, -132, r(-2, 0, 4, 30, 1, '#e9c46a', 2) + a(2, 1, pav)) + c(-40, 8, 4, '#1d2440', 0) + c(-14, 8, 4, '#1d2440', 0) + c(12, 8, 4, '#1d2440', 0) + c(38, 8, 4, '#1d2440', 0), k); };

  /* ---------- les deux drapeaux au vent : l'énigme ---------- */
  X.enigme = function (A, B) { return function (e, S) {
    var H = Math.min(S.h * 0.8, 540), h = Math.min(S.w * 0.4 / Math.max(D.ratio(A), D.ratio(B)), H * 0.55), y = S.h * 0.95, m = borne(S.w * 0.13, 44, 90); return O.fond(S) + O.nuage(S.w * 0.2, S.h * 0.14, S.w / 480) + O.nuage(S.w * 0.8, S.h * 0.2, S.w / 620) + O.colline(S) + X.mat(A, S.w * 0.05, y, H, h) + X.mat(B, S.w * 0.54, y - 8, H, h) + '<circle cx="' + S.w / 2 + '" cy="' + S.h * 0.74 + '" r="' + m + '" fill="url(#gHalo)"/>' + t(S.w / 2, S.h * 0.74 + m * 0.36, m, '?', '#1d2440'); }; };

  /* ---------- Pays-Bas : pomper l'eau d'un polder ---------- */
  function moulinXY(S) { return S.large ? [S.w * 0.56, S.h * 0.33, Math.min(S.w * 0.16, S.h * 0.25)] : [S.w * 0.6, S.h * 0.33, Math.min(S.w * 0.3, S.h * 0.24)]; }
  X.polder = {
    poignee: function (S, v) { var m = moulinXY(S), g = v * 4 * Math.PI - Math.PI / 2; return [m[0] + Math.cos(g) * m[2], m[1] + Math.sin(g) * m[2]]; },
    vers: function (S, x, y, e) { var m = moulinXY(S), g = Math.atan2(y - m[1], x - m[0]) + Math.PI / 2, d = g - e.v * 4 * Math.PI; d = Math.atan2(Math.sin(d), Math.cos(d)); return e.v + borne(d, -0.9, 0.9) / (4 * Math.PI); },
    scene: function (S, v) {
      var w = S.w, h = S.h, mer = h * 0.56, sol = h * 0.86, xd = w * 0.27, m = moulinXY(S), eau = mer + 12 + (sol - mer - 6) * v, s = O.fond(S) + O.nuage(w * 0.2, h * 0.13, w / 560) + O.nuage(w * 0.86, h * 0.1, w / 700), g = v * 720, i, x;
      s += '<path d="M0 ' + sol + 'H' + w + 'V' + h + 'H0z" fill="#8a6a45"/><path d="M' + (xd + 30) + ' ' + sol + 'H' + w + 'V' + (sol + 12) + 'H' + xd + 'z" fill="#6fae4a"/>';
      if (v > 0.55) { var u = Math.min(1, (v - 0.55) / 0.4), b = ['#e8604c', '#ffc933', '#f7a6c1', '#ff9238']; for (i = 0, x = w * 0.48; x < w * 0.985; x += 15, i++) s += '<g transform="translate(' + n(x) + ' ' + n(sol + 2) + ') scale(' + (u * 0.62).toFixed(2) + ')">' + p('M0 0V-26', '', 3, ' style="stroke:#3f8a3a"') + p('M-8-44Q0-38 0-46Q0-38 8-44Q10-28 0-26T-8-44z', b[i % 4], 2) + '</g>'; if (w > 420) s += '<g opacity="' + u + '">' + X.maison(w * 0.86, sol + 2, 40, 34, '#c8553d', 2) + '</g>'; }
      if (eau < sol) s += '<path d="M' + xd + ' ' + eau + 'H' + w + 'V' + (sol + 2) + 'H' + xd + 'z" fill="#5bb6d6" fill-opacity=".86"/>' + X.vagues(xd + 50, w + 20, eau + 9);
      s += '<path d="M0 ' + mer + 'H' + (xd + 8) + 'V' + (sol + 30) + 'H0z" fill="url(#gMer)"/>' + X.vagues(-10, xd - 16, mer + 12) + a(xd * 0.36, mer - 3, D.I.navireVieux(), borne(w / 700, 0.7, 1.1));
      s += p('M' + n(xd - 26) + ' ' + n(sol + 28) + 'L' + n(xd - 4) + ' ' + n(mer - 26) + 'H' + n(xd + 20) + 'L' + n(xd + 62) + ' ' + n(sol + 28) + 'z', '#8dbb58') + p('M' + n(xd - 26) + ' ' + n(sol + 28) + 'L' + n(xd - 4) + ' ' + n(mer - 26) + 'h7L' + n(xd - 10) + ' ' + n(sol + 28) + 'z', '#b9a27a', 2);
      s += '<path d="M' + (xd + 50) + ' ' + mer + 'H' + w + '" stroke="#1d2440" stroke-width="2.4" stroke-dasharray="9 8" stroke-opacity=".65"/>';
      var R = m[2], y = m[1], bas = sol + 4; s += p(P([[m[0] - borne((bas - y) * 0.21, R * 0.42, R * 0.52), bas], [m[0] - R * 0.27, y], [m[0] + R * 0.27, y], [m[0] + borne((bas - y) * 0.21, R * 0.42, R * 0.52), bas]]), '#fff') + p('M' + n(m[0] - R * 0.3) + ' ' + n(y + 2) + 'Q' + n(m[0]) + ' ' + n(y - R * 0.6) + ' ' + n(m[0] + R * 0.3) + ' ' + n(y + 2) + 'z', '#c8553d') + r(m[0] - 9, bas - 32, 18, 32, 5, '#8a5a2b', 2) + r(m[0] - 7, y + R * 0.6, 14, 15, 3, '#8fd0ee', 2);
      s += '<g transform="translate(' + n(m[0]) + ' ' + n(y) + ') rotate(' + n(g) + ')">'; for (i = 0; i < 4; i++) s += '<g transform="rotate(' + i * 90 + ')">' + p('M0 0V-' + n(R * 0.95), '', 3) + r(0, -R * 0.95, R * 0.27, R * 0.72, 1, '#fff3c9', 2) + p('M0-' + n(R * 0.72) + 'h' + n(R * 0.27) + 'M0-' + n(R * 0.48) + 'h' + n(R * 0.27), '', 1.4) + '</g>'; s += '</g>' + c(m[0], y, 6, '#ffd34d', 2);
      if (v > 0.02 && v < 0.97) for (i = 0; i < 4; i++) { var q = (v * 9 + i / 4) % 1, xa = xd + 44 - q * 62, ya = mer - 14 - Math.sin(q * Math.PI) * 26; s += '<circle cx="' + n(xa) + '" cy="' + n(ya) + '" r="5" fill="#5bb6d6" stroke="#1d2440" stroke-width="1.6"/>'; } return s + O.etiquette(w - borne(w * 0.15, 66, 90), mer - 2, 'la mer est là', borne(w / 34, 13, 17));
    }
  };

  /* ---------- Luxembourg : un château sur un rocher, puis une ville ---------- */
  X.rocher = {
    lieux: function (S) { var w = S.w, h = S.h; return [[w * 0.11, h * 0.74], [w * 0.52, h * 0.4], [w * 0.9, h * 0.79]]; }, outil: function (S) { return S.large ? [62, 56] : [62, 54]; },
    scene: function (S, e) {
      var w = S.w, h = S.h, u = e.u, i, x = w * 0.52, y = h * 0.46, L = Math.min(w * 0.27, h * 0.36), s = O.fond(S) + O.nuage(w * 0.82, h * 0.13, w / 560);
      s += '<path d="M0 ' + h * 0.6 + 'Q' + w * 0.2 + ' ' + h * 0.46 + ' ' + w * 0.42 + ' ' + h * 0.58 + 'T' + w + ' ' + h * 0.5 + 'V' + h + 'H0z" fill="#86bd62"/>'; for (i = 0; i < 7; i++) s += X.arbre(w * (0.66 + i * 0.055), h * (0.6 - i % 2 * 0.03), borne(w / 900, 0.6, 1), i % 3 ? '#4f8f3f' : '#6aa84f');
      s += '<path d="M0 ' + h * 0.8 + 'Q' + w * 0.18 + ' ' + h * 0.74 + ' ' + w * 0.34 + ' ' + h * 0.8 + 'V' + h + 'H0z" fill="url(#gPre)"/>' + p('M-6 ' + n(h * 0.93) + 'Q' + n(w * 0.26) + ' ' + n(h * 0.88) + ' ' + n(w * 0.34) + ' ' + n(h * 0.9) + 'T' + n(w * 0.72) + ' ' + n(h * 0.86) + 'T' + n(w + 6) + ' ' + n(h * 0.66) + 'V' + n(h * 0.8) + 'Q' + n(w * 0.86) + ' ' + n(h * 0.94) + ' ' + n(w * 0.7) + ' ' + n(h * 0.97) + 'T-6 ' + n(h + 6) + 'z', '#5bb6d6', 2) + X.vagues(w * 0.36, w * 0.66, h * 0.93);
      s += p('M' + n(x - L * 1.15) + ' ' + n(h * 0.9) + 'L' + n(x - L * 1.02) + ' ' + n(y + L * 0.5) + 'L' + n(x - L * 0.8) + ' ' + n(y + 8) + 'L' + n(x - L * 0.2) + ' ' + n(y - 4) + 'L' + n(x + L * 0.75) + ' ' + n(y + 2) + 'L' + n(x + L * 0.95) + ' ' + n(y + L * 0.6) + 'L' + n(x + L * 1.2) + ' ' + n(h * 0.88) + 'Q' + n(x) + ' ' + n(h * 0.93) + ' ' + n(x - L * 1.15) + ' ' + n(h * 0.9) + 'z', 'url(#gRoche)') + p('M' + n(x - L * 0.6) + ' ' + n(y + 22) + 'l-8 ' + n(L * 0.5) + 'M' + n(x - L * 0.1) + ' ' + n(y + 18) + 'l6 ' + n(L * 0.7) + 'M' + n(x + L * 0.45) + ' ' + n(y + 24) + 'l12 ' + n(L * 0.45), '', 2, ' stroke-opacity=".45"');
      if (e.ou !== null && u > 0) {
        var U = Math.min(1, u * 2), V = Math.max(0, u * 2 - 1), k = L / 66; s += a(x - L * 0.12, y - 20 * k * U, D.I.chateau(), n(k * U * 100) / 100 || 0.01);
        if (V > 0) { var ma = ['#f3e3bd', '#e9c46a', '#f6d9b8', '#ead2a0'], l = L * 0.22; for (i = 0; i < 9; i++) { var mx = i < 4 ? w * 0.03 + i * l * 1.1 : x + L * 1.12 + (i - 4) * l * 1.1; if (mx > w - l) continue; s += '<g transform="translate(0 ' + n((1 - V) * 60) + ')" opacity="' + n(V) + '">' + X.maison(mx, i < 4 ? h * 0.86 : h * 0.7 - (i - 4) * 5, l, l * 1.1, ma[i % 4], 2) + '</g>'; } s += '<g opacity="' + n(V) + '">' + X.mat('lu', x + L * 0.42, y, L * 0.92, L * 0.3) + '</g>'; }
      } return s;
    }
  };

  /* ---------- Amsterdam : une digue au bout d'une rivière, puis des canaux ---------- */
  D.I.digue = function () { return p('M-30 14L-18-10H18L30 14z', '#b9a27a') + p('M-22-2H22M-26 6H26M-8-10V-2M8-10V-2M-14-2V6M0-2V6M14-2V6', '', 1.800) + p('M-32 21q5-5 10.600 0t10.600 0t10.600 0t10.600 0t10.600 0t10.600 0', '', 2.400) + p('M-10-14V-26H10V-14', '', 3.400); };
  X.digue = {
    // vue du ciel : la mer en haut, la rivière qui arrive d'en bas
    lieux: function (S) { var w = S.w, h = S.h; return [[w * 0.52, h * 0.86], [w * 0.5, h * 0.42], [w * 0.8, h * 0.13]]; }, outil: function () { return [62, 54]; },
    scene: function (S, e) {
      var w = S.w, h = S.h, u = e.u, i, j, cx = w * 0.5, cy = h * 0.42, b = borne(Math.min(w * 0.105, h * 0.1), 24, 90), s = '<rect width="' + w + '" height="' + h + '" fill="url(#gMer)"/>' + X.vagues(w * 0.55, w * 0.95, h * 0.07) + X.vagues(w * 0.3, w * 0.5, h * 0.2) + X.vagues(w * 0.72, w * 0.98, h * 0.2);
      s += p('M-6 ' + n(h * 0.4) + 'Q' + n(w * 0.22) + ' ' + n(h * 0.27) + ' ' + n(cx - b * 1.5) + ' ' + n(h * 0.33) + 'Q' + n(cx - b * 0.7) + ' ' + n(h * 0.36) + ' ' + n(cx - b * 0.6) + ' ' + n(cy) + 'Q' + n(cx - b * 0.9) + ' ' + n(h * 0.62) + ' ' + n(cx - b * 0.2) + ' ' + n(h * 0.75) + 'T' + n(cx) + ' ' + n(h + 6) + 'H-6z', '#9ccc6c', 2) + p('M' + n(w + 6) + ' ' + n(h * 0.36) + 'Q' + n(w * 0.75) + ' ' + n(h * 0.26) + ' ' + n(cx + b * 1.5) + ' ' + n(h * 0.33) + 'Q' + n(cx + b * 0.7) + ' ' + n(h * 0.36) + ' ' + n(cx + b * 0.6) + ' ' + n(cy) + 'Q' + n(cx + b * 0.3) + ' ' + n(h * 0.62) + ' ' + n(cx + b) + ' ' + n(h * 0.75) + 'T' + n(cx + b * 1.2) + ' ' + n(h + 6) + 'H' + n(w + 6) + 'z', '#9ccc6c', 2);
      for (i = 0; i < 6; i++) s += X.arbre(w * [0.08, 0.17, 0.9, 0.8, 0.95, 0.06][i], h * [0.93, 0.98, 0.94, 0.99, 0.62, 0.6][i], borne(w / 800, 0.6, 1));
      if (e.ou === 1 && u > 0) {
        for (i = 1; i <= 3; i++) { var U = borne(u * 4 - i, 0, 1), R = b * (1 + i * 0.95); if (U > 0) s += '<path d="M' + n(cx - R) + ' ' + n(cy - 2) + 'A' + n(R) + ' ' + n(R * 0.92) + ' 0 0 0 ' + n(cx + R) + ' ' + n(cy - 2) + '" fill="none" stroke="#1d2440" stroke-width="' + n(b * 0.3 + 4) + '" stroke-dasharray="' + n(U * R * 3.1) + ' 2000"/><path d="M' + n(cx - R) + ' ' + n(cy - 2) + 'A' + n(R) + ' ' + n(R * 0.92) + ' 0 0 0 ' + n(cx + R) + ' ' + n(cy - 2) + '" fill="none" stroke="#4aa9cd" stroke-width="' + n(b * 0.3) + '" stroke-dasharray="' + n(U * R * 3.1) + ' 2000"/>'; }
        var F = ['#c8553d', '#f3e3bd', '#7a4a3a', '#e9a15a', '#4f6d7a'], N = [0, 5, 8, 11]; for (i = 1; i <= 3; i++) if (u * 4 - i > 0.5) for (j = 0; j < N[i]; j++) { var g = Math.PI * (j + 0.5) / N[i], rr = b * (1 + (i + 0.5) * 0.95), l = b * 0.5, mx = cx + Math.cos(g) * rr, my = cy + Math.sin(g) * rr * 0.92; if (Math.abs(mx - cx - b * 0.2) < b * 0.75) continue; s += X.maison(mx - l / 2, my + l * 0.7, l, l, F[(i + j) % 5], j % 3); }
      }
      if (e.ou === 1) { s += p('M' + n(cx - b * 0.95) + ' ' + n(cy - b * 0.26) + 'H' + n(cx + b * 0.95) + 'V' + n(cy + b * 0.26) + 'H' + n(cx - b * 0.95) + 'z', '#d8bd8a') + p('M' + n(cx - b * 0.95) + ' ' + n(cy) + 'H' + n(cx + b * 0.95) + 'M' + n(cx - b * 0.4) + ' ' + n(cy - b * 0.26) + 'v' + n(b * 0.26) + 'M' + n(cx + b * 0.4) + ' ' + n(cy) + 'v' + n(b * 0.26), '', 1.6); if (u >= 1) s += O.etiquette(cx, cy - b * 0.75, 'dam', borne(w / 30, 16, 24), '#ffe48c'); }
      return s + t(cx + b * 0.32, h * 0.965, borne(w / 34, 14, 20), 'l’Amstel', '#fff', ' font-style="italic"' );
    }
  };

  /* ---------- remonter le temps ---------- */
  function sol(S, f, y) { y = (y || 0.8) * S.h; return '<path d="M0 ' + n(y) + 'Q' + n(S.w * 0.3) + ' ' + n(y - 16) + ' ' + n(S.w * 0.6) + ' ' + n(y) + 'T' + S.w + ' ' + n(y - 6) + 'V' + S.h + 'H0z" fill="' + (f || 'url(#gPre)') + '"/>'; }
  function K(S, m) { return borne(Math.min(S.w / 265, S.h / 235), 0.62, m || 2.4); }
  // deux pays côte à côte : un drapeau et quelqu'un de chaque côté
  X.deux = function (o) { return function (S) {
    var k = K(S), y = Math.min(S.h * 0.9, S.h - borne(S.w / 27, 14, 20) * 1.9), H = Math.min(S.h * 0.74, 460), h = Math.min(S.w * 0.38 / 1.68, H * 0.42), s = O.fond(S, o.ciel) + O.nuage(S.w * 0.5, S.h * 0.26, S.w / 700) + sol(S), m = borne(S.w / 27, 14, 20);
    s += X.mat(o.a.k, S.w * 0.05, y, H, Math.min(h, S.w * 0.45 / (D.ratio(o.a.k) || 1.5))) + X.mat(o.b.k, S.w * 0.55, y, H, h); if (o.trait) s += '<path d="M' + S.w * 0.5 + ' ' + S.h * 0.36 + 'V' + S.h + '" stroke="#1d2440" stroke-width="3" stroke-dasharray="4 9" stroke-linecap="round"/>';
    return s + X.gens(S.w * 0.31, y + 6, k * (o.a.t || 1), o.a) + X.gens(S.w * 0.81, y + 6, k * (o.b.t || 1), o.b) + O.etiquette(S.w * 0.27, S.h - m * 0.9, o.a.n, m) + O.etiquette(S.w * 0.76, S.h - m * 0.9, o.b.n, m); }; };
  X.loi1972 = function (S) {
    var k = K(S), l = Math.min(S.w * 0.8, 430), h = Math.min(S.h * 0.66, 270), x = (S.w - l) / 2, y = S.h * 0.24, H = Math.min(h * 0.5, l * 0.24); return O.fond(S, '#e8d9b6') + r(x + 8, y + 10, l, h, 8, '#1d2440', 0, ' fill-opacity=".16"') + r(x, y, l, h, 8, '#fffaf0') + [0, 1, 2].map(function (i) { return r(x + l * 0.1, y + h * (0.66 + i * 0.09), l * [0.8, 0.74, 0.4][i], 5, 2, '#d8cba6', 0); }).join('') + a(x + l * 0.07, y + h * 0.12, D.drapeau('lu', H)) + a(x + l * 0.57, y + h * 0.12, r(0, 0, H * 0.72, H, 8, '#00a3e0') + t(H * 0.36, H * 0.64, H * 0.4, '✓', '#fff')) + a(x + l * 0.57 + H * 0.9, y + h * 0.12, r(0, 0, H * 0.72, H, 8, '#1e4785') + p('M' + n(H * 0.16) + ' ' + n(H * 0.3) + 'l' + n(H * 0.4) + ' ' + n(H * 0.4) + 'm0-' + n(H * 0.4) + 'l-' + n(H * 0.4) + ' ' + n(H * 0.4), '', 5, ' style="stroke:#fff"')) + c(x + l * 0.86, y + h * 0.86, 20 * k, '#e8604c') + a(x + l * 0.86, y + h * 0.86, D.I.couronne(), 0.46 * k); };
  X.lever = function (S) {
    var k = K(S) * 0.8, y = S.h * 0.9, H = Math.min(S.h * 0.74, 470), l = borne(S.w * 0.13, 34, 100), s = O.fond(S) + O.nuage(S.w * 0.78, S.h * 0.24, S.w / 600), i, f = ['#f3e3bd', '#e9c46a', '#f6d9b8', '#ead2a0', '#f3e3bd', '#e0b984', '#f6d9b8', '#ead2a0', '#f3e3bd', '#e9c46a']; for (i = 0; i * l * 1.04 < S.w; i++) s += X.maison(i * l * 1.04, S.h * 0.8, l, l * (1 + (i * 7 % 3) * 0.18), f[i % 10], 2);
    s += sol(S, '#d9c49a', 0.79) + X.mat('lu', S.w * 0.42, y, H, H * 0.36); var g = [['#4a6fb0', 0.12], ['#c8553d', 0.27], ['#6a8f4e', 0.6], ['#8a5a9b', 0.76], ['#3f7f86', 0.9]]; return s + g.map(function (z, i) { return X.gens(S.w * z[1], y + (i % 2 ? 4 : 10), k * (i === 1 ? 0.7 : 0.92), { f: z[0], robe: i % 2, long: i % 2, cheveux: ['#6b4226', '#d8a24a', '#3a2a20'][i % 3] }); }).join(''); };
  X.unRoi = function (S) {
    var k = K(S, 2), y = S.h * 0.9, H = Math.min(S.h * 0.72, 440), h = Math.min(S.w * 0.25, H * 0.42), x = S.w / 2, m = borne(S.w / 27, 14, 20), q = Math.min(S.w * 0.0042, S.h * 0.006, 2.6), s = O.fond(S, '#f7e3b4') + '<circle cx="' + x + '" cy="' + n(y - 60 * k) + '" r="' + n(S.h * 0.48) + '" fill="url(#gHalo)"/>' + sol(S, '#c9b27c');
    s += X.mat('nl', S.w * 0.08, y, H, h) + a(S.w * 0.84, y - H * 0.62, D.ecuLux(), q) + p('M' + n(x - 26 * k) + ' ' + n(y - 26 * k) + 'L' + n(S.w * 0.24) + ' ' + n(y - H + h + 14) + 'M' + n(x + 26 * k) + ' ' + n(y - 26 * k) + 'L' + n(S.w * 0.84 - 24 * q) + ' ' + n(y - H * 0.5), '', 3, ' stroke-dasharray="3 9"');
    return s + X.gens(x, y + 8, k * 1.3, { f: '#2c4390', echarpe: '#ff9238', couronne: 1, cheveux: '#b9b0a4' }) + O.etiquette(S.w * 0.2, S.h - m * 0.9, 'Pays-Bas', m) + O.etiquette(S.w * 0.8, S.h - m * 0.9, 'Luxembourg', m); };
  function mer(S) { return O.fond(S) + O.nuage(S.w * 0.2, S.h * 0.3, S.w / 600) + O.nuage(S.w * 0.86, S.h * 0.22, S.w / 700) + '<rect y="' + n(S.h * 0.72) + '" width="' + S.w + '" height="' + n(S.h * 0.3) + '" fill="url(#gMer)"/>' + X.vagues(0, S.w, S.h * 0.8) + X.vagues(40, S.w - 30, S.h * 0.93); }
  X.deuxNavires = function (S) { var k = Math.min(S.w / 320, S.h / 215), d = S.w * 0.24; return mer(S) + X.navire(S.w / 2 - d, S.h * 0.8, k, X.orange(24)) + X.navire(S.w / 2 + d, S.h * 0.88, k, D.drapeau('nl', 24)); };
  X.prince = function (S) { var k = Math.min(S.w / 330, S.h / 200), kp = K(S, 1.9) * 1.15; k = Math.min(k, S.w / 270); return mer(S) + X.navire(S.w * 0.66, S.h * 0.84, k, X.orange(30)) + p('M-6 ' + n(S.h * 0.86) + 'Q' + n(S.w * 0.2) + ' ' + n(S.h * 0.8) + ' ' + n(S.w * 0.36) + ' ' + n(S.h + 6) + 'H-6z', '#c9b27c') + X.gens(S.w * 0.15, S.h * 0.97, kp, { f: '#ff9238', barbe: 1, cheveux: '#7a4522', echarpe: '#fff' }); };
  X.lion = function (S) { var k = Math.min(S.w / 170, S.h / 105), x = S.w / 2, y = S.h * 0.62, i, s = O.fond(S, '#cdbb94'); for (i = 0; i < 40; i++) s += r((i % 8) * S.w / 8 + (Math.floor(i / 8) % 2 ? S.w / 16 : 0) - S.w / 16, Math.floor(i / 8) * S.h / 5, S.w / 8, S.h / 5, 6, 'none', 2, ' stroke-opacity=".16"'); s += '<circle cx="' + x + '" cy="' + n(y) + '" r="' + n(S.h * 0.6) + '" fill="url(#gHalo)"/>' + a(x - 34 * k, y, p('M0-46L4-38V18H-4V-38z', '#e6edf5', 1.200) + r(-9, 18, 18, 4, 2, '#ffc933', 1.200) + r(-2.500, 22, 5, 11, 2, '#8a5a2b', 1.200), k * 0.92) + a(x, y, D.ecuLux(), k * 1.15); [S.w * 0.07, S.w * 0.93].forEach(function (z) { s += a(z, S.h * 0.5, r(-3, 0, 6, 34, 2, '#6b4f34', 2) + p('M0-22Q12-8 7 2H-7Q-12-8 0-22z', '#ff9238', 2) + p('M0-11Q5-4 3 2H-3Q-5-4 0-11z', '#ffe680', 0), borne(k / 2, 0.8, 1.5)); }); return s; };
  R.Scenes = X; if (node && typeof module !== 'undefined') module.exports = X;
})(typeof window !== 'undefined' ? window : globalThis);
