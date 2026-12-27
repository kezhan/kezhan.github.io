/* Le musée du monde : les outils de dessin et les personnages partagés. Tout est à nous, en SVG ; les œuvres encore protégées sont évoquées, jamais recopiées. */
(function (racine) {
  'use strict';
  var D = { ENCRE: '#2b2340' };
  function n(v) { return Math.round(v * 10) / 10; }
  D.n = n;
  function att(f, s, w, plus) { return ' fill="' + (f || 'none') + '"' + (s ? ' stroke="' + s + '" stroke-width="' + (w || 2) + '" stroke-linecap="round" stroke-linejoin="round"' : '') + (plus ? ' ' + plus : ''); }
  D.p = function (d, f, s, w, plus) { return '<path d="' + d + '"' + att(f, s, w, plus) + '/>'; };
  D.c = function (x, y, r, f, s, w, plus) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '"' + att(f, s, w, plus) + '/>'; };
  D.e = function (x, y, a, b, f, s, w, plus) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '"' + att(f, s, w, plus) + '/>'; };
  D.r = function (x, y, l, h, a, f, s, w, plus) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="' + a + '"' + att(f, s, w, plus) + '/>'; };
  D.g = function (t, x, plus) { return '<g transform="' + t + '"' + (plus ? ' ' + plus : '') + '>' + x + '</g>'; };
  D.en = function (x, y, s, t, rot) { return D.g('translate(' + n(x) + ' ' + n(y) + ')' + (rot ? ' rotate(' + n(rot) + ')' : '') + (s === undefined || s === 1 ? '' : ' scale(' + (Array.isArray(s) ? s.join(' ') : s) + ')'), t); };
  D.op = function (o, x) { return '<g opacity="' + n(o * 100) / 100 + '">' + x + '</g>'; };
  // un dégradé, défini là où il sert : même nom, même dégradé
  D.dg = function (id, tons, x2, y2) { return '<linearGradient id="m' + id + '" x1="0" y1="0" x2="' + (x2 || 0) + '" y2="' + (y2 === undefined ? 1 : y2) + '">' + tons.map(function (t, i) { return '<stop offset="' + n(i / (tons.length - 1) * 100) + '%" stop-color="' + t + '"/>'; }).join('') + '</linearGradient>'; };
  D.dr = function (id, tons, cx, cy, r) { return '<radialGradient id="m' + id + '" cx="' + (cx || 0.5) + '" cy="' + (cy || 0.5) + '" r="' + (r || 0.5) + '">' + tons.map(function (t, i) { return '<stop offset="' + n(i / (tons.length - 1) * 100) + '%" stop-color="' + t + '"/>'; }).join('') + '</radialGradient>'; };
  D.u = function (id) { return 'url(#m' + id + ')'; };
  D.fond = function (id, tons) { return D.dg(id, tons) + D.r(0, 0, 360, 300, 0, D.u(id)); };
  D.suite = function (k, f) { var t = '', i; for (i = 0; i < k; i++) t += f(i); return t; };
  D.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  D.melange = function (l, r) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(r() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
  function rgb(h) { return [1, 3, 5].map(function (i) { return parseInt(h.substr(i, 2), 16); }); }
  D.mele = function (a, b, t) { a = rgb(a); b = rgb(b); return '#' + a.map(function (v, i) { return ('0' + Math.round(v + (b[i] - v) * t).toString(16)).slice(-2); }).join(''); };
  // une courbe souple qui passe par des points (Catmull-Rom), puis ses pas réguliers : le doigt les suit
  D.souple = function (P, pas) {
    var l = [], i, k, t, a, b, c, d, q, out, reste = 0; pas = pas || 6;
    for (i = 0; i < P.length - 1; i++) { a = P[i - 1] || P[i]; b = P[i]; c = P[i + 1]; d = P[i + 2] || c; for (k = 0; k < 24; k++) { t = k / 24; q = [0, 1].map(function (j) { return 0.5 * (2 * b[j] + (c[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * c[j] - d[j]) * t * t + (3 * b[j] - a[j] - 3 * c[j] + d[j]) * t * t * t); }); l.push(q); } } l.push(P[P.length - 1]);
    out = [l[0]]; for (i = 1; i < l.length; i++) { reste += Math.hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1]); if (reste >= pas) { out.push(l[i]); reste = 0; } } out.push(l[l.length - 1]); return out;
  };
  D.ligne = function (l) { return l.length ? 'M' + l.map(function (q) { return n(q[0]) + ' ' + n(q[1]); }).join('L') : ''; };

  /* ---------- les gens : grosse tête, formes rondes. Les pieds sont en (0,0), 100 de haut. ---------- */
  function bras(x, y, a, ton, peau, l) { l = l || 25; var X = x + Math.cos(a * Math.PI / 180) * l, Y = y + Math.sin(a * Math.PI / 180) * l; return D.p('M' + n(x) + ' ' + n(y) + 'L' + n(X) + ' ' + n(Y), '', ton, 9) + D.c(X, Y, 5, peau); }
  D.tete = function (o) {      // centrée en (0,0), rayon 21
    var h = o.cheveux || '#2a1c18', P = o.peau || '#d99a6c', t = '', k = o.coiffe || 'court', a = D.mele(P, '#7a2b1e', 0.22);
    if (k === 'long') t += D.p('M-23 -2C-26 -30 26 -30 23 -2L25 30C12 34 -12 34 -25 30Z', h); if (k === 'chignon') t += D.c(0, -27, 9, h); if (k === 'couettes') t += D.c(-23, 4, 8, h) + D.c(23, 4, 8, h);
    if (o.cote) { t += D.c(0, 0, 21, P) + D.p('M19 -4C25 0 25 5 19 6Z', P); } else t += D.c(-20, 2, 4.5, P) + D.c(20, 2, 4.5, P) + D.c(0, 0, 21, P);
    var x = o.cote ? 6 : 0, yeux = o.yeux || 'ouverts'; t += D.e(-9 + x, 8, 4.5, 3, a, '', 0, 'opacity=".35"') + D.e(10 + x, 8, 4.5, 3, a, '', 0, 'opacity=".35"');
    if (yeux === 'ouverts') t += D.e(-7 + x, 1, 2.6, 3.5, '#241a1c') + D.e(8 + x, 1, 2.6, 3.5, '#241a1c') + D.c(-6 + x, -0.4, 1, '#fff') + D.c(9 + x, -0.4, 1, '#fff'); else if (yeux === 'fermes') t += D.p('M' + (-11 + x) + ' 1q4 4 8 0M' + (4 + x) + ' 1q4 4 8 0', '', '#241a1c', 2); else t += D.p('M' + (-11 + x) + ' 0l7 3M' + (12 + x) + ' 0l-7 3', '', '#241a1c', 2.4);
    t += o.bouche === 'triste' ? D.p('M' + (-5 + x) + ' 13q5 -5 10 0', '', '#7a2b1e', 2.2) : o.bouche === 'oh' ? D.e(x, 12, 3, 4, '#7a2b1e') : D.p('M' + (-5 + x) + ' 10q5 5 10 0', '', '#7a2b1e', 2.2);
    if (o.barbe) t += D.p('M-20 3C-19 34 19 34 20 3C14 12 8 8 0 8S-14 12 -20 3Z', o.barbe) + D.p('M' + (-5 + x) + ' 13q5 3 10 0', '', '#7a2b1e', 2);
    if (k === 'court' || k === 'long' || k === 'chignon' || k === 'couettes') t += D.p('M-21.500 0C-25 -31 25 -31 21.500 0C15 -7 12 -12 8 -14C0 -7 -14 -8 -21.500 0Z', h);
    if (k === 'boucles') t += [[-17, -10], [-10, -18], [0, -21], [10, -18], [17, -10], [-21, -1], [21, -1]].map(function (q) { return D.c(q[0], q[1], 8, h); }).join('');
    if (k === 'turban') t += D.p('M-23 -3C-28 -34 28 -34 23 -3C10 -11 -10 -11 -23 -3Z', o.ton2 || '#f2ead8') + D.p('M-20 -13C-6 -22 8 -22 20 -11M-14 -22C0 -28 10 -24 19 -18', '', D.mele(o.ton2 || '#f2ead8', '#5a4630', 0.3), 2) + D.c(0, -18, 3.5, '#d3453b');
    if (k === 'couronne') t += D.p('M-21 -2C-24 -24 24 -24 21 -2C10 -10 -10 -10 -21 -2Z', h) + D.p('M-17 -15L-20 -33L-9 -24L0 -36L9 -24L20 -33L17 -15Z', '#f5bf3a', '#a8720c', 1.5);
    if (k === 'bonnet') t += D.p('M-22 -4C-24 -30 24 -30 22 -4C10 -9 -10 -9 -22 -4Z', o.ton2 || '#b5482f') + D.r(-23, -8, 46, 6, 3, D.mele(o.ton2 || '#b5482f', '#000000', 0.2)); if (k === 'chapeau') t += D.r(-15, -40, 30, 28, 3, o.ton2 || '#2b2b38') + D.e(0, -13, 27, 5, o.ton2 || '#2b2b38') + D.r(-15, -20, 30, 5, 0, o.ruban || '#c8454a'); if (k === 'paille') t += D.p('M-34 -8L0 -32L34 -8Q0 -16 -34 -8Z', '#e8c675', '#a8803a', 1.5);
    return t;
  };
  D.gens = function (x, y, s, o) {
    var T = o.habit || '#c8543c', P = o.peau || '#d99a6c', F = D.mele(T, '#1a1030', 0.28), a = o.bras || [115, 65], t = '';
    t += o.assis ? D.p('M-22 0C-24 -22 -12 -44 0 -44S24 -22 22 0Z', T) + D.p('M-22 0C-16 -10 16 -10 22 0Z', F) : o.jambes ? D.p('M-7 -26V-4M7 -26V-4', '', F, 9) + D.e(-9, -2, 8, 4, '#3a2a24') + D.e(9, -2, 8, 4, '#3a2a24') + D.p('M-14 -24V-46Q0 -56 14 -46V-24Z', T) : D.p('M-13 -52Q0 -58 13 -52L21 0Q0 5 -21 0Z', T) + D.p('M-20 -6L-21 0Q0 5 21 0L20 -6Q0 0 -20 -6Z', o.ton2 || F);
    if (o.ceinture) t += D.p('M-16 -32Q0 -28 16 -32', '', o.ceinture, 5); var h = o.assis ? -38 : -47; t += bras(-12, h, a[0], F, P) + bras(12, h, a[1], F, P) + D.en(0, o.assis ? -60 : -72, 1, D.tete(o), o.penche || 0) + (o.plus || ''); return D.en(x, y, [n(s * (o.miroir ? -1 : 1) * 100) / 100, s], t);
  };
  /* ---------- les bêtes ---------- */
  D.corbeau = function (x, y, s, fromage, bec) { var k = '#25223a', q = bec ? 16 : 5; return D.en(x, y, s, D.p('M-46 18L-22 2C-20 -18 0 -26 14 -20C30 -14 26 16 4 20C-10 22 -18 16 -24 12Z', k) + D.p('M-20 4C-8 -4 6 0 6 12C-4 20 -18 14 -20 4Z', '#3d3963') + D.c(19, -21, 13, k) + D.p('M28 -28L50 -21L28 -20Z', '#e2a32b') + D.en(28, -19, 1, D.p('M0 -2L19 1L0 6Z', '#c98516'), q) + D.c(22, -25, 3.6, '#fff') + D.c(23, -25, 1.8, '#111') + D.p('M-2 20V30M8 19V30', '', '#c98516', 3) + (fromage ? D.en(47, -16, 1, D.fromage()) : '')); };
  D.fromage = function () { return D.p('M-10 8L12 8V-2L-10 -8Z', '#ffd84d', '#b98a12', 1.5) + D.c(-3, 2, 2.4, '#e5b22a') + D.c(5, 4, 1.8, '#e5b22a'); };
  D.renard = function (x, y, s, o) { o = o || {}; var f = '#e0762c'; return D.en(x, y, [o.miroir ? -s : s, s], D.p('M-30 -6C-66 -4 -66 -40 -46 -44C-50 -26 -34 -24 -22 -18Z', f) + D.p('M-46 -44C-60 -40 -60 -28 -54 -22C-50 -30 -44 -34 -46 -44Z', '#fff3e0') + D.p('M-26 0C-30 -30 -10 -44 8 -40L16 0Z', f) + D.p('M2 -36C-4 -20 2 -8 8 0H16V-34Z', '#fff3e0') + D.r(-26, -6, 18, 7, 3, '#4a2a1c') + D.r(4, -6, 16, 7, 3, '#4a2a1c') + D.en(12, -50, 1, D.p('M-18 -8L-16 -30L-3 -16ZM4 -16L16 -30L18 -8Z', f) + D.p('M-14 -14L-13 -23L-7 -16ZM8 -16L13 -23L14 -13Z', '#4a2a1c') + D.p('M-20 -8C-16 -20 16 -20 20 -8C22 2 10 10 4 16Q0 20 -4 16C-10 10 -22 2 -20 -8Z', f) + D.p('M-20 -6C-12 -4 -6 4 0 6C6 4 12 -4 20 -6C22 2 10 10 4 16Q0 20 -4 16C-10 10 -22 2 -20 -6Z', '#fff3e0') + D.c(0, 15, 3.2, '#2a1c18') + D.e(-8, -3, 2.4, 3.2, '#2a1c18') + D.e(8, -3, 2.4, 3.2, '#2a1c18'), o.leve ? -14 : 0) + (o.fromage ? D.en(12, -26, 1, D.fromage()) : '')); };
  D.lion = function (x, y, s, o) { o = o || {}; var f = '#e3a13f', k = '#9c5420'; return D.en(x, y, [o.miroir ? -s : s, s], D.p('M-34 -14C-56 -20 -52 -46 -60 -48', '', f, 5) + D.c(-60, -49, 6, k) + D.p('M-36 0C-42 -34 -14 -40 8 -36L18 0Z', f) + D.r(-34, -7, 20, 8, 4, '#cf8a2c') + D.r(2, -7, 20, 8, 4, '#cf8a2c') + D.en(14, -46, 1, D.suite(12, function (i) { var a = i * Math.PI / 6; return D.c(Math.cos(a) * 21, Math.sin(a) * 21, 9.5, k); }) + D.c(0, 0, 21, f) + D.c(-15, -16, 5, f) + D.c(15, -16, 5, f) + (o.fache ? D.p('M-13 -7l9 4M13 -7l-9 4', '', '#3a1f12', 2.5) : '') + D.e(-7, -2, 2.6, 3.4, '#241a1c') + D.e(7, -2, 2.6, 3.4, '#241a1c') + D.p('M-4 4H4L0 8Z', '#5a2a1c') + (o.fache ? D.p('M-8 10Q0 20 8 10Z', '#7a2b1e') + D.p('M-6 11l2 3l2 -3M2 11l2 3l2 -3', '#fff') : D.p('M0 8v3q-4 4 -8 1M0 11q4 4 8 1', '', '#5a2a1c', 1.8)))); };
  D.lapin = function (x, y, s, o) { o = o || {}; var f = o.ton || '#efe6da', k = D.mele(f, '#8a6a58', 0.35); return D.en(x, y, [o.miroir ? -s : s, s], D.c(-17, -8, 6, '#fff') + D.p('M-18 0C-22 -26 -4 -30 4 -26L12 0Z', f) + D.p('M-2 -48C-12 -74 -2 -80 2 -52ZM8 -50C8 -78 20 -76 14 -48Z', f, k, 1.2) + D.c(6, -38, 14, f) + D.c(10, -40, 2.4, '#241a1c') + D.c(1, -40, 2.4, '#241a1c') + D.p('M4 -35h4l-2 3Z', '#d9728a') + D.p('M4 -31q2 2 4 0', '', '#7a4a4a', 1.5) + D.e(-10, -2, 10, 4, f, k, 1) + D.e(10, -2, 6, 4, f, k, 1)); };
  D.cheval = function (x, y, s, ton, pattes, cav) {      // pattes : quatre angles [avant, avant, arrière, arrière], en degrés, 0 = droit vers le bas
    var f = ton || '#7a4a2a', k = D.mele(f, '#160c0a', 0.45), j = function (X, a, t) { var b = a * 0.0174533, c = (a + (a > 0 ? -34 : 38)) * 0.0174533, x1 = X - Math.sin(b) * 20, y1 = -2 + Math.cos(b) * 20, x2 = x1 - Math.sin(c) * 19, y2 = y1 + Math.cos(c) * 19; return D.p('M' + X + ' -4L' + n(x1) + ' ' + n(y1) + 'L' + n(x2) + ' ' + n(y2), '', t, 7) + D.c(x2, y2, 4.4, k); };
    return D.en(x, y, s, j(27, pattes[1], k) + j(-27, pattes[3], k) + D.p('M-36 -14C-58 -18 -60 4 -66 8C-52 10 -44 0 -34 -4Z', k) + D.p('M-38 -8C-40 -24 -16 -22 0 -20C14 -20 22 -24 30 -32L44 -54C50 -60 58 -56 60 -50L74 -36C76 -30 70 -26 65 -29L54 -35C46 -24 44 -8 34 2C20 8 -30 10 -38 -8Z', f) + D.p('M26 -30C32 -46 40 -58 50 -60C46 -48 42 -36 34 -24Z', k) + D.p('M48 -56L50 -66L56 -55Z', f) + D.c(58, -46, 2.3, '#111') + j(25, pattes[0], f) + j(-29, pattes[2], f) + (cav || ''));
  };
  D.bateau = function (x, y, s, voile, o) { o = o || {}; return D.en(x, y, s, D.p('M0 -4V-74', '', '#6b4326', 4) + D.p('M-30 -68Q0 -74 30 -68Q38 -44 30 -22Q0 -14 -30 -22Q-22 -46 -30 -68Z', voile || '#f4ead2', '#a88a5a', 1.5) + (o.signe || D.p('M-29 -56Q0 -62 32 -56M-27 -40Q0 -46 35 -40', '', '#c8543c', 4)) + D.p('M-52 -14C-44 -10 44 -10 56 -22C52 2 38 8 -2 8C-36 8 -48 2 -52 -14Z', '#8a5530', '#5a3218', 1.5) + D.c(42, -7, 3, '#fff') + D.c(43, -7, 1.4, '#111')); };
  D.vagues = function (y, h, a, b) { return D.suite(3, function (k) { var Y = y + k * h / 3, d = 'M-10 ' + n(Y), i; for (i = 0; i < 13; i++) d += 'q8 -' + (7 - k) + ' 15 0t15 0'; return D.p(d + 'V' + (y + h + 20) + 'H-10Z', D.mele(a, b, k / 2)); }); };
  D.arbre = function (x, y, s, ton) { var f = ton || '#4d9a4a'; return D.en(x, y, s, D.p('M-5 0C-3 -20 -4 -30 -8 -44H8C4 -30 3 -20 6 0Z', '#7a4f2c') + D.c(-16, -52, 18, D.mele(f, '#000000', 0.12)) + D.c(16, -54, 19, D.mele(f, '#000000', 0.06)) + D.c(0, -70, 21, f) + D.c(-6, -76, 9, D.mele(f, '#ffffff', 0.2))); };
  D.baobab = function (x, y, s) { return D.en(x, y, s, D.p('M-20 0C-14 -20 -24 -50 -14 -70L-44 -92M14 -70L42 -94M0 -70V-102M-14 -72L-26 -106M10 -72L24 -108', '#8a6848', '#8a6848', 9) + D.p('M-24 0C-14 -20 -24 -50 -14 -74H14C24 -50 14 -20 24 0Z', '#a07c58') + D.p('M-8 -8C-4 -30 -10 -50 -4 -66M8 -4C4 -30 10 -50 6 -64', '', '#8a6848', 2.5) + [[-48, -96], [-28, -110], [0, -106], [26, -112], [46, -98]].map(function (q) { return D.e(q[0], q[1], 17, 9, '#6f9a3f') + D.e(q[0] - 3, q[1] - 3, 10, 4, '#8fb958'); }).join('')); };
  D.etoiles = function (g, k, h, ton) { var a = D.alea(g); return D.suite(k, function () { return D.c(a() * 360, a() * h, 0.8 + a() * 1.5, ton || '#fff6cf'); }); };
  D.nuage = function (x, y, s, f) { return D.en(x, y, s, D.p('M-34 8C-46 8 -44 -10 -30 -8C-28 -24 -6 -26 0 -14C10 -24 30 -16 26 -4C42 -6 42 8 30 8Z', f || '#ffffff')); };

  /* ---------- Safran, le fennec gardien du musée ---------- */
  D.safran = function (h) {
    var b = h === 'bravo', q = h === 'cherche'; return '<svg viewBox="0 0 120 130" aria-hidden="true">' + D.p('M92 116C122 110 116 78 104 74C108 92 96 98 82 102Z', '#eebc78') + D.p('M104 74C114 78 116 90 112 98C106 92 102 84 104 74Z', '#7a4b2c') + D.p('M30 124C24 92 40 78 60 78S96 92 90 124Z', '#2f5fa8') + D.p('M52 80L60 96L68 80Z', '#fff') + D.p('M60 90l-5 6l5 16l5 -16Z', '#d3453b') + D.c(50, 106, 2.4, '#f5c542') + D.c(50, 116, 2.4, '#f5c542')
      + (b ? D.p('M34 96L16 74M86 96L104 74', '', '#2f5fa8', 11) + D.c(15, 72, 7, '#eebc78') + D.c(105, 72, 7, '#eebc78') : q ? D.p('M34 98L24 112M86 98L96 84', '', '#2f5fa8', 11) + D.c(97, 80, 7, '#eebc78') + D.c(99, 62, 11, 'rgba(190,230,255,.6)', '#7a4b2c', 4) + D.p('M98 74V84', '', '#7a4b2c', 5) : D.p('M34 98L25 114M86 98L95 114', '', '#2f5fa8', 11) + D.c(25, 116, 7, '#eebc78') + D.c(95, 116, 7, '#eebc78'))
      + D.p('M26 44C6 26 4 6 10 2C26 4 42 20 46 32ZM94 44C114 26 116 6 110 2C94 4 78 20 74 32Z', '#eebc78', '#b97d3c', 1.5) + D.p('M26 38C14 26 11 14 13 9C24 13 35 23 38 32ZM94 38C106 26 109 14 107 9C96 13 85 23 82 32Z', '#f6d5c3') + D.p('M24 50C26 26 94 26 96 50C96 70 74 74 66 82Q60 88 54 82C46 74 24 70 24 50Z', '#f3c687') + D.p('M24 52C36 54 50 62 60 64C70 62 84 54 96 52C94 70 74 74 66 82Q60 88 54 82C46 74 26 70 24 52Z', '#fff6e6') + D.e(60, 80, 5, 4, '#2b2340')
      + (b ? D.p('M38 54q6 -8 12 0M70 54q6 -8 12 0', '', '#2b2340', 3.5) : D.e(44, 54, 4.6, 6.4, '#2b2340') + D.e(76, 54, 4.6, 6.4, '#2b2340') + D.c(45.5, 51.5, 1.9, '#fff') + D.c(77.5, 51.5, 1.9, '#fff')) + D.p('M30 34C34 16 86 16 90 34C70 26 50 26 30 34Z', '#2f5fa8') + D.p('M28 36C44 26 76 26 92 36C76 31 44 31 28 36Z', '#1d3f78') + D.c(60, 24, 4, '#f5c542') + '</svg>';
  };
  /* ---------- les pictogrammes des arts ---------- */
  D.picto = function (a) {
    var t = { livre: '<path d="M4 6c4-2 7-1 8 1 1-2 4-3 8-1v12c-4-2-7-1-8 1-1-2-4-3-8-1z"/><path d="M12 7v12"/>', tableau: '<path d="M4 5h16v14H4z"/><path d="M5 17l5-6 4 4 2-2 3 4"/><circle cx="15.500" cy="9" r="1.300"/>', sculpture: '<path d="M8 20h8M9 17h6l1-3c3-2 3-9-4-10-6 0-6 7-4 9z"/>', monument: '<path d="M4 20h16M5 9l7-5 7 5zM7 10v8M12 10v8M17 10v8"/>', musique: '<path d="M9 17V6l10-2v11"/><circle cx="7" cy="17" r="2.300"/><circle cx="17" cy="15" r="2.300"/>', theatre: '<path d="M5 5c4 2 10 2 14 0 1 8-1 14-7 15C6 19 4 13 5 5z"/><path d="M8 10h2M14 10h2M9 14c2 2 4 2 6 0"/>', danse: '<circle cx="13" cy="4.500" r="1.800"/><path d="M4 7l8 2 7-4M12 9l-1 6-5 5M11 15l6 5"/>', film: '<path d="M4 9h16v10H4zM4 9l15-4M8 5.500l2 3M13 4.500l2 3"/>' }[a] || '<path d="M4 12h16M12 4v16"/>';
    return '<svg viewBox="0 0 24 24" aria-hidden="true" class="picto">' + t + '</svg>';
  };
  if (typeof module !== 'undefined') module.exports = D; else racine.Dessins = D;
})(this);
