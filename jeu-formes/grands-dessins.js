// Les figures des grands défis, en SVG. « montre » : ce qui n'apparaît qu'avec l'explication (axes, découpage, faces opposées…).
(function () {
  'use strict';
  var NS = 'http://www.w3.org/2000/svg', X = window.Grands, B = null;
  function e(n, a, p) { var x = document.createElementNS(NS, n), k; for (k in a) x.setAttribute(k, typeof a[k] === 'number' ? Math.round(a[k] * 100) / 100 : a[k]); if (p) p.appendChild(x); return x; }
  function vu(x, y) { B[0] = Math.min(B[0], x); B[1] = Math.min(B[1], y); B[2] = Math.max(B[2], x); B[3] = Math.max(B[3], y); }
  function poly(pts, c, p) { pts.forEach(function (q) { vu(q[0], q[1]); }); return e('polygon', { points: pts.map(function (q) { return q[0].toFixed(1) + ',' + q[1].toFixed(1); }).join(' '), 'class': c }, p); }
  function trait(x1, y1, x2, y2, c, p) { vu(x1, y1); vu(x2, y2); return e('line', { x1: x1, y1: y1, x2: x2, y2: y2, 'class': c }, p); }
  function mot(x, y, t, p, c, taille) {
    var s = taille || 42, l = t.length * s * .3 + 6; vu(x - l, y - s * .6); vu(x + l, y + s * .6);
    var q = e('text', { x: x, y: y, 'class': 'gnb ' + (c || ''), 'text-anchor': 'middle', 'dominant-baseline': 'central', style: 'font-size:' + s + 'px' }, p); q.textContent = t; return q;
  }
  function rond(x, y, r, c, p) { vu(x - r, y - r); vu(x + r, y + r); return e('circle', { cx: x, cy: y, r: r, 'class': c }, p); }
  function borne(pts) { var x = pts.map(function (p) { return p[0]; }), y = pts.map(function (p) { return p[1]; }); return [Math.min.apply(0, x), Math.min.apply(0, y), Math.max.apply(0, x), Math.max.apply(0, y)]; }
  function mise(pts, s, dx, dy) { return pts.map(function (p) { return [p[0] * s + (dx || 0), p[1] * s + (dy || 0)]; }); }

  var T = {};
  T.poly = function (f, g, m) {
    var b = borne(f.pts), s = 420 / Math.max(b[2] - b[0], b[3] - b[1]);
    poly(mise(f.pts, s), 'gbois', g);
    X.axes(f.pts).forEach(function (a) { var L = 290; trait(a[0] * s - a[2] * L, a[1] * s - a[3] * L, a[0] * s + a[2] * L, a[1] * s + a[3] * L, 'gaxe', m); });
    vu((b[0] + b[2]) / 2 * s - 290, (b[1] + b[3]) / 2 * s - 290); vu((b[0] + b[2]) / 2 * s + 290, (b[1] + b[3]) / 2 * s + 290);
  };
  function pol(a, r) { a = a * Math.PI / 180; return [r * Math.cos(a), -r * Math.sin(a)]; }
  function secteur(a, b, r, c, p) { var u = pol(a, r), v = pol(b, r); return e('path', { d: 'M0 0L' + u[0].toFixed(1) + ' ' + u[1].toFixed(1) + 'A' + r + ' ' + r + ' 0 0 0 ' + v[0].toFixed(1) + ' ' + v[1].toFixed(1) + 'Z', 'class': c }, p); }
  T.rapporteur = function (f, g, m) {
    var i, u, v, a0 = f.gauche ? 180 : 0, a1 = f.gauche ? 180 - f.a : f.a;
    vu(-330, -330); vu(330, 30);
    e('path', { d: 'M-300 0A300 300 0 0 1 300 0V22H-300Z', 'class': 'grapp' }, g);
    secteur(Math.min(a0, a1), Math.max(a0, a1), 120, 'gsect', g);
    for (i = 0; i <= 180; i += 5) { u = pol(i, 300); v = pol(i, i % 10 ? 288 : 276); e('line', { x1: u[0], y1: u[1], x2: v[0], y2: v[1], 'class': 'ggrad' }, g); }
    for (i = 0; i <= 180; i += 20) {
      u = pol(Math.max(4, Math.min(176, i)), 246); mot(u[0], u[1], String(180 - i), g, 'gris', 28);      // la graduation du dehors part de la gauche
      u = pol(Math.max(6, Math.min(174, i)), 186); mot(u[0], u[1], String(i), g, 'brun', 26);             // celle du dedans part de la droite
    }
    u = pol(90, 216); mot(u[0], u[1], '90', g, 'gros', 32);
    [a0, a1].forEach(function (a) { var w = pol(a, 318); trait(0, 0, w[0], w[1], 'grayon', g); }); rond(0, 0, 10, 'gpt', g);
    u = pol((a0 + a1) / 2, 78); mot(u[0], u[1], f.a + '°', m, 'fort', 38);
  };
  T.partage = function (f, g, m) {
    var R = 300, u, d = f.x; [0, d, f.total].forEach(function (a) { var w = pol(a, R); trait(0, 0, w[0], w[1], 'grayon', g); });
    secteur(0, d, 150, 'gsect', g); secteur(d, f.total, 118, 'gsect2', g);
    if (f.total === 90) { vu(-40, 30); poly([[0, 0], [34, 0], [34, -34], [0, -34]], 'gcarre', g); } else vu(0, 30);
    u = pol(d / 2, d < 35 ? 235 : 195); mot(u[0], u[1] - (d < 25 ? 8 : 0), d + '°', g, 'fort', 40);
    u = pol((d + f.total) / 2, f.total - d < 35 ? 235 : 180); mot(u[0], u[1] - (f.total - d < 25 ? 8 : 0), '?', g, 'fort q', 48);
    rond(0, 0, 10, 'gpt', g);
  };
  T.quads = function (f, g, m) {
    f.l.forEach(function (k, i) {
      var q = X.QUAD[k][1], b = borne(q), s = 40, cx = i % 2 * 330, cy = Math.floor(i / 2) * 230, p = mise(q, s, cx - (b[0] + b[2]) / 2 * s, cy - (b[1] + b[3]) / 2 * s), d;
      poly(p, 'gbois' + (k === f.bon ? ' bon' : ''), g); mot(cx, cy + 98, X.QUAD[k][0].replace(/^Une? /, '').replace(/^./, function (c) { return c.toUpperCase(); }), g, 'gris', 30);
      if (f.diag) for (d = 0; d < 2; d++) trait(p[d][0], p[d][1], p[d + 2][0], p[d + 2][1], 'gaxe', m);
    });
  };
  T.cercle = function (f, g, m) {
    var R = 210;
    if (f.s === 'deux') {
      var s = 420 / (f.v + f.w), a = f.v * s, b = f.w * s, c = a + b;
      rond(0, 0, a, 'gbois', g); rond(c, 0, b, 'gbois', g); trait(0, 0, a, 0, 'grayon', g); trait(a, 0, c, 0, 'grayon bleu', g); rond(0, 0, 9, 'gpt', g); rond(c, 0, 9, 'gpt', g);
      mot(a / 2, -36, f.v + ' cm', g, '', 38); mot(a + b / 2, -36, f.w + ' cm', g, '', 38); mot(a, 44, f.v + ' + ' + f.w, m, 'fort', 42); return;
    }
    if (f.s === 'carre') { poly([[-R, -R], [R, -R], [R, R], [-R, R]], 'gblanc', g); mot(0, R + 38, f.v + ' cm', g); }
    rond(0, 0, R, 'gbois', g); rond(0, 0, 10, 'gpt', g);
    if (f.s === 'carre') { trait(-R, 0, 0, 0, 'grayon', m); trait(0, 0, R, 0, 'grayon bleu', m); return; }
    if (f.s === 'rayon') { trait(0, 0, R, 0, 'grayon', g); trait(-R, 0, 0, 0, 'grayon bleu', m); mot(R / 2, -34, f.v + ' cm', g); return; }
    trait(-R, 0, R, 0, 'grayon', g); rond(0, 0, 10, 'gpt', g); mot(0, -38, f.v + ' cm', g);
    if (f.s === 'diametre') trait(0, 0, R, 0, 'grayon bleu', m); else e('circle', { cx: 0, cy: 0, r: R, 'class': 'gtour' }, m);
  };
  T.cotes = function (f, g, m) {
    var b = borne(f.pts); if (f.boite) b = [0, 0, f.boite[0], f.boite[1]];
    var W = b[2], H = b[3], s = Math.min(520 / W, 330 / H), i;
    if (f.boite) poly(mise([[0, 0], [W, 0], [W, H], [0, H]], s), 'gboite' + (f.plein ? ' net' : ''), f.plein ? g : m);
    poly(mise(f.pts, s), 'gbois', g);
    if (f.trou) { var t = f.trou; poly(mise([[t[0], t[1]], [t[0] + t[2], t[1]], [t[0] + t[2], t[1] + t[3]], [t[0], t[1] + t[3]]], s), 'gtrou', g); mot((t[0] + t[2] / 2) * s, t[1] * s + 24, t[2] + ' cm', g, 'clair', 32); mot((t[0] + t[2]) * s - 36, (t[1] + t[3] / 2) * s + 14, t[3] + ' cm', g, 'clair', 32); }
    if (f.grille) { for (i = 1; i < W; i++) trait(i * s, 0, i * s, H * s, 'gfin', m); for (i = 1; i < H; i++) trait(0, i * s, W * s, i * s, 'gfin', m); }
    if (f.coupe) trait(f.coupe[0] * s, f.coupe[1] * s, f.coupe[2] * s, f.coupe[3] * s, 'gaxe', m);
    if (f.haut) { trait(f.haut[0] * s, f.haut[1] * s, f.haut[2] * s, f.haut[3] * s, 'ghaut', g); var c = 18; poly([[f.haut[0] * s, H2(f) * s], [f.haut[0] * s + c, H2(f) * s], [f.haut[0] * s + c, H2(f) * s - c], [f.haut[0] * s, H2(f) * s - c]], 'gcarre', g); }
    if (f.milieu) mot(W * s / 2, H * s / 2, f.milieu, g);
    f.lab.forEach(function (l) {
      var d = l[2].length * 12 + 18, x = l[0] * s, y = l[1] * s;
      if (l[3] === 1) x += d; else if (l[3] === -1) x -= d; else if (l[3] === 2) { x += d; y += 6; } else y = l[1] < 0 ? -32 : H * s + 34;
      mot(x, y, l[2], g, l[2] === '?' ? 'fort q' : '');
    });
  };
  function H2(f) { return f.haut[3]; }
  function quadrille(d, s, dx, dy, g, m, quoi) {
    var plein = function (x, y) { return (d[y] || '').charAt(x) === '#'; };
    d.forEach(function (l, y) { l.split('').forEach(function (c, x) {
      if (c !== '#') return;
      var X0 = dx + x * s, Y0 = dy + y * s; poly([[X0, Y0], [X0 + s, Y0], [X0 + s, Y0 + s], [X0, Y0 + s]], 'carreau', g);
      if (quoi !== 'tour') return;
      if (!plein(x, y - 1)) trait(X0, Y0, X0 + s, Y0, 'gbord', m); if (!plein(x, y + 1)) trait(X0, Y0 + s, X0 + s, Y0 + s, 'gbord', m);
      if (!plein(x - 1, y)) trait(X0, Y0, X0, Y0 + s, 'gbord', m); if (!plein(x + 1, y)) trait(X0 + s, Y0, X0 + s, Y0 + s, 'gbord', m);
    }); });
  }
  function larg(d) { return Math.max.apply(0, d.map(function (l) { return l.length; })); }
  T.deux = function (f, g, m, large) {
    var s = 60, wa = larg(f.A) * s, wb = larg(f.B) * s, ha = f.A.length * s, hb = f.B.length * s, a = X.mesures(f.A)[f.quoi], b = X.mesures(f.B)[f.quoi];
    var bx = large ? wa + 110 : 0, by = large ? 0 : ha + 130, my = Math.max(ha, hb);
    if (!large) { var w = Math.max(wa, wb); quadrille(f.A, s, (w - wa) / 2, 0, g, m, f.quoi); quadrille(f.B, s, (w - wb) / 2, by, g, m, f.quoi); mot((w - wa) / 2 - 40, ha / 2, 'A', g, 'fort', 50); mot((w - wb) / 2 - 40, by + hb / 2, 'B', g, 'fort', 50); mot(w / 2, ha + 36, String(a), m, 'fort', 44); mot(w / 2, by + hb + 36, String(b), m, 'fort', 44); }
    else { quadrille(f.A, s, 0, my - ha, g, m, f.quoi); quadrille(f.B, s, bx, my - hb, g, m, f.quoi); mot(wa / 2, my + 40, 'A', g, 'fort', 50); mot(bx + wb / 2, my + 40, 'B', g, 'fort', 50); mot(wa / 2, my - ha - 38, String(a), m, 'fort', 44); mot(bx + wb / 2, my - hb - 38, String(b), m, 'fort', 44); }
  };
  T.zoom = function (f, g, m, large) {
    var s = 300 / Math.max(f.a, f.b) / f.k * (f.k === 3 ? 1.25 : 1.1), a = f.a * s, b = f.b * s, x0 = large ? a + 150 : 0, y0 = large ? 0 : b + 110, i, yp = large ? b * f.k - b : 0;
    poly(mise([[0, 0], [a, 0], [a, b], [0, b]], 1, 0, yp), 'gbois', g); mot(a / 2, yp - 28, f.a + ' cm', g, '', 36); mot(a + 48, yp + b / 2, f.b + ' cm', g, '', 36);
    poly(mise([[0, 0], [a * f.k, 0], [a * f.k, b * f.k], [0, b * f.k]], 1, x0, y0), 'gbois deux', g); mot(x0 + a * f.k / 2, y0 + b * f.k / 2, '× ' + f.k, g, 'fort', 60);
    for (i = 1; i < f.k; i++) { trait(x0 + i * a, y0, x0 + i * a, y0 + b * f.k, 'gaxe', m); trait(x0, y0 + i * b, x0 + a * f.k, y0 + i * b, 'gaxe', m); }
  };
  T.plan = function (f, g) {
    var s = 56, L = f.f * s; poly([[-40, -90], [L + 40, -90], [L + 40, 150], [-40, 150]], 'gblanc', g); poly([[0, 0], [L, 0], [L, 26], [0, 26]], 'gbois', g); mot(L / 2, -40, f.f + ' cm', g);
    trait(0, 100, s, 100, 'grayon bleu', g); trait(0, 88, 0, 112, 'grayon bleu', g); trait(s, 88, s, 112, 'grayon bleu', g); mot(s + 118, 100, '1 cm : ' + f.e + ' m', g, '', 34);
  };
  /* la perspective : la profondeur part en haut à droite ; une face est visible si elle regarde vers nous */
  var K = .42;
  function pr(p, s) { return [(p[0] + K * p[2]) * s, -(p[1] + K * p[2]) * s]; }
  function visible(S, F) { var a = S[F[0]], b = S[F[1]], c = S[F[2]], u = [b[0] - a[0], b[1] - a[1], b[2] - a[2]], v = [c[0] - a[0], c[1] - a[1], c[2] - a[2]], n = [u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]], m = [0, 0, 0], t = [0, 0, 0];
    S.forEach(function (p) { m = m.map(function (x, i) { return x + p[i] / S.length; }); }); F.forEach(function (i) { t = t.map(function (x, k) { return x + S[i][k] / F.length; }); });
    if (n[0] * (t[0] - m[0]) + n[1] * (t[1] - m[1]) + n[2] * (t[2] - m[2]) < 0) n = n.map(function (x) { return -x; });
    return K * n[0] + K * n[1] - n[2] > 1e-6; }
  function solide(S, F, s, dx, dy, g, m, quoi) {
    var P = S.map(function (p) { var q = pr(p, s); return [q[0] + dx, q[1] + dy]; }), ar = {};
    F.forEach(function (f, i) { var v = visible(S, f); if (v) poly(f.map(function (k) { return P[k]; }), 'gface f' + i % 3, g); f.forEach(function (a, j) { var b = f[(j + 1) % f.length], k = Math.min(a, b) + '-' + Math.max(a, b); ar[k] = ar[k] || v; }); });
    Object.keys(ar).forEach(function (k) { var a = k.split('-'), p = P[a[0]], q = P[a[1]]; trait(p[0], p[1], q[0], q[1], ar[k] ? 'garete' : 'gcache', g); if (quoi === 'aretes') trait(p[0], p[1], q[0], q[1], 'gbord fin', m); });
    if (quoi === 'aretes') Object.keys(ar).forEach(function (k, i) { var a = k.split('-'), p = P[a[0]], q = P[a[1]]; mot((p[0] + q[0]) / 2, (p[1] + q[1]) / 2, String(i + 1), m, 'fort', 30); });
    if (quoi === 'sommets') P.forEach(function (p, i) { rond(p[0], p[1], 20, 'gpastille', m); mot(p[0], p[1] + 1, String(i + 1), m, 'blanc', 28); });
    if (quoi === 'faces') F.forEach(function (f, i) { var x = 0, y = 0; f.forEach(function (k) { x += P[k][0] / f.length; y += P[k][1] / f.length; }); rond(x, y, 20, 'gpastille' + (visible(S, f) ? '' : ' cachee'), m); mot(x, y + 1, String(i + 1), m, 'blanc', 28); });
    return P;
  }
  T.solide = function (f, g, m) { solide(f.S, f.F, 78, 0, 0, g, m, f.quoi); };
  T.solides = function (f, g) {
    f.l.forEach(function (k, i) { var o = X.SOLIDES[k].s, b = borne(o.S.map(function (p) { return pr(p, 32); })), cx = i % 2 * 300, cy = Math.floor(i / 2) * 230; solide(o.S, o.F, 32, cx - (b[0] + b[2]) / 2, cy - (b[1] + b[3]) / 2, g, null, ''); mot(cx, cy + 100, X.SOLIDES[k].nom.replace(/^Une? /, '').replace(/^./, function (c) { return c.toUpperCase(); }), g, 'gris', 30); });
  };
  function patron(c, s, dx, dy, g, m, dedans) {
    var F = X.plier(c); c.forEach(function (p, i) {
      var x = dx + p[0] * s, y = dy + p[1] * s, q = [[x, y], [x + s, y], [x + s, y + s], [x, y + s]];
      poly(q, 'gcase', g); if (dedans) dedans(i, x + s / 2, y + s / 2, q); else if (F.indexOf(F[i]) !== F.lastIndexOf(F[i])) poly(q, 'gdouble', m);
    });
  }
  T.patrons = function (f, g, m, large) {
    var s = 50, x = 0, y = 0; m.classList.add('detail'); f.l.forEach(function (c, i) { var m1 = e('g', { 'class': 'un-patron' }, m), b = borne(c), w = (b[2] + 1) * s, h = (b[3] + 1) * s; if (large) { patron(c, s, x, 50, g, m1); mot(x + w / 2, 14, 'ABC'.charAt(i), g, 'fort', 46); x += w + 46; } else { patron(c, s, 60, y, g, m1); mot(20, y + h / 2, 'ABC'.charAt(i), g, 'fort', 46); y += h + 40; } });
  };
  T.patron = function (f, g, m) {
    patron(f.c, 100, 0, 0, g, m, function (i, x, y, q) { if (i === f.v) e('polygon', { points: q.join(' '), 'class': 'gcase vise' }, g); if (i === f.o) e('polygon', { points: q.join(' '), 'class': 'gcase oppose' }, m); mot(x, y, f.m[i], g, 'fort', 56); if (i === f.o) mot(x, y, f.m[i], m, 'fort', 56); });
  };
  T.cubes = function (f, g) {
    var s = 70, x, y, z; for (z = f.l - 1; z >= 0; z--) for (y = 0; y < f.h; y++) for (x = 0; x < f.L; x++) {
      if (y === f.h - 1 && z === 0 && x >= f.L - f.moins) continue;
      var P = [[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0], [1, 0, 1], [1, 1, 1], [0, 1, 1]].map(function (p) { return pr([p[0] + x, p[1] + y, p[2] + z], s); });
      poly([P[0], P[1], P[2], P[3]], 'gface f0 trace', g); poly([P[1], P[4], P[5], P[2]], 'gface f1 trace', g); poly([P[3], P[2], P[5], P[6]], 'gface f2 trace', g);
    }
  };
  T.boite = function (f, g, m) {
    var s = 430 / (f.L + K * f.l), L = f.L, h = f.h, l = f.l, S = [[0, 0, 0], [L, 0, 0], [L, h, 0], [0, h, 0], [0, 0, l], [L, 0, l], [L, h, l], [0, h, l]], F = [[0, 1, 2, 3], [5, 4, 7, 6], [1, 5, 6, 2], [4, 0, 3, 7], [3, 2, 6, 7], [4, 5, 1, 0]];
    var g2 = e('g', { 'class': f.eau ? 'eau' : '' }, g); solide(S, F, s, 0, 0, g2, m, '');
    var a = pr([L / 2, 0, 0], s), b = pr([L, 0, l / 2], s), c = pr([0, h / 2, 0], s); mot(a[0], a[1] + 36, L + f.u, g); mot(b[0] + 62, b[1] + 22, l + f.u, g); mot(c[0] - 60, c[1], h + f.u, g);
  };
  window.DessinsGrands = {
    // dessine la figure ; « large » : la place est plus large que haute
    dessiner: function (svg, f, large, montree) {
      while (svg.firstChild) svg.removeChild(svg.firstChild); B = [1e9, 1e9, -1e9, -1e9];
      var g = e('g', {}, svg), m = e('g', { 'class': 'montre' + (montree ? ' vu' : '') }, null); T[f.t](f, g, m, large);
      svg.appendChild(m);
      svg.setAttribute('viewBox', [B[0] - 16, B[1] - 16, B[2] - B[0] + 32, B[3] - B[1] + 32].map(Math.round).join(' '));
    },
    // les cases qui se recouvrent, pour ce seul patron : l'erreur s'explique sans donner la réponse
    montrerPatron: function (svg, i) { var m = svg.querySelectorAll('.un-patron')[i]; if (m) m.classList.add('vu'); },
    montrer: function (svg) { var m = svg.querySelector('.montre'); if (m) m.classList.add('vu'); }
  };
})();
