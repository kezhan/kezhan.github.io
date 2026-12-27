/* La physique du labo de la pomme, sans écran : les simulations avancent par petits pas, comme dans la nature, et verifier.js les compare aux formules. Mètres, kilos et secondes, sauf l'orbite (en kilomètres).
 * Ce que l'enfant voit et ce qui est écrit partent d'ici. Les sources des nombres sont dans outils-jeux/sources.md. */
(function (R) {
  'use strict';
  var P = { source: Math.random }, g = P.G = 9.81, C = P.C = 299792458;
  P.alea = function (n) { return function () { n = (n * 1664525 + 1013904223) % 4294967296; return n / 4294967296; }; };      // un hasard que les essais savent rejouer
  P.GM = 398600.44; P.RT = 6371;                                                  // la Terre : km³/s², km
  P.MONDES = { terre: 9.81, lune: 1.62, mars: 3.71, station: 398600.44 / Math.pow(6371 + 400, 2) * 1000 };

  /* ---------- tomber, avec ou sans air ---------- */
  P.POMME = { m: 0.15, s: Math.PI * 0.035 * 0.035, cx: 0.47 }; P.PETITE = { m: 0.1, s: Math.PI * 0.0307 * 0.0307, cx: 0.47 }; P.GROSSE = { m: 0.3, s: Math.PI * 0.0443 * 0.0443, cx: 0.47 }; P.FEUILLE = { m: 0.001, s: 0.005, cx: 1.2 };      // la masse, la surface face à l'air, la forme
  P.LIEES = { m: 0.4, s: P.PETITE.s + P.GROSSE.s, cx: 0.47 };
  // y : la distance déjà tombée, à chaque pas ; l'air (1 : celui de tous les jours, 0 : rien) freine comme le carré de la vitesse
  P.chute = function (q, h, air) { var dt = 0.0005, k = 0.5 * 1.2 * air * q.cx * q.s / q.m, y = 0, v = 0, l = [0], w; while (y < h && l.length < 40000) { w = v + (g - k * v * v) * dt / 2; y += w * dt; v += (g - k * w * w) * dt; l.push(y); } return { dt: dt, y: l, h: h, v: v, T: (l.length - 1) * dt - (y - h) / v }; };
  P.tombe = function (c, t) { var i = t / c.dt, k = Math.floor(i); return k + 1 >= c.y.length ? c.h : Math.min(c.h, c.y[k] + (c.y[k + 1] - c.y[k]) * (i - k)); };

  /* ---------- la pente de Galilée : une bille pleine qui roule sans glisser ---------- */
  P.TAC = 0.5;
  P.rampe = function (deg) { var a = 5 / 7 * g * Math.sin(deg * Math.PI / 180), dt = 0.0005, v = 0, x = 0, l = [0], i; for (i = 1; i <= 4 * P.TAC / dt; i++) { v += a * dt / 2; x += v * dt; v += a * dt / 2; l.push(x); } return { dt: dt, y: l, h: x, T: 4 * P.TAC }; };

  /* ---------- le mât du bateau : 10 mètres ---------- */
  P.MAT = 10; P.mat = function (v) { var dt = 0.0005, x = 0, y = 0, w = 0, l = [[0, 0]]; while (y < P.MAT) { w += g * dt / 2; y += w * dt; w += g * dt / 2; x += v * dt; l.push([x, Math.min(P.MAT, y)]); } return { dt: dt, l: l, T: (l.length - 1) * dt }; };

  /* ---------- lancer autour de la Terre : une montagne imaginaire de 1 000 km ---------- */
  P.MONT = 1000;
  P.orbite = function (v) {
    var x = 0, y = P.RT + P.MONT, u = v, w = 0, dt = 10, l = [[x, y]], t = 0, angle = 0, av = 0, sort = '', r;
    function a(x, y) { var r = Math.hypot(x, y), k = -P.GM / (r * r * r); return [k * x, k * y]; }
    while (!sort) {
      var a1 = a(x, y), x2 = x + u * dt / 2, y2 = y + w * dt / 2, u2 = u + a1[0] * dt / 2, w2 = w + a1[1] * dt / 2, a2 = a(x2, y2), x3 = x + u2 * dt / 2, y3 = y + w2 * dt / 2, u3 = u + a2[0] * dt / 2, w3 = w + a2[1] * dt / 2, a3 = a(x3, y3), x4 = x + u3 * dt, y4 = y + w3 * dt, u4 = u + a3[0] * dt, w4 = w + a3[1] * dt, a4 = a(x4, y4);
      x += dt * (u + 2 * u2 + 2 * u3 + u4) / 6; y += dt * (w + 2 * w2 + 2 * w3 + w4) / 6; u += dt * (a1[0] + 2 * a2[0] + 2 * a3[0] + a4[0]) / 6; w += dt * (a1[1] + 2 * a2[1] + 2 * a3[1] + a4[1]) / 6; t += dt; l.push([x, y]); r = Math.hypot(x, y); av = angle; angle = (Math.atan2(x, y) + 2 * Math.PI) % (2 * Math.PI);
      if (r <= P.RT) sort = 'tombe'; else if (av > 6 && angle < 1) sort = 'tourne'; else if (r > 12 * P.RT && (u * u + w * w) / 2 > P.GM / r) sort = 'part'; else if (t > 4e6) sort = 'loin';
    }
    var sol = sort === 'tombe' ? Math.atan2(x, y) * P.RT : 0; return { l: l, dt: dt, T: t, sort: sort, sol: sol < 0 ? sol + 2 * Math.PI * P.RT : sol, haut: l.reduce(function (m, q) { return Math.max(m, Math.hypot(q[0], q[1])); }, 0), v: Math.hypot(u, w), r: r };
  };

  /* ---------- un ressort entre deux chariots, a et b en kilos ---------- */
  P.ressort = function (a, b) { var k = 40, L = 0.1, dt = 0.0002, xa = 0, xb = 0, va = 0, vb = 0, t = 0, f, l = [[0, 0]]; while (t < 1.2) { f = Math.max(0, k * (L - xa - xb)); va += f / a * dt; vb += f / b * dt; xa += va * dt; xb += vb * dt; t += dt; l.push([xa, xb]); } return { l: l, dt: dt, T: t, va: va, vb: vb }; };

  /* ---------- les marées : la Lune tire plus fort devant, moins fort derrière ---------- */
  P.LUNE = { gm: 4902.8, d: 384400 }; P.SOLEIL = { gm: 1.32712e11, d: 149597871 };
  P.bosse = function (q) { return q.gm / P.GM * Math.pow(P.RT / q.d, 3) * P.RT * 1000; };      // en mètres, pour un océan partout
  P.maree = function (lieu, lune, soleil) { function h(q, a) { var c = Math.cos(lieu - a); return P.bosse(q) * (3 * c * c - 1) / 2; } return h(P.LUNE, lune) + (soleil === null || soleil === undefined ? 0 : h(P.SOLEIL, soleil)); };

  /* ---------- la bille dans la cuvette : descendre de 1 mètre, remonter en face ---------- */
  P.PENTE = 40;
  P.piste = function (deg) { var A = P.PENTE * Math.PI / 180, B = deg * Math.PI / 180, L = 1 / Math.sin(A), pl = 0.3; return function (s) { if (s < L) return [s * Math.cos(A), 1 - s * Math.sin(A), -Math.sin(A)]; if (s < L + pl) return [L * Math.cos(A) + s - L, 0, 0]; s -= L + pl; return [L * Math.cos(A) + pl + s * Math.cos(B), s * Math.sin(B), Math.sin(B)]; }; };
  // l'énergie est comptée pour une bille de 1 joule au départ : hauteur, mouvement (avancer et tourner), chaleur
  P.cuvette = function (deg, frotte) {
    var f = P.piste(deg), G = 5 / 7 * g, mu = frotte ? 0.2 : 0, dt = 0.0005, s = 0, v = 0, l = [], t = 0, q = 0, p, a, w;
    while (t < (frotte ? 14 : 9)) { p = f(s); l.push([p[0], p[1], v * v / (2 * G), q]); if (v < 0 || p[0] > 6) break; a = -G * p[2] - mu * G; w = v + a * dt / 2; if (w <= 0) break; s += w * dt; q += mu * w * dt; v += a * dt; t += dt; }
    p = f(s); return { l: l, dt: dt, T: (l.length - 1) * dt, haut: p[1], loin: p[0], chaleur: q };
  };

  /* ---------- la boule de laiton dans l'argile : l'argile freine toujours pareil ---------- */
  P.ARGILE = 26; P.argile = function (h) { var dt = 0.0001, y = 0, v = 0, l = [], choc = 0; do { l.push([y, v]); var a = y < h ? g : g * (1 - P.ARGILE); if (y < h) choc = v; v += a * dt / 2; y += v * dt; v += a * dt / 2; } while (v > 0); return { l: l, dt: dt, T: l.length * dt, trou: y - h, choc: choc }; };

  /* ---------- le bassin : l'équation des vagues, case par case ---------- */
  P.Bassin = function () {
    var X = 114, Y = 78, n = X * Y, u = new Float32Array(n), p = new Float32Array(n), q = new Float32Array(n), m = new Float32Array(n), i, j, b = { X: X, Y: Y, pas: 3, c: 60, t: 0, sources: [] }, dt = b.dt = 0.025, K = Math.pow(b.c * dt / b.pas, 2);
    for (j = 0; j < Y; j++) for (i = 0; i < X; i++) { var d = Math.max(0, 9 - Math.min(i, j, X - 1 - i, Y - 1 - j)) / 9; m[j * X + i] = 1 - 0.22 * d * d; }      // des bords doux : les vagues ne reviennent pas
    b.plouf = function (x, y, a) { var k = 7, cx = x / 3, cy = y / 3; for (j = 1; j < Y - 1; j++) for (i = 1; i < X - 1; i++) { var r = (i - cx) * (i - cx) + (j - cy) * (j - cy); if (r < 60) { var e = -(a || 1.6) * (1 - r / k) * Math.exp(-r / k); u[j * X + i] += e; p[j * X + i] += e; } } };
    b.pas1 = function () {
      for (j = 1; j < Y - 1; j++) for (i = 1; i < X - 1; i++) { var k = j * X + i; q[k] = (2 * u[k] - p[k] + K * (u[k - 1] + u[k + 1] + u[k - X] + u[k + X] - 4 * u[k])) * m[k]; }
      b.t += dt; b.sources.forEach(function (s) { var k = Math.round(s.y / 3) * X + Math.round(s.x / 3); q[k] += 0.62 * Math.sin(2 * Math.PI * s.f * b.t) * Math.min(1, b.t * s.f / 2) * (s.a || 1); }); for (i = 0; i < n; i++) p[i] = u[i] * m[i]; var z = u; u = q; q = z; b.u = u;
    }; b.u = u;
    b.avance = function (s) { for (var k = Math.min(12, Math.round(s / dt)); k > 0; k--) b.pas1(); };
    b.hauteur = function (x, y) { return b.u[Math.max(0, Math.min(Y - 1, Math.round(y / 3))) * X + Math.max(0, Math.min(X - 1, Math.round(x / 3)))]; }; return b;
  };
  // là où deux vagues se retrouvent : 1 quand elles s'ajoutent, 0 quand l'une monte pendant que l'autre descend
  P.accord = function (x, y, S, onde) { var a = Math.hypot(x - S[0].x, y - S[0].y), b = Math.hypot(x - S[1].x, y - S[1].y); return Math.abs(Math.cos(Math.PI * (a - b) / onde)); };

  /* ---------- la cabine d'Einstein : tout est calculé vu du dehors ---------- */
  P.cabine = function (genre) { var dt = 0.0005, h = 1.4, y = h, v = 0, c = 0, w = 0, l = [], t = 0, ap = genre === 'terre' || genre === 'chute' ? -g : 0, ac = genre === 'fusee' ? g : genre === 'chute' ? -g : 0; while (y - c > 0 && t < 1.2) { l.push(y - c); v += ap * dt / 2; w += ac * dt / 2; y += v * dt; c += w * dt; v += ap * dt / 2; w += ac * dt / 2; t += dt; } return { l: l, dt: dt, T: t, h: h }; };
  P.rayon = function (large) { return 0.5 * g * Math.pow(large / C, 2); };      // de combien la lumière « descend » en traversant une cabine

  /* ---------- les horloges : plus haut, plus vite ; plus rapide, plus lentement ---------- */
  P.retardHaut = function (h) { return P.GM * 1e9 / (C * C) * (1 / (P.RT * 1000) - 1 / (P.RT * 1000 + h)); };      // part de temps gagnée
  P.retardVite = function (r) { return P.GM * 1e9 / r / (2 * C * C); };                                          // part de temps perdue sur une orbite ronde de rayon r
  P.GPS = 26562e3; P.JOUR = 86400; P.AN = 365.25 * 86400;
  P.gps = function () { return { haut: P.retardHaut(P.GPS - P.RT * 1000) * P.JOUR, vite: P.retardVite(P.GPS) * P.JOUR }; };

  /* ---------- deux fentes : où tombe un grain ? x va de -1 à 1 sur l'écran ---------- */
  P.FENTE = { bandes: 4.5, large: 0.95 };
  P.chances = function (genre, x) { var z = Math.PI * x / P.FENTE.large, e = Math.abs(z) < 1e-9 ? 1 : Math.pow(Math.sin(z) / z, 2); if (genre === 'bille') return Math.exp(-Math.pow((x - 0.34) / 0.11, 2) / 2) + Math.exp(-Math.pow((x + 0.34) / 0.11, 2) / 2); return genre === 'vu' ? e : e * 2 * Math.pow(Math.cos(Math.PI * P.FENTE.bandes * x), 2); };
  P.grain = function (genre) { var x; do { x = 2 * P.source() - 1; } while (P.source() * 2 > P.chances(genre, x)); return x; };
  P.PLANCK = 6.62607015e-34; P.onde = function (m, v) { return P.PLANCK / (m * v); };

  /* ---------- plonger dans la pomme : la largeur de chaque chose, en mètres ---------- */
  P.TAILLES = { pomme: 0.08, cellule: 2e-4, molecule: 4.5e-10, atome: 1.5e-10, noyau: 5.4e-15, proton: 1.7e-15 };
  if (typeof module === 'object' && module.exports) module.exports = P; else R.Physique = P;
})(this);
