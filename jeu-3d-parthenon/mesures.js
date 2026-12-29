/* The Parthenon in numbers: where each column stands, what is left of it today, where one can walk. No drawing here: temple.js builds from it, verifier.js checks it in Node.
 * Metres; 0 in the middle of the temple, x towards the east front, z towards the south side, y = 0 on the ground. Sources: outils-jeux/sources.md, « Le Parthénon ».
 * What stands today comes from the outlines drawn by the volunteers of OpenStreetMap (outils/autour.py says how to get them). */
(function (racine) {
  'use strict';
  var P = { LONG: 69.5, LARGE: 30.88, HAUT: 10.43, BAS: 1.905, TOP: 1.481, CANNELURES: 20, ENTRE: 4.296, COIN: 3.69, SOCLE: 1.6, NAOS: 2.3, ARCHI: 1.35, FRISE: 1.35, CORNICHE: .6, PENTE: 13.5, BOSSE_LONG: .103, BOSSE_LARGE: .06, PENCHE: .07 };
  P.A = P.LONG / 2; P.B = P.LARGE / 2; P.SUR = P.SOCLE + P.HAUT; P.TOIT = P.SUR + P.ARCHI + P.FRISE + P.CORNICHE;      // 12.03 above the capitals, 15.33 above the cornice
  var i, X = [], Z = []; for (i = -8; i <= 8; i++) X.push(Math.abs(i) === 8 ? (i < 0 ? -1 : 1) * (7 * P.ENTRE + P.COIN) : i * P.ENTRE); for (i = 0; i < 8; i++) { var k = i - 3.5; Z.push(Math.abs(k) === 3.5 ? (k < 0 ? -1 : 1) * (2.5 * P.ENTRE + P.COIN) : k * P.ENTRE); }
  P.X = X; P.Z = Z;
  /* the 46 columns outside: [x, z, height left, or 0 when it is whole] ; four on the south side are broken */
  var CASSE = { 8: 8.7, 9: 3.7, 10: 2.7, 11: 7.7 }; P.COLONNES = []; X.forEach(function (x, n) { P.COLONNES.push([x, Z[0], 0]); P.COLONNES.push([x, Z[7], CASSE[n] || 0]); }); for (i = 1; i < 7; i++) { P.COLONNES.push([X[0], Z[i], 0]); P.COLONNES.push([X[16], Z[i], 0]); }
  /* six columns before each door ; three of the east side are broken */
  P.PORCHE = []; var zp = [-10.2, -6.25, -2.09, 2.09, 6.25, 10.2], CP = [3.5, 5.5, 7.5, 0, 0, 0]; zp.forEach(function (z, n) { P.PORCHE.push([-29.3, z, 0]); P.PORCHE.push([29.3, z, CP[n]]); });
  /* the walls of the rooms: [x0, z0, x1, z1, bottom, top] ; today they are lower and lower towards the middle */
  P.PORTE = 2.45; var h = 1.05, N = [25.9, -12.7, -13.2, -13.7, -14.3, -14.8, -15.8, -18.2, -21.8], S = [-2.5, -5.6, -6.9, -8.1, -12.8, -14, -14, -19.4, -21.8]; P.MURS = [];
  N.forEach(function (x, n) { P.MURS.push([-24.3, -10.8, x, -9.6, P.NAOS + n * h, P.NAOS + (n + 1) * h]); }); S.forEach(function (x, n) { P.MURS.push([-24.3, 9.6, x, 10.8, P.NAOS + n * h, P.NAOS + (n + 1) * h]); });
  P.MURS.push([15.9, 9.6, 25.9, 10.8, P.NAOS, P.NAOS + h], [22.2, -9.6, 24.3, -P.PORTE, P.NAOS, P.NAOS + h], [22.2, P.PORTE, 24.3, 9.6, P.NAOS, P.NAOS + h], [-24.3, -9.6, -21.8, -P.PORTE, P.NAOS, 12.3], [-24.3, P.PORTE, -21.8, 9.6, P.NAOS, 12.3], [-24.3, -P.PORTE, -21.8, P.PORTE, 11.2, 12.3]);
  /* when it was whole: two rooms, and no door between them */
  P.ENTIERS = [[-24.3, -10.8, 24.3, -9.6], [-24.3, 9.6, 24.3, 10.8], [22.2, -9.6, 24.3, -P.PORTE], [22.2, P.PORTE, 24.3, 9.6], [-24.3, -9.6, -21.8, -P.PORTE], [-24.3, P.PORTE, -21.8, 9.6], [-8.6, -9.6, -7.4, 9.6]].map(function (m) { return m.concat(P.NAOS, 12.5); }); P.ENTIERS.push([22.2, -P.PORTE, 24.3, P.PORTE, 11.6, 12.5], [-24.3, -P.PORTE, -21.8, P.PORTE, 11.6, 12.5]);
  /* the small columns inside, on two floors, round the statue ; and four tall ones in the west room */
  P.DEDANS = []; for (i = 0; i < 10; i++) [-5.6, 5.6].forEach(function (z) { P.DEDANS.push([-4.2 + i * 2.6, z]); }); [-2.8, 0, 2.8].forEach(function (z) { P.DEDANS.push([-4.2, z]); }); P.OUEST = [[-18.5, -4], [-18.5, 4], [-12, -4], [-12, 4]]; P.SOCLE_STATUE = [-1.8, -4, 2.3, 4];

  /* the floor is not flat: it swells towards the middle (its true value, in metres) */
  P.bosse = function (x, z) { return P.BOSSE_LONG * Math.max(0, 1 - x * x / P.A / P.A) + P.BOSSE_LARGE * Math.max(0, 1 - z * z / P.B / P.B); };
  var doux = function (v, a, b) { var t = Math.max(0, Math.min(1, (v - a) / (b - a))); return t * t * (3 - 2 * t); };
  P.sol = function (x, z) { var d = Math.max(Math.abs(x) - P.A, Math.abs(z) - P.B), e = Math.max(Math.abs(x) - 30.05, Math.abs(z) - 11.2), y = 1.6 - .56 * doux(d, -.12, .12) - .52 * doux(d, .6, .84) - .52 * doux(d, 1.3, 1.54); return y + .35 * (1 - doux(e, -.12, .12)) + .35 * (1 - doux(e, -.52, -.28)) + (d < 0 ? P.bosse(x, z) : 0); };

  /* where one cannot walk ; entier: the whole temple, else today's */
  P.obstacles = function (entier) { var R = [], C = []; P.COLONNES.forEach(function (c) { C.push([c[0], c[1], .96]); }); P.PORCHE.forEach(function (c) { C.push([c[0], c[1], .83]); }); (entier ? P.ENTIERS : P.MURS).forEach(function (m) { if (m[4] < 3) R.push(m.slice(0, 4)); }); if (entier) { P.DEDANS.forEach(function (c) { C.push([c[0], c[1], .55]); }); P.OUEST.forEach(function (c) { C.push([c[0], c[1], .7]); }); } R.push(P.SOCLE_STATUE); return { rects: R, ronds: C }; };
  P.dedans = function (poly, x, z) { var o = false; for (var a = 0, b = poly.length - 1; a < poly.length; b = a++) { var p = poly[a], q = poly[b]; if (p[1] > z !== q[1] > z && x < (q[0] - p[0]) * (z - p[1]) / (q[1] - p[1]) + p[0]) o = !o; } return o; };
  /* the walking map: squares of half a metre, 1 where a child fits ; route: the shortest way round the columns */
  P.carte = function (O, roc, plus) {
    var x0 = -166, z0 = -100, pas = .5, L = 616, H = 324, g = new Uint8Array(L * H), M = .42, i, j, x, z, r = O.ronds.concat(plus || []);
    for (j = 0; j < H; j++) { z = z0 + (j + .5) * pas; for (i = 0; i < L; i++) { x = x0 + (i + .5) * pas; g[j * L + i] = P.dedans(roc, x, z) ? 1 : 0; } }
    var bord = g.slice(); for (j = 5; j < H - 5; j++) for (i = 5; i < L - 5; i++) if (bord[j * L + i] && !(bord[j * L + i - 5] && bord[j * L + i + 5] && bord[(j - 5) * L + i] && bord[(j + 5) * L + i])) g[j * L + i] = 0;      // not against the wall of the hill
    var bloquer = function (a, b, c, d, f) { for (var n = Math.max(0, Math.floor((b - z0) / pas)); n <= Math.min(H - 1, (d - z0) / pas); n++) for (var m = Math.max(0, Math.floor((a - x0) / pas)); m <= Math.min(L - 1, (c - x0) / pas); m++) if (f(x0 + (m + .5) * pas, z0 + (n + .5) * pas)) g[n * L + m] = 0; };
    O.rects.forEach(function (q) { bloquer(q[0] - M, q[1] - M, q[2] + M, q[3] + M, function (x, z) { return x > q[0] - M && x < q[2] + M && z > q[1] - M && z < q[3] + M; }); }); r.forEach(function (c) { var R = c[2] + M; bloquer(c[0] - R, c[1] - R, c[0] + R, c[1] + R, function (x, z) { return Math.hypot(x - c[0], z - c[1]) < R; }); });
    var col = function (x) { return Math.floor((x - x0) / pas); }, lig = function (z) { return Math.floor((z - z0) / pas); }, C = { libre: function (x, z) { var a = col(x), b = lig(z); return a >= 0 && b >= 0 && a < L && b < H && g[b * L + a] === 1; } }, centre = function (n) { return [x0 + (n % L + .5) * pas, z0 + (Math.floor(n / L) + .5) * pas]; };
    var pres = function (x, z) { var a = Math.max(0, Math.min(L - 1, col(x))), b = Math.max(0, Math.min(H - 1, lig(z))); for (var q = 0; q < 200; q++) { var D = 1e9, m = -1; for (var v = -q; v <= q; v++) for (var u = -q; u <= q; u++) { if (Math.max(Math.abs(u), Math.abs(v)) !== q || a + u < 0 || b + v < 0 || a + u >= L || b + v >= H || !g[(b + v) * L + a + u]) continue; if (u * u + v * v < D) { D = u * u + v * v; m = (b + v) * L + a + u; } } if (m >= 0) return m; } return -1; };
    C.proche = function (x, z) { if (C.libre(x, z)) return [x, z]; var n = pres(x, z); return n < 0 ? null : centre(n); };
    var droit = C.droit = function (a, b) { var d = Math.hypot(b[0] - a[0], b[1] - a[1]), n = Math.ceil(d / .2); for (var k = 0; k <= n; k++) if (!C.libre(a[0] + (b[0] - a[0]) * k / (n || 1), a[1] + (b[1] - a[1]) * k / (n || 1))) return false; return true; };
    C.route = function (ax, az, bx, bz) {
      var de = C.proche(ax, az), vers = C.proche(bx, bz); if (!de || !vers) return null; if (droit(de, vers)) return [de, vers]; var s = pres(de[0], de[1]), f = pres(vers[0], vers[1]), G = new Float32Array(L * H).fill(1e9), V = new Int32Array(L * H).fill(-1), T = [], fx = f % L, fz = Math.floor(f / L), est = function (n) { return Math.hypot(n % L - fx, Math.floor(n / L) - fz); };
      var met = function (n, c) { var k = T.push([c, n]) - 1; while (k) { var p = k - 1 >> 1; if (T[p][0] <= T[k][0]) break; var t = T[p]; T[p] = T[k]; T[k] = t; k = p; } }, ote = function () { var r = T[0], d = T.pop(); if (T.length) { T[0] = d; var k = 0; for (;;) { var a = 2 * k + 1, m = k; if (a < T.length && T[a][0] < T[m][0]) m = a; if (a + 1 < T.length && T[a + 1][0] < T[m][0]) m = a + 1; if (m === k) break; var t = T[m]; T[m] = T[k]; T[k] = t; k = m; } } return r[1]; };
      G[s] = 0; met(s, est(s)); var ferme = new Uint8Array(L * H); while (T.length) { var n = ote(); if (n === f) break; if (ferme[n]) continue; ferme[n] = 1; for (var v = -1; v <= 1; v++) for (var u = -1; u <= 1; u++) { if (!u && !v) continue; var m = n + v * L + u; if (m < 0 || m >= L * H || !g[m] || (u && v && (!g[n + u] || !g[n + v * L]))) continue; var c = G[n] + (u && v ? 1.4142 : 1); if (c < G[m] - 1e-6) { G[m] = c; V[m] = n; met(m, c + est(m)); } } }
      if (V[f] < 0) return null; var R = [vers], q = f; while (q !== s) { q = V[q]; if (q !== s) R.push(centre(q)); } R.push(de); R.reverse(); var out = [R[0]], e = 0; while (e < R.length - 1) { var w = Math.min(R.length - 1, e + 400); while (w > e + 1 && !droit(R[e], R[w])) w--; out.push(R[w]); e = w; } return out;
    };
    return C;
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; racine.Mesures = P;
})(typeof window !== 'undefined' ? window : globalThis);
