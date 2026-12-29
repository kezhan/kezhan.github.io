/* Notre-Dame in numbers: its walls, its pillars, where a child can walk, down in the church and up on the gallery. No drawing here: cathedrale.js builds from it, verifier.js checks it in Node.
 * Metres; 0 under the spire, x along the church towards the choir (east), z towards the Seine (south), y = 0 on the forecourt. Sources: outils-jeux/sources.md, « Notre-Dame de Paris ».
 * The plan comes from the outlines drawn by the volunteers of OpenStreetMap (outils/ile.py says how to get them); what is inside is laid out on that plan, simplified. */
(function (racine) {
  'use strict';
  var P = { LONG: 128, LARGE: 48, TOURS: 69, VOUTE: 33, FLECHE: 96, FAITE: 45, ROIS: 28, HAUT: 46, MARCHES: 424, ROSE: 13, ROSE_OUEST: 9.6, EMMANUEL: 13, EMMANUEL_LARGE: 2.62 }, i;
  /* the bays: a pillar every 5.71 m along the nave, every 5.36 m along the choir, then five sides round the apse */
  P.NEF = [-54.2, 5.7125, 8]; P.CHOEUR = [9.5, 5.36, 5]; P.ROND = [36.3, 6.5]; P.Z1 = 6.5; P.Z2 = 12; P.MUR = 17.6; P.OUEST = -66; P.BRAS = 23.4;
  P.PILIERS = []; var pose = function (x, z, r) { P.PILIERS.push([x, z, r]); };
  for (i = 0; i <= 8; i++) [-1, 1].forEach(function (s) { var x = P.NEF[0] + i * P.NEF[1]; pose(x, s * P.Z1, i % 8 ? .8 : 1.15); pose(x, s * P.Z2, .6); });
  for (i = 0; i <= 5; i++) [-1, 1].forEach(function (s) { var x = P.CHOEUR[0] + i * P.CHOEUR[1]; pose(x, s * P.Z1, i ? .7 : 1.15); pose(x, s * P.Z2, .6); });
  for (i = 1; i <= 4; i++) { var a = -Math.PI / 2 + i * Math.PI / 5; pose(P.ROND[0] + 6.5 * Math.cos(a), 6.5 * Math.sin(a), .7); pose(P.ROND[0] + 12 * Math.cos(a), 12 * Math.sin(a), .6); }
  /* the flying buttresses, where the plan has them */
  P.ARCS_NEF = []; for (i = 1; i < 8; i++) P.ARCS_NEF.push(P.NEF[0] + i * P.NEF[1]); P.ARCS_CHOEUR = []; for (i = 1; i <= 5; i++) P.ARCS_CHOEUR.push(P.CHOEUR[0] + i * P.CHOEUR[1]); P.ARCS_ROND = [-54, -18, 18, 54].map(function (d) { return d * Math.PI / 180; });
  P.CHAISES = [[-44, 1.7, -12.5, 5.2], [-44, -5.2, -12.5, -1.7]]; P.AUTEL = [2.6, -1.3, 4.6, 1.3];
  P.CLOCHE = [-59.6, 15.6]; P.PORTE_TOUR = [-60, 27.4]; P.PORTE_HAUT = [-60, 6.2];      // the foot of the stairs, outside ; the belfry door, up there
  var R = function (r, x, z) { return x > r[0] && z > r[1] && x < r[2] && z < r[3]; }, rond = function (r, x, z) { return Math.hypot(x - P.ROND[0], z) < r; };
  P.EMPRISE = [[-71, -24.4, -51, 24.8], [-52, -25.2, -8.5, 25.2], [-9, -27, 10, 27], [9, -25.2, 37, 25.2], [11, 34, 41, 46], [25, 45, 36, 52], [12, 25, 17, 35], [34, 25, 39, 35]];
  P.emprise = function (x, z) { return P.EMPRISE.some(function (r) { return R(r, x, z); }) || (x > 36 && rond(27.6, x, z)); };
  P.LARGE_PORTE = 2.9;
  P.VIDES = [[-72, -5, -69.2, 5], [-70, -2.9, -65, 2.9], [P.OUEST, -5.6, -54, 5.6], [-54.8, -P.MUR, -8, P.MUR], [-8.5, -P.BRAS, 9.5, P.BRAS], [9, -P.MUR, 37, P.MUR]];
  P.vide = function (x, z) { return P.VIDES.some(function (r) { return R(r, x, z); }) || (x > 36 && rond(P.MUR, x, z)); };
  P.interieur = function (x, z) { return x > -69.5 && P.emprise(x, z) && P.vide(x, z); };
  /* the choir is closed, as in real life */
  P.ferme = function (x, z) { return (x > 11.5 && x < 36.4 && Math.abs(z) < 7) || (x >= 36.3 && rond(7, x, z)) || R(P.AUTEL, x, z) || P.CHAISES.some(function (r) { return R(r, x, z); }) || (x < -65 && x > -71 && Math.abs(z) < .4); };
  P.pilier = function (x, z, plus) { for (var n = 0; n < P.PILIERS.length; n++) { var p = P.PILIERS[n]; if (Math.hypot(x - p[0], z - p[1]) < p[2] + (plus || 0)) return true; } return false; };
  P.plein = function (x, z) { return P.emprise(x, z) && !P.vide(x, z) || P.vide(x, z) && x > -72 && (P.ferme(x, z) || P.pilier(x, z)); };
  /* up there: the walk behind the balustrade, the terrace between the towers, the belfry */
  P.LA_HAUT = [[-69.9, -23.6, -67.3, 23.6], [-68, -5.9, -52.8, 5.9], [-61.4, 5, -58.4, 9], [-65.4, 8.2, -54, 20.4]];
  P.enHaut = function (x, z) { return P.LA_HAUT.some(function (r) { return R(r, x, z); }) && Math.hypot(x - P.CLOCHE[0], z - P.CLOCHE[1]) > 2; };

  /* a walking map: squares of half a metre, 1 where a child fits ; route: the shortest way round what stands there */
  P.grille = function (x0, z0, pas, L, H, g) {
    var col = function (x) { return Math.floor((x - x0) / pas); }, lig = function (z) { return Math.floor((z - z0) / pas); }, C = { libre: function (x, z) { var a = col(x), b = lig(z); return a >= 0 && b >= 0 && a < L && b < H && g[b * L + a] === 1; } }, centre = function (n) { return [x0 + (n % L + .5) * pas, z0 + (Math.floor(n / L) + .5) * pas]; };
    var pres = function (x, z) { var a = Math.max(0, Math.min(L - 1, col(x))), b = Math.max(0, Math.min(H - 1, lig(z))); for (var q = 0; q < 260; q++) { var D = 1e9, m = -1; for (var v = -q; v <= q; v++) for (var u = -q; u <= q; u += Math.abs(v) === q ? 1 : 2 * q || 1) { if (a + u < 0 || b + v < 0 || a + u >= L || b + v >= H || !g[(b + v) * L + a + u]) continue; if (u * u + v * v < D) { D = u * u + v * v; m = (b + v) * L + a + u; } } if (m >= 0) return m; } return -1; };
    C.proche = function (x, z) { if (C.libre(x, z)) return [x, z]; var n = pres(x, z); return n < 0 ? null : centre(n); };
    var droit = C.droit = function (a, b) { var d = Math.hypot(b[0] - a[0], b[1] - a[1]), n = Math.ceil(d / .2); for (var k = 0; k <= n; k++) if (!C.libre(a[0] + (b[0] - a[0]) * k / (n || 1), a[1] + (b[1] - a[1]) * k / (n || 1))) return false; return true; };
    C.route = function (ax, az, bx, bz) {
      var de = C.proche(ax, az), vers = C.proche(bx, bz); if (!de || !vers) return null; if (droit(de, vers)) return [de, vers]; var s = pres(de[0], de[1]), f = pres(vers[0], vers[1]), G = new Float32Array(L * H).fill(1e9), V = new Int32Array(L * H).fill(-1), T = [], fx = f % L, fz = Math.floor(f / L), est = function (n) { return Math.hypot(n % L - fx, Math.floor(n / L) - fz); };
      var met = function (n, c) { var k = T.push([c, n]) - 1; while (k) { var p = k - 1 >> 1; if (T[p][0] <= T[k][0]) break; var t = T[p]; T[p] = T[k]; T[k] = t; k = p; } }, ote = function () { var r = T[0], d = T.pop(); if (T.length) { T[0] = d; var k = 0; for (;;) { var a = 2 * k + 1, m = k; if (a < T.length && T[a][0] < T[m][0]) m = a; if (a + 1 < T.length && T[a + 1][0] < T[m][0]) m = a + 1; if (m === k) break; var t = T[m]; T[m] = T[k]; T[k] = t; k = m; } } return r[1]; };
      G[s] = 0; met(s, est(s)); var clos = new Uint8Array(L * H); while (T.length) { var n = ote(); if (n === f) break; if (clos[n]) continue; clos[n] = 1; for (var v = -1; v <= 1; v++) for (var u = -1; u <= 1; u++) { if (!u && !v) continue; var m = n + v * L + u; if (m < 0 || m >= L * H || !g[m] || (u && v && (!g[n + u] || !g[n + v * L]))) continue; var c = G[n] + (u && v ? 1.4142 : 1); if (c < G[m] - 1e-6) { G[m] = c; V[m] = n; met(m, c + est(m)); } } }
      if (V[f] < 0) return null; var R = [vers], q = f; while (q !== s) { q = V[q]; if (q !== s) R.push(centre(q)); } R.push(de); R.reverse(); var out = [R[0]], e = 0; while (e < R.length - 1) { var w = Math.min(R.length - 1, e + 400); while (w > e + 1 && !droit(R[e], R[w])) w--; out.push(R[w]); e = w; } return out;
    };
    return C;
  };
  var M = .42, AUTOUR = [0, 1, 2, 3, 4, 5, 6, 7].map(function (k) { return [M * Math.cos(k * Math.PI / 4), M * Math.sin(k * Math.PI / 4)]; });
  /* bits: what outils/ile.py found walkable (streets, bridges, no house, no trunk) ; gene: [[x, z, radius]…] added by the game */
  P.carteBasse = function (pas, bits, gene) {
    var x0 = pas[0], z0 = pas[1], p = pas[2], L = pas[3], H = pas[4], g = new Uint8Array(L * H), i, j, k, x, z; for (k = 0; k < g.length; k++) g[k] = bits[k >> 3] >> (7 - (k & 7)) & 1;
    for (j = 2; j < H; j++) for (i = 2; i < L; i++) { if (i < 6 || j < 6 || i > L - 7 || j > H - 7) g[j * L + i] = 0; }
    for (j = Math.floor((-30 - z0) / p); j < (54 - z0) / p; j++) for (i = Math.floor((-75 - x0) / p); i < (67 - x0) / p; i++) { x = x0 + (i + .5) * p; z = z0 + (j + .5) * p; if (P.plein(x, z) || AUTOUR.some(function (a) { return P.plein(x + a[0], z + a[1]); })) g[j * L + i] = 0; else if (P.interieur(x, z)) g[j * L + i] = 1; }
    (gene || []).forEach(function (c) { var r = c[2] + M; for (var b = Math.floor((c[1] - r - z0) / p); b <= (c[1] + r - z0) / p; b++) for (var a = Math.floor((c[0] - r - x0) / p); a <= (c[0] + r - x0) / p; a++) if (a >= 0 && b >= 0 && a < L && b < H && Math.hypot(x0 + (a + .5) * p - c[0], z0 + (b + .5) * p - c[1]) < r) g[b * L + a] = 0; });
    return P.grille(x0, z0, p, L, H, g);
  };
  P.carteHaute = function () { var L = 80, H = 200, p = .25, x0 = -72, z0 = -25, g = new Uint8Array(L * H); for (var j = 0; j < H; j++) for (var i = 0; i < L; i++) { var x = x0 + (i + .5) * p, z = z0 + (j + .5) * p; g[j * L + i] = P.enHaut(x, z) && AUTOUR.every(function (a) { return P.enHaut(x + a[0], z + a[1]); }) ? 1 : 0; } return P.grille(x0, z0, p, L, H, g); };

  /* where the camera cannot go: the walls seen from inside, or from outside */
  P.mur = function (x, y, z, dedans) {
    if (dedans) { if (P.pilier(x, z, .25) && y < 10) return true; var a = Math.abs(z); if (y < .3 || y > 30) return true; if (x > -8.2 && x < 9.2) return a > P.BRAS - .4; if (x < -54 && x > -65.6) return a > 5.3 || y > 13; if (x <= -65.6) return a > 2.6 || y > 6; if (a < 6 && x < 36) return false; if (x >= 36 && rond(6, x, z)) return false; return y > 9.2 || !(x < 36.3 ? a < P.MUR - .4 : rond(P.MUR - .4, x, z)); }
    if (!P.emprise(x, z)) return false; if (x > -72 && x < -69.2 && Math.abs(z) < 5) return y > 9; if (z > 33.5) return y < 17; if (x < -51) return y < P.TOURS; if (Math.abs(z) < 9 || (x > -9 && x < 10)) return y < P.FAITE; return y < 27;
  };
  P.murHaut = function (x, y, z) { var a = Math.abs(z); if (y < P.HAUT + .3) return true; if (x < -69.7 || a > 23.8) return y < P.HAUT + 14; if (x > -52) return false; if (x > -67.4 && a > 5.9) { if (z > 8.2 && z < 20.4 && x > -65.4 && x < -54) return y > 61; if (z > 0 && z < 9 && x > -61.6 && x < -58.2) return y > P.HAUT + 3.6; return y < P.TOURS; } return false; };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; racine.Mesures = P;
})(typeof window !== 'undefined' ? window : globalThis);
