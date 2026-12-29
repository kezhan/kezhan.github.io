/* Finding one's way through the village: the walking map written by outils/modeliser.py, and the shortest way that keeps to the pavements and crossings.
 * Used by the page and, in Node, by the robots. 0 no way, 1 pavement, square, crossing; 2 lane; 3 roadway; 4 grass. */
(function (monde) {
  'use strict';
  var COUT = [0, 1, 1.12, 2.6, 2.1];
  // the file: a JSON heading, then numbers
  function lire(tampon) {
    var n = new DataView(tampon).getUint32(0, true), t = JSON.parse(new TextDecoder().decode(new Uint8Array(tampon, 4, n)));
    return { t: t, tampon: tampon, base: 4 + n };
  }
  function carte(f) {
    var g = f.t.grille, d = new Uint8Array(f.tampon, f.base + g.o, g.l * g.h), L = g.l, H = g.h, N = L * H;
    function col(x) { return Math.floor((x - g.x) / g.pas); } function lig(z) { return Math.floor((z - g.z) / g.pas); }
    function sorte(x, z) { var c = col(x), l = lig(z); return c < 0 || l < 0 || c >= L || l >= H ? 0 : d[l * L + c]; }
    function centre(i) { return [g.x + (i % L + 0.5) * g.pas, g.z + (Math.floor(i / L) + 0.5) * g.pas]; }
    // the nearest place where one can stand
    function proche(x, z) {
      var c = Math.max(0, Math.min(L - 1, col(x))), l = Math.max(0, Math.min(H - 1, lig(z))), r, i, j, m = -1, q, D;
      for (r = 0; r < 60; r++) { D = 1e9; for (j = -r; j <= r; j++) for (i = -r; i <= r; i++) { if (Math.max(Math.abs(i), Math.abs(j)) !== r || c + i < 0 || c + i >= L || l + j < 0 || l + j >= H) continue; q = (l + j) * L + c + i; if (d[q] && i * i + j * j < D) { D = i * i + j * j; m = q; } } if (m >= 0) return m; }
      return -1;
    }
    var G = new Float32Array(N), VU = new Int32Array(N), DE = new Int32Array(N), tour = 0;
    // the cost of a straight line, or Infinity if something is in the way
    function droit(a, b) {
      var L2 = Math.hypot(b[0] - a[0], b[1] - a[1]), n = Math.max(1, Math.ceil(L2 / 0.04)), s = 0, i, k; for (i = 0; i <= n; i++) { k = sorte(a[0] + (b[0] - a[0]) * i / n, a[1] + (b[1] - a[1]) * i / n); if (!k) return Infinity; s += COUT[k]; } return s / (n + 1) * L2;
    }
    function route(x0, z0, x1, z1) {
      var a = proche(x0, z0), b = proche(x1, z1), tas = [], clef = [], n = 0; if (a < 0 || b < 0) return null; tour++; var bx = b % L, by = Math.floor(b / L);
      function h(i) { var u = Math.abs(i % L - bx), v = Math.abs(Math.floor(i / L) - by); return Math.max(u, v) + 0.414 * Math.min(u, v); }
      function mets(i, k) { var p = n++, q; while (p && clef[q = (p - 1) >> 1] > k) { tas[p] = tas[q]; clef[p] = clef[q]; p = q; } tas[p] = i; clef[p] = k; }
      function prends() { var r = tas[0], i = tas[--n], k = clef[n], p = 0, q; while ((q = 2 * p + 1) < n) { if (q + 1 < n && clef[q + 1] < clef[q]) q++; if (clef[q] >= k) break; tas[p] = tas[q]; clef[p] = clef[q]; p = q; } tas[p] = i; clef[p] = k; return r; }
      G[a] = 0; VU[a] = tour; DE[a] = -1; mets(a, h(a)); var fermes = new Uint8Array(N), i, j, u, v, q, c, trouve = false;
      while (n) {
        i = prends(); if (fermes[i]) continue; fermes[i] = 1; if (i === b) { trouve = true; break; } c = i % L; var l = (i - c) / L;
        for (v = -1; v <= 1; v++) for (u = -1; u <= 1; u++) {
          if (!u && !v || c + u < 0 || c + u >= L || l + v < 0 || l + v >= H) continue; j = i + v * L + u; if (!d[j] || fermes[j]) continue; if (u && v && (!d[i + u] || !d[i + v * L])) continue;
          q = G[i] + (u && v ? 1.414 : 1) * (COUT[d[i]] + COUT[d[j]]) / 2; if (VU[j] !== tour || q < G[j]) { G[j] = q; VU[j] = tour; DE[j] = i; mets(j, q + h(j)); }
        }
      }
      if (!trouve) return null; var P = []; for (i = b; i >= 0; i = DE[i]) P.push(centre(i)); P.reverse(); P[0] = [x0, z0]; if (sorte(x1, z1)) P[P.length - 1] = [x1, z1];
      // pull the string tight, without leaving the pavement for the roadway
      var S = [P[0]], k = 0, m, cu = [0]; for (i = 1; i < P.length; i++) cu[i] = cu[i - 1] + Math.hypot(P[i][0] - P[i - 1][0], P[i][1] - P[i - 1][1]) * COUT[sorte(P[i][0], P[i][1]) || 1];
      while (k < P.length - 1) { m = k + 1; for (j = Math.min(P.length - 1, k + 90); j > k + 1; j--) if (droit(P[k], P[j]) <= (cu[j] - cu[k]) * 1.015 + 0.05) { m = j; break; } S.push(P[m]); k = m; }
      return S;
    }
    return { sorte: sorte, route: route, proche: function (x, z) { var i = proche(x, z); return i < 0 ? null : centre(i); }, droit: droit };
  }
  // the same map without its edges: ways found there keep one cell away from the walls, so nobody rubs along a corner
  function large(f) {
    var g = f.t.grille, d = new Uint8Array(f.tampon, f.base + g.o, g.l * g.h), L = g.l, e = new Uint8Array(L * g.h), i, u, v, o; for (i = L + 1; i < e.length - L - 1; i++) { o = d[i]; for (v = -1; v <= 1 && o; v++) for (u = -1; u <= 1; u++) if (!d[i + v * L + u]) { o = 0; break; } e[i] = o; }
    var c = carte({ t: { grille: { x: g.x, z: g.z, pas: g.pas, l: L, h: g.h, o: 0 } }, tampon: e.buffer, base: 0 }), tout = carte(f);
    return function (x0, z0, x1, z1) { var r = c.route(x0, z0, x1, z1), b; if (!r) return tout.route(x0, z0, x1, z1); b = r[r.length - 1]; if ((b[0] !== x1 || b[1] !== z1) && tout.droit(b, [x1, z1]) < 9) r.push([x1, z1]); return r; };
  }
  // where the door of a building is
  function porte(B, plus) { var a = B.a * Math.PI / 180, u = B.porte[0], v = B.p / 2 + B.porte[1] + (plus || 0); return [B.c[0] + u * Math.cos(a) + v * Math.sin(a), B.c[1] - u * Math.sin(a) + v * Math.cos(a)]; }
  function courbe(p, pas) {
    var o = [], i, j, n = p.length; for (i = 0; i < n - 1; i++) { var a = p[Math.max(0, i - 1)], b = p[i], c = p[i + 1], d = p[Math.min(n - 1, i + 2)], k = Math.max(2, Math.round(Math.hypot(c[0] - b[0], c[1] - b[1]) / (pas || 1)));
      for (j = 0; j < k; j++) { var t = j / k; o.push([0, 1].map(function (x) { return 0.5 * (2 * b[x] + (c[x] - a[x]) * t + (2 * a[x] - 5 * b[x] + 4 * c[x] - d[x]) * t * t + (3 * b[x] - a[x] - 3 * c[x] + d[x]) * t * t * t); })); } } o.push(p[n - 1]); return o;
  }
  var C = { lire: lire, carte: carte, large: large, porte: porte, courbe: courbe }; if (typeof module !== 'undefined' && module.exports) module.exports = C; else monde.Chemin = C;
})(typeof window === 'undefined' ? this : window);
