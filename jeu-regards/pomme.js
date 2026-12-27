/* La pomme : une seule petite scène, calculée pour de vrai (une pomme, une table, une lumière), et les façons de la mettre sur la toile.
 * Rien n'est dessiné à la main ici : on lance un rayon par point, on note ce qu'il touche, son vrai ton, sa lumière et la pente de la surface.
 * Les aplats, les touches, les contours et les morceaux viennent tous de ces mêmes nombres : c'est la même pomme, regardée autrement.
 * La toile fait 360 × 300. Marche aussi sans écran, pour le vérificateur. */
(function (racine) {
  'use strict';
  var P = { L: 360, H: 300, FOND: 0, TABLE: 1, POMME: 2, QUEUE: 3, FEUILLE: 4, TROU: 5 }, A = 0.36, B = 0.64, R = 1.42;
  function borne(v, a, b) { return v < a ? a : v > b ? b : v; } P.borne = borne;
  function lisse(a, b, v) { v = borne((v - a) / (b - a), 0, 1); return v * v * (3 - 2 * v); } P.lisse = lisse;
  function mele(a, b, t) { return [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t]; } P.mele = mele;
  function rgb(c, o) { c = 'rgba(' + c.map(function (v) { return Math.round(borne(v, 0, 1) * 255); }).join(',') + ',' + (o === undefined ? 1 : o) + ')'; return c; } P.rgb = rgb;
  P.hex = function (h) { return [1, 3, 5].map(function (i) { return parseInt(h.substr(i, 2), 16) / 255; }); };
  P.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };

  /* ---------- la forme : un anneau si serré qu'il se ferme, creux en haut et en bas ; puis la queue et la feuille ---------- */
  function corps(x, y, z) { var k = 1 + 0.13 * y, h = Math.sqrt(x * x + z * z) / k; return (Math.sqrt((h - A) * (h - A) + y * y * 0.94) - B) * 0.9; }
  function queue(x, y, z) { var t = borne((y - 0.4) / 0.62, 0, 1), cx = 0.13 * t * t; return Math.sqrt((x - cx) * (x - cx) + z * z + (y < 0.4 ? (y - 0.4) * (y - 0.4) : y > 1.02 ? (y - 1.02) * (y - 1.02) : 0)) - (0.034 + 0.022 * t); }
  function feuille(x, y, z) { x -= 0.08; y -= 0.84; var u = x * 0.93 + y * 0.36, v = y * 0.93 - x * 0.36 + 0.34 * (u - 0.3) * (u - 0.3), w = z * 0.96 + 0.12 * u; if (u < -0.02 || u > 0.78) { var e = u < 0 ? -u : u - 0.76, V = Math.max(0, Math.abs(v) - 0.05), W = Math.max(0, Math.abs(w) - 0.02); return Math.max(0.01, Math.sqrt(e * e + V * V + W * W) * 0.7); } var l = 0.23 * Math.sin(Math.PI * borne(u / 0.76, 0, 1)) + 0.004, d = Math.max(Math.abs(w) - l, Math.abs(v + 0.25 * w * w) - 0.016); return d * 0.75; }
  function peau(x, y, z, o) {      // le ton vrai, sans lumière
    var a = Math.atan2(z, x), h = Math.sqrt(x * x + z * z), raie = 0.5 + 0.5 * Math.sin(a * 31 + 3 * Math.sin(a * 7 + y * 2)) * Math.sin(a * 13 + 1.3), joue = 0.5 + 0.5 * Math.sin(a + 2.3), c = mele(o.ton || [0.78, 0.09, 0.09], o.joue || [0.93, 0.62, 0.16], borne(joue * joue * 0.62 + 0.34 * raie * joue, 0, 1));
    c = mele(c, [0.72, 0.74, 0.24], lisse(0.42, 0.1, h) * (y > 0 ? 0.95 : 0.7)); var g = Math.sin(a * 41 + y * 37) * Math.sin(a * 23 - y * 53); if (g > 0.93) c = mele(c, [0.98, 0.86, 0.6], 0.5); return c;
  }

  /* ---------- un rayon par point ----------
   * o : l, h la taille ; tour, haut l'endroit d'où l'on regarde (en degrés) ; dist ; vise ; lum où est la lampe ; pommes ; nappe ; trou */
  P.tracer = function (o) {
    var l = o.l || 360, h = o.h || 300, n = l * h, id = new Uint8Array(n), ton = new Float32Array(n * 3), lum = new Float32Array(n), eclat = new Float32Array(n), pente = new Float32Array(n), num = new Uint8Array(n), vue = { l: l, h: h, id: id, ton: ton, lum: lum, eclat: eclat, pente: pente, num: num, clair: 0 };
    var T = (o.tour || 0) * Math.PI / 180, H = (o.haut === undefined ? 22 : o.haut) * Math.PI / 180, D = o.dist || 6.4, V = o.vise || [0, 0.72, 0], F = [-Math.sin(T) * Math.cos(H), -Math.sin(H), -Math.cos(T) * Math.cos(H)], X = [Math.cos(T), 0, -Math.sin(T)], Y = [X[1] * F[2] - X[2] * F[1], X[2] * F[0] - X[0] * F[2], X[0] * F[1] - X[1] * F[0]], O = [V[0] - F[0] * D, V[1] - F[1] * D, V[2] - F[2] * D], foc = o.foc || 2.1, S = o.lum || [-3.2, 4.4, 3.4];
    if (Y[1] < 0) Y = [-Y[0], -Y[1], -Y[2]];
    var G = (o.pommes || [{ x: 0, z: 0 }]).map(function (g) { var e = g.e || 1, a = (g.tour || 0) * Math.PI / 180, b = (g.penche || 0) * Math.PI / 180; return { g: g, e: e, x: g.x, y: (g.y || 0) + 0.66 * e, z: g.z, ca: Math.cos(a), sa: Math.sin(a), cb: Math.cos(b), sb: Math.sin(b), nue: g.nue }; });
    var fond = o.fond || [0.80, 0.77, 0.70], bois = o.bois || [0.72, 0.52, 0.33], loc = [0, 0, 0], quoi = 0;
    function local(q, x, y, z) { x = (x - q.x) / q.e; y = (y - q.y) / q.e; z = (z - q.z) / q.e; var u = x * q.ca + z * q.sa, w = -x * q.sa + z * q.ca; loc[0] = u * q.cb + y * q.sb; loc[1] = -u * q.sb + y * q.cb; loc[2] = w; }
    function dist(q, x, y, z) { local(q, x, y, z); var a = corps(loc[0], loc[1], loc[2]), b, c; quoi = P.POMME; if (loc[1] > 0.3) { b = queue(loc[0], loc[1], loc[2]); if (b < a) { a = b; quoi = P.QUEUE; } if (!q.nue) { c = feuille(loc[0], loc[1], loc[2]); if (c < a) { a = c; quoi = P.FEUILLE; } } } else if (!q.nue || loc[1] > 0) { a = Math.min(a, 0.35 + a); } return a * q.e; }
    function boule(q, ox, oy, oz, dx, dy, dz, large) { var x = ox - q.x, y = oy - q.y - 0.2 * q.e, z = oz - q.z, b = x * dx + y * dy + z * dz, c = x * x + y * y + z * z - R * R * q.e * q.e * 0.72 * (large || 1), d = b * b - c; return d < 0 ? -1 : Math.max(0, -b - Math.sqrt(d)) + (-b + Math.sqrt(d) < 0 ? 1e6 : 0); }
    function ombre(x, y, z, sauf) {      // de 0 (dans l'ombre) à 1 : la lampe a une petite taille, le bord est doux
      var dx = S[0] - x, dy = S[1] - y, dz = S[2] - z, L = Math.sqrt(dx * dx + dy * dy + dz * dz), r = 1, i, k, t, d, q; dx /= L; dy /= L; dz /= L;
      for (i = 0; i < G.length; i++) { q = G[i]; if (q === sauf) continue; t = boule(q, x, y, z, dx, dy, dz, 1.7); if (t < 0 || t > L) continue; t = Math.max(t, 0.03); for (k = 0; k < 80 && t < L; k++) { d = dist(q, x + dx * t, y + dy * t, z + dz * t); if (d < 0.004) return 0; r = Math.min(r, 9 * d / t); t += Math.max(0.02, d * 0.55); if (k > 6 && d > 1.2 * q.e) break; } }
      return lisse(0, 1, r);
    }
    var i, j, k, m, q, p = 0, clair = 0, nb = 0;
    for (j = 0; j < h; j++) for (i = 0; i < l; i++, p++) {
      var a = (i + 0.5 - l / 2) / (l / 2) / foc * 1.2, b = -(j + 0.5 - h / 2) / (l / 2) / foc * 1.2, dx = F[0] + X[0] * a + Y[0] * b, dy = F[1] + X[1] * a + Y[1] * b, dz = F[2] + X[2] * a + Y[2] * b, N = Math.sqrt(dx * dx + dy * dy + dz * dz), tmin = 1e5, qui = null, part = 0; dx /= N; dy /= N; dz /= N;
      for (k = 0; k < G.length; k++) { q = G[k]; var t = boule(q, O[0], O[1], O[2], dx, dy, dz); if (t < 0 || t > tmin) continue; for (m = 0; m < 60; m++) { var d = dist(q, O[0] + dx * t, O[1] + dy * t, O[2] + dz * t); if (d < 0.003) { if (t < tmin) { tmin = t; qui = q; part = quoi; } break; } t += d; if (t > D + 9 || t > tmin) break; } }
      var tt = dy < -1e-4 ? -O[1] / dy : 1e6, x, y, z, nx, ny, nz, c, li;
      if (qui) {
        x = O[0] + dx * tmin; y = O[1] + dy * tmin; z = O[2] + dz * tmin; var e = 0.004, d0 = dist(qui, x, y, z); part = quoi; nx = dist(qui, x + e, y, z) - d0; ny = dist(qui, x, y + e, z) - d0; nz = dist(qui, x, y, z + e) - d0; N = Math.sqrt(nx * nx + ny * ny + nz * nz) || 1; nx /= N; ny /= N; nz /= N; if (nx * dx + ny * dy + nz * dz > 0) { nx = -nx; ny = -ny; nz = -nz; }
        local(qui, x, y, z); c = part === P.POMME ? peau(loc[0], loc[1], loc[2], qui.g) : part === P.QUEUE ? [0.36, 0.23, 0.12] : mele([0.24, 0.50, 0.17], [0.55, 0.72, 0.30], Math.abs(loc[2]) < 0.02 ? 1 : 0.12 + 0.12 * Math.sin(loc[0] * 60 + Math.abs(loc[2]) * 40)); id[p] = part; num[p] = G.indexOf(qui);
        if (qui.g.trou && part === P.POMME) { var w = qui.g.trou, dd = Math.sqrt((loc[0] - w[0]) * (loc[0] - w[0]) + (loc[1] - w[1]) * (loc[1] - w[1]) + (loc[2] - w[2]) * (loc[2] - w[2])); if (dd < 0.11) { c = [0.10, 0.05, 0.03]; id[p] = P.TROU; } else if (dd < 0.18) c = mele([0.42, 0.24, 0.1], c, (dd - 0.11) / 0.07); }
        var sx = S[0] - x, sy = S[1] - y, sz = S[2] - z; N = Math.sqrt(sx * sx + sy * sy + sz * sz); sx /= N; sy /= N; sz /= N; li = Math.max(0, nx * sx + ny * sy + nz * sz); if (li > 0 && G.length > 1) li *= ombre(x + nx * 0.02, y + ny * 0.02, z + nz * 0.02, qui); if (part === P.POMME && li > 0 && loc[1] > 0.2) { var vx = queueOmbre(qui, x, y, z, sx, sy, sz); li *= vx; }
        var hx = sx - dx, hy = sy - dy, hz = sz - dz; N = Math.sqrt(hx * hx + hy * hy + hz * hz); eclat[p] = part === P.POMME && id[p] !== P.TROU ? Math.pow(Math.max(0, (nx * hx + ny * hy + nz * hz) / N), 60) * (li > 0 ? 1 : 0) : 0; clair += li; nb++;
        pente[p] = Math.atan2(-(ny * Y[1] + nx * Y[0] + nz * Y[2]), nx * X[0] + nz * X[2]) + Math.PI / 2;
      } else if (tt < 60 && (o.dessus || O[2] + dz * tt > (o.mur === undefined ? -3.6 : o.mur))) {
        x = O[0] + dx * tt; z = O[2] + dz * tt; id[p] = P.TABLE; c = bois;
        if (o.nappe) { var u = Math.floor(x / 0.72 + 100.5), v = Math.floor(z / 0.72 + 100.5), s = (u & 1) + (v & 1); c = mele(o.nappe[0], o.nappe[1], s === 0 ? 0 : s === 1 ? 0.55 : 1); } else { var f = 0.5 + 0.5 * Math.sin(z * 9 + Math.sin(x * 1.7) * 1.6 + Math.sin(x * 0.6 + z * 5)); c = mele(bois, [bois[0] * 0.86, bois[1] * 0.82, bois[2] * 0.78], f * 0.6); }
        sx = S[0] - x; sy = S[1]; sz = S[2] - z; N = Math.sqrt(sx * sx + sy * sy + sz * sz); li = sy / N * ombre(x, 0.001, z, null); var ao = 1; for (k = 0; k < G.length; k++) { q = G[k]; d = Math.sqrt((x - q.x) * (x - q.x) + (z - q.z) * (z - q.z)) / q.e; ao *= 0.45 + 0.55 * lisse(0.2, 1.15, d); } li *= ao; pente[p] = 0; clair += 0;
      } else { id[p] = P.FOND; c = fond; li = 0.86 - 0.22 * (i / l - 0.3) - 0.1 * (j / h); pente[p] = -0.7; }
      ton[p * 3] = c[0]; ton[p * 3 + 1] = c[1]; ton[p * 3 + 2] = c[2]; lum[p] = li;
    }
    function queueOmbre(q, x, y, z, sx, sy, sz) { var r = 1, t = 0.05, k, d; for (k = 0; k < 9; k++) { local(q, x + sx * t, y + sy * t, z + sz * t); if (loc[1] > 0.3) { d = Math.min(queue(loc[0], loc[1], loc[2]), q.nue ? 9 : feuille(loc[0], loc[1], loc[2])); if (d < 0.004) return 0.12; r = Math.min(r, 12 * d / t); } else d = 0.1; t += Math.max(0.05, d); } return 0.12 + 0.88 * lisse(0, 1, r); }
    vue.clair = nb ? clair / nb : 0; return vue;
  };

  /* ---------- la couleur d'un point, selon la façon d'éclairer ----------
   * plat : pas de lumière du tout ; noire : l'ombre est du noir ; bleue : l'ombre est une couleur, prise au ciel */
  var CIEL = [0.36, 0.40, 0.78], SOLEIL = [1.0, 0.95, 0.85];
  P.couleur = function (v, p, mode, amb) {
    var c = [v.ton[p * 3], v.ton[p * 3 + 1], v.ton[p * 3 + 2]], l = v.lum[p], i = v.id[p]; if (mode === 'plat') return i === P.FOND ? c : c;
    if (mode === 'bleue') { var s = lisse(0.02, 0.7, l), o = [c[0] * 0.42 + CIEL[0] * 0.38, c[1] * 0.36 + CIEL[1] * 0.38, c[2] * 0.5 + CIEL[2] * 0.42], k = [c[0] * SOLEIL[0] * 1.16 + 0.05, c[1] * SOLEIL[1] * 1.16 + 0.05, c[2] * SOLEIL[2] * 1.1 + 0.03]; if (i === P.FOND) return mele(c, CIEL, 0.12); c = mele(o, k, s); return [c[0] + v.eclat[p] * 0.7, c[1] + v.eclat[p] * 0.7, c[2] + v.eclat[p] * 0.6]; }
    amb = amb === undefined ? 0.17 : amb; l = amb + (1.12 - amb) * l; return [c[0] * l + v.eclat[p] * 0.8, c[1] * l + v.eclat[p] * 0.78, c[2] * l * 0.97 + v.eclat[p] * 0.7];
  };
  P.image = function (v, mode, amb, change) {      // les octets d'une image, rouge vert bleu opacité
    var n = v.l * v.h, d = new Uint8ClampedArray(n * 4), p, c; for (p = 0; p < n; p++) { c = P.couleur(v, p, mode, amb); if (change) c = change(c, v, p) || c; d[p * 4] = c[0] * 255; d[p * 4 + 1] = c[1] * 255; d[p * 4 + 2] = c[2] * 255; d[p * 4 + 3] = c[3] === undefined ? 255 : c[3] * 255; } return d;
  };
  P.en = function (v, x, y) { return borne(Math.floor(y / P.H * v.h), 0, v.h - 1) * v.l + borne(Math.floor(x / P.L * v.l), 0, v.l - 1); };
  // le contour : là où l'on change de chose
  P.contour = function (v, ton, gros) {
    var l = v.l, h = v.h, d = new Uint8ClampedArray(l * h * 4), x, y, p, g = gros || 1, a, b; for (y = 0; y < h; y++) for (x = 0; x < l; x++) { p = y * l + x; a = v.id[p]; b = false; for (var j = -g; j <= g && !b; j++) for (var i = -g; i <= g; i++) { if (i * i + j * j > g * g + 0.5 || x + i < 0 || y + j < 0 || x + i >= l || y + j >= h) continue; var q = v.id[p + j * l + i]; if (q !== a && (q > 1 || a > 1)) { b = true; break; } } if (b) { d[p * 4] = ton[0] * 255; d[p * 4 + 1] = ton[1] * 255; d[p * 4 + 2] = ton[2] * 255; d[p * 4 + 3] = 255; } } return d;
  };

  /* ---------- les touches : des petits coups de pinceau, chacun d'une seule couleur, un peu à côté de la vraie, mais juste en moyenne ---------- */
  P.touches = function (v, o) {
    var A2 = P.alea(o.graine || 5), pas = o.pas || 9, out = [], x, y; for (y = pas / 2; y < P.H + pas; y += pas * 0.8) for (x = pas / 2; x < P.L + pas; x += pas) {
      var X = x + (A2() - 0.5) * pas, Y = y + (A2() - 0.5) * pas, p = P.en(v, X, Y), c = P.couleur(v, p, o.mode || 'bleue'), i = v.id[p], e = o.ecart === undefined ? 0.16 : o.ecart, t = A2() - 0.5, u = A2() - 0.5, k = A2() - 0.5, gros = i > 1 ? 0.72 : 1.15;
      out.push({ x: X, y: Y, a: v.pente[p] + (i > 1 ? 0 : 0.18 * Math.sin(X * 0.05)) + (A2() - 0.5) * 0.7, l: pas * gros * (1.5 + A2() * 0.8), e: pas * gros * (0.62 + A2() * 0.3), c: [c[0] + e * (t + k * 0.6), c[1] + e * (u * 0.8 + k * 0.6), c[2] + e * (-t * 1.3 + k * 0.5)], id: i, lum: v.lum[p], p: p }); } return out;
  };
  if (typeof module === 'object' && module.exports) module.exports = P; else racine.Pomme = P;
})(typeof window === 'undefined' ? this : window);
