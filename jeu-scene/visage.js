/* Un visage de pierre, en relief : pour chaque point, sa hauteur. La lampe tourne, et l'on calcule pour de vrai où la lumière arrive, où elle glisse, et quelles bosses font de l'ombre sur les autres.
 * Buste(l, h) rend un objet ; .eclaire(x, y, z) peint la pierre éclairée par une lampe dans cette direction (x : droite, y : haut, z : vers nous) et rend une petite toile. */
(function (R) {
  'use strict';
  var exp = Math.exp, max = Math.max, min = Math.min, abs = Math.abs, sqrt = Math.sqrt; function bosse(u, v, a, b, c, d) { var x = (u - a) / c, y = (v - b) / d; return exp(-x * x - y * y); } function pas(a, b, x) { x = max(0, min(1, (x - a) / (b - a))); return x * x * (3 - 2 * x); }
  function relief(u, v) {      // u : de -1.1 à 1.1, v : de -1.6 (les épaules) à 1.25 (le haut du crâne)
    var a = abs(u), w = v > 0 ? 0.8 : 0.8 - 0.2 * pas(0.1, 1, -v), hv = v > 0 ? v / 1.16 : v / 1.03, q = 1 - (u / w) * (u / w) - hv * hv * (v < 0 ? hv * hv * 0.4 + 0.6 : 1), z = -9;
    if (q > 0) {
      z = 0.92 * Math.pow(q, 0.44); z += 0.07 * bosse(a, v, 0.25, 0.27, 0.24, 0.075) + 0.03 * bosse(u, v, 0, 0.55, 0.5, 0.25); z -= 0.15 * bosse(a, v, 0.29, 0.1, 0.16, 0.095); z += 0.085 * bosse(a, v, 0.29, 0.085, 0.115, 0.065); z += 0.02 * bosse(a, v, 0.29, 0.155 - 0.4 * (a - 0.29) * (a - 0.29), 0.13, 0.018) - 0.018 * bosse(a, v, 0.29, 0.045 + 0.5 * (a - 0.29) * (a - 0.29), 0.12, 0.014) - 0.022 * bosse(a, v, 0.29, 0.088, 0.034, 0.03);
      var nv = pas(0.26, -0.24, v), dn = v > -0.27 && v < 0.35 ? 1 : v >= 0.35 ? exp(-(v - 0.35) * (v - 0.35) / 0.01) : exp(-(v + 0.27) * (v + 0.27) / 0.0016), ln = 0.05 + 0.055 * nv; z += (0.055 + 0.2 * nv) * exp(-(u * u) / (ln * ln)) * dn; z += 0.075 * bosse(a, v, 0.115, -0.225, 0.05, 0.055) - 0.05 * bosse(a, v, 0.055, -0.285, 0.03, 0.02);
      z += 0.035 * bosse(u, v, 0, -0.5, 0.3, 0.14); z += 0.045 * bosse(u, v, 0, -0.44 + 0.02 * bosse(u, 0, 0, 0, 0.04, 1) * -1, 0.19, 0.03) + 0.055 * bosse(u, v, 0, -0.545, 0.16, 0.036) - 0.05 * bosse(u, v, 0, -0.49 - 0.02 * bosse(a, 0, 0.1, 0, 0.08, 1), 0.2, 0.013) - 0.012 * bosse(u, v, 0, -0.35, 0.025, 0.06) - 0.035 * bosse(u, v, 0, -0.64, 0.15, 0.035) + 0.075 * bosse(u, v, 0, -0.8, 0.17, 0.11); z += 0.045 * bosse(a, v, 0.43, -0.1, 0.17, 0.15) - 0.03 * bosse(a, v, 0.4, -0.42, 0.13, 0.2) - 0.022 * bosse(a, v, 0.2 + 0.13 * -(v + 0.3), -0.33, 0.028, 0.12);
      var ch = 0.62 - 0.36 * pas(0.3, 0.72, a) + 0.03 * Math.cos(u * 9), c = pas(ch, ch + 0.07, v) * (a < 0.8 ? 1 : 0); if (a > 0.56) c = max(c, pas(0.6, 0.66, a) * pas(-0.12, 0.0, v)); if (c > 0) { var m = Math.sin(u * 21 + Math.sin(v * 17) * 1.4) * Math.sin(v * 19 + Math.sin(u * 13) * 1.5); z += c * (0.07 + 0.035 * m); }
    }
    var or = 1 - Math.pow((a - 0.83) / 0.075, 2) - Math.pow((v - 0.02 - (a - 0.83) * 0.7) / 0.2, 2); if (or > 0) z = max(z, 0.12 + 0.13 * sqrt(or) - 0.07 * bosse(a, v, 0.82, 0.02, 0.03, 0.09)); var co = 1 - (u / 0.4) * (u / 0.4); if (v < -0.55 && co > 0) z = max(z, -0.12 + 0.44 * sqrt(co) + 0.03 * bosse(a, v, 0.16 + 0.12 * (-1.3 - v), -1.1, 0.05, 0.3)); var ep = 1 - Math.pow((v + 2.3) / (1.08 - 0.42 * pas(0.2, 1.1, a)), 2) - (u / 1.5) * (u / 1.5) * 0.6; if (v < -1.12 && ep > 0) z = max(z, -0.2 + 0.5 * sqrt(ep)); return z;
  }
  R.Buste = function (L, H) {
    var n = L * H, Z = new Float32Array(n), N = new Float32Array(n * 3), O = new Float32Array(n), k = 2.85 / H, i, x, y, c = document.createElement('canvas'), g, d; c.width = L; c.height = H; g = c.getContext('2d'); d = g.createImageData(L, H);
    for (y = 0; y < H; y++) for (x = 0; x < L; x++) Z[y * L + x] = relief((x - L / 2 + 0.5) * k, 1.25 - (y + 0.5) * k);
    for (y = 1; y < H - 1; y++) for (x = 1; x < L - 1; x++) { i = y * L + x; if (Z[i] < -5) continue; var a = Z[i - 1] < -5 ? Z[i] - 0.09 : Z[i - 1], b = Z[i + 1] < -5 ? Z[i] - 0.09 : Z[i + 1], e = Z[i - L] < -5 ? Z[i] - 0.09 : Z[i - L], f = Z[i + L] < -5 ? Z[i] - 0.09 : Z[i + L], nx = (a - b) / (2 * k), ny = (f - e) / (2 * k), m = 1 / sqrt(nx * nx + ny * ny + 1); N[i * 3] = nx * m; N[i * 3 + 1] = ny * m; N[i * 3 + 2] = m; }
    // les creux reçoivent moins de lumière de la pièce
    var r = max(2, Math.round(0.07 / k)); for (y = r; y < H - r; y++) for (x = r; x < L - r; x++) { i = y * L + x; if (Z[i] < -5) continue; var s = 0; [[r, 0], [-r, 0], [0, r], [0, -r], [r, r], [-r, r], [r, -r], [-r, -r]].forEach(function (q) { s += max(-0.12, Z[i + q[0] + q[1] * L] - Z[i]); }); O[i] = max(0.25, min(1.12, 1 - s * 1.1)); }
    c.eclaire = function (lx, ly, lz) {
      var m = 1 / sqrt(lx * lx + ly * ly + lz * lz), p = d.data, t = Math.max(1.6, 0.035 / k), h, dx, dy, dz; lx *= m; ly *= m; lz *= m; h = sqrt(lx * lx + ly * ly) || 1e-4; dx = lx / h * t; dy = -ly / h * t; dz = lz / h * t * k;
      for (i = 0; i < n; i++) { var j = i * 4, z = Z[i]; if (z < -5) { p[j + 3] = 0; continue; } var dot = N[i * 3] * lx + N[i * 3 + 1] * ly + N[i * 3 + 2] * lz, om = 1; if (dot > 0 && h > 0.05) { var X = i % L + 0.5 + dx * 1.5, Y = (i / L | 0) + 0.5 + dy * 1.5, q = z + dz * 1.5 + 0.012, s = 0, u = 0; while (s < 34 && X > 0 && X < L && Y > 0 && Y < H && q < 1.35) { var o = Z[(Y | 0) * L + (X | 0)] - q; if (o > u) u = o; X += dx; Y += dy; q += dz; s++; } om = max(0, 1 - u * 26); }
        var dif = max(0, dot) * om, sp = Math.pow(max(0, (N[i * 3] * lx + N[i * 3 + 1] * ly + N[i * 3 + 2] * (lz + 1)) / sqrt(2 + 2 * lz + 1e-3)), 18) * om * 0.14, am = 0.055 * O[i], v = dif * 1.02 * (0.55 + 0.45 * O[i]) + sp; p[j] = 255 * Math.pow(min(1, am * 0.8 + v), 0.62); p[j + 1] = 255 * Math.pow(min(1, am * 0.8 + v * 0.86), 0.64); p[j + 2] = 255 * Math.pow(min(1, am * 1.35 + v * 0.66), 0.68); p[j + 3] = 255; }
      g.putImageData(d, 0, 0); return c;
    }; return c;
  };
})(window);
