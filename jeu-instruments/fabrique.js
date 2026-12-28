/* La fabrique des cordes : le son d'une corde, calculé. Ni page, ni navigateur : le vérificateur et l'oreille (outils/ecouter-cordes.js) s'en servent aussi.
 * Trois gestes. Pincée : un grain de bruit tourne en rond et s'adoucit à chaque tour (Karplus et Strong, 1983). Frottée : l'archet accroche et lâche la corde à chaque tour, ce qui fait une onde en dents de scie (Helmholtz) ;
 * elle est rendue en boucle, sans couture. Frappée : des sons purs, un peu trop hauts parce que la corde est raide, qui s'éteignent chacun à leur vitesse.
 * Puis la caisse : quelques résonances [hertz, finesse, force] ajoutées au son de la corde. « sec » : ce qui passe sans la caisse. Les réglages sont faits à l'oreille du calcul ; ce sont des sons de synthèse, et la page le dit. */
(function (racine) {
  'use strict';
  var F = {}, TAU = Math.PI * 2;
  F.hz = function (m) { return 440 * Math.pow(2, (m - 69) / 12); };
  F.VOIX = {
    violon: { geste: 'frotter', caisse: [[275, 9, 1.3], [460, 9, 1.5], [540, 10, 1.1], [1000, 4, 0.8], [2500, 2.2, 1.6]], sec: 0.35, vib: 0.0045, souffle: 0.02, pente: 1, v: 0.5 },
    violoncelle: { geste: 'frotter', caisse: [[104, 7, 1.4], [185, 8, 1.5], [225, 8, 1], [600, 3, 0.9], [1500, 2, 0.8]], sec: 0.35, vib: 0.0035, souffle: 0.018, pente: 1.05, v: 0.62 },
    erhu: { geste: 'frotter', caisse: [[430, 6, 1], [780, 5, 2.1], [1250, 5, 1.7], [2900, 3, 1.3]], sec: 0.22, vib: 0.007, souffle: 0.03, pente: 0.9, v: 0.44 },
    morin: { geste: 'frotter', caisse: [[210, 5, 1.6], [330, 5, 1.5], [720, 3, 1.2], [1500, 2, 0.6]], sec: 0.3, vib: 0.003, souffle: 0.06, pente: 1.15, v: 0.58 },
    guitare: { geste: 'pincer', dure: 3.2, clair: 0.42, doux: 0.42, place: 0.24, caisse: [[102, 8, 1.4], [204, 9, 1.2], [390, 5, 0.6]], sec: 0.75, v: 0.8 },
    harpe: { geste: 'pincer', dure: 3.6, clair: 0.3, doux: 0.36, place: 0.42, caisse: [[160, 4, 0.7], [350, 3, 0.6]], sec: 0.85, v: 0.8 },
    kora: { geste: 'pincer', dure: 2.1, clair: 0.62, doux: 0.3, place: 0.14, caisse: [[135, 5, 1.2], [260, 5, 1.1], [900, 3, 0.7]], sec: 0.7, v: 0.78 },
    oud: { geste: 'pincer', dure: 1.7, clair: 0.5, doux: 0.46, place: 0.17, deux: 1.6, coup: 0.12, caisse: [[118, 5, 1.6], [230, 5, 1.3], [480, 4, 0.7]], sec: 0.65, v: 0.85 },
    guzheng: { geste: 'pincer', dure: 4.4, clair: 0.85, doux: 0.2, place: 0.11, coup: 0.05, caisse: [[190, 4, 0.7], [420, 3, 0.6], [1400, 2, 0.5]], sec: 0.85, v: 0.72 },
    sitar: { geste: 'pincer', jawari: true, dure: 3.4, v: 0.62 },
    berimbau: { geste: 'frapper', dure: 1.5, clair: 0.9, doux: 0.16, place: 0.2, coup: 0.3, caisse: [[200, 9, 2], [400, 8, 1], [800, 5, 0.5]], sec: 0.55, v: 0.82 },
    piano: { geste: 'frapper', marteau: true, v: 0.85 },
    jumelle: { geste: 'frotter', caisse: [[290, 6, 1], [600, 3, 0.8]], sec: 0.5, vib: 0, souffle: 0, pente: 1.5, v: 0.4 },      // deux cordes jumelles, sans vibrato : les battements s'entendent seuls
    // l'atelier : une corde seule sur un cadre, presque muette ; la même sur une petite caisse, puis sur une grande
    nue: { geste: 'pincer', dure: 4, clair: 0.4, doux: 0.35, place: 0.25, maigre: 380, caisse: [], sec: 1, v: 0.16 },
    petite: { geste: 'pincer', dure: 2.6, clair: 0.42, doux: 0.4, place: 0.25, caisse: [[290, 7, 1.7], [480, 7, 1.4], [1000, 3, 0.6]], sec: 0.5, v: 0.72 },
    grande: { geste: 'pincer', dure: 2.9, clair: 0.42, doux: 0.44, place: 0.25, caisse: [[98, 6, 2.4], [190, 7, 1.8], [400, 4, 0.7]], sec: 0.6, v: 0.86 }
  };
  function hasard(x) { return function () { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; return x / 1073741824 - 1; }; }
  // le sommet à v, un départ de deux millièmes de seconde, une fin en pente : jamais de clic
  function fini(d, sr, v) { var i, m = 0, n = d.length, q = Math.min(n >> 1, sr * 0.08 | 0), a = Math.min(n, sr * 0.002 | 0), s = 0; for (i = 0; i < n; i++) s += d[i]; s /= n; for (i = 0; i < n; i++) { d[i] -= s; m = Math.max(m, Math.abs(d[i])); } for (i = 0; i < n; i++) d[i] = d[i] / (m || 1) * v * (i < a ? i / a : 1) * (n - i <= q ? (n - i - 1) / q : 1); return d; }
  // un résonateur : passe-bande à gain 1 sur sa fréquence. tours = 2 pour une boucle : le premier tour ne sert qu'à le mettre en marche
  function resonner(x, y, sr, r, tours) { var w = TAU * r[0] / sr, al = Math.sin(w) / (2 * r[1]), a0 = 1 + al, b0 = al / a0 * r[2], a1 = -2 * Math.cos(w) / a0, a2 = (1 - al) / a0, x1 = 0, x2 = 0, y1 = 0, y2 = 0, n = x.length, i, k, z; for (k = 0; k < tours; k++) for (i = 0; i < n; i++) { z = b0 * (x[i] - x2) - a1 * y1 - a2 * y2; x2 = x1; x1 = x[i]; y2 = y1; y1 = z; if (k === tours - 1) y[i] += z; } }
  function caisse(x, sr, v, tours) { if (!v.caisse) return x; var y = new Float32Array(x.length), i; for (i = 0; i < x.length; i++) y[i] = x[i] * v.sec; v.caisse.forEach(function (r) { resonner(x, y, sr, r, tours || 1); }); return y; }
  // la corde pincée. place : où l'on pince (0,5 = au milieu) ; clair : ce que le doigt laisse d'aigus ; doux : ce que la corde en perd à chaque tour
  function pincee(sr, f, duree, v, place, graine) {
    var s = v.doux, per = sr / f, N = Math.floor(per - s - 0.15), d = per - s - N, a = (1 - d) / (1 + d), n = sr * duree | 0, o = new Float32Array(n), l = new Float32Array(N), r = hasard(graine || 4321), y = 0, m = 0, i, k = 0, av = 0, px = 0, py = 0, t60 = v.dure * Math.sqrt(220 / f), perte = Math.pow(10, -3 / (f * t60)), clair = Math.min(0.95, v.clair * Math.pow(f / 220, 0.25));
    for (i = 0; i < 40 + N; i++) { y += clair * (r() - y); if (i >= 40) l[i - 40] = y; } var g = l.slice(), z = Math.max(1, Math.round(N * (place || v.place))); for (i = 0; i < N; i++) { l[i] -= g[(i + z) % N]; m += l[i] / N; } for (i = 0; i < N; i++) l[i] -= m;
    for (i = 0; i < n; i++) { var x = l[k], q = ((1 - s) * x + s * av) * perte, w; av = x; w = a * q + px - a * py; px = q; py = w; l[k] = w; o[i] = x; if (++k === N) k = 0; }
    return o;
  }
  function coup(d, sr, force) { var r = hasard(77), n = Math.min(d.length, sr * 0.018 | 0), y = 0, m = 0, i; for (i = 0; i < Math.min(d.length, 4000); i++) m = Math.max(m, Math.abs(d[i])); for (i = 0; i < n; i++) { y += 0.4 * (r() - y); d[i] += y * force * m * 2 * Math.pow(1 - i / n, 2) * Math.min(1, i / 60); } return d; }
  // des sons purs : [rapport, force, durée pour s'éteindre, temps pour s'allumer]
  function purs(sr, f, l, duree) { var n = sr * duree | 0, d = new Float32Array(n); l.forEach(function (p) { if (f * p[0] > sr * 0.42) return; var w = TAU * f * p[0] / sr, c = 2 * Math.cos(w), a = 0, b = Math.sin(w), k = Math.exp(-6.9 / (p[2] * sr)), h = p[3] ? Math.exp(-1 / (p[3] * sr)) : 0, e = p[1], u = 1, i, x; for (i = 0; i < n; i++) { u *= h; d[i] += a * e * (1 - u); e *= k; x = c * b - a; a = b; b = x; } }); return d; }
  // le pont plat du sitar : la corde le frôle, et les sons cachés s'allument l'un après l'autre ; derrière, les cordes d'en dessous répondent
  function jawari(sr, f, v) { var l = [], k, t = v.dure * Math.sqrt(220 / f); for (k = 1; k <= 22; k++) l.push([k, Math.pow(k, -0.62) * (0.75 + 0.5 * Math.cos(k * 0.9)), t / (0.8 + 0.09 * k), 0.004 + 0.009 * k]); l.push([2.0008, 0.12, t * 1.6, 0.5], [3.001, 0.08, t * 1.5, 0.6]); return coup(purs(sr, f, l, Math.min(3.6, t)), sr, 0.12); }
  function piano(sr, f) { var m = 69 + 12 * Math.log(f / 440) / Math.LN2, t = Math.max(0.9, 3.6 - (m - 36) * 0.035), c = 1.25 + (m - 36) * 0.012, raide = 0.00012 * Math.pow(2, (m - 48) / 18), l = [], k; for (k = 1; k <= 14; k++) l.push([k * Math.sqrt(1 + raide * k * k), Math.pow(k, -c) * (k % 7 ? 1 : 0.3), t / (0.6 + 0.4 * k)]); return coup(purs(sr, f, l, t), sr, 0.16); }
  /* F.note(sr, nom, f, place) : une note pincée ou frappée, de sommet v. */
  F.note = function (sr, nom, f, place) {
    var v = F.VOIX[nom], d; if (v.marteau) return fini(piano(sr, f), sr, v.v); if (v.jawari) return fini(jawari(sr, f, v), sr, v.v);
    if (v.geste === 'frotter') v = { dure: 0.7, clair: 0.5, doux: 0.5, place: 0.2, caisse: v.caisse, sec: 0.6, v: 0.6 };      // un violon se pince aussi : pizzicato
    var duree = Math.min(4.2, v.dure * Math.sqrt(220 / f) * 1.05); d = pincee(sr, f, duree, v, place);
    if (v.deux) { var e = pincee(sr, f * Math.pow(2, v.deux / 1200), duree, v, place, 987), g = Math.round(sr * 0.006), i; for (i = g; i < d.length; i++) d[i] = 0.6 * d[i] + 0.4 * e[i - g]; }      // deux cordes jumelles, touchées l'une juste après l'autre
    if (v.maigre) { var y = 0, w = Math.exp(-TAU * v.maigre / sr), j; for (j = 0; j < d.length; j++) { y = (1 - w) * d[j] + w * y; d[j] -= y; } }      // sans caisse, l'air s'échappe autour du fil : les graves se perdent
    d = caisse(d, sr, v); if (v.coup) coup(d, sr, v.coup); return fini(d, sr, v.v);
  };
  /* F.boucle(sr, nom, f) : une note frottée, environ une seconde et demie, qui se répète sans couture. La boucle contient un nombre entier de tours : la hauteur est donc ajustée de moins d'un centième de demi-ton. */
  F.boucle = function (sr, nom, f) {
    var v = F.VOIX[nom], tours = Math.round(1.5 * f), n = Math.round(tours * sr / f), T = 4096, t = new Float32Array(T + 1), o = new Float32Array(n), i, k, K = Math.min(40, Math.floor(9000 / f));
    for (k = 1; k <= K; k++) { var a = Math.pow(k, -v.pente) * Math.min(1, (K + 1 - k) / 4) * (k % 5 ? 1 : 0.55); for (i = 0; i <= T; i++) t[i] += a * Math.sin(TAU * k * i / T); }      // l'archet près du chevalet, au cinquième de la corde : un son caché sur cinq faiblit
    for (i = 0; i < n; i++) { var u = TAU * 8 * i / n, p = tours * i / n + v.vib * tours / 8 / TAU * (1 - Math.cos(u)), x = (p - Math.floor(p)) * T, j = x | 0; o[i] = (t[j] + (t[j + 1] - t[j]) * (x - j)) * (1 + (v.vib ? 0.06 : 0) * Math.sin(u)); }      // huit balancements du doigt : le vibrato
    var r = hasard(99), b = new Float32Array(n), y = 0, z = 0; for (i = 0; i < n; i++) b[i] = r(); for (k = 0; k < 2; k++) for (i = 0; i < n; i++) { y += 0.35 * (b[i] - y); z += 0.05 * (y - z); if (k) o[i] += (y - z) * v.souffle * 9; }      // les crins
    o = caisse(o, sr, v, 2); var m = 0, s = 0; for (i = 0; i < n; i++) s += o[i] / n; for (i = 0; i < n; i++) { o[i] -= s; m = Math.max(m, Math.abs(o[i])); } for (i = 0; i < n; i++) o[i] *= v.v / m; return o;
  };
  // le berimbau dont la pierre frôle le fil : un grésillement court
  F.tch = function (sr) { var d = pincee(sr, 233, 0.16, { dure: 0.08, clair: 0.95, doux: 0.1, place: 0.1 }), r = hasard(5), y = 0, i; for (i = 0; i < d.length; i++) { y += 0.5 * (r() - y); d[i] = d[i] * 0.8 + (r() - y) * 0.35 * Math.exp(-i / sr * 45); } return fini(caisse(d, sr, { sec: 0.7, caisse: [[1800, 2, 0.8]] }), sr, 0.5); };
  /* La loi de la corde (Mersenne, 1636) : f = racine(T / m) / 2L. L en mètres, T en newtons, d le diamètre en millimètres, rho la masse d'un mètre cube. */
  F.corde = function (L, T, d, rho) { return Math.sqrt(T / (rho * Math.PI * d * d / 4 * 1e-6)) / (2 * L); };
  if (typeof module === 'object' && module.exports) module.exports = F; else racine.Fabrique = F;
})(typeof window !== 'undefined' ? window : this);
