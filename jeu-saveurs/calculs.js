/* The sums of the octopus's kitchen, without any drawing: every calculated number of the game comes from here (checked by outils/verifier.js).
 * Temperatures in degrees Celsius, lengths in metres, times in seconds. */
(function (racine) {
  'use strict';
  /* Pressure of the standard atmosphere at an altitude (Pa), then the temperature at which water boils there (Antoine's law). */
  function pression(alt) { return 101325 * Math.pow(1 - 2.25577e-5 * alt, 5.25588); }
  function bout(alt) { return 1730.63 / (8.07131 - Math.log10(pression(alt) / 133.322)) - 233.426; }
  /* Degrees gained by water with g grams of salt in a litre: 0.512 a mole, and salt gives two particles. */
  function sel(g) { return 2 * 0.512 * g / 58.44; }
  /* A round potato, in N shells, in a medium at temperature T that gives heat with strength h (W/m²/K). */
  var DIFF = 1.4e-7, COND = 0.55, N = 20, EAU = 1500, FOUR = 12, CUIT = 90;
  function patate(rayon, T, h) { var t = [], i; for (i = 0; i < N; i++) t.push(20); return { R: rayon, T: T, h: h, t: t, s: 0, cuit: 0 }; }
  function chauffe(p, secondes) {
    var d = p.R / N, pas = Math.min(4, 0.12 * d * d / DIFF), n, i, a, q; if (secondes <= 0) return;
    for (n = Math.ceil(secondes / pas), pas = secondes / n; n--;) {
      q = p.t.slice(); for (i = 0; i < N; i++) { var r0 = i * d, r1 = r0 + d, vol = (r1 * r1 * r1 - r0 * r0 * r0) / 3, f = 0; if (i) f += r0 * r0 * (q[i - 1] - q[i]) / d; if (i < N - 1) f += r1 * r1 * (q[i + 1] - q[i]) / d; else { a = 1 / (1 / p.h + d / 2 / COND); f += r1 * r1 * a * (p.T - q[i]) / COND; } p.t[i] = q[i] + DIFF * pas * f / vol; }
      p.s += pas; if (!p.cuit && p.t[0] >= CUIT) p.cuit = p.s;
    }
  }
  function duree(rayon, T, h) { var p = patate(rayon, T, h); while (!p.cuit && p.s < 60000) chauffe(p, 5); return p.cuit; }
  /* Mayonnaise: oil the water present can hold, in cl. The yolk alone holds 25, each spoonful of water 25 more. */
  function tient(cuilleres) { return 25 * (1 + cuilleres); }
  var K = { pression: pression, bout: bout, sel: sel, patate: patate, chauffe: chauffe, duree: duree, tient: tient, EAU: EAU, FOUR: FOUR, CUIT: CUIT, N: N };
  if (typeof module !== 'undefined' && module.exports) module.exports = K; else racine.Cuisine = K;
})(this);
