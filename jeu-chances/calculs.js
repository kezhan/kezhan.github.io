/* The sums of the goat's odds, without any drawing: every calculated number of the game comes from here (checked by outils/verifier.js). */
(function (racine) {
  'use strict';
  /* Chance that two of n people share a birthday. */
  function pareils(n) { var p = 1; for (var i = 0; i < n; i++) p *= (365 - i) / 365; return 1 - p; }
  /* Chance of a run of at least k equal sides in n tosses: a run of k−1 « same as before » among n−1 comparisons. */
  function suite(n, k) { var e = [1], i, j, f, fini = 0; for (j = 1; j < k - 1; j++) e.push(0); for (i = 0; i < n - 1; i++) { f = e.map(function () { return 0; }); for (j = 0; j < k - 1; j++) { f[0] += e[j] / 2; if (j + 1 < k - 1) f[j + 1] += e[j] / 2; else fini += e[j] / 2; } e = f; } return fini; }
  /* A test that misses nobody and rings wrongly for 5 healthy people in 100: among 1000 with m ill. */
  function test(m) { var faux = Math.round((1000 - m) * 0.05); return { vrais: m, faux: faux, part: m / (m + faux) }; }
  var GRILLES = 50 * 49 * 48 * 47 * 46 / 120 * 66;                           // five numbers of fifty, two stars of twelve
  function loto(ans) { return 1 - Math.pow(1 - 1 / GRILLES, ans * 52); }     // one line a week
  function portes(change, r) { r = r || Math.random; var prix = Math.floor(r() * 3), choix = Math.floor(r() * 3); return change ? prix !== choix : prix === choix; }
  function piece(n, r) { r = r || Math.random; var l = [], i; for (i = 0; i < n; i++) l.push(r() < 0.5 ? 0 : 1); return l; }
  function longue(l) { var b = 0, m = 1, deb = 0, i; for (i = 1; i <= l.length; i++) if (i === l.length || l[i] !== l[b]) { if (i - b > m) { m = i - b; deb = b; } b = i; } return { n: m, de: deb }; }
  /* Buses: gaps of ten minutes, always the same, or left to chance with the same average. Returns the times of passing up to « fin ». */
  function bus(hasard, fin, r) { r = r || Math.random; var l = [0], t = 0; while (t < fin) { t += hasard ? -10 * Math.log(1 - r()) : 10; l.push(t); } return l; }
  function attente(l, x) { for (var i = 0; i < l.length; i++) if (l[i] >= x) return l[i] - x; return 0; }
  /* The two clinics: [saved, treated] for the splinters, then for the broken legs. */
  var CLINIQUES = { grande: [[19, 20], [56, 80]], petite: [[72, 80], [10, 20]] };
  var K = { pareils: pareils, suite: suite, test: test, GRILLES: GRILLES, loto: loto, portes: portes, piece: piece, longue: longue, bus: bus, attente: attente, CLINIQUES: CLINIQUES };
  if (typeof module !== 'undefined' && module.exports) module.exports = K; else racine.Chances = K;
})(this);
