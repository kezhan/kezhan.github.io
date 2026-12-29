/* The physics of the quantum café, without any drawing: every number of the game comes from here (checked by outils/verifier.js).
 * Lengths are in the units said by each function; h (chance) is a function that returns a number between 0 and 1, Math.random by default. */
(function (racine) {
  'use strict';
  var PI = Math.PI, sin = Math.sin, cos = Math.cos;
  function sinc(x) { return Math.abs(x) < 1e-9 ? 1 : sin(x) / x; }
  /* Two slits, screen from -1 to 1. savoir: how much the detector knows about the path, 0 to 1. The contrast of the stripes is then √(1 − savoir²). */
  function contraste(savoir) { return Math.sqrt(Math.max(0, 1 - savoir * savoir)); }
  function deuxFentes(x, savoir) { var e = sinc(2.6 * x); return e * e * (1 + contraste(savoir || 0) * cos(26 * x)) / 2; }
  /* One slit of width a (1 to 10, in wavelengths × 10): the narrower the slit, the wider the spot. */
  function uneFente(x, a) { var s = sinc(PI * a * x); return s * s; }
  function tire(f, h) { h = h || Math.random; for (;;) { var x = h() * 2 - 1; if (h() < f(x)) return x; } }
  /* Polarising glasses, angles in degrees. Ordinary light: the first glass lets half through, then Malus' law: cos² of the angle between two glasses. */
  function lunettes(angles) { var p = 0.5, i, c; for (i = 1; i < angles.length; i++) { c = cos((angles[i] - angles[i - 1]) * PI / 180); p *= c * c; } return angles.length ? p : 1; }
  /* An electron of energy E (eV) meets a wall of height V (eV) and thickness a (nm): the exact chance to be found on the other side. */
  var KAPPA = Math.sqrt(2 * 9.1093837e-31 * 1.602176634e-19) / 1.054571817e-34 * 1e-9;      // for one electronvolt, in 1/nm
  function tunnel(a, E, V) { E = E || 1; V = V || 2; var s = Math.sinh(KAPPA * Math.sqrt(V - E) * a); return 1 / (1 + V * V * s * s / (4 * E * (V - E))); }
  function sur(n, p, h) { h = h || Math.random; var k = 0, i; for (i = 0; i < n; i++) if (h() < p) k++; return k; }
  /* The soufflé in its box (Elitzur and Vaidman): two half-mirrors, two roads. Empty box: the clear bell always rings. Soufflé on one road: fallen 1/2, clear bell 1/4, deep bell 1/4. */
  function souffle(plein, h) { h = h || Math.random; if (!plein) return 'claire'; if (h() < 0.5) return 'tombe'; return h() < 0.5 ? 'claire' : 'grave'; }
  /* The two waiters (CHSH game): a = [answer to question 0, answer to question 1]. Same answer wanted, except when both get question 1. */
  function plan(a, b) { var g = 0, x, y; for (x = 0; x < 2; x++) for (y = 0; y < 2; y++) if ((a[x] !== b[y]) === (x === 1 && y === 1)) g++; return g / 4; }
  var JUMELLES = cos(PI / 8) * cos(PI / 8);
  /* The secret message (BB84), one compared sign with a spy who reads and sends again: wrong direction once in two, then wrong answer once in two. */
  function signe(espion, h) { h = h || Math.random; return !(espion && h() < 0.5 && h() < 0.5); }
  function attrape(n) { return 1 - Math.pow(0.75, n); }
  var P = { contraste: contraste, deuxFentes: deuxFentes, uneFente: uneFente, tire: tire, lunettes: lunettes, tunnel: tunnel, sur: sur, souffle: souffle, plan: plan, JUMELLES: JUMELLES, signe: signe, attrape: attrape };
  if (typeof module === 'object' && module.exports) module.exports = P; else racine.Quantique = P;
})(this);
