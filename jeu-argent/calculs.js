/* The sums of the magpie's counter, without any drawing: every number of the game comes from here (checked by outils/verifier.js).
 * Rates are yearly: 0.05 is 5 % a year. h (chance) returns a number between 0 and 1, Math.random by default. */
(function (racine) {
  'use strict';
  var pow = Math.pow;
  /* A sum left alone for n years, its interest earning interest too; then the same with interest on the first sum only. */
  function boule(c, t, n) { return c * pow(1 + t, n); }
  function droite(c, t, n) { return c * (1 + t * n); }
  /* What a sum kept in cash still buys after n years of rising prices, in today's money. */
  function matelas(c, t, n) { return c / pow(1 + t, n); }
  /* A debt d paid back p a month. The month's interest is a twelfth of the yearly rate. Never ends if p does not even cover the interest. */
  function interetDuMois(d, t) { return d * t / 12; }
  function dette(d, t, p) {
    var mois = 0, paye = 0, l = [d], i, v;
    if (p <= interetDuMois(d, t)) return { mois: Infinity, paye: Infinity, soldes: l };
    while (d > 0.005 && mois < 2000) { i = interetDuMois(d, t); v = Math.min(p, d + i); d = d + i - v; paye += v; mois++; l.push(d); }
    return { mois: mois, paye: paye, soldes: l };
  }
  /* A house loan with equal monthly payments. */
  function pret(c, t, ans) { var i = t / 12, n = ans * 12, m = c * i / (1 - pow(1 + i, -n)); return { mois: m, tout: m * n, interets: m * n - c }; }
  /* Share of the gain eaten by a yearly fee. */
  function mange(t, frais, ans) { var plein = pow(1 + t, ans) - 1, reste = pow(1 + t - frais, ans) - 1; return 1 - reste / plein; }
  /* Falls by b, then rises by m. And the rise needed to come back. */
  function yoyo(b, m) { return (1 - b) * (1 + m); }
  function remonter(b) { return b / (1 - b); }
  /* One player at the roulette, always on red (18 pockets out of 37), doubling after each loss, 127 in the pocket: seven losses in a row and there is nothing left to double with. */
  function joueur() { return { mise: 1, suite: 0, ruine: false }; }
  function tour(j, h) { if (j.ruine) return; if ((h || Math.random)() < 18 / 37) { j.suite = 0; j.mise = 1; } else { j.suite++; j.mise *= 2; if (j.suite === 7) j.ruine = true; } }
  /* Members of a club where everyone must bring in six more, when it has n floors under the founder. */
  function club(n) { return (pow(6, n + 1) - 1) / 5; }
  function etage(n) { return pow(6, n); }
  var A = { boule: boule, droite: droite, matelas: matelas, interetDuMois: interetDuMois, dette: dette, pret: pret, mange: mange, yoyo: yoyo, remonter: remonter, joueur: joueur, tour: tour, club: club, etage: etage };
  if (typeof module !== 'undefined' && module.exports) module.exports = A; else racine.Argent = A;
})(this);
