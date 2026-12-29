/* The numbers of the dormouse's hotel, without any drawing (checked by outils/verifier.js). Sources: outils-jeux/sources.md. */
(function (racine) {
  'use strict';
  var DEMI = 5, HORLOGE = 24.18;                                    // hours: half-life of caffeine on average (1.5 to 9.5), period of the body clock (Czeisler, 1999)
  function cafe(h) { return Math.pow(0.5, h / DEMI); }
  function derive(jours) { return jours * (HORLOGE - 24); }         // hours of delay after some days without daylight
  /* A model night: [minutes, depth]. 0 awake, 1 dreams, 2 light, 3 deep. Five cycles, deep sleep first, dreams later. */
  var NUIT = [[10, 0], [15, 2], [40, 3], [15, 2], [10, 1], [25, 2], [30, 3], [20, 2], [15, 1], [2, 0], [40, 2], [12, 3], [20, 2], [24, 1], [3, 0], [62, 2], [28, 1], [3, 0], [50, 2], [36, 1], [20, 0]];
  function profondeur(min) { var t = 0; for (var i = 0; i < NUIT.length; i++) { t += NUIT[i][0]; if (min < t) return NUIT[i][1]; } return 0; }
  function total(k, a, b) { var t = 0, s = 0; NUIT.forEach(function (x) { var u = Math.max(a || 0, t), v = Math.min(b === undefined ? 1e9 : b, t + x[0]); if (x[1] === k && v > u) s += v - u; t += x[0]; }); return s; }
  var DUREE = NUIT.reduce(function (s, x) { return s + x[0]; }, 0);
  /* How one feels straight after a nap of m minutes, from −1 (in the fog) to 1 (fresh): the shape of Brooks and Lack's results, drawn, not measured. */
  function sieste(m) { return m < 10 ? 0.2 + 0.7 * (m - 5) / 5 : m <= 20 ? 0.9 - 0.25 * (m - 10) / 10 : m < 30 ? 0.65 - 1.25 * (m - 20) / 10 : -0.6; }
  /* Attention lost after n nights, 1 being the worst reached with six hours over fourteen nights: a straight line, as in the study; the feeling hardly moves. */
  function dette(n) { return n / 14; }
  function ressenti(n) { return 0.24 * (1 - Math.exp(-n / 2)); }
  /* Grams of alcohol per litre of blood that give about the same mistakes after h hours awake: 17 h → 0.5 ; 24 h → 1 (NIOSH). */
  function alcool(h) { return h < 17 ? 0 : 0.5 + 0.5 * (h - 17) / 7; }
  /* Seattle: school at 7:50, 6 h 50 of sleep ; at 8:45, 7 h 24 (medians). In minutes, for m minutes of delay. */
  function ecole(m) { return 410 + 34 * m / 55; }
  var MEMOIRE = [0.62, 0.28];                                       // size of the effect of a night without sleep, before and after learning (Newbury, 2021)
  var K = { DEMI: DEMI, HORLOGE: HORLOGE, cafe: cafe, derive: derive, NUIT: NUIT, DUREE: DUREE, profondeur: profondeur, total: total, sieste: sieste, dette: dette, ressenti: ressenti, alcool: alcool, ecole: ecole, MEMOIRE: MEMOIRE };
  if (typeof module !== 'undefined' && module.exports) module.exports = K; else racine.Sommeil = K;
})(this);
