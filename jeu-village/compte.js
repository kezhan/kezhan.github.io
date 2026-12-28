/* Les comptes du village : tirages, dépouillement, second tour, duels, pièces. Rien ici ne dessine ; verifier.js refait tout. */
(function (R) {
  'use strict';
  var P = { source: Math.random };
  P.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  P.entier = function (k) { return Math.floor(P.source() * k); };
  P.melange = function (l) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = P.entier(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
  P.somme = function (l) { return l.reduce(function (a, b) { return a + b; }, 0); };
  // les bulletins de l'urne : k choix, jamais d'égalité en tête
  P.bulletins = function (parts) { var o = P.melange(parts), l = []; o.forEach(function (k, i) { for (var j = 0; j < k; j++) l.push(i); }); return P.melange(l); };
  P.compter = function (l, k) { var c = [], i; for (i = 0; i < k; i++) c.push(0); l.forEach(function (v) { if (v >= 0) c[v]++; }); return c; };
  P.gagnant = function (c) { var m = Math.max.apply(null, c); return c.filter(function (v) { return v === m; }).length === 1 ? c.indexOf(m) : -1; };
  // neuf habitants rangent trois sorties : 0 piscine, 1 cinéma, 2 forêt
  P.VOIX = [[0, 2, 1], [0, 2, 1], [0, 2, 1], [0, 2, 1], [1, 2, 0], [1, 2, 0], [1, 2, 0], [2, 1, 0], [2, 1, 0]];
  P.QUI = ['souris', 'canard', 'grenouille', 'poule', 'chat', 'renard', 'lapin', 'ours', 'loup'];
  P.premier = function (v) { return P.compter(v.map(function (q) { return q[0]; }), 3); };
  // sans la sortie s, chacun passe à la suivante sur sa liste
  P.sans = function (v, s) { return P.compter(v.map(function (q) { return q.filter(function (y) { return y !== s; })[0]; }), 3); };
  P.duel = function (v, a, b) { return P.sans(v, 3 - a - b); };
  R.Compte = P; if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : globalThis);
