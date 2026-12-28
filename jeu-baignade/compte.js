/* Les calculs de « L'eau sans danger » : des modèles tout simples, inventés pour montrer un effet, et dits comme tels à l'enfant. Rien ici ne dessine ; verifier.js refait tout. */
(function (R) {
  'use strict';
  var P = { source: Math.random };
  P.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  P.entier = function (k) { return Math.floor(P.source() * k); };
  P.melange = function (l) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = P.entier(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
  // la plage vue d'en haut : le sable est en bas, le large en haut. Les vagues poussent vers le sable (+), sauf dans le passage, où l'eau repart (-), de moins en moins vite vers le large
  P.PASSAGE = [150, 210];
  P.eau = function (x, y) { if (x <= P.PASSAGE[0] || x >= P.PASSAGE[1]) return 20; return y < 40 ? 0 : -46 * Math.min(1, (y - 40) / 90); };
  P.BORD = 196; P.DEPARTS = [[76, 128], [180, 168], [284, 128]];
  // où est un objet qui flotte, t secondes après ; nage : la vitesse de quelqu'un qui nage vers le sable (0 : il flotte)
  P.derive = function (x, y, t, nage) { var d = 0.05, i, n = Math.round(t / d); for (i = 0; i < n; i++) y = Math.max(30, Math.min(P.BORD, y + (P.eau(x, y) + (nage || 0)) * d)); return y; };
  P.DUREE = 8;
  // celui qui nage contre le courant avance aussi vite que le courant recule : il reste sur place, et sa force baisse. Celui qui flotte la garde presque toute.
  P.NAGE = 46;
  P.force = function (nage, t) { return Math.max(0, 1 - (nage ? 0.115 : 0.02) * t); };
  // la rivière vue d'en haut : l'eau va vers la droite ; près du bord elle traîne, au milieu elle file, et près du barrage elle accélère encore
  P.riviere = function (ligne, x) { return (ligne === 0 ? 11 : 42) + (ligne === 1 && x > 150 ? (x - 150) * 0.55 : 0); };
  P.feuille = function (ligne, t) { var x = 40, d = 0.05, i, n = Math.round(t / d); for (i = 0; i < n; i++) x = Math.min(244, x + P.riviere(ligne, x) * d); return x; };
  // la pâte à modeler : la même quantité (une balance l'équilibre), deux formes. Ce qui compte : l'eau que l'on peut pousser. Une boule de 40 ml pèse 60 g ; la même pâte en barque peut pousser jusqu'à 130 ml
  P.PATE = { poids: 60, boule: 40, barque: 130 };
  P.flotte = function (forme) { return P.PATE[forme] >= P.PATE.poids; };
  // les numéros du téléphone : ce que le jeu accepte au bord de la mer, et ce que sont les autres
  P.NUMEROS = { 112: 'bon', 196: 'bon', 15: 'autre', 18: 'autre' };
  P.appel = function (n) { return P.NUMEROS[n] || (n.length < 3 ? '' : 'non'); };
  R.Compte = P; if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : globalThis);
