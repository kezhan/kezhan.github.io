/* Les calculs d'« Une ville est née ici » : des modèles tout simples, inventés pour comparer, et dits comme tels à l'enfant. Rien ici ne dessine ; verifier.js refait tout. */
(function (R) {
  'use strict';
  var P = { source: Math.random };
  P.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  P.entier = function (k) { return Math.floor(P.source() * k); };
  P.melange = function (l) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = P.entier(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
  // les maisons au bout de cent ans : trois au départ, et ce que chaque chose ajoute
  P.PLUS = { eau: 4, pont: 5, route: 3 };
  P.maisons = function (l) { return l.reduce(function (s, k) { return s + P.PLUS[k]; }, 3); };
  // les quatre endroits : l'eau est-elle près, l'endroit reste-t-il au sec quand la rivière déborde ?
  P.SITES = [{ id: 'butte', eau: 1, sec: 1, terre: 1 }, { id: 'bas', eau: 1, sec: 0, terre: 1 }, { id: 'rocher', eau: 0, sec: 1, terre: 0 }, { id: 'plateau', eau: 0, sec: 1, terre: 1 }];
  P.finale = function (s) { return !s.sec ? 1 : 2 + (s.eau ? 6 : 0) + (s.terre ? 4 : 0); };
  // au fil du siècle (k de 0 à 1) : en bas, tout pousse, puis la crue passe à la moitié
  P.site = function (i, k) { var s = P.SITES[i]; if (!s.sec) return k < 0.55 ? 1 + Math.round(k / 0.55 * 6) : 1; return Math.round(1 + (P.finale(s) - 1) * k); };
  // le carrefour : deux chemins, u et v voyageurs. 0 le croisement, 1 et 2 un chemin seul, 3 la forêt
  P.passants = function (i, u, v) { return [u + v, u, v, 0][i]; };
  // la marée : pleine mer à l'heure 0, basse mer 6 h plus tard, et ainsi de suite. De 0 (basse) à 1 (haute). On arrondit : 12 h au lieu de 12 h 25.
  P.maree = function (h) { return (1 + Math.cos(h / 12 * 2 * Math.PI)) / 2; };
  P.passe = function (h) { return P.maree(h) <= 0.07; };
  // l'eau monte au plus aussi haut que le réservoir (vases communicants). Hauteurs en mètres : la fermette, la maison, l'immeuble
  P.ROBINETS = [6, 14, 26];
  P.coule = function (h, i) { return h > P.ROBINETS[i]; };
  // le soleil d'hiver dans une vallée qui va d'est en ouest : de 9 h à 17 h, le soleil reste bas, au sud. Le versant tourné vers le nord n'en voit qu'un peu
  P.soleil = function (cote, h) { return cote === 0 ? h >= 9.5 && h <= 16.5 : h >= 12 && h <= 13; };
  P.heures = function (cote) { var n = 0, h; for (h = 9; h < 17; h += 0.5) if (P.soleil(cote, h + 0.25)) n += 0.5; return n; };
  P.TERRE = 13;      // en Lozère, sur 100 personnes qui travaillent, environ 13 sont agriculteurs ou ouvriers agricoles (Insee, 2019)
  R.Compte = P; if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : globalThis);
