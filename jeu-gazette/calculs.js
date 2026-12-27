/* La gazette des chiffres : ce qu'elle ajoute aux calculs de la foire (../jeu-foire/calculs.js : tirages, moyenne, médiane, binomiale, droite). Aucun dessin ici ; verifier.js refait tout dans node.
 * Règle d'or : un tirage est un vrai tirage, et une mesure de l'enfant n'est jamais corrigée. Ce qui est inventé est annoncé comme inventé. */
(function (R) {
  'use strict';
  var P = R.Calculs || require('../jeu-foire/calculs.js');

  /* ---------- récolter ---------- */
  P.COULEURS = ['rouge', 'bleu', 'jaune']; P.SORTES = ['feuille', 'bouton', 'coquillage'];
  function nets(l) { return new Set(l).size === l.length && Math.min.apply(null, l) >= 2; }      // des colonnes toutes différentes : « la plus nombreuse » a un sens
  P.effectifs = function (l, n) { return P.fois(n, function (k) { return P.compte(l, k); }); };
  P.tresor = function () { var l; do { l = P.fois(12, function () { return { c: P.entier(3), s: P.entier(3) }; }); } while (!nets(P.effectifs(l.map(function (o) { return o.c; }), 3)) || !nets(P.effectifs(l.map(function (o) { return o.s; }), 3))); return l; };
  P.visites = function () { var l; do { l = P.fois(15, function () { return P.entier(3); }); } while (!nets(P.effectifs(l, 3)) || Math.max.apply(null, P.effectifs(l, 3)) > 9); return l; };

  /* ---------- résumer ---------- */
  P.dessus = function (l, m) { return P.somme(l.map(function (v) { return Math.max(0, v - m); })); };      // ce qui dépasse du niveau m
  P.dessous = function (l, m) { return P.somme(l.map(function (v) { return Math.max(0, m - v); })); };     // ce qui manque : égal à ce qui dépasse, seulement à la moyenne
  P.etendue = function (l) { return Math.max.apply(null, l) - Math.min.apply(null, l); };

  /* ---------- démasquer ---------- */
  P.VENTES = [104, 100];
  P.paraitre = function (bas) { return (P.VENTES[0] - bas) / (P.VENTES[1] - bas); };                      // combien de fois la première barre paraît plus haute, si l'axe part de « bas »
  P.VISITEURS = P.fois(36, function (i) { return Math.round(60 + 2 * i + 26 * Math.sin(2 * Math.PI * (i + 1) / 12)); });      // trois ans, inventés : ça monte, avec un creux chaque année
  P.pente = function (d, n) { var l = P.VISITEURS.slice(d, d + n); return P.droite(l.map(function (v, i) { return [i, v]; })).a; };

  /* ---------- le hasard ---------- */
  P.frequences = function (l, f) { var k = 0; return l.map(function (v, i) { if (v === f) k++; return k / (i + 1); }); };      // après chaque lancer, la part de la face f
  P.commun = function (a, b) { var A = P.somme(a) || 1, B = P.somme(b) || 1; return P.somme(a.map(function (v, i) { return Math.min(v / A, b[i] / B); })); };      // la part commune à deux dessins : 1 s'ils ont la même forme
  P.tombe = function (n, p) { var k = 0, i; for (i = 0; i < n; i++) if (P.oui(p)) k++; return k; };

  /* ---------- enquêter ---------- */
  // le village inventé : 150 habitants près de la piscine (135 la veulent), 450 ailleurs (113) ; en tout 248 sur 600, 41 sur cent
  P.village = function () { return P.fois(600, function (i) { return { pres: i < 150, v: i < 150 ? (i < 135 ? 1 : 0) : (i < 263 ? 1 : 0) }; }); };
  P.sonder = function (v, k, ou) { var l = P.fois(v.length, function (i) { return i; }); if (ou) l = l.filter(function (i) { return v[i].pres; }); return P.poignee(l, k); };
  // 90 enfants inventés, trois classes : la classe fait grandir le pied et la lecture ; dans une même classe, l'un ne dit rien de l'autre. Toujours les mêmes, comme un tableau imprimé.
  P.ENFANTS = (function () {
    var s = P.source, l = []; P.source = P.alea(8); [0, 1, 2].forEach(function (g) { var a = P.fois(30, function () { return P.cloche(0, 1); }), b = P.fois(30, function () { return P.cloche(0, 1); }), d = P.droite(a.map(function (v, i) { return [v, b[i]]; })); a.forEach(function (v, i) { l.push({ g: g, pied: Math.round(10 * (18.5 + 2.4 * g + 0.75 * v)) / 10, mots: Math.round(48 + 30 * g + 8 * (b[i] - d.a * v)) }); }); }); P.source = s; return l;
  })();
  P.essaiChaussures = function () { var t = P.melange(P.fois(90, function (i) { return i < 45 ? 1 : 0; })), g = P.fois(90, function () { return P.cloche(5, 1.5); }); return { avec: t, gains: g, oui: P.moyenne(g.filter(function (_, i) { return t[i]; })), non: P.moyenne(g.filter(function (_, i) { return !t[i]; })) }; };      // la moitié tirée au sort reçoit de grandes chaussures ; un mois après, chacun a gagné des mots, chaussures ou pas
  R.Calculs = P; if (typeof module !== 'undefined') module.exports = P;
})(typeof window !== 'undefined' ? window : globalThis);
