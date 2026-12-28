/* Les lois de la voûte et des deux livres, sans aucun dessin (voute.js et vue.js s'en servent ; outils/preuves-voute.js les refait par la statique).
 * L'arc : sept pierres taillées en coin, posées sur la table par leurs deux pieds, et un gros bloc contre chaque pied. x = 0 au milieu, y = 0 sur la table ; l'unité est le plot. BLOC : largeur et hauteur.
 * Deux livres appuyés l'un contre l'autre : la plus petite voûte. Chacun pousse son pied vers le dehors, d'autant plus fort qu'il est couché. */
(function (monde) {
  'use strict';
  var V = { R: 7, E: 1.3, A: 44 * Math.PI / 180, N: 7, PROF: 3, BLOC: [3.4, 2.4] };
  V.BAS = -V.R * Math.cos(V.A);      // le centre du cercle, sous la table
  function pt(r, a) { return [r * Math.sin(a), V.BAS + r * Math.cos(a)]; }
  V.PIED = pt(V.R + V.E, V.A)[0];      // la face du dehors, bien droite, contre le bloc
  V.dessus = function (x) { var r = V.R + V.E; return V.BAS + Math.sqrt(Math.max(0, r * r - x * x)); };
  // les coins de chaque pierre, de gauche à droite
  V.pierres = function () {
    var l = [], i, k, D = V.A * 2 / V.N, M = 5;
    for (i = 0; i < V.N; i++) { var a = -V.A + i * D, b = a + D, p = []; for (k = 0; k <= M; k++) p.push(pt(V.R, a + (b - a) * k / M)); for (k = M; k >= 0; k--) p.push(pt(V.R + V.E, a + (b - a) * k / M)); if (!i) p.push([-V.PIED, 0]); if (i === V.N - 1) p.splice(M + 1, 0, [V.PIED, 0]); l.push(p); }
    return l;
  };
  /* deux livres pareils, en tente. a : l'angle avec la table. Ce que chaque pied pousse vers le dehors, compté en poids d'un livre */
  V.ANGLES = { droit: 70 * Math.PI / 180, couche: 33 * Math.PI / 180 };
  V.pousse = function (a) { return 1 / (2 * Math.tan(a)); };
  // la table retient un pied tant qu'il ne pousse pas plus que cela (en poids d'un livre) ; une table, une nappe ou un tapis changent ce nombre
  V.FREIN = 0.4;
  V.tient = function (a, cales) { return !!cales || V.pousse(a) <= V.FREIN; };
  monde.LoisVoute = V;
})(typeof window === 'undefined' ? global : window);
