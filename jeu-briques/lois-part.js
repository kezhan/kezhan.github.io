/* Les morceaux d'une brique, sans aucun dessin (part.js s'en sert ; outils/preuves-part.js essaie toutes les façons).
 * La brique entière a 8 plots : une moitié en a 4, un quart 2, un huitième 1. « ranger » pose les morceaux dessus, les plus grands d'abord : tant que la somme ne dépasse pas 8, il reste toujours une place. */
(function (monde) {
  'use strict';
  var V = { ENTIER: 8, SORTES: ['b22', 'b12', 'b11'], PLOTS: { b22: 4, b12: 2, b11: 1 }, COULEUR: { b22: 'bleu', b12: 'jaune', b11: 'vert' }, FRACTION: { b22: [1, 2], b12: [1, 4], b11: [1, 8] } };
  // n : [moitiés, quarts, huitièmes]
  V.plots = function (n) { return n[0] * 4 + n[1] * 2 + n[2]; };
  V.pieces = function (n) { return n[0] + n[1] + n[2]; };
  // où va chaque morceau sur la brique de 4 sur 2 : la moitié prend un côté, le quart une colonne, le huitième un plot
  V.ranger = function (n) {
    var l = [], c = 0; V.SORTES.forEach(function (t, s) { for (var i = 0; i < n[s]; i++) { l.push({ t: t, x: Math.floor(c / 2), z: c % 2, y: 3, r: t === 'b12' ? 1 : 0, c: V.COULEUR[t] }); c += V.PLOTS[t]; } }); return l;
  };
  /* les défis, par âge. n : combien de pièces en tout (0 : comme on veut) ; tailles : combien de sortes différentes */
  V.DEFIS = [[{ n: 0 }, { n: 3 }], [{ n: 3 }, { n: 5 }], [{ n: 4, tailles: 3 }, { n: 6 }]];
  V.juste = function (n, d) { return V.plots(n) === V.ENTIER && (!d.n || V.pieces(n) === d.n) && (!d.tailles || n.filter(Boolean).length === d.tailles); };
  V.toutes = function () { var l = [], a, b, c; for (a = 0; a <= 2; a++) for (b = 0; b <= 4; b++) for (c = 0; c <= 8; c++) if (V.plots([a, b, c]) === V.ENTIER) l.push([a, b, c]); return l; };
  monde.LoisPart = V;
})(typeof window === 'undefined' ? global : window);
