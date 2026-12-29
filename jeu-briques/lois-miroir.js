/* La façade et son miroir, sans aucun dessin (miroir.js s'en sert ; outils/preuves-miroir.js recompte tout).
 * La façade est couchée sur la table. Chaque rang se lit en partant du milieu : MOITIES[âge][rang][0] touche la ligne. De l'autre côté, la même brique est à la même distance de la ligne. */
(function (monde) {
  'use strict';
  var V = {
    MOITIES: [
      [['orange', 'vert'], ['bleu', 'jaune'], ['rouge', 'jaune']],
      [['orange', 'orange', 'vert'], ['bleu', 'jaune', 'jaune'], ['rouge', 'jaune', 'vert']],
      [['orange', 'jaune', 'vert'], ['jaune', 'bleu', 'vert'], ['rouge', 'jaune', 'bleu']]
    ]
  };
  // la brique k d'un rang (0 : contre la ligne), à gauche (-1) ou à droite (1) ; la ligne occupe le plot 0 à 1
  V.place = function (rang, k, cote) { return { t: 'b22', x: cote < 0 ? -2 * (k + 1) : 1 + 2 * k, z: rang * 2, y: 0, r: 0 }; };
  V.moitie = function (m, cote) { var l = []; m.forEach(function (r, i) { r.forEach(function (c, k) { var p = V.place(i, k, cote); p.c = c; l.push(p); }); }); return l; };
  V.ligne = function (m) { return m.map(function (_, i) { return { t: 'p12', x: 0, z: i * 2, y: 0, r: 1, c: 'gris' }; }); };
  // le point x, vu dans le miroir posé sur la ligne
  V.reflet = function (x) { return 1 - x; };
  // un rang de n briques, chacune d'une couleur parmi c : combien de rangs différents ? Et si la droite recopie la gauche ?
  V.rangs = function (n, c) { return Math.pow(c, n); };
  V.pareils = function (n, c) { return Math.pow(c, Math.ceil(n / 2)); };
  monde.LoisMiroir = V;
})(typeof window === 'undefined' ? global : window);
