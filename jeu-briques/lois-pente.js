/* La planche que l'on lève, sans aucun dessin (pente.js et vue.js s'en servent ; outils/preuves-pente.js refait les forces).
 * Des livres soulèvent une planche ; ils la touchent toujours à BASE plots de son pied. La pente se dit d'un nombre : la hauteur divisée par la longueur au sol.
 * Une brique glisse quand cette pente dépasse ce que la planche retient. Le poids compte deux fois, pour tirer et pour retenir : il s'annule.
 * RETIENT est la planche du jeu, choisie pour que l'on voie bien. Celle de l'enfant se mesure sur sa table : le jeu ne l'annonce jamais. */
(function (monde) {
  'use strict';
  var V = { LONG: 17, BASE: 13, LIVRE: 0.8, MAX: 11, RETIENT: { lisse: 0.34, tissu: 0.59 }, DEPART: { lisse: 1, tissu: 6 } };
  V.pente = function (n) { return n * V.LIVRE / V.BASE; };
  V.angle = function (n) { return Math.atan(V.pente(n)); };
  // les deux forces le long de la planche, pour un poids p : ce qui tire vers le bas, ce qui peut retenir
  V.tire = function (n, p) { return p * Math.sin(V.angle(n)); };
  V.tient = function (n, p, sol) { return p * Math.cos(V.angle(n)) * V.RETIENT[sol]; };
  V.glisse = function (n, p, sol) { return V.tire(n, p) > V.tient(n, p, sol) + 1e-9; };
  V.livres = function (sol) { for (var n = 0; n <= V.MAX; n++) if (V.glisse(n, 1, sol)) return n; return -1; };
  V.nombre = function (h, b) { return Math.round(h / b * 100) / 100; };
  monde.LoisPente = V;
})(typeof window === 'undefined' ? global : window);
