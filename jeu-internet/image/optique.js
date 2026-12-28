/* Les calculs de « L’œil qui enquête » : ce que voit l’appareil, l’ombre d’un soleil, ce qu’un cadre laisse voir. Rien ici ne dessine ; verifier.js refait tout.
 * Longueurs en centimètres dans la scène vue de côté (1 unité du dessin = 2 cm), angles du soleil en degrés, de l’est (0) à l’ouest (180). */
(function (R) {
  'use strict';
  var O = { source: Math.random, FOYER: 300, OEIL: 20 };
  O.alea = function (g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; };
  O.entier = function (k) { return Math.floor(O.source() * k); };
  O.un = function (l) { return l[O.entier(l.length)]; };
  O.melange = function (l) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = O.entier(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
  O.borne = function (v, a, b) { return Math.max(a, Math.min(b, v)); };
  // la taille d'une chose sur la photo : deux fois plus loin, deux fois plus petite
  O.paraitre = function (taille, distance) { return O.FOYER * taille / distance; };
  O.pied = function (distance) { return O.FOYER * O.OEIL / distance; };      // sous l'horizon, l'appareil étant à 20 cm du sol
  O.pareil = function (tAmi, dAmi, tJouet) { return dAmi * tJouet / tAmi; };      // où poser le jouet pour qu'il paraisse aussi grand que l'ami
  // l'ombre d'un objet de hauteur h : vers la droite si le soleil est à gauche (à l'est)
  O.ombre = function (h, angle) { return h / Math.tan(angle * Math.PI / 180); };
  O.heure = function (angle) { return 6 + angle / 15; };      // l'heure du soleil : midi quand il est au plus haut
  O.memeOmbre = function (a, b) { return Math.abs(O.ombre(1, a) - O.ombre(1, b)) < 0.13; };
  // la part d'une boîte [x, y, l, h] que le cadre { x, y, l } laisse voir (le cadre est toujours en 3 sur 2)
  O.haut = function (c) { return c.l * 2 / 3; };
  O.part = function (b, c) { var l = Math.min(b[0] + b[2], c.x + c.l) - Math.max(b[0], c.x), h = Math.min(b[1] + b[3], c.y + O.haut(c)) - Math.max(b[1], c.y); return l > 0 && h > 0 ? l * h / (b[2] * b[3]) : 0; };
  O.voit = function (b, c) { var p = O.part(b, c); return p >= 0.8 ? 1 : p <= 0.12 ? 0 : 0.5; };      // 1 on la voit, 0 on ne la voit pas, 0,5 elle est coupée
  O.caler = function (c) { c.l = O.borne(c.l, 108, 360); c.x = O.borne(c.x, 0, 360 - c.l); c.y = O.borne(c.y, 0, 240 - O.haut(c)); return c; };
  O.dedans = function (p, c) { return p[0] > c.x && p[0] < c.x + c.l && p[1] > c.y && p[1] < c.y + O.haut(c); };
  O.saison = function (m) { return m === 11 || m < 2 ? 0 : m < 5 ? 1 : m < 8 ? 2 : 3; };      // chez nous : hiver, printemps, été, automne (mois de 0 à 11)
  R.Optique = O; if (typeof module !== 'undefined' && module.exports) module.exports = O;
})(typeof window !== 'undefined' ? window : globalThis);
