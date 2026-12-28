/* La petite maison ouverte devant, et l'eau sur son toit de carton, sans aucun dessin (maison.js s'en sert ; outils/preuves-maison.js les refait autrement).
 * La maison : 8 plots de large (x), 4 de profond (z), ouverte vers +z. croise : à chaque rang, les briques sont à cheval sur celles d'avant ; sinon, elles sont pile l'une sur l'autre.
 * Le toit : un carton posé à plat (k = 0), ou plié en deux sur k briques posées au milieu de chaque mur de côté. Hauteurs comptées en plots, à partir du haut des murs ; d : la distance au milieu (z = 2). */
(function (monde) {
  'use strict';
  var L = { BRIQUE: 1.2, BORD: 2.5, X: [-0.6, 8.6] };
  function P(t, x, z, y, r, c, e) { return { t: t, x: x, z: z, y: y, r: r, c: c, e: e }; }
  L.murs = function (rangs, croise) {
    var l = [], i, y, c; for (i = 0; i < rangs; i++) { y = 3 * i; c = ['rouge', 'blanc', 'rouge'][i % 3]; if (croise && i % 2) l.push(P('b24', 0, 0, y, 1, c, i), P('b24', 2, 0, y, 0, c, i), P('b24', 6, 0, y, 1, c, i)); else l.push(P('b24', 0, 0, y, 0, c, i), P('b24', 4, 0, y, 0, c, i), P('b22', 0, 2, y, 0, c, i), P('b22', 6, 2, y, 0, c, i)); } return l;
  };
  L.pignons = function (rangs, k) { var l = [], i; for (i = 0; i < k; i++) l.push(P('b22', 0, 1, 3 * (rangs + i), 0, 'jaune', rangs + i), P('b22', 6, 1, 3 * (rangs + i), 0, 'jaune', rangs + i)); return l; };
  // le carton touche le bord des murs et celui des briques jaunes : sa pente monte d'une hauteur de brique par plot, pour chaque brique
  L.toit = function (k, d) { return k ? L.BRIQUE * k * (2 - Math.abs(d)) : 0.21; };
  // une goutte tombée à la distance d du milieu : elle reste (null), ou elle glisse jusqu'au bord et tombe là
  L.bout = function (k, d) { return k ? (d < 0 ? -1 : 1) * L.BORD : null; };
  L.carton = function (k) { return 2 * L.BORD * Math.sqrt(1 + Math.pow(L.BRIQUE * k, 2)); };      // sa longueur, déplié, en plots
  /* la maison faite avec les briques de l'enfant : trois rangs, sinon deux. Les murs doivent tenir en un seul morceau sans l'aide des briques jaunes. Sac vide (rien n'est compté) : la grande. Impossible : la petite, et ce qui manque */
  L.avec = function (K, sac) {
    var vide = !Object.keys(sac).length, r, l, a; for (r = 3; r > 1; r--) { l = L.murs(r, true).concat(L.pignons(r, 1)); if (vide) return { rangs: r, l: l, change: false, manque: null }; a = K.adapter(l, sac, 260); if (a && K.morceaux(a.l.filter(function (p) { return p.e < r; })).length === 1) return { rangs: r, l: a.l, change: !!a.change, manque: null }; }
    l = L.murs(2, true).concat(L.pignons(2, 1)); return { rangs: 2, l: l, change: false, manque: K.manque(l, sac) };
  };
  monde.LoisMaison = L;
})(typeof window === 'undefined' ? global : window);
