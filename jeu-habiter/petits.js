/* La marche ★ : quelques situations que l'on joue sans lire et sans nombre. On garde le geste de la vraie situation (de : son rang dans situations.js), avec une seule phrase courte,
 * puis deux dessins à comparer (duo : les dessins, le bon d'abord ; noms : pour qui écoute la page). Tout le reste reste ouvert. Gardé à part : habiter-v1 { petits: { situation: 1 } }. */
(function (R) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = R.Dessins || require('./dessins.js'), a = D.a, r = D.r, t = D.t, S2 = D.S2;
  function carre(s) { return D.svg('-50 -50 100 100', s, 'duo'); }
  function commence(x, o) { var f = x.init; return function (n) { var e = f(n), k; e.simple = 1; for (k in o) e[k] = o[k]; return e; }; }
  function maison() { return r(-24, -6, 48, 38, 2, '#fff3d6', S2) + D.p('M-32-4L0-36L32-4Z', '#d0694a', S2) + r(-7, 10, 14, 22, 2, '#8a5a3a', S2) + r(-19, 4, 10, 10, 1, '#9fd6ee', S2) + r(9, 4, 10, 10, 1, '#9fd6ee', S2); }
  function toit() { return r(-50, -50, 100, 100, 0, '#cfe3a8') + r(-50, 26, 100, 24, 0, '#d9d3cc') + r(-25, -23, 58, 40, 2, 'rgba(40,40,60,.22)') + r(-30, -28, 58, 40, 2, '#d0694a', S2) + t('M-30-8H28', 3, '#7d3426') + r(8, -24, 9, 9, 1, '#f3e6d0', S2) + D.c(-40, 10, 8, '#5fa94f'); }
  function route(mer) { return r(-50, -50, 100, 100, 0, '#c8ecfb') + r(-50, 12, 100, 38, 0, '#d9c08c') + r(-50, 20, 100, 12, 0, '#a39a8c') + t('M-46 26H50', 2.500, '#fff', ' stroke-dasharray="9 8"') + D.car(0, 22, 1.1) + (mer ? D.p('M-50-2Q-38-9-25-2T0-2T25-2T50-2V50H-50Z', '#2f86c9', ' opacity=".86"') : ''); }
  var L = {
    voir: { etapes: [{ de: 1, dit: 'Pose chaque image à sa place !', oui: 'Tu vois tout le pays !' }, { de: 2, dit: 'Touche le bouton, et suis la goutte !', oui: 'Plouf !' },
      { dit: 'Où est-elle arrivée ?', noms: ['Dans la mer', 'Sur la montagne'], duo: function () { return [a(0, 0, D.O.vague(), 1.6), a(0, 0, D.O.sommet(), 1.6)]; }, oui: 'Oui ! Dans la mer.', non: 'Elle est partie de là. Où est-elle allée ?' }], idee: 'L’eau descend, descend, jusqu’à la mer.' },
    rue: { etapes: [{ de: 1, dit: 'Tu voles ! Pose chaque image à sa place.', oui: 'Bravo, petit oiseau !' },
      { dit: 'Tout en haut, que voit l’oiseau ?', noms: ['Le toit', 'La porte'], duo: function () { return [toit(), maison()]; }, oui: 'Oui ! Il voit le toit.', non: 'Ça, c’est quand on est devant. Touche l’autre !' }], idee: 'D’en haut, une maison, c’est un toit !' },
    gois: { etapes: [{ de: 1, dit: 'Fais partir la mer : touche le premier bouton !', oui: 'Voilà la route !' }, { de: 2, dit: 'Vite, traverse !', oui: 'Te voilà sur l’île !' },
      { dit: 'Quand peut-on passer ?', noms: ['Quand la route est sèche', 'Quand la mer est là'], duo: function () { return [route(false), route(true)]; }, oui: 'Oui ! Quand la mer est partie.', non: 'Oh non, la voiture est dans l’eau ! Touche l’autre.' }], idee: 'La mer s’en va, puis elle revient.' }
  };
  // la même situation, avec les phrases de la marche ★
  function etape(x) {
    var y = Object.create(x), q = L[x.id]; y.petit = q; y.init = commence(x, q.debut || {});
    y.etapes = q.etapes.map(function (s) { var o = {}, v = s.de === undefined ? {} : x.etapes[s.de], k; for (k in v) if (k !== 'aussi') o[k] = v[k]; o.dit = s.dit; o.oui = s.oui; if (s.duo) { o.choix = s.noms; o.duo = s.duo().map(carre); o.non = s.non; } return o; }); return y;
  }
  var API = { liste: L, etape: etape }; if (node) module.exports = API; else R.Petits = API;
})(typeof window !== 'undefined' ? window : globalThis);
