/* La marche ★ : quelques situations que l'on joue sans lire et sans nombre. On garde le geste de la vraie situation (de : son rang dans situations.js), avec une seule phrase courte,
 * puis deux dessins à comparer (duo : les dessins, le bon d'abord ; noms : pour qui écoute la page). Tout le reste reste ouvert. Gardé à part : village-v1 { petits: { situation: 1 } }. */
(function (R) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = R.Dessins || require('./dessins.js'), a = D.a, r = D.r, t = D.t, S2 = D.S2;
  function carre(s) { return D.svg('-50 -50 100 100', s, 'duo'); }
  function commence(x, o) { var f = x.init; return function (n) { var e = f(n), k; e.simple = 1; for (k in o) e[k] = o[k]; return e; }; }
  var L = {
    file: { debut: { boum: 1 }, etapes: [{ de: 2, dit: 'Mets les amis en file !', oui: 'Une belle file !' }, { de: 3, dit: 'Touche le bouton !', oui: 'Youpi !' },
      { dit: 'Où va-t-on bien glisser ?', noms: ['Dans la file', 'Tous ensemble'], duo: function () { return [r(-48, 27, 96, 4, 2, '#7cc062') + D.hab('ours', 31, 28, 0.36, 'content') + D.hab('lapin', 0, 28, 0.36, 'content') + D.hab('souris', -31, 28, 0.42, 'content'), D.hab('ours', 10, 20, 0.5, 'oh') + D.hab('lapin', -9, 24, 0.5, 'ruse') + D.hab('souris', 4, 32, 0.5, 'oh')]; }, oui: 'Oui ! Chacun son tour.', non: 'Là, ils se cognent. Touche l’autre !' }], idee: 'Chacun son tour, et tout le monde joue !' },
    valise: { etapes: [{ de: 1, dit: 'Mets dans le bateau ce qui aide à grandir !', oui: 'Le bateau est prêt !' },
      { dit: 'Tu as très soif. Que prends-tu ?', noms: ['L’eau', 'La couronne'], duo: function () { return [D.objet('eau', 0, 0, 1.7), D.objet('couronne', 0, 0, 1.7)]; }, oui: 'Oui ! De l’eau.', non: 'La couronne est jolie, mais elle ne se boit pas !' }], idee: 'Boire, manger, jouer : il le faut pour grandir.' },
    urne: { debut: { l: [0, 1, 0, 2, 0] }, etapes: [{ de: 1, dit: 'Touche la boîte. Pose le papier sous la même image.', oui: 'Tout est rangé !' },
      { dit: 'Quelle image a la plus grande pile ?', noms: ['La course en sac', 'Le ballon'], duo: function () { return [D.objet('sac', 0, 0, 1.7), D.objet('ballon', 0, 0, 1.7)]; }, oui: 'Oui ! C’est le jeu choisi.', non: 'Regarde bien les piles. Touche l’autre !' }], idee: 'Chacun a choisi. On joue au jeu le plus choisi !' }
  };
  // la même situation, avec les phrases de la marche ★
  function etape(x) {
    var y = Object.create(x), q = L[x.id]; y.petit = q; y.init = commence(x, q.debut || {});
    y.etapes = q.etapes.map(function (s) { var o = {}, v = s.de === undefined ? {} : x.etapes[s.de], k; for (k in v) if (k !== 'aussi') o[k] = v[k]; o.dit = s.dit; o.oui = s.oui; if (s.duo) { o.choix = s.noms; o.duo = s.duo().map(carre); o.non = s.non; } return o; }); return y;
  }
  var API = { liste: L, etape: etape }; if (node) module.exports = API; else R.Petits = API;
})(typeof window !== 'undefined' ? window : globalThis);
