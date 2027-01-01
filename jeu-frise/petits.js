/* La marche ★ de la grande frise : quatre étapes que l'on joue sans lire et sans nombre. On garde le geste de la vraie étape (de : son rang dans etapes.js), avec une seule phrase courte,
 * puis deux dessins : qu'est-ce qui vient avant ? (duo : les dessins, le bon d'abord ; noms : pour qui écoute la page). Le reste de la frise reste ouvert. Gardé à part : frise-v1 { petits: { étape: 1 } }. */
(function (R) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = R.Dessins || require('./dessins.js'), p = D.p, c = D.c, r = D.r, t = D.t, S2 = D.S2, H = D.PEAUX;
  function carre(s) { return D.svg('-50 -50 100 100', s, 'duo'); }
  function ampoule() { return c(0, -10, 38, 'url(#fLueur)') + c(0, -10, 24, '#fffbe0', S2) + t('M-8-2L-5-16L0-5L5-16L8-2', 3, '#ff9a2e') + r(-10, 13, 20, 18, 3, '#a5b4c8', S2) + t('M-10 20H10M-10 26H10', 2); }
  function auto() { return p('M-42 14V0Q-40-6-28-6L-16-22H14L28-6Q42-6 42 4V14Z', '#e8607a', S2) + p('M-20-7L-12-17H-2V-7ZM4-7V-17H12L20-7Z', '#cdeefb', S2) + c(-22, 16, 10, '#2c2430') + c(-22, 16, 4, '#fff') + c(22, 16, 10, '#2c2430') + c(22, 16, 4, '#fff'); }
  var GROS = {}; [0, 1, 2, 3, 4, 5, 6, 7].forEach(function (i) { GROS['e' + i] = function (e, Z) { if (e.l[i] > 8) { e.garde[i] = 1; Z.bruit('pose'); } else Z.dire('Celui-ci est petit. Cherche un gros !'); }; });
  var L = {
    lumiere: { etapes: [{ de: 1, dit: 'Il fait tout noir ! Trouve les trois animaux.', oui: 'Un cerf, un cheval, un taureau !' },
      { dit: 'Qu’est-ce qui vient avant ?', noms: ['Le feu', 'L’ampoule'], duo: function () { return [D.feu(0, 24, 1.15), ampoule()]; }, oui: 'Oui ! Le feu, c’était bien avant.', non: 'Ça, c’est nouveau. Touche l’autre !' }], idee: 'Avant la lampe, il y avait le feu.' },
    marche: { etapes: [{ de: 1, dit: 'Ils partent à pied. Fais glisser le rond !', oui: 'Ils sont allés très, très loin !' },
      { dit: 'Comment partait-on, il y a très longtemps ?', noms: ['À pied', 'En voiture'], duo: function () { return [D.perso(-10, 34, 1.05, { p: H[3], h: '#b5702c', t: 'boucle', bras: 'droit' }) + D.perso(20, 34, 0.7, { p: H[2], h: '#d69a5a', t: 'boucle' }), auto()]; }, oui: 'Oui ! On marchait.', non: 'Il n’y avait pas encore de voiture. Touche l’autre !' }], idee: 'Il y a très longtemps, on allait partout à pied.' },
    graine: { change: { init: function () { return { l: [3, 12, 4, 3, 13, 4, 12, 3], garde: {}, gen: 0, simple: 1, o: {} }; }, outils: null, toucher: GROS }, etapes: [{ dit: 'Touche tous les gros épis !', si: function (e) { return Object.keys(e.garde).length === 3; }, oui: 'Oui ! On va semer leurs grains.' },
      { dit: 'Quel épi vient avant ?', noms: ['Le petit épi', 'Le gros épi'], duo: function () { return [D.epi(3), D.a(0, 0, D.epi(19), 1.15)]; }, oui: 'Oui ! Au début, il était tout petit.', non: 'Celui-là a beaucoup grossi. Touche l’autre !' }], idee: 'Petit épi est devenu grand !' },
    compte: { etapes: [{ de: 1, dit: 'Les moutons sortent. Touche-les tous !', oui: 'Un mouton, un jeton.' }, { de: 2, dit: 'C’est le soir. Touche le bouton !', oui: 'Oh ! Un jeton est tout seul.' },
      { dit: 'Qui faut-il aller chercher ?', noms: ['Un mouton', 'Un oiseau'], duo: function () { return [D.mouton(-4, 24, 1.9), D.colombe(-4, 4, 1.25)]; }, oui: 'Oui ! Il manque un mouton.', non: 'Regarde : chaque jeton est pour un mouton.' }], idee: 'Un jeton pour un mouton : on n’oublie personne.' }
  };
  // la même étape, avec les phrases de la marche ★
  function etape(x) { var y = Object.create(x), q = L[x.id], k; y.petit = q; for (k in q.change || {}) y[k] = q.change[k]; y.etapes = q.etapes.map(function (s) { var o = {}, v = s.de === undefined ? {} : x.etapes[s.de], k; for (k in v) o[k] = v[k]; if (s.si) o.si = s.si; o.dit = s.dit; o.oui = s.oui; if (s.duo) { o.choix = s.noms; o.duo = s.duo().map(carre); o.non = s.non; } return o; }); return y; }
  var API = { liste: L, etape: etape }; if (node) module.exports = API; else R.Petits = API;
})(typeof window !== 'undefined' ? window : globalThis);
