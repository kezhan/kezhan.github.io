/* « Le marché » de la petite boutique : plusieurs vendeurs, et un prix qui se pose. Les règles seules, sans rien d'affiché. Tout l'argent est en centimes.
 * Chaque acheteur porte sur lui sa limite, le plus qu'il accepte de payer. Il va au stand le moins cher où il reste un verre ; à prix égal, là où il en reste le plus, sinon à gauche. Si tout dépasse sa limite, il garde son argent.
 * Le soir, un seul stand change son prix, chacun son tour (si les deux changent en même temps, ils se courent après sans fin). Il lui reste des verres : un cran de moins. Il n'a plus rien et des gens l'auraient payé : un cran de plus. Sinon, il garde son prix.
 * Quand plus personne n'a de raison de changer, le prix est posé : autant de verres que d'acheteurs d'accord. verifier-marche.js refait tout cela autrement.
 * Les échanges de cartes : être content, c'est avoir plus d'images différentes qu'avant. Cela se compte sur les doigts. */
(function (racine) {
  'use strict';
  // limites : dans l'ordre où les gens arrivent ; verres : par stand, un jour ordinaire, quand les citrons sont rares, quand il y en a beaucoup ; debut : ton prix, celui du voisin ; total : pour la dernière question
  var MARCHES = [null,
    { prix: [100, 200, 300, 400, 500], limites: [200, 500, 300, 300, 400, 100], verres: { normal: 2, rare: 1 }, debut: [400, 200] },
    { prix: [100, 200, 300, 400, 500], limites: [400, 500, 300, 300, 100, 100, 500, 200, 200, 400], verres: { normal: 3, rare: 2, plein: 4 }, debut: [500, 200], total: 10 },
    { prix: [100, 150, 200, 250, 300, 350, 400], limites: [200, 300, 100, 150, 350, 350, 200, 250, 100, 250, 150, 300], verres: { normal: 3, rare: 1, plein: 4 }, debut: [350, 150], total: 10 }];
  function journee(niv, prix, verres) {
    var stock = [verres, verres], d = { prix: prix.slice(), verres: verres, vendus: [0, 0], cher: 0, vide: 0, gens: [] };
    MARCHES[niv].limites.forEach(function (lim) {
      var ou = -1; [0, 1].forEach(function (i) { if (stock[i] && prix[i] <= lim && (ou < 0 || prix[i] < prix[ou] || prix[i] === prix[ou] && stock[i] > stock[ou])) ou = i; });
      if (ou >= 0) { stock[ou]--; d.vendus[ou]++; d.gens.push({ lim: lim, ou: ou }); } else if (lim >= Math.min(prix[0], prix[1])) { d.vide++; d.gens.push({ lim: lim, ou: 'vide' }); } else { d.cher++; d.gens.push({ lim: lim, ou: 'cher' }); }
    });
    d.reste = stock; return d;
  }
  // -1 : il baisse ; 1 : il monte ; 0 : il garde son prix
  function envie(niv, d, i) {
    var P = MARCHES[niv].prix, k = P.indexOf(d.prix[i]); if (d.reste[i]) return k > 0 ? -1 : 0;
    return k < P.length - 1 && d.gens.some(function (g) { return typeof g.ou === 'string' && g.lim >= d.prix[i]; }) ? 1 : 0;
  }
  function suivant(niv, d, i) { var P = MARCHES[niv].prix; return P[P.indexOf(d.prix[i]) + envie(niv, d, i)]; }
  function pose(niv, d) { return !envie(niv, d, 0) && !envie(niv, d, 1); }
  function accord(niv, prix) { return MARCHES[niv].limites.filter(function (l) { return l >= prix; }).length; }
  // le prix où il y a autant d'acheteurs d'accord que de verres en tout
  function equilibre(niv, total) { return MARCHES[niv].prix.filter(function (p) { return accord(niv, p) === total; })[0] || 0; }

  /* ---------- les échanges ---------- */
  function images(main) { return main.filter(function (c, i) { return main.indexOf(c) === i; }).length; }
  function echange(a, b, donne, prend) {
    var x = a.slice(), y = b.slice(); donne.forEach(function (c) { x.splice(x.indexOf(c), 1); y.push(c); }); prend.forEach(function (c) { y.splice(y.indexOf(c), 1); x.push(c); });
    return { a: x, b: y, gainA: images(x) - images(a), gainB: images(y) - images(b) };
  }
  // qui : le rang du personnage dans les clients ; donne, prend : l'échange proposé ; libre : à l'enfant de le trouver
  var TROCS = {
    deux: { moi: ['soleil', 'soleil'], lui: ['lune', 'lune'], qui: 0, nom: 'Lapin', donne: ['soleil'], prend: ['lune'] },
    un: { moi: ['etoile', 'soleil'], lui: ['soleil', 'soleil'], qui: 3, nom: 'Chat', donne: ['etoile'], prend: ['soleil'] },
    libre: { moi: ['soleil', 'soleil', 'lune'], lui: ['poisson', 'poisson', 'fleur'], qui: 1, nom: 'Ours', libre: true },
    detour: { moi: ['soleil', 'soleil'], but: 'lune', gens: [{ qui: 6, nom: 'Renard', main: ['lune', 'lune', 'soleil'] }, { qui: 4, nom: 'Hibou', main: ['etoile', 'etoile'] }] },
    inegal: { moi: ['soleil', 'soleil'], lui: ['lune', 'lune', 'etoile', 'etoile'], qui: 3, nom: 'Chat', donne: ['soleil'], prend: ['lune', 'etoile'] } };
  var TOURS = { 1: ['deux', 'un', 'libre'], 2: ['deux', 'un', 'libre', 'detour'], 3: ['un', 'libre', 'detour', 'inegal'] };

  var M = { MARCHES: MARCHES, journee: journee, envie: envie, suivant: suivant, pose: pose, accord: accord, equilibre: equilibre, images: images, echange: echange, TROCS: TROCS, TOURS: TOURS };
  racine.Marche = M; if (typeof module === 'object' && module.exports) module.exports = M;
})(typeof window === 'object' ? window : globalThis);
