// node verifier.js [nombre] : fabrique des centaines de casse-tête pour chaque parterre des deux âges et prouve, avec un
// solveur indépendant du générateur, que chacun a exactement une solution (et que l'aide sait toujours avancer).
// Sort avec un code d'erreur au moindre écart.
'use strict';
var L = require('./logique.js'), N = require('./niveaux.js');
var PAR = +process.argv[2] || 300, erreurs = 0, total = 0;
function dire(ok, texte) { if (!ok) erreurs++; console.log((ok ? '  ok  ' : ' RATÉ ') + texte); }

var preuves = {
  grille: function (p, niv) {
    if (L.grille.compter(p.grille, p.spec, 3) !== 1) return 'pas une solution unique';
    // l'aide doit mener jusqu'au bout avec le raisonnement annoncé, et retrouver la solution
    var g = L.grille.copie(p.grille), pas, n = 0;
    while ((pas = L.grille.pas(g, p.spec, niv.tech))) { if (p.sol[pas.r][pas.c] !== pas.v) return 'aide fausse'; g[pas.r][pas.c] = pas.v; n++; }
    if (n !== p.trous) return 'aide bloquée après ' + n + ' pas';
    if (p.trous < niv.trous) return 'seulement ' + p.trous + ' trous';
    return '';
  },
  tableau: function (p) {
    var s = L.tableau.resoudre(p); if (!s.unique) return 'pièces ambiguës';
    // aucune pièce ne convient à deux trous, aucun leurre ne convient à un trou
    var nb = 0; p.plateau.forEach(function (x) { p.trous.forEach(function (t) { if (x.f === p.formes[t.r] && x.c === p.couleurs[t.c]) nb++; }); });
    return nb === p.trous.length ? '' : 'un leurre convient';
  },
  laby: function (p, niv) {
    if (!L.laby.estArbre(p)) return 'pas un arbre';
    var s = L.laby.resoudre(p); if (!s || s.nb !== 1) return 'chemin non unique';
    if (s.chemin.length < (niv.min || 0)) return 'trop court';
    // chaque clé est nécessaire : sans elle, l'arrivée est hors d'atteinte
    for (var k = 0; k < p.cles.length; k++) {
      var sans = { w: p.w, h: p.h, ouvert: p.ouvert, depart: p.depart, arrivee: p.arrivee, portes: p.portes, cles: p.cles.filter(function (q) { return q.k !== k; }).concat([{ i: -1, k: k }]) };
      if (L.laby.resoudre(sans)) return 'clé ' + k + ' inutile';
    }
    return p.cles.length === (niv.cles || 0) ? '' : 'clés manquantes';
  },
  maisons: function (p, niv) {
    var sols = L.qui.solutions(p.indices, p.n); if (sols.length !== 1 || sols[0].join() !== p.sol.join()) return 'pas une solution unique';
    for (var k = 0; k < p.indices.length; k++) if (L.qui.solutions(p.indices.filter(function (x, i) { return i !== k; }), p.n).length === 1) return 'indice inutile';
    // l'aide, pas à pas, doit remplir tout le tableau sans jamais se tromper
    var m = [], a, h, garde = 0; for (a = 0; a < p.n; a++) { m.push([]); for (h = 0; h < p.n; h++) m[a].push(0); }
    for (;;) {
      var pas = L.qui.pas(p.indices, p.n, m); if (!pas) break; if (garde++ > 99) return 'aide en boucle';
      if ((pas.d.val === 1) !== (p.sol[pas.d.a] === pas.d.h)) return 'aide fausse';
      m[pas.d.a][pas.d.h] = pas.d.val;
      if (pas.d.val === 1) for (a = 0; a < p.n; a++) for (h = 0; h < p.n; h++) if ((a === pas.d.a) !== (h === pas.d.h) && !m[a][h]) m[a][h] = -1;
    }
    for (a = 0; a < p.n; a++) if (m[a][p.sol[a]] !== 1) return 'aide bloquée';
    if (niv.forme && p.indices.length !== niv.forme.length) return 'mauvais nombre d’indices';
    return '';
  },
  formes: function (p) {
    var s = L.suites.resoudreFormes(p), bon = p.elements[p.trou]; if (!s.unique) return 'suite ambiguë';
    for (var a in p.attrs) if (s.reponse[a] !== bon[a]) return 'réponse fausse';
    var nb = p.choix.filter(function (x) { return Object.keys(p.attrs).every(function (a) { return x[a] === bon[a]; }); }).length;
    return nb === 1 && p.choix[p.reponse] === bon ? '' : 'propositions en double';
  },
  nombres: function (p) {
    var s = L.suites.resoudreNombres(p.termes, p.trou, p.grand);
    return s.length === 1 && s[0] === p.termes[p.trou] ? '' : 'suite ambiguë (' + s.join(',') + ')';
  },
  matrice: function (p) {
    var s = L.suites.resoudreMatrice(p), bon = p.cases[p.trou]; if (!s.unique) return 'matrice ambiguë';
    if (s.reponse.f !== bon.f || s.reponse.c !== bon.c || s.reponse.n !== bon.n) return 'réponse fausse';
    return p.choix.filter(function (x) { return x.f === bon.f && x.c === bon.c && x.n === bon.n; }).length === 1 ? '' : 'propositions en double';
  },
  pesees: function (p) {
    var r = L.balance.reponses(p.n, p.pesees, p.question);
    return r.length === 1 && r[0] === p.reponse ? '' : 'pesées ambiguës';
  },
  balance: function (p) {
    // la bonne stratégie garantit de trouver ; et une pesée de moins ne suffit pas (sinon ce n'est pas un casse-tête)
    if (L.balance.pireCas(p.n, p.pesees) !== 1) return 'impossible à coup sûr';
    if (L.balance.pireCas(p.n, p.pesees - 1) === 1) return 'trop facile';
    // on joue la bonne stratégie (trois tas égaux) contre la balance maligne : il doit rester un seul suspect
    var s = [], i, k; for (i = 0; i < p.n; i++) s.push(i);
    for (k = p.pesees; k > 0; k--) { var t = Math.ceil(s.length / 3); s = L.balance.peser(s, s.slice(0, t), s.slice(t, 2 * t), k - 1).suspects; }
    if (s.length !== 1) return 'la bonne stratégie échoue';
    // et une stratégie maladroite (un contre un) ne doit pas suffire
    var s2 = []; for (i = 0; i < p.n; i++) s2.push(i);
    for (k = p.pesees; k > 0; k--) s2 = L.balance.peser(s2, [s2[0]], [s2[1]], k - 1).suspects;
    return p.n > 3 && s2.length === 1 ? 'une mauvaise stratégie réussit' : '';
  }
};
preuves.deduction = preuves.maisons;

// la montée : dans chaque sorte de casse-tête, la taille ne redescend pas ; à 4 ans, sept pièces au plus à choisir
[4, 7].forEach(function (age) {
  var vu = {}, bon = true;
  N[age].forEach(function (niv) {
    var t = niv.type === 'grille' ? niv.spec.n * 100 + niv.trous : niv.type === 'tableau' ? niv.trous : niv.type === 'laby' ? niv.min : 0;
    if (t < (vu[niv.type] || 0)) bon = false; vu[niv.type] = t;
    if (age === 4 && niv.type === 'tableau' && niv.trous + niv.leurres > 6) bon = false;
  });
  dire(bon, age + ' ans : la taille monte sans revenir en arrière');
  dire(/^Défi/.test(N[age][N[age].length - 1].nom), age + ' ans : le dernier parterre est annoncé comme un défi');
});
var LISTES = { 4: N[4], 7: N[7], 9: N.grands, 3: N[4].map(N.petit) };
// les grandes énigmes et celles de trois ans : assez de parterres, des âges qui montent, et de tout petits choix à trois ans
dire(N.grands.length === 10 && N.ages[4].length === N[4].length && N.ages[7].length === N[7].length + N.grands.length && [4, 7].every(function (a) { return N.ages[a].every(function (x, i, t) { return !i || x > t[i - 1]; }); }), 'les âges habituels montent, un par parterre');
dire(LISTES[3].every(function (n) { return (n.trous || 0) <= 2 && (n.n || 2) <= 2 && !n.manches; }), '3 ans : deux trous, deux maisons, une manche au plus');
[4, 7, 9, 3].forEach(function (age) {
  console.log('\n=== ' + age + ' ans : ' + LISTES[age].length + ' parterres ===');
  LISTES[age].forEach(function (niv, i) {
    var rates = {}, nbRates = 0, vus = {}, places = {}, nbChoix = 0, t0 = Date.now(), manches = niv.manches || 1, n = 0;
    for (var k = 0; k < PAR; k++) {
      var rnd = L.alea(age * 100000 + i * 1000 + k + 1), manche = k % manches, p = L.creer(niv, manche, rnd), pb;
      n++; total++;
      if (!p) pb = 'le générateur a renoncé'; else pb = preuves[niv.type](p, niv);
      if (pb) { nbRates++; rates[pb] = (rates[pb] || 0) + 1; }
      else { vus[JSON.stringify(p)] = 1; if (typeof p.reponse === 'number') { places[p.reponse] = (places[p.reponse] || 0) + 1; nbChoix = Math.max(nbChoix, p.choix.length); } }
    }
    // la bonne réponse ne doit pas avoir de place préférée parmi les propositions : chaque place sert, aucune plus d'une fois sur deux
    var placesOk = !nbChoix || (Object.keys(places).length === nbChoix && Object.keys(places).every(function (k) { return places[k] < n * 0.5; }));
    if (!placesOk) { nbRates++; rates['bonne réponse mal répartie ' + JSON.stringify(places)] = 1; }
    var varies = Object.keys(vus).length, ms = Math.round((Date.now() - t0) / n);
    // « renouvelés » : sauf pour la balance (dont l'énoncé est fixe), on veut beaucoup de casse-tête différents
    var assezVaries = niv.type === 'balance' || varies >= Math.min(n * 0.5, niv.type === 'pesees' ? 6 : niv.type === 'maisons' ? (niv.n === 2 ? 4 : 30) : 40);
    dire(!nbRates && assezVaries, (i + 1) + '. ' + niv.nom + ' (' + niv.type + ') : ' + (n - nbRates) + '/' + n + ' à solution unique prouvée, ' + varies + ' différents, ' + ms + ' ms pièce' +
      (nbRates ? ' — ' + JSON.stringify(rates) : ''));
  });
});

// quelques vérités sur la balance maligne
console.log('\n=== balance ===');
dire(L.balance.pireCas(9, 2) === 1 && L.balance.pireCas(10, 2) === 2 && L.balance.pireCas(3, 1) === 1 && L.balance.pireCas(4, 1) === 2, '9 objets en 2 pesées : faisable ; 10 : non. 3 en 1 : faisable ; 4 : non');

console.log('\n' + total + ' casse-tête fabriqués, ' + erreurs + ' parterre(s) en défaut');
process.exit(erreurs ? 1 : 0);
