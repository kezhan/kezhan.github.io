// node verifier.js [nombre] : fabrique des centaines de casse-tête pour chaque parterre des deux âges et prouve, avec un
// solveur indépendant du générateur, que chacun a exactement une solution (et que l'aide sait toujours avancer).
// Sort avec un code d'erreur au moindre écart.
'use strict';
var L = require('./logique.js'), N = require('./annees.js');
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
// ---------- the school steps (K52): each proof is worked out again here, without the makers' own solvers ----------
function permutations(n) { if (!n) return [[]]; var r = []; permutations(n - 1).forEach(function (p) { for (var i = 0; i < n; i++) { var q = p.slice(); q.splice(i, 0, n - 1); r.push(q); } }); return r; }
function chercher(dep, suivants, fini) { var vus = {}, rang = [dep], n = 0; vus[dep] = 1; while (rang.length) { if (rang.some(fini)) return n; var neuf = []; rang.forEach(function (e) { suivants(e).forEach(function (x) { if (!vus[x]) { vus[x] = 1; neuf.push(x); } }); }); rang = neuf; n++; } return -1; }
function periodique(s, max) { for (var p = 1; p <= max; p++) if (s.every(function (x, i) { return i < p || x === s[i - p]; })) return p; return 0; }
function dedans(cr, x) { var oui = x[cr.k] === cr.v; return cr.non ? !oui : oui; }
preuves.collier = function (p) {
  if (!p.suite.every(function (x, i) { return x === p.motif[i % p.motif.length]; }) || p.suite.length < 2 * p.motif.length) return 'le motif ne revient pas deux fois';
  if (p.mode === 'suite') { var vu = p.suite.slice(0, p.trou), t = {}; for (var q = 1; q <= p.trou / 2; q++) if (periodique(vu, q) && vu.every(function (x, i) { return i < q || x === vu[i - q]; })) t[p.suite.slice(p.trou).map(function (x, i) { return vu[(p.trou + i) % q]; })] = 1; if (Object.keys(t).length !== 1 || !t[p.suite.slice(p.trou)]) return 'plusieurs suites possibles'; }
  if (p.mode === 'erreur') { var n = Math.max.apply(0, p.suite) + 1, ok = [], i, v; for (i = 0; i < p.vu.length; i++) for (v = 0; v < n; v++) if (v !== p.vu[i]) { var s = p.vu.slice(); s[i] = v; if (periodique(s, Math.floor(s.length / 2)) > 1) ok.push(i + ':' + v); } if (ok.join() !== p.faux + ':' + p.suite[p.faux]) return 'plusieurs erreurs possibles ' + ok; }
  if (p.mode === 'traduire' && p.fleurs.length <= p.motif.filter(function (x, i, t) { return t.indexOf(x) === i; }).length) return 'pas de fleur en trop';
};
preuves.cerceaux = function (p) {
  var z = {}; p.pieces.forEach(function (x) { z[p.cercles.map(function (c) { return +dedans(c, x); }).join('')] = 1; }); if (Object.keys(z).length !== 1 << p.cercles.length) return 'une partie reste vide';
  if (new Set(p.pieces.map(JSON.stringify)).size !== p.pieces.length) return 'deux pièces pareilles';
  if (p.devine) { var n = 0; p.choix.forEach(function (a, i) { p.choix.forEach(function (b, j) { if (i !== j && p.pieces.every(function (x) { return dedans(a, x) === dedans(p.cercles[0], x) && dedans(b, x) === dedans(p.cercles[1], x); })) n++; }); }); if (n !== 1) return n + ' étiquetages possibles'; }
};
preuves.file = function (p) {
  var ok = permutations(p.n).filter(function (o) { return p.indices.every(function (c) { var a = o[c.a], b = o[c.b]; return c.t === 'oui' ? a === c.h : c.t === 'non' ? a !== c.h : c.t === 'gauche' ? a + 1 === b : c.t === 'avant' ? a < b : Math.abs(a - b) === 1; }); });
  if (ok.length !== 1 || String(ok[0]) !== String(p.sol)) return ok.length + ' files possibles';
};
preuves.pots = function (p) {
  var m = chercher(p.dep, function (e) { var r = [], i, t; e = String(e).split(',').map(Number); for (i = 0; i < p.n; i++) if (e.indexOf(e[i]) === i) for (t = 0; t < 3; t++) if (t !== e[i] && (e.indexOf(t) < 0 || e.indexOf(t) > i)) { var q = e.slice(); q[i] = t; r.push(q); } return r; }, function (e) { return String(e).split(',').every(function (x) { return x === '2'; }); });
  if (m !== p.mini || m < 1) return 'plus court chemin : ' + m + ' et non ' + p.mini;
};
preuves.traversee = function (p) {
  var n = p.qui.length, m = chercher(p.dep, function (e) { e = String(e).split(',').map(Number); var r = [], k; for (k = 0; k < 1 << n; k++) { var v = []; for (var i = 0; i < n; i++) if (k >> i & 1) v.push(i); if (v.length > p.places || !v.length && !p.rameur || v.some(function (i) { return e[i] !== e[n]; })) continue;
    var q = e.slice(); v.forEach(function (i) { q[i] = 1 - q[i]; }); q[n] = 1 - q[n]; var mal = [0, 1].some(function (b) { function nb(x) { return p.qui.filter(function (y, i) { return y === x && q[i] === b; }).length; } return p.cas === 'trio' ? b !== q[n] && nb('lapin') && (nb('renard') || nb('carotte')) : nb('lapin') && nb('renard') > nb('lapin'); }); if (!mal) r.push(q); } return r; },
  function (e) { return String(e).split(',').every(function (x) { return x === '1'; }); });
  if (m !== p.mini || m !== (p.cas === 'trio' ? 7 : 11)) return 'plus petit nombre de voyages : ' + m;
};
preuves.tous = function (p, niv) {
  var a = p.choix.length, n = p.sorte === 'tenues' ? p.choix[0].length * p.choix[1].length : p.sorte === 'paires' ? a * (a - 1) / 2 : p.repete ? Math.pow(a, p.places) : a * (a - 1) * (p.places > 2 ? a - 2 : 1);
  if (p.sol.length !== n || new Set(p.sol).size !== n) return p.sol.length + ' façons au lieu de ' + n;
};
preuves.seaux = function (p) {
  var A = p.seaux[0], B = p.seaux[1], m = chercher([0, 0], function (e) { e = String(e).split(',').map(Number); var a = e[0], b = e[1], x = Math.min(a, B - b), y = Math.min(b, A - a); return [[A, b], [a, B], [0, b], [a, 0], [a - x, b + x], [a + y, b - y]]; }, function (e) { return String(e).split(',').indexOf(String(p.but)) >= 0; });
  if (m !== p.mini || m < 2) return 'plus court chemin : ' + m + ' et non ' + p.mini;
};
preuves.petales = function (p) {             // who wins, worked out from the end
  var g = [false], i, k; for (i = 1; i <= p.n; i++) { g[i] = false; for (k = 1; k <= Math.min(p.k, i); k++) if (!g[i - k]) g[i] = true; if (g[i] !== !!L.annees.bonCoup(i, p.k) || g[i] && g[i - L.annees.bonCoup(i, p.k)]) return 'le bon coup est faux pour ' + i; }
  if (!p.libre && !g[p.n]) return 'l’enfant commence et ne peut pas gagner';
};
preuves.etiquettes = function (p) {
  var ok = []; for (var c = 0; c < p.n; c++) if (p.dits.filter(function (d, i) { var la = d.c === undefined ? i : d.c; return /^pas/.test(d.t) ? la !== c : la === c; }).length === p.vraies) ok.push(c); if (ok.length !== 1 || ok[0] !== p.sol) return ok.length + ' coffres possibles';
};
var FORMULES = { tour: function (n) { return n; }, tour2: function (n) { return 2 * n - 1; }, escalier: function (n) { return n * (n + 1) / 2; }, equerre: function (n) { return 2 * n - 1; }, te: function (n) { return 3 * n - 2; }, carre: function (n) { return n * n; }, rectangle: function (n) { return n * (n + 1); }, croix: function (n) { return 4 * n - 3; }, cadre: function (n) { return 4 * n + 4; } };
preuves.grandit = function (p) {
  var f = FORMULES[p.figure]; if (!f || p.figs.some(function (q, i) { return q.length !== f(i + 1); }) || p.but.length !== f(4) || p.nombres.join() !== [1, 2, 3, 4].map(f).join() || p.total !== (p.rang ? f(p.rang) : 0)) return 'le compte des carreaux est faux (' + p.figure + ')';
  var b = L.annees.boite(p.but); if (b.w > p.w || b.h > p.h) return 'la figure ne tient pas dans le cadre';
};
// every bed has its place in one step and only one, and each step brings new kinds of puzzle
var places = {}; N.ETAPES.forEach(function (e, m) { e.l.forEach(function (i) { var k = e.g + ':' + i; places[k] = (places[k] || 0) + 1; }); dire(e.l.length >= 9 && e.l.every(function (i) { return !!N.tout[e.g][i]; }), 'étape ' + (m || '★') + ' : ' + e.l.length + ' parterres, ' + new Set(e.l.map(function (i) { return N.tout[e.g][i].type; })).size + ' sortes d’énigmes'); });
dire(Object.keys(places).length === N.tout[4].length + N.tout[7].length && Object.keys(places).every(function (k) { return places[k] === 1; }), 'chaque parterre est dans une étape, et une seule');
dire([3, 5, 6, 7, 8, 9, 10, 12].map(N.depart).join('') === '00123455', 'chaque âge commence à son étape');
var CHEMINS = /^(pots|traversee|seaux|petales|grandit|tous)$/;      // few starts, but many ways to go
var LISTES = { 4: N[4], 7: N[7], 9: N.grands, 3: N[4].map(N.petit), plus4: N.plus4, plus7: N.plus7, plus3: N.plus4.map(N.petit) }, CODE = { plus4: 11, plus7: 12, plus3: 13 };
// les grandes énigmes et celles de trois ans : assez de parterres, des âges qui montent, et de tout petits choix à trois ans
dire(N.grands.length === 10 && N.ages[4].length === N[4].length && N.ages[7].length === N[7].length + N.grands.length && [4, 7].every(function (a) { return N.ages[a].every(function (x, i, t) { return !i || x > t[i - 1]; }); }), 'les âges habituels montent, un par parterre');
dire(LISTES[3].every(function (n) { return (n.trous || 0) <= 2 && (n.n || 2) <= 2 && !n.manches; }), '3 ans : deux trous, deux maisons, une manche au plus');
[4, 7, 9, 3, 'plus4', 'plus7', 'plus3'].forEach(function (age) {
  console.log('\n=== ' + (CODE[age] ? 'nouvelles énigmes, ' + age.replace('plus', 'liste ') : age + ' ans') + ' : ' + LISTES[age].length + ' parterres ===');
  LISTES[age].forEach(function (niv, i) {
    var rates = {}, nbRates = 0, vus = {}, places = {}, nbChoix = 0, t0 = Date.now(), manches = niv.manches || 1, n = 0;
    for (var k = 0; k < PAR; k++) {
      var rnd = L.alea((CODE[age] || age) * 100000 + i * 1000 + k + 1), manche = k % manches, p = L.creer(niv, manche, rnd), pb;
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
    var assezVaries = niv.type === 'balance' || CHEMINS.test(niv.type) || varies >= Math.min(n * 0.5, niv.type === 'pesees' ? 6 : niv.type === 'maisons' ? (niv.n === 2 ? 4 : 30) : 40);
    dire(!nbRates && assezVaries, (i + 1) + '. ' + niv.nom + ' (' + niv.type + ') : ' + (n - nbRates) + '/' + n + ' à solution unique prouvée, ' + varies + ' différents, ' + ms + ' ms pièce' +
      (nbRates ? ' — ' + JSON.stringify(rates) : ''));
  });
});

// quelques vérités sur la balance maligne
console.log('\n=== balance ===');
dire(L.balance.pireCas(9, 2) === 1 && L.balance.pireCas(10, 2) === 2 && L.balance.pireCas(3, 1) === 1 && L.balance.pireCas(4, 1) === 2, '9 objets en 2 pesées : faisable ; 10 : non. 3 en 1 : faisable ; 4 : non');

console.log('\n' + total + ' casse-tête fabriqués, ' + erreurs + ' parterre(s) en défaut');
process.exit(erreurs ? 1 : 0);
