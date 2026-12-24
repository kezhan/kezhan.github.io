// node verifier.js : tire des centaines d'exercices par étape et recalcule chaque réponse sans se servir du tirage
// (on recompte un par un, on additionne les rangées, on distribue les parts). Vérifie aussi les choix proposés,
// les bornes de chaque étape et la mémoire des tables (les produits ratés reviennent plus souvent). Code 1 si un souci.
'use strict';
var T = require('./exercices.js');
var soucis = 0, total = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }
function entier(x) { return typeof x === 'number' && x === Math.floor(x); }

// --- recalculer la réponse, à la main ---
function compter(n) { var c = 0; for (var i = 0; i < n; i++) c++; return c; }                       // compter un par un
function rangees(a, b) { var s = 0; for (var r = 0; r < a; r++) for (var c = 0; c < b; c++) s++; return s; }   // a rangées de b cases
function distribuer(tot, parts) {                                                                    // une part à chacun, tour après tour
  var t = [], i, reste = tot; for (i = 0; i < parts; i++) t.push(0);
  while (reste >= parts) { for (i = 0; i < parts; i++) { t[i]++; reste--; } }
  return reste === 0 ? t[0] : NaN;
}
function paquetsPour(a, p) { var n = 0, s = 0; while (s < p) { s += a; n++; } return s === p ? n : NaN; }    // combien de paquets de a pour faire p
function resoudre(ex) {
  switch (ex.t) {
    case 'mettre': case 'autant': case 'combien': return compter(ex.n);
    case 'plusun': return compter(ex.n) + 1;
    case 'paires': var s = 0; for (var p = 0; p < ex.p; p++) s += 2; return s;
    case 'double': return compter(ex.n) + compter(ex.n);
    case 'sauts': var l = [], v = 0; while (v + ex.pas <= ex.max) { v += ex.pas; l.push(v); } return l;
    case 'partage': case 'division': return distribuer(ex.total, ex.parts);
    case 'groupes': case 'rect': case 'fois': return rangees(ex.a, ex.b);
    case 'horloge': return rangees(ex.k, 5);
    case 'tourne': return rangees(ex.b, ex.a);
    case 'egal': var m; for (m = 1; m <= 100; m++) if (rangees(ex.b, m) === rangees(ex.a, ex.b)) return m; return NaN;
    case 'trou': return paquetsPour(ex.a, ex.p);
    case 'doigts': return ex.dizaines * 10 + ex.unites;     // l'astuce : les doigts avant, les doigts après
  }
  return NaN;
}
function pareil(a, b) { return Array.isArray(a) ? Array.isArray(b) && a.length === b.length && a.every(function (x, i) { return x === b[i]; }) : a === b; }

// --- ce que chaque type doit respecter (au-delà de la réponse) ---
function regles(ex, age) {
  var r = [];
  function il(faut, quoi) { if (!faut) r.push(quoi); }
  if (ex.choix) {
    il(ex.choix.indexOf(ex.rep) >= 0 && ex.choix.filter(function (x) { return x === ex.rep; }).length === 1, 'la réponse doit être une fois dans les choix');
    il(ex.choix.length === 3, 'trois choix, pas plus, à 4 ans');
    il(ex.choix.every(function (x, i) { return entier(x) && x >= 1 && x <= 12 && ex.choix.indexOf(x) === i; }), 'choix entiers, distincts, de 1 à 12');
    il(ex.choix.every(function (x, i) { return !i || x > ex.choix[i - 1]; }), 'choix rangés');
  }
  if (age === '4') {
    il(ex.t === 'sauts' || (entier(ex.rep) && ex.rep >= 1 && ex.rep <= 10), 'à 4 ans, réponse de 1 à 10');
    if (ex.t === 'mettre' || ex.t === 'autant') il(ex.stock >= ex.n + 2 && ex.stock <= 9, 'il doit rester de quoi se tromper sur l’étagère');
    if (ex.t === 'autant') il(ex.modele !== ex.ing, 'deux ingrédients différents');
    if (ex.t === 'double') il(ex.n >= 1 && ex.n <= 5, 'doubles jusqu’à 5 + 5');
    if (ex.t === 'sauts') il(ex.max % 2 === 0 && ex.max >= 6 && ex.max <= 12 && ex.rep[ex.rep.length - 1] === ex.max, 'les sauts arrivent pile');
    if (ex.t === 'partage') il(ex.total <= 10 && ex.total % ex.parts === 0 && ex.rep >= 2, 'partage juste, 10 biscuits au plus');
    if (ex.t === 'paires') il(ex.p >= 2 && ex.p <= 5, '2 à 5 paires');
  } else {
    il(entier(ex.rep) && ex.rep >= 1 && ex.rep <= 100, 'réponse de 1 à 100');
    if (ex.t === 'rect') il(ex.a !== ex.b && ex.a <= 6 && ex.b <= 6 && ex.a >= 2 && ex.b >= 2, 'rectangle non carré dans le quadrillage 6 × 6');
    if (ex.t === 'fois' || ex.t === 'groupes') il(ex.a >= 2 && ex.a <= 10 && ex.b >= 2 && ex.b <= 10, 'facteurs de 2 à 10');
    if (ex.t === 'groupes') il(ex.b <= 9, 'au plus 9 bulles par fiole');
    if (ex.t === 'tourne' || ex.t === 'egal') il(ex.a !== ex.b, 'deux nombres différents à échanger');
    if (ex.t === 'tourne') il(ex.p === rangees(ex.a, ex.b), 'le produit connu est juste');
    if (ex.t === 'trou') il(ex.p === rangees(ex.a, ex.rep) && (ex.pos === 1 || ex.pos === 2), 'a × trou = p');
    if (ex.t === 'doigts') il(ex.k >= 1 && ex.k <= 10 && ex.dizaines + ex.unites === 9 && ex.rep === rangees(9, ex.k), 'neuf doigts levés, et 9 × k');
    if (ex.t === 'division') il(rangees(ex.parts, ex.rep) === ex.total && ex.rep >= 2, 'division exacte');
    if (ex.t === 'horloge') il(ex.k >= 1 && ex.k <= 11, 'un nombre de l’horloge, sauf le 12 (0 ou 60 minutes)');
  }
  return r;
}

// --- les bornes de chaque étape, dans l'ordre où l'enfant les joue : la plus grande réponse possible, au début puis à la fin ---
var BORNES = { '4': [[3, 5], [5, 7], [5, 8], [6, 6], [6, 8], [6, 6], [8, 10], [3, 4], [6, 10], [12, 12]],
  '7': [[25, 25], [30, 30], [100, 100], [55, 55], [90, 90], [40, 40], [10, 10], [6, 10], [80, 80], [90, 90], [90, 90], [100, 100]] };
function taille(ex) { return Array.isArray(ex.rep) ? ex.max : ex.rep; }
function bornes(age, n) {
  var r = T.alea(77 + n), max = [0, 0], nb = T.ETAPES[age][n].nb;
  for (var g = 0; g < 3000; g++) { var f = g % 2, i = f ? nb - 1 - (g >> 1) % 2 : 0, x = taille(T.tirer(age, n, r, i, null)); if (x > max[f]) max[f] = x; }
  return max;
}
var TIRAGES = 400;
['4', '7'].forEach(function (age) {
  console.log(age + ' ans');
  T.ETAPES[age].forEach(function (e, n) {
    var faux = [], types = {}, cles = {}, suite = 0, precedent = null;
    for (var g = 0; g < TIRAGES; g++) {
      var r = T.alea(1000 * (n + 1) + g + (age === '7' ? 50000 : 0)), i = g % 9;
      var ex = T.tirer(age, n, r, i, precedent);
      total++;
      var vrai = resoudre(ex);
      if (!pareil(vrai, ex.rep)) faux.push(JSON.stringify(ex) + ' → recalculé ' + JSON.stringify(vrai));
      regles(ex, age).forEach(function (x) { faux.push(JSON.stringify(ex) + ' → ' + x); });
      if (T.cle(ex) === T.cle(precedent)) suite++;
      types[ex.t] = (types[ex.t] || 0) + 1; cles[T.cle(ex)] = 1; precedent = ex;
    }
    var nb = Object.keys(cles).length;
    dit(!faux.length && nb >= 3 && suite === 0 && e.nb >= 3,
      (n + 1) + '. ' + e.titre + ' : ' + TIRAGES + ' tirages, ' + nb + ' exercices différents (' + Object.keys(types).join(', ') + '), ' + e.nb + ' à réussir' +
      (suite ? ', ' + suite + ' RÉPÉTITIONS immédiates' : '') + (faux.length ? '\n         ' + faux.slice(0, 5).join('\n         ') : ''));
  });
  T.ETAPES[age].forEach(function (e, n) {
    var m = bornes(age, n), b = BORNES[age][n];
    dit(m[0] <= b[0] && m[1] <= b[1], (n + 1) + '. réponses jusqu’à ' + m[0] + ' au début, ' + m[1] + ' à la fin (permis : ' + b.join(' puis ') + ')');
  });
  dit(T.ETAPES[age].map(function (e, n) { return T.memo(age, n); }).sort(function (a, b) { return a - b; }).every(function (x, k) { return x === k; }), 'chaque étape garde sa propre case dans la sauvegarde');
  dit(T.ETAPES[age].length >= 10, T.ETAPES[age].length + ' étapes');
});

// les tables demandées par l'énoncé sont toutes couvertes par une étape, dans l'ordre 2-5-10, puis 3-4, puis 6 à 9
(function () {
  var vues = {}, ordre = [];
  T.ETAPES['7'].forEach(function (e) { (e.tables || []).forEach(function (t) { if (!vues[t]) { vues[t] = 1; ordre.push(t); } }); });
  dit([2, 3, 4, 5, 6, 7, 8, 9, 10].every(function (t) { return vues[t]; }) && Math.max(ordre.indexOf(2), ordre.indexOf(5), ordre.indexOf(10)) < Math.min(ordre.indexOf(3), ordre.indexOf(4)) &&
    Math.max(ordre.indexOf(3), ordre.indexOf(4)) < Math.min(ordre.indexOf(6), ordre.indexOf(7), ordre.indexOf(8), ordre.indexOf(9)), 'ordre des tables : ' + ordre.join(', '));
})();

// --- la mémoire des tables ---
console.log('Le tableau magique (répétition espacée)');
(function () {
  var toutes = [2, 3, 4, 5, 6, 7, 8, 9, 10], l = T.faits(toutes), r = T.alea(7), faux = [];
  dit(l.length === 45, l.length + ' produits de 2 × 2 à 10 × 10 (a ≤ b)');
  dit(T.faits([2, 5, 10]).every(function (n) { var p = n.split('x').map(Number); return [2, 5, 10].indexOf(p[0]) >= 0 || [2, 5, 10].indexOf(p[1]) >= 0; }) && T.faits([2, 5, 10]).length === 24, 'tables 2, 5, 10 seules : 24 produits, tous dans ces tables');
  dit(T.tablesOuvertes([]).join() === '2,5,10' && T.tablesOuvertes([1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]).join() === toutes.join(), 'les tables s’ouvrent avec les étapes réussies');
  l.forEach(function (n) { for (var k = 0; k < 6; k++) { var q = T.questionFait(n, r), p = n.split('x').map(Number); total++; if (rangees(q.a, q.b) !== q.rep || q.rep !== rangees(p[0], p[1]) || T.nomFait(q.a, q.b) !== n) faux.push(n); } });
  dit(!faux.length, 'chaque produit du tableau : question et réponse recalculées (' + l.length * 6 + ' questions)' + (faux.length ? ' ' + faux.join(' ') : ''));

  // un élève qui sait tout sauf 7 × 8 et 6 × 9 : ces deux produits doivent revenir bien plus souvent que les autres
  var m = {}, vus = {}, tour = 0, durs = { '7x8': 1, '6x9': 1 }, suiteMax = 0, dernier = '', N = 3000, i;
  for (i = 0; i < N; i++) {
    var n = T.choisirFait(m, toutes, r, tour); tour++;
    if (n === dernier) suiteMax++;
    dernier = n; vus[n] = (vus[n] || 0) + 1;
    T.noterFait(m, n, !durs[n], tour);
  }
  var moyenne = (N - vus['7x8'] - vus['6x9']) / 43;
  dit(vus['7x8'] > 4 * moyenne && vus['6x9'] > 4 * moyenne, 'produits ratés : 7 × 8 posé ' + vus['7x8'] + ' fois, 6 × 9 ' + vus['6x9'] + ' fois, les autres ' + moyenne.toFixed(1) + ' fois en moyenne');
  dit(l.every(function (x) { return vus[x] > 0; }) && suiteMax === 0, 'aucun produit oublié, jamais deux fois de suite le même');
  dit(l.every(function (x) { return durs[x] ? m[x].b === 1 : m[x].b === T.BOITE_MAX; }), 'les produits sus montent en boîte ' + T.BOITE_MAX + ', les ratés restent en boîte 1');
  // un produit raté puis réussi trois fois de suite quitte la zone « à revoir »
  var f = T.noterFait({}, '3x4', false, 1), mm = { '3x4': f };
  T.noterFait(mm, '3x4', true, 2); T.noterFait(mm, '3x4', true, 3); T.noterFait(mm, '3x4', true, 4);
  dit(mm['3x4'].b === 4 && mm['3x4'].r === 0, 'raté puis réussi trois fois : boîte ' + mm['3x4'].b + ', plus de marque « à revoir »');
})();

console.log('\n' + total + ' exercices tirés et recalculés, ' + soucis + ' souci' + (soucis > 1 ? 's' : ''));
process.exit(soucis ? 1 : 0);
