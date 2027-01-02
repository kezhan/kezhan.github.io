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
    case 'dizaines': case 'coupe': case 'deux': return rangees(ex.a, ex.b);
    case 'virgule': var t10 = rangees(ex.d, ex.b); return t10 % 10 ? NaN : distribuer(t10, 10);              // ex.d dixièmes, ex.b fois, puis dix dixièmes font 1
    case 'priorite': return ex.par ? rangees(ex.a, ex.c) + rangees(ex.b, ex.c) : compter(ex.a) + rangees(ex.b, ex.c);
    case 'reste': var pleines = 0, r2 = ex.total; while (r2 >= ex.parts) { r2 -= ex.parts; pleines++; } return ex.quoi === 'reste' ? r2 : pleines;
    // les étapes ajoutées par K52
    case 'dbl': return compter(ex.n) + compter(ex.n);
    case 'part': case 'grandiv': return distribuer(ex.total, ex.parts);
    case 'paquets': return paquetsPour(ex.parts, ex.total);
    case 'suite': var v3 = 0; for (var k3 = 0; k3 <= ex.n; k3++) v3 += ex.pas; return v3;
    case 'signe': case 'usuel': case 'x48': case 'f10': return rangees(ex.a, ex.b);
    case 'demi': return distribuer(ex.n, 2);
    case 'd10': return distribuer(ex.a, ex.b);
    case 'multi': return ex.l.filter(function (n) { return paquetsPour(ex.d, n) > 0; }).sort(function (a, b) { return a - b; });
    case 'ruse': return rangees(ex.a, dixiemes(ex.b)) / 10;
    case 'dfois': return rangees(ex.d, ex.b) / 10;
    case 'ddiv': return distribuer(ex.total * 100, ex.parts) / 100;      // en centièmes, le partage tombe juste
    case 'pb': return histoire(ex);
  }
  return NaN;
}
function dixiemes(x) { return Number((x + '.0').split('.').slice(0, 2).join('')); }                   // 0,5 → 5 dixièmes ; 25 → 250 dixièmes
function histoire(ex) {      // on joue l'histoire, objet par objet
  var n, reste;
  switch (ex.g) {
    case 'fois': case 'plus': return rangees(ex.a, ex.b);
    case 'parts': case 'moins': return distribuer(ex.total, ex.parts);
    case 'groupe': return paquetsPour(ex.parts, ex.total);
    case 'deux': n = rangees(ex.a, ex.b); for (var c = 0; c < ex.c; c++) n += ex.h ? -1 : 1; return n;
    case 'tous': for (n = 0, reste = ex.total; reste > 0; n++) reste -= ex.parts; return n;      // des barques jusqu'à ce que plus personne n'attende
    case 'pleins': for (n = 0, reste = ex.total; reste >= ex.parts; n++) reste -= ex.parts; return n;
    case 'dehors': for (reste = ex.total; reste >= ex.parts;) reste -= ex.parts; return reste;
    case 'prop': return rangees(ex.a, distribuer(ex.total, ex.n));
  }
  return NaN;
}
function pareil(a, b) { return Array.isArray(a) ? Array.isArray(b) && a.length === b.length && a.every(function (x, i) { return x === b[i]; }) : a === b; }

// --- ce que chaque type doit respecter (au-delà de la réponse) ---
function regles(ex, age, grand, petit) {
  var r = [];
  function il(faut, quoi) { if (!faut) r.push(quoi); }
  if (ex.choix) {
    il(ex.choix.indexOf(ex.rep) >= 0 && ex.choix.filter(function (x) { return x === ex.rep; }).length === 1, 'la réponse doit être une fois dans les choix');
    il(ex.choix.length === (petit ? 2 : 3), 'trois choix, pas plus, à 4 ans ; deux avant');
    il(ex.choix.every(function (x, i) { return entier(x) && x >= 1 && x <= 12 && ex.choix.indexOf(x) === i; }), 'choix entiers, distincts, de 1 à 12');
    il(ex.choix.every(function (x, i) { return !i || x > ex.choix[i - 1]; }), 'choix rangés');
  }
  if (age === '4') {
    il(ex.t === 'sauts' || (entier(ex.rep) && ex.rep >= 1 && ex.rep <= 10), 'à 4 ans, réponse de 1 à 10');
    if (ex.t === 'mettre' || ex.t === 'autant') il(ex.stock >= ex.n + 2 && ex.stock <= 9, 'il doit rester de quoi se tromper sur l’étagère');
    if (ex.t === 'autant') il(ex.modele !== ex.ing, 'deux ingrédients différents');
    if (ex.t === 'double') il(ex.n >= 1 && ex.n <= 5, 'doubles jusqu’à 5 + 5');
    if (ex.t === 'sauts') il(ex.max % 2 === 0 && ex.max >= (petit ? 4 : 6) && ex.max <= 12 && ex.rep[ex.rep.length - 1] === ex.max, 'les sauts arrivent pile');
    if (ex.t === 'partage') il(ex.total <= 10 && ex.total % ex.parts === 0 && ex.rep >= 2, 'partage juste, 10 biscuits au plus');
    if (ex.t === 'paires') il(ex.p >= 2 && ex.p <= 5, '2 à 5 paires');
    if (petit) il((ex.t === 'sauts' ? ex.max : ex.rep) <= 8 && (!ex.n || ex.n <= 4), 'avant 4 ans, on ne dépasse pas 4 objets à compter, 8 en tout');
  } else if (/^(dbl|part|paquets|suite|signe|usuel|demi|f10|d10|x48|multi|grandiv|ruse|dfois|ddiv|pb)$/.test(ex.t)) {
    if (ex.t !== 'multi') il(ex.virg ? ex.rep > 0 && ex.rep < 10000 && Math.abs(ex.rep * 100 - Math.round(ex.rep * 100)) < 1e-6 && String(ex.rep).length <= 6 : entier(ex.rep) && ex.rep >= 1 && ex.rep <= 99000, 'une réponse qui se tape');
    if (ex.t === 'dbl') il(ex.n <= 20, 'doubles jusqu’à 20 + 20');
    if (ex.t === 'part') il(ex.total <= 30 && ex.rep >= 2 && (!ex.moitie || ex.parts === 2), 'au plus 30 objets à partager');
    if (ex.t === 'paquets') il(ex.total <= 30 && ex.rep >= 2 && ex.rep <= 6, 'au plus 30 objets, 6 bocaux');
    if (ex.t === 'suite') il([2, 5, 10].indexOf(ex.pas) >= 0 && ex.rep <= 100 && ex.n >= 3, 'de 2, 5 ou 10 en 10, jusqu’à 100, trois nombres déjà écrits');
    if (ex.t === 'signe') {
      var justes = ex.ecrits.filter(function (e) { return (e[1] === '×' ? rangees(e[0], e[2]) : e[0] + e[2]) === rangees(ex.a, ex.b); });
      il(ex.ecrits.length === 3 && justes.length === 1 && justes[0][0] === ex.a && justes[0][2] === ex.b, 'une seule écriture juste sur trois');
    }
    if (ex.t === 'demi') il(ex.n % 10 === 0 && ex.n <= 100, 'moitié d’une dizaine entière');
    if (ex.t === 'f10' || ex.t === 'd10') il([10, 100, 1000].indexOf(ex.b) >= 0, 'par 10, 100 ou 1 000');
    if (ex.t === 'multi') il(ex.l.length === 6 && ex.l.every(function (x, i) { return ex.l.indexOf(x) === i && x > ex.d; }) && ex.rep.length >= 2 && ex.rep.length <= 4, 'six nombres différents, de 2 à 4 multiples');
    if (ex.t === 'grandiv') il(ex.total <= 999 && ex.parts <= 9 && ex.rep > 10, 'un grand nombre à partager, moins de 1 000');
    if (ex.t === 'ruse') il([5, 9, 11, 25, 50, 0.5, 0.1].indexOf(ex.b) >= 0 && ((ex.b !== 5 && ex.b !== 50 && ex.b !== 0.5) || ex.a % 2 === 0) && (ex.b !== 25 || ex.a % 4 === 0), 'la ruse tombe juste');
    if (ex.t === 'dfois') il(ex.d % 10 !== 0 && ex.d < 100 && ex.b < 10, 'une décimale × un chiffre');
    if (ex.t === 'ddiv') il(ex.total % ex.parts !== 0 && ex.total > ex.parts, 'une vraie division à virgule');
    if (ex.t === 'pb') {
      il([0, 1, 2].indexOf(ex.h) >= 0, 'une histoire qui existe');
      if (/^(tous|pleins|dehors)$/.test(ex.g)) il(ex.total % ex.parts !== 0 && ex.total > ex.parts, 'un vrai reste');
      if (ex.g === 'prop') il(ex.n !== ex.a, 'deux nombres de potions différents');
      if (ex.g === 'deux' && ex.h) il(ex.c < rangees(ex.a, ex.b), 'on n’utilise pas plus que ce qu’on a');
    }
  } else if (grand) {
    il(entier(ex.rep) && ex.rep >= 1 && ex.rep <= 999, 'réponse de 1 à 999 (trois chiffres au clavier)');
    if (ex.t === 'dizaines') il(ex.b % 10 === 0 && ex.b >= 20 && ex.b <= 90 && ex.a >= 2 && ex.a <= 9, 'un chiffre × des dizaines');
    if (ex.t === 'coupe' || ex.t === 'deux') il(ex.a > 10 && ex.a < 100 && ex.a % 10 !== 0 && ex.b >= 2 && ex.b % 10 !== 0, 'deux morceaux à couper');
    if (ex.t === 'reste') il(ex.s >= 1 && ex.s < ex.parts && ex.total === rangees(ex.parts, ex.q) + ex.s && ex.q >= 2, 'un vrai reste, plus petit qu’une part');
    if (ex.t === 'virgule') il(ex.d % 10 !== 0 && ex.d < 100 && (ex.b === 10 || ex.b === 100), 'un nombre à une décimale');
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
  '7': [[25, 25], [30, 30], [100, 100], [55, 55], [90, 90], [40, 40], [10, 10], [6, 10], [80, 80], [90, 90], [90, 90], [100, 100],
    [450, 810], [60, 108], [145, 801], [5, 9], [99, 990], [361, 999], [90, 180], [999, 999],
    [20, 40], [10, 20], [100, 100], [10, 30], [10, 30], [25, 25], [100, 100], [990, 990], [70, 171], [50, 90],
    [990, 9900], [120, 360], [30, 72], [34, 81], [90, 90], [9900, 99000], [99, 90], [7, 10], [116, 891], [440, 968], [150, 600], [44, 4400], [15.6, 88.2], [7.5, 22.5], [50, 90]] };
function taille(ex) { return ex.t === 'multi' ? Math.max.apply(null, ex.l) : Array.isArray(ex.rep) ? ex.max : ex.rep; }
function grande(age, k) { return age === '7' && (k >= 12 && k < 20 || k === 28); }      // les étapes à grands nombres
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
      regles(ex, age, grande(age, n)).forEach(function (x) { faux.push(JSON.stringify(ex) + ' → ' + x); });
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

// --- le cran du joueur : à 3 ans, au milieu, et bien au-delà de l'âge de l'étape. Toujours une seule bonne réponse, et assez d'exercices différents ---
[3, 3.9, 5, 7, 9, 12].forEach(function (cran) {
  var faux = [], n = 0;
  ['4', '7'].forEach(function (age) { T.ETAPES[age].forEach(function (e, k) {
    var cles = {}, precedent = null, petit = age === '4' && cran < 4;
    for (var g = 0; g < 200; g++) {
      var ex = T.tirer(age, k, T.alea(31 * g + k), g % 6, precedent, cran); n++; total++;
      if (!pareil(resoudre(ex), ex.rep)) faux.push(JSON.stringify(ex)); regles(ex, age, grande(age, k), petit).forEach(function (x) { faux.push(JSON.stringify(ex) + ' → ' + x); });
      if (T.cle(ex) === T.cle(precedent)) faux.push('répétition immédiate : ' + e.titre); cles[T.cle(ex)] = 1; precedent = ex;
    }
    if (Object.keys(cles).length < 2 || T.but(age, k, cran) < 3) faux.push('trop peu d’exercices : ' + e.titre);
  }); });
  dit(!faux.length, 'cran ' + cran + ' : ' + n + ' exercices recalculés' + (faux.length ? '\n         ' + faux.slice(0, 5).join('\n         ') : ''));
});

// --- les six marches : ★, puis une par année d'école ---
console.log('Les six marches');
(function () {
  var toutes = [].concat.apply([], T.MARCHES.slice(1)).sort(function (a, b) { return a - b; }), AGES = [[3, 6], [6, 7], [7, 8], [8, 9], [9, 10.1], [10.5, 12]];
  dit(T.MARCHES.length === 6 && T.MARCHES[0].join() === T.ETAPES['4'].map(function (e, k) { return k; }).join() && toutes.join() === T.ETAPES['7'].map(function (e, k) { return k; }).join(), 'chaque étape est sur une marche, et une seule');
  dit(T.MARCHES.every(function (l) { return l.length >= 7 && l.length <= 12; }), 'de 7 à 12 potions par marche : ' + T.MARCHES.map(function (l) { return l.length; }).join(', '));
  T.MARCHES.forEach(function (l, m) {
    var des = l.map(function (k) { return T.ETAPES[T.ageDe(m)][k].des; });
    dit(des.every(function (d) { return d >= AGES[m][0] && d <= AGES[m][1]; }) && l.every(function (k) { return T.marcheDe(T.ageDe(m), k) === m; }), (m ? 'étape ' + m : '★') + ' : des potions de ' + Math.min.apply(null, des) + ' à ' + Math.max.apply(null, des) + ' ans');
  });
  var rien = function () { return false; }, choix = { 3: 0, 4.5: 0, 5.5: 0, 6.2: 1, 7.5: 2, 8.5: 3, 9.5: 4, 11: 5, 14: 5 };
  dit(Object.keys(choix).every(function (c) { return T.marche0(choix[c] ? '7' : '4', +c, rien) === choix[c]; }), 'la première marche proposée suit le niveau');
  dit(T.marche0('4', 0, rien) === 0 && T.marche0('7', 0, rien) === 1, 'sans joueur : ★ par la porte des petits, l’étape 1 par l’autre');
  dit(T.marche0('4', 5.5, function (m) { return m === 0; }) === 1 && T.marche0('7', 7.5, function (m) { return m <= 2; }) === 3 && T.marche0('7', 11, function () { return true; }) === 5, 'une marche finie mène à la suivante, et la dernière reste la dernière');
})();

// les tables demandées par l'énoncé sont toutes couvertes par une étape, dans l'ordre 2-5-10, puis 3-4, puis 6 à 9
(function () {
  var vues = {}, ordre = [];
  T.MARCHES.slice(1).forEach(function (l) { l.forEach(function (k) { var e = T.ETAPES['7'][k]; (e.tables || []).forEach(function (t) { if (!vues[t]) { vues[t] = 1; ordre.push(t); } }); }); });
  dit([2, 3, 4, 5, 6, 7, 8, 9, 10].every(function (t) { return vues[t]; }) && Math.max(ordre.indexOf(2), ordre.indexOf(5), ordre.indexOf(10)) < Math.min(ordre.indexOf(3), ordre.indexOf(4)) &&
    Math.max(ordre.indexOf(3), ordre.indexOf(4)) < Math.min(ordre.indexOf(6), ordre.indexOf(7), ordre.indexOf(8), ordre.indexOf(9)), 'ordre des tables : ' + ordre.join(', '));
})();

// --- la mémoire des tables ---
console.log('Le tableau magique (répétition espacée)');
(function () {
  var toutes = [2, 3, 4, 5, 6, 7, 8, 9, 10], l = T.faits(toutes), r = T.alea(7), faux = [];
  dit(l.length === 45, l.length + ' produits de 2 × 2 à 10 × 10 (a ≤ b)');
  dit(T.faits([2, 5, 10]).every(function (n) { var p = n.split('x').map(Number); return [2, 5, 10].indexOf(p[0]) >= 0 || [2, 5, 10].indexOf(p[1]) >= 0; }) && T.faits([2, 5, 10]).length === 24, 'tables 2, 5, 10 seules : 24 produits, tous dans ces tables');
  dit(T.tablesOuvertes([]).join() === '2,5,10' && T.tablesOuvertes([1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]).join() === toutes.join() && T.tablesOuvertes([], 3).join() === '2,3,4,5,10' && T.tablesOuvertes([], 4).join() === toutes.join(), 'les tables s’ouvrent avec les étapes réussies');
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
