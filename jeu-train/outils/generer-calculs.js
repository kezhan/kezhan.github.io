// Fabrique et vérifie les calculs du petit train : node outils/generer-calculs.js
// Écrit ../calculs.js (lu par train.js). Le tirage est fixe (graine) : relancer le script redonne le même fichier.
// Chaque question est recalculée par un autre chemin que celui qui l'a fabriquée (additions répétées, comptage un par un)
// avant d'être écrite ; à la moindre différence le script s'arrête sans rien écrire.
'use strict';
var fs = require('fs'), path = require('path');

var graine = 20261223;
function alea() { graine |= 0; graine = graine + 0x6D2B79F5 | 0; var t = Math.imul(graine ^ graine >>> 15, 1 | graine);
  t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }
function entier(a, b) { return a + Math.floor(alea() * (b - a + 1)); }
function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = entier(0, i), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
function suite(a, b) { var t = []; for (var i = a; i <= b; i++) t.push(i); return t; }
function enDesordre(t) { var m; do { m = melange(t); } while (m.length > 1 && m.every(function (x, i) { return x === t[i]; })); return m; }
function uniques(t) { return t.filter(function (x, i) { return t.indexOf(x) === i; }); }

// des réponses fausses mais plausibles : la table d'à côté, l'addition au lieu de la multiplication…
function choixFois(a, b) {
  var rep = a * b, c = uniques([rep + b, rep - b, rep + a, rep - a, a + b, rep + 1, rep - 1, rep + 2, rep + 10])
    .filter(function (x) { return x > 0 && x !== rep; });
  return melange([rep].concat(c.slice(0, 3)));
}
function choixNombre(d, u) {
  var rep = 10 * d + u, c = uniques([10 * u + d, d + u, rep + 10, rep - 10, rep + 1, rep - 1, d])
    .filter(function (x) { return x > 0 && x < 100 && x !== rep; });
  return melange([rep].concat(c.slice(0, 3)));
}
function troisAutour(rep, min, max) {            // la bonne réponse et deux voisines, entre min et max
  var c = melange(uniques([rep - 1, rep + 1, rep - 2, rep + 2]).filter(function (x) { return x >= min && x <= max; })).slice(0, 2);
  return melange([rep].concat(c));
}

/* ───────── 4 ans ───────── */
function ordre(a, poses) { return { t: 'ordre', a: a, poses: poses, tas: enDesordre(suite(poses + 1, a)) }; }
function manque(a, trous) {
  var autres = melange(suite(1, Math.min(10, a + 1)).filter(function (x) { return trous.indexOf(x) < 0 && trous.some(function (k) { return Math.abs(k - x) <= 2; }); }));
  return { t: 'manque', a: a, trous: trous, choix: melange(trous.concat(autres.slice(0, trous.length > 1 ? 2 : 2))) };
}
function complete(total, la) { return { t: 'complete', total: total, la: la, choix: troisAutour(total - la, 1, Math.min(7, total)) }; }

// Le jeu tire « nb » questions différentes dans chaque réserve et mélange lui-même les réponses : inutile de répéter une question ici.
var quatre = [
  { nb: 2, pool: [ordre(3, 0), ordre(4, 1), ordre(4, 0)] },
  { nb: 2, pool: [ordre(5, 0), ordre(5, 1), ordre(5, 2)] },
  { nb: 2, pool: [2, 3, 4, 5].map(function (k) { return manque(5, [k]); }) },
  { nb: 2, pool: [4, 3, 2, 1].map(function (la) { return complete(5, la); }) },
  { nb: 2, pool: [ordre(10, 5), ordre(10, 6), ordre(10, 4)] },
  { nb: 2, pool: [7, 4, 8, 6, 9, 3].map(function (k) { return manque(10, [k]); }) },
  { nb: 1, pool: [ordre(10, 2), ordre(10, 3)] },
  { nb: 2, pool: [5, 4, 3, 2].map(function (la) { return complete(6, la); }) },
  { nb: 2, pool: [[3, 7], [4, 8], [2, 6], [5, 9], [6, 8]].map(function (t) { return manque(10, t); }) },
  { nb: 2, pool: [9, 8, 7, 6].map(function (la) { return complete(10, la); }) }      // le défi de la fin : les amis de 10 (plutôt grande section)
];

/* ───────── 7 ans ───────── */
function fois(a, b, ferme) { return { t: 'fois', a: a, b: b, ferme: ferme ? 1 : 0, choix: choixFois(a, b), rep: a * b }; }
function charge(a, b) {
  return { t: 'charge', a: a, b: b, paquets: melange([b - 1, b, b + 1].filter(function (x) { return x >= 1; })), choix: choixFois(a, b), rep: a * b };
}
function table(b, ferme) { return melange(suite(2, 10)).map(function (a) { return fois(a, b, ferme); }); }
function compose(n) { return { t: 'compose', n: n }; }
function lis(d, u) { return { t: 'lis', d: d, u: u, choix: choixNombre(d, u), rep: 10 * d + u }; }

var sept = [
  { titre: 'Des groupes égaux', nb: 3, pool: [[3, 4], [2, 3], [4, 2], [3, 2], [2, 5], [4, 3], [3, 3], [2, 4]].map(function (p) { return charge(p[0], p[1]); }) },
  { titre: 'Dizaines et unités', nb: 3, pool: [23, 34, 41, 52, 16, 30, 45, 27, 63, 38].map(compose) },
  { titre: 'Dizaines et unités', nb: 3, pool: [[4, 7], [2, 5], [6, 3], [3, 8], [5, 0], [7, 2], [1, 9], [8, 4], [9, 1], [3, 6]].map(function (p) { return lis(p[0], p[1]); }) },
  { titre: 'Table de 2', nb: 3, pool: table(2) },
  { titre: 'Table de 10', nb: 3, pool: table(10) },
  { titre: 'Table de 5', nb: 3, pool: table(5) },
  { titre: 'Wagons fermés\u00a0: 2, 5 et 10', nb: 3, pool: melange(table(2, 1).slice(0, 5).concat(table(5, 1).slice(0, 5), table(10, 1).slice(0, 4))) },
  { titre: 'Table de 3', nb: 3, pool: table(3) },
  { titre: 'Table de 4', nb: 3, pool: table(4) },
  { titre: 'Défi\u00a0: wagons fermés, 3 et 4', nb: 3, pool: melange(table(3, 1).slice(0, 7).concat(table(4, 1).slice(0, 7))) }
];

/* ───────── vérification, par un autre chemin ───────── */
var fautes = [], vus = 0;
function exige(vrai, quoi, q) { if (!vrai) fautes.push(quoi + ' : ' + JSON.stringify(q)); }
function additionne(a, b) { var s = 0; for (var i = 0; i < a; i++) for (var j = 0; j < b; j++) s++; return s; }   // a wagons de b caisses, caisse par caisse
function unSeul(choix, rep) { return choix.filter(function (x) { return x === rep; }).length === 1 && uniques(choix).length === choix.length; }
function verifie(q, age) {
  vus++;
  if (q.t === 'ordre') {
    exige(q.a >= 2 && q.a <= 10 && q.poses >= 0 && q.poses < q.a, 'bornes', q);
    exige(q.tas.slice().sort(function (x, y) { return x - y; }).join() === suite(q.poses + 1, q.a).join(), 'le tas ne contient pas les bons wagons', q);
    exige(q.tas.length < 2 || q.tas.join() !== suite(q.poses + 1, q.a).join(), 'tas déjà rangé', q);
  } else if (q.t === 'manque') {
    exige(q.a <= 10 && q.trous.every(function (k, i) { return k >= 1 && k <= q.a && (i === 0 || k > q.trous[i - 1]); }), 'trous', q);
    exige(q.trous.every(function (k) { return unSeul(q.choix, k); }) && q.choix.length >= 3 && q.choix.every(function (x) { return x >= 1 && x <= 10; }), 'choix', q);
  } else if (q.t === 'complete') {
    var places = 0; for (var i = q.la; i < q.total; i++) places++;
    exige((q.total === 5 || q.total === 6 || q.total === 10) && q.la >= 0 && places >= 1, 'bornes', q);
    exige(unSeul(q.choix, places) && q.choix.length === 3 && q.choix.every(function (x) { return x >= 1 && x <= 7; }), 'choix', q);
    exige(q.la + places === q.total, 'complément', q);
  } else if (q.t === 'fois' || q.t === 'charge') {
    exige(q.a >= 1 && q.a <= 10 && q.b >= 1 && q.b <= 10, 'bornes', q);
    exige(q.rep === additionne(q.a, q.b), 'produit', q);
    exige(unSeul(q.choix, additionne(q.a, q.b)) && q.choix.length === 4 && q.choix.every(function (x) { return x > 0 && x <= 110; }), 'choix', q);
    if (q.t === 'charge') exige(unSeul(q.paquets, q.b) && q.paquets.every(function (x) { return x >= 1 && x <= 6; }), 'paquets', q);
  } else if (q.t === 'compose') {
    exige(q.n >= 10 && q.n <= 99 && Math.floor(q.n / 10) <= 9, 'bornes', q);
  } else if (q.t === 'lis') {
    var n = 0; for (var d = 0; d < q.d; d++) n += 10; for (var u = 0; u < q.u; u++) n++;
    exige(q.d >= 1 && q.d <= 9 && q.u >= 0 && q.u <= 9, 'bornes', q);
    exige(q.rep === n && unSeul(q.choix, n) && q.choix.length === 4 && q.choix.every(function (x) { return x >= 1 && x <= 99; }), 'nombre ou choix', q);
  } else exige(false, 'type inconnu', q);
  exige(age === '4' ? /^(ordre|manque|complete)$/.test(q.t) : /^(fois|charge|compose|lis)$/.test(q.t), 'pas le bon âge', q);
}
var tout = { '4': quatre, '7': sept };
Object.keys(tout).forEach(function (age) {
  exige(tout[age].length === 10, 'il faut 10 étapes', age);
  // la montée : les amis de 10 et les wagons fermés seulement dans les dernières gares, les tables après les dizaines
  tout[age].forEach(function (e, i) { e.pool.forEach(function (q) { exige(!(q.t === 'complete' && q.total === 10 && i < 9) && !(q.ferme && i < 6) && !(q.t === 'fois' && i < 3) && !(q.t === 'fois' && q.b > 5 && q.b !== 10), 'trop tôt', q); }); });
  tout[age].forEach(function (e) {
    exige(e.pool.length >= e.nb + 1, 'réserve trop courte', e);
    exige(uniques(e.pool.map(function (q) { var c = JSON.parse(JSON.stringify(q)); delete c.tas; delete c.choix; delete c.paquets; return JSON.stringify(c); })).length === e.pool.length, 'la même question deux fois dans une réserve', e.pool.map(function (q) { return q.t; }));
    e.pool.forEach(function (q) { verifie(q, age); });
  });
});
// les tables demandées sont toutes là
[2, 5, 10, 3, 4].forEach(function (b) {
  exige(sept.some(function (e) { return e.pool.filter(function (q) { return q.t === 'fois' && q.b === b; }).length >= 5; }), 'table absente', b);
});
if (fautes.length) { console.error(fautes.join('\n')); console.error(fautes.length + ' faute(s) : rien n\'est écrit.'); process.exit(1); }

var sortie = '// Fichier fabriqué et vérifié par outils/generer-calculs.js : ne pas le modifier à la main.\n' +
  'window.TRAIN_CALCULS = ' + JSON.stringify(tout).replace(/\u00a0/g, '\\u00a0').replace(/\{"(titre|nb)"/g, '\n  {"$1"').replace(/"7":/, '\n"7":') + ';\n';
fs.writeFileSync(path.join(__dirname, '..', 'calculs.js'), sortie);
console.log(vus + ' questions vérifiées, calculs.js écrit.');
