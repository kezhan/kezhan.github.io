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

/* ───────── plus loin : pour l'âge exact du joueur (3 ans, 5 ans, puis 9 à 12 ans) ─────────
   Avec un joueur choisi, le voyage compte toujours dix gares, prises plus ou moins loin dans la suite
   « petits, 4 ans, moyens » ou « 7 ans, grands ». « des » : l'âge où l'étape devient naturelle. Sans joueur, rien de tout cela ne sert. */
function voisins(rep, d) { return melange([rep].concat(melange(uniques(d.map(function (x) { return rep + x; })).filter(function (x) { return x > 0 && x !== rep; })).slice(0, 3))); }
function combien(n, b) { var r = Math.ceil(n / b); return { t: 'combien', n: n, b: b, choix: voisins(r, r > 2 ? [-1, 1, 2, -2] : [-1, 1, 2, 3]), rep: r }; }
function deux(a, b, c, d) { var r = a * b + c * d; return { t: 'deux', a: a, b: b, c: c, d: d, choix: voisins(r, [b, -b, d, -d, 10, -10]), rep: r }; }
function part(k, den, n, pct) { var u = n / den; return { t: 'part', k: k, den: den, n: n, pct: pct ? 1 : 0, choix: voisins(k * u, [u, -u, 2 * u, u === 10 ? 5 : 10, -k * u + n]), rep: k * u }; }
function duree(h, m, d) { return { t: 'duree', h: h, m: m, d: d, choix: voisins(d, d > 60 ? [-40, 10, -10, 40, 20] : [10, -10, 5, -5, 20]), rep: d }; }
function tonnes(a, b) { return { t: 'tonnes', a: a, b: b, choix: voisins(a * b, [b, -b, 10, -10, 5]), rep: a * b }; }      // en dixièmes de tonne : 25, c'est 2,5 tonnes
function vitesse(v, demis) { var r = v * demis / 2; return { t: 'vitesse', v: v, demis: demis, choix: voisins(r, [v / 2, -v / 2, v, 10, -10]), rep: r }; }
function chaque(f, t) { return t.map(function (x) { return f.apply(null, x); }); }
function petitManque(a, k, x) { return { t: 'manque', a: a, trous: [k], choix: melange([k, x]) }; }
function petitComplete(total, la, x) { return { t: 'complete', total: total, la: la, choix: melange([total - la, x]) }; }

var plus = {
  petits: [
    { des: 2.4, nb: 2, pool: [ordre(2, 0), ordre(3, 1), ordre(3, 0)] },
    { des: 2.6, nb: 2, pool: [petitManque(3, 2, 5), petitManque(3, 3, 1), petitManque(4, 4, 2)] },
    { des: 2.8, nb: 2, pool: [petitComplete(3, 2, 3), petitComplete(3, 1, 4), petitComplete(4, 3, 3)] },
    { des: 3, nb: 2, pool: [ordre(4, 2), ordre(4, 1), ordre(5, 3)] }
  ],
  moyens: [
    { des: 5.4, nb: 2, pool: [6, 5, 4, 3, 2].map(function (la) { return complete(7, la); }) },
    { des: 5.6, nb: 2, pool: [[2, 5, 8], [3, 6, 9], [4, 5, 7], [6, 7, 10], [2, 3, 9]].map(function (t) { return manque(10, t); }) },
    { des: 5.8, nb: 2, pool: [7, 6, 5, 4, 3].map(function (la) { return complete(8, la); }) },
    { des: 6, nb: 3, pool: [8, 6, 5, 4, 3].map(function (la) { return complete(9, la); }).concat([5, 4, 3].map(function (la) { return complete(10, la); })) }
  ],
  grands: [
    { titre: 'Table de 6', des: 8.7, nb: 3, pool: table(6) },
    { titre: 'Table de 7', des: 8.8, nb: 3, pool: table(7) },
    { titre: 'Table de 8', des: 8.9, nb: 3, pool: table(8) },
    { titre: 'Table de 9', des: 9, nb: 3, pool: table(9) },
    { titre: 'Wagons fermés\u00a0: 6, 7, 8 et 9', des: 9.2, nb: 3, pool: melange([].concat.apply([], [6, 7, 8, 9].map(function (b) { return table(b, 1).slice(0, 5); }))) },
    { titre: 'Combien de wagons\u00a0?', des: 9.4, nb: 3, pool: chaque(combien, [[24, 6], [35, 7], [40, 8], [27, 9], [42, 6], [56, 7], [48, 8], [63, 9], [54, 6], [49, 7], [32, 4], [45, 5]]) },
    { titre: 'Grands wagons', des: 9.7, nb: 3, pool: chaque(function (a, b) { return fois(a, b, 1); }, [[3, 11], [4, 12], [6, 11], [5, 12], [3, 15], [4, 15], [6, 20], [7, 20], [3, 25], [5, 25], [4, 50], [7, 50]]) },
    { titre: 'Deux convois', des: 10, nb: 3, pool: chaque(deux, [[3, 6, 2, 5], [2, 8, 4, 3], [4, 7, 2, 10], [3, 9, 3, 4], [5, 5, 3, 7], [2, 25, 4, 6], [3, 20, 4, 8], [4, 9, 3, 11], [2, 12, 5, 6], [3, 15, 2, 9]]) },
    { titre: 'Tout emporter', des: 10.2, nb: 3, pool: chaque(combien, [[26, 6], [40, 7], [35, 8], [50, 9], [47, 6], [30, 7], [61, 8], [75, 9], [33, 5], [58, 10], [22, 4], [65, 7]]) },
    { titre: 'Une partie du train', des: 10.5, nb: 3, pool: chaque(part, [[3, 4, 60], [2, 3, 60], [2, 5, 100], [3, 5, 45], [3, 4, 80], [2, 3, 90], [5, 6, 72], [4, 5, 150], [3, 8, 64], [5, 8, 80]]) },
    { titre: 'L’horloge de la gare', des: 10.8, nb: 3, pool: chaque(duree, [[9, 45, 35], [14, 50, 25], [8, 35, 45], [16, 40, 50], [11, 25, 40], [7, 55, 30], [13, 30, 55], [10, 15, 50], [17, 35, 35], [15, 20, 45]]) },
    { titre: 'Wagons géants', des: 11, nb: 3, pool: chaque(function (a, b) { return fois(a, b, 1); }, [[3, 24], [4, 35], [6, 45], [5, 36], [7, 32], [3, 78], [8, 25], [4, 65], [6, 52], [9, 41], [5, 84], [7, 75]]) },
    { titre: 'Le poids du train', des: 11.2, nb: 3, pool: chaque(tonnes, [[4, 15], [6, 25], [3, 12], [5, 14], [8, 25], [3, 35], [7, 15], [6, 32], [4, 45], [9, 12]]) },
    { titre: 'À toute vitesse', des: 11.4, nb: 3, pool: chaque(vitesse, [[80, 3], [60, 5], [100, 3], [120, 5], [90, 4], [160, 3], [140, 5], [200, 7], [50, 5], [110, 4]]) },
    { titre: 'Tout emporter, en grand', des: 11.6, nb: 3, pool: chaque(combien, [[100, 24], [130, 25], [200, 36], [75, 12], [110, 15], [250, 45], [170, 32], [320, 50], [96, 16], [144, 24], [98, 14], [210, 26]]) },
    { titre: 'Pour cent', des: 11.8, nb: 3, pool: chaque(function (k, n) { return part(k, 10, n, 1); }, [[3, 80], [2, 150], [7, 200], [4, 60], [9, 300], [6, 250], [3, 120], [8, 40], [5, 90], [7, 110]]) },
    { titre: 'Les longs voyages', des: 12, nb: 3, pool: chaque(duree, [[9, 45, 95], [14, 50, 85], [8, 35, 105], [6, 40, 140], [11, 25, 110], [7, 55, 150], [13, 30, 135], [10, 15, 115], [17, 35, 130], [15, 20, 165]]) },
    { titre: 'Le train des champions', des: 12.2, nb: 3, pool: [deux(4, 25, 3, 15), deux(5, 35, 2, 48), deux(3, 75, 4, 12), vitesse(180, 5), vitesse(90, 5), combien(400, 48), combien(230, 26), part(7, 8, 240), part(3, 10, 270, 1), tonnes(8, 75), tonnes(6, 45), fois(8, 76, 1)] }
  ]
};

/* ───────── les six étapes (ticket K52) : un voyage de dix gares par année d'école ─────────
   ★ : la suite « petits, 4 ans ». 1 à 5 : dix étapes chacune, prises dans « 7 ans, grands » (par leur titre) ou ici.
   Tiré avec sa propre graine : les questions d'avant ne bougent pas. */
graine = 20270101;
function total(n, la) { return { t: 'complete', total: n, la: la, choix: troisAutour(n - la, 1, 9) }; }
function rang(de, a, trous) { var autres = melange(suite(de, de + a).filter(function (x) { return trous.indexOf(x) < 0 && trous.some(function (k) { return Math.abs(k - x) <= 2 || Math.abs(k - x) === 10; }); })); return { t: 'manque', de: de, a: a, trous: trous, choix: melange(trous.concat(autres.slice(0, 2))) }; }
function plusMoins(a, b, s) { var r = s * b + a; return { t: 'ajoute', a: a, b: b, s: s, choix: voisins(r, b > 9 ? [10, -10, 1, -1] : r < 12 ? [1, -1, 2, -2] : [1, -1, 10, -10]), rep: r }; }
function cent(c, d, u) { var r = 100 * c + 10 * d + u; return { t: 'cent', c: c, d: d, u: u, choix: voisins(r, [100 * d + 10 * c + u - r, 100 * c + 10 * u + d - r, 100, -100, 10]), rep: r }; }
function partage(n, a) { var r = n / a; return { t: 'partage', n: n, a: a, choix: voisins(r, r > 2 ? [1, -1, 2, -2] : [1, -1, 2, 3]), rep: r }; }
function poids(a, b, r, s) { var x = a + s * b; return { t: 'poids', a: a, b: b, r: r, s: s, choix: voisins(x, r === 10 ? [10, -10, 1, -1] : [100, -100, 10, -10]), rep: x }; }
function heures(v, h) { return { t: 'heures', v: v, h: h, choix: voisins(v * h, [v, -v, 10, -10]), rep: v * h }; }
function etapes(n, m, p, r) { var x = n - m + p; return { t: 'etapes', n: n, m: m, p: p, r: r, choix: voisins(x, [n + m + p - x, n - m - p - x, 10, -10].filter(function (y) { return x + y > 0 && x + y < 1000; })), rep: x }; }
function billets(k, p, m) { var u = p / k; return { t: 'billets', k: k, p: p, m: m, choix: voisins(m * u, [u, -u, p + m - k - m * u, 10]), rep: m * u }; }
plus.ecole = [
  { titre: 'Huit places', des: 6, nb: 2, pool: [[7, 5], [7, 4], [7, 3], [8, 6], [8, 5], [8, 4], [8, 3]].map(function (x) { return total(x[0], x[1]); }) },
  { titre: 'Trois wagons perdus', des: 6, nb: 2, pool: [[2, 5, 8], [3, 6, 9], [4, 5, 7], [6, 7, 10], [2, 3, 9]].map(function (t) { return manque(10, t); }) },
  { titre: 'Les amis de 10', des: 6.1, nb: 3, pool: [9, 8, 7, 6, 5, 4, 3, 2].map(function (la) { return total(10, la); }) },
  { titre: 'Deux wagons', des: 6.2, nb: 3, pool: chaque(plusMoins, [[4, 3, 1], [5, 2, 1], [6, 3, 1], [3, 5, 1], [5, 5, 1], [7, 2, 1], [4, 4, 1], [6, 4, 1], [2, 7, 1]]) },
  { titre: 'Charger par dizaines', des: 6.3, nb: 3, pool: [13, 17, 21, 24, 26, 32, 35, 20, 38].map(compose) },
  { titre: 'Compter par dizaines', des: 6.4, nb: 3, pool: [[1, 4], [2, 3], [3, 5], [4, 2], [2, 8], [5, 1], [3, 0], [4, 6], [5, 7]].map(function (p) { return lis(p[0], p[1]); }) },
  { titre: 'Les grands numéros', des: 6.5, nb: 2, pool: chaque(rang, [[17, 6, [20]], [27, 6, [30]], [36, 6, [39]], [47, 6, [50]], [56, 6, [60]], [67, 6, [70]], [68, 6, [71]], [87, 6, [90]], [77, 6, [80]]]) },
  { titre: 'Passer par 10', des: 6.6, nb: 3, pool: chaque(plusMoins, [[8, 5, 1], [9, 4, 1], [7, 6, 1], [8, 3, 1], [9, 7, 1], [6, 5, 1], [8, 8, 1], [7, 7, 1], [9, 9, 1]]) },
  { titre: 'On décharge', des: 6.7, nb: 3, pool: chaque(plusMoins, [[9, 4, -1], [10, 3, -1], [10, 6, -1], [8, 5, -1], [15, 5, -1], [17, 4, -1], [12, 3, -1], [13, 5, -1], [20, 4, -1], [18, 7, -1]]) },
  { titre: 'Le même paquet partout', des: 6.8, nb: 3, pool: [[2, 3], [3, 2], [2, 5], [3, 3], [2, 4], [4, 2], [3, 4], [3, 5]].map(function (p) { return charge(p[0], p[1]); }) },
  { titre: 'Centaines, dizaines, unités', des: 7.1, nb: 3, pool: chaque(cent, [[1, 2, 5], [2, 3, 4], [3, 1, 6], [1, 4, 3], [2, 0, 7], [3, 2, 0], [1, 3, 8], [4, 1, 2], [2, 4, 9], [3, 0, 5]]) },
  { titre: 'Charger et décharger', des: 7.2, nb: 3, pool: chaque(plusMoins, [[27, 5, 1], [34, 8, 1], [46, 20, 1], [58, 9, 1], [35, 24, 1], [32, 5, -1], [41, 6, -1], [63, 9, -1], [75, 30, -1], [54, 7, -1]]) },
  { titre: 'Partager les caisses', des: 8.6, nb: 3, pool: chaque(partage, [[12, 3], [20, 4], [18, 2], [24, 6], [35, 5], [27, 3], [32, 8], [42, 7], [36, 4], [45, 9], [48, 6]]) },
  { titre: 'Wagons de dizaines', des: 8.7, nb: 3, pool: melange([[3, 20], [7, 60], [4, 30], [5, 40], [6, 50], [8, 20], [9, 30], [4, 70], [6, 80], [3, 90]]).map(function (x) { return fois(x[0], x[1], 1); }) },
  { titre: 'Grands chargements', des: 8.8, nb: 3, pool: chaque(plusMoins, [[245, 30, 1], [320, 150, 1], [467, 29, 1], [180, 45, 1], [356, 200, 1], [250, 60, -1], [483, 29, -1], [640, 120, -1], [375, 19, -1], [500, 45, -1]]) },
  { titre: 'Passer l’heure', des: 8.9, nb: 3, pool: chaque(duree, [[9, 45, 30], [10, 30, 45], [8, 50, 20], [14, 40, 30], [16, 45, 25], [7, 30, 50], [11, 50, 15], [13, 15, 60], [15, 55, 10]]) },
  { titre: 'Des tonnes à virgule', des: 9.6, nb: 3, pool: chaque(poids, [[25, 13, 10, 1], [34, 52, 10, 1], [48, 15, 10, 1], [67, 26, 10, 1], [125, 38, 10, 1], [86, 47, 10, 1], [204, 59, 10, 1], [73, 90, 10, 1]]) },
  { titre: 'Décharger des tonnes', des: 9.8, nb: 3, pool: chaque(poids, [[58, 23, 10, -1], [97, 45, 10, -1], [72, 15, 10, -1], [64, 38, 10, -1], [120, 35, 10, -1], [151, 26, 10, -1], [200, 74, 10, -1], [83, 40, 10, -1]]) },
  { titre: 'Heure après heure', des: 10, nb: 3, pool: chaque(heures, [[80, 3], [60, 4], [90, 3], [70, 5], [120, 4], [45, 2], [110, 3], [65, 4], [150, 5], [75, 3]]) },
  { titre: 'Monter et descendre', des: 10.2, nb: 3, pool: chaque(etapes, [[240, 60, 30, 1], [350, 120, 80, 1], [185, 45, 70, 1], [420, 150, 90, 1], [265, 65, 110, 1], [500, 125, 50, 1], [310, 40, 75, 1], [275, 80, 35, 1]]) },
  { titre: 'Jusqu’au centième', des: 10.6, nb: 3, pool: chaque(poids, [[245, 130, 100, 1], [375, 250, 100, 1], [608, 145, 100, 1], [482, 360, 100, 1], [575, 125, 100, -1], [640, 215, 100, -1], [900, 275, 100, -1], [705, 340, 100, -1]]) },
  { titre: 'Le prix des billets', des: 10.9, nb: 3, pool: chaque(billets, [[3, 24, 5], [4, 36, 7], [2, 15 * 2, 5], [5, 60, 3], [6, 42, 4], [3, 45, 7], [4, 50 * 2, 6], [5, 35, 8], [2, 26, 9]]) },
  { titre: 'Monter et descendre, à virgule', des: 11, nb: 3, pool: chaque(etapes, [[125, 37, 24, 10], [86, 25, 40, 10], [200, 65, 18, 10], [154, 90, 27, 10], [307, 52, 35, 10], [98, 49, 63, 10], [241, 118, 50, 10]]) }
];
function ou(titre, sorte) { var l = sept.concat(plus.grands, plus.ecole).map(function (e, i) { return [e.titre.replace(/\u00a0/g, ' '), i]; }).filter(function (x) { return x[0] === titre; }); if (l.length !== 1) throw new Error('titre introuvable ou en double : ' + titre); return l[0][1]; }
var voyages = {
  1: ['Huit places', 'Trois wagons perdus', 'Les amis de 10', 'Deux wagons', 'Charger par dizaines', 'Compter par dizaines', 'Les grands numéros', 'Passer par 10', 'On décharge', 'Le même paquet partout'],
  2: ['Des groupes égaux', 'Centaines, dizaines, unités', 'Charger et décharger', 'Table de 2', 'Table de 10', 'Table de 5', 'Wagons fermés : 2, 5 et 10', 'Table de 3', 'Table de 4', 'Défi : wagons fermés, 3 et 4'],
  3: ['Table de 6', 'Table de 7', 'Partager les caisses', 'Table de 8', 'Grands chargements', 'Table de 9', 'Wagons fermés : 6, 7, 8 et 9', 'Passer l’heure', 'Wagons de dizaines', 'Combien de wagons ?'],
  4: ['Grands wagons', 'Des tonnes à virgule', 'Deux convois', 'Tout emporter', 'Décharger des tonnes', 'L’horloge de la gare', 'Heure après heure', 'Wagons géants', 'Monter et descendre', 'Tout emporter, en grand'],
  5: ['Une partie du train', 'Jusqu’au centième', 'Le poids du train', 'Le prix des billets', 'Les longs voyages', 'Monter et descendre, à virgule', 'Petits et grands convois', 'À toute vitesse', 'Pour cent', 'Le train des champions']
};
plus.ecole.push({ titre: 'Petits et grands convois', des: 11.3, nb: 3, pool: chaque(deux, [[4, 25, 3, 40], [6, 35, 2, 75], [3, 120, 4, 30], [5, 45, 4, 15], [2, 150, 5, 60], [7, 30, 2, 85], [3, 75, 5, 24]]) });
Object.keys(voyages).forEach(function (k) { voyages[k] = voyages[k].map(ou); });

/* ───────── vérification, par un autre chemin ───────── */
var fautes = [], vus = 0;
function exige(vrai, quoi, q) { if (!vrai) fautes.push(quoi + ' : ' + JSON.stringify(q)); }
function additionne(a, b) { var s = 0; for (var i = 0; i < a; i++) for (var j = 0; j < b; j++) s++; return s; }   // a wagons de b caisses, caisse par caisse
function unSeul(choix, rep) { return choix.filter(function (x) { return x === rep; }).length === 1 && uniques(choix).length === choix.length; }
var PLUS_LOIN = {          // la réponse, pas à pas : on accroche, on ajoute, on avance l'horloge
  combien: function (q) { var w = 0, c = 0; while (c < q.n) { w++; c += q.b; } return w; },
  deux: function (q) { return additionne(q.a, q.b) + additionne(q.c, q.d); },
  part: function (q) { var u = 0, i, s = 0; while ((u + 1) * q.den <= q.n) u++; exige(u * q.den === q.n && q.k < q.den, 'partage juste', q); for (i = 0; i < q.k; i++) s += u; return s; },
  duree: function (q) { var h = q.h, m = q.m, n = 0, f = (q.h * 60 + q.m + q.d); while (h * 60 + m < f) { n++; if (++m === 60) { m = 0; h++; } } exige(h < 24 && h > q.h, 'l’heure change', q); return n; },
  tonnes: function (q) { return additionne(q.a, q.b); },
  ajoute: function (q) { var n = q.a, i; for (i = 0; i < q.b; i++) n += q.s; return n; },
  cent: function (q) { return additionne(q.c, 100) + additionne(q.d, 10) + q.u; },
  partage: function (q) { var r = 0, reste = q.n; while (reste >= q.a) { reste -= q.a; r++; } exige(!reste, 'partage juste', q); return r; },
  poids: function (q) { var n = q.a, i; for (i = 0; i < q.b; i++) n += q.s; exige(q.a % q.r || q.b % q.r, 'une virgule', q); return n; },
  heures: function (q) { return additionne(q.h, q.v); },
  etapes: function (q) { var n = q.n, i; for (i = 0; i < q.m; i++) n--; exige(n > 0, 'jamais vide', q); for (i = 0; i < q.p; i++) n++; return n; },
  billets: function (q) { var u = 0; while (u * q.k < q.p) u++; exige(u * q.k === q.p, 'prix juste', q); return additionne(q.m, u); },
  vitesse: function (q) { var s = 0; for (var i = 0; i < q.demis; i++) s += q.v / 2; return s; }
};
function verifie(q, age) {
  vus++;
  if (q.t === 'ordre') {
    exige(q.a >= 2 && q.a <= 10 && q.poses >= 0 && q.poses < q.a, 'bornes', q);
    exige(q.tas.slice().sort(function (x, y) { return x - y; }).join() === suite(q.poses + 1, q.a).join(), 'le tas ne contient pas les bons wagons', q);
    exige(q.tas.length < 2 || q.tas.join() !== suite(q.poses + 1, q.a).join(), 'tas déjà rangé', q);
  } else if (q.t === 'manque') {
    exige(q.a <= 10 && q.trous.every(function (k, i) { k -= (q.de || 1) - 1; return k >= 1 && k <= q.a && (i === 0 || q.trous[i] > q.trous[i - 1]); }), 'trous', q);
    exige(q.trous.every(function (k) { return unSeul(q.choix, k); }) && q.choix.length >= (age ? 3 : 2) && q.choix.every(function (x) { return x >= 1 && x <= (q.de ? 99 : 10); }), 'choix', q);
  } else if (q.t === 'complete') {
    var places = 0; for (var i = q.la; i < q.total; i++) places++;
    exige((!age && q.total >= 3 && q.total <= 10 || q.total === 5 || q.total === 6 || q.total === 10) && q.la >= 0 && places >= 1, 'bornes', q);
    exige(unSeul(q.choix, places) && (q.choix.length === 3 || !age && q.choix.length === 2) && q.choix.every(function (x) { return x >= 1 && x <= (age ? 7 : 9); }), 'choix', q);
    exige(q.la + places === q.total, 'complément', q);
  } else if (q.t === 'fois' || q.t === 'charge') {
    exige(q.a >= 1 && q.a <= 10 && q.b >= 1 && q.b <= (age ? 10 : 99), 'bornes', q);
    exige(q.rep === additionne(q.a, q.b), 'produit', q);
    exige(unSeul(q.choix, additionne(q.a, q.b)) && q.choix.length === 4 && q.choix.every(function (x) { return x > 0 && x <= (age ? 110 : 999); }), 'choix', q);
    if (q.t === 'charge') exige(unSeul(q.paquets, q.b) && q.paquets.every(function (x) { return x >= 1 && x <= 6; }), 'paquets', q);
  } else if (q.t === 'compose') {
    exige(q.n >= 10 && q.n <= 99 && Math.floor(q.n / 10) <= 9, 'bornes', q);
  } else if (q.t === 'lis') {
    var n = 0; for (var d = 0; d < q.d; d++) n += 10; for (var u = 0; u < q.u; u++) n++;
    exige(q.d >= 1 && q.d <= 9 && q.u >= 0 && q.u <= 9, 'bornes', q);
    exige(q.rep === n && unSeul(q.choix, n) && q.choix.length === 4 && q.choix.every(function (x) { return x >= 1 && x <= 99; }), 'nombre ou choix', q);
  } else if (PLUS_LOIN[q.t]) {
    var v = PLUS_LOIN[q.t](q); exige(q.rep === v && unSeul(q.choix, v) && q.choix.length === 4 && q.choix.every(function (x) { return Number.isInteger(x) && x > 0 && x <= 999; }), 'réponse ' + v + ' ou choix', q);
  } else exige(false, 'type inconnu', q);
  if (age) exige(age === '4' ? /^(ordre|manque|complete)$/.test(q.t) : /^(fois|charge|compose|lis)$/.test(q.t), 'pas le bon âge', q);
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
Object.keys(plus).forEach(function (k) { plus[k].forEach(function (e, i) {
  exige(e.pool.length >= e.nb + 1 && (!i || k === 'ecole' || e.des > plus[k][i - 1].des), 'réserve trop courte, ou âges en désordre', k + ' ' + i); e.pool.forEach(function (q) { verifie(q, ''); });
}); });
if (fautes.length) { console.error(fautes.join('\n')); console.error(fautes.length + ' faute(s) : rien n\'est écrit.'); process.exit(1); }

var sortie = '// Fichier fabriqué et vérifié par outils/generer-calculs.js : ne pas le modifier à la main.\n' +
  'window.TRAIN_CALCULS = ' + JSON.stringify(tout).replace(/\u00a0/g, '\\u00a0').replace(/\{"(titre|nb)"/g, '\n  {"$1"').replace(/"7":/, '\n"7":') + ';\n' +
  '// plus loin, pour l’âge exact du joueur : avant et après la liste de 4 ans, puis après celle de 7 ans\nwindow.TRAIN_PLUS = ' +
  JSON.stringify(plus).replace(/\u00a0/g, '\\u00a0').replace(/\{("titre"[^{]*|"des"[^{]*)"nb"/g, '\n  {$1"nb"') + ';\n' +
  '// un voyage par année d’école : les rangs des dix étapes, dans « 7 ans, grands, ecole »\nwindow.TRAIN_VOYAGES = ' + JSON.stringify(voyages) + ';\n';
fs.writeFileSync(path.join(__dirname, '..', 'calculs.js'), sortie);
console.log(vus + ' questions vérifiées, calculs.js écrit.');
