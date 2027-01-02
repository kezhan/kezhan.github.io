// node jeu-train/verifier.js : recompte toutes les questions du petit train, aux six étapes, sans rien reprendre du générateur.
// Une bonne réponse, une seule ; les wagons à poser y sont tous ; les tables annoncées sont complètes ; les phrases sont bien écrites.
// Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var bac = { window: {} }; vm.runInNewContext(fs.readFileSync(path.join(__dirname, 'calculs.js'), 'utf8'), bac);
var D = bac.window.TRAIN_CALCULS, source = fs.readFileSync(path.join(__dirname, 'train.js'), 'utf8');
var n = 0, soucis = [], questions = 0;
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function suite(a, b) { var t = []; for (var i = a; i <= b; i++) t.push(i); return t; }
function entre(x, a, b) { return Number.isInteger(x) && x >= a && x <= b; }
function reponses(choix, bonnes, nb, ou) {
  verif(Array.isArray(choix) && choix.length >= nb[0] && choix.length <= nb[1] && uniques(choix) && choix.every(function (x) { return entre(x, 1, 110); }), ou + ' : réponses en double, ou en mauvais nombre');
  bonnes.forEach(function (b) { verif((choix || []).filter(function (x) { return x === b; }).length === 1, ou + ' : la réponse ' + b + ' doit être proposée une fois'); });
  verif((choix || []).length > bonnes.length, ou + ' : aucune mauvaise réponse');
}
var SORTES = {
  4: {
    // on accroche les wagons dans l'ordre : le tas contient exactement ceux qui manquent, de « déjà posés » + 1 jusqu'à a
    ordre: function (q, ou) { verif(entre(q.a, 3, 10) && entre(q.poses, 0, q.a - 2), ou + ' : bornes'); verif(q.tas.slice().sort(function (x, y) { return x - y; }).join() === suite(q.poses + 1, q.a).join(), ou + ' : le tas n’a pas les bons wagons'); },
    manque: function (q, ou) { verif(entre(q.a, 3, 10) && q.trous.length >= 1 && uniques(q.trous) && q.trous.every(function (t, i) { return entre(t, 1, q.a) && (!i || t > q.trous[i - 1]); }), ou + ' : trous'); reponses(q.choix, q.trous, [3, 4], ou); },
    complete: function (q, ou) { verif(entre(q.total, 2, 10) && entre(q.la, 1, q.total - 1), ou + ' : bornes'); reponses(q.choix, [q.total - q.la], [3, 3], ou); }
  },
  7: {
    fois: function (q, ou) { verif(entre(q.a, 2, 10) && entre(q.b, 2, 10), ou + ' : bornes'); var s = 0; for (var i = 0; i < q.a; i++) s += q.b; verif(q.rep === s, ou + ' : ' + q.a + ' × ' + q.b + ' = ' + s + ', pas ' + q.rep); reponses(q.choix, [s], [4, 4], ou); },
    charge: function (q, ou) { SORTES[7].fois(q, ou); verif(q.a <= 4, ou + ' : trop de wagons à charger'); reponses(q.paquets, [q.b], [3, 3], ou + ', paquets'); },
    compose: function (q, ou) { verif(entre(q.n, 11, 99), ou + ' : il faut au moins une dizaine, et moins de cent'); },
    lis: function (q, ou) { verif(entre(q.d, 1, 9) && entre(q.u, 0, 9), ou + ' : chiffres'); verif(q.rep === 10 * q.d + q.u, ou + ' : ' + q.d + ' dizaines et ' + q.u + ' unités'); reponses(q.choix, [10 * q.d + q.u], [4, 4], ou); }
  }
};
function sens(q) { return [q.t, q.a, q.b, q.poses, q.trous, q.total, q.la, q.n, q.d, q.u, q.ferme].join('|'); }   // la même question, quel que soit l'ordre des réponses
var GARES = /var GARES = \[([\s\S]*?)\n\];/.exec(source); verif(!!GARES, 'train.js a changé : je ne trouve plus les gares');
var noms = GARES ? GARES[1].match(/nom: '[^']+'/g) || [] : [];
verif(uniques(noms), 'deux gares ont le même nom'); verif(D && Object.keys(D).sort().join() === '4,7', 'il faut les deux âges, 4 et 7');
[4, 7].forEach(function (age) {
  verif(D[age].length === noms.length - 1, age + ' ans : ' + D[age].length + ' étapes pour ' + (noms.length - 1) + ' gares à atteindre');
  D[age].forEach(function (e, i) {
    var ou = age + ' ans, étape ' + (i + 1); if (age === 7) { ou += ' « ' + e.titre + ' »'; verif(typeof e.titre === 'string' && e.titre.length > 3 && !/ [?!:;]/.test(e.titre), ou + ' : titre vide, ou espace qui peut passer à la ligne'); }
    verif(entre(e.nb, 1, 3), ou + ' : nombre de questions'); verif(uniques(e.pool.map(sens)), ou + ' : deux fois la même question'); verif(e.pool.length > e.nb, ou + ' : pas assez de questions pour varier');
    e.pool.forEach(function (q) {
      questions++; var la = ou + ', ' + JSON.stringify(q); if (!SORTES[age][q.t]) { verif(false, la + ' : sorte inconnue à cet âge'); return; } SORTES[age][q.t](q, la);
      var table = /Table de (\d+)/.exec(e.titre || ''); if (table) verif(q.b === +table[1] && !q.ferme, la + ' : pas dans cette table');
      if (/Wagons fermés/.test(e.titre || '')) verif(q.ferme === 1 && e.titre.match(/\d+/g).map(Number).indexOf(q.b) >= 0, la + ' : pas annoncé dans le titre');
    });
    var tb = /Table de (\d+)/.exec(e.titre || ''); if (tb) verif(suite(2, 10).every(function (a) { return e.pool.some(function (q) { return q.a === a; }); }), ou + ' : table incomplète');
  });
});
// plus loin, pour l'âge exact du joueur : les mêmes règles, et les nouvelles questions refaites pas à pas
var P = bac.window.TRAIN_PLUS, NOUVELLES = {
  combien: function (q) { var w = 0, reste = q.n; while (reste > 0) { w++; reste -= q.b; } return w <= 10 ? w : -1; },
  deux: function (q) { var s = 0, i; for (i = 0; i < q.a; i++) s += q.b; for (i = 0; i < q.c; i++) s += q.d; return q.a + q.c <= 9 && q.b !== q.d ? s : -1; },
  part: function (q) { var t = [], i, s = 0; for (i = 0; i < q.den; i++) t.push(0); for (i = 0; i < q.n; i++) t[i % q.den]++; for (i = 0; i < q.k; i++) s += t[i]; return t.some(function (x) { return x !== t[0]; }) || q.k >= q.den || q.den > 10 || q.pct && q.den !== 10 ? -1 : s; },
  duree: function (q) { var a = q.h * 60 + q.m, b = a + q.d; return Math.floor(b / 60) > q.h && b < 1440 && q.m % 5 === 0 && q.d <= 180 ? new Date(Date.UTC(2020, 0, 1, Math.floor(b / 60), b % 60) - Date.UTC(2020, 0, 1, q.h, q.m)).getTime() / 6e4 : -1; },
  tonnes: function (q) { var s = 0; for (var i = 0; i < q.a; i++) s += q.b; return q.b % 10 && q.a <= 9 ? s : -1; },
  vitesse: function (q) { return q.v % 2 === 0 && q.demis >= 2 && q.demis <= 9 ? Math.round(q.v * q.demis * 30 / 60) : -1; },
  fois: function (q) { var s = 0; for (var i = 0; i < q.a; i++) s += q.b; return q.a <= 10 && (q.b <= 10 || q.ferme) ? s : -1; },
  // les sortes venues avec les six étapes
  complete: function (q) { return entre(q.total, 7, 10) && entre(q.la, 1, q.total - 1) ? q.total - q.la : -1; },
  ajoute: function (q) { var n = q.a; for (var i = 0; i < q.b; i++) q.s > 0 ? n++ : n--; return Math.abs(q.s) === 1 ? n : -1; },
  cent: function (q) { return [q.c, q.d, q.u].every(function (x) { return entre(x, 0, 9); }) && q.c ? +('' + q.c + q.d + q.u) : -1; },
  partage: function (q) { for (var r = 1; r <= 10; r++) if (r * q.a === q.n) return r; return -1; },
  poids: function (q) { var d = q.r === 10 ? 1 : 2, r = +(q.a / q.r + q.s * q.b / q.r).toFixed(d); return (q.r === 10 || q.r === 100) && (q.a % q.r || q.b % q.r) ? Math.round(r * q.r) : -1; },
  heures: function (q) { var km = 0; for (var i = 0; i < q.h; i++) km += q.v; return entre(q.h, 2, 6) ? km : -1; },
  etapes: function (q) { return q.m < q.n && (q.r === 1 || q.r === 10) ? q.n - q.m + q.p : -1; },
  billets: function (q) { for (var u = 1; u < 100; u++) if (u * q.k === q.p) return u * q.m; return -1; },
  charge: function (q) { return q.a <= 4 && q.paquets.length === 3 && uniques(q.paquets) && q.paquets.indexOf(q.b) >= 0 ? q.a * q.b : -1; },
  lis: function (q) { return entre(q.d, 1, 9) && entre(q.u, 0, 9) ? 10 * q.d + q.u : -1; }
};
verif(P && Object.keys(P).join() === 'petits,moyens,grands,ecole', 'il manque les étapes de l’âge exact');
['petits', 'moyens', 'grands', 'ecole'].forEach(function (k) {
  P[k].forEach(function (e, i) {
    var ou = k + ', étape ' + (i + 1) + (e.titre ? ' « ' + e.titre + ' »' : ''); verif(entre(e.nb, 1, 3) && e.pool.length > e.nb && uniques(e.pool.map(function (q) { var c = JSON.parse(JSON.stringify(q)); ['tas', 'choix', 'paquets'].forEach(function (x) { delete c[x]; }); return JSON.stringify(c); })), ou + ' : réserve trop courte ou répétée');
    verif(e.des > 2 && e.des < 13 && (!i || k === 'ecole' || e.des > P[k][i - 1].des), ou + ' : âges en désordre'); verif(k !== 'grands' && k !== 'ecole' || typeof e.titre === 'string' && e.titre.length > 3 && !/ [?!:;%]/.test(e.titre) && e.titre.length < 34, ou + ' : titre');
    e.pool.forEach(function (q) {
      questions++; var la = ou + ', ' + JSON.stringify(q), r, t;
      if (k === 'ecole' && q.t === 'compose') verif(entre(q.n, 11, 99), la + ' : il faut une dizaine, et moins de cent');
      else if (k === 'ecole' && q.t === 'manque') { var de = q.de || 1; verif(entre(de, 1, 90) && entre(q.a, 3, 10) && uniques(q.trous) && q.trous.every(function (x, i) { return entre(x, de, de + q.a - 1) && (!i || x > q.trous[i - 1]); }) && q.choix.every(function (x) { return q.trous.indexOf(x) >= 0 || de === 1 || x >= de && x <= de + q.a; }), la + ' : trous'); reponses(q.choix, q.trous, [3, 5], la); }
      else if (k === 'grands' || k === 'ecole') {
        if (!NOUVELLES[q.t]) { verif(false, la + ' : sorte inconnue'); return; }
        r = NOUVELLES[q.t](q); verif(r > 0 && (q.t === 'complete' || q.rep === r), la + ' : la réponse est ' + r); verif(q.choix.length === (q.t === 'complete' ? 3 : 4) && uniques(q.choix) && q.choix.every(function (x) { return entre(x, 1, 999); }) && q.choix.filter(function (x) { return x === r; }).length === 1, la + ' : réponses proposées');
        t = /Table de (\d+)/.exec(e.titre); if (t) verif(q.b === +t[1] && !q.ferme, la + ' : pas dans cette table');
      } else if (q.t === 'ordre') verif(entre(q.a, 2, 10) && q.tas.slice().sort(function (x, y) { return x - y; }).join() === suite(q.poses + 1, q.a).join() && q.tas.length >= 2 - (k === 'petits' ? 1 : 0), la + ' : le tas');
      else if (q.t === 'manque') { verif(entre(q.a, 3, 10) && uniques(q.trous) && q.trous.every(function (x, i) { return entre(x, 1, q.a) && (!i || x > q.trous[i - 1]); }), la + ' : trous'); reponses(q.choix, q.trous, k === 'petits' ? [2, 2] : [4, 5], la); }
      else if (q.t === 'complete') { verif(entre(q.total, 3, 10) && entre(q.la, 1, q.total - 1), la + ' : bornes'); reponses(q.choix, [q.total - q.la], k === 'petits' ? [2, 2] : [3, 3], la); }
      else verif(false, la + ' : sorte inconnue');
    });
    var tb = /Table de (\d+)/.exec(e.titre || ''); if (tb) verif(suite(2, 10).every(function (a) { return e.pool.some(function (q) { return q.a === a; }); }), ou + ' : table incomplète');
  });
});
// les six étapes : dix gares chacune, jamais deux fois la même dans un voyage, toutes les gares de « 7 ans, grands, ecole » servent ou sont d'anciennes gares gardées
var V = bac.window.TRAIN_VOYAGES, toutes = D[7].concat(P.grands, P.ecole); verif(V && Object.keys(V).join() === '1,2,3,4,5', 'il faut cinq voyages après ★');
Object.keys(V).forEach(function (m) { verif(V[m].length === 10 && uniques(V[m]) && V[m].every(function (r) { return entre(r, 0, toutes.length - 1); }), 'étape ' + m + ' : dix gares différentes'); });
var places = [].concat(V[1], V[2], V[3], V[4], V[5]); verif(uniques(places), 'une gare sert dans deux étapes'); P.ecole.forEach(function (e, i) { verif(places.indexOf(D[7].length + P.grands.length + i) >= 0, '« ' + e.titre + ' » ne sert dans aucune étape'); });
verif(uniques(toutes.map(function (e) { return e.titre; }).filter(function (t) { return t !== 'Dizaines et unités'; })), 'deux gares ont le même titre');
// les phrases dites et écrites par le jeu
var phrases = (source.replace(/\/\/ .*$/gm, '').match(/'(?:[^'\\\n]|\\.)*'/g) || []).map(function (s) { return s.slice(1, -1).replace(/\\u00a0/g, '\u00a0').replace(/<[^<>]*>/g, ''); }).filter(function (s) { return /[a-zà-ÿ’] [a-zà-ÿ]+ [a-zà-ÿ]/i.test(s) && !/[<>={}]|\d{2} \d/.test(s); });
verif(phrases.length >= 20, 'je ne trouve plus les phrases du jeu');
phrases.forEach(function (t) { verif(!/ {2}|\b(?:undefined|null|NaN)\b|�| [!?;:»]|[^\s\u00a0][!?;»]/.test(t), 'signe étrange dans « ' + t + ' »'); });

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + questions + ' questions, ' + phrases.length + ' phrases.');
process.exit(soucis.length ? 1 : 0);
