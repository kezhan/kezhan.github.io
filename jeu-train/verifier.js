// node jeu-train/verifier.js : recompte toutes les questions du petit train, aux deux âges, sans rien reprendre du générateur.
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
// les phrases dites et écrites par le jeu
var phrases = (source.replace(/\/\/ .*$/gm, '').match(/'(?:[^'\\\n]|\\.)*'/g) || []).map(function (s) { return s.slice(1, -1).replace(/\\u00a0/g, '\u00a0').replace(/<[^<>]*>/g, ''); }).filter(function (s) { return /[a-zà-ÿ’] [a-zà-ÿ]+ [a-zà-ÿ]/i.test(s) && !/[<>={}]|\d{2} \d/.test(s); });
verif(phrases.length >= 20, 'je ne trouve plus les phrases du jeu');
phrases.forEach(function (t) { verif(!/ {2}|\b(?:undefined|null|NaN)\b|�| [!?;:»]|[^\s\u00a0][!?;»]/.test(t), 'signe étrange dans « ' + t + ' »'); });

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + questions + ' questions, ' + phrases.length + ' phrases.');
process.exit(soucis.length ? 1 : 0);
