// node jeu-tournee-traineau/verifier.js : rejoue toutes les tournées du traîneau avec un pilote écrit à part. La solution prévue livre
// toutes les maisons avec les blocs donnés, rien n'est donné qui ne serve pas, aucun raccourci n'évite « répéter » là où on l'apprend,
// et 400 tournées surprises par âge sont faisables. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), T = require('./niveaux.js');
var source = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8');
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function texte(t, ou) { verif(typeof t === 'string' && t === t.trim() && t.length > 3 && /[.!?…]$/.test(t) && !/ {2}|\b(?:undefined|null|NaN)\b|�|[<>{}\\]| [!?;:»]|« |[^\s\u00a0][!?;»]/.test(t), ou + ' : texte vide ou signe étrange, « ' + t + ' »'); }

// « 3(AC)D » → ACACACD
function deplie(sol) { return sol.replace(/(\d)\(([A-Z]+)\)/g, function (_, k, c) { return c.repeat(+k); }); }
function blocs(sol) { return sol.replace(/\d\(([A-Z]+)\)/g, 'R$1').length; }
// le pilote : rend le nombre de maisons livrées, ou une erreur
function piloter(g, ordres) {
  var x, y, d, reste = 0, m = g.map(function (l) { return l.split(''); }), PAS = { '^': [0, -1], '>': [1, 0], v: [0, 1], '<': [-1, 0] }, TOUR = '^>v<';
  m.forEach(function (l, j) { l.forEach(function (c, i) { if (c in PAS) { x = i; y = j; d = c; } if (c === 'M') reste++; }); });
  for (var k = 0; k < ordres.length; k++) {
    var o = ordres[k];
    if (o === 'A') { x += PAS[d][0]; y += PAS[d][1]; if (!m[y] || !m[y][x]) return 'sort du plateau'; if (m[y][x] === '#' || m[y][x] === '@') return 'heurte un obstacle'; }
    else if (o === 'G') d = TOUR[(TOUR.indexOf(d) + 3) % 4]; else if (o === 'D') d = TOUR[(TOUR.indexOf(d) + 1) % 4];
    else if (o === 'C') { if (m[y][x] !== 'M') return 'dépose un cadeau sans maison'; m[y][x] = '.'; reste--; if (!reste) return ''; }   // le jeu s'arrête à la dernière maison, même au milieu d'une boucle
    else return 'ordre inconnu ' + o;
  }
  return 'oublie ' + reste + ' maison(s)';
}
function grille(g, ou) {
  verif(g.every(function (l) { return l.length === g[0].length && /^[.M#@^>v<]+$/.test(l); }), ou + ' : lignes inégales ou signe inconnu');
  verif((g.join('').match(/[\^>v<]/g) || []).length === 1, ou + ' : il faut un départ, et un seul'); verif(/M/.test(g.join('')), ou + ' : aucune maison');
}
// existe-t-il une solution d'au plus `max` blocs sans « répéter » ? (parcours en largeur)
function sansBoucle(g, max, ordres) { var s = T.chemin(T.lire({ g: g, cmd: 'AGDC', sol: 'A' }), null, ordres); return s ? s.length : Infinity; }

[4, 7].forEach(function (age) {
  var L = T.NIVEAUX[age]; verif(L.length === 10, age + ' ans : dix tableaux'); verif(new Set(L.map(function (v) { return v.g.join('/'); })).size === L.length, age + ' ans : deux tableaux pareils');
  L.forEach(function (v, i) {
    var ou = age + ' ans, tableau ' + (i + 1) + ' (' + v.g.join('/') + ')', o = deplie(v.sol), erreur = piloter(v.g, o); grille(v.g, ou);
    verif(!erreur, ou + ' : la solution ' + v.sol + ' ' + erreur); if (!/\d/.test(v.sol)) verif(!!piloter(v.g, o.slice(0, -1)), ou + ' : la solution ' + v.sol + ' a des ordres en trop');
    verif(T.simuler(T.lire(v), T.lireSolution(v.sol)).issue === 'gagne', ou + ' : le jeu refuse sa propre solution');
    var plan = T.lire(v), b = blocs(v.sol); verif(T.compter(T.lireSolution(v.sol)) === b, ou + ' : le jeu compte mal les blocs');
    verif(b <= plan.max && plan.par <= plan.max && plan.par <= b, ou + ' : ' + b + ' blocs nécessaires, ' + plan.max + ' donnés');
    v.sol.replace(/\d|\)/g, '').replace(/\(/g, 'R').split('').forEach(function (c) { verif(v.cmd.indexOf(c) >= 0, ou + ' : l’ordre ' + c + ' n’est pas donné'); });
    if (age === 4) verif(v.cmd.indexOf('R') < 0 && sansBoucle(v.g, 0, v.cmd) === o.length, ou + ' : la solution prévue n’est pas la plus courte');
    else if (/\d/.test(v.sol)) verif(sansBoucle(v.g) > plan.max, ou + ' : on peut se passer de « répéter »');
    (v.sol.match(/\d/g) || []).forEach(function (k) { verif(+k >= 2 && +k <= 6, ou + ' : répéter ' + k + ' fois n’est pas proposé'); });
    if (v.mot) { texte(v.mot, ou); var q = /que (\d+) blocs/.exec(v.mot); if (q) verif(+q[1] === plan.max, ou + ' : le texte annonce ' + q[1] + ' blocs'); }
    var maisons = (v.g.join('').match(/M/g) || []).length, dit = /(Une|Deux|Trois) maisons?/.exec(v.mot || ''); if (dit) verif({ Une: 1, Deux: 2, Trois: 3 }[dit[1]] === maisons, ou + ' : le texte compte mal les maisons');
  });
  // les tournées surprises, avec un hasard toujours le même
  var graine = 12345, alea = function () { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }, vues = {};
  for (var k = 0; k < 400; k++) { var s = T.hasard(age, alea), la = age + ' ans, surprise ' + s.g.join('/'); vues[s.g.join('/')] = 1; grille(s.g, la); var e = piloter(s.g, deplie(s.sol)); verif(!e, la + ' : la solution ' + s.sol + ' ' + e); verif(blocs(s.sol) <= T.lire(s).max, la + ' : pas assez de blocs'); }
  verif(Object.keys(vues).length > 300, age + ' ans : les surprises se répètent');
});
// les phrases du jeu
var M = /var MOTS = (\{[\s\S]*?\n {2}\});/.exec(source); verif(!!M, 'jeu.js a changé : je ne trouve plus les phrases');
if (M) { var P = require('vm').runInNewContext('(' + M[1] + ')'); Object.keys(P).forEach(function (k) { if (typeof P[k] === 'string') texte(P[k].trim(), 'phrase « ' + k + ' »'); }); ['mur', 'bord', 'vide', 'deja', 'reste'].forEach(function (k) { verif(!!P[k], 'aucune phrase pour l’erreur « ' + k + ' »'); }); }

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles.');
process.exit(soucis.length ? 1 : 0);
