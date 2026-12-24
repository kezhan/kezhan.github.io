// node jeu-flocons/verifier.js : découpe sur le papier tous les défis des deux âges, sans navigateur. Le modèle et sa bonne réponse
// donnent le même flocon ; les autres réponses en donnent un nettement différent, même tourné ; chaque trou se voit et reste dans le papier.
// Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var source = fs.readFileSync(path.join(__dirname, 'flocons.js'), 'utf8').replace(/\r/g, '');
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function morceau(debut, fin) { var a = source.indexOf(debut), b = source.indexOf(fin, a); if (a < 0 || b < 0) { console.log('  ECHEC flocons.js a changé : je ne trouve plus « ' + (a < 0 ? debut : fin) + ' »'); process.exit(1); } return source.slice(a, b); }

// On prend dans le jeu les formes et les défis, sans l'écran ni le dessin.
var J = vm.runInNewContext('const R = 100, TAU = Math.PI * 2;' + morceau('const al = n =>', 'const toile') + morceau('const cercle =', 'function tracer') + morceau('const D = (k', '// Chaque défi a une seule') +
  ';({ papier, ptsDecoupe, DEFIS7, MIROIRS, specDefi, specMiroir, cibleDefi, cibleMiroir })', { Math: Math, Array: Array });

function dedans(p, x, y) { for (var i = 0, j = p.length - 1, d = false; i < p.length; j = i++) if ((p[i][1] > y) !== (p[j][1] > y) && x < (p[j][0] - p[i][0]) * (y - p[i][1]) / (p[j][1] - p[i][1]) + p[i][0]) d = !d; return d; }
var PAS = .75, AIRE = PAS * PAS;
// Le coin plié, point par point : 1 là où il reste du papier. reflet : le même flocon tourné d'un cran.
function coin(s, reflet) {
  var pap = J.papier(s.n, s.forme), trous = s.cuts.map(J.ptsDecoupe), a = Math.PI / s.n, t = [];
  for (var y = -100 + PAS / 2; y < 100; y += PAS) for (var x = PAS / 2; x < 100; x += PAS) {
    var u = Math.atan2(x, -y), X = x, Y = y; if (u > a) { t.push(0); continue; }
    if (reflet) { var r = Math.hypot(x, y); X = r * Math.sin(a - u); Y = -r * Math.cos(a - u); }
    t.push(dedans(pap, X, Y) && !trous.some(function (p) { return dedans(p, X, Y); }) ? 1 : 0);
  }
  return t;
}
function ecart(a, b) { var k = 0; for (var i = 0; i < a.length; i++) if (a[i] !== b[i]) k++; return k * AIRE; }
var SEUIL = 22;   // en unités du papier : un trou de rayon 2,7, que l'œil voit

function juger(ou, cible, specs, ordre, tourne) {
  verif(ordre.length === specs.length && ordre.slice().sort().every(function (v, i) { return v === i; }), ou + ' : chaque réponse doit être montrée une fois');
  verif(specs.length >= 2 && specs.length <= 4, ou + ' : ' + specs.length + ' réponses');
  var C = coin(cible), T = specs.map(function (s) { return coin(s); }), R = tourne ? coin(cible, true) : null;
  verif(T.filter(function (t) { return ecart(C, t) < SEUIL || (R && ecart(R, t) < SEUIL); }).length === 1, ou + ' : il faut une bonne réponse, et une seule');
  verif(ecart(C, T[0]) === 0, ou + ' : la bonne réponse ne donne pas le modèle');
  for (var i = 0; i < T.length; i++) for (var j = i + 1; j < T.length; j++) verif(ecart(T[i], T[j]) >= SEUIL, ou + ' : les réponses ' + (i + 1) + ' et ' + (j + 1) + ' se ressemblent trop');
  specs.forEach(function (s, o) {
    s.cuts.forEach(function (c, q) {
      verif(c.x === c.x && c.y === c.y && c.s >= 5, ou + ', réponse ' + (o + 1) + ' : trou trop petit ou mal écrit');
      verif(ecart(T[o], coin(Object.assign({}, s, { cuts: s.cuts.filter(function (_, z) { return z !== q; }) }))) >= SEUIL, ou + ', réponse ' + (o + 1) + ' : le trou ' + (q + 1) + ' ne se voit pas');
    });
    verif(T[o].reduce(function (a, b) { return a + b; }, 0) * AIRE > 300, ou + ', réponse ' + (o + 1) + ' : il ne reste presque plus de papier');
  });
  if (R) verif(ecart(C, R) >= SEUIL, ou + ' : le modèle a deux fois plus d’axes que ce que dit le bouton « axes »');
}
verif(J.DEFIS7.length === 10 && J.MIROIRS.length === 10, 'dix défis par âge');
J.DEFIS7.forEach(function (d, i) { verif([2, 4, 6].indexOf(d.n) >= 0, '7 ans, défi ' + (i + 1) + ' : pliage impossible'); juger('7 ans, défi ' + (i + 1), J.cibleDefi(i), d.options.map(function (_, o) { return J.specDefi(i, o); }), Array.from(d.ordre), true); });
J.MIROIRS.forEach(function (m, i) {
  var ou = '4 ans, défi ' + (i + 1), trou = m.coupes[m.manque]; verif(!!trou, ou + ' : aucun trou à retrouver'); if (!trou) return;
  juger(ou, J.cibleMiroir(i), m.options.map(function (_, o) { return J.specMiroir(i, o); }), Array.from(m.ordre), false);
  // le morceau est montré en entier : le trou qu'il fait doit l'être aussi, d'un seul côté du pli
  var pap = J.papier(1, m.forme); m.options.forEach(function (o, k) { verif(J.ptsDecoupe(Object.assign({}, trou, o)).every(function (p) { return p[0] > 0 && dedans(pap, p[0], p[1]); }), ou + ', réponse ' + (k + 1) + ' : le trou dépasse du papier'); });
  verif(ecart(coin(J.specMiroir(i)), coin(J.cibleMiroir(i))) >= SEUIL, ou + ' : le trou manquant ne se voit pas');
});

// Les phrases dites ou écrites par le jeu.
var phrases = [], lire = /'((?:[^'\\\n]|\\.)*)'/g, m;
source.split('\n').forEach(function (l) { if (!/demander\(|parler\(|textContent =/.test(l)) return; lire.lastIndex = 0; while ((m = lire.exec(l))) { var t = JSON.parse('"' + m[1].replace(/"/g, '\\"').replace(/\\'/g, "'") + '"'); if (/[a-zà-ÿ] [a-zà-ÿ]/i.test(t)) phrases.push(t); } });
verif(phrases.length >= 10, 'je ne trouve plus les phrases du jeu');
phrases.forEach(function (t) { verif(!/ {2}|\b(?:undefined|null|NaN)\b|�|[{}<>]|'/.test(t) && !/[^\s\u00a0][!?;:»]/.test(t), 'signe étrange dans « ' + t + ' »'); });

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + (J.DEFIS7.length + J.MIROIRS.length) + ' défis, ' + phrases.length + ' phrases.');
process.exit(soucis.length ? 1 : 0);
