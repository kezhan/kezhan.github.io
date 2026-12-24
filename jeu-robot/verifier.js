// node verifier.js : prouve que chaque niveau a une solution dans la limite de blocs, avec la règle du jeu elle-même
// (niveaux.js). Vérifie aussi que la limite oblige bien à trouver la boucle à 7 ans, et que les programmes à bogue
// échouent avant d'être réparés, et que chaque mission reste juste quand l'île est tournée, vue en miroir ou remplacée par
// une île voisine. (Que la solution annoncée soit la plus courte de toutes : node outils/plus-court.js.)
// Sort avec un code d'erreur au moindre écart.
'use strict';
var R = require('./niveaux.js');
var erreurs = 0;
function dire(ok, texte) { if (!ok) erreurs++; console.log((ok ? '  ok  ' : ' RATÉ ') + texte); }
function types(s, vus) { s.forEach(function (n) { vus[n.t] = 1; if (n.c) types(n.c, vus); }); return vus; }
function profondeur(s) { return s.reduce(function (p, n) { return Math.max(p, n.c ? 1 + profondeur(n.c) : 0); }, 0); }
function comptes(s) { return s.every(function (n) { return (n.t !== 'R' || (n.n >= 2 && n.n <= 12)) && (!n.c || comptes(n.c)); }); }

var LISTES = { 4: R.NIVEAUX[4], 7: R.NIVEAUX[7], 9: R.GRANDES };      // 9 : les grandes missions, de 9 à 12 ans
[4, 7, 9].forEach(function (age) {
  console.log('\n=== ' + age + ' ans : ' + LISTES[age].length + ' niveaux ===');
  dire(LISTES[age].length >= 10, 'au moins 10 niveaux');
  dire(LISTES[age].map(function (n) { return n.memo; }).sort(function (a, b) { return a - b; }).every(function (x, i) { return x === i + (age === 9 ? R.NIVEAUX[7].length : 0); }), 'une place de sauvegarde par mission');
  // la montée des 4 ans : six blocs au plus, et jamais plus de deux blocs de plus que la mission la plus longue déjà vue
  if (age === 4) (function () {
    var haut = 2, bon = true;
    R.NIVEAUX[4].forEach(function (n) { [n].concat(n.autres || []).forEach(function (v) { if (v.sol.length > 6 || v.sol.length > haut + 2) bon = false; }); haut = Math.max(haut, n.sol.length); });
    dire(bon, 'les programmes s’allongent doucement (6 blocs au plus)');
  })();
  else dire(LISTES[age].slice(-2).every(function (n) { return /^Défi/.test(n.titre); }), 'les deux dernières missions sont annoncées comme des défis');
  LISTES[age].forEach(function (niv, i) {
    var nom = 'niveau ' + (i + 1) + ' « ' + niv.titre + ' »';
    var departs = niv.g.join('').replace(/[^\^>v<]/g, '').length, larg = niv.g.every(function (l) { return l.length === niv.g[0].length; });
    var m = R.lire(niv);
    dire(departs === 1 && larg && /^[.#o*B^>v<]+$/.test(niv.g.join('')) && (m.base || m.cristaux.length), nom + ' : grille valide (' + m.l + '×' + m.h + ', ' + m.cristaux.length + ' cristal(aux)' + (m.base ? ', une fusée' : '') + ')');

    var main = R.analyser(niv.sol), fn = R.analyser(niv.fn || ''), n = R.compter(main) + R.compter(fn);
    var res = R.executer(m, main, fn), vus = types(fn, types(main, {}));
    var permis = Object.keys(vus).every(function (t) { return niv.cmd.indexOf(t) >= 0; });
    var posable = profondeur(main) <= 2 && profondeur(fn) <= 2 && comptes(main) && comptes(fn) && !types(fn, {}).F;
    dire(res.fin === 'gagne' && n <= niv.max && permis && posable,
      nom + ' : la solution ' + niv.sol + (niv.fn ? ' avec F=' + niv.fn : '') + ' gagne en ' + n + ' bloc(s) sur ' + niv.max + ' (' + res.pas.length + ' pas), avec les seuls blocs proposés (' + niv.cmd + ')');
    dire(R.ecrire(main) === niv.sol, nom + ' : l’écriture courte se relit à l’identique');

    var court = R.plusCourt(m, niv.cmd);
    if (age === 4) {
      dire(court.n === n && n >= 2 && n <= 6, nom + ' : le plus court programme fait ' + court.n + ' blocs (' + court.p + '), comme la solution ; entre 2 et 6');
      dire(R.executer(m, R.analyser(court.p), []).fin === 'gagne', nom + ' : le programme trouvé par la recherche gagne aussi');
    } else if (/[RSTF]/.test(niv.cmd)) {
      dire(court.n > niv.max, nom + ' : sans boucle il faudrait ' + court.n + ' blocs (' + court.p + '), plus que les ' + niv.max + ' permis : la limite oblige à structurer');
    } else {
      dire(court.n === n && n <= niv.max, nom + ' : le plus court programme fait ' + court.n + ' blocs (' + court.p + '), comme la solution ; ' + niv.max + ' permis');
    }
    if (niv.bogue) {
      var b = R.analyser(niv.bogue), bf = R.analyser(niv.bogueFn || ''), rb = R.executer(m, b, bf);
      dire(rb.fin !== 'gagne' && R.compter(b) + R.compter(bf) <= niv.max && (niv.bogue !== niv.sol || (niv.bogueFn || '') !== (niv.fn || '')), nom + ' : le programme à bogue ' + niv.bogue + ' échoue bien (« ' + rb.fin + ' ») et se répare en ' + niv.sol + (niv.fn ? ' avec F=' + niv.fn : ''));
    }
    dire(R.executer(m, [], []).fin === 'rien', nom + ' : un programme vide ne gagne pas');
    // rien ne doit être caché : ni un cristal, ni le départ, ni Boulon le long du chemin, ni une case de ce chemin
    var caches = R.caches(niv);
    dire(!caches.length, nom + ' : rien n’est caché à l’écran' + (caches.length ? ' — ' + caches.join(' ; ') : ' (cristaux, départ, robot, cases du chemin, trous et rochers)'));
    // les textes : complets, et à la française (espace insécable avant ! ? : ; et dans les guillemets)
    var textes = [niv.titre, age === 4 ? niv.dit : niv.mot, age === 4 ? 'x' : niv.aide, age === 4 ? 'x' : niv.piste || niv.aide, niv.retenir];
    if (age === 4) dire(niv.dit.length <= 110, nom + ' : consigne courte (' + niv.dit.length + ' signes)');
    dire(textes.every(function (t) { return typeof t === 'string' && t.length > 0 && !/ [!?:;»]|« |'|\.\.\./.test(t); }), nom + ' : consigne, aide et « à retenir » écrits, avec la typographie française');

    // la variété : toutes les vues de la mission (tournée, en miroir, île voisine) se gagnent de la même façon
    var vues = R.variantes(niv, false).concat(R.variantes(niv, true)), pb = [];
    vues.forEach(function (v) {
      var vm = R.lire(v), vmain = R.analyser(v.sol), vfn = R.analyser(v.fn || ''), vn = R.compter(vmain) + R.compter(vfn), vr = R.executer(vm, vmain, vfn), vc = R.plusCourt(vm, v.cmd);
      var vt = types(vfn, types(vmain, {})), d = v.g.join('').replace(/[^\^>v<]/g, '').length;
      if (d !== 1 || !v.g.every(function (l) { return l.length === v.g[0].length; })) pb.push(v.vue + ' : grille abîmée');
      if (vr.fin !== 'gagne' || vn > v.max) pb.push(v.vue + ' : ' + v.sol + ' ne gagne pas (' + vr.fin + ')');
      if (!Object.keys(vt).every(function (t) { return v.cmd.indexOf(t) >= 0; }) || v.cmd.length !== niv.cmd.length) pb.push(v.vue + ' : blocs proposés ' + v.cmd);
      if (R.caches(v).length) pb.push(v.vue + ' : ' + R.caches(v)[0]);
      if (age === 4 ? vc.n !== vn : /[RSTF]/.test(v.cmd) ? vc.n <= v.max : vc.n !== vn) pb.push(v.vue + ' : plus court sans boucle en ' + vc.n);
      if (v.bogue && (R.executer(vm, R.analyser(v.bogue), R.analyser(v.bogueFn || '')).fin !== R.executer(m, R.analyser(niv.bogue), R.analyser(niv.bogueFn || '')).fin)) pb.push(v.vue + ' : le bogue ne rate plus pareil');
      if (age === 4 && (vn < 2 || vn > 6)) pb.push(v.vue + ' : ' + vn + ' blocs');
    });
    var iles = {}; vues.forEach(function (v) { iles[v.g.join('|')] = 1; });
    dire(!pb.length && Object.keys(iles).length >= 4, nom + ' : ' + Object.keys(iles).length + ' îles différentes d’une partie à l’autre, toutes gagnées par leur solution' + (pb.length ? ' — ' + pb.slice(0, 3).join(' ; ') : ''));
  });
});

dire(R.AGES[4].length === R.NIVEAUX[4].length && R.AGES[7].length === R.NIVEAUX[7].length + R.GRANDES.length && [4, 7].every(function (a) { return R.AGES[a].every(function (x, i, t) { return !i || x > t[i - 1]; }); }), 'les âges habituels montent, un par mission');
dire(R.AGES[7].filter(function (a) { return a <= 11; }).length === R.NIVEAUX[7].length + 2 && /T/.test(R.GRANDES[2].cmd) && !/T/.test(R.GRANDES[0].cmd + R.GRANDES[1].cmd), 'à 12 ans, on commence au plus loin par la mission qui présente « tant que libre »');

// La règle elle-même : quelques cas qui ne doivent pas bouger.
console.log('\n=== la règle ===');
var essai = { g: ['>.#', '.o.', '*.B'] };
dire(R.executer(essai, R.analyser('AA'), []).fin === 'bute', 'avancer dans un rocher : « bute »');
dire(R.executer(essai, R.analyser('ADA'), []).fin === 'vide', 'avancer dans un trou : « vide »');
dire(R.executer(essai, R.analyser('GA'), []).fin === 'vide', 'sortir de l’île : « vide »');
dire(R.executer(essai, R.analyser('DAAGAA'), []).fin === 'cristaux', 'arriver sans le cristal : « cristaux »');
dire(R.executer(essai, R.analyser('DAAP'), []).fin === 'base', 'ramasser sans rejoindre la fusée : « base »');
dire(R.executer(essai, R.analyser('DAAPGAA'), []).fin === 'gagne', 'le bon chemin : « gagne »');
dire(R.executer(essai, R.analyser('D2(A)PG2(?(G)A)'), []).fin === 'gagne', 'boucles et « si obstacle » imbriqués');
dire(R.executer(essai, R.analyser('DFPGF'), R.analyser('AA')).fin === 'gagne', 'la fonction appelée deux fois');
dire(R.executer(essai, R.analyser('DT(AP)GT(A)'), []).fin === 'gagne' && R.executer(essai, R.analyser('GT(A)DT(A)'), []).pas.filter(function (p) { return p.type === 'T'; }).length === 3, '« tant que libre » s’arrête devant l’obstacle, et ne fait rien si la voie est déjà bouchée');
dire(R.executer(essai, R.analyser('T(DDDD)'), []).fin === 'long' && R.executer(essai, R.analyser('T()'), []).fin === 'long', '« tant que libre » qui n’avance pas : arrêté');
dire(R.executer(essai, R.analyser('F'), R.analyser('F')).fin !== 'gagne', 'une fonction qui s’appelle elle-même ne tourne pas sans fin');
dire(R.executer(essai, R.analyser('12(12(12(G)))'), []).fin === 'long', 'un programme interminable est arrêté');

dire(R.recouvre('fusee', 2, 2, 'cristal', 1, 1) && R.recouvre('fusee', 2, 2, 'robot', 1, 1) && !R.recouvre('fusee', 1, 1, 'robot', 2, 2), 'la fusée cache ce qui est juste derrière elle, pas ce qui est devant');
dire(!R.recouvre('rocher', 2, 2, 'cristal', 1, 1) && !R.recouvre('rocher', 2, 1, 'robot', 1, 1) && !R.recouvre('fusee', 2, 1, 'robot', 1, 1), 'un rocher ou une fusée à côté ne cache rien');

console.log(erreurs ? '\n' + erreurs + ' erreur(s).' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
