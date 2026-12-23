// node verifier.js : prouve que chaque niveau a une solution dans la limite de blocs, avec la règle du jeu elle-même
// (niveaux.js). Vérifie aussi que la limite oblige bien à trouver la boucle à 7 ans, et que les programmes à bogue
// échouent avant d'être réparés. Sort avec un code d'erreur au moindre écart.
'use strict';
var R = require('./niveaux.js');
var erreurs = 0;
function dire(ok, texte) { if (!ok) erreurs++; console.log((ok ? '  ok  ' : ' RATÉ ') + texte); }
function types(s, vus) { s.forEach(function (n) { vus[n.t] = 1; if (n.c) types(n.c, vus); }); return vus; }
function profondeur(s) { return s.reduce(function (p, n) { return Math.max(p, n.c ? 1 + profondeur(n.c) : 0); }, 0); }
function comptes(s) { return s.every(function (n) { return (n.t !== 'R' || (n.n >= 2 && n.n <= 12)) && (!n.c || comptes(n.c)); }); }

[4, 7].forEach(function (age) {
  console.log('\n=== ' + age + ' ans : ' + R.NIVEAUX[age].length + ' niveaux ===');
  dire(R.NIVEAUX[age].length >= 10, 'au moins 10 niveaux');
  R.NIVEAUX[age].forEach(function (niv, i) {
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
    } else if (/[RSF]/.test(niv.cmd)) {
      dire(court.n > niv.max, nom + ' : sans boucle il faudrait ' + court.n + ' blocs (' + court.p + '), plus que les ' + niv.max + ' permis : la limite oblige à structurer');
    } else {
      dire(court.n > 0 && court.n <= niv.max, nom + ' : faisable en ' + court.n + ' blocs simples sur ' + niv.max);
    }
    if (niv.bogue) {
      var b = R.analyser(niv.bogue), bf = R.analyser(niv.bogueFn || ''), rb = R.executer(m, b, bf);
      dire(rb.fin !== 'gagne' && R.compter(b) + R.compter(bf) <= niv.max && niv.bogue !== niv.sol, nom + ' : le programme à bogue ' + niv.bogue + ' échoue bien (« ' + rb.fin + ' ») et se répare en ' + niv.sol);
    }
    dire(R.executer(m, [], []).fin === 'rien', nom + ' : un programme vide ne gagne pas');
  });
});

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
dire(R.executer(essai, R.analyser('F'), R.analyser('F')).fin !== 'gagne', 'une fonction qui s’appelle elle-même ne tourne pas sans fin');
dire(R.executer(essai, R.analyser('12(12(12(G)))'), []).fin === 'long', 'un programme interminable est arrêté');

console.log(erreurs ? '\n' + erreurs + ' erreur(s).' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
