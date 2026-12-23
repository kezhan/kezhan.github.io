#!/usr/bin/env node
/* Vérifie que chaque tableau de « La tournée du traîneau » a une solution.
 *   node jeu-tournee-traineau/verifier-niveaux.js
 * Pour chaque tableau :
 *   - la solution de référence est rejouée par la vraie règle du jeu (simuler) et doit gagner ;
 *   - elle tient dans le nombre de blocs disponibles et n'utilise que les ordres proposés ;
 *   - un parcours en largeur cherche le plus court programme sans boucle ;
 *     à 4 ans il doit tenir dans les blocs disponibles et la solution de référence doit être aussi courte ;
 *     à 7 ans, dès que « répéter » est proposé, il ne doit PAS tenir (sinon la boucle ne sert à rien).
 * Puis les tournées surprises (tirées au hasard par hasard() une fois les 10 tableaux réussis) : 2000 tirages par âge.
 */
'use strict';
var T = require('./niveaux.js');

function plusCourt(plan) {
  var total = plan.maisons.length, plein = (1 << total) - 1;
  var cle = function (e) { return [e.x, e.y, e.d, e.m].join(','); };
  var debut = { x: plan.depart.x, y: plan.depart.y, d: plan.depart.d, m: 0, n: 0 };
  var file = [debut], vus = {}; vus[cle(debut)] = true;
  while (file.length) {
    var e = file.shift();
    if (e.m === plein) return e.n;
    var suites = [{ x: e.x, y: e.y, d: (e.d + 3) % 4, m: e.m }, { x: e.x, y: e.y, d: (e.d + 1) % 4, m: e.m }];
    var nx = e.x + T.DIRS[e.d][0], ny = e.y + T.DIRS[e.d][1];
    if (nx >= 0 && ny >= 0 && nx < plan.cols && ny < plan.rows && !plan.obstacles[ny * plan.cols + nx]) {
      suites.push({ x: nx, y: ny, d: e.d, m: e.m });
    }
    var idx = plan.maisonEn[e.y * plan.cols + e.x];
    if (idx !== undefined && !(e.m & (1 << idx))) suites.push({ x: e.x, y: e.y, d: e.d, m: e.m | (1 << idx) });
    suites.forEach(function (s) { if (!vus[cle(s)]) { vus[cle(s)] = true; s.n = e.n + 1; file.push(s); } });
  }
  return Infinity;
}

var fautes = 0;
function exiger(vrai, ou, quoi) { if (!vrai) { fautes += 1; console.log('  ECHEC ' + ou + ' : ' + quoi); } }

[4, 7].forEach(function (age) {
  console.log(age + ' ans');
  T.NIVEAUX[age].forEach(function (niv, i) {
    var ou = age + ' ans, tableau ' + (i + 1);
    var plan = T.lire(niv), prog = T.lireSolution(niv.sol), blocs = T.compter(prog);
    var res = T.simuler(plan, prog), court = plusCourt(plan), boucle = niv.cmd.indexOf('R') >= 0;
    exiger(niv.g.every(function (l) { return l.length === plan.cols; }), ou, 'lignes de longueurs différentes');
    exiger(plan.depart, ou, 'pas de départ');
    exiger(plan.maisons.length > 0, ou, 'pas de maison');
    exiger(res.issue === 'gagne', ou, 'la solution de référence donne « ' + res.issue + ' »');
    exiger(blocs <= plan.max, ou, 'la solution (' + blocs + ' blocs) dépasse max (' + plan.max + ')');
    exiger(blocs <= plan.par, ou, 'la solution (' + blocs + ' blocs) dépasse par (' + plan.par + ')');
    exiger(T.derouler(prog).every(function (p) { return niv.cmd.indexOf(p.c) >= 0; }), ou, 'ordre absent de la palette');
    exiger(boucle || prog.every(function (it) { return typeof it === 'string'; }), ou, 'boucle sans « répéter » dans la palette');
    exiger(court < Infinity, ou, 'aucun chemin ne livre toutes les maisons');
    if (age === 4) {
      exiger(plan.cols <= 4 && plan.rows <= 3, ou, 'grille trop grande pour 4 ans');
      exiger(!boucle && !Object.keys(plan.obstacles).length, ou, 'ni boucle ni obstacle à 4 ans');
      exiger(blocs === court, ou, 'solution de ' + blocs + ' ordres, le plus court en fait ' + court);
    } else if (boucle) {
      exiger(court > plan.max, ou, 'se résout sans boucle en ' + court + ' blocs (max ' + plan.max + ')');
    } else {
      exiger(court <= plan.max, ou, 'sans boucle il faut ' + court + ' blocs (max ' + plan.max + ')');
    }
    console.log('  ' + (i + 1 < 10 ? ' ' : '') + (i + 1) + '. ' + plan.cols + 'x' + plan.rows + '  ' + plan.maisons.length +
      ' maison(s)  solution ' + niv.sol + ' = ' + blocs + ' blocs (max ' + plan.max + ', 3 étoiles ≤ ' + plan.par +
      ')  sans boucle : ' + court + '  ' + (res.issue === 'gagne' ? 'OK' : 'KO'));
  });
});
/* Les tournées surprises (tirées au hasard dans le jeu) : on en tire beaucoup, avec un hasard reproductible,
 * et chacune doit être soluble par sa propre solution, dans ses blocs, et aussi courte que le parcours en largeur d'ici. */
var graine = 20261224;
function alea() { graine = (graine * 1664525 + 1013904223) % 4294967296; return graine / 4294967296; }
var TIRAGES = 2000;
[4, 7].forEach(function (age) {
  var avant = fautes, mini = Infinity, maxi = 0;
  for (var k = 0; k < TIRAGES; k += 1) {
    var niv = T.hasard(age, alea), ou = age + ' ans, surprise ' + (k + 1) + ' ' + JSON.stringify(niv.g);
    var plan = T.lire(niv), prog = T.lireSolution(niv.sol), res = T.simuler(plan, prog);
    exiger(res.issue === 'gagne', ou, 'la solution donne « ' + res.issue + ' »');
    exiger(T.compter(prog) <= plan.max, ou, 'la solution dépasse max');
    exiger(T.compter(prog) === plusCourt(plan), ou, 'la solution n\'est pas la plus courte');
    exiger(plan.cols <= (age === 4 ? 4 : 5) && plan.rows <= (age === 4 ? 3 : 4), ou, 'grille trop grande');
    exiger(age === 7 || !Object.keys(plan.obstacles).length, ou, 'obstacle à 4 ans');
    mini = Math.min(mini, niv.sol.length); maxi = Math.max(maxi, niv.sol.length);
  }
  console.log(age + ' ans : ' + TIRAGES + ' tournées surprises, solutions de ' + mini + ' à ' + maxi + ' ordres  ' + (fautes === avant ? 'OK' : 'KO'));
});
console.log(fautes ? fautes + ' problème(s).' : 'Les 20 tableaux et les tournées surprises sont solubles.');
process.exit(fautes ? 1 : 0);
