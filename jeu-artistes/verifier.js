// Contrôle des données : node verifier.js
// Chaque mission a des étapes jouables et une seule bonne réponse ; les grilles abstraites recouvrent bien la feuille.
// Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
var D = require('./donnees.js'), fs = require('fs'), erreurs = 0, total = 0;
function dire(ok, quoi) { total++; if (!ok) { erreurs++; console.log('  FAUX ' + quoi); } }
var TYPES = ['peindre', 'tri', 'toucher', 'nuances', 'symetrie', 'frise', 'poser', 'lumiere', 'mondrian', 'savoir', 'style'];
function periode(l) { for (var p = 1; p * 2 <= l.length; p++) { var ok = true; for (var i = 0; i + p < l.length; i++) if (l[i] !== l[i + p]) { ok = false; break; } if (ok) return p; } return 0; }
['4', '7'].forEach(function (age) {
  for (var n = 0; n < 6; n++) {
    var S = D.serie(age, n), ou = age + ' ans, série ' + n + ' : ';
    dire(S.length === D.nombre, ou + 'huit missions');
    S.forEach(function (m, i) {
      dire(m.titre && m.chute && m.icone && m.etapes.length > 0, ou + 'mission ' + (i + 1) + ' complète');
      m.etapes.forEach(function (e, k) {
        var q = ou + m.id + ' étape ' + (k + 1) + ' ';
        dire(TYPES.indexOf(e.type) >= 0 && typeof e.dit === 'string' && e.dit.length > 10, q + 'type et consigne');
        if (age === '4') dire(e.dit.length <= 170, q + 'consigne courte pour être dite à voix haute (' + e.dit.length + ')');
        if (e.type === 'frise') {
          var visible = e.ligne.slice(0, e.ligne.length - e.trous), p = periode(e.ligne);
          dire(p > 0 && visible.length >= p * 2, q + 'le motif est montré deux fois en entier avant les trous');
          dire(new Set(e.choix).size === e.choix.length && e.ligne.slice(-e.trous).every(function (x) { return e.choix.indexOf(x) >= 0; }), q + 'les réponses sont parmi les choix, sans doublon');
          // aucun autre choix ne prolonge la frise
          e.ligne.slice(-e.trous).forEach(function (bon, j) { e.choix.forEach(function (c) { if (c !== bon) { var l = e.ligne.slice(0, e.ligne.length - e.trous + j).concat([c]); dire(!periode(l) || periode(l) > p, q + 'un seul tampon continue la frise'); } }); });
        }
        if (e.type === 'tri') dire(e.objets.length >= 6 && e.objets.every(function (o) { return o.tableau || e.bacs.some(function (b) { return b.id === o.bac; }); }) && e.bacs.every(function (b) { return e.aides[b.id]; }), q + 'chaque objet a son bac, chaque bac son aide');
        if (e.type === 'tri' && e.objets[0].tache) dire(e.objets.every(function (o) { return (D.chaud.indexOf(o.tache) >= 0) === (o.bac === 'chaud') && (D.froid.indexOf(o.tache) >= 0) === (o.bac === 'froid'); }), q + 'rouge, orange, jaune sont chauds ; bleu, vert, violet sont froids');
        if (e.type === 'nuances') dire(e.ordre.slice().sort().join() === Array.from({ length: e.n }, function (_, j) { return j; }).join(), q + 'les pots sont tous là, une fois chacun');
        if (e.type === 'symetrie') dire(e.motif.length === 4 && new Set(e.motif).size === 4 && e.motif.every(function (c) { return e.pots.indexOf(c) >= 0; }), q + 'quatre couleurs différentes, toutes dans les pots');
        if (e.type === 'peindre') dire(e.outils.length && e.couleurs.length && e.buts.every(function (b) { return (!b.outil || e.outils.indexOf(b.outil) >= 0) && (!b.couleurs || b.couleurs.every(function (c) { return e.couleurs.indexOf(c) >= 0; })); }), q + 'les buts sont atteignables avec la palette donnée');
        if (e.type === 'lumiere' && e.lampe) dire([-1, 0, 1].indexOf(e.lampe[0]) >= 0 && e.lampe[1] < 0, q + 'la lampe est en haut, à gauche, au milieu ou à droite');
        if (e.type === 'style') dire(['pointillisme', 'impressionnisme', 'decoupes', 'geometrique'].indexOf(e.style) >= 0 && ['arbre', 'bateau', 'maison', 'fleurs'].indexOf(e.sujet) >= 0, q + 'style et sujet connus');
      });
    });
    if (age === '7') dire(new Set(S[7].etapes.filter(function (e) { return e.type === 'style'; }).map(function (e) { return e.style; })).size === 4, ou + 'les quatre styles sont tous à reconnaître');
  }
});
// les grilles de l'abstraction géométrique : des rectangles qui recouvrent exactement la feuille de 12 × 9, sans se chevaucher
var src = fs.readFileSync(__dirname + '/toile.js', 'utf8'), m = /T\.grilles = (\[[\s\S]*?\]);\n/.exec(src), grilles = JSON.parse(m[1]);
grilles.forEach(function (g, k) {
  var cases = {}, ok = true;
  g.forEach(function (r) { for (var x = r[0]; x < r[0] + r[2]; x++) for (var y = r[1]; y < r[1] + r[3]; y++) { if (cases[x + ',' + y] || x > 11 || y > 8) ok = false; cases[x + ',' + y] = 1; } if (r[2] < 2 || r[3] < 2) ok = false; });
  dire(ok && Object.keys(cases).length === 108, 'grille ' + (k + 1) + ' : pavage exact, cases d’au moins 2 unités');
});
console.log(erreurs ? erreurs + ' erreur(s) sur ' + total + ' contrôles' : 'Données correctes : ' + total + ' contrôles');
process.exit(erreurs ? 1 : 0);
