// Contrôle des données : node verifier.js
// Chaque mission a des étapes jouables et une seule bonne réponse ; les grilles abstraites recouvrent bien la feuille.
// Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
var D = require('./grands.js'), fs = require('fs'), erreurs = 0, total = 0;
function dire(ok, quoi) { total++; if (!ok) { erreurs++; console.log('  FAUX ' + quoi); } }
var TYPES = ['peindre', 'tri', 'toucher', 'nuances', 'symetrie', 'frise', 'poser', 'lumiere', 'mondrian', 'savoir', 'style'], GRANDS = ['savoir', 'regle', 'choisir', 'pointer', 'valeurs', 'carreau'];
function periode(l) { for (var p = 1; p * 2 <= l.length; p++) { var ok = true; for (var i = 0; i + p < l.length; i++) if (l[i] !== l[i + p]) { ok = false; break; } if (ok) return p; } return 0; }
['4', '7', '9'].forEach(function (age) {
  for (var n = 0; n < 6; n++) {
    var S = D.serie(age, n), ou = age + ' ans, série ' + n + ' : ';
    dire(S.length === D.nombre, ou + 'huit missions');
    S.forEach(function (m, i) {
      dire(m.titre && m.chute && m.icone && m.etapes.length > 0, ou + 'mission ' + (i + 1) + ' complète');
      m.etapes.forEach(function (e, k) {
        var q = ou + m.id + ' étape ' + (k + 1) + ' ';
        dire((age === '9' ? GRANDS : TYPES).indexOf(e.type) >= 0 && typeof e.dit === 'string' && e.dit.length > 10, q + 'type et consigne');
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
// ---------- la série du dessinateur : chaque réponse est retrouvée par un autre chemin que celui de grands.js ----------
function croise(a, b, c, d) { var A = [b[0] - a[0], b[1] - a[1]], C = [d[0] - c[0], d[1] - c[1]], t = ((c[0] - a[0]) * C[1] - (c[1] - a[1]) * C[0]) / (A[0] * C[1] - A[1] * C[0]); return [a[0] + A[0] * t, a[1] + A[1] * t]; }
function pres(a, b, t) { return Math.abs(a - b) <= (t || 0.6); }
function nombres(svg) { return (svg.match(/NaN|undefined|Infinity/) || []).length === 0; }
var vus = {};
for (var n9 = 0; n9 < 6; n9++) D.serie(9, n9).forEach(function (m) {
  vus[m.id] = (vus[m.id] || {}); vus[m.id][JSON.stringify(m.etapes)] = 1;
  dire(typeof D.G.ICONES[m.icone] === 'string' || m.icone === 'perspective', m.id + ' : icône connue');
  m.etapes.forEach(function (e, k) {
    var q = 'série difficile ' + n9 + ', ' + m.id + ' étape ' + (k + 1) + ' : ', g = e.g, b = e.bons && e.bons[0], r, F;
    dire(e.dit.length <= 190 && (e.type === 'savoir' || e.aide || e.aides), q + 'consigne courte, avec une aide');
    dire(!/ans\b/.test(e.dit) || /pans|dans|sans/.test(e.dit), q + 'pas d’âge dans la consigne');
    if (e.type === 'savoir') { dire(e.titre && e.texte.length > 80 && e.texte.length < 330 && nombres(D.G.PLANS[e.figure.plan](e.figure.g, e.figure.p, {})), q + 'fiche'); return; }
    if (e.type === 'regle') {
      dire(D.G.ecart(e, e.depart) > e.tol * 2, q + 'le départ n’est pas déjà juste');
      dire(e.bons.every(function (x) { return D.G.ecart(e, x) === 0 && (e.axe === 'y' || x[0] > 8 && x[0] < 392) && (e.axe === 'x' || x[1] > 8 && x[1] < 292); }), q + 'la réponse est dans le tableau');
      dire([0, 1, 2].every(function (a) { return nombres(D.G.PLANS[e.plan](g, e.depart, { aide: a })) && nombres(D.G.PLANS[e.plan](g, b, { aide: a, fini: true })); }), q + 'dessin sans trou');
      if (e.plan === 'fuite') { r = D.G.PLANS.fuite(g, e.depart, {}).match(/<path d="M[^"]*Z"/g).slice(0, 4).map(function (p) { return p.match(/-?[\d.]+/g).map(Number); }); F = croise([r[0][0], r[0][1]], [r[0][6], r[0][7]], [r[2][0], r[2][1]], [r[2][6], r[2][7]]); dire(pres(F[0], b[0], 1) && pres(F[1], b[1], 1), q + 'les bords dessinés se coupent bien là (' + F + ')'); }
      if (e.plan === 'poteau') { r = croise([g.x0, g.yt], g.F, [b[0], 0], [b[0], 300]); dire(pres(r[1], b[1]) && pres(e.depart[0], b[0]), q + 'le haut est sur la ligne de fuite'); }
      if (e.plan === 'milieu') {
        var x1 = g.x0 + (g.F[0] - g.x0) * g.t; r = croise([g.x0, g.yt], [x1, g.yb + (g.F[1] - g.yb) * g.t], [g.x0, g.yb], [x1, g.yt + (g.F[1] - g.yt) * g.t]);
        dire(pres(r[0], b[0]), q + 'les diagonales se croisent là (' + r[0] + ' / ' + b[0] + ')'); dire(Math.abs((g.x0 + x1) / 2 - b[0]) > e.tol * 1.5, q + 'ce n’est pas le milieu du dessin');
        // en vrai : la distance vaut 1/(1-t) ; le poteau du milieu est à mi-chemin
        dire(pres((1 / (1 - 0) + 1 / (1 - g.t)) / 2, 1 / (1 - g.tb), 1e-9), q + 'mi-chemin en profondeur');
      }
      if (e.plan === 'personne') { var pied = g.part < 1 ? 240 : g.pieds, taille = (pied - g.H) / (15 / 16); dire(pres(pied - b[1], taille * g.part), q + 'la taille suit l’horizon'); }
      if (e.plan === 'corps') dire(g.quoi === 'tete' ? pres((b[1] - 30) * g.tetes, 240) && Number.isInteger(240 / g.tetes) : pres((b[1] - 30) * 2, 240), q + 'la mesure tombe juste');
      if (e.plan === 'ombre') { r = croise(g.L, [g.x, g.yt], [0, g.sol], [400, g.sol]); dire(pres(r[0], b[0], 1), q + 'le rayon touche le sol là (' + r[0] + ')'); }
      if (e.plan === 'soleil') { r = Math.abs(b[0] - (g.mir ? 170 : 230)); dire(pres(r * g.h1, g.s1 * g.h2, 1e-6) && Number.isInteger(r / 5), q + 'ombres proportionnelles : ' + r / 10 + ' m'); }
      if (e.plan === 'tiers') dire(e.bons.every(function (x) { return (pres(x[1], 100) || pres(x[1], 200)) && (e.axe === 'y' || pres(x[0] * 3 % 400, 0, 2) || pres(x[0] * 3 % 400, 400, 2)); }), q + 'aux tiers');
    }
    if (e.type === 'choisir') {
      dire(e.choix.length === 3 && new Set(e.choix).size === 3 && e.bon >= 0 && e.choix.every(function (c) { return nombres(D.G.OPTIONS[e.plan](c)); }), q + 'trois dessins différents');
      if (e.plan === 'boite') dire({ '1': /plus bas/, '0': /juste à la hauteur/, '-1': /plus haut/ }[e.choix[e.bon]].test(e.dit), q + 'la bonne boîte');
      else dire({ 8: /l’adulte \?/, 6: /l’enfant \?/, 4: /le bébé \?/ }[e.choix[e.bon]].test(e.dit), q + 'la bonne silhouette');
    }
    if (e.type === 'pointer') { var pts = D.G.points(e); dire(e.suite.every(function (s) { return e.aides[s[0]] && pts.some(function (p) { return p.z === s[0] && D.G.zone(e, p.x, p.y) === s[0]; }); }) && pts.every(function (p) { return D.G.zone(e, p.x, p.y) === p.z; }) && nombres(D.G.SCENES[e.plan](g)), q + 'chaque zone se touche'); }
    if (e.type === 'valeurs') {
      var L = e.L, n = Math.hypot(L[0], L[1], L[2]), h = Math.SQRT1_2, s = [L[1], (L[2] - L[0]) * h, (L[2] + L[0]) * h].map(function (x) { return x / n; }), rang = s.map(function (x) { return s.filter(function (y) { return y > x; }).length; });
      dire(s.every(function (x, i) { return s.every(function (y, j) { return i === j || Math.abs(x - y) > 0.12; }); }), q + 'trois valeurs bien séparées ' + s); dire([0, 1, 2].every(function (i) { return D.G.valeur(L, i) === rang[i]; }) && rang.slice().sort().join() === '0,1,2', q + 'clair, moyen, foncé : ' + rang);
      dire(L[0] < 0 === D.G.lampe(L)[0] < 200, q + 'la lampe est dessinée du bon côté');
    }
    if (e.type === 'carreau') {
      dire(e.pts.length >= 6 && new Set(e.pts.map(String)).size === e.pts.length && e.pts.every(function (p) { return p[0] >= 0 && p[0] <= e.n[0] && p[1] >= 0 && p[1] <= e.n[1]; }), q + 'points dans la grille, tous différents');
      var tousP = [], i, j; for (i = 0; i <= e.n[0]; i++) for (j = 0; j <= e.n[1]; j++) tousP.push(D.G.croisement(e, i, j));
      dire(tousP.every(function (p, a) { return p[0] > 22 && p[0] < 394 && p[1] > 20 && p[1] < 290 && tousP.every(function (o, c) { return a === c || Math.hypot(p[0] - o[0], p[1] - o[1]) >= 42; }); }), q + 'croisements bien séparés');
    }
  });
});
Object.keys(vus).forEach(function (id) { dire(Object.keys(vus[id]).length >= 3, id + ' : au moins trois versions (' + Object.keys(vus[id]).length + ')'); });
// les grilles de l'abstraction géométrique : des rectangles qui recouvrent exactement la feuille de 12 × 9, sans se chevaucher
var src = fs.readFileSync(__dirname + '/toile.js', 'utf8'), m = /T\.grilles = (\[[\s\S]*?\]);\n/.exec(src), grilles = JSON.parse(m[1]);
grilles.forEach(function (g, k) {
  var cases = {}, ok = true;
  g.forEach(function (r) { for (var x = r[0]; x < r[0] + r[2]; x++) for (var y = r[1]; y < r[1] + r[3]; y++) { if (cases[x + ',' + y] || x > 11 || y > 8) ok = false; cases[x + ',' + y] = 1; } if (r[2] < 2 || r[3] < 2) ok = false; });
  dire(ok && Object.keys(cases).length === 108, 'grille ' + (k + 1) + ' : pavage exact, cases d’au moins 2 unités');
});
console.log(erreurs ? erreurs + ' erreur(s) sur ' + total + ' contrôles' : 'Données correctes : ' + total + ' contrôles');
process.exit(erreurs ? 1 : 0);
