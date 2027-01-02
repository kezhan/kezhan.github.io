#!/usr/bin/env node
// node verifier.js [graines]
// Contrôle toutes les données de La fête foraine du hasard, sans navigateur :
//  - chaque activité, pour des centaines de graines : cinq défis bien formés, des textes propres, des dessins qui existent ;
//  - chaque défi a une solution (resoudre) que les règles acceptent, et tous les états voisins (faux) sont refusés ;
//  - la bonne réponse de chaque question est recalculée ici, autrement, à partir de ce qu'on voit (le contenu du sac,
//    les parts de la roue, les 36 lancers de deux dés, le graphique, le tableau) : jamais à partir d'un tirage ;
//  - les expériences tirent bien au hasard sans tricher (fréquences proches des chances calculées) et leurs bilans
//    ne donnent jamais tort au raisonnement ;
//  - les fichiers de la page sont là, et l'aperçu fait 640 sur 360.
// Code de sortie 1 au moindre défaut.
'use strict';
var fs = require('fs'), path = require('path');
var F = require('./grands.js'), D = require('./dessins.js');
var GRAINES = +(process.argv[2] || 400);
var defauts = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai && defauts.length < 60) defauts.push(quoi); return vrai; }
function egal(a, b) { return JSON.stringify(a) === JSON.stringify(b); }
function compte(t, v) { return t.filter(function (x) { return x === v; }).length; }
function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }

/* ───────── les 36 lancers de deux dés, comptés ici ───────── */
var SOMMES = {};
for (var a1 = 1; a1 <= 6; a1++) for (var b1 = 1; b1 <= 6; b1++) SOMMES[a1 + b1] = (SOMMES[a1 + b1] || 0) + 1;

/* ───────── la bonne réponse d'une question, recalculée ───────── */
function attendu(d) {
  var r = d.raison, sc = d.scene, k, n, t, i, j, m, na, nb;
  switch (r.kind) {
    case 'plus': m = Math.max.apply(null, sc.groupes); return { v: m, unique: compte(sc.groupes, m) === 1 };
    case 'moins': m = Math.min.apply(null, sc.groupes); return { v: m, unique: compte(sc.groupes, m) === 1 };
    case 'autant': return { v: sc.modele, unique: compte(sc.groupes, sc.modele) === 1 };
    case 'evt3': t = sc.boules; k = compte(t, r.c); return { v: k === t.length ? 'sur' : k === 0 ? 'impossible' : 'peutetre', lie: egal(t, r.issues) };
    case 'evt4':
      t = sc.sorte === 'roue' ? sc.parts : sc.boules; k = compte(t, r.c); n = t.length;
      return { v: k === n ? 'certain' : k === 0 ? 'impossible' : k / n > 0.5 ? 'probable' : 'peu', lie: egal(t, r.issues), net: k === n || k === 0 || Math.abs(k / n - 0.5) >= 1 / 6 - 1e-9 };
    case 'roue-plus': case 'roue-moins':
      t = {}; sc.parts.forEach(function (c) { t[c] = (t[c] || 0) + 1; });
      k = Object.keys(t).sort(function (x, y) { return r.kind === 'roue-plus' ? t[y] - t[x] : t[x] - t[y]; });
      return { v: k[0], unique: k.length > 1 && t[k[0]] !== t[k[1]], lie: egal(sc.parts, r.issues) && d.options.every(function (o) { return t[o.v] > 0; }) };
    case 'roue-jamais':
      t = d.options.filter(function (o) { return sc.parts.indexOf(o.v) < 0; });
      return { v: t.length ? t[0].v : null, unique: t.length === 1, lie: egal(sc.parts, r.issues) };
    case 'duel':
      na = compte(sc.A, sc.c) / sc.A.length; nb = compte(sc.B, sc.c) / sc.B.length;
      return { v: Math.abs(na - nb) < 1e-9 ? 'pareil' : na > nb ? 'A' : 'B', lie: egal(sc.A, r.A) && egal(sc.B, r.B) && r.c === sc.c, net: Math.abs(na - nb) < 1e-9 || Math.abs(na - nb) > 0.1 };
    case 'juste':
      if (sc.quoi === 'roue') t = sc.parts.map(function (c) { return c === sc.A.coul ? 'A' : c === sc.B.coul ? 'B' : ''; });
      else if (sc.quoi === 'de') t = [1, 2, 3, 4, 5, 6].map(function (f) { return sc.A.faces.indexOf(f) >= 0 ? 'A' : sc.B.faces.indexOf(f) >= 0 ? 'B' : ''; });
      else { t = []; for (i = 1; i <= 6; i++) for (j = 1; j <= 6; j++) t.push(i + j === sc.A.somme ? 'A' : i + j === sc.B.somme ? 'B' : ''); }
      na = compte(t, 'A'); nb = compte(t, 'B');
      return { v: na === nb ? 'pareil' : na > nb ? 'A' : 'B', lie: egal(t, r.issues) && na > 0 && nb > 0 && (sc.quoi !== 'de' || sc.A.faces.every(function (f) { return sc.B.faces.indexOf(f) < 0; })) };
    // ── troisième allée : chaque probabilité est recomptée sur ce que l'on voit, et l'on cherche la réponse qui a cette valeur ──
    case 'chance': t = (sc.boules || sc.parts); k = t.filter(function (c) { return (r.c.indexOf(c) >= 0) !== !!r.sauf; }).length; return valeur(d, k, t.length, prevu(d, k, t.length) && k > 0 && k < t.length);
    case 'chance-de': k = [1, 2, 3, 4, 5, 6].filter(DE[r.dit]).length; return valeur(d, k, 6, prevu(d, k, 6));
    case 'attendu': t = (sc.boules || sc.parts); k = compte(t, r.c); return { v: r.N * k / t.length, lie: prevu(d, k, t.length) && d.dit.indexOf('*' + r.N + ' fois*') > 0 };
    case 'attendu-de': k = [1, 2, 3, 4, 5, 6].filter(DE[r.dit]).length; return { v: r.N * k / 6, lie: prevu(d, k, 6) && d.dit.indexOf('*' + r.N + ' fois*') > 0 };
    case 'attendu-des': return { v: r.N * SOMMES[r.somme] / 36, lie: prevu(d, SOMMES[r.somme], 36) && d.dit.indexOf('fera-t-elle ' + r.somme + ' ') > 0 };
    case 'des36': k = 0; for (i = 1; i <= 6; i++) for (j = 1; j <= 6; j++) k += { somme: i + j === r.v, double: i === j, min: i + j >= r.v, max: i + j <= r.v, un: i === r.v || j === r.v, impairs: (i * j) % 2 === 1, pareille: (i + j) % 2 === 0 }[r.ev] ? 1 : 0; return valeur(d, k, 36, !d.prevu || prevu(d, k, 36));
    case 'notes':
      t = sc.notes.slice(); n = t.length;
      if (r.q === 'manque') { k = n * r.m - somme(t.slice(0, -1)); return { v: k, lie: t[n - 1] === null && k >= 1 && d.dit.indexOf('*' + r.m + '*') > 0 }; }
      t.sort(function (x, y) { return x - y; }); return { v: r.q === 'moyenne' ? somme(t) / n : r.q === 'etendue' ? t[n - 1] - t[0] : (t[Math.floor((n - 1) / 2)] + t[Math.ceil((n - 1) / 2)]) / 2 };
    case 'denombre':
      m = sc.rangs.map(function (x) { return x.cs; }); k = {}; if (m.some(function (x) { return new Set(x).size !== x.length; })) return { v: null, lie: false };
      if (r.q === 'produit' || r.q === 'code') m[0].forEach(function (a) { m[1].forEach(function (b) { m[2].forEach(function (c) { k[a + b + c] = 1; }); }); });
      else if (r.q === 'ordre') (function f(p) { if (p.length === m[0].length) k[p.join()] = 1; else m[0].forEach(function (x) { if (p.indexOf(x) < 0) f(p.concat(x)); }); })([]);
      else m[0].forEach(function (a) { m[0].forEach(function (b) { if (a !== b) k[r.q === 'paires' ? [a, b].sort().join() : a + b] = 1; }); });
      return { v: Object.keys(k).length };
    case 'suite':      // tous les tirages possibles, un par un
      t = sc.boules || sc.parts; n = 0; k = 0;
      if (r.q === 'memoire') return valeur(d, compte(t, r.c), t.length, true);
      t.forEach(function (x, a) { t.forEach(function (y, b) {
        if (a === b && r.q !== 'deuxRemise') return;
        if (r.q === 'garde' || r.q === 'gardeAutre') { if (x === r.c) { n++; if (y === (r.q === 'garde' ? r.c : r.autre)) k++; } } else { n++; if (x === r.c && y === r.c) k++; } }); });
      return valeur(d, k, n, /remet/.test(d.dit) === (r.q === 'deuxRemise'));
    case 'lire-combien': return { v: sc.nb[r.i] };
    case 'lire-diff': return { v: sc.nb[r.i] - sc.nb[r.j], lie: sc.nb[r.i] > sc.nb[r.j] };
    case 'lire-total': return { v: somme(sc.nb) };
    case 'lire-plus': m = Math.max.apply(null, sc.nb); return { v: m, unique: compte(sc.nb, m) === 1 };
    case 'lire-moins': m = Math.min.apply(null, sc.nb); return { v: m, unique: compte(sc.nb, m) === 1 };
    case 'table-case': return { v: r.l + '-' + r.c, lie: d.options.length === sc.lignes.length * sc.cols.length && d.bon === r.l * sc.cols.length + r.c };
    case 'table-maxC': t = sc.val.map(function (x) { return x[r.c]; }); m = Math.max.apply(null, t); return { v: m, unique: compte(t, m) === 1, lie: d.options[d.bon].enfant === sc.lignes[t.indexOf(m)] };
    case 'table-totalL': return { v: somme(sc.val[r.l]) };
    case 'table-totalC': return { v: somme(sc.val.map(function (x) { return x[r.c]; })) };
    case 'de-egal': return { v: 'egal' };
    case 'somme-impossible': t = d.options.filter(function (o) { return !SOMMES[o.v]; }); return { v: t.length ? t[0].v : null, unique: t.length === 1 };
    case 'somme-plus':
      t = d.options.slice().sort(function (x, y) { return (SOMMES[y.v] || 0) - (SOMMES[x.v] || 0); });
      return { v: t[0].v, unique: SOMMES[t[0].v] > (SOMMES[t[1].v] || 0) };
    case 'arbre': t = {}; sc.A.forEach(function (x) { sc.B.forEach(function (y) { t[x + '+' + y] = 1; }); }); return { v: Object.keys(t).length, lie: r.a === sc.A.length && r.b === sc.B.length };
    case 'moyenne':
      t = sc.tours.slice();                                  // on nivelle pour de bon : un ticket du plus grand au plus petit
      for (i = 0; i < 200 && Math.max.apply(null, t) - Math.min.apply(null, t) > 1; i++) { t[t.indexOf(Math.max.apply(null, t))]--; t[t.indexOf(Math.min.apply(null, t))]++; }
      return { v: t[0], lie: t.every(function (x) { return x === t[0]; }) && egal(sc.tours, r.t) };
  }
  return null;
}

var DE = { 'un nombre pair': function (f) { return f % 2 === 0; }, 'un nombre impair': function (f) { return f % 2; }, 'plus de 4': function (f) { return f > 4; }, 'au moins 3': function (f) { return f >= 3; }, 'au plus 5': function (f) { return f <= 5; }, 'un multiple de 3': function (f) { return f % 3 === 0; }, 'moins de 3': function (f) { return f < 3; },
  'un 6': function (f) { return f === 6; }, 'un 1': function (f) { return f === 1; }, '5 ou 6': function (f) { return f > 4; } };
function part(v) { var p = String(v).split('/'); return p[0] / p[1]; }
// l'option qui vaut k sur n, et aucune autre ; ce qui est écrit (fraction, pour cent, nombre à virgule) vaut bien sa valeur
function valeur(d, k, n, lie) {
  var bons = d.options.filter(function (o) { return Math.abs(part(o.v) - k / n) < 1e-9; });
  var ecrits = d.options.every(function (o) { var t = o.t.replace(',', '.'), x = / %$/.test(t) ? parseFloat(t) / 100 : t.indexOf('/') > 0 ? part(t) : +t; return Math.abs(x - part(o.v)) < 1e-9; });
  return { v: bons.length ? bons[0].v : null, unique: bons.length === 1, lie: lie !== false && ecrits };
}
function prevu(d, k, n) { var p = chances(d.exp), s = d.prevu.cles.reduce(function (x, c) { return x + (p[c] || 0); }, 0); return Math.abs(s - k / n) < 1e-9 && Math.abs(d.prevu.num / d.prevu.den - k / n) < 1e-9; }

/* ───────── les dessins dont un défi a besoin existent ───────── */
function dessinable(d, ou) {
  var sc = d.scene || {};
  function couleur(c) { ok(D.HEX[c] && D.FONCE[c] && F.COUL[c], ou + ' : couleur inconnue ' + c); }
  function cat(c) { ok(D.OBJ[c] && F.CATS[c], ou + ' : catégorie sans dessin ou sans nom ' + c); }
  function enfant(k) { ok(F.ENFANTS[k] && D.visage(k).length > 50, ou + ' : enfant inconnu ' + k); }
  function item(k) { ok(F.ITEMS[k] && D.item(k).length > 20, ou + ' : objet de l’arbre inconnu ' + k); }
  if (d.type === 'tri') d.objets.forEach(function (o) { couleur(o.c); ok(F.LOTS[o.f] && D.lot(o.f, o.c).length > 20, ou + ' : lot inconnu ' + o.f); });
  if (d.type === 'peche') d.canards.forEach(couleur);
  if (d.type === 'tours') d.sortes.forEach(function (s) { couleur(s.c); ok(F.LOTS[s.f], ou + ' : lot inconnu'); });
  if (d.type === 'suite') d.motif.concat(d.options).forEach(function (k) { var p = k.split('-'); ok((p[0] === 'fanion' || p[0] === 'lampion') && D.pendu(k).length > 20, ou + ' : guirlande ' + k); couleur(p[1]); });
  if (d.type === 'batons' || d.type === 'graphe') d.cats.forEach(cat);
  if (d.type === 'fabrique') d.couleurs.forEach(couleur);
  if (d.type === 'repare') d.parts.forEach(couleur);
  if (d.type === 'niveler') d.enfants.forEach(enfant);
  if (d.type === 'arbre') { d.A.concat(d.B).forEach(item); ok(D.combo(d.theme, d.A[0], d.B[0]).length > 20 && D.arbre(d.theme, d.A, d.B, []).svg.length > 100, ou + ' : arbre'); }
  if (sc.sorte === 'groupes') ok(D.OBJ[sc.objet] && F.OBJETS[sc.objet], ou + ' : objet inconnu ' + sc.objet);
  if (sc.boules) sc.boules.forEach(couleur);
  if (sc.parts) sc.parts.forEach(couleur);
  if (sc.sorte === 'duel') sc.A.concat(sc.B).forEach(couleur);
  if (sc.cats) sc.cats.forEach(cat);
  if (sc.sorte === 'table') { sc.lignes.forEach(enfant); sc.cols.forEach(cat); }
  if (sc.sorte === 'arbre') sc.A.concat(sc.B).forEach(item);
  if (sc.sorte === 'choix') sc.rangs.forEach(function (x) { x.cs.forEach(couleur); ok(D.lot(x.f, x.cs[0]).length > 20, ou + ' : lot inconnu ' + x.f); });
  if (sc.sorte === 'tickets') sc.enfants.forEach(enfant);
  (d.options || []).forEach(function (o) { if (o.coul) couleur(o.coul); if (o.cat) cat(o.cat); if (o.enfant) enfant(o.enfant); if (o.ic) ok(D.SIGNE[o.ic], ou + ' : signe inconnu ' + o.ic); });
}

/* ───────── la forme d'un défi, sorte par sorte ───────── */
var TYPES = ['tri', 'peche', 'tours', 'suite', 'batons', 'graphe', 'qcm', 'fabrique', 'grille', 'arbre', 'repare', 'niveler'];
function forme(d, ou, age) {
  var i, t, k, n;
  function texte(s, nom, max) {
    ok(typeof s === 'string' && s.length > 5 && s.length <= (max || 240), ou + ' : texte « ' + nom + ' » absent ou trop long (' + (s && s.length) + ')');
    ok(!/undefined|NaN|null|\[object|  /.test(s), ou + ' : texte « ' + nom + ' » abîmé : ' + s);
    ok(/[.!?…]$/.test(s), ou + ' : texte « ' + nom + ' » sans ponctuation finale : ' + s);
    ok((s.match(/\*/g) || []).length % 2 === 0 && F.html(s).indexOf('*') < 0 && F.voix(s).indexOf('*') < 0, ou + ' : étoiles mal fermées : ' + s);
    ok(!/ (un|deux|trois|[0-9]+) (boule|part|face|façon|tour|ticket|dessin|bâton|enfant)s? /.test(' ' + s + ' ') || !/ (0|1) [a-zç]+s /.test(' ' + s.replace(/1 fois|0 fois/g, '') + ' ') || / 1 fois/.test(s), ou + ' : accord douteux : ' + s);
  }
  if (!ok(TYPES.indexOf(d.type) >= 0, ou + ' : sorte inconnue ' + d.type)) return;
  texte(d.dit, 'dit', age === 4 ? 150 : 240);
  // les accords après 0 et 1, et des aides qui tiennent toutes seules (elles remplacent la question à l'écran)
  [d.dit, d.dit2, d.mot, d.aide].forEach(function (x) { if (x) ok(!/(^|[^\d,])[01] (?!fois|dés|dans)[a-zà-ÿ]+s(?![a-zà-ÿ])/.test(x) && !/(^| )0 dessin/.test(x) && !/seulement 1 de| mais 1 de/.test(x), ou + ' : accord faux : ' + x); });
  if (d.raison && d.raison.kind === 'lire-diff') ok([d.raison.i, d.raison.j].every(function (q) { return d.aide.indexOf(F.CATS[d.scene.cats[q]].nom.replace(/^les? /, '')) >= 0; }), ou + ' : l’aide ne dit plus quoi comparer : ' + d.aide);
  if (d.raison && /^lire-/.test(d.raison.kind) && !/plus|moins/.test(d.raison.kind) && d.scene.unite === 2) ok(/vaut 2 enfants/.test(d.aide), ou + ' : l’aide oublie la légende : ' + d.aide);
  if (d.type === 'tours') d.objets.forEach(function (o, q) { var x = F.aideTours(d, q); ok(/est une /.test(x) === /pose-la /.test(x), ou + ' : pronom faux : ' + x); });
  if (d.type === 'tri') {
    ok(d.objets.length >= 5 && d.objets.length <= 9 && d.boites.length >= 2 && d.boites.length <= 3, ou + ' : tri trop petit ou trop grand');
    t = d.objets.map(function (o, q) { return F.boiteDe(d, q); });
    ok(t.every(function (b) { return b >= 0 && b < d.boites.length; }), ou + ' : un lot sans boîte');
    for (i = 0; i < d.boites.length; i++) ok(compte(t, i) >= 2, ou + ' : une boîte presque vide');
    d.objets.forEach(function (o, q) { ok(F.aideTri(d, q).length > 10, ou + ' : aide du tri'); ok((d.critere === 'taille') === (o.t !== 'moyen') || (d.critere === 'forme' && o.t !== 'moyen'), ou + ' : taille inattendue'); });
  } else if (d.type === 'peche') {
    t = F.aPecher(d);
    ok(d.canards.length >= 3 && d.canards.length <= 8 && t.length >= 1 && t.length <= 6, ou + ' : pêche hors limites');
    ok(!d.cible || (t.length < d.canards.length && d.canards.indexOf(d.cible) >= 0), ou + ' : cible de pêche'); texte(d.dit2, 'dit2', 150);
  } else if (d.type === 'tours') {
    ok(d.sortes.length === d.nb.length && d.nb.every(function (v) { return v >= 1 && v <= 5; }) && somme(d.nb) === d.objets.length && somme(d.nb) <= 12, ou + ' : tours hors limites');
    d.nb.forEach(function (v, q) { ok(compte(d.objets, q) === v, ou + ' : les lots ne font pas les tours annoncées'); });
    k = d.q === 'plus' ? Math.max.apply(null, d.nb) : Math.min.apply(null, d.nb);
    ok(compte(d.nb, k) === 1 && d.nb[d.bon] === k, ou + ' : la tour à trouver n’est pas la bonne ou pas la seule');
    ok(new Set(d.sortes.map(function (s) { return s.f; })).size === d.sortes.length, ou + ' : deux tours de la même sorte');
    texte(d.dit2, 'dit2', 150); texte(d.mot, 'mot'); texte(d.aide, 'aide');
  } else if (d.type === 'suite') {
    n = d.unite.length;
    ok(d.motif.every(function (m, q) { return m === d.unite[q % n]; }), ou + ' : le motif ne se répète pas');
    ok(d.trous.every(function (tr) { return tr >= 2 * n - 1 || tr >= n; }) && d.trous[0] >= n, ou + ' : un trou avant que le motif soit visible');
    ok(new Set(d.options).size === d.options.length && d.trous.every(function (tr) { return d.options.indexOf(d.motif[tr]) >= 0; }), ou + ' : les morceaux proposés');
    // ce qu'on voit suffit : chaque morceau du motif apparaît au moins une fois hors des trous, à sa place
    for (i = 0; i < n; i++) ok(d.motif.some(function (m, q) { return q % n === i && d.trous.indexOf(q) < 0; }), ou + ' : une place du motif n’est jamais montrée');
    ok(d.motif.length <= 9 && F.aideSuite(d).length > 20, ou + ' : guirlande trop longue');
  } else if (d.type === 'batons') {
    t = d.cats.map(function (c, q) { return compte(d.reponses, q); });
    ok(d.reponses.length <= 19 && t.every(function (v) { return v >= 1 && v <= 9; }) && new Set(d.cats).size === d.cats.length, ou + ' : sondage hors limites ' + t);
    texte(d.mot, 'mot');
  } else if (d.type === 'graphe') {
    ok(d.nb.every(function (v) { return v >= 1 && v % d.unite === 0 && v / d.unite <= d.max; }) && d.max === 6 && new Set(d.cats).size === d.cats.length && d.nb.length === d.cats.length, ou + ' : graphique à construire hors limites ' + d.nb);
    ok(d.style === 'barres' ? d.unite === 1 : d.unite === 1 || d.unite === 2, ou + ' : unité'); texte(d.mot, 'mot');
  } else if (d.type === 'qcm') {
    texte(d.mot, 'mot', 260); texte(d.aide, 'aide');
    ok(d.options.length >= 2 && d.bon >= 0 && d.bon < d.options.length, ou + ' : réponses');
    ok(new Set(d.options.map(function (o) { return String(o.v); })).size === d.options.length || d.raison.kind.indexOf('table-') === 0 && d.raison.kind !== 'table-case', ou + ' : deux réponses identiques ' + JSON.stringify(d.options.map(function (o) { return o.v; })));
    ok(new Set(d.options.map(function (o) { return o.t; })).size === d.options.length, ou + ' : deux réponses écrites pareil');
    var at = attendu(d);
    if (ok(at, ou + ' : raison inconnue ' + d.raison.kind)) {
      ok(String(d.options[d.bon].v) === String(at.v), ou + ' : la réponse marquée bonne (' + d.options[d.bon].v + ') n’est pas celle du raisonnement (' + at.v + ')');
      ok(at.unique !== false, ou + ' : plusieurs bonnes réponses possibles');
      ok(at.lie !== false, ou + ' : la scène et le raisonnement ne parlent pas de la même chose');
      ok(at.net !== false, ou + ' : cas trop serré pour être jugé à l’œil');
      if (d.raison.kind.indexOf('table-') === 0 && d.raison.kind !== 'table-case') ok(compte(d.options.map(function (o) { return o.v; }), at.v) === 1, ou + ' : deux enfants ont la bonne valeur');
    }
    if (d.scene.sorte === 'barres') ok(Math.max.apply(null, d.scene.nb) <= 9, ou + ' : barre trop haute');
    if (d.scene.sorte === 'picto') ok(d.scene.nb.every(function (v) { return v >= 1 && Math.ceil(v / d.scene.unite) <= 7; }), ou + ' : ligne de pictogramme trop longue');
    if (d.scene.sorte === 'tickets') ok(Math.max.apply(null, d.scene.tours) <= 9, ou + ' : pile trop haute');
    if (d.exp) { texte(d.invite, 'invite'); experience(d, ou); }
  } else if (d.type === 'fabrique') {
    ok(d.taille % 2 === 0 && d.taille <= 10 && d.couleurs.indexOf(d.c) >= 0 && d.couleurs.length >= 2 && (F.MOTS4[d.but] || d.k > 0 && d.k < d.taille && d.dit.indexOf('*' + 100 * d.k / d.taille + ' %*') > 0), ou + ' : sac à préparer');
  } else if (d.type === 'grille') {
    t = []; for (i = 1; i <= 6; i++) for (k = 1; k <= 6; k++) if (i + k === d.somme) t.push(i + '-' + k);
    ok(egal(t, F.casesDe(d.somme)) && t.length === SOMMES[d.somme] && t.length >= 2, ou + ' : cases de la somme ' + d.somme); texte(d.mot, 'mot');
  } else if (d.type === 'arbre') {
    ok(d.A.length >= 2 && d.B.length >= 2 && d.A.length * d.B.length <= 9 && new Set(d.A.concat(d.B)).size === d.A.length + d.B.length, ou + ' : arbre mal formé'); texte(d.mot, 'mot');
  } else if (d.type === 'repare') {
    k = compte(d.parts, d.ca); n = compte(d.parts, d.cb);
    ok(k + n === d.parts.length && d.parts.length % 2 === 0 && k !== n && d.ca !== d.cb, ou + ' : roue à réparer'); texte(d.mot, 'mot');
  } else if (d.type === 'niveler') {
    k = somme(d.tours) / d.tours.length;
    ok(k === Math.floor(k) && Math.max.apply(null, d.tours) <= 8 && Math.min.apply(null, d.tours) >= 1 && !d.tours.every(function (x) { return x === k; }) && d.enfants.length === d.tours.length, ou + ' : piles à partager ' + d.tours);
    ok(d.mot.indexOf(' ' + k + ' ') > 0 || d.mot.indexOf(' ' + k + '.') > 0, ou + ' : la moyenne annoncée'); texte(d.mot, 'mot');
  }
}

/* ───────── les expériences : un vrai hasard, et un bilan qui ne trompe pas ───────── */
var vues = {};
function chances(e) {                                         // les chances calculées de chaque clé comptée
  var p = {}, i, j;
  if (e.mode === 'des') { for (i = 2; i <= 12; i++) p[i] = SOMMES[i] / 36; return p; }
  if (e.mode === 'duel') return { A: compte(e.A, true) / e.A.length, B: compte(e.B, true) / e.B.length };
  e.cats.forEach(function (c) { p[c.cle] = compte(e.issues, c.cle) / e.issues.length; });
  for (j = 0; j < e.issues.length; j++) if (e.issues[j] !== '' && p[e.issues[j]] === undefined) p['?' + e.issues[j]] = 1;   // une issue qu'on ne compterait pas
  return p;
}
function experience(d, ou) {
  var e = d.exp, p = chances(e), cle = JSON.stringify([e, d.raison.kind]), K = d.raison.kind, N = 12000, r, C, i, k, t;
  ok(e.cats.length >= 1 && e.lots.length === 2 && e.lots[0] < e.lots[1], ou + ' : expérience mal formée');
  ok(Object.keys(p).every(function (x) { return x.charAt(0) !== '?'; }), ou + ' : une issue de l’expérience n’est comptée nulle part');
  e.cats.forEach(function (c) { ok(p[c.cle] !== undefined, ou + ' : colonne sans issue ' + c.cle); });
  // le bilan : quoi que le hasard ait donné, il reste une phrase juste
  var bon = d.options[d.bon].v;
  [{ n: 1 }, { n: 10, biais: 'pour' }, { n: 10, biais: 'contre' }, { n: 200, biais: 'pour' }, { n: 200, biais: 'contre' }].forEach(function (cas) {
    C = { n: cas.n, par: {} };
    e.cats.forEach(function (c) {
      var th = p[c.cle], v = Math.round(th * cas.n);
      if (cas.biais === 'contre' && th > 0 && th < 1) v = Math.round((1 - th) * cas.n);       // le hasard à l'envers (jamais pour l'impossible ni le certain)
      C.par[c.cle] = v;
    });
    t = F.bilan(d, C);
    ok(typeof t === 'string' && t.length > 12 && !/undefined|NaN/.test(t) && /[.!]$/.test(t), ou + ' : bilan abîmé « ' + t + ' »');
    if (cas.biais === 'contre' && cas.n >= 10 && ['roue-plus', 'roue-moins', 'duel', 'juste', 'evt4'].indexOf(K) >= 0 && bon !== 'pareil' && bon !== 'certain' && bon !== 'impossible')
      ok(!/[Cc]omme prévu/.test(t) && /surprises|Surprise|penché/.test(t), ou + ' : le bilan dit « comme prévu » alors que le hasard a fait autrement : ' + t);
    if (cas.biais === 'pour' && cas.n >= 10 && ['roue-plus', 'roue-moins', 'roue-jamais', 'duel', 'juste', 'evt3', 'evt4', 'somme-plus'].indexOf(K) >= 0 && bon !== 'pareil' && bon !== 'peutetre')
      ok(/[Cc]omme prévu/.test(t), ou + ' : le bilan devrait confirmer la prévision : ' + t);
    ok(!/faux|tort|trompé|raté/.test(t), ou + ' : un bilan ne donne jamais tort : ' + t);
  });
  if (vues[cle]) return; vues[cle] = 1;
  r = F.alea(Object.keys(vues).length * 97 + 5); C = {};
  for (i = 0; i < N; i++) { t = F.tirer(e, r); for (k = 0; k < t.cles.length; k++) C[t.cles[k]] = (C[t.cles[k]] || 0) + 1; ok(Array.isArray(t.vu) && t.vu.length >= 1, ou + ' : tirage sans rien à montrer'); if (!Array.isArray(t.vu)) return; }
  Object.keys(p).forEach(function (x) {
    var th = p[x], obs = (C[x] || 0) / N, marge = 5 * Math.sqrt(th * (1 - th) / N) + 1e-9;
    ok(Math.abs(obs - th) <= marge, ou + ' : l’expérience triche : ' + x + ' sort ' + obs.toFixed(3) + ' au lieu de ' + th.toFixed(3));
  });
  Object.keys(C).forEach(function (x) { ok(p[x] !== undefined && p[x] > 0, ou + ' : l’expérience sort une issue impossible : ' + x); });
}

/* ───────── tout passer en revue ───────── */
var nDefis = 0, variete = {};
[4, 7, 9].forEach(function (age) {
  var acts = F.ACT[age];
  // ce qui dépasse le programme est annoncé « Défi », et tous les défis sont à la fin
  ok(acts.map(function (a) { return /^Défi/.test(a.nom) ? 'd' : '.'; }).join('') === (age === 7 ? '......dddd' : '........'), age + ' ans : les défis à la fin');
  ok(acts.length >= 8 && new Set(acts.map(function (a) { return a.id; })).size === acts.length, age + ' ans : activités');
  acts.forEach(function (a) {
    ok(typeof a.nom === 'string' && a.nom.length > 4 && a.nom.length <= 28, a.id + ' : nom');
    ok(D.icone[a.id] && D.icone[a.id].length > 50, a.id + ' : pas de vignette');
    variete[age + a.id] = {};
    for (var g = 0; g < GRAINES; g++) {
      var t = F.defis(age, a.id, g);
      ok(t.length === 5, a.id + ' : cinq défis');
      if (g < 20) ok(egal(JSON.parse(JSON.stringify(t)), JSON.parse(JSON.stringify(F.defis(age, a.id, g)))), a.id + ' g' + g + ' : la même graine doit donner les mêmes défis');
      t.forEach(function (d, k) {
        var ou = age + ' ans ' + a.id + ' g' + g + ' défi ' + (k + 1) + ' (' + d.type + ')', S, r;
        nDefis++; variete[age + a.id][JSON.stringify(d)] = 1;
        forme(d, ou, age); dessinable(d, ou);
        // les bornes de l'âge : neuf lots au plus à empiler, douze enfants au plus au sondage, trois réponses à 4 ans (quatre si deux sont à placer)
        ok(d.type !== 'tours' || d.objets.length <= 9, ou + ' : trop de lots'); ok(d.type !== 'batons' || d.reponses.length <= 12, ou + ' : sondage trop long');
        ok(age !== 4 || !d.options || d.options.length <= (d.trous && d.trous.length > 1 ? 4 : 3), ou + ' : trop de réponses pour 4 ans');
        S = F.init(d); r = F.juge(d, S);
        ok(!r.ok && typeof r.aide === 'string' && r.aide.length > 8, ou + ' : au départ, le défi ne doit pas être gagné, et Pompon doit avoir une aide');
        S = F.resoudre(d); r = F.juge(d, S);
        ok(r.ok && typeof r.mot === 'string', ou + ' : la solution est refusée (' + (r.aide || '') + ')');
        var f = F.faux(d);
        ok(f.length >= 1, ou + ' : aucun état faux à essayer');
        f.forEach(function (x) { var q = F.juge(d, x); ok(!q.ok && typeof q.aide === 'string' && q.aide.length > 8 && !/undefined|NaN/.test(q.aide), ou + ' : un état faux est accepté ou sans aide : ' + JSON.stringify(x).slice(0, 160)); });
      });
    }
    ok(Object.keys(variete[age + a.id]).length >= Math.min(40, GRAINES), a.id + ' : pas assez de variété (' + Object.keys(variete[age + a.id]).length + ' défis différents)');
  });
});

// les mots : chaque forme du français dont le jeu a besoin
Object.keys(F.COUL).forEach(function (c) { ok(F.COUL[c].m && F.COUL[c].f && F.COUL[c].le && D.HEX[c], 'couleur ' + c); });
Object.keys(F.CATS).forEach(function (c) { ok(/^(le|la|les) /.test(F.CATS[c].nom) && F.CATS[c].court && D.OBJ[c], 'catégorie ' + c); });
ok(F.classe4(['a', 'a', 'b'], 'a') === 'probable' && F.classe4(['a', 'b'], 'a') === 'moitie' && F.classe4(['b'], 'a') === 'impossible' && F.classe4(['a'], 'a') === 'certain' && F.classe4(['a', 'b', 'b'], 'a') === 'peu', 'les mots du hasard');
ok(F.compare(1, 2, 2, 4) === 'pareil' && F.compare(2, 3, 4, 10) === 'A' && F.compare(1, 4, 1, 3) === 'B', 'comparer deux chances');
ok(F.facons(7) === 6 && F.facons(2) === 1 && F.facons(12) === 1 && F.facons(1) === 0 && F.facons(13) === 0, 'les façons de faire une somme');
ok(F.html('a < b ? *oui* !') === 'a &lt; b\u00a0? <b>oui</b>\u00a0!' && /^3 +moins +2 +égale +1, oui !$/.test(F.voix('3 − 2 = 1, *oui* !')), 'mise en forme des textes');

// les fichiers de la page
var ici = __dirname, page = fs.readFileSync(path.join(ici, 'index.html'), 'utf8');
['style.css', 'donnees.js', 'grands.js', 'dessins.js', 'jeu.js'].forEach(function (f) { ok(fs.existsSync(path.join(ici, f)) && page.indexOf(f) > 0, 'fichier ' + f); });
ok(page.indexOf('../cartes/paquet.js') > 0 && page.indexOf('href="../jeux/"') > 0 && page.indexOf('../cahier/cahier.css') > 0 && /<html lang="fr">/.test(page), 'la page suit les conventions du site');
['accueil', 'carte', 'jeu', 'fete', 'scene', 'bas', 'texte', 'tete', 'stands', 'age4', 'age7', 'son', 'redire', 'maison', 'pts', 'titre', 'compte'].forEach(function (id) { ok(page.indexOf('id="' + id + '"') > 0, 'élément #' + id); });
var css = fs.readFileSync(path.join(ici, 'style.css'), 'utf8'), js = fs.readFileSync(path.join(ici, 'jeu.js'), 'utf8');
ok(/prefers-reduced-motion/.test(css) && /prefers-reduced-motion/.test(js), 'respect de prefers-reduced-motion');
ok(/speechSynthesis/.test(js) && /fr-FR/.test(js) && /AudioContext/.test(js) && /localStorage/.test(js) && /Paquet\.donner/.test(js), 'voix, sons, mémoire, paquets de cartes');
ok(!/https?:\/\//.test(js + fs.readFileSync(path.join(ici, 'dessins.js'), 'utf8') + fs.readFileSync(path.join(ici, 'donnees.js'), 'utf8')), 'aucune adresse externe dans les scripts');
ok(!/[\u{1F300}-\u{1FAFF}\u{2600}-\u{26FF}]/u.test(js + page + fs.readFileSync(path.join(ici, 'donnees.js'), 'utf8') + fs.readFileSync(path.join(ici, 'dessins.js'), 'utf8')), 'aucun emoji');
var ap = path.join(ici, 'apercu.jpg');
if (ok(fs.existsSync(ap), 'apercu.jpg manque')) {
  var b = fs.readFileSync(ap), w = 0, h = 0, i = 2;
  while (i < b.length - 9) { if (b[i] !== 0xff) break; var m = b[i + 1], L = b.readUInt16BE(i + 2); if (m >= 0xc0 && m <= 0xc3) { h = b.readUInt16BE(i + 5); w = b.readUInt16BE(i + 7); break; } i += 2 + L; }
  ok(w === 640 && h === 360, 'apercu.jpg doit faire 640 sur 360 (' + w + ' sur ' + h + ')');
}

console.log(nDefis + ' défis rejoués (' + GRAINES + ' graines), ' + Object.keys(vues).length + ' expériences tirées 12 000 fois, ' + faits + ' contrôles, ' + defauts.length + ' défaut(s)');
if (defauts.length) { console.log(defauts.map(function (x) { return ' - ' + x; }).join('\n')); process.exit(1); }
