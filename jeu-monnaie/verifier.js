// node verifier.js [combien] : tire des centaines d'exercices par étape (400 par défaut, aux deux âges) et prouve pour chacun
// qu'il a une solution avec les pièces proposées, que cette solution est acceptée, qu'une mauvaise réponse est refusée
// et qu'elle reçoit une explication. La recherche des solutions est refaite ici, sans se servir de celle du jeu.
// Il contrôle aussi les prix (vraisemblables pour l'article), les pièces (seulement celles qui existent, vraies petites et
// vraies grandes au tri) et la typographie (espaces insécables avant ? ! : ; et €, apostrophes courbes).
// Sort avec le code 1 au premier exercice qui ne passe pas.
'use strict';
var M = require('./monnaie.js');
var N = +process.argv[2] || 400, soucis = 0, total = 0;

function somme(m) { var s = 0; for (var v in m) s += v * m[v]; return s; }
function nb(m) { var s = 0; for (var v in m) s += m[v]; return s; }
function cle(m) { return Object.keys(m).filter(function (v) { return m[v]; }).sort(function (a, b) { return a - b; }).map(function (v) { return v + 'x' + m[v]; }).join(' '); }
// toutes les façons de faire la cible avec la bourse (recherche complète, indépendante de monnaie.js)
function facons(cible, bourse) {
  var vs = Object.keys(bourse).map(Number), out = [];
  (function va(i, reste, m) {
    if (reste === 0) { var c = {}; for (var k in m) if (m[k]) c[k] = m[k]; out.push(c); return; }
    if (i === vs.length || reste < 0) return;
    for (var q = 0; q <= bourse[vs[i]] && q * vs[i] <= reste; q++) { m[vs[i]] = q; va(i + 1, reste - q * vs[i], m); }
    m[vs[i]] = 0;
  })(0, cible, {});
  return out;
}
function dedans(bourse, m) { for (var v in m) if (m[v] > (bourse[v] || 0)) return false; return true; }
function plus(a, b) { var r = {}, v; for (v in a) r[v] = a[v]; for (v in b) r[v] = (r[v] || 0) + b[v]; return r; }
function unSeul(l, test) { return l.filter(test).length === 1; }
// rend le passage fautif, ou '' : espace ordinaire avant ? ! ; : ou €, apostrophe droite, point décimal
function typoFausse(t) {
  t = t.replace(/<[^>]+>/g, '').replace(/&lt;/g, '<');
  var m = t.match(/.{0,10}[^\u00a0\u202f][?!;](?=\s|$)/) || t.match(/.{0,10}[^\u00a0\u202f]:(?=\s|$)/) || t.match(/.{0,8}\d ?€/) || t.match(/.{0,8}\d (centimes?|euros?|pièces?)(?![a-zà-ÿ])/) || t.match(/.{0,8}[a-zé]'[a-zéèœ].{0,6}/i) || t.match(/\d\.\d\d?\u00a0€/) || t.match(/\b[2-9]\d*\u00a0(centime|euro|pièce)(?![a-zà-ÿ])/) || t.match(/\b1\u00a0(centimes|euros|pièces)/);
  return m ? m[0] : '';
}

// rend '' si tout va bien, sinon ce qui cloche
function controle(ex, age) {
  var p = [], f, i, s = ex.solution, m;
  function il(faut, quoi) { if (!faut) p.push(quoi); }
  il(!/undefined|NaN|null/.test(ex.consigne + (ex.dit || '') + (ex.succes || '')), 'texte abîmé');
  il(!(m = typoFausse(ex.consigne + ' | ' + (ex.dit || '') + ' | ' + (ex.succes || '') + ' | ' + (ex.operation || ''))), 'typographie : « ' + m + ' »');
  // les prix : chaque article reste dans sa gamme (à 5 € près pour les gros articles)
  var etiq = [];
  if (ex.objet && ex.prix) etiq.push([ex.objet, ex.prix]);
  (ex.etals || []).forEach(function (e) { etiq.push([e.objet, e.prix]); });
  if (ex.objets) ex.objets.forEach(function (o, n) { etiq.push([o, ex.prix[n]]); });
  etiq.forEach(function (e) { var g = M.GAMME[e[0]]; il(g && e[1] >= g[0] && e[1] <= g[1] + (g[1] >= 3000 ? 500 : 0), 'prix invraisemblable : ' + e[0] + ' à ' + M.fmt(e[1])); });
  if (ex.t === 'compare' || ex.t === 'addition' || (ex.t === 'probleme' && ex.etals.length > 1)) il(new Set(etiq.map(function (e) { return e[0]; })).size === etiq.length, 'deux fois le même article');
  il(M.verifie(ex, s) === true, 'la solution donnée est refusée');
  if (ex.mode === 'bande') {
    il(Number.isInteger(s) && s >= 1 && s <= ex.bande, 'réponse hors de la bande');
    il(ex.t !== 'compte' || s === ex.n, 'compte faux');
    il(ex.t !== 'un' || (s === ex.n + ex.sens && ex.n >= 1 && ex.n <= 10), 'un de plus faux');
    for (i = 1; i <= ex.bande; i++) il(M.verifie(ex, i) === (i === s), 'bande : ' + i + ' mal jugé');
  } else if (ex.mode === 'choix') {
    var vals = ex.paniers || ex.valeurs || ex.prix;
    il(vals.length >= 3 && new Set(vals).size === vals.length, 'choix en double ou trop peu de choix');
    if (ex.t === 'touche') il(vals[s] === ex.v && unSeul(vals, function (x) { return x === ex.v; }), 'pièce à toucher absente');
    else { var but = (ex.sens === 'plus' ? Math.max : Math.min).apply(null, vals); il(vals[s] === but && unSeul(vals, function (x) { return x === but; }), 'pas un seul gagnant'); }
    for (i = 0; i < vals.length; i++) il(M.verifie(ex, i) === (i === s), 'choix ' + i + ' mal jugé');
    if (age === 4) il(Math.max.apply(null, vals) <= 10, 'plus de 10 objets à 4 ans');
  } else if (ex.mode === 'clavier') {
    il(Number.isInteger(s) && s >= 0 && s <= 999, 'réponse impossible à taper');
    var attendu = ex.t === 'total' ? ex.pieces.reduce(function (a, b) { return a + b; }, 0) / (ex.unite === 'c' ? 1 : 100)
      : ex.t === 'addition' ? ex.a + ex.b : ex.t === 'soustraction' ? ex.a - ex.b : ex.t === 'double' ? 2 * ex.n : ex.t === 'moitie' ? ex.n / 2 : null;
    if (attendu !== null) il(attendu === s, 'calcul refait : ' + attendu + ' au lieu de ' + s);
    if (ex.t === 'addition' || ex.t === 'soustraction') il(ex.a <= 100 && ex.b <= 100 && s <= 100 && s > 0, 'dépasse 100');
    if (ex.t === 'double' || ex.t === 'moitie') il(s <= 100 && ex.n <= 100, 'double ou moitié au-delà de 100');
    if (ex.t === 'probleme') {
      // le calcul écrit dans l'aide doit tomber sur la réponse
      il(ex.calcul.some(function (c) { return new RegExp('= ' + s + '$').test(c) || new RegExp('c’est ' + s + '$').test(c); }), 'le calcul montré ne donne pas la réponse');
      il(s > 0 && s <= 100, 'problème hors de 1 à 100');
      var prix = ex.etals.reduce(function (a, e) { return a + e.prix / 100 * (e.fois || 1); }, 0);
      var refait = ex.genre === 'reste' || ex.genre === 'reste3' || ex.genre === 'rendu' ? ex.porte / 100 - prix : ex.genre === 'manque' ? prix - ex.porte / 100 : ex.genre === 'plusieurs' ? prix : prix / 2;
      il(refait === s, 'problème refait : ' + refait + ' au lieu de ' + s);
    }
    il(M.verifie(ex, s + 1) === false && M.verifie(ex, s - 1) === false, 'réponse voisine acceptée');
  } else if (ex.mode === 'tri') {
    il(ex.pieces.length >= 4 && ex.pieces.length <= 9, 'nombre de pièces à trier');
    ex.boites.forEach(function (b) { il(ex.pieces.some(function (x) { return x.cat === b.cat; }), 'une tirelire reste vide'); });
    ex.pieces.forEach(function (x) { il(unSeul(ex.boites, function (b) { return b.cat === x.cat; }), 'pièce sans tirelire'); il(ex.critere !== 'couleur' || M.metal(x.v) === x.cat, 'couleur fausse');
      il(M.PIECES.indexOf(x.v) >= 0, 'pièce qui n’existe pas : ' + x.v);
      il(ex.critere !== 'taille' || (x.cat === 'petit' ? x.v <= 2 : x.v >= 50), 'taille fausse : la pièce de ' + M.fmt(x.v) + ' rangée « ' + x.cat + ' »'); });
    var faux = s.slice(); faux[0] = 1 - faux[0]; il(M.verifie(ex, faux) === false, 'tri faux accepté');
  } else if (ex.mode === 'monnaie') {
    var tas = Object.keys(ex.bourse);
    il(tas.length >= 1 && tas.length <= 6, 'trop de tas dans la bourse');
    tas.forEach(function (v) { il(ex.bourse[v] >= 1 && ex.bourse[v] <= 12, 'tas de ' + ex.bourse[v]); il(v === 'obj' || M.PIECES.concat(M.BILLETS).indexOf(+v) >= 0, 'pièce inconnue ' + v); });
    il(s.length === ex.zones && dedans(ex.bourse, s.reduce(plus, {})), 'la solution prend des pièces qui ne sont pas proposées');
    s.forEach(function (m) { il(nb(m) >= 1 && nb(m) <= 12, 'la solution ne tient pas sur un plateau'); });
    il(M.verifie(ex, s.map(function () { return {}; })) === false, 'plateau vide accepté');
    if (ex.t === 'partage') {
      il(ex.total % 2 === 0 && ex.total >= 2 && ex.total <= 10 && ex.bourse.obj === ex.total, 'partage impossible');
      for (i = 0; i <= ex.total; i++) for (var j = 0; i + j <= ex.total; j++) il(M.verifie(ex, [{ obj: i }, { obj: j }]) === (i === j && i + j === ex.total), 'partage ' + i + '/' + j + ' mal jugé');
    } else {
      f = facons(ex.cible, ex.bourse);
      il(ex.cible > 0 && f.length >= 1, 'aucune façon de faire ' + ex.cible + ' avec ' + cle(ex.bourse));
      il(f.some(function (m) { return cle(m) === cle(s[0]); }), 'solution inconnue de la recherche complète');
      if (ex.t === 'facons') {
        var paire = false;
        f.forEach(function (a, x) { f.forEach(function (b, y) { if (x < y && dedans(ex.bourse, plus(a, b)) && nb(a) <= 12 && nb(b) <= 12) paire = true; }); });
        il(paire, 'pas deux façons différentes en même temps');
        il(somme(s[0]) === ex.cible && somme(s[1]) === ex.cible && cle(s[0]) !== cle(s[1]), 'les deux façons données ne conviennent pas');
        il(M.verifie(ex, [s[0], s[0]]) === false, 'deux fois la même façon acceptée');
        il(M.verifie(ex, [s[1], s[0]]) === true, 'ordre des plateaux');
      } else {
        // toutes les façons trouvées sont acceptées, et une pièce de trop est refusée
        f.forEach(function (m) { il(M.verifie(ex, [m]) === true, 'une bonne façon est refusée : ' + cle(m)); });
        var trop = plus(s[0], {}); trop[tas[0]] = (trop[tas[0]] || 0) + 1; il(M.verifie(ex, [trop]) === false, 'une pièce de trop acceptée');
        if (ex.t === 'donne') il(ex.n >= 1 && ex.n <= 10 && ex.cible === ex.n * 100 && ex.bourse[100] > ex.n, 'donner : nombre de pièces');
        if (ex.t === 'rends') il(ex.cible === ex.paye - ex.prix && ex.prix > 0 && ex.cible > 0 && M.BILLETS.concat([100]).indexOf(ex.paye) >= 0, 'monnaie à rendre fausse');
        if (ex.t === 'paye') il(ex.cible === ex.prix, 'prix à payer');
      }
    }
  } else p.push('mode inconnu');
  // l'aide : toute mauvaise réponse reçoit une explication lisible
  var mauvaise = ex.mode === 'bande' || ex.mode === 'clavier' ? s + 1 : ex.mode === 'choix' ? (s ? 0 : 1) : ex.mode === 'tri' ? { piece: ex.pieces[0] } : ex.t === 'partage' ? [{ obj: 1 }, {}] : s.map(function () { return {}; });
  var aide = M.explique(ex, mauvaise);
  il(aide.lignes.length >= 1 && aide.lignes.every(function (l) { return l && !/undefined|NaN|null/.test(l); }), 'aide vide ou abîmée');
  il(!(m = typoFausse(aide.lignes.join(' | ') + ' | ' + aide.dit)), 'typographie de l’aide : « ' + m + ' »');
  if (age === 4) il(aide.dit && !/[<>€]/.test(aide.dit) || ex.t === 'compte', 'à 4 ans, l’aide doit pouvoir être dite');
  // la première aide montre comment chercher, sans donner la réponse
  if (ex.mode === 'monnaie' && age === 7) {
    var une = M.explique(ex, ex.t === 'facons' ? [s[0], s[0]] : mauvaise, 1), dite = une.lignes.join(' ').replace(/<[^>]+>/g, '');
    il(!(m = typoFausse(une.lignes.join(' | '))), 'typographie de la première aide : « ' + m + ' »');
    il(une.lignes.length > 1 && !/undefined|NaN|null/.test(dite) && !/Par exemple/.test(dite), 'la première aide donne une solution : ' + dite);
    if (ex.t === 'rends' && [ex.prix, ex.paye, ex.prix + 100 - ex.prix % 100].indexOf(ex.cible) < 0) il((' ' + dite).indexOf(' ' + M.fmt(ex.cible)) < 0, 'la première aide donne la monnaie à rendre : ' + dite);
  }
  il(!/1\s€ = 100\scentimes[^|]*1\s€ = 100\scentimes/.test(aide.lignes[0]), 'l’aide se répète : ' + aide.lignes[0]);
  if (ex.pieces && ex.t === 'total') ex.pieces.forEach(function (v) { il(M.PIECES.concat(M.BILLETS).indexOf(v) >= 0, 'pièce qui n’existe pas : ' + v); });
  if (ex.valeurs) ex.valeurs.forEach(function (v) { il(M.PIECES.concat(M.BILLETS).indexOf(v) >= 0, 'pièce qui n’existe pas : ' + v); });
  if (ex.t === 'facons') il(M.explique(ex, [s[0], s[0]]).lignes.length >= 1, 'aide « mêmes pièces » vide');
  return p.join(' ; ');
}

[4, 7].forEach(function (age) {
  console.log(age + ' ans');
  M.ETAPES[age].forEach(function (e, k) {
    var types = {}, pb = 0, vus = {};
    M.graine(1000 * age + k);
    for (var n = 0; n < N; n++) {
      var ex = M.tirer(age, k, n % e.nb), souci;
      try { souci = controle(ex, age); } catch (err) { souci = 'le contrôle a planté : ' + err.message; }
      total++; types[ex.t] = (types[ex.t] || 0) + 1; vus[ex.cle] = 1;
      if (souci) { pb++; soucis++; if (pb <= 3) console.log('  ECHEC étape ' + (k + 1) + ' : ' + souci + '\n        ' + ex.consigne + ' ' + JSON.stringify(ex.bourse || '') + ' → ' + JSON.stringify(ex.solution)); }
    }
    console.log((pb ? '  ECHEC ' : '  ok    ') + (k + 1) + '. ' + e.titre + ' : ' + N + ' tirages, ' + Object.keys(vus).length + ' différents (' + Object.keys(types).map(function (t) { return t + ' ' + types[t]; }).join(', ') + ')' + (pb ? ', ' + pb + ' en échec' : ''));
  });
});
// la montée : le plus grand nombre à trouver à chaque exercice de l'étape, et la virgule (CE2) seulement dans le défi de la fin
var BORNES = {
  4: [[3, 5, 5], [3, 4, 5], [7, 7, 7, 7], null, [8, 9, 10], [6, 7, 8], null, [6, 8, 11], [4, 6, 10], [10, 10, 11, 10]],
  7: [null, [20, 20, 50, 50], [9, 9, 20, 20], [95, 95, 60, 99], [6, 10, 50, 70], [100, 100, 89, 89], [19, 19, 90, 90], [50, 44, 100, 49], [17, 45, 39, 35], null]
};
[4, 7].forEach(function (age) {
  M.ETAPES[age].forEach(function (e, k) {
    M.graine(77 + k);
    for (var n = 0; n < 4000; n++) {
      var i = n % e.nb, ex = M.tirer(age, k, i), v = ex.t === 'plus' ? Math.max.apply(null, ex.paniers) : ex.total && ex.t === 'partage' ? ex.total : ex.n && age === 4 ? Math.max(ex.n, +ex.solution || 0) : ex.cible ? (ex.cible < 100 ? ex.cible : ex.cible / 100) : ex.solution, b = BORNES[age][k];
      if (b && !(v <= b[i])) { soucis++; console.log('  ECHEC ' + age + ' ans, étape ' + (k + 1) + ', exercice ' + (i + 1) + ' : ' + v + ', permis ' + b[i]); break; }
      if (/\d,\d/.test(ex.consigne) || (ex.prix instanceof Array ? ex.prix : [ex.prix || 0]).some(function (p) { return p > 100 && p % 100; })) if (!/^Défi/.test(e.titre)) { soucis++; console.log('  ECHEC ' + age + ' ans, étape ' + (k + 1) + ' : une virgule avant le défi'); break; }
    }
  });
  if (M.ETAPES[age].map(function (e, k) { return M.memo(age, k); }).sort(function (a, b) { return a - b; }).some(function (x, k) { return x !== k; })) { soucis++; console.log('  ECHEC ' + age + ' ans : deux étapes partagent la même case de la sauvegarde'); }
});
// chaque étape a un titre et une phrase à retenir, bien typographiés
[4, 7].forEach(function (age) { M.ETAPES[age].forEach(function (e, k) { var m = typoFausse(e.titre + ' | ' + (e.retiens || '')); if (!e.retiens || e.retiens.length < 15 || m) { soucis++; console.log('  ECHEC ' + age + ' ans, étape ' + (k + 1) + ' : phrase à retenir absente ou mal typographiée ' + m); } }); });
console.log(soucis ? soucis + ' exercices en échec sur ' + total : total + ' exercices tirés, tous ont une solution vérifiée.');
process.exit(soucis ? 1 : 0);
