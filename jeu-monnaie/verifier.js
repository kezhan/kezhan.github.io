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
  var m = t.match(/.{0,10}[^\u00a0\u202f][?!;](?=\s|$)/) || t.match(/.{0,10}[^\u00a0\u202f]:(?=\s|$)/) || t.match(/.{0,8}\d ?[€%]/) || t.match(/.{0,8}\d (kilos?|grammes?)/) || t.match(/.{0,8}\d (centimes?|euros?|pièces?)(?![a-zà-ÿ])/) || t.match(/.{0,8}[a-zé]'[a-zéèœ].{0,6}/i) || t.match(/\d\.\d\d?\u00a0€/) || t.match(/\b[2-9]\d*\u00a0(centime|euro|pièce)(?![a-zà-ÿ])/) || t.match(/\b1\u00a0(centimes|euros|pièces)/);
  return m ? m[0] : '';
}

// le grand marché : la réponse refaite à partir des seuls nombres de l'énoncé, sans regarder les champs de l'exercice
function refaire(genre, t) {
  var p = [], poids = { '1 kilo et demi': 1.5, '2 kilos et demi': 2.5 }, q, c;
  t = t.replace(/[\u00a0\u202f]/g, ' ');
  if (genre === 'convertir') return +/(\d+) centimes/.exec(t)[1];
  if (genre === 'ecrire') { q = /(\d+) euros? et (\d+) centimes?/.exec(t); return 100 * q[1] + +q[2]; }
  var reste = t.replace(/(\d+)(?:,(\d\d))? €|(\d+) centimes?/g, function (x, e, c, seul) { p.push(seul ? +seul : 100 * e + +(c || 0)); return ' '; });
  if (genre === 'kilo') { q = /prix de (.+?) \?/.exec(reste)[1]; return Math.round(p[0] * (poids[q] || (/gramme/.test(q) ? parseInt(q, 10) / 1000 : parseInt(q, 10)))); }
  c = (reste.match(/\d+/g) || []).map(Number);
  switch (genre) {
    case 'somme': return p.reduce(function (a, b) { return a + b; });
    case 'complement': return p[1] - p[0];
    case 'rendu': return p.pop() - p.reduce(function (a, b) { return a + b; });
    case 'plusfois': case 'parun': return p[0] / c[0] * c[1];
    case 'part': return p[0] / c[0];
    case 'reste': return p[0] - p[1];
    case 'manque': return p[1] - p[0];
    case 'fois': return c[0] * p[0];
    case 'partage': return p[0] / c[0];
    case 'ticket': return c[0] * p[0] + p[1];
    case 'courses': return p[0] - c[0] * p[1] - p[2];
    case 'combien': return Math.floor(p[0] / p[1]);
    case 'remise': return p[0] * c[0] / 100;
    case 'soldes': return p[0] - p[0] * c[0] / 100;
    case 'pourcent': return 100 * (p[0] - p[1]) / p[0];
    case 'benefice': return c[0] * (p[1] - p[0]);
    case 'cagette': return c[0] * p[1] - p[0];
    case 'caddie': return c[0] * p[0] * (100 - c[1]) / 100;
    case 'ecot': return (c[1] * p[0] + p[1]) / c[0];
  }
}
// les égalités montrées dans l'aide doivent être vraies : « 3 × 2,50 € = 7,50 € »
function egalites(l) {
  var faux = '';
  l.forEach(function (x) {
    x = x.replace(/<[^>]+>/g, '').replace(/[\u00a0\u202f]/g, ' ').replace(/(\d+),(\d\d) €|(\d+) €|(\d+) centimes?/g, function (y, e, c, n, k) { return k ? ' ' + k + 'c' : ' ' + (100 * (e || n) + +(c || 0)) + 'c'; });
    var m, re = /((?:\d+c? *[+−×÷] *)+\d+c?) *= *(\d+)(c?)/g;
    while ((m = re.exec(x))) { if (Math.abs(eval(m[1].replace(/c/g, '').replace(/−/g, '-').replace(/×/g, '*').replace(/÷/g, '/')) - m[2]) > 1e-6) faux = x; }
  });
  return faux;
}

// rend '' si tout va bien, sinon ce qui cloche ; cran : 3 pour les exercices des tout-petits
function controle(ex, age, cran) {
  var p = [], f, i, s = ex.solution, m;
  function il(faut, quoi) { if (!faut) p.push(quoi); }
  il(!/undefined|NaN|null/.test(ex.consigne + (ex.dit || '') + (ex.succes || '')), 'texte abîmé');
  il(!(m = typoFausse(ex.consigne + ' | ' + (ex.dit || '') + ' | ' + (ex.succes || '') + ' | ' + (ex.operation || ''))), 'typographie : « ' + m + ' »');
  // les prix : chaque article reste dans sa gamme (à 5 € près pour les gros articles)
  var etiq = [];
  if (ex.objet && ex.prix && ex.t !== 'lots') etiq.push([ex.objet, ex.prix]);
  (ex.etals || []).forEach(function (e) { if (e.kilo) { var k = M.KILO[e.objet]; il(k && e.prix >= k[0] && e.prix <= k[1], 'prix au kilo invraisemblable : ' + e.objet + ' à ' + M.fmt(e.prix)); } else etiq.push([e.objet, e.tout ? e.prix / e.fois : e.prix]); });
  if (ex.t === 'lots') ex.prix.forEach(function (x, n) { etiq.push([ex.objet, x / ex.tailles[n]]); });
  if (ex.objets) ex.objets.forEach(function (o, n) { etiq.push([o, ex.prix[n]]); });
  etiq.forEach(function (e) { var g = M.GAMME[e[0]]; il(g && e[1] >= g[0] && e[1] <= g[1] + (g[1] >= 3000 ? 500 : 0), 'prix invraisemblable : ' + e[0] + ' à ' + M.fmt(e[1])); });
  if (ex.t === 'compare' || ex.t === 'addition' || (ex.t === 'probleme' && ex.etals.length > 1)) il(new Set(etiq.map(function (e) { return e[0]; })).size === etiq.length, 'deux fois le même article');
  if (cran < 4) il(ex.t === 'compte' ? s <= 3 && ex.bande === 3 : ex.t === 'donne' ? ex.n <= 3 : ex.t === 'plus' ? Math.max.apply(null, ex.paniers) <= 5 : ex.pieces.length === 4, 'trop pour un tout-petit');
  il(M.verifie(ex, s) === true, 'la solution donnée est refusée');
  if (ex.mode === 'bande') {
    il(Number.isInteger(s) && s >= 1 && s <= ex.bande, 'réponse hors de la bande');
    il(ex.t !== 'compte' || s === ex.n, 'compte faux');
    il(ex.t !== 'un' || (s === ex.n + ex.sens && ex.n >= 1 && ex.n <= 10), 'un de plus faux');
    for (i = 1; i <= ex.bande; i++) il(M.verifie(ex, i) === (i === s), 'bande : ' + i + ' mal jugé');
  } else if (ex.mode === 'choix') {
    var vals = ex.t === 'lots' ? ex.prix.map(function (x, n) { return x / ex.tailles[n]; }) : ex.paniers || ex.valeurs || ex.prix;
    if (ex.t === 'lots') il(vals.every(function (x) { return Number.isInteger(x); }) && ex.prix.indexOf(Math.min.apply(null, ex.prix)) !== s, 'lots : prix cassé, ou le lot le moins cher gagne');
    il(ex.t === 'bourses' ? vals.length === 2 || vals.length === 3 : vals.length === (cran < 4 ? 2 : ex.t === 'apeupres' || ex.t === 'lots' || ex.t === 'plus' || ex.t === 'compare' ? 3 : 4) && new Set(vals).size === vals.length, 'choix en double ou trop peu de choix');
    if (ex.t === 'touche') il(vals[s] === ex.v && unSeul(vals, function (x) { return x === ex.v; }), 'pièce à toucher absente');
    else if (ex.t === 'apeupres') {      // le total le plus proche du vrai, de loin ; et le vrai total n'est pas proposé
      var vrai = ex.etals.reduce(function (a, e) { return a + e.prix; }, 0), loin = vals.map(function (x) { return Math.abs(x - vrai); });
      il(loin[s] <= 30 && loin[s] > 0 && loin.every(function (x, n) { return n === s || x >= 150; }), 'à peu près : ' + vals + ' pour ' + vrai); il(!(m = egalites(M.explique(ex, 1).lignes)), 'égalité fausse dans l’aide : ' + m);
    }
    else { if (ex.t === 'bourses') { il(ex.bourses.every(function (t, n) { return t.every(function (v) { return [100, 200, 500, 1000].indexOf(v) >= 0; }) && t.reduce(function (a, b) { return a + b; }, 0) === vals[n] && t.length <= 5; }) && Math.max.apply(null, vals) <= 2000, 'bourse mal comptée'); }
      var but = (ex.sens === 'plus' ? Math.max : Math.min).apply(null, vals); il(vals[s] === but && unSeul(vals, function (x) { return x === but; }), 'pas un seul gagnant'); }
    for (i = 0; i < vals.length; i++) il(M.verifie(ex, i) === (i === s), 'choix ' + i + ' mal jugé');
    if (age === 4) il(Math.max.apply(null, vals) <= 10, 'plus de 10 objets à 4 ans');
  } else if (ex.mode === 'clavier') {
    il(Number.isInteger(s) && s >= 0 && s <= (ex.unite === 'v' ? 99999 : 999), 'réponse impossible à taper');
    var attendu = ex.t === 'total' ? ex.pieces.reduce(function (a, b) { return a + b; }, 0) / (ex.unite === '€' ? 100 : 1)
      : ex.t === 'addition' ? ex.a + ex.b : ex.t === 'soustraction' ? ex.a - ex.b : ex.t === 'double' ? 2 * ex.n : ex.t === 'moitie' ? ex.n / 2 : null;
    if (attendu !== null) il(attendu === s, 'calcul refait : ' + attendu + ' au lieu de ' + s);
    if (ex.t === 'addition' || ex.t === 'soustraction') il(ex.a <= 100 && ex.b <= 100 && s <= 100 && s > 0, 'dépasse 100');
    if (ex.t === 'double' || ex.t === 'moitie') il(s <= 100 && ex.n <= 100, 'double ou moitié au-delà de 100');
    if (ex.t === 'prix') {
      var ref = refaire(ex.genre, ex.consigne); il(Math.abs(ref - s) < 1e-6 && s > 0, 'prix refait : ' + ref + ' au lieu de ' + s);
      il(!(m = egalites(ex.calcul.concat(ex.succes))), 'égalité fausse dans l’aide : ' + m);
      ex.etals.forEach(function (e) { il((' ' + ex.consigne).indexOf(' ' + M.fmt(e.prix)) > 0, 'un prix montré n’est pas dans l’énoncé : ' + M.fmt(e.prix)); });
    }
    if (ex.unite === 'v' && ex.t === 'total') il(!(m = egalites(M.explique(ex, 1).lignes)), 'égalité fausse dans l’aide : ' + m);
    if (ex.t === 'probleme') {
      // le calcul écrit dans l'aide doit tomber sur la réponse
      il(ex.calcul.some(function (c) { return new RegExp('= ' + s + '$').test(c) || new RegExp('c’est ' + s + '$').test(c); }), 'le calcul montré ne donne pas la réponse');
      il(s > 0 && s <= 100, 'problème hors de 1 à 100');
      var prix = ex.etals.reduce(function (a, e) { return a + e.prix / 100 * (e.fois || 1); }, 0);
      var refait = ex.genre === 'reste' || ex.genre === 'reste3' || ex.genre === 'rendu' || ex.genre === 'reste1' || ex.genre === 'foisreste' ? ex.porte / 100 - prix : ex.genre === 'manque' ? prix - ex.porte / 100 : ex.genre === 'parts' ? prix / ex.etals[0].fois / ex.etals[0].fois : ex.genre === 'moitie' ? prix / 2 : prix;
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

// les deux âges d'aujourd'hui, puis les étapes 11 à 20 (le grand marché) et les quatre premières étapes comme on les joue à trois ans
[{ nom: '4 ans', age: 4, de: 0, a: 10 }, { nom: '7 ans', age: 7, de: 0, a: 10 }, { nom: 'grand marché et missions des six marches', age: 7, de: 10, a: 32, cran: 11 }, { nom: 'tout-petits', age: 4, de: 0, a: 4, cran: 3 }].forEach(function (g) {
  var age = g.age;
  console.log(g.nom);
  Array.from({ length: g.a - g.de }, function (_, j) { return g.de + j; }).forEach(function (k) {
    var e = M.etape(age, k), nb = M.nombre(age, k, g.cran || 0); if (g.cran === 3) { if (nb !== 3) { soucis++; console.log('  ECHEC tout-petits : ' + nb + ' exercices'); } }
    var types = {}, pb = 0, vus = {};
    M.graine(1000 * age + k);
    for (var n = 0; n < N; n++) {
      var ex = M.tirer(age, k, n % nb, '', g.cran || 0), souci;
      try { souci = controle(ex, age, g.cran || 9); } catch (err) { souci = 'le contrôle a planté : ' + err.message; }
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
// les étapes du grand marché ont leur propre case dans la sauvegarde, et l'âge habituel des étapes monte
[4].forEach(function (a) { if (M.DES[a].length !== 10 || M.DES[a].some(function (x, i) { return i && x <= M.DES[a][i - 1]; })) { soucis++; console.log('  ECHEC ' + a + ' ans : âges habituels des étapes'); } });
for (var kk = 10; kk < 32; kk++) if (M.memo(7, kk) !== kk) { soucis++; console.log('  ECHEC grand marché : case de la sauvegarde'); }
// les six marches : chaque mission des 7 ans et du grand marché y est une fois et une seule
var toutes = [].concat.apply([], M.MARCHES.slice(1)).sort(function (a, b) { return a - b; });
if (M.MARCHES.length !== 6 || M.MARCHES[0].join() !== '0,1,2,3,4,5,6,7,8,9' || toutes.length !== 10 + M.GRANDS.length || toutes.some(function (x, i) { return x !== i; })) { soucis++; console.log('  ECHEC : une mission manque dans les six marches, ou y est deux fois'); }
// les plus grands nombres de la première marche : vingt euros, et pas de centimes
M.MARCHES[1].forEach(function (k) { M.graine(5 + k); for (var n = 0; n < 2000; n++) { var ex = M.tirer(7, k, n % 4), v = ex.t === 'total' ? ex.solution : ex.cible ? ex.cible / 100 : ex.solution; if (v > (k === 1 ? 50 : 20) || /centime/.test(ex.consigne)) { soucis++; console.log('  ECHEC marche 1, mission ' + k + ' : ' + ex.consigne + ' → ' + v); break; } } });
[[4, 0, 0], [7, 0, 1], [4, 3.5, 0], [4, 5.5, 0], [4, 6.2, 1], [7, 6, 1], [7, 7, 2], [7, 8, 3], [7, 9, 4], [7, 12, 5]].forEach(function (t) { var m = M.marche0(t[0], t[1], function () { return false; }); if (m !== t[2]) { soucis++; console.log('  ECHEC première marche : ' + t + ' → ' + m); } });
if (M.marche0(7, 8, function (m) { return m < 5; }) !== 5 || M.marche0(4, 5.5, function (m) { return !m; }) !== 1) { soucis++; console.log('  ECHEC : la marche suivante n’est pas proposée'); }
// chaque étape a un titre et une phrase à retenir, bien typographiés
[4, 7].forEach(function (age) { M.ETAPES[age].concat(age === 7 ? M.GRANDS : []).forEach(function (e, k) { var m = typoFausse(e.titre + ' | ' + (e.retiens || '')); if (!e.retiens || e.retiens.length < 15 || m) { soucis++; console.log('  ECHEC ' + age + ' ans, étape ' + (k + 1) + ' : phrase à retenir absente ou mal typographiée ' + m); } }); });
require('./verifier-boutique.js'); require('./verifier-marche.js'); if (process.exitCode) soucis++;      // la petite boutique : ses comptes, refaits à part
console.log(soucis ? soucis + ' exercices en échec sur ' + total : total + ' exercices tirés, tous ont une solution vérifiée.');
process.exit(soucis ? 1 : 0);
