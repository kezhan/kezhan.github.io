// La tirelire et la petite épicerie : les règles, sans écran. Tous les montants sont en centimes.
// Chaque exercice tiré porte sa solution ; verifier.js en tire des centaines et les contrôle (node verifier.js).
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(); else racine.Monnaie = fabrique();
})(this, function () {
  'use strict';

  /* ───────────── hasard (remplaçable par une graine pour les vérifications) ───────────── */
  var alea = Math.random;
  function graine(s) {
    var a = s >>> 0;
    alea = function () { a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
  }
  function ent(a, b) { return a + Math.floor(alea() * (b - a + 1)); }
  function choisir(l) { return l[Math.floor(alea() * l.length)]; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }

  /* ───────────── pièces, billets, mots ───────────── */
  var PIECES = [1, 2, 5, 10, 20, 50, 100, 200], BILLETS = [500, 1000, 2000, 5000];
  function metal(v) { return v <= 5 ? 'cuivre' : v <= 50 ? 'or' : v <= 200 ? 'bicolore' : 'billet'; }
  // typographie française : une espace insécable avant ? ! ; : » et après «, entre un nombre et son unité
  var NB = '\u00a0', FINE = '\u202f';
  function typo(s) {
    return String(s).replace(/ ([?!;:»])/g, NB + '$1').replace(/« /g, '«' + NB).replace(/(\d) (€|%|centimes?|euros?|pièces?|grammes?|kilos?)(?![a-zà-ÿ])/g, '$1' + NB + '$2');
  }
  function mille(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, FINE); }   // 5 000
  // partout : 85 centimes, 3 €, 3,40 €
  function fmt(c) { if (c < 100) return c + NB + (c > 1 ? 'centimes' : 'centime'); var e = Math.floor(c / 100), r = c % 100; return r ? e + ',' + (r < 10 ? '0' : '') + r + NB + '€' : e + NB + '€'; }
  // dans une phrase : 85 centimes, 3 €, 3,40 €
  function ecrit(c) { return fmt(c); }
  // à voix haute : 3 euros 40
  function parle(c) { if (c < 100) return c + (c > 1 ? ' centimes' : ' centime'); var e = Math.floor(c / 100), r = c % 100; return e + (e > 1 ? ' euros' : ' euro') + (r ? ' ' + r : ''); }
  function nomDe(v) { return (v >= 500 ? 'billet de ' : 'pièce de ') + parle(v); }
  function nomLe(v) { return (v >= 500 ? 'le ' : 'la ') + nomDe(v); }
  function cap(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function de(mot) { return (/^[aeiouyhœéèê]/i.test(mot) ? 'd’' : 'de ') + mot; }
  function pl(n, mot) { return n + ' ' + mot + (n > 1 ? 's' : ''); }

  var OBJETS = {
    pomme: { un: 'une pomme', le: 'la pomme', des: 'pommes' }, poire: { un: 'une poire', le: 'la poire', des: 'poires' },
    citron: { un: 'un citron', le: 'le citron', des: 'citrons' }, tomate: { un: 'une tomate', le: 'la tomate', des: 'tomates' },
    carotte: { un: 'une carotte', le: 'la carotte', des: 'carottes' }, oeuf: { un: 'un œuf', le: 'l’œuf', des: 'œufs' },
    cerise: { un: 'une cerise', le: 'la cerise', des: 'cerises' }, fraise: { un: 'une fraise', le: 'la fraise', des: 'fraises' },
    biscuit: { un: 'un biscuit', le: 'le biscuit', des: 'biscuits' }, pain: { un: 'un pain', le: 'le pain', des: 'pains' },
    lait: { un: 'une bouteille de lait', le: 'le lait', des: 'bouteilles de lait' }, confiture: { un: 'un pot de confiture', le: 'la confiture', des: 'pots de confiture' },
    miel: { un: 'un pot de miel', le: 'le miel', des: 'pots de miel' }, fromage: { un: 'un fromage', le: 'le fromage', des: 'fromages' },
    jus: { un: 'un jus de fruits', le: 'le jus de fruits', des: 'jus de fruits' },
    panier: { un: 'un panier garni', le: 'le panier garni', des: 'paniers garnis' }, gateau: { un: 'un gros gâteau', le: 'le gros gâteau', des: 'gros gâteaux' },
    cagette: { un: 'une cagette de fruits', le: 'la cagette de fruits', des: 'cagettes de fruits' }
  };
  var PETITS = ['pomme', 'poire', 'citron', 'tomate', 'carotte', 'oeuf', 'cerise', 'fraise', 'biscuit'];
  // ce que chaque article peut coûter chez un épicier, en centimes : on ne vend pas une cerise 9 € ni du lait 17 €
  var GAMME = { cerise: [5, 50], fraise: [5, 50], biscuit: [10, 60], oeuf: [20, 60], pomme: [20, 100], poire: [20, 100], citron: [20, 100], tomate: [20, 100], carotte: [10, 100],
    pain: [80, 250], lait: [80, 250], jus: [100, 400], confiture: [200, 600], fromage: [200, 900], miel: [400, 1500], panier: [1000, 10000], gateau: [600, 4500], cagette: [600, 3000] };
  function ecart(id, prix) { var g = GAMME[id]; return prix < g[0] ? g[0] - prix : prix > g[1] ? prix - g[1] : 0; }
  // un article qui peut coûter ce prix (le plus proche sinon), en évitant ceux déjà pris
  function article(prix, sauf) {
    var ids = Object.keys(GAMME).filter(function (id) { return !sauf || sauf.indexOf(id) < 0; }), mieux = Infinity;
    ids.forEach(function (id) { mieux = Math.min(mieux, ecart(id, prix)); });
    return choisir(ids.filter(function (id) { return ecart(id, prix) === mieux; }));
  }

  /* ───────────── porte-monnaie : des tas { valeur: combien } ───────────── */
  function somme(m) { var s = 0; for (var v in m) s += v * m[v]; return s; }
  function combien(m) { var s = 0; for (var v in m) s += m[v]; return s; }
  function copie(m) { var r = {}; for (var v in m) if (m[v] > 0) r[v] = m[v]; return r; }
  function pareil(a, b) { a = copie(a); b = copie(b); var ka = Object.keys(a); return ka.length === Object.keys(b).length && ka.every(function (v) { return a[v] === b[v]; }); }
  function ajoute(a, b) { var r = copie(a); for (var v in b) r[v] = (r[v] || 0) + b[v]; return r; }
  function contient(bourse, m) { for (var v in m) if (m[v] > (bourse[v] || 0)) return false; return true; }
  function liste(m) { var out = []; Object.keys(m).map(Number).sort(function (a, b) { return b - a; }).forEach(function (v) { for (var i = 0; i < m[v]; i++) out.push(v); }); return out; }
  // toutes les façons de faire exactement cible avec ce que contient la bourse
  function toutes(cible, bourse, max) {
    var vs = Object.keys(bourse).map(Number).filter(function (v) { return bourse[v] > 0; }).sort(function (a, b) { return b - a; });
    var reste = [], out = [], i;
    for (i = vs.length; i >= 0; i--) reste[i] = i === vs.length ? 0 : reste[i + 1] + vs[i] * bourse[vs[i]];
    max = max || 400;
    (function va(k, r, m) {
      if (out.length >= max) return;
      if (r === 0) { out.push(copie(m)); return; }
      if (k >= vs.length || reste[k] < r) return;
      var v = vs[k];
      for (var q = Math.min(bourse[v], Math.floor(r / v)); q >= 0; q--) { m[v] = q; va(k + 1, r - q * v, m); }
      delete m[v];
    })(0, cible, {});
    return out;
  }
  // la façon qui demande le moins de pièces, ou null
  function faire(cible, bourse) {
    var t = toutes(cible, bourse), best = null;
    t.forEach(function (m) { if (!best || combien(m) < combien(best)) best = m; });
    return best;
  }
  function glouton(cible, valeurs) {
    var m = {}, r = cible;
    valeurs.slice().sort(function (a, b) { return b - a; }).forEach(function (v) { var q = Math.floor(r / v); if (q) { m[v] = q; r -= q * v; } });
    return r ? null : m;
  }
  // une bourse tirée au sort, complétée si besoin pour que la cible soit faisable
  function bourseAvec(cible, valeurs, maxTas) {
    var b = {};
    valeurs.forEach(function (v) { b[v] = ent(1, maxTas); });
    if (!faire(cible, b)) { var g = glouton(cible, valeurs); for (var v in g) b[v] = Math.max(b[v] || 0, g[v]); }
    return b;
  }

  /* ───────────── les exercices des 4 ans ───────────── */
  function exCompte(min, max, bande) {
    var n = ent(min, max), id = choisir(PETITS), o = OBJETS[id];
    return { t: 'compte', mode: 'bande', n: n, objet: id, bande: bande, solution: n, cle: 'compte' + n,
      succes: n + ' ' + (n > 1 ? o.des : o.des.replace(/s\b/g, '')) + '.',
      consigne: 'Combien ' + de(o.des) + ' ?', dit: 'Combien y a-t-il ' + de(o.des) + ' ? Compte, puis touche le nombre.' };
  }
  function exDonne(min, max) {
    var n = ent(min, max), id = article(n * 100), o = OBJETS[id];
    return { t: 'donne', mode: 'monnaie', n: n, objet: id, prix: n * 100, cible: n * 100, bourse: { 100: Math.min(n + ent(2, 3), 12) }, zones: 1, etale: true,
      solution: [{ 100: n }], cle: 'donne' + n,
      consigne: cap(o.le) + ' coûte ' + n + ' €. Donne ' + pl(n, 'pièce') + '.', succes: n + ' €, c’est ' + pl(n, 'pièce') + ' de 1 €.',
      dit: cap(o.le) + ' coûte ' + pl(n, 'euro') + '. Donne ' + pl(n, 'pièce') + ' au marchand. Quand c’est fait, touche la coche.' };
  }
  function exPlus(min, max, ecart, nb, sens) {
    var q, ok, garde = 0;
    do {
      q = []; for (var i = 0; i < nb; i++) q.push(ent(min, max));
      ok = q.every(function (a, i) { return q.every(function (b, j) { return i === j || Math.abs(a - b) >= ecart; }); });
    } while (!ok && ++garde < 500);
    if (!ok) { q = []; for (var k = 0; k < nb; k++) q.push(min + k * ecart); q = melange(q); }
    sens = sens || choisir(['plus', 'moins']);
    var id = choisir(PETITS), o = OBJETS[id], but = sens === 'plus' ? Math.max.apply(null, q) : Math.min.apply(null, q);
    return { t: 'plus', mode: 'choix', objet: id, paniers: q, sens: sens, solution: q.indexOf(but), cle: 'plus' + q.join('-') + sens,
      succes: but + ', c’est le ' + sens + '.',
      consigne: 'Où y a-t-il le ' + sens + ' ' + de(o.des) + ' ?', dit: 'Touche le panier où il y a le ' + sens + ' ' + de(o.des) + '.' };
  }
  var BOITES = {
    couleur: [{ cat: 'cuivre', mot: 'rouge' }, { cat: 'or', mot: 'jaune' }],
    taille: [{ cat: 'petit', mot: 'petite' }, { cat: 'grand', mot: 'grande' }]
  };
  function pieceDeTri(critere, cat) {
    if (critere === 'couleur') return { v: choisir(cat === 'cuivre' ? [1, 2, 5] : [10, 20, 50]), g: 'grand', cat: cat };
    return { v: choisir(cat === 'petit' ? [1, 2] : [50, 100, 200]), g: cat, cat: cat };   // 1 et 2 centimes sont les plus petites ; 50 centimes, 1 € et 2 € les plus grandes
  }
  function exTri(critere, nb) {
    var b = BOITES[critere], p = [pieceDeTri(critere, b[0].cat), pieceDeTri(critere, b[0].cat), pieceDeTri(critere, b[1].cat), pieceDeTri(critere, b[1].cat)];
    while (p.length < nb) p.push(pieceDeTri(critere, choisir(b).cat));
    p = melange(p);
    return { t: 'tri', mode: 'tri', critere: critere, boites: b, pieces: p, cle: 'tri' + critere + p.map(function (x) { return x.v + x.g; }).join(''),
      solution: p.map(function (x) { return x.cat === b[0].cat ? 0 : 1; }),
      consigne: critere === 'couleur' ? 'Range les pièces par couleur.' : 'Range les petites et les grandes.',
      succes: critere === 'couleur' ? 'Les rouges d’un côté, les jaunes de l’autre.' : 'Les petites d’un côté, les grandes de l’autre.',
      dit: critere === 'couleur' ? 'Regarde la pièce entourée, et touche la tirelire de la même couleur.' : 'Regarde la pièce entourée. Si elle est petite, touche la petite tirelire. Si elle est grande, touche la grande tirelire.' };
  }
  function exUn(sens, min, max) {
    var n = ent(Math.max(min, sens < 0 ? 2 : 1), Math.min(max, sens > 0 ? 9 : 10));
    return { t: 'un', mode: 'bande', n: n, sens: sens, bande: 10, solution: n + sens, cle: 'un' + n + sens,
      succes: sens > 0 ? n + ' et encore 1, ça fait ' + (n + 1) + '.' : n + ', on enlève 1, il reste ' + (n - 1) + '.',
      consigne: sens > 0 ? pl(n, 'pièce') + ', et encore une. Combien ?' : pl(n, 'pièce') + ', on en enlève une. Combien ?',
      dit: 'Il y a ' + pl(n, 'pièce') + ' dans la tirelire. ' + (sens > 0 ? 'On ajoute une pièce.' : 'On enlève une pièce.') + ' Combien y en a-t-il maintenant ? Touche le nombre.' };
  }
  function exPartage(min, max) {
    var total = 2 * ent(Math.ceil(min / 2), Math.floor(max / 2)), id = choisir(['cerise', 'fraise', 'biscuit', 'pomme']), o = OBJETS[id];
    return { t: 'partage', mode: 'monnaie', objet: id, total: total, bourse: { obj: total }, zones: 2, tirer: true,
      solution: [{ obj: total / 2 }, { obj: total / 2 }], cle: 'partage' + total,
      succes: total / 2 + ' et ' + total / 2 + ' : c’est pareil.',
      consigne: 'Partage les ' + o.des + ' : pareil pour chacun.', dit: 'Partage les ' + o.des + ' entre les deux amis. Chacun doit en avoir autant. Touche un ami pour lui en donner. Quand tout est donné, touche la coche.' };
  }

  /* ───────────── les exercices des 7 ans ───────────── */
  var TOUT = PIECES.concat(BILLETS);
  function jumeau(v) { return v < 100 ? (TOUT.indexOf(v * 100) >= 0 ? v * 100 : 0) : (TOUT.indexOf(v / 100) >= 0 ? v / 100 : 0); }
  var EUROS = [100, 200, 500, 1000, 2000];
  function exTouche(parmi) {      // parmi : seulement celles-là (les euros entiers, à l'étape 1)
    var v = choisir(parmi || TOUT), ch = [v], j = parmi ? 0 : jumeau(v);
    if (j) ch.push(j);
    melange(parmi || TOUT).forEach(function (x) { if (ch.length < 4 && ch.indexOf(x) < 0) ch.push(x); });
    ch = melange(ch);
    return { t: 'touche', mode: 'choix', valeurs: ch, v: v, solution: ch.indexOf(v), cle: 'touche' + v,
      consigne: 'Touche ' + nomLe(v) + '.', succes: 'Oui, c’est ' + nomLe(v) + '.' };
  }
  function exVaut(sens, parmi) {
    var ch, garde = 0;
    do { ch = melange(parmi || TOUT).slice(0, 4); } while (!parmi && ++garde < 200 && !(ch.some(function (x) { return x < 100; }) && ch.some(function (x) { return x >= 100; }) && ch.some(function (x) { return jumeau(x) && ch.indexOf(jumeau(x)) >= 0; })));
    sens = sens || choisir(['plus', 'moins']);
    var but = sens === 'plus' ? Math.max.apply(null, ch) : Math.min.apply(null, ch);
    return { t: 'vaut', mode: 'choix', valeurs: ch, sens: sens, solution: ch.indexOf(but), cle: 'vaut' + ch.join('-') + sens,
      consigne: 'Touche ce qui vaut le ' + sens + '.', succes: cap(nomLe(but)) + ' vaut le ' + sens + '.' };
  }
  function exTotal(valeurs, nbMin, nbMax, max, unite) {
    var p, s, garde = 0;
    do { p = []; var n = ent(nbMin, nbMax); for (var i = 0; i < n; i++) p.push(choisir(valeurs)); s = p.reduce(function (a, b) { return a + b; }, 0); }
    while (++garde < 500 && (s > max || p.every(function (x) { return x === p[0]; })));
    if (s > max || p.every(function (x) { return x === p[0]; })) { p = valeurs.slice(0, 2).concat(valeurs[0]); s = p[0] + p[1] + p[2]; }
    return { t: 'total', mode: 'clavier', pieces: melange(p), unite: unite, total: s, solution: unite === 'c' ? s : s / 100, cle: 'total' + p.slice().sort().join('-'),
      consigne: unite === 'c' ? 'Combien de centimes en tout ?' : 'Combien d’euros en tout ?', succes: 'En tout : ' + fmt(s) + '.' };
  }
  function exPaye(valeurs, min, max, pas, maxTas) {
    var cible = pas * ent(Math.ceil(min / pas), Math.floor(max / pas)), id = article(cible), o = OBJETS[id];
    var b = bourseAvec(cible, valeurs, maxTas || 3);
    return { t: 'paye', mode: 'monnaie', objet: id, prix: cible, cible: cible, bourse: b, zones: 1, compteur: true, solution: [faire(cible, b)], cle: 'paye' + cible,
      consigne: cap(o.le) + ' coûte ' + ecrit(cible) + '. Paie le compte juste.', succes: 'Le compte est bon : ' + ecrit(cible) + '.' };
  }
  function deuxFacons(cible, b) {
    var t = toutes(cible, b, 60);
    for (var i = 0; i < t.length; i++) for (var j = i + 1; j < t.length; j++) if (contient(b, ajoute(t[i], t[j]))) return [t[i], t[j]];
    return null;
  }
  function exFacons(cible) {
    var valeurs = TOUT.filter(function (v) { return v < cible && v * 10 >= cible; }), b, sol, garde = 0;
    do { b = {}; valeurs.forEach(function (v) { if (v < cible || (v === cible && alea() < 0.5)) b[v] = ent(2, 5); }); sol = deuxFacons(cible, b); } while (!sol && ++garde < 200);
    if (!sol) { b = {}; valeurs.forEach(function (v) { if (v <= cible) b[v] = Math.min(9, 2 * Math.floor(cible / v)); }); sol = deuxFacons(cible, b); }
    return { t: 'facons', mode: 'monnaie', cible: cible, bourse: b, zones: 2, compteur: true, solution: sol, cle: 'facons' + cible,
      consigne: 'Fais ' + ecrit(cible) + ' de deux façons différentes : une sur chaque plateau.', succes: 'Deux façons de faire ' + ecrit(cible) + ' !' };
  }
  function exCompare(serre) {
    var p, garde = 0, pas = serre ? 5 : 10;
    do {
      var base = pas * ent(80 / pas, 180 / pas);
      p = [base, base + pas * ent(1, serre ? 4 : 8), base - pas * ent(1, serre ? 4 : 8)];
      if (alea() < 0.5) p[1] = base + pas * ent(5, 14);
    } while (++garde < 300 && !(p.some(function (x) { return x < 100; }) && p.some(function (x) { return x > 100; }) && p[0] !== p[1] && p[1] !== p[2] && p[0] !== p[2] && p[2] >= 30));
    if (garde >= 300) p = [105, 95, 120];
    p = melange(p);
    var sens = choisir(['moins', 'plus']), but = sens === 'plus' ? Math.max.apply(null, p) : Math.min.apply(null, p), objs = [];
    p.forEach(function (x) { objs.push(article(x, objs)); });
    return { t: 'compare', mode: 'choix', prix: p, objets: objs, sens: sens, solution: p.indexOf(but), cle: 'compare' + p.join('-') + sens,
      consigne: 'Touche l’article le ' + sens + ' cher.', succes: cap(OBJETS[objs[p.indexOf(but)]].le) + ' est le ' + sens + ' cher : ' + fmt(but) + '.' };
  }
  function exAddition(retenue) {
    var a, b, garde = 0;
    do { a = ent(11, 79); b = ent(11, 79); } while (++garde < 2000 && (a + b > 100 || a % 10 === 0 || b % 10 === 0 || ((a % 10) + (b % 10) >= 10) !== retenue));
    if (garde >= 2000) { a = retenue ? 38 : 32; b = 47; }
    var cher = article(Math.max(a, b) * 100), autre = article(Math.min(a, b) * 100, [cher]), o = a >= b ? [cher, autre] : [autre, cher];
    return { t: 'addition', mode: 'clavier', a: a, b: b, unite: '€', solution: a + b, cle: 'add' + a + '-' + b, operation: a + ' + ' + b,
      etals: [{ objet: o[0], prix: a * 100 }, { objet: o[1], prix: b * 100 }],
      consigne: cap(OBJETS[o[0]].le) + ' coûte ' + a + ' € et ' + OBJETS[o[1]].le + ' ' + b + ' €. Combien pour les deux ?', succes: a + ' + ' + b + ' = ' + (a + b) };
  }
  function exSoustraction(retenue) {
    var a, b, garde = 0;
    do { a = ent(30, 100); b = ent(11, a - 5); } while (++garde < 2000 && (b % 10 === 0 || ((a % 10) < (b % 10)) !== retenue));
    if (garde >= 2000) { a = retenue ? 75 : 78; b = 38; }
    var id = article(b * 100);
    return { t: 'soustraction', mode: 'clavier', a: a, b: b, unite: '€', solution: a - b, cle: 'sous' + a + '-' + b, operation: a + ' − ' + b,
      porte: a * 100, etals: [{ objet: id, prix: b * 100 }],
      consigne: 'Tu as ' + a + ' €. Tu achètes ' + OBJETS[id].le + ' à ' + b + ' €. Combien te reste-t-il ?', succes: a + ' − ' + b + ' = ' + (a - b) };
  }
  function exRends(niveau) {
    var paye, prix;
    if (niveau === 0) { paye = choisir([500, 1000, 1000, 2000]); prix = 100 * ent(1, paye / 100 - 1); }
    else { paye = 100; prix = 5 * ent(2, 18); }   // sur 1 euro, en centimes : l'écriture à virgule (3,40 €) attend le CE2
    var rendu = paye - prix, b = niveau === 0 ? { 100: 3, 200: 3, 500: 2, 1000: 1 } : { 5: 2, 10: 3, 20: 3, 50: 2 };
    var id = article(prix), o = OBJETS[id];
    return { t: 'rends', mode: 'monnaie', objet: id, prix: prix, paye: paye, cible: rendu, bourse: b, zones: 1, compteur: true, solution: [faire(rendu, b)], cle: 'rends' + prix + '-' + paye,
      consigne: cap(o.le) + ' coûte ' + ecrit(prix) + '. Le client donne ' + ecrit(paye) + '. Rends la monnaie.', succes: ecrit(paye) + ' − ' + ecrit(prix) + ' = ' + ecrit(rendu) };
  }
  function exDouble(min, max) {
    var n = ent(min, max), id = article(n * 100), o = OBJETS[id];
    return { t: 'double', mode: 'clavier', n: n, unite: '€', solution: 2 * n, cle: 'double' + n, operation: n + ' + ' + n, etals: [{ objet: id, prix: n * 100 }, { objet: id, prix: n * 100 }],
      consigne: 'Tu achètes deux ' + o.des + ' à ' + n + ' € l’un' + (/^une/.test(o.un) ? 'e' : '') + '. Combien paies-tu ?', succes: 'Le double de ' + n + ', c’est ' + 2 * n + '.' };
  }
  function exMoitie(min, max, simple) {
    var n, garde = 0;
    do { n = 2 * ent(Math.ceil(min / 2), Math.floor(max / 2)); } while (++garde < 500 && simple !== (Math.floor(n / 10) % 2 === 0));
    var id = article(n * 100), o = OBJETS[id];
    return { t: 'moitie', mode: 'clavier', n: n, unite: '€', solution: n / 2, cle: 'moitie' + n, operation: 'la moitié de ' + n, etals: [{ objet: id, prix: n * 100, promo: true }],
      consigne: cap(o.le) + ' coûte ' + n + ' €. Aujourd’hui, c’est moitié prix ! Combien coûte-t-' + (/^une/.test(o.un) ? 'elle' : 'il') + ' ?', succes: 'La moitié de ' + n + ', c’est ' + n / 2 + '.' };
  }
  function exProbleme(genre, petit) {      // petit : les plus petits nombres de ce genre
    var o, g, a, b, c, n, B, ex;
    if (genre === 'reste') {
      B = choisir([10, 20]); a = ent(2, B / 2 - 1); b = ent(1, B / 2 - 1); o = [article(a * 100)]; o.push(article(b * 100, o));
      ex = { solution: B - a - b, porte: B * 100, etals: [{ objet: o[0], prix: a * 100 }, { objet: o[1], prix: b * 100 }], calcul: [a + ' + ' + b + ' = ' + (a + b), B + ' − ' + (a + b) + ' = ' + (B - a - b)],
        consigne: 'Tu as ' + B + ' €. Tu achètes ' + OBJETS[o[0]].un + ' à ' + a + ' € et ' + OBJETS[o[1]].un + ' à ' + b + ' €. Combien te reste-t-il ?' };
    } else if (genre === 'reste3') {
      B = 50; a = ent(5, 15); b = ent(5, 15); c = ent(5, 15); o = [article(a * 100)]; o.push(article(b * 100, o)); o.push(article(c * 100, o));
      ex = { solution: B - a - b - c, porte: B * 100, etals: [{ objet: o[0], prix: a * 100 }, { objet: o[1], prix: b * 100 }, { objet: o[2], prix: c * 100 }], calcul: [a + ' + ' + b + ' + ' + c + ' = ' + (a + b + c), B + ' − ' + (a + b + c) + ' = ' + (B - a - b - c)],
        consigne: 'Tu as un billet de 50 €. Tu achètes trois articles à ' + a + ' €, ' + b + ' € et ' + c + ' €. Combien te reste-t-il ?' };
    } else if (genre === 'plusieurs') {
      n = ent(3, 5); a = ent(2, 9); o = [article(a * 100)]; var t = []; for (var i = 0; i < n; i++) t.push(a);
      ex = { solution: n * a, etals: [{ objet: o[0], prix: a * 100, fois: n }], calcul: [t.join(' + ') + ' = ' + n * a],
        consigne: 'Tu achètes ' + n + ' ' + OBJETS[o[0]].des + ' à ' + a + ' € pièce. Combien paies-tu ?' };
    } else if (genre === 'deux' || genre === 'trois') {      // petit : jusqu'à dix, puis jusqu'à vingt
      a = petit ? ent(2, 5) : ent(3, 9); b = petit ? ent(1, 9 - a) : ent(2, 9); c = genre === 'trois' ? ent(1, 20 - a - b < 6 ? 20 - a - b : 6) : 0; if (a === b) b = a > 2 ? a - 1 : 3;
      o = [article(a * 100)]; o.push(article(b * 100, o)); if (c) o.push(article(c * 100, o));
      ex = { solution: a + b + c, etals: [a, b, c].filter(Boolean).map(function (x, k) { return { objet: o[k], prix: x * 100 }; }), calcul: c ? [a + ' + ' + b + ' = ' + (a + b), a + b + ' + ' + c + ' = ' + (a + b + c)] : [a + ' + ' + b + ' = ' + (a + b)],
        consigne: c ? 'Tu achètes trois articles à ' + a + ' €, ' + b + ' € et ' + c + ' €. Combien paies-tu ?' : 'Tu achètes ' + OBJETS[o[0]].un + ' à ' + a + ' € et ' + OBJETS[o[1]].un + ' à ' + b + ' €. Combien paies-tu ?' };
    } else if (genre === 'reste1') {
      B = petit ? 10 : 20; a = petit ? ent(3, 9) : ent(6, 15); g = article(a * 100);
      ex = { solution: B - a, porte: B * 100, etals: [{ objet: g, prix: a * 100 }], calcul: [B + ' − ' + a + ' = ' + (B - a), 'Vérifie : ' + a + ' + ' + (B - a) + ' = ' + B],
        consigne: 'Tu as ' + B + ' €. Tu achètes ' + OBJETS[g].un + ' à ' + a + ' €. Combien te reste-t-il ?' };
    } else if (genre === 'fois') {
      n = ent(3, 9); a = ent(6, 9); g = article(a * 100);
      ex = { solution: n * a, etals: [{ objet: g, prix: a * 100, fois: n }], calcul: [n + ' × ' + a + ' = ' + n * a], consigne: 'Tu achètes ' + n + ' ' + OBJETS[g].des + ' à ' + a + ' € pièce. Combien paies-tu ?' };
    } else if (genre === 'parts') {
      n = ent(3, 9); a = ent(5, 9); g = article(a * 100);
      ex = { solution: a, etals: [{ objet: g, prix: n * a * 100, fois: n, tout: true }], calcul: ['Cherche dans la table de ' + n + ' : ' + n + ' × ' + a + ' = ' + n * a, n * a + ' ÷ ' + n + ' = ' + a],
        consigne: n + ' ' + OBJETS[g].des + ' coûtent ' + fmt(n * a * 100) + ' en tout. Combien coûte ' + OBJETS[g].un + ' ?' };
    } else if (genre === 'foisreste') {
      B = petit ? 50 : 100; n = petit ? ent(3, 5) : ent(6, 9); a = ent(4, 9); g = article(a * 100);
      ex = { solution: B - n * a, porte: B * 100, etals: [{ objet: g, prix: a * 100, fois: n }], calcul: [n + ' × ' + a + ' = ' + n * a, B + ' − ' + n * a + ' = ' + (B - n * a)],
        consigne: 'Tu as ' + B + ' €. Tu achètes ' + n + ' ' + OBJETS[g].des + ' à ' + a + ' € pièce. Combien te reste-t-il ?' };
    } else if (genre === 'foisautre') {
      n = petit ? ent(3, 5) : ent(6, 8); a = ent(3, 8); b = ent(11, 30); o = [article(a * 100)]; o.push(article(b * 100, o));
      ex = { solution: n * a + b, etals: [{ objet: o[0], prix: a * 100, fois: n }, { objet: o[1], prix: b * 100 }], calcul: [n + ' × ' + a + ' = ' + n * a, n * a + ' + ' + b + ' = ' + (n * a + b)],
        consigne: 'Tu achètes ' + n + ' ' + OBJETS[o[0]].des + ' à ' + a + ' € pièce et ' + OBJETS[o[1]].un + ' à ' + b + ' €. Combien paies-tu ?' };
    } else if (genre === 'manque') {
      a = petit ? ent(3, 9) : ent(5, 30); b = a + (petit ? ent(2, 9) : ent(3, 20)); g = article(b * 100);
      ex = { solution: b - a, porte: a * 100, etals: [{ objet: g, prix: b * 100 }], calcul: [b + ' − ' + a + ' = ' + (b - a), 'Vérifie : ' + a + ' + ' + (b - a) + ' = ' + b],
        consigne: 'Tu as ' + a + ' €. ' + cap(OBJETS[g].le) + ' coûte ' + b + ' €. Combien te manque-t-il ?' };
    } else if (genre === 'rendu') {
      a = ent(11, 48); B = a < 20 ? 20 : 50; g = article(a * 100);
      ex = { solution: B - a, porte: B * 100, etals: [{ objet: g, prix: a * 100 }], calcul: [B + ' − ' + a + ' = ' + (B - a), 'Vérifie : ' + a + ' + ' + (B - a) + ' = ' + B],
        consigne: cap(OBJETS[g].le) + ' coûte ' + a + ' €. Tu donnes un billet de ' + B + ' €. Combien te rend-on ?' };
    } else {
      a = 2 * ent(6, 24); g = article(a * 100);
      ex = { solution: a / 2, etals: [{ objet: g, prix: a * 100 }], calcul: [a / 2 + ' + ' + a / 2 + ' = ' + a, 'La moitié de ' + a + ', c’est ' + a / 2],
        consigne: 'Deux amis achètent ensemble ' + OBJETS[g].un + ' à ' + a + ' €. Chacun paie la moitié. Combien paie chacun ?' };
    }
    ex.t = 'probleme'; ex.mode = 'clavier'; ex.genre = genre; ex.unite = '€'; ex.cle = 'pb' + genre + ex.solution + ex.consigne.length; ex.succes = /Vérifie/.test(ex.calcul[ex.calcul.length - 1]) ? ex.calcul[0] : ex.calcul[ex.calcul.length - 1];
    return ex;
  }

  /* ───────────── le grand marché (9 à 12 ans, seulement avec un joueur) : dix étapes de plus après les dix des 7 ans ─────────────
     t: 'prix' : un calcul de prix ; genre dit lequel, l'énoncé porte tous les nombres, solution est en centimes sauf unite 'n' (un nombre) et '%'.
     unite 'v' : la réponse s'écrit en euros, avec une virgule s'il en faut une. */
  var KILO = { pomme: [200, 400], poire: [240, 480], tomate: [240, 480], carotte: [120, 280], cerise: [600, 1200], fraise: [600, 1200], fromage: [1000, 2400] };   // prix d'un kilo
  function lun(id) { return /^une/.test(OBJETS[id].un) ? 'l’une' : 'l’un'; }
  function ilOuElle(id) { return /^une/.test(OBJETS[id].un) ? 'elle' : 'il'; }
  function eu(c) { var r = c % 100; return Math.floor(c / 100) + (r ? ',' + (r < 10 ? '0' : '') + r : ''); }   // 3,40 sans unité, pour les calculs
  function grand(genre, o) {
    o.t = 'prix'; o.genre = genre; o.mode = 'clavier'; o.unite = o.unite || 'v'; o.etals = o.etals || []; o.cle = 'prix' + genre + o.consigne;
    o.succes = o.succes || o.calcul[o.calcul.length - 1]; return o;
  }
  function pas(p, a, b) { return p * ent(Math.ceil(a / p), Math.floor(b / p)); }
  // un prix à virgule (jamais un compte rond) dans la gamme de l'article
  function prixVirgule(id, p, max) { var g = GAMME[id], c, garde = 0; do { c = pas(p, Math.max(g[0], 100), Math.min(g[1], max || 900)); } while (c % 100 === 0 && ++garde < 200); return c; }
  var COURSES = ['pain', 'lait', 'jus', 'confiture', 'fromage', 'miel'];
  function exVirgule(i) {
    var e = ent(1, 9), c = [pas(10, 10, 90), ent(1, 9), pas(5, 15, 95), ent(1, 9)][i], s = 100 * e + c, p, garde = 0;
    if (i === 1 || i === 3) return grand(i === 1 ? 'convertir' : 'ecrire', { solution: s, calcul: ['100 centimes = 1 €, donc ' + 100 * e + ' centimes = ' + e + ' €', 'Il reste ' + pl(c, 'centime') + ' : après la virgule, on écrit 0' + c, e + ' € et ' + pl(c, 'centime') + ' = ' + fmt(s)].slice(i === 1 ? 0 : 1),
      consigne: i === 1 ? 'Écris ' + s + ' centimes en euros, avec une virgule.' : 'Écris avec une virgule : ' + pl(e, 'euro') + ' et ' + pl(c, 'centime') + '.' });
    do { p = []; for (var k = ent(2, 3); k > 0; k--) p.push(choisir([100, 200, 500])); for (k = ent(2, 3); k > 0; k--) p.push(choisir(i ? [5, 10, 20, 50] : [10, 20, 50])); s = p.reduce(function (a, b) { return a + b; }, 0); c = p.reduce(function (a, b) { return a + (b < 100 ? b : 0); }, 0); }
    while (++garde < 500 && (s % 100 === 0 || (c > 100) !== (i === 2 && garde < 250)));
    return { t: 'total', mode: 'clavier', pieces: melange(p), unite: 'v', total: s, solution: s, cle: 'totalv' + p.slice().sort().join('-'), consigne: 'Combien d’argent en tout ? Écris-le avec une virgule.', succes: 'En tout : ' + fmt(s) + '.' };
  }
  function exPayeVirgule(i) {
    var vs = i < 2 ? [10, 20, 50, 100, 200, 500] : [5, 10, 20, 50, 100, 200], ex, garde = 0;
    do { ex = exPaye(vs, i < 2 ? 110 : 215, i < 2 ? 890 : 695, i < 2 ? 10 : 5, 2); } while (++garde < 200 && (ex.cible % 100 === 0 || i > 1 && ex.cible % 10 === 0 || combien(ex.solution[0]) > 9));
    return ex;
  }
  function exCaisse(i) {
    var n = i === 2 ? 3 : 2, o = [], p = [], garde = 0, s, k;
    if (i === 1 || i === 3) {      // enlever : de l'argent qu'on a au prix qu'on paie
      var B = i === 1 ? pas(10, 510, 990) : 100 * ent(6, 20), id = choisir(COURSES), a;
      do { a = prixVirgule(id, i === 1 ? 10 : 5, B - 100); } while (++garde < 200 && (a % 100 <= B % 100) === (i === 1 && garde < 100));
      return grand('reste', { solution: B - a, porte: B, operation: eu(B) + ' − ' + eu(a), etals: [{ objet: id, prix: a }], calcul: [fmt(a) + ' + ' + fmt(100 - a % 100) + ' = ' + fmt(a + 100 - a % 100), fmt(a + 100 - a % 100) + ' + ' + fmt(B - a - 100 + a % 100) + ' = ' + fmt(B), fmt(B) + ' − ' + fmt(a) + ' = ' + fmt(B - a)].filter(function (_, k) { return k > 1 || B > a + 100 - a % 100; }),
        consigne: 'Tu as ' + fmt(B) + '. Tu achètes ' + OBJETS[id].le + ' à ' + fmt(a) + '. Combien te reste-t-il ?' });
    }
    o = melange(COURSES).slice(0, n); o.forEach(function (id) { p.push(prixVirgule(id, i ? 5 : 10, 700)); }); s = p.reduce(function (a, b) { return a + b; }, 0);
    var e = p.map(function (x) { return Math.floor(x / 100); }), c = p.map(function (x) { return x % 100; }), se = e.reduce(function (a, b) { return a + b; }), sc = c.reduce(function (a, b) { return a + b; });
    return grand('somme', { solution: s, operation: p.map(eu).join(' + '), etals: o.map(function (id, k) { return { objet: id, prix: p[k] }; }), succes: p.map(eu).join(' + ') + ' = ' + fmt(s),
      calcul: ['Les euros : ' + e.join(' + ') + ' = ' + se, 'Les centimes : ' + c.join(' + ') + ' = ' + sc + (sc >= 100 ? ', c’est ' + fmt(sc) : ''), se + ' € et ' + (sc >= 100 ? fmt(sc) : pl(sc, 'centime')) + ' = ' + fmt(s)],
      consigne: 'Tu achètes ' + o.map(function (id, k) { return OBJETS[id].le + ' à ' + fmt(p[k]); }).join(', ').replace(/, (?!.*, )/, ' et ') + '. Combien paies-tu ?' });
  }
  function exRendsVirgule(i) {
    var paye = [500, 1000, 500, 2000][i], prix, b = i === 2 ? { 5: 2, 10: 2, 20: 3, 50: 2, 100: 2, 200: 2 } : { 10: 2, 20: 3, 50: 2, 100: 2, 200: 3, 500: 2 }, garde = 0, id, o;
    do { prix = pas(i === 2 ? 5 : 10, i === 3 ? 1010 : 110, paye - 20); } while (++garde < 300 && (prix % 100 === 0 || i === 2 && prix % 10 === 0 || i < 3 && paye - prix < 60 || combien(faire(paye - prix, b) || { 1: 99 }) > 9));
    id = article(prix); o = OBJETS[id];
    return { t: 'rends', mode: 'monnaie', objet: id, prix: prix, paye: paye, cible: paye - prix, bourse: b, zones: 1, compteur: true, solution: [faire(paye - prix, b)], cle: 'rends' + prix + '-' + paye,
      consigne: cap(o.le) + ' coûte ' + ecrit(prix) + '. Le client donne ' + ecrit(paye) + '. Rends la monnaie.', succes: ecrit(paye) + ' − ' + ecrit(prix) + ' = ' + ecrit(paye - prix) };
  }
  function exPlusieurs(i) {
    var id = choisir(COURSES), n = i === 0 ? ent(2, 5) : ent(3, 8), p = prixVirgule(id, i < 2 ? 50 : 10, 480), o = OBJETS[id], e = Math.floor(p / 100), c = p % 100;
    if (id === 'miel') p = 450, e = 4, c = 50;
    if (i % 2) return grand('partage', { solution: p, etals: [{ objet: id, prix: n * p, fois: n, tout: true }], calcul: [n + ' × ' + fmt(p) + ' = ' + fmt(n * p), fmt(n * p) + ' ÷ ' + n + ' = ' + fmt(p)],
      consigne: n + ' ' + o.des + ' coûtent ' + fmt(n * p) + ' en tout. Combien coûte ' + o.un + ' ?' });
    return grand('fois', { solution: n * p, etals: [{ objet: id, prix: p, fois: n }], succes: n + ' × ' + fmt(p) + ' = ' + fmt(n * p), calcul: ['Les euros : ' + n + ' × ' + e + ' = ' + n * e, 'Les centimes : ' + n + ' × ' + c + ' = ' + n * c + (n * c >= 100 ? ', c’est ' + fmt(n * c) : ''), n * e + ' € et ' + (n * c >= 100 ? fmt(n * c) : pl(n * c, 'centime')) + ' = ' + fmt(n * p)],
      consigne: 'Tu achètes ' + n + ' ' + o.des + ' à ' + fmt(p) + ' ' + lun(id) + '. Combien paies-tu ?' });
  }
  var POIDS = [[[500, 2], [2000, 0]], [[250, 4], [200, 5], [100, 10]], [[1500, 0], [2500, 0]], [[750, 0], [300, 0], [400, 0]]];   // grammes, et la part de kilo si elle est simple
  function exKilo(i) {
    var q = choisir(POIDS[i]), g = q[0], id = choisir(Object.keys(KILO)), k = KILO[id], p = pas(40, k[0], k[1]), s = p * g / 1000, o = OBJETS[id], c;
    var dit = g === 1500 ? '1 kilo et demi' : g === 2500 ? '2 kilos et demi' : g === 2000 ? '2 kilos' : g + ' grammes';
    if (g === 2000) c = ['2 × ' + fmt(p) + ' = ' + fmt(s)];
    else if (g > 1000) c = [(g > 2000 ? '2 kilos : 2 × ' + fmt(p) + ' = ' : '1 kilo : ') + fmt(p * (g - 500) / 1000), 'Un demi-kilo : ' + fmt(p) + ' ÷ 2 = ' + fmt(p / 2), fmt(p * (g - 500) / 1000) + ' + ' + fmt(p / 2) + ' = ' + fmt(s)];
    else if (q[1]) c = ['1 kilo = 1000 grammes = ' + q[1] + ' × ' + g + ' grammes', fmt(p) + ' ÷ ' + q[1] + ' = ' + fmt(s)];
    else { var u = g === 750 ? 250 : 100; c = ['Cherche pour ' + u + ' grammes : ' + fmt(p) + ' ÷ ' + 1000 / u + ' = ' + fmt(p * u / 1000), g + ' grammes = ' + g / u + ' × ' + u + ' grammes', g / u + ' × ' + fmt(p * u / 1000) + ' = ' + fmt(s)]; }
    return grand('kilo', { solution: s, grammes: g, etals: [{ objet: id, prix: p, kilo: true }], calcul: c,
      consigne: (id === 'fromage' ? 'Le fromage coûte ' : 'Les ' + o.des + ' coûtent ') + fmt(p) + ' le kilo. Quel est le prix de ' + dit + ' ?' });
  }
  function exBudget(i) {
    var l = melange(COURSES.slice(0, 5)), a = l[0], b = l[1], pa = prixVirgule(a, 10, 450), pb = prixVirgule(b, 10, 600), n = ent(2, 4), s, B, t;
    if (i === 0) {
      B = pas(50, 1050, 1950); s = pas(10, B + 110, B + 900); var g = choisir(['panier', 'gateau', 'cagette']); if (s % 100 === 0) s += 10;
      return grand('manque', { solution: s - B, porte: B, etals: [{ objet: g, prix: s }], calcul: [fmt(s) + ' − ' + fmt(B) + ' = ' + fmt(s - B)], consigne: 'Tu as ' + fmt(B) + '. ' + cap(OBJETS[g].le) + ' coûte ' + fmt(s) + '. Combien te manque-t-il ?' });
    }
    if (i === 2) {
      B = choisir([1000, 2000]); n = Math.floor(B / pa); if (B % pa === 0) { pa -= 10; n = Math.floor(B / pa); }
      return grand('combien', { unite: 'n', solution: n, porte: B, etals: [{ objet: a, prix: pa }], calcul: [n + ' × ' + fmt(pa) + ' = ' + fmt(n * pa) + ' : c’est possible.', n + 1 + ' × ' + fmt(pa) + ' = ' + fmt((n + 1) * pa) + ' : c’est trop cher.'], succes: n + ' × ' + fmt(pa) + ' = ' + fmt(n * pa), consigne: 'Tu as ' + fmt(B) + '. ' + cap(OBJETS[a].un) + ' coûte ' + fmt(pa) + '. Combien peux-tu en acheter au maximum ?' });
    }
    if (i === 3) {
      t = n * pa + pb; B = t < 1000 ? 1000 : t < 2000 ? 2000 : 5000;
      return grand('courses', { solution: B - t, porte: B, etals: [{ objet: a, prix: pa, fois: n }, { objet: b, prix: pb }], calcul: [n + ' × ' + fmt(pa) + ' = ' + fmt(n * pa), fmt(n * pa) + ' + ' + fmt(pb) + ' = ' + fmt(t), fmt(B) + ' − ' + fmt(t) + ' = ' + fmt(B - t)],
        consigne: 'Tu as ' + fmt(B) + '. Tu achètes ' + n + ' ' + OBJETS[a].des + ' à ' + fmt(pa) + ' ' + lun(a) + ' et ' + OBJETS[b].un + ' à ' + fmt(pb) + '. Combien te reste-t-il ?' });
    }
    t = n * pa + pb;
    return grand('ticket', { solution: t, etals: [{ objet: a, prix: pa, fois: n }, { objet: b, prix: pb }], calcul: [n + ' × ' + fmt(pa) + ' = ' + fmt(n * pa), fmt(n * pa) + ' + ' + fmt(pb) + ' = ' + fmt(t)],
      consigne: 'Tu achètes ' + n + ' ' + OBJETS[a].des + ' à ' + fmt(pa) + ' ' + lun(a) + ' et ' + OBJETS[b].un + ' à ' + fmt(pb) + '. Combien paies-tu ?' });
  }
  // trois lots du même article : le plus petit prix n'est pas le plus avantageux, et le plus gros lot non plus à chaque fois
  function exLots(i) {
    var id = choisir(['pomme', 'poire', 'citron', 'oeuf', 'biscuit', 'jus', 'pain', 'lait']), g = GAMME[id], o = OBJETS[id], ns, us, ps, but, garde = 0, p = g[1] > 100 ? 10 : 5;
    do {
      ns = melange(i < 2 ? [2, 3, 4, 5] : [2, 3, 4, 5, 6, 8]).slice(0, 3).sort(function (a, b) { return a - b; }); us = ns.map(function () { return pas(p, g[0], Math.min(g[1], 300)); }); ps = ns.map(function (n, k) { return n * us[k]; }); but = us.indexOf(Math.min.apply(null, us));
    } while (++garde < 2000 && (us[0] === us[1] || us[1] === us[2] || us[0] === us[2] || Math.max.apply(null, us) > us[but] * 1.8 || ps.indexOf(Math.min.apply(null, ps)) === but || (i % 2 === 1 && but === 2)));
    return { t: 'lots', mode: 'choix', objet: id, prix: ps, tailles: ns, unitaires: us, sens: 'moins', solution: but, cle: 'lots' + id + ps.join('-'),
      consigne: 'Quel lot est le plus avantageux : celui où ' + o.un + ' coûte le moins cher ?', succes: ns[but] + ' pour ' + fmt(ps[but]) + ' : ' + fmt(us[but]) + ' pour ' + o.un + '.' };
  }
  function exSoldes(i) {
    var pc = choisir([[50, 10], [25, 10, 20], [30, 20, 75, 40], [10, 20, 25, 50]][i]), id = choisir(['panier', 'gateau', 'cagette']), o = OBJETS[id], p = pas(pc === 75 || pc === 25 ? 400 : 100 * (pc % 20 ? 10 : 5), i === 3 ? 1400 : 1000, 3000), r = p * pc / 100, c;
    var base = pc === 50 ? 2 : pc === 25 || pc === 75 ? 4 : pc === 20 ? 5 : 10, une = p / base, fois = pc * base / 100;
    c = [100 / base + ' % de ' + fmt(p) + ' : ' + fmt(p) + ' ÷ ' + base + ' = ' + fmt(une)]; if (fois > 1) c.push(pc + ' % : ' + fois + ' × ' + fmt(une) + ' = ' + fmt(r));
    if (i === 3) return grand('pourcent', { unite: '%', solution: pc, etals: [{ objet: id, prix: p - r, promo: 'soldes' }], calcul: ['La baisse : ' + fmt(p) + ' − ' + fmt(p - r) + ' = ' + fmt(r), fmt(r) + ', c’est ' + (base === 2 ? 'la moitié' : base === 4 ? 'un quart' : base === 5 ? 'un cinquième' : 'un dixième') + ' de ' + fmt(p)], succes: 'Le prix a baissé de ' + pc + ' %.',
      consigne: cap(o.le) + ' coûtait ' + fmt(p) + '. En soldes, ' + ilOuElle(id) + ' coûte ' + fmt(p - r) + '. De combien de pour cent son prix a-t-il baissé ?' });
    if (i === 0) return grand('remise', { solution: r, etals: [{ objet: id, prix: p, promo: '− ' + pc + ' %' }], calcul: c, consigne: cap(o.le) + ' coûte ' + fmt(p) + '. Son prix baisse de ' + pc + ' %. De combien d’euros baisse-t-il ?' });
    c.push('Le nouveau prix : ' + fmt(p) + ' − ' + fmt(r) + ' = ' + fmt(p - r));
    return grand('soldes', { solution: p - r, etals: [{ objet: id, prix: p, promo: '− ' + pc + ' %' }], calcul: c, consigne: cap(o.le) + ' coûte ' + fmt(p) + '. Son prix baisse de ' + pc + ' %. Quel est son nouveau prix ?' });
  }
  function exMarcel(i) {
    var id, n, a, b, o, p, pc, r;
    if (i === 0) {
      id = choisir(['pomme', 'poire', 'citron', 'biscuit', 'oeuf']); o = OBJETS[id]; n = 10 * ent(1, 5); a = pas(5, GAMME[id][0], 35); b = pas(5, a + 10, Math.min(GAMME[id][1], a + 40));
      return grand('benefice', { solution: n * (b - a), etals: [{ objet: id, prix: b, fois: n }], calcul: ['Sur ' + o.un + ', Marcel gagne ' + fmt(b) + ' − ' + fmt(a) + ' = ' + fmt(b - a), n + ' × ' + fmt(b - a) + ' = ' + fmt(n * (b - a))],
        consigne: 'Marcel achète ' + n + ' ' + o.des + ' à ' + fmt(a) + ' ' + lun(id) + '. Il revend tout à ' + fmt(b) + ' ' + lun(id) + '. Combien gagne-t-il ?' });
    }
    if (i === 1) {
      id = choisir(['cerise', 'fraise']); o = OBJETS[id]; n = ent(4, 8); b = pas(50, KILO[id][0], KILO[id][1]); a = pas(100, Math.min(2400, n * b * 0.5), Math.min(3000, n * b - 300)); a = Math.max(600, a);
      return grand('cagette', { solution: n * b - a, etals: [{ objet: 'cagette', prix: a }, { objet: id, prix: b, kilo: true }], calcul: ['La vente : ' + n + ' × ' + fmt(b) + ' = ' + fmt(n * b), 'Le gain : ' + fmt(n * b) + ' − ' + fmt(a) + ' = ' + fmt(n * b - a)],
        consigne: 'Marcel achète une cagette de ' + n + ' kilos de ' + o.des + ' à ' + fmt(a) + '. Il vend tout à ' + fmt(b) + ' le kilo. Combien gagne-t-il ?' });
    }
    if (i === 2) {
      id = choisir(['confiture', 'fromage', 'miel']); o = OBJETS[id]; n = choisir([2, 4, 5]); p = 100 * ent(Math.max(3, GAMME[id][0] / 100), Math.min(9, GAMME[id][1] / 100)); pc = choisir([10, 50, 20]); r = n * p * pc / 100;
      return grand('caddie', { solution: n * p - r, etals: [{ objet: id, prix: p, fois: n }], calcul: ['Avant la baisse : ' + n + ' × ' + fmt(p) + ' = ' + fmt(n * p), 'La baisse : ' + pc + ' % de ' + fmt(n * p) + ' = ' + fmt(r), 'À payer : ' + fmt(n * p) + ' − ' + fmt(r) + ' = ' + fmt(n * p - r)],
        consigne: 'Tu achètes ' + n + ' ' + o.des + ' à ' + fmt(p) + ' ' + lun(id) + '. À la caisse, le total baisse de ' + pc + ' %. Combien paies-tu ?' });
    }
    var l = melange(['pain', 'lait', 'jus', 'confiture', 'fromage']).slice(0, 2), x = pas(10, 200, 250), y; n = ent(3, 5);
    do { y = pas(10, GAMME[l[1]][0], Math.min(600, GAMME[l[1]][1])); a = pas(10, GAMME[l[0]][0], Math.min(400, GAMME[l[0]][1])); x = 2 * a + y; } while (x % n || x / n % 5);
    return grand('ecot', { solution: x / n, etals: [{ objet: l[0], prix: a, fois: 2 }, { objet: l[1], prix: y }], calcul: ['2 × ' + fmt(a) + ' = ' + fmt(2 * a), 'En tout : ' + fmt(2 * a) + ' + ' + fmt(y) + ' = ' + fmt(x), 'Pour chacun : ' + fmt(x) + ' ÷ ' + n + ' = ' + fmt(x / n)],
      consigne: 'Pour le goûter, ' + n + ' amis achètent 2 ' + OBJETS[l[0]].des + ' à ' + fmt(a) + ' ' + lun(l[0]) + ' et ' + OBJETS[l[1]].un + ' à ' + fmt(y) + '. Ils partagent le prix. Combien paie chacun ?' });
  }

  /* ───────────── les missions venues avec les six marches (ticket K52) ───────────── */
  // deux ou trois bourses : laquelle vaut le plus ? La plus riche n'a pas plus de pièces que les autres, à partir de la deuxième question.
  function exBourses(i) {
    var nb = i < 2 ? 2 : 3, valeurs = [[100, 200], [100, 200, 500], [100, 200, 500], [100, 200, 500, 1000]][i], b, s, but, garde = 0, sens = i === 2 ? 'moins' : 'plus';
    do {
      b = []; for (var k = 0; k < nb; k++) { var t = []; for (var j = ent(2, 5); j > 0; j--) t.push(choisir(valeurs)); b.push(t.sort(function (x, y) { return y - x; })); }
      s = b.map(function (t) { return t.reduce(function (x, y) { return x + y; }, 0); }); but = s.indexOf((sens === 'plus' ? Math.max : Math.min).apply(null, s));
    } while (++garde < 3000 && (new Set(s).size < nb || Math.max.apply(null, s) > 2000 || i && sens === 'plus' && b.some(function (t, k) { return k !== but && t.length < b[but].length; })));
    return { t: 'bourses', mode: 'choix', bourses: b, prix: s, sens: sens, solution: but, cle: 'bourses' + b.map(function (t) { return t.join('-'); }).join('/'),
      consigne: sens === 'plus' ? 'Quelle bourse vaut le plus ?' : 'Quelle bourse vaut le moins ?', succes: fmt(s[but]) + (sens === 'plus' ? ', c’est le plus.' : ', c’est le moins.') };
  }
  // ce qu'il faut ajouter à un prix pour tomber sur un euro juste, puis sur un billet
  function exComplement(i) {
    var id = choisir(COURSES.slice(1)), a = prixVirgule(id, i % 2 ? 5 : 10, i < 2 ? 900 : 480), B = i < 2 ? a + 100 - a % 100 : a < 500 && i === 2 ? 500 : 1000, e = a + 100 - a % 100, c = [fmt(a) + ' + ' + fmt(e - a) + ' = ' + fmt(e)];
    if (B > e) c.push(fmt(e) + ' + ' + fmt(B - e) + ' = ' + fmt(B), fmt(e - a) + ' + ' + fmt(B - e) + ' = ' + fmt(B - a));
    return grand('complement', { unite: i < 2 ? 'c' : 'v', solution: B - a, etals: [{ objet: id, prix: a }], calcul: c,
      consigne: cap(OBJETS[id].le) + ' coûte ' + fmt(a) + '. Combien faut-il ajouter pour arriver à ' + fmt(B) + ' ?' });
  }
  // un ordre de grandeur : chaque prix est tout près d'un euro juste, trois totaux bien séparés
  function exApeupres(i) {
    var n = i < 2 ? 2 : 3, o = melange(COURSES.slice(1)).slice(0, n), e = [], p = [], garde = 0, s, d;
    do {
      e = []; p = []; o.forEach(function (id) { var g = GAMME[id], x = ent(Math.ceil(g[0] / 100), Math.floor(Math.min(g[1], 900) / 100)), pr = 100 * x + choisir([-10, -5, 5, 10]); if (pr < g[0] || pr > g[1]) pr = 100 * x + (pr < g[0] ? 5 : -5); e.push(x); p.push(pr); });
      s = e.reduce(function (a, b) { return a + b; }, 0); d = p.reduce(function (a, b) { return a + b; }, 0) - 100 * s;
    } while (++garde < 200 && (s < 5 || d === 0));
    var ch = melange([s, s + ent(2, 4), Math.max(1, s - ent(2, 3))]);
    return { t: 'apeupres', mode: 'choix', prix: ch.map(function (x) { return 100 * x; }), vrai: 100 * s + d, arrondis: e, solution: ch.indexOf(s), cle: 'apeupres' + p.join('-'),
      etals: o.map(function (id, k) { return { objet: id, prix: p[k] }; }),
      consigne: (n === 3 ? 'Tu achètes trois articles à ' + fmt(p[0]) + ', ' + fmt(p[1]) + ' et ' + fmt(p[2]) : cap(OBJETS[o[0]].le) + ' coûte ' + fmt(p[0]) + ' et ' + OBJETS[o[1]].le + ' ' + fmt(p[1])) + '. Cela fait à peu près combien ?', succes: 'À peu près ' + fmt(100 * s) + '.' };
  }
  // plusieurs achats, un billet : combien rend-on ?
  function exTicket(i) {
    if (!i) return exCaisse(2);
    var n = i === 3 ? 3 : 2, o = melange(COURSES).slice(0, n), p = o.map(function (id) { return prixVirgule(id, i === 1 ? 10 : 5, 690); }), s = p.reduce(function (a, b) { return a + b; }, 0), B = s < 950 ? 1000 : s < 1950 ? 2000 : 5000;
    return grand('rendu', { solution: B - s, etals: o.map(function (id, k) { return { objet: id, prix: p[k] }; }), calcul: [p.map(fmt).join(' + ') + ' = ' + fmt(s), fmt(B) + ' − ' + fmt(s) + ' = ' + fmt(B - s)],
      consigne: 'Tu achètes ' + o.map(function (id, k) { return OBJETS[id].le + ' à ' + fmt(p[k]); }).join(', ').replace(/, (?!.*, )/, ' et ') + '. Tu donnes un billet de ' + fmt(B) + '. Combien te rend-on ?' });
  }
  // le même prix pour chacun : d'abord deux, trois, quatre fois plus (étape 4), puis en passant par un seul (étape 5)
  function exProportion(i, parUn) {
    var id = choisir(COURSES.slice(0, 5)), u = prixVirgule(id, i < 2 ? 50 : 10, 480), a, b, T, c, garde = 0;
    if (parUn) do { a = ent(2, i < 2 ? 4 : 6); b = ent(3, i < 2 ? 7 : 9); } while (++garde < 200 && (b % a === 0 || a % b === 0));
    else if (i === 3) { b = ent(2, 4); a = 2 * b; } else { a = ent(2, 4); b = a * (i ? ent(2, 3) : 2); }
    T = a * u;
    c = parUn ? [fmt(T) + ' ÷ ' + a + ' = ' + fmt(u) + ' pour ' + OBJETS[id].un, b + ' × ' + fmt(u) + ' = ' + fmt(b * u)] : a > b ? [b + ', c’est la moitié de ' + a + '.', fmt(T) + ' ÷ 2 = ' + fmt(b * u)] : [b + ', c’est ' + b / a + ' fois ' + a + '.', b / a + ' × ' + fmt(T) + ' = ' + fmt(b * u)];
    return grand(parUn ? 'parun' : 'plusfois', { solution: b * u, etals: [{ objet: id, prix: T, fois: a, tout: true }], calcul: c,
      consigne: a + ' ' + OBJETS[id].des + ' coûtent ' + fmt(T) + '. Combien coûtent ' + b + ' ' + OBJETS[id].des + ' ?' });
  }
  // une division qui ne tombe pas sur des euros justes
  function exPart(i) {
    var id = choisir(['gateau', 'panier', 'cagette']), g = GAMME[id], n, u, T, e, r, garde = 0;
    do { n = choisir([[2, 4], [4, 5], [3, 4, 5, 6], [5, 6, 8]][i]); u = pas(i < 2 ? (n === 5 ? 20 : n === 4 ? 25 : 50) : 5, 150, 890); T = n * u; } while (++garde < 3000 && (u % 100 === 0 || T < g[0] || T > Math.min(g[1], 4000) || (T % 100 === 0) !== (i < 2)));
    e = Math.floor(u / 100); r = T - 100 * e * n;
    return grand('part', { solution: u, etals: [{ objet: id, prix: T }], succes: fmt(T) + ' ÷ ' + n + ' = ' + fmt(u), calcul: ['Les euros : ' + n + ' × ' + fmt(100 * e) + ' = ' + fmt(100 * e * n), 'Il reste ' + fmt(r) + (r >= 100 ? ' à partager, c’est ' + r + ' centimes.' : ' à partager.'), r + ' centimes ÷ ' + n + ' = ' + r / n + ' centimes', fmt(100 * e) + ' + ' + r / n + ' centimes = ' + fmt(u)],
      consigne: n + ' amis achètent ensemble ' + OBJETS[id].un + ' à ' + fmt(T) + '. Chacun paie pareil. Combien paie chacun ?' });
  }

  /* ───────────── dix étapes par âge ───────────── */
  // memo : la case de l'étape dans la mémoire (mem.fait), pour les étapes qui ont changé de place ; sinon c'est son rang.
  var ETAPES = {
    4: [
      { titre: 'Compter jusqu’à 5', retiens: 'Pour bien compter, touche chaque objet une seule fois.', icone: 'pomme', nb: 3, tire: function (i) { return exCompte(i ? 2 : 1, i ? 5 : 3, 5); } },
      { titre: 'Donner des pièces', retiens: '3 euros, c’est 3 pièces de 1 euro.', icone: 'p100', nb: 3, tire: function (i) { return exDonne(1 + i, 3 + i); } },
      { titre: 'Plus ou moins', retiens: 'Pour savoir où il y en a le plus, on compte.', icone: 'panier', nb: 4, tire: function (i) { return exPlus(1, 7, 2, 3, i % 2 ? 'moins' : 'plus'); } },
      { titre: 'Trier par couleur', retiens: 'Les pièces de 1, 2 et 5 centimes sont rouges. Celles de 10, 20 et 50 centimes sont jaunes.', icone: 'p5', nb: 3, tire: function (i) { return exTri('couleur', 5 + (i > 0)); } },
      { titre: 'Compter jusqu’à 10', retiens: 'Après 9, il y a 10.', icone: 'cerise', nb: 3, tire: function (i) { return exCompte(6 + (i > 1), 8 + i, 10); } },
      { titre: 'Payer à l’épicerie', retiens: 'Pour payer 6 euros, on compte 6 pièces de 1 euro.', icone: 'pain', nb: 3, tire: function (i) { return exDonne(4 + i, 6 + i); } },
      { titre: 'Petites et grandes', retiens: 'La pièce de 1 centime est la plus petite. La pièce de 2 euros est la plus grande.', icone: 'p20', nb: 3, tire: function (i) { return exTri('taille', 5 + (i > 0)); } },
      { titre: 'Un de plus, un de moins', retiens: 'Un de plus, c’est le nombre d’après. Un de moins, c’est le nombre d’avant.', icone: 'tirelire', nb: 3, tire: function (i) { return exUn(i === 0 ? 1 : i === 1 ? -1 : choisir([1, -1]), i === 0 ? 1 : 3, i === 0 ? 5 : i === 1 ? 8 : 10); } },
      { titre: 'Partager en deux', retiens: 'Partager en deux, c’est donner pareil à chacun.', icone: 'fraise', nb: 3, tire: function (i) { return exPartage(i === 0 ? 2 : 4 + 2 * (i > 1), i === 0 ? 4 : 6 + 4 * (i > 1)); } },
      { titre: 'Le grand marché', retiens: 'Tu sais compter, payer et partager jusqu’à 10.', icone: 'gateau', nb: 4, tire: function (i) { return [function () { return exPlus(3, 10, 1, 3); }, function () { return exDonne(7, 10); }, function () { return exUn(choisir([1, -1]), 5, 10); }, function () { return exPartage(6, 10); }][i % 4](); } }
    ],
    7: [
      { titre: 'Pièces et billets', retiens: '1 euro, c’est 100 centimes.', icone: 'p200', nb: 4, tire: function (i) { return i % 2 ? exVaut(i === 1 ? 'plus' : 'moins') : exTouche(); } },
      { titre: 'Compter la tirelire', retiens: 'Pour compter une tirelire, commence par les plus gros billets.', icone: 'tirelire', nb: 4, tire: function (i) { return i < 2 ? exTotal([100, 200, 500], 3, 4, 2000, '€') : exTotal([100, 200, 500, 1000, 2000], 4, 6, 5000, '€'); } },
      { titre: 'Payer le compte juste', retiens: 'Le compte juste, c’est donner exactement le prix.', icone: 'pain', nb: 4, tire: function (i) { return i < 2 ? exPaye([100, 200, 500], 300, 900, 100, 3) : exPaye([100, 200, 500, 1000], 1100, 2000, 100, 2); } },
      { titre: 'Les centimes', retiens: 'Il y a 8 pièces : 1, 2, 5, 10, 20 et 50 centimes, 1 et 2 euros.', icone: 'p50', nb: 4, tire: function (i) { return [function () { return exTotal([10, 20, 50], 3, 4, 95, 'c'); }, function () { return exPaye([5, 10, 20, 50], 15, 95, 5, 3); }, function () { return exTotal([1, 2, 5, 10, 20], 4, 5, 60, 'c'); }, function () { return exPaye([1, 2, 5, 10, 20, 50], 11, 99, 1, 3); }][i % 4](); } },
      { titre: 'De plusieurs façons', retiens: '5 euros, c’est un billet de 5, ou bien 2 + 2 + 1.', icone: 'b10', nb: 4, tire: function (i) { return exFacons([choisir([500, 600]), choisir([1000, 800]), choisir([50, 40, 30]), choisir([100, 2000, 70])][i % 4]); } },
      { titre: 'Additions et soustractions', retiens: 'Pour additionner, compte d’abord les dizaines, puis les unités.', icone: 'panier', nb: 4, memo: 6, tire: function (i) { return [exAddition(false), exAddition(true), exSoustraction(false), exSoustraction(true)][i % 4]; } },
      { titre: 'Rendre la monnaie', retiens: 'Pour rendre la monnaie, compte en avançant, du prix jusqu’à l’argent donné.', icone: 'b20', nb: 4, memo: 7, tire: function (i) { return exRends(i < 2 ? 0 : 1); } },
      { titre: 'Doubles et moitiés', retiens: 'Le double de 25, c’est 50. La moitié de 50, c’est 25.', icone: 'gateau', nb: 4, memo: 8, tire: function (i) { return [function () { return exDouble(6, 25); }, function () { return exMoitie(20, 88, true); }, function () { return exDouble(26, 50); }, function () { return exMoitie(30, 98, false); }][i % 4](); } },
      { titre: 'Petits problèmes', retiens: 'Dans un problème, cherche d’abord ce qu’on te demande.', icone: 'cagette', nb: 4, memo: 9, tire: function (i) { return exProbleme(['reste', 'plusieurs', choisir(['manque', 'rendu']), choisir(['moitie', 'reste3'])][i % 4]); } },
      { titre: 'Défi\u00a0: comparer des prix', retiens: '1,05 € est plus cher que 95 centimes : 1 €, c’est déjà 100 centimes.', icone: 'confiture', nb: 4, memo: 5, tire: function (i) { return exCompare(i > 1); } }
    ]
  };
  var GRANDS = [
    { titre: 'Les prix à virgule', retiens: '3,05 €, c’est 3 euros et 5 centimes. 3,50 €, c’est 3 euros et 50 centimes.', icone: 'p50', tire: exVirgule },
    { titre: 'Payer avec les centimes', retiens: 'Pour payer 4,70 €, fais d’abord les 4 euros, puis les 70 centimes.', icone: 'pain', tire: exPayeVirgule },
    { titre: 'Calculer à la caisse', retiens: 'Les euros avec les euros, les centimes avec les centimes. 100 centimes font 1 euro.', icone: 'jus', tire: exCaisse },
    { titre: 'Rendre sur 5, 10 ou 20 €', retiens: 'Va d’abord jusqu’à l’euro juste, puis jusqu’au billet donné.', icone: 'b10', tire: exRendsVirgule },
    { titre: 'Plusieurs articles', retiens: '4 fois 2,50 €, c’est 4 fois 2 euros et 4 fois 50 centimes : 10 €.', icone: 'miel', tire: exPlusieurs },
    { titre: 'Le prix au kilo', retiens: '500 grammes, c’est la moitié d’un kilo : on paie la moitié du prix.', icone: 'tomate', tire: exKilo },
    { titre: 'Tenir son budget', retiens: 'Calcule d’abord le total des achats, puis compare avec ce que tu as.', icone: 'tirelire', tire: exBudget },
    { titre: 'La meilleure affaire', retiens: 'Pour comparer deux lots, cherche le prix d’un seul article.', icone: 'oeuf', tire: exLots },
    { titre: 'Les soldes', retiens: '10 %, c’est un dixième. 25 %, c’est un quart. 50 %, c’est la moitié.', icone: 'gateau', tire: exSoldes },
    { titre: 'Les comptes de Marcel', retiens: 'Ce que gagne un marchand, c’est ce qu’il vend moins ce qu’il a payé.', icone: 'cagette', tire: exMarcel },
    // les missions venues avec les six marches ; leur rang est leur case dans la sauvegarde : n'ajouter qu'à la fin
    { titre: 'Les euros', retiens: 'Un billet de 5 euros vaut autant que 5 pièces de 1 euro.', icone: 'b5', tire: function (i) { return i % 2 ? exVaut(i === 1 ? 'plus' : 'moins', EUROS) : exTouche(EUROS); } },
    { titre: 'Quelle bourse ?', retiens: 'Beaucoup de pièces, ce n’est pas toujours beaucoup d’argent : on compte les euros.', icone: 'p100', tire: exBourses },
    { titre: 'Deux achats', retiens: 'Pour payer deux achats, on ajoute les deux prix.', icone: 'pomme', tire: function (i) { return exProbleme(i === 3 ? 'trois' : 'deux', i < 2); } },
    { titre: 'Assez d’argent ?', retiens: 'Pour savoir ce qui manque, compte en avançant, de ton argent jusqu’au prix.', icone: 'p200', tire: function (i) { return exProbleme(i % 2 ? 'manque' : 'reste1', i < 2 || i === 3); } },
    { titre: 'Fois et partage', retiens: '6 fois 7 €, c’est 42 €. Et 42 € pour 6 articles, c’est 7 € chacun.', icone: 'fromage', tire: function (i) { return exProbleme(i % 2 ? 'parts' : 'fois'); } },
    { titre: 'En deux calculs', retiens: 'Cherche d’abord le prix des articles pareils. Ensuite, le reste.', icone: 'confiture', tire: function (i) { return exProbleme(i % 2 ? 'foisreste' : 'foisautre', i < 2); } },
    { titre: 'Jusqu’à l’euro juste', retiens: 'De 3,40 € à 4 €, il y a 60 centimes : 40 et 60 font 100.', icone: 'p100', tire: exComplement },
    { titre: 'À peu près combien ?', retiens: '4,95 €, c’est presque 5 €. Un calcul rapide dit si le total est possible.', icone: 'miel', tire: exApeupres },
    { titre: 'Le ticket de caisse', retiens: 'D’abord le total des achats, puis ce qu’on te rend.', icone: 'b20', tire: exTicket },
    { titre: 'Deux fois, trois fois plus', retiens: 'Deux fois plus d’articles pareils, c’est deux fois plus cher.', icone: 'biscuit', tire: function (i) { return exProportion(i, false); } },
    { titre: 'Passer par un seul', retiens: 'Cherche le prix d’un seul article, puis multiplie.', icone: 'citron', tire: function (i) { return exProportion(i, true); } },
    { titre: 'Partager l’addition', retiens: '10 € pour 4 amis : 2 € chacun, et les 2 € qui restent font 4 fois 50 centimes.', icone: 'b20', tire: exPart }
  ];
  // les six marches : ★ sans lecture, puis une par année d'école ; chaque mission y est désignée par son rang dans la liste des 4 ans (★) ou des 7 ans
  var MARCHES = [[0, 1, 2, 3, 4, 5, 6, 7, 8, 9], [20, 21, 1, 2, 22, 23], [0, 3, 4, 5, 6, 7, 8, 9], [10, 11, 12, 13, 24, 25], [14, 26, 27, 28, 16, 29], [15, 17, 30, 31, 18, 19]];
  function ageDe(m) { return m ? 7 : 4; }
  // la première marche proposée : d'après le niveau du joueur (0 sans joueur), puis la suivante quand elle est finie
  function marche0(age, cran, finie) {
    var m; if (+age === 4 && (!cran && !finie(0) || cran > 0 && (cran < 5 || cran < 6 && !finie(0)))) return 0;
    m = cran >= 10.5 ? 5 : cran >= 9 ? 4 : cran >= 8 ? 3 : cran >= 7 ? 2 : 1; while (m < 5 && finie(m)) m++; return m;
  }
  GRANDS.forEach(function (e) { e.nb = 4; });
  // l'âge où chaque étape de ★ se joue d'habitude (Joueurs.avance s'en sert pour le départ d'un joueur)
  var DES = { 4: [3.2, 3.6, 3.9, 4.2, 4.4, 4.7, 4.9, 5.1, 5.3, 5.5] };
  // à trois ans (cran sous 4) : trois exercices, jamais plus de trois objets au début, deux paniers au lieu de trois
  var PETIT = [function (i) { return exCompte(1, 2 + (i > 0), 3); }, function (i) { return exDonne(1 + (i > 1), 2 + (i > 0)); }, function (i) { return exPlus(1, 5, 2, 2, i % 2 ? 'moins' : 'plus'); }, function () { return exTri('couleur', 4); }];
  function petite(age, k, cran) { return +age === 4 && cran > 0 && cran < 4 && k < PETIT.length; }
  function nombre(age, k, cran) { var nb = etape(age, k).nb; return +age === 4 && cran > 0 && cran < 4 ? Math.min(3, nb) : nb; }
  function etape(age, k) { return k < 10 ? ETAPES[age][k] : GRANDS[k - 10]; }
  [ETAPES[4], ETAPES[7], GRANDS].forEach(function (l) { l.forEach(function (e) { e.retiens = typo(e.retiens); e.titre = typo(e.titre); }); });
  function memo(age, k) { var m = etape(age, k).memo; return m === undefined ? k : m; }
  // i : numéro de l'exercice dans l'étape ; evite : la clé du précédent, pour ne pas reposer le même ; cran : la difficulté du joueur, 0 sans joueur
  function tirer(age, k, i, evite, cran) {
    var e = etape(age, k), petit = petite(age, k, cran), nb = nombre(age, k, cran), ex, garde = 0;
    do { ex = (petit ? PETIT[k] : e.tire)(i % nb); } while (ex.cle === evite && ++garde < 30);
    ex.age = +age; ex.etape = k;
    ex.consigne = typo(ex.consigne); if (ex.succes) ex.succes = typo(ex.succes); if (ex.dit) ex.dit = typo(ex.dit); if (ex.operation) ex.operation = typo(ex.operation);
    return ex;
  }

  /* ───────────── juger une réponse ───────────── */
  // bande, clavier : un nombre ; choix : le rang touché ; monnaie : un tas par plateau ; tri : le rang de la boîte pour chaque pièce
  function verifie(ex, rep) {
    if (ex.mode === 'bande' || ex.mode === 'clavier' || ex.mode === 'choix') return rep === ex.solution;
    if (ex.mode === 'tri') return rep.length === ex.pieces.length && rep.every(function (b, i) { return ex.boites[b] && ex.boites[b].cat === ex.pieces[i].cat; });
    if (!rep || rep.length !== ex.zones) return false;
    if (!contient(ex.bourse, rep.reduce(ajoute, {}))) return false;
    if (ex.t === 'partage') return combien(rep[0]) === combien(rep[1]) && combien(rep[0]) + combien(rep[1]) === ex.total;
    if (ex.t === 'facons') return somme(rep[0]) === ex.cible && somme(rep[1]) === ex.cible && !pareil(rep[0], rep[1]);
    return somme(rep[0]) === ex.cible;
  }

  /* ───────────── l'aide : on montre le calcul ───────────── */
  function suite(vals, unite) {   // 10 + 5 = 15, 15 + 2 = 17…
    var l = [], s = vals[0];
    for (var i = 1; i < vals.length; i++) { l.push(s + ' + ' + vals[i] + ' = <b>' + (s + vals[i]) + '</b>'); s += vals[i]; }
    l.push('En tout : <b>' + s + ' ' + unite + '</b>');
    return l;
  }
  // les phrases « 1 € = 100 centimes » : seulement les prix qu'il faut vraiment changer
  function enCentimes(d) {
    var g = d.filter(function (x) { return x > 100; });
    return '1 € = 100 centimes.' + (g.length ? ' Donc ' + g.map(function (x) { return fmt(x) + ' = ' + mille(x) + ' centimes'; }).join(', ') + '.' : '');
  }
  // essai : 1 à la première erreur (on montre comment chercher), 2 et plus ensuite (on montre aussi une solution)
  function explique(ex, rep, essai) {
    var o = ex.objet && OBJETS[ex.objet], l = [], dit = '', n, a, b, d, u;
    switch (ex.t) {
      case 'compte':
        l = ['Comptons ensemble : il y a <b>' + ex.n + '</b> ' + (ex.n > 1 ? o.des : o.des.replace(/s\b/g, '')) + '.'];
        dit = 'Comptons ensemble.'; break;
      case 'donne':
        n = combien(rep[0]);
        l = ['Tu as donné <b>' + pl(n, 'pièce') + '</b>. Il en faut <b>' + ex.n + '</b>.', n < ex.n ? 'Ajoute encore ' + pl(ex.n - n, 'pièce') + '.' : 'Reprends ' + pl(n - ex.n, 'pièce') + '.'];
        dit = 'Tu as donné ' + pl(n, 'pièce') + '. Il en faut ' + ex.n + '. ' + (n < ex.n ? 'Ajoute encore ' + pl(ex.n - n, 'pièce') + '.' : 'Reprends ' + pl(n - ex.n, 'pièce') + '.'); break;
      case 'plus':
        a = ex.paniers[rep]; b = ex.paniers[ex.solution];
        l = ['Ici, il y en a <b>' + a + '</b>. Là, il y en a <b>' + b + '</b>.', '<b>' + b + '</b>, c’est ' + ex.sens + ' que ' + a + '.'];
        dit = 'Ici, il y en a ' + a + '. Là, il y en a ' + b + '. ' + b + ', c’est ' + ex.sens + ' que ' + a + '.'; break;
      case 'tri':
        a = rep.piece; b = ex.boites[a.cat === ex.boites[0].cat ? 0 : 1];
        l = [ex.critere === 'couleur' ? 'Cette pièce est <b>' + b.mot + '</b>. Elle va dans la tirelire ' + b.mot + '.' : 'Cette pièce est <b>' + b.mot + '</b>. Elle va dans la ' + b.mot + ' tirelire.'];
        if (ex.critere === 'couleur') l.push(a.cat === 'cuivre' ? 'Les pièces de 1, 2 et 5 centimes sont rouges.' : 'Les pièces de 10, 20 et 50 centimes sont jaunes.');
        dit = l.join(' ').replace(/<[^>]+>/g, ''); break;
      case 'un':
        l = [ex.sens > 0 ? ex.n + ' et encore 1, ça fait <b>' + (ex.n + 1) + '</b>.' : ex.n + ', on en enlève 1, il en reste <b>' + (ex.n - 1) + '</b>.', ex.sens > 0 ? 'Le nombre juste après ' + ex.n + ', c’est ' + (ex.n + 1) + '.' : 'Le nombre juste avant ' + ex.n + ', c’est ' + (ex.n - 1) + '.'];
        dit = l[0].replace(/<[^>]+>/g, ''); break;
      case 'partage':
        a = combien(rep[0]); b = combien(rep[1]);
        if (a + b < ex.total) l = ['Il en reste encore <b>' + (ex.total - a - b) + '</b> à donner.', 'Donne tout, pareil pour chacun.'];
        else l = ['<b>' + a + '</b> d’un côté, <b>' + b + '</b> de l’autre : ce n’est pas pareil.', 'Il en faut <b>' + ex.total / 2 + '</b> et <b>' + ex.total / 2 + '</b>.'];
        dit = l.join(' ').replace(/<[^>]+>/g, ''); break;
      case 'touche':
        a = ex.valeurs[rep];
        l = ['Tu as touché ' + nomLe(a) + '.', 'On cherche <b>' + nomLe(ex.v) + '</b>.', jumeau(ex.v) === a ? 'Le nombre est le même : lis bien le mot, « ' + (ex.v < 100 ? 'centime' : 'euro') + ' ».' : 'Regarde le nombre et le mot écrits dessus.']; break;
      case 'vaut':
        d = ex.valeurs.slice().sort(function (x, y) { return x - y; });
        l = [enCentimes(d), 'En centimes : ' + d.map(mille).join(' &lt; '), '<b>' + cap(nomLe(ex.valeurs[ex.solution])) + '</b> vaut le ' + ex.sens + '.']; break;
      case 'total':
        if (ex.unite === 'v') {
          a = ex.pieces.filter(function (x) { return x >= 100; }).map(function (x) { return x / 100; }); b = ex.pieces.filter(function (x) { return x < 100; }); u = b.reduce(function (x, y) { return x + y; }, 0); d = (ex.total - u) / 100;
          l = ['Les euros : ' + a.join(' + ') + ' = ' + d, 'Les centimes : ' + b.join(' + ') + ' = ' + u + (u >= 100 ? ', c’est ' + fmt(u) : ''), d + ' € et ' + (u >= 100 ? fmt(u) : pl(u, 'centime')) + ' = <b>' + fmt(ex.total) + '</b>']; break;
        }
        d = ex.pieces.slice().sort(function (x, y) { return y - x; }).map(function (x) { return ex.unite === 'c' ? x : x / 100; });
        l = ['Commence par les plus grosses :'].concat(suite(d, ex.unite === 'c' ? 'centimes' : '€')); break;
      case 'paye': case 'rends':
        a = somme(rep[0]);
        if (ex.t === 'rends' && essai === 1) {
          u = ex.prix % 100 ? ex.prix + 100 - ex.prix % 100 : ex.paye;
          l = ['Compte en avançant, avec les pièces : pars de <b>' + ecrit(ex.prix) + '</b>, ' + (u < ex.paye ? 'va d’abord jusqu’à ' + ecrit(u) + ', puis jusqu’à ' : 'et va jusqu’à ') + '<b>' + ecrit(ex.paye) + '</b>.',
            a ? 'Sur le plateau : <b>' + ecrit(a) + '</b>. ' + (a < ex.cible ? 'Ce n’est pas assez.' : 'C’est trop.') : 'Le plateau est vide : pose des pièces dessus.'];
          break;
        }
        if (ex.t === 'rends') {
          if (ex.prix % 100) { u = 100 - ex.prix % 100; d = ex.prix + u; l = ['Compte en avançant, du prix jusqu’à ' + ecrit(ex.paye) + ' :', fmt(ex.prix) + ' + ' + fmt(u) + ' = ' + fmt(d)]; if (d < ex.paye) l.push(fmt(d) + ' + ' + fmt(ex.paye - d) + ' = ' + fmt(ex.paye)); }
          else l = [fmt(ex.paye) + ' − ' + fmt(ex.prix) + ' = ?', 'Compte en avançant : ' + fmt(ex.prix) + ' + <b>' + fmt(ex.cible) + '</b> = ' + fmt(ex.paye)];
          l.push('Il faut rendre <b>' + ecrit(ex.cible) + '</b>.');
        }
        l.push(a ? 'Sur le plateau : <b>' + ecrit(a) + '</b>. ' + (a < ex.cible ? 'Il manque ' + ecrit(ex.cible - a) + '.' : 'C’est ' + ecrit(a - ex.cible) + ' de trop.') : 'Le plateau est vide : pose des pièces dessus.');
        if (ex.t === 'paye' && essai === 1) l.push('Commence par ' + nomLe(liste(ex.solution[0])[0]).replace(/(\d+) euros?/, '$1 €') + ', puis complète.');
        else if (ex.t === 'paye') l.push('Par exemple : ' + liste(ex.solution[0]).map(fmt).join(' + ') + ' = <b>' + fmt(ex.cible) + '</b>');
        break;
      case 'facons':
        a = somme(rep[0]); b = somme(rep[1]);
        if (a !== ex.cible || b !== ex.cible) l = [a, b].map(function (s, i) { return 'Plateau ' + (i + 1) + ' : <b>' + (s ? ecrit(s) : 'vide') + '</b>. ' + (s === ex.cible ? 'C’est bon !' : s < ex.cible ? 'Il manque ' + ecrit(ex.cible - s) + '.' : ecrit(s - ex.cible) + ' de trop.'); });
        else l = ['Les deux plateaux ont les mêmes pièces.', essai === 1 ? 'Sur un plateau, enlève une pièce ou un billet, et remplace-le par d’autres qui valent autant ensemble.' : 'Change un plateau. Par exemple : ' + liste(ex.solution[pareil(rep[0], ex.solution[0]) ? 1 : 0]).map(fmt).join(' + ')];
        break;
      case 'compare':
        d = ex.prix.slice().sort(function (x, y) { return x - y; });
        l = [enCentimes(d), 'En centimes : ' + d.map(mille).join(' &lt; '), '<b>' + cap(OBJETS[ex.objets[ex.solution]].le) + '</b> est le ' + ex.sens + ' cher.']; break;
      case 'bourses':
        l = ex.bourses.map(function (t, k) { return 'Bourse ' + (k + 1) + ' : ' + t.map(function (v) { return v / 100; }).join(' + ') + ' = ' + (k === ex.solution ? '<b>' + ex.prix[k] / 100 + ' €</b>' : ex.prix[k] / 100 + ' €'); });
        l.push('On compte les euros, pas les pièces.'); break;
      case 'apeupres':
        l = ex.etals.map(function (e, k) { return fmt(e.prix) + ', c’est à peu près ' + ex.arrondis[k] + ' €.'; });
        l.push(ex.arrondis.join(' + ') + ' = <b>' + ex.prix[ex.solution] / 100 + '</b>', 'Le vrai total : ' + fmt(ex.vrai)); break;
      case 'addition':
        a = ex.a; b = ex.b; d = a - a % 10 + b - b % 10; u = a % 10 + b % 10;
        l = ['Les dizaines : ' + (a - a % 10) + ' + ' + (b - b % 10) + ' = ' + d, 'Les unités : ' + a % 10 + ' + ' + b % 10 + ' = ' + u, d + ' + ' + u + ' = <b>' + (a + b) + '</b>']; break;
      case 'soustraction':
        a = ex.a; b = ex.b; d = b - b % 10;
        l = ['Enlève d’abord les dizaines : ' + a + ' − ' + d + ' = ' + (a - d), 'Puis les unités : ' + (a - d) + ' − ' + b % 10 + ' = <b>' + (a - b) + '</b>', 'Vérifie : ' + (a - b) + ' + ' + b + ' = ' + a]; break;
      case 'double':
        n = ex.n; d = n - n % 10; u = n % 10;
        l = d && u ? ['Le double de ' + d + ' : ' + d + ' + ' + d + ' = ' + 2 * d, 'Le double de ' + u + ' : ' + u + ' + ' + u + ' = ' + 2 * u, 2 * d + ' + ' + 2 * u + ' = <b>' + 2 * n + '</b>'] : ['Le double de ' + n + ', c’est ' + n + ' + ' + n + '.', n + ' + ' + n + ' = <b>' + 2 * n + '</b>']; break;
      case 'moitie':
        n = ex.n; d = n - n % 10; u = n % 10;
        if ((d / 10) % 2) { d -= 10; u += 10; }
        l = d && u ? ['Coupe ' + n + ' en deux morceaux : ' + d + ' + ' + u, 'La moitié de ' + d + ' : ' + d / 2 + '. La moitié de ' + u + ' : ' + u / 2 + '.', d / 2 + ' + ' + u / 2 + ' = <b>' + n / 2 + '</b>'] : ['La moitié de ' + n + ' : <b>' + n / 2 + '</b>'];
        l.push('Vérifie : ' + n / 2 + ' + ' + n / 2 + ' = ' + n); break;
      case 'lots':
        l = ex.tailles.map(function (n, k) { return fmt(ex.prix[k]) + ' ÷ ' + n + ' = ' + (k === ex.solution ? '<b>' + fmt(ex.unitaires[k]) + '</b>' : fmt(ex.unitaires[k])) + ' pour ' + OBJETS[ex.objet].un; });
        l.unshift('Cherche le prix d’un seul article :'); break;
      case 'prix':
        l = ex.calcul.concat(['Réponse : <b>' + (ex.unite === 'v' || ex.unite === 'c' ? fmt(ex.solution) : ex.solution + (ex.unite === '%' ? ' %' : '')) + '</b>']); break;
      case 'probleme':
        l = ex.calcul.concat(['Réponse : <b>' + ex.solution + ' €</b>']); break;
    }
    return { lignes: l.map(typo), dit: typo(dit) };
  }

  return { PIECES: PIECES, BILLETS: BILLETS, OBJETS: OBJETS, GAMME: GAMME, ETAPES: ETAPES, GRANDS: GRANDS, MARCHES: MARCHES, ageDe: ageDe, marche0: marche0, DES: DES, KILO: KILO, etape: etape, nombre: nombre, eu: eu, memo: memo, typo: typo, metal: metal, fmt: fmt, ecrit: ecrit, parle: parle, nomDe: nomDe, nomLe: nomLe,
    somme: somme, combien: combien, contient: contient, pareil: pareil, ajoute: ajoute, liste: liste, toutes: toutes, faire: faire,
    tirer: tirer, verifie: verifie, explique: explique, graine: graine };
});
