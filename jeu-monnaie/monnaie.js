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
    return String(s).replace(/ ([?!;:»])/g, NB + '$1').replace(/« /g, '«' + NB).replace(/(\d) (€|centimes?|euros?|pièces?)(?![a-zà-ÿ])/g, '$1' + NB + '$2');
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
  function exTouche() {
    var v = choisir(TOUT), ch = [v], j = jumeau(v);
    if (j) ch.push(j);
    melange(TOUT).forEach(function (x) { if (ch.length < 4 && ch.indexOf(x) < 0) ch.push(x); });
    ch = melange(ch);
    return { t: 'touche', mode: 'choix', valeurs: ch, v: v, solution: ch.indexOf(v), cle: 'touche' + v,
      consigne: 'Touche ' + nomLe(v) + '.', succes: 'Oui, c’est ' + nomLe(v) + '.' };
  }
  function exVaut(sens) {
    var ch, garde = 0;
    do { ch = melange(TOUT).slice(0, 4); } while (++garde < 200 && !(ch.some(function (x) { return x < 100; }) && ch.some(function (x) { return x >= 100; }) && ch.some(function (x) { return jumeau(x) && ch.indexOf(jumeau(x)) >= 0; })));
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
  function exProbleme(genre) {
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
    } else if (genre === 'manque') {
      a = ent(5, 30); b = a + ent(3, 20); g = article(b * 100);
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
  [4, 7].forEach(function (a) { ETAPES[a].forEach(function (e) { e.retiens = typo(e.retiens); }); });
  function memo(age, k) { var m = ETAPES[age][k].memo; return m === undefined ? k : m; }
  // i : numéro de l'exercice dans l'étape ; evite : la clé du précédent, pour ne pas reposer le même
  function tirer(age, etape, i, evite) {
    var e = ETAPES[age][etape], ex, garde = 0;
    do { ex = e.tire(i % e.nb); } while (ex.cle === evite && ++garde < 30);
    ex.age = +age; ex.etape = etape;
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
      case 'probleme':
        l = ex.calcul.concat(['Réponse : <b>' + ex.solution + ' €</b>']); break;
    }
    return { lignes: l.map(typo), dit: typo(dit) };
  }

  return { PIECES: PIECES, BILLETS: BILLETS, OBJETS: OBJETS, GAMME: GAMME, ETAPES: ETAPES, memo: memo, typo: typo, metal: metal, fmt: fmt, ecrit: ecrit, parle: parle, nomDe: nomDe, nomLe: nomLe,
    somme: somme, combien: combien, contient: contient, pareil: pareil, ajoute: ajoute, liste: liste, toutes: toutes, faire: faire,
    tirer: tirer, verifie: verifie, explique: explique, graine: graine };
});
