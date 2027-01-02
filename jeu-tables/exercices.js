// L'école des petits sorciers : les étapes, le tirage des exercices et la mémoire des tables (répétition espacée).
// Aucun dessin ici : ce fichier se charge aussi dans node (node verifier.js recalcule tout ce qu'il tire).
(function (racine) {
  'use strict';

  // --- hasard reproductible (une graine donne toujours la même suite) ---
  function alea(graine) {
    var s = graine >>> 0;
    return function () {
      s = (s + 0x6D2B79F5) >>> 0;
      var t = s;
      t = Math.imul(t ^ (t >>> 15), t | 1);
      t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  }
  function entier(r, a, b) { return a + Math.floor(r() * (b - a + 1)); }
  function parmi(r, l) { return l[Math.floor(r() * l.length)]; }
  function melange(r, l) {
    l = l.slice();
    for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; }
    return l;
  }
  // Des réponses à choisir : la bonne, les pièges utiles (oublier d'ajouter, compter les paquets…) et des voisines. Rangées dans l'ordre.
  function choix(r, rep, nb, min, max, pieges) {
    var s = [rep];
    (pieges || []).forEach(function (p) { if (p >= min && p <= max && s.indexOf(p) < 0 && s.length < nb) s.push(p); });
    var autres = [];
    for (var v = min; v <= max; v++) if (s.indexOf(v) < 0) autres.push(v);
    autres.sort(function (a, b) { return Math.abs(a - rep) - Math.abs(b - rep); });
    var proches = melange(r, autres.slice(0, nb - s.length + 2));
    while (s.length < nb && proches.length) s.push(proches.pop());
    return s.sort(function (a, b) { return a - b; });
  }

  var INGREDIENTS = ['champignon', 'etoile', 'cristal', 'baie', 'plume', 'luciole', 'feuille'];

  // --- les exercices de la première marche (★) ---
  function mettre(r, min, max) { var n = entier(r, min, max); return { t: 'mettre', n: n, stock: Math.min(n + entier(r, 2, 3), 9), ing: parmi(r, INGREDIENTS), rep: n }; }
  function combien(r, min, max) { var n = entier(r, min, max); return { t: 'combien', n: n, ing: parmi(r, INGREDIENTS), choix: choix(r, n, 3, 1, 10), rep: n }; }
  function plusun(r, max) { var n = entier(r, 1, max); return { t: 'plusun', n: n, ing: parmi(r, INGREDIENTS), choix: choix(r, n + 1, 3, 1, 10, [n]), rep: n + 1 }; }
  function autant(r, max) {
    var n = entier(r, 2, max || 6), a = parmi(r, INGREDIENTS), b = parmi(r, INGREDIENTS.filter(function (x) { return x !== a; }));
    return { t: 'autant', n: n, modele: a, ing: b, stock: Math.min(n + entier(r, 2, 3), 9), rep: n };
  }
  function paires(r, max) { var p = entier(r, 2, max); return { t: 'paires', p: p, choix: choix(r, 2 * p, 3, 2, 12, [p]), rep: 2 * p }; }
  function double(r, min, max) { var n = entier(r, min, max); return { t: 'double', n: n, choix: choix(r, 2 * n, 3, 1, 10, [n]), rep: 2 * n }; }
  function sauts(r, liste) {
    var max = parmi(r, liste), rep = [];
    for (var v = 2; v <= max; v += 2) rep.push(v);
    return { t: 'sauts', pas: 2, max: max, rep: rep };
  }
  function partage(r, parts, qmax) {
    var p = parmi(r, parts), q = entier(r, 2, p === 2 ? qmax : 3);
    return { t: 'partage', total: p * q, parts: p, choix: choix(r, q, 3, 1, 6, [p]), rep: q };
  }

  // --- les exercices des 7 ans ---
  function groupes(r) { var a = entier(r, 2, 5), b = entier(r, 2, 5); return { t: 'groupes', a: a, b: b, rep: a * b }; }
  function rect(r) {
    var a = entier(r, 2, 5), b = entier(r, 2, 6);
    if (a === b) b = b < 6 ? b + 1 : b - 1;          // jamais carré : on doit distinguer les rangées des colonnes
    return { t: 'rect', a: a, b: b, rep: a * b };
  }
  // a × b : « a fois b », a rangées de b. La table demandée est tantôt devant, tantôt derrière.
  function fois(r, tables, vue, min) {
    var t = parmi(r, tables), o = entier(r, min || 2, 10), devant = r() < 0.5;
    return { t: 'fois', a: devant ? t : o, b: devant ? o : t, vue: !!vue, rep: t * o };
  }
  // pas le 12 : la grande aiguille y montre l'heure pile, 0 minute autant que 60
  function horloge(r) { var k = entier(r, 2, 11); return { t: 'horloge', k: k, rep: 5 * k }; }
  function tourne(r, tables, connu) {
    var a = parmi(r, tables), b = entier(r, 2, 10);
    if (a === b) b = b < 10 ? b + 1 : b - 1;
    if (connu === undefined ? r() < 0.5 : connu) return { t: 'tourne', a: a, b: b, p: a * b, rep: a * b };   // on connaît a × b, on demande b × a
    return { t: 'egal', a: a, b: b, rep: a };                                    // a × b = b × ?
  }
  function trou(r, tables) {
    var a = parmi(r, tables), b = entier(r, 2, 10);
    return { t: 'trou', a: a, p: a * b, pos: entier(r, 1, 2), rep: b };          // pos 2 : a × ? = p ; pos 1 : ? × a = p
  }
  function doigts(r) { var k = entier(r, 1, 10); return { t: 'doigts', k: k, dizaines: k - 1, unites: 10 - k, rep: 9 * k }; }
  function division(r, diviseurs, qmax) {
    var d = parmi(r, diviseurs), q = entier(r, 2, qmax);
    return { t: 'division', total: d * q, parts: d, rep: q };
  }

  // --- les grandes potions (à partir de 9 ans, ou une fois les autres réussies) ---
  function sansZero(r, a, b) { var n; do n = entier(r, a, b); while (n % 10 === 0); return n; }
  function dizaines(r, max) { return { t: 'dizaines', a: entier(r, 2, 9), b: 10 * entier(r, 2, max), rep: 0 }; }        // 6 × 40
  function coupe(r, a, b, min, max) { return { t: 'coupe', a: sansZero(r, a, b), b: entier(r, min, max), rep: 0 }; }      // 34 × 6 : 30 × 6, puis 4 × 6
  function deux(r, max) { var a, b; do { a = entier(r, 12, max); b = entier(r, 11, max); } while (a * b > 999 || a % 10 === 0 || b % 10 === 0); return { t: 'deux', a: a, b: b, rep: 0 }; }   // 24 × 13
  function virgule(r, puissances) { var a; do a = entier(r, 3, 99); while (a % 10 === 0); return { t: 'virgule', d: a, b: parmi(r, puissances), rep: 0 }; }       // d dixièmes : 25 pour 2,5
  function priorite(r, par) { return { t: 'priorite', a: entier(r, 2, 9), b: entier(r, 2, 9), c: entier(r, 2, 9), par: !!par, rep: 0 }; }             // a + b × c, ou (a + b) × c
  function reste(r, qmax, quoi) {      // total = parts × q + s : on demande les parts pleines, ou ce qui reste (jamais zéro)
    var p = entier(r, 3, 9), q = entier(r, 2, qmax), s = entier(r, 1, p - 1);
    return { t: 'reste', total: p * q + s, parts: p, q: q, s: s, quoi: quoi, rep: quoi === 'reste' ? s : q };
  }
  // --- une marche par année d'école (K52) : ce qui manquait, du CP au CM2 ---
  function dbl(r, i) { return { t: 'dbl', n: i < 2 ? entier(r, 3, 10) : parmi(r, [8, 9, 11, 12, 13, 14, 15, 20]), rep: 0 }; }
  function part(r, parts, qmax, moitie) { var p = parmi(r, parts), q = entier(r, 2, Math.min(qmax, Math.floor(30 / p))); return { t: 'part', total: p * q, parts: p, ing: parmi(r, INGREDIENTS), moitie: !!moitie, rep: q }; }
  function paquets(r, tailles, max) { var p = parmi(r, tailles), q = entier(r, 2, Math.min(6, Math.floor(max / p))); return { t: 'paquets', total: p * q, parts: p, ing: parmi(r, INGREDIENTS), rep: q }; }
  function suite(r, pas) { var s = parmi(r, pas), n = entier(r, 3, s === 5 ? 10 : 9); return { t: 'suite', pas: s, n: n, rep: s * (n + 1) }; }      // on voit trois nombres, le dernier est s × n
  function signe(r) {      // le dessin : a fioles de b ; trois écritures, une seule dit ce qu'on voit
    var a = entier(r, 2, 5), b; do b = entier(r, 2, 5); while (b === a || a + b === a * b);
    return { t: 'signe', a: a, b: b, ecrits: melange(r, [[a, '×', b], [a, '+', b], [a + 1, '×', b]]), rep: a * b };
  }
  function usuel(r) { var c = parmi(r, [[2, 15], [2, 25], [2, 30], [2, 35], [2, 40], [2, 45], [2, 50], [3, 25], [4, 25]]); return { t: 'usuel', a: c[0], b: c[1], rep: 0 }; }
  function demi(r) { return { t: 'demi', n: 10 * entier(r, 3, 10), rep: 0 }; }
  function f10(r, puissances) { var b = parmi(r, puissances), a; do a = entier(r, 3, 99); while (a === 10); return { t: 'f10', a: a, b: b, rep: 0 }; }
  function d10(r, puissances) { var b = parmi(r, puissances), q; do q = entier(r, 3, 99); while (q === 10); return { t: 'd10', a: q * b, b: b, rep: q }; }
  function x48(r, i) { var b = i % 2 ? 8 : 4; return { t: 'x48', a: sansZero(r, 11, i < 2 ? 15 : b === 8 ? 25 : 45), b: b, rep: 0 }; }
  function multi(r, liste, min, max) {      // six nombres ; on touche tous les multiples de d (deux, trois ou quatre)
    var d = parmi(r, liste), nb = entier(r, 2, 4), l = [], x;
    while (l.length < nb) { x = d * entier(r, Math.ceil(min / d), Math.floor(max / d)); if (l.indexOf(x) < 0) l.push(x); }
    while (l.length < 6) { x = entier(r, min, max); if (x % d && l.indexOf(x) < 0) l.push(x); }
    return { t: 'multi', d: d, l: melange(r, l), rep: l.filter(function (v) { return v % d === 0; }).sort(function (a, b) { return a - b; }) };
  }
  function grandiv(r, i) { var d = entier(r, 2, i < 2 ? 4 : 9), q = sansZero(r, i < 2 ? 12 : 13, i < 2 ? 29 : 99); return { t: 'grandiv', total: d * q, parts: d, rep: q }; }
  function ruse(r, par) { var b = parmi(r, par), a; do a = entier(r, 12, b === 25 ? 48 : 88); while (a % 10 === 0 || b === 25 && a % 4 || (b === 5 || b === 50 || b === 0.5) && a % 2); return { t: 'ruse', a: a, b: b, virg: par.indexOf(0.1) >= 0, rep: 0 }; }
  function dfois(r, i) { return { t: 'dfois', d: sansZero(r, 11, i < 2 ? 39 : 98), b: entier(r, 2, i < 2 ? 4 : 9), virg: true, rep: 0 }; }
  function ddiv(r, i) { var p = i < 2 ? 2 : parmi(r, [2, 4, 5]), n; do n = entier(r, p + 1, i < 2 ? 15 : 45); while (n % p === 0); return { t: 'ddiv', total: n, parts: p, virg: true, rep: Math.round(100 * n / p) / 100 }; }
  // les petites histoires. g : ce qu'il faut comprendre ; h : laquelle des histoires de ce genre (les phrases sont dans jeu.js)
  function pb(r, g, tables, qmax) {
    var a = entier(r, 2, qmax), b = parmi(r, tables), o = { t: 'pb', g: g, h: entier(r, 0, 2) % (g === 'fois' ? 3 : g === 'parts' || g === 'groupe' || g === 'deux' ? 2 : 1), rep: 0 }, s;
    if (g === 'fois' || g === 'plus') { o.a = a; o.b = b; o.rep = a * b; }
    else if (g === 'parts' || g === 'groupe' || g === 'moins') { o.total = a * b; o.parts = b; o.rep = a; }
    else if (g === 'deux') { o.a = a; o.b = b; o.c = entier(r, 2, 9); if (o.h) o.c = Math.min(o.c, a * b - 1); o.rep = o.h ? a * b - o.c : a * b + o.c; }
    else if (g === 'prop') { do s = entier(r, 2, 10); while (s === a); o.n = a; o.total = a * b; o.a = s; o.u = b; o.rep = s * b; }
    else { s = entier(r, 1, b - 1); o.total = a * b + s; o.parts = b; o.q = a; o.s = s; o.rep = g === 'tous' ? a + 1 : g === 'pleins' ? a : s; }      // le reste : une barque de plus, des potions entières, ou ce qui reste dehors
    return o;
  }
  function net(ex) {
    if (/^(dizaines|coupe|deux|usuel|f10|x48)$/.test(ex.t)) ex.rep = ex.a * ex.b;
    if (ex.t === 'virgule') ex.rep = ex.d * ex.b / 10;
    if (ex.t === 'priorite') ex.rep = ex.par ? (ex.a + ex.b) * ex.c : ex.a + ex.b * ex.c;
    if (ex.t === 'dbl') ex.rep = 2 * ex.n;
    if (ex.t === 'demi') ex.rep = ex.n / 2;
    if (ex.t === 'ruse') ex.rep = Math.round(10 * ex.a * ex.b) / 10;
    if (ex.t === 'dfois') ex.rep = ex.d * ex.b / 10;
    return ex;
  }

  // des : l'âge où l'étape s'apprend d'habitude (Joueurs.avance ouvre d'avance celles d'un an plus tôt) ; savoir : celui de joueurs/calcul.js qui l'ouvre aussi.
  // petit : le tirage quand le cran est sous 4 ans (petits nombres).
  // nb : le nombre d'exercices à réussir du premier coup pour finir l'étape. tire(r, i) : i compte les étoiles déjà gagnées,
  // pour que l'exercice ne durcisse que si l'enfant réussit.
  // memo : la case de l'étape dans la mémoire (mem.fait), pour les étapes qui ont changé de place ; sinon c'est son rang.
  var ETAPES = {
    '4': [
      { titre: 'Compter les ingrédients', court: 'Compter', nb: 4, des: 3.2, petit: function (r, i) { return mettre(r, 1, i < 1 ? 2 : 3); }, tire: function (r, i) { return mettre(r, i < 2 ? 1 : 2, i < 2 ? 3 : 5); } },
      { titre: 'Combien dans le bocal ?', court: 'Combien ?', nb: 4, des: 3.8, petit: function (r, i) { return combien(r, 1, i < 1 ? 3 : 4); }, tire: function (r, i) { return combien(r, i < 2 ? 2 : 4, i < 2 ? 5 : 7); } },
      { titre: 'Encore un !', court: 'Encore un', nb: 4, des: 4.2, petit: function (r, i) { return plusun(r, i < 1 ? 2 : 3); }, tire: function (r, i) { return plusun(r, i < 2 ? 4 : 7); } },
      { titre: 'Autant que', court: 'Autant', nb: 4, des: 4.3, petit: function (r, i) { return autant(r, 3); }, tire: function (r) { return autant(r); } },
      { titre: 'Les chaussettes, deux par deux', court: 'Par deux', nb: 3, des: 4.6, petit: function (r, i) { return paires(r, 3); }, tire: function (r, i) { return paires(r, i < 1 ? 3 : 4); } },
      { titre: 'Les petits doubles', court: 'Doubles', nb: 4, des: 4.8, petit: function (r, i) { return double(r, 1, 3); }, tire: function (r) { return double(r, 1, 3); } },
      { titre: 'Les grands doubles', court: 'Grands doubles', nb: 4, des: 5.2, petit: function (r, i) { return double(r, 1, 4); }, tire: function (r, i) { return double(r, i < 2 ? 2 : 3, i < 2 ? 4 : 5); } },
      { titre: 'Partager pareil', court: 'Partager', nb: 3, des: 5.3, petit: function (r, i) { return partage(r, [2], 3); }, memo: 8, tire: function (r, i) { return partage(r, i < 2 ? [2] : [2, 3], i < 1 ? 3 : 4); } },
      { titre: 'Les nénuphars, de 2 en 2', court: 'De 2 en 2', nb: 3, des: 5.4, petit: function (r, i) { return sauts(r, [4, 6]); }, memo: 7, tire: function (r, i) { return sauts(r, i < 1 ? [6] : [8, 10]); } },
      { titre: 'La grande potion', court: 'Grande potion', nb: 5, des: 5.6, petit: function (r, i) { return [combien(r, 1, 4), plusun(r, 3), double(r, 1, 3), sauts(r, [4, 6]), autant(r, 3)][i % 5]; }, tire: function (r, i) {
        return [function () { return combien(r, 5, 10); }, function () { return plusun(r, 8); }, function () { return double(r, 2, 5); },
          function () { return sauts(r, [10, 12]); }, function () { return partage(r, [2, 3], 5); }, function () { return autant(r); }, function () { return paires(r, 5); }][i % 7]();
      } }
    ],
    '7': [
      { titre: 'Des paquets égaux', court: 'Paquets égaux', nb: 4, des: 6.4, tire: function (r) { return groupes(r); } },
      { titre: 'Le rectangle de cases', court: 'Le rectangle', nb: 3, des: 6.5, tire: function (r) { return rect(r); } },
      { titre: 'Tables de 2 et de 10', court: 'Tables 2 et 10', nb: 5, des: 7.2, savoir: 'fois2', tables: [2, 10], tire: function (r, i) { return fois(r, [2, 10], i < 3); } },
      { titre: 'Table de 5 avec l’horloge', court: 'Table de 5', nb: 5, des: 7.3, savoir: 'fois510', tables: [5], tire: function (r, i) { return i % 2 === 0 ? horloge(r) : fois(r, [5], false); } },
      { titre: 'On tourne le rectangle', court: 'On tourne', nb: 4, des: 7.4, tire: function (r, i) { return tourne(r, [2, 3, 4, 5, 10], i % 2 === 0); } },
      { titre: 'Tables de 3 et de 4', court: 'Tables 3 et 4', nb: 5, des: 7.5, savoir: 'fois34', tables: [3, 4], tire: function (r, i) { return fois(r, [3, 4], i < 2); } },
      { titre: 'Multiplications à trous', court: 'À trous', nb: 5, des: 7.6, tire: function (r, i) { return trou(r, i < 2 ? [2, 5, 10] : [2, 3, 4, 5, 10]); } },
      { titre: 'Premières divisions : partager', court: 'Partager', nb: 5, des: 8, savoir: 'partage', memo: 10, tire: function (r, i) { return i < 3 ? division(r, [2, 3, 4, 5], 6) : division(r, [2, 3, 4, 5, 10], 10); } },
      { titre: 'Défi : les tables de 6, 7 et 8', court: 'Défi : 6, 7, 8', nb: 6, des: 8.3, savoir: 'fois69', memo: 7, tables: [6, 7, 8], tire: function (r, i) { return fois(r, [6, 7, 8], i < 2); } },
      { titre: 'Défi : la table de 9 avec les doigts', court: 'Défi : table de 9', nb: 5, des: 8.4, memo: 8, tables: [9], tire: function (r, i) { return i < 3 || i % 2 === 0 ? doigts(r) : fois(r, [9], false); } },
      { titre: 'Défi : les tables de 6 à 9 mélangées', court: 'Défi : de 6 à 9', nb: 6, des: 8.5, memo: 9, tire: function (r, i) { return i % 3 === 2 ? trou(r, [6, 7, 8, 9]) : fois(r, [6, 7, 8, 9], false, 3); } },
      { titre: 'Le grand grimoire', court: 'Grand grimoire', nb: 7, des: 8.9, tire: function (r, i) {
        return [function () { return fois(r, [3, 4, 6], false, 3); }, function () { return trou(r, [2, 3, 4, 5, 6, 7, 8, 9]); }, function () { return fois(r, [7, 8, 9], false, 3); },
          function () { return division(r, [2, 3, 4, 5, 6, 7, 8, 9], 10); }, function () { return tourne(r, [6, 7, 8, 9]); }][i % 5]();
      } },
      { titre: 'Des dizaines : 6 × 40', court: '6 × 40', nb: 5, des: 8.5, tire: function (r, i) { return dizaines(r, i < 2 ? 5 : 9); } },
      { titre: 'Les tables de 11 et de 12', court: 'Tables 11 et 12', nb: 5, des: 8.6, tire: function (r, i) { return coupe(r, 11, 12, 2, i < 2 ? 5 : 9); } },
      { titre: 'Couper le rectangle : 34 × 6', court: '34 × 6', nb: 5, des: 8.7, savoir: 'fois21', tire: function (r, i) { return i < 2 ? coupe(r, 13, 29, 3, 5) : coupe(r, 23, 89, 3, 9); } },
      { titre: 'Partager avec un reste', court: 'Le reste', nb: 6, des: 9.4, tire: function (r, i) { return reste(r, i < 2 ? 5 : 9, i % 2 ? 'reste' : 'parts'); } },
      { titre: 'La virgule se déplace : 2,5 × 10', court: '2,5 × 10', nb: 5, des: 10, savoir: 'foisdec', tire: function (r, i) { return virgule(r, i < 2 ? [10] : [10, 100]); } },
      { titre: 'Deux grands nombres : 24 × 13', court: '24 × 13', nb: 5, des: 10.6, savoir: 'fois22', tire: function (r, i) { return deux(r, i < 2 ? 19 : 45); } },
      { titre: 'D’abord la multiplication : 3 + 4 × 5', court: '3 + 4 × 5', nb: 6, des: 10.8, savoir: 'priorite', tire: function (r, i) { return priorite(r, i > 1 && i % 2); } },
      { titre: 'Le livre des maîtres', court: 'Livre des maîtres', nb: 8, des: 12, tire: function (r, i) {
        return [function () { return deux(r, 45); }, function () { return priorite(r, true); }, function () { return reste(r, 12, 'reste'); }, function () { return coupe(r, 41, 98, 6, 9); },
          function () { return virgule(r, [10, 100]); }, function () { return priorite(r, false); }, function () { return reste(r, 12, 'parts'); }][i % 7]();
      } },
      // à partir d'ici, les étapes ajoutées par K52 : leur rang est aussi leur case dans la mémoire, on n'en change jamais l'ordre (celui de la carte est dans MARCHES)
      { titre: 'Les doubles, avec des boîtes de dix', court: 'Les doubles', nb: 4, des: 6, tire: function (r, i) { return dbl(r, i); } },
      { titre: 'La moitié', court: 'La moitié', nb: 4, des: 6.1, tire: function (r, i) { return part(r, [2], i < 2 ? 5 : 10, true); } },
      { titre: 'De 5 en 5, de 10 en 10', court: 'De 5 en 5', nb: 4, des: 6.2, tire: function (r, i) { return suite(r, i < 2 ? [5, 10] : [2, 5, 10]); } },
      { titre: 'Pareil pour chacun', court: 'Pareil pour chacun', nb: 4, des: 6.6, tire: function (r, i) { return part(r, i < 2 ? [2, 3] : [3, 4, 5], i < 2 ? 4 : 6); } },
      { titre: 'Combien de bocaux ?', court: 'Combien de bocaux ?', nb: 4, des: 6.8, tire: function (r, i) { return paquets(r, i < 2 ? [2, 5] : [2, 3, 4, 5, 10], i < 2 ? 20 : 30); } },
      { titre: 'Le signe × dit un dessin', court: 'Le signe ×', nb: 4, des: 7, tire: function (r) { return signe(r); } },
      { titre: 'Doubles, moitiés, et le nombre 25', court: 'Doubles et moitiés', nb: 5, des: 7.7, tire: function (r, i) { return i % 2 ? demi(r) : usuel(r); } },
      { titre: 'Dix fois plus : 34 × 10', court: '34 × 10', nb: 4, des: 7.7, tire: function (r) { return f10(r, [10]); } },
      { titre: 'Couper en deux : 13 × 7', court: '13 × 7', nb: 5, des: 7.8, tire: function (r, i) { return coupe(r, 11, i < 2 ? 14 : 19, 2, i < 2 ? 5 : 9); } },
      { titre: 'Petites histoires de sorciers', court: 'Petites histoires', nb: 6, des: 7.9, tire: function (r, i) { return pb(r, ['fois', 'parts', 'groupe'][i % 3], [2, 3, 4, 5, 10], i < 3 ? 5 : 9); } },
      { titre: 'Dix fois, cent fois plus', court: '× 10 et × 100', nb: 5, des: 8.1, tire: function (r, i) { return f10(r, i < 1 ? [10] : i < 3 ? [100] : [10, 100]); } },
      { titre: 'Fois 4, fois 8 : doubler encore', court: '× 4 et × 8', nb: 5, des: 8.2, tire: function (r, i) { return x48(r, i); } },
      { titre: 'Fois plus, fois moins', court: 'Fois plus, fois moins', nb: 5, des: 8.7, tire: function (r, i) { return pb(r, i % 2 ? 'moins' : 'plus', i < 2 ? [2, 3, 4, 5] : [3, 4, 5, 6, 7, 8], i < 2 ? 6 : 9); } },
      { titre: 'Une histoire en deux calculs', court: 'En deux calculs', nb: 5, des: 8.8, tire: function (r, i) { return pb(r, 'deux', i < 2 ? [2, 3, 5] : [3, 4, 5, 6, 7, 8], i < 2 ? 5 : 9); } },
      { titre: 'Les tables, en tous sens', court: 'En tous sens', nb: 6, des: 9, tire: function (r, i) { return i % 3 === 0 ? fois(r, [6, 7, 8, 9], false, 3) : i % 3 === 1 ? trou(r, [6, 7, 8, 9]) : division(r, [6, 7, 8, 9], 10); } },
      { titre: 'Par 10, par 100, par 1\u00a0000', court: 'Par 10, 100, 1\u00a0000', nb: 6, des: 9.1, tire: function (r, i) { var l = i < 2 ? [10, 100] : [10, 100, 1000]; return i % 2 ? d10(r, l) : f10(r, l); } },
      { titre: 'Trouver les multiples', court: 'Les multiples', nb: 5, des: 9.3, tire: function (r, i) { return i < 2 ? multi(r, [2, 5, 10], 12, 99) : multi(r, [3, 4, 6, 7, 8, 9], 12, 90); } },
      { titre: 'Que faire du reste ?', court: 'Que faire du reste ?', nb: 6, des: 9.5, tire: function (r, i) { return pb(r, ['tous', 'pleins', 'dehors'][i % 3], [3, 4, 5, 6, 7, 8], i < 3 ? 6 : 9); } },
      { titre: 'Partager un grand nombre : 96 ÷ 4', court: '96 ÷ 4', nb: 5, des: 9.6, tire: function (r, i) { return grandiv(r, i); } },
      { titre: 'Fois 5, fois 9, fois 11 : des ruses', court: '× 5, × 9, × 11', nb: 6, des: 9.8, tire: function (r, i) { return ruse(r, [[5], [9], [11]][i % 3]); } },
      { titre: 'Divisible par 3, divisible par 9', court: 'Par 3 et par 9', nb: 5, des: 10.5, tire: function (r, i) { return multi(r, i % 2 ? [9] : [3], i < 2 ? 30 : 101, i < 2 ? 150 : 600); } },
      { titre: 'Fois 0,5, fois 0,1, fois 25', court: '× 0,5 et × 0,1', nb: 6, des: 11, tire: function (r, i) { return ruse(r, [[0.5, 0.1], [0.1], [25, 50, 0.1]][i % 3]); } },
      { titre: 'Un nombre à virgule : 2,4 × 3', court: '2,4 × 3', nb: 5, des: 11.2, tire: function (r, i) { return dfois(r, i); } },
      { titre: 'La division à virgule : 7 ÷ 2', court: '7 ÷ 2', nb: 5, des: 11.4, tire: function (r, i) { return ddiv(r, i); } },
      { titre: 'Pour 3 potions, pour 5 potions', court: 'Pour 5 potions', nb: 5, des: 11.6, tire: function (r, i) { return pb(r, 'prop', i < 2 ? [2, 3, 4, 5] : [3, 4, 6, 7, 8, 9], i < 2 ? 5 : 9); } }
    ]
  };

  // Les six marches : ★ (les dix petites potions), puis une par année d'école, du CP au CM2. Chaque liste donne les étapes dans l'ordre de la carte. Tout est ouvert.
  var MARCHES = [[0, 1, 2, 3, 4, 5, 6, 7, 8, 9], [20, 21, 22, 0, 1, 23, 24], [25, 2, 3, 4, 5, 6, 26, 27, 28, 29], [7, 30, 31, 8, 9, 10, 12, 13, 14, 32, 33, 11], [34, 35, 36, 15, 37, 38, 39, 16], [40, 17, 18, 41, 42, 43, 44, 19]];
  function ageDe(m) { return m ? '7' : '4'; }
  function marcheDe(age, k) { if (String(age) === '4') return 0; for (var m = 1; m < 6; m++) if (MARCHES[m].indexOf(k) >= 0) return m; return 1; }
  // la première marche proposée : d'après le niveau du joueur (rien sans joueur), puis la suivante quand elle est finie
  function marche0(age, cran, finie) {
    var m; if (String(age) === '4' && (!cran && !finie(0) || cran > 0 && (cran < 5 || cran < 6 && !finie(0)))) return 0;
    m = cran >= 10.5 ? 5 : cran >= 9 ? 4 : cran >= 8 ? 3 : cran >= 7 ? 2 : 1; while (m < 5 && finie(m)) m++; return m;
  }

  function memo(age, i) { var m = ETAPES[age][i].memo; return m === undefined ? i : m; }
  function cle(ex) { return ex ? [ex.t, ex.n, ex.a, ex.b, ex.k, ex.p, ex.max, ex.total, ex.parts, ex.pos, ex.c, ex.d, ex.par, ex.quoi, ex.pas, ex.g, ex.h, ex.l].join('|') : ''; }
  // cran : la difficulté du joueur (Joueurs.difficulte), ou rien. Sous 4 ans, petits nombres, deux réponses au lieu de trois, étapes plus courtes ;
  // un an après l'âge habituel de l'étape, on commence tout de suite par ses exercices les plus durs.
  function petit(e, cran) { return !!e.petit && typeof cran === 'number' && cran < 4; }
  function but(age, etape, cran) { var e = ETAPES[age][etape]; return petit(e, cran) ? 3 : e.nb; }
  // Un exercice de l'étape, différent du précédent.
  function tirer(age, etape, r, i, precedent, cran) {
    var e = ETAPES[age][etape], p = petit(e, cran), ex, essais = 0; i = i || 0;
    if (typeof cran === 'number' && cran >= e.des + 1) i += 2;
    do { ex = net((p ? e.petit : e.tire)(r, i)); essais++; } while (cle(ex) === cle(precedent) && essais < 30);
    if (p && ex.choix) { var faux = ex.choix.filter(function (x) { return x !== ex.rep; }); ex.choix = [ex.rep, parmi(r, faux)].sort(function (a, b) { return a - b; }); }
    return ex;
  }

  // --- la mémoire des tables : chaque produit (a × b, a ≤ b, de 2 à 10) a une boîte de 0 (jamais vu) à 5 (su par cœur) ---
  var BOITE_MAX = 5;
  function nomFait(a, b) { return Math.min(a, b) + 'x' + Math.max(a, b); }
  function faits(tables) {
    var l = [];
    for (var a = 2; a <= 10; a++) for (var b = a; b <= 10; b++) if (tables.indexOf(a) >= 0 || tables.indexOf(b) >= 0) l.push(nomFait(a, b));
    return l;
  }
  // Les tables ouvertes à l'entraînement : celles des étapes déjà réussies (au moins 2, 5 et 10).
  function tablesOuvertes(fait, m) {      // m : la marche où l'on joue ; les tables des marches d'avant y sont toutes
    var t = [2, 5, 10];
    ETAPES['7'].forEach(function (e, i) { if (e.tables && (marcheDe('7', i) < (m || 1) || fait && fait[memo('7', i)])) e.tables.forEach(function (x) { if (t.indexOf(x) < 0) t.push(x); }); });
    return t.sort(function (a, b) { return a - b; });
  }
  var POIDS = [4, 9, 5, 2.5, 1, 0.4];   // boîte 1 : vu mais pas su (ou raté), c'est lui qui revient le plus
  function poids(m, nom, tour) {
    var f = m[nom], p = POIDS[f ? f.b : 0];
    if (f && f.r) p *= 1 + Math.min(f.r, 3) * 0.5;           // raté récemment : encore plus souvent
    if (f && tour - f.v < 3) p = 0;                             // mais jamais deux fois de suite : il attend trois questions
    return p;
  }
  function choisirFait(m, tables, r, tour) {
    var l = faits(tables), total = 0, i;
    var p = l.map(function (n) { var x = poids(m, n, tour); total += x; return x; });
    if (!total) return l[Math.floor(r() * l.length)];
    var x = r() * total;
    for (i = 0; i < l.length; i++) { x -= p[i]; if (x <= 0) return l[i]; }
    return l[l.length - 1];
  }
  // juste du premier coup : une boîte de plus ; raté : retour à la boîte 1 et un cran de « à revoir ».
  function noterFait(m, nom, ok, tour) {
    var f = m[nom] || (m[nom] = { b: 0, r: 0, v: 0 });
    if (ok) { f.b = Math.min(BOITE_MAX, Math.max(f.b, 1) + 1); f.r = Math.max(0, f.r - 1); } else { f.b = 1; f.r = Math.min(3, f.r + 1); }
    f.v = tour;
    return f;
  }
  function questionFait(nom, r) {
    var p = nom.split('x').map(Number), devant = r() < 0.5;
    return { t: 'fois', a: devant ? p[0] : p[1], b: devant ? p[1] : p[0], vue: false, rep: p[0] * p[1], fait: nom };
  }

  var Tables = { alea: alea, melange: melange, entier: entier, ETAPES: ETAPES, memo: memo, INGREDIENTS: INGREDIENTS, tirer: tirer, cle: cle, but: but, MARCHES: MARCHES, ageDe: ageDe, marcheDe: marcheDe, marche0: marche0,
    BOITE_MAX: BOITE_MAX, nomFait: nomFait, faits: faits, tablesOuvertes: tablesOuvertes, choisirFait: choisirFait, noterFait: noterFait, questionFait: questionFait, poids: poids };
  if (typeof module !== 'undefined' && module.exports) module.exports = Tables; else racine.Tables = Tables;
})(typeof window !== 'undefined' ? window : this);
