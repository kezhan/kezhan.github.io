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

  // --- les exercices des 4 ans ---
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
  function net(ex) {
    if (/^(dizaines|coupe|deux)$/.test(ex.t)) ex.rep = ex.a * ex.b;
    if (ex.t === 'virgule') ex.rep = ex.d * ex.b / 10;
    if (ex.t === 'priorite') ex.rep = ex.par ? (ex.a + ex.b) * ex.c : ex.a + ex.b * ex.c;
    return ex;
  }

  // des : l'âge où l'étape s'apprend d'habitude (Joueurs.avance ouvre d'avance celles d'un an plus tôt) ; savoir : celui de joueurs/calcul.js qui l'ouvre aussi.
  // petit : le tirage quand le cran est sous 4 ans (petits nombres). grand : l'étape ne se montre qu'aux grands.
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
      { titre: 'Des paquets égaux', court: 'Paquets égaux', nb: 4, des: 7, tire: function (r) { return groupes(r); } },
      { titre: 'Le rectangle de cases', court: 'Le rectangle', nb: 3, des: 7, tire: function (r) { return rect(r); } },
      { titre: 'Tables de 2 et de 10', court: 'Tables 2 et 10', nb: 5, des: 7.2, savoir: 'fois2', tables: [2, 10], tire: function (r, i) { return fois(r, [2, 10], i < 3); } },
      { titre: 'Table de 5 avec l’horloge', court: 'Table de 5', nb: 5, des: 7.4, savoir: 'fois510', tables: [5], tire: function (r, i) { return i % 2 === 0 ? horloge(r) : fois(r, [5], false); } },
      { titre: 'On tourne le rectangle', court: 'On tourne', nb: 4, des: 7.5, tire: function (r, i) { return tourne(r, [2, 3, 4, 5, 10], i % 2 === 0); } },
      { titre: 'Tables de 3 et de 4', court: 'Tables 3 et 4', nb: 5, des: 7.9, savoir: 'fois34', tables: [3, 4], tire: function (r, i) { return fois(r, [3, 4], i < 2); } },
      { titre: 'Multiplications à trous', court: 'À trous', nb: 5, des: 8, tire: function (r, i) { return trou(r, i < 2 ? [2, 5, 10] : [2, 3, 4, 5, 10]); } },
      { titre: 'Premières divisions : partager', court: 'Partager', nb: 5, des: 8.3, savoir: 'partage', memo: 10, tire: function (r, i) { return i < 3 ? division(r, [2, 3, 4, 5], 6) : division(r, [2, 3, 4, 5, 10], 10); } },
      { titre: 'Défi : les tables de 6, 7 et 8', court: 'Défi : 6, 7, 8', nb: 6, des: 8.6, savoir: 'fois69', memo: 7, tables: [6, 7, 8], tire: function (r, i) { return fois(r, [6, 7, 8], i < 2); } },
      { titre: 'Défi : la table de 9 avec les doigts', court: 'Défi : table de 9', nb: 5, des: 8.7, memo: 8, tables: [9], tire: function (r, i) { return i < 3 || i % 2 === 0 ? doigts(r) : fois(r, [9], false); } },
      { titre: 'Défi : les tables de 6 à 9 mélangées', court: 'Défi : de 6 à 9', nb: 6, des: 8.8, memo: 9, tire: function (r, i) { return i % 3 === 2 ? trou(r, [6, 7, 8, 9]) : fois(r, [6, 7, 8, 9], false, 3); } },
      { titre: 'Le grand grimoire', court: 'Grand grimoire', nb: 7, des: 9, tire: function (r, i) {
        return [function () { return fois(r, [3, 4, 6], false, 3); }, function () { return trou(r, [2, 3, 4, 5, 6, 7, 8, 9]); }, function () { return fois(r, [7, 8, 9], false, 3); },
          function () { return division(r, [2, 3, 4, 5, 6, 7, 8, 9], 10); }, function () { return tourne(r, [6, 7, 8, 9]); }][i % 5]();
      } },
      { titre: 'Des dizaines : 6 × 40', court: '6 × 40', nb: 5, des: 9.1, grand: true, tire: function (r, i) { return dizaines(r, i < 2 ? 5 : 9); } },
      { titre: 'Les tables de 11 et de 12', court: 'Tables 11 et 12', nb: 5, des: 9.3, grand: true, tire: function (r, i) { return coupe(r, 11, 12, 2, i < 2 ? 5 : 9); } },
      { titre: 'Couper le rectangle : 34 × 6', court: '34 × 6', nb: 5, des: 9.6, savoir: 'fois21', grand: true, tire: function (r, i) { return i < 2 ? coupe(r, 13, 29, 3, 5) : coupe(r, 23, 89, 3, 9); } },
      { titre: 'Partager avec un reste', court: 'Le reste', nb: 6, des: 10, grand: true, tire: function (r, i) { return reste(r, i < 2 ? 5 : 9, i % 2 ? 'reste' : 'parts'); } },
      { titre: 'La virgule se déplace : 2,5 × 10', court: '2,5 × 10', nb: 5, des: 10.5, savoir: 'foisdec', grand: true, tire: function (r, i) { return virgule(r, i < 2 ? [10] : [10, 100]); } },
      { titre: 'Deux grands nombres : 24 × 13', court: '24 × 13', nb: 5, des: 10.8, savoir: 'fois22', grand: true, tire: function (r, i) { return deux(r, i < 2 ? 19 : 45); } },
      { titre: 'D’abord la multiplication : 3 + 4 × 5', court: '3 + 4 × 5', nb: 6, des: 11.2, savoir: 'priorite', grand: true, tire: function (r, i) { return priorite(r, i > 1 && i % 2); } },
      { titre: 'Le livre des maîtres', court: 'Livre des maîtres', nb: 8, des: 12, grand: true, tire: function (r, i) {
        return [function () { return deux(r, 45); }, function () { return priorite(r, true); }, function () { return reste(r, 12, 'reste'); }, function () { return coupe(r, 41, 98, 6, 9); },
          function () { return virgule(r, [10, 100]); }, function () { return priorite(r, false); }, function () { return reste(r, 12, 'parts'); }][i % 7]();
      } }
    ]
  };

  function memo(age, i) { var m = ETAPES[age][i].memo; return m === undefined ? i : m; }
  function cle(ex) { return ex ? [ex.t, ex.n, ex.a, ex.b, ex.k, ex.p, ex.max, ex.total, ex.parts, ex.pos, ex.c, ex.d, ex.par, ex.quoi].join('|') : ''; }
  // cran : la difficulté du joueur (Joueurs.difficulte), ou rien. Sous 4 ans, petits nombres, deux réponses au lieu de trois, étapes plus courtes ;
  // un an après l'âge habituel de l'étape, on commence tout de suite par ses exercices les plus durs.
  function petit(e, cran) { return !!e.petit && typeof cran === 'number' && cran < 4; }
  function but(age, etape, cran) { var e = ETAPES[age][etape]; return petit(e, cran) ? 3 : e.nb; }
  function etapes(age, grands) { return ETAPES[age].filter(function (e) { return !e.grand || grands; }); }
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
  function tablesOuvertes(fait, avance) {      // avance : les étapes ouvertes d'avance comptent comme réussies
    var t = [2, 5, 10];
    ETAPES['7'].forEach(function (e, i) { if (e.tables && (i < (avance || 0) || fait && fait[memo('7', i)])) e.tables.forEach(function (x) { if (t.indexOf(x) < 0) t.push(x); }); });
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

  var Tables = { alea: alea, melange: melange, entier: entier, ETAPES: ETAPES, memo: memo, INGREDIENTS: INGREDIENTS, tirer: tirer, cle: cle, but: but, etapes: etapes,
    BOITE_MAX: BOITE_MAX, nomFait: nomFait, faits: faits, tablesOuvertes: tablesOuvertes, choisirFait: choisirFait, noterFait: noterFait, questionFait: questionFait, poids: poids };
  if (typeof module !== 'undefined' && module.exports) module.exports = Tables; else racine.Tables = Tables;
})(typeof window !== 'undefined' ? window : this);
