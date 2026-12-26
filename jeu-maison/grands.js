// La maison des grands, série difficile (9) : huit activités pour tenir une vraie maison.
// Horaires, budget, recettes à changer d'échelle, dates du frigo, lessive, prix, compteurs, puis un grand week-end.
// Mêmes sortes de manches que donnees.js ; tout est tiré au hasard, et verifier.js refait chaque calcul à sa façon.
(function () {
  'use strict';
  var M = typeof window !== 'undefined' && window.Maison ? window.Maison : require('./donnees.js');
  var N = '\u00a0', mele = M.melange;
  function ent(rnd, a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
  function un(t, rnd) { return t[ent(rnd, 0, t.length - 1)]; }
  function tire(t, n, rnd) { return mele(t, rnd).slice(0, n); }
  function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
  function essais(f, bon) { var x, k = 0; do { x = f(); k++; } while (k < 20000 && !bon(x)); return x; }
  function nb(x) { x = Math.round(x * 100) / 100; var p = String(x).split('.'); return p[0].replace(/(\d)(?=(\d{3})+$)/g, '$1' + N) + (p[1] ? ',' + p[1] : ''); }
  function euros(c) { return nb(Math.floor(c / 100)) + (c % 100 ? ',' + ('0' + c % 100).slice(-2) : '') + N + '€'; }      // en centimes
  function heure(m) { m = (m + 1440) % 1440; return Math.floor(m / 60) + N + 'h' + N + ('0' + m % 60).slice(-2); }
  function duree(m) { return m < 60 ? m + N + 'min' : heure(m); }
  function u(unite) { return function (x) { return nb(x) + N + unite; }; }
  // des réponses : la bonne, puis des pièges [valeur, pourquoi c'est faux] ; sans doublon ni valeur impossible, quatre au plus
  function rep(rnd, bon, pieges, dire, aide) {
    var vus = [dire(bon)], l = [{ id: 'r0', mot: dire(bon), ok: true }];
    pieges.forEach(function (x) { var v = x.length ? x[0] : x, m; if (l.length > 3 || v <= 0) return; m = dire(v); if (vus.indexOf(m) >= 0) return; vus.push(m); l.push({ id: 'r' + l.length, mot: m, aide: x.length ? x[1] : aide }); });
    return mele(l, rnd);
  }
  function table(titre, tetes, lignes, note) { return { p: 'table', titre: titre, tetes: tetes, rangs: lignes, note: note }; }      // une ligne : [dessin ou null, nom, case, case…]
  function choix(txt, panneau, options, savoir) { return { t: 'choix', txt: txt, savoir: savoir, panneau: panneau, options: options }; }

  /* ───────── 1. l'heure juste ───────── */
  function lever(rnd) {
    var t = [['mains', 'Se laver', 5 * ent(rnd, 2, 3)], ['tshirt', 'S’habiller', 5 * ent(rnd, 1, 3)], ['petitDej', 'Déjeuner', 5 * ent(rnd, 3, 5)], ['partir', 'Le trajet', 5 * ent(rnd, 2, 5)]], s = somme(t.map(function (x) { return x[2]; })), a = 480 + 5 * ent(rnd, 0, 5);
    return choix('Mila doit être à l’école à ' + heure(a) + '. À quelle heure se lève-t-elle, au plus tard ?', table('Le matin de Mila', ['Durée'], t.map(function (x) { return [x[0], x[1], x[2] + N + 'min']; })),
      rep(rnd, a - s, [[a - s + t[3][2], 'Tu as oublié le trajet. Lui aussi prend du temps.'], [a - s + 10, 'Elle serait en retard de dix minutes. Refais l’addition des durées.'], [a - s - 20, 'Elle pourrait dormir vingt minutes de plus !'], a - s - 10], heure, 'Ajoute les quatre durées, puis recule depuis ' + heure(a) + '.'),
      'En tout, ' + duree(s) + '. On part de ' + heure(a) + ' et on recule : ' + heure(a - s) + '.');
  }
  function four(rnd) {
    var p = 5 * ent(rnd, 3, 7), c = 5 * ent(rnd, 7, 12), m = 1140 + 5 * ent(rnd, 0, 5), d = m - p - c;
    return choix('On mange à ' + heure(m) + '. À quelle heure faut-il commencer le gratin ?', table('Le gratin', ['Durée'], [['marmite', 'Préparation', p + N + 'min'], ['frigo', 'Au four', c + N + 'min']].map(function (l, i) { if (i) l[0] = 'reveil'; return l; })),
      rep(rnd, d, [[m - c, 'Et la préparation ? Il faut aussi la compter.'], [m + p + c, 'Là, tu avances. Pour savoir quand commencer, on recule.'], [d + 10, 'Le gratin ne serait pas encore prêt.'], d - 10], heure, 'Le gratin serait prêt trop tôt. Recule de ' + (p + c) + ' minutes, pas plus.'),
      p + ' + ' + c + ' = ' + (p + c) + ' minutes. On recule depuis ' + heure(m) + ' : ' + heure(d) + '.');
  }
  var ACT = [['judo', 'Judo'], ['musique', 'Musique'], ['piscine', 'Piscine'], ['velo', 'Vélo'], ['lecture', 'Lecture']];
  function conflit(rnd) {
    var a = tire(ACT, 4, rnd), l = essais(function () { return a.map(function () { var d = 840 + 15 * ent(rnd, 0, 16); return [d, d + 15 * ent(rnd, 3, 5)]; }); }, function (l) { return paires(l).length === 1; }), k = paires(l)[0], toutes = [], i, j;
    for (i = 0; i < 4; i++) for (j = i + 1; j < 4; j++) if (i !== k[0] || j !== k[1]) toutes.push([i, j]);
    function dit(q) { return a[q[0]][1] + ' et ' + a[q[1]][1].toLowerCase(); }
    var o = tire(toutes, 3, rnd).map(function (q, i) { var x = l[q[0]][0] < l[q[1]][0] ? q : [q[1], q[0]]; return { id: 'p' + i, mot: dit(q), aide: a[x[0]][1] + ' finit à ' + heure(l[x[0]][1]) + ', et ' + a[x[1]][1].toLowerCase() + ' commence à ' + heure(l[x[1]][0]) + ' : c’est possible.' }; });
    return choix('Samedi, deux activités tombent en même temps. Lesquelles ?', table('Samedi', ['Début', 'Fin'], a.map(function (x, i) { return [x[0], x[1], heure(l[i][0]), heure(l[i][1])]; })), mele(o.concat([{ id: 'ok', mot: dit(k), ok: true }]), rnd),
      'Avant de dire oui, on regarde : la première est-elle finie quand la deuxième commence ?');
  }
  function paires(l) { var r = [], i, j; for (i = 0; i < l.length; i++) for (j = i + 1; j < l.length; j++) if (l[i][0] < l[j][1] && l[j][0] < l[i][1]) r.push([i, j]); return r; }
  function apresMidi(rnd) {
    var C = tire([['sacCourses', 'Les courses'], ['machine', 'La lessive'], ['marmite', 'La cuisine'], ['cahier', 'Les devoirs'], ['aspirateur', 'Le ménage'], ['velo', 'Le vélo'], ['plante', 'Les plantes']], 5, rnd), z = [14, 15, 16, 17, 18].map(function (h) { return { id: 'h' + h, mot: h + N + 'h', cap: 1 }; });
    // l'ordre voulu est C[0]…C[4] ; les règles n'en laissent qu'un
    function r(sorte, i, zones, dit, aide) { return { r: sorte, p: C[i][0], z: zones, dit: C[i][1] + ' : ' + dit, aide: C[i][1] + ' : ' + aide }; }
    var regles = rnd() < 0.5 ? [r('dans', 2, ['h16'], 'à 16 h pile.', 'c’est à 16 h, pas à une autre heure.'), r('avant', 0, 'h15', 'avant 15 h.', 'il faut le faire avant 15 h.'), r('avant', 1, 'h16', 'avant 16 h.', 'il faut le faire avant 16 h.'), r('pasDans', 3, ['h18'], 'pas à 18 h.', 'ce n’est pas possible à 18 h.')]
      : [r('dans', 4, ['h18'], 'à 18 h pile.', 'c’est à 18 h, pas à une autre heure.'), r('avant', 1, 'h16', 'avant 16 h.', 'il faut le faire avant 16 h.'), r('pasDans', 1, ['h14'], 'pas à 14 h.', 'ce n’est pas possible à 14 h.'), r('dans', 3, ['h17', 'h18'], '17 h ou 18 h.', 'il faut attendre 17 h.'), r('avant', 0, 'h15', 'avant 15 h.', 'il faut le faire avant 15 h.')];
    return { t: 'depose', forme: 'colonnes', direct: false, txt: 'Une seule chose par heure. Lis toutes les règles : une seule organisation marche !', savoir: 'On place d’abord ce qui ne peut pas bouger. Le reste trouve sa place tout seul.', zones: z,
      pieces: mele(C.map(function (c) { return { id: c[0], img: c[0], mot: c[1] }; }), rnd), regles: [{ r: 'tous', aide: 'Il reste des cartes à placer dans l’après-midi.' }].concat(regles) };
  }

  /* ───────── 2. le budget ───────── */
  var ACHATS = [['livre', 'Un livre'], ['ballon', 'Un ballon'], ['gants', 'Des gants'], ['peinture', 'La peinture'], ['trousse', 'Une trousse'], ['puzzle', 'Un puzzle'], ['bonnet', 'Un bonnet'], ['feutre', 'Un feutre']];
  function reste(rnd) {
    var a = tire(ACHATS, 3, rnd), p = a.map(function () { return 10 * ent(rnd, 15, 95); }), s = somme(p), b = s < 1900 ? 2000 : 5000, r = b - s;
    return choix('Mila a ' + euros(b) + ' et achète ces trois choses. Combien lui reste-t-il ?', table('Les achats', ['Prix'], a.map(function (x, i) { return [x[0], x[1], euros(p[i])]; })),
      rep(rnd, r, [[s, 'Ça, c’est ce qu’elle a dépensé. Que reste-t-il ?'], [r + 100, 'Attention aux retenues : 10 fois 10 centimes font 1 euro.'], [r + p[2], 'Il manque un achat dans ton addition.'], r - 100], euros, 'Refais l’addition des trois prix, puis enlève-la à ' + euros(b) + '.'),
      'Dépensé : ' + euros(s) + '. Il reste ' + euros(b) + ' − ' + euros(s) + ' = ' + euros(r) + '.');
  }
  function epargne(rnd) {
    var parS = ent(rnd, 3, 6), deja = ent(rnd, 4, 15), sem = ent(rnd, 4, 9), prix = deja + parS * sem - (rnd() < 0.5 ? ent(rnd, 1, parS - 1) : 0), manque = prix - deja;
    return choix('Noé veut un jeu à ' + prix + ' €. Il a ' + deja + ' € et garde ' + parS + ' € par semaine. Combien de semaines faut-il ?', { p: 'image', img: 'console', mot: 'Le jeu : ' + prix + N + '€' },
      rep(rnd, sem, [[sem - 1, 'Après ' + (sem - 1) + ' semaines, il a ' + (deja + parS * (sem - 1)) + ' €. Il en manque encore un peu.'], [Math.ceil(prix / parS), 'Il a déjà ' + deja + ' € : enlève-les d’abord du prix.'], [sem + 1, 'Il aurait déjà assez une semaine plus tôt.'], sem + 2], u('semaines'), 'Il manque ' + manque + ' €. Compte de ' + parS + ' en ' + parS + '.'),
      'Il manque ' + manque + ' €. En ' + sem + ' semaines, il garde ' + parS * sem + ' € : ' + (parS * sem === manque ? 'juste assez.' : 'assez, et il reste ' + (parS * sem - manque) + ' €.'));
  }
  function mois(rnd) {
    var g = 100 * ent(rnd, 24, 32), l = [['maison', 'Le loyer', 10 * ent(rnd, 85, 110)], ['sacCourses', 'La nourriture', 10 * ent(rnd, 50, 70)], ['voiture', 'La voiture', 10 * ent(rnd, 15, 30)], ['ampoule', 'L’énergie', 10 * ent(rnd, 12, 20)]], s = somme(l.map(function (x) { return x[2]; })), r = g - s;
    return choix('Une famille gagne ' + nb(g) + ' € par mois. Que reste-t-il après ces dépenses ?', table('Les dépenses du mois', ['Prix'], l.map(function (x) { return [x[0], x[1], nb(x[2]) + N + '€']; })),
      rep(rnd, r, [[s, 'Ça, c’est le total des dépenses.'], [r + l[3][2], 'Tu as oublié une dépense : l’énergie.'], [r + 100, 'Attention à la retenue des centaines.'], r - 100], u('€'), 'Ajoute les quatre dépenses, puis enlève le total à ' + nb(g) + ' €.'),
      'Dépenses : ' + nb(s) + ' €. Reste : ' + nb(r) + ' €, pour les habits, les sorties et les imprévus.');
  }
  var RAYON = { fruit: ['pomme', 'banane', 'carotte', 'tomate', 'salade'], autre: ['lait', 'yaourt', 'fromage', 'pates', 'riz', 'baguette', 'beurre', 'confiture'] };
  function caddie(rnd) {
    var x = essais(function () { var ids = tire(RAYON.fruit, 2, rnd).concat(tire(RAYON.autre, 5, rnd)), prix = ids.map(function () { return ent(rnd, 1, 6); }); return { ids: ids, prix: prix, max: ent(rnd, 9, 13) }; }, function (x) { var k = facons(x.prix, x.max); return k >= 2 && k <= 6; });
    return { t: 'depose', forme: 'colonnes', direct: false, somme: x.max, txt: 'Dépense exactement ' + x.max + ' €, avec quatre produits et au moins un fruit ou un légume.', savoir: 'Avec le même argent, il y a souvent plusieurs bons choix. On cherche, on essaie, on compare.',
      zones: [{ id: 'chariot', img: 'chariot', mot: 'Le chariot', cap: 4 }], pieces: mele(x.ids.map(function (id, i) { return { id: id, img: id, mot: M.PRODUITS[id][0] + ' ' + x.prix[i] + N + '€', prix: x.prix[i], fam: i < 2 ? 'fruit' : 'autre' }; }), rnd),
      regles: [{ r: 'chacun', min: 4, max: 4, dit: 'Quatre produits.', aide: 'Il faut quatre produits dans le chariot.' }, { r: 'fam', fam: 'fruit', z: 'chariot', min: 1, max: 4, dit: 'Un fruit ou un légume.', aide: 'Il manque un fruit ou un légume.' },
        { r: 'total', z: 'chariot', val: x.max, dit: x.max + ' € en tout.', aide: 'Le total ne fait pas ' + x.max + ' €. Ajoute les quatre prix, puis change un produit.' }] };
  }
  function facons(p, max) { var k = 0, a, b, c, d; for (a = 0; a < 7; a++) for (b = a + 1; b < 7; b++) for (c = b + 1; c < 7; c++) for (d = c + 1; d < 7; d++) if (a < 2 && p[a] + p[b] + p[c] + p[d] === max) k++; return k; }

  /* ───────── 3. les recettes ───────── */
  var RECETTES = [
    ['les crêpes', 4, [['pates', 'Farine', 200, 'g'], ['oeufs', 'Œufs', 4, ''], ['lait', 'Lait', 400, 'ml'], ['beurre', 'Beurre', 40, 'g']]],
    ['le gâteau au yaourt', 6, [['pates', 'Farine', 240, 'g'], ['oeufs', 'Œufs', 3, ''], ['yaourt', 'Yaourt', 120, 'g'], ['chocolat', 'Chocolat', 90, 'g']]],
    ['la salade de riz', 4, [['riz', 'Riz', 240, 'g'], ['tomate', 'Tomates', 6, ''], ['oeufs', 'Œufs', 4, ''], ['fromage', 'Fromage', 100, 'g']]],
    ['la soupe', 4, [['carotte', 'Carottes', 8, ''], ['eau', 'Eau', 1000, 'ml'], ['petitsPois', 'Petits pois', 200, 'g'], ['beurre', 'Beurre', 20, 'g']]]
  ];
  M.RECETTES = RECETTES;
  function qte(v, un) { return nb(v) + (un ? N + un : ''); }
  function carte(r) { return table('Pour ' + r[1] + ' personnes', ['Quantité'], r[2].map(function (x) { return [x[0], x[1], qte(x[2], x[3])]; })); }
  function echelle(r, rnd) { return un([r[1] / 2, r[1] * 1.5, r[1] * 2, r[1] * 2.5].filter(function (n) { return n % 1 === 0 && r[2].every(function (x) { return x[3] || x[2] * n / r[1] % 1 === 0; }); }), rnd); }
  function faux(x, r, n) { var v = x[2] * n / r[1]; return [[x[2] + n - r[1], 'On n’ajoute pas le nombre de personnes : on multiplie ou on partage.'], [x[2], 'C’est la quantité pour ' + r[1] + ' personnes.'], [v * 2, 'C’est deux fois trop.'], [x[2] * 3, 'C’est beaucoup trop !'], [v / 2, 'C’est la moitié de ce qu’il faut.']]; }
  function pourN(rnd) {
    var r = un(RECETTES, rnd), n = echelle(r, rnd), x = un(r[2], rnd), v = x[2] * n / r[1];
    return choix('Pour ' + r[0] + ', on est ' + n + '. Quelle quantité faut-il ? ' + x[1] + ' : …', carte(r), rep(rnd, v, faux(x, r, n).filter(function (f) { return x[3] || f[0] % 1 === 0; }), function (q) { return qte(q, x[3] || (q > 1 ? x[1] : x[1].slice(0, -1)).toLowerCase()); }),
      'Pour 1 personne : ' + qte(x[2], x[3]) + ' ÷ ' + r[1] + '. Puis on multiplie par ' + n + ' : ' + qte(v, x[3]) + '.');
  }
  function toute(rnd) {
    var r = un(RECETTES, rnd), n = echelle(r, rnd), l = tire(r[2], 3, rnd);
    return { t: 'reglage', recette: [r[0], n], txt: 'On prépare ' + r[0] + ' pour ' + n + ' personnes. Règle chaque quantité, puis valide.', savoir: 'Tout change dans la même proportion : c’est ce qui garde le bon goût de la recette.', panneau: carte(r),
      boutons: l.map(function (x, i) { var v = x[2] * n / r[1], o = rep(rnd, v, faux(x, r, n).filter(function (f) { return x[3] || f[0] % 1 === 0; }), function (q) { return qte(q, x[3]); }).filter(function (q, i, t) { return q.ok || t.filter(function (y) { return !y.ok; }).indexOf(q) < 2; });
        return { id: 'b' + i, mot: x[1], options: o.map(function (q) { return { id: q.id, mot: q.mot, ok: !!q.ok }; }), aide: x[1] + ' : ' + qte(x[2], x[3]) + ' pour ' + r[1] + '. Et pour ' + n + ' ? Cherche d’abord pour ' + (n % r[1] ? r[1] / 2 : 1) + '.' }; }) };
  }
  function combien(rnd) {
    var o = ent(rnd, 2, 4), p = un([4, 6, 8], rnd), k = ent(rnd, 2, 5), a = o * k;
    return choix('Pour ' + p + ' crêpes, il faut ' + o + ' œufs. Mamie a ' + a + ' œufs. Combien de crêpes peut-elle faire ?', { p: 'image', img: 'oeufs', mot: a + ' œufs' },
      rep(rnd, p * k, [[a * p, 'Compte les groupes de ' + o + ' œufs, pas les œufs un par un.'], [p + a - o, 'On n’ajoute pas : à chaque groupe de ' + o + ' œufs, encore ' + p + ' crêpes.'], [p * k - p, 'Il lui reste encore ' + o + ' œufs.'], p * k + p], u('crêpes'), 'Elle n’a pas assez d’œufs pour ça.'),
      a + ' œufs, c’est ' + k + ' fois ' + o + ' œufs. Donc ' + k + ' × ' + p + ' = ' + p * k + ' crêpes.');
  }
  function fournees(rnd) {
    var x = essais(function () { var b = [50 * ent(rnd, 3, 5), ent(rnd, 2, 3), 10 * ent(rnd, 5, 9)], k = [ent(rnd, 2, 6), ent(rnd, 2, 6), ent(rnd, 2, 6)]; return { b: b, k: k, a: [b[0] * k[0] + 50 * ent(rnd, 0, 2), b[1] * k[1] + ent(rnd, 0, 1), b[2] * k[2] + 10 * ent(rnd, 0, 4)] }; }, function (x) { var s = x.k.slice().sort(); return s[0] < s[1]; }), m = Math.min.apply(null, x.k), q = x.k.indexOf(m), noms = ['la farine', 'les œufs', 'le chocolat'];
    return choix('Combien de gâteaux entiers peut-on faire avec ce qu’il y a dans le placard ?', table('Le gâteau', ['Pour un', 'Placard'], [['pates', 'Farine', x.b[0] + N + 'g', nb(x.a[0]) + N + 'g'], ['oeufs', 'Œufs', String(x.b[1]), String(x.a[1])], ['chocolat', 'Chocolat', x.b[2] + N + 'g', x.a[2] + N + 'g']]),
      rep(rnd, m, [[Math.max.apply(null, x.k), 'Il n’y aurait pas assez de tout. Regarde chaque ingrédient.'], [m + 1, 'Vérifie ' + noms[q] + ' : il n’y en a pas assez.'], [m - 1, 'On peut en faire un de plus.'], m + 2], function (v) { return v + N + (v > 1 ? 'gâteaux' : 'gâteau'); }, 'Vérifie ' + noms[q] + ' : il n’y en a pas assez.'),
      'C’est l’ingrédient qui manque en premier qui décide : ici, ' + noms[q] + '.');
  }
  function mesure(rnd) {
    var q = un([['lait', 'lait', 'litre', 'ml', 1000, [[1, 2], [1, 4], [3, 4]]], ['pates', 'farine', 'kilo', 'g', 1000, [[1, 2], [1, 4], [3, 4]]], ['jus', 'jus', 'litre', 'cl', 100, [[1, 2], [1, 4], [3, 4]]]], rnd), f = un(q[5], rnd), v = q[4] * f[0] / f[1], mots = { '1/2': 'un demi-', '1/4': 'un quart de ', '3/4': 'trois quarts de ' }[f.join('/')];
    return choix('La recette demande ' + mots + q[2] + ' de ' + q[1] + '. Le verre est gradué en ' + q[3] + '. Jusqu’où verser ?', { p: 'image', img: q[0], mot: '1 ' + q[2] + ' = ' + nb(q[4]) + N + q[3] },
      rep(rnd, v, [[q[4] / f[1] * (f[0] === 1 ? 3 : 1), 'Partage ' + nb(q[4]) + ' en ' + f[1] + ', puis prends ' + f[0] + ' part' + (f[0] > 1 ? 's' : '') + '.'], [v / 10, 'C’est dix fois trop peu.'], [q[4] / 2, 'Ça, c’est la moitié.'], [q[4], 'Ça, c’est tout le ' + q[2] + '.']], u(q[3])),
      nb(q[4]) + ' ÷ ' + f[1] + (f[0] > 1 ? ' × ' + f[0] : '') + ' = ' + nb(v) + '. Donc ' + nb(v) + ' ' + q[3] + '.');
  }

  /* ───────── 4. les dates du frigo ───────── */
  var MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin'], LONGS = [31, 28, 31, 30, 31, 30];
  function jour(d) { var m = 0; while (d > LONGS[m]) { d -= LONGS[m]; m++; } return (d === 1 ? '1er' : d) + N + MOIS[m]; }
  function dabord(rnd) {
    var c = tire([['yaourt', 'Yaourts'], ['lait', 'Lait'], ['fromage', 'Fromage'], ['jus', 'Jus frais'], ['compote', 'Compote'], ['oeufs', 'Œufs']], 5, rnd), m = un([31, 59, 90, 120], rnd), d = essais(function () { return c.map(function () { return m + ent(rnd, -7, 9); }); }, function (d) { return d.every(function (x, i) { return d.indexOf(x) === i; }) && d.filter(function (x) { return x > m; }).length >= 2 && d.filter(function (x) { return x <= m; }).length >= 2; });
    var l = c.map(function (x, i) { return { id: x[0], img: x[0], mot: x[1] + ', ' + jour(d[i]), v: d[i] }; }), o = l.slice().sort(function (a, b) { return a.v - b.v; }), p = essais(function () { return mele(l, rnd); }, function (p) { return p.some(function (x, i) { return x !== o[i]; }); });
    return { t: 'depose', forme: 'cases', direct: false, dates: true, txt: 'Que faut-il manger en premier ? Range du plus urgent au moins urgent, puis valide.', savoir: 'On compare d’abord les mois, puis les jours. Et dans le frigo, le plus urgent va devant.',
      zones: o.map(function (x, i) { return { id: 'c' + (i + 1), mot: 'Case ' + (i + 1), num: i + 1, cap: 1 }; }), pieces: p.map(function (x) { return { id: x.id, img: x.img, mot: x.mot, z: 'c' + (o.indexOf(x) + 1) }; }),
      regles: [{ r: 'tous', aide: 'Pose toutes les cartes dans les cases avant de valider.' }, { r: 'bon', aide: 'Regarde d’abord le mois, puis le jour. Les cartes qui reviennent sont mal placées.' }] };
  }
  function encoreBon(rnd) {
    var auj = ent(rnd, 10, 20), frais = tire([['yaourt', 'Yaourt'], ['lait', 'Lait frais'], ['fromage', 'Fromage frais'], ['compote', 'Compote fraîche']], 3, rnd), sec = tire([['pates', 'Pâtes'], ['riz', 'Riz'], ['biscuits', 'Biscuits'], ['confiture', 'Confiture']], 2, rnd), l;
    l = frais.map(function (x, i) { var d = i === 0 ? auj - ent(rnd, 2, 6) : i === 1 ? auj + ent(rnd, 0, 1) : auj + (rnd() < 0.5 ? -ent(rnd, 1, 4) : ent(rnd, 2, 6)), bon = d >= auj; return { id: x[0], img: x[0], mot: x[1] + ' : jusqu’au ' + d, z: bon ? 'manger' : 'jeter', aide: bon ? '« Jusqu’au ' + d + ' » : le ' + d + ' compte encore. On est le ' + auj + '.' : 'La limite est passée depuis le ' + d + '. Avec le frais, on ne prend pas de risque.' }; })
      .concat(sec.map(function (x, i) { var d = i ? auj + ent(rnd, 2, 8) : auj - ent(rnd, 2, 8); return { id: x[0], img: x[0], mot: x[1] + ' : de préférence ' + d, z: 'manger', aide: '« De préférence » n’est pas une limite : après le ' + d + ', c’est peut-être moins bon, pas dangereux.' }; }));
    return { t: 'depose', forme: 'bacs', direct: true, auj: auj, txt: 'On est le ' + auj + '. Que peut-on encore manger ? Lis bien : « jusqu’au » ou « de préférence » ?', savoir: '« Jusqu’au » : une vraie limite. « De préférence » : on regarde, on sent, on goûte. Moins de gaspillage !',
      zones: [{ id: 'manger', img: 'oui', mot: 'On peut manger' }, { id: 'jeter', img: 'bacGris', mot: 'On jette' }], pieces: mele(l, rnd) };
  }
  function ouvert(rnd) {
    var q = un([['lait', 'Le lait', 3], ['jus', 'Le jus', 5], ['compote', 'La compote', 4], ['soupe', 'La soupe', 2]], rnd), j = ent(rnd, 2, 6), f = (j + q[2]) % 7;
    return choix(q[1] + (/a /.test(q[1]) ? ' est ouverte' : ' est ouvert') + ' depuis ' + M.SEMAINE[j] + '. À garder ' + q[2] + ' jours au frais, pas plus. Quel est le dernier jour ?', { p: 'image', img: q[0] === 'soupe' ? 'marmite' : q[0], mot: 'Ouvert : ' + M.SEMAINE[j] },
      mele([[f, 0], [(f + 6) % 7, 'Tu as compté ' + M.SEMAINE[j] + ' comme un jour entier. Commence à compter le lendemain.'], [(f + 1) % 7, 'C’est un jour de trop : il faut le finir avant.'], [(f + 2) % 7, 'C’est trop tard. Compte ' + q[2] + ' jours après ' + M.SEMAINE[j] + '.']].map(function (x, i) { var m = M.SEMAINE[x[0]], o = { id: 'j' + i, mot: m.charAt(0).toUpperCase() + m.slice(1) }; if (i) o.aide = x[1]; else o.ok = true; return o; }), rnd),
      M.SEMAINE[j].charAt(0).toUpperCase() + M.SEMAINE[j].slice(1) + ', plus ' + q[2] + ' jours : ' + M.SEMAINE[f] + '. On peut écrire la date d’ouverture sur la boîte.');
  }
  function froid(rnd) {
    var f = ent(rnd, 3, 5), c = -18, e = f - c;
    return choix('Quel est l’écart de température entre le frigo et le congélateur ?', table('Au froid', ['Température'], [['frigo', 'Le frigo', f + N + '°C'], ['glace', 'Le congélateur', '−18' + N + '°C']]),
      rep(rnd, e, [[18 - f, 'Le congélateur est sous zéro. Il faut passer par zéro, puis continuer.'], [18, 'Ça, c’est seulement de 0 à −18.'], [e + 10, 'Compte de −18 à 0, puis de 0 à ' + f + '.'], e - 1], u('degrés')),
      'De −18 à 0 : 18 degrés. De 0 à ' + f + ' : encore ' + f + '. En tout, ' + e + ' degrés.');
  }

  /* ───────── 5. la grande lessive ───────── */
  var LAVE = ['lave30', 'lave40', 'lave60'];
  var VETS = [['tshirtVert', 'Le T-shirt'], ['jean', 'Le jean'], ['chaussettes', 'Les chaussettes'], ['serviette', 'La serviette'], ['robe', 'La robe'], ['pullRouge', 'Le pull'], ['drap', 'Le drap']];
  function ensemble(rnd) {
    var v = tire(VETS, 4, rnd), s = essais(function () { return v.map(function () { return un(LAVE, rnd); }); }, function (s) { return new Set(s).size >= 2; }), m = Math.min.apply(null, s.map(function (x) { return M.CHALEUR[x]; })), k = s.indexOf('lave' + m), des = /^Les/.test(v[k][1]) ? ' supportent ' : ' supporte ';
    return choix('On lave tout dans la même machine. À combien de degrés, au maximum ?', table('Les étiquettes', [''], v.map(function (x, i) { return [x[0], x[1], { img: s[i] }]; })),
      [30, 40, 60, 90].map(function (c) { var o = { id: 't' + c, mot: c + N + '°C' }; if (c === m) o.ok = true; else o.aide = c > m ? v[k][1] + des + m + ' degrés, pas plus.' : 'C’est permis, mais on peut laver un peu plus chaud.'; return o; }),
      v[k][1] + des + m + ' degrés : c’est le plus fragile qui décide pour tous.');
  }
  function reglages(rnd) {
    var v = un([['tshirtBleu', 'Le T-shirt'], ['robe', 'La robe'], ['pullRouge', 'Le pull'], ['drap', 'Le drap'], ['jean', 'Le jean']], rnd), l = un(LAVE, rnd), c = M.CHALEUR[l], s = rnd() < 0.5, f = rnd() < 0.5;
    function on(id, mot, oui, pic) { return { id: id, mot: mot, options: [{ id: 'oui', mot: 'Oui', ok: oui }, { id: 'non', mot: 'Non', ok: !oui }], aide: oui ? pic + ' n’est pas barré : c’est permis.' : pic + ' est barré : c’est interdit.' }; }
    return { t: 'reglage', txt: 'Lis chaque symbole de l’étiquette, puis règle tout et valide.', savoir: 'La cuvette : l’eau. Le triangle : la Javel. Le rond dans un carré : le sèche-linge. Et le fer, le repassage.', panneau: { p: 'etiquette', img: v[0], mot: v[1], symboles: [l, 'javelPas', s ? 'secheOui' : 'sechePas', f ? 'ferOui' : 'ferPas'] },
      boutons: [{ id: 'chaleur', mot: 'Température', options: [30, 40, 60].map(function (x) { return { id: 'c' + x, mot: x + '°', ok: x <= c }; }), aide: 'Trop chaud ! Le nombre dans la cuvette est un maximum : ' + c + ' degrés.' }, { id: 'javel', mot: 'Eau de Javel ?', options: [{ id: 'oui', mot: 'Oui', ok: false }, { id: 'non', mot: 'Non', ok: true }], aide: 'Le triangle est barré : pas d’eau de Javel.' },
        on('seche', 'Sèche-linge ?', s, 'Le rond dans le carré'), on('fer', 'Repassage ?', f, 'Le fer')] };
  }
  function tambour(rnd) {
    var c = un([40, 60], rnd), v = mele(VETS.concat([['pullLaine', 'Le pull en laine']]), rnd).slice(0, 7), s = essais(function () { return v.map(function (x) { return x[0] === 'pullLaine' ? 'laveMain' : un(LAVE.concat(['laveMain', 'lavePas'].slice(0, x[0] === 'robe' ? 2 : 0)), rnd); }); }, function (s) { var n = s.filter(function (x) { return (M.CHALEUR[x] || 0) >= c; }).length; return n >= 3 && n <= 4; });
    return { t: 'depose', forme: 'sac', direct: true, chaud: c, txt: 'On lance une machine à ' + c + ' degrés. Mets dedans seulement ce qui le supporte.', savoir: 'Une étiquette donne un maximum. Ce qui supporte ' + c + ' ou plus peut y aller.', zones: [{ id: 'machine', img: 'machine', mot: 'La machine à ' + c + '°' }],
      pieces: v.map(function (x, i) { var t = M.CHALEUR[s[i]] || 0, p = { id: x[0], img: x[0], mot: x[1], badge: s[i] }; if (t >= c) p.z = 'machine'; else p.aide = s[i] === 'laveMain' ? x[1] + ' : à la main seulement, pas de machine.' : s[i] === 'lavePas' ? x[1] + ' : la cuvette est barrée, pas d’eau du tout.' : x[1] + ' : ' + t + ' degrés au maximum. ' + c + ', c’est trop chaud.'; return p; }) };
  }
  function dosage(rnd) {
    var b = 5 * ent(rnd, 7, 9), sal = ['Peu sale', 'Sale', 'Très sale'], l = sal.map(function (x, i) { return [null, x].concat([0, 1, 2].map(function (e) { return b + 20 * i + 15 * e; })); }), i = ent(rnd, 0, 2), e = ent(rnd, 0, 2), eaux = ['douce', 'moyenne', 'dure'], k = ent(rnd, 2, 4), v = l[i][2 + e];
    return choix('L’eau est ' + eaux[e] + ' et le linge ' + sal[i].toLowerCase() + '. Combien de lessive pour ' + k + ' machines pareilles ?', table('En ml', ['Eau douce', 'Moyenne', 'Dure'], l.map(function (x) { return x.map(function (y) { return typeof y === 'number' ? String(y) : y; }); })),
      rep(rnd, v * k, [[v, 'Ça, c’est pour une seule machine.'], [l[i][2 + (e + 1) % 3] * k, 'Tu as lu dans la mauvaise colonne. L’eau est ' + eaux[e] + '.'], [l[(i + 1) % 3][2 + e] * k, 'Tu as lu la mauvaise ligne. Le linge est ' + sal[i].toLowerCase() + '.'], v * (k + 1)], u('ml'), 'Refais la multiplication : ' + k + ' × ' + v + '.'),
      'La ligne « ' + sal[i].toLowerCase() + ' » croise la colonne « ' + eaux[e] + ' » : ' + v + ' ml. Et ' + k + ' × ' + v + ' = ' + v * k + '.');
  }
  function differe(rnd) {
    var d = 60 + 5 * ent(rnd, 3, 14), f = 420 + 5 * ent(rnd, 0, 9), a = f - d;
    return choix('La lessive dure ' + heure(d) + '. Elle doit être finie à ' + heure(f) + '. À quelle heure doit-elle démarrer ?', { p: 'image', img: 'machine', mot: 'Fin à ' + heure(f) },
      rep(rnd, a, [[f + d, 'Là, tu avances. Pour trouver le départ, on recule.'], [a + 40, 'Attention : une heure, c’est 60 minutes, pas 100.'], [a + 60, 'Elle finirait une heure trop tard.'], a - 20], heure, 'Elle finirait trop tôt. Recule de ' + heure(d) + ', pas plus.'),
      heure(f) + ' − 1 h = ' + heure(f - 60) + '. On recule encore de ' + (d - 60) + ' minutes : ' + heure(a) + '.');
  }

  /* ───────── 6. les bons prix ───────── */
  function auKilo(rnd) {
    var q = un([['confiture', 'pot'], ['riz', 'paquet'], ['fromage', 'morceau'], ['cereales', 'paquet']], rnd), k = essais(function () { return [ent(rnd, 6, 16), ent(rnd, 6, 16), ent(rnd, 6, 16)]; }, function (k) { var s = k.slice().sort(function (a, b) { return a - b; }); return s[0] < s[1] && s[1] < s[2] && s.every(function (x) { return x % 2 === 0; }); }), g = [250, 500, 1000], n = ['Le petit ' + q[1], 'Le moyen', 'Le grand'], i = k.indexOf(Math.min.apply(null, k));
    return choix('Trois tailles, trois prix. Lequel est le moins cher au kilo ?', table('Au magasin', ['Poids', 'Prix'], n.map(function (x, j) { return [q[0], x, j === 2 ? '1' + N + 'kg' : g[j] + N + 'g', euros(k[j] * g[j] / 10)]; })),
      n.map(function (x, j) { var o = { id: 'k' + j, mot: x }; if (j === i) o.ok = true; else o.aide = x + ' : ' + euros(k[j] * g[j] / 10) + ' × ' + 1000 / g[j] + ' = ' + k[j] + ' € le kilo. Et les autres ?'; return o; }),
      'Au kilo : ' + k.map(function (x) { return x + ' €'; }).join(', ') + '. Le plus grand n’est pas toujours le moins cher !');
  }
  function promo(rnd) {
    var p = ent(rnd, 2, 6), g = ent(rnd, 2, 4), n = 3 * g, x = un([['savon', 'savons'], ['jus', 'jus'], ['pates', 'paquets de pâtes'], ['yaourt', 'pots de yaourt']], rnd), v = 2 * g * p;
    return choix('« Trois pour le prix de deux ». Combien coûtent ' + n + ' ' + x[1] + ' à ' + p + ' € l’un ?', { p: 'image', img: x[0], mot: p + N + '€' },
      rep(rnd, v, [[n * p, 'Ça, c’est le prix sans la promotion.'], [g * p, 'On paie deux articles sur trois, pas un sur trois.'], [v + p, 'Compte les groupes de trois : il y en a ' + g + '.'], v - p], u('€'), 'Fais des groupes de trois. Dans chaque groupe, on en paie deux.'),
      n + ' articles, c’est ' + g + ' groupes de trois. On en paie ' + 2 * g + ' : ' + 2 * g + ' × ' + p + ' = ' + v + ' €.');
  }
  function soldes(rnd) {
    var r = un([10, 20, 25, 50, 30], rnd), p = r === 25 ? 4 * ent(rnd, 4, 15) : 10 * ent(rnd, 2, 8), e = p * r / 100, x = un([['manteau', 'Un manteau'], ['baskets', 'Des baskets'], ['pull', 'Un pull'], ['sacDos', 'Un sac à dos']], rnd);
    return choix(x[1] + ' à ' + p + ' €, avec ' + r + N + '% de remise. Quel est le nouveau prix ?', { p: 'image', img: x[0], mot: p + N + '€, moins ' + r + N + '%' },
      rep(rnd, p - e, [[e, 'Ça, c’est la remise. Enlève-la du prix.'], [p - r, 'Ce ne sont pas ' + r + ' euros, mais ' + r + ' pour cent.'], [p + e, 'Avec une remise, le prix baisse.'], p - e + 2, p - e - 1], u('€'), 'Cherche ' + r + N + '% de ' + p + ', puis enlève-les.'),
      r + N + '% de ' + p + ', cela fait ' + nb(e) + '. Et ' + p + ' − ' + nb(e) + ' = ' + nb(p - e) + ' €.');
  }
  function monnaie(rnd) {
    var a = tire(RAYON.fruit.concat(RAYON.autre), 3, rnd), p = a.map(function () { return 5 * ent(rnd, 19, 79); }), s = somme(p), b = s < 950 ? 1000 : 2000, r = b - s;
    return choix('Papa paie avec un billet de ' + euros(b) + '. Combien doit-on lui rendre ?', table('Le ticket', ['Prix'], a.map(function (x, i) { return [x, M.PRODUITS[x][0], euros(p[i])]; })),
      rep(rnd, r, [[s, 'Ça, c’est ce qu’il faut payer.'], [r + 100, 'Un euro de trop : attention à la retenue.'], [r + 10, 'Dix centimes de trop. Recompte les centimes.'], r - 5], euros, 'Ajoute les trois prix, puis complète jusqu’à ' + euros(b) + '.'),
      'Total : ' + euros(s) + '. De ' + euros(s) + ' à ' + euros(b) + ', il y a ' + euros(r) + '.');
  }

  /* ───────── 7. les compteurs ───────── */
  function compteur(rnd) {
    var a = ent(rnd, 1180, 8900), eau = rnd() < 0.5, b = a + (eau ? ent(rnd, 9, 19) : ent(rnd, 160, 390)), v = b - a, un1 = eau ? 'm³' : 'kWh';
    return choix('Voici le compteur ' + (eau ? 'd’eau' : 'd’électricité') + '. Combien la famille a-t-elle utilisé en mars ?', table(eau ? 'L’eau' : 'L’électricité', ['Compteur'], [[eau ? 'goutte' : 'ampoule', 'Le 1er mars', nb(a) + N + un1], [eau ? 'goutte' : 'ampoule', 'Le 1er avril', nb(b) + N + un1]]),
      rep(rnd, v, [[v + 10, 'Attention à la retenue des dizaines.'], [v + 100, 'C’est cent de trop.'], [b, 'Ça, c’est le nombre du compteur. Il compte depuis toujours !'], v - 1, v + 1], u(un1), 'Enlève le premier nombre au deuxième.'),
      nb(b) + ' − ' + nb(a) + ' = ' + nb(v) + '. Le compteur ne revient pas à zéro : on fait la différence.');
  }
  function douche(rnd) {
    var d = ent(rnd, 8, 14), m = ent(rnd, 4, 8), b = 10 * ent(rnd, 13, 18), s = d * m, e = b - s;
    return choix('Une douche de ' + m + ' minutes ou un bain ? Combien de litres économise-t-on avec la douche ?', table('À la salle de bains', ['Eau'], [['goutte', 'La douche', d + N + 'litres/min'], ['bain', 'Le bain', b + N + 'litres']]),
      rep(rnd, e, [[s, 'Ça, c’est l’eau de la douche. Compare avec le bain.'], [b - d, 'La douche dure ' + m + ' minutes, pas une seule.'], [e + d, 'Compte bien les ' + m + ' minutes.'], b + s], u('litres'), 'On cherche l’écart : bain moins douche.'),
      'Douche : ' + d + ' × ' + m + ' = ' + s + ' litres. Et ' + b + ' − ' + s + ' = ' + e + ' litres économisés.');
  }
  function fuite(rnd) {
    var l = ent(rnd, 2, 5), j = ent(rnd, 2, 5), v = l * 24 * j;
    return choix('Un robinet qui fuit perd ' + l + ' litres par heure. Combien de litres en ' + j + ' jours ?', { p: 'image', img: 'goutte', mot: l + N + 'litres par heure' },
      rep(rnd, v, [[l * j, 'Un jour ne dure pas une heure, mais 24 !'], [l * 24, 'Ça, c’est pour un seul jour.'], [l * 12 * j, 'La nuit aussi, le robinet coule.'], [l * 24 * (j + 1), 'C’est un jour de trop.']], u('litres')),
      l + ' × 24 = ' + l * 24 + ' litres par jour. Fois ' + j + ' : ' + v + ' litres. Vite, on répare !');
  }
  function courant(rnd) {
    var a = un([['machine', 'Le lave-linge', 1], ['secheOui', 'Le sèche-linge', 3], ['laveVaisselle', 'Le lave-vaisselle', 1], ['marmite', 'Le four', 2]], rnd), f = ent(rnd, 3, 6), c = un([20, 25, 30], rnd), v = a[2] * f * 4 * c;
    return choix(a[1] + ' tourne ' + f + ' fois par semaine. Combien cela coûte-t-il en 4 semaines ?', table('L’électricité', [''], [[a[0], 'Une fois', a[2] + N + 'kWh'], ['ampoule', 'Le prix d’un kWh', c + N + 'centimes']]),
      rep(rnd, v, [[v / 4, 'Ça, c’est pour une seule semaine.'], [a[2] * 4 * c, 'Il tourne ' + f + ' fois par semaine, pas une.'], [v * 10, 'C’est dix fois trop. 100 centimes font 1 euro.'], v + 100], euros, 'Refais le calcul étape par étape : une fois, une semaine, puis quatre.'),
      f * 4 + ' fois ' + a[2] + ' kWh : ' + a[2] * f * 4 + ' kWh. Et ' + a[2] * f * 4 + ' × ' + c + ' centimes = ' + euros(v) + '.');
  }

  /* ───────── les activités ───────── */
  M.MISSIONS[9] = [];
  function act(id, nom, ico, teinte, retenir, defi, manches) { M.MISSIONS[9].push({ id: id, nom: M.typo(nom), ico: ico, teinte: teinte, retenir: M.typo(retenir), defi: M.typo(defi), manches: manches }); }
  act('horaires', 'L’heure juste', 'reveil', '#ffe4c2', 'pour être à l’heure, on part de la fin et on recule. Et on place d’abord ce qui ne peut pas bouger.', 'Ce soir, calcule à quelle heure te lever demain. Compte tout : la toilette, le petit déjeuner, le trajet.', [lever, conflit, four, apresMidi]);
  act('budget', 'Le budget', 'caisseMagasin', '#e2f4d2', 'un budget, c’est comparer ce qui entre et ce qui sort. Ce qui reste, on peut le garder pour un projet.', 'Choisis un projet et son prix. Calcule combien de semaines il te faut pour l’acheter avec ton argent.', [reste, epargne, caddie, mois]);
  act('recettes', 'La recette pour tous', 'marmite', '#ffd9d2', 'pour changer le nombre de personnes, on cherche la quantité pour une, puis on multiplie. Tout change ensemble.', 'Prends une recette de la maison et recalcule-la pour deux fois plus de personnes. Puis cuisine-la avec un adulte.', [pourN, mesure, combien, toute, fournees]);
  act('frigo', 'Les dates du frigo', 'frigo', '#dcefff', '« jusqu’au » est une limite à respecter. « De préférence » est un conseil : on regarde et on sent avant de jeter.', 'Ouvre le frigo avec un adulte et mets devant ce qu’il faut manger en premier.', [dabord, ouvert, encoreBon, froid]);
  act('lessive', 'La grande lessive', 'machine', '#e6dcff', 'dans une machine, c’est le vêtement le plus fragile qui choisit la température.', 'Aide à trier une vraie lessive : lis chaque étiquette et trouve la température qui va à tout le monde.', [reglages, ensemble, tambour, dosage, differe]);
  act('prix', 'Les bons prix', 'liste', '#fff0c4', 'pour comparer deux prix, on compare la même quantité : le prix au kilo, ou au litre.', 'Au magasin, trouve le prix au kilo écrit en petit sur l’étiquette. Quel paquet est le plus avantageux ?', [monnaie, promo, auKilo, soldes]);
  act('compteurs', 'L’eau et l’énergie', 'ampoule', '#d8f3dc', 'un compteur ne revient jamais à zéro : pour savoir ce qu’on a utilisé, on fait la différence entre deux dates.', 'Trouve le compteur d’eau avec un adulte. Note le nombre, puis reviens le lire dans une semaine.', [compteur, douche, fuite, courant]);
  act('weekend', 'Le grand week-end', 'tableauTaches', '#ffdbe6', 'organiser une maison, c’est un peu d’horaires, un peu de calcul, et beaucoup d’entraide.', 'Organise un repas pour toute la famille : le menu, les quantités, le prix et l’heure du départ en cuisine.', [conflit, toute, caddie, ensemble, four, monnaie]);
  M.GRADES[9] = M.GRADES[7];
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})();
