// Les olympiades des animaux, série difficile (9) : huit épreuves sur les nombres du sport.
// Centièmes, moyennes, graphiques, championnat, vitesses, horaires, pourcentages, puis la grande finale.
// Mêmes sortes de manches que donnees.js ; presque tout est fabriqué au hasard, et verifier.js recalcule chaque réponse à sa façon.
(function () {
  'use strict';
  var M = typeof window !== 'undefined' && window.Olympiades ? window.Olympiades : require('./donnees.js');
  var A = M.ANIMAUX, COUREURS = M.COUREURS, mele = M.mele, N = '\u00a0';
  function ent(rnd, a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
  function un(l, rnd) { return l[ent(rnd, 0, l.length - 1)]; }
  function tire(t, k, rnd) { return mele(t, rnd).slice(0, k); }
  function cent(x) { return Math.floor(x / 100) + ',' + ('0' + x % 100).slice(-2); }      // 1237 centièmes -> « 12,37 »
  function nb(x) { x = Math.round(x * 100) / 100; var p = String(x).split('.'); return p[0].replace(/(\d)(?=(\d{3})+$)/g, '$1' + N) + (p[1] ? ',' + p[1] : ''); }
  function heure(m) { return Math.floor(m / 60) + N + 'h' + N + ('0' + m % 60).slice(-2); }
  function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
  // la bonne réponse, puis les pièges : sans doublon, sans nombre négatif, trois ou quatre en tout ; dire : l'unité
  function rep(bon, pieges, dire) { var vus = [bon], l = [{ mot: dire(bon), ok: true }]; pieges.forEach(function (x) { if (l.length < 4 && x > 0 && vus.indexOf(x) < 0) { vus.push(x); l.push({ mot: dire(x) }); } }); return l; }
  function u(unite) { return function (x) { return nb(x) + N + unite; }; }
  function qui(l, ok) { return l.map(function (a, i) { return { img: a, mot: A[a], ok: ok(i) }; }); }
  function grille(tetes, lignes, cible) { return { tetes: tetes, lignes: lignes, cible: cible }; }      // une ligne : [animal, nom, case, case…]
  function essais(f, bon) { var x, k = 0; do { x = f(); k++; } while (k < 20000 && !bon(x)); return x; }
  var RANGS = ['1er', '2e', '3e', '4e'];
  M.cent = cent;

  /* ───────── les centièmes ───────── */
  function temps(rnd, n) { var b = ent(rnd, 10, 14) * 100, t = []; while (t.length < n) { var x = b + un([ent(rnd, 1, 9), ent(rnd, 10, 60), ent(rnd, 10, 60)], rnd); if (t.indexOf(x) < 0) t.push(x); } return t; }
  M.GEN.centMin = function (rnd) {
    var tr = tire(COUREURS, 3, rnd), t = temps(rnd, 3), min = Math.min.apply(null, t);
    return { t: 'choix', fixe: true, vue: { s: 'fiches', qui: tr, val: t.map(function (x) { return cent(x) + ' s'; }) }, txt: 'Les temps sont au centième de seconde. Qui a gagné la course ?', rep: qui(tr, function (i) { return t[i] === min; }),
      aide: 'Le plus petit temps gagne. Compare les secondes, puis les dixièmes, puis les centièmes.', savoir: A[tr[t.indexOf(min)]] + ' gagne en ' + cent(min) + ' s. Après la virgule : d’abord les dixièmes, puis les centièmes.' };
  };
  M.GEN.centOrdre = function (rnd) {
    var tr = tire(COUREURS, 4, rnd), t = temps(rnd, 4), c = tr.map(function (a, i) { return { id: a, img: a, mot: A[a], val: cent(t[i]) + ' s', v: t[i] }; });
    return { t: 'ordre', cent: true, places: RANGS, cartes: c, bon: c.slice().sort(function (a, b) { return a.v - b.v; }).map(function (x) { return x.id; }), txt: 'Classe les coureurs au centième, du plus rapide au plus lent.',
      aide: 'Mêmes secondes ? Regarde les dixièmes. Mêmes dixièmes ? Regarde les centièmes.', savoir: 'Un centième, c’est une seconde partagée en cent. Une course peut se gagner pour un seul centième !' };
  };
  M.GEN.centEcart = function (rnd) {
    var tr = tire(COUREURS, 2, rnd), a = ent(rnd, 1040, 1390), e = ent(rnd, 11, 38), b = a + e;
    return { t: 'choix', vue: { s: 'fiches', qui: tr, val: [cent(a) + ' s', cent(b) + ' s'] }, txt: 'Quel temps sépare ' + A[tr[0]] + ' et ' + A[tr[1]] + ' à l’arrivée ?', rep: rep(e, [e * 10, e + 10, e - 10, e + 1], function (x) { return cent(x) + N + 's'; }),
      aide: 'Compte de ' + cent(a) + ' à ' + cent(b) + '. Pense que 100 centièmes font une seconde.', savoir: cent(b) + ' − ' + cent(a) + ' = ' + cent(e) + ' s. Cela fait ' + e + ' centièmes.' };
  };
  M.GEN.record = function (rnd) {
    var a = un(COUREURS, rnd), r = ent(rnd, 11, 14) * 100 + 10 * ent(rnd, 1, 5), e = ent(rnd, 11, 29), t = r - e;
    return { t: 'choix', vue: { s: 'fiches', qui: ['grenouille', a], val: [cent(r) + ' s', cent(t) + ' s'] }, txt: 'Bondi avait le record. ' + A[a] + ' vient de le battre ! De combien ?', rep: rep(e, [e * 10, t % 100, e + 10, e - 1], function (x) { return cent(x) + N + 's'; }),
      aide: 'Enlève le nouveau temps à l’ancien record : ' + cent(r) + ' − ' + cent(t) + '.', savoir: cent(r) + ' − ' + cent(t) + ' = ' + cent(e) + ' s. À la course, battre le record, c’est faire un temps plus petit.' };
  };

  /* ───────── les moyennes ───────── */
  M.GEN.moyenne = function (rnd) {
    var a = un(COUREURS, rnd), m = ent(rnd, 24, 38), d = essais(function () { return [ent(rnd, -5, 5), ent(rnd, -5, 5)]; }, function (d) { var c = -d[0] - d[1]; return d[0] && d[1] && c && d[0] !== d[1] && c !== d[0] && c !== d[1] && Math.abs(c) <= 6; });
    var s = [m + d[0], m + d[1], m - d[0] - d[1]];
    return { t: 'choix', grille: grille(['Saut 1', 'Saut 2', 'Saut 3'], [[a, A[a]].concat(s.map(function (x) { return u('m')(x / 10); }))]), txt: 'Quelle est la longueur moyenne des trois sauts de ' + A[a] + ' ?', rep: rep(m / 10, [m * 3 / 10, Math.max.apply(null, s) / 10, Math.min.apply(null, s) / 10], u('m')),
      aide: 'Ajoute les trois longueurs, puis partage le total en trois parts égales.', savoir: 'Total : ' + nb(m * 3 / 10) + ' m. Partagé en trois : ' + nb(m / 10) + ' m. La moyenne remet tout à égalité.' };
  };
  M.GEN.moyMeilleure = function (rnd) {
    var tr = tire(COUREURS, 3, rnd), n = essais(function () { return tr.map(function () { return [0, 0, 0].map(function () { return ent(rnd, 3, 10); }); }); }, function (n) { var s = n.map(somme), mx = Math.max.apply(null, s), haut = n.map(function (x) { return Math.max.apply(null, x); }), i = s.indexOf(mx); return s.filter(function (x) { return x === mx; }).length === 1 && s.every(function (x) { return x % 3 === 0; }) && haut[i] < Math.max.apply(null, haut); });
    var s = n.map(somme), i = s.indexOf(Math.max.apply(null, s));
    return { t: 'choix', fixe: true, grille: grille(['Note 1', 'Note 2', 'Note 3'], tr.map(function (a, k) { return [a, A[a]].concat(n[k].map(String)); })), txt: 'En gymnastique, qui a la meilleure moyenne ?', rep: qui(tr, function (k) { return k === i; }),
      aide: 'Une seule très bonne note ne suffit pas. Ajoute les trois notes de chacun.', savoir: A[tr[i]] + ' : ' + n[i].join(' + ') + ' = ' + s[i] + ', donc ' + s[i] / 3 + ' de moyenne. La régularité a payé !' };
  };
  M.GEN.moyManque = function (rnd) {
    var a = un(COUREURS, rnd), x = essais(function () { var n = [ent(rnd, 4, 9), ent(rnd, 4, 9), ent(rnd, 4, 9)], m = ent(rnd, 6, 8); return { n: n, m: m, x: 4 * m - somme(n) }; }, function (o) { return o.x >= 4 && o.x <= 10 && o.x !== o.m; });
    return { t: 'choix', grille: grille(['Note 1', 'Note 2', 'Note 3', 'Note 4'], [[a, A[a]].concat(x.n.map(String), '?')]), but: x.m, txt: A[a] + ' veut ' + x.m + ' de moyenne sur quatre notes. Quelle doit être la dernière note ?', rep: rep(x.x, [x.m, x.x + 1, x.x - 1, x.x - 2], nb),
      aide: 'Avec ' + x.m + ' de moyenne, le total des quatre notes est 4 × ' + x.m + ' = ' + 4 * x.m + '.', savoir: 'Il faut ' + 4 * x.m + ' points en tout. ' + x.n.join(' + ') + ' = ' + somme(x.n) + ', il en manque ' + x.x + '.' };
  };
  M.GEN.etendue = function (rnd) {
    var a = un(COUREURS, rnd), b = ent(rnd, 205, 330), e = ent(rnd, 12, 48), t = mele([b, b + e, b + ent(rnd, 3, e - 3)], rnd);
    return { t: 'choix', grille: grille(['Lancer 1', 'Lancer 2', 'Lancer 3'], [[a, A[a]].concat(t.map(function (x) { return cent(x) + N + 'm'; }))]), txt: 'Quel est l’écart entre le meilleur lancer de ' + A[a] + ' et le moins bon ?', rep: rep(e, [e * 10, e + 10, e - 10, e + 1], u('cm')),
      aide: 'Trouve la plus grande mesure et la plus petite. 1 m, c’est 100 cm.', savoir: cent(b + e) + ' m − ' + cent(b) + ' m = ' + e + ' cm. Plus l’écart est petit, plus on est régulier.' };
  };

  /* ───────── les graphiques ───────── */
  function barres(rnd) {
    var pas = un([2, 4, 10, 20], rnd), eq = tire(M.EQUIPES, 4, rnd), v = essais(function () { return eq.map(function () { return ent(rnd, 2, 10) * pas / 2; }); }, function (v) { return v.every(function (x, i) { return v.indexOf(x) === i; }) && v.some(function (x) { return x % pas; }); });
    return { s: 'barres', qui: eq.map(function (x) { return x[0]; }), noms: eq.map(function (x) { return x[1]; }), val: v, pas: pas };
  }
  M.GEN.barLire = function (rnd) {
    var g = barres(rnd), i = ent(rnd, 0, 3); while (g.val[i] % g.pas === 0) i = (i + 1) % 4; var v = g.val[i];
    return { t: 'choix', vue: g, txt: 'Combien de points ont marqués les ' + g.noms[i] + ' ?', rep: rep(v, [v + g.pas / 2, v - g.pas / 2, v + g.pas], nb), aide: 'Le haut de la barre est entre deux lignes. Une ligne de plus vaut ' + g.pas + ' points.', savoir: 'La barre s’arrête au milieu, entre ' + (v - g.pas / 2) + ' et ' + (v + g.pas / 2) + ' : c’est ' + v + '.' };
  };
  M.GEN.barEcart = function (rnd) {
    var g = barres(rnd), o = tire([0, 1, 2, 3], 2, rnd).sort(function (a, b) { return g.val[b] - g.val[a]; }), a = g.val[o[0]], b = g.val[o[1]], e = a - b;
    return { t: 'choix', vue: g, txt: 'Combien de points les ' + g.noms[o[0]] + ' ont-ils de plus que les ' + g.noms[o[1]] + ' ?', rep: rep(e, [a, e + g.pas / 2, e - g.pas / 2, e + g.pas], nb), aide: 'Lis les deux barres. Puis enlève la plus petite à la plus grande.', savoir: a + ' − ' + b + ' = ' + e + '. On lit d’abord les deux valeurs, puis on compare.' };
  };
  M.GEN.barMoyenne = function (rnd) {
    var g = barres(rnd), v = essais(function () { return g.val.map(function () { return ent(rnd, 2, 10) * g.pas / 2; }); }, function (v) { return v.every(function (x, i) { return v.indexOf(x) === i; }) && somme(v) % 4 === 0 && v.indexOf(somme(v) / 4) < 0; }), s, m;
    g.val = v; s = somme(v); m = s / 4;
    return { t: 'choix', vue: g, txt: 'Quelle est la moyenne des points de ces quatre équipes ?', rep: rep(m, [s, Math.max.apply(null, v), m + g.pas, m - g.pas], nb), aide: 'Lis les quatre barres, ajoute-les, puis divise le total par quatre.', savoir: v.join(' + ') + ' = ' + s + ', et ' + s + ' ÷ 4 = ' + m + '. Certaines barres dépassent, d’autres non.' };
  };
  function courbe(rnd) { // le cœur : il monte pendant la course, puis redescend
    var p = ent(rnd, 2, 4), y = [un([70, 80, 90], rnd)], i; for (i = 1; i <= 6; i++) y.push(i <= p ? y[i - 1] + 10 * ent(rnd, 1, 3) : Math.max(70, y[i - 1] - 10 * ent(rnd, 1, 3))); return { s: 'courbe', y: y };
  }
  M.GEN.courbeHaut = function (rnd) {
    var g = courbe(rnd), mx = Math.max.apply(null, g.y), i = g.y.indexOf(mx);
    return { t: 'choix', vue: g, txt: 'Voici le cœur de Bondi pendant une course. À quelle minute bat-il le plus vite ?', rep: rep(i, [i + 1, i - 1, 6, 5], function (x) { return 'Minute ' + x; }), aide: 'Cherche le point le plus haut. Puis descends tout droit jusqu’aux minutes.', savoir: 'À la minute ' + i + ', le cœur fait ' + mx + ' battements par minute. Ensuite, il se calme.' };
  };
  M.GEN.courbeMonte = function (rnd) {
    var g = courbe(rnd), i = Math.max(1, g.y.indexOf(Math.max.apply(null, g.y)) - ent(rnd, 0, 1)), e = g.y[i] - g.y[0];
    return { t: 'choix', vue: g, txt: 'De combien monte le cœur de Bondi entre la minute 0 et la minute ' + i + ' ?', rep: rep(e, [g.y[i], e + 10, e - 10, e + 20], nb), aide: 'Lis la hauteur des deux points. Chaque ligne vaut 20 battements.', savoir: 'De ' + g.y[0] + ' à ' + g.y[i] + ', il monte de ' + e + '. Les muscles demandent plus d’oxygène.' };
  };

  /* ───────── le championnat : 3 points la victoire, 1 le nul, 0 la défaite ───────── */
  function pts(x) { return 3 * x[0] + x[1]; }
  function bilan(rnd, m) { var g = ent(rnd, 0, m - 1), n = ent(rnd, 0, m - g); return [g, n, m - g - n]; }
  M.GEN.champPoints = function (rnd) {
    var e = un(M.EQUIPES, rnd), b = essais(function () { return bilan(rnd, 8); }, function (b) { return b[0] > 1 && b[1] > 0 && b[2] > 0; }), p = pts(b);
    return { t: 'choix', grille: grille(['Gagnés', 'Nuls', 'Perdus'], [[e[0], e[1]].concat(b.map(String))]), txt: 'Gagné : 3 points. Nul : 1 point. Perdu : 0. Combien de points pour les ' + e[1] + ' ?', rep: rep(p, [b[0] + b[1], 3 * (b[0] + b[1]), p + 1, p - 1], nb), aide: 'Multiplie les matchs gagnés par 3, puis ajoute 1 point par match nul.', savoir: b[0] + ' × 3 + ' + b[1] + ' = ' + p + '. Une victoire vaut autant que trois matchs nuls.' };
  };
  M.GEN.champPremier = function (rnd) {
    var eq = tire(M.EQUIPES, 3, rnd), b = essais(function () { return eq.map(function () { return bilan(rnd, 8); }); }, function (b) { var p = b.map(pts), mx = Math.max.apply(null, p), i = p.indexOf(mx), non = b.map(function (x) { return x[0] + x[1]; }); return p.filter(function (x) { return x === mx; }).length === 1 && non[i] < Math.max.apply(null, non); }), p = b.map(pts), i = p.indexOf(Math.max.apply(null, p));
    return { t: 'choix', fixe: true, grille: grille(['Gagnés', 'Nuls', 'Perdus'], eq.map(function (e, k) { return [e[0], e[1]].concat(b[k].map(String)); })), txt: 'Gagné : 3 points. Nul : 1 point. Perdu : 0. Qui est en tête ?', rep: eq.map(function (e, k) { return { img: e[0], mot: e[1], ok: k === i }; }), aide: 'Calcule les points de chaque équipe : 3 par victoire, 1 par match nul.', savoir: 'Les ' + eq[i][1] + ' ont ' + b[i][0] + ' × 3 + ' + b[i][1] + ' = ' + p[i] + ' points. Perdre moins souvent ne suffit pas.' };
  };
  M.GEN.champOrdre = function (rnd) {
    var eq = tire(M.EQUIPES, 4, rnd), p = ent(rnd, 9, 14), a = ent(rnd, 2, 7), l = mele([[p, a], [p, a - ent(rnd, 3, 9)], [p + ent(rnd, 1, 4), ent(rnd, -2, 3)], [p - ent(rnd, 1, 4), ent(rnd, 4, 9)]], rnd);
    var c = eq.map(function (e, i) { return { id: e[0], img: e[0], mot: e[1], val: l[i][0] + N + 'pts (' + (l[i][1] > 0 ? '+' : l[i][1] < 0 ? '−' : '') + Math.abs(l[i][1]) + ')', v: l[i][0] * 100 + l[i][1] }; });
    return { t: 'ordre', champ: true, places: RANGS, cartes: c, bon: c.slice().sort(function (x, y) { return y.v - x.v; }).map(function (x) { return x.id; }), txt: 'Classe les équipes. À égalité de points, on compare l’écart de buts, entre parenthèses.',
      aide: 'D’abord les points. Si deux équipes sont à égalité, +2 passe devant −1.', savoir: 'L’écart de buts, ce sont les buts marqués moins les buts reçus. Il départage les équipes à égalité.' };
  };
  M.GEN.champMatchs = function (rnd) {
    var n = ent(rnd, 4, 6), r = n * (n - 1) / 2;
    return { t: 'choix', img: 'coupe', nombre: n, txt: n + ' équipes se rencontrent toutes une seule fois. Combien de matchs faut-il organiser ?', rep: rep(r, [n * (n - 1), n * n, n, r + 1], nb), aide: 'Chaque équipe a ' + (n - 1) + ' adversaires. Mais A contre B et B contre A, c’est le même match.', savoir: n + ' × ' + (n - 1) + ' ÷ 2 = ' + r + ' matchs. On divise par deux pour ne pas compter deux fois le même.' };
  };
  M.GEN.champNuls = function (rnd) {
    var e = un(M.EQUIPES, rnd), g = ent(rnd, 2, 5), n = ent(rnd, 1, 4), p = 3 * g + n;
    return { t: 'choix', img: 'ballonFoot', champ2: [p, g], txt: 'Les ' + e[1] + ' ont ' + p + ' points, avec ' + g + ' victoires à 3 points. Combien de nuls à 1 point ?', rep: rep(n, [p - g, n + 1, n + 2, n - 1], nb), aide: 'Les victoires rapportent ' + g + ' × 3 = ' + 3 * g + ' points. Que reste-t-il ?', savoir: p + ' − ' + 3 * g + ' = ' + n + '. Les points qui restent viennent des matchs nuls.' };
  };

  /* ───────── les vitesses ───────── */
  M.GEN.vitTours = function (rnd) {
    var d = un([1200, 1600, 2000, 2400, 3000, 5000], rnd), t = d / 400;
    return { t: 'choix', img: 'chrono', piste: d, txt: 'Un tour de piste mesure 400 m. Combien de tours pour courir ' + nb(d) + ' m ?', rep: rep(t, [t + 1, d / 1000, t - 1, t * 2], u('tours')), aide: 'Deux tours font 800 m, et cinq tours font ' + nb(2000) + ' m. Continue.', savoir: nb(d) + ' ÷ 400 = ' + nb(t) + '.' + (t % 1 ? ' Le demi-tour fait 200 m : le départ n’est pas à l’arrivée.' : ' Les coureurs comptent leurs tours pour garder des forces.') };
  };
  M.GEN.vitMs = function (rnd) {
    var a = un(COUREURS, rnd), v = ent(rnd, 4, 9), t = un([5, 10, 20], rnd), d = v * t;
    return { t: 'choix', vue: { s: 'fiches', qui: [a], val: [d + ' m'] }, vit: [d, t], txt: A[a] + ' court ' + d + ' m en ' + t + ' secondes. Combien de mètres par seconde ?', rep: rep(v, [t, v + 1, v * 2, v - 1], u('m')), aide: 'Partage les ' + d + ' m entre les ' + t + ' secondes.', savoir: d + ' ÷ ' + t + ' = ' + v + '. La vitesse dit la distance parcourue en une seconde.' };
  };
  M.GEN.vitKmh = function (rnd) {
    var v = un([5, 10, 15], rnd), k = v * 3.6;
    return { t: 'choix', img: 'velo', kmh: v, txt: 'À ' + v + ' mètres par seconde, combien de kilomètres fait-on en une heure ?', rep: rep(k, [v * 6 / 10, v, v * 6, k + 10], u('km')), aide: 'En une minute : 60 × ' + v + ' = ' + nb(60 * v) + ' m. Et une heure, c’est 60 minutes.', savoir: 'Une heure, c’est ' + nb(3600) + ' secondes : ' + nb(3600 * v) + ' m, donc ' + k + ' km par heure.' };
  };
  M.GEN.vitTemps = function (rnd) {
    var v = un([4, 5, 6, 8], rnd), t = un([20, 30, 40, 50], rnd), d = v * t;
    return { t: 'choix', img: 'baskets', vit2: [d, v], txt: 'Il reste ' + d + ' m à courir, à ' + v + ' mètres par seconde. Combien de temps faut-il ?', rep: rep(t, [t + 10, t / 2, t * 2, d - v], u('s')), aide: 'En 10 secondes, on parcourt ' + 10 * v + ' m. Combien de fois dans ' + d + ' m ?', savoir: d + ' ÷ ' + v + ' = ' + t + ' secondes. Distance divisée par vitesse : on trouve le temps.' };
  };
  M.GEN.vitCompare = function (rnd) {
    var tr = tire(COUREURS, 3, rnd), l = essais(function () { return tr.map(function () { var v = ent(rnd, 4, 9), t = un([10, 20, 30], rnd); return [v * t, t, v]; }); }, function (l) { var v = l.map(function (x) { return x[2]; }), i = v.indexOf(Math.max.apply(null, v)); return v[0] !== v[1] && v[1] !== v[2] && v[0] !== v[2] && l[i][0] < Math.max.apply(null, l.map(function (x) { return x[0]; })); }), v = l.map(function (x) { return x[2]; }), i = v.indexOf(Math.max.apply(null, v));
    return { t: 'choix', fixe: true, grille: grille(['Distance', 'Temps'], tr.map(function (a, k) { return [a, A[a], l[k][0] + N + 'm', l[k][1] + N + 's']; })), txt: 'Les distances sont différentes. Qui court le plus vite ?', rep: qui(tr, function (k) { return k === i; }), aide: 'Cherche combien de mètres chacun fait en une seconde.', savoir: A[tr[i]] + ' fait ' + v[i] + ' m par seconde. Pour comparer des vitesses, on compare sur le même temps.' };
  };

  /* ───────── les horaires ───────── */
  M.GEN.horArrivee = function (rnd) {
    var d = ent(rnd, 8, 14) * 60 + 5 * ent(rnd, 7, 11), t = 60 * ent(rnd, 1, 2) + 5 * ent(rnd, 5, 10), f = d + t;
    return { t: 'choix', img: 'chrono', hor: [d, t], txt: 'La marche part à ' + heure(d) + ' et dure ' + heure(t) + '. À quelle heure arrive-t-elle ?', rep: rep(f, [f - 60, f + 40, f + 10, f - 20], heure), aide: 'Ajoute d’abord les heures, puis les minutes. 60 minutes font une heure de plus.', savoir: heure(d) + ' + ' + heure(t) + ' = ' + heure(f) + '. Dans les heures, on échange 60 minutes, pas 100 !' };
  };
  M.GEN.horDuree = function (rnd) {
    var d = ent(rnd, 9, 14) * 60 + 5 * ent(rnd, 6, 11), t = 60 * ent(rnd, 1, 2) + 5 * ent(rnd, 5, 9), f = d + t;
    return { t: 'choix', img: 'sifflet', hor2: [d, f], txt: 'Le match commence à ' + heure(d) + ' et finit à ' + heure(f) + '. Combien de temps dure-t-il ?', rep: rep(t, [t + 60, t + 40, t - 10, t + 10], heure), aide: 'Avance jusqu’à l’heure ronde, ' + heure(Math.ceil(d / 60) * 60) + ', puis jusqu’à la fin.', savoir: 'De ' + heure(d) + ' à ' + heure(f) + ', il y a ' + heure(t) + '. On passe par l’heure ronde pour ne pas se tromper.' };
  };
  M.GEN.horConv = function (rnd) {
    var m = 60 * ent(rnd, 1, 3) + ent(rnd, 5, 50), faux = Math.floor(m / 100) * 60 + m % 100;
    return { t: 'choix', img: 'baskets', conv: m, txt: 'Une course dure ' + m + ' minutes. Combien cela fait-il en heures et minutes ?', rep: rep(m, [m % 100 < 60 ? faux : m + 60, m + 40, m + 10, m - 20], heure), aide: '60 minutes font 1 heure, 120 minutes font 2 heures, 180 minutes font 3 heures.', savoir: m + ' = ' + Math.floor(m / 60) + ' × 60 + ' + m % 60 + '. Donc ' + heure(m) + '.' };
  };
  M.GEN.horOrdre = function (rnd) {
    var tr = tire(COUREURS, 4, rnd), t = essais(function () { return tr.map(function () { return ent(rnd, 52, 99); }); }, function (t) { return t.every(function (x, i) { return t.indexOf(x) === i; }) && t.filter(function (x) { return x > 60; }).length === 3 && Math.max(t[0], t[1]) > 62; });
    var c = tr.map(function (a, i) { return { id: a, img: a, mot: A[a], val: i < 2 || t[i] < 60 ? t[i] + N + 'min' : heure(t[i]), v: t[i] }; });
    return { t: 'ordre', duree: true, places: RANGS, cartes: c, bon: c.slice().sort(function (a, b) { return a.v - b.v; }).map(function (x) { return x.id; }), txt: 'Classe les coureurs de fond, du plus rapide au plus lent.', aide: 'Écris tous les temps en minutes. 1 h 05, c’est 60 + 5 = 65 minutes.', savoir: 'Pour comparer, on met tout dans la même unité. 1 h 10, c’est 70 minutes.' };
  };
  M.GEN.horPause = function (rnd) {
    var tr = ['Natation', 'Course', 'Judo'], ic = ['lunettes', 'baskets', 'judo'], h = ent(rnd, 8, 10) * 60 + 5 * ent(rnd, 0, 5), l = [0, 1, 2].map(function () { var d = h, f = d + 5 * ent(rnd, 8, 17); h = f + 5 * ent(rnd, 3, 9); return [d, f]; }), i = ent(rnd, 0, 1), p = l[i + 1][0] - l[i][1];
    return { t: 'choix', pause: i, grille: grille(['Début', 'Fin'], tr.map(function (n, k) { return [ic[k], n, heure(l[k][0]), heure(l[k][1])]; })), txt: (i ? 'Combien de temps de repos entre la course et le judo ?' : 'Combien de temps de repos entre la natation et la course ?'), rep: rep(p, [l[i + 1][0] - l[i][0], p + 10, p + 5, p + 40], u('min')),
      aide: 'Pars de la fin de la première épreuve, et va jusqu’au début de la suivante.', savoir: 'De ' + heure(l[i][1]) + ' à ' + heure(l[i + 1][0]) + ', il y a ' + p + ' minutes. De quoi boire et souffler !' };
  };

  /* ───────── les pourcentages ───────── */
  M.GEN.pctLire = function (rnd) {
    var n = un([10, 20, 25, 50], rnd), r = ent(rnd, Math.ceil(n * .3), Math.floor(n * .9)), p = r * 100 / n;
    return { t: 'choix', img: 'cible', pct: [r, n], txt: r + ' tirs réussis sur ' + n + '. Quel est le pourcentage de réussite ?', rep: rep(p, [r, 100 - p, p + 10, p - 5], u('%')), aide: 'Pour cent, c’est « sur 100 ». Avec ' + n + ' tirs, multiplie par ' + 100 / n + '.', savoir: r + ' sur ' + n + ', c’est comme ' + p + ' sur 100 : ' + p + N + '%.' };
  };
  M.GEN.pctMeilleur = function (rnd) {
    var tr = tire(COUREURS, 3, rnd), l = essais(function () { return tr.map(function () { var n = un([10, 20, 25, 50], rnd); return [ent(rnd, Math.ceil(n * .3), Math.floor(n * .9)), n]; }); }, function (l) { var p = l.map(function (x) { return x[0] * 100 / x[1]; }), i = p.indexOf(Math.max.apply(null, p)), t = p.slice().sort(function (a, b) { return b - a; }); return t[0] - t[1] >= 4 && l[i][0] < Math.max.apply(null, l.map(function (x) { return x[0]; })) && l[0][1] !== l[1][1]; }), p = l.map(function (x) { return x[0] * 100 / x[1]; }), i = p.indexOf(Math.max.apply(null, p));
    return { t: 'choix', fixe: true, pctm: true, grille: grille(['Réussis', 'Essais'], tr.map(function (a, k) { return [a, A[a], String(l[k][0]), String(l[k][1])]; })), txt: 'Qui a le meilleur pourcentage de tirs réussis ?', rep: qui(tr, function (k) { return k === i; }), aide: 'Imagine que chacun a fait 100 essais. Combien seraient réussis ?', savoir: A[tr[i]] + ' : ' + l[i][0] + ' sur ' + l[i][1] + ', cela fait ' + p[i] + N + '%. Le plus de tirs réussis ne suffit pas.' };
  };
  M.GEN.pctNombre = function (rnd) {
    var n = un([20, 40, 50, 60, 80], rnd), p = un([10, 25, 50, 75, 20], rnd), r = n * p / 100; if (r % 1) { p = 50; r = n / 2; }
    return { t: 'choix', img: 'ballonBasket', pctn: [p, n], txt: 'Bondi réussit ' + p + N + '% de ses ' + n + ' lancers. Combien de lancers réussis ?', rep: rep(r, [p, n - r, r + 5, r * 2], nb), aide: { 10: '10' + N + '%, c’est un dixième.', 20: '20' + N + '%, c’est deux dixièmes.', 25: '25' + N + '%, c’est un quart.', 50: '50' + N + '%, c’est la moitié.', 75: '75' + N + '%, c’est trois quarts.' }[p] + ' Cherche cette part de ' + n + '.', savoir: p + N + '% de ' + n + ', cela fait ' + r + '. Les autres, ' + (n - r) + ', sont manqués.' };
  };
  M.GEN.pctFraction = function (rnd) {
    var f = un([[1, 2], [1, 4], [3, 4], [1, 5], [2, 5], [3, 5], [4, 5]], rnd), k = ent(rnd, 3, 6), r = f[0] * k, n = f[1] * k, l = [[1, 2], [1, 4], [3, 4], [1, 5], [2, 5], [3, 5], [4, 5], [1, 3]].filter(function (x) { return x[0] * f[1] !== x[1] * f[0]; }), d = tire(l, 2, rnd);
    return { t: 'choix', img: 'cible', frac: [r, n], txt: r + ' flèches sur ' + n + ' sont dans la cible. Quelle fraction est-ce ?', rep: [{ mot: f.join('/'), ok: true }, { mot: d[0].join('/') }, { mot: d[1].join('/') }], aide: 'Fais des groupes de ' + k + ' flèches : combien de groupes en tout, et dans la cible ?', savoir: r + '/' + n + ' = ' + f.join('/') + '. On divise les deux nombres par ' + k + '.' };
  };

  /* ───────── les épreuves ───────── */
  M.MISSIONS[9] = [];
  function mission(id, nom, ico, teinte, retenir, manches) { M.MISSIONS[9].push(M.typo({ id: id, nom: nom, ico: ico, teinte: teinte, retenir: retenir, manches: manches })); }
  function g(nom) { return { gen: nom }; }
  mission('centiemes', 'Au centième près', 'chrono', '#64b5f6', 'un centième, c’est une seconde partagée en cent. On regarde les secondes, les dixièmes, les centièmes.', [
    { t: 'chrono', duree: 4.2, tol: 0.45, txt: 'Arrête le chrono pile quand Flèche passe la ligne d’arrivée.', savoir: 'À la main, on est précis au dixième. Pour le centième, on utilise des appareils.' }, g('centMin'), g('centOrdre'), g('centEcart'), g('record')]);
  mission('moyennes', 'Les moyennes', 'baskets', '#81c784', 'la moyenne, c’est le total partagé en parts égales. Elle résume plusieurs résultats en un seul.', [
    { t: 'moment', mode: 'longueur', zone: 0.16, duree: 2300, txt: 'D’abord, un beau saut ! Appuie quand Bondi est sur la planche.', savoir: 'Beau saut ! Un seul saut ne dit pas tout : on va regarder les moyennes.' }, g('moyenne'), g('moyMeilleure'), g('etendue'), g('moyManque')]);
  mission('graphiques', 'Les graphiques', 'coeur', '#e57373', 'avant de lire un graphique, on regarde ce que vaut une ligne. Il montre d’un coup les écarts.', [g('barLire'), g('barEcart'), g('courbeHaut'), g('courbeMonte'), g('barMoyenne')]);
  mission('championnat', 'Le championnat', 'ballonFoot', '#ffd54f', 'une victoire vaut 3 points, un nul 1 point. À égalité, l’écart de buts départage.', [g('champPoints'), g('champPremier'), g('champNuls'), g('champOrdre'), g('champMatchs')]);
  mission('vitesses', 'À toute vitesse', 'velo', '#4db6ac', 'la vitesse, c’est la distance parcourue en un temps choisi : une seconde, ou une heure.', [g('vitTours'), g('vitMs'), g('vitCompare'), g('vitTemps'), g('vitKmh')]);
  mission('horaires', 'Les horaires', 'sifflet', '#ffb74d', 'une heure, c’est 60 minutes. Pour calculer une durée, on passe par l’heure ronde.', [g('horConv'), g('horArrivee'), g('horDuree'), g('horPause'), g('horOrdre')]);
  mission('reussite', 'Pour cent', 'cible', '#ba68c8', 'un pourcentage, c’est une part sur 100. Il permet de comparer, même sans le même nombre d’essais.', [
    { t: 'lancer', cible: 0.68, tol: 0.1, periode: 2300, decor: 'cible', txt: 'Un lancer pour commencer. Appuie quand la flèche est dans le vert.', savoir: 'Dans la cible ! 1 sur 1, c’est 100 %. Mais il faut plus d’essais pour juger.' }, g('pctLire'), g('pctFraction'), g('pctNombre'), g('pctMeilleur')]);
  mission('finale', 'La grande finale', 'coupe', '#ff8a65', 'les nombres racontent le sport. Mais le plus beau, c’est de jouer ensemble et de faire de son mieux.', [
    { t: 'depart', txt: 'La finale commence. Attends le feu vert, puis pars !', aide: 'Faux départ ! Le feu était encore rouge. On recommence.', savoir: 'Un départ parfait, juste au signal.' }, g('centOrdre'),
    { t: 'moment', mode: 'relais', zone: 0.14, duree: 1950, txt: 'Le relais ! Appuie quand Roux est dans la zone jaune.', savoir: 'Le témoin est passé. Quelle équipe !' }, g('moyMeilleure'),
    { t: 'lancer', cible: 0.75, tol: 0.1, periode: 2200, decor: 'cible', txt: 'Le lancer final. Appuie quand la flèche est dans le vert.', savoir: 'En plein dans le mille !' }, g('champPremier')]);
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})();
