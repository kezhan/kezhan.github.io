// La ludothèque : les règles exactes des neuf jeux de l'étagère. Rien ici ne touche à la page : chaque jeu est un petit
// moteur pur, chargé par la page (window.Regles) et par node (verifier.js).
//
// Tous les jeux parlent la même langue :
//   nouveau(o)     une partie neuve. o.age ('4', '7' ou '9'), o.premier (0 ou 1 : qui commence), o.avantage (-1, ou le joueur
//                  qui reçoit un coup de pouce), o.rng (un hasard, Math.random par défaut)
//   coups(s)       les coups permis pour le joueur s.tour (liste vide si la partie est finie)
//   jouer(s, c)    la position après le coup c ; s n'est jamais modifiée
//   fin(s)         null tant qu'on joue, sinon { gagnant: 0, 1 ou -1 (égalité), … }
//   note(s, j)     une estimation de la position pour le joueur j (pour les jeux où l'ordinateur calcule)
//   touches(s, c)  ce qu'il faut toucher à l'écran, dans l'ordre, pour jouer c (par exemple le pion puis la case)
// Le joueur 0 est « Soleil », le joueur 1 est « Lune ».
(function (racine) {
  'use strict';
  var R = {};
  function plein(n, v) { var t = []; for (var i = 0; i < n; i++) t.push(v); return t; }
  function hasard(o) { return (o && o.rng) || Math.random; }
  function melanger(t, rng) { for (var i = t.length - 1; i > 0; i--) { var k = Math.floor(rng() * (i + 1)), x = t[i]; t[i] = t[k]; t[k] = x; } return t; }
  function premier(o) { return o && o.premier === 1 ? 1 : 0; }
  function avantage(o) { return o && (o.avantage === 0 || o.avantage === 1) ? o.avantage : -1; }

  /* ───────── le morpion : trois pions alignés sur une grille de 3 × 3 ───────── */
  var M_LIGNES = [[0, 1, 2], [3, 4, 5], [6, 7, 8], [0, 3, 6], [1, 4, 7], [2, 5, 8], [0, 4, 8], [2, 4, 6]];
  R.morpion = {
    LIGNES: M_LIGNES,
    // coup de pouce : le joueur aidé commence toujours
    nouveau: function (o) { var a = avantage(o); return { g: plein(9, -1), tour: a >= 0 ? a : premier(o), n: 0, der: -1, f: null }; },
    coups: function (s) { var l = []; if (s.f) return l; for (var i = 0; i < 9; i++) if (s.g[i] < 0) l.push({ a: i }); return l; },
    jouer: function (s, c) {
      var g = s.g.slice(), j = s.tour, f = null; g[c.a] = j;
      for (var k = 0; k < 8 && !f; k++) { var L = M_LIGNES[k]; if (g[L[0]] === j && g[L[1]] === j && g[L[2]] === j) f = { gagnant: j, ligne: L }; }
      if (!f && s.n === 8) f = { gagnant: -1 };
      return { g: g, tour: 1 - j, n: s.n + 1, der: c.a, f: f };
    },
    fin: function (s) { return s.f; },
    note: function () { return 0; },
    touches: function (s, c) { return ['c' + c.a]; }
  };

  /* ───────── quatre en ligne : une grille debout de 7 colonnes et 6 rangées, les pions tombent ───────── */
  var QW = 7, QH = 6, Q_FEN = [];
  (function () {
    for (var r = 0; r < QH; r++) for (var c = 0; c < QW; c++) [[0, 1], [1, 0], [1, 1], [1, -1]].forEach(function (d) {
      var r3 = r + 3 * d[0], c3 = c + 3 * d[1]; if (r3 < 0 || r3 >= QH || c3 < 0 || c3 >= QW) return;
      Q_FEN.push([0, 1, 2, 3].map(function (k) { return (r + k * d[0]) * QW + c + k * d[1]; }));
    });
  })();
  function qLigne(g, i, j, besoin) {
    var r0 = Math.floor(i / QW), c0 = i % QW, dirs = [[0, 1], [1, 0], [1, 1], [1, -1]];
    for (var d = 0; d < 4; d++) {
      var l = [i], k, r, c;
      for (k = 1; ; k++) { r = r0 + k * dirs[d][0]; c = c0 + k * dirs[d][1]; if (r < 0 || r >= QH || c < 0 || c >= QW || g[r * QW + c] !== j) break; l.push(r * QW + c); }
      for (k = 1; ; k++) { r = r0 - k * dirs[d][0]; c = c0 - k * dirs[d][1]; if (r < 0 || r >= QH || c < 0 || c >= QW || g[r * QW + c] !== j) break; l.unshift(r * QW + c); }
      if (l.length >= besoin) return l;
    }
    return null;
  }
  R.quatre = {
    W: QW, H: QH,
    // case = rangée × 7 + colonne, la rangée 0 est en bas. Coup de pouce : trois pions alignés suffisent au joueur aidé.
    nouveau: function (o) { var a = avantage(o), b = [4, 4]; if (a >= 0) b[a] = 3; return { g: plein(QW * QH, -1), h: plein(QW, 0), tour: premier(o), n: 0, der: -1, besoin: b, f: null }; },
    coups: function (s) { var l = []; if (s.f) return l; for (var k = 0; k < QW; k++) { var c = [3, 2, 4, 1, 5, 0, 6][k]; if (s.h[c] < QH) l.push({ c: c }); } return l; },
    jouer: function (s, c) {
      var g = s.g.slice(), h = s.h.slice(), j = s.tour, i = h[c.c] * QW + c.c, f = null; g[i] = j; h[c.c]++;
      var l = qLigne(g, i, j, s.besoin[j]);
      if (l) f = { gagnant: j, ligne: l }; else if (s.n + 1 === QW * QH) f = { gagnant: -1 };
      return { g: g, h: h, tour: 1 - j, n: s.n + 1, der: i, besoin: s.besoin, f: f };
    },
    fin: function (s) { return s.f; },
    note: function (s, j) {
      var v = 0, g = s.g, P = [0, 1, 6, 40, 0];
      for (var k = 0; k < Q_FEN.length; k++) {
        var F = Q_FEN[k], a = 0, b = 0;
        for (var q = 0; q < 4; q++) { var x = g[F[q]]; if (x === j) a++; else if (x >= 0) b++; }
        if (!b) v += P[a]; else if (!a) v -= P[b];
      }
      for (var r = 0; r < QH; r++) { var m = g[r * QW + 3]; if (m === j) v += 3; else if (m >= 0) v -= 3; }
      return v;
    },
    touches: function (s, c) { return ['k' + c.c]; }
  };

  /* ───────── les dames sur un petit damier de 6 × 6 ─────────
     Les pions avancent d'une case en diagonale et prennent en sautant, vers l'avant. La prise est obligatoire, et on
     continue de prendre tant que c'est possible. Un pion qui atteint le fond devient une dame : elle avance et recule
     d'une case, et prend dans les quatre directions. Qui ne peut plus jouer a perdu. */
  var DN = 6, D_TOUT = [[-1, -1], [-1, 1], [1, -1], [1, 1]], D_HAUT = [[-1, -1], [-1, 1]], D_BAS = [[1, -1], [1, 1]];
  function dRafle(b, pos, v, dirs, ch, pris, out) {
    var r = Math.floor(pos / DN), c = pos % DN, j = (v - 1) >> 1, trouve = false;
    for (var d = 0; d < dirs.length; d++) {
      var r2 = r + 2 * dirs[d][0], c2 = c + 2 * dirs[d][1];
      if (r2 < 0 || r2 >= DN || c2 < 0 || c2 >= DN) continue;
      var m = (r + dirs[d][0]) * DN + c + dirs[d][1], l = r2 * DN + c2;
      if (!b[m] || ((b[m] - 1) >> 1) === j || b[l]) continue;
      trouve = true;
      if (v % 2 === 1 && r2 === (j === 0 ? 0 : DN - 1)) { out.push({ ch: ch.concat(l), pris: pris.concat(m) }); continue; }   // promu : le coup s'arrête
      var nb = b.slice(); nb[pos] = 0; nb[m] = 0; nb[l] = v;
      dRafle(nb, l, v, dirs, ch.concat(l), pris.concat(m), out);
    }
    if (!trouve && pris.length) out.push({ ch: ch, pris: pris });
  }
  function dCoups(s) {
    var b = s.b, j = s.tour, prises = [], simples = [];
    if (s.f) return prises;
    for (var i = 0; i < DN * DN; i++) {
      var v = b[i]; if (!v || ((v - 1) >> 1) !== j) continue;
      var dirs = v % 2 === 0 ? D_TOUT : j === 0 ? D_HAUT : D_BAS, r = Math.floor(i / DN), c = i % DN;
      dRafle(b, i, v, dirs, [i], [], prises);
      if (prises.length) continue;
      for (var d = 0; d < dirs.length; d++) {
        var r1 = r + dirs[d][0], c1 = c + dirs[d][1];
        if (r1 >= 0 && r1 < DN && c1 >= 0 && c1 < DN && !b[r1 * DN + c1]) simples.push({ ch: [i, r1 * DN + c1], pris: [] });
      }
    }
    return prises.length ? prises : simples;
  }
  R.dames = {
    N: DN,
    // 0 vide, 1 pion de Soleil, 2 dame de Soleil, 3 pion de Lune, 4 dame de Lune. Soleil est en bas et monte.
    // Coup de pouce : l'autre joueur commence avec deux pions de moins.
    nouveau: function (o) {
      var b = plein(DN * DN, 0), a = avantage(o);
      for (var i = 0; i < DN * DN; i++) { var r = Math.floor(i / DN), c = i % DN; if ((r + c) % 2) { if (r < 2) b[i] = 3; else if (r > 3) b[i] = 1; } }
      if (a === 0) { b[1] = 0; b[5] = 0; } else if (a === 1) { b[30] = 0; b[34] = 0; }
      return { b: b, tour: premier(o), n: 0, calme: 0, der: null, f: null };
    },
    proprio: function (v) { return v ? (v - 1) >> 1 : -1; },
    coups: function (s) { return s._c || (s._c = dCoups(s)); },
    jouer: function (s, c) {
      var b = s.b.slice(), de = c.ch[0], a = c.ch[c.ch.length - 1], v = b[de], j = s.tour, promu = false;
      b[de] = 0; c.pris.forEach(function (m) { b[m] = 0; });
      if (v % 2 === 1 && Math.floor(a / DN) === (j === 0 ? 0 : DN - 1)) { v++; promu = true; }
      b[a] = v;
      var calme = c.pris.length || promu ? 0 : s.calme + 1;
      return { b: b, tour: 1 - j, n: s.n + 1, calme: calme, der: { ch: c.ch, pris: c.pris, promu: promu }, f: calme >= 40 ? { gagnant: -1, raison: 'calme' } : null };
    },
    fin: function (s) { return s.f || (this.coups(s).length ? null : { gagnant: 1 - s.tour, raison: 'bloque' }); },
    note: function (s, j) {
      var v = 0;
      for (var i = 0; i < DN * DN; i++) {
        var x = s.b[i]; if (!x) continue;
        var p = (x - 1) >> 1, r = Math.floor(i / DN), w = x % 2 === 0 ? 27 : 10 + (p === 0 ? DN - 1 - r : r);
        v += p === j ? w : -w;
      }
      return v;
    },
    touches: function (s, c) { return c.ch.map(function (i) { return 'c' + i; }); }
  };

  /* ───────── le jeu de Nim : un seul tas, on prend 1, 2 ou 3 cailloux, qui prend le dernier gagne ───────── */
  // étagère difficile : on prend jusqu'à 3, 4 ou 5 cailloux, et le secret change avec ce nombre. Soleil peut toujours gagner à coup sûr
  // (contre un adversaire qui ne se trompe jamais, un tas perdu d'avance ne laisserait aucune chance)
  function nimDur(tour, rng) {
    var max = 3 + Math.floor(rng() * 3), p = max + 1, n = p * (24 / p < 5 ? 3 : 4) + (tour === 0 ? 1 + Math.floor(rng() * max) : 0);
    return { n: n, depart: n, max: max, tour: tour, der: 0, coupsJoues: 0 };
  }
  R.nim = {
    // coup de pouce : le joueur aidé commence, sur un tas où celui qui commence peut gagner à coup sûr
    nouveau: function (o) {
      var rng = hasard(o), a = avantage(o), n = 12 + Math.floor(rng() * 6);
      if (o && String(o.age) === '9') return nimDur(a >= 0 ? a : premier(o), rng);
      if (a >= 0 && n % 4 === 0) n++;
      return { n: n, depart: n, max: 3, tour: a >= 0 ? a : premier(o), der: 0, coupsJoues: 0 };
    },
    coups: function (s) { var l = []; for (var k = 1; k <= s.max && k <= s.n; k++) l.push({ k: k }); return l; },
    jouer: function (s, c) { return { n: s.n - c.k, depart: s.depart, max: s.max, tour: 1 - s.tour, der: c.k, coupsJoues: s.coupsJoues + 1 }; },
    fin: function (s) { return s.n === 0 ? { gagnant: 1 - s.tour } : null; },
    // celui qui doit jouer devant un multiple de 4 a perdu si l'autre joue bien
    note: function (s, j) { var bon = s.n % (s.max + 1) !== 0; return (s.tour === j) === bon ? 500 : -500; },
    touches: function (s, c) { return ['s' + (s.n - c.k)]; }
  };

  /* ───────── l'awalé : 2 rangées de 6 trous, 4 graines par trou ─────────
     On prend toutes les graines d'un de ses trous et on les sème une à une dans les trous suivants, dans le sens inverse
     des aiguilles d'une montre. Si la dernière graine tombe chez l'adversaire et fait 2 ou 3, on récolte ce trou, et
     aussi les trous d'avant tant qu'ils font 2 ou 3. On ne laisse pas l'adversaire sans graines si on peut le nourrir,
     et une récolte qui lui prendrait tout ne compte pas. Gagne qui récolte plus de la moitié des graines. */
  function aFin(t, gr, total, n) {
    var j;
    for (j = 0; j < 2; j++) if (gr[j] * 2 > total) return { gagnant: j };
    if (gr[0] * 2 === total && gr[1] * 2 === total) return { gagnant: -1 };
    return n >= 200 ? 'partage' : null;
  }
  function aCoups(s) {
    var l = [], j = s.tour, base = j * 6, vide = true, i;
    if (s.f) return l;
    for (i = 0; i < 6; i++) if (s.t[(1 - j) * 6 + i]) vide = false;
    for (i = 0; i < 6; i++) { var g = s.t[base + i]; if (g && (!vide || g >= 6 - i)) l.push({ a: base + i }); }
    return l;
  }
  function aPartage(t, gr, total) {   // plus personne ne peut jouer : chacun garde les graines de sa rangée
    var g = gr.slice(), i;
    for (i = 0; i < 12; i++) g[i < 6 ? 0 : 1] += t[i];
    return { gagnant: g[0] > g[1] ? 0 : g[1] > g[0] ? 1 : -1, greniers: g, partage: true };
  }
  R.awale = {
    // trous 0 à 5 : la rangée de Soleil, de gauche à droite ; 6 à 11 : celle de Lune (on tourne en ajoutant 1).
    // Coup de pouce : le joueur aidé a déjà 4 graines dans son grenier.
    nouveau: function (o) { var a = avantage(o), gr = [0, 0]; if (a >= 0) gr[a] = 4; return { t: plein(12, 4), gr: gr, total: 48 + (a >= 0 ? 4 : 0), tour: premier(o), n: 0, der: null, f: null }; },
    coups: function (s) { return s._c || (s._c = aCoups(s)); },
    jouer: function (s, c) {
      var t = s.t.slice(), gr = s.gr.slice(), j = s.tour, n = t[c.a], pos = c.a, seme = [], pris = [];
      t[c.a] = 0;
      while (n) { pos = (pos + 1) % 12; if (pos === c.a) continue; t[pos]++; n--; seme.push(pos); }
      var adv = (1 - j) * 6, q = pos, gain = 0, reste = 0, i;
      while (q >= adv && q < adv + 6 && (t[q] === 2 || t[q] === 3)) { pris.push(q); gain += t[q]; q--; }
      for (i = 0; i < 6; i++) reste += t[adv + i];
      if (gain && gain === reste) pris = []; else { pris.forEach(function (p) { t[p] = 0; }); gr[j] += gain; }
      var ns = { t: t, gr: gr, total: s.total, tour: 1 - j, n: s.n + 1, der: { a: c.a, seme: seme, pris: pris }, f: null };
      var f = aFin(t, gr, s.total, ns.n);
      if (f === 'partage' || (!f && !aCoups(ns).length)) f = aPartage(t, gr, s.total);
      ns.f = f; return ns;
    },
    fin: function (s) { return s.f; },
    note: function (s, j) { return (s.gr[j] - s.gr[1 - j]) * 10; },
    touches: function (s, c) { return ['t' + c.a]; }
  };

  /* ───────── le jeu du moulin : 24 points, 9 pions chacun ─────────
     D'abord on pose ses pions un par un. Quand tout est posé, on glisse un pion vers un point voisin libre. Trois pions
     alignés sur un trait forment un moulin : on retire alors un pion adverse (jamais dans un moulin, sauf s'ils y sont
     tous). Avec seulement trois pions, on peut sauter n'importe où. Qui n'a plus que deux pions, ou ne peut plus bouger,
     a perdu. */
  var L_VOISINS = [[1, 9], [0, 2, 4], [1, 14], [4, 10], [1, 3, 5, 7], [4, 13], [7, 11], [4, 6, 8], [7, 12], [0, 10, 21], [3, 9, 11, 18], [6, 10, 15],
    [8, 13, 17], [5, 12, 14, 20], [2, 13, 23], [11, 16], [15, 17, 19], [12, 16], [10, 19], [16, 18, 20, 22], [13, 19], [9, 22], [19, 21, 23], [14, 22]];
  var L_MOULINS = [[0, 1, 2], [3, 4, 5], [6, 7, 8], [9, 10, 11], [12, 13, 14], [15, 16, 17], [18, 19, 20], [21, 22, 23],
    [0, 9, 21], [3, 10, 18], [6, 11, 15], [1, 4, 7], [16, 19, 22], [8, 12, 17], [5, 13, 20], [2, 14, 23]];
  var L_XY = [[0, 0], [3, 0], [6, 0], [1, 1], [3, 1], [5, 1], [2, 2], [3, 2], [4, 2], [0, 3], [1, 3], [2, 3], [4, 3], [5, 3], [6, 3], [2, 4], [3, 4], [4, 4], [1, 5], [3, 5], [5, 5], [0, 6], [3, 6], [6, 6]];
  var L_DE = plein(24, null).map(function (_, i) { return L_MOULINS.filter(function (m) { return m.indexOf(i) >= 0; }); });
  function lDans(p, i) { var j = p[i], M = L_DE[i]; return (p[M[0][0]] === j && p[M[0][1]] === j && p[M[0][2]] === j) || (p[M[1][0]] === j && p[M[1][1]] === j && p[M[1][2]] === j); }
  function lCoups(s) {
    var l = [], p = s.p, j = s.tour, adv = 1 - j, i, a, k;
    if (s.f) return l;
    function essai(de, a) {
      p[a] = j; if (de >= 0) p[de] = -1;
      if (lDans(p, a)) {
        var libres = [], tous = [];
        for (var x = 0; x < 24; x++) if (p[x] === adv) { tous.push(x); if (!lDans(p, x)) libres.push(x); }
        if (!libres.length) libres = tous;
        if (!libres.length) l.push({ de: de, a: a, x: -1 }); else libres.forEach(function (x) { l.push({ de: de, a: a, x: x }); });
      } else l.push({ de: de, a: a, x: -1 });
      p[a] = -1; if (de >= 0) p[de] = j;
    }
    if (s.main[j] > 0) { for (a = 0; a < 24; a++) if (p[a] < 0) essai(-1, a); }
    else for (i = 0; i < 24; i++) {
      if (p[i] !== j) continue;
      if (s.reste[j] === 3) { for (a = 0; a < 24; a++) if (p[a] < 0) essai(i, a); }
      else for (k = 0; k < L_VOISINS[i].length; k++) if (p[L_VOISINS[i][k]] < 0) essai(i, L_VOISINS[i][k]);
    }
    return l;
  }
  R.moulin = {
    VOISINS: L_VOISINS, MOULINS: L_MOULINS, XY: L_XY, dansMoulin: lDans,
    // coup de pouce : l'autre joueur n'a que 7 pions à poser
    nouveau: function (o) { var a = avantage(o), m = [9, 9]; if (a >= 0) m[1 - a] = 7; return { p: plein(24, -1), main: m, reste: [0, 0], tour: premier(o), n: 0, calme: 0, der: null, f: null }; },
    phase: function (s, j) { return s.main[j] > 0 ? 'pose' : s.reste[j] === 3 ? 'vol' : 'glisse'; },
    coups: function (s) { return s._c || (s._c = lCoups(s)); },
    jouer: function (s, c) {
      var p = s.p.slice(), main = s.main.slice(), reste = s.reste.slice(), j = s.tour, adv = 1 - j, f = null;
      if (c.de >= 0) p[c.de] = -1; else { main[j]--; reste[j]++; }
      p[c.a] = j;
      if (c.x >= 0) { p[c.x] = -1; reste[adv]--; }
      var moulin = lDans(p, c.a), calme = moulin || main[0] || main[1] ? 0 : s.calme + 1;
      if (main[adv] + reste[adv] < 3) f = { gagnant: j, raison: 'pions' };
      else if (calme >= 50) f = { gagnant: -1, raison: 'calme' };
      return { p: p, main: main, reste: reste, tour: adv, n: s.n + 1, calme: calme, der: { de: c.de, a: c.a, x: c.x, moulin: moulin }, f: f };
    },
    fin: function (s) { return s.f || (this.coups(s).length ? null : { gagnant: 1 - s.tour, raison: 'bloque' }); },
    note: function (s, j) {
      var p = s.p, v = 14 * (s.main[j] + s.reste[j] - s.main[1 - j] - s.reste[1 - j]), i, k;
      for (k = 0; k < 16; k++) {   // deux pions et un point libre sur un même trait : un moulin qui se prépare
        var M = L_MOULINS[k], a = 0, b = 0;
        for (i = 0; i < 3; i++) { if (p[M[i]] === j) a++; else if (p[M[i]] >= 0) b++; }
        if (a === 2 && !b) v += 3; else if (b === 2 && !a) v -= 3; else if (a === 3) v += 2; else if (b === 3) v -= 2;
      }
      if (!s.main[0] && !s.main[1]) for (i = 0; i < 24; i++) {
        if (p[i] < 0) continue;
        for (k = 0; k < L_VOISINS[i].length; k++) if (p[L_VOISINS[i][k]] < 0) v += p[i] === j ? 1 : -1;
      }
      return v;
    },
    touches: function (s, c) { var t = []; if (c.de >= 0) t.push('p' + c.de); t.push('p' + c.a); if (c.x >= 0) t.push('p' + c.x); return t; }
  };

  /* ───────── le jeu de mémoire : retrouver les paires ─────────
     À son tour, on retourne deux cartes. Pareilles : on les gagne et on rejoue. Différentes : on les repose, à l'autre. */
  R.memoire = {
    MOTIFS: 10,
    // 6 paires à 4 ans, 10 paires à 7 ans. Coup de pouce : le joueur aidé part avec une paire d'avance (deux à 7 ans).
    nouveau: function (o) {
      var rng = hasard(o), paires = o && o.paires ? o.paires : o && String(o.age) === '4' ? 6 : 10, a = avantage(o), c = [], k, bonus = [0, 0];
      var motifs = melanger(plein(10, 0).map(function (_, i) { return i; }), rng).slice(0, paires);
      for (k = 0; k < paires; k++) c.push(motifs[k], motifs[k]);
      melanger(c, rng);
      if (a >= 0) bonus[a] = paires >= 10 ? 2 : 1;
      return { c: c, e: plein(c.length, 0), vu: plein(c.length, 0), o: -1, rate: null, tour: premier(o), sc: [0, 0], bonus: bonus, n: 0, der: -1 };
    },
    coups: function (s) { var l = []; for (var i = 0; i < s.c.length; i++) if (!s.e[i] && i !== s.o) l.push({ a: i }); return l; },
    jouer: function (s, c) {
      var e = s.e.slice(), vu = s.vu.slice(), sc = s.sc.slice(), j = s.tour, o = -1, rate = null, tour = j;
      vu[c.a] = 1;
      if (s.o < 0) o = c.a;
      else if (s.c[s.o] === s.c[c.a]) { e[s.o] = e[c.a] = j + 1; sc[j]++; }
      else { rate = [s.o, c.a]; tour = 1 - j; }
      return { c: s.c, e: e, vu: vu, o: o, rate: rate, tour: tour, sc: sc, bonus: s.bonus, n: s.n + 1, der: c.a };
    },
    fin: function (s) {
      for (var i = 0; i < s.e.length; i++) if (!s.e[i]) return null;
      var a = s.sc[0] + s.bonus[0], b = s.sc[1] + s.bonus[1];
      return { gagnant: a > b ? 0 : b > a ? 1 : -1, points: [a, b] };
    },
    note: function (s, j) { return s.sc[j] + s.bonus[j] - s.sc[1 - j] - s.bonus[1 - j]; },
    touches: function (s, c) { return ['m' + c.a]; }
  };

  /* ───────── les dominos ─────────
     On pose à son tour un domino dont un côté porte le même nombre qu'un bout de la chaîne. Si on ne peut pas, on pioche ;
     si la pioche est vide, on passe. Gagne qui pose son dernier domino. Si tout le monde est bloqué, gagne qui garde le
     moins de points. */
  function oCoups(s) {
    var l = [], m = s.mains[s.tour], i;
    if (oFin(s)) return l;
    if (!s.ch.length) { for (i = 0; i < m.length; i++) l.push({ d: i, cote: 'd' }); return l; }
    var G = s.ch[0][0], D = s.ch[s.ch.length - 1][1];
    for (i = 0; i < m.length; i++) {
      var a = m[i][0], b = m[i][1];
      if (a === D || b === D) l.push({ d: i, cote: 'd' });
      if (G !== D && (a === G || b === G)) l.push({ d: i, cote: 'g' });
    }
    if (!l.length) l.push(s.pioche.length ? { pioche: true } : { passe: true });
    return l;
  }
  function oPoints(m) { return m.reduce(function (t, d) { return t + d[0] + d[1]; }, 0); }
  function oFin(s) {
    for (var j = 0; j < 2; j++) if (!s.mains[j].length) return { gagnant: j };
    if (s.passes >= 2) { var a = oPoints(s.mains[0]), b = oPoints(s.mains[1]); return { gagnant: a < b ? 0 : b < a ? 1 : -1, bloque: true, points: [a, b] }; }
    return null;
  }
  R.dominos = {
    points: oPoints,
    // jeu jusqu'au double-quatre à 4 ans (5 dominos chacun), jusqu'au double-six à 7 ans (7 chacun).
    // Coup de pouce : l'autre joueur commence avec deux dominos de plus.
    nouveau: function (o) {
      var rng = hasard(o), max = o && o.max ? o.max : o && String(o.age) === '4' ? 4 : 6, a = avantage(o), tous = [], i, k;
      for (i = 0; i <= max; i++) for (k = i; k <= max; k++) tous.push([i, k]);
      melanger(tous, rng);
      var n = max === 6 ? 7 : 5, mains = [tous.splice(0, n + (a === 1 ? 2 : 0)), tous.splice(0, n + (a === 0 ? 2 : 0))];
      return { max: max, mains: mains, pioche: tous, ch: [], tour: premier(o), passes: 0, n: 0, der: null };
    },
    coups: oCoups,
    jouer: function (s, c) {
      var j = s.tour, mains = [s.mains[0].slice(), s.mains[1].slice()], pioche = s.pioche, ch = s.ch, tour = 1 - j, passes = 0, der;
      if (c.pioche) { pioche = pioche.slice(); mains[j].push(pioche.pop()); tour = j; passes = s.passes; der = { pioche: true, j: j }; }
      else if (c.passe) { passes = s.passes + 1; der = { passe: true, j: j }; }
      else {
        var d = mains[j].splice(c.d, 1)[0]; ch = ch.slice();
        if (!ch.length) ch.push(d.slice());
        else if (c.cote === 'd') { var D = ch[ch.length - 1][1]; ch.push(d[0] === D ? [d[0], d[1]] : [d[1], d[0]]); }
        else { var G = ch[0][0]; ch.unshift(d[1] === G ? [d[0], d[1]] : [d[1], d[0]]); }
        der = { cote: ch.length === 1 ? 'd' : c.cote, j: j };
      }
      return { max: s.max, mains: mains, pioche: pioche, ch: ch, tour: tour, passes: passes, n: s.n + 1, der: der };
    },
    fin: oFin,
    note: function (s, j) { return oPoints(s.mains[1 - j]) - oPoints(s.mains[j]); },
    // un domino qui va des deux côtés demande de choisir le bout
    touches: function (s, c) {
      if (c.pioche) return ['pioche'];
      if (c.passe) return ['passe'];
      var deux = oCoups(s).filter(function (x) { return x.d === c.d; }).length > 1;
      return deux ? ['d' + c.d, 'b' + c.cote] : ['d' + c.d];
    }
  };

  /* ───────── les petits chevaux, en version courte ─────────
     Chacun a deux chevaux à l'écurie. On lance le dé et on avance un de ses chevaux d'autant de cases. Tomber sur un
     cheval adverse le renvoie à son écurie. On ne s'arrête pas sur son propre cheval. Un 6 : on rejoue. Gagne qui fait
     faire un tour complet de piste à ses deux chevaux. */
  function hCase(s, j, p) { return (j * s.piste / 2 + p) % s.piste; }
  function hCoups(s) {
    var l = [], ch = s.ch[s.tour], k;
    if (hFin(s)) return l;
    for (k = 0; k < 2; k++) {
      var p = ch[k]; if (p >= s.piste) continue;
      if (k === 1 && ch[0] === p) continue;                       // deux chevaux à l'écurie : c'est le même coup
      var q = p + s.de; if (q < s.piste && ch[1 - k] === q) continue;   // la case est prise par son autre cheval
      l.push({ c: k });
    }
    if (!l.length) l.push({ passe: true });
    return l;
  }
  function hFin(s) { for (var j = 0; j < 2; j++) if (s.ch[j][0] >= s.piste && s.ch[j][1] >= s.piste) return { gagnant: j }; return null; }
  R.chevaux = {
    caseDe: hCase,
    // position d'un cheval : -1 à l'écurie, 0 à piste-1 sur la piste (comptée depuis sa porte), piste = arrivé.
    // Piste de 16 cases à 4 ans, de 24 à 7 ans. Coup de pouce : un cheval du joueur aidé est déjà en route.
    nouveau: function (o) {
      var rng = hasard(o), piste = o && o.piste ? o.piste : o && String(o.age) === '4' ? 16 : 24, a = avantage(o), ch = [[-1, -1], [-1, -1]];
      if (a >= 0) ch[a][0] = Math.floor(piste / 3);
      return { piste: piste, ch: ch, tour: premier(o), de: 1 + Math.floor(rng() * 6), n: 0, der: null };
    },
    coups: hCoups,
    jouer: function (s, c, rng) {
      rng = rng || Math.random;
      var j = s.tour, ch = [s.ch[0].slice(), s.ch[1].slice()], der = { j: j, de: s.de, passe: !!c.passe };
      if (!c.passe) {
        var q = Math.min(s.piste, ch[j][c.c] + s.de); der.c = c.c; der.avant = ch[j][c.c]; ch[j][c.c] = q;
        if (q < s.piste) for (var k = 0; k < 2; k++) if (ch[1 - j][k] >= 0 && ch[1 - j][k] < s.piste && hCase(s, 1 - j, ch[1 - j][k]) === hCase(s, j, q)) { ch[1 - j][k] = -1; der.pris = k; }
      }
      var ns = { piste: s.piste, ch: ch, tour: j, de: 0, n: s.n + 1, der: der };
      if (!(s.de === 6 && !hFin(ns))) ns.tour = 1 - j;
      ns.de = 1 + Math.floor(rng() * 6);
      return ns;
    },
    fin: hFin,
    note: function (s, j) { return s.ch[j][0] + s.ch[j][1] - s.ch[1 - j][0] - s.ch[1 - j][1]; },
    touches: function (s, c) { return c.passe ? ['passe'] : ['h' + s.tour + c.c]; }
  };

  R.LISTE = ['memoire', 'morpion', 'dominos', 'chevaux', 'quatre', 'dames', 'nim', 'awale', 'moulin'];
  R.melanger = melanger;
  if (typeof module !== 'undefined' && module.exports) module.exports = R; else racine.Regles = R;
})(typeof window !== 'undefined' ? window : this);
