// La ludothèque : les quatre adversaires de l'ordinateur, et le conseil « montre-moi un bon coup ».
//   niveau 1, « très gentil » : joue presque au hasard, oublie les cartes, laisse passer les occasions ;
//   niveau 2, « malin »       : voit un coup d'avance, se trompe encore de temps en temps ;
//   niveau 3, « réfléchi »    : calcule plusieurs coups d'avance (jamais plus d'un tiers de seconde) ;
//   niveau 4, « championne »  : étagère difficile seulement. Elle calcule plus loin et plus longtemps (deux tiers de seconde).
// Les jeux où tout est visible (morpion, quatre en ligne, dames, Nim, awalé, moulin) passent par la même recherche ;
// la mémoire, les dominos et les petits chevaux ont chacun leur façon de choisir. L'ordinateur ne triche jamais : il ne
// regarde ni les cartes retournées, ni la main de l'autre, ni la pioche.
// Chargé par la page (window.IA) et par node (verifier.js).
(function (racine) {
  'use strict';
  var R = typeof module !== 'undefined' && module.exports ? require('./regles.js') : racine.Regles;
  var GAGNE = 100000, PROFONDEUR = { morpion: 9, quatre: 8, dames: 10, nim: 4, awale: 10, moulin: 6 }, LOIN = { quatre: 20, dames: 24, nim: 30, awale: 20, moulin: 12 };
  function auHasard(t, rng) { return t[Math.floor(rng() * t.length)]; }

  /* ───────── la recherche (minimax avec élagage) ───────── */
  function valeur(J, s, moi, prof, a, b, pli, st) {
    var f = J.fin(s);
    if (f) return f.gagnant === moi ? GAGNE - pli : f.gagnant < 0 ? 0 : pli - GAGNE;
    if (prof <= 0 || st.stop) return J.note(s, moi);
    if (st.limite && (++st.n & 127) === 0 && Date.now() > st.limite) { st.stop = true; return J.note(s, moi); }
    var cs = J.coups(s), max = s.tour === moi, v = max ? -Infinity : Infinity;
    for (var i = 0; i < cs.length; i++) {
      var w = valeur(J, J.jouer(s, cs[i]), moi, prof - 1, a, b, pli + 1, st);
      if (max) { if (w > v) v = w; if (v > a) a = v; } else { if (w < v) v = w; if (v < b) b = v; }
      if (a >= b) break;
    }
    return v;
  }
  // la valeur exacte de chaque coup possible, à la profondeur donnée ; null si le temps a manqué
  function noter(J, s, cs, prof, st) {
    var r = [];
    for (var i = 0; i < cs.length; i++) {
      var v = valeur(J, J.jouer(s, cs[i]), s.tour, prof - 1, -Infinity, Infinity, 1, st);
      if (st.stop) return null;
      r.push({ c: cs[i], v: v });
    }
    r.sort(function (x, y) { return y.v - x.v; });
    return r;
  }
  // la même chose, bien plus vite : un coup qui ne vaut pas le meilleur déjà vu n'est pas calculé jusqu'au bout (sa note est un maximum)
  function noterVite(J, s, cs, prof, st) {
    var r = [], haut = -Infinity;
    for (var i = 0; i < cs.length; i++) {
      var v = valeur(J, J.jouer(s, cs[i]), s.tour, prof - 1, haut - 1, Infinity, 1, st);
      if (st.stop) return null;
      if (v > haut) haut = v;
      r.push({ c: cs[i], v: v });
    }
    r.sort(function (x, y) { return y.v - x.v; });
    return r;
  }
  function meilleurs(notes) { return notes.filter(function (x) { return x.v === notes[0].v; }).map(function (x) { return x.c; }); }
  // aux dames, la championne qui a l'avantage échange des pions et s'approche, au lieu de tourner en rond jusqu'à l'égalité
  var DAMES = { coups: R.dames.coups, jouer: R.dames.jouer, fin: R.dames.fin, note: function (s, j) {
    var N = R.dames.N, v = 0, nb = [0, 0], pos = [[], []], i, p, r, d = 0;
    for (i = 0; i < N * N; i++) { var x = s.b[i]; if (!x) continue; p = (x - 1) >> 1; r = Math.floor(i / N); nb[p] += x % 2 ? 100 : 230; pos[p].push(i); if (x % 2) v += (p === j ? 1 : -1) * ((p === 0 ? N - 1 - r : r) * 6 + (r === (p === 0 ? N - 1 : 0) ? 14 : 0)); }
    var ecart = nb[j] - nb[1 - j]; v += ecart + Math.round(ecart * 60 / (nb[0] + nb[1] + 1));
    if (ecart) { pos[0].forEach(function (a) { pos[1].forEach(function (b) { d += Math.max(Math.abs((a / N | 0) - (b / N | 0)), Math.abs(a % N - b % N)); }); }); v -= (ecart > 0 ? 3 : -3) * d / (pos[0].length * pos[1].length || 1); }
    return v;
  } };
  function calcule(id, s, niveau, rng, ms, parfait) {
    var J = id === 'dames' && niveau === 4 ? DAMES : R[id], cs = J.coups(s);
    if (cs.length < 2) return cs[0] || null;
    if (niveau === 1) return rng() < 0.2 ? auHasard(meilleurs(noter(J, s, cs, 1, {})), rng) : auHasard(cs, rng);
    if (niveau === 2) return rng() < 0.2 ? auHasard(cs, rng) : auHasard(meilleurs(noter(J, s, cs, 2, {})), rng);
    // réfléchi : de plus en plus profond tant qu'il reste du temps ; les coups sont retriés d'un tour sur l'autre
    var fort = niveau === 4, st = { limite: Date.now() + (ms || (fort ? 650 : 280)), n: 0, stop: false }, bon = noter(J, s, cs, 1, {}), max = (fort && LOIN[id]) || PROFONDEUR[id] || 6;
    // au morpion, qui calcule tout ne perd jamais : la troisième étoile serait impossible. Une fois sur deux, il ne voit que le coup suivant
    // (il pare encore les menaces, mais on peut le battre en préparant deux lignes à la fois). Le conseil, lui, ne se trompe pas.
    if (id === 'morpion' && !parfait && rng() < 0.5) max = 2;
    for (var p = 2; p <= max; p++) {
      var essai = (fort ? noterVite : noter)(J, s, bon.map(function (x) { return x.c; }), p, st);
      if (!essai) break;
      bon = essai;
      if (Math.abs(bon[0].v) > GAGNE - 100 && bon[0].v > 0) break;   // un gain forcé est trouvé : inutile de chercher plus loin
    }
    return auHasard(meilleurs(bon), rng);
  }

  // la championne à quatre en ligne : la même recherche, écrite sur une seule grille qu'on remplit et qu'on vide, pour voir deux fois plus loin.
  // Elle préfère aussi les trois pions dont la case manquante est à la bonne hauteur (impaire pour qui a commencé, paire pour l'autre).
  function quatreFort(s, rng, ms) {
    var W = 7, H = 6, g = s.g.slice(), h = s.h.slice(), ORDRE = [3, 2, 4, 1, 5, 0, 6], moi = s.tour, limite = Date.now() + (ms || 650), n = 0, stop = false, DIRS = [[0, 1], [1, 0], [1, 1], [1, -1]], un = s.n % 2 ? 1 - moi : moi, FEN = [], r, c, d;
    for (r = 0; r < H; r++) for (c = 0; c < W; c++) for (d = 0; d < 4; d++) { var r3 = r + 3 * DIRS[d][0], c3 = c + 3 * DIRS[d][1]; if (r3 < H && c3 >= 0 && c3 < W) FEN.push([0, 1, 2, 3].map(function (k) { return (r + k * DIRS[d][0]) * W + c + k * DIRS[d][1]; })); }
    function aligne(r, c, j) {
      for (var d = 0; d < 4; d++) {
        var a = DIRS[d][0], b = DIRS[d][1], k = 1, x = r + a, y = c + b;
        while (x < H && y >= 0 && y < W && g[x * W + y] === j) { k++; x += a; y += b; }
        x = r - a; y = c - b;
        while (x >= 0 && y >= 0 && y < W && g[x * W + y] === j) { k++; x -= a; y -= b; }
        if (k >= s.besoin[j]) return true;
      }
      return false;
    }
    function estime(j) {
      var v = 0, i, q, F, a, b, vide, x;
      for (i = 0; i < FEN.length; i++) {
        F = FEN[i]; a = b = 0; vide = -1;
        for (q = 0; q < 4; q++) { x = g[F[q]]; if (x === j) a++; else if (x >= 0) b++; else vide = F[q]; }
        if (a && b) continue;
        var qui = a ? j : 1 - j, k = a || b, w = k === 3 ? ((vide / W | 0) % 2 === 0) === (qui === un) ? 60 : 25 : k === 2 ? 6 : k;
        v += a ? w : -w;
      }
      return v;
    }
    function cherche(j, prof, a, b, pli) {
      if (s.n + pli === W * H) return 0;
      if (prof <= 0) return estime(j);
      if ((++n & 1023) === 0 && Date.now() > limite) stop = true;
      if (stop) return 0;
      for (var i = 0; i < W; i++) {
        var c = ORDRE[i], r = h[c]; if (r >= H) continue;
        g[r * W + c] = j; h[c]++;
        var v = aligne(r, c, j) ? GAGNE - pli : -cherche(1 - j, prof - 1, -b, -a, pli + 1);
        g[r * W + c] = -1; h[c]--;
        if (v > a) a = v;
        if (a >= b) break;
      }
      return a;
    }
    var bon = null, ordre = ORDRE.filter(function (c) { return h[c] < H; });
    for (var p = 2; p <= W * H - s.n + 1; p++) {
      var haut = -Infinity, l = [];
      for (var i = 0; i < ordre.length && !stop; i++) {
        c = ordre[i]; r = h[c]; g[r * W + c] = moi; h[c]++;
        var v = aligne(r, c, moi) ? GAGNE : -cherche(1 - moi, p - 1, -Infinity, haut === -Infinity ? Infinity : 1 - haut, 1);
        g[r * W + c] = -1; h[c]--;
        if (v > haut) haut = v;
        l.push({ c: c, v: v });
      }
      if (stop) break;
      l.sort(function (x, y) { return y.v - x.v; });
      bon = l; ordre = l.map(function (x) { return x.c; });
      if (Math.abs(haut) > GAGNE - 100) break;
    }
    if (!bon) return { c: ordre[0] };
    var m = bon.filter(function (x) { return x.v === bon[0].v; });
    return { c: auHasard(m, rng).c };
  }

  /* ───────── la mémoire : l'ordinateur se souvient plus ou moins bien des cartes déjà vues ───────── */
  function memoire(s, niveau, rng) {
    var p = [0.15, 0.55, 1, 1][niveau - 1], connues = [], neuves = [], cachees = [], i, k;
    for (i = 0; i < s.c.length; i++) {
      if (s.e[i] || i === s.o) continue;
      cachees.push(i);
      if (!s.vu[i]) neuves.push(i); else if (rng() < p) connues.push(i);
    }
    if (s.o >= 0) {
      for (k = 0; k < connues.length; k++) if (s.c[connues[k]] === s.c[s.o]) return { a: connues[k] };
      return { a: auHasard(neuves.length ? neuves : cachees, rng) };
    }
    for (i = 0; i < connues.length; i++) for (k = i + 1; k < connues.length; k++) if (s.c[connues[i]] === s.c[connues[k]]) return { a: connues[i] };
    return { a: auHasard(neuves.length ? neuves : cachees, rng) };
  }

  /* ───────── les dominos ───────── */
  function dominos(s, niveau, rng) {
    var J = R.dominos, cs = J.coups(s), j = s.tour, main = s.mains[j];
    if (cs.length < 2 || niveau === 1) return auHasard(cs, rng);
    if (niveau === 4) return dominosFort(s, cs, rng);
    // ce que l'ordinateur n'a pas vu : ni dans sa main, ni dans la chaîne
    var vus = {}, cache = [], a, b;
    main.concat(s.ch).forEach(function (d) { vus[Math.min(d[0], d[1]) + '-' + Math.max(d[0], d[1])] = 1; });
    for (a = 0; a <= s.max; a++) { cache[a] = 0; for (b = 0; b <= s.max; b++) if (!vus[Math.min(a, b) + '-' + Math.max(a, b)]) cache[a]++; }
    var notes = cs.map(function (c) {
      var d = main[c.d], v = d[0] + d[1] + (d[0] === d[1] ? 3 : 0);   // se défaire des gros dominos et des doubles
      if (niveau === 3) {
        var ns = J.jouer(s, c), bouts = ns.ch.length ? [ns.ch[0][0], ns.ch[ns.ch.length - 1][1]] : [];
        ns.mains[j].forEach(function (x) { bouts.forEach(function (q) { if (x[0] === q || x[1] === q) v += 2.5; }); });   // garder de quoi rejouer
        bouts.forEach(function (q) { v -= cache[q] * 1.5; });                                                             // gêner l'autre
        if (!ns.mains[j].length) v += 1000;
      }
      return { c: c, v: v };
    });
    notes.sort(function (x, y) { return y.v - x.v; });
    if (niveau === 2 && rng() < 0.25) return auHasard(cs, rng);
    return auHasard(meilleurs(notes), rng);
  }

  // la championne imagine plusieurs mains possibles pour l'autre (elle ne connaît que ce qui est posé et sa propre main), et joue
  // chaque coup jusqu'au bout avec ces mains-là : elle garde celui qui gagne le plus souvent
  function dominosFort(s, cs, rng) {
    var J = R.dominos, j = s.tour, notes = cs.map(function (c) { return { c: c, v: 0 }; }), cache = s.mains[1 - j].concat(s.pioche), n = s.mains[1 - j].length;
    for (var g = 0; g < 60; g++) {
      var m = R.melanger(cache.slice(), rng), mains = []; mains[j] = s.mains[j]; mains[1 - j] = m.slice(0, n);
      notes.forEach(function (x) {
        var t = J.jouer({ max: s.max, mains: mains, pioche: m.slice(n), ch: s.ch, tour: j, passes: s.passes, n: s.n, der: null }, x.c), k = 0, f;
        while (!(f = J.fin(t)) && k++ < 80) t = J.jouer(t, dominos(t, 3, rng));
        x.v += f ? (f.gagnant === j ? 1 : f.gagnant < 0 ? 0.5 : 0) : 0;
      });
    }
    notes.sort(function (x, y) { return y.v - x.v; });
    return auHasard(meilleurs(notes), rng);
  }

  /* ───────── les petits chevaux ───────── */
  function chevaux(s, niveau, rng) {
    var J = R.chevaux, cs = J.coups(s), j = s.tour, P = s.piste;
    if (cs.length < 2 || niveau === 1) return auHasard(cs, rng);
    // le danger d'une case : un cheval adverse de 1 à 6 cases derrière peut tomber dessus au prochain lancer
    function danger(ch, p) {
      if (p < 0 || p >= P) return 0;
      var d = 0, ici = J.caseDe(s, j, p);
      ch[1 - j].forEach(function (q) {
        if (q >= P) return;
        var arrivee = q + ((ici - J.caseDe(s, 1 - j, Math.max(q, 0)) + P) % P) + (q < 0 ? 1 : 0);
        var ecart = arrivee - q;
        if (ecart >= 1 && ecart <= 6 && arrivee < P) d++;
      });
      return d;
    }
    var notes = cs.map(function (c) {
      var avant = s.ch[j][c.c], ns = J.jouer(s, c, function () { return 0; }), apres = ns.ch[j][c.c], v = 0;
      if (ns.der.pris !== undefined) v += 60 + s.ch[1 - j][ns.der.pris] * 3;   // renvoyer un cheval, surtout s'il était loin
      if (apres >= P) v += 40;
      if (niveau >= 3) v += (danger(s.ch, avant) * Math.max(avant, 0) - danger(ns.ch, apres) * apres) * 1.2 + (apres - avant) * 0.5 + (avant < 0 ? 2 : 0);
      else v += avant * 0.3;
      return { c: c, v: v };
    });
    notes.sort(function (x, y) { return y.v - x.v; });
    if (niveau === 2 && rng() < 0.25) return auHasard(cs, rng);
    return auHasard(meilleurs(notes), rng);
  }

  var IA = {
    // le coup de l'ordinateur pour le joueur s.tour
    choisir: function (id, s, niveau, rng, ms) {
      rng = rng || Math.random; niveau = niveau === 1 || niveau === 2 || niveau === 4 ? niveau : 3;
      if (!R[id].coups(s).length) return null;
      if (id === 'memoire') return memoire(s, niveau, rng);
      if (id === 'dominos') return dominos(s, niveau, rng);
      if (id === 'chevaux') return chevaux(s, niveau, rng);
      if (id === 'quatre' && niveau === 4) return quatreFort(s, rng, ms);
      return calcule(id, s, niveau, rng, ms);
    },
    // « montre-moi un bon coup » : ce que jouerait le réfléchi à la place du joueur
    conseil: function (id, s, ms, niveau) { return id === 'morpion' ? calcule(id, s, 3, Math.random, ms || 220, true) : IA.choisir(id, s, niveau || 3, Math.random, ms || (niveau === 4 ? 500 : 220)); }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = IA; else racine.IA = IA;
})(typeof window !== 'undefined' ? window : this);
