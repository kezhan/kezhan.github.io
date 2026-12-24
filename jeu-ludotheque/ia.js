// La ludothèque : les trois adversaires de l'ordinateur, et le conseil « montre-moi un bon coup ».
//   niveau 1, « très gentil » : joue presque au hasard, oublie les cartes, laisse passer les occasions ;
//   niveau 2, « malin »       : voit un coup d'avance, se trompe encore de temps en temps ;
//   niveau 3, « réfléchi »    : calcule plusieurs coups d'avance (jamais plus d'un tiers de seconde).
// Les jeux où tout est visible (morpion, quatre en ligne, dames, Nim, awalé, moulin) passent par la même recherche ;
// la mémoire, les dominos et les petits chevaux ont chacun leur façon de choisir. L'ordinateur ne triche jamais : il ne
// regarde ni les cartes retournées, ni la main de l'autre, ni la pioche.
// Chargé par la page (window.IA) et par node (verifier.js).
(function (racine) {
  'use strict';
  var R = typeof module !== 'undefined' && module.exports ? require('./regles.js') : racine.Regles;
  var GAGNE = 100000, PROFONDEUR = { morpion: 9, quatre: 8, dames: 10, nim: 4, awale: 10, moulin: 6 };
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
  function meilleurs(notes) { return notes.filter(function (x) { return x.v === notes[0].v; }).map(function (x) { return x.c; }); }
  function calcule(id, s, niveau, rng, ms, parfait) {
    var J = R[id], cs = J.coups(s);
    if (cs.length < 2) return cs[0] || null;
    if (niveau === 1) return rng() < 0.2 ? auHasard(meilleurs(noter(J, s, cs, 1, {})), rng) : auHasard(cs, rng);
    if (niveau === 2) return rng() < 0.2 ? auHasard(cs, rng) : auHasard(meilleurs(noter(J, s, cs, 2, {})), rng);
    // réfléchi : de plus en plus profond tant qu'il reste du temps ; les coups sont retriés d'un tour sur l'autre
    var st = { limite: Date.now() + (ms || 280), n: 0, stop: false }, bon = noter(J, s, cs, 1, {}), max = PROFONDEUR[id] || 6;
    // au morpion, qui calcule tout ne perd jamais : la troisième étoile serait impossible. Une fois sur deux, il ne voit que le coup suivant
    // (il pare encore les menaces, mais on peut le battre en préparant deux lignes à la fois). Le conseil, lui, ne se trompe pas.
    if (id === 'morpion' && !parfait && rng() < 0.5) max = 2;
    for (var p = 2; p <= max; p++) {
      var essai = noter(J, s, bon.map(function (x) { return x.c; }), p, st);
      if (!essai) break;
      bon = essai;
      if (Math.abs(bon[0].v) > GAGNE - 100 && bon[0].v > 0) break;   // un gain forcé est trouvé : inutile de chercher plus loin
    }
    return auHasard(meilleurs(bon), rng);
  }

  /* ───────── la mémoire : l'ordinateur se souvient plus ou moins bien des cartes déjà vues ───────── */
  function memoire(s, niveau, rng) {
    var p = [0.15, 0.55, 1][niveau - 1], connues = [], neuves = [], cachees = [], i, k;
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
      if (niveau === 3) v += (danger(s.ch, avant) * Math.max(avant, 0) - danger(ns.ch, apres) * apres) * 1.2 + (apres - avant) * 0.5 + (avant < 0 ? 2 : 0);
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
      rng = rng || Math.random; niveau = niveau === 1 || niveau === 2 ? niveau : 3;
      if (!R[id].coups(s).length) return null;
      if (id === 'memoire') return memoire(s, niveau, rng);
      if (id === 'dominos') return dominos(s, niveau, rng);
      if (id === 'chevaux') return chevaux(s, niveau, rng);
      return calcule(id, s, niveau, rng, ms);
    },
    // « montre-moi un bon coup » : ce que jouerait le réfléchi à la place du joueur
    conseil: function (id, s, ms) { return id === 'morpion' ? calcule(id, s, 3, Math.random, ms || 220, true) : IA.choisir(id, s, 3, Math.random, ms || 220); }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = IA; else racine.IA = IA;
})(typeof window !== 'undefined' ? window : this);
