// Le jardin des énigmes : les générateurs et les solveurs, sans rien d'affiché (chargé par la page et par node verifier.js).
// Chaque casse-tête est fabriqué au hasard puis passé à un solveur qui compte ses solutions : on ne garde que ceux qui
// en ont exactement une. Les « pas » de raisonnement trouvés ici servent aussi à l'aide du jeu.
(function (racine) {
  'use strict';
  var L = {};

  // ---------- hasard reproductible ----------
  L.alea = function (graine) {
    var s = (graine >>> 0) || 1;
    return function () { s = (s + 0x6D2B79F5) | 0; var t = Math.imul(s ^ (s >>> 15), 1 | s); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  };
  function ent(rnd, n) { return Math.floor(rnd() * n); }
  function melange(t, rnd) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = ent(rnd, i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function suite(n) { var a = [], i; for (i = 0; i < n; i++) a.push(i); return a; }
  function permutations(n) {
    if (n === 1) return [[0]];
    var r = []; permutations(n - 1).forEach(function (p) { for (var i = 0; i <= p.length; i++) { var q = p.slice(); q.splice(i, 0, n - 1); r.push(q); } });
    return r;
  }
  L.melange = melange; L.ent = ent; L.permutations = permutations;

  // =====================================================================================================
  // GRILLES : chaque ligne et chaque colonne contient chaque symbole une fois (et chaque région, s'il y en a).
  // spec = { n, rw, rh } ; rw × rh = n pour des régions, 0 sinon. Une grille est un tableau n×n, 0 = case vide.
  // =====================================================================================================
  function copie(g) { return g.map(function (l) { return l.slice(); }); }
  function region(spec, r, c) { return spec.rw ? Math.floor(r / spec.rh) * (spec.n / spec.rw) + Math.floor(c / spec.rw) : -1; }
  function unites(spec) {
    var n = spec.n, u = [], i, j, k;
    for (i = 0; i < n; i++) { var l = [], col = []; for (j = 0; j < n; j++) { l.push([i, j]); col.push([j, i]); } u.push({ t: 'ligne', i: i, cases: l }); u.push({ t: 'colonne', i: i, cases: col }); }
    if (spec.rw) for (k = 0; k < n; k++) { var cs = []; for (i = 0; i < n; i++) for (j = 0; j < n; j++) if (region(spec, i, j) === k) cs.push([i, j]); u.push({ t: 'region', i: k, cases: cs }); }
    return u;
  }
  function possible(g, spec, r, c, v) {
    var n = spec.n, i, j, k = region(spec, r, c);
    for (i = 0; i < n; i++) if ((i !== c && g[r][i] === v) || (i !== r && g[i][c] === v)) return false;
    if (spec.rw) for (i = 0; i < n; i++) for (j = 0; j < n; j++) if ((i !== r || j !== c) && g[i][j] === v && region(spec, i, j) === k) return false;
    return true;
  }
  function candidats(g, spec, r, c) { var a = [], v; for (v = 1; v <= spec.n; v++) if (possible(g, spec, r, c, v)) a.push(v); return a; }
  // la case qui gêne la pose de v en (r,c), s'il y en a une : pour montrer du doigt « il y en a déjà un ici »
  function conflit(g, spec, r, c, v) {
    var n = spec.n, i, j, k = region(spec, r, c);
    for (i = 0; i < n; i++) if (i !== c && g[r][i] === v) return { t: 'ligne', r: r, c: i };
    for (i = 0; i < n; i++) if (i !== r && g[i][c] === v) return { t: 'colonne', r: i, c: c };
    if (spec.rw) for (i = 0; i < n; i++) for (j = 0; j < n; j++) if ((i !== r || j !== c) && g[i][j] === v && region(spec, i, j) === k) return { t: 'region', r: i, c: j };
    return null;
  }
  // le solveur qui prouve : compte les solutions par retour arrière (s'arrête à max)
  function compterGrille(g0, spec, max) {
    var g = copie(g0), n = spec.n, nb = 0; max = max || 2;
    (function va() {
      var mr = -1, mc = -1, mcand = null, r, c, cd;
      for (r = 0; r < n; r++) for (c = 0; c < n; c++) if (!g[r][c]) { cd = candidats(g, spec, r, c); if (!mcand || cd.length < mcand.length) { mcand = cd; mr = r; mc = c; } }
      if (mr < 0) { nb++; return; }
      for (var k = 0; k < mcand.length && nb < max; k++) { g[mr][mc] = mcand[k]; va(); }
      g[mr][mc] = 0;
    })();
    return nb;
  }
  function remplirGrille(spec, rnd) {
    var n = spec.n, g = [], r, c;
    for (r = 0; r < n; r++) { g.push([]); for (c = 0; c < n; c++) g[r].push(0); }
    (function va(k) {
      if (k === n * n) return true;
      var r = Math.floor(k / n), c = k % n, cd = melange(candidats(g, spec, r, c), rnd), i;
      for (i = 0; i < cd.length; i++) { g[r][c] = cd[i]; if (va(k + 1)) return true; }
      g[r][c] = 0; return false;
    })(0);
    return g;
  }
  // un pas de raisonnement : tech 1 = « il n'en manque qu'un », 2 = + « une seule possibilité dans cette case », 3 = + « une seule place pour lui »
  function pasGrille(g, spec, tech) {
    var n = spec.n, us = unites(spec), i, j, u, vides, r, c, v;
    var ordre = { ligne: 0, colonne: 1, region: 2 };
    us.sort(function (a, b) { return ordre[a.t] - ordre[b.t] || a.i - b.i; });
    for (i = 0; i < us.length; i++) {
      u = us[i]; vides = u.cases.filter(function (p) { return !g[p[0]][p[1]]; });
      if (vides.length === 1) {
        var vus = {}; u.cases.forEach(function (p) { vus[g[p[0]][p[1]]] = 1; });
        for (v = 1; v <= n; v++) if (!vus[v]) return { type: 'dernier', unite: u.t, i: u.i, r: vides[0][0], c: vides[0][1], v: v };
      }
    }
    if (tech >= 2) for (r = 0; r < n; r++) for (c = 0; c < n; c++) if (!g[r][c]) {
      var cd = candidats(g, spec, r, c);
      if (cd.length === 1) {
        var en = { ligne: [], colonne: [], region: [] };
        for (j = 0; j < n; j++) { if (g[r][j]) en.ligne.push(g[r][j]); if (g[j][c] && en.ligne.indexOf(g[j][c]) < 0) en.colonne.push(g[j][c]); }
        if (spec.rw) for (i = 0; i < n; i++) for (j = 0; j < n; j++) if (g[i][j] && region(spec, i, j) === region(spec, r, c) && en.ligne.indexOf(g[i][j]) < 0 && en.colonne.indexOf(g[i][j]) < 0) en.region.push(g[i][j]);
        return { type: 'seul', r: r, c: c, v: cd[0], vus: en };
      }
    }
    if (tech >= 3) for (i = 0; i < us.length; i++) {
      u = us[i];
      for (v = 1; v <= n; v++) {
        if (u.cases.some(function (p) { return g[p[0]][p[1]] === v; })) continue;
        var places = u.cases.filter(function (p) { return !g[p[0]][p[1]] && possible(g, spec, p[0], p[1], v); });
        if (places.length === 1) {
          var bloque = u.cases.filter(function (p) { return !g[p[0]][p[1]] && !(p[0] === places[0][0] && p[1] === places[0][1]); })
            .map(function (p) { var k = conflit(g, spec, p[0], p[1], v); return { r: p[0], c: p[1], par: k }; });
          return { type: 'cache', unite: u.t, i: u.i, r: places[0][0], c: places[0][1], v: v, bloque: bloque };
        }
      }
    }
    return null;
  }
  function resolubleGrille(g0, spec, tech) {
    var g = copie(g0), p, n = 0;
    while ((p = pasGrille(g, spec, tech))) { g[p.r][p.c] = p.v; n++; }
    return g.every(function (l) { return l.every(function (x) { return x; }); });
  }
  // options : { trous, tech }. On retire des cases tant que la grille se résout encore par le raisonnement demandé.
  function genererGrille(spec, o, rnd) {
    var n = spec.n, meilleur = null, essai, k;
    for (essai = 0; essai < 60; essai++) {
      var sol = remplirGrille(spec, rnd), g = copie(sol), cases = melange(suite(n * n), rnd), ote = 0;
      for (k = 0; k < cases.length && ote < o.trous; k++) {
        var r = Math.floor(cases[k] / n), c = cases[k] % n, v = g[r][c];
        g[r][c] = 0;
        if (resolubleGrille(g, spec, o.tech)) ote++; else g[r][c] = v;
      }
      // au plus fort niveau, on veut qu'au moins un pas demande vraiment ce niveau (sinon la grille est trop facile)
      var assezDur = o.tech < 2 || o.facile || !resolubleGrille(g, spec, o.tech - 1);
      if (!meilleur || ote > meilleur.trous) meilleur = { spec: spec, sol: sol, grille: g, trous: ote };
      if (ote >= o.trous && assezDur && compterGrille(g, spec, 2) === 1) { meilleur = { spec: spec, sol: sol, grille: g, trous: ote }; break; }
    }
    return meilleur;
  }
  L.grille = { generer: genererGrille, compter: compterGrille, pas: pasGrille, resoluble: resolubleGrille, conflit: conflit, possible: possible, candidats: candidats, region: region, unites: unites, copie: copie };

  // =====================================================================================================
  // TABLEAU À DOUBLE ENTRÉE : une forme par ligne, une couleur par colonne.
  // =====================================================================================================
  // o = { lignes, colonnes, trous, leurres } parmi nf formes et nc couleurs. Une pièce = { f, c }.
  function genererTableau(o, rnd) {
    var formes = melange(suite(o.nf || 4), rnd).slice(0, o.lignes), couleurs = melange(suite(o.nc || 4), rnd).slice(0, o.colonnes);
    var cases = melange(suite(o.lignes * o.colonnes), rnd), trous = cases.slice(0, o.trous).map(function (k) { return { r: Math.floor(k / o.colonnes), c: k % o.colonnes }; });
    var pieces = trous.map(function (t) { return { f: formes[t.r], c: couleurs[t.c] }; });
    // les leurres : des pièces qui ne vont dans aucun trou (mauvaise forme ou mauvaise couleur pour chaque trou)
    var tous = [], f, c;
    for (f = 0; f < (o.nf || 4); f++) for (c = 0; c < (o.nc || 4); c++) tous.push({ f: f, c: c });
    var leurres = melange(tous.filter(function (p) { return !pieces.some(function (q) { return q.f === p.f && q.c === p.c; }); }), rnd)
      // de préférence des pièces qui ressemblent : même forme ou même couleur qu'une pièce attendue
      .sort(function (a, b) { return proche(b) - proche(a); }).slice(0, o.leurres || 0);
    function proche(p) { return pieces.some(function (q) { return q.f === p.f || q.c === p.c; }) ? 1 : 0; }
    return { formes: formes, couleurs: couleurs, trous: trous, plateau: melange(pieces.concat(leurres), rnd) };
  }
  // le solveur : pour chaque trou, les pièces du plateau qui conviennent ; solution unique si une seule par trou, toutes différentes
  function resoudreTableau(t) {
    var sol = t.trous.map(function (tr) {
      var ok = []; t.plateau.forEach(function (p, i) { if (p.f === t.formes[tr.r] && p.c === t.couleurs[tr.c]) ok.push(i); });
      return ok;
    });
    var unique = sol.every(function (s) { return s.length === 1; }), vus = {};
    sol.forEach(function (s) { if (vus[s[0]]) unique = false; vus[s[0]] = 1; });
    return { unique: unique, sol: sol.map(function (s) { return s[0]; }) };
  }
  L.tableau = { generer: genererTableau, resoudre: resoudreTableau };

  // =====================================================================================================
  // LABYRINTHES : un arbre (un seul chemin entre deux cases), avec des portes de couleur et leurs clés pour les grands.
  // ouvert[i] = bits 1 nord, 2 est, 4 sud, 8 ouest.
  // =====================================================================================================
  var DR = [-1, 0, 1, 0], DC = [0, 1, 0, -1], BIT = [1, 2, 4, 8], OPP = [4, 8, 1, 2];
  function genererLaby(o, rnd) {
    var w = o.w, h = o.h, essai;
    for (essai = 0; essai < 300; essai++) {
      var ouvert = [], vu = [], i; for (i = 0; i < w * h; i++) { ouvert.push(0); vu.push(false); }
      var depart = (h - 1) * w, pile = [depart]; vu[depart] = true;
      while (pile.length) {
        // un peu de « pousse au hasard » en plus du parcours en profondeur : des embranchements plus nombreux
        var ici = rnd() < 0.25 ? pile[ent(rnd, pile.length)] : pile[pile.length - 1], r = Math.floor(ici / w), c = ici % w;
        var dirs = melange([0, 1, 2, 3], rnd).filter(function (d) { var rr = r + DR[d], cc = c + DC[d]; return rr >= 0 && rr < h && cc >= 0 && cc < w && !vu[rr * w + cc]; });
        if (!dirs.length) { pile.splice(pile.indexOf(ici), 1); continue; }
        var d = dirs[0], la = (r + DR[d]) * w + c + DC[d];
        ouvert[ici] |= BIT[d]; ouvert[la] |= OPP[d]; vu[la] = true; pile.push(la);
      }
      var m = { w: w, h: h, ouvert: ouvert, depart: depart, portes: [], cles: [] };
      var dist = distances(m, depart), max = 0; dist.d.forEach(function (x) { if (x > max) max = x; });
      var loin = suite(w * h).filter(function (k) { return dist.d[k] >= max - 1; });
      m.arrivee = loin[ent(rnd, loin.length)];
      var chemin = []; for (i = m.arrivee; i !== -1; i = dist.p[i]) chemin.unshift(i);
      if (chemin.length < (o.min || 0)) continue;
      if (o.cles) {
        var frac = o.cles === 1 ? [0.5 + rnd() * 0.2] : [0.3 + rnd() * 0.12, 0.66 + rnd() * 0.14], ok = true, j;
        for (j = 0; j < o.cles; j++) { var p = Math.max(1, Math.min(chemin.length - 2, Math.floor(chemin.length * frac[j]))); m.portes.push({ a: chemin[p], b: chemin[p + 1], k: j }); }
        if (o.cles === 2 && m.portes[0].a === m.portes[1].a) continue;
        var zone = zones(m), sur = {}; chemin.forEach(function (k) { sur[k] = 1; });
        var dchemin = distancesDe(m, chemin);
        for (j = 0; j < o.cles && ok; j++) {
          var zv = j === 0 ? 0 : ent(rnd, 2);
          var cand = suite(w * h).filter(function (k) { return zone[k] === zv && !sur[k] && dchemin[k] >= 2 && !m.cles.some(function (q) { return q.i === k; }); });
          if (!cand.length) { ok = false; break; }
          cand.sort(function (a, b) { return dchemin[b] - dchemin[a]; });
          m.cles.push({ i: cand[ent(rnd, Math.min(3, cand.length))], k: j });
        }
        if (!ok) continue;
      }
      var s = resoudreLaby(m);
      if (!s || s.nb !== 1) continue;
      m.pas = s.chemin.length - 1; m.budget = m.pas + Math.max(4, Math.round(m.pas * 0.25));
      return m;
    }
    return null;
  }
  function porteEntre(m, a, b) { for (var i = 0; i < m.portes.length; i++) { var p = m.portes[i]; if ((p.a === a && p.b === b) || (p.a === b && p.b === a)) return p; } return null; }
  function voisins(m, i) { var r = Math.floor(i / m.w), c = i % m.w, v = [], d; for (d = 0; d < 4; d++) if (m.ouvert[i] & BIT[d]) v.push((r + DR[d]) * m.w + c + DC[d]); return v; }
  function distances(m, de) {
    var d = [], p = [], i, f = [de]; for (i = 0; i < m.w * m.h; i++) { d.push(-1); p.push(-1); } d[de] = 0;
    while (f.length) { var x = f.shift(); voisins(m, x).forEach(function (y) { if (d[y] < 0) { d[y] = d[x] + 1; p[y] = x; f.push(y); } }); }
    return { d: d, p: p };
  }
  function distancesDe(m, sources) {
    var d = [], i, f = sources.slice(); for (i = 0; i < m.w * m.h; i++) d.push(-1); sources.forEach(function (s) { d[s] = 0; });
    while (f.length) { var x = f.shift(); voisins(m, x).forEach(function (y) { if (d[y] < 0) { d[y] = d[x] + 1; f.push(y); } }); }
    return d;
  }
  function zones(m) {
    var z = [], i, f = [m.depart], n = 0; for (i = 0; i < m.w * m.h; i++) z.push(-1);
    // zone 0 : avant toute porte ; puis on franchit les portes dans l'ordre du chemin
    var attente = [m.depart];
    while (attente.length) {
      var de = attente.shift(); if (z[de] >= 0) continue; z[de] = n; f = [de];
      while (f.length) { var x = f.shift(); voisins(m, x).forEach(function (y) { if (z[y] >= 0) return; if (porteEntre(m, x, y)) { attente.push(y); return; } z[y] = n; f.push(y); }); }
      n++;
    }
    return z;
  }
  // le solveur : parcours en largeur sur (case, clés en poche) ; renvoie le plus court chemin et le nombre de plus courts chemins
  function resoudreLaby(m, de, poche) {
    var N = m.w * m.h, nbM = 1 << m.cles.length, d = [], nb = [], par = [], i;
    for (i = 0; i < N * nbM; i++) { d.push(-1); nb.push(0); par.push(-1); }
    function prendre(c, k) { m.cles.forEach(function (q) { if (q.i === c) k |= 1 << q.k; }); return k; }
    var s0 = (de === undefined ? m.depart : de), k0 = prendre(s0, poche || 0), e0 = s0 * nbM + k0, f = [e0], fin = -1;
    d[e0] = 0; nb[e0] = 1;
    while (f.length) {
      var e = f.shift(), c = Math.floor(e / nbM), k = e % nbM;
      if (c === m.arrivee) { if (fin < 0) fin = e; continue; }
      voisins(m, c).forEach(function (y) {
        var p = porteEntre(m, c, y); if (p && !(k & (1 << p.k))) return;
        var e2 = y * nbM + prendre(y, k);
        if (d[e2] < 0) { d[e2] = d[e] + 1; nb[e2] = nb[e]; par[e2] = e; f.push(e2); } else if (d[e2] === d[e] + 1) nb[e2] += nb[e];
      });
    }
    if (fin < 0) return null;
    var total = 0; for (i = 0; i < nbM; i++) { var ef = m.arrivee * nbM + i; if (d[ef] === d[fin]) total += nb[ef]; }
    var chemin = []; for (i = fin; i !== -1; i = par[i]) chemin.unshift(Math.floor(i / nbM));
    return { chemin: chemin, nb: total };
  }
  function estArbre(m) {
    var N = m.w * m.h, aretes = 0, i; for (i = 0; i < N; i++) aretes += voisins(m, i).length;
    return aretes / 2 === N - 1 && distances(m, m.depart).d.every(function (x) { return x >= 0; });
  }
  L.laby = { generer: genererLaby, resoudre: resoudreLaby, voisins: voisins, porteEntre: porteEntre, estArbre: estArbre, BIT: BIT, DR: DR, DC: DC };

  // =====================================================================================================
  // QUI HABITE OÙ : n animaux, n maisons en rang. sol[a] = numéro de la maison de l'animal a.
  // indices : oui(a,h) non(a,h) voisin(a,b) pasvoisin(a,b) gauche(a,b) = a juste à gauche de b, avant(a,b) = a quelque part à gauche de b,
  //           bout(a) pasbout(a)
  // =====================================================================================================
  function vrai(cl, s) {
    var n = s.length;
    switch (cl.t) {
      case 'oui': return s[cl.a] === cl.h;
      case 'non': return s[cl.a] !== cl.h;
      case 'voisin': return Math.abs(s[cl.a] - s[cl.b]) === 1;
      case 'pasvoisin': return Math.abs(s[cl.a] - s[cl.b]) !== 1;
      case 'gauche': return s[cl.a] + 1 === s[cl.b];
      case 'avant': return s[cl.a] < s[cl.b];
      case 'bout': return s[cl.a] === 0 || s[cl.a] === n - 1;
      case 'pasbout': return s[cl.a] !== 0 && s[cl.a] !== n - 1;
    }
    return false;
  }
  var cachePerm = {};
  function perms(n) { return cachePerm[n] || (cachePerm[n] = permutations(n)); }
  // toutes les répartitions qui respectent les indices (et, s'il y en a, les marques déjà posées : 1 = oui, -1 = non)
  function solutionsQui(indices, n, connu) {
    return perms(n).filter(function (s) {
      if (connu) for (var a = 0; a < n; a++) { if (connu[a][s[a]] === -1) return false; for (var h = 0; h < n; h++) if (connu[a][h] === 1 && s[a] !== h) return false; }
      return indices.every(function (cl) { return vrai(cl, s); });
    });
  }
  function tousIndices(sol, types) {
    var n = sol.length, t = [], a, b, h;
    function a_(x) { return types.indexOf(x) >= 0; }
    for (a = 0; a < n; a++) {
      for (h = 0; h < n; h++) { if (a_('oui') && sol[a] === h) t.push({ t: 'oui', a: a, h: h }); if (a_('non') && sol[a] !== h) t.push({ t: 'non', a: a, h: h }); }
      if (n > 2) { if (a_('bout') || a_('pasbout')) { var cl = { t: 'bout', a: a }; if (vrai(cl, sol)) { if (a_('bout')) t.push(cl); } else if (a_('pasbout')) t.push({ t: 'pasbout', a: a }); } }
      for (b = 0; b < n; b++) if (a !== b) {
        if (a < b) { if (a_('voisin') && vrai({ t: 'voisin', a: a, b: b }, sol)) t.push({ t: 'voisin', a: a, b: b }); if (a_('pasvoisin') && n > 3 && vrai({ t: 'pasvoisin', a: a, b: b }, sol)) t.push({ t: 'pasvoisin', a: a, b: b }); }
        if (a_('gauche') && sol[a] + 1 === sol[b]) t.push({ t: 'gauche', a: a, b: b });
        if (a_('avant') && sol[a] < sol[b] && sol[a] + 1 !== sol[b]) t.push({ t: 'avant', a: a, b: b });
      }
    }
    return t;
  }
  // o = { n, types, forme } (forme = liste exacte de types, pour les petits) ou { n, types, min, max, maxOui }
  function genererQui(o, rnd) {
    var n = o.n, essai;
    for (essai = 0; essai < 2000; essai++) {
      var sol = melange(suite(n), rnd), choisis = [], k;
      if (o.forme) {
        var pris = {};
        for (k = 0; k < o.forme.length; k++) {
          var lot = tousIndices(sol, [o.forme[k]]).filter(function (c) { return !pris[c.a]; });
          if (!lot.length) break; var c1 = lot[ent(rnd, lot.length)]; pris[c1.a] = 1; choisis.push(c1);
        }
        if (choisis.length < o.forme.length) continue;
      } else {
        var lotT = melange(tousIndices(sol, o.types), rnd), nbOui = 0, reste = solutionsQui([], n).length;
        for (k = 0; k < lotT.length && reste > 1; k++) {
          if (lotT[k].t === 'oui') { if (nbOui >= (o.maxOui || 0)) continue; }
          var r2 = solutionsQui(choisis.concat([lotT[k]]), n).length;
          if (r2 < reste) { choisis.push(lotT[k]); reste = r2; if (lotT[k].t === 'oui') nbOui++; }
        }
      }
      if (solutionsQui(choisis, n).length !== 1) continue;
      // chaque indice doit servir : on retire ceux dont on peut se passer
      for (k = choisis.length - 1; k >= 0; k--) { var sans = choisis.slice(0, k).concat(choisis.slice(k + 1)); if (solutionsQui(sans, n).length === 1) { if (o.forme) { sans = null; break; } choisis = sans; } }
      if (o.forme && k >= 0) continue;
      if (!o.forme && (choisis.length < (o.min || 1) || choisis.length > (o.max || 9))) continue;
      if (o.varie && nbTypes(choisis) < o.varie) continue;
      return { n: n, sol: sol, indices: melange(choisis, rnd) };
    }
    return null;
  }
  function nbTypes(cs) { var v = {}; cs.forEach(function (c) { v[c.t] = 1; }); return Object.keys(v).length; }
  // Ce qu'on peut déduire de sûr avec un sous-ensemble d'indices et les marques connues : la liste des cases décidées.
  function deductions(sous, n, connu) {
    var sols = solutionsQui(sous, n, connu), poss = [], a, h, res = [];
    for (a = 0; a < n; a++) { poss.push([]); for (h = 0; h < n; h++) poss[a].push(false); }
    sols.forEach(function (s) { for (var a = 0; a < n; a++) poss[a][s[a]] = true; });
    for (a = 0; a < n; a++) for (h = 0; h < n; h++) if (!connu[a][h]) {
      if (!poss[a][h]) res.push({ a: a, h: h, val: -1 });
      else {
        var seulH = poss[a].filter(Boolean).length === 1, seulA = true; for (var b = 0; b < n; b++) if (b !== a && poss[b][h]) seulA = false;
        if (seulH || seulA) res.push({ a: a, h: h, val: 1, par: seulH ? 'ligne' : 'colonne' });
      }
    }
    return res;
  }
  // Le prochain pas de raisonnement, du plus simple au plus combiné : d'abord ce que montre le tableau seul, puis un indice, puis deux…
  function pasQui(indices, n, connu) {
    var d = deductions([], n, connu).filter(function (x) { return x.val === 1; }), i, j;
    if (d.length) return { indices: [], d: d[0] };
    for (var val = 1; val >= -1; val -= 2) for (i = 0; i < indices.length; i++) {
      d = deductions([indices[i]], n, connu).filter(function (x) { return x.val === val; });
      if (d.length) return { indices: [i], d: d[0] };
    }
    for (i = 0; i < indices.length; i++) for (j = i + 1; j < indices.length; j++) {
      d = deductions([indices[i], indices[j]], n, connu); d.sort(function (x, y) { return y.val - x.val; });
      if (d.length) return { indices: [i, j], d: d[0] };
    }
    d = deductions(indices, n, connu); d.sort(function (x, y) { return y.val - x.val; });
    return d.length ? { indices: suite(indices.length), d: d[0] } : null;
  }
  L.qui = { generer: genererQui, solutions: solutionsQui, vrai: vrai, pas: pasQui, deductions: deductions };

  // =====================================================================================================
  // SUITES
  // =====================================================================================================
  // --- suites de formes : chaque attribut (forme, couleur, taille) se répète avec sa propre période ---
  function motif(p, nb, rnd) {
    for (;;) {
      var m = [], i; for (i = 0; i < p; i++) m.push(ent(rnd, nb));
      // la plus petite période du motif doit être p, et il faut au moins deux valeurs
      var ok = true; for (var q = 1; q < p; q++) if (p % q === 0) { var rep = true; for (i = 0; i < p; i++) if (m[i] !== m[i % q]) rep = false; if (rep) ok = false; }
      if (ok && (p === 1 || m.some(function (x) { return x !== m[0]; }))) return m;
    }
  }
  // o = { attrs: {f: nb, c: nb, t: nb}, periodes: [..] par attribut, longueur, trou: 'fin' | 'milieu' }
  function genererSuiteFormes(o, rnd) {
    for (var essai = 0; essai < 500; essai++) {
      var noms = Object.keys(o.attrs), per = melange(o.periodes, rnd), motifs = {}, i, elements = [];
      noms.forEach(function (a, k) { motifs[a] = motif(per[k % per.length], o.attrs[a], rnd); });
      for (i = 0; i < o.longueur; i++) { var e = {}; noms.forEach(function (a) { e[a] = motifs[a][i % motifs[a].length]; }); elements.push(e); }
      var trou = o.trou === 'fin' ? o.longueur - 1 : 2 + ent(rnd, o.longueur - 4);
      var s = { elements: elements, trou: trou, attrs: o.attrs, periodes: {}, motifs: motifs };
      noms.forEach(function (a) { s.periodes[a] = motifs[a].length; });
      var r = resoudreSuiteFormes(s);
      if (!r.unique) continue;
      // les propositions : la bonne, et des voisines qui diffèrent d'un attribut
      var bonne = elements[trou], prop = [bonne], vus = {}; vus[cle(bonne)] = 1;
      var garde = 0;
      while (prop.length < (o.choix || 5) && garde++ < 200) {
        var x = {}; noms.forEach(function (a) { x[a] = bonne[a]; });
        var a1 = noms[ent(rnd, noms.length)]; x[a1] = ent(rnd, o.attrs[a1]);
        if (rnd() < 0.3) { var a2 = noms[ent(rnd, noms.length)]; x[a2] = ent(rnd, o.attrs[a2]); }
        if (!vus[cle(x)]) { vus[cle(x)] = 1; prop.push(x); }
      }
      s.choix = melange(prop, rnd); s.reponse = s.choix.indexOf(bonne);
      return s;
    }
    return null;
    function cle(e) { return Object.keys(e).map(function (a) { return e[a]; }).join('-'); }
  }
  // le solveur : pour chaque attribut, toutes les périodes (1 à 4) compatibles avec ce qu'on voit doivent prédire la même valeur
  function resoudreSuiteFormes(s) {
    var noms = Object.keys(s.attrs), rep = {}, unique = true;
    noms.forEach(function (a) {
      var pred = {}, nbp = 0, p, i;
      for (p = 1; p <= 4; p++) {
        var cls = [], ok = true;
        for (i = 0; i < s.elements.length; i++) if (i !== s.trou) { var k = i % p, v = s.elements[i][a]; if (cls[k] === undefined) cls[k] = v; else if (cls[k] !== v) ok = false; }
        if (ok && cls[s.trou % p] !== undefined) { pred[cls[s.trou % p]] = 1; nbp++; }
      }
      var vals = Object.keys(pred);
      if (vals.length !== 1) unique = false; else rep[a] = +vals[0];
    });
    return { unique: unique, reponse: rep };
  }
  // --- suites de nombres ---
  // Une suite complète suit-elle une règle de la famille ? Renvoie la règle (pour l'expliquer) ou null.
  // grand : pour les grandes énigmes, la famille compte aussi « k fois le précédent, puis plus (ou moins) b »
  function regleNombres(s, grand) {
    var d = [], i, n = s.length; for (i = 1; i < n; i++) d.push(s[i] - s[i - 1]);
    function tous(f) { for (var i = 0; i < d.length; i++) if (!f(i)) return false; return true; }
    if (d[0] !== 0 && tous(function (i) { return d[i] === d[0]; })) return { t: d[0] > 0 ? 'plus' : 'moins', k: Math.abs(d[0]) };
    if (s[0] > 0 && s[1] % s[0] === 0 && s[1] / s[0] >= 2 && s.every(function (x, i) { return i === 0 || x === s[i - 1] * (s[1] / s[0]); })) return { t: 'fois', k: s[1] / s[0] };
    var dd = d[1] - d[0];
    if (dd !== 0 && Math.abs(dd) <= 3 && d.every(function (x, i) { return i === 0 || x - d[i - 1] === dd; }) && d.every(function (x) { return x * d[0] > 0; })) return { t: 'croit', d0: d[0], dd: dd };
    if (n >= 5 && d[0] !== d[1] && d[0] !== 0 && d[1] !== 0 && d.every(function (x, i) { return i < 2 || x === d[i - 2]; })) return { t: 'alterne', a: d[0], b: d[1] };
    if (n >= 5 && s[0] > 0 && s[1] > 0 && s.every(function (x, i) { return i < 2 || x === s[i - 1] + s[i - 2]; })) return { t: 'somme' };
    if (grand && n >= 5) for (var k = 2; k <= 3; k++) { var b = s[1] - k * s[0]; if (b && Math.abs(b) <= 5 && d[0] !== 0 && s.every(function (x, i) { return i === 0 || x === k * s[i - 1] + b; })) return { t: 'affine', k: k, b: b }; }
    return null;
  }
  // le solveur : toutes les valeurs de 0 à 999 qui, mises dans le trou, donnent une suite de la famille
  function resoudreSuiteNombres(termes, trou, grand) {
    var ok = [], x;
    for (x = 0; x <= 999; x++) { var s = termes.slice(); s[trou] = x; if (regleNombres(s, grand)) ok.push(x); }
    return ok;
  }
  // o = { regles: [...], longueur, trou: 'fin' | 'milieu', max }
  function genererSuiteNombres(o, rnd) {
    for (var essai = 0; essai < 2000; essai++) {
      var t = o.regles[ent(rnd, o.regles.length)], s = [], i, n = o.longueur, a, b;
      if (t === 'plus') { a = 2 + ent(rnd, 9); s.push(1 + ent(rnd, 12)); for (i = 1; i < n; i++) s.push(s[i - 1] + a); }
      else if (t === 'moins') { a = 2 + ent(rnd, 8); s.push(a * (n - 1) + ent(rnd, 20) + 1); for (i = 1; i < n; i++) s.push(s[i - 1] - a); }
      else if (t === 'fois') { a = rnd() < 0.75 ? 2 : 3; s.push(1 + ent(rnd, 3)); for (i = 1; i < n; i++) s.push(s[i - 1] * a); }
      else if (t === 'croit') { a = 1 + ent(rnd, 3); b = 1 + ent(rnd, 2); s.push(1 + ent(rnd, 6)); for (i = 1; i < n; i++) s.push(s[i - 1] + a + (i - 1) * b); }
      else if (t === 'alterne') { a = 1 + ent(rnd, 5); b = rnd() < 0.5 ? 1 + ent(rnd, 6) : -(1 + ent(rnd, 3)); if (a === b || a + b <= 0) continue; s.push(2 + ent(rnd, 8)); for (i = 1; i < n; i++) s.push(s[i - 1] + (i % 2 ? a : b)); }
      else if (t === 'somme') { s.push(1 + ent(rnd, 3)); s.push(1 + ent(rnd, 4)); for (i = 2; i < n; i++) s.push(s[i - 1] + s[i - 2]); }
      else if (t === 'affine') { a = rnd() < 0.7 ? 2 : 3; b = (1 + ent(rnd, 5)) * (rnd() < 0.6 ? 1 : -1); s.push(1 + ent(rnd, 6)); for (i = 1; i < n; i++) s.push(s[i - 1] * a + b); if (s[1] <= s[0]) continue; }
      if (s.some(function (x) { return x < 0 || x > (o.max || 99); })) continue;
      var trou = o.trou === 'fin' ? n - 1 : 1 + ent(rnd, n - 2);
      var regle = regleNombres(s, o.grand); if (!regle || regle.t !== t) continue;
      var sols = resoudreSuiteNombres(s, trou, o.grand);
      if (sols.length !== 1 || sols[0] !== s[trou]) continue;
      var sn = { termes: s, trou: trou, regle: regle }; if (o.grand) sn.grand = true; return sn;
    }
    return null;
  }
  // --- matrices 3×3 : chaque attribut est rangé par ligne, par colonne ou en diagonale ---
  var MODES = ['lig', 'col', 'dia', 'dib'];
  function classe(mode, r, c) { return mode === 'lig' ? r : mode === 'col' ? c : mode === 'dia' ? (r + c) % 3 : (r - c + 3) % 3; }
  function genererMatrice(o, rnd) {
    for (var essai = 0; essai < 500; essai++) {
      var noms = ['f', 'c', 'n'], modes = {}, perm = {}, cases = [], r, c;
      var tirage = melange(o.modes || MODES, rnd);
      noms.forEach(function (a, k) { modes[a] = tirage[k % tirage.length]; perm[a] = melange([0, 1, 2], rnd); });
      if (modes.f === modes.c && modes.c === modes.n) continue;
      for (r = 0; r < 3; r++) for (c = 0; c < 3; c++) { var e = {}; noms.forEach(function (a) { e[a] = perm[a][classe(modes[a], r, c)]; }); cases.push(e); }
      var trou = o.trou === 'coin' ? 8 : ent(rnd, 9), m = { cases: cases, trou: trou, modes: modes };
      var s = resoudreMatrice(m); if (!s.unique) continue;
      var bonne = cases[trou], prop = [bonne], vus = {}, garde = 0; vus[cle(bonne)] = 1;
      while (prop.length < 6 && garde++ < 300) {
        var x = { f: bonne.f, c: bonne.c, n: bonne.n }, a1 = noms[ent(rnd, 3)]; x[a1] = ent(rnd, 3);
        if (rnd() < 0.35) { var a2 = noms[ent(rnd, 3)]; x[a2] = ent(rnd, 3); }
        if (!vus[cle(x)]) { vus[cle(x)] = 1; prop.push(x); }
      }
      m.choix = melange(prop, rnd); m.reponse = m.choix.indexOf(bonne);
      return m;
    }
    return null;
    function cle(e) { return e.f + '-' + e.c + '-' + e.n; }
  }
  function resoudreMatrice(m) {
    var rep = {}, unique = true, modesVus = {};
    ['f', 'c', 'n'].forEach(function (a) {
      var pred = {}; modesVus[a] = [];
      MODES.forEach(function (mode) {
        var cls = [], ok = true, k;
        for (k = 0; k < 9; k++) if (k !== m.trou) { var q = classe(mode, Math.floor(k / 3), k % 3), v = m.cases[k][a]; if (cls[q] === undefined) cls[q] = v; else if (cls[q] !== v) ok = false; }
        // trois classes, trois valeurs différentes
        if (ok && (cls[0] === cls[1] || cls[1] === cls[2] || cls[0] === cls[2])) ok = false;
        if (ok) { pred[cls[classe(mode, Math.floor(m.trou / 3), m.trou % 3)]] = 1; modesVus[a].push(mode); }
      });
      var vals = Object.keys(pred); if (vals.length !== 1) unique = false; else rep[a] = +vals[0];
    });
    return { unique: unique, reponse: rep, modes: modesVus };
  }
  L.suites = { formes: genererSuiteFormes, resoudreFormes: resoudreSuiteFormes, nombres: genererSuiteNombres, resoudreNombres: resoudreSuiteNombres, regle: regleNombres,
    matrice: genererMatrice, resoudreMatrice: resoudreMatrice, classe: classe };

  // =====================================================================================================
  // BALANCES
  // =====================================================================================================
  // --- lire deux pesées : trois objets de poids tous différents ; pesees = [[lourd, leger], …] ---
  // question : 'lourd', 'leger' ou 'ordre' (du plus léger au plus lourd)
  function reponsesBalance(n, pesees, question) {
    var vus = {}, liste = [];
    perms(n).forEach(function (rang) {           // rang[objet] = sa place, 0 = le plus léger
      if (!pesees.every(function (p) { return rang[p[0]] > rang[p[1]]; })) return;
      var ordre = []; rang.forEach(function (r, obj) { ordre[r] = obj; });
      var rep = question === 'lourd' ? String(ordre[n - 1]) : question === 'leger' ? String(ordre[0]) : ordre.join(',');
      if (!vus[rep]) { vus[rep] = 1; liste.push(rep); }
    });
    return liste;
  }
  function genererBalanceLire(o, rnd) {
    var n = o.n || 3;
    for (var essai = 0; essai < 500; essai++) {
      var rang = melange(suite(n), rnd), paires = [], a, b;
      for (a = 0; a < n; a++) for (b = 0; b < n; b++) if (rang[a] > rang[b]) paires.push([a, b]);
      var pesees = melange(paires, rnd).slice(0, o.pesees || 2);
      var rep = reponsesBalance(n, pesees, o.question);
      if (rep.length !== 1) continue;
      var ordre = []; rang.forEach(function (r, obj) { ordre[r] = obj; });
      return { n: n, pesees: pesees, question: o.question, ordre: ordre, reponse: rep[0] };
    }
    return null;
  }
  // --- chercher l'objet lourd parmi n, en k pesées : la balance répond toujours de la façon la plus embêtante ---
  // Le pire cas qu'on peut garantir : nombre de suspects restants après k pesées bien choisies.
  var cachePire = {};
  function pireCas(c, k) {
    if (k === 0 || c <= 1) return c;
    var cle = c + '/' + k; if (cachePire[cle]) return cachePire[cle];
    var best = c, a, b;
    for (a = 0; a <= c; a++) for (b = 0; a + b <= c; b++) { if (!a && !b) continue; var pire = Math.max(pireCas(a, k - 1), pireCas(b, k - 1), pireCas(c - a - b, k - 1)); if (pire < best) best = pire; }
    return (cachePire[cle] = best);
  }
  // suspects = liste d'objets encore possibles ; gauche, droite = objets posés (même nombre de chaque côté).
  // Renvoie { sens: -1 gauche descend | 0 équilibre | 1 droite descend, suspects: ceux qui restent }
  function peserMalin(suspects, gauche, droite, k, rnd) {
    var dans = function (l) { return suspects.filter(function (x) { return l.indexOf(x) >= 0; }); };
    var g = dans(gauche), d = dans(droite), h = suspects.filter(function (x) { return gauche.indexOf(x) < 0 && droite.indexOf(x) < 0; });
    var cas = [{ sens: -1, suspects: g }, { sens: 1, suspects: d }, { sens: 0, suspects: h }].filter(function (c) { return c.suspects.length; });
    cas = melange(cas, rnd || Math.random);
    cas.sort(function (x, y) { return pireCas(y.suspects.length, k) - pireCas(x.suspects.length, k) || y.suspects.length - x.suspects.length; });
    return cas[0];
  }
  L.balance = { lire: genererBalanceLire, reponses: reponsesBalance, pireCas: pireCas, peser: peserMalin };

  // Fabrique le casse-tête d'un parterre (manche = numéro de la manche, pour les parterres à plusieurs réglages).
  L.creer = function (niv, manche, rnd) {
    var r = niv.reglages ? niv.reglages[(manche || 0) % niv.reglages.length] : niv;
    switch (niv.type) {
      case 'grille': return genererGrille(niv.spec, niv, rnd);
      case 'tableau': return genererTableau(niv, rnd);
      case 'laby': return genererLaby(niv, rnd);
      case 'maisons': case 'deduction': return genererQui(niv, rnd);
      case 'formes': return genererSuiteFormes(r, rnd);
      case 'nombres': return genererSuiteNombres(r, rnd);
      case 'matrice': return genererMatrice(r, rnd);
      case 'pesees': return genererBalanceLire(r, rnd);
      case 'balance': return { n: r.n, pesees: r.pesees };
    }
    return null;
  };

  if (typeof module !== 'undefined' && module.exports) module.exports = L; else racine.Logique = L;
})(typeof window !== 'undefined' ? window : this);
