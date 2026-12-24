// Les calculs des grands défis (grands.js) : ce qu'un coup rapporte vraiment, les pièces clouées, le mat en deux coups,
// la course du pion, et les finales jouées sans faute par le roi noir. Rien n'est écrit d'avance : le jeu et verifier.js
// demandent ici quel est le bon coup. Chargé par la page (window.Calcul) et par node.
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, E = node ? require('./moteur.js') : racine.Echecs;
  var POINTS = { P: 1, N: 3, B: 3, R: 5, Q: 9, K: 0 }, MAT = 100;

  // ---------- compter ----------
  function materiel(s, c) { return s.sq.reduce(function (t, p) { return !p || p.c === 'x' ? t : t + (p.c === c ? 1 : -1) * POINTS[p.t]; }, 0); }
  // la valeur d'une position pour le joueur au trait : quelques coups, puis toutes les prises jusqu'au bout
  function valeur(s, prof, a, b) {
    var m = E.coups(s), echec = E.enEchec(s, s.tour), i, v, base;
    if (!m.length) return echec ? -MAT - prof : 0;
    if (prof <= 0 && !echec) {
      base = materiel(s, s.tour); if (base >= b) return base; if (base > a) a = base;
      m = m.filter(function (c) { return c.prise || c.promo; });
    }
    if (prof < -8) return materiel(s, s.tour);
    m.sort(function (x, y) { return (y.prise ? POINTS[s.sq[y.a] ? s.sq[y.a].t : 'P'] : 0) - (x.prise ? POINTS[s.sq[x.a] ? s.sq[x.a].t : 'P'] : 0); });
    for (i = 0; i < m.length; i++) { v = -valeur(E.jouer(s, m[i]), prof - 1, -b, -a); if (v > a) { a = v; if (a >= b) break; } }
    return a;
  }
  // chaque coup, avec ce qu'il rapporte (en points) une fois la réponse jouée
  function gains(s, prof) {
    var avant = materiel(s, s.tour);
    return E.coups(s).map(function (m) { return { m: m, g: -valeur(E.jouer(s, m), prof, -1e6, 1e6) - avant }; }).sort(function (x, y) { return y.g - x.g; });
  }
  var garde = {};
  function meilleurs(s, prof) { var k = prof + '|' + E.cle(s); if (!garde[k]) garde[k] = gains(s, prof); return garde[k]; }
  function pareil(m, n) { return m.de === n.de && m.a === n.a && (m.promo || '') === (n.promo || ''); }

  // ---------- les pièges ----------
  // les pièces adverses que la pièce posée en i attaque vraiment : le roi, une pièce plus forte, ou une pièce sans défense
  function visees(s, i) {
    var p = s.sq[i], c = E.autre(p.c);
    return E.pseudo(s, i, true).map(function (m) { return m.a; }).filter(function (a) {
      var q = s.sq[a]; if (!q || q.c !== c) return false;
      if (q.t === 'K' || POINTS[q.t] > POINTS[p.t]) return true;
      var t = { w: s.w, h: s.h, sq: s.sq.slice(), tour: s.tour, roque: '', ep: -1, demi: 0, etoiles: [] }; t.sq[a] = p; t.sq[i] = null;
      return !E.attaquee(t, a, c);
    });
  }
  // les pièces de la couleur c clouées sur leur roi : { i : la pièce, par : celle qui la cloue }
  function clouees(s, c) {
    var r = [], k = E.roi(s, c); if (k < 0 || E.enEchec(s, c)) return r;
    s.sq.forEach(function (p, i) {
      if (!p || p.c !== c || p.t === 'K') return;
      var t = { w: s.w, h: s.h, sq: s.sq.slice() }; t.sq[i] = null;
      if (E.attaquee(t, k, E.autre(c))) r.push({ i: i, par: E.attaquants(t, k, E.autre(c))[0] });
    });
    return r;
  }
  // la réponse des noirs à un piège : celle qui perd le moins ; à égalité, celle qui ne laisse aux blancs qu'une seule meilleure suite
  function reponse(s, prof) {
    var l = meilleurs(s, prof).filter(function (x, i, t) { return x.g === t[0].g; }), seule = l.filter(function (x) { var h = meilleurs(E.jouer(s, x.m), 0); return h.length === 1 || h.length && h[1].g < h[0].g; });
    return (seule[0] || l[0]).m;
  }

  // ---------- le mat en deux coups ----------
  function mats(s) { return E.coups(s).filter(function (m) { return E.statut(E.jouer(s, m)) === 'mat'; }); }
  // ce que les noirs peuvent répondre à m pour éviter le mat au coup suivant (null : rien, c'est un mat en deux)
  function evite(s, m) {
    var s2 = E.jouer(s, m), r = E.coups(s2);
    if (!r.length) return E.enEchec(s2, s2.tour) ? null : { pat: true };
    for (var i = 0; i < r.length; i++) if (!mats(E.jouer(s2, r[i])).length) return r[i];
    return null;
  }

  // ---------- la course : le pion blanc seul contre le roi noir ----------
  function passe(s) {   // le pion arrive-t-il au bout sans être pris, quoi que fasse le roi noir ?
    var p = s.sq.findIndex(function (q) { return q && q.t === 'P'; }), k = E.roi(s, 'b'), w = s.w, vu = {};
    function va(p, k, tour) {
      var c = p + ',' + k + tour, x, y, i, j; if (vu[c] !== undefined) return vu[c];
      if (tour === 'w') { if (p - w === k) return vu[c] = false; return vu[c] = p - w < w ? !proche(p - w, k) : va(p - w, k, 'b'); }
      x = k % w; y = (k - x) / w;
      for (i = -1; i <= 1; i++) for (j = -1; j <= 1; j++) {
        if (!i && !j || x + i < 0 || x + i >= w || y + j < 0 || y + j >= s.h) continue;
        var n = (y + j) * w + x + i; if (n === p) return vu[c] = false;
        if (n === p - w + 1 || n === p - w - 1) continue;   // une case que le pion attaque
        if (!va(p, n, 'w')) return vu[c] = false;
      }
      return vu[c] = true;
    }
    function proche(a, b) { return Math.max(Math.abs(a % w - b % w), Math.abs(Math.floor(a / w) - Math.floor(b / w))) <= 1; }
    return va(p, k, s.tour);
  }

  // ---------- les finales roi + une pièce contre roi : la distance exacte au but ----------
  // table(n, t) : pour chaque position d'un plateau n × n, le nombre de demi-coups avant le but (mat, ou promotion si t = 'P'), 0 si ce n'est pas gagné.
  var tables = {};
  function table(n, t) {
    if (tables[n + t]) return tables[n + t];
    var N = n * n, V = N * N * N, W = new Uint8Array(V), B = new Uint8Array(V), pres = [], voisins = [], raies = [], k, x, q, b, i, j, d;
    function pr(a, c) { return pres[a * N + c]; }
    for (i = 0; i < N; i++) { voisins[i] = []; for (j = 0; j < N; j++) { d = Math.max(Math.abs(i % n - j % n), Math.abs(Math.floor(i / n) - Math.floor(j / n))); pres[i * N + j] = d <= 1; if (d === 1) voisins[i].push(j); } }
    for (i = 0; i < N; i++) {
      raies[i] = []; x = i % n; var y = Math.floor(i / n);
      [[1, 0], [-1, 0], [0, 1], [0, -1], [1, 1], [1, -1], [-1, 1], [-1, -1]].forEach(function (v, z) {
        if (t === 'P' || t === 'R' && z > 3) return;
        var r = [], X = x + v[0], Y = y + v[1]; while (X >= 0 && Y >= 0 && X < n && Y < n) { r.push(Y * n + X); X += v[0]; Y += v[1]; } if (r.length) raies[i].push(r);
      });
    }
    // la pièce en q attaque-t-elle la case c ? (mur : le roi blanc)
    function touche(q, c, mur) {
      if (t === 'P') return Math.floor(c / n) === Math.floor(q / n) - 1 && Math.abs(c % n - q % n) === 1;
      for (var a = 0; a < raies[q].length; a++) for (var z = 0; z < raies[q][a].length; z++) { if (raies[q][a][z] === c) return true; if (raies[q][a][z] === mur) break; }
      return false;
    }
    var att = new Uint8Array(V); for (k = 0; k < N; k++) for (q = 0; q < N; q++) if (q !== k) for (b = 0; b < N; b++) att[(k * N + q) * N + b] = touche(q, b, k) ? 1 : 0;
    function permis(k, q, b) { return !pr(k, b) && k !== q && b !== q; }
    // une promotion : gagnée si la dame n'est ni prise ni cause d'un pat
    function promue(k, q, b) {
      if (q === k || q === b || pr(q, b) && !pr(q, k)) return false;
      var D = table(n, 'Q'); return D.noirs(k, q, b) !== 0;
    }
    var api = {
      blancs: function (k, q, b) { return W[(k * N + q) * N + b]; }, noirs: function (k, q, b) { return B[(k * N + q) * N + b]; }
    };
    tables[n + t] = api;
    for (var tour = 1, change = true; change && tour < 120; tour++) {
      change = false;
      for (k = 0; k < N; k++) for (q = t === 'P' ? n : 0; q < (t === 'P' ? N - n : N); q++) for (b = 0; b < N; b++) {
        if (!permis(k, q, b)) continue;
        i = (k * N + q) * N + b;
        if (tour % 2 === 1 && !B[i]) {   // aux noirs : perdu si tous leurs coups le sont (et s'ils sont mat, tout de suite)
          var v = voisins[b], nb = 0, tous = true;
          for (j = 0; j < v.length && tous; j++) { if (pr(k, v[j]) || (v[j] !== q && att[(k * N + q) * N + v[j]] && !(t !== 'P' && false))) continue; nb++; if (v[j] === q || !W[(k * N + q) * N + v[j]]) tous = false; }
          // derrière le roi noir, la raie continue : une case « à l'ombre » du roi reste attaquée (att ne connaît pas le roi noir, donc c'est déjà compté)
          if (tous && (nb || t !== 'P' && att[i])) { B[i] = tour; change = true; }
        }
        if (tour % 2 === 0 && !W[i] && !att[i]) {   // aux blancs : gagné si un coup mène à une position perdue pour les noirs
          var g = false;
          for (j = 0; j < voisins[k].length && !g; j++) { x = voisins[k][j]; if (permis(x, q, b) && B[(x * N + q) * N + b]) g = true; }
          if (t === 'P') { x = q - n; if (x !== k && x !== b) g = g || (x < n ? promue(k, x, b) : B[(k * N + x) * N + b] > 0); }
          else for (j = 0; j < raies[q].length && !g; j++) for (d = 0; d < raies[q][j].length; d++) { x = raies[q][j][d]; if (x === k || x === b) break; if (B[(k * N + x) * N + b]) { g = true; break; } }
          if (g) { W[i] = tour; change = true; }
        }
      }
      if (tour < 3) change = true;
    }
    return api;
  }
  // la distance au but de la position s (0 : pas gagnée). but : 'mat' ou 'promo'
  function distance(s) {
    var k = E.roi(s, 'w'), b = E.roi(s, 'b'), q = s.sq.findIndex(function (p) { return p && p.c === 'w' && p.t !== 'K'; });
    if (q < 0) return 0;
    if (!E.coups(s).length && !E.enEchec(s, s.tour)) return 0;
    return table(s.w, s.sq[q].t)[s.tour === 'w' ? 'blancs' : 'noirs'](k, q, b);
  }
  // la défense la plus longue du roi noir
  function defend(s) {
    var r = null, d = -1;
    E.coups(s).forEach(function (m) { var v = distance(E.jouer(s, m)) || 999; if (v > d) { d = v; r = m; } });
    return r;
  }

  var api = { POINTS: POINTS, MAT: MAT, materiel: materiel, gains: gains, meilleurs: meilleurs, pareil: pareil, visees: visees, clouees: clouees, reponse: reponse, mats: mats, evite: evite, passe: passe, table: table, distance: distance, defend: defend };
  if (node) module.exports = api; else racine.Calcul = api;
})(typeof window !== 'undefined' ? window : this);
