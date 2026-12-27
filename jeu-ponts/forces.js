// Les ponts du monde : les vraies forces dans un pont, calculées, sans dessin. Même fichier pour la page (window.Forces) et pour node (verifier-forces.js).
//  - ossature : des barres qui s'allongent et qui plient (éléments finis plans, matrice de rigidité), avec des câbles qui ne savent que tirer ;
//  - corde : la forme exacte d'une corde sous ses charges (polygone funiculaire de longueur donnée) ;
//  - arche : la ligne de poussée la mieux centrée dans les pierres ; elle doit y rester ;
//  - poutre : une planche posée sur ses deux bords, moment et flèche.
// Repère du dessin : x vers la droite, y vers le bas ; les charges sont des poids (vers le bas).
(function (racine) {
  'use strict';
  var F = {};

  // ---------- une ossature : n = [[x, y, tient en x, tient en y, tient en rotation]], b = [{ a, b, A, I, cable, cle }] ; enleve = { cle: 1 } ; charges = [[nœud, poids]]
  function resoudre(A, f) {      // pivot de Gauss ; null si la structure est un mécanisme
    var n = f.length, i, j, k, p, m, t;
    for (i = 0; i < n; i++) {
      p = i; for (j = i + 1; j < n; j++) if (Math.abs(A[j][i]) > Math.abs(A[p][i])) p = j;
      if (Math.abs(A[p][i]) < 1e-9) return null;
      if (p !== i) { t = A[p]; A[p] = A[i]; A[i] = t; t = f[p]; f[p] = f[i]; f[i] = t; }
      for (j = i + 1; j < n; j++) { m = A[j][i] / A[i][i]; if (!m) continue; for (k = i; k < n; k++) A[j][k] -= m * A[i][k]; f[j] -= m * f[i]; }
    }
    for (i = n - 1; i >= 0; i--) { for (k = i + 1; k < n; k++) f[i] -= A[i][k] * f[k]; f[i] /= A[i][i]; }
    return f;
  }
  F.ossature = function (S, charges, enleve) {
    var N = S.n.length, lib = [], q = 0, i, mou = {}, r, tour, u;
    for (i = 0; i < N; i++) for (r = 0; r < 3; r++) lib.push(S.n[i][2 + r] ? -1 : q++);
    function barre(e, k) {
      var a = S.n[e.a], b = S.n[e.b], dx = b[0] - a[0], dy = b[1] - a[1], L = Math.hypot(dx, dy), c = dx / L, s = dy / L, EA = e.A * (mou[k] ? 1e-6 : 1), EI = e.I;
      return { L: L, c: c, s: s, k: [EA / L, 12 * EI / (L * L * L), 6 * EI / (L * L), 4 * EI / L, 2 * EI / L], d: [e.a * 3, e.a * 3 + 1, e.a * 3 + 2, e.b * 3, e.b * 3 + 1, e.b * 3 + 2] };
    }
    for (tour = 0; tour < 12; tour++) {
      var K = [], f = []; for (i = 0; i < q; i++) { K.push(new Float64Array(q)); f.push(0); }
      S.b.forEach(function (e, k) {
        if (enleve && enleve[e.cle]) return; var g = barre(e, k), a = g.k, c = g.c, s = g.s,
          l = [[a[0], 0, 0, -a[0], 0, 0], [0, a[1], a[2], 0, -a[1], a[2]], [0, a[2], a[3], 0, -a[2], a[4]], [-a[0], 0, 0, a[0], 0, 0], [0, -a[1], -a[2], 0, a[1], -a[2]], [0, a[2], a[4], 0, -a[2], a[3]]],
          R = [[c, s, 0, 0, 0, 0], [-s, c, 0, 0, 0, 0], [0, 0, 1, 0, 0, 0], [0, 0, 0, c, s, 0], [0, 0, 0, -s, c, 0], [0, 0, 0, 0, 0, 1]], i, j, m, n, v;
        for (i = 0; i < 6; i++) for (j = 0; j < 6; j++) { v = 0; for (m = 0; m < 6; m++) if (R[m][i]) for (n = 0; n < 6; n++) if (R[n][j]) v += R[m][i] * l[m][n] * R[n][j]; var x = lib[g.d[i]], y = lib[g.d[j]]; if (x >= 0 && y >= 0) K[x][y] += v; }
      });
      // un nœud que plus rien ne tient : on l'immobilise, il ne porte rien
      for (i = 0; i < q; i++) if (K[i][i] < 1e-7) K[i][i] = 1;
      charges.forEach(function (c) { var x = lib[c[0] * 3 + 1]; if (x >= 0) f[x] += c[1]; });
      u = resoudre(K, f); if (!u) return null;
      var change = false, U = function (d) { return lib[d] < 0 ? 0 : u[lib[d]]; }, res = S.b.map(function (e, k) {
        if (enleve && enleve[e.cle]) return { N: 0, M: 0 }; var g = barre(e, k), d = g.d, al = (U(d[3]) - U(d[0])) * g.c + (U(d[4]) - U(d[1])) * g.s, w1 = -U(d[0]) * g.s + U(d[1]) * g.c, w2 = -U(d[3]) * g.s + U(d[4]) * g.c;
        if (e.cable) { var m = al < 0; if (m !== !!mou[k]) { mou[k] = m; change = true; } }
        return { N: mou[k] ? 0 : e.A * al / g.L, M: Math.max(Math.abs(g.k[2] * (w1 - w2) + g.k[3] * U(d[2]) + g.k[4] * U(d[5])), Math.abs(g.k[2] * (w1 - w2) + g.k[4] * U(d[2]) + g.k[3] * U(d[5]))) };
      });
      if (!change) break;
    }
    var dep = S.n.map(function (n, i) { return [U(i * 3), U(i * 3 + 1)]; }), maxi = 0; dep.forEach(function (d) { maxi = Math.max(maxi, Math.hypot(d[0], d[1])); });
    return { b: res, n: dep, maxi: maxi };      // N > 0 : la barre est tirée
  };
  // un poids posé en x sur le tablier (nœuds rangés de gauche à droite) : partagé entre les deux nœuds voisins
  F.poser = function (S, ligne, x, poids) {
    for (var i = 0; i + 1 < ligne.length; i++) { var a = S.n[ligne[i]][0], b = S.n[ligne[i + 1]][0]; if (x >= a && x <= b) { var t = (x - a) / (b - a); return [[ligne[i], poids * (1 - t)], [ligne[i + 1], poids * t]]; } } return [];
  };

  // ---------- la corde : poids w[i] aux n-1 points intérieurs, portée l, longueur s ; rend les creux et la traction horizontale
  function moments(w, pas) { var n = w.length + 1, R = 0, m = [0], v, i; for (i = 0; i < w.length; i++) R += w[i] * (n - 1 - i) / n; v = R; for (i = 0; i < w.length; i++) { m.push(m[i] + v * pas); v -= w[i]; } m.push(0); return m; }
  F.moments = moments;
  F.corde = function (w, l, s) {
    var n = w.length + 1, pas = l / n, m = moments(w, pas), bas = 1e-6, haut = 1e9, k, h, i, t, H; function longueur(H) { t = 0; for (i = 0; i < n; i++) t += Math.hypot(pas, (m[i + 1] - m[i]) / H); return t; }
    for (k = 0; k < 90; k++) { h = Math.sqrt(bas * haut); if (longueur(h) > s) bas = h; else haut = h; } H = Math.sqrt(bas * haut);
    return { H: H, y: m.map(function (v) { return v / H; }), T: m.slice(1).map(function (v, i) { return Math.hypot(H, (v - m[i]) / pas); }) };
  };

  // ---------- l'arche : axe y[i] (hauteur) à pas égaux, poids w intérieurs ; la ligne de poussée a + b·i + c·m[i] la plus proche de l'axe
  F.arche = function (axe, w, pas) {
    var m = moments(w, pas), n = axe.length, A = [new Float64Array(3), new Float64Array(3), new Float64Array(3)], f = [0, 0, 0];
    axe.forEach(function (y, i) { var v = [1, i / (n - 1), m[i] / 1e3]; v.forEach(function (p, r) { f[r] += p * y; v.forEach(function (q, c) { A[r][c] += p * q; }); }); });
    var s = resoudre(A, f), l = axe.map(function (y, i) { return s[0] + s[1] * i / (n - 1) + s[2] * m[i] / 1e3; }), e = 0; l.forEach(function (y, i) { e = Math.max(e, Math.abs(y - axe[i])); });
    return { ligne: l, ecart: e, H: 1e3 / s[2] };
  };

  // ---------- la planche : portée l, largeur b, épaisseur h, module E ; un poids p posé à la distance a du bord gauche
  F.poutre = function (o, a, p) {
    var l = o.l, I = o.b * o.h * o.h * o.h / 12, c = l - a; return {
      I: I, contrainte: function (x) { var M = x < a ? p * c * x / l : p * a * (l - x) / l; return M * o.h / 2 / I; },      // en haut elle écrase, en bas elle étire
      fleche: function (x) { return x <= a ? p * c * x * (l * l - c * c - x * x) / (6 * l * o.E * I) : p * a * (l - x) * (l * l - a * a - (l - x) * (l - x)) / (6 * l * o.E * I); }
    };
  };

  // ---------- les ponts à barres, dans le monde du jeu (tablier à y = 380, eau à 545)
  var Y = 380;
  function chantier() { var S = { n: [], b: [], route: [] }; S.pt = function (x, y, fx, fy, fr) { S.n.push([x, y, fx, fy, fr]); return S.n.length - 1; }; S.ba = function (a, b, o) { S.b.push(Object.assign({ a: a, b: b, cle: (o.sorte || 'b') + (o.no === undefined ? S.b.length : o.no) }, o)); return S.b.length - 1; }; return S; }
  F.treillis = function () {      // six carreaux de 90 : le haut est écrasé, le bas étiré
    var S = chantier(), h = [], i, B = { A: 2600, I: 60, sorte: 'barre' }; for (i = 0; i <= 6; i++) S.route.push(S.pt(330 + i * 90, Y, i === 0, i === 0 || i === 6)); for (i = 1; i < 6; i++) h[i] = S.pt(330 + i * 90, Y - 96);
    for (i = 0; i < 6; i++) S.ba(S.route[i], S.route[i + 1], { A: 3200, I: 700, route: true, sorte: 'route' }); for (i = 1; i < 5; i++) S.ba(h[i], h[i + 1], Object.assign({}, B, { sorte: 'haut' }));
    S.ba(S.route[0], h[1], Object.assign({}, B, { sorte: 'penchee' })); S.ba(h[5], S.route[6], Object.assign({}, B, { sorte: 'penchee' })); for (i = 1; i < 6; i++) S.ba(h[i], S.route[i], B);
    [[1, 2], [2, 3]].forEach(function (p) { S.ba(h[p[0]], S.route[p[1]], Object.assign({}, B, { sorte: 'penchee' })); }); [[5, 4], [4, 3]].forEach(function (p) { S.ba(h[p[0]], S.route[p[1]], Object.assign({}, B, { sorte: 'penchee' })); });
    S.mort = S.route.slice(1, 6).map(function (k) { return [k, 1.2]; }); S.xa = 330; S.xb = 870; S.limite = 26; return S;
  };
  // « enleve » : sans sa suspente, le grand câble se redresse à cet endroit (une corde ne fait un angle que là où on la tire)
  F.suspendu = function (enleve) {
    var S = chantier(), n = 16, i, pas = 40, x0 = 280, xg = 360, xd = 840, haut = 170, c = [], C = { A: 60000, I: 1, cable: true }; for (i = 0; i <= n; i++) S.route.push(S.pt(x0 + i * pas, Y, i === 0, i === 0 || i === n));
    var tg = S.pt(xg, haut), td = S.pt(xd, haut), pg = S.pt(xg, 560, 1, 1, 1), pd = S.pt(xd, 560, 1, 1, 1), ag = S.pt(150, Y, 1, 1, 1), ad = S.pt(1050, Y, 1, 1, 1); S.tours = [[xg, haut], [xd, haut]];
    for (i = 0; i < n; i++) S.ba(S.route[i], S.route[i + 1], { A: 6000, I: 900000, route: true, sorte: 'route' });
    S.ba(tg, pg, { A: 200000, I: 4000000, sorte: 'tour' }); S.ba(td, pd, { A: 200000, I: 4000000, sorte: 'tour' });
    for (i = 3; i < 14; i++) { var u = (x0 + i * pas - 600) / 240; c[i] = S.pt(x0 + i * pas, 330 - (330 - haut) * u * u); } var l = [ag, tg]; for (i = 3; i < 14; i++) if (!(enleve && enleve['suspente' + i])) l.push(c[i]); l.push(td, ad);
    for (i = 0; i + 1 < l.length; i++) S.ba(l[i], l[i + 1], Object.assign({}, C, { sorte: 'grand', cle: i === 0 || i === l.length - 2 ? 'retenue' + (i ? 1 : 0) : 'grand' })); for (i = 3; i < 14; i++) S.ba(c[i], S.route[i], Object.assign({}, C, { A: 20000, I: 0, sorte: 'suspente', no: i }));
    S.mort = S.route.slice(1, n).map(function (k) { return [k, 2.4]; }); S.xa = x0; S.xb = x0 + n * pas; S.limite = 30; return S;
  };
  F.haubans = function (haut) {      // deux mâts, des câbles en éventail ; « haut » : la hauteur des mâts au-dessus de la route
    var S = chantier(), n = 16, pas = 40, x0 = 280, i, C = { A: 6000, I: 0, cable: true, sorte: 'hauban' }; haut = haut || 190; for (i = 0; i <= n; i++) S.route.push(S.pt(x0 + i * pas, Y, i === 0, i === 0 || i === n));
    for (i = 0; i < n; i++) S.ba(S.route[i], S.route[i + 1], { A: 60000, I: 110000, route: true, sorte: 'route' }); S.tours = [];
    [4, 12].forEach(function (m) { var x = x0 + m * pas, p = S.pt(x, 560, 1, 1, 1), t = [S.route[m]]; for (i = 1; i <= 3; i++) t.push(S.pt(x, Y - haut * (.4 + .2 * i))); S.tours.push([x, Y - haut]); S.ba(p, t[0], { A: 200000, I: 9000000, sorte: 'tour' }); for (i = 0; i < 3; i++) S.ba(t[i], t[i + 1], { A: 200000, I: 9000000, sorte: 'tour' });
      for (i = 1; i <= 3; i++) [-1, 1].forEach(function (s) { S.ba(t[i], S.route[m + s * i], C); }); });
    S.mort = S.route.slice(1, n).map(function (k) { return [k, 2.4]; }); S.xa = x0; S.xb = x0 + n * pas; S.limite = 10; return S;
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = F; else racine.Forces = F;
})(this);
