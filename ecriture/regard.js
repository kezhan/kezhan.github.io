// Les mesures du regard : comparer deux traits (forme, sens, place, taille). Sert à jeu-ecriture, trait par trait, et à juge.js, mot entier.
// Les points sont des { x, y } ; un interligne vaut 100, y vers le bas.
(function () {
  'use strict';
  var PAS = 4;                           // le pas des modèles de cursive.js
  function dist(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }
  function longueur(pts) { var l = 0, i; for (i = 1; i < pts.length; i++) l += dist(pts[i - 1], pts[i]); return l; }
  function echant(pts, n) {              // n points à égale distance le long du trait
    var L = longueur(pts), out = [pts[0]], pas = L / (n - 1), reste = pas, i, a, b, d, u;
    if (L < 1e-6) { for (i = 1; i < n; i++) out.push(pts[0]); return out; }
    for (i = 1; i < pts.length && out.length < n; i++) {
      a = pts[i - 1]; b = pts[i]; d = dist(a, b); if (!d) continue; u = reste;
      while (u <= d + 1e-9 && out.length < n) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; }
      reste = u - d;
    }
    while (out.length < n) out.push(pts[pts.length - 1]);
    return out;
  }
  function milieu(pts) { var x = 0, y = 0; pts.forEach(function (p) { x += p.x; y += p.y; }); return { x: x / pts.length, y: y / pts.length }; }
  function borne(v, lim) { return Math.max(-lim, Math.min(lim, v)); }
  function rayon(pts, c) { var s = 0; pts.forEach(function (p) { s += (p.x - c.x) * (p.x - c.x) + (p.y - c.y) * (p.y - c.y); }); return Math.sqrt(s / pts.length); }
  // Apparie deux traits de n points en laissant un peu de jeu sur le rythme, et rend trois mesures :
  //   d : l'écart moyen ; p90 : l'écart que neuf points sur dix ne dépassent pas ;
  //   dir : l'accord des directions le long du chemin (1 : on avance partout comme le modèle ; 0 : rien à voir ; -1 : à l'envers).
  // L'écart moyen seul laissait passer un gribouillage resté près du trait, ou un trait droit à la place d'une courbe.
  function compare(A, B) {
    var n = A.length, r = Math.max(4, Math.round(n * 0.14)), INF = 1e12, D = new Float64Array(n * n), i, j, d, m;
    for (i = 0; i < n * n; i++) D[i] = INF;
    for (i = 0; i < n; i++) for (j = Math.max(0, i - r); j <= Math.min(n - 1, i + r); j++) {
      d = Math.hypot(A[i].x - B[j].x, A[i].y - B[j].y);
      if (!i && !j) { D[0] = 2 * d; continue; }
      m = INF;
      if (i && j && D[(i - 1) * n + j - 1] + 2 * d < m) m = D[(i - 1) * n + j - 1] + 2 * d;
      if (i && D[(i - 1) * n + j] + d < m) m = D[(i - 1) * n + j] + d;
      if (j && D[i * n + j - 1] + d < m) m = D[i * n + j - 1] + d;
      D[i * n + j] = m;
    }
    var w = Math.max(2, Math.min(4, Math.round(n / 12))), ec = [], sc = 0, sp = 0;
    i = j = n - 1;
    for (;;) {                           // on remonte l'appariement, de la fin au début
      ec.push(Math.hypot(A[i].x - B[j].x, A[i].y - B[j].y));
      var a0 = A[Math.max(0, i - w)], a1 = A[Math.min(n - 1, i + w)], b0 = B[Math.max(0, j - w)], b1 = B[Math.min(n - 1, j + w)];
      var ax = a1.x - a0.x, ay = a1.y - a0.y, bx = b1.x - b0.x, by = b1.y - b0.y, la = Math.hypot(ax, ay);
      if (la > 1e-6) sc += (ax * bx + ay * by) / la;
      sp += Math.hypot(bx, by);
      if (!i && !j) break;
      var c1 = i && j ? D[(i - 1) * n + j - 1] : INF, c2 = i ? D[(i - 1) * n + j] : INF, c3 = j ? D[i * n + j - 1] : INF;
      if (c1 <= c2 && c1 <= c3) { i--; j--; } else if (c2 <= c3) i--; else j--;
    }
    ec.sort(function (x, y) { return x - y; });
    return { d: D[n * n - 1] / (2 * n), p90: ec[Math.floor(0.9 * (ec.length - 1))], dir: sp > 1e-6 ? sc / sp : 1 };
  }
  function aire(P, a, b) {                // aire signée balayée entre les points a et b (son signe dit dans quel sens ça tourne)
    var s = 0, i; for (i = a; i < b; i++) s += P[i].x * P[i + 1].y - P[i + 1].x * P[i].y;
    return (s + P[b].x * P[a].y - P[a].x * P[b].y) / 2;
  }
  // Le rond tourné à l'envers : par morceaux, on compare le sens dans lequel tournent le modèle et l'enfant.
  function tourneMal(Uu, Eu, L) {
    var m = Math.max(1, Math.min(14, Math.round(L / 140))), n = Eu.length, pas = (n - 1) / m, k, ae = [], au = [], seuil = 0.055 * (L / m) * (L / m);
    for (k = 0; k < m; k++) { var a = Math.round(k * pas), b = Math.round((k + 1) * pas); ae.push(aire(Eu, a, b)); au.push(aire(Uu, a, b)); }
    for (k = 0; k < m; k++) {
      if (Math.abs(ae[k]) < seuil || ae[k] * au[k] >= 0 || Math.abs(au[k]) < 0.45 * Math.abs(ae[k])) continue;
      var voisin = (k > 0 && ae[k - 1] * au[k] > 0 && Math.abs(ae[k - 1]) > 0.5 * Math.abs(au[k])) || (k < m - 1 && ae[k + 1] * au[k] > 0 && Math.abs(ae[k + 1]) > 0.5 * Math.abs(au[k]));
      if (!voisin) return true;
    }
    return false;
  }
  function boiteDe(pts) { var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 }; pts.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); return b; }
  // Pose le trait U de l'enfant à côté du trait E : ramenés au même nombre de points, U est recentré sur E (de « lim » au plus)
  // et, si « ech » le permet, remis à sa taille : [mini, maxi] garde les proportions (un geste un peu plus petit ou plus grand
  // reste le bon geste) ; 'libre' étire largeur et hauteur à part, sans limite de place (la bonne forme, mais mal posée ?).
  function forme(U, E, lim, ech) {
    var Lu = longueur(U), Le = longueur(E), N = Math.max(12, Math.min(150, Math.round(Math.max(Lu, Le) / 11)));
    var Eu = echant(E, N), Uu = echant(U, N), ce = milieu(Eu), cu = milieu(Uu), sx = 1, sy = 1;
    if (ech === 'libre') {
      var be = boiteDe(Eu), bu = boiteDe(Uu);
      if (be.x1 - be.x0 > 40 && bu.x1 - bu.x0 > 8) sx = Math.max(0.4, Math.min(2.5, (be.x1 - be.x0) / (bu.x1 - bu.x0)));
      if (be.y1 - be.y0 > 40 && bu.y1 - bu.y0 > 8) sy = Math.max(0.4, Math.min(2.5, (be.y1 - be.y0) / (bu.y1 - bu.y0)));
      ce = { x: (be.x0 + be.x1) / 2, y: (be.y0 + be.y1) / 2 }; cu = { x: (bu.x0 + bu.x1) / 2, y: (bu.y0 + bu.y1) / 2 };
    } else if (ech) { var re = rayon(Eu, ce), ru = rayon(Uu, cu); if (re > 20 && ru > 4) sx = sy = Math.max(ech[0], Math.min(ech[1], re / ru)); }
    var t = { x: borne(ce.x - cu.x, lim.x), y: borne(ce.y - cu.y, lim.y) };
    var Ut = Uu.map(function (p) { return { x: cu.x + (p.x - cu.x) * sx + t.x, y: cu.y + (p.y - cu.y) * sy + t.y }; }), c = compare(Ut, Eu);
    var bt = boiteDe(Ut), bm = boiteDe(Eu);
    c.deb = dist(Ut[0], Eu[0]); c.fin = dist(Ut[N - 1], Eu[N - 1]); c.t = t; c.s = sx; c.sy = sy;
    c.boite = Math.max(Math.abs(bt.x1 - bt.x0 - bm.x1 + bm.x0), Math.abs(bt.y1 - bt.y0 - bm.y1 + bm.y0));    // un « < » n'est pas un trait debout : il prend bien plus de place en largeur
    c.ratio = longueur(Uu) / Math.max(1, longueur(Eu)); c.tourne = tourneMal(Uu, Eu, Math.max(Lu, Le)); c.j = E.length - 1;
    return c;
  }
  // L'enfant a peut-être levé le crayon en route : on cherche le début de E qui va jusque-là où il s'est arrêté. Quand le
  // modèle repasse sur lui-même (les jambes du n, du m, du p), plusieurs endroits conviennent : on garde celui qui ressemble le plus.
  function debutDe(U, E, lim) {
    var Lu = longueur(U), n = E.length, uf = U[U.length - 1];
    var t0 = { x: borne(E[0].x - U[0].x, lim.x), y: borne(E[0].y - U[0].y, lim.y) };
    var jmin = Math.min(n - 1, Math.floor(0.55 * Lu / PAS)), jmax = Math.min(n - 1, Math.ceil(1.7 * Lu / PAS) + 3), j, ds = [], cands = [], dmin = 1e9;
    for (j = jmin; j <= jmax; j++) { ds[j] = Math.hypot(E[j].x - uf.x - t0.x, E[j].y - uf.y - t0.y); dmin = Math.min(dmin, ds[j]); }
    for (j = jmin; j <= jmax; j++) if ((j === jmin || ds[j] <= ds[j - 1]) && (j === jmax || ds[j] < ds[j + 1]) && ds[j] <= dmin + 30) cands.push(j);
    cands.sort(function (a, b) { return ds[a] - ds[b]; });
    var finE = Math.max(2, Math.round(Math.min(40, 0.1 * n * PAS) / PAS)), mieux = null, vus = {};
    cands.slice(0, 4).forEach(function (best) {
      if (best >= n - 1 - finE) best = n - 1;
      if (vus[best]) return; vus[best] = 1;
      var c = forme(U, E.slice(0, best + 1), lim, null); c.j = best; c.ratio = Lu / Math.max(1, best * PAS); c.cout = c.d * (1 + Math.abs(1 - c.ratio)) / Math.max(0.2, c.dir);
      if (!mieux || c.cout < mieux.cout) mieux = c;
    });
    return mieux;
  }
  (typeof window === 'undefined' ? globalThis : window).Regard = { dist: dist, longueur: longueur, echant: echant, milieu: milieu, borne: borne, rayon: rayon, compare: compare, aire: aire, tourneMal: tourneMal, boiteDe: boiteDe, forme: forme, debutDe: debutDe };
})();
