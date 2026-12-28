// Regarder un trait de caractère chinois : le bon trait, dans le bon ordre, dans le bon sens. Sert à jeu-chinois et au module d'écriture (ecriture.js).
// Les points sont des [x, y] dans le carré de 1024 du caractère, y vers le bas ; g = { n, med: [médiane de chaque trait] }.
(function () {
  'use strict';
  function dist(a, b) { var dx = a[0] - b[0], dy = a[1] - b[1]; return Math.sqrt(dx * dx + dy * dy); }
  function longueur(p) { var s = 0; for (var i = 1; i < p.length; i++) s += dist(p[i - 1], p[i]); return s; }
  // n points à distance régulière le long de la ligne
  function reech(p, n) {
    var tot = longueur(p), out = [p[0].slice(0, 2)];
    if (tot < 1e-6) { while (out.length < n) out.push(p[0].slice(0, 2)); return out; }
    var pas = tot / (n - 1), acc = 0, i = 1, a = p[0];
    while (out.length < n - 1 && i < p.length) {
      var d = dist(a, p[i]);
      if (acc + d >= pas && d > 0) { var f = (pas - acc) / d; a = [a[0] + (p[i][0] - a[0]) * f, a[1] + (p[i][1] - a[1]) * f]; out.push(a); acc = 0; }
      else { acc += d; a = p[i]; i++; }
    }
    while (out.length < n) out.push(p[p.length - 1].slice(0, 2));
    return out;
  }
  // Tolérances, dans le carré de 1024 du caractère ; réglées par outils/mesurer.js sur des milliers de tracés simulés.
  // À 4 ans tout est plus large : on demande le bon trait, au bon endroit à peu près, dans le bon sens.
  var TOL = {
    '4': { debut: 300, fin: 340, moy: 230, forme: 210, rmin: 0.5, rmax: 2.5, cos: -0.05, point: 190, fleche: 0.36, fleche0: 40 },
    '7': { debut: 225, fin: 255, moy: 140, forme: 125, rmin: 0.58, rmax: 1.9, cos: 0.2, point: 120, fleche: 0.3, fleche0: 25 }
  };
  TOL['3'] = TOL['4']; TOL['9'] = TOL['7'];
  function etendue(p) { var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9, i; for (i = 0; i < p.length; i++) { x0 = Math.min(x0, p[i][0]); x1 = Math.max(x1, p[i][0]); y0 = Math.min(y0, p[i][1]); y1 = Math.max(y1, p[i][1]); } return Math.sqrt((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0)); }
  // les flèches : de combien le trait s'écarte, d'un côté et de l'autre, de la ligne droite qui joint ses deux bouts,
  // par rapport à sa taille (c'est ce qui distingue un coin d'un trait droit)
  function fleches(p, taille) {
    var a = p[0], b = p[p.length - 1], dx = b[0] - a[0], dy = b[1] - a[1], c = Math.sqrt(dx * dx + dy * dy) || 1, haut = 0, bas = 0, i, h;
    for (i = 1; i < p.length - 1; i++) { h = ((p[i][0] - a[0]) * dy - (p[i][1] - a[1]) * dx) / c; if (h > haut) haut = h; if (h < bas) bas = h; }
    return [haut / Math.max(taille, 1), bas / Math.max(taille, 1)];
  }
  // Compare le geste U à la médiane M : départ, arrivée, sens, forme générale, taille.
  // Une main qui tremble allonge beaucoup le chemin parcouru sans changer le trait : la taille se lit donc sur l'étendue du geste,
  // et le sens sur de longues cordes (un quart du trait), pas sur de petits bouts.
  function comparer(U, M, tol) {
    var N = 20, u = reech(U, N), m = reech(M, N), lu = longueur(U), lm = longueur(M), i;
    var moy = 0, inv = 0, cu = [0, 0], cm = [0, 0];
    for (i = 0; i < N; i++) { moy += dist(u[i], m[i]); inv += dist(u[i], m[N - 1 - i]); cu[0] += u[i][0]; cu[1] += u[i][1]; cm[0] += m[i][0]; cm[1] += m[i][1]; }
    moy /= N; inv /= N; cu[0] /= N; cu[1] /= N; cm[0] /= N; cm[1] /= N;
    var forme = 0, sc = 0, sn = 0;
    for (i = 0; i < N; i++) forme += dist([u[i][0] - cu[0], u[i][1] - cu[1]], [m[i][0] - cm[0], m[i][1] - cm[1]]);
    forme /= N;
    for (i = 5; i < N; i += 2) {
      var ax = u[i][0] - u[i - 5][0], ay = u[i][1] - u[i - 5][1], bx = m[i][0] - m[i - 5][0], by = m[i][1] - m[i - 5][1];
      sc += ax * bx + ay * by; sn += Math.sqrt((ax * ax + ay * ay) * (bx * bx + by * by));
    }
    var cos = sn > 1e-6 ? sc / sn : 1;
    var d0 = dist(u[0], m[0]), d1 = dist(u[N - 1], m[N - 1]), e0 = dist(u[0], m[N - 1]), e1 = dist(u[N - 1], m[0]);
    var eu = etendue(u), em = etendue(m), petit = lm < 150, r = { score: moy + forme * 0.5, envers: false, ok: false };
    if (petit) {   // un point : un petit coup de pinceau au bon endroit, pas à l'envers s'il est assez long pour avoir un sens
      var ferme = lu > 130 && dist(u[0], u[N - 1]) < lu * 0.3;   // un rond ou un gribouillis : ce n'est pas un coup de pinceau
      var pres = dist(cu, cm) <= tol.point && eu <= em * tol.rmax + 70 && lu <= lm * 3 + 150 && !ferme;
      var vx = u[N - 1][0] - u[0][0], vy = u[N - 1][1] - u[0][1], wx = m[N - 1][0] - m[0][0], wy = m[N - 1][1] - m[0][1];
      var contre = eu > 55 && vx * wx + vy * wy < -0.35 * Math.sqrt((vx * vx + vy * vy) * (wx * wx + wy * wy));
      r.ok = pres && !contre; r.envers = pres && contre; r.score = dist(cu, cm) + forme * 0.5;
      return r;
    }
    var tourne = d0 + d1 > e0 + e1;   // le départ est du côté de l'arrivée
    var ratio = eu / Math.max(em, 1), taille = ratio >= tol.rmin && ratio <= tol.rmax && lu <= lm * 2.8 + 160;
    var fu = fleches(u, eu), fm = fleches(m, em), jeu = tol.fleche + tol.fleche0 / Math.max(em, 1);
    var courbe = em < 260 || (Math.abs(fu[0] - fm[0]) <= jeu && Math.abs(fu[1] - fm[1]) <= jeu);
    r.ok = !tourne && taille && courbe && d0 <= tol.debut && d1 <= tol.fin && moy <= tol.moy && forme <= tol.forme && cos >= tol.cos;
    r.detail = { tourne: tourne, ratio: ratio, courbe: courbe, d0: d0, d1: d1, moy: moy, forme: forme, cos: cos };   // pour outils/mesurer.js
    r.envers = !r.ok && tourne && taille && e0 <= tol.debut && e1 <= tol.fin && inv <= tol.moy;
    return r;
  }
  // Le verdict pour le trait i du caractère g : 'ok', 'tape' (le doigt n'a fait que se poser), 'ordre' (c'est un trait qui vient
  // plus tard), 'deja' (un trait déjà tracé), 'sens' (à l'envers) ou 'forme'. tape : en dessous de cette longueur, c'est un tapotement.
  function verdict(U, g, i, age, tape) {
    var tol = TOL[age] || TOL['7'], r = comparer(U, g.med[i], tol), autre = -1, sa = 1e9, j, rj;
    if (longueur(U) < (tape || 14)) return 'tape';
    for (j = i + 1; j < g.n; j++) { rj = comparer(U, g.med[j], tol); if (rj.ok && rj.score < sa) { sa = rj.score; autre = j; } }
    if (r.ok && !(autre >= 0 && sa < r.score * 0.7)) return 'ok';
    if (autre >= 0) return 'ordre';
    if (r.envers) return 'sens';
    for (j = 0; j < i; j++) if (comparer(U, g.med[j], tol).ok) return 'deja';
    return 'forme';
  }
  // Le contour d'un trait (« M… Q… L… C… Z », y vers le haut), en points dans le carré de 1024, y vers le bas.
  function contour(d) {
    var m = String(d).match(/[MLQCZ]|-?\d+(?:\.\d+)?/g) || [], o = [], i = 0, c = '', x = 0, y = 0, k, t, u; function n() { return +m[i++]; }
    while (i < m.length) {
      if (/[A-Z]/.test(m[i])) c = m[i++]; if (c === 'Z') continue; if (c === 'M' || c === 'L') { x = n(); y = n(); o.push([x, 900 - y]); continue; }
      var a = n(), b = n(), e = n(), f = n(), g = c === 'C' ? n() : 0, h = c === 'C' ? n() : 0;
      for (k = 1; k <= 6; k++) { t = k / 6; u = 1 - t; o.push(c === 'C' ? [u * u * u * x + 3 * u * u * t * a + 3 * u * t * t * e + t * t * t * g, 900 - (u * u * u * y + 3 * u * u * t * b + 3 * u * t * t * f + t * t * t * h)] : [u * u * x + 2 * u * t * a + t * t * e, 900 - (u * u * y + 2 * u * t * b + t * t * f)]); }
      x = c === 'C' ? g : e; y = c === 'C' ? h : f;
    } return o;
  }
  // l'épaisseur du trait le long de sa médiane : deux fois la distance au bord le plus proche
  function largeurs(c, med, n) {
    return reech(med, n).map(function (p) { var m = 1e9, i, a, b, dx, dy, l, u; for (i = 0; i < c.length; i++) { a = c[i]; b = c[(i + 1) % c.length]; dx = b[0] - a[0]; dy = b[1] - a[1]; l = dx * dx + dy * dy; u = l ? Math.max(0, Math.min(1, ((p[0] - a[0]) * dx + (p[1] - a[1]) * dy) / l)) : 0; m = Math.min(m, dist(p, [a[0] + dx * u, a[1] + dy * u])); } return 2 * m; });
  }
  (typeof window === 'undefined' ? globalThis : window).TraitsChinois = { contour: contour, largeurs: largeurs, TOL: TOL, comparer: comparer, verdict: verdict, longueur: longueur, reech: reech, dist: dist };
})();
