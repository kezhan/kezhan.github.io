// J'apprends à dessiner : la géométrie, le regard porté sur un tracé, les outils de peinture et le rangement compact des dessins.
// La feuille mesure toujours 1000 × 800 unités, quelle que soit la taille de l'écran. Un point est un tableau [x, y].
(function (global) {
  'use strict';
  var LARG = 1000, HAUT = 800;

  /* ───────────── formes ───────────── */
  function dist(a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }
  function longueur(p) { var l = 0, i; for (i = 1; i < p.length; i++) l += dist(p[i - 1], p[i]); return l; }
  function reech(p, d) {                 // des points régulièrement espacés de d unités (les deux bouts sont gardés)
    if (p.length < 2) return p.slice();
    var r = [p[0]], a = p[0], reste = d, i, l, t;
    for (i = 1; i < p.length; i++) {
      l = dist(a, p[i]);
      while (l >= reste && l > 0) { t = reste / l; a = [a[0] + (p[i][0] - a[0]) * t, a[1] + (p[i][1] - a[1]) * t]; r.push(a); l -= reste; reste = d; }
      reste -= l; a = p[i];
    }
    if (dist(r[r.length - 1], p[p.length - 1]) > 0.5) r.push(p[p.length - 1]);
    return r;
  }
  function E(cx, cy, rx, ry, depart, rot) {   // un ovale fermé, qui part du haut par défaut
    var r = [], n = Math.max(20, Math.round((rx + ry) / 4)), a0 = (depart === undefined ? -90 : depart) * Math.PI / 180, i, a, c = Math.cos((rot || 0) * Math.PI / 180), s = Math.sin((rot || 0) * Math.PI / 180), x, y;
    for (i = 0; i <= n; i++) { a = a0 - i / n * 2 * Math.PI; x = rx * Math.cos(a); y = ry * Math.sin(a); r.push([cx + x * c - y * s, cy + x * s + y * c]); }
    r.ferme = true; return r;
  }
  function G(p, ferme) { var q = p.slice(); if (ferme) q.push(p[0]); q = reech(q, 8); q.ferme = !!ferme; return ajouteCoins(q, p); }
  function ajouteCoins(q, coins) {       // le ré-échantillonnage ne doit pas raboter les pointes
    coins.forEach(function (c) { var m = 1e9, k = 0, i; for (i = 0; i < q.length; i++) if (dist(q[i], c) < m) { m = dist(q[i], c); k = i; } q[k] = c.slice(); });
    if (q.ferme) q[q.length - 1] = q[0].slice();
    return q;
  }
  function C(p, ferme) {                 // une courbe souple qui passe par tous les points
    var r = [], n = p.length, i, k, t, a, b, c, d;
    function P(j) { return ferme ? p[(j + n) % n] : p[Math.max(0, Math.min(n - 1, j))]; }
    for (i = 0; i < (ferme ? n : n - 1); i++) {
      a = P(i - 1); b = P(i); c = P(i + 1); d = P(i + 2);
      for (k = 0; k < 14; k++) { t = k / 14; r.push([0, 1].map(function (z) { return 0.5 * (2 * b[z] + (c[z] - a[z]) * t + (2 * a[z] - 5 * b[z] + 4 * c[z] - d[z]) * t * t + (3 * b[z] - a[z] - 3 * c[z] + d[z]) * t * t * t); })); }
    }
    r.push((ferme ? p[0] : p[n - 1]).slice()); r = reech(r, 8); r.ferme = !!ferme; return r;
  }
  function V(x0, x1, y, amp, n) { var r = [], i, m = 160; for (i = 0; i <= m; i++) r.push([x0 + (x1 - x0) * i / m, y - amp * Math.sin(i / m * n * 2 * Math.PI)]); return reech(r, 8); }
  function spirale(cx, cy, r, tours) { var p = [], i, m = 160; for (i = 0; i <= m; i++) { var a = Math.PI * 0.5 + i / m * tours * 2 * Math.PI, q = r * (1 - 0.93 * i / m); p.push([cx + q * Math.cos(a), cy + q * Math.sin(a)]); } return reech(p, 8); }
  function boite(p) { var b = [1e9, 1e9, -1e9, -1e9]; p.forEach(function (q) { b[0] = Math.min(b[0], q[0]); b[1] = Math.min(b[1], q[1]); b[2] = Math.max(b[2], q[0]); b[3] = Math.max(b[3], q[1]); }); return { x: b[0], y: b[1], X: b[2], Y: b[3], l: b[2] - b[0], h: b[3] - b[1], cx: (b[0] + b[2]) / 2, cy: (b[1] + b[3]) / 2 }; }
  function dedans(q, poly) { var r = false, i, j; for (i = 0, j = poly.length - 1; i < poly.length; j = i++) { var a = poly[i], b = poly[j]; if ((a[1] > q[1]) !== (b[1] > q[1]) && q[0] < (b[0] - a[0]) * (q[1] - a[1]) / (b[1] - a[1]) + a[0]) r = !r; } return r; }
  function plusPres(q, p) { var m = 1e9, i, d, k = 0; for (i = 0; i < p.length; i++) { d = (p[i][0] - q[0]) * (p[i][0] - q[0]) + (p[i][1] - q[1]) * (p[i][1] - q[1]); if (d < m) { m = d; k = i; } } return { d: Math.sqrt(m), i: k }; }
  function lisse(p, tours) {             // une moyenne glissante : le doigt qui tremble donne un trait plus doux, au même endroit
    var r = p, k; for (k = 0; k < tours; k++) r = r.map(function (q, i) { if (!i || i === r.length - 1) return q; var a = r[i - 1], b = r[i + 1]; return [(a[0] + 2 * q[0] + b[0]) / 4, (a[1] + 2 * q[1] + b[1]) / 4]; });
    return r;
  }
  function lisseCoins(p, tours) {        // pareil, mais les vraies pointes (triangle, zigzag, oreilles) restent des pointes
    var q = lisse(p, 3), n = p.length, tour = q.map(function (b, i) { if (i < 4 || i > n - 5) return 0; var a = q[i - 4], c = q[i + 4]; return Math.abs(Math.atan2((b[0] - a[0]) * (c[1] - b[1]) - (b[1] - a[1]) * (c[0] - b[0]), (b[0] - a[0]) * (c[0] - b[0]) + (b[1] - a[1]) * (c[1] - b[1]))); });
    var fixe = tour.map(function (t, i) { if (t < 1.05) return 0; for (var j = i - 4; j <= i + 4; j++) if (tour[j] > t || (tour[j] === t && j < i)) return 0; return 1; }), r = p, k;
    for (k = 0; k < tours; k++) r = r.map(function (b, i) { if (!i || i === n - 1 || fixe[i]) return b; var a = r[i - 1], c = r[i + 1]; return [(a[0] + 2 * b[0] + c[0]) / 4, (a[1] + 2 * b[1] + c[1]) / 4]; });
    return r;
  }
  function simplifie(p, eps) {           // peu de points à garder, sans changer l'allure (les colonnes en plus, comme l'épaisseur, suivent)
    if (p.length < 3) return p.slice();
    var g = [], pile = [[0, p.length - 1]], s, a, b, i, d, dm, im, l; g[0] = g[p.length - 1] = true;
    while ((s = pile.pop())) {
      a = p[s[0]]; b = p[s[1]]; l = dist(a, b); dm = 0; im = -1;
      for (i = s[0] + 1; i < s[1]; i++) { d = l < 1 ? dist(a, p[i]) : Math.abs((b[0] - a[0]) * (a[1] - p[i][1]) - (a[0] - p[i][0]) * (b[1] - a[1])) / l; if (p[i].length > 2) d = Math.max(d, Math.abs(p[i][2] - (a[2] + b[2]) / 2) * 5); if (d > dm) { dm = d; im = i; } }
      if (dm > eps) { g[im] = true; pile.push([s[0], im], [im, s[1]]); }
    }
    return p.filter(function (q, k) { return g[k]; });
  }
  function boucle(p) {                   // une forme fermée : les deux bouts qui se croisent ou se ratent de peu sont raccordés proprement
    var n = p.length, m = 1e9, a = 0, b = n - 1, i, j, d, lim = Math.min(40, Math.round(n * 0.16)); if (n < 12) return p;
    for (i = 0; i < lim; i++) for (j = n - 1; j > n - 1 - lim; j--) { d = dist(p[i], p[j]) + 0.9 * (i + n - 1 - j); if (d < m) { m = d; a = i; b = j; } }
    if (dist(p[a], p[b]) > 90) return p; var q = p.slice(a, b + 1), k = q.length, z = [(q[0][0] + q[k - 1][0]) / 2, (q[0][1] + q[k - 1][1]) / 2], dx = [z[0] - q[0][0], z[1] - q[0][1]], fx = [z[0] - q[k - 1][0], z[1] - q[k - 1][1]], w = Math.min(14, k >> 2);
    return q.map(function (u, h) { var e = Math.max(0, 1 - h / w), f = Math.max(0, 1 - (k - 1 - h) / w); return [u[0] + dx[0] * e + fx[0] * f, u[1] + dx[1] * e + fx[1] * f]; });
  }
  function assemble(traits) {            // plusieurs traits mis bout à bout, dans l'ordre le plus naturel, pour pouvoir remplir la forme
    var reste = traits.filter(function (t) { return t.length; }).map(function (t) { return t.slice(); }), r = reste.shift() || [], i;
    while (reste.length) {
      var m = 1e9, k = 0, cas = 0, d; for (i = 0; i < reste.length; i++) { var t = reste[i], f = r[r.length - 1], a = r[0]; [dist(f, t[0]), dist(f, t[t.length - 1]), dist(a, t[t.length - 1]), dist(a, t[0])].forEach(function (v, c) { if (v < m) { m = v; k = i; cas = c; } }); }
      d = reste.splice(k, 1)[0]; if (cas === 1 || cas === 3) d.reverse(); r = cas < 2 ? r.concat(d) : d.concat(r);
    }
    return r;
  }

  /* ───────────── regarder un tracé ─────────────
     En dessin, peu importe par où l'on commence et dans quel sens on tourne : on regarde seulement si le trait passe près du
     modèle (justesse) et s'il le parcourt presque tout entier (part). On peut lever le doigt et reprendre. */
  function tolerance(age, k, essais) {   // jamais plus fine qu'un bout de doigt ; elle s'élargit à chaque essai
    return Math.max(age === 4 ? 50 : 33, (age === 4 ? 24 : 16) / k) * (1 + 0.2 * Math.min(4, essais || 0));
  }
  function tolPour(cible, tol) { var b = boite(cible), t = Math.max(b.l, b.h); return Math.min(tol, Math.max(0.42 * t, tol * 0.42)); }
  function justesse(U, M, tol) { var n = 0; U.forEach(function (q) { if (plusPres(q, M).d <= tol) n++; }); return n / U.length; }
  function part(M, U, tol) { var n = 0; M.forEach(function (q) { if (plusPres(q, U).d <= tol) n++; }); return n / M.length; }
  function cale(U, M) {                  // la même forme, ramenée à la place et à la taille du modèle
    var a = boite(U), b = boite(M), s = Math.max(b.l, b.h) / Math.max(1, Math.max(a.l, a.h));
    return { s: s, p: U.map(function (q) { return [b.cx + (q[0] - a.cx) * s, b.cy + (q[1] - a.cy) * s]; }), d: Math.hypot(a.cx - b.cx, a.cy - b.cy) };
  }
  // deja : les traits déjà gardés pour ce modèle. Rend { ok, garde, raison, part, just }
  function juge(trait, deja, M, tol, age) {
    var U = reech(lisse(reech(trait, 6), 3), 8), t = tolPour(M, tol), LM = longueur(M), LU = longueur(U), tout = deja.reduce(function (a, b) { return a.concat(b); }, U);
    var LT = LU + deja.reduce(function (a, b) { return a + longueur(b); }, 0), j = justesse(U, M, t * 1.1), p0 = deja.length ? part(M, tout.slice(U.length), t) : 0, p = part(M, tout, t);
    var r = { just: j, part: p, ratio: LT / LM, ok: false, garde: false, raison: '' }, serre = Math.max(boite(M).l, boite(M).h) < 2.2 * tol;
    if (LU < Math.min(18, LM * 0.3)) { r.raison = 'rien'; return r; }
    if (r.ratio > (serre ? 3 : 2.3)) { r.raison = 'gribouille'; return r; }
    if (j >= 0.8 && p >= (age === 4 ? 0.84 : 0.88) && (!serre || LT > 0.55 * LM) && (!M.ferme || LT > 0.62 * LM)) {   // une moitié de rond n'est pas encore un rond, même sur un petit écran
      r.ok = r.garde = true; return r; }
    if (j >= 0.84 && p - p0 >= 0.1) { r.garde = true; r.raison = 'suite'; return r; }
    var c = cale(U, M);
    if (justesse(c.p, M, t) > 0.85 && part(M, c.p, t) > 0.85) r.raison = c.s > 1.35 ? 'petit' : c.s < 0.74 ? 'grand' : 'place';
    else r.raison = j > 0.5 ? 'presque' : 'forme';
    return r;
  }
  // reconnaître une forme simple dessinée n'importe où : rond, trait, vague
  function classe(trait) {
    var U = reech(lisse(reech(trait, 4), 4), 6), b = boite(U), L = longueur(U), d = Math.max(b.l, b.h);
    if (d < 22 || U.length < 4) return 'point';
    var e = dist(U[0], U[U.length - 1]); if (e / L > 0.9) return 'trait';
    var V2 = reech(U, Math.max(8, d / 9)), tour = 0, signes = 0, der = 0, cum = 0, i;
    for (i = 2; i < V2.length; i++) {
      var a = Math.atan2(V2[i - 1][1] - V2[i - 2][1], V2[i - 1][0] - V2[i - 2][0]), c = Math.atan2(V2[i][1] - V2[i - 1][1], V2[i][0] - V2[i - 1][0]), w = Math.atan2(Math.sin(c - a), Math.cos(c - a));
      tour += w; if (w * cum < 0) cum = 0; cum += w; if (Math.abs(cum) > 0.6 && (cum > 0 ? 1 : -1) !== der) { signes++; der = cum > 0 ? 1 : -1; }
    }
    if (Math.abs(tour) > 4.1 && e < 0.55 * d && Math.min(b.l, b.h) > 0.35 * d && L < 7 * d) return 'rond';
    if (signes >= 2 && e > 0.45 * d && L < 5 * e) return 'vague';
    return e / L > 0.8 ? 'trait' : 'autre';
  }

  /* ───────────── les outils de la feuille libre ─────────────
     Le grain du crayon et de la craie vient d'un motif fixe, comme le grain du papier : un trait redessiné est identique. */
  var OUTILS = { crayon: [6, 11, 18], pinceau: [16, 32, 58], craie: [15, 28, 48], gomme: [40, 72, 120] };
  var grains = {}, bruit = null;
  function alea(g) { return function () { g = (g * 16807) % 2147483647; return g / 2147483647; }; }
  function motif(ctx, outil, couleur) {
    var cle = outil + couleur; if (grains[cle]) return grains[cle];
    var n = 160, c = document.createElement('canvas'), x, i, im, v, r = parseInt(couleur.slice(1, 3), 16), v2 = parseInt(couleur.slice(3, 5), 16), b = parseInt(couleur.slice(5, 7), 16); c.width = c.height = n; x = c.getContext('2d');
    if (!bruit) { var h = alea(7), brut = [], k; for (i = 0; i < n * n; i++) brut.push(h()); bruit = { fin: brut, gros: brut.map(function (_, q) { var s = 0, dx, dy; for (dx = 0; dx < 3; dx++) for (dy = 0; dy < 3; dy++) s += brut[((Math.floor(q / n) + dy) % n) * n + (q + dx) % n]; return s / 9; }) }; k = 0; }
    im = x.createImageData(n, n);
    for (i = 0; i < n * n; i++) { v = outil === 'craie' ? bruit.gros[i] * 0.75 + bruit.fin[i] * 0.25 < 0.555 : bruit.gros[i] < 0.6 && bruit.fin[i] < 0.93; im.data[4 * i] = r; im.data[4 * i + 1] = v2; im.data[4 * i + 2] = b; im.data[4 * i + 3] = v ? 255 : 0; }
    x.putImageData(im, 0, 0); return (grains[cle] = ctx.createPattern(c, 'repeat'));
  }
  function encreDe(ctx, s) { return s.o === 'crayon' || s.o === 'craie' ? motif(ctx, s.o, s.c) : s.c; }
  // s = { o: outil, c: couleur, t: taille 0 à 2, p: [[x, y, épaisseur]] } ; on ne dessine jamais que le bout nouveau, de l'indice i
  function bout(ctx, s, i) {
    var p = s.p, base = OUTILS[s.o][s.t], q = p[i], a = p[i - 1], w = base * q[2];
    ctx.save(); ctx.globalCompositeOperation = s.o === 'gomme' ? 'destination-out' : 'source-over'; ctx.lineCap = ctx.lineJoin = 'round'; ctx.strokeStyle = ctx.fillStyle = s.o === 'gomme' ? '#000' : encreDe(ctx, s);
    if (!i) { ctx.beginPath(); ctx.arc(q[0], q[1], w / 2, 0, 6.3); ctx.fill(); ctx.restore(); return; }
    var b = p[i - 2] || a, x0 = i > 1 ? (b[0] + a[0]) / 2 : a[0], y0 = i > 1 ? (b[1] + a[1]) / 2 : a[1], x1 = (a[0] + q[0]) / 2, y1 = (a[1] + q[1]) / 2, wa = base * a[2];
    ctx.lineWidth = (w + wa) / 2; ctx.beginPath(); ctx.moveTo(x0, y0); ctx.quadraticCurveTo(a[0], a[1], x1, y1); ctx.stroke();
    if (s.o === 'pinceau' && w > 9) {    // les poils du pinceau : de fines stries claires et sombres dans le sens du geste
      var l = Math.hypot(x1 - x0, y1 - y0) || 1, nx = -(y1 - y0) / l, ny = (x1 - x0) / l; ctx.lineCap = 'butt';
      [-0.3, -0.12, 0.08, 0.27].forEach(function (f, k) { ctx.strokeStyle = k % 2 ? 'rgba(255,255,255,.2)' : 'rgba(20,10,40,.1)'; ctx.lineWidth = Math.max(1, w * (0.05 + 0.02 * k)); ctx.beginPath(); ctx.moveTo(x0 + nx * f * wa, y0 + ny * f * wa); ctx.quadraticCurveTo(a[0] + nx * f * wa, a[1] + ny * f * wa, x1 + nx * f * w, y1 + ny * f * w); ctx.stroke(); });
    }
    ctx.restore();
  }
  function fin(ctx, s) {                 // le dernier demi-morceau, jusqu'au point où le doigt s'est levé
    var n = s.p.length, a = s.p[n - 2], q = s.p[n - 1]; if (n < 2) return;
    ctx.save(); ctx.globalCompositeOperation = s.o === 'gomme' ? 'destination-out' : 'source-over'; ctx.lineCap = 'round'; ctx.strokeStyle = s.o === 'gomme' ? '#000' : encreDe(ctx, s); ctx.lineWidth = OUTILS[s.o][s.t] * q[2];
    ctx.beginPath(); ctx.moveTo((a[0] + q[0]) / 2, (a[1] + q[1]) / 2); ctx.lineTo(q[0], q[1]); ctx.stroke(); ctx.restore();
  }
  function traitEntier(ctx, s) {
    if (s.o === 'vide') { ctx.clearRect(-100, -100, LARG + 200, HAUT + 200); return; }
    for (var i = 0; i < s.p.length; i++) bout(ctx, s, i); fin(ctx, s);
  }

  /* ───────────── ranger un dessin en très peu de place ─────────────
     Chaque coordonnée tient sur deux caractères, chaque épaisseur sur un : un dessin de leçon pèse 1 à 3 ko. */
  var ALPHA = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_.,:;!?*+=()[]{}|~^@#$%', B = ALPHA.length;
  function deux(v) { v = Math.max(0, Math.min(B * B - 1, Math.round(v * 2) + 400)); return ALPHA[Math.floor(v / B)] + ALPHA[v % B]; }
  function range(p, larg) { return p.map(function (q) { return deux(q[0]) + deux(q[1]) + (larg ? ALPHA[Math.max(0, Math.min(B - 1, Math.round(q[2] * 40)))] : ''); }).join(''); }
  function sort(s, larg) {               // rend null si le texte est abîmé
    var pas = larg ? 5 : 4, r = [], i, a, b, c, d, e; if (typeof s !== 'string' || !s.length || s.length % pas) return null;
    for (i = 0; i < s.length; i += pas) {
      a = ALPHA.indexOf(s[i]); b = ALPHA.indexOf(s[i + 1]); c = ALPHA.indexOf(s[i + 2]); d = ALPHA.indexOf(s[i + 3]); e = larg ? ALPHA.indexOf(s[i + 4]) : 0;
      if (a < 0 || b < 0 || c < 0 || d < 0 || e < 0) return null;
      r.push(larg ? [(a * B + b - 400) / 2, (c * B + d - 400) / 2, e / 40] : [(a * B + b - 400) / 2, (c * B + d - 400) / 2]);
    }
    return r;
  }

  var T = { LARG: LARG, HAUT: HAUT, dist: dist, longueur: longueur, reech: reech, E: E, G: G, C: C, V: V, spirale: spirale, boite: boite, dedans: dedans, plusPres: plusPres, lisse: lisse, lisseCoins: lisseCoins, simplifie: simplifie, assemble: assemble, boucle: boucle,
    tolerance: tolerance, juge: juge, classe: classe, OUTILS: OUTILS, bout: bout, fin: fin, traitEntier: traitEntier, range: range, sort: sort };
  if (typeof module !== 'undefined' && module.exports) module.exports = T; else global.Trait = T;
})(this);
