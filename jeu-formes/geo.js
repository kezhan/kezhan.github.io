// La géométrie de l'atelier : aires, découpe de polygones convexes, pièces posées, triangles cachés.
// Le même fichier sert au jeu (navigateur) et aux scripts de vérification (node).
(function (racine) {
  'use strict';
  var EPS = 1e-9;

  function aire(p) {              // aire signée d'un polygone [[x,y],…]
    var s = 0;
    for (var i = 0, n = p.length; i < n; i++) { var a = p[i], b = p[(i + 1) % n]; s += a[0] * b[1] - b[0] * a[1]; }
    return s / 2;
  }
  function centre(p) {            // centre de gravité
    var A = 0, x = 0, y = 0;
    for (var i = 0, n = p.length; i < n; i++) {
      var a = p[i], b = p[(i + 1) % n], k = a[0] * b[1] - b[0] * a[1];
      A += k; x += (a[0] + b[0]) * k; y += (a[1] + b[1]) * k;
    }
    return [x / (3 * A), y / (3 * A)];
  }
  function sens(p) { return aire(p) < 0 ? p.slice().reverse() : p; }   // même sens de parcours pour tous

  // Partie de « sujet » (polygone quelconque) qui tombe dans « masque » (polygone convexe) : Sutherland-Hodgman.
  function decouper(sujet, masque) {
    var out = sujet;
    masque = sens(masque);
    for (var i = 0, n = masque.length; i < n && out.length; i++) {
      var a = masque[i], b = masque[(i + 1) % n], ent = out, cote = function (p) { return (b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]); };
      out = [];
      for (var j = 0, m = ent.length; j < m; j++) {
        var p = ent[j], q = ent[(j + 1) % m], cp = cote(p), cq = cote(q);
        if (cp >= -EPS) out.push(p);
        if ((cp > EPS && cq < -EPS) || (cp < -EPS && cq > EPS)) { var t = cp / (cp - cq); out.push([p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t]); }
      }
    }
    return out;
  }
  // Aire commune à deux formes, chacune donnée comme une liste de morceaux convexes.
  function aireCommune(A, B) {
    var s = 0;
    for (var i = 0; i < A.length; i++) for (var j = 0; j < B.length; j++) {
      var c = decouper(A[i], B[j]);
      if (c.length > 2) s += Math.abs(aire(c));
    }
    return s;
  }
  function aireMorceaux(A) { var s = 0; for (var i = 0; i < A.length; i++) s += Math.abs(aire(A[i])); return s; }

  // Une pièce posée : tourner de « tours » huitièmes de tour, retourner si « envers », puis glisser en (x, y).
  function poser(pts, tours, envers, x, y) {
    var a = tours * Math.PI / 4, c = Math.cos(a), s = Math.sin(a), f = envers ? -1 : 1;
    return pts.map(function (p) { var px = p[0] * f, py = p[1]; return [px * c - py * s + (x || 0), px * s + py * c + (y || 0)]; });
  }
  function recentrer(pts, o) { o = o || centre(pts); return pts.map(function (p) { return [p[0] - o[0], p[1] - o[1]]; }); }
  // Les deux polygones ont-ils les mêmes sommets (à « tol » près), dans n'importe quel ordre ?
  function memesSommets(P, Q, tol) {
    if (P.length !== Q.length) return false;
    tol = tol || 1e-3;
    return P.every(function (p) { return Q.some(function (q) { return Math.abs(p[0] - q[0]) < tol && Math.abs(p[1] - q[1]) < tol; }); }) &&
           Q.every(function (q) { return P.some(function (p) { return Math.abs(p[0] - q[0]) < tol && Math.abs(p[1] - q[1]) < tol; }); });
  }
  // Comment poser la pièce « modele » (centrée) pour qu'elle recouvre « cible » ? Rend {tours, envers, x, y} ou null.
  function retrouver(modele, cible, pas, avecEnvers) {
    var o = centre(cible), c0 = recentrer(cible, o);
    for (var f = 0; f < (avecEnvers === false ? 1 : 2); f++) for (var t = 0; t < 8; t += (pas || 1)) {
      if (memesSommets(poser(modele, t, f), c0)) return { tours: t, envers: !!f, x: o[0], y: o[1] };
    }
    return null;
  }
  function rond(cx, cy, r, n) {   // un rond, pour les calculs : un polygone à n côtés
    var p = []; n = n || 40;
    for (var i = 0; i < n; i++) p.push([cx + r * Math.cos(i * 2 * Math.PI / n), cy + r * Math.sin(i * 2 * Math.PI / n)]);
    return p;
  }

  // ---- « Combien de triangles ? » : tous les triangles dessinés par une liste de segments [[x1,y1,x2,y2],…]
  function triangles(segs) {
    var pts = [], cle = function (p) { return Math.round(p[0] * 1e4) + ',' + Math.round(p[1] * 1e4); }, vus = {};
    function ajoute(p) { var k = cle(p); if (!vus[k]) { vus[k] = 1; pts.push(p); } }
    function croise(s, t) {
      var d = (s[2] - s[0]) * (t[3] - t[1]) - (s[3] - s[1]) * (t[2] - t[0]);
      if (Math.abs(d) < 1e-9) return null;
      var u = ((t[0] - s[0]) * (t[3] - t[1]) - (t[1] - s[1]) * (t[2] - t[0])) / d, v = ((t[0] - s[0]) * (s[3] - s[1]) - (t[1] - s[1]) * (s[2] - s[0])) / d;
      if (u < -1e-9 || u > 1 + 1e-9 || v < -1e-9 || v > 1 + 1e-9) return null;
      return [s[0] + u * (s[2] - s[0]), s[1] + u * (s[3] - s[1])];
    }
    segs.forEach(function (s) { ajoute([s[0], s[1]]); ajoute([s[2], s[3]]); });
    for (var i = 0; i < segs.length; i++) for (var j = i + 1; j < segs.length; j++) { var x = croise(segs[i], segs[j]); if (x) ajoute(x); }
    function sur(p, s) {          // p est-il sur le segment s ?
      var dx = s[2] - s[0], dy = s[3] - s[1], L = dx * dx + dy * dy, t = ((p[0] - s[0]) * dx + (p[1] - s[1]) * dy) / L;
      if (t < -1e-6 || t > 1 + 1e-6) return false;
      return Math.abs((p[0] - s[0]) * dy - (p[1] - s[1]) * dx) / Math.sqrt(L) < 1e-6;
    }
    // deux points sont « reliés » si le trait qui les joint est entièrement dessiné (bouts de segments alignés compris)
    function relies(p, q) {
      var dx = q[0] - p[0], dy = q[1] - p[1], L = Math.sqrt(dx * dx + dy * dy), bouts = [];
      segs.forEach(function (s) {
        var c1 = Math.abs((s[0] - p[0]) * dy - (s[1] - p[1]) * dx) / L, c2 = Math.abs((s[2] - p[0]) * dy - (s[3] - p[1]) * dx) / L;
        if (c1 > 1e-6 || c2 > 1e-6) return;
        var t1 = ((s[0] - p[0]) * dx + (s[1] - p[1]) * dy) / (L * L), t2 = ((s[2] - p[0]) * dx + (s[3] - p[1]) * dy) / (L * L);
        bouts.push([Math.min(t1, t2), Math.max(t1, t2)]);
      });
      bouts.sort(function (a, b) { return a[0] - b[0]; });
      var ou = 0;
      for (var k = 0; k < bouts.length; k++) { if (bouts[k][0] > ou + 1e-6) break; ou = Math.max(ou, bouts[k][1]); if (ou >= 1 - 1e-6) return true; }
      return false;
    }
    var lien = pts.map(function (p, a) { return pts.map(function (q, b) { return a !== b && relies(p, q); }); }), out = [];
    for (var a = 0; a < pts.length; a++) for (var b = a + 1; b < pts.length; b++) if (lien[a][b]) for (var c = b + 1; c < pts.length; c++) {
      if (lien[a][c] && lien[b][c] && Math.abs(aire([pts[a], pts[b], pts[c]])) > 1e-6) out.push([pts[a], pts[b], pts[c]]);
    }
    out.sort(function (u, v) { return Math.abs(aire(u)) - Math.abs(aire(v)); });
    return out;
  }

  // ---- les silhouettes dessinées en lettres : # carreau plein, a ◣, b ◢, c ◥, d ◤ (demi-carreaux)
  var DEMIS = { '#': [[[0, 0], [1, 0], [1, 1], [0, 1]]], a: [[[0, 0], [1, 1], [0, 1]]], b: [[[1, 0], [1, 1], [0, 1]]], c: [[[0, 0], [1, 0], [1, 1]]], d: [[[0, 0], [1, 0], [0, 1]]] };
  function morceauxDessin(lignes) {
    var out = [];
    lignes.forEach(function (l, y) { l.split('').forEach(function (ch, x) { (DEMIS[ch] || []).forEach(function (p) { out.push(p.map(function (q) { return [q[0] + x, q[1] + y]; })); }); }); });
    return out;
  }

  var G = { aire: aire, centre: centre, decouper: decouper, aireCommune: aireCommune, aireMorceaux: aireMorceaux, poser: poser, recentrer: recentrer,
    memesSommets: memesSommets, retrouver: retrouver, rond: rond, triangles: triangles, morceauxDessin: morceauxDessin };
  if (typeof module !== 'undefined' && module.exports) module.exports = G; else racine.Geo = G;
})(this);
