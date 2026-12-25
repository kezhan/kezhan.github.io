// La géométrie du jeu, partagée par jeu.js (navigateur) et verifier.js (node) : projection, « qu'a-t-on touché ? ».
// Tout se calcule sur les données, pas sur le dessin : une cible répond pareil quelle que soit la taille de l'écran.
(function (racine) {
  'use strict';
  function dansPoly(x, y, o) {
    var c = false, n = o.length / 2;
    for (var i = 0, j = n - 1; i < n; j = i++) {
      var xi = o[2 * i], yi = o[2 * i + 1], xj = o[2 * j], yj = o[2 * j + 1];
      if ((yi > y) !== (yj > y) && x < (xj - xi) * (y - yi) / (yj - yi) + xi) c = !c;
    }
    return c;
  }
  function distSeg(px, py, ax, ay, bx, by) {
    var dx = bx - ax, dy = by - ay, t = dx || dy ? ((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy) : 0;
    t = Math.max(0, Math.min(1, t)); return Math.hypot(px - ax - t * dx, py - ay - t * dy);
  }
  function distLigne(x, y, l) { var d = 1e9; for (var i = 0; i + 3 < l.length; i += 2) d = Math.min(d, distSeg(x, y, l[i], l[i + 1], l[i + 2], l[i + 3])); return d; }
  function aire(o) { var s = 0, n = o.length / 2; for (var i = 0; i < n; i++) { var j = (i + 1) % n; s += o[2 * i] * o[2 * j + 1] - o[2 * j] * o[2 * i + 1]; } return Math.abs(s) / 2; }
  function longueur(l) { var s = 0; for (var i = 0; i + 3 < l.length; i += 2) s += Math.hypot(l[i + 2] - l[i], l[i + 3] - l[i + 1]); return s; }
  function surLigne(l, t) {            // le point à la fraction t (0..1) de la ligne
    var reste = longueur(l) * Math.max(0, Math.min(1, t));
    for (var i = 0; i + 3 < l.length; i += 2) {
      var d = Math.hypot(l[i + 2] - l[i], l[i + 3] - l[i + 1]);
      if (reste <= d && d > 0) return [l[i] + (l[i + 2] - l[i]) * reste / d, l[i + 1] + (l[i + 3] - l[i + 1]) * reste / d];
      reste -= d;
    }
    return [l[l.length - 2], l[l.length - 1]];
  }

  var RAYON_POINT = 85, RAYON_FLEUVE = 32, RAYON_PETIT = 40, PETITS = { 'pays:lux': 1, 'pays:and': 1, 'region:idf': 1 };

  // rivieres (facultatif) : le Rhin et les affluents des étapes « grands »
  function creer(D, R, rivieres) {
    var P = D.proj, index = {};
    (rivieres || []).forEach(function (r) { index['fleuve:' + r.id] = r; });
    function X(lon) { return (lon - P.ouest) * P.cos * P.k; }
    function Y(lat) { return (P.nord - lat) * P.k; }
    D.regions.forEach(function (r) { index['region:' + r.id] = r; });
    D.pays.forEach(function (r) { index['pays:' + r.id] = r; });
    D.massifs.forEach(function (r) { index['massif:' + r.id] = r; });
    D.fleuves.forEach(function (r) { index['fleuve:' + r.id] = r; });
    D.villes.forEach(function (r) { index['ville:' + r.id] = r; });
    D.outremer.forEach(function (r) { index['om:' + r.id] = r; });
    ['lieux', 'bouches', 'mers', 'zones'].forEach(function (g) {
      var pre = { lieux: 'lieu:', bouches: 'bouche:', mers: 'mer:', zones: 'zone:' }[g];
      Object.keys(R[g]).forEach(function (k) { var o = R[g][k]; o.id = k; o.x = Math.round(X(o.lon) * 10) / 10; o.y = Math.round(Y(o.lat) * 10) / 10; index[pre + k] = o; });
    });
    Object.keys(R.centres || {}).forEach(function (id) { var c = R.centres[id]; if (index[id]) index[id].centre = [Math.round(X(c.lon)), Math.round(Y(c.lat))]; });
    function dansPolys(x, y, r) { return r.polys.some(function (p) { return dansPoly(x, y, p); }); }
    function regionIci(x, y) { for (var i = 0; i < D.regions.length; i++) if (dansPolys(x, y, D.regions[i])) return D.regions[i]; return null; }
    function paysIci(x, y) { for (var i = 0; i < D.pays.length; i++) if (dansPolys(x, y, D.pays[i])) return D.pays[i]; return null; }
    var massifsTri = D.massifs.slice().sort(function (a, b) { return aire(a.poly) - aire(b.poly); });
    function massifIci(x, y) { for (var i = 0; i < massifsTri.length; i++) if (dansPoly(x, y, massifsTri[i].poly)) return massifsTri[i]; return null; }
    function merIci(x, y) {
      var lon = x / (P.cos * P.k) + P.ouest, lat = P.nord - y / P.k, r = null;
      Object.keys(R.mers).forEach(function (k) { var b = R.mers[k].boite; if (lon >= b[0] && lat >= b[1] && lon <= b[2] && lat <= b[3]) r = k; });
      return r;
    }
    function a(cibles, id) { return cibles.indexOf(id) > -1; }
    // Ce que désigne le point (x, y) de la carte parmi les cibles de la question ; null si rien.
    function cible(x, y, cibles) {
      var i, id, o, d, best = null, bd;
      bd = RAYON_POINT;
      for (i = 0; i < cibles.length; i++) {
        id = cibles[i]; if (!/^(ville|lieu|bouche):/.test(id)) continue;
        o = index[id]; d = Math.hypot(x - o.x, y - o.y); if (d < bd) { bd = d; best = id; }
      }
      if (best) return best;
      bd = RAYON_FLEUVE;
      for (i = 0; i < cibles.length; i++) { id = cibles[i]; if (id.indexOf('fleuve:') !== 0) continue; d = distLigne(x, y, index[id].pts); if (d < bd) { bd = d; best = id; } }
      if (best) return best;
      for (i = 0; i < cibles.length; i++) { id = cibles[i]; if (PETITS[id] && Math.hypot(x - index[id].centre[0], y - index[id].centre[1]) < RAYON_PETIT) return id; }
      var reg = regionIci(x, y), pay = reg ? null : paysIci(x, y), terre = !!(reg || pay), mas = massifIci(x, y);
      if (mas && a(cibles, 'massif:' + mas.id)) return 'massif:' + mas.id;
      if (reg && a(cibles, 'region:' + reg.id)) return 'region:' + reg.id;
      if (pay && a(cibles, 'pays:' + pay.id)) return 'pays:' + pay.id;
      if (!terre) { var m = merIci(x, y); if (m && a(cibles, 'mer:' + m)) return 'mer:' + m; }
      if (a(cibles, 'zone:montagne') || a(cibles, 'zone:campagne')) {
        if (!terre) return a(cibles, 'zone:mer') ? 'zone:mer' : null;
        if (mas) return a(cibles, 'zone:montagne') ? 'zone:montagne' : null;
        if (reg && reg.id !== 'cor') return a(cibles, 'zone:campagne') ? 'zone:campagne' : null;
        return null;                   // un pays voisin ou la Corse : ni juste ni faux, on ne répond pas
      }
      if (terre && a(cibles, 'zone:terre')) return 'zone:terre';
      if (!terre && a(cibles, 'zone:mer')) return 'zone:mer';
      return null;
    }
    // Un point sûr à l'intérieur de la cible : là où l'aide clignote, là où un test peut toucher.
    function centre(id) {
      var o = index[id]; if (!o) return null;
      if (o.centre) return [o.centre[0], o.centre[1]];
      if (o.pts) return surLigne(o.pts, { rhone: 0.7, rhin: 0.45 }[o.id] || 0.5);
      return [o.x, o.y];
    }
    function cap(de, vers) {           // l'angle de la route, en degrés depuis le nord, dans le sens des aiguilles
      var A = index[de], B = index[vers]; return (Math.atan2(B.x - A.x, A.y - B.y) * 180 / Math.PI + 360) % 360;
    }
    return { X: X, Y: Y, index: index, cible: cible, centre: centre, cap: cap, regionIci: regionIci, paysIci: paysIci, massifIci: massifIci, merIci: merIci,
      dansPoly: dansPoly, distLigne: distLigne, surLigne: surLigne, longueur: longueur };
  }
  var G = { creer: creer, RAYON_POINT: RAYON_POINT, RAYON_FLEUVE: RAYON_FLEUVE };
  if (typeof module !== 'undefined' && module.exports) module.exports = G; else racine.Geo = G;
})(this);
