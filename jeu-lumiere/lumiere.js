// Le phare et les ombres : toute la physique du jeu, sans dessin. Le jeu (jeu.js) et le script de vérification
// (node jeu-lumiere/verifier.js) appellent exactement ces fonctions.
//   - rayons : propagation en ligne droite, réflexion sur les miroirs (angle d'incidence = angle de réflexion) ;
//   - ombres : projection depuis une source ponctuelle sur le mur et sur le sol ;
//   - Soleil : direction du Soleil selon l'heure solaire, ombre d'un bâton, cadran à style polaire ;
//   - prisme : réfraction (loi de Snell-Descartes) avec un indice qui dépend de la couleur, réflexion totale ;
//   - Lune : phase vue depuis la Terre selon sa place sur son orbite.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(); else racine.Lum = fabrique();
})(this, function () {
  'use strict';
  var RAD = Math.PI / 180, EPS = 1e-6;
  var W = 1000, H = 600;                     // la table d'optique, en unités du jeu

  /* ---------------------------------------------------------------- rayons et miroirs */
  // rencontre du rayon (o, d) avec le segment [p1 p2] : distance t le long du rayon, ou -1
  function coupe(ox, oy, dx, dy, x1, y1, x2, y2) {
    var ex = x2 - x1, ey = y2 - y1, den = dx * ey - dy * ex;
    if (Math.abs(den) < 1e-12) return -1;
    var t = ((x1 - ox) * ey - (y1 - oy) * ex) / den, u = ((x1 - ox) * dy - (y1 - oy) * dx) / den;
    return (t > EPS && u >= 0 && u <= 1) ? t : -1;
  }
  function bouts(m) {                        // les deux extrémités d'un miroir (centre x y, longueur l, angle a en degrés)
    var c = Math.cos(m.a * RAD) * m.l / 2, s = Math.sin(m.a * RAD) * m.l / 2;
    return [m.x - c, m.y - s, m.x + c, m.y + s];
  }
  function cotes(r) { return [[r.x, r.y, r.x + r.w, r.y], [r.x + r.w, r.y, r.x + r.w, r.y + r.h], [r.x + r.w, r.y + r.h, r.x, r.y + r.h], [r.x, r.y + r.h, r.x, r.y]]; }
  var CADRE = cotes({ x: 0, y: 0, w: W, h: H });

  // Suit le rayon de la lampe : scene = { lampe:{x,y,a}, miroirs:[{x,y,l,a}], murs:[{x,y,w,h}], cible:{x,y,r} }
  // Rend { points, reflets:[{x,y,nx,ny,i}], miroirs:[indices touchés], cible:bool, fin:'cible'|'mur'|'cadre'|'trop' }
  function tracer(sc) {
    var a = sc.lampe.a * RAD, ox = sc.lampe.x, oy = sc.lampe.y, dx = Math.cos(a), dy = Math.sin(a);
    var res = { points: [{ x: ox, y: oy }], reflets: [], miroirs: [], cible: false, fin: 'trop', ecart: Infinity };
    var miroirs = sc.miroirs || [], murs = sc.murs || [], n, k, j, t, best, quoi, qui, s, b;
    for (n = 0; n < 14; n++) {
      best = Infinity; quoi = ''; qui = -1;
      for (k = 0; k < 4; k++) { s = CADRE[k]; t = coupe(ox, oy, dx, dy, s[0], s[1], s[2], s[3]); if (t > 0 && t < best) { best = t; quoi = 'cadre'; } }
      for (j = 0; j < murs.length; j++) {
        b = cotes(murs[j]);
        for (k = 0; k < 4; k++) { s = b[k]; t = coupe(ox, oy, dx, dy, s[0], s[1], s[2], s[3]); if (t > 0 && t < best) { best = t; quoi = 'mur'; } }
      }
      for (j = 0; j < miroirs.length; j++) {
        s = bouts(miroirs[j]); t = coupe(ox, oy, dx, dy, s[0], s[1], s[2], s[3]);
        if (t > 0 && t < best) { best = t; quoi = 'miroir'; qui = j; }
      }
      if (sc.cible) {
        var cx = ox - sc.cible.x, cy = oy - sc.cible.y, bb = cx * dx + cy * dy, disc = bb * bb - (cx * cx + cy * cy - sc.cible.r * sc.cible.r);
        if (disc >= 0) { t = -bb - Math.sqrt(disc); if (t > EPS && t < best) { best = t; quoi = 'cible'; res.ecart = Math.abs(cx * dy - cy * dx); } }
      }
      if (best === Infinity) { res.fin = 'cadre'; break; }
      ox += dx * best; oy += dy * best;
      res.points.push({ x: ox, y: oy });
      if (quoi !== 'miroir') { res.fin = quoi; res.cible = quoi === 'cible'; break; }
      // loi de la réflexion : d' = d - 2 (d.n) n, donc l'angle avec la normale est le même avant et après
      var m = miroirs[qui], nx = -Math.sin(m.a * RAD), ny = Math.cos(m.a * RAD), dn = dx * nx + dy * ny;
      if (dn > 0) { nx = -nx; ny = -ny; dn = -dn; }            // la normale regarde du côté d'où vient le rayon
      res.reflets.push({ x: ox, y: oy, nx: nx, ny: ny, i: Math.acos(Math.min(1, -dn)) / RAD, ex: -dx, ey: -dy, sx: dx - 2 * dn * nx, sy: dy - 2 * dn * ny });
      if (res.miroirs.indexOf(qui) < 0) res.miroirs.push(qui);
      dx -= 2 * dn * nx; dy -= 2 * dn * ny;
    }
    return res;
  }

  /* ---------------------------------------------------------------- ombres portées */
  // garde la partie d'un polygone [[z,y],...] où y >= y0 (haut = true) ou y <= y0
  function decoupe(poly, y0, haut) {
    var out = [], n = poly.length, k, a, b, da, db;
    for (k = 0; k < n; k++) {
      a = poly[k]; b = poly[(k + 1) % n];
      da = haut ? a[1] - y0 : y0 - a[1]; db = haut ? b[1] - y0 : y0 - b[1];
      if (da >= 0) out.push(a);
      if ((da > 0 && db < 0) || (da < 0 && db > 0)) { var t = da / (da - db); out.push([a[0] + (b[0] - a[0]) * t, y0]); }
    }
    return out;
  }
  // Source ponctuelle S = {p, z, y} (p : distance au mur, z : gauche-droite, y : hauteur) ; l'objet est une silhouette plate,
  // parallèle au mur, à la distance pO du mur : polys = [[[z,y],...],...]. Chaque point de l'objet, vu depuis la source, est
  // prolongé en ligne droite jusqu'au mur (p = 0) ou jusqu'au sol (y = 0) s'il le rencontre avant.
  // Rend { k, mur:[polygones [z,y]], sol:[polygones [z,p]] } ; k = pS / (pS - pO) est l'agrandissement sur le mur.
  function ombre(S, pO, polys) {
    var k = S.p / (S.p - pO), y0 = S.y > 0 ? S.y * (1 - 1 / k) : -Infinity, mur = [], sol = [];
    polys.forEach(function (poly) {
      var h = y0 === -Infinity ? poly : decoupe(poly, y0, true);
      if (h.length > 2) mur.push(h.map(function (q) { return [S.z + (q[0] - S.z) * k, S.y + (q[1] - S.y) * k]; }));
      if (y0 === -Infinity) return;
      var b = decoupe(poly, y0, false);
      if (b.length > 2) sol.push(b.map(function (q) { var t = S.y / (S.y - q[1]); return [S.z + (q[0] - S.z) * t, S.p - (S.p - pO) * t]; }));
    });
    return { k: k, mur: mur, sol: sol };
  }
  function etendue(polys) {                  // boîte englobante d'une liste de polygones
    var b = { z0: Infinity, z1: -Infinity, y0: Infinity, y1: -Infinity };
    polys.forEach(function (p) { p.forEach(function (q) { if (q[0] < b.z0) b.z0 = q[0]; if (q[0] > b.z1) b.z1 = q[0]; if (q[1] < b.y0) b.y0 = q[1]; if (q[1] > b.y1) b.y1 = q[1]; }); });
    return b;
  }

  /* ---------------------------------------------------------------- matières */
  var MATIERES = {
    vitre: { nom: 'la vitre', genre: 'transparent' },
    eau: { nom: 'l’eau claire', genre: 'transparent' },
    calque: { nom: 'le papier calque', genre: 'translucide' },
    depoli: { nom: 'le verre dépoli', genre: 'translucide' },
    carton: { nom: 'le carton', genre: 'opaque' },
    bois: { nom: 'la planche de bois', genre: 'opaque' }
  };
  // La lumière va en ligne droite de la lampe à la cible : si ce segment rencontre le panneau, la matière décide.
  // Rend 'net' (rien sur le chemin, ou matière transparente), 'diffus' (translucide) ou 'ombre' (opaque).
  function traverse(lampe, cible, panneau) {
    if (!panneau || !panneau.matiere) return 'net';
    var dx = cible.x - lampe.x, dy = cible.y - lampe.y, t = coupe(lampe.x, lampe.y, dx, dy, panneau.x, panneau.y1, panneau.x, panneau.y2);
    if (t < 0 || t > 1) return 'net';
    var g = MATIERES[panneau.matiere].genre;
    return g === 'transparent' ? 'net' : g === 'translucide' ? 'diffus' : 'ombre';
  }

  /* ---------------------------------------------------------------- jour et nuit */
  // Terre vue de dessus : un lieu à l'angle a (degrés), le Soleil dans la direction s. Positif : il fait jour.
  function eclairement(a, s) { return Math.cos((a - s) * RAD); }

  /* ---------------------------------------------------------------- Soleil, bâton, cadran */
  // Direction du Soleil (E vers l'est, N vers le nord, U vers le haut) à l'heure solaire h (12 = midi solaire),
  // à la latitude lat et pour une déclinaison decl (0 aux équinoxes), en degrés.
  function soleil(h, lat, decl) {
    var Hh = (h - 12) * 15 * RAD, p = lat * RAD, d = (decl || 0) * RAD;
    var U = Math.sin(p) * Math.sin(d) + Math.cos(p) * Math.cos(d) * Math.cos(Hh);
    var N = Math.cos(p) * Math.sin(d) - Math.sin(p) * Math.cos(d) * Math.cos(Hh);
    var E = -Math.cos(d) * Math.sin(Hh);
    return { E: E, N: N, U: U, hauteur: Math.asin(U) / RAD };
  }
  // ombre d'un bâton vertical de hauteur h : son bout (E, N) sur le sol et sa longueur
  function ombreBaton(h, s) {
    if (s.U <= 0) return null;
    return { E: -s.E * h / s.U, N: -s.N * h / s.U, longueur: h * Math.sqrt(s.E * s.E + s.N * s.N) / s.U };
  }
  // Cadran horizontal : le style part du centre et monte vers le nord, incliné de la latitude (il vise le pôle céleste).
  // Rend l'ombre du bout du style sur le sol (E, N) et son angle depuis le nord, positif vers l'est.
  function ombreStyle(l, lat, s) {
    if (s.U <= 0) return null;
    var p = lat * RAD, tN = l * Math.cos(p), tU = l * Math.sin(p), e = -tU * s.E / s.U, n = tN - tU * s.N / s.U;
    return { E: e, N: n, angle: Math.atan2(e, n) / RAD };
  }
  // angle de la ligne horaire h sur le cadran (depuis le nord, positif vers l'est) : tan(angle) = sin(lat) tan(H)
  function ligneHoraire(h, lat) {
    var Hh = (h - 12) * 15 * RAD;
    return Math.atan2(Math.sin(lat * RAD) * Math.sin(Hh), Math.cos(Hh)) / RAD;
  }

  /* ---------------------------------------------------------------- prisme */
  var COULEURS = [
    { nom: 'rouge', nm: 680 }, { nom: 'orange', nm: 615 }, { nom: 'jaune', nm: 580 }, { nom: 'vert', nm: 530 },
    { nom: 'bleu', nm: 475 }, { nom: 'indigo', nm: 445 }, { nom: 'violet', nm: 410 }
  ];
  // indice d'un verre flint dense (type SF10), formule de Cauchy ajustée sur ses indices mesurés : 1,721 dans le rouge
  // (656 nm), 1,728 dans le jaune (588 nm), 1,747 dans le bleu (486 nm). Plus la longueur d'onde est courte, plus il est grand.
  function indice(nm) { var um = nm / 1000; return 1.68979 + 0.0134 / (um * um); }
  function sommets(p) {                      // prisme équilatéral : centre x y, côté c, angle a en degrés
    var r = p.c / Math.sqrt(3), out = [], k;
    for (k = 0; k < 3; k++) out.push([p.x + r * Math.cos((p.a - 90 + 120 * k) * RAD), p.y + r * Math.sin((p.a - 90 + 120 * k) * RAD)]);
    return out;
  }
  // Suit un rayon d'une couleur : sc = { lampe:{x,y,a}, prisme:{x,y,c,a}, ecran:{x,y1,y2} }
  // Rend { points, refractions, totales, ecran: position 0..1 sur l'écran ou -1, y }
  function tracerPrisme(sc, nm) {
    var n = indice(nm), v = sommets(sc.prisme), a = sc.lampe.a * RAD, ox = sc.lampe.x, oy = sc.lampe.y, dx = Math.cos(a), dy = Math.sin(a);
    var res = { points: [{ x: ox, y: oy }], refractions: 0, totales: 0, ecran: -1, y: 0, dedans: [] }, dedans = false, pas, k, t, best, quoi, face, s;
    for (pas = 0; pas < 10; pas++) {
      best = Infinity; quoi = ''; face = -1;
      for (k = 0; k < 4; k++) { s = CADRE[k]; t = coupe(ox, oy, dx, dy, s[0], s[1], s[2], s[3]); if (t > 0 && t < best) { best = t; quoi = 'cadre'; } }
      for (k = 0; k < 3; k++) {
        t = coupe(ox, oy, dx, dy, v[k][0], v[k][1], v[(k + 1) % 3][0], v[(k + 1) % 3][1]);
        if (t > 0 && t < best) { best = t; quoi = 'face'; face = k; }
      }
      if (!dedans && sc.ecran) { t = coupe(ox, oy, dx, dy, sc.ecran.x, sc.ecran.y1, sc.ecran.x, sc.ecran.y2); if (t > 0 && t < best) { best = t; quoi = 'ecran'; } }
      if (best === Infinity) break;
      ox += dx * best; oy += dy * best;
      res.points.push({ x: ox, y: oy }); res.dedans.push(dedans);
      if (quoi === 'ecran') { res.ecran = (oy - sc.ecran.y1) / (sc.ecran.y2 - sc.ecran.y1); res.y = oy; break; }
      if (quoi !== 'face') break;
      var ex = v[(face + 1) % 3][0] - v[face][0], ey = v[(face + 1) % 3][1] - v[face][1], l = Math.sqrt(ex * ex + ey * ey);
      var nx = -ey / l, ny = ex / l, ci = -(dx * nx + dy * ny);
      if (ci < 0) { nx = -nx; ny = -ny; ci = -ci; }             // normale tournée vers le milieu d'où vient le rayon
      var r = dedans ? n : 1 / n, s2 = r * r * (1 - ci * ci);    // n1 sin(i1) = n2 sin(i2)
      if (s2 > 1) { dx += 2 * ci * nx; dy += 2 * ci * ny; res.totales++; }   // réflexion totale : le rayon reste dans le verre
      else { var ct = Math.sqrt(1 - s2); dx = r * dx + (r * ci - ct) * nx; dy = r * dy + (r * ci - ct) * ny; dedans = !dedans; res.refractions++; }
    }
    return res;
  }
  // l'arc-en-ciel est réussi quand les sept couleurs entrent dans le prisme, en ressortent par la face suivante (sans
  // réflexion totale à l'intérieur) et arrivent toutes sur l'écran
  function spectre(sc) {
    var rs = COULEURS.map(function (c) { return tracerPrisme(sc, c.nm); });
    var ok = rs.every(function (r) { return r.ecran >= 0 && r.refractions === 2 && r.totales === 0; });
    return { rayons: rs, ok: ok, etale: ok ? Math.abs(rs[6].y - rs[0].y) : 0 };
  }

  // le prisme employé comme miroir : les sept couleurs rebondissent une fois dans le verre et arrivent dans la cible
  function renvoi(sc, cible) {
    var tot = 0, rs = COULEURS.map(function (c) { return tracerPrisme({ lampe: sc.lampe, prisme: sc.prisme, ecran: null }, c.nm); });
    var ok = rs.every(function (r) {
      var n = r.points.length; if (r.totales) tot++; if (n < 3 || r.totales !== 1 || r.refractions !== 2) return false;
      var p = r.points[n - 2], q = r.points[n - 1], l = Math.hypot(q.x - p.x, q.y - p.y), dx = (q.x - p.x) / l, dy = (q.y - p.y) / l, cx = cible.x - p.x, cy = cible.y - p.y;
      return cx * dx + cy * dy > 0 && Math.abs(cx * dy - cy * dx) <= cible.r * 0.9;
    });
    return { rayons: rs, ok: ok, totales: tot, etale: 0 };
  }

  /* ---------------------------------------------------------------- Lune */
  // e : angle Soleil-Terre-Lune en degrés (0 : la Lune est du côté du Soleil ; il grandit dans le sens de l'orbite).
  // fraction : part du disque lunaire vue éclairée depuis la Terre = (1 - cos e) / 2.
  var PHASES = ['nouvelle Lune', 'premier croissant', 'premier quartier', 'Lune gibbeuse croissante', 'pleine Lune', 'Lune gibbeuse décroissante', 'dernier quartier', 'dernier croissant'];
  function lune(e) {
    e = ((e % 360) + 360) % 360;
    var k, d;
    for (k = 0; k < 4; k++) { d = Math.abs(((e - k * 90 + 540) % 360) - 180); if (d <= 12) return { e: e, fraction: (1 - Math.cos(e * RAD)) / 2, croissante: e < 180, nom: PHASES[k * 2], rang: k * 2 }; }
    k = Math.floor(e / 90) * 2 + 1;
    return { e: e, fraction: (1 - Math.cos(e * RAD)) / 2, croissante: e < 180, nom: PHASES[k], rang: k };
  }
  function ecartAngle(a, b) { return Math.abs(((a - b + 540) % 360 + 360) % 360 - 180); }

  return { W: W, H: H, RAD: RAD, bouts: bouts, cotes: cotes, tracer: tracer, ombre: ombre, decoupe: decoupe, etendue: etendue, MATIERES: MATIERES, traverse: traverse,
    eclairement: eclairement, soleil: soleil, ombreBaton: ombreBaton, ombreStyle: ombreStyle, ligneHoraire: ligneHoraire,
    COULEURS: COULEURS, indice: indice, sommets: sommets, tracerPrisme: tracerPrisme, spectre: spectre, renvoi: renvoi, lune: lune, PHASES: PHASES, ecartAngle: ecartAngle };
});
