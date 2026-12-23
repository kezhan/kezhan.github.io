// L'atelier des formes : la géométrie. Ce fichier sert au jeu (navigateur) et au contrôle (node verifier.js).
// Tout se passe sur un quadrillage : l'unité est le côté d'un carreau. Les pièces du tangram y ont des sommets entiers
// (le grand triangle a une hypoténuse de 4), ce qui permet de vérifier un recouvrement sans aucune erreur d'arrondi.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(); else racine.FORMES_GEO = fabrique();
})(this, function () {
  'use strict';
  var N = 32, R = Math.SQRT1_2, COS = [1, R, 0, -R, -1, -R, 0, R], SIN = [0, R, 1, R, 0, -R, -1, -R];

  // ---------- polygones ----------
  function aire(p) { var s = 0, i, j; for (i = 0; i < p.length; i++) { j = (i + 1) % p.length; s += p[i][0] * p[j][1] - p[j][0] * p[i][1]; } return s / 2; }
  function sens(p) { return aire(p) < 0 ? p.slice().reverse() : p; }
  function centre(p) {
    var a = 0, cx = 0, cy = 0, i, j, k;
    for (i = 0; i < p.length; i++) { j = (i + 1) % p.length; k = p[i][0] * p[j][1] - p[j][0] * p[i][1]; a += k; cx += (p[i][0] + p[j][0]) * k; cy += (p[i][1] + p[j][1]) * k; }
    return [cx / (3 * a), cy / (3 * a)];
  }
  function boite(pts) {
    var x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    pts.forEach(function (p) { if (p[0] < x0) x0 = p[0]; if (p[0] > x1) x1 = p[0]; if (p[1] < y0) y0 = p[1]; if (p[1] > y1) y1 = p[1]; });
    return { x0: x0, y0: y0, x1: x1, y1: y1, w: x1 - x0, h: y1 - y0 };
  }
  // on retourne (miroir), on tourne de r degrés (multiple de 45) autour de c, puis on pose c en (x, y)
  function transformer(pts, r, m, x, y, c) {
    var k = ((Math.round(r / 45) % 8) + 8) % 8, co = COS[k], si = SIN[k];
    return pts.map(function (p) { var a = p[0] - c[0], b = p[1] - c[1]; if (m) a = -a; return [a * co - b * si + x, a * si + b * co + y]; });
  }
  function dedans(pt, p) {
    var d = false, i, j;
    for (i = 0, j = p.length - 1; i < p.length; j = i++) if ((p[i][1] > pt[1]) !== (p[j][1] > pt[1]) && pt[0] < (p[j][0] - p[i][0]) * (pt[1] - p[i][1]) / (p[j][1] - p[i][1]) + p[i][0]) d = !d;
    return d;
  }
  // partie du polygone s qui est dans le polygone convexe c (tous deux d'aire positive) : Sutherland-Hodgman
  function couper(s, c) {
    var out = s, i, k, a, b, ent, p, q, dp, dq, t;
    for (i = 0; i < c.length && out.length; i++) {
      a = c[i]; b = c[(i + 1) % c.length]; ent = out; out = [];
      for (k = 0; k < ent.length; k++) {
        p = ent[k]; q = ent[(k + 1) % ent.length];
        dp = (b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]);
        dq = (b[0] - a[0]) * (q[1] - a[1]) - (b[1] - a[1]) * (q[0] - a[0]);
        if (dp >= 0) out.push(p);
        if ((dp > 0 && dq < 0) || (dp < 0 && dq > 0)) { t = dp / (dp - dq); out.push([p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t]); }
      }
    }
    return out;
  }
  // aire commune à deux listes de polygones convexes
  function aireCommune(A, B) {
    var s = 0, i, j, ba, bb, c, bs = B.map(boite);
    for (i = 0; i < A.length; i++) {
      ba = boite(A[i]);
      for (j = 0; j < B.length; j++) {
        bb = bs[j]; if (ba.x1 <= bb.x0 || bb.x1 <= ba.x0 || ba.y1 <= bb.y0 || bb.y1 <= ba.y0) continue;
        c = couper(A[i], B[j]); if (c.length > 2) s += Math.abs(aire(c));
      }
    }
    return s;
  }

  // ---------- le quadrillage fin : chaque carreau est coupé en 4 triangles par ses diagonales ----------
  function numero(x, y, k) { return (y * N + x) * 4 + k; }
  function triangle(id) {
    var k = id & 3, c = id >> 2, x = c % N, y = (c / N) | 0, m = [x + 0.5, y + 0.5];
    return k === 0 ? [[x, y], [x + 1, y], m] : k === 1 ? [[x + 1, y], [x + 1, y + 1], m] : k === 2 ? [[x + 1, y + 1], [x, y + 1], m] : [[x, y + 1], [x, y], m];
  }
  var MILIEU = [[0.5, 1 / 6], [5 / 6, 0.5], [0.5, 5 / 6], [1 / 6, 0.5]];
  // les petits triangles couverts par une liste de polygones (sommets entiers, côtés droits ou en diagonale)
  function pixeliser(polys) {
    var vu = {}, ids = [];
    polys.forEach(function (p) {
      var b = boite(p), x, y, k, id;
      for (y = Math.floor(b.y0); y < Math.ceil(b.y1); y++) for (x = Math.floor(b.x0); x < Math.ceil(b.x1); x++) for (k = 0; k < 4; k++) {
        if (x < 0 || y < 0 || x >= N || y >= N) continue;
        id = numero(x, y, k); if (!vu[id] && dedans([x + MILIEU[k][0], y + MILIEU[k][1]], p)) { vu[id] = 1; ids.push(id); }
      }
    });
    return ids.sort(function (a, b) { return a - b; });
  }
  // le bord d'une réunion de petits triangles ou de carreaux : les côtés qui ne sont partagés par personne
  function contour(polys) {
    var cotes = {}, suite = {}, boucles = [];
    function cle(p) { return Math.round(p[0] * 2) + ',' + Math.round(p[1] * 2); }
    polys.forEach(function (p) {
      p = sens(p);
      p.forEach(function (a, i) { var b = p[(i + 1) % p.length], k = cle(a) + '>' + cle(b), inv = cle(b) + '>' + cle(a); if (cotes[inv]) delete cotes[inv]; else cotes[k] = [a, b]; });
    });
    Object.keys(cotes).forEach(function (k) { var c = cotes[k], d = cle(c[0]); (suite[d] = suite[d] || []).push(c); });
    Object.keys(cotes).forEach(function (k) {
      var c = cotes[k], b = [], suiv, l, dx, dy;
      if (c.vu) return;
      while (c && !c.vu) {
        c.vu = true; b.push(c[0]); suiv = suite[cle(c[1])] || []; l = suiv.filter(function (s) { return !s.vu; });
        // à un point de contact, on tourne le plus possible du même côté pour ne pas croiser le bord
        if (l.length > 1) { dx = c[1][0] - c[0][0]; dy = c[1][1] - c[0][1]; l.sort(function (s, t) { return angle(dx, dy, t) - angle(dx, dy, s); }); }
        c = l[0];
      }
      // on enlève les sommets alignés
      b = b.filter(function (p, i) { var a = b[(i + b.length - 1) % b.length], d = b[(i + 1) % b.length]; return Math.abs((p[0] - a[0]) * (d[1] - p[1]) - (p[1] - a[1]) * (d[0] - p[0])) > 1e-9; });
      if (b.length > 2) boucles.push(b);
    });
    function angle(dx, dy, s) { var ex = s[1][0] - s[0][0], ey = s[1][1] - s[0][1]; return Math.atan2(dx * ey - dy * ex, dx * ex + dy * ey); }
    return boucles;
  }

  // ---------- les pièces ----------
  // tangram : G grand triangle, M moyen, P petit, C carré, L parallélogramme. Les autres sont des assemblages de carreaux.
  var PIECES = {
    G: { nom: 'le grand triangle', pts: [[0, 0], [4, 0], [2, 2]] },
    M: { nom: 'le triangle moyen', pts: [[0, 0], [2, 0], [0, 2]] },
    P: { nom: 'le petit triangle', pts: [[0, 0], [2, 0], [1, 1]] },
    C: { nom: 'le carré', pts: [[1, 0], [2, 1], [1, 2], [0, 1]] },
    L: { nom: 'le parallélogramme', pts: [[0, 0], [2, 0], [3, 1], [1, 1]] },
    I2: { nom: 'la barre de 2', cases: [[0, 0], [1, 0]] },
    I3: { nom: 'la barre de 3', cases: [[0, 0], [1, 0], [2, 0]] },
    I4: { nom: 'la barre de 4', cases: [[0, 0], [1, 0], [2, 0], [3, 0]] },
    L3: { nom: 'le coude', cases: [[0, 0], [1, 0], [0, 1]] },
    O4: { nom: 'le carré de 4', cases: [[0, 0], [1, 0], [0, 1], [1, 1]] },
    T4: { nom: 'le T', cases: [[0, 0], [1, 0], [2, 0], [1, 1]] },
    L4: { nom: 'le L', cases: [[0, 0], [0, 1], [0, 2], [1, 2]] },
    S4: { nom: 'le S', cases: [[1, 0], [2, 0], [0, 1], [1, 1]] }
  };
  Object.keys(PIECES).forEach(function (t) {
    var p = PIECES[t], sx = 0, sy = 0;
    if (p.cases) {
      p.convexes = p.cases.map(function (c) { return [[c[0], c[1]], [c[0] + 1, c[1]], [c[0] + 1, c[1] + 1], [c[0], c[1] + 1]]; });
      p.pts = contour(p.convexes)[0]; p.aire = p.cases.length;
      p.cases.forEach(function (c) { sx += c[0] + 0.5; sy += c[1] + 0.5; }); p.centre = [sx / p.aire, sy / p.aire];
    } else { p.pts = sens(p.pts); p.convexes = [p.pts]; p.aire = aire(p.pts); p.centre = centre(p.pts); }
    p.type = t;
  });
  // une pièce posée : e = { x, y, r, m } où (x, y) est son centre, r son angle, m vrai si elle est retournée
  function sommets(type, e) { var p = PIECES[type]; return transformer(p.pts, e.r, e.m, e.x, e.y, p.centre); }
  function morceaux(type, e) { var p = PIECES[type]; return p.convexes.map(function (c) { return sens(transformer(c, e.r, e.m, e.x, e.y, p.centre)); }); }
  function entiers(pts) { return pts.every(function (p) { return Math.abs(p[0] - Math.round(p[0])) < 1e-3 && Math.abs(p[1] - Math.round(p[1])) < 1e-3; }); }
  function arrondir(pts) { return pts.map(function (p) { return [Math.round(p[0]), Math.round(p[1])]; }); }

  // toutes les façons de présenter une pièce sur le quadrillage (quarts de tour et retournement), sans doublon
  var cacheVues = {};
  function vues(type) {
    if (cacheVues[type]) return cacheVues[type];
    var p = PIECES[type], l = [], vu = {}, r, m;
    for (m = 0; m < 2; m++) for (r = 0; r < 360; r += 90) {
      var polys = p.convexes.map(function (c) { return arrondir(transformer(c, r, m, 0, 0, [0, 0])); }), tous = [].concat.apply([], polys), b = boite(tous);
      polys = polys.map(function (c) { return c.map(function (q) { return [q[0] - b.x0, q[1] - b.y0]; }); });
      var ids = pixeliser(polys), k = ids.join(',');
      if (vu[k]) continue; vu[k] = 1;
      var ctr = transformer([p.centre], r, m, 0, 0, [0, 0])[0];
      l.push({ r: r, m: !!m, cx: ctr[0] - b.x0, cy: ctr[1] - b.y0, cel: ids.map(function (id) { var c = id >> 2; return [c % N, (c / N) | 0, id & 3]; }) });
    }
    return (cacheVues[type] = l);
  }
  // Recouvrir exactement la cible (liste de petits triangles) avec les pièces données, chacune une fois.
  // Renvoie { n: nombre de solutions trouvées (au plus max), sol: la première, [{ type, x, y, r, m }] }.
  function resoudre(cible, types, max) {
    var libre = new Uint8Array(N * N * 4), ordre = cible.slice().sort(function (a, b) { return a - b; }), compte = {}, noms = [], sol = [], premiere = null, n = 0, total = 0;
    max = max || 1;
    ordre.forEach(function (id) { libre[id] = 1; });
    types.forEach(function (t) { if (!compte[t]) { compte[t] = 0; noms.push(t); } compte[t]++; total += PIECES[t].aire * 4; });
    if (Math.round(total) !== ordre.length) return { n: 0, sol: null };
    function aller(i) {
      while (i < ordre.length && !libre[ordre[i]]) i++;
      if (i === ordre.length) { n++; if (!premiere) premiere = sol.slice(); return n >= max; }
      var id = ordre[i], k = id & 3, c = id >> 2, x = c % N, y = (c / N) | 0, a, b, v, t, o, dx, dy, j, ok, ids;
      for (a = 0; a < noms.length; a++) {
        t = noms[a]; if (!compte[t]) continue; v = vues(t);
        for (b = 0; b < v.length; b++) {
          o = v[b]; if (o.cel[0][2] !== k) continue;
          dx = x - o.cel[0][0]; dy = y - o.cel[0][1]; ok = true; ids = [];
          for (j = 0; j < o.cel.length; j++) {
            var X = o.cel[j][0] + dx, Y = o.cel[j][1] + dy;
            if (X < 0 || Y < 0 || X >= N || Y >= N || !libre[numero(X, Y, o.cel[j][2])]) { ok = false; break; }
            ids.push(numero(X, Y, o.cel[j][2]));
          }
          if (!ok) continue;
          ids.forEach(function (q) { libre[q] = 0; }); compte[t]--; sol.push({ type: t, x: o.cx + dx, y: o.cy + dy, r: o.r, m: o.m });
          if (aller(i + 1)) return true;
          sol.pop(); compte[t]++; ids.forEach(function (q) { libre[q] = 1; });
        }
      }
      return false;
    }
    aller(0);
    return { n: n, sol: premiere };
  }

  // ---------- polygones dessinés par l'enfant (géoplan) ou montrés (quiz) ----------
  function croise(a, b, c, d) {
    function o(p, q, r) { var v = (q[0] - p[0]) * (r[1] - p[1]) - (q[1] - p[1]) * (r[0] - p[0]); return v > 1e-9 ? 1 : v < -1e-9 ? -1 : 0; }
    function sur(p, q, r) { return Math.min(p[0], q[0]) - 1e-9 <= r[0] && r[0] <= Math.max(p[0], q[0]) + 1e-9 && Math.min(p[1], q[1]) - 1e-9 <= r[1] && r[1] <= Math.max(p[1], q[1]) + 1e-9; }
    var o1 = o(a, b, c), o2 = o(a, b, d), o3 = o(c, d, a), o4 = o(c, d, b);
    if (o1 !== o2 && o3 !== o4) return true;
    return (o1 === 0 && sur(a, b, c)) || (o2 === 0 && sur(a, b, d)) || (o3 === 0 && sur(c, d, a)) || (o4 === 0 && sur(c, d, b));
  }
  // Renvoie null si ce n'est pas un vrai polygone (élastique qui se croise ou figure plate), sinon ses mesures.
  function analyser(points) {
    var p = points.slice(), n, i, j, change = true, a, b, c;
    while (change && p.length > 2) {      // un clou au milieu d'un côté n'est pas un sommet
      change = false;
      for (i = 0; i < p.length; i++) {
        a = p[(i + p.length - 1) % p.length]; b = p[i]; c = p[(i + 1) % p.length];
        if (Math.abs((b[0] - a[0]) * (c[1] - b[1]) - (b[1] - a[1]) * (c[0] - b[0])) < 1e-9) { p.splice(i, 1); change = true; break; }
      }
    }
    n = p.length; if (n < 3) return null;
    for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) {
      if (p[i][0] === p[j][0] && p[i][1] === p[j][1]) return null;
      if (j === i + 1 || (i === 0 && j === n - 1)) continue;
      if (croise(p[i], p[(i + 1) % n], p[j], p[(j + 1) % n])) return null;
    }
    var s = aire(p), droits = [], rentrants = 0, cotes = [], perim = 0, dx, dy, ex, ey, v;
    if (Math.abs(s) < 1e-9) return null;
    for (i = 0; i < n; i++) {
      a = p[(i + n - 1) % n]; b = p[i]; c = p[(i + 1) % n];
      dx = b[0] - a[0]; dy = b[1] - a[1]; ex = c[0] - b[0]; ey = c[1] - b[1]; v = (dx * ey - dy * ex) * (s > 0 ? 1 : -1);
      if (v < 0) rentrants++;
      if (Math.abs(dx * ex + dy * ey) < 1e-9 && v > 0) droits.push(i);
      cotes.push(ex * ex + ey * ey); perim += Math.sqrt(ex * ex + ey * ey);
    }
    var egaux = cotes.every(function (q) { return Math.abs(q - cotes[0]) < 1e-9; });
    return { pts: p, cotes: n, aire: Math.abs(s), droits: droits.length, lesDroits: droits, rentrants: rentrants, perimetre: perim, egaux: egaux,
      carre: n === 4 && droits.length === 4 && egaux, rectangle: n === 4 && droits.length === 4,
      penche: p.every(function (q, k) { var d = p[(k + 1) % n]; return q[0] !== d[0] && q[1] !== d[1]; }) };
  }
  // une figure respecte-t-elle une règle ? règle : { cotes, droits, aire, carre, rectangle (vrai rectangle non carré), penche }
  function respecte(m, regle) {
    if (!m) return false;
    if (regle.cotes != null && m.cotes !== regle.cotes) return false;
    if (regle.droits != null && m.droits !== regle.droits) return false;
    if (regle.aire != null && Math.abs(m.aire - regle.aire) > 1e-9) return false;
    if (regle.carre && !m.carre) return false;
    if (regle.rectangle && !(m.rectangle && !m.carre)) return false;
    if (regle.penche && !m.penche) return false;
    return true;
  }

  // ---------- figures en carreaux (aire et périmètre) ----------
  function mesurerCases(cases) {
    var ens = {}, perim = 0, vus = {}, pile, n = 0, b;
    cases.forEach(function (c) { ens[c[0] + ',' + c[1]] = 1; });
    cases.forEach(function (c) { [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) { if (!ens[(c[0] + d[0]) + ',' + (c[1] + d[1])]) perim++; }); });
    if (cases.length) {
      pile = [cases[0]]; vus[cases[0][0] + ',' + cases[0][1]] = 1;
      while (pile.length) { var c = pile.pop(); n++; [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) { var k = (c[0] + d[0]) + ',' + (c[1] + d[1]); if (ens[k] && !vus[k]) { vus[k] = 1; pile.push([c[0] + d[0], c[1] + d[1]]); } }); }
      b = boite(cases);
    }
    return { aire: cases.length, perimetre: perim, entier: cases.length > 0 && n === cases.length, rectangle: cases.length > 0 && (b.w + 1) * (b.h + 1) === cases.length,
      carre: cases.length > 0 && (b.w + 1) * (b.h + 1) === cases.length && b.w === b.h };
  }
  function respecteCases(m, regle) {
    if (!m.entier) return false;
    if (regle.aire != null && m.aire !== regle.aire) return false;
    if (regle.perimetre != null && m.perimetre !== regle.perimetre) return false;
    if (regle.rectangle && !m.rectangle) return false;
    if (regle.carre && !m.carre) return false;
    if (regle.pasRectangle && m.rectangle) return false;
    return true;
  }
  // les côtés du bord d'une figure en carreaux : [x1, y1, x2, y2]
  function bordCases(cases) {
    var ens = {}, l = [];
    cases.forEach(function (c) { ens[c[0] + ',' + c[1]] = 1; });
    cases.forEach(function (c) {
      var x = c[0], y = c[1];
      if (!ens[x + ',' + (y - 1)]) l.push([x, y, x + 1, y]); if (!ens[x + ',' + (y + 1)]) l.push([x, y + 1, x + 1, y + 1]);
      if (!ens[(x - 1) + ',' + y]) l.push([x, y, x, y + 1]); if (!ens[(x + 1) + ',' + y]) l.push([x + 1, y, x + 1, y + 1]);
    });
    return l;
  }

  // ---------- traits sur quadrillage ----------
  function pgcd(a, b) { a = Math.abs(a); b = Math.abs(b); while (b) { var t = a % b; a = b; b = t; } return a; }
  // un trait est découpé en petits bouts d'un nœud au nœud voisin : deux dessins sont pareils s'ils ont les mêmes bouts
  function bouts(traits) {
    var ens = {};
    traits.forEach(function (t) {
      var g = pgcd(t[2] - t[0], t[3] - t[1]), dx, dy, i, a, b;
      if (!g) return; dx = (t[2] - t[0]) / g; dy = (t[3] - t[1]) / g;
      for (i = 0; i < g; i++) { a = [t[0] + dx * i, t[1] + dy * i]; b = [a[0] + dx, a[1] + dy]; if (a[0] > b[0] || (a[0] === b[0] && a[1] > b[1])) { var z = a; a = b; b = z; } ens[a.join(',') + ' ' + b.join(',')] = 1; }
    });
    return Object.keys(ens).sort();
  }
  function miroir(traits, largeur) { return traits.map(function (t) { return [largeur - t[0], t[1], largeur - t[2], t[3]]; }); }

  // ---------- les formes des petits ----------
  // largeur et hauteur d'une forme posée droite, et l'angle au bout duquel elle se retrouve pareille (0 : toujours)
  function tailleForme(c) {
    return c.f === 'rond' ? [c.d, c.d] : c.f === 'carre' ? [c.c, c.c] : c.f === 'demi' ? [c.d, c.d / 2] : [c.w, c.h];
  }
  function symetrie(f) { return f === 'rond' ? 0 : f === 'carre' ? 90 : f === 'rect' || f === 'ovale' ? 180 : 360; }
  function signature(c) { return c.f + ':' + tailleForme(c).join('x'); }

  // ---------- les colliers ----------
  // une ligne « se répète » si un motif de 1 à 4 perles, vu au moins deux fois en entier, la recouvre toute
  function periodes(l) {
    var r = [], p, i, ok;
    for (p = 1; p <= 4 && p * 2 <= l.length; p++) { ok = true; for (i = 0; i + p < l.length; i++) if (l[i] !== l[i + p]) { ok = false; break; } if (ok) r.push(p); }
    return r;
  }
  function bonnesPerles(e) { var trou = e.ligne.indexOf(null); return e.choix.filter(function (c) { var l = e.ligne.slice(); l[trou] = c; return periodes(l).length > 0; }); }

  // figure écrite en lignes de X : la liste de ses carreaux
  function casesDe(lignes) { var l = []; lignes.forEach(function (r, y) { r.split('').forEach(function (c, x) { if (c === 'X') l.push([x, y]); }); }); return l; }

  return { tailleForme: tailleForme, symetrie: symetrie, signature: signature, periodes: periodes, bonnesPerles: bonnesPerles, casesDe: casesDe, N: N, PIECES: PIECES, aire: aire, sens: sens, centre: centre, boite: boite, transformer: transformer, dedans: dedans, couper: couper, aireCommune: aireCommune,
    triangle: triangle, pixeliser: pixeliser, contour: contour, sommets: sommets, morceaux: morceaux, entiers: entiers, arrondir: arrondir, vues: vues, resoudre: resoudre,
    analyser: analyser, respecte: respecte, mesurerCases: mesurerCases, respecteCases: respecteCases, bordCases: bordCases, bouts: bouts, miroir: miroir };
});
