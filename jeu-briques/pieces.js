/* Les briques et leurs lois, sans aucun dessin (la page et verifier.js s'en servent tous les deux).
 * L'unité est le plot : une case en x et en z ; en hauteur (y), l'unité est la plaque : une brique vaut trois plaques. En vrai, une petite brique : 8 mm par plot, 9,6 mm de haut ; une grosse : le double.
 * Une pièce posée : { t: type, x, z, y, r: quarts de tour, c: couleur }. x et z sont son coin, une fois tournée.
 * Un modèle est une liste de pièces dans l'ordre où on les pose. « tient » vérifie tout : rien ne se chevauche, chaque pièce se pose par le dessus et s'accroche à un plot, rien ne bascule à aucun moment, et tout finit en un seul morceau. */
(function (monde) {
  'use strict';
  var T = {
    b24: { w: 4, d: 2, h: 3, n: 'brique de 2 sur 4' }, b22: { w: 2, d: 2, h: 3, n: 'brique de 2 sur 2' }, b23: { w: 3, d: 2, h: 3, n: 'brique de 2 sur 3' }, b12: { w: 2, d: 1, h: 3, n: 'brique de 1 sur 2' }, b14: { w: 4, d: 1, h: 3, n: 'brique de 1 sur 4' }, b11: { w: 1, d: 1, h: 3, n: 'brique d’un seul plot' },
    s22: { w: 2, d: 2, h: 3, pente: 1, n: 'pièce de toit' }, p24: { w: 4, d: 2, h: 1, n: 'plaque de 2 sur 4' }, p22: { w: 2, d: 2, h: 1, n: 'plaque de 2 sur 2' }, p12: { w: 2, d: 1, h: 1, n: 'plaque de 1 sur 2' }, p14: { w: 4, d: 1, h: 1, n: 'plaque de 1 sur 4' }
  }, ORDRE = Object.keys(T);
  T.livre = { w: 6, d: 4, h: 2, lisse: 1, n: 'livre' };      // hors du sac : rien ne l'accroche. Il sert à la pile qui penche (pile.js, lois-pile.js)
  function taille(p) { var t = T[p.t]; return p.r % 2 ? [t.d, t.w] : [t.w, t.d]; }
  function haut(p) { return p.y + T[p.t].h; }
  function cases(p) { var s = taille(p), l = [], i, j; for (i = 0; i < s[0]; i++) for (j = 0; j < s[1]; j++) l.push([p.x + i, p.z + j]); return l; }
  // les plots du dessus : tous, sauf sur un toit, où il n'en reste qu'une rangée, du côté haut. r 0 : la pente descend vers +x ; 1 : +z ; 2 : -x ; 3 : -z
  function plots(p) { if (T[p.t].lisse) return []; var l = cases(p); if (!T[p.t].pente) return l; var r = (p.r || 0) % 4, a = r % 2, v = p[a ? 'z' : 'x'] + (r > 1 ? 1 : 0); return l.filter(function (c) { return c[a] === v; }); }
  // le nombre de plots de a sous b : deux rectangles qui se croisent (un toit n'a qu'une rangée de plots, réduite d'abord à son rectangle)
  function croise(ax, aw, bx, bw) { return Math.max(0, Math.min(ax + aw, bx + bw) - Math.max(ax, bx)); }
  function commun(a, b) {
    var A = T[a.t], B = T[b.t], ar = a.r % 2, br = b.r % 2, x = a.x, z = a.z, w = ar ? A.d : A.w, d = ar ? A.w : A.d;
    if (A.pente) { var r = (a.r || 0) % 4; if (ar) { if (r > 1) z++; d = 1; } else { if (r > 1) x++; w = 1; } }
    return croise(x, w, b.x, br ? B.d : B.w) * croise(z, d, b.z, br ? B.w : B.d);
  }
  function dessus(a, b) { var A = T[a.t], B = T[b.t], ar = a.r % 2, br = b.r % 2; return croise(a.x, ar ? A.d : A.w, b.x, br ? B.d : B.w) > 0 && croise(a.z, ar ? A.w : A.d, b.z, br ? B.w : B.d) > 0; }      // l'une au-dessus de l'autre, à n'importe quelle hauteur
  function chevauche(a, b) { return a.y < haut(b) && b.y < haut(a) && dessus(a, b); }
  // les accroches : [en bas, en haut, combien de plots]
  function liens(l) { var r = [], H = {}, n = l.length, i, k, L, m; for (i = 0; i < n; i++) (H[l[i].y] = H[l[i].y] || []).push(i); for (i = 0; i < n; i++) { L = H[haut(l[i])]; if (L) for (k = 0; k < L.length; k++) if ((m = commun(l[i], l[L[k]]))) r.push([i, L[k], m]); } return r; }
  // les morceaux : des listes d'indices, le plus gros d'abord ; « sans » : une pièce que l'on retire
  function morceaux(l, sans) {
    var g = l.map(function (_, i) { return i; }), r = {}; function de(i) { while (g[i] !== i) i = g[i]; return i; }
    liens(l).forEach(function (e) { if (e[0] !== sans && e[1] !== sans) g[de(e[0])] = de(e[1]); }); l.forEach(function (_, i) { if (i !== sans) (r[de(i)] = r[de(i)] || []).push(i); });
    return Object.keys(r).map(function (k) { return r[k]; }).sort(function (a, b) { return b.length - a.length; });
  }
  function combien(l) { var g = [], n = l.length, i; for (i = 0; i < l.length; i++) g.push(i); function de(i) { while (g[i] !== i) i = g[i] = g[g[i]]; return i; } liens(l).forEach(function (e) { var a = de(e[0]), b = de(e[1]); if (a !== b) { g[a] = b; n--; } }); return n; }      // seulement leur nombre
  function poids(p) { var t = T[p.t]; return t.w * t.d * t.h * (t.pente ? 0.65 : 1); }
  function enveloppe(P) { P = P.slice().sort(function (a, b) { return a[0] - b[0] || a[1] - b[1]; }); function demi(Q) { var h = []; Q.forEach(function (p) { while (h.length > 1) { var a = h[h.length - 2], b = h[h.length - 1]; if ((b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]) > 0) break; h.pop(); } h.push(p); }); h.pop(); return h; } return demi(P).concat(demi(P.reverse())); }
  // de combien de plots le milieu du poids est à l'intérieur de ce qui touche la table (négatif : ça bascule). « charge » : [x, z, poids] posé dessus
  function aplomb(l, ids, charge) {
    var m = 0, x = 0, z = 0, C = []; ids.forEach(function (i) { var p = l[i], s = taille(p), k = poids(p); m += k; x += k * (p.x + s[0] / 2); z += k * (p.z + s[1] / 2); if (!p.y) cases(p).forEach(function (c) { C.push([c[0], c[1]], [c[0] + 1, c[1]], [c[0], c[1] + 1], [c[0] + 1, c[1] + 1]); }); });
    if (charge) { m += charge[2]; x += charge[0] * charge[2]; z += charge[1] * charge[2]; } if (!C.length) return -99; x /= m; z /= m;
    var E = enveloppe(C), d = 99; E.forEach(function (a, i) { var b = E[(i + 1) % E.length], L = Math.hypot(b[0] - a[0], b[1] - a[1]); d = Math.min(d, ((b[0] - a[0]) * (z - a[1]) - (b[1] - a[1]) * (x - a[0])) / L); }); return d;
  }
  // pourquoi la pièce p ne peut pas se poser sur l ; '' si elle peut
  function refus(l, p) {
    if (l.some(function (q) { return dessus(p, q) && haut(q) > p.y; })) return 'pris'; if (!p.y) return ''; var n = 0, sous = l.filter(function (q) { return haut(q) === p.y; }); sous.forEach(function (q) { n += commun(q, p); }); if (!n) return 'plot';
    // plus de la moitié dans le vide : il faut au moins deux plots pour la tenir
    var s = taille(p), cx = p.x + s[0] / 2, cz = p.z + s[1] / 2, A = []; sous.forEach(function (q) { plots(q).forEach(function (c) { if (cases(p).some(function (d) { return d[0] === c[0] && d[1] === c[1]; })) A.push([c[0], c[1]], [c[0] + 1, c[1]], [c[0], c[1] + 1], [c[0] + 1, c[1] + 1]); }); });
    var E = enveloppe(A), dans = E.every(function (a, i) { var b = E[(i + 1) % E.length]; return (b[0] - a[0]) * (cz - a[1]) - (b[1] - a[1]) * (cx - a[0]) >= -1e-9; }); return dans || n > 1 ? '' : 'seul';
  }
  // l'histoire entière du montage : la liste des soucis, vide si tout va bien. « pas » : les indices où un geste se termine (sans lui, après chaque pièce)
  function soucis(l) {
    var r = [], f = []; l.forEach(function (p, i) { if (!T[p.t]) { r.push(i + ' : pièce inconnue ' + p.t); return; } if (p.y < 0) r.push(i + ' : sous la table'); var x = refus(f, p); if (x) r.push(i + ' : ' + x); f.push(p); morceaux(f).forEach(function (m) { if (aplomb(f, m) < 0) r.push(i + ' : bascule'); }); });
    if (morceaux(l).length !== 1) r.push('en ' + morceaux(l).length + ' morceaux'); else if (aplomb(l, morceaux(l)[0]) < 0.25) r.push('trop près de tomber'); return r;
  }
  function tient(l) { return !soucis(l).length; }
  // ce qui tombe quand on retire la pièce i : tout ce qui n'est plus relié à la table, ou qui bascule
  function tombe(l, i) { var r = []; morceaux(l, i).forEach(function (m) { if (aplomb(l, m) < 0) r = r.concat(m); }); return r; }
  function compte(l) { var n = {}; l.forEach(function (p) { n[p.t] = (n[p.t] || 0) + 1; }); return n; }
  function manque(l, sac) { var n = compte(l), r = {}; ORDRE.forEach(function (t) { var d = (n[t] || 0) - (sac[t] || 0); if (d > 0) r[t] = d; }); return r; }

  // couper une pièce en deux plus petites, de la même hauteur ; un toit devient une brique, une brique trois plaques
  var PLAT = { '4,2': '24', '2,2': '22', '3,2': '23', '2,1': '12', '4,1': '14', '1,1': '11' };
  function piece(w, d, h, x, z, y, c) { var k = PLAT[w + ',' + d], r = 0; if (!k) { k = PLAT[d + ',' + w]; r = 1; } var t = k && (h === 3 ? 'b' : 'p') + k; return t && T[t] ? { t: t, x: x, z: z, y: y, r: r, c: c } : null; }
  function coupes(p) {
    var s = taille(p), h = T[p.t].h, r = [], i; function ajoute(l) { if (l.every(Boolean)) r.push(l); } if (T[p.t].pente) { ajoute([piece(2, 2, 3, p.x, p.z, p.y, p.c)]); return r; }
    var L = []; for (i = 1; i < s[0]; i++) L.push([Math.abs(s[0] / 2 - i) + (s[0] < s[1] ? 5 : 0), 0, i]); for (i = 1; i < s[1]; i++) L.push([Math.abs(s[1] / 2 - i) + (s[1] < s[0] ? 5 : 0), 1, i]);
    L.sort(function (a, b) { return a[0] - b[0]; }).forEach(function (o) { i = o[2]; if (o[1]) ajoute([piece(s[0], i, h, p.x, p.z, p.y, p.c), piece(s[0], s[1] - i, h, p.x, p.z + i, p.y, p.c)]); else ajoute([piece(i, s[1], h, p.x, p.z, p.y, p.c), piece(s[0] - i, s[1], h, p.x + i, p.z, p.y, p.c)]); });
    if (h === 3) ajoute([0, 1, 2].map(function (k) { return piece(s[0], s[1], 1, p.x, p.z, p.y + k, p.c); })); return r;
  }
  /* Le même modèle avec les pièces du sac : une pièce qui manque est remplacée par plusieurs petites, à la même place, si tout tient encore. Rend { l, change } ou null.
   * On essaie d'abord ce qui change le moins ; on s'arrête après « essais » listes regardées. */
  function adapter(l, sac, essais) {
    var file = [{ l: l, n: 0 }], vus = {}, reste = essais || 900; function reserve(t) { return sac[t] || 0; }
    // le volume ne change jamais : s'il en manque dans le sac entier, inutile de chercher
    var vol = 0, a = 0; l.forEach(function (p) { vol += T[p.t].w * T[p.t].d * T[p.t].h; }); ORDRE.forEach(function (t) { a += reserve(t) * T[t].w * T[t].d * T[t].h; }); if (a < vol) return null;
    while (file.length && reste-- > 0) {
      var e = file.pop(), m = manque(e.l, sac), k = Object.keys(m)[0]; if (!k) { if (e.n === 0 || tient(e.l)) return { l: e.l, change: e.n }; continue; }
      var suite = []; e.l.forEach(function (p, i) { if (p.t !== k) return; coupes(p).forEach(function (q) { var n = e.l.slice(0, i).concat(q.map(function (x) { var y = { e: p.e }; for (var c in x) y[c] = x[c]; return y; }), e.l.slice(i + 1)), cle = n.map(function (x) { return x.t + x.x + ',' + x.z + ',' + x.y + x.r; }).join(' '); if (vus[cle]) return; vus[cle] = 1; var f = manque(n, sac), g = 0; Object.keys(f).forEach(function (t) { g += f[t]; }); suite.push({ l: n, n: e.n + 1, g: g + (combien(n) - 1) * 3 + n.length * 0.01 }); }); });
      suite.sort(function (x, y) { return y.g - x.g; }); file = file.concat(suite.slice(-24));
    }
    return null;
  }

  /* Combien de façons d'accrocher la brique b sur la brique a ? Chaque façon est { x, z, r }. Deux façons sont les mêmes si, en tournant le tout sur la table, on passe de l'une à l'autre. */
  function facons(ta, tb) {
    var a = { t: ta, x: 0, z: 0, y: 0, r: 0 }, r = [], A = taille(a), sb = T[tb].w === T[tb].d ? [0] : [0, 1]; sb.forEach(function (q) { var s = taille({ t: tb, r: q }); for (var x = 1 - s[0]; x < A[0]; x++) for (var z = 1 - s[1]; z < A[1]; z++) r.push({ x: x, z: z, r: q }); }); return r;
  }
  function meme(ta, tb, f) {      // un nom commun à toutes les façons qui se confondent en tournant
    var A = taille({ t: ta, r: 0 }), s = taille({ t: tb, r: f.r }), n = [], cx = 2 * f.x + s[0] - A[0], cz = 2 * f.z + s[1] - A[1], q = f.r, carre = T[tb].w === T[tb].d; [0, 1, 2, 3].forEach(function (k) { if (A[0] === A[1] || k % 2 === 0) n.push([cx, cz, carre ? 0 : (q + k) % 2].join(',')); var t = cx; cx = -cz; cz = t; }); return n.sort()[0];
  }
  function distinctes(ta, tb) { var v = {}; facons(ta, tb).forEach(function (f) { v[meme(ta, tb, f)] = 1; }); return Object.keys(v).length; }

  // de ce côté-là, voit-on la pièce i ? Part de ses cases (dessus et côtés) d'où part une ligne libre vers l'œil : (dx, dy, dz) en plots et en plaques
  function visible(l, i, d) {
    var p = l[i], libre = 0, n = 0, pris = {}; l.forEach(function (q, j) { if (j !== i) cases(q).forEach(function (c) { for (var y = q.y; y < haut(q); y++) pris[c[0] + ',' + y + ',' + c[1]] = 1; }); });
    cases(p).forEach(function (c) { for (var y = p.y; y < haut(p); y++) { n++; for (var k = 0.3, ok = true; k < 14 && ok; k += 0.3) if (pris[Math.floor(c[0] + 0.5 + d[0] * k) + ',' + Math.floor(y + 0.6 + d[1] * k) + ',' + Math.floor(c[1] + 0.5 + d[2] * k)]) ok = false; if (ok) libre++; } }); return libre / n;
  }
  function bornes(l) { var b = [1e9, 1e9, 1e9, -1e9, -1e9, -1e9]; l.forEach(function (p) { var s = taille(p); b[0] = Math.min(b[0], p.x); b[1] = Math.min(b[1], p.y); b[2] = Math.min(b[2], p.z); b[3] = Math.max(b[3], p.x + s[0]); b[4] = Math.max(b[4], haut(p)); b[5] = Math.max(b[5], p.z + s[1]); }); return b; }

  monde.Briques = { T: T, ORDRE: ORDRE, taille: taille, haut: haut, cases: cases, plots: plots, dessus: dessus, chevauche: chevauche, liens: liens, morceaux: morceaux, aplomb: aplomb, refus: refus, soucis: soucis, tient: tient, tombe: tombe, compte: compte, manque: manque, coupes: coupes, adapter: adapter, facons: facons, meme: meme, distinctes: distinctes, visible: visible, bornes: bornes };
})(typeof window === 'undefined' ? global : window);
