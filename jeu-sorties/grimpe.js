/* Le mur : des calculs, sans page, pour pouvoir les vérifier (verifier.js grimpe chaque mur tout seul).
 * Un mur : { i, n, dit, w, h (en pixels, y vers le bas), dev (dévers, de 0 à 1 : plus il penche, plus les bras portent), bras (la force au départ), p: les prises [x, y, sorte], pied: 1 si une prise ne sert qu'aux pieds }.
 * Un grimpeur : c, les prises de [main gauche, main droite, pied gauche, pied droit] ; son corps se place tout seul au plus près de l'équilibre, sans dépasser la longueur des bras et des jambes. */
(function (R) {
  'use strict';
  var BRAS = 74, JAMBE = 84, TORSE = 46, MUR = {};
  function d(a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }
  // où se met le corps ? hanches entre les pieds si possible ; on tire vers chaque prise trop loin
  function corps(m, c) {
    var p = c.map(function (k) { return m.p[k]; }), px = (p[2][0] + p[3][0]) / 2, mx = (p[0][0] + p[1][0]) / 2, py = Math.min(p[2][1], p[3][1]), x = px * 0.72 + mx * 0.28, y = Math.min(py - 52, (Math.max(p[2][1], p[3][1]) - 66));
    for (var t = 0; t < 60; t++) {
      var bouge = 0; [0, 1, 2, 3].forEach(function (i) { var ox = x + (i % 2 ? 1 : -1) * (i < 2 ? 15 : 9), oy = i < 2 ? y - TORSE : y, L = i < 2 ? BRAS : JAMBE, vx = p[i][0] - ox, vy = p[i][1] - oy, l = Math.hypot(vx, vy); if (l > L) { var k = (l - L) / l * 0.6; x += vx * k; y += vy * k; bouge = 1; } });
      if (y > py + 14) { y = py + 14; bouge = 1; } if (!bouge) break;
    }
    var pire = 0; [0, 1, 2, 3].forEach(function (i) { var o = [x + (i % 2 ? 1 : -1) * (i < 2 ? 15 : 9), i < 2 ? y - TORSE : y]; pire = Math.max(pire, d(o, p[i]) - (i < 2 ? BRAS : JAMBE)); });
    return { x: x, y: y, ok: pire < 1.5 };
  }
  // la charge des bras, de 0 (les jambes portent tout) à 1 : le corps sort-il d'au-dessus des pieds ?
  function charge(m, c, b) { b = b || corps(m, c); var a = m.p[c[2]][0], z = m.p[c[3]][0], g = Math.min(a, z) - 6, r = Math.max(a, z) + 6, hors = Math.max(0, g - b.x, b.x - r), mains = Math.max(0, b.y - TORSE - Math.max(m.p[c[0]][1], m.p[c[1]][1]) - 52); return Math.min(1, hors / 34 + mains / 90 + (m.dev || 0) * 0.35); }
  // peut-on poser ce membre là ? mains au-dessus des hanches, pieds plus bas que les épaules, pas trop croisés
  function peut(m, c, i, k) {
    if (c[i] === k || !m.p[k]) return null; var q = m.p[k], n = c.slice(); n[i] = k; if (i < 2 && q[2] === 'pied') return null; var meme = i < 2 ? 1 - i : 5 - i; if (c[meme] === k && q[2] !== 'bac') return null;
    var a = m.p[n[0]], b = m.p[n[1]], e = m.p[n[2]], f = m.p[n[3]]; if (a[0] - b[0] > 26 || e[0] - f[0] > 26 || Math.max(a[1], b[1]) > Math.min(e[1], f[1]) - 34) return null;
    var o = corps(m, n); return o.ok ? { c: n, b: o, l: charge(m, n, o) } : null;
  }
  // l'enfant touche une prise : le membre qui y va le mieux (une main vers le haut, un pied vers le bas, et le corps équilibré)
  function choisir(m, c, k, seul) {
    var b = corps(m, c), q = m.p[k], best = null; [0, 1, 2, 3].forEach(function (i) { if (seul !== undefined && seul !== null && seul !== i) return; var r = peut(m, c, i, k); if (!r) return; var o = m.p[c[i]], s = r.l * 60 + (i < 2 ? (q[1] > b.y - 20 ? 60 : 0) : (q[1] < b.y - 24 ? 60 : 0)) + (q[1] > o[1] + 4 ? 25 : 0) + (i % 2 ? (q[0] < b.x ? 14 : 0) : (q[0] > b.x ? 14 : 0)) - (o[1] - q[1]) * 0.12; if (!best || s < best.s) best = { i: i, s: s, r: r }; }); return best;
  }
  function cout(l) { return 2 + l * 16; }      // la force que demande un geste
  function haut(m, c) { return c[0] === m.fin || c[1] === m.fin; }
  // le chemin qui fatigue le moins (Dijkstra sur les quatre membres) : la preuve que le mur se grimpe, et l'aide
  function chemin(m, depart) {
    var s = depart || m.depart, vu = {}, tas = [{ c: s, f: 0, de: null }], n = 0; vu[s] = 0;
    while (tas.length && n++ < 60000) { var j = 0; for (var i = 1; i < tas.length; i++) if (tas[i].f < tas[j].f) j = i; var e = tas[j]; tas[j] = tas[tas.length - 1]; tas.pop(); if (e.f > vu[e.c]) continue; if (haut(m, e.c)) { var r = [], f = e.f; while (e.de) { r.unshift([e.i, e.c[e.i]]); e = e.de; } return { pas: r, force: f }; }
      for (var a = 0; a < 4; a++) for (var k = 0; k < m.p.length; k++) { if (Math.abs(m.p[k][1] - m.p[e.c[a]][1]) > 130 || Math.abs(m.p[k][0] - m.p[e.c[a]][0]) > 150) continue; var q = peut(m, e.c, a, k); if (!q) continue; var g = e.f + cout(q.l); if (vu[q.c] === undefined || g < vu[q.c]) { vu[q.c] = g; tas.push({ c: q.c, f: g, de: e, i: a }); } } }
    return null;
  }
  var MURS = [
    { i: 'echelle', n: 'L’échelle', dit: 'De grosses prises, bien rangées. Touche une prise : ton personnage y va.', w: 300, h: 560, dev: 0, bras: 100, c: '#f3b63f',
      p: [[112, 520, 'bac'], [188, 520, 'bac'], [105, 455, 'bac'], [195, 445, 'bac'], [110, 390, 'bac'], [190, 378, 'bac'], [104, 320, 'bac'], [196, 312, 'bac'], [112, 252, 'bac'], [190, 242, 'bac'], [106, 184, 'bac'], [194, 176, 'bac'], [150, 116, 'bac'], [150, 60, 'bac']], depart: [4, 5, 0, 1], fin: 13 },
    { i: 'poteau', n: 'Le poteau', dit: 'Un grand poteau, une prise à gauche, une prise à droite. Les pieds d’abord !', w: 300, h: 640, dev: 0, bras: 90, c: '#4aa3df', poteau: 1,
      p: [[118, 600, 'bac'], [182, 584, 'bac'], [120, 540, 'pied'], [180, 520, 'prise'], [120, 474, 'prise'], [180, 446, 'prise'], [120, 408, 'prise'], [180, 374, 'prise'], [120, 338, 'prise'], [180, 306, 'prise'], [120, 268, 'prise'], [180, 236, 'prise'], [120, 200, 'prise'], [180, 166, 'prise'], [120, 132, 'prise'], [180, 104, 'prise'], [150, 56, 'bac']], depart: [4, 5, 0, 1], fin: 16 },
    { i: 'zigzag', n: 'Le serpent', dit: 'Le chemin part de côté. Garde ton ventre au-dessus de tes pieds, sinon tes bras portent tout.', w: 420, h: 600, dev: 0.1, bras: 92, c: '#3f9b6c',
      p: [[80, 560, 'bac'], [138, 560, 'bac'], [84, 500, 'pied'], [90, 430, 'bac'], [150, 424, 'prise'], [150, 500, 'pied'], [205, 470, 'pied'], [208, 398, 'prise'], [262, 448, 'pied'], [266, 372, 'bac'], [318, 420, 'pied'], [326, 344, 'prise'], [330, 280, 'bac'], [276, 300, 'pied'], [270, 236, 'prise'], [222, 280, 'pied'], [214, 206, 'prise'], [170, 262, 'pied'], [160, 178, 'bac'], [120, 230, 'pied'], [112, 158, 'prise'], [176, 116, 'prise'], [210, 60, 'bac']], depart: [3, 4, 0, 1], fin: 22 },
    { i: 'rares', n: 'Les prises rares', dit: 'Il y en a peu. Regarde tout le chemin d’en bas avant de partir.', w: 360, h: 640, dev: 0.15, bras: 84, c: '#e2654b',
      p: [[140, 600, 'bac'], [210, 600, 'bac'], [120, 474, 'prise'], [200, 466, 'prise'], [158, 536, 'pied'], [238, 524, 'pied'], [250, 416, 'prise'], [178, 396, 'prise'], [232, 344, 'prise'], [150, 322, 'prise'], [272, 384, 'pied'], [196, 270, 'prise'], [118, 296, 'pied'], [250, 252, 'prise'], [168, 206, 'prise'], [236, 176, 'prise'], [120, 236, 'pied'], [180, 126, 'prise'], [214, 64, 'bac']], depart: [2, 3, 0, 1], fin: 18 },
    { i: 'devers', n: 'Le mur qui penche', dit: 'Il penche vers toi : même bien placé, tes bras travaillent. Va droit au but, et repose-toi sur les grosses prises.', w: 360, h: 660, dev: 0.62, bras: 110, c: '#8a6bd1',
      p: [[140, 620, 'bac'], [214, 620, 'bac'], [130, 492, 'bac'], [220, 484, 'prise'], [172, 552, 'pied'], [250, 540, 'pied'], [110, 546, 'pied'], [160, 420, 'prise'], [240, 408, 'bac'], [120, 440, 'pied'], [280, 450, 'pied'], [190, 348, 'prise'], [120, 338, 'bac'], [250, 330, 'pied'], [90, 400, 'pied'], [160, 270, 'prise'], [232, 256, 'bac'], [110, 278, 'pied'], [280, 296, 'pied'], [180, 190, 'prise'], [250, 178, 'prise'], [130, 204, 'pied'], [160, 122, 'prise'], [230, 118, 'pied'], [196, 60, 'bac']], depart: [2, 3, 0, 1], fin: 24 }
  ];
  R.Grimpe = { MURS: MURS, corps: corps, charge: charge, peut: peut, choisir: choisir, chemin: chemin, cout: cout, haut: haut, TORSE: TORSE, BRAS: BRAS, JAMBE: JAMBE }; if (typeof module !== 'undefined' && module.exports) module.exports = R.Grimpe;
})(typeof window !== 'undefined' ? window : {});
