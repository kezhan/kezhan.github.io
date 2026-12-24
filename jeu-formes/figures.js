// Les formes de l'atelier et les figures à construire.
// - FORMES : les pièces posées sur un quadrillage (les sept pièces du tangram, les pièces des pavages).
// - DESSINS : les silhouettes des 7 ans, dessinées en lettres (# carreau plein, a ◣, b ◢, c ◥, d ◤).
//   Leur solution est cherchée par « node outils/resoudre.js », enregistrée dans solutions.js, contrôlée par « node verifier.js ».
// - PETITS : les figures des 4 ans, données pièce par pièce (le contour de chaque pièce est montré).
(function (racine) {
  'use strict';
  var FORMES = {
    G: { nom: 'le grand triangle', pts: [[0, 0], [2, 0], [0, 2]] },
    M: { nom: 'le triangle moyen', pts: [[0, 0], [2, 0], [1, 1]] },
    P: { nom: 'le petit triangle', pts: [[0, 0], [1, 0], [0, 1]] },
    C: { nom: 'le carré', pts: [[0, 0], [1, 0], [1, 1], [0, 1]] },
    L: { nom: 'le parallélogramme', pts: [[0, 0], [1, 0], [2, 1], [1, 1]] },
    coude: { nom: 'le coude', pts: [[0, 0], [2, 0], [2, 1], [1, 1], [1, 2], [0, 2]] },
    el: { nom: 'la pièce en L', pts: [[0, 0], [1, 0], [1, 2], [2, 2], [2, 3], [0, 3]] }
  };
  var TANGRAM = ['G', 'G', 'M', 'C', 'L', 'P', 'P'];
  var DESSINS = {
    maison: { nom: 'la maison', dessin: ['.ba.', 'b##a', '.##.', '.##.'], anim: 'saute' },
    voilier: { nom: 'le voilier', dessin: ['..ba.', '.b##a', 'c###d'], anim: 'tangue' },
    poisson: { nom: 'le poisson', dessin: ['c###a', 'b###d'], anim: 'nage', yeux: [[4.05, 0.75]] },
    fusee: { nom: 'la fusée', dessin: ['.ba.', '.##.', '.##.', 'b##a'], anim: 'decolle' },
    renard: { nom: 'le renard', dessin: ['a..b', '#ab#', 'c##d', '.cd.'], anim: 'hoche', yeux: [[1.15, 1.75], [2.85, 1.75]] },
    sapin: { nom: 'le sapin', dessin: ['.ba.', 'b##a', 'b##a', '.cd.'], anim: 'hoche' },
    pont: { nom: 'le pont', dessin: ['b####a', '#d..c#'], anim: 'saute' },
    baleine: { nom: 'la baleine', dessin: ['a....', '#ab#a', 'c###d'], anim: 'nage', yeux: [[3.75, 1.55]] },
    goelette: { nom: 'le deux-mâts', dessin: ['a.a..', '#a#a.', 'c###d'], anim: 'tangue' },
    paquebot: { nom: 'le paquebot', dessin: ['.##..', '.##..', 'c###d'], anim: 'tangue' },
    montagne: { nom: 'la montagne', dessin: ['a...', '#a..', '##a.', '###a'], tourne: 1, anim: 'saute' },
    rectangle: { nom: 'le rectangle', dessin: ['####', '####'], anim: 'brille' },
    trapeze: { nom: 'le trapèze', dessin: ['.b##a.', 'b####a'], anim: 'brille' },
    parallelogramme: { nom: 'le parallélogramme', dessin: ['.b###d', 'b###d.'], anim: 'brille' },
    carre: { nom: 'le grand carré', dessin: ['.ba.', 'b##a', 'c##d', '.cd.'], tourne: 1, anim: 'tourne' },
    coudes: { nom: 'le rectangle', dessin: ['####', '####', '####'], pieces: ['coude', 'coude', 'coude', 'coude'], anim: 'brille' },
    els: { nom: 'le carré', dessin: ['####', '####', '####', '####'], pieces: ['el', 'el', 'el', 'el'], anim: 'tourne' }
  };

  function carre(x, y, c) { return [[x, y], [x + c, y], [x + c, y + c], [x, y + c]]; }
  function rect(x, y, l, h) { return [[x, y], [x + l, y], [x + l, y + h], [x, y + h]]; }
  var PETITS = {
    // les figures de deux pièces, pour les plus petits
    deuxRC: { nom: 'le rond et le carré', anim: 'saute', pieces: [{ n: 'rond', c: [1, 1], r: 1 }, { n: 'carre', p: carre(3.2, 0, 2) }] },
    deuxTC: { nom: 'le triangle et le rond', anim: 'saute', pieces: [{ n: 'triangle', p: [[0, 2], [2.3, 2], [1.15, 0]] }, { n: 'rond', c: [4.4, 1], r: 1 }] },
    deuxRR: { nom: 'le grand rond et le petit rond', anim: 'saute', pieces: [{ n: 'rond', c: [1.25, 1.25], r: 1.25 }, { n: 'rond', c: [4, 1.25], r: 0.62, petit: 1 }] },
    voilier2: { nom: 'un bateau', anim: 'tangue', pieces: [{ n: 'rectangle', p: rect(0, 2.7, 4.4, 1.2) }, { n: 'triangle', p: [[2.1, 0], [2.1, 2.6], [4.2, 2.6]] }] },
    glace2: { nom: 'une glace', anim: 'hoche', pieces: [{ n: 'triangle', p: [[0.9, 2.35], [3.1, 2.35], [2, 5.1]] }, { n: 'rond', c: [2, 1.25], r: 1.1 }] },
    poisson2: { nom: 'un poisson', anim: 'nage', yeux: [[3.35, 1.2]], pieces: [{ n: 'rond', c: [2.6, 1.5], r: 1.5 }, { n: 'triangle', p: [[-0.3, 0.2], [-0.3, 2.8], [1.1, 1.5]] }] },
    sapin2: { nom: 'un sapin', anim: 'hoche', pieces: [{ n: 'triangle', p: [[0, 3], [3.4, 3], [1.7, 0]] }, { n: 'carre', p: carre(1.1, 3, 1.2), petit: 1 }] },
    trous3: { nom: 'les trois formes', anim: 'saute', pieces: [
      { n: 'rond', c: [1, 1], r: 1 }, { n: 'carre', p: carre(2.9, 0, 2) }, { n: 'triangle', p: [[5.8, 2], [7.8, 2], [6.8, 0]] }] },
    trous4: { nom: 'les quatre formes', anim: 'saute', pieces: [
      { n: 'rond', c: [1.2, 1], r: 1 }, { n: 'carre', p: carre(3.4, 0, 2) },
      { n: 'triangle', p: [[0.2, 4.9], [2.2, 4.9], [1.2, 2.9]] }, { n: 'rectangle', p: rect(3, 3.2, 2.8, 1.5) }] },
    trous6: { nom: 'les grandes et les petites formes', anim: 'saute', pieces: [
      { n: 'rond', c: [1, 1], r: 1 }, { n: 'rond', c: [3.2, 1.2], r: 0.62, petit: 1 }, { n: 'carre', p: carre(4.6, 0, 2) },
      { n: 'carre', p: carre(0.3, 3.1, 1.25), petit: 1 }, { n: 'triangle', p: [[2.2, 4.9], [4.2, 4.9], [3.2, 2.9]] }, { n: 'rectangle', p: rect(5.1, 2.7, 1.2, 2.4) }] },
    maison: { nom: 'une maison', anim: 'saute', pieces: [
      { n: 'triangle', p: [[0, 2], [4, 2], [2, 0]] }, { n: 'carre', p: carre(0.6, 2, 2.8) }] },
    bateau: { nom: 'un bateau', anim: 'tangue', pieces: [
      { n: 'rectangle', p: rect(0, 3, 5, 1.1) }, { n: 'triangle', p: [[2.4, 0], [2.4, 2.8], [4.7, 2.8]] }, { n: 'triangle', p: [[2.1, 1], [2.1, 2.8], [0.5, 2.8]], petit: 1 }] },
    poisson: { nom: 'un poisson', anim: 'nage', yeux: [[3.25, 1.2]], pieces: [
      { n: 'rond', c: [2.6, 1.5], r: 1.4 }, { n: 'triangle', p: [[0, 0.3], [0, 2.7], [1.2, 1.5]] }, { n: 'rond', c: [4.7, 0.35], r: 0.38, petit: 1 }] },
    glace: { nom: 'une glace', anim: 'hoche', pieces: [
      { n: 'triangle', p: [[0.9, 2.35], [3.1, 2.35], [2, 5.3]] }, { n: 'rond', c: [2, 1.25], r: 1.1 }, { n: 'rond', c: [2, -0.3], r: 0.42, petit: 1 }] },
    sapin: { nom: 'un sapin', anim: 'hoche', pieces: [
      { n: 'triangle', p: [[1, 1.2], [3, 1.2], [2, 0]], petit: 1 }, { n: 'triangle', p: [[0.5, 2.7], [3.5, 2.7], [2, 1.2]] },
      { n: 'triangle', p: [[0, 4.4], [4, 4.4], [2, 2.7]] }, { n: 'carre', p: carre(1.5, 4.4, 1), petit: 1 }] },
    fusee: { nom: 'une fusée', anim: 'decolle', pieces: [
      { n: 'triangle', p: [[1, 1.5], [3, 1.5], [2, 0]] }, { n: 'rectangle', p: rect(1, 1.5, 2, 2.8) },
      { n: 'triangle', p: [[-0.2, 4.3], [1, 4.3], [1, 3.1]], petit: 1 }, { n: 'triangle', p: [[3, 3.1], [3, 4.3], [4.2, 4.3]], petit: 1 },
      { n: 'triangle', p: [[1.35, 4.3], [2.65, 4.3], [2, 5.5]], petit: 1 }] },
    camion: { nom: 'un camion', anim: 'roule', pieces: [
      { n: 'rectangle', p: rect(0, 0.6, 3.2, 2) }, { n: 'carre', p: carre(3.2, 1.1, 1.5) },
      { n: 'rond', c: [0.9, 3.2], r: 0.6, petit: 1 }, { n: 'rond', c: [3.7, 3.2], r: 0.6, petit: 1 }, { n: 'triangle', p: [[0.5, 0.6], [2.7, 0.6], [1.6, -0.4]] }] },
    chateau: { nom: 'un château', anim: 'saute', pieces: [
      { n: 'rectangle', p: rect(0, 1.4, 1.1, 3.1) }, { n: 'rectangle', p: rect(3.3, 1.4, 1.1, 3.1) }, { n: 'carre', p: carre(1.1, 2.3, 2.2) },
      { n: 'triangle', p: [[-0.2, 1.4], [1.3, 1.4], [0.55, 0.2]] }, { n: 'triangle', p: [[3.1, 1.4], [4.6, 1.4], [3.85, 0.2]] }] },
    bonhomme: { nom: 'un bonhomme', anim: 'danse', yeux: [[1.68, 1.1], [2.32, 1.1]], pieces: [
      { n: 'triangle', p: [[1.25, 0.35], [2.75, 0.35], [2, -0.9]] }, { n: 'rond', c: [2, 1.25], r: 0.9 }, { n: 'carre', p: carre(1, 2.15, 2) },
      { n: 'rectangle', p: rect(1.1, 4.15, 0.75, 1.3) }, { n: 'rectangle', p: rect(2.15, 4.15, 0.75, 1.3) }] }
  };
  var NOMS = { rond: 'le rond', carre: 'le carré', triangle: 'le triangle', rectangle: 'le rectangle' };

  // Les morceaux convexes d'une pièce du quadrillage (une pièce en coude se découpe en carreaux).
  function morceaux(pts) {
    var n = pts.length, convexe = true, s = 0;
    for (var i = 0; i < n; i++) {
      var a = pts[i], b = pts[(i + 1) % n], c = pts[(i + 2) % n], z = (b[0] - a[0]) * (c[1] - b[1]) - (b[1] - a[1]) * (c[0] - b[0]);
      if (Math.abs(z) > 1e-9) { if (s && z * s < 0) convexe = false; s = z; }
    }
    if (convexe) return [pts];
    var xs = pts.map(function (p) { return p[0]; }), ys = pts.map(function (p) { return p[1]; }), out = [];
    for (var y = Math.min.apply(0, ys); y < Math.max.apply(0, ys); y++) for (var x = Math.min.apply(0, xs); x < Math.max.apply(0, xs); x++) {
      var d = false, px = x + 0.5, py = y + 0.5;
      for (var k = 0, j = n - 1; k < n; j = k++) if ((pts[k][1] > py) !== (pts[j][1] > py) && px < (pts[j][0] - pts[k][0]) * (py - pts[k][1]) / (pts[j][1] - pts[k][1]) + pts[k][0]) d = !d;
      if (d) out.push([[x, y], [x + 1, y], [x + 1, y + 1], [x, y + 1]]);
    }
    return out;
  }

  var F = { FORMES: FORMES, TANGRAM: TANGRAM, DESSINS: DESSINS, PETITS: PETITS, NOMS: NOMS, morceaux: morceaux };
  if (typeof module !== 'undefined' && module.exports) module.exports = F; else racine.Figures = F;
})(this);
