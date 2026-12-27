/* « Mon tableau » : la même pomme, avec les choix de l'enfant. On mélange les façons de voir ; toutes se marient. rendre(A, choix) rend une toile de 720 × 600. */
(function (racine) {
  'use strict';
  var N = typeof module === 'object' && module.exports, P = racine.Pomme || (N ? require('./pomme.js') : null), G = racine.Regards || (N ? require('./regards.js') : null), O = G.outils;
  // le dernier mot de chaque choix : ce que dit Camille, et à qui il fait penser
  var CHOIX = [
    { id: 'vue', nom: 'D’où ?', l: [['face', 'De face', 'De face : on reconnaît la pomme tout de suite.'], ['haut', 'D’en haut', 'D’en haut, comme le bassin du jardin d’Égypte !'], ['cotes', 'De partout', 'De tous les côtés à la fois, comme Juan Gris !']] },
    { id: 'ombre', nom: 'Les ombres', l: [['sans', 'Aucune', 'Sans ombre, comme sur une estampe du Japon.'], ['noire', 'Noires', 'Des ombres noires, comme Le Caravage.'], ['bleue', 'Bleues', 'Des ombres bleues, comme Claude Monet !']] },
    { id: 'trait', nom: 'La peinture', l: [['lisse', 'Lisse', 'Tout lisse : on ne voit pas le pinceau.'], ['touches', 'Par touches', 'Par touches : c’est ton œil qui mélange.'], ['contour', 'Avec un trait', 'Un trait autour, et des couleurs plates.']] },
    { id: 'fond', nom: 'Autour', l: [['table', 'La table', 'Une table, dont toutes les lignes filent au loin.'], ['vide', 'Le vide', 'Rien autour, comme les kakis de Muqi.'], ['motif', 'Un motif', 'Un motif sans fin, comme à Ispahan.']] },
    { id: 'tons', nom: 'Les couleurs', l: [['vrais', 'Les vraies', 'Les couleurs que voit ton œil.'], ['encre', 'À l’encre', 'Rien que de l’encre, du pâle au foncé.'], ['ocre', 'Terre rouge', 'De la terre rouge, comme sur les rochers.'], ['folles', 'Folles !', 'Une pomme bleue et verte ? Pourquoi pas !']] }
  ], DEPART = { vue: 'face', ombre: 'noire', trait: 'lisse', fond: 'table', tons: 'vrais' };
  function bon(o) { return !!o && CHOIX.every(function (c) { return c.l.some(function (x) { return x[0] === o[c.id]; }); }); }
  var VUES = { face: { haut: 16, tour: 0 }, haut: { haut: 78, tour: 30, dessus: 1 }, dos: { haut: 32, tour: -125 } };
  function scene(v, l) { var o = VUES[v]; return { l: l, h: l / 1.2, dist: 3.9, haut: o.haut, tour: o.tour, dessus: o.dessus || 0, mur: -40, foc: 2.2, vise: [0, 0.68, 0], lum: [-3.2, 4, 3], nappe: [[0.95, 0.92, 0.85], [0.42, 0.56, 0.74]], fond: [0.78, 0.74, 0.62], pommes: [{ x: 0, z: 0, tour: 20, trou: [0.45, 0.1, -0.86] }] }; }
  function ton(k) {
    return function (c) { var g = 0.3 * c[0] + 0.55 * c[1] + 0.15 * c[2]; if (k === 'encre') { g = P.borne(g * 1.05, 0, 1); return [0.12 + g * 0.83, 0.10 + g * 0.80, 0.10 + g * 0.72, c[3]]; } if (k === 'ocre') return [0.30 + g * 0.72, 0.10 + g * 0.76, 0.05 + g * 0.62, c[3]]; if (k === 'folles') return [c[2] * 0.9 + 0.12, c[0] * 0.85 + 0.08, c[1] * 0.7 + 0.32, c[3]]; return c; };
  }
  function fondDe(A, x, o) {
    if (o.fond === 'motif') { var m = G.MODELES.motif(A); m.finir(); x.save(); x.scale(2, 2); m.peins(x); x.restore(); if (o.tons !== 'vrais') { x.save(); x.globalCompositeOperation = 'color'; x.fillStyle = { encre: '#8a8072', ocre: '#b04a26', folles: '#a03ac0' }[o.tons]; x.fillRect(0, 0, 720, 600); x.restore(); } }
    else if (o.tons === 'folles') { x.fillStyle = '#ffd84a'; x.fillRect(0, 0, 720, 600); } else x.drawImage(o.tons === 'ocre' ? G.matiere(A, 'roche', [0.62, 0.48, 0.36], [0.93, 0.82, 0.66], 11, true) : G.matiere(A, 'soie', [0.80, 0.70, 0.54], [0.93, 0.86, 0.73], 5, true), 0, 0, 720, 600);
  }
  function unCote(A, o, v) {
    var V = G.vue(scene(v, 480)), mode = { sans: 'plat', noire: 'noire', bleue: 'bleue' }[o.ombre], seul = o.fond !== 'table', t = ton(o.tons), toile = A.toile(720, 600), x = toile.getContext('2d'); fondDe(A, x, seul ? o : { fond: 'vide', tons: o.tons });
    if (o.trait === 'touches') { x.lineCap = 'round'; P.touches(V, { graine: 9, pas: 8, mode: mode, ecart: 0.15 }).forEach(function (q) { if (seul && q.id < 2) return; var a = Math.cos(q.a) * q.l, b = Math.sin(q.a) * q.l; x.beginPath(); x.moveTo(q.x * 2 - a, q.y * 2 - b); x.quadraticCurveTo(q.x * 2 + b * 0.25, q.y * 2 - a * 0.25, q.x * 2 + a, q.y * 2 + b); O.trait(x, P.rgb(t([q.c[0], q.c[1], q.c[2]]).slice(0, 3)), q.e * 2); }); return toile; }
    var plat = o.trait === 'contour', im = G.versToile(A, V, P.image(V, mode, mode === 'noire' ? 0.2 : undefined, function (c, v, p) { if (seul && v.id[p] < 2) return [0, 0, 0, 0]; if (plat && mode !== 'plat') { var k = v.lum[p] > 0.42 ? 1 : 0.62, d = P.couleur(v, p, 'plat'); c = mode === 'bleue' && k < 1 ? [d[0] * 0.5 + 0.16, d[1] * 0.45 + 0.18, d[2] * 0.6 + 0.36] : [d[0] * k, d[1] * k, d[2] * k]; } var r = t([c[0], c[1], c[2], 1]); return [r[0], r[1], r[2], 1]; })); x.imageSmoothingEnabled = true; x.drawImage(im, 0, 0, 720, 600);
    if (plat) x.drawImage(G.versToile(A, V, P.contour(V, o.tons === 'ocre' ? [0.32, 0.08, 0.03] : [0.10, 0.07, 0.10], 2)), 0, 0, 720, 600); return toile;
  }
  var COTES = [2, 0, 1, 2, 1, 2, 0, 0, 1, 2, 0, 1];      // le morceau du milieu, en haut, garde la queue : on reconnaît encore la pomme
  function rendre(A, o) {
    if (o.vue !== 'cotes') return unCote(A, o, o.vue); var l = ['face', 'haut', 'dos'].map(function (v) { return unCote(A, o, v); }), t = A.toile(720, 600), x = t.getContext('2d'); G.morceaux.forEach(function (m, i) { x.save(); O.chemin(x, m.map(function (q) { return [q[0] * 2, q[1] * 2]; }), true); x.clip(); x.drawImage(l[COTES[i]], (i % 4 - 1.5) * 10 - 36, ((i * 3) % 5 - 2) * 8 - 30, 792, 660); x.fillStyle = i % 2 ? 'rgba(255,246,222,.12)' : 'rgba(40,30,40,.12)'; x.fillRect(0, 0, 720, 600); x.restore(); O.chemin(x, m.map(function (q) { return [q[0] * 2, q[1] * 2]; }), true); O.trait(x, 'rgba(34,26,24,.75)', 3); }); return t;
  }
  var out = { CHOIX: CHOIX, DEPART: DEPART, bon: bon, rendre: rendre }; if (N) module.exports = out; else racine.Tableau = out;
})(typeof window === 'undefined' ? this : window);
