// J'apprends à dessiner : les vingt et une leçons. Chaque leçon laisse un savoir exact à retenir (« savoir »).
// Étape : { q: 'trace' (par défaut), 'touche', 'ombre' ou 'motif' ; dit: consigne ; aide: conseil propre à l'étape ; fait: ce qu'on dit après ;
//   cibles: modèles à tracer (tableau, ou fonction du carnet J quand ils dépendent de ce que l'enfant a dessiné) ;
//   guide: 'chemin' (pointillés), 'reperes' (quelques points seulement) ou 'rien' }
// Modèle : { p: points, nom: partie (pour l'animer), fond, encre, z: profondeur, cons: trait de construction, bas: remplir jusqu'en bas, pt: point à poser, r }
(function () {
  'use strict';
  var T = window.Trait, P = window.Peinture, K = P.K, E = T.E, G = T.G, C = T.C, V = T.V, sin = Math.sin, cos = Math.cos, PI = Math.PI;
  function L(a, b, c, d) { return G([[a, b], [c, d]]); }
  function rot(x, y, cx, cy, a) { var u = x - cx, v = y - cy; return [cx + u * cos(a) - v * sin(a), cy + u * sin(a) + v * cos(a)]; }
  function dep(t) { return Math.min(1, t / 0.8); }                                  // un départ en douceur : le dessin part de sa pose exacte
  function cligne(t) { var u = (t + 1.4) % 3.2; return u < 0.16 ? Math.max(0.1, Math.abs(u - 0.08) / 0.08) : 1; }
  function yeuxFermes(x, y, t, cy) { return [x, cy + (y - cy) * cligne(t)]; }
  function de(J, n, x, y) { var p = J.de(n); return p.length ? p[T.plusPres([x, y], p).i] : [x, y]; }   // le point du dessin de l'enfant le plus proche d'un endroit
  function ferme(p) { p.ferme = true; return p; }
  function fleche(c, x0, y0, x1, y1, f, l) { var a = Math.atan2(y1 - y0, x1 - x0); K.trait(c, [[x0, y0], [x1, y1]], f, l || 7); [0.5, -0.5].forEach(function (d) { K.trait(c, [[x1, y1], [x1 - 24 * cos(a + d), y1 - 24 * sin(a + d)]], f, l || 7); }); }
  function texte(c, s, x, y, t, f) { c.fillStyle = f; c.font = '800 ' + t + 'px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(s, x, y); }
  function carte(c, x, y, l, h) { K.boite(c, x - l / 2, y - h / 2 + 6, l, h, 26, 'rgba(43,33,64,.25)'); K.boite(c, x - l / 2 - 5, y - h / 2 - 5, l + 10, h + 10, 30, K.ENCRE); K.boite(c, x - l / 2, y - h / 2, l, h, 26, '#fffdf7'); }
  function pre(c, y, t, f) { K.colline(c, y, 14, 0.5, f || '#a9d98a'); [60, 210, 385, 610, 790, 930].forEach(function (x, i) { K.herbe(c, x, y + 60 + (i * 37) % 70, 1, '#7dbb62', t); }); }

  /* ═════════════ 4 ans ═════════════ */
  var quatre = [];

  function envol(t) { return -90 * (1 - cos(Math.min(t, 1e9) * 0.9)) ; }
  quatre.push({
    id: 'ballons', titre: 'Les ballons', nom: 'tes ballons', intro: 'Dessinons des ronds !',
    savoir: 'Un rond tourne, puis se referme là où il a commencé.', anime: 'Le cadeau s’envole !',
    teintes: { A: ['#ef5b4c', '#8e63d6', '#2f9e6e', '#f08ab5'], B: ['#ffc83d', '#49b6e8', '#ff8f3d', '#9ad14b'] },
    decor: function (c, t) {
      K.ciel(c, '#bfe6fb', '#f3fbff'); K.nuage(c, 120 + 12 * sin(t * 0.4), 90, 0.9); K.nuage(c, 800 - 14 * sin(t * 0.3), 120, 0.7); pre(c, 690, t);
      var y = envol(t); K.rond(c, 510, 772, 90 + y * 0.2, 'rgba(43,33,64,.15)', 12);
      K.boite(c, 430, 660 + y, 160, 110, 12, '#f7a13c'); K.boite(c, 495, 660 + y, 30, 110, 2, '#fff3d6'); K.boite(c, 418, 636 + y, 184, 38, 10, '#ffbe5c'); K.boite(c, 495, 636 + y, 30, 38, 2, '#fff3d6');
    },
    bouge: function (x, y, t, n) { var h = Math.max(0, (640 - y) / 500); return [x + 16 * h * sin(t * 1.3 + (n === 'b' ? 1 : n === 'c' ? 2 : 0)) * dep(t), y + envol(t)]; },
    etapes: [
      { dit: 'Fais un grand rond. Tourne, et reviens au départ !', fait: 'Bravo, ton rond est refermé !', cibles: [{ p: E(510, 210, 118, 128), nom: 'a', fond: 'A', z: 2 }] },
      { dit: 'Encore un rond, ici.', cibles: [{ p: E(255, 280, 108, 118), nom: 'b', fond: 'B', z: 2 }] },
      { dit: 'Et un troisième rond !', guide: 'reperes', cibles: [{ p: E(765, 290, 108, 118), nom: 'c', fond: 'A+', z: 2 }] },
      { dit: 'Attache les ballons : trois ficelles, du ballon au cadeau.', aide: 'Pars du ballon et descends jusqu’au cadeau.', cibles: [{ p: L(510, 345, 510, 632), nom: 'a', z: 1, ep: 7 }, { p: L(270, 405, 488, 632), nom: 'b', z: 1, ep: 7 }, { p: L(750, 415, 532, 632), nom: 'c', z: 1, ep: 7 }] }
    ]
  });

  quatre.push({
    id: 'soleil', titre: 'Le soleil', nom: 'ton soleil', intro: 'Un rond, et des traits tout autour !',
    savoir: 'Un trait droit va tout droit, sans tourner.', anime: 'Le soleil brille !',
    teintes: { A: ['#ffc83d', '#ff9d3b', '#ffe066', '#ff7f6b'] },
    decor: function (c, t) { K.ciel(c, '#a7dcf7', '#eaf8ff'); K.nuage(c, 90 + 25 * sin(t * 0.5), 640, 1.1); K.nuage(c, 790 - 25 * sin(t * 0.5), 660, 1.2); K.nuage(c, 830 + 15 * sin(t * 0.4), 110, 0.7); K.colline(c, 760, 14, 1, '#a9d98a'); },
    bouge: function (x, y, t, n) {
      if (n === 'rayon') { var r = 1 + 0.07 * sin(t * 4) * dep(t), q = rot(x, y, 500, 380, t * 0.5); return [500 + (q[0] - 500) * r, 380 + (q[1] - 380) * r]; }
      return [x, y + (n === 'face' ? 6 * sin(t * 2) * dep(t) : 0)];
    }, cligne: cligne,
    etapes: [
      { dit: 'Fais un grand rond pour le soleil.', cibles: [{ p: E(500, 380, 158, 158), nom: 'rond', fond: 'A', z: 1 }] },
      { dit: 'Dessine les rayons : des traits bien droits.', aide: 'Un trait tout droit, du soleil vers le ciel.', fait: 'Comme il brille !', cibles: [0, 1, 2, 3, 4, 5, 6, 7].map(function (i) { var a = i * PI / 4 - PI / 2; return { p: L(500 + 200 * cos(a), 380 + 200 * sin(a), 500 + 315 * cos(a), 380 + 315 * sin(a)), nom: 'rayon', encre: '#e8871e', ep: 20 }; }) },
      { dit: 'Pose deux points : ce sont les yeux.', cibles: [{ pt: [445, 345], r: 17, nom: 'oeil', oeil: true, z: 2 }, { pt: [555, 345], r: 17, nom: 'oeil', oeil: true, z: 2 }] },
      { dit: 'Et un grand sourire !', aide: 'Descends, puis remonte : comme un petit bol.', cibles: [{ p: C([[425, 420], [460, 460], [500, 472], [540, 460], [575, 420]]), nom: 'face', z: 2 }] }
    ]
  });

  function houle(x, t, k) { return 10 * sin(t * 1.8 + x * 0.008 + k) * dep(t); }
  quatre.push({
    id: 'mer', titre: 'La mer', nom: 'ta mer', intro: 'La vague monte et descend !',
    savoir: 'Une vague monte et descend tout en rond, sans pointe.', anime: 'Le bateau vogue !',
    teintes: { A: ['#ef5b4c', '#ffc83d', '#8e63d6', '#2f9e6e'] },
    decor: function (c, t) { K.ciel(c, '#9fd8f5', '#fdf6e3', 520); K.rond(c, 160, 130, 58, '#ffd75e'); K.nuage(c, 640 + 20 * sin(t * 0.4), 100, 0.9); K.nuage(c, 330 - 15 * sin(t * 0.4), 170, 0.6); K.trait(c, [[790, 260], [812, 246], [834, 260]], '#6d7fa8', 6); K.trait(c, [[850, 215], [868, 203], [886, 215]], '#6d7fa8', 6); },
    bouge: function (x, y, t, n) {
      if (n === 'v1') return [x, y + houle(x, t, 0)]; if (n === 'v2') return [x, y + houle(x, t, 2)];
      var q = rot(x, y, 500, 470, 0.07 * sin(t * 1.8 + 3) * dep(t)); return [q[0] + 60 * sin(t * 0.6), q[1] + houle(500, t, 0)];
    },
    etapes: [
      { dit: 'Fais une grande vague, d’un bord à l’autre.', aide: 'Monte, descends, monte, descends… sans lever le doigt.', cibles: [{ p: V(40, 960, 520, 32, 3), nom: 'v1', fond: '#4fb3e3', bas: true, z: 2 }] },
      { dit: 'Encore une vague, plus bas.', aide: 'Monte, descends, monte, descends…', cibles: [{ p: V(40, 960, 655, 32, 4), nom: 'v2', fond: '#2b86c9', bas: true, z: 3 }] },
      { dit: 'Voilà le bateau. Fais la coque : elle descend et elle remonte.', aide: 'Comme un grand bol.', cibles: [{ p: ferme(G([[320, 425], [680, 425]]).reverse().concat(C([[320, 425], [355, 500], [430, 540], [570, 540], [645, 500], [680, 425]]))), nom: 'coque', fond: '#a5673f', z: 1 }] },
      { dit: 'Le mât : un trait tout droit.', cibles: [{ p: L(500, 425, 500, 145), nom: 'mat', z: 0 }] },
      { dit: 'La voile : trois traits, trois pointes. C’est un triangle !', aide: 'Va d’une pointe à l’autre, tout droit.', cibles: [{ p: G([[520, 165], [690, 385], [520, 385]], true), nom: 'voile', fond: 'A', z: 1 }] }
    ]
  });

  var piquants = (function () { var p = [], i, n = 9, a, r; for (i = 0; i <= 2 * n; i++) { a = (172 + i / (2 * n) * 158) * PI / 180; r = i % 2 ? 1.17 : 0.9; p.push([430 + 255 * r * cos(a), 480 + 215 * r * sin(a)]); } return p; })();
  quatre.push({
    id: 'herisson', titre: 'Le hérisson', nom: 'ton hérisson', intro: 'Ça pique ! Dessinons des pointes.',
    savoir: 'Un zigzag fait des pointes. Une vague est toute ronde.', anime: 'Le hérisson se promène !',
    teintes: { A: ['#8d5a3b', '#6b6f8f', '#c0643a', '#4c8a68'] },
    decor: function (c, t) { K.ciel(c, '#ffe9c4', '#fff8e8'); [[90, 1.7], [905, 1.9], [780, 1.3], [230, 1.2]].forEach(function (q, i) { K.sapin(c, q[0], 560, q[1] * 1.6, ['#8fbf8a', '#7fb182', '#a5cc9c', '#a5cc9c'][i]); }); K.colline(c, 580, 16, 2, '#d9b06a'); [[80, 700, 1], [350, 750, 2], [640, 745, 3], [890, 690, 4]].forEach(function (q, i) { c.save(); c.translate(q[0], q[1]); c.rotate(q[2]); K.rond(c, 0, 0, 24, i % 2 ? '#e8763c' : '#d9512f', 11); c.restore(); }); K.rond(c, 500, 655, 280, 'rgba(43,33,64,.12)', 16); },
    bouge: function (x, y, t, n) { var h = Math.abs(sin(t * 4)) * 12 * dep(t), dx = 70 * sin(t * 0.8); if (n === 'p1' || n === 'p2') return [x + dx + 18 * sin(t * 4 + (n === 'p1' ? 0 : PI)) * dep(t), y - 8 * Math.max(0, cos(t * 4 + (n === 'p1' ? 0 : PI))) * dep(t)]; if (n === 'dos') { var d = Math.hypot(x - 430, y - 480) / 250; return [x + dx + (d > 0.95 ? 5 * sin(t * 9 + x) : 0) * dep(t), y - h]; } return [x + dx, y - h]; },
    etapes: [
      { dit: 'D’abord son ventre : un rond tout allongé.', cibles: [{ p: E(450, 500, 225, 135), nom: 'corps', fond: '#f3d9b1', z: 1 }] },
      { dit: 'Son museau pointu.', aide: 'Va jusqu’à la pointe, puis reviens.', cibles: [{ p: C([[640, 425], [720, 455], [812, 520]]).concat(C([[812, 520], [730, 565], [630, 580]])), nom: 'tete', fond: '#f3d9b1', z: 0 }] },
      { dit: 'Et maintenant les piquants : monte, descends, monte, descends !', aide: 'Fais des pointes : en haut, en bas, en haut, en bas.', fait: 'Aïe, ça pique ! C’est un zigzag.', cibles: [{ p: G(piquants), nom: 'dos', fond: 'A', z: 2 }] },
      { dit: 'Un point pour l’œil, un point pour le nez.', cibles: [{ pt: [705, 495], r: 13, nom: 'tete', z: 3 }, { pt: [815, 520], r: 20, nom: 'tete', z: 3 }] },
      { dit: 'Deux petites pattes : deux traits.', cibles: [{ p: L(355, 618, 355, 668), nom: 'p1', z: 0, ep: 24 }, { p: L(560, 618, 560, 668), nom: 'p2', z: 0, ep: 24 }] }
    ]
  });

  quatre.push({
    id: 'poisson', titre: 'Le poisson', nom: 'ton poisson', intro: 'Un ovale, un triangle… un poisson !',
    savoir: 'Un ovale, c’est comme un rond allongé. Le corps du poisson est un ovale.', anime: 'Ton poisson nage !',
    teintes: { A: ['#ff8f3d', '#ef5b8c', '#ffc83d', '#7d6be0', '#3fb68b'], B: ['#ffd24d', '#49b6e8', '#ef5b4c', '#9ad14b'] },
    decor: function (c, t) {
      K.ciel(c, '#7fd3ea', '#2f8fc4'); c.fillStyle = 'rgba(255,255,255,.13)'; [120, 420, 720].forEach(function (x) { c.beginPath(); c.moveTo(x, -10); c.lineTo(x + 90, -10); c.lineTo(x - 60, 820); c.lineTo(x - 260, 820); c.fill(); });
      K.colline(c, 715, 14, 1, '#f2dba4', 1.5); [[70, 170, '#2f9e6e'], [130, 120, '#46b684'], [900, 210, '#2f9e6e'], [955, 130, '#46b684']].forEach(function (q, i) { var p = [], j; for (j = 0; j <= 10; j++) p.push([q[0] + 14 * sin(j * 0.9 + i + t * 1.4), 740 - q[1] * j / 10]); K.trait(c, p, q[2], 20); });
      K.poly(c, [[210, 770], [235, 715], [265, 705], [300, 730], [310, 772]], '#8fa0b8'); K.rond(c, 720, 756, 34, '#f59a8b', 15); [0, 1, 2, 3, 4, 5].forEach(function (i) { var y = 800 - ((t * 70 + i * 137 + 60) % 840); K.rond(c, 180 + i * 140 + 10 * sin(t * 2 + i), y, 8 + (i * 5) % 11, 'rgba(255,255,255,.45)'); });
    },
    bouge: function (x, y, t) { var o = (t * 120 + 900) % 1800 - 900, a = Math.max(0, (700 - x) / 600); return [x + o + 0.15 * a * a * 60 * sin(t * 6) * dep(t), y + a * a * 46 * sin(t * 6 - x * 0.009) * dep(t) + 22 * sin(t * 1.3) * dep(t)]; }, cligne: cligne,
    etapes: [
      { dit: 'Le corps : un rond allongé. On dit un ovale.', cibles: [{ p: E(485, 400, 225, 150), nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'La queue : un triangle, avec trois pointes.', aide: 'Tout droit d’une pointe à l’autre.', cibles: [{ p: G([[285, 400], [115, 285], [115, 515]], true), nom: 'queue', fond: 'B', z: 0 }] },
      { dit: 'Un petit pont sur le dos : c’est la nageoire.', aide: 'Monte, puis redescends, comme un pont.', cibles: [{ p: C([[370, 275], [405, 195], [490, 165], [560, 195], [590, 270]]), nom: 'dos', fond: 'B', z: 0 }] },
      { dit: 'Un rond pour l’œil, puis un point dedans.', cibles: [{ p: E(600, 355, 40, 40), nom: 'oeil', fond: '#ffffff', z: 2, ep: 10 }, { pt: [608, 357], r: 17, nom: 'oeil', oeil: true, z: 3 }] },
      { dit: 'Des écailles : trois petits ponts couchés.', aide: 'Descends en faisant un petit ventre.', guide: 'reperes', cibles: [330, 410, 490].map(function (x) { return { p: C([[x, 340], [x + 36, 370], [x + 42, 400], [x + 36, 430], [x, 460]]), nom: 'ecaille', encre: 'A-', z: 2 }; }) },
      { dit: 'Et son sourire !', cibles: [{ p: C([[690, 430], [665, 462], [622, 468]]), nom: 'bouche', z: 3 }] }
    ]
  });

  quatre.push({
    id: 'chat', titre: 'Le chat', nom: 'ton chat', intro: 'Un rond et deux oreilles pointues !',
    savoir: 'La tête du chat : un rond, et deux oreilles pointues.', anime: 'Miaou !',
    teintes: { A: ['#f29a4a', '#8d93a8', '#5a4a63', '#f7dfb8', '#c98a5a'] },
    decor: function (c, t) { c.fillStyle = '#fbe3c0'; c.fillRect(-10, -10, 1020, 820); c.fillStyle = '#f7d7a8'; for (var x = 0; x < 1000; x += 100) c.fillRect(x, -10, 50, 660); K.boite(c, 690, 90, 230, 250, 16, '#ffffff'); K.boite(c, 706, 106, 198, 218, 8, '#a8dbf3'); K.rond(c, 850, 165, 28, '#ffe07a'); K.boite(c, 798, 106, 12, 218, 0, '#ffffff'); c.fillStyle = '#d79a63'; c.fillRect(-10, 650, 1020, 160); K.rond(c, 500, 725, 340, '#e9675b', 60); K.rond(c, 500, 720, 290, '#f58b7c', 46); c.save(); c.translate(130 + 20 * sin(t * 2) * dep(t), 690); c.rotate(t ? 0.4 * sin(t * 2) : 0); K.rond(c, 0, 0, 46, '#49b6e8'); K.trait(c, [[-36, -16], [0, 6], [38, -10]], '#2b86c9', 5); K.trait(c, [[-30, 18], [2, 26], [36, 12]], '#2b86c9', 5); c.restore(); },
    bouge: function (x, y, t, n) { if (n === 'queue') { var h = Math.max(0, (x - 620) / 200); return [x + 26 * h * sin(t * 2.4) * dep(t), y + 14 * h * cos(t * 2.4) * dep(t)]; } if (n === 'corps') return [500 + (x - 500) * (1 + 0.018 * sin(t * 2)), y]; var q = rot(x, y, 500, 480, 0.055 * sin(t * 1.4) * dep(t)); if (n === 'oreille') q[1] += 4 * sin(t * 7) * (sin(t * 1.1) > 0.6 ? 1 : 0); return q; }, cligne: cligne,
    etapes: [
      { dit: 'La tête : un grand rond.', cibles: [{ p: E(500, 330, 180, 158), nom: 'tete', fond: 'A', z: 3 }] },
      { dit: 'Deux oreilles pointues : monte, puis descends.', aide: 'Monte jusqu’à la pointe, puis redescends.', cibles: [{ p: G([[338, 268], [352, 105], [462, 180]]), nom: 'oreille', fond: 'A', z: 2 }, { p: G([[662, 268], [648, 105], [538, 180]]), nom: 'oreille', fond: 'A', z: 2 }] },
      { dit: 'Deux points pour les yeux, et un pour le nez.', cibles: [{ pt: [430, 315], r: 20, nom: 'tete', oeil: true, z: 4 }, { pt: [570, 315], r: 20, nom: 'tete', oeil: true, z: 4 }, { pt: [500, 372], r: 16, encre: '#e8617c', nom: 'tete', z: 4 }] },
      { dit: 'Les moustaches : deux traits de chaque côté.', aide: 'Un trait tout droit, vers le côté.', cibles: [L(400, 380, 270, 355), L(400, 408, 275, 432), L(600, 380, 730, 355), L(600, 408, 725, 432)].map(function (p) { return { p: p, nom: 'tete', z: 4, ep: 8 }; }) },
      { dit: 'Son corps : un grand pont, sous la tête.', aide: 'Monte vers la tête, puis redescends de l’autre côté.', cibles: [{ p: C([[360, 715], [352, 620], [400, 500], [500, 465], [600, 500], [648, 620], [640, 715]]), nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'Et sa queue, comme une vague.', cibles: [{ p: C([[645, 690], [735, 680], [765, 600], [810, 530], [880, 520]]), nom: 'queue', encre: 'A-', ep: 30, z: 0 }] }
    ]
  });

  quatre.push({
    id: 'maison', titre: 'La maison', nom: 'ta maison', intro: 'Un carré, un triangle : une maison !',
    savoir: 'Le carré a quatre côtés. Le triangle en a trois.', anime: 'La nuit tombe, la lumière s’allume !',
    teintes: { A: ['#e2574c', '#4d7fd6', '#5aa469', '#8e63d6'], B: ['#fff0cf', '#ffd9d2', '#d8ecff', '#e4f3cf'] },
    nuit: function (t) { return Math.max(0, Math.min(1, (0.5 - 0.5 * cos(t * 0.7)) * 1.3)); },
    decor: function (c, t) { var n = this.nuit(t); K.ciel(c, K.mele('#a9dcf6', '#1d2350', n), K.mele('#f0faff', '#5a5296', n)); if (n > 0.3) { c.globalAlpha = (n - 0.3) / 0.7; [[90, 90], [250, 190], [420, 70], [900, 230], [640, 110], [60, 330], [960, 90]].forEach(function (q, i) { K.rond(c, q[0], q[1], 4 + i % 3, '#fff6c9'); }); c.globalAlpha = 1; } K.rond(c, 830, 140 , 56, K.mele('#ffd75e', '#fdf6d8', n)); K.nuage(c, 130 + 12 * sin(t * 0.4), 150, 0.9, 0.9 - 0.6 * n); K.colline(c, 690, 12, 0.4, K.mele('#a9d98a', '#3f6b63', n)); K.sapin(c, 150, 720, 2.6, K.mele('#5fae74', '#27504f', n)); K.sapin(c, 880, 730, 2.2, K.mele('#5fae74', '#27504f', n)); },
    devant: function (c, t, J, o) { if (o.t === undefined) return; var n = this.nuit(t); if (n < 0.4) return; var p = J.de('fen'); if (!p.length) return; var b = T.boite(p); c.globalAlpha = Math.min(0.8, (n - 0.4) * 1.6); c.beginPath(); P.trace(c, p); c.closePath(); c.fillStyle = '#ffdf6b'; c.fill(); var g = c.createRadialGradient(b.cx, b.cy, 10, b.cx, b.cy, 150); g.addColorStop(0, 'rgba(255,226,110,.95)'); g.addColorStop(0.35, 'rgba(255,214,90,.55)'); g.addColorStop(1, 'rgba(255,214,90,0)'); c.fillStyle = g; c.fillRect(b.cx - 150, b.cy - 150, 300, 300); },
    bouge: function (x, y, t, n) { if (n !== 'fumee') return [x, y]; var h = Math.max(0, (215 - y) / 170); return [x + 24 * h * sin(t * 2 - y * 0.03) * dep(t), y - 8 * h * (1 - cos(t * 2))]; },
    etapes: [
      { dit: 'Les murs : un grand carré.', aide: 'Quatre traits : descends, va au bout, remonte, reviens.', cibles: [{ p: G([[345, 395], [345, 715], [665, 715], [665, 395]], true), nom: 'mur', fond: 'B', z: 1 }] },
      { dit: 'Le toit : un triangle !', aide: 'Monte à la pointe, redescends, et reviens tout droit.', cibles: [{ p: G([[290, 400], [505, 195], [720, 400]], true), nom: 'toit', fond: 'A', z: 2 }] },
      { dit: 'La porte : elle est plus haute que large.', cibles: [{ p: G([[380, 712], [380, 555], [470, 555], [470, 712]]), nom: 'porte', fond: '#b0713f', z: 3 }] },
      { dit: 'La fenêtre : un petit carré.', cibles: [{ p: G([[530, 500], [530, 600], [630, 600], [630, 500]], true), nom: 'fen', fond: '#bfe4f7', z: 3 }] },
      { dit: 'Une croix dans la fenêtre : deux traits.', cibles: [{ p: L(580, 505, 580, 596), nom: 'croix', z: 4, ep: 9 }, { p: L(534, 550, 626, 550), nom: 'croix', z: 4, ep: 9 }] },
      { dit: 'La cheminée, et la fumée en vague.', cibles: [{ p: G([[590, 290], [590, 215], [645, 215], [645, 330]]), nom: 'chem', fond: 'A-', z: 1 }, { p: C([[617, 195], [590, 165], [635, 130], [605, 90], [650, 50]]), nom: 'fumee', encre: '#9aa3b8', ep: 22, z: 0 }] }
    ]
  });

  function rayons(c, x, y, r, a) { for (var i = 0; i < 3; i++) { var b = a + i * PI / 3; K.trait(c, [[x - r * cos(b), y - r * sin(b)], [x + r * cos(b), y + r * sin(b)]], '#8d93a8', 8); } }
  function route(c, t, v, y) { K.boite(c, -20, y, 1040, 840 - y, 0, '#777c93'); K.boite(c, -20, y, 1040, 12, 0, '#5c6078'); for (var i = -1; i < 6; i++) K.boite(c, i * 220 + 60 - (t * v) % 220, y + 72, 110, 14, 6, '#fdf3d0'); }
  function defile(x, t, v) { return ((x + 200 - t * v) % 1400 + 1400) % 1400 - 200; }
  quatre.push({
    id: 'voiture', titre: 'La voiture', nom: 'ta voiture', intro: 'Tut, tut ! Dessinons une voiture.',
    savoir: 'Une roue est un rond. Les roues sont posées sur la route, toutes à la même hauteur.', anime: 'En route !',
    teintes: { A: ['#ef5b4c', '#3f8fdc', '#ffc83d', '#4cae72', '#a26be0'] },
    decor: function (c, t) { K.ciel(c, '#bfe6fb', '#fdf8ea', 640); K.rond(c, 850, 110, 54, '#ffd75e'); K.nuage(c, defile(120, t, 30), 120, 1); K.nuage(c, defile(620, t, 30), 90, 0.8); K.colline(c, 560, 26, 0.6, '#b9e08f', 1.5); [[60, 2.6], [420, 2.1], [930, 2.8], [1160, 2.2]].forEach(function (q) { K.sapin(c, defile(q[0], t, 170), 640, q[1], '#6fb77c'); }); route(c, t, 420, 655); K.rond(c, 500, 664, 330, 'rgba(43,33,64,.22)', 12); if (t > 0) [0, 1, 2].forEach(function (i) { var u = (t * 1.3 + i / 3) % 1; K.rond(c, 165 - 130 * u, 570 - 46 * u, 9 + 20 * u, 'rgba(255,255,255,' + (0.8 * (1 - u) * dep(t)).toFixed(2) + ')'); }); },
    bouge: function (x, y, t, n) { return n === 'r1' || n === 'r2' ? [x, y] : [x, y - 7 * Math.abs(sin(t * 7)) * dep(t)]; },
    devant: function (c, t, J, o) { if (o.t === undefined) return; ['r1', 'r2'].forEach(function (n) { var p = J.de(n); if (p.length) { var b = T.boite(p); rayons(c, b.cx, b.cy, b.l * 0.3, t * 6); } }); },
    etapes: [
      { dit: 'Le bas de la voiture : un rectangle, plus large que haut.', aide: 'Quatre traits : descends, va au bout, remonte, reviens.', cibles: [{ p: G([[180, 415], [180, 585], [820, 585], [820, 415]], true), nom: 'bas', fond: 'A', z: 1 }] },
      { dit: 'Le toit : un grand pont par-dessus.', aide: 'Monte, avance, puis redescends.', cibles: [{ p: C([[305, 412], [345, 300], [430, 245], [570, 245], [655, 300], [695, 412]]), nom: 'toit', fond: 'A', z: 0 }] },
      { dit: 'Deux roues : deux ronds, posés sur la route.', aide: 'Le rond descend jusqu’à la route.', cibles: [{ p: E(325, 583, 74, 74), nom: 'r1', fond: '#565a70', z: 3 }, { p: E(675, 583, 74, 74), nom: 'r2', fond: '#565a70', z: 3 }] },
      { dit: 'Une fenêtre dans le toit : un carré.', cibles: [{ p: G([[445, 290], [445, 400], [555, 400], [555, 290]], true), nom: 'fen', fond: '#cdeefb', z: 2 }] },
      { dit: 'Le phare : un point, tout devant. Et la poignée : un petit trait.', cibles: [{ pt: [780, 470], r: 22, encre: '#fff1a8', nom: 'bas', z: 4 }, { p: L(470, 470, 540, 470), nom: 'bas', z: 4 }] }
    ]
  });

  quatre.push({
    id: 'bonhomme', titre: 'Le bonhomme', nom: 'ton bonhomme', intro: 'De la tête aux pieds !',
    savoir: 'Les bras partent des épaules, en haut du corps, juste sous la tête.', anime: 'Il te dit bonjour !',
    teintes: { A: ['#ef5b4c', '#3f8fdc', '#ffc83d', '#4cae72', '#a26be0'], P: ['#f4cba6', '#dca072', '#b0714a', '#74472e', '#ffe1c9'] },
    decor: function (c, t) { K.ciel(c, '#bfe6fb', '#fdf8ea'); K.nuage(c, 130 + 10 * sin(t * 0.4), 130, 1); K.nuage(c, 790 - 10 * sin(t * 0.4), 190, 0.8); pre(c, 670, t, '#b4dd8d'); K.fleur(c, 130, 760, 1.5, '#ef7fa8', t); K.fleur(c, 230, 740, 1.2, '#ff9d3b', t); K.fleur(c, 850, 755, 1.5, '#a37be8', t); K.rond(c, 500, 748, 130, 'rgba(43,33,64,.14)', 13); },
    bouge: function (x, y, t, n) { var s = -26 * Math.abs(sin(t * 3)) * dep(t); if (n === 'brasd') { var q = rot(x, y, 590, 372, (-0.75 + 0.35 * sin(t * 8)) * dep(t)); return [q[0], q[1] + s]; } if (n === 'tete') { var r = rot(x, y, 500, 320, 0.06 * sin(t * 3) * dep(t)); return [r[0], r[1] + s]; } return [x, y + s]; }, cligne: cligne,
    etapes: [
      { dit: 'La tête : un rond.', cibles: [{ p: E(500, 205, 104, 108), nom: 'tete', fond: 'P', z: 3 }] },
      { dit: 'Le corps : un ovale, juste sous la tête.', cibles: [{ p: E(500, 440, 105, 128), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'Deux bras. Ils partent du haut du corps !', aide: 'Pars du corps, juste sous la tête.', cibles: [{ p: L(412, 375, 275, 460), nom: 'brasg', encre: 'P', z: 1, ep: 30 }, { p: L(588, 375, 725, 460), nom: 'brasd', encre: 'P', z: 1, ep: 30 }] },
      { dit: 'Deux jambes : elles descendent jusqu’à l’herbe.', cibles: [{ p: L(455, 560, 440, 735), nom: 'jambe', encre: '#46527e', z: 1, ep: 40 }, { p: L(545, 560, 560, 735), nom: 'jambe', encre: '#46527e', z: 1, ep: 40 }] },
      { dit: 'Les deux yeux, puis le sourire.', cibles: [{ pt: [462, 198], r: 14, nom: 'tete', oeil: true, z: 4 }, { pt: [538, 198], r: 14, nom: 'tete', oeil: true, z: 4 }, { p: C([[452, 246], [478, 270], [522, 270], [548, 246]]), nom: 'tete', z: 4, ep: 10 }] },
      { dit: 'Ses cheveux : un zigzag !', aide: 'Fais des pointes : en haut, en bas, en haut, en bas.', cibles: [{ p: G([[398, 165], [420, 75], [452, 130], [480, 55], [508, 125], [540, 58], [560, 132], [592, 82], [604, 165]]), nom: 'tete', fond: '#7a4a30', z: 2.5 }] }
    ]
  });

  // les chenilles à motifs : on lit la ligne depuis le début, puis on continue
  var SEG = 6, segX = function (i) { return 105 + i * 133; }, ligY = [165, 400, 635], SUITES = [['rond', 'trait', 'rond', 'trait', 'rond', 'trait'], ['rond', 'rond', 'trait', 'rond', 'rond', 'trait'], ['rond', 'trait', 'vague', 'rond', 'trait', 'vague']], CHC = [['#9ad14b', '#7dbb3a'], ['#ffc83d', '#eba926'], ['#f59ac0', '#e47aa8']];
  function rampe(l, x, t) { return -20 * Math.max(0, sin(t * 3 - x * 0.012 + l)) * dep(t); }
  function motif(cl, x, y) { return cl === 'rond' ? E(x, y, 34, 34) : cl === 'trait' ? L(x, y - 40, x, y + 40) : V(x - 44, x + 44, y, 24, 1.5); }
  function etMotif(l, i, dit) { return { q: 'motif', classe: SUITES[l][i], ligne: l, rang: i, x: segX(i), y: ligY[l], guide: 'rien', dit: dit, cibles: [{ p: motif(SUITES[l][i], segX(i), ligY[l]), nom: 'm' + l, z: 2 }] }; }
  quatre.push({
    id: 'motifs', suites: SUITES, titre: 'Les chenilles', nom: 'tes chenilles', intro: 'Rond, trait, rond, trait… et après ?',
    savoir: 'Un motif, c’est un petit bout qui se répète toujours dans le même ordre.', anime: 'Les chenilles avancent !',
    decor: function (c, t, J, o) {
      K.ciel(c, '#e3f4d2', '#f6fbe8'); ligY.forEach(function (y, l) {
        K.boite(c, 25, y + 62, 950, 22, 11, '#c79a68'); var i;
        for (i = 0; i <= SEG; i++) { var x = segX(i) + (i === SEG ? 6 : 0), v = y + rampe(l, x, t); [-22, 22].forEach(function (d) { K.trait(c, [[x + d, v + 48], [x + d, y + 66]], K.ENCRE, 9); }); K.rond(c, x, v, i === SEG ? 74 : 69, K.ENCRE); K.rond(c, x, v, i === SEG ? 66 : 61, CHC[l][i % 2]); if (i < SEG) K.rond(c, x, v, 50, 'rgba(255,255,255,.55)'); }
        var hx = segX(SEG) + 6, hy = y + rampe(l, hx, t); K.oeil(c, hx - 20, hy - 14, 17, 5, 2); K.oeil(c, hx + 24, hy - 14, 17, 5, 2); K.trait(c, C([[hx - 18, hy + 24], [hx + 4, hy + 38], [hx + 26, hy + 24]]), K.ENCRE, 7); [-1, 1].forEach(function (d) { K.trait(c, [[hx + d * 24, hy - 66], [hx + d * 34, hy - 96]], K.ENCRE, 7); K.rond(c, hx + d * 34, hy - 98, 9, '#ef5b4c'); });
        SUITES[l].forEach(function (cl, k) { if (k < 4) K.trait(c, motif(cl, segX(k), y).map(function (q) { return [q[0], q[1] + rampe(l, segX(k), t)]; }), K.ENCRE, 12); });
      });
    },
    bouge: function (x, y, t, n, p) { var l = +n[1]; return [x, y + rampe(l, T.boite(p.s[0]).cx, t)]; },
    etapes: [
      etMotif(0, 4, 'Rond, trait, rond, trait… Dessine la suite dans la case qui brille.'), etMotif(0, 5, 'Et après le rond ?'),
      etMotif(1, 4, 'Rond, rond, trait. Rond… Et après ?'), etMotif(1, 5, 'Rond, rond… Et maintenant ?'),
      etMotif(2, 4, 'Rond, trait, vague. Rond… Et après ?'), etMotif(2, 5, 'Rond, trait… Et pour finir ?')
    ]
  });

  quatre.push({
    id: 'manque', titre: 'Il manque quoi ?', nom: 'ton jardin', intro: 'Des morceaux ont disparu !',
    savoir: 'Avant de dessiner, on regarde bien. C’est comme ça qu’on voit ce qui manque.', anime: 'L’escargot repart !',
    teintes: { A: ['#c98a5a', '#ef7fa8', '#7fb6e8', '#ffc83d'] },
    decor: function (c, t, J, o) {
      K.ciel(c, '#c5eaf9', '#fbfdf0'); K.nuage(c, 640 + 14 * sin(t * 0.4), 110, 1); K.boite(c, 398, 250, 84, 440, 20, '#a5714b'); [[440, 170, 135], [330, 210, 90], [555, 205, 95], [440, 90, 100]].forEach(function (q) { K.rond(c, q[0], q[1], q[2], '#7cc470'); }); [[380, 130], [500, 90], [540, 220], [330, 230]].forEach(function (q) { K.rond(c, q[0], q[1], 16, '#ef5b4c'); });
      pre(c, 660, t); K.trait(c, [[280, 270], [280, 712]], '#8a5a3c', 16); K.trait(c, [[372, 270], [372, 712]], '#8a5a3c', 16); [300, 500, 680].forEach(function (y) { K.trait(c, [[280, y], [372, y]], '#8a5a3c', 13); });
      c.save(); var b = 5 * sin(t * 1.5) * dep(t); [0, 1, 2, 3, 4, 5, 6].forEach(function (i) { K.rond(c, 130 + b + 46 * cos(i * 0.8976), 390 + 46 * sin(i * 0.8976), 33, K.ENCRE); }); [0, 1, 2, 3, 4, 5, 6].forEach(function (i) { K.rond(c, 130 + b + 46 * cos(i * 0.8976), 390 + 46 * sin(i * 0.8976), 26, '#ef7fa8'); }); K.rond(c, 130 + b, 390, 32, '#ffd24d'); c.restore();
      var y0 = 700; [-34, 0, 34].forEach(function (d) { K.trait(c, [[520 + d, y0 + 20], [520 + d * 1.3, y0 + 50 ]], K.ENCRE, 9); }); K.rond(c, 588, y0 - 8, 32, K.ENCRE); K.rond(c, 598, y0 - 16, 6, '#ffffff'); c.fillStyle = '#e8483c'; c.strokeStyle = K.ENCRE; c.lineWidth = 11; c.beginPath(); c.ellipse(512, y0 + 22, 82, 86, 0, PI, 2 * PI); c.closePath(); c.fill(); c.stroke();
      var dx = this.av(t); c.fillStyle = '#f2cf95'; c.strokeStyle = K.ENCRE; c.lineWidth = 11; c.lineJoin = 'round'; c.beginPath(); P.trace(c, C([[640, 726], [700, 690], [800, 680], [860, 640], [872, 560], [905, 530], [945, 556], [948, 610], [930, 680], [890, 726]]).map(function (q) { return [q[0] + dx, q[1]]; })); c.closePath(); c.fill(); c.stroke();
      [[895, 535, 880, 480], [930, 535, 945, 482]].forEach(function (q) { K.trait(c, [[q[0] + dx, q[1]], [q[2] + dx, q[3]]], K.ENCRE, 9); K.rond(c, q[2] + dx, q[3], 12, K.ENCRE); }); K.trait(c, C([[905 + dx, 610], [922 + dx, 620], [938 + dx, 608]]), K.ENCRE, 7);
    },
    av: function (t) { return 22 * (1 - cos(t * 1.4)) - 14 ; },
    bouge: function (x, y, t, n) { return n === 'coque' ? [x + 22 * (1 - cos(t * 1.4)) , y] : n === 'tige' ? [x + 5 * sin(t * 1.5) * dep(t) * Math.max(0, (690 - y) / 250), y] : [x, y]; },
    etapes: [
      { dit: 'Oh ! La fleur n’a pas de tige. Dessine-la, jusqu’à l’herbe.', guide: 'reperes', aide: 'De la fleur jusqu’à l’herbe.', cibles: [{ p: L(130, 470, 130, 715), nom: 'tige', encre: '#3f9a50', ep: 20 }] },
      { dit: 'Il manque des barreaux à l’échelle. Dessine-les !', guide: 'reperes', aide: 'D’un montant à l’autre, tout droit.', cibles: [400, 595].map(function (y) { return { p: L(284, y, 368, y), nom: 'barreau', encre: '#8a5a3c', ep: 14 }; }) },
      { dit: 'La coccinelle a perdu ses points. Pose-les sur son dos.', guide: 'reperes', cibles: [[472, 686], [512, 656], [552, 686]].map(function (q) { return { pt: q, r: 14, nom: 'coc', eclat: false }; }) },
      { dit: 'L’escargot n’a plus sa coquille ! Fais un rond qui tourne, tourne, vers le milieu.', aide: 'Commence en bas, et tourne de plus en plus petit.', fait: 'Bravo ! Ça s’appelle une spirale.', cibles: [{ p: T.spirale(748, 575, 122, 2.2), nom: 'coque', fond: 'A', poly: function (J, p) { var a = p.s.reduce(function (r, s) { return r.concat(s); }, []), b = T.boite(a); return E(b.cx, b.cy, b.l / 2, b.h / 2); }, z: 1 }] }
    ]
  });

  /* ═════════════ 7 ans ═════════════ */
  var sept = [];

  var contourHibou = ferme(C([[368, 108], [350, 190], [347, 262], [360, 335], [336, 400], [327, 480], [345, 585], [405, 662], [500, 692], [595, 662], [655, 585], [673, 480], [664, 400], [640, 335], [653, 262], [650, 190], [632, 108]]).concat(C([[632, 108], [565, 145], [500, 136], [435, 145], [368, 108]]).slice(1)));
  sept.push({
    id: 'hibou', titre: 'Le hibou', nom: 'ton hibou', intro: 'Des grandes formes aux petits détails.',
    savoir: 'On commence par les grandes formes, en traits légers. Les détails viennent à la fin.', anime: 'Hou, hou ! Le hibou se réveille.',
    teintes: { A: ['#a8764e', '#7f86ad', '#d08a4a', '#5f8f7b'], B: ['#ffc83d', '#ff9d3b', '#8fd14f'] },
    decor: function (c, t) { K.ciel(c, '#2c3468', '#7a6fb0'); [[80, 80], [210, 190], [310, 60], [700, 70], [930, 260], [60, 400], [800, 420], [900, 520]].forEach(function (q, i) { K.rond(c, q[0], q[1], (4 + i % 3) * (1 + 0.3 * sin(t * 2 + i)), '#fff3c4'); }); K.rond(c, 830, 150, 78, '#fdf1c7'); K.rond(c, 806, 132, 14, '#eedfa8'); K.rond(c, 852, 172, 20, '#eedfa8'); K.colline(c, 730, 24, 1, '#3a3d6e'); K.trait(c, C([[-30, 705], [250, 690], [600, 700], [1030, 660]]), '#5d4034', 44); K.trait(c, [[840, 672], [920, 600]], '#5d4034', 18); [[925, 590, 0.6], [895, 612, -0.6], [120, 668, -0.4]].forEach(function (q) { c.save(); c.translate(q[0], q[1]); c.rotate(q[2]); K.rond(c, 0, 0, 34, '#5c9a6a', 14); c.restore(); }); },
    bouge: function (x, y, t, n) { if (n === 'aileg' || n === 'ailed') { var g = n === 'aileg' ? -1 : 1, q = rot(x, y, 500 + g * 150, 400, -g * 0.22 * Math.max(0, sin(t * 5)) * (sin(t * 0.9) > 0 ? 1 : 0)); return q; } var h = Math.max(0, (690 - y) / 560); return [x + 16 * h * sin(t * 1.2) * dep(t) * (n === 'pup' ? 1.6 : 1), y + (n === 'patte' ? 0 : -4 * h * sin(t * 2.4))]; }, cligne: cligne,
    etapes: [
      { dit: 'Commence par le corps : un grand ovale debout, en trait léger.', cibles: [{ p: E(500, 475, 172, 215), nom: 'c1', cons: true, z: 9 }] },
      { dit: 'La tête : un ovale couché, qui déborde un peu sur le corps.', cibles: [{ p: E(500, 245, 152, 112), nom: 'c2', cons: true, z: 9 }] },
      { dit: 'Maintenant, le vrai contour : fais le tour des deux formes, avec deux aigrettes pointues.', aide: 'Suis le bord des grandes formes, et fais une pointe en haut de chaque côté.', fait: 'Les grandes formes t’ont aidé à ne pas te perdre.', cibles: [{ p: contourHibou, nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'Les détails, maintenant. Deux grands ronds pour les yeux.', cibles: [{ p: E(432, 245, 58, 58), nom: 'tete', fond: '#fffdf7', z: 2 }, { p: E(568, 245, 58, 58), nom: 'tete', fond: '#fffdf7', z: 2 }] },
      { dit: 'Deux points noirs, et le bec : un petit triangle, la pointe en bas.', cibles: [{ pt: [440, 250], r: 26, nom: 'pup', oeil: true, z: 3 }, { pt: [560, 250], r: 26, nom: 'pup', oeil: true, z: 3 }, { p: G([[476, 288], [524, 288], [500, 338]], true), nom: 'tete', fond: 'B', z: 3 }] },
      { dit: 'Les ailes : une courbe de chaque côté, de l’épaule vers le bas.', cibles: [{ p: C([[352, 385], [402, 440], [415, 530], [385, 625]]), nom: 'aileg', fond: 'A-', poly: function (J, p) { return T.assemble(p.s).concat([[352, 590], [330, 500], [338, 410]]); }, z: 2 }, { p: C([[648, 385], [598, 440], [585, 530], [615, 625]]), nom: 'ailed', fond: 'A-', poly: function (J, p) { return T.assemble(p.s).concat([[648, 590], [670, 500], [662, 410]]); }, z: 2 }] },
      { dit: 'Les plumes du ventre : des petites courbes en forme de U.', guide: 'reperes', cibles: [[455, 430], [545, 430], [500, 495], [455, 560], [545, 560]].map(function (q) { return { p: C([[q[0] - 30, q[1] - 14], [q[0] - 18, q[1] + 16], [q[0] + 18, q[1] + 16], [q[0] + 30, q[1] - 14]]), nom: 'plume', encre: 'A-', z: 2, ep: 9 }; }) },
      { dit: 'Et les pattes qui serrent la branche : deux traits courts.', cibles: [{ p: L(445, 675, 445, 722), nom: 'patte', encre: 'B', ep: 24, z: 3 }, { p: L(555, 675, 555, 722), nom: 'patte', encre: 'B', ep: 24, z: 3 }] }
    ]
  });

  function suite(l) { return l.reduce(function (r, p) { return r.concat(r.length ? C(p).slice(1) : C(p)); }, []); }   // des courbes mises bout à bout, avec des pointes entre elles
  // referme un trait en suivant, par le plus court, le contour déjà dessiné par l'enfant
  function borde(J, n, p) { var q = J.de(n), N = q.length, a, b, d, pas, r = [], i; if (N < 3 || p.length < 2) return p; a = T.plusPres(p[p.length - 1], q).i; b = T.plusPres(p[0], q).i; d = (b - a + N) % N; pas = d <= N - d ? 1 : -1; for (i = Math.min(d, N - d); i >= 0; i--, a = (a + pas + N) % N) r.push(q[a]); return p.concat(r); }
  function tousBords(n) { return function (J, p) { return borde(J, n, T.assemble(p.s)); }; }
  var TETER = ferme(suite([[[300, 320], [312, 220], [335, 90]], [[335, 90], [395, 130], [430, 178]], [[430, 178], [480, 170], [530, 178]], [[530, 178], [565, 130], [625, 90]], [[625, 90], [648, 220], [660, 320]], [[660, 320], [585, 385], [480, 428]], [[480, 428], [375, 385], [300, 320]]]));
  sept.push({
    id: 'renard', titre: 'Le renard', nom: 'ton renard', intro: 'Les mêmes grandes formes, un autre animal.',
    savoir: 'Avec les mêmes grandes formes, on dessine beaucoup d’animaux. Ce sont les oreilles, le museau et la queue qui changent.', anime: 'Le renard t’écoute !',
    teintes: { A: ['#ee7f35', '#c9593a', '#8f96ab', '#f0b04a'] },
    decor: function (c, t) { K.ciel(c, '#fbe3b8', '#fff6e2'); [[70, 3.6], [240, 2.8], [900, 3.8], [740, 2.6]].forEach(function (q, i) { K.sapin(c, q[0], 600, q[1], ['#d89a4a', '#e2b05c', '#cf8640', '#e6bb6c'][i]); }); K.colline(c, 620, 16, 1, '#b9b765'); [0, 1, 2, 3, 4, 5].forEach(function (i) { var y = (120 + i * 190 + t * 60) % 900 - 40, x = 80 + i * 170 + 30 * sin(t * 1.5 + i); c.save(); c.translate(x, y); c.rotate(t * 1.2 + i); K.rond(c, 0, 0, 16, i % 2 ? '#e8763c' : '#d9a13c', 7); c.restore(); }); K.rond(c, 540, 722, 240, 'rgba(43,33,64,.16)', 16); },
    bouge: function (x, y, t, n) { if (n === 'queue' || n === 'bout') { var h = Math.max(0, (x - 610) / 240); return [x + 10 * h * sin(t * 3) * dep(t), y + 34 * h * sin(t * 3) * dep(t)]; } if (n === 'tete' || n === 'museau') return rot(x, y, 480, 420, 0.09 * sin(t * 1.5) * dep(t)); return [480 + (x - 480) * (1 + 0.015 * sin(t * 2.2)), y]; }, cligne: cligne,
    etapes: [
      { dit: 'Deux grandes formes, en trait léger : un ovale couché pour la tête, un ovale debout pour le corps.', cibles: [{ p: E(480, 285, 165, 115), nom: 'c1', cons: true, z: 9 }, { p: E(480, 560, 125, 160), nom: 'c2', cons: true, z: 9 }] },
      { dit: 'Le contour de la tête : deux oreilles pointues, et un museau pointu en bas.', aide: 'Suis l’ovale. Fais une pointe à chaque oreille, et une au bout du museau.', cibles: [{ p: TETER, nom: 'tete', fond: 'A', z: 3 }] },
      { dit: 'Le contour du corps : il s’élargit vers le bas.', aide: 'Pars de sous la tête, descends, et remonte de l’autre côté.', cibles: [{ p: suite([[[405, 385], [352, 520], [342, 640], [385, 715]], [[385, 715], [480, 722], [575, 715]], [[575, 715], [618, 640], [608, 520], [555, 385]]]), nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'Sa grande queue : elle s’élève, et finit en pointe.', aide: 'Pars du bas du corps, monte jusqu’à la pointe, puis reviens.', cibles: [{ p: suite([[[600, 700], [730, 718], [845, 640], [870, 510], [810, 380]], [[810, 380], [775, 510], [715, 585], [612, 610]]]), nom: 'queue', fond: 'A', z: 0 }] },
      { dit: 'Le blanc du museau : une courbe de chaque côté, de la joue jusqu’à la pointe.', cibles: [{ p: C([[322, 335], [390, 318], [440, 350], [468, 415]]), nom: 'museau', fond: '#fffaf0', poly: tousBords('tete'), plat: true, z: 4 }, { p: C([[638, 335], [570, 318], [520, 350], [492, 415]]), nom: 'museau', fond: '#fffaf0', poly: tousBords('tete'), plat: true, z: 4 }] },
      { dit: 'Le blanc de la queue : une ligne en zigzag, d’un bord à l’autre.', guide: 'reperes', cibles: [{ p: G([[778, 505], [797, 475], [820, 512], [843, 475], [868, 505]]), nom: 'bout', fond: '#fffaf0', poly: tousBords('queue'), plat: true, z: 1 }] },
      { dit: 'Les yeux et la truffe : trois points.', cibles: [{ pt: [408, 282], r: 17, nom: 'tete', oeil: true, z: 5 }, { pt: [552, 282], r: 17, nom: 'tete', oeil: true, z: 5 }, { pt: [480, 418], r: 23, nom: 'tete', z: 5 }] },
      { dit: 'Et ses deux pattes de devant : deux courbes au milieu du corps.', cibles: [{ p: C([[438, 560], [428, 640], [440, 714]]), nom: 'patte', z: 2 }, { p: C([[522, 560], [532, 640], [520, 714]]), nom: 'patte', z: 2 }] }
    ]
  });

  function miroir(J, n) { return ferme(J.de(n).map(function (q) { return [1000 - q[0], q[1]]; })); }
  sept.push({
    id: 'papillon', titre: 'Le papillon', nom: 'ton papillon', intro: 'Un côté, puis l’autre, comme dans un miroir.',
    savoir: 'Dans une figure symétrique, chaque point a son double de l’autre côté de l’axe, à la même distance.', anime: 'Ton papillon s’envole !',
    teintes: { A: ['#ff8f3d', '#4d9be6', '#a26be0', '#ef5b8c'], B: ['#ffd24d', '#8fdcc2', '#ffb3cf', '#c6e36a'] },
    decor: function (c, t, J, o) { K.ciel(c, '#d9f1fb', '#fbfbe6'); K.nuage(c, 90 + 12 * sin(t * 0.4), 110, 0.8); K.nuage(c, 830, 90, 0.7); pre(c, 720, t); K.fleur(c, 90, 775, 1.8, '#ef7fa8', t); K.fleur(c, 330, 785, 1.4, '#a37be8', t); K.fleur(c, 760, 780, 1.5, '#ff9d3b', t); K.fleur(c, 920, 770, 1.9, '#ef7fa8', t); if (!o.fini) { c.setLineDash([18, 16]); K.trait(c, [[500, 60], [500, 740]], '#e2574c', 5); c.setLineDash([]); } },
    bouge: function (x, y, t, n) { var f = n === 'corps' || n === 'ant' ? 1 : 1 - (0.36 - 0.36 * cos(t * 8)) * dep(t); return rot(500 + (x - 500) * f + 150 * sin(t * 0.9), y - (20 * (1 - cos(t * 8)) * 0.5 + 60 * sin(t * 1.3) * dep(t)), 500 + 150 * sin(t * 0.9), 420, 0.14 * sin(t * 0.9 + 1.2) * dep(t)); },
    etapes: [
      { dit: 'Le corps : un ovale tout fin, posé sur l’axe de symétrie (la ligne rouge).', cibles: [{ p: E(500, 425, 26, 145), nom: 'corps', fond: '#5a4a63', z: 3 }] },
      { dit: 'Une grande aile, à gauche. Elle part du corps et y revient.', cibles: [{ p: C([[484, 385], [420, 250], [300, 165], [170, 175], [130, 290], [210, 390], [350, 432], [484, 425]], true), nom: 'hg', fond: 'A', z: 1 }] },
      { dit: 'La même à droite, mais retournée ! Sers-toi des repères : même distance de l’axe.', guide: 'reperes', aide: 'Chaque repère est aussi loin de la ligne rouge que son double à gauche.', cibles: function (J) { return [{ p: miroir(J, 'hg'), nom: 'hd', fond: 'A', z: 1 }]; } },
      { dit: 'La petite aile du bas, à gauche.', cibles: [{ p: C([[484, 445], [360, 455], [245, 505], [220, 610], [310, 675], [420, 612], [484, 505]], true), nom: 'bg', fond: 'B', z: 0 }] },
      { dit: 'Et son double, à droite.', guide: 'reperes', aide: 'Imagine que tu plies la feuille sur la ligne rouge.', cibles: function (J) { return [{ p: miroir(J, 'bg'), nom: 'bd', fond: 'B', z: 0 }]; } },
      { dit: 'Deux taches rondes, à gauche : une sur chaque aile.', cibles: [{ p: E(255, 285, 52, 52), nom: 'tg1', fond: 'B', z: 2 }, { p: E(318, 570, 36, 36), nom: 'tg2', fond: 'A', z: 2 }] },
      { dit: 'Leurs doubles, à droite. Attention à la distance !', guide: 'reperes', aide: 'Une tache loin de l’axe a son double loin de l’axe, à la même hauteur.', cibles: function (J) { return [{ p: miroir(J, 'tg1'), nom: 'td1', fond: 'B', z: 2 }, { p: miroir(J, 'tg2'), nom: 'td2', fond: 'A', z: 2 }]; } },
      { dit: 'Pour finir, les deux antennes, symétriques elles aussi.', cibles: [{ p: C([[490, 285], [470, 215], [425, 165], [390, 160]]), nom: 'ant', z: 2 }, { p: C([[510, 285], [530, 215], [575, 165], [610, 160]]), nom: 'ant', z: 2 }] }
    ]
  });

  // la partie d'un contour qui n'est pas cachée par les objets de devant
  function visible(p, caches) {
    var q = p.slice(0, -1), v = q.map(function (a) { return !caches.some(function (k) { return k.length > 2 && T.dedans(a, k); }); }), n = q.length, i, d = -1, m = 0, md = 0, l = 0;
    if (v.every(function (a) { return a; })) return p;
    for (i = 0; i < 2 * n; i++) if (v[i % n]) { if (!l) d = i; l++; if (l > m && l <= n) { m = l; md = d; } } else l = 0;
    var r = []; for (i = 0; i < m; i++) r.push(q[(md + i) % n]); return r;
  }
  var POMME = C([[415, 420], [480, 385], [552, 432], [562, 530], [505, 638], [430, 628], [355, 638], [298, 530], [305, 432], [365, 385]], true), POIRE = C([[640, 215], [690, 262], [700, 360], [752, 470], [735, 580], [640, 618], [545, 580], [528, 470], [580, 360], [590, 262]], true), BOUT = G([[300, 130], [370, 130], [370, 230], [412, 300], [412, 595], [258, 595], [258, 300], [300, 230]], true);
  sept.push({
    id: 'devant', titre: 'Devant, derrière', nom: 'ta nature morte', intro: 'Ce qui cache est devant.',
    savoir: 'L’objet qui en cache un autre est devant. La partie cachée, on ne la dessine pas.', anime: 'Tout le monde danse !',
    teintes: { A: ['#e2473c', '#8cc63f', '#ffc83d'], B: ['#c9d44c', '#e8a33c', '#b7cf6b'], C: ['#3f8f77', '#4d7fd6', '#a0567f'] },
    decor: function (c, t, J, o) { c.fillStyle = '#f5dfc6'; c.fillRect(-10, -10, 1020, 820); c.fillStyle = '#efd2b2'; for (var x = 40; x < 1000; x += 120) for (var y = 50; y < 520; y += 120) { K.rond(c, x + (y / 120 % 2 < 1 ? 0 : 60), y, 9, '#e9c6a0'); } K.boite(c, -20, 535, 1040, 300, 0, '#c98f5f'); K.boite(c, -20, 535, 1040, 16, 0, '#dba878'); [600, 700].forEach(function (y) { K.trait(c, [[-10, y], [1010, y + 8]], '#b97f51', 4); }); if (J.pieces.length > 1 || o.fini) K.rond(c, 520, 634, 300, 'rgba(43,33,64,.16)', 22); },
    bouge: function (x, y, t) { var s = 1 + 0.045 * sin(t * 5) * dep(t); return rot(500 + (x - 500) / s, 630 + (y - 630) * s, 500, 630, 0.06 * sin(t * 2.5) * dep(t)); },
    etapes: [
      { q: 'touche', dit: 'Regarde bien : touche la forme qui est devant.', bon: function () { return [610, 400]; }, juge: function (x, y) { return x > 505 && x < 790 && y > 255 && y < 535 ? true : 'Regarde le carré bleu : on le voit en entier. C’est lui qui cache un morceau du rond.'; },
        avant: function (c) { c.lineWidth = 9; c.lineJoin = 'round'; c.strokeStyle = K.ENCRE; K.rond(c, 430, 370, 150, '#ff9d3b'); c.beginPath(); c.arc(430, 370, 150, 0, 6.3); c.stroke(); K.boite(c, 515, 265, 260, 260, 4, '#4d9be6'); c.strokeRect(515, 265, 260, 260); },
        montre: function (c, J, a) { K.trait(c, T.G([[515, 265], [775, 265], [775, 525], [515, 525]], true).slice(0, Math.max(2, Math.round(a * 131))), '#ffe14d', 16); }, fait: 'Oui, le carré est devant : il cache un bout du rond.' },
      { dit: 'La pomme est devant : on la voit en entier.', cibles: [{ p: POMME, nom: 'pomme', fond: 'A', z: 3 }] },
      { dit: 'La poire est derrière. Arrête ton trait au bord de la pomme !', aide: 'Commence au bord de la pomme et finis au bord de la pomme. Ce qui est caché ne se dessine pas.', fait: 'On devine le reste, sans le voir.', cibles: function (J) { return [{ p: visible(POIRE, [J.de('pomme')]), nom: 'poire', fond: 'B', z: 2 }]; } },
      { dit: 'La bouteille est encore derrière. Où ton trait doit-il s’arrêter ?', guide: 'reperes', aide: 'Va du bord de la pomme jusqu’au bord de la pomme, en passant par le goulot.', cibles: function (J) { return [{ p: visible(BOUT, [J.de('pomme'), J.de('poire')]), nom: 'bouteille', fond: 'C', z: 1 }]; } },
      { dit: 'Une queue pour la pomme, une queue pour la poire.', cibles: [{ p: C([[430, 425], [436, 385], [462, 350]]), nom: 'pomme', encre: '#6b4630', ep: 13, z: 4 }, { p: C([[640, 220], [646, 180], [672, 150]]), nom: 'poire', encre: '#6b4630', ep: 13, z: 2 }] },
      { dit: 'Et une feuille à la pomme. Elle passe devant la poire !', cibles: [{ p: C([[462, 352], [505, 312], [575, 312], [615, 345], [560, 380], [500, 380]], true), nom: 'pomme', fond: '#6fbf5a', z: 5 }] }
    ]
  });

  var HX = [185, 500, 815], HC = ['#ffd24d', '#7fb6e8', '#f0675a'];
  function hum(k, x, y, t) { var d = dep(t); if (k === 0) return [x, y - 46 * Math.abs(sin(t * 4)) * d]; if (k === 1) { var s = 1 - 0.05 * (1 - cos(t * 1.4)); return [500 + (x - 500) * (2 - s), 560 + (y - 560) * s]; } return [x + 9 * sin(t * 34) * d * (sin(t * 1.5) > -0.2 ? 1 : 0), y]; }
  function humOf(n) { return +n[1]; }
  function sour(k, g) { var x = HX[k] + g * 52, y = 330; return k === 0 ? C([[x - 34, y + 12], [x, y - 12], [x + 34, y + 12]]) : k === 1 ? L(x + g * 34, y + 14, x - g * 34, y - 26) : L(x + g * 38, y - 26, x - g * 32, y + 16); }
  function duoSourcils(c, x, y, k) { carte(c, x, y, 190, 130); [-1, 1].forEach(function (g) { K.trait(c, sour(k, g).map(function (q) { return [(q[0] - HX[k]) * 0.8 + x, (q[1] - 330) * 0.8 + y - 18]; }), K.ENCRE, 13); K.rond(c, x + g * 42, y + 32, 10, K.ENCRE); }); }
  sept.push({
    id: 'humeurs', titre: 'Les humeurs', nom: 'tes trois visages', intro: 'Deux sourcils, une bouche, et tout change !',
    savoir: 'Les sourcils et la bouche montrent l’humeur. Des sourcils baissés vers le nez, en forme de V, donnent un air fâché.', anime: 'Chacun son humeur !',
    decor: function (c, t) { K.ciel(c, '#f6ecff', '#fff7ea'); K.colline(c, 610, 8, 1, '#e4d3f2'); HX.forEach(function (x, k) { K.rond(c, x, 566, 118, 'rgba(43,33,64,.13)', 14); c.beginPath(); P.trace(c, E(x, 420, 142, 142).map(function (q) { return hum(k, q[0], q[1], t); })); c.closePath(); c.fillStyle = HC[k]; c.fill(); c.lineWidth = 9; c.strokeStyle = K.ENCRE; c.stroke(); [-1, 1].forEach(function (g) { var q = hum(k, x + g * 52, 396, t); K.oeil(c, q[0], q[1], 27, 0, k === 1 ? 8 : 0); }); }); },
    bouge: function (x, y, t, n) { return hum(humOf(n), x, y, t); },
    etapes: [
      { dit: 'Le jaune est joyeux. Fais-lui une bouche dont les coins remontent.', cibles: [{ p: C([[125, 455], [150, 500], [185, 514], [220, 500], [245, 455]]), nom: 'h0', z: 2, ep: 12 }] },
      { dit: 'Et ses sourcils : deux petits arcs, bien hauts.', cibles: [-1, 1].map(function (g) { return { p: sour(0, g), nom: 'h0', z: 2, ep: 13 }; }) },
      { dit: 'Le bleu est triste. Les coins de sa bouche descendent.', guide: 'reperes', aide: 'Monte au milieu, puis redescends : comme un pont.', cibles: [{ p: C([[445, 510], [468, 478], [500, 468], [532, 478], [555, 510]]), nom: 'h1', z: 2, ep: 12 }] },
      { dit: 'Ses sourcils sont penchés : ils montent vers le milieu du front.', aide: 'Pars du côté, et monte vers le milieu du front.', cibles: [-1, 1].map(function (g) { return { p: sour(1, g), nom: 'h1', z: 2, ep: 13 }; }) },
      { q: 'touche', dit: 'Le rouge est en colère. Touche les sourcils qui lui vont.', bon: function () { return [660, 700]; }, juge: function (x, y) { return x > 540 && x < 780 && y > 610 ? true : x > 220 && x < 460 && y > 610 ? 'Ceux-là montent vers le milieu : c’est l’air triste. Pour la colère, ils descendent vers le nez.' : 'Choisis une des deux cartes, en bas.'; },
        avant: function (c) { duoSourcils(c, 340, 700, 1); duoSourcils(c, 660, 700, 2); }, montre: function (c, J, a) { [-1, 1].forEach(function (g) { var x = 815 + g * 52; fleche(c, x + g * 38, 300, x + g * 38 - g * 70 * a, 300 + 44 * a, '#ffe14d', 12); }); }, fait: 'Oui ! Baissés vers le nez, ils forment un V.' },
      { dit: 'À toi : dessine ces sourcils en V.', guide: 'reperes', aide: 'Pars d’en haut, sur le côté, et descends vers le nez.', cibles: [-1, 1].map(function (g) { return { p: sour(2, g), nom: 'h2', z: 2, ep: 15 }; }) },
      { dit: 'Et sa bouche : un trait serré, presque droit.', cibles: [{ p: C([[760, 500], [790, 490], [840, 490], [870, 500]]), nom: 'h2', z: 2, ep: 13 }] }
    ]
  });

  // le camion : tout repose sur la ligne où se posent les roues
  function solDe(J) { var p = J.de('r1'); return p.length ? T.boite(p).Y : 650; }
  function ombreCamion(J) { return E(510, solDe(J) + 12, 400, 36); }
  function dansOmbre(J, l) { var y = solDe(J) + 12, r = [], x; for (x = 170; x <= 850; x += 34) l.forEach(function (d) { r.push([x, y + d]); }); return r; }
  sept.push({
    id: 'camion', titre: 'Le camion', nom: 'ton camion', intro: 'Des boîtes, des roues, et ça roule !',
    savoir: 'Un véhicule commence par des boîtes toutes simples. Sur une route plate, vues de côté, ses roues touchent le sol sur une même ligne.', anime: 'Bonne route !',
    teintes: { A: ['#ffc83d', '#4d9be6', '#9ad14b', '#ef7fa8'], B: ['#ef5b4c', '#2f9e6e', '#8e63d6', '#ff8f3d'] },
    decor: function (c, t) { K.ciel(c, '#bfe3f7', '#fff3dc', 620); K.nuage(c, defile(200, t, 25), 110, 0.9); K.nuage(c, defile(800, t, 25), 80, 0.7); [[80, 150, 190], [330, 120, 260], [560, 170, 160], [860, 130, 230], [1130, 160, 200]].forEach(function (q, i) { var x = defile(q[0], t, 60); K.boite(c, x - q[1] / 2, 600 - q[2], q[1], q[2] + 30, 6, ['#d5cfe6', '#c7d5e8', '#e3d2de'][i % 3]); for (var a = 0; a < 3; a++) for (var b = 0; b < 2; b++) K.boite(c, x - 40 + b * 50, 622 - q[2] + a * 46, 26, 26, 4, '#f6f1ff'); }); K.colline(c, 598, 8, 1, '#a9d08a', 2); route(c, t, 380, 648); },
    bouge: function (x, y, t, n) { return n === 'r1' || n === 'r2' || n === 'sol' ? [x, y] : [x, y - 6 * Math.abs(sin(t * 8)) * dep(t)]; },
    devant: function (c, t, J, o) { if (o.t === undefined) return; ['r1', 'r2'].forEach(function (n) { var p = J.de(n); if (p.length) { var b = T.boite(p); rayons(c, b.cx, b.cy, b.l * 0.17, t * 5); } }); },
    etapes: [
      { dit: 'La remorque : une grande boîte, un rectangle.', cibles: [{ p: G([[130, 240], [130, 560], [590, 560], [590, 240]], true), nom: 'boite', fond: 'A', z: 1 }] },
      { dit: 'La cabine : une boîte plus petite, avec un coin coupé pour le pare-brise.', aide: 'Monte, avance, descends en biais, puis dessine le capot.', cibles: [{ p: G([[615, 560], [615, 320], [745, 320], [800, 435], [880, 455], [880, 560]], true), nom: 'cab', fond: 'B', z: 1 }] },
      { dit: 'La roue arrière : un rond, moitié sur la remorque, moitié dessous.', cibles: [{ p: E(270, 568, 82, 82), nom: 'r1', fond: '#565a70', z: 4 }] },
      { q: 'touche', dit: 'La roue avant va sous la cabine. À quelle hauteur touchera-t-elle le sol ? Touche cet endroit.', bon: function (J) { return [745, solDe(J)]; }, juge: function (x, y, J) { var d = y - solDe(J); return x < 600 || x > 900 ? 'Cherche sous la cabine, à droite.' : Math.abs(d) < 46 ? true : d < 0 ? 'Plus bas : ici, la roue serait en l’air !' : 'Plus haut : ici, la roue s’enfoncerait dans la route !'; },
        montre: function (c, J, a) { var y = solDe(J); fleche(c, 270, y, 270 + 475 * a, y, '#e2574c', 11); }, fait: 'Oui : juste à la même hauteur que la roue arrière.' },
      { dit: 'Trace cette roue avant, posée sur la même ligne.', guide: 'reperes', cibles: function (J) { return [{ p: E(745, solDe(J) - 82, 82, 82), nom: 'r2', fond: '#565a70', z: 4 }]; } },
      { dit: 'Les détails, maintenant. Un petit rond au milieu de chaque roue.', guide: 'reperes', cibles: function (J) { return ['r1', 'r2'].map(function (n) { var b = T.boite(J.de(n)); return { p: E(b.cx, b.cy, 34, 34), nom: n, fond: '#dfe3ee', z: 5 }; }); } },
      { dit: 'La vitre suit la forme de la cabine. Et un point pour le phare.', cibles: [{ p: G([[648, 350], [648, 435], [768, 435], [728, 350]], true), nom: 'cab', fond: '#cdeefb', z: 2 }, { pt: [848, 495], r: 18, encre: '#fff1a8', nom: 'cab', z: 2 }] },
      { q: 'ombre', dit: 'Fonce la route sous le camion : va et viens avec ton crayon.', aide: 'Fonce seulement la bande de route, juste sous les roues.', fait: 'Avec son ombre, le camion est bien posé sur la route.', trop: 'Reste sous le camion.', suite: ['Oui, continue sous le camion.', 'Encore un peu : va d’une roue à l’autre.'],
        def: function () { return { hach: true, clip: ombreCamion, clipFixe: true, ep: 34, encre: '#1d1830', nom: 'sol', z: 0 }; },
        sombre: function (J) { return dansOmbre(J, [-12, 10]); }, clair: function () { return [[-900, -900]]; },
        hachures: function (J) { var y = solDe(J) + 12; return [-16, 0, 16].map(function (d) { return [[140, y + d], [880, y + d]]; }); } }
    ]
  });

  // le cadeau : un cube vu de devant, du dessus et de la droite
  var FX = 150, FY = -120;
  function coins(J) { var a = de(J, 'face', 290, 340), b = de(J, 'face', 590, 340), c = de(J, 'face', 590, 640), d = de(J, 'face', 290, 640); return { a: a, b: b, c: c, d: d }; }
  function plus(p) { return [p[0] + FX, p[1] + FY]; }
  function mi(p, q) { return [(p[0] + q[0]) / 2, (p[1] + q[1]) / 2]; }
  sept.push({
    id: 'cube', titre: 'Le cadeau', nom: 'ton cadeau', intro: 'Un carré à plat devient un cube.',
    savoir: 'Dans ce cube, les traits qui partent vers l’arrière sont parallèles : ils gardent toujours le même écart.', anime: 'Surprise !',
    teintes: { A: ['#4d9be6', '#ef5b4c', '#4cae72', '#a26be0'], B: ['#ffd24d', '#fffdf7', '#ff8fb8'] },
    decor: function (c, t) { K.ciel(c, '#fbe9dc', '#fff8ee'); [80, 230, 380, 530, 680, 830, 960].forEach(function (x, i) { K.poly(c, [[x - 60, 34 + (i % 2) * 14], [x + 60, 34 + ((i + 1) % 2) * 14], [x, 110]], ['#ef7f72', '#ffd24d', '#7fc7ea', '#9ad14b'][i % 4]); }); K.boite(c, -20, 590, 1040, 240, 0, '#e8c7a0'); K.poly(c, [[320, 655], [640, 655], [790, 535], [860, 575], [700, 680], [330, 680]], 'rgba(43,33,64,.16)'); if (t > 0) for (var i = 0; i < 26; i++) { var u = (t * 0.55 + i * 0.131) % 1.6; if (u < 1.2) { var x = 510 + (i % 13 - 6) * 75 * u, y = 280 - 560 * u + 620 * u * u; c.save(); c.translate(x, y); c.rotate(u * 7 + i); K.boite(c, -9, -6, 18, 12, 3, ['#ef5b4c', '#ffc83d', '#49b6e8', '#9ad14b', '#a26be0'][i % 5]); c.restore(); } } },
    bouge: function (x, y, t) { var s = 1 + 0.07 * sin(t * 5) * dep(t); return rot(500 + (x - 500) / s, 640 + (y - 640) * s, 500, 640, 0.035 * sin(t * 2.5) * dep(t)); },
    etapes: [
      { dit: 'La face de devant : un carré.', cibles: [{ p: G([[290, 340], [290, 640], [590, 640], [590, 340]], true), nom: 'face', fond: 'A', z: 1 }] },
      { dit: 'Trois traits vers l’arrière : tous penchés pareil, tous aussi longs.', aide: 'Les trois traits sont parallèles : même direction, même longueur.', cibles: function (J) { var k = coins(J); return [[k.a, 'f1'], [k.b, 'f2'], [k.c, 'f3']].map(function (q) { var f = plus(q[0]); return { p: L(q[0][0], q[0][1], f[0], f[1]), nom: q[1], z: 0, plat: true, fond: q[1] === 'f1' ? 'A+' : null, poly: function (K2) { if (!K2.de('dos').length) return null; var m = coins(K2); return G([m.a, plus(m.a), plus(m.b), m.b], true); } }; }); } },
      { dit: 'Relie les trois bouts : le dessus, puis le côté.', guide: 'reperes', aide: 'Va tout droit d’un bout à l’autre, puis descends.', fait: 'Et voilà du volume ! Les bords cachés ne se dessinent pas.', cibles: function (J) { var k = coins(J), a = plus(k.a), b = plus(k.b), c = plus(k.c); return [{ p: G([a, b, c]), nom: 'dos', fond: 'A-', z: -1, plat: true, poly: function () { return G([k.b, b, c, k.c], true); } }]; } },
      { dit: 'Le ruban, devant : un trait qui descend au milieu de la face.', cibles: function (J) { var k = coins(J), h = mi(k.a, k.b), b = mi(k.d, k.c); return [{ p: L(h[0], h[1], b[0], b[1]), nom: 'r1', encre: 'B', ep: 34, z: 2 }]; } },
      { q: 'touche', dit: 'Sur le dessus, le ruban continue. Vers où part-il ? Touche son arrivée.', bon: function (J) { var k = coins(J); return plus(mi(k.a, k.b)); },
        juge: function (x, y, J) { var k = coins(J), b = plus(mi(k.a, k.b)); return Math.hypot(x - b[0], y - b[1]) < 62 ? true : 'Il doit rester parallèle aux traits qui partent vers l’arrière : il penche comme eux.'; },
        montre: function (c, J, a) { var k = coins(J); [k.a, mi(k.a, k.b), k.b].forEach(function (q) { fleche(c, q[0], q[1], q[0] + FX * a, q[1] + FY * a, '#e2574c', 8); }); }, fait: 'Oui, parallèle aux bords !' },
      { dit: 'Trace ce ruban sur le dessus.', cibles: function (J) { var k = coins(J), h = mi(k.a, k.b), b = plus(h); return [{ p: L(h[0], h[1], b[0], b[1]), nom: 'r2', encre: 'B', ep: 30, z: 2 }]; } },
      { dit: 'Et le nœud : deux boucles, comme deux pétales.', cibles: function (J) { var k = coins(J), m = mi(mi(k.a, k.b), plus(mi(k.a, k.b))), x = m[0], y = m[1]; return [-1, 1].map(function (g) { return { p: C([[x, y], [x + g * 50, y - 88], [x + g * 125, y - 98], [x + g * 132, y - 40], [x + g * 70, y - 8]], true), nom: 'noeud', fond: 'B', z: 3 }; }); } }
    ]
  });

  // la coureuse : d'abord les bâtons, puis on habille chaque bâton
  var OS = { dos: [[505, 240], [470, 430]], ba: [[503, 270], [600, 345], [690, 275]], bb: [[497, 270], [385, 325], [345, 430]], ja: [[470, 430], [605, 500], [590, 650]], jb: [[470, 430], [415, 575], [275, 600]] };
  sept.push({
    id: 'course', titre: 'La course', nom: 'ton personnage', intro: 'Dessiner quelqu’un qui bouge !',
    savoir: 'Pour dessiner quelqu’un qui court, on trace d’abord un bonhomme en bâtons, avec les bras pliés aux coudes et les jambes pliées aux genoux.', anime: 'À fond, jusqu’à l’arrivée !',
    teintes: { A: ['#ef5b4c', '#3f8fdc', '#4cae72', '#a26be0'], P: ['#b0714a', '#f4cba6', '#dca072', '#74472e', '#ffe1c9'], C: ['#3a2a2e', '#7a4a2c', '#d9903c', '#b5472c'] },
    decor: function (c, t) { K.ciel(c, '#bfe6fb', '#fdf8ea', 560); K.nuage(c, defile(150, t, 40), 110, 0.9); K.nuage(c, defile(850, t, 40), 150, 0.8); K.colline(c, 545, 16, 1, '#b4dd8d', 1.4); [[120, 2.2], [360, 1.8], [820, 2.3], [1100, 1.9]].forEach(function (q) { K.sapin(c, defile(q[0], t, 150), 585, q[1], '#7dbf86'); }); K.boite(c, -20, 590, 1040, 230, 0, '#e58a62'); [612, 760].forEach(function (y) { K.boite(c, -20, y, 1040, 8, 0, '#fdeee0'); }); [0, 1, 2, 3, 4].forEach(function (i) { K.boite(c, defile(i * 280, t, 480), 690, 90, 7, 3, 'rgba(255,255,255,.5)'); }); K.rond(c, 480, 706, 170, 'rgba(43,33,64,.18)', 13); },
    bouge: function (x, y, t, n) {
      var u = (1 - cos(t * 6)) / 2, s = -20 * Math.abs(sin(t * 6)) * dep(t), m = n[0] + n[1], q = [x, y];
      if (m === 'ja') q = rot(x, y, 470, 430, 0.95 * u); else if (m === 'jb') q = rot(x, y, 470, 430, -0.95 * u); else if (m === 'ba') q = rot(x, y, 503, 270, 1.1 * u); else if (m === 'bb') q = rot(x, y, 497, 270, -1.1 * u); else if (n === 'tete') q = rot(x, y, 505, 240, 0.05 * sin(t * 6));
      return [q[0], q[1] + s];
    }, cligne: cligne,
    etapes: [
      { dit: 'En trait léger : un ovale pour la tête, un trait penché pour le dos. Quand on court, on se penche en avant.', cibles: [{ p: E(530, 150, 78, 90), nom: 'c0', cons: true, z: 9 }, { p: G(OS.dos), nom: 'c1', cons: true, z: 9 }] },
      { dit: 'Les bras en bâtons, pliés aux coudes : l’un devant, l’autre derrière.', aide: 'De l’épaule au coude, puis du coude à la main.', cibles: [{ p: G(OS.ba), nom: 'c2', cons: true, z: 9 }, { p: G(OS.bb), nom: 'c3', cons: true, z: 9 }] },
      { dit: 'Les jambes, pliées aux genoux : l’une devant, l’autre derrière.', aide: 'De la hanche au genou, puis du genou au pied.', cibles: [{ p: G(OS.ja), nom: 'c4', cons: true, z: 9 }, { p: G(OS.jb), nom: 'c5', cons: true, z: 9 }] },
      { dit: 'Le bonhomme est prêt : on l’habille ! Le maillot, autour du dos.', cibles: [{ p: suite([[[452, 246], [505, 236], [562, 262]], [[562, 262], [552, 350], [530, 450]], [[530, 450], [470, 455], [412, 436]], [[412, 436], [432, 340], [452, 246]]]), nom: 'maillot', fond: 'A', z: 4 }] },
      { dit: 'Repasse sur les deux bras : ils deviennent épais.', aide: 'Suis le bâton : de l’épaule au coude, puis jusqu’à la main.', cibles: [{ p: G([[530, 292], [600, 345], [690, 275]]), nom: 'ba', encre: 'P', ep: 38, z: 5 }, { p: G([[470, 285], [385, 325], [345, 430]]), nom: 'bb', encre: 'P', ep: 38, z: 1 }] },
      { dit: 'Pareil pour les jambes, puis un ovale pour chaque chaussure.', cibles: [{ p: G([[490, 442], [605, 500], [590, 640]]), nom: 'ja', encre: '#46527e', ep: 50, z: 3 }, { p: G([[455, 450], [415, 575], [290, 598]]), nom: 'jb', encre: '#46527e', ep: 50, z: 2 }, { p: E(615, 668, 56, 28), nom: 'ja', fond: '#ffc83d', z: 4 }, { p: E(258, 588, 28, 54), nom: 'jb', fond: '#ffc83d', z: 3 }] },
      { dit: 'Le contour de la tête, puis les cheveux.', cibles: [{ p: E(530, 150, 78, 90), nom: 'tete', fond: 'P', z: 6 }, { p: C([[452, 178], [440, 95], [495, 42], [580, 48], [614, 112], [560, 104], [505, 108], [480, 176]], true), nom: 'tete', fond: 'C', z: 7 }] },
      { dit: 'Les yeux se placent à mi-hauteur de la tête. Ajoute un sourire, plus bas.', cibles: [{ pt: [530, 152], r: 11, nom: 'tete', oeil: true, z: 8 }, { pt: [578, 152], r: 11, nom: 'tete', oeil: true, z: 8 }, { p: C([[526, 193], [553, 208], [580, 192]]), nom: 'tete', z: 8 }] }
    ]
  });

  var DINO = [[70, 600], [190, 525], [330, 395], [480, 345], [600, 368], [680, 285], [722, 190], [768, 135], [835, 130], [882, 175], [866, 215], [808, 235], [768, 325], [708, 465], [620, 560], [480, 598], [330, 578], [220, 598], [70, 600]];
  function patte(a, h, b, g) { return C([[a, h], [a - 4, h + 80], [a, g], [(a + b) / 2, g + 6], [b, g], [b + 4, h + 80], [b, h - 10]]); }
  sept.push({
    id: 'dino', titre: 'Le dinosaure', nom: 'ton dinosaure', intro: 'Un très long cou, une très longue queue.',
    savoir: 'Des ovales reliés par de longues courbes deviennent un animal entier. Le diplodocus avait un très long cou et une très longue queue, et il mangeait des plantes.', anime: 'Le sol tremble : le voilà !',
    teintes: { A: ['#6fb56a', '#5aa9c9', '#c58ad0', '#e39a55'], B: ['#ffd24d', '#ef7f72', '#8fdcc2', '#4d7fa8'] },
    decor: function (c, t) { K.ciel(c, '#ffdcae', '#fff6df', 620); K.rond(c, 130, 130, 58, '#ffc35c'); K.poly(c, [[180, 620], [330, 300], [400, 300], [560, 620]], '#c99a8e'); K.poly(c, [[330, 300], [400, 300], [415, 332], [380, 350], [355, 330], [322, 345]], '#ef7a4c'); [0, 1, 2].forEach(function (i) { var u = (t * 0.25 + i / 3) % 1; K.rond(c, 365 + 60 * u, 280 - 190 * u, 18 + 34 * u, 'rgba(150,130,140,' + (0.5 * (1 - u)).toFixed(2) + ')'); }); K.colline(c, 610, 14, 1, '#b5cf7f'); [[930, 330], [40, 420]].forEach(function (q, k) { K.trait(c, C([[q[0], 690], [q[0] - 14, 560], [q[0] + 6, q[1]]]), '#a5714b', 24); [-2.7, -2.1, -1.2, -0.5, 0.1].forEach(function (a) { var b = a + 0.05 * sin(t * 1.4 + k), x = q[0] + 6, y = q[1]; K.trait(c, C([[x, y], [x + 60 * cos(b), y + 60 * sin(b) - 12], [x + 112 * cos(b), y + 112 * sin(b) + 30]]), '#5fa863', 20); }); }); K.rond(c, 520, 708, 290, 'rgba(43,33,64,.15)', 17); [90, 260, 760, 940].forEach(function (x, i) { K.herbe(c, x, 750 + (i % 2) * 25, 1.5, '#7fa653', t); }); },
    bouge: function (x, y, t, n) { var p = Math.max(0, (t * 2.6) % 6.283), s = -5 * Math.abs(sin(t * 2.6)) * dep(t); if (n === 'p1' || n === 'p3') return [x, y - (y > 640 ? 14 : 0) * Math.max(0, sin(p)) * dep(t)]; if (n === 'p2' || n === 'p4') return [x, y - (y > 640 ? 14 : 0) * Math.max(0, -sin(p)) * dep(t)]; var c = Math.max(0, (x - 600) / 280), q = Math.max(0, (330 - x) / 260); return [x + 24 * c * c * sin(t * 1.3) * dep(t), y + s + 20 * c * c * sin(t * 1.3 + 1) * dep(t) - 46 * q * q * (1 - cos(t * 2)) * 0.8]; }, cligne: cligne,
    etapes: [
      { dit: 'Deux ovales en trait léger : un très grand pour le corps, un tout petit pour la tête, loin en haut à droite.', cibles: [{ p: E(480, 472, 205, 122), nom: 'c1', cons: true, z: 9 }, { p: E(805, 183, 76, 50), nom: 'c2', cons: true, z: 9 }] },
      { dit: 'Le vrai contour : le dos, le long cou, la tête, le ventre, et la queue qui finit en pointe.', aide: 'Relie les ovales par des courbes douces. Tu peux t’arrêter, puis repartir.', fait: 'Tout se tient : on voit déjà l’animal.', cibles: [{ p: ferme(C(DINO)), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'Les deux pattes de notre côté : épaisses comme des troncs.', aide: 'Descends, va jusqu’à l’autre bord, puis remonte.', cibles: [{ p: patte(335, 550, 425, 700), nom: 'p1', fond: 'A', z: 3 }, { p: patte(565, 560, 655, 700), nom: 'p2', fond: 'A', z: 3 }] },
      { dit: 'Les deux pattes de l’autre côté : le corps en cache le haut. Elles descendent un peu moins bas.', guide: 'reperes', cibles: [{ p: patte(458, 578, 528, 678), nom: 'p3', fond: 'A-', z: 1 }, { p: patte(662, 455, 716, 678), nom: 'p4', fond: 'A-', z: 1 }] },
      { dit: 'L’œil, et le sourire.', cibles: [{ pt: [822, 168], r: 13, nom: 'corps', oeil: true, z: 4 }, { p: C([[868, 200], [838, 206], [810, 194]]), nom: 'corps', z: 4 }] },
      { dit: 'Et des taches sur le dos : trois ovales, de tailles différentes.', guide: 'reperes', cibles: [{ p: E(375, 440, 30, 24), nom: 'corps', fond: 'B', z: 4 }, { p: E(480, 415, 44, 32), nom: 'corps', fond: 'B', z: 4 }, { p: E(585, 440, 28, 22), nom: 'corps', fond: 'B', z: 4 }] }
    ]
  });

  sept.push({
    id: 'paysage', titre: 'Le grand paysage', nom: 'ton paysage', intro: 'Du plus loin au plus près.',
    savoir: 'Dans un paysage, le lointain est plus petit, plus près de l’horizon, et ses couleurs paraissent plus pâles.', anime: 'Une journée passe sur ton paysage.',
    teintes: { A: ['#e2574c', '#4d7fd6', '#ffb52e', '#8e63d6'], B: ['#58a84f', '#e08a34', '#f2a3bd', '#c9b53b'] },
    decor: function (c, t, J, o) { var s = 0.5 - 0.5 * cos(t * 0.6), a = Math.max(0, 1 - Math.abs(s - 0.75) * 3); K.ciel(c, K.mele('#9fd6f5', '#5d62a8', s * s), K.mele(K.mele('#fff4da', '#ffb07a', Math.min(1, s * 1.5)), '#ff9a7a', a * 0.4), 560); K.nuage(c, 110 + 60 * sin(t * 0.3), 90, 0.9, 0.8); K.nuage(c, 560 - 40 * sin(t * 0.3), 60, 0.6, 0.7); },
    bouge: function (x, y, t, n) { if (n === 'soleil') return [x, y + 300 * (0.5 - 0.5 * cos(t * 0.6))]; if (n === 'feuilles') return [x + 9 * Math.max(0, (560 - y) / 300) * sin(t * 1.4) * dep(t), y + 4 * sin(t * 2.1 + x * 0.03) * dep(t)]; if (n === 'fumee') return [x + 10 * Math.max(0, (400 - y) / 80) * sin(t * 2), y]; return [x, y]; },
    etapes: [
      { dit: 'Tout au fond, les montagnes : de grandes pointes, d’un bord à l’autre.', cibles: [{ p: G([[40, 400], [170, 235], [270, 345], [420, 180], [560, 350], [680, 250], [800, 360], [960, 280]]), nom: 'mont', fond: '#b9cbe6', encre: '#8fa5c9', bas: true, z: 1 }] },
      { q: 'touche', dit: 'Quelle couleur donne l’impression que les montagnes sont loin ? Touche le bon pot.', bon: function () { return [360, 660]; }, juge: function (x, y) { return y < 540 ? 'Choisis un des deux pots de peinture, en bas.' : x < 500 ? true : 'Cette couleur est foncée : la montagne aurait l’air toute proche. L’air entre elle et nous la fait paraître plus pâle.'; },
        avant: function (c) { [[360, '#b9cbe6'], [640, '#2d4a86']].forEach(function (q) { carte(c, q[0], 660, 190, 170); K.boite(c, q[0] - 58, 625, 116, 90, 14, K.ENCRE); K.boite(c, q[0] - 50, 633, 100, 74, 10, '#e9edf5'); K.rond(c, q[0], 626, 58, K.ENCRE, 22); K.rond(c, q[0], 626, 50, q[1], 15); K.boite(c, q[0] - 50, 660, 100, 30, 0, q[1]); }); },
        montre: function (c, J, a) { c.strokeStyle = '#ffe14d'; c.lineWidth = 14; c.beginPath(); c.arc(360, 660, 125, -PI / 2, -PI / 2 + 6.29 * a); c.stroke(); }, fait: 'Oui : plus c’est loin, plus la couleur paraît pâle.' },
      { dit: 'Au milieu, une colline ronde. Elle passe devant les montagnes : elle cache leur pied.', cibles: [{ p: C([[40, 480], [220, 415], [420, 440], [640, 500], [820, 455], [960, 470]]), nom: 'coll', fond: '#a7cf8d', encre: '#6f9c62', bas: true, z: 3 }] },
      { dit: 'Sur la colline, une maison lointaine : toute petite !', cibles: [{ p: G([[215, 418], [215, 470], [285, 470], [285, 418]]), nom: 'maison', fond: '#fff0cf', ep: 7, z: 4 }, { p: G([[198, 420], [250, 368], [302, 420]], true), nom: 'maison', fond: 'A', ep: 7, z: 5 }] },
      { dit: 'Au premier plan, l’herbe tout près de nous : une grande vague douce.', cibles: [{ p: C([[40, 640], [260, 670], [520, 625], [760, 600], [960, 625]]), nom: 'pre', fond: '#5f9f4c', bas: true, z: 6 }] },
      { dit: 'Et un arbre tout proche : il est grand et il cache un bout du paysage.', aide: 'Le tronc part de l’herbe. Le feuillage est un gros nuage.', cibles: [{ p: L(775, 700, 775, 420), nom: 'tronc', encre: '#7a4c33', ep: 54, z: 7 }, { p: C([[640, 370], [625, 260], [690, 170], [785, 140], [880, 175], [935, 270], [905, 375], [800, 430], [700, 425]], true), nom: 'feuilles', fond: 'B', z: 8 }] },
      { dit: 'Pour finir, un soleil dans le ciel.', guide: 'reperes', cibles: [{ p: E(255, 130, 62, 62), nom: 'soleil', fond: '#ffcf3d', encre: '#e8a020', z: 0 }] }
    ]
  });

  quatre.forEach(function (l) { l.age = 4; }); sept.forEach(function (l) { l.age = 7; });
  window.Lecons = { 4: quatre, 7: sept, trouve: function (age, id) { return (window.Lecons[age] || []).filter(function (l) { return l.id === id; })[0]; } };
})();
