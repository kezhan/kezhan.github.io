// L'atelier du peintre : les vingt leçons. Chaque leçon laisse un savoir exact à retenir (« savoir »).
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

  function tete(J) { var p = J.de('tete'), b = p.length ? T.boite(p) : { cx: 500, y: 125, h: 550, l: 400 }; return { x: b.cx, y: b.y, h: b.h, l: b.l, m: b.y + b.h / 2, o: b.l / 5 }; }
  function moities(c, x, y0, y1, a) { var m = (y0 + y1) / 2, r = Math.min(1, a * 2), s = Math.max(0, a * 2 - 1); [y0, m, y1].forEach(function (y) { K.trait(c, [[x - 24, y], [x + 24, y]], '#e2574c', 6); }); fleche(c, x, y0 + 8, x, y0 + 8 + (m - y0 - 18) * r, '#e2574c'); if (s > 0) fleche(c, x, m + 8, x, m + 8 + (y1 - m - 18) * s, '#2f7fd6'); if (a > 0.9) { texte(c, 'une moitié', x, (y0 + m) / 2 - 2, 0, '#e2574c'); [[(y0 + m) / 2, '#e2574c'], [(m + y1) / 2, '#2f7fd6']].forEach(function (q) { K.boite(c, x - 40, q[0] - 26, 80, 52, 14, '#fffdf7'); texte(c, '½', x, q[0] + 3, 42, q[1]); }); } }
  sept.push({
    id: 'visage', titre: 'Le visage', nom: 'ton portrait', intro: 'Où se placent les yeux ? Pas où l’on croit !',
    savoir: 'Les yeux sont à mi-hauteur de la tête. Entre les deux, il y a à peu près la place d’un œil.', anime: 'Ton portrait te sourit !',
    teintes: { P: ['#f4cba6', '#dca072', '#b0714a', '#74472e', '#ffe1c9'], A: ['#5a3a2a', '#2b2433', '#d9903c', '#b5472c', '#8a8fa0'] },
    decor: function (c, t) { c.fillStyle = '#d8ebe4'; c.fillRect(-10, -10, 1020, 820); K.rond(c, 500, 400, 370, '#c6e0d6'); K.poly(c, [[250, 810], [300, 740], [430, 700], [570, 700], [700, 740], [750, 810]], '#4d7fd6'); K.boite(c, 445, 600, 110, 130, 20, '#c9a58a'); },
    bouge: function (x, y, t, n, p, J) { var k = tete(J), q; if (n === 'oeil' || n === 'pup' ) { q = yeuxFermes(x, y, t, k.m); if (n === 'pup') q[0] += 10 * sin(t * 1.1) * dep(t); return q; } if (n === 'bouche') return [k.x + (x - k.x) * (1 + 0.18 * (0.5 - 0.5 * cos(t * 1.6))), y - 0.12 * Math.abs(x - k.x) * (1 - cos(t * 1.6))]; if (n === 'sourcil') return [x, y - 9 * (1 - cos(t * 1.6))]; return [x, y]; }, cligne: cligne,
    etapes: [
      { dit: 'La tête : un ovale debout, un peu comme un œuf.', cibles: [{ p: E(500, 400, 200, 272), nom: 'tete', fond: 'P', z: 1 }] },
      { q: 'touche', dit: 'À quelle hauteur vont les yeux ? Touche la tête au bon endroit.', bon: function (J) { var k = tete(J); return [k.x, k.m]; },
        juge: function (x, y, J) { var k = tete(J), e = (y - k.m) / k.h; return Math.abs(e) <= 0.075 ? true : e < 0 ? 'Plus bas ! Au-dessus des yeux, il faut de la place pour le front et les cheveux.' : 'Plus haut ! En dessous, il y aura le nez, la bouche et le menton.'; },
        montre: function (c, J, a) { var k = tete(J); moities(c, k.x, k.y, k.y + k.h, a); }, fait: 'Exact : les yeux sont à mi-hauteur de la tête !' },
      { dit: 'Trace la ligne des yeux, en trait léger : elle coupe la tête en deux moitiés.', cibles: function (J) { var k = tete(J); return [{ p: L(k.x - k.l * 0.48, k.m, k.x + k.l * 0.48, k.m), nom: 'ligne', cons: true, z: 9 }]; } },
      { dit: 'Deux yeux sur la ligne. Laisse entre eux la place d’un troisième œil.', cibles: function (J) { var k = tete(J), r = Math.max(36, k.o * 0.5); return [-1, 1].map(function (g) { return { p: E(k.x + g * r * 2, k.m, r, r * 0.62), nom: 'oeil', fond: '#ffffff', z: 2 }; }); } },
      { dit: 'Un point au milieu de chaque œil, puis les sourcils.', cibles: function (J) { var k = tete(J), r = Math.max(36, k.o * 0.5); return [-1, 1].map(function (g) { return { pt: [k.x + g * r * 2, k.m], r: r * 0.44, nom: 'pup', oeil: true, z: 3 }; }).concat([-1, 1].map(function (g) { return { p: C([[k.x + g * r * 3, k.m - r * 1.25], [k.x + g * r * 2, k.m - r * 1.65], [k.x + g * r, k.m - r * 1.3]]), nom: 'sourcil', encre: 'A', ep: 15, z: 5 }; })); } },
      { q: 'touche', dit: 'Et le bas du nez ? Touche l’endroit où il s’arrête.', bon: function (J) { var k = tete(J); return [k.x, k.m + k.h * 0.25]; },
        juge: function (x, y, J) { var k = tete(J), e = (y - k.m) / k.h; return Math.abs(e - 0.25) <= 0.07 ? true : e < 0.25 ? 'Un peu plus bas : il s’arrête à mi-chemin entre les yeux et le menton.' : 'Un peu plus haut : il faut encore la place de la bouche et du menton.'; },
        montre: function (c, J, a) { var k = tete(J); moities(c, k.x, k.m, k.y + k.h, a); }, fait: 'Oui : à peu près à mi-chemin entre les yeux et le menton.' },
      { dit: 'Dessine le nez, puis la bouche, un peu plus près du nez que du menton.', cibles: function (J) { var k = tete(J), y = k.m + k.h * 0.25; return [{ p: C([[k.x - 6, y - 78], [k.x - 26, y - 14], [k.x, y], [k.x + 28, y - 12]]), nom: 'nez', z: 3 }, { p: C([[k.x - 68, y + k.h * 0.07], [k.x - 30, y + k.h * 0.105], [k.x + 30, y + k.h * 0.105], [k.x + 68, y + k.h * 0.07]]), nom: 'bouche', encre: '#c0392f', ep: 14, z: 3 }]; } },
      { dit: 'Les oreilles : du sourcil jusqu’au bas du nez.', aide: 'En haut, le niveau des sourcils. En bas, le niveau du nez.', cibles: function (J) { var k = tete(J), a = k.m - 46, b = k.m + k.h * 0.25; return [-1, 1].map(function (g) { var x = k.x + g * k.l * 0.475; return { p: C([[x, a + 14], [x + g * 38, a], [x + g * 52, (a + b) / 2 - 20], [x + g * 28, b - 14], [x - g * 8, b]]), nom: 'oreille', fond: 'P', z: 0 }; }); } },
      { dit: 'Les cheveux : ils couvrent le haut de la tête.', cibles: function (J) { var k = tete(J), l = k.l / 2, y = k.y; return [{ p: C([[k.x - l - 6, k.m - 60], [k.x - l - 14, y + 100], [k.x - l * 0.6, y - 10], [k.x, y - 42], [k.x + l * 0.6, y - 10], [k.x + l + 14, y + 100], [k.x + l + 6, k.m - 60], [k.x + l * 0.72, y + 130], [k.x + l * 0.1, y + 92], [k.x - l * 0.7, y + 128]], true), nom: 'cheveux', fond: 'A', z: 4 }]; } }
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
      { q: 'touche', dit: 'Regarde bien : quelle forme est devant ? Touche-la.', bon: function () { return [610, 400]; }, juge: function (x, y) { return x > 505 && x < 790 && y > 255 && y < 545 ? true : 'Regarde le carré bleu : on le voit en entier. C’est lui qui cache un morceau du rond.'; },
        avant: function (c) { c.lineWidth = 9; c.lineJoin = 'round'; c.strokeStyle = K.ENCRE; K.rond(c, 430, 370, 150, '#ff9d3b'); c.beginPath(); c.arc(430, 370, 150, 0, 6.3); c.stroke(); K.boite(c, 515, 265, 260, 270, 4, '#4d9be6'); c.strokeRect(515, 265, 260, 270); },
        montre: function (c, J, a) { K.trait(c, T.G([[515, 265], [775, 265], [775, 535], [515, 535]], true).slice(0, Math.max(2, Math.round(a * 133))), '#ffe14d', 16); }, fait: 'Oui, le carré est devant : il cache un bout du rond.' },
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
      { q: 'touche', dit: 'Le rouge est en colère. Quels sourcils lui donnes-tu ? Touche-les.', bon: function () { return [660, 700]; }, juge: function (x, y) { return x > 540 && x < 780 && y > 610 ? true : x > 220 && x < 460 && y > 610 ? 'Ceux-là montent vers le milieu : c’est l’air triste. Pour la colère, ils descendent vers le nez.' : 'Choisis une des deux cartes, en bas.'; },
        avant: function (c) { duoSourcils(c, 340, 700, 1); duoSourcils(c, 660, 700, 2); }, montre: function (c, J, a) { [-1, 1].forEach(function (g) { var x = 815 + g * 52; fleche(c, x + g * 38, 300, x + g * 38 - g * 70 * a, 300 + 44 * a, '#ffe14d', 12); }); }, fait: 'Oui ! Baissés vers le nez, ils forment un V.' },
      { dit: 'À toi : dessine ces sourcils en V.', guide: 'reperes', aide: 'Pars d’en haut, sur le côté, et descends vers le nez.', cibles: [-1, 1].map(function (g) { return { p: sour(2, g), nom: 'h2', z: 2, ep: 15 }; }) },
      { dit: 'Et sa bouche : un trait serré, presque droit.', cibles: [{ p: C([[760, 500], [790, 490], [840, 490], [870, 500]]), nom: 'h2', z: 2, ep: 13 }] }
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

  // la boule : la lumière vient d'en haut à gauche
  function boule(J) { var p = J.de('boule'), b = p.length ? T.boite(p) : { cx: 480, cy: 400, l: 350, h: 350, Y: 575 }; return { x: b.cx, y: b.cy, r: (b.l + b.h) / 4, bas: b.Y }; }
  function soleilX(t) { return 480 - 340 * cos(t * 0.8); }
  var LUM = [-0.72, -0.69];
  function grille(J, f) { var b = boule(J), r = [], x, y; for (x = -b.r; x <= b.r; x += 18) for (y = -b.r; y <= b.r; y += 18) if (x * x + y * y < b.r * b.r * 0.88 && f((x * LUM[0] + y * LUM[1]) / b.r)) r.push([b.x + x, b.y + y]); return r; }
  sept.push({
    id: 'boule', titre: 'Ombre et lumière', nom: 'ta boule', intro: 'Un rond devient une boule.',
    savoir: 'Le côté tourné vers la lumière est clair, l’autre est sombre. Et l’ombre au sol part à l’opposé de la lumière.', anime: 'Le soleil bouge, l’ombre aussi !',
    teintes: { A: ['#ff8f5c', '#5fb8e8', '#9ad14b', '#d58be0'] },
    decor: function (c, t, J, o) { var x = soleilX(t), h = 120 + 26 * Math.pow(cos(t * 0.8), 2); K.ciel(c, '#cdeaf8', '#fff4dc', 560); K.boite(c, -20, 520, 1040, 320, 0, '#efd9a8'); K.boite(c, -20, 520, 1040, 10, 0, '#e4c78c'); var g = c.createRadialGradient(x, h, 30, x, h, 190); g.addColorStop(0, 'rgba(255,220,90,.9)'); g.addColorStop(1, 'rgba(255,220,90,0)'); c.fillStyle = g; c.fillRect(x - 190, h - 190, 380, 380); K.rond(c, x, h, 58, '#ffcf3d'); for (var i = 0; i < 10; i++) { var a = i * PI / 5; K.trait(c, [[x + 76 * cos(a), h + 76 * sin(a)], [x + 98 * cos(a), h + 98 * sin(a)]], '#ffb52e', 10); } },
    bouge: function (x, y, t, n, p, J) { var b = boule(J), u = (480 - soleilX(t)) / 340; if (n === 'sol') return [b.x + (x - b.x) * u, y]; if (n === 'ombre' || n === 'reflet') { var a = Math.atan2(b.y - 130, 480 - soleilX(t)) - Math.atan2(b.y - 130, 340); return rot(x, y, b.x, b.y, a); } return [x, y]; },
    etapes: [
      { dit: 'Trace un grand rond, posé sur le sable.', cibles: [{ p: E(480, 400, 175, 175), nom: 'boule', fond: 'A', plat: true, z: 1 }] },
      { q: 'touche', dit: 'Le soleil est en haut à gauche. Touche l’endroit de la boule qui reçoit le plus de lumière.', bon: function (J) { var b = boule(J); return [b.x + b.r * 0.5 * LUM[0], b.y + b.r * 0.5 * LUM[1]]; },
        juge: function (x, y, J) { var b = boule(J), u = (x - b.x) / b.r, v = (y - b.y) / b.r; return u * LUM[0] + v * LUM[1] > 0.25 && Math.abs(u * LUM[1] - v * LUM[0]) < 0.62 && Math.hypot(u, v) < 1.25 ? true : 'Suis les rayons du soleil : quel côté de la boule touchent-ils en premier ?'; },
        montre: function (c, J, a) { var b = boule(J); [-0.35, 0, 0.35].forEach(function (d) { var x0 = 215 + d * 90, y0 = 200 - d * 90, x1 = b.x + b.r * (0.8 * LUM[0] - d * 1.1 * LUM[1]), y1 = b.y + b.r * (0.8 * LUM[1] + d * 1.1 * LUM[0]); fleche(c, x0, y0, x0 + (x1 - x0) * a, y0 + (y1 - y0) * a, '#f0a020', 9); }); }, fait: 'Oui : le côté tourné vers le soleil est le plus clair.' },
      { dit: 'Laisse un petit rond de lumière à cet endroit : c’est le reflet.', cibles: function (J) { var b = boule(J); return [{ p: E(b.x + b.r * 0.46 * LUM[0], b.y + b.r * 0.46 * LUM[1], 42, 32, -90, -42), nom: 'reflet', fond: '#fffbe6', encre: 'non', plat: true, z: 3 }]; } },
      { q: 'ombre', dit: 'De l’autre côté, la lumière n’arrive pas. Fonce cette partie : va et viens avec ton crayon.', aide: 'Fonce seulement le côté opposé au soleil, en bas à droite.', fait: 'Ton rond a l’air d’une vraie boule !',
        def: function (J) { return { hach: true, clip: function (K2) { return K2.de('boule'); }, clipFixe: true, ep: 40, encre: '#4a2f6b', nom: 'ombre', z: 2 }; },
        sombre: function (J) { return grille(J, function (d) { return d < -0.32; }); }, clair: function (J) { return grille(J, function (d) { return d > 0.12; }); },
        hachures: function (J) { var b = boule(J), r = [], i; for (i = 0; i < 8; i++) { var d = b.r * (0.36 + i * 0.1), l = Math.sqrt(Math.max(0, b.r * b.r - d * d)), x = b.x - LUM[0] * d, y = b.y - LUM[1] * d; r.push([[x - LUM[1] * l, y + LUM[0] * l], [x + LUM[1] * l, y - LUM[0] * l]]); } return r; } },
      { q: 'touche', dit: 'Et l’ombre sur le sol : de quel côté de la boule tombe-t-elle ? Touche le sable.', bon: function (J) { var b = boule(J); return [b.x + b.r + 40, b.bas + 14]; },
        juge: function (x, y, J) { var b = boule(J); return y < 505 ? 'Touche le sable, à côté de la boule.' : x > b.x + 45 ? true : 'La boule arrête la lumière. L’ombre tombe donc du côté opposé au soleil.'; },
        montre: function (c, J, a) { var b = boule(J); fleche(c, 215, 190, 215 + (b.x + b.r * 1.35 - 215) * a, 190 + (b.bas + 5 - 190) * a, '#f0a020', 9); }, fait: 'Oui, à l’opposé du soleil.' },
      { dit: 'Trace cette ombre : un ovale couché, qui part de sous la boule.', cibles: function (J) { var b = boule(J); return [{ p: E(b.x + b.r * 0.85, b.bas + 6, b.r * 1.02, 34), nom: 'sol', fond: '#a5855c', encre: '#8a6a45', ep: 5, plat: true, z: 0 }]; } }
    ]
  });

  // trois arbres de même taille, de plus en plus loin : pieds et cimes filent vers le même point de l'horizon (810, 330)
  var HOR = 330, ARB = [[210, 690, 1], [510, 510, 0.5], [660, 420, 0.25]];
  function arbre(k, z, fin) { var a = ARB[k], s = a[2], cy = a[1] - 335 * s; return [{ p: L(a[0], a[1], a[0], cy + 130 * s), nom: 't' + k, encre: '#8a5a3c', ep: 54 * s, z: z }, { p: E(a[0], cy, 128 * s, 145 * s), nom: 'f' + k, fond: K.mele('#5fb35a', '#bfe3d2', fin), ep: Math.max(5, 10 * Math.sqrt(s)), z: z + 0.5 }]; }
  sept.push({
    id: 'loin', titre: 'Près et loin', nom: 'ton allée d’arbres', intro: 'Plus c’est loin, plus ça paraît petit.',
    savoir: 'Quand deux arbres ont la même taille, le plus loin paraît plus petit. Sur la feuille, son pied est plus près de l’horizon.', anime: 'Bonne promenade !',
    decor: function (c, t, J, o) {
      K.ciel(c, '#a9dcf6', '#fff6df', 340); K.nuage(c, 640 + 16 * sin(t * 0.4), 90, 0.8); K.nuage(c, 860 - 10 * sin(t * 0.4), 160, 0.5); c.fillStyle = '#b5dc8a'; c.fillRect(-10, HOR, 1020, 480); c.fillStyle = '#c6e59f'; c.fillRect(-10, HOR, 1020, 60); K.poly(c, [[806, HOR], [814, HOR], [980, 810], [430, 810]], '#f0d9a6');
      if (!o.fini) { c.setLineDash([5, 15]); K.trait(c, [[210, 690], [810, 330]], 'rgba(43,33,64,.38)', 5); K.trait(c, [[210, 210], [810, 330]], 'rgba(43,33,64,.38)', 5); c.setLineDash([]); K.trait(c, [[-10, HOR], [1010, HOR]], '#6fa95c', 5); }
      if (o.t !== undefined) { var u = (t * 0.11) % 1, s = 1 / (1 + u * 7), x = 810 - 100 * s, y = HOR + 430 * s, h = 230 * s, p = 0.14 * h * sin(t * 9); K.trait(c, [[x, y - h * 0.4], [x - p, y]], '#46527e', h * 0.11); K.trait(c, [[x, y - h * 0.4], [x + p, y]], '#46527e', h * 0.11); K.boite(c, x - h * 0.14, y - h * 0.78, h * 0.28, h * 0.44, h * 0.1, '#ef5b4c'); K.rond(c, x, y - h * 0.88, h * 0.14, '#7a4a30'); K.poly(c, [[x - h * 0.2, y - h * 0.92], [x + h * 0.2, y - h * 0.92], [x, y - h * 1.12]], '#ffc83d'); }
    },
    bouge: function (x, y, t, n) { if (n[0] === 'v') { var u = Math.sin(t * 6) * 10 * dep(t); var c0 = n === 'v1' ? 640 : 760; return [x + 30 * sin(t * 0.5), y - (Math.abs(x - c0) > 14 ? u : 0) + 8 * sin(t)]; } var a = ARB[+n[1]], h = Math.max(0, (a[1] - y) / 480); return n[0] === 'f' ? [x + 18 * h * sin(t * 1.5 + a[0]) * dep(t), y] : [x, y]; },
    etapes: [
      { dit: 'Un arbre tout près de nous. Le tronc d’abord, puis le feuillage : c’est grand !', cibles: arbre(0, 5, 0) },
      { q: 'touche', dit: 'Un arbre pareil, mais plus loin dans l’allée. Où poser son pied ? Touche l’herbe.', bon: function () { return [510, 510]; }, juge: function (x, y) { return y < 325 ? 'Là, c’est le ciel : l’arbre volerait ! Son pied reste sur l’herbe.' : y < 610 ? true : 'Ici, il serait aussi près que le premier. Plus loin veut dire plus haut sur l’herbe, vers l’horizon.'; },
        montre: function (c, J, a) { fleche(c, 210, 690, 210 + 300 * a, 690 - 180 * a, '#e2574c', 10); }, fait: 'Oui : plus près de la ligne d’horizon.' },
      { dit: 'Dessine cet arbre entre les deux lignes. Il paraît deux fois plus petit.', aide: 'Son pied touche la ligne du bas, sa cime touche la ligne du haut.', cibles: arbre(1, 3, 0.25) },
      { dit: 'Et le dernier, très loin : encore deux fois plus petit.', guide: 'reperes', aide: 'Reste bien entre les deux lignes pointillées.', cibles: arbre(2, 1, 0.5) },
      { q: 'touche', dit: 'En vrai, les trois arbres sont aussi hauts. Touche celui qui est le plus loin.', bon: function () { return [660, 336]; }, juge: function (x, y) { return Math.hypot(x - 660, y - 350) < 95 ? true : 'Cherche celui qui paraît le plus petit et dont le pied est le plus près de l’horizon.'; }, montre: function (c, J, a) { c.strokeStyle = '#e2574c'; c.lineWidth = 9; c.beginPath(); c.arc(660, 350, 95, 0, 6.29 * a); c.stroke(); }, fait: 'Exact ! Loin, donc petit sur le dessin.' },
      { dit: 'Deux oiseaux dans le ciel : un grand, tout près, et un petit, plus loin.', cibles: [{ p: C([[560, 165], [595, 125], [640, 160]]).concat(C([[640, 160], [685, 125], [720, 165]])), nom: 'v1', z: 6 }, { p: C([[730, 225], [745, 208], [762, 222]]).concat(C([[762, 222], [779, 208], [794, 225]])), nom: 'v2', z: 6, ep: 6 }] }
    ]
  });

  // les rails : le point de fuite est choisi par l'enfant, tout le reste en dépend
  function fuite(J) { return J.val[1] ? [Math.max(330, Math.min(670, J.val[1][0])), hz(J)] : [500, hz(J)]; }
  function hz(J) { var p = J.de('hor'); return p.length ? T.boite(p).cy : 300; }
  function surRail(J, g, y) { var f = fuite(J), x = g < 0 ? 190 : 810; return x + (f[0] - x) * (770 - y) / (770 - f[1]); }
  function profondeur(J, z) { var h = hz(J); return h + (770 - h) / z; }
  sept.push({
    id: 'rails', titre: 'Le point de fuite', nom: 'ta voie ferrée', intro: 'Des rails qui filent jusqu’à l’horizon.',
    savoir: 'En vrai, les rails ne se touchent jamais : ils sont parallèles. Sur le dessin, ils se rejoignent au point de fuite, sur la ligne d’horizon.', anime: 'Attention, le train arrive !',
    decor: function (c, t, J) { var h = hz(J); K.ciel(c, '#ffd9b0', '#fff3dd', h); K.rond(c, 790, h - 40, 60, '#ffb35c'); K.poly(c, [[-10, h], [120, h - 90], [240, h - 30], [330, h - 110], [470, h]], '#c5a6c9'); K.poly(c, [[600, h], [700, h - 60], [800, h - 20], [900, h - 100], [1010, h]], '#d3b5d1'); c.fillStyle = '#dcc27f'; c.fillRect(-10, h, 1020, 820); c.fillStyle = '#e6d197'; c.fillRect(-10, h, 1020, 44); [[70, 560], [940, 520], [40, 740], [960, 700], [130, 440], [860, 430]].forEach(function (q) { K.herbe(c, q[0], q[1], (q[1] - h) / 260, '#a88f4e', t); }); },
    devant: function (c, t, J, o) {
      if (o.t === undefined) return; var u = (t * 0.16) % 1.25, z = 26 * Math.pow(1 - Math.min(1, u), 2) + 1.28; if (u > 1.12) return; var y = profondeur(J, z), l = surRail(J, 1, y) - surRail(J, -1, y), x = (surRail(J, 1, y) + surRail(J, -1, y)) / 2, w = l * 0.98, H = w * 0.98; if (w < 6) return;
      c.save(); c.translate(x, y); c.scale(w / 200, w / 200); if (u > 0.98) c.globalAlpha = Math.max(0, 1 - (u - 0.98) / 0.14); K.rond(c, 0, 0, 105, 'rgba(43,33,64,.25)', 9); K.boite(c, -104, -204, 208, 200, 40, K.ENCRE); K.boite(c, -96, -196, 192, 184, 34, '#e2473c'); K.boite(c, -96, -84, 192, 26, 0, '#fff3d6'); K.boite(c, -74, -176, 148, 74, 18, K.ENCRE); K.boite(c, -67, -169, 134, 60, 14, '#bfe6f8'); K.rond(c, -60, -36, 17, '#ffe98a'); K.rond(c, 60, -36, 17, '#ffe98a'); K.boite(c, -84, -14, 168, 16, 6, '#4a4560'); [-1, 1].forEach(function (g) { K.boite(c, g * 80 - 14, -6, 28, 16, 5, K.ENCRE); }); c.restore();
    },
    etapes: [
      { dit: 'La ligne d’horizon : là où le ciel et la terre se touchent. Trace-la bien droite.', cibles: [{ p: L(40, 300, 960, 300), nom: 'hor', ep: 6, encre: '#8d6f4a', z: 0 }] },
      { q: 'touche', dit: 'Choisis ton point de fuite : touche la ligne d’horizon, vers le milieu.', bon: function (J) { return [500, hz(J)]; }, juge: function (x, y, J) { return Math.abs(y - hz(J)) > 48 ? 'Le point de fuite est sur la ligne d’horizon, ni au-dessus, ni en dessous.' : x < 280 || x > 720 ? 'C’est bien sur l’horizon. Rapproche-toi encore du milieu.' : true; },
        montre: function (c, J, a) { var h = hz(J); K.trait(c, [[330, h], [330 + 340 * a, h]], '#e2574c', 12); }, fait: 'Voilà ton point de fuite !' },
      { dit: 'Les deux rails : ils partent d’en bas et filent tous les deux vers ce point.', aide: 'Vise le point de fuite, tout droit.', cibles: function (J) { var f = fuite(J); return [-1, 1].map(function (g) { return { p: L(g < 0 ? 190 : 810, 770, f[0] + g * 5, f[1] + 6), nom: 'rail', encre: '#5b5f78', ep: 13, z: 2 }; }); } },
      { dit: 'Les traverses, sous les rails : les plus proches d’abord, bien longues.', cibles: function (J) { return [1.06, 1.35].map(function (z) { var y = profondeur(J, z), e = 34 / z; return { p: L(surRail(J, -1, y) - e, y, surRail(J, 1, y) + e, y), nom: 'trav', encre: '#8a5a3c', ep: 34 / z, z: 1 }; }); } },
      { dit: 'Puis celles du fond : de plus en plus courtes, de plus en plus serrées.', guide: 'reperes', aide: 'D’un rail à l’autre, en dépassant un tout petit peu.', cibles: function (J) { return [1.8, 2.5, 3.8].map(function (z) { var y = profondeur(J, z), e = 34 / z; return { p: L(surRail(J, -1, y) - e, y, surRail(J, 1, y) + e, y), nom: 'trav', encre: '#8a5a3c', ep: 34 / z, z: 1 }; }); } },
      { dit: 'Des poteaux au bord de la voie : le plus loin est le plus petit.', cibles: function (J) { return [1.25, 2.1, 3.9].map(function (z) { var y = profondeur(J, z), f = fuite(J), x = f[0] - (f[0] - 60) / z; return { p: L(x, y, x, y - 620 / z), nom: 'poteau', encre: '#6b4630', ep: 26 / z + 3, z: 3 }; }); } }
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
