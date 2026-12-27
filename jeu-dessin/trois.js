// J'apprends à dessiner : un même sujet, trois façons de le dessiner, de la plus simple à la plus fournie. Même format que lecons.js.
// La première façon va dans la série 4, la deuxième dans la 7, la troisième dans la 9 ; « trois » dit le sujet, et la carte les montre côte à côte, toutes ouvertes.
(function () {
  'use strict';
  var T = window.Trait, P = window.Peinture, LE = window.Lecons, K = P.K, E = T.E, G = T.G, C = T.C, sin = Math.sin, cos = Math.cos, PI = Math.PI;
  function L(a, b, c, d) { return G([[a, b], [c, d]]); }
  function dep(t) { return Math.min(1, t / 0.8); }
  function cligne(t) { var u = (t + 1.4) % 3.2; return u < 0.16 ? Math.max(0.1, Math.abs(u - 0.08) / 0.08) : 1; }
  function ferme(p) { p.ferme = true; return p; }
  function suite(l) { return l.reduce(function (r, p) { return r.concat(r.length ? C(p).slice(1) : C(p)); }, []); }
  function tour(l) { var p = suite(l), a = p[0], b = p[p.length - 1]; if (T.dist(a, b) > 8) p = p.concat(L(b[0], b[1], a[0], a[1]).slice(1)); return ferme(p); }                                          // un contour fermé fait de plusieurs courbes : les pointes restent pointues
  function miroir(p) { var r = p.map(function (q) { return [1000 - q[0], q[1]]; }); return r; }
  function feuille(x, y, l, a, w) { var u = [cos(a), sin(a)], v = [-u[1], u[0]], b = [x + u[0] * l, y + u[1] * l], m = l * 0.45; return tour([[[x, y], [x + u[0] * m + v[0] * w, y + u[1] * m + v[1] * w], b], [b, [x + u[0] * m - v[0] * w, y + u[1] * m - v[1] * w], [x, y]]]); }
  function membre(p, nom, coul, ep, z) { return { p: p, nom: nom, encre: '#2b2140', ep: ep + 14, z: z, dessus: function (c, J, q, t, mv, o) { q.s.map(mv).forEach(function (s) { c.strokeStyle = P.teinte(J, coul, o.choix); c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; c.beginPath(); P.trace(c, s); c.stroke(); }); } }; }
  function bandes(p, ep) { var b = T.boite(p), r = [], y, x, g, d; for (y = b.y + ep * 0.4; y < b.Y - 4; y += ep * 0.8) { g = d = null; for (x = b.x; x <= b.X; x += 4) if (T.dedans([x, y], p)) { if (g === null) g = x; d = x; } if (g !== null && d - g > 6) r.push([[g + 3, y], [d - 3, y]]); } return r; }
  function ombre(o, zone) {
    var clip = function () { return zone; }; o.q = 'ombre'; o.ep = o.ep || 34; o.suite = o.suite || ['Continue, il reste un peu de clair.', 'Encore un petit coin !'];
    o.def = function () { return { hach: true, clip: clip, ep: o.ep, encre: '#2a2050', nom: o.nom || 'ombre', z: o.z || 8 }; };
    o.hachures = function () { return bandes(zone, o.ep); }; o.sombre = function () { return bandes(zone, o.ep).reduce(function (r, s) { return r.concat(T.reech(s, 26)); }, []); }; o.clair = function () { return [[-900, -900]]; }; return o;
  }
  function pre(c, y, t, f) { K.colline(c, y, 14, 0.5, f || '#a9d98a'); [60, 210, 385, 610, 790, 930].forEach(function (x, i) { K.herbe(c, x, y + 55 + (i * 37) % 60, 1, '#7dbb62', t); }); }
  function balance(x, y, t) { var h = Math.max(0, (740 - y) / 600); return [x + 26 * h * h * sin(t * 1.5) * dep(t), y]; }
  function saute(x, y, t) { return [x, y - 46 * Math.abs(sin(t * 3)) * dep(t)]; }
  function remue(cx, cy) { return function (x, y, t, n) { if (n !== 'queue') return [x, y + 3 * sin(t * 2.4) * dep(t)]; var a = 0.16 * sin(t * 9) * dep(t), u = x - cx, v = y - cy; return [cx + u * cos(a) - v * sin(a), cy + u * sin(a) + v * cos(a)]; }; }
  function vol(x, y, t, n) { var h = 22 * sin(t * 2.2) * dep(t); if (n === 'aile') h += (y < 400 ? (400 - y) : 0) * 0.28 * sin(t * 9) * dep(t); return [x, y + h]; }
  function range(sujet, l) { [4, 7, 9].forEach(function (a, i) { l[i].trois = sujet; l[i].age = a; LE[a].push(l[i]); }); }

  /* ═════════════ la fleur ═════════════ */
  function petale(i, n, r, x, y, a, b) { var u = i * 2 * PI / n - PI / 2; return E(x + r * cos(u), y + r * sin(u), a, b, undefined, u + PI / 2); }
  function spirale(x, y, r, tours) { var p = [], i, n = tours * 14; for (i = 0; i <= n; i++) { var a = i / 14 * 2 * PI, q = 10 + (r - 10) * i / n; p.push([x + q * cos(a), y + 0.74 * q * sin(a)]); } return C(p); }
  var ROSES = ['#e2476b', '#ff9fc4', '#ffc83d', '#fff1dc'], TIGE = '#4f9a4a';
  range('fleur', [{
    id: 'marguerite', titre: 'La marguerite', nom: 'ta marguerite', intro: 'Un rond au milieu, des pétales tout autour !',
    savoir: 'Autour d’un rond, on répète la même forme en tournant : voilà une fleur.', anime: 'Ta fleur danse dans le vent !', teintes: { A: ['#ffffff', '#ff9fc4', '#b9a4f0', '#8fd0f0'], B: ['#ffc83d', '#ff8f3d', '#8a5a3c'] },
    decor: function (c, t) { K.ciel(c, '#bfe6fb', '#f3fbff'); K.nuage(c, 130 + 12 * sin(t * 0.4), 130, 0.9); K.rond(c, 880, 110, 58, '#ffd24d'); pre(c, 690, t); }, bouge: balance,
    etapes: [
      { dit: 'Un rond au milieu : c’est le cœur de la fleur.', cibles: [{ p: E(500, 290, 78, 78), nom: 'coeur', fond: 'B', z: 3 }] },
      { dit: 'Des pétales tout autour. Fais un ovale à chaque fois.', aide: 'Pars du cœur, éloigne-toi, puis reviens.', fait: 'Quelle belle fleur !', cibles: [0, 1, 2, 3, 4, 5].map(function (i) { return { p: petale(i, 6, 152, 500, 290, 62, 82), nom: 'petale', fond: 'A', z: 2 }; }) },
      { dit: 'La tige : un grand trait qui descend.', cibles: [{ p: C([[500, 520], [506, 620], [496, 745]]), nom: 'tige', encre: TIGE, ep: 24, z: 0 }] },
      { dit: 'Deux feuilles, une de chaque côté.', aide: 'Pars de la tige, va jusqu’à la pointe, et reviens.', cibles: [{ p: feuille(500, 700, 210, -0.5, 52), nom: 'feuille', fond: '#6fbf5f', z: 1 }, { p: feuille(500, 720, 210, PI + 0.45, 52), nom: 'feuille', fond: '#6fbf5f', z: 1 }] }
    ]
  }, {
    id: 'tulipe', titre: 'La tulipe', nom: 'ta tulipe', intro: 'Trois pétales qui se cachent les uns les autres.',
    savoir: 'On dessine d’abord ce qui est devant. Ce qui est derrière s’arrête quand il le touche.', anime: 'Ta tulipe se balance !', teintes: { A: ['#e2473c', '#ffc83d', '#b06fd6', '#ff8fb0'] },
    decor: function (c, t) { K.ciel(c, '#a9dcf6', '#fdf6dc'); K.nuage(c, 740 - 14 * sin(t * 0.3), 120, 1); [['#e2473c', 640], ['#ffc83d', 665], ['#b06fd6', 692]].forEach(function (q, i) { K.colline(c, q[1], 5, i, '#7dbb62'); for (var x = 20 + i * 18; x < 1000; x += 54) K.rond(c, x, q[1] - 2, 11, q[0], 14); }); pre(c, 725, t); }, bouge: balance,
    etapes: [
      { dit: 'Le pétale de devant : une goutte, pointue en haut.', cibles: [{ p: tour([[[500, 170], [582, 280], [585, 390], [500, 470]], [[500, 470], [415, 390], [418, 280], [500, 170]]]), nom: 'petale', fond: 'A', z: 4 }] },
      { dit: 'Un pétale à gauche. Il se cache derrière le premier.', aide: 'Pars du bas, arrondis bien le ventre, et finis en pointe.', cibles: [{ p: tour([[[490, 468], [370, 430], [330, 310], [362, 178]], [[362, 178], [440, 230], [470, 330], [490, 468]]]), nom: 'petale', fond: 'A-', z: 3 }] },
      { dit: 'Et le même à droite, comme dans un miroir.', guide: 'reperes', cibles: [{ p: ferme(miroir(tour([[[490, 468], [370, 430], [330, 310], [362, 178]], [[362, 178], [440, 230], [470, 330], [490, 468]]]))), nom: 'petale', fond: 'A-', z: 3 }] },
      { dit: 'La tige descend, un peu courbée.', cibles: [{ p: C([[500, 476], [512, 600], [498, 750]]), nom: 'tige', encre: TIGE, ep: 22, z: 0 }] },
      { dit: 'Deux longues feuilles, comme des lames.', aide: 'Pars du pied, monte jusqu’à la pointe, et redescends.', guide: 'reperes', cibles: [{ p: feuille(498, 740, 330, -1.02, 44), nom: 'feuille', fond: '#6fbf5f', z: 1 }, { p: feuille(498, 740, 290, PI + 0.98, 44), nom: 'feuille', fond: '#5fae52', z: 1 }] },
      { dit: 'Une ligne au milieu de chaque feuille : c’est la nervure.', guide: 'reperes', cibles: [{ p: L(520, 700, 640, 505), nom: 'feuille', encre: '#3f8340', ep: 7, z: 2 }, { p: L(478, 706, 368, 545), nom: 'feuille', encre: '#3f8340', ep: 7, z: 2 }] }
    ]
  }, {
    id: 'rose', titre: 'La rose', nom: 'ta rose', intro: 'Tout part d’une spirale. Ensuite, les pétales l’enveloppent.',
    savoir: 'Une rose se dessine de l’intérieur vers l’extérieur : une spirale, puis des pétales de plus en plus grands.', anime: 'Ta rose se balance doucement.', teintes: { A: ROSES },
    decor: function (c, t) { K.ciel(c, '#f7dce6', '#fff7ec'); K.boite(c, 90, 60, 820, 690, 26, '#fffaf2'); [[150, 130], [850, 150], [160, 660], [840, 640]].forEach(function (q, i) { K.rond(c, q[0], q[1], 9 + 2 * sin(t * 2 + i), '#f3c9d6'); }); }, bouge: balance,
    etapes: [
      { dit: 'Un ovale couché : le haut de la rose, vu un peu d’en haut.', cibles: [{ p: E(500, 205, 100, 72), nom: 'rose', fond: 'A', z: 6 }] },
      { dit: 'Dedans, une spirale : pars du centre et tourne en t’éloignant.', aide: 'Deux tours environ, sans toucher la ligne d’avant.', cibles: [{ p: spirale(500, 205, 74, 2), nom: 'rose', encre: 'A-', ep: 8, z: 7 }] },
      { dit: 'Deux grands pétales forment une coupe. Ils se croisent devant.', aide: 'Pars du bord de l’ovale, descends jusqu’au pied, et remonte en biais.', cibles: [{ p: tour([[[400, 205], [376, 300], [420, 395], [505, 430]], [[505, 430], [560, 380], [545, 320]], [[545, 320], [470, 262], [400, 205]]]), nom: 'rose', fond: 'A', z: 5 }, { p: tour([[[600, 205], [628, 300], [590, 390], [505, 430]], [[505, 430], [462, 350], [500, 262], [600, 205]]]), nom: 'rose', fond: 'A', z: 4 }] },
      { dit: 'Deux pétales s’ouvrent sur les côtés.', guide: 'reperes', cibles: [{ p: tour([[[402, 215], [330, 165], [262, 215]], [[262, 215], [285, 330], [360, 405], [470, 425]], [[470, 425], [385, 330], [402, 215]]]), nom: 'rose', fond: 'A-', z: 3 }, { p: tour([[[598, 215], [672, 165], [740, 215]], [[740, 215], [716, 330], [640, 405], [535, 425]], [[535, 425], [622, 330], [598, 215]]]), nom: 'rose', fond: 'A-', z: 3 }] },
      { dit: 'Sous la fleur, trois petites feuilles pointues : les sépales.', guide: 'reperes', cibles: [{ p: feuille(500, 425, 120, 2.55, 20), nom: 'tige', fond: '#5fae52', z: 5 }, { p: feuille(505, 425, 120, 0.6, 20), nom: 'tige', fond: '#5fae52', z: 5 }] },
      { dit: 'La tige, puis deux épines.', guide: 'reperes', cibles: [{ p: C([[503, 432], [520, 560], [500, 735]]), nom: 'tige', encre: TIGE, ep: 18, z: 0 }, { p: G([[522, 520], [566, 505], [522, 552]]), nom: 'tige', fond: TIGE, ep: 7, z: 1 }, { p: G([[508, 630], [462, 612], [506, 662]]), nom: 'tige', fond: TIGE, ep: 7, z: 1 }] },
      { dit: 'Deux feuilles, avec leur nervure.', guide: 'reperes', cibles: [{ p: feuille(515, 600, 210, -0.35, 52), nom: 'tige', fond: '#6fbf5f', z: 2 }, { p: feuille(503, 700, 210, PI + 0.4, 52), nom: 'tige', fond: '#6fbf5f', z: 2 }, { p: L(540, 592, 690, 536), nom: 'tige', encre: '#3f8340', ep: 6, z: 3 }, { p: L(478, 690, 332, 628), nom: 'tige', encre: '#3f8340', ep: 6, z: 3 }] },
      ombre({ dit: 'La lumière vient de gauche. Fonce le côté droit de la coupe.', aide: 'Va et viens doucement, sans sortir du pétale.', trop: 'Là, la rose est en pleine lumière.', fait: 'Ta rose prend du volume !', nom: 'rose' }, C([[600, 215], [626, 300], [590, 388], [510, 428], [540, 380], [580, 300]], true))
    ]
  }]);

  /* ═════════════ l'oiseau ═════════════ */
  range('oiseau', [{
    id: 'poussin', titre: 'Le poussin', nom: 'ton poussin', intro: 'Un gros rond tout doux, et le voilà !',
    savoir: 'Le bec est un triangle. Il se place entre les deux yeux, un peu plus bas.', anime: 'Piou, piou ! Il sautille !', teintes: { A: ['#ffd447', '#fff1c2', '#ffa94d', '#8fd0f0'] },
    decor: function (c, t) { K.ciel(c, '#c9ecfb', '#fffbe8'); K.nuage(c, 770 + 12 * sin(t * 0.4), 120, 0.9); pre(c, 660, t); K.rond(c, 500, 722, 200, 'rgba(43,33,64,.14)', 18); }, bouge: saute, cligne: cligne,
    etapes: [
      { dit: 'Un très grand rond : c’est tout son corps !', cibles: [{ p: E(500, 390, 220, 205), nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'Deux points pour les yeux.', cibles: [{ pt: [415, 335], r: 21, nom: 'corps', oeil: true, z: 3 }, { pt: [585, 335], r: 21, nom: 'corps', oeil: true, z: 3 }] },
      { dit: 'Le bec : un triangle, la pointe en bas.', cibles: [{ p: G([[440, 385], [560, 385], [500, 465]], true), nom: 'corps', fond: '#ff8f3d', z: 3 }] },
      { dit: 'Deux petites ailes, comme des gouttes.', aide: 'Arrondis vers le bas, puis remonte.', cibles: [{ p: C([[292, 370], [205, 420], [190, 500], [262, 500], [318, 455]], true), nom: 'aile', fond: 'A-', z: 2 }, { p: C([[708, 370], [795, 420], [810, 500], [738, 500], [682, 455]], true), nom: 'aile', fond: 'A-', z: 2 }] },
      { dit: 'Deux pattes : des traits bien droits.', cibles: [{ p: L(430, 588, 430, 715), nom: 'patte', encre: '#ff8f3d', ep: 20, z: 0 }, { p: L(570, 588, 570, 715), nom: 'patte', encre: '#ff8f3d', ep: 20, z: 0 }] },
      { dit: 'Et une petite houppette sur la tête !', aide: 'Monte, puis redescends.', cibles: [{ p: C([[455, 190], [430, 110], [500, 130], [540, 70], [560, 130], [540, 192]]), nom: 'corps', encre: 'A-', ep: 16, z: 0 }] }
    ]
  }, {
    id: 'rougegorge', titre: 'Le rouge-gorge', nom: 'ton rouge-gorge', intro: 'Une grosse goutte posée sur une branche.',
    savoir: 'De profil, le corps de beaucoup d’oiseaux ressemble à une goutte : ronde devant, pointue vers la queue.', anime: 'Il sautille sur sa branche !', teintes: { A: ['#9a7355', '#7f8fa8', '#6f9a6a', '#c9a06a'], B: ['#e8622f', '#ffc83d', '#49b6e8', '#e2476b'] },
    decor: function (c, t) { K.ciel(c, '#dcecf6', '#ffffff'); K.colline(c, 700, 16, 0.4, '#f4f8fb'); K.sapin(c, 130, 700, 2, '#8fb8a4'); K.sapin(c, 880, 712, 2.4, '#7fae98'); for (var i = 0; i < 16; i++) K.rond(c, (i * 137) % 1000 + 12 * sin(t + i), (i * 91 + t * 40) % 760, 6, '#ffffff'); },
    bouge: function (x, y, t, n) { return n === 'branche' ? [x, y] : saute(x, y, t * 0.8); }, cligne: cligne,
    etapes: [
      { dit: 'La branche : un long trait, un peu tordu.', cibles: [{ p: C([[80, 668], [380, 640], [660, 652], [930, 612]]), nom: 'branche', encre: '#7a5236', ep: 30, z: 0 }] },
      { dit: 'Le corps : une goutte. Ronde à droite, pointue à gauche.', cibles: [{ p: tour([[[300, 500], [430, 330], [530, 215], [640, 195], [720, 270], [725, 400], [650, 520], [520, 562], [400, 545], [300, 500]]]), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'La gorge et le ventre : une grande tache arrondie.', aide: 'Pars du dessus de l’œil, suis le ventre, et remonte par l’intérieur.', guide: 'reperes', cibles: [{ p: C([[650, 212], [712, 275], [718, 390], [650, 505], [560, 520], [560, 420], [580, 320], [600, 245]], true), nom: 'corps', fond: 'B', encre: 'B-', ep: 6, z: 3 }] },
      { dit: 'Le bec, pointu, et l’œil.', cibles: [{ p: G([[712, 255], [800, 285], [724, 312]]), nom: 'corps', fond: '#4a4048', z: 1 }, { pt: [652, 278], r: 17, nom: 'corps', oeil: true, z: 5 }] },
      { dit: 'L’aile, couchée sur le côté.', aide: 'Elle est ronde vers la tête et pointue vers la queue.', guide: 'reperes', cibles: [{ p: tour([[[545, 330], [560, 420], [470, 505], [270, 535]], [[270, 535], [390, 400], [470, 335], [545, 330]]]), nom: 'corps', fond: 'A-', z: 4 }] },
      { dit: 'Deux plumes sur l’aile.', guide: 'reperes', cibles: [{ p: C([[520, 390], [450, 460], [350, 502]]), nom: 'corps', ep: 7, z: 5 }, { p: C([[475, 365], [420, 425], [345, 470]]), nom: 'corps', ep: 7, z: 5 }] },
      { dit: 'La queue, puis les deux pattes.', guide: 'reperes', cibles: [{ p: G([[340, 505], [165, 560], [185, 612], [385, 542]]), nom: 'corps', fond: 'A-', z: 1 }, { p: L(530, 560, 522, 640), nom: 'corps', encre: '#5a3a30', ep: 10, z: 1 }, { p: L(600, 545, 606, 640), nom: 'corps', encre: '#5a3a30', ep: 10, z: 1 }] }
    ]
  }, {
    id: 'colibri', titre: 'Le colibri', nom: 'ton colibri', intro: 'Il vole sur place devant une fleur. On construit d’abord !',
    savoir: 'Pour un animal en mouvement, trace d’abord la ligne de son corps. Ici, elle penche : c’est elle qui le fait voler.', anime: 'Ses ailes battent à toute vitesse !', teintes: { A: ['#2f9e6e', '#3f8fd0', '#8e63d6', '#e2733c'], B: ['#e2476b', '#ffc83d', '#49d0c0', '#b06fd6'] },
    decor: function (c, t) { K.ciel(c, '#d6f0e4', '#fbfbe6'); K.rond(c, 90, 700, 190, '#a9d9a4'); K.rond(c, 260, 780, 170, '#92ca92'); K.trait(c, [[1010, 520], [960, 360], [940, 230]], '#4f9a4a', 14); K.poly(c, [[860, 150], [905, 205], [965, 240], [985, 190], [975, 130], [925, 95]], '#ff7a5c'); K.rond(c, 893, 150, 26, '#ffb199', 44); },
    bouge: vol, cligne: cligne,
    etapes: [
      { dit: 'Deux ovales légers : la tête, et le corps qui penche.', cibles: [{ p: E(622, 232, 70, 64), nom: 'k', cons: true, z: 9 }, { p: E(520, 385, 88, 158, undefined, 0.5), nom: 'k', cons: true, z: 9 }] },
      { dit: 'Le contour fait le tour des deux ovales, d’une seule ligne.', aide: 'Pars du bec, passe sur la tête, descends le dos, et remonte par le ventre.', cibles: [{ p: tour([[[694, 226], [655, 172], [585, 178], [510, 262], [430, 390], [408, 520]], [[408, 520], [510, 500], [600, 410], [645, 320], [694, 226]]]), nom: 'corps', fond: 'A', z: 3 }] },
      { dit: 'Un bec très long et très fin, jusqu’à la fleur.', cibles: [{ p: L(692, 222, 884, 158), nom: 'corps', encre: '#3a2a3a', ep: 12, z: 2 }] },
      { dit: 'La gorge brillante, et l’œil.', guide: 'reperes', cibles: [{ p: C([[684, 240], [655, 320], [590, 335], [575, 285], [625, 250]], true), nom: 'corps', fond: 'B', encre: 'B-', ep: 6, z: 4 }, { pt: [640, 215], r: 14, nom: 'corps', oeil: true, z: 5 }] },
      { dit: 'L’aile de devant monte loin derrière lui.', aide: 'De l’épaule à la pointe, puis reviens en arrondissant.', cibles: [{ p: tour([[[570, 300], [460, 190], [250, 80]], [[250, 80], [300, 230], [400, 340], [505, 385]], [[505, 385], [560, 350], [570, 300]]]), nom: 'aile', fond: 'A-', z: 6 }] },
      { dit: 'L’autre aile est derrière : on n’en voit que le haut.', guide: 'reperes', cibles: [{ p: tour([[[560, 240], [500, 130], [478, 30]], [[478, 30], [600, 90], [650, 190]]]), nom: 'aile', fond: 'A+', z: 1 }] },
      { dit: 'Les longues plumes : des lignes, de l’épaule vers le bord.', guide: 'reperes', cibles: [{ p: C([[530, 310], [430, 230], [292, 150]]), nom: 'aile', ep: 6, z: 7 }, { p: C([[520, 332], [430, 285], [322, 228]]), nom: 'aile', ep: 6, z: 7 }, { p: C([[515, 356], [440, 328], [375, 298]]), nom: 'aile', ep: 6, z: 7 }] },
      { dit: 'La queue s’ouvre comme un éventail.', guide: 'reperes', cibles: [{ p: G([[425, 480], [300, 640], [355, 640], [385, 690], [425, 640], [480, 650], [490, 495]], true), nom: 'corps', fond: 'A-', z: 2 }] },
      ombre({ dit: 'La lumière vient d’en haut. Fonce le dessous du ventre.', aide: 'Va et viens le long du ventre.', trop: 'Le dos, lui, est éclairé.', fait: 'Il a l’air vivant !', nom: 'corps', ep: 30, z: 4 }, C([[640, 330], [600, 412], [515, 498], [420, 515], [500, 455], [570, 370]], true))
    ]
  }]);

  /* ═════════════ le chien ═════════════ */
  var CHIEN = ['#d99a5b', '#f3e3c8', '#6b5a58', '#a9b0c0'], TACHE = ['#8a5a3c', '#3a3038', '#ffffff', '#e2733c'];
  range('chien', [{
    id: 'chien', titre: 'La tête du chien', nom: 'ton chien', intro: 'Un rond, et deux oreilles qui tombent !',
    savoir: 'Les oreilles changent tout : pointues pour un chat, tombantes pour ce chien.', anime: 'Ouaf ! Il est content !', teintes: { A: CHIEN, B: TACHE },
    decor: function (c, t) { c.fillStyle = '#cfe9f7'; c.fillRect(-10, -10, 1020, 820); c.fillStyle = '#bfe0f2'; for (var x = 0; x < 1000; x += 120) c.fillRect(x, -10, 60, 820); c.fillStyle = '#e7c79a'; c.fillRect(-10, 690, 1020, 130); c.save(); c.translate(150 + 14 * sin(t * 2), 725); K.boite(c, -52, -11, 104, 22, 10, '#fffdf7'); [[-52, -13], [-52, 13], [52, -13], [52, 13]].forEach(function (q) { K.rond(c, q[0], q[1], 17, '#fffdf7'); }); c.restore(); },
    bouge: function (x, y, t, n) { var a = 0.05 * sin(t * 2) * dep(t), u = x - 500, v = y - 600; if (n === 'oreille') v -= 10 * Math.abs(sin(t * 4)) * dep(t); return [500 + u * cos(a) - v * sin(a), 600 + u * sin(a) + v * cos(a)]; }, cligne: cligne,
    etapes: [
      { dit: 'La tête : un grand rond.', cibles: [{ p: E(500, 370, 210, 195), nom: 'tete', fond: 'A', z: 1 }] },
      { dit: 'Deux oreilles qui tombent, comme de grosses gouttes.', aide: 'Pars du haut de la tête, descends, et remonte.', cibles: [{ p: C([[365, 215], [250, 230], [170, 370], [190, 520], [270, 520], [322, 380]], true), nom: 'oreille', fond: 'B', z: 2 }, { p: C([[635, 215], [750, 230], [830, 370], [810, 520], [730, 520], [678, 380]], true), nom: 'oreille', fond: 'B', z: 2 }] },
      { dit: 'Le museau : un ovale couché.', cibles: [{ p: E(500, 455, 112, 78), nom: 'tete', fond: '#fff6e6', z: 3 }] },
      { dit: 'Deux yeux, et une grosse truffe.', cibles: [{ pt: [420, 325], r: 20, nom: 'tete', oeil: true, z: 4 }, { pt: [580, 325], r: 20, nom: 'tete', oeil: true, z: 4 }, { pt: [500, 412], r: 32, nom: 'tete', z: 4 }] },
      { dit: 'La bouche : un trait descend, puis un grand sourire.', aide: 'Le sourire est comme un petit bol.', cibles: [{ p: L(500, 440, 500, 490), nom: 'tete', ep: 9, z: 4 }, { p: C([[428, 474], [460, 504], [500, 494], [540, 504], [572, 474]]), nom: 'tete', ep: 9, z: 5 }] },
      { dit: 'Et la langue qui dépasse !', aide: 'Descends, tourne, et remonte.', cibles: [{ p: C([[462, 505], [462, 575], [500, 602], [538, 575], [538, 505]]), nom: 'tete', fond: '#ff8fa8', z: 4 }] }
    ]
  }, {
    id: 'chienassis', titre: 'Le chien assis', nom: 'ton chien', intro: 'Il s’assied et il attend. Du haut vers le bas !',
    savoir: 'Assis de face, un chien tient dans un grand triangle : la tête en haut, les pattes en bas.', anime: 'Il remue la queue !', teintes: { A: CHIEN, B: TACHE, C: ['#e2473c', '#3f8fd0', '#2f9e6e'] },
    decor: function (c, t) { K.ciel(c, '#bfe6fb', '#f9fbe8'); K.nuage(c, 120 + 12 * sin(t * 0.4), 110, 0.9); K.sapin(c, 860, 640, 3, '#7fbf83'); pre(c, 640, t); K.rond(c, 500, 742, 220, 'rgba(43,33,64,.14)', 20); }, bouge: remue(630, 660), cligne: cligne,
    etapes: [
      { dit: 'La tête : un rond un peu écrasé.', cibles: [{ p: E(500, 215, 138, 122), nom: 'tete', fond: 'A', z: 5 }] },
      { dit: 'Deux oreilles qui tombent.', guide: 'reperes', cibles: [{ p: C([[415, 112], [330, 125], [282, 215], [305, 320], [362, 300], [385, 205]], true), nom: 'tete', fond: 'B', z: 6 }, { p: C([[585, 112], [670, 125], [718, 215], [695, 320], [638, 300], [615, 205]], true), nom: 'tete', fond: 'B', z: 6 }] },
      { dit: 'Le corps s’élargit vers le bas, comme une poire.', aide: 'Pars sous la tête à gauche, descends, et remonte à droite.', cibles: [{ p: C([[430, 315], [390, 440], [345, 590], [365, 715], [500, 735], [635, 715], [655, 590], [610, 440], [570, 315]], true), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'Les deux pattes de devant : deux longs tubes.', guide: 'reperes', cibles: [{ p: C([[452, 470], [440, 600], [420, 700], [440, 738], [492, 738], [498, 640]]), nom: 'corps', fond: 'A+', z: 4 }, { p: C([[548, 470], [560, 600], [580, 700], [560, 738], [508, 738], [502, 640]]), nom: 'corps', fond: 'A+', z: 4 }] },
      { dit: 'Les yeux, la truffe et le sourire.', cibles: [{ pt: [450, 195], r: 15, nom: 'tete', oeil: true, z: 7 }, { pt: [550, 195], r: 15, nom: 'tete', oeil: true, z: 7 }, { pt: [500, 245], r: 21, nom: 'tete', z: 7 }, { p: C([[445, 270], [470, 295], [500, 282], [530, 295], [555, 270]]), nom: 'tete', ep: 7, z: 7 }] },
      { dit: 'Le collier fait le tour du cou. On n’en voit que le devant.', aide: 'Une courbe qui descend un peu au milieu.', cibles: [{ p: C([[418, 340], [500, 366], [582, 340]]), nom: 'corps', encre: 'C', ep: 22, z: 6 }, { p: E(500, 390, 25, 25), nom: 'corps', fond: '#ffd447', z: 7, ep: 7 }] },
      { dit: 'La queue, levée : il est content !', guide: 'reperes', cibles: [membre(C([[640, 670], [740, 660], [800, 590], [812, 510]]), 'queue', 'A', 34, 0)] },
      { dit: 'Une tache autour d’un œil, pour qu’il soit unique.', guide: 'reperes', cibles: [{ p: E(550, 192, 46, 52), nom: 'tete', fond: 'B', encre: 'non', z: 6 }] }
    ]
  }, {
    id: 'chiencourse', titre: 'Le chien qui court', nom: 'ton chien', intro: 'Il court ventre à terre. Trois ovales d’abord, et on le construit.',
    savoir: 'Pour montrer la course, les pattes de devant filent vers l’avant et celles de derrière vers l’arrière.', anime: 'Le voilà lancé à toute allure !', teintes: { A: CHIEN, B: TACHE },
    decor: function (c, t) { K.ciel(c, '#a9dcf6', '#fff7dc', 640); K.colline(c, 560, 26, 0.4, '#c3dfa6'); K.colline(c, 640, 6, 1, '#93c47d'); for (var i = 0; i < 7; i++) K.herbe(c, 1040 - (t * 260 + i * 160) % 1100, 720 + (i * 29) % 50, 1.3, '#5fa050', t); K.rond(c, 470, 745, 300, 'rgba(43,33,64,.13)', 15); },
    bouge: function (x, y, t, n) { var s = sin(t * 9) * dep(t); if (/^p[12]$/.test(n)) return [x + (n === 'p1' ? 1 : 0.7) * Math.max(0, y - 430) * 0.3 * s, y - 14 * s]; if (/^p[34]$/.test(n)) return [x - (n === 'p3' ? 1 : 0.7) * Math.max(0, y - 430) * 0.3 * s, y - 14 * s]; return [x, y - 14 * s]; }, cligne: cligne,
    etapes: [
      { dit: 'Trois formes légères : les hanches, la poitrine, la tête.', cibles: [{ p: E(330, 390, 92, 92), nom: 'k', cons: true, z: 9 }, { p: E(590, 380, 122, 108), nom: 'k', cons: true, z: 9 }, { p: E(775, 245, 78, 72), nom: 'k', cons: true, z: 9 }] },
      { dit: 'Le corps passe autour des deux grands ovales. Le ventre remonte au milieu.', cibles: [{ p: C([[240, 385], [270, 305], [350, 288], [470, 305], [590, 265], [690, 300], [715, 390], [670, 470], [590, 492], [480, 440], [400, 435], [330, 485], [258, 455]], true), nom: 'corps', fond: 'A', z: 3 }] },
      { dit: 'Le cou, puis la tête et le museau.', aide: 'Pars du dos, monte sur le crâne, avance jusqu’à la truffe, et reviens sous la gorge.', cibles: [{ p: tour([[[600, 285], [670, 225], [715, 172], [790, 160], [842, 205]], [[842, 205], [905, 225], [928, 258], [900, 290], [830, 300]], [[830, 300], [765, 330], [712, 400]], [[712, 400], [640, 360], [600, 285]]]), nom: 'tete', fond: 'A', z: 4 }] },
      { dit: 'Les deux pattes les plus proches de nous.', aide: 'Devant, elle file vers l’avant. Derrière, elle pousse vers l’arrière.', cibles: [membre(C([[655, 430], [760, 520], [880, 535]]), 'p1', 'A', 44, 5), membre(C([[320, 440], [225, 520], [205, 610], [105, 650]]), 'p3', 'A', 44, 5)] },
      { dit: 'Les deux autres pattes : pareilles, un peu décalées, plus sombres.', guide: 'reperes', cibles: [membre(C([[620, 450], [690, 580], [800, 630]]), 'p2', 'A-', 38, 1), membre(C([[365, 440], [310, 560], [280, 660], [200, 705]]), 'p4', 'A-', 38, 1)] },
      { dit: 'L’oreille et la queue volent vers l’arrière.', cibles: [{ p: C([[770, 178], [700, 128], [605, 125], [610, 178], [700, 225], [752, 222]], true), nom: 'tete', fond: 'B', z: 6 }, membre(C([[262, 335], [180, 290], [120, 215]]), 'queue', 'A', 30, 1)] },
      { dit: 'L’œil, la truffe et la gueule ouverte.', cibles: [{ pt: [812, 218], r: 14, nom: 'tete', oeil: true, z: 6 }, { pt: [920, 240], r: 19, nom: 'tete', z: 6 }, { p: C([[900, 282], [855, 278], [815, 262]]), nom: 'tete', ep: 8, z: 6 }] },
      ombre({ dit: 'La lumière vient d’en haut. Fonce le dessous du ventre.', aide: 'Va et viens tout en bas du corps.', trop: 'Le dos, lui, est au soleil.', fait: 'On sent son poids et sa vitesse !', nom: 'corps', z: 4 }, C([[265, 430], [330, 432], [410, 400], [490, 405], [590, 445], [690, 430], [665, 470], [590, 490], [480, 440], [400, 435], [330, 484], [262, 458]], true))
    ]
  }]);

  /* ═════════════ le dragon ═════════════ */
  range('dragon', [{
    id: 'dragon', titre: 'Le bébé dragon', nom: 'ton bébé dragon', intro: 'Il sort de l’œuf ! Commençons par un ovale.',
    savoir: 'Un animal inventé se fait avec des formes connues : un œuf, des triangles, des ponts.', anime: 'Il essaie déjà ses ailes !', teintes: { A: ['#5fbf7a', '#e2733c', '#8e7be0', '#49b6e8'], B: ['#ffe08a', '#ffd0dc', '#d9f3d0'] },
    decor: function (c, t) { K.ciel(c, '#ffe3c2', '#fff8e8'); K.poly(c, [[-20, 700], [180, 330], [380, 700]], '#e0b58f'); K.poly(c, [[620, 700], [840, 270], [1040, 700]], '#d8a67e'); K.rond(c, 840, 270 - 30 - (t * 20) % 60, 26, 'rgba(255,255,255,.7)'); pre(c, 680, t, '#b9d98a'); K.rond(c, 500, 742, 200, 'rgba(43,33,64,.14)', 18); },
    bouge: function (x, y, t, n) { if (n === 'aile') return [x, y - Math.abs(x - 500) * 0.16 * sin(t * 8) * dep(t)]; return [x, y + 4 * sin(t * 2.5) * dep(t)]; }, cligne: cligne,
    etapes: [
      { dit: 'Le corps : un grand ovale, debout comme un œuf.', cibles: [{ p: E(500, 430, 185, 250), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'Le ventre : un ovale plus petit, à l’intérieur.', cibles: [{ p: E(500, 545, 110, 122), nom: 'corps', fond: 'B', z: 3 }] },
      { dit: 'Deux cornes : des triangles.', aide: 'Monte jusqu’à la pointe, puis redescends.', cibles: [{ p: G([[372, 255], [350, 105], [458, 192]]), nom: 'corps', fond: '#fff3d6', z: 1 }, { p: G([[628, 255], [650, 105], [542, 192]]), nom: 'corps', fond: '#fff3d6', z: 1 }] },
      { dit: 'Deux ailes : une de chaque côté.', aide: 'Monte jusqu’à la pointe, et reviens par deux petits ponts.', cibles: [{ p: G([[330, 430], [130, 265], [165, 430], [120, 530], [328, 520]], true), nom: 'aile', fond: 'A-', z: 1 }, { p: G([[670, 430], [870, 265], [835, 430], [880, 530], [672, 520]], true), nom: 'aile', fond: 'A-', z: 1 }] },
      { dit: 'Deux yeux et deux narines.', cibles: [{ pt: [425, 310], r: 22, nom: 'corps', oeil: true, z: 4 }, { pt: [575, 310], r: 22, nom: 'corps', oeil: true, z: 4 }, { pt: [475, 365], r: 9, nom: 'corps', z: 4 }, { pt: [525, 365], r: 9, nom: 'corps', z: 4 }] },
      { dit: 'Un grand sourire !', cibles: [{ p: C([[420, 385], [455, 412], [500, 420], [545, 412], [580, 385]]), nom: 'corps', z: 4 }] }
    ]
  }, {
    id: 'dragonfeu', titre: 'Le dragon qui crache du feu', nom: 'ton dragon', intro: 'De profil, cette fois. Son museau s’allonge.',
    savoir: 'De profil, on ne voit qu’un œil, qu’une narine, et le museau dépasse devant.', anime: 'Attention, ça chauffe !', teintes: { A: ['#3fae7a', '#d2473c', '#6f7be0', '#e8a13c'], B: ['#ffe08a', '#ffd0b0', '#d9f3d0'] },
    decor: function (c, t) { K.ciel(c, '#3b3f7a', '#f2a57c'); [[90, 90], [230, 50], [420, 60], [890, 70], [960, 380]].forEach(function (q, i) { K.rond(c, q[0], q[1], 4 + 1.5 * sin(t * 3 + i), '#fff3c4'); }); K.poly(c, [[560, 760], [820, 430], [1050, 760]], '#5b4a86'); K.colline(c, 715, 12, 0.6, '#6f5a8f'); },
    bouge: function (x, y, t, n) { if (n === 'feu') { var h = (x - 780) / 200; return [x + 26 * h * sin(t * 14) * dep(t), y + 12 * h * sin(t * 17 + y) * dep(t)]; } if (n === 'aile') return [x, y + (400 - x) * 0.12 * sin(t * 5) * dep(t)]; if (n === 'queue') return [x, y + (390 - x) * 0.09 * sin(t * 3) * dep(t)]; return [x, y + 3 * sin(t * 2.5) * dep(t)]; }, cligne: cligne,
    etapes: [
      { dit: 'La tête : ronde derrière, allongée devant.', cibles: [{ p: C([[425, 230], [455, 135], [560, 105], [650, 145], [750, 170], [792, 215], [765, 268], [660, 292], [540, 318], [450, 300]], true), nom: 'tete', fond: 'A', z: 4 }] },
      { dit: 'Le corps, assis : une grosse poire.', cibles: [{ p: C([[455, 290], [390, 400], [340, 560], [380, 690], [500, 725], [625, 690], [655, 570], [605, 420], [570, 300]], true), nom: 'corps', fond: 'A', z: 3 }] },
      { dit: 'Le ventre clair, devant. Et sa patte, posée au sol.', guide: 'reperes', cibles: [{ p: E(600, 712, 88, 34), nom: 'corps', fond: 'A', z: 5 }, { p: C([[570, 330], [530, 430], [500, 560], [520, 690], [600, 685], [645, 590], [612, 440]], true), nom: 'corps', fond: 'B', ep: 7, z: 4 }] },
      { dit: 'L’aile : une grande pointe, puis trois ponts à l’envers.', aide: 'De l’épaule à la pointe, puis reviens par des creux.', cibles: [{ p: tour([[[440, 420], [300, 270], [90, 170]], [[90, 170], [140, 270], [95, 360]], [[95, 360], [185, 370], [195, 470]], [[195, 470], [300, 440], [420, 520]], [[420, 520], [440, 420]]]), nom: 'aile', fond: 'A-', z: 5 }] },
      { dit: 'Les os de l’aile : deux lignes jusqu’aux pointes.', guide: 'reperes', cibles: [{ p: C([[420, 440], [270, 370], [115, 355]]), nom: 'aile', ep: 7, z: 6 }, { p: C([[420, 470], [310, 430], [208, 455]]), nom: 'aile', ep: 7, z: 6 }] },
      { dit: 'La queue, avec une flèche au bout.', guide: 'reperes', cibles: [membre(C([[380, 660], [280, 715], [180, 690], [130, 610]]), 'queue', 'A', 40, 1), { p: G([[70, 625], [122, 520], [190, 600]], true), nom: 'queue', fond: 'A-', z: 2 }] },
      { dit: 'Deux cornes en arrière, un œil et une narine.', cibles: [{ p: tour([[[470, 145], [430, 80], [340, 50]], [[340, 50], [370, 140], [430, 210]]]), nom: 'tete', fond: '#fff3d6', z: 3 }, { p: tour([[[560, 115], [540, 55], [470, 20]], [[470, 20], [478, 90], [500, 128]]]), nom: 'tete', fond: '#fff3d6', z: 3 }, { pt: [600, 190], r: 18, nom: 'tete', oeil: true, z: 5 }, { pt: [742, 205], r: 9, nom: 'tete', z: 5 }] },
      { dit: 'Et maintenant, le feu !', aide: 'Pars de la gueule, fais des pointes, et reviens.', cibles: [{ p: tour([[[778, 252], [850, 240], [950, 180]], [[950, 180], [925, 255], [975, 300]], [[975, 300], [905, 315], [900, 380]], [[900, 380], [840, 310], [778, 252]]]), nom: 'feu', fond: '#ff9d3b', encre: '#e2473c', z: 2 }] }
    ]
  }, {
    id: 'dragonlong', titre: 'Le grand dragon', nom: 'ton grand dragon', intro: 'En Chine, le dragon est long comme une rivière. Il vole sans ailes !',
    savoir: 'Le dragon des contes chinois a un long corps de serpent, des bois de cerf, des moustaches, et il joue avec une perle.', anime: 'Il ondule dans les nuages !', teintes: { A: ['#d2473c', '#2f9e7e', '#e8a13c', '#3f6fd0'], B: ['#ffd447', '#ff8f5c', '#8fd8e8'] },
    decor: function (c, t) { K.ciel(c, '#f6d9b0', '#fff6e2'); K.rond(c, 180, 170, 90, '#f0a07a'); [[120, 420, 1], [720, 90, 0.9], [560, 770, 1.3], [890, 660, 1]].forEach(function (q, i) { K.nuage(c, q[0] + 16 * sin(t * 0.5 + i), q[1], q[2]); }); },
    bouge: function (x, y, t, n) { var a = n === 'perle' ? 0.4 : 1; return [x + 6 * sin(t * 1.6 + y / 160) * dep(t), y + a * 20 * sin(t * 2.2 - x / 170) * dep(t)]; }, cligne: cligne,
    etapes: [
      { dit: 'Le corps : une longue rivière qui serpente. Prends ton temps.', aide: 'Pars de la tête, en haut à droite, et suis les virages jusqu’à la queue.', cibles: [membre(C([[650, 235], [520, 165], [370, 185], [300, 290], [390, 390], [570, 410], [720, 470], [720, 590], [580, 650], [380, 620], [220, 660], [110, 600]]), 'corps', 'A', 74, 2)] },
      { dit: 'La tête, de profil : un front, un long museau, et la gueule ouverte.', aide: 'Fais le tour en partant du cou, par le haut.', cibles: [{ p: tour([[[625, 290], [630, 195], [700, 140], [775, 165]], [[775, 165], [850, 165], [915, 200], [900, 240]], [[900, 240], [830, 245], [780, 255]], [[780, 255], [850, 290], [825, 325], [730, 325], [625, 290]]]), nom: 'tete', fond: 'A', z: 4 }] },
      { dit: 'Des bois de cerf : chacun a deux branches.', guide: 'reperes', cibles: [{ p: C([[700, 150], [665, 85], [590, 40]]), nom: 'tete', encre: '#8a5a3c', ep: 16, z: 3 }, { p: L(664, 84, 690, 28), nom: 'tete', encre: '#8a5a3c', ep: 14, z: 3 }, { p: C([[745, 150], [755, 85], [815, 35]]), nom: 'tete', encre: '#8a5a3c', ep: 16, z: 3 }] },
      { dit: 'La crinière : des flammes qui partent vers l’arrière.', guide: 'reperes', cibles: [{ p: tour([[[680, 165], [610, 140], [530, 110]], [[530, 110], [575, 175], [500, 215]], [[500, 215], [580, 235], [540, 310]], [[540, 310], [610, 290], [660, 310]]]), nom: 'tete', fond: 'B', z: 3 }] },
      { dit: 'L’œil, la narine, et deux longues moustaches.', cibles: [{ pt: [745, 205], r: 17, nom: 'tete', oeil: true, z: 6 }, { pt: [876, 196], r: 9, nom: 'tete', z: 6 }, { p: C([[890, 215], [945, 270], [905, 340], [950, 400]]), nom: 'tete', encre: 'B-', ep: 9, z: 6 }, { p: C([[860, 222], [885, 120], [945, 105], [965, 55]]), nom: 'tete', encre: 'B-', ep: 9, z: 3 }] },
      { dit: 'Quatre écailles sur chaque virage : de petits ponts.', guide: 'reperes', cibles: [[430, 165], [335, 245], [470, 402], [640, 432]].map(function (q) { return { p: C([[q[0] - 26, q[1] + 16], [q[0] - 14, q[1] - 14], [q[0] + 14, q[1] - 14], [q[0] + 26, q[1] + 16]]), nom: 'corps', encre: 'A-', ep: 8, z: 5 }; }) },
      { dit: 'Deux pattes, avec trois griffes chacune.', guide: 'reperes', cibles: [{ p: G([[400, 415], [350, 480], [290, 470], [345, 500], [300, 530], [365, 520], [370, 560], [400, 505], [470, 430]]), nom: 'corps', fond: 'A', z: 3 }, { p: G([[520, 670], [480, 735], [420, 725], [470, 752], [445, 775], [510, 765], [540, 780], [545, 740], [600, 680]]), nom: 'corps', fond: 'A', z: 3 }] },
      { dit: 'Au bout de la queue, une touffe de flammes.', guide: 'reperes', cibles: [{ p: tour([[[120, 640], [60, 610], [30, 540]], [[30, 540], [80, 555], [85, 470]], [[85, 470], [130, 520], [175, 480]], [[175, 480], [165, 570], [120, 640]]]), nom: 'corps', fond: 'B', z: 3 }] },
      { dit: 'Et la perle, juste devant lui.', fait: 'Quel dragon magnifique !', cibles: [{ p: E(885, 490, 56, 56), nom: 'perle', fond: '#fffbe8', z: 6 }] }
    ]
  }]);
})();
