// J'apprends à dessiner : voir les formes. Un vrai objet est posé sur la feuille ; l'enfant y trouve un rond, un triangle, un rectangle, et les trace dessus. À la fin l'objet s'en va, et le dessin reste.
// Même format que lecons.js, avec voir: true. Les images (objets/*.webp) sont des rendus de modèles libres (CC0) de Kenney, kenney.nl.
// Aucun chemin n'est montré d'avance (guide: 'rien') : c'est l'œil qui cherche. Après une erreur ou une hésitation, le chemin apparaît, comme dans les autres leçons.
// Série 9 : l'objet est à gauche, on le dessine à droite, en regardant.
(function () {
  'use strict';
  var T = window.Trait, P = window.Peinture, LE = window.Lecons, K = P.K, E = T.E, G = T.G, C = T.C, sin = Math.sin, images = {}, PI = Math.PI;
  function L(a, b, c, d) { return G([[a, b], [c, d]]); }
  function R(x, y, X, Y) { return G([[x, y], [X, y], [X, Y], [x, Y]], true); }
  function dep(t) { return Math.min(1, t / 0.8); }
  function arc(cx, cy, rx, ry) { var r = [], i, a; for (i = 0; i <= 60; i++) { a = PI - i / 60 * PI; r.push([cx + rx * Math.cos(a), cy + ry * sin(a)]); } return T.reech(r, 8); }      // le bord de devant d'un rond couché
  function droite(p) { var q = p.map(function (z) { return [740 + (z[0] - 500) * 0.78, 400 + (z[1] - 400) * 0.78]; }); q.ferme = p.ferme; return q; }
  function objet(id) { if (typeof Image === 'undefined') return null; if (!images[id]) { images[id] = new Image(); images[id].src = 'objets/' + id + '.webp'; } return images[id]; }
  function combien(l) { return l.etapes.reduce(function (n, e) { return n + e.cibles.length; }, 0); }
  function voir(l) {
    var fond = l.decor; l.voir = true; l.objet = function () { return objet(l.id); };
    l.decor = function (c, t, J, o) {
      var i = objet(l.id), pret = i && i.complete && i.naturalWidth, fait = o && o.fini || J && J.pieces.length >= combien(l);
      if (fait) { fond(c, t); if (l.cote && pret) c.drawImage(i, 250 - 390, 400 - 312, 780, 624); return; }      // l'objet et son portrait, côte à côte
      if (!pret) return;
      if (l.cote) { c.drawImage(i, 250 - 390, 400 - 312, 780, 624); K.trait(c, [[500, 40], [500, 760]], '#d9d2c4', 4); } else { c.globalAlpha = 0.72; c.drawImage(i, 0, 0, 1000, 800); }
    };
    if (l.cote) objet(l.id);
    l.etapes.forEach(function (e) { if (!e.guide) e.guide = 'rien'; if (l.cote) e.cibles.forEach(function (x) { x.p = droite(x.p); }); }); return l;
  }
  function pre(c, y, f) { K.colline(c, y, 12, 0.5, f || '#a9d98a'); }
  function route(c, t, y) { K.boite(c, -20, y, 1040, 200, 1, '#8b8fa3'); for (var x = -200 - (t * 90) % 200; x < 1000; x += 200) K.boite(c, x + 60, y + 70, 90, 12, 5, '#fffdf7'); }
  function roule(x, y, t) { return [x + 26 * sin(t * 1.1) * dep(t), y + 3 * sin(t * 15) * dep(t)]; }
  function saute(x, y, t) { var h = Math.abs(sin(t * 2.6)) * 60 * dep(t), e = 1 + 0.05 * sin(t * 5.2) * dep(t); return [500 + (x - 500) * e, y - h]; }

  LE[4].push(voir({
    id: 'glace', titre: 'La glace', nom: 'ta glace', intro: 'Regarde bien cette glace : des formes s’y cachent.',
    savoir: 'Une glace, c’est un triangle et un rond. Presque tout est fait de formes simples !', anime: 'Ta glace danse. Miam !', teintes: { A: ['#ff9fc4', '#8fd3a8', '#8a5a3c', '#ffe08a'] },
    decor: function (c, t) { K.ciel(c, '#bfe6f8', '#fff3d6'); K.rond(c, 850, 140, 70, '#ffd24d'); K.nuage(c, 130 + (t * 12) % 300, 150, 1); K.colline(c, 690, 8, 1, '#f2dba4', 1.5); },
    bouge: function (x, y, t) { return [x + (y < 720 ? (720 - y) * 0.09 : 0) * sin(t * 2.4) * dep(t), y]; },
    etapes: [
      { dit: 'Le cornet est un triangle. Fais le tour avec ton doigt !', aide: 'Tout droit d’une pointe à l’autre.', guide: 'chemin', cibles: [{ p: G([[372, 305], [628, 305], [500, 730]], true), nom: 'cornet', fond: '#e0a566', z: 0 }] },
      { dit: 'Et le rond, où est-il ? Trace-le.', aide: 'Regarde la boule de glace, et fais le tour.', cibles: [{ p: E(500, 198, 150, 115), nom: 'boule', fond: 'A', z: 1 }] },
      { dit: 'Deux traits penchés pour la gaufre.', aide: 'Un trait descend à droite, l’autre à gauche.', guide: 'chemin', cibles: [{ p: L(425, 345, 545, 520), nom: 'cornet', encre: '#a86c34', z: 1, ep: 8 }, { p: L(575, 345, 455, 520), nom: 'cornet', encre: '#a86c34', z: 1, ep: 8 }] },
      { dit: 'Il manque une cerise ! Pose un petit rond tout en haut.', guide: 'chemin', cibles: [{ p: E(500, 70, 40, 40), nom: 'cerise', fond: '#e2473c', z: 2 }] }
    ]
  }), voir({
    id: 'gateau', titre: 'Le petit gâteau', nom: 'ton gâteau', intro: 'Quelles formes vois-tu dans ce gâteau ?',
    savoir: 'Le panier du gâteau a quatre côtés, et il est plus large en haut. Cette forme s’appelle un trapèze.', anime: 'Ton gâteau saute de joie !', teintes: { A: ['#c97a4a', '#ff9fc4', '#8fd3a8', '#fff3d6'], B: ['#ef8fc4', '#49b6e8', '#ffc83d', '#9a7be0'] },
    decor: function (c) { K.ciel(c, '#ffe3ea', '#fff6df'); [[140, 160], [860, 200], [200, 420], [830, 480]].forEach(function (q, i) { K.rond(c, q[0], q[1], 26, ['#ffc83d', '#8fd3a8', '#49b6e8', '#ff9fc4'][i]); }); K.boite(c, -20, 715, 1040, 120, 1, '#d79a63'); }, bouge: saute,
    etapes: [
      { dit: 'Trouve le petit rond, et trace-le.', aide: 'Regarde la cerise, tout en haut.', cibles: [{ p: E(500, 210, 46, 46), nom: 'cerise', fond: '#e2473c', z: 2 }] },
      { dit: 'Le gâteau fait un grand pont. Suis-le !', aide: 'Monte, passe sous la cerise, puis redescends.', cibles: [{ p: C([[275, 448], [268, 395], [318, 325], [420, 262], [580, 262], [682, 325], [732, 395], [725, 448]]), nom: 'dome', fond: 'A', z: 1 }] },
      { dit: 'Le panier a quatre côtés. Fais-en le tour.', aide: 'Il est large en haut, et plus petit en bas.', cibles: [{ p: G([[232, 450], [768, 450], [714, 720], [287, 720]], true), nom: 'panier', fond: 'B', z: 2 }] },
      { dit: 'Et les plis du papier : trois traits.', guide: 'chemin', cibles: [{ p: L(330, 475, 358, 698), nom: 'panier', encre: 'B-', z: 3 }, { p: L(500, 475, 500, 698), nom: 'panier', encre: 'B-', z: 3 }, { p: L(670, 475, 642, 698), nom: 'panier', encre: 'B-', z: 3 }] }
    ]
  }), voir({
    id: 'thon', titre: 'Le grand thon', nom: 'ton thon', intro: 'Ce grand poisson est fait de formes. Cherche-les !',
    savoir: 'Pour dessiner un animal, cherche d’abord la grande forme de son corps. Ici, c’est un ovale.', anime: 'Ton thon file dans la mer !', teintes: { A: ['#6f8fc4', '#3fb68b', '#ff8f3d', '#8e7be0'], B: ['#4b5f8f', '#2f8f8a', '#e2473c', '#ffc83d'] },
    decor: function (c, t) { K.ciel(c, '#6fc3e4', '#1f6fa8'); K.colline(c, 730, 12, 1, '#e9d3a0', 1.5); for (var i = 0; i < 7; i++) K.rond(c, 90 + i * 140, 800 - (t * 60 + i * 137 + 60) % 840, 7 + i * 5 % 9, 'rgba(255,255,255,.4)'); },
    bouge: function (x, y, t) { var a = Math.max(0, (700 - x) / 600); return [x + 22 * sin(t * 1.2) * dep(t), y + a * a * 42 * sin(t * 6 - x * 0.009) * dep(t) + 16 * sin(t * 1.3) * dep(t)]; },
    etapes: [
      { dit: 'Le corps est un très grand ovale. Fais le tour.', aide: 'Passe sur le dos, puis sous le ventre.', cibles: [{ p: E(545, 460, 360, 138), nom: 'corps', fond: 'A', z: 1 }] },
      { dit: 'Un triangle se cache au bout du corps. Trouve-le !', aide: 'Regarde la queue, à gauche.', cibles: [{ p: G([[225, 460], [92, 308], [92, 612]], true), nom: 'queue', fond: 'B', z: 0 }] },
      { dit: 'Il y a un autre triangle, sur le dos.', aide: 'C’est le grand aileron, tout en haut.', cibles: [{ p: G([[350, 350], [415, 190], [592, 335]], true), nom: 'aileron', fond: 'B', z: 0 }] },
      { dit: 'On ne voit pas son œil ! Pose un point pour lui.', guide: 'chemin', cibles: [{ pt: [800, 420], r: 19, nom: 'corps', z: 3 }] }
    ]
  }), voir({
    id: 'pompier', titre: 'Le camion rouge', nom: 'ton camion', intro: 'Un camion, c’est plein de formes. Ouvre l’œil !',
    savoir: 'Un camion, ce sont des rectangles posés sur des ronds.', anime: 'Pin-pon ! Ton camion démarre !', teintes: { A: ['#f2603c', '#2f7fd6', '#ffc52e', '#3fae6a'] },
    decor: function (c, t) { K.ciel(c, '#bfe6f8', '#f2fbff'); K.nuage(c, 640 - (t * 20) % 300, 110, 1); pre(c, 520); route(c, t, 600); }, bouge: roule,
    etapes: [
      { dit: 'Trouve le plus grand rectangle.', aide: 'C’est l’arrière du camion : quatre côtés, quatre coins.', cibles: [{ p: R(102, 220, 596, 530), nom: 'caisse', fond: 'A', z: 0 }] },
      { dit: 'Devant, la cabine est un autre rectangle.', aide: 'Il est à droite, juste collé au premier.', cibles: [{ p: G([[596, 245], [822, 245], [848, 530], [596, 530]], true), nom: 'cabine', fond: 'A', z: 0 }] },
      { dit: 'Où sont les deux ronds ?', aide: 'Un camion roule ! Regarde en bas.', cibles: [340, 731].map(function (x) { return { p: E(x, 533, 73, 73), nom: 'roue', fond: '#5c5a70', z: 2 }; }) },
      { dit: 'Et le petit carré : c’est la fenêtre.', aide: 'Regarde en haut de la cabine.', cibles: [{ p: G([[722, 268], [812, 268], [818, 365], [722, 365]], true), nom: 'vitre', fond: '#cfeefb', z: 1 }] }
    ]
  }));

  LE[7].push(voir({
    id: 'tram', titre: 'Le tramway', nom: 'ton tramway', intro: 'Avant de dessiner, on regarde : cherche les grandes formes d’abord.',
    savoir: 'Un dessin commence par les grandes formes. Les petites viennent après.', anime: 'En voiture ! Ton tramway part.', teintes: { A: ['#f3e3c8', '#ff8f3d', '#8fd3a8', '#49b6e8'], B: ['#5f6480', '#e2473c', '#2f8f8a', '#7d5bd0'] },
    decor: function (c, t) { K.ciel(c, '#bfe6f8', '#fff3d6'); [[60, 330, 120], [210, 250, 100], [700, 290, 130], [860, 220, 110]].forEach(function (q, i) { K.boite(c, q[0], q[1], q[2], 600, 8, ['#e7b9a4', '#f0d49a', '#b9cfe6', '#e3b0c4'][i]); }); K.trait(c, [[-20, 82], [1020, 82]], '#6f738a', 5); K.boite(c, -20, 718, 1040, 14, 1, '#6f738a'); K.boite(c, -20, 732, 1040, 90, 1, '#b7b2a4'); }, bouge: function (x, y, t, nom) { return [x + 30 * sin(t * 0.9) * dep(t), y + (nom === 'perche' ? 0 : 2 * sin(t * 14) * dep(t))]; },
    etapes: [
      { dit: 'Repère le plus grand rectangle : la caisse du tramway.', aide: 'Il va du toit jusqu’au-dessus des roues.', cibles: [{ p: R(193, 372, 803, 628), nom: 'caisse', fond: 'A', z: 1 }] },
      { dit: 'Au-dessus, un rectangle long et plat.', aide: 'C’est le toit. Il dépasse un peu de chaque côté.', cibles: [{ p: R(168, 297, 828, 372), nom: 'caisse', fond: 'B', z: 2 }] },
      { dit: 'Deux rectangles pareils se ressemblent comme des jumeaux.', aide: 'Regarde les fenêtres. Trace leur bord arrondi.', cibles: [[272, 448], [550, 725]].map(function (q) { return { p: R(q[0], 398, q[1], 525), nom: 'caisse', fond: '#cfeefb', z: 2 }; }) },
      { dit: 'Les roues vont par deux. Entoure chaque paire d’un ovale.', aide: 'Un ovale couché, tout en bas.', cibles: [360, 640].map(function (x) { return { p: E(x, 672, 96, 48), nom: 'caisse', fond: '#8f93a8', z: 0 }; }) },
      { dit: 'La perche attrape le courant : deux traits qui font un coude.', aide: 'Pars du toit, monte à droite, puis reviens à gauche.', cibles: [{ p: G([[500, 285], [577, 172], [490, 85]]), nom: 'perche', z: 0, ep: 16 }] }
    ]
  }), voir({
    id: 'tracteur', titre: 'Le tracteur', nom: 'ton tracteur', intro: 'Deux roues très différentes ! Compare avant de tracer.',
    savoir: 'Comparer aide à bien dessiner : la grande roue est presque deux fois plus haute que la petite.', anime: 'Ton tracteur part au champ !', teintes: { A: ['#ffc52e', '#e2473c', '#3fae6a', '#2f7fd6'] },
    decor: function (c, t) { K.ciel(c, '#bfe6f8', '#fff6df'); K.rond(c, 130, 120, 62, '#ffd24d'); K.nuage(c, 640 - (t * 14) % 260, 100, 1); pre(c, 560, '#b9dc86'); K.colline(c, 660, 6, 1, '#c89a62', 2); [700, 735, 770].forEach(function (y) { K.trait(c, [[-20, y], [1020, y]], '#a87c4a', 7); }); }, bouge: roule,
    etapes: [
      { dit: 'Commence par le plus grand rond.', aide: 'C’est la roue de derrière. Suis le bord noir.', cibles: [{ p: E(284, 502, 194, 194), nom: 'roue', fond: '#4d4b60', z: 3 }] },
      { dit: 'L’autre roue est plus petite. De combien, à ton avis ?', aide: 'Elle est devant, à droite. Son bas touche le même sol.', cibles: [{ p: E(772, 576, 121, 121), nom: 'roue', fond: '#4d4b60', z: 3 }] },
      { dit: 'Le moteur est dans un rectangle.', aide: 'Regarde la partie jaune, au-dessus de la petite roue.', cibles: [{ p: R(585, 362, 876, 522), nom: 'moteur', fond: 'A', z: 1 }] },
      { dit: 'La cabine a quatre côtés, mais l’avant est penché.', aide: 'Suis le bord gris, au-dessus de la grande roue.', cibles: [{ p: G([[258, 135], [522, 135], [585, 362], [258, 362]], true), nom: 'cabine', fond: '#cfeefb', z: 0 }] },
      { dit: 'Dans chaque roue, il y a un autre rond.', aide: 'Il a le même centre que la roue.', cibles: [[284, 502, 128], [772, 576, 68]].map(function (q) { return { p: E(q[0], q[1], q[2], q[2]), nom: 'roue', fond: 'A', z: 4 }; }) }
    ]
  }), voir({
    id: 'train', titre: 'La locomotive', nom: 'ta locomotive', intro: 'Cette machine a l’air compliquée. Plisse les yeux : il ne reste que des formes !',
    savoir: 'Plisser les yeux efface les détails. On ne voit plus que les grandes formes : c’est par elles qu’on commence.', anime: 'Tchou tchou ! Ta locomotive roule.', teintes: { A: ['#3fae6a', '#e2473c', '#2f7fd6', '#ffc52e'], B: ['#5f6480', '#8a5a3c', '#7d5bd0', '#2f8f8a'] },
    decor: function (c, t) { K.ciel(c, '#cfeafb', '#fff6df'); pre(c, 520, '#b9dc86'); for (var i = 0; i < 4; i++) { var u = (t * 0.45 + i / 4) % 1; K.rond(c, 768 - u * 240, 160 - u * 130, 18 + u * 44, 'rgba(255,255,255,' + (0.85 - u * 0.8) + ')'); } K.boite(c, -20, 665, 1040, 14, 1, '#6f738a'); K.boite(c, -20, 679, 1040, 140, 1, '#c9b38f'); }, bouge: roule,
    etapes: [
      { dit: 'La cabine du conducteur : un grand rectangle debout.', aide: 'C’est la partie verte, à gauche, sous le toit.', cibles: [{ p: R(142, 252, 530, 560), nom: 'cabine', fond: 'A', z: 1 }] },
      { dit: 'Le toit : un rectangle qui dépasse.', aide: 'Il est tout en haut, à gauche.', cibles: [{ p: R(122, 138, 563, 252), nom: 'cabine', fond: 'B', z: 2 }] },
      { dit: 'L’eau bout dans un gros tuyau couché. De côté, on voit un rectangle.', aide: 'Il est à droite de la cabine.', cibles: [{ p: R(530, 265, 846, 480), nom: 'tuyau', fond: 'A', z: 0 }] },
      { dit: 'La fumée sort d’ici : une forme plus large en haut.', aide: 'C’est la cheminée, tout devant.', cibles: [{ p: G([[712, 182], [824, 182], [800, 265], [736, 265]], true), nom: 'tuyau', fond: 'B', z: 1 }] },
      { dit: 'Deux ronds égaux, et une fenêtre.', aide: 'Les roues ont un centre rouge. La fenêtre est dans la cabine.', cibles: [{ p: E(270, 578, 86, 86), nom: 'roue', fond: '#8f93a8', z: 3 }, { p: E(460, 578, 86, 86), nom: 'roue', fond: '#8f93a8', z: 3 }, { p: R(340, 280, 440, 378), nom: 'cabine', fond: '#cfeefb', z: 2 }] }
    ]
  }));

  LE[9].push(voir({
    id: 'conserve', cote: true, titre: 'Le cylindre', nom: 'ta boîte', intro: 'L’objet est à gauche. Observe-le, puis dessine-le à droite.',
    savoir: 'Vu d’en haut, un rond couché devient une ellipse. Le bord du bas suit la même courbe que celui du haut.', anime: 'Ta boîte saute : elle a du volume !', teintes: { A: ['#e2573c', '#3fae6a', '#2f7fd6', '#ffc52e'] },
    decor: function (c) { K.ciel(c, '#e8eefb', '#fff6df'); K.boite(c, -20, 640, 1040, 200, 1, '#d79a63'); }, bouge: function (x, y, t) { return [x, y - Math.abs(sin(t * 2.4)) * 60 * dep(t)]; },
    etapes: [
      { dit: 'Le couvercle est rond. Mais d’où on le voit, quelle forme a-t-il ?', aide: 'Une ellipse : large, et pas très haute.', guide: 'reperes', cibles: [{ p: E(500, 178, 230, 97), nom: 'haut', fond: '#dfe4f7', z: 2 }] },
      { dit: 'Les deux côtés descendent bien droit, depuis les bouts de l’ellipse.', aide: 'Un trait à gauche, un trait à droite, de la même longueur.', cibles: [{ p: L(270, 178, 270, 622), nom: 'cote', z: 1 }, { p: L(730, 178, 730, 622), nom: 'cote', z: 1 }] },
      { dit: 'Le fond : la même courbe que devant le couvercle, tout en bas.', aide: 'Un creux qui relie les deux côtés. Pas un trait droit !', cibles: [{ p: arc(500, 622, 230, 97), nom: 'corps', fond: 'A', z: 0, poly: function (J, p) { var s = T.assemble(p.s), a = droite([[270, 178], [730, 178]]); return s[0][0] < s[s.length - 1][0] ? [a[0]].concat(s, [a[1]]) : [a[1]].concat(s, [a[0]]); } }] },
      { dit: 'Le bord du couvercle : encore la même courbe, juste en dessous.', aide: 'Elle suit le bord de l’ellipse, un peu plus bas.', cibles: [{ p: arc(500, 240, 230, 97), nom: 'bord', z: 1 }] },
      { dit: 'Un anneau sur le couvercle : une petite ellipse dans la grande.', aide: 'Même centre, même forme, plus petite.', cibles: [{ p: E(500, 178, 125, 50), nom: 'anneau', encre: '#7d83a0', z: 3 }] }
    ]
  }), voir({
    id: 'cone', cote: true, titre: 'Le cône', nom: 'ton cône', intro: 'Un cône de chantier, vu un peu d’en haut. Observe, puis dessine à droite.',
    savoir: 'Cylindre, sphère, cône : le peintre Paul Cézanne conseillait de les chercher partout dans la nature.', anime: 'Ton cône fait des bonds !', teintes: { A: ['#ff8a3d', '#e2473c', '#3f8fdc', '#3fae6a'] },
    decor: function (c) { K.ciel(c, '#cfe4f7', '#f4f7ff'); K.boite(c, -20, 600, 1040, 240, 1, '#9aa0b4'); }, bouge: function (x, y, t) { return [x, y - Math.abs(sin(t * 2.4)) * 50 * dep(t)]; },
    etapes: [
      { dit: 'Tout en haut, une petite ellipse.', aide: 'Le bout du cône est coupé : on voit un rond couché.', guide: 'chemin', cibles: [{ p: E(500, 105, 66, 30), nom: 'bout', fond: '#ffd2a8', z: 4 }] },
      { dit: 'Deux côtés s’écartent en descendant.', aide: 'Pars des bouts de la petite ellipse. Les deux penchent pareil.', cibles: [{ p: L(434, 105, 325, 525), nom: 'cote', z: 3 }, { p: L(566, 105, 675, 525), nom: 'cote', z: 3 }] },
      { dit: 'Le bas du cône est rond : une courbe large.', aide: 'Elle relie les deux côtés, en creux vers le bas.', cibles: [{ p: arc(500, 525, 175, 70), nom: 'corps', fond: 'A', z: 2, poly: function (J, p) { var s = T.assemble(p.s), a = droite([[434, 105], [566, 105]]); return s[0][0] < s[s.length - 1][0] ? [a[0]].concat(s, [a[1]]) : [a[1]].concat(s, [a[0]]); } }] },
      { dit: 'Le milieu de la bande : la même courbe, plus petite et plus haut.', aide: 'Plus on monte, plus la courbe est étroite.', cibles: [{ p: arc(500, 320, 122, 44), nom: 'bande', encre: '#fffdf7', ep: 20, z: 3 }] },
      { dit: 'Le socle : le dessus s’éloigne, le devant est un rectangle.', aide: 'D’abord le rectangle du bas, puis le bord qui s’éloigne et se resserre.', cibles: [{ p: R(272, 600, 728, 712), nom: 'socle', fond: 'A', z: 1 }, { p: G([[272, 600], [312, 430], [688, 430], [728, 600]]), nom: 'socle', fond: 'A', z: 0 }] }
    ]
  }));
  [4, 7, 9].forEach(function (a) { LE[a].forEach(function (l) { l.age = a; }); });
})();
